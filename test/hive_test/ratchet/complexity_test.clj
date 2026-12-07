(ns hive-test.ratchet.complexity-test
  "hive-test.ratchet.complexity: the counter on fixture sources, the rule on
   values, and the boundary (--init, then a clean run) on a temporary tree."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-test.ratchet.complexity :as cr]))

;; =============================================================================
;; Fixture sources
;; =============================================================================

(def ^:private under-budget "(defn small [x] (if x 1 2))")

(def ^:private over-budget-src
  "(defn wide [a b c d e]
     (cond (= a 1) :one (= a 2) :two (= a 3) :three (= a 4) :four
           (= a 5) :five (= a 6) :six (= a 7) :seven (= a 8) :eight
           (= a 9) :nine :else :other))")

(def ^:private nested
  "(defn deep [x]
     (let [a 1]
       (when x
         (if a
           (doseq [y x]
             (try (for [z y] (when-let [w z] w))
                  (catch Exception e e)))
           0))))")

(def ^:private with-case
  "(defn pick [x] (case x 1 :a 2 :b 3 :c :d))")

(deftest the-counter-follows-the-detector-rule
  (testing "a function under budget"
    (is (= {:cyclomatic 2 :nesting-depth 1 :arity 1 :body-loc 1 :rebinding 0}
           (cr/metrics-of under-budget)))
    (is (= {} (cr/over-budget (cr/metrics-of under-budget)))))
  (testing "a function over budget: cond pairs other than :else, and arity"
    (let [m (cr/metrics-of over-budget-src)]
      (is (= 10 (:cyclomatic m)))
      (is (= 5 (:arity m)))
      (is (= {:arity 5 :cyclomatic 10} (cr/over-budget m)))))
  (testing "nesting counts control-flow and binding forms"
    (let [m (cr/metrics-of nested)]
      (is (= 7 (:nesting-depth m)))
      (is (= {:nesting-depth 7} (cr/over-budget m)))))
  (testing "case counts each branch but the trailing default"
    (is (= 4 (:cyclomatic (cr/metrics-of with-case)))))
  (testing "the rules of the copies, unchanged"
    (is (= {:cyclomatic 5 :nesting-depth 2 :arity 2 :body-loc 1 :rebinding 0}
           (cr/metrics-of "(defn f [a b] (if a (when b 1) (and a b 2)))")))
    (is (= 3 (:cyclomatic (cr/metrics-of "(defn f [x] (cond (a x) 1 (b x) 2 :else 3))"))))
    (is (= 2 (:cyclomatic (cr/metrics-of "(defn f [x] (try x (catch Exception e e)))"))))
    (is (= 1 (:rebinding (cr/metrics-of "(defn f [x] (let [a 1 a (inc a)] a))"))))
    (is (= 3 (:arity (cr/metrics-of "(defn f ([a] a) ([a b c] a))"))))
    (is (= 2 (:arity (cr/metrics-of "(defn f [a & more] a)"))))
    (is (= 2 (:nesting-depth (cr/metrics-of "(defn f [x] (let [y 1] (map #(if % y 0) x)))"))))))

(deftest the-census-keys-rows-by-file-and-name
  (let [sources {"src/a.clj" (str "(ns a)\n" under-budget "\n" over-budget-src "\n" nested)
                 "src/b.clj" (str "(ns b)\n" over-budget-src "\n" over-budget-src)}]
    (is (= {"src/a.clj::deep" {:nesting-depth 7}
            "src/a.clj::wide" {:arity 5 :cyclomatic 10}
            "src/b.clj::wide" {:arity 5 :cyclomatic 10}
            "src/b.clj::wide#2" {:arity 5 :cyclomatic 10}}
           (cr/function-census sources)))
    (is (thrown? clojure.lang.ExceptionInfo (cr/file-defns "src/bad.clj" "(defn f [x")))))

;; =============================================================================
;; The rule
;; =============================================================================

(def ^:private base
  {:since "2026-12-07" :thresholds cr/thresholds
   :functions {"a.clj::f" {:cyclomatic 12} "a.clj::g" {:body-loc 60}}})

(defn- kinds [baseline live] (mapv :kind (cr/violations baseline live)))

(deftest the-rule-fails-growth-and-loose-rows
  (testing "the listed numbers hold: no violation"
    (is (= [] (cr/violations base {:functions (:functions base)}))))
  (testing "a new function over budget fails"
    (is (= [:function/over-budget]
           (kinds base {:functions (assoc (:functions base) "a.clj::h" {:arity 5})}))))
  (testing "a listed function that grows fails, also on a metric it did not list"
    (is (= [:function/grew]
           (kinds base {:functions (assoc (:functions base) "a.clj::f" {:cyclomatic 13})})))
    (is (= [:function/grew]
           (kinds base {:functions (assoc (:functions base) "a.clj::f"
                                          {:cyclomatic 12 :nesting-depth 7})}))))
  (testing "a listed function that shrinks fails as loose until the row is lowered"
    (let [v (cr/violations base {:functions (assoc (:functions base) "a.clj::f" {:cyclomatic 11})})]
      (is (= [:function/loose] (mapv :kind v)))
      (is (= "a.clj::f" (:key (first v))))
      (is (str/includes? (cr/explain v) "got simpler"))))
  (testing "a listed function that disappears (or falls within budget) fails as loose"
    (let [v (cr/violations base {:functions {"a.clj::f" {:cyclomatic 12}}})]
      (is (= [:function/loose] (mapv :kind v)))
      (is (nil? (:live (first v))))
      (is (str/includes? (cr/explain v) "is gone or within budget"))))
  (testing "a missing or foreign baseline fails"
    (is (= [:baseline/missing] (kinds nil {:functions {}})))
    (is (= [:baseline/thresholds] (kinds (assoc base :thresholds {:cyclomatic 99}) {:functions {}})))
    (is (= [:baseline/since] (kinds (dissoc base :since) {:functions {}})))))

(deftest lowering-never-adds-or-raises
  (testing "a shrunk row is lowered, a gone row dropped"
    (let [{:keys [ok? baseline]} (cr/lowered base {:functions {"a.clj::f" {:cyclomatic 11}}})]
      (is ok?)
      (is (= {"a.clj::f" {:cyclomatic 11}} (:functions baseline)))))
  (testing "growth refuses the rewrite"
    (let [r (cr/lowered base {:functions (assoc (:functions base) "a.clj::h" {:arity 5})})]
      (is (false? (:ok? r)))
      (is (= [:function/over-budget] (mapv :kind (:failures r)))))))

(deftest the-extra-metrics-are-off-unless-named
  (let [sources {"src/a.clj" (str/join "\n" (repeat 12 "(def x 1)"))
                 "src/b.clj" "(ns b)\n(def y 1)"}
        redefs  {"test/a_test.clj" "(with-redefs [a 1] (with-redefs [b 2] b)) \"with-redefs\"\n;; (with-redefs)"}]
    (testing "a baseline naming neither section measures neither"
      (is (= #{:functions} (set (keys (cr/live-of base sources nil))))))
    (testing "namespaces over the line limit"
      (is (= {"src/a.clj" 12} (cr/namespace-census sources 10)))
      (let [b (assoc base :functions {} :namespaces {:max-lines 10 :over {"src/a.clj" 12}})]
        (is (= [] (cr/violations b (cr/live-of b sources nil))))
        (is (= [:namespace/grew]
               (kinds b (cr/live-of b (assoc sources "src/a.clj" (str/join "\n" (repeat 13 "1"))) nil))))
        (is (= [:namespace/grew]
               (kinds b (cr/live-of b (assoc sources "src/c.clj" (str/join "\n" (repeat 11 "1"))) nil))))
        (is (= [:namespace/loose]
               (kinds b (cr/live-of b (dissoc sources "src/a.clj") nil))))))
    (testing "with-redefs forms, not strings or comments"
      (is (= 2 (cr/with-redefs-count "test/a_test.clj" (get redefs "test/a_test.clj"))))
      (let [b (assoc base :functions {} :with-redefs {:count 2 :where {"test/a_test.clj" 2}})]
        (is (= [] (cr/violations b (cr/live-of b sources redefs))))
        (is (= [:with-redefs/grew]
               (kinds b (cr/live-of b sources (assoc redefs "test/b_test.clj" "(with-redefs [c 3] c)")))))
        (is (= [:with-redefs/loose] (kinds b (cr/live-of b sources {}))))))))

(deftest the-baseline-text-is-deterministic
  (let [fns  {"b.clj::z" {:cyclomatic 10 :body-loc 50} "a.clj::y" {:arity 5}}
        text (cr/baseline-text {:since "2026-12-06" :functions fns})]
    (is (= text (cr/baseline-text {:since "2026-12-06" :functions (reverse fns)})))
    (is (< (.indexOf ^String text "a.clj::y") (.indexOf ^String text "b.clj::z")))
    (is (= {:since "2026-12-06" :thresholds cr/thresholds :functions fns}
           (edn/read-string text))))
  (testing "the copies' byte layout for a functions-only baseline"
    (is (= (str "{:since \"2026-12-06\"\n"
                " :thresholds {:arity 4, :body-loc 48, :cyclomatic 9, :nesting-depth 6, :rebinding 0}\n"
                " :functions\n {\"a.clj::y\" {:arity 5}}}\n")
           (cr/baseline-text {:since "2026-12-06" :functions {"a.clj::y" {:arity 5}}}))))
  (testing "the optional sections round-trip"
    (let [b {:since "2026-12-06" :thresholds cr/thresholds :functions {}
             :namespaces {:max-lines 400 :over {"src/x.clj" 657}}
             :with-redefs {:count 4 :where {"test/a_test.clj" 4}}}]
      (is (= b (edn/read-string (cr/baseline-text b)))))))

(deftest parse-args-reads-the-alias
  (is (= {:roots ["src"] :init? false :errors [] :baseline-file "b.edn"}
         (cr/parse-args ["--baseline" "b.edn"])))
  (is (= {:roots ["src" "dev"] :init? true :errors [] :baseline-file "b.edn"}
         (cr/parse-args ["--init" "--baseline" "b.edn" "--roots" "src,dev"])))
  (is (seq (:errors (cr/parse-args []))))
  (is (seq (:errors (cr/parse-args ["--baseline" "b.edn" "--frob"])))))

;; =============================================================================
;; Boundary: --init, then a clean run, on a temporary tree
;; =============================================================================

(defn- temp-dir []
  (str (java.nio.file.Files/createTempDirectory "ratchet-test" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-tree! [dir]
  (run! io/delete-file (reverse (file-seq (io/file dir)))))

(deftest init-then-a-clean-run
  (let [dir  (temp-dir)
        src  (str dir "/src")
        file (str dir "/test/resources/complexity_baseline.edn")
        opts {:baseline-file file :roots [src] :since "2026-12-07"}]
    (try
      (io/make-parents (io/file src "app" "core.clj"))
      (spit (io/file src "app" "core.clj")
            (str "(ns app.core)\n" under-budget "\n" over-budget-src "\n" nested "\n"))
      (testing "without a baseline file the gate fails"
        (is (= [:baseline/missing] (mapv :kind (cr/gate opts)))))
      (testing "--init writes every live row, then the gate is clean"
        (let [b (cr/init! opts)]
          (is (= 2 (count (:functions b))))
          (is (= b (cr/read-baseline file)))
          (is (= [] (cr/gate opts)))))
      (testing "a function that got simpler makes the row loose; lowering clears it"
        (spit (io/file src "app" "core.clj") (str "(ns app.core)\n" under-budget "\n" over-budget-src "\n"))
        (is (= [:function/loose] (mapv :kind (cr/gate opts))))
        (is (:ok? (cr/ratchet-down! opts)))
        (is (= [] (cr/gate opts)))
        (is (= 1 (count (:functions (cr/read-baseline file))))))
      (testing "a new function over budget fails and the rewrite refuses it"
        (spit (io/file src "app" "more.clj") (str "(ns app.more)\n" nested "\n"))
        (is (= [:function/over-budget] (mapv :kind (cr/gate opts))))
        (is (false? (:ok? (cr/ratchet-down! opts)))))
      (testing "roots without a Clojure file are not a vacuous pass"
        (is (= [:sources/none] (mapv :kind (cr/gate (assoc opts :roots [(str dir "/nothing")]))))))
      (finally (delete-tree! dir)))))
