(ns hive-test.resolve-lint-test
  "hive-test.resolve-lint: the scan on fixture sources, the rules on values,
   the boundary on a temporary tree, and the gate over hive-test's own src."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-test.resolve-lint :as rl]))

;; =============================================================================
;; The scan (pure)
;; =============================================================================

(def ^:private sample
  "(ns a.b (:require [malli.core :as m] [hive-test.contract :as mc]))
(defn f []
  (requiring-resolve 'clojure.core/str)
  (requiring-resolve (symbol \"x\" \"y\"))
  (resolve 'clojure.core/nope)
  (resolve 'str)
  (ns-resolve 'clojure.core 'str)
  (ns-resolve 'clojure.core 'zz)
  (ns-resolve 'clojure.core some-sym))
'(requiring-resolve 'fake.fn/zz)
;; (requiring-resolve 'in.comment/x)
(m/=> f [:=> [:cat] :int])
(m/=> other.ns/x [:=> [:cat] :int])
(mc/=> missing-one [:=> [:cat] :int])
(mc/=> a.b/qualified [:=> [:cat] :int])")

(deftest the-scan-finds-every-literal-target
  (let [{:keys [ns targets skipped]} (rl/analyze-source {:file "x.clj" :text sample})
        pairs (set (map (juxt :kind :target) targets))]
    (is (= 'a.b ns))
    (testing "requiring-resolve, resolve and ns-resolve literals"
      (is (contains? pairs [:requiring-resolve "clojure.core/str"]))
      (is (contains? pairs [:resolve "clojure.core/nope"]))
      (is (contains? pairs [:ns-resolve "clojure.core/str"]))
      (is (contains? pairs [:ns-resolve "clojure.core/zz"])))
    (testing "an unqualified resolve target is this file's namespace"
      (is (contains? pairs [:resolve "a.b/str"])))
    (testing "a contract target is the file's namespace for an unqualified sym"
      (is (contains? pairs [:contract "a.b/f"]))
      (is (contains? pairs [:contract "a.b/missing-one"])))
    (testing "a qualified contract target keeps its own namespace"
      (is (contains? pairs [:contract "other.ns/x"]))
      (is (contains? pairs [:contract "a.b/qualified"])))
    (testing "a quoted form and a comment contribute nothing"
      (is (not-any? #(= "fake.fn/zz" (:target %)) targets))
      (is (not-any? #(re-find #"in.comment" (:target %)) targets)))
    (testing "a non-literal argument is skipped, not silently dropped"
      (is (= #{[:requiring-resolve :non-literal] [:ns-resolve :non-literal]}
             (set (map (juxt :kind :reason) skipped))))
      (is (= 2 (count skipped))))))

(deftest the-scan-reads-aliases-from-the-ns-form
  (is (= {'m 'malli.core 'mc 'hive-test.contract}
         (rl/alias-map "(ns a.b (:require [malli.core :as m] [hive-test.contract :as mc]))")))
  (is (= {} (rl/alias-map "(ns a.b)")))
  (testing "a `=>` under an alias of a namespace that is NOT a contract namespace"
    (let [t "(ns a.b (:require [other.lib :as m]))\n(m/=> ghost [:=> [:cat] :int])"]
      (is (empty? (:targets (rl/analyze-source {:file "x.clj" :text t})))))))

(deftest a-contract-namespace-head-is-only-=>-itself
  ;; (m/=> ...) is the contract form; another var of the same alias is not.
  (let [t "(ns a.b (:require [malli.core :as m]))\n(defn f [] (m/function-schema \"x\"))\n(m/=> f [:=> [:cat] :int])"]
    (is (= 1 (count (:targets (rl/analyze-source {:file "x.clj" :text t})))))))

;; =============================================================================
;; The rules (pure)
;; =============================================================================

(def ^:private t (fn [target] {:file "f.clj" :line 1 :kind :resolve :target target}))

(deftest a-dangling-target-is-a-violation
  (let [vs (rl/verdicts {:targets [(t "a.b/present") (t "a.b/missing")]
                         :allowlist {}
                         :namespaces #{'a.b}
                         :resolve? #{"a.b/present"}})]
    (is (= 1 (count vs)))
    (is (= :target/dangling (:kind (first vs))))
    (is (= "a.b/missing" (:target (first vs))))
    (is (re-find #"a\.b/missing" (rl/explain vs)))
    (is (re-find #"f\.clj:1" (rl/explain vs)))))

(deftest an-optional-cross-repo-target-is-allowlisted-with-a-reason
  (let [targets [(t "other.repo/optional") (t "a.b/missing")]
        resolve? #{"a.b/missing"}]
    (testing "a reasoned entry waives the dangling target"
      (is (empty? (rl/verdicts {:targets targets :namespaces #{'a.b}
                                :allowlist {"other.repo/optional" "addon may be absent"}
                                :resolve? resolve?}))))
    (testing "an entry without a reason is a violation"
      (is (= [:allowlist/no-reason]
             (mapv :kind (rl/verdicts {:targets targets :namespaces #{'a.b}
                                       :allowlist {"other.repo/optional" "  "}
                                       :resolve? resolve?})))))
    (testing "a same-repo target cannot be allowlisted, even with a reason"
      (let [vs (rl/verdicts {:targets [] :namespaces #{'a.b}
                             :allowlist {"a.b/missing" "because"} :resolve? resolve?})]
        (is (some #(= :allowlist/same-repo (:kind %)) vs))))
    (testing "an entry that matches no target is a violation"
      (is (some #(= :allowlist/unused (:kind %))
                (rl/verdicts {:targets [(t "a.b/missing")] :namespaces #{'a.b}
                              :allowlist {"other.repo/nowhere" "optional"}
                              :resolve? #{"a.b/missing"}}))))))

(deftest same-repo-is-by-namespace-and-by-first-segment
  (is (rl/same-repo? #{'hive-agent.config} 'hive-agent.config))
  (is (rl/same-repo? #{'hive-agent.config} 'hive-agent.other.thing))
  (is (not (rl/same-repo? #{'hive-agent.config} 'hive-mcp.agent.protocol)))
  (is (not (rl/same-repo? #{'hive-test.resolve-lint} 'hive-ttracking.bench))))

;; =============================================================================
;; The boundary (a temporary tree)
;; =============================================================================

(defn- temp-tree [files]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "rl-test" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [[rel text] files]
      (let [f (io/file root rel)]
        (io/make-parents f)
        (spit f text)))
    root))

(deftest the-gate-on-a-tree
  (let [root (temp-tree
              {"src/a/b.clj" "(ns a.b)\n(defn f [] (requiring-resolve 'clojure.core/str) (requiring-resolve 'a.b/gone))"
               "src/a/c.cljc" "(ns a.c (:require [malli.core :as m]))\n(defn g [] 1)\n(m/=> g [:=> [:cat] :int])"
               "src/a/d.cljs" "(ns a.d)\n(defn h [] (requiring-resolve 'other.repo/opt))"
               "notes.txt" "(requiring-resolve 'not.scanned/x)"})]
    (testing "the scan reads .clj, .cljc and .cljs under the roots only"
      (is (= #{"clojure.core/str" "a.b/gone" "a.c/g" "other.repo/opt"}
             (set (map :target (:targets (rl/lint {:roots [(.getPath root)]
                                                   :resolve? (constantly true)})))))))
    (testing "a target that names no var is dangling, and its kind is kept"
      (let [vs (rl/gate {:roots [(.getPath root)] :resolve? #{"clojure.core/str"}})]
        (is (= [["a.b/gone" :requiring-resolve] ["a.c/g" :contract] ["other.repo/opt" :requiring-resolve]]
               (mapv (juxt :target :kind-of-target) vs)))
        (is (every? #(= :target/dangling (:kind %)) vs))))
    (testing "the allowlist is read from a file and waives a cross-repo target"
      (let [al (io/file root "resolve_lint_allowlist.edn")]
        (spit al "{\"other.repo/opt\" \"the addon is optional by design\"}")
        (is (= ["a.b/gone" "a.c/g"]
               (mapv :target (rl/gate {:roots [(.getPath root)] :resolve? #{"clojure.core/str"}
                                       :allowlist-file (.getPath al)}))))))))

(deftest an-empty-scan-is-not-a-pass
  (let [root (temp-tree {"README.md" "nothing here"})]
    (is (= [:sources/none]
           (mapv :kind (rl/gate {:roots [(.getPath root)]}))))))

(deftest resolution-never-throws
  (testing "a var that exists"
    (is (:ok? (rl/resolve-status "clojure.core/str")))
    (is (rl/resolves? 'clojure.core/defn)))
  (testing "a namespace that loads and lacks the var"
    (let [s (rl/resolve-status "clojure.core/no-such-var-here")]
      (is (false? (:ok? s)))
      (is (= :no-var (:reason s)))))
  (testing "a namespace not on this classpath"
    (let [s (rl/resolve-status "no.such.namespace.at.all/x")]
      (is (false? (:ok? s)))
      (is (= :no-classpath (:reason s)))))
  (testing "an unqualified target cannot resolve"
    (is (= :unqualified (:reason (rl/resolve-status "str"))))))

;; =============================================================================
;; The gate over this repository
;; =============================================================================

(deftest hive-test-literal-targets-exist
  (let [{:keys [targets violations]} (rl/lint
                                      {:roots ["src"]
                                       :allowlist
                                       {"hive-ttracking.bench/bench*"
                                        "cross-repo and optional by design: hive-test.bench is the shim a consumer loads only when it declares hive-ttracking"
                                        "hive-ttracking.bench/defbench"
                                        "cross-repo and optional by design: defbench expands to a skipped test when hive-ttracking is absent"}})]
    (is (seq targets) "the gate must see hive-test's own literal targets")
    (is (empty? violations) (rl/explain violations))))
