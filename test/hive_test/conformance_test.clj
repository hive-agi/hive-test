(ns hive-test.conformance-test
  "Trace conformance over an at-most-once payment ledger: a correct
   implementation passes on exploration traces and seeded random walks; one
   that applies a repeated request id twice fails, and its returned trace fails
   again when replayed alone."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-test.conformance :as c]
            [hive-test.stateful :as sf]))

;; ── the model ───────────────────────────────────────────────────────────────

(defn- pay [m {:keys [id amount]}]
  (if (contains? (:seen m) id)
    m
    (-> m (update :balance + amount) (update :seen conj id))))

(def ledger
  "Payments carry a request id; a repeated id is applied once."
  {:init       (fn [] {:balance 0 :seen #{}})
   :commands   {:pay    {:args (fn [_] (for [id [:r1 :r2] amount [1 2]] {:id id :amount amount}))
                         :next pay}
                :refund {:args (fn [_] [nil])
                         :pre  (fn [m _] (pos? (:balance m)))
                         :next (fn [m _] (update m :balance dec))}}
   :invariants {:non-negative #(<= 0 (:balance %))}})

;; ── implementations: another representation, tied by `:abstract` ────────────

(defn- impl-pay [s {:keys [id amount]}]
  (if (some #{id} (:log s))
    s
    (-> s (update :cents + (* 100 amount)) (update :log conj id))))

(def correct
  {:init     (fn [] {:cents 0 :log []})
   :commands {:pay    impl-pay
              :refund (fn [s _] (update s :cents - 100))}
   :abstract (fn [s] {:balance (quot (:cents s) 100) :seen (set (:log s))})})

(def double-apply
  "Applies every payment, a repeated request id included."
  (assoc-in correct [:commands :pay]
            (fn [s {:keys [id amount]}]
              (-> s (update :cents + (* 100 amount)) (update :log conj id)))))

;; ── trifecta facets of the pure parts ───────────────────────────────────────

(def ^:private SmallPath [:vector {:max 4} [:tuple [:enum :a :b] [:enum 1 2]]])

(defn- prefix? [p q] (and (< (count p) (count q)) (= p (subvec q 0 (count p)))))

(hst/deftrifecta-from-schema maximal-paths-keeps-only-the-unextended
  c/maximal-paths
  {:in  [:vector {:max 6} SmallPath]
   :out [:vector SmallPath]
   :rel (fn [in out]
          (and (every? (set in) out)
               (= (count out) (count (distinct out)))
               (not-any? (fn [p] (some #(prefix? p %) out)) out)
               (every? (fn [p] (some #(or (= p %) (prefix? p %)) out)) in)))
   :mutation true})

(defn- walk [[seed length]] (c/random-walk ledger seed length))

(defn- consistent?
  "Every step's state is the model's `:next` of the previous state."
  [machine {:keys [init steps]}]
  (= (map :state-after steps)
     (rest (reductions (fn [m {:keys [command input]}]
                         ((get-in machine [:commands command :next]) m input))
                       init steps))))

(hst/deftrifecta-from-schema random-walk-is-a-seeded-model-path
  walk
  {:in  [:tuple :int [:int {:min 0 :max 20}]]
   :out c/Trace
   :rel (fn [[seed length] out]
          (and (= seed (:seed out))
               (<= (count (:steps out)) length)
               (consistent? ledger out)
               (= out (c/random-walk ledger seed length))))
   :mutation true})

(defn- rebuilt [[seed length]]
  (let [t (walk [seed length])]
    (c/path->trace ledger (mapv (juxt :command :input) (:steps t)))))

(hst/deftrifecta-from-schema path->trace-rebuilds-a-walk
  rebuilt
  {:in  [:tuple :int [:int {:min 0 :max 20}]]
   :out c/Trace
   :rel (fn [in out] (= out (dissoc (walk in) :seed)))
   :mutation true})

(defn- conform-correct [[seed length]] (c/conform correct [(walk [seed length])]))

(hst/deftrifecta-from-schema a-correct-implementation-conforms-on-every-walk
  conform-correct
  {:in  [:tuple :int [:int {:min 0 :max 20}]]
   :out c/Result
   :rel (fn [[seed length] out]
          (= out {:status :tested :seeds [seed] :traces 1
                  :steps (count (:steps (walk [seed length])))}))
   :mutation true})

(defn- conform-wrong [[seed length]] (c/conform double-apply [(walk [seed length])]))

(hst/deftrifecta-from-schema a-failure-replays-alone
  conform-wrong
  {:in  [:tuple :int [:int {:min 0 :max 20}]]
   :out c/Result
   :rel (fn [[seed length] {:keys [status failure] :as out}]
          (and (= [seed] (:seeds out))
               (= (:trace failure (walk [seed length])) (walk [seed length]))
               (if (= :failed status)
                 (and (= failure (c/replay double-apply (:trace failure)))
                      (= seed (:seed failure)))
                 (nil? failure))))
   :mutation true})

(hst/deftrifecta-from-schema as-trace-wraps-bare-steps
  c/as-trace
  {:in  c/TraceInput
   :out c/Trace
   :rel (fn [in out] (if (map? in) (= in out) (= {:steps in} out)))
   :mutation true})

;; ── acceptance ──────────────────────────────────────────────────────────────

(deftest exploration-traces-cover-every-transition
  (let [g     (sf/explore ledger {})
        edges (set (for [[from outs] (:edges g) [id input to] outs] [from id input to]))
        seen  (set (for [t (c/exploration-traces ledger {})
                         [m {:keys [command input state-after]}]
                         (map vector (cons (:init t) (map :state-after (:steps t))) (:steps t))]
                     [m command input state-after]))]
    (is (seq edges))
    (is (= edges seen))))

(deftest the-correct-implementation-passes
  (testing "on exploration traces and on seeded walks"
    (let [r (c/check correct ledger)]
      (is (= :tested (:status r)) (c/report-str r))
      (is (= [0 1 2 3 4 5 6 7] (:seeds r)))
      (is (< 8 (:traces r)))
      (is (= {:seeds [0 1 2 3 4 5 6 7] :trials (:traces r)} (c/tested-evidence r)))))
  (testing "on seeded walks alone"
    (is (= :tested (:status (c/check correct ledger {:explore false :seeds [11 12 13]}))))))

(deftest the-double-apply-implementation-fails-replayably
  (doseq [opts [{} {:explore false}]]
    (let [{:keys [status failure] :as r} (c/check double-apply ledger opts)]
      (is (= :failed status))
      (is (= :mismatch (:reason failure)))
      (is (= :pay (:command failure)))
      (is (= (:expected failure) (pay (:expected failure) (:input failure)))
          "the failing step repeats a request id the model ignores")
      (is (= failure (c/replay double-apply (:trace failure))) "replayed alone, it fails again")
      (is (= failure (:failure (c/conform double-apply [(:trace failure)])))
          "the trace alone reproduces the failure")
      (is (nil? (c/tested-evidence r))))))

(deftest a-tlc-trace-is-plain-steps
  (let [tlc [{:command :pay :input {:id :r1 :amount 2} :state-after {:balance 2 :seen #{:r1}}}
             {:command :pay :input {:id :r1 :amount 2} :state-after {:balance 2 :seen #{:r1}}}]]
    (is (= {:status :tested :seeds [] :traces 1 :steps 2} (c/conform correct [tlc])))
    (is (= {:reason :mismatch :step 2 :command :pay :input {:id :r1 :amount 2}
            :expected {:balance 2 :seen #{:r1}} :actual {:balance 4 :seen #{:r1}}
            :trace {:steps tlc}}
           (c/replay double-apply tlc)))))

(deftest failures-name-their-cause
  (testing "an initial state that does not abstract to the trace's"
    (is (= {:reason :mismatch :step 0 :expected {:balance 1 :seen #{}}
            :actual {:balance 0 :seen #{}} :trace {:init {:balance 1 :seen #{}} :steps []}}
           (c/replay correct {:init {:balance 1 :seen #{}} :steps []}))))
  (testing "a command that throws"
    (let [boom (assoc-in correct [:commands :refund] (fn [_ _] (throw (ex-info "boom" {:x 1}))))
          t    (c/path->trace ledger [[:pay {:id :r1 :amount 1}] [:refund nil]])]
      (is (= {:reason :error :step 2 :command :refund :input nil
              :expected {:balance 0 :seen #{:r1}} :error {:message "boom" :data {:x 1}} :trace t}
             (c/replay boom t)))))
  (testing "a command the implementation lacks"
    (is (= {:missing-command :refund}
           (:error (c/replay (update correct :commands dissoc :refund)
                             (c/path->trace ledger [[:pay {:id :r1 :amount 1}] [:refund nil]]))))))
  (testing "no traces at all is not a pass"
    (is (= {:status :failed :seeds [] :traces 0 :steps 0 :failure {:reason :no-traces}}
           (c/conform correct [])))))

(deftest report-str-names-the-replay
  (is (re-find #"^tested: 1 traces" (c/report-str (c/conform correct [(walk [0 3])]))))
  (is (re-find #"replay: \{" (c/report-str (c/check double-apply ledger)))))

;; ── generated tests ─────────────────────────────────────────────────────────

(c/defconformance ledger-conforms correct ledger {:seeds [21 22]})

(def ^:private generated
  (c/deftraces ledger-trace correct (mapv #(walk [% 6]) [0 1 2])))

(deftest deftraces-defines-one-test-per-trace
  (is (= '[ledger-trace-trace-0 ledger-trace-trace-1 ledger-trace-trace-2]
         (mapv #(:name (meta %)) generated)))
  (is (every? #(:test (meta %)) generated))
  (is (= :tested (:status (@(first generated))))))

(def ^:private two-way
  "Two commands, both always enabled: a fair walk starts with either."
  {:init     (fn [] 0)
   :commands {:a {:next (fn [m _] (+ m 1))}
              :b {:next (fn [m _] (+ m 10))}}})

(deftest walks-do-not-all-start-with-the-same-command
  (testing "the default seeds 0..7 reach more than one first command"
    (is (< 1 (count (set (map #(:command (first (:steps (c/random-walk two-way % 4))))
                              (range 8))))))))

(deftest trace-cases-are-numbered
  (is (= [["trace-0" {:steps []}] ["trace-1" {:steps [] :seed 4}]]
         (c/trace-cases [{:steps []} {:steps [] :seed 4}]))))
