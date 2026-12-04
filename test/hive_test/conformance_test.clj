(ns hive-test.conformance-test
  "Trace conformance over an at-most-once payment ledger: a correct
   implementation passes on exploration traces and seeded random walks; one
   that applies a repeated request id twice fails, and its returned trace fails
   again when replayed alone. A trace that is not a run of the model is the
   trace's fault, and a run that replayed nothing is not tested."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-test.conformance :as c]
            [hive-test.stateful :as sf]))

;; ── the model ──────────────────────────────────────────────────────────────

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

(def ^:private no-bounds
  "The `:bounds` of a `conform` run that dropped nothing."
  {:walk-length nil :depth nil :explored-states nil :truncated? false
   :dropped-traces 0 :dropped-steps 0})

(defn- tlc
  "A hand-written trace from the ledger's initial state."
  [& steps]
  {:init {:balance 0 :seen #{}} :steps (vec steps)})

(defn- step [command input balance seen]
  {:command command :input input :state-after {:balance balance :seen seen}})

;; ── trifecta facets of the pure parts ──────────────────────────────────────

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
               (every? (fn [p] (some #(or (= p %) (prefix? p %)) out)) in)
               (= out (filter (set out) (distinct in)))))
   :mutation true})

(defn- walk [[seed length]] (c/random-walk ledger seed length))

(hst/deftrifecta-from-schema random-walk-is-a-seeded-model-path
  walk
  {:in  [:tuple :int [:int {:min 0 :max 20}]]
   :out c/Trace
   :rel (fn [[seed length] out]
          (and (= seed (:seed out))
               (<= (count (:steps out)) length)
               (nil? (c/trace-violation ledger out))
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

(defn- conform-correct [[seed length]] (c/conform correct ledger [(walk [seed length])]))

(hst/deftrifecta-from-schema a-correct-implementation-conforms-on-every-walk
  conform-correct
  {:in  [:tuple :int [:int {:min 0 :max 20}]]
   :out c/Result
   :rel (fn [[seed length] out]
          (let [n (count (:steps (walk [seed length])))]
            (if (pos? n)
              (and (= :tested (:status out)) (= [seed] (:seeds out))
                   (= 1 (:traces out)) (= n (:steps out)))
              (= {:reason :no-steps} (:failure out)))))
   :mutation true})

(defn- conform-wrong [[seed length]] (c/conform double-apply ledger [(walk [seed length])]))

(hst/deftrifecta-from-schema a-failure-replays-alone
  conform-wrong
  {:in  [:tuple :int [:int {:min 0 :max 20}]]
   :out c/Result
   :rel (fn [[seed length] {:keys [failure] :as out}]
          (and (= [seed] (:seeds out))
               (if (= :mismatch (:reason failure))
                 (and (= failure (c/replay double-apply ledger (:trace failure)))
                      (= (walk [seed length]) (:trace failure))
                      (= seed (:seed failure)))
                 (contains? #{nil :no-steps} (:reason failure)))))
   :mutation true})

(hst/deftrifecta-from-schema as-trace-wraps-bare-steps
  c/as-trace
  {:in  c/TraceInput
   :out c/TraceInput
   :rel (fn [in out] (if (map? in) (= in out) (= {:steps in} out)))
   :mutation true})

;; ── acceptance ─────────────────────────────────────────────────────────────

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
      (is (= {:walk-length 32 :depth 20 :explored-states 12 :truncated? false
              :dropped-traces 0 :dropped-steps 0}
             (:bounds r)))
      (is (= #{} (:uncovered r)))
      (is (= {:seeds [0 1 2 3 4 5 6 7] :trials (:traces r) :steps (:steps r)
              :bounds (:bounds r) :uncovered #{}}
             (c/tested-evidence r)))))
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
      (is (= failure (c/replay double-apply ledger (:trace failure))) "replayed alone, it fails again")
      (is (= failure (:failure (c/conform double-apply ledger [(:trace failure)])))
          "the trace alone reproduces the failure")
      (is (nil? (c/tested-evidence r))))))

(deftest a-tlc-trace-carries-its-initial-state
  (let [t (tlc (step :pay {:id :r1 :amount 2} 2 #{:r1})
               (step :pay {:id :r1 :amount 2} 2 #{:r1}))]
    (is (= {:status :tested :seeds [] :traces 1 :steps 2 :bounds no-bounds :uncovered #{:refund}}
           (c/conform correct ledger [t])))
    (is (= {:reason :mismatch :step 2 :command :pay :input {:id :r1 :amount 2}
            :expected {:balance 2 :seen #{:r1}} :actual {:balance 4 :seen #{:r1}} :trace t}
           (c/replay double-apply ledger t)))))

;; ── H2: the model is mandatory; a bad trace is the trace's fault ────────────

(defn- bad [impl trace] (select-keys (:failure (c/conform impl ledger [trace])) [:reason :rule :step]))

(deftest a-trace-that-is-not-a-model-run-is-a-bad-trace
  (testing "a refund the model forbids at balance 0 (it used to pass as :tested)"
    (let [t (tlc (step :refund nil -1 #{}))
          r (c/conform correct ledger [t])]
      (is (= {:reason :bad-trace :rule :not-enabled :step 1} (bad correct t)))
      (is (= :failed (:status r)))
      (is (= {:balance 0 :seen #{}} (:model (:failure r))))
      (is (= t (:trace (:failure r))))
      (is (zero? (:traces r)) "a bad trace is not replayed")))
  (testing "a state-after that contradicts the model's :next, blamed on the trace, not the implementation"
    (is (= {:reason :bad-trace :rule :wrong-successor :step 1}
           (bad correct (tlc (step :pay {:id :r1 :amount 1} 5 #{:r1}))))))
  (testing "a command the machine does not have"
    (is (= {:reason :bad-trace :rule :unknown-command :step 2}
           (bad correct (tlc (step :pay {:id :r1 :amount 1} 1 #{:r1}) (step :steal nil 0 #{:r1}))))))
  (testing "an initial state other than the machine's, and a trace with no :init"
    (is (= {:reason :bad-trace :rule :wrong-init :step 0}
           (bad correct {:init {:balance 1 :seen #{}} :steps []})))
    (is (= {:reason :bad-trace :rule :wrong-init :step 0}
           (bad correct [(step :pay {:id :r1 :amount 1} 1 #{:r1})])))))

(deftest the-implementations-initial-state-is-always-compared
  (let [rich (assoc correct :init (fn [] {:cents 700 :log []}))]
    (is (= {:reason :mismatch :step 0 :expected {:balance 0 :seen #{}}
            :actual {:balance 7 :seen #{}} :trace (tlc)}
           (c/replay rich ledger (tlc))))))

;; ── H3: nothing replayed is not tested ─────────────────────────────────────

(def ^:private empty-machine {:init (fn [] 0) :commands {}})
(def ^:private id-impl {:init (fn [] 0) :commands {} :abstract identity})

(deftest nothing-replayed-is-not-tested
  (testing "no traces"
    (is (= {:status :failed :seeds [] :traces 0 :steps 0 :bounds no-bounds
            :uncovered #{:pay :refund} :failure {:reason :no-traces}}
           (c/conform correct ledger []))))
  (testing "walks of length 0: traces, but not one command"
    (let [r (c/check correct ledger {:explore false :walk-length 0})]
      (is (= :failed (:status r)))
      (is (= {:reason :no-steps} (:failure r)))
      (is (= 8 (:traces r)))
      (is (nil? (c/tested-evidence r)))))
  (testing "a machine with no commands"
    (is (= {:reason :no-steps} (:failure (c/check id-impl empty-machine)))))
  (testing "a single trace of no steps"
    (is (= {:reason :no-steps} (:failure (c/conform correct ledger [(tlc)]))))))

(deftest tested-evidence-refuses-what-is-not-established
  (let [tested (c/check correct ledger {:explore false :seeds [3]})]
    (is (some? (c/tested-evidence tested)))
    (doseq [r [(assoc tested :status :failed) (assoc tested :steps 0)
               (assoc tested :traces 0)]]
      (is (nil? (c/tested-evidence r)) (pr-str (dissoc r :bounds))))))

;; ── M1: the result says what it covered ────────────────────────────────────

(deftest the-result-names-its-bounds-and-uncovered-commands
  (testing "a truncated exploration is reported, not failed"
    (let [r (c/check correct ledger {:explore {:max-depth 2} :seeds []})]
      (is (= :tested (:status r)))
      (is (= {:walk-length nil :depth 2 :explored-states 10 :truncated? true
              :dropped-traces 0 :dropped-steps 0}
             (:bounds r)))
      (is (= (:bounds r) (:bounds (c/tested-evidence r))))))
  (testing "a command no step exercised is reported, not failed"
    (let [r (c/conform correct ledger [(tlc (step :pay {:id :r1 :amount 1} 1 #{:r1}))])]
      (is (= :tested (:status r)))
      (is (= #{:refund} (:uncovered r)))
      (is (re-find #"UNCOVERED #\{:refund\}" (c/report-str r))))))

;; ── M2: a seed reproduces only a pure model ────────────────────────────────

(def ^:private impure
  "Its :args draw a fresh random payment each time they are asked."
  (assoc-in ledger [:commands :pay :args]
            (fn [_] [{:id (rand-nth [:r1 :r2 :r3 :r4 :r5]) :amount (inc (rand-int 50))}])))

(deftest nondeterministic-args-fail-naming-the-seed
  (let [r (c/check correct impure {:explore false :seeds [5 6]})]
    (is (= :failed (:status r)))
    (is (= :nondeterministic-trace (:reason (:failure r))))
    (is (= 5 (:seed (:failure r))))
    (is (zero? (:traces r)))))

;; ── M3: errors keep the class and the cause chain ──────────────────────────

(deftest failures-name-their-cause
  (testing "a command that throws keeps class, message, data and causes"
    (let [boom (assoc-in correct [:commands :refund]
                         (fn [_ _] (throw (ex-info "boom" {:x 1} (NullPointerException. "inner")))))
          t    (c/path->trace ledger [[:pay {:id :r1 :amount 1}] [:refund nil]])]
      (is (= {:reason :error :step 2 :command :refund :input nil
              :expected {:balance 0 :seen #{:r1}} :trace t
              :error {:class "clojure.lang.ExceptionInfo" :message "boom" :data {:x 1}
                      :causes [{:class "java.lang.NullPointerException" :message "inner"}]}}
             (c/replay boom ledger t)))))
  (testing "a bare host exception still names its class"
    (let [npe (assoc-in correct [:commands :refund] (fn [_ _] (throw (NullPointerException.))))
          t   (c/path->trace ledger [[:pay {:id :r1 :amount 1}] [:refund nil]])]
      (is (= {:class "java.lang.NullPointerException" :message nil :data nil :causes []}
             (:error (c/replay npe ledger t))))))
  (testing "a command the implementation lacks"
    (is (= {:missing-command :refund}
           (:error (c/replay (update correct :commands dissoc :refund) ledger
                             (c/path->trace ledger [[:pay {:id :r1 :amount 1}] [:refund nil]])))))))

;; ── M4: caps cut the work visibly ──────────────────────────────────────────

(deftest caps-are-reported-never-silent
  (let [full (c/check correct ledger)]
    (testing ":max-traces"
      (let [r (c/check correct ledger {:max-traces 3})]
        (is (= :tested (:status r)))
        (is (= 3 (:traces r)))
        (is (true? (:truncated? (:bounds r))))
        (is (= (- (:traces full) 3) (:dropped-traces (:bounds r))))
        (is (= (:steps full) (+ (:steps r) (:dropped-steps (:bounds r)))))))
    (testing ":max-steps"
      (let [r (c/check correct ledger {:max-steps 10})]
        (is (<= (:steps r) 10))
        (is (pos? (:dropped-traces (:bounds r))))
        (is (= (:steps full) (+ (:steps r) (:dropped-steps (:bounds r)))))))
    (testing "conform caps too"
      (is (= {:dropped-traces 1 :dropped-steps 1 :truncated? true}
             (select-keys (:bounds (c/conform correct ledger
                                              [(tlc (step :pay {:id :r1 :amount 1} 1 #{:r1}))
                                               (tlc (step :pay {:id :r2 :amount 1} 1 #{:r2}))]
                                              {:max-traces 1}))
                          [:dropped-traces :dropped-steps :truncated?]))))))

(deftest maximal-paths-is-linear-on-a-long-chain
  (let [paths (vec (for [n (range 1 801)] (vec (repeat n [:s nil]))))
        start (System/nanoTime)
        out   (c/maximal-paths paths)
        ms    (quot (- (System/nanoTime) start) 1000000)]
    (is (= [(peek paths)] out))
    (is (< ms 20000) (str "maximal-paths took " ms " ms"))))

;; ── the vocabulary is closed ───────────────────────────────────────────────

(deftest reasons-and-rules-are-closed-keyword-sets
  (is (= #{:mismatch :error :bad-trace :no-traces :no-steps :nondeterministic-trace} c/reasons))
  (is (= #{:wrong-init :unknown-command :not-enabled :wrong-successor} c/rules))
  (doseq [r [(c/check double-apply ledger) (c/conform correct ledger [])
             (c/conform correct ledger [(tlc (step :refund nil -1 #{}))])
             (c/check correct impure {:explore false})]]
    (is (contains? c/reasons (:reason (:failure r))))
    (is (every? #(contains? c/rules %) (keep :rule [(:failure r)])))))

(deftest report-str-names-the-replay
  (is (re-find #"^tested: 1 traces" (c/report-str (c/conform correct ledger [(walk [0 3])]))))
  (is (re-find #"replay: \{" (c/report-str (c/check double-apply ledger)))))

;; ── generated tests ────────────────────────────────────────────────────────

(c/defconformance ledger-conforms correct ledger {:seeds [21 22]})

(def ^:private generated
  (c/deftraces ledger-trace correct ledger (mapv #(walk [% 6]) [0 1 2])))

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
