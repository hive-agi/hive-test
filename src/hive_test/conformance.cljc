(ns hive-test.conformance
  "Trace conformance: replay model traces on an implementation and compare,
   after every step, the implementation's abstracted state with the model's.

   A TRACE is plain data, from hive-test.stateful exploration, a seeded random
   walk, or a parsed TLC trace:

     {:init  model-state                       ; optional: checked when present
      :seed  n                                 ; optional: the walk's seed
      :steps [{:command id :input x :state-after model-state} ...]}

   An IMPLEMENTATION is plain data too:

     {:init     (fn [] impl-state)
      :commands {id (fn [impl-state input] impl-state')}
      :abstract (fn [impl-state] model-state)}

   A RESULT is data a caller can record as evidence:

     {:status :tested | :failed
      :seeds [n ...] :traces n :steps n
      :failure {:reason :mismatch | :error | :no-traces
                :trace trace :seed n :step k :command id :input x
                :expected model-state :actual model-state :error {...}}}

   `:step` 0 is the initial state; step k is the state after the k-th command.
   Replaying `(:trace failure)` alone fails again at the same step."
  #?(:cljs (:require-macros [hive-test.conformance]))
  (:require [hive-test.contract :as mc]
            [hive-test.stateful :as sf]
            [hive-test.tcheck.random :as rng]))

;; ── traces from a model ─────────────────────────────────────────────────────

(defn- model-step
  "The trace step of command `[id input]` from `model` in `machine`."
  [machine model [id input]]
  {:command id :input input
   :state-after ((get-in machine [:commands id :next]) model input)})

(defn path->trace
  "The trace of command path `[[id input] ...]` from `machine`'s initial state."
  [machine path]
  (let [init ((:init machine))]
    {:init  init
     :steps (->> path
                 (reductions (fn [step cmd] (model-step machine (:state-after step) cmd))
                             {:state-after init})
                 rest
                 vec)}))

(defn- proper-prefixes [path]
  (map #(subvec path 0 %) (range (count path))))

(defn maximal-paths
  "The distinct paths of `paths` that are no proper prefix of another one."
  [paths]
  (let [prefixes (into #{} (mapcat proper-prefixes) paths)]
    (into [] (comp (remove prefixes) (distinct)) paths)))

(defn edge-paths
  "One path per edge of an explored `graph`: the shortest path to the edge's
   source followed by the edge's command."
  [graph]
  (vec (for [[from outs] (:edges graph)
             [id input _] outs]
         (conj (sf/path-to graph from) [id input]))))

(defn exploration-traces
  "Traces covering every transition `sf/explore` finds within `opts`; a trace
   that is a prefix of another is dropped."
  [machine opts]
  (mapv #(path->trace machine %)
        (maximal-paths (edge-paths (sf/explore machine opts)))))

(defn- pick
  "An index below `n` from the high bits of `r`, with the rng that follows."
  [r n]
  [(mod (quot (rng/value r) 65536) n) (rng/next-rng r)])

(defn- walk-step
  "The next `[steps r]` of a walk: one enabled command chosen by `r`, or nil
   when none is enabled."
  [machine [steps r]]
  (let [model (:state-after (peek steps))
        succ  (vec (sf/enabled machine model))]
    (when (seq succ)
      (let [[i r'] (pick r (count succ))
            [id input model'] (succ i)]
        [(conj steps {:command id :input input :state-after model'}) r']))))

(defn random-walk
  "A trace of at most `length` commands of `machine`, each chosen uniformly
   among the enabled ones by an rng seeded with `seed`; stops early at a
   state where nothing is enabled. Equal arguments give equal traces."
  [machine seed length]
  (let [init  ((:init machine))
        walks (iterate #(some->> % (walk-step machine))
                       [[{:state-after init}] (rng/next-rng (rng/make-rng seed))])
        steps (first (last (take-while some? (take (inc length) walks))))]
    {:init init :seed seed :steps (subvec steps 1)}))

;; ── replay ──────────────────────────────────────────────────────────────────

(defn as-trace
  "`trace` as a trace map: a bare vector of steps (a parsed TLC trace) becomes
   `{:steps steps}`; a map is returned unchanged."
  [trace]
  (if (map? trace) trace {:steps (vec trace)}))

(defn- error-data [e]
  {:message (ex-message e) :data (ex-data e)})

(defn- attempt
  "`{:value (apply f args)}`, or `{:error ...}` when it throws."
  [f & args]
  (try {:value (apply f args)}
       (catch #?(:clj Throwable :cljs :default :default Exception) e
         {:error (error-data e)})))

(defn- advance
  "Run `step`'s command of `impl` on `state`, as an `attempt` outcome."
  [impl state {:keys [command input]}]
  (if-let [f (get-in impl [:commands command])]
    (attempt f state input)
    {:error {:missing-command command}}))

(defn- verdict
  "nil when `outcome` abstracts to `expected`; else the failure at step `k`."
  [impl k expected outcome]
  (let [seen (if (:error outcome) outcome (attempt (:abstract impl) (:value outcome)))]
    (cond
      (:error seen)                 {:reason :error :step k :expected expected :error (:error seen)}
      (not= expected (:value seen)) {:reason :mismatch :step k :expected expected :actual (:value seen)})))

(defn- replay-step [impl acc [k step]]
  (let [out (advance impl (:state acc) step)]
    (if-let [f (verdict impl (inc k) (:state-after step) out)]
      (reduced {:failure (merge f (select-keys step [:command :input]))})
      {:state (:value out)})))

(defn- start
  "The implementation's initial state as `{:state s}`, or `{:failure f}`."
  [impl trace]
  (let [out (attempt (:init impl))]
    (if-let [f (if (contains? trace :init)
                 (verdict impl 0 (:init trace) out)
                 (when (:error out) {:reason :error :step 0 :error (:error out)}))]
      {:failure f}
      {:state (:value out)})))

(defn replay
  "Replay `trace` on `impl`. nil when every abstracted state equals the
   trace's; else the first failure, carrying the trace and its seed."
  [impl trace-input]
  (let [trace (as-trace trace-input)
        init  (start impl trace)
        end  (if (:failure init)
               init
               (reduce #(replay-step impl %1 %2) init (map-indexed vector (:steps trace))))]
    (when-let [f (:failure end)]
      (cond-> (assoc f :trace trace)
        (contains? trace :seed) (assoc :seed (:seed trace))))))

;; ── results ─────────────────────────────────────────────────────────────────

(defn- seeds-of [traces]
  (into [] (comp (keep :seed) (distinct)) traces))

(defn- steps-run
  "Steps replayed: every passing trace whole, the failing one up to its
   failing step."
  [passed failure]
  (+ (reduce + (map #(count (:steps %)) passed)) (or (:step failure) 0)))

(defn- summary
  "The result over `passed` traces and the first `failure` (or nil)."
  [passed failure]
  (let [replayed (cond-> (vec passed) (:trace failure) (conj (:trace failure)))]
    (cond-> {:status (if failure :failed :tested)
             :seeds  (seeds-of replayed)
             :traces (count replayed)
             :steps  (steps-run passed failure)}
      failure (assoc :failure failure))))

(defn conform
  "Replay `traces` on `impl` in order, stopping at the first failure.
   `:seeds` and `:traces` count the traces actually replayed. An empty
   `traces` fails with `:reason :no-traces`: nothing was tested."
  [impl traces]
  (let [rows             (map (fn [t] [t (replay impl t)]) (map as-trace traces))
        [passed failing] (split-with (comp nil? second) rows)]
    (summary (map first passed)
             (or (second (first failing))
                 (when (empty? traces) {:reason :no-traces})))))

(def default-opts
  "Trace sources of `traces`: exhaustive exploration within `:explore` (false
   skips it) and one random walk of `:walk-length` per seed of `:seeds`."
  {:explore {} :seeds [0 1 2 3 4 5 6 7] :walk-length 32})

(defn traces
  "Exploration traces, then one random walk per seed, of `machine` under
   `opts` merged over `default-opts`."
  [machine opts]
  (let [{:keys [explore seeds walk-length]} (merge default-opts opts)]
    (into (if explore (exploration-traces machine explore) [])
          (map #(random-walk machine % walk-length))
          seeds)))

(defn check
  "Conformance of `impl` to `machine` over `(traces machine opts)`."
  [impl machine & [opts]]
  (conform impl (traces machine opts)))

(defn tested-evidence
  "The `{:seeds :trials}` an evidence bundle records for a `:tested` result
   with seeds, else nil. `:trials` is the number of traces replayed."
  [{:keys [status seeds traces]}]
  (when (and (= :tested status) (seq seeds) (pos? traces))
    {:seeds seeds :trials traces}))

(defn report-str
  "One-line summary of a conformance result, with the failure to replay."
  [{:keys [status traces steps seeds failure]}]
  (str (name status) ": " traces " traces, " steps " steps, seeds " (pr-str seeds)
       (when failure
         (str "\nFAILED " (pr-str (dissoc failure :trace))
              "\nreplay: " (pr-str (:trace failure))))))

;; ── contracts ───────────────────────────────────────────────────────────────
;; `mc/=>` registers each only when malli is on the classpath.

(def Step
  "One command of a trace and the model state after it."
  [:map [:command :any] [:input :any] [:state-after :any]])

(def Trace
  [:map [:init {:optional true} :any] [:seed {:optional true} :int]
   [:steps [:vector Step]]])

(def TraceInput
  "A trace map, or a bare vector of steps."
  [:or Trace [:vector Step]])

(def Impl
  "An implementation under test, as plain functions."
  [:map [:init ifn?] [:commands [:map-of :any ifn?]] [:abstract ifn?]])

(def Failure
  [:map [:reason [:enum :mismatch :error :no-traces]]
   [:step {:optional true} [:int {:min 0}]]
   [:trace {:optional true} Trace]
   [:seed {:optional true} :int]
   [:command {:optional true} :any] [:input {:optional true} :any]
   [:expected {:optional true} :any] [:actual {:optional true} :any]
   [:error {:optional true} :map]])

(def Result
  [:map [:status [:enum :tested :failed]] [:seeds [:vector :int]]
   [:traces [:int {:min 0}]] [:steps [:int {:min 0}]]
   [:failure {:optional true} Failure]])

(def Path [:vector [:tuple :any :any]])

(def Opts
  [:maybe [:map [:explore {:optional true} [:or [:= false] :map]]
           [:seeds {:optional true} [:vector :int]]
           [:walk-length {:optional true} [:int {:min 0}]]]])

(mc/=> path->trace        [:=> [:cat sf/Machine Path] Trace])
(mc/=> maximal-paths      [:=> [:cat [:sequential Path]] [:vector Path]])
(mc/=> edge-paths         [:=> [:cat sf/Graph] [:vector Path]])
(mc/=> exploration-traces [:=> [:cat sf/Machine sf/ExploreOpts] [:vector Trace]])
(mc/=> random-walk        [:=> [:cat sf/Machine :int [:int {:min 0}]] Trace])
(mc/=> as-trace           [:=> [:cat TraceInput] Trace])
(mc/=> replay             [:=> [:cat Impl TraceInput] [:maybe Failure]])
(mc/=> conform            [:=> [:cat Impl [:sequential TraceInput]] Result])
(mc/=> traces             [:=> [:cat sf/Machine Opts] [:vector Trace]])
(mc/=> check              [:=> [:cat Impl sf/Machine [:? Opts]] Result])
(mc/=> tested-evidence    [:=> [:cat Result] [:maybe [:map [:seeds [:vector :int]] [:trials pos-int?]]]])
(mc/=> report-str         [:=> [:cat Result] :string])

;; ── test generation ─────────────────────────────────────────────────────────

(defn trace-cases
  "One test case per trace: `[[suffix trace] ...]`, suffix `trace-<i>`."
  [traces]
  (vec (map-indexed (fn [i t] [(str "trace-" i) t]) traces)))

(mc/=> trace-cases [:=> [:cat [:sequential Trace]] [:vector [:tuple :string Trace]]])

#?(:clj
   (defmacro defconformance
     "Emit a deftest asserting `impl` conforms to `machine` over
      `(traces machine opts)`; the failure message is `report-str`."
     [name impl machine & [opts]]
     (let [deftest-sym (if (:ns &env) 'cljs.test/deftest 'clojure.test/deftest)
           is-sym      (if (:ns &env) 'cljs.test/is 'clojure.test/is)]
       `(~deftest-sym ~name
         (let [r# (check ~impl ~machine ~(or opts {}))]
           (~is-sym (= :tested (:status r#)) (report-str r#)))))))

#?(:clj
   (defn intern-trace-tests!
     "Intern in `ns` one test var `<base>-<suffix>` per `trace-cases` of
      `traces`; each asserts `impl` conforms on that trace alone. Returns the
      interned vars."
     [ns base impl traces]
     (require 'clojure.test)
     (let [is* (fn [r] ((resolve 'clojure.test/do-report)
                        {:type (if (= :tested (:status r)) :pass :fail)
                         :message (report-str r)
                         :expected :tested :actual (:status r)}))]
       (mapv (fn [[suffix t]]
               (intern ns (with-meta (symbol (str base "-" suffix))
                            {:test #(is* (conform impl [t]))})
                       (fn [] (conform impl [t]))))
             (trace-cases traces)))))

#?(:clj (mc/=> intern-trace-tests! [:=> [:cat :any :symbol Impl [:sequential Trace]] [:vector :any]]))

#?(:clj
   (defmacro deftraces
     "Define one test per trace of `traces` (a form evaluated at load):
      `<name>-trace-0`, `<name>-trace-1`, ... in the current namespace. JVM only."
     [name impl traces]
     `(intern-trace-tests! *ns* '~name ~impl ~traces)))
