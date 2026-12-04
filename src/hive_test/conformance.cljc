(ns hive-test.conformance
  "Trace conformance: replay model traces on an implementation and compare,
   after every step, the implementation's abstracted state with the model's.

   The MODEL is a hive-test.stateful Machine and it is mandatory. Every trace
   is checked against it before anything is replayed: its :init is the
   machine's initial state, each step's command exists, its :pre holds in the
   model state reached so far, and its :state-after is the model's :next. A
   trace that fails this is the trace's fault (`:bad-trace`, with a `:rule`);
   only model-valid traces are replayed, so `:mismatch` and `:error` are the
   implementation's fault.

   A TRACE is plain data, from exploration, a seeded random walk, or a parsed
   TLC trace (whose first state is the :init):

     {:init  model-state                       ; required
      :seed  n                                 ; optional: the walk's seed
      :steps [{:command id :input x :state-after model-state} ...]}

   An IMPLEMENTATION is plain data too:

     {:init     (fn [] impl-state)
      :commands {id (fn [impl-state input] impl-state')}
      :abstract (fn [impl-state] model-state)}

   `:abstract` decides what can be seen: states are compared with clojure `=`
   on what it returns, so normalise numbers and collections there.

   A RESULT (`Result`) says what was replayed and within which `:bounds`, and
   which commands no replayed step exercised (`:uncovered`). `:tested` means
   no mismatch on these traces within these bounds, nothing more. Failure
   reasons and bad-trace rules are closed sets: `reasons`, `rules`.

   `:step` 0 is the initial state; step k is the state after the k-th command.
   Replaying `(:trace failure)` alone fails again at the same step."
  #?(:cljs (:require-macros [hive-test.conformance]))
  (:require [hive-test.contract :as mc]
            [hive-test.stateful :as sf]
            [hive-test.tcheck.random :as rng]))

;; ── vocabulary ─────────────────────────────────────────────────────────────

(def reasons
  "Every `:reason` a Failure carries. Closed, and free of run ids, times and
   random values, so a consumer may key a finding on (subject, reason).
     :mismatch               the implementation's abstracted state differs from the model's
     :error                  the implementation or its :abstract threw, or lacks the command
     :bad-trace              the trace is not a run of the model; `:rule` says how
     :no-traces              no trace was replayed
     :no-steps               traces were replayed, but not one command
     :nondeterministic-trace one seed gave two different walks: the model's :args are impure"
  #{:mismatch :error :bad-trace :no-traces :no-steps :nondeterministic-trace})

(def rules
  "Every `:rule` of a `:bad-trace` failure. Closed.
     :wrong-init      the trace's :init is not the machine's initial state
     :unknown-command the step's command is not a command of the machine
     :not-enabled     the command's :pre is false in the model state reached so far
     :wrong-successor the step's :state-after is not the model's :next"
  #{:wrong-init :unknown-command :not-enabled :wrong-successor})

;; ── traces from a model ────────────────────────────────────────────────────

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

(defn- trie-insert
  "`trie` (nested maps keyed by path elements) with `path` added. Iterative,
   so a deep path cannot overflow the stack."
  [trie path]
  (let [nodes (vec (reductions (fn [node k] (get node k {})) trie path))]
    (reduce (fn [child i] (assoc (nodes i) (path i) child))
            (peek nodes)
            (range (dec (count path)) -1 -1))))

(defn- trie-leaf?
  "True when no path of `trie` extends `path`."
  [trie path]
  (empty? (reduce get trie path)))

(defn maximal-paths
  "The distinct paths of `paths` that are no proper prefix of another one, in
   their first order. Linear in the total length of `paths`."
  [paths]
  (let [trie (reduce trie-insert {} (map vec paths))]
    (into [] (comp (map vec) (filter #(trie-leaf? trie %)) (distinct)) paths)))

(defn edge-paths
  "One path per edge of an explored `graph`: the shortest path to the edge's
   source followed by the edge's command."
  [graph]
  (vec (for [[from outs] (:edges graph)
             [id input _] outs]
         (conj (sf/path-to graph from) [id input]))))

(defn- graph-traces
  "Traces covering every edge of `graph`, a trace that is a prefix of another
   dropped."
  [machine graph]
  (mapv #(path->trace machine %) (maximal-paths (edge-paths graph))))

(defn exploration-traces
  "Traces covering every transition `sf/explore` finds within `opts`; a trace
   that is a prefix of another is dropped."
  [machine opts]
  (graph-traces machine (sf/explore machine opts)))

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
   state where nothing is enabled. Equal arguments give equal traces only
   when the machine's :args, :pre and :next are pure: a seed reproduces a
   walk of a pure model, nothing more (`check` verifies it per seed)."
  [machine seed length]
  (let [init  ((:init machine))
        walks (iterate #(some->> % (walk-step machine))
                       [[{:state-after init}] (rng/next-rng (rng/make-rng seed))])
        steps (first (last (take-while some? (take (inc length) walks))))]
    {:init init :seed seed :steps (subvec steps 1)}))

;; ── the trace against the model ────────────────────────────────────────────

(defn as-trace
  "`trace` as a trace map: a bare vector of steps (a parsed TLC trace) becomes
   `{:steps steps}`, which has no :init and is therefore a bad trace; a map is
   returned unchanged."
  [trace]
  (if (map? trace) trace {:steps (vec trace)}))

(defn- bad-trace
  "The `:bad-trace` failure of `rule` at step `k`, with extra facts `more`."
  [rule k more]
  (merge {:reason :bad-trace :rule rule :step k} more))

(defn- step-violation
  "nil when `step` is a model step from `model`; else its bad-trace failure at
   step `k` (1-based)."
  [machine model k {:keys [command input state-after]}]
  (let [{:keys [pre next] :as cmd} (get-in machine [:commands command])
        at {:command command :input input}]
    (cond
      (nil? cmd)                        (bad-trace :unknown-command k at)
      (and pre (not (pre model input))) (bad-trace :not-enabled k (assoc at :model model))
      :else (let [expected (next model input)]
              (when (not= expected state-after)
                (bad-trace :wrong-successor k
                           (assoc at :expected expected :actual state-after)))))))

(defn- init-violation
  "nil when `trace`'s :init is `machine`'s initial state; else the failure."
  [machine trace]
  (let [expected ((:init machine))]
    (when-not (and (contains? trace :init) (= expected (:init trace)))
      (bad-trace :wrong-init 0 {:expected expected :actual (:init trace)}))))

(defn- steps-violation
  "The first step of `trace` that is not a model step, as a failure, or nil."
  [machine trace]
  (:failure (reduce (fn [{:keys [model]} [k step]]
                      (if-let [f (step-violation machine model (inc k) step)]
                        (reduced {:failure f})
                        {:model (:state-after step)}))
                    {:model (:init trace)}
                    (map-indexed vector (:steps trace)))))

(defn- with-trace
  "`failure` carrying `trace` and the trace's seed, if any."
  [failure trace]
  (cond-> (assoc failure :trace trace)
    (contains? trace :seed) (assoc :seed (:seed trace))))

(defn trace-violation
  "nil when `trace` is a run of `machine` from its initial state; else the
   `:bad-trace` failure naming the rule, the step and the trace."
  [machine trace-input]
  (let [trace (as-trace trace-input)]
    (some-> (or (init-violation machine trace) (steps-violation machine trace))
            (with-trace trace))))

;; ── replay ─────────────────────────────────────────────────────────────────

(defn- class-name
  "The host class name of a thrown value."
  [e]
  #?(:clj     (.getName (class e))
     :cljs    (or (some-> e .-name) (pr-str (type e)))
     :default (pr-str (type e))))

(defn- error-data
  "What was thrown, as data: class, message, ex-data and the cause chain
   (class and message per cause, outermost first)."
  [e]
  {:class   (class-name e)
   :message (ex-message e)
   :data    (ex-data e)
   :causes  (mapv (fn [c] {:class (class-name c) :message (ex-message c)})
                  (take-while some? (rest (iterate ex-cause e))))})

(defn attempt
  "`{:value (apply f args)}`, or `{:error data}` when it throws, `data` being
   the class name, message, ex-data and cause chain of what was thrown."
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
  "The implementation's initial state as `{:state s}`, or `{:failure f}`: it
   is always compared with the trace's :init, also for a trace of no steps."
  [impl trace]
  (let [out (attempt (:init impl))]
    (if-let [f (verdict impl 0 (:init trace) out)]
      {:failure f}
      {:state (:value out)})))

(defn- replay-valid
  "Replay a model-valid `trace` on `impl`: nil, or the first failure."
  [impl trace]
  (let [init (start impl trace)
        end  (if (:failure init)
               init
               (reduce #(replay-step impl %1 %2) init (map-indexed vector (:steps trace))))]
    (some-> (:failure end) (with-trace trace))))

(defn replay
  "Check `trace` against `machine`, then replay it on `impl`. nil when it is a
   model run and every abstracted state equals the trace's; else the first
   failure (`:bad-trace` before any replay), carrying the trace and its seed."
  [impl machine trace-input]
  (let [trace (as-trace trace-input)]
    (or (trace-violation machine trace)
        (replay-valid impl trace))))

;; ── caps and bounds ────────────────────────────────────────────────────────

(def default-opts
  "The bounds a run works within unless opts override them:
     :explore     options of `sf/explore` (:max-states :max-depth), or false
                  for no exploration traces
     :seeds       one random walk per seed
     :walk-length the most commands per walk
     :max-traces  the most traces replayed
     :max-steps   the most commands replayed, summed over traces
   Traces past a cap are dropped in order and counted in the result's
   `:bounds`; a run never drops work silently."
  {:explore {} :seeds [0 1 2 3 4 5 6 7] :walk-length 32
   :max-traces 10000 :max-steps 200000})

(defn- within-caps
  "`[kept dropped]`: the longest prefix of `traces` within `:max-traces` and
   `:max-steps`, and the rest."
  [traces {:keys [max-traces max-steps]}]
  (let [totals (reductions + (map #(count (:steps %)) traces))
        n      (count (take-while (fn [[i steps]] (and (< i max-traces) (<= steps max-steps)))
                                  (map vector (range) totals)))]
    (split-at n traces)))

(defn- cap-bounds
  "The `:bounds` part a cap decides: what was dropped."
  [dropped]
  {:dropped-traces (count dropped)
   :dropped-steps  (reduce + (map #(count (:steps %)) dropped))})

(defn- source-bounds
  "The `:bounds` part the trace sources decide, for `opts` and `graph` (nil
   when nothing was explored)."
  [{:keys [explore seeds walk-length]} graph]
  {:walk-length     (when (seq seeds) walk-length)
   :depth           (when graph (:max-depth explore 20))
   :explored-states (when graph (count (:states graph)))
   :truncated?      (boolean (:truncated? graph))})

(defn- merge-bounds
  "Source bounds and cap bounds as one `:bounds`; `:truncated?` is true when
   exploration was cut or a cap dropped a trace."
  [source caps]
  (-> (merge source caps)
      (update :truncated? #(or % (pos? (:dropped-traces caps))))))

;; ── results ────────────────────────────────────────────────────────────────

(defn- seeds-of [traces]
  (into [] (comp (keep :seed) (distinct)) traces))

(defn- replayed-failure?
  "True when `failure` came from replaying its trace on the implementation;
   a bad or nondeterministic trace was never replayed."
  [failure]
  (contains? #{:mismatch :error} (:reason failure)))

(defn- replayed-steps
  "The steps replayed: every passing trace whole, the failing one up to its
   failing step."
  [passed failure]
  (concat (mapcat :steps passed)
          (when (replayed-failure? failure)
            (take (:step failure) (:steps (:trace failure))))))

(defn- uncovered
  "Commands of `machine` that no step of `steps` exercised."
  [machine steps]
  (reduce disj (set (keys (:commands machine))) (map :command steps)))

(defn- vacuity
  "The failure of a run that replayed nothing, or nil."
  [traces steps]
  (cond (zero? traces) {:reason :no-traces}
        (zero? steps)  {:reason :no-steps}))

(defn- summary
  "The result over `passed` traces and the first `failure` (or nil)."
  [machine bounds passed failure]
  (let [replayed (cond-> (vec passed) (replayed-failure? failure) (conj (:trace failure)))
        steps    (replayed-steps passed failure)
        failure  (or failure (vacuity (count replayed) (count steps)))]
    (cond-> {:status    (if failure :failed :tested)
             :seeds     (seeds-of replayed)
             :traces    (count replayed)
             :steps     (count steps)
             :bounds    bounds
             :uncovered (uncovered machine steps)}
      failure (assoc :failure failure))))

(defn- run
  "Replay `traces` (already capped) on `impl` in order, each validated
   against `machine` first, stopping at the first failure."
  [impl machine bounds traces]
  (let [rows             (map (fn [t] [t (replay impl machine t)]) traces)
        [passed failing] (split-with (comp nil? second) rows)]
    (summary machine bounds (map first passed) (second (first failing)))))

(defn conform
  "Replay `traces` on `impl` in order, stopping at the first failure. Every
   trace is first validated against `machine` (a bad trace fails with
   `:bad-trace`, never as the implementation's mismatch). `opts` may cap
   `:max-traces` and `:max-steps` (defaults in `default-opts`). Nothing
   replayed is not tested: no traces is `:no-traces`, no command replayed is
   `:no-steps`."
  [impl machine traces & [opts]]
  (let [caps            (merge (select-keys default-opts [:max-traces :max-steps]) opts)
        [kept dropped]  (within-caps (map as-trace traces) caps)
        bounds          (merge-bounds {:walk-length nil :depth nil :explored-states nil
                                       :truncated? false}
                                      (cap-bounds dropped))]
    (run impl machine bounds kept)))

;; ── check: traces built from the machine ──────────────────────────────────

(defn- walks
  "One walk per seed of `opts`, each generated twice: `{:walks [...]}`, or
   `{:failure f}` naming the first seed whose two walks differ."
  [machine {:keys [seeds walk-length]}]
  (reduce (fn [acc seed]
            (let [w (random-walk machine seed walk-length)]
              (if (= w (random-walk machine seed walk-length))
                (update acc :walks conj w)
                (reduced {:failure {:reason :nondeterministic-trace :seed seed :trace w}}))))
          {:walks []}
          seeds))

(defn traces
  "Exploration traces, then one random walk per seed, of `machine` under
   `opts` merged over `default-opts`. Seeds reproduce walks only for a pure
   model (`check` verifies each seed)."
  [machine opts]
  (let [{:keys [explore seeds walk-length]} (merge default-opts opts)]
    (into (if explore (exploration-traces machine explore) [])
          (map #(random-walk machine % walk-length))
          seeds)))

(defn check
  "Conformance of `impl` to `machine` over exploration traces and one seeded
   walk per seed, within `opts` merged over `default-opts`. Each walk is
   generated twice: two different walks from one seed fail the run with
   `:nondeterministic-trace` (the model's :args are not pure)."
  [impl machine & [opts]]
  (let [o              (merge default-opts opts)
        graph          (when (:explore o) (sf/explore machine (:explore o)))
        source         (source-bounds o graph)
        {ws :walks f :failure} (walks machine o)]
    (if f
      (summary machine (merge-bounds source (cap-bounds [])) [] f)
      (let [[kept dropped] (within-caps (into (if graph (graph-traces machine graph) []) ws) o)]
        (run impl machine (merge-bounds source (cap-bounds dropped)) kept)))))

(defn tested-evidence
  "What an evidence bundle may record for `result`, or nil. Refuses (nil)
   anything but a `:tested` result that replayed at least one trace and at
   least one step. The answer carries the bounds and the uncovered commands,
   so a reader sees what was not covered:
   {:seeds :trials (traces replayed) :steps :bounds :uncovered}. `:seeds` is
   empty when only exploration or given traces were replayed: those need no
   seed to reproduce."
  [{:keys [status seeds traces steps bounds uncovered]}]
  (when (and (= :tested status) (pos? traces) (pos? steps))
    {:seeds seeds :trials traces :steps steps :bounds bounds :uncovered uncovered}))

(defn report-str
  "One-line summary of a conformance result, with its bounds, the uncovered
   commands, and the failure to replay."
  [{:keys [status traces steps seeds bounds uncovered failure]}]
  (str (name status) ": " traces " traces, " steps " steps, seeds " (pr-str seeds)
       "\nbounds " (pr-str bounds)
       (when (seq uncovered) (str "\nUNCOVERED " (pr-str uncovered)))
       (when failure
         (str "\nFAILED " (pr-str (dissoc failure :trace))
              "\nreplay: " (pr-str (:trace failure))))))

;; ── contracts ──────────────────────────────────────────────────────────────
;; `mc/=>` registers each only when malli is on the classpath.

(def Step
  "One command of a trace and the model state after it."
  [:map [:command :any] [:input :any] [:state-after :any]])

(def Trace
  "A run of the model: `:init` is the machine's initial state (required), each
   step a command, its input and the model state after it; `:seed` names the
   walk that produced it, when one did."
  [:map [:init :any] [:seed {:optional true} :int]
   [:steps [:vector Step]]])

(def TraceInput
  "A trace map, or a bare vector of steps (which, lacking :init, is a bad
   trace)."
  [:or [:map [:init {:optional true} :any] [:seed {:optional true} :int]
        [:steps [:vector Step]]]
   [:vector Step]])

(def Impl
  "An implementation under test, as plain functions."
  [:map [:init ifn?] [:commands [:map-of :any ifn?]] [:abstract ifn?]])

(def ErrorData
  "What an implementation threw: class name, message, ex-data and the cause
   chain outermost first; or the command it lacks."
  [:or [:map [:class :string] [:message [:maybe :string]] [:data [:maybe :map]]
        [:causes [:vector [:map [:class :string] [:message [:maybe :string]]]]]]
   [:map [:missing-command :any]]])

(def Failure
  "Why a run failed. `:reason` is one of `reasons`; a `:bad-trace` carries
   `:rule`, one of `rules`. `:step` is the state index (0 = initial). `:trace`
   alone reproduces the failure. Neither `:reason` nor `:rule` ever holds a
   run id, a time or a random value."
  [:map [:reason (into [:enum] (sort reasons))]
   [:rule {:optional true} (into [:enum] (sort rules))]
   [:step {:optional true} [:int {:min 0}]]
   [:trace {:optional true} TraceInput]
   [:seed {:optional true} :int]
   [:command {:optional true} :any] [:input {:optional true} :any]
   [:model {:optional true} :any]
   [:expected {:optional true} :any] [:actual {:optional true} :any]
   [:error {:optional true} ErrorData]])

(def Bounds
  "What a run covered: the walk length and exploration depth used (nil when
   that source was off), the states explored, whether exploration was cut or
   a cap dropped traces (`:truncated?`), and how much a cap dropped."
  [:map [:walk-length [:maybe [:int {:min 0}]]] [:depth [:maybe [:int {:min 0}]]]
   [:explored-states [:maybe [:int {:min 0}]]] [:truncated? :boolean]
   [:dropped-traces [:int {:min 0}]] [:dropped-steps [:int {:min 0}]]])

(def Result
  "A run's outcome. `:tested` means no mismatch on these `:traces` (at least
   one) and `:steps` (at least one command) within `:bounds`, nothing more.
   `:seeds` reproduce the walks of a pure model. `:uncovered` lists the
   machine's commands no replayed step exercised."
  [:map [:status [:enum :tested :failed]] [:seeds [:vector :int]]
   [:traces [:int {:min 0}]] [:steps [:int {:min 0}]]
   [:bounds Bounds] [:uncovered [:set :any]]
   [:failure {:optional true} Failure]])

(def Path
  "A command path from the initial state: `[[command input] ...]`."
  [:vector [:tuple :any :any]])

(def Opts
  "Options of `check` and `conform`; see `default-opts` for their contract."
  [:maybe [:map [:explore {:optional true} [:or [:= false] :map]]
           [:seeds {:optional true} [:vector :int]]
           [:walk-length {:optional true} [:int {:min 0}]]
           [:max-traces {:optional true} [:int {:min 0}]]
           [:max-steps {:optional true} [:int {:min 0}]]]])

(def Evidence
  "What `tested-evidence` answers for a tested result."
  [:map [:seeds [:vector :int]] [:trials pos-int?] [:steps pos-int?]
   [:bounds Bounds] [:uncovered [:set :any]]])

(mc/=> path->trace        [:=> [:cat sf/Machine Path] Trace])
(mc/=> maximal-paths      [:=> [:cat [:sequential Path]] [:vector Path]])
(mc/=> edge-paths         [:=> [:cat sf/Graph] [:vector Path]])
(mc/=> exploration-traces [:=> [:cat sf/Machine sf/ExploreOpts] [:vector Trace]])
(mc/=> random-walk        [:=> [:cat sf/Machine :int [:int {:min 0}]] Trace])
(mc/=> as-trace           [:=> [:cat TraceInput] TraceInput])
(mc/=> trace-violation    [:=> [:cat sf/Machine TraceInput] [:maybe Failure]])
(mc/=> attempt            [:=> [:cat ifn? [:* :any]] [:or [:map [:value :any]] [:map [:error ErrorData]]]])
(mc/=> replay             [:=> [:cat Impl sf/Machine TraceInput] [:maybe Failure]])
(mc/=> conform            [:=> [:cat Impl sf/Machine [:sequential TraceInput] [:? Opts]] Result])
(mc/=> traces             [:=> [:cat sf/Machine Opts] [:vector Trace]])
(mc/=> check              [:=> [:cat Impl sf/Machine [:? Opts]] Result])
(mc/=> tested-evidence    [:=> [:cat Result] [:maybe Evidence]])
(mc/=> report-str         [:=> [:cat Result] :string])

;; ── test generation ────────────────────────────────────────────────────────

(defn trace-cases
  "One test case per trace: `[[suffix trace] ...]`, suffix `trace-<i>`."
  [traces]
  (vec (map-indexed (fn [i t] [(str "trace-" i) t]) traces)))

(mc/=> trace-cases [:=> [:cat [:sequential TraceInput]] [:vector [:tuple :string TraceInput]]])

#?(:clj
   (defmacro defconformance
     "Emit a deftest asserting `impl` conforms to `machine` over
      `(check impl machine opts)`; the failure message is `report-str`."
     [name impl machine & [opts]]
     (let [deftest-sym (if (:ns &env) 'cljs.test/deftest 'clojure.test/deftest)
           is-sym      (if (:ns &env) 'cljs.test/is 'clojure.test/is)]
       `(~deftest-sym ~name
         (let [r# (check ~impl ~machine ~(or opts {}))]
           (~is-sym (= :tested (:status r#)) (report-str r#)))))))

#?(:clj
   (defn intern-trace-tests!
     "Intern in `ns` one test var `<base>-<suffix>` per `trace-cases` of
      `traces`; each asserts `impl` conforms to `machine` (both given in
      `subject`) on that trace alone. Returns the interned vars."
     [ns base {:keys [impl machine]} traces]
     (require 'clojure.test)
     (let [is* (fn [r] ((resolve 'clojure.test/do-report)
                        {:type (if (= :tested (:status r)) :pass :fail)
                         :message (report-str r)
                         :expected :tested :actual (:status r)}))]
       (mapv (fn [[suffix t]]
               (intern ns (with-meta (symbol (str base "-" suffix))
                            {:test #(is* (conform impl machine [t]))})
                       (fn [] (conform impl machine [t]))))
             (trace-cases traces)))))

#?(:clj (mc/=> intern-trace-tests! [:=> [:cat :any :symbol [:map [:impl Impl] [:machine sf/Machine]]
                                          [:sequential TraceInput]]
                                    [:vector :any]]))

#?(:clj
   (defmacro deftraces
     "Define one test per trace of `traces` (a form evaluated at load), each
      validated against `machine` and replayed on `impl`: `<name>-trace-0`,
      `<name>-trace-1`, ... in the current namespace. JVM only."
     [name impl machine traces]
     `(intern-trace-tests! *ns* '~name {:impl ~impl :machine ~machine} ~traces)))
