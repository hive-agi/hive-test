(ns hive-test.conformance.refusal
  "Refusal conformance: a command the model DISABLES must not change the
   implementation.

   For each model state that `hive-test.stateful/explore` reaches within the
   bounds, and each command whose `:pre` is false there (its inputs drawn from
   the model's `:args` for that state), the implementation is driven to that
   state along ONE shortest model path, and then the command is applied. The
   implementation's abstracted state must be UNCHANGED. With `:must-refuse`
   true, the implementation must also refuse explicitly, as the caller's
   `:refused?` predicate recognises on what it returned or threw.

   The implementation has the shape `hive-test.conformance` replays:
   `{:init :commands :abstract}`, commands pure functions of the
   implementation state. A command that throws keeps the state it was given;
   a command the implementation lacks counts as refused.

   Every state is reached by a single breadth-first pass over the
   exploration's parent tree: each state's implementation state is its
   parent's with one command applied, and it is checked against the model on
   the way. This costs one command per explored state, not one path replay
   per state.

   A RESULT has the same shape and vocabulary as a conformance Result: it
   counts what it checked (`:states`, `:disabled-commands-tried`), states its
   `:bounds`, and lists under `:uncovered` the commands that were never tried
   while disabled. Zero checks is never `:tested`."
  (:require [hive-test.conformance :as c]
            [hive-test.contract :as mc]
            [hive-test.stateful :as sf]))

;; ── vocabulary ─────────────────────────────────────────────────────────────

(def reasons
  "Every `:reason` a refusal Failure carries. Closed, free of run ids, times
   and random values.
     :state-changed     a disabled command changed the abstracted state
     :accepted-disabled under :must-refuse, a disabled command left the state
                        alone but was not refused explicitly
     :mismatch          driving the implementation along a model path diverged
     :error             driving it threw, or its :abstract threw
     :no-checks         no disabled command was tried: nothing was tested"
  #{:state-changed :accepted-disabled :mismatch :error :no-checks})

(def default-opts
  "The bounds a refusal run works within unless opts override them:
     :explore     options of `sf/explore` (:max-states :max-depth)
     :max-checks  the most disabled commands tried; the rest are counted in
                  `:bounds` as `:dropped-checks`, never dropped silently
     :must-refuse also require an explicit refusal
     :refused?    (fn [outcome] bool) on `{:value returned}` or
                  `{:error data}` (what was thrown, as `c/attempt` gives it);
                  by default, throwing is refusing"
  {:explore {} :max-checks 10000 :must-refuse false
   :refused? (fn [outcome] (contains? outcome :error))})

;; ── the disabled commands of a model state ─────────────────────────────────

(defn disabled
  "The commands of `machine` disabled in `model`, as `[[id input] ...]`: a
   command with a `:pre` that is false for an input of its `:args` there. A
   command without `:pre` is never disabled."
  [machine model]
  (for [[id {:keys [args pre]}] (:commands machine)
        :when pre
        a (if args (args model) [nil])
        :when (not (pre model a))]
    [id a]))

(defn changes
  "What differs between `old` and `new` abstracted states: for two maps,
   `{field [old-value new-value]}` over the fields that differ; otherwise
   `{:state [old new]}`. Empty when they are equal."
  [old new]
  (cond
    (= old new) {}
    (and (map? old) (map? new))
    (into {} (for [k (distinct (concat (keys old) (keys new)))
                   :when (not= (get old k) (get new k))]
               [k [(get old k) (get new k)]]))
    :else {:state [old new]}))

;; ── reaching every state once ──────────────────────────────────────────────

(defn- tree-children
  "The states whose shortest path ends with an edge out of `id`, in the
   order of `id`'s edges."
  [{:keys [edges parent]} id]
  (distinct (for [[cmd a to] (get edges id)
                  :when (= [id cmd a] (get parent to))]
              to)))

(defn bfs-order
  "Every state id of an explored `graph`, root first, each after its parent
   in the exploration's shortest-path tree: one breadth-first pass."
  [graph]
  (loop [order [(:root graph)] i 0]
    (if (< i (count order))
      (recur (into order (tree-children graph (order i))) (inc i))
      order)))

(defn- run-command
  "Command `cmd` of `impl` on `state`, as a `c/attempt` outcome; a command
   the implementation lacks is `{:error {:missing-command cmd}}`."
  [impl state cmd input]
  (if-let [f (get-in impl [:commands cmd])]
    (c/attempt f state input)
    {:error {:missing-command cmd}}))

(defn- drive
  "The implementation at state `id`: its parent's implementation state with
   the tree edge into `id` applied (the initial state at the root), checked
   against the model. `{:state s :seen abstract}` or `{:failure f}`."
  [impl graph impls id]
  (let [[pid cmd a] (get-in graph [:parent id])
        out      (if (contains? (:parent graph) id)
                   (run-command impl (impls pid) cmd a)
                   (c/attempt (:init impl)))
        seen     (if (:error out) out (c/attempt (:abstract impl) (:value out)))
        expected (get-in graph [:states id])
        at       {:model expected :path (sf/path-to graph id)}]
    (cond
      (:error seen)                 {:failure (assoc at :reason :error :error (:error seen))}
      (not= expected (:value seen)) {:failure (assoc at :reason :mismatch :expected expected
                                                     :actual (:value seen))}
      :else                         {:state (:value out) :seen (:value seen)})))

;; ── one disabled command ───────────────────────────────────────────────────

(defn- refusal-failure
  "nil when the disabled command `[cmd input]`, applied to the implementation
   at model state `id`, left its abstracted state `before` unchanged (and,
   under :must-refuse, was refused); else the failure."
  [{:keys [impl opts graph]} id {:keys [state seen]} [cmd input]]
  (let [out   (run-command impl state cmd input)
        after (if (:error out) {:value seen} (c/attempt (:abstract impl) (:value out)))
        at    {:command cmd :input input :model (get-in graph [:states id])
               :path (sf/path-to graph id)}]
    (cond
      (:error after)
      (assoc at :reason :error :error (:error after))

      (not= seen (:value after))
      (assoc at :reason :state-changed :expected seen :actual (:value after)
                :changes (changes seen (:value after)))

      (and (:must-refuse opts) (not ((:refused? opts) out)))
      (assoc at :reason :accepted-disabled :outcome out))))

;; ── the run ────────────────────────────────────────────────────────────────

(defn- try-check
  "`acc` after trying the disabled command `chk` at `here`, a map of the
   state `:id` and the implementation `:driven` there."
  [ctx {:keys [id driven]} acc chk]
  (let [counted (-> acc (update :tried inc) (update :exercised conj (first chk)))]
    (if-let [f (refusal-failure ctx id driven chk)]
      (reduced (assoc counted :failure f))
      counted)))

(defn- try-checks
  "`acc` after trying the commands disabled at state `id`, at most what the
   :max-checks budget leaves; stops at the first failure."
  [{:keys [machine opts graph] :as ctx} id driven acc]
  (reduce #(try-check ctx {:id id :driven driven} %1 %2)
          acc
          (take (- (:max-checks opts) (:tried acc))
                (disabled machine (get-in graph [:states id])))))

(defn- stop-on-failure
  "`acc` wrapped in `reduced` when it carries a failure."
  [acc]
  (if (:failure acc) (reduced acc) acc))

(defn- visit
  "`acc` after driving the implementation to state `id` and trying the
   commands disabled there. `ctx` is {:impl :machine :opts :graph}."
  [{:keys [impl graph] :as ctx} acc id]
  (let [driven (drive impl graph (:impls acc) id)]
    (if-let [f (:failure driven)]
      (reduced (assoc acc :failure f))
      (stop-on-failure
       (try-checks ctx id driven
                   (-> acc (assoc-in [:impls id] (:state driven)) (update :states inc)))))))

(defn- total-checks
  "How many disabled commands the explored states hold, cap or not."
  [machine graph]
  (reduce + (map #(count (disabled machine %)) (vals (:states graph)))))

(defn- bounds
  "What the run covered and what the bounds cut."
  [opts graph total]
  (let [dropped (max 0 (- total (:max-checks opts)))]
    {:depth           (:max-depth (:explore opts) 20)
     :explored-states (count (:states graph))
     :truncated?      (boolean (or (:truncated? graph) (pos? dropped)))
     :dropped-checks  dropped}))

(defn- summary
  "The result of a run whose accumulator is `acc`."
  [machine opts graph acc]
  (let [failure (or (:failure acc) (when (zero? (:tried acc)) {:reason :no-checks}))]
    (cond-> {:status                  (if failure :failed :tested)
             :states                  (:states acc)
             :disabled-commands-tried (:tried acc)
             :bounds                  (bounds opts graph (total-checks machine graph))
             :uncovered               (reduce disj (set (keys (:commands machine))) (:exercised acc))}
      failure (assoc :failure failure))))

(defn check
  "Refusal conformance of `impl` to `machine` within `opts` merged over
   `default-opts`: every command disabled in a reachable model state leaves
   the implementation's abstracted state unchanged there (and, under
   `:must-refuse`, is refused as `:refused?` recognises). Stops at the first
   failure. `:tested` means no disabled command changed anything in these
   states within these bounds; zero commands tried is `:no-checks`."
  [impl machine & [opts]]
  (let [o     (merge default-opts opts)
        graph (sf/explore machine (:explore o))
        ctx   {:impl impl :machine machine :opts o :graph graph}
        acc   (reduce #(visit ctx %1 %2)
                      {:impls {} :states 0 :tried 0 :exercised #{}}
                      (bfs-order graph))]
    (summary machine o graph acc)))

(defn tested-evidence
  "What an evidence bundle may record for a refusal `result`, or nil: only a
   `:tested` result that tried at least one disabled command.
   {:states :disabled-commands-tried :bounds :uncovered}."
  [{:keys [status disabled-commands-tried] :as result}]
  (when (and (= :tested status) (pos? disabled-commands-tried))
    (select-keys result [:states :disabled-commands-tried :bounds :uncovered])))

(defn report-str
  "One-line summary of a refusal result, with the failure and its path."
  [{:keys [status states disabled-commands-tried bounds uncovered failure]}]
  (str (name status) ": " states " states, " disabled-commands-tried
       " disabled commands tried\nbounds " (pr-str bounds)
       (when (seq uncovered) (str "\nUNCOVERED " (pr-str uncovered)))
       (when failure (str "\nFAILED " (pr-str failure)))))

;; ── contracts ──────────────────────────────────────────────────────────────

(def Failure
  "Why a refusal run failed. `:reason` is one of `reasons`. `:model` is the
   model state, `:path` the shortest command path that reaches it, `:command`
   and `:input` the disabled command; `:changes` maps each changed field to
   `[old new]`; `:outcome` is what an accepted disabled command returned."
  [:map [:reason (into [:enum] (sort reasons))]
   [:command {:optional true} :any] [:input {:optional true} :any]
   [:model {:optional true} :any] [:path {:optional true} sf/Path]
   [:expected {:optional true} :any] [:actual {:optional true} :any]
   [:changes {:optional true} :map]
   [:outcome {:optional true} :map]
   [:error {:optional true} :map]])

(def Bounds
  "What a refusal run covered: the exploration depth, the states explored,
   whether exploration or the :max-checks cap cut work, and how many checks
   the cap dropped."
  [:map [:depth [:int {:min 0}]] [:explored-states [:int {:min 0}]]
   [:truncated? :boolean] [:dropped-checks [:int {:min 0}]]])

(def Result
  "A refusal run's outcome. `:tested` means no disabled command changed the
   abstracted state (nor was accepted, under :must-refuse) in these
   `:states`, over `:disabled-commands-tried` (at least one) checks, within
   `:bounds`. `:uncovered` lists the commands never tried while disabled."
  [:map [:status [:enum :tested :failed]] [:states [:int {:min 0}]]
   [:disabled-commands-tried [:int {:min 0}]] [:bounds Bounds]
   [:uncovered [:set :any]] [:failure {:optional true} Failure]])

(def Opts
  "Options of `check`; see `default-opts` for their contract."
  [:maybe [:map [:explore {:optional true} :map]
           [:max-checks {:optional true} [:int {:min 0}]]
           [:must-refuse {:optional true} :boolean]
           [:refused? {:optional true} ifn?]]])

(mc/=> disabled        [:=> [:cat sf/Machine :any] [:sequential [:tuple :any :any]]])
(mc/=> changes         [:=> [:cat :any :any] :map])
(mc/=> bfs-order       [:=> [:cat sf/Graph] [:vector :any]])
(mc/=> check           [:=> [:cat c/Impl sf/Machine [:? Opts]] Result])
(mc/=> tested-evidence [:=> [:cat Result] [:maybe :map]])
(mc/=> report-str      [:=> [:cat Result] :string])
