(ns hive-test.conformance.refusal
  "Refusal conformance: a command the model DISABLES must not change the
   implementation.

   For each model state that `hive-test.stateful/explore` reaches within the
   bounds, and each command whose `:pre` is false there (its inputs drawn from
   the model's `:args` for that state), the implementation is driven to that
   state along EVERY explored edge into it, and then the command is applied
   to each implementation state so reached. The implementation's abstracted
   state must be UNCHANGED. A bug that depends on history (a removed id kept
   as a tombstone) shows only on a state reached by a longer path than the
   shortest one, so the shortest path alone is not enough. With `:must-refuse`
   true, the implementation must also refuse explicitly, as the caller's
   `:refused?` predicate recognises on what it returned or threw.

   The implementation has the shape `hive-test.conformance` replays:
   `{:init :commands :abstract}`, commands pure functions of the
   implementation state. A command that throws keeps the state it was given;
   a command the implementation lacks counts as refused.

   One breadth-first pass over the exploration's parent tree keeps, per
   state, the implementation state its tree edge builds; every other
   explored edge is then driven from its source's kept state, checked
   against the model, and the commands disabled where it lands are tried
   unless that pair of model and implementation state was already checked.
   This costs one command per explored edge, not one path replay per state.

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

(defn- tree-edge?
  "Whether the edge `[cmd a to]` out of `from` is the shortest-path tree's
   edge into `to`."
  [graph from [cmd a to]]
  (= [from cmd a] (get-in graph [:parent to])))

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

(defn- arrival-path
  "The command path an arrival names: the shortest path to its model state,
   or, for an arrival along a non-tree edge `:via [from cmd a]`, the
   shortest path to `from` and then that edge, the history that built it."
  [graph {:keys [to via]}]
  (if-let [[from cmd a] via]
    (conj (sf/path-to graph from) [cmd a])
    (sf/path-to graph to)))

(defn- arrive
  "The implementation outcome `out` (a `c/attempt` outcome) checked against
   the model state at `where`, `{:to id :via edge-or-nil}`: `where` with the
   implementation `:state` and its abstraction `:seen`, or `{:failure f}`."
  [{:keys [impl graph]} out where]
  (let [seen     (if (:error out) out (c/attempt (:abstract impl) (:value out)))
        expected (get-in graph [:states (:to where)])
        at       (delay {:model expected :path (arrival-path graph where)})]
    (cond
      (:error seen)                 {:failure (assoc @at :reason :error :error (:error seen))}
      (not= expected (:value seen)) {:failure (assoc @at :reason :mismatch :expected expected
                                                      :actual (:value seen))}
      :else                         (assoc where :state (:value out) :seen (:value seen)))))

(defn- tree-arrival
  "The implementation at state `id` along the tree edge into it: its
   parent's implementation state in `impls` with that edge's command
   applied, or the initial state at the root."
  [{:keys [impl graph] :as ctx} impls id]
  (if-let [[pid cmd a] (get-in graph [:parent id])]
    (arrive ctx (run-command impl (impls pid) cmd a) {:to id})
    (arrive ctx (c/attempt (:init impl)) {:to id})))

(defn- edge-arrival
  "The implementation after the explored edge `[cmd a to]` out of `from`:
   `cmd` applied to the implementation state kept for `from` in `impls`.
   A non-tree edge reaches `to` by ANOTHER history than its shortest path,
   and an implementation may hold another state there (a tombstone, a
   counter): that state is checked like any other."
  [{:keys [impl] :as ctx} impls from [cmd a to]]
  (arrive ctx (run-command impl (impls from) cmd a) {:to to :via [from cmd a]}))

;; ── one disabled command ───────────────────────────────────────────────────

(defn- refusal-failure
  "nil when the disabled command `[cmd input]`, applied to the
   implementation state of `arrival`, left its abstracted state `:seen`
   unchanged (and, under :must-refuse, was refused); else the failure."
  [{:keys [impl opts graph]} {:keys [to state seen] :as arrival} [cmd input]]
  (let [out   (run-command impl state cmd input)
        after (if (:error out) {:value seen} (c/attempt (:abstract impl) (:value out)))
        at    (delay {:command cmd :input input :model (get-in graph [:states to])
                      :path (arrival-path graph arrival)})]
    (cond
      (:error after)
      (assoc @at :reason :error :error (:error after))

      (not= seen (:value after))
      (assoc @at :reason :state-changed :expected seen :actual (:value after)
                 :changes (changes seen (:value after)))

      (and (:must-refuse opts) (not ((:refused? opts) out)))
      (assoc @at :reason :accepted-disabled :outcome out))))

;; ── the run ────────────────────────────────────────────────────────────────

(defn- try-check
  "`acc` after trying the disabled command `chk` on `arrival`."
  [ctx arrival acc chk]
  (let [counted (-> acc (update :tried inc) (update :exercised conj (first chk)))]
    (if-let [f (refusal-failure ctx arrival chk)]
      (reduced (assoc counted :failure f))
      counted)))

(defn- try-checks
  "`acc` after trying the commands disabled at `arrival`'s model state, at
   most what the :max-checks budget leaves (the rest counted as
   `:dropped`); stops at the first failure."
  [{:keys [machine opts graph] :as ctx} arrival acc]
  (let [all   (disabled machine (get-in graph [:states (:to arrival)]))
        taken (take (max 0 (- (:max-checks opts) (:tried acc))) all)]
    (reduce #(try-check ctx arrival %1 %2)
            (update acc :dropped + (- (count all) (count taken)))
            taken)))

(defn- check-arrival
  "`acc` after the disabled-command checks on `arrival`, once per distinct
   pair of model state and implementation state: an edge that reaches a
   state the implementation already holds there costs no check."
  [ctx acc arrival]
  (let [k [(:to arrival) (:state arrival)]]
    (if (contains? (:checked acc) k)
      acc
      (try-checks ctx arrival (update acc :checked conj k)))))

(defn- stop-on-failure
  "`acc` wrapped in `reduced` when it carries a failure."
  [acc]
  (if (:failure acc) (reduced acc) acc))

(defn- cross
  "`acc` after driving the implementation along the non-tree `edge` out of
   `from` and checking where it arrives."
  [ctx from acc edge]
  (let [there (edge-arrival ctx (:impls acc) from edge)]
    (if-let [f (:failure there)]
      (reduced (assoc acc :failure f))
      (stop-on-failure (check-arrival ctx acc there)))))

(defn- visit
  "`acc` after driving the implementation to state `id` along its tree
   edge, trying the commands disabled there, then driving every other
   explored edge out of `id` and trying the commands disabled where it
   lands. `ctx` is {:impl :machine :opts :graph}."
  [{:keys [graph] :as ctx} acc id]
  (let [here (tree-arrival ctx (:impls acc) id)]
    (if-let [f (:failure here)]
      (reduced (assoc acc :failure f))
      (let [acc (check-arrival ctx (-> acc (assoc-in [:impls id] (:state here)) (update :states inc))
                               here)]
        (stop-on-failure
         (if (:failure acc)
           acc
           (reduce #(cross ctx id %1 %2) acc
                   (remove #(tree-edge? graph id %) (get-in graph [:edges id])))))))))

(defn- bounds
  "What the run covered and what the bounds cut."
  [opts graph acc]
  (let [dropped (:dropped acc)]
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
             :bounds                  (bounds opts graph acc)
             :uncovered               (reduce disj (set (keys (:commands machine))) (:exercised acc))}
      failure (assoc :failure failure))))

(defn check
  "Refusal conformance of `impl` to `machine` within `opts` merged over
   `default-opts`: every command disabled in a reachable model state leaves
   the implementation's abstracted state unchanged there (and, under
   `:must-refuse`, is refused as `:refused?` recognises), for every
   implementation state that one explored edge reaches it in, not only the
   one its shortest path builds. Stops at the first failure. `:tested` means
   no disabled command changed anything in these states within these
   bounds; zero commands tried is `:no-checks`."
  [impl machine & [opts]]
  (let [o     (merge default-opts opts)
        graph (sf/explore machine (:explore o))
        ctx   {:impl impl :machine machine :opts o :graph graph}
        acc   (reduce #(visit ctx %1 %2)
                      {:impls {} :states 0 :tried 0 :dropped 0 :checked #{} :exercised #{}}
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
