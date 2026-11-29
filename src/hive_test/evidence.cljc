(ns hive-test.evidence
  "Normalise one run's observations against the checks it was supposed to
   satisfy, and name the boundaries that actually failed.

   This namespace is the PORTABLE core: plain maps in, plain EDN out, no IO, no
   database, no framework. It is the piece an in-memory store and a host Datalog
   adapter agree on. Persistence lives behind `hive-test.evidence.port`, and an
   adapter for a real database lives with that database, never here.

   ── the three facts ─────────────────────────────────────────────────────────

   A CHECK is an expectation declared before the run. It never reads the run.

     {:check/id         :flowers/usage-persisted    ; stable identity
      :check/case       :flowers/record-usage
      :check/step       3
      :check/operation  :flowers/record-usage       ; domain operation
      :check/request    :req/usage-post             ; optional request id
      :check/revision   7                            ; artifact revision
      :check/layer      :persistence                 ; boundary it sits on
      :check/want       :present                     ; :present or :absent
      :check/sources    #{:browser}                  ; optional provenance gate
      :check/depends-on [:flowers/usage-accepted]}   ; declared DAG

   An OBSERVATION is what one sensor saw during the run.

     {:evidence/id        #uuid \"..\"
      :evidence/run       :run/20261128-1
      :evidence/check-id  :flowers/usage-persisted
      :evidence/operation :flowers/record-usage
      :evidence/request   :req/usage-post
      :evidence/revision  7
      :evidence/source    :browser                    ; :browser :api :db :harness :log
      :evidence/observed  :ok                         ; :ok :fail :error :absent
      :evidence/at        1795000000123
      :evidence/detail    {...}}

   A SENSOR is readiness for the instrument itself.

     {:sensor/id         :sensor/browser-xhr
      :sensor/run        :run/20261128-1
      :sensor/status     :ready                       ; :ready :absent :dependency-failed
      :sensor/witnesses  [:flowers/usage-persisted]
      :sensor/dependency :svc/postgres                ; when the dependency failed
      :sensor/detail     {...}}

   ── normalisation happens at the READER edge ────────────────────────────────

   A producing adapter (the compose fixture-evidence namespace is one) already
   speaks its own vocabulary: `:available` / `:unavailable` /
   `:dependency-failed`, and readiness rows keyed by service. `read-run` accepts
   those spellings and folds them into the portable one. The DIAGNOSIS itself
   never sees a foreign spelling, and no adapter is asked to rename its own
   facts. `:fixture/joins` and `:fixture/readbacks` arrive as their own typed
   evidence -- they are observations with a source, never readiness.

   ── the two rules this exists to enforce ────────────────────────────────────

   1. A witness must be about THIS check, in THIS run, at THIS revision, from a
      provenance the check accepts. Anything else is REJECTED and reported as
      rejected -- never counted as fulfilment, never silently dropped, because a
      stale UI and an unrun step must not look alike.

   2. A missing witness is not a failure. It is `:incomplete`, and it accuses
      nobody: it never explains a descendant's failure, so a downstream failure
      keeps its own evidence rather than being blamed on a check nobody saw.

   The DAG rule in one line: the EARLIEST DEMONSTRATED failures are the failed
   checks with no failed ancestor. Independent branches fail independently and
   are all reported. Cycles terminate.

   Rationale: hive plan [[20261128195557-2102d684]] step `evidence-diagnosis`."
  (:require [clojure.string :as str]
            [hive-test.contract :as mc]
            [hive-test.evidence.port :as port]))

;; SPDX-License-Identifier: MIT

;; ── vocabulary ───────────────────────────────────────────────────────────────

(def layers
  "The boundaries a check may sit on, in the order a failure propagates."
  [:client :api :persistence :read-model :render :infrastructure])

(def sources
  "Where an observation came from. `:harness` is a probe the test harness made
   itself; it must never stand in for a `:browser` request, which is why
   provenance is part of identity."
  #{:browser :api :db :harness :log})

(def observed-values
  "What a sensor can have seen. `:absent` is a POSITIVE observation -- the
   witness looked and found nothing -- and is not the same as having no witness."
  #{:ok :fail :error :absent})

(def sensor-statuses
  "`:absent` is the instrument being missing (an instrumentation gap);
   `:dependency-failed` is the instrument present and its dependency down (an
   observed infrastructure failure). The two are reported apart on purpose."
  #{:ready :absent :dependency-failed})

(def check-statuses #{:passed :failed :incomplete})

(def rejection-reasons
  "Why an observation did not count, most specific identity break first."
  [:foreign-run :foreign-operation :foreign-request :stale-revision
   :foreign-provenance])

;; ── the reader edge: foreign vocabulary in, portable facts out ───────────────

(def ^:private sensor-status-alias
  "The producing adapter's three-valued vocabulary, folded onto the portable
   one. `:unavailable` and `:missing` mean the sensor was never there;
   `:dependency-failed` and `:failed` mean it was there and its dependency was
   not. A nil or absent status is `:absent`, never `:ready`."
  {:available         :ready
   :ready             :ready
   :ok                :ready
   :unavailable       :absent
   :missing           :absent
   :absent            :absent
   :dependency-failed :dependency-failed
   :failed            :dependency-failed
   :error             :dependency-failed})

(defn normalize-sensor
  "One sensor row in the portable vocabulary. Accepts `:sensor/status` in either
   spelling; keeps `:sensor/dependency` only when the dependency failed, which is
   what tells the two failures apart."
  [s]
  (let [status (get sensor-status-alias (:sensor/status s) :absent)
        dep    (:sensor/dependency s)]
    (cond-> (assoc s :sensor/status status)
      (not= :dependency-failed status) (dissoc :sensor/dependency)
      (and (= :dependency-failed status) (nil? dep))
      (assoc :sensor/dependency (:sensor/dependency (:sensor/detail s) :unknown)))))

(def ^:private observed-alias
  {:ok :ok :pass :ok :passed :ok
   :fail :fail :failed :fail :broken :fail
   :error :error :errored :error
   :absent :absent :missing :absent :none :absent})

(defn normalize-observation
  "One observation in the portable vocabulary: a known `:evidence/observed`, a
   known `:evidence/source`, and the check id it names.

   A row the adapter already emitted as a `:fixture/readback` carries
   `:readback/agree?` rather than `:evidence/observed`; that boolean is the
   observation, and its source is the readback's own."
  [obs]
  (let [observed (or (:evidence/observed obs)
                     (when (contains? obs :readback/agree?)
                       (if (:readback/agree? obs) :ok :fail)))
        observed (get observed-alias observed (or observed :error))
        source   (or (:evidence/source obs) (:readback/source obs) :harness)
        check-id (or (:evidence/check-id obs) (:readback/id obs))]
    (cond-> (-> obs
                (dissoc :readback/agree?)
                (assoc :evidence/observed observed
                       :evidence/source source))
      check-id (assoc :evidence/check-id check-id))))

(defn read-run
  "Normalise a producing adapter's run evidence into the portable `run` shape
   `diagnose` reads: `{:evidence [..] :sensors [..]}`.

   `raw` is whatever the adapter recorded. Both spellings are accepted:

     {:evidence [observation ..] :sensors [sensor ..]}      ; already portable
     {:fixture/joins [..] :fixture/readbacks [..]           ; compose adapter
      :fixture/sensors {sensor row} :fixture/readiness {..}}

   Joins and readbacks become observations (each carries its own source and
   run); a readiness row that is not ready becomes a `:dependency-failed`
   sensor, because a service that did not come up IS an observed failure --
   distinct from a sensor that was never there. Readiness that held produces no
   fact: it witnesses nothing."
  [raw]
  (let [run-id  (:fixture/run raw)
        ;; A join names its check (:join/test-id) and the operation the run
        ;; drove (:join/operation, :join/revision). Those two are what identity
        ;; matching compares, so they are carried rather than invented; a join
        ;; that does not say which operation it belongs to cannot witness a
        ;; check, and will be refused as :foreign-operation.
        joins   (map (fn [j] (-> j
                                 (assoc :evidence/run (or (:join/run j) run-id)
                                        :evidence/source :harness
                                        :evidence/observed (if (pos? (or (:join/errors j) 0))
                                                             :error :ok)
                                        :evidence/check-id (:join/test-id j)
                                        :evidence/operation (:join/operation j)
                                        :evidence/revision (:join/revision j))
                                 normalize-observation))
                     (:fixture/joins raw))
        reads   (map (fn [rb] (-> rb
                                  (assoc :evidence/run (or (:readback/run rb) run-id)
                                        :evidence/at (:readback/at rb))
                                  normalize-observation))
                     (:fixture/readbacks raw))
        obs     (into (vec (:evidence raw)) (concat joins reads))
        sens    (cond
                  (contains? raw :sensors) (:sensors raw)
                  (contains? raw :fixture/sensors)
                  (let [rows (:fixture/sensors raw)]
                    ;; The adapter keys sensors by NAME in a map; each row must
                    ;; carry that name as its :sensor/id, or the finding has no
                    ;; subject and is attributed to nothing.
                    (if (map? rows)
                      ;; The adapter's keys are bare (:http, :browser, :trace).
                      ;; Namespace them so a sensor id can never be mistaken for
                      ;; a value of another vocabulary (:ok, :fail, ...).
                      (mapv (fn [[k v]]
                              (assoc v :sensor/id (keyword "sensor" (name k))))
                            rows)
                      rows))
                  :else [])
        sens    (map normalize-sensor sens)
        readiness (when (contains? raw :fixture/readiness)
                    (get-in raw [:fixture/readiness :readiness/not-ready]))
        dep-sens (for [[svc row] (or readiness {})]
                   (normalize-sensor {:sensor/id (keyword "sensor" (name svc))
                                      :sensor/run run-id
                                      :sensor/status :dependency-failed
                                      :sensor/dependency svc
                                      :sensor/witnesses []
                                      :sensor/detail row}))]
    {:evidence (mapv normalize-observation obs)
     :sensors  (vec (concat sens dep-sens))}))

;; ── shared, pure validators ──────────────────────────────────────────────────

(defn- problem [path msg] {:path path :problem msg})

(defn check-problems
  "Structural problems with one expected check, as
   [{:path [...] :problem str} ...]. Shared by the compiler and the diagnosis so
   a plan cannot pass one and fail the other."
  [check]
  (if-not (map? check)
    [(problem [] "a check is a map")]
    (concat
     (when-not (keyword? (:check/id check))
       [(problem [:check/id]
                 (str "a check needs a keyword id, got " (pr-str (:check/id check))))])
     (when-not (keyword? (:check/operation check))
       [(problem [:check/operation]
                 "a check must name the operation it observes")])
     (when-not (some? (:check/revision check))
       [(problem [:check/revision]
                 "a check must name the artifact revision it is written against")])
     (when-not (contains? (set layers) (:check/layer check))
       [(problem [:check/layer]
                 (str "layer must be one of " (pr-str (vec layers))
                      ", got " (pr-str (:check/layer check))))])
     (when-not (contains? #{:present :absent} (:check/want check))
       [(problem [:check/want]
                 (str "want must be :present or :absent, got "
                      (pr-str (:check/want check))))])
     (when-let [s (:check/sources check)]
       (when-not (and (set? s) (seq s) (every? sources s))
         [(problem [:check/sources]
                   (str "sources must be a non-empty set drawn from " (pr-str sources)))]))
     (when-let [d (:check/depends-on check)]
       (when-not (and (vector? d) (every? keyword? d))
         [(problem [:check/depends-on] "depends-on must be a vector of check ids")])))))

(defn plan-problems
  "Structural problems with a whole plan, as [{:path [...] :problem str} ...].

   Beyond per-check shape it enforces the DAG's two invariants: every declared
   predecessor EXISTS, and no check is its own predecessor."
  [checks]
  (if-not (sequential? checks)
    [(problem [] "a plan is a sequence of checks")]
    (let [checks (vec checks)
          ids    (into #{} (keep :check/id) checks)
          dups   (->> checks (keep :check/id) frequencies
                      (keep (fn [[id n]] (when (> n 1) id))))
          ps     (concat
                  (mapcat (fn [i c]
                            (map #(update % :path (partial into [:checks i]))
                                 (check-problems c)))
                          (range) checks)
                  (for [id dups]
                    (problem [:checks]
                             (str "check id " (pr-str id) " is declared more than once")))
                  (for [[i c] (map-indexed vector checks)
                        :let   [deps (:check/depends-on c)]
                        :when  (and (vector? deps) (every? keyword? deps))
                        dep    deps
                        :when  (not (contains? ids dep))]
                    (problem [:checks i :check/depends-on]
                             (str "no such check " (pr-str dep))))
                  (for [[i c] (map-indexed vector checks)
                        :let   [id (:check/id c)
                                deps (:check/depends-on c)]
                        :when  (and id (vector? deps) (every? keyword? deps)
                                    (some #{id} deps))]
                    (problem [:checks i :check/depends-on]
                             (str "check " (pr-str id) " depends on itself"))))]
      (vec ps))))

(defn valid-plan? [checks] (empty? (plan-problems checks)))

;; ── identity: does this witness belong to this check? ────────────────────────

(defn- accepted-sources [check] (or (:check/sources check) sources))

(defn identity-mismatch
  "Why `evidence` is NOT a witness for `check` in `run-id`, or nil when it is.

   Exact matching on five things, in the order a report should explain them: the
   run, the operation, the request (when the check names one), the artifact
   revision, and the provenance. A stale UI and a correct one differ here, in
   `:stale-revision`; a harness probe and a browser request differ in
   `:foreign-provenance`."
  [run-id check evidence]
  (cond
    (not= run-id (:evidence/run evidence))
    :foreign-run

    (not= (:check/operation check) (:evidence/operation evidence))
    :foreign-operation

    (and (some? (:check/request check))
         (not= (:check/request check) (:evidence/request evidence)))
    :foreign-request

    (not= (:check/revision check) (:evidence/revision evidence))
    :stale-revision

    (not (contains? (accepted-sources check) (:evidence/source evidence)))
    :foreign-provenance

    :else nil))

(defn- witnesses
  "Partition the observations naming `check` into witnesses and rejections."
  [run-id check evidence]
  (reduce (fn [{:keys [ok rejected]} ev]
            (if (not= (:check/id check) (:evidence/check-id ev))
              {:ok ok :rejected rejected}
              (if-let [why (identity-mismatch run-id check ev)]
                {:ok ok
                 :rejected (conj rejected {:check/id    (:check/id check)
                                           :evidence-id (:evidence/id ev)
                                           :reason      why})}
                {:ok (conj ok ev) :rejected rejected})))
          {:ok [] :rejected []}
          evidence))

(defn- merge-witness
  "Collapse several valid witnesses of one check into the one the report shows.
   Errors and failures take priority. Among conflicting successful observations,
   choose the witness that violates `want`. For equal verdicts, choose the
   earliest `:evidence/at`."
  [want evs]
  (when (seq evs)
    (let [rank (fn [ev]
                 (let [observed (:evidence/observed ev)]
                   (case observed
                     :error 0
                     :fail 1
                     (if (= observed (if (= want :absent) :absent :ok)) 3 2))))]
      (first (sort-by (juxt rank #(or (:evidence/at %) 0)) evs)))))

;; ── judging one check ────────────────────────────────────────────────────────

(defn- verdict-of
  "Does `observed` satisfy `want`? -> [:passed|:failed reason]."
  [want observed]
  (cond
    (and (= want :present) (= observed :ok))     [:passed nil]
    (and (= want :absent)  (= observed :absent)) [:passed nil]
    (and (= want :present) (= observed :absent)) [:failed :expected-present-found-absent]
    (and (= want :absent)  (= observed :ok))     [:failed :expected-absent-found-present]
    (and (= want :absent)  (contains? #{:fail :error} observed))
    [:failed :absence-unconfirmed]
    (= observed :fail)  [:failed :observed-failure]
    (= observed :error) [:failed :observed-error]
    :else               [:failed :unsatisfied]))

(defn judge-check
  "Judge one check against the run's evidence. Returns a check row."
  [run-id check evidence]
  (let [{:keys [ok rejected]} (witnesses run-id check evidence)
        w    (merge-witness (:check/want check) ok)
        base {:check/id         (:check/id check)
              :check/layer      (:check/layer check)
              :check/operation  (:check/operation check)
              :check/want       (:check/want check)
              :check/depends-on (vec (:check/depends-on check))
              :rejected         rejected}]
    (if-not w
      (assoc base :check/status :incomplete :reason :no-witness)
      (let [[status reason] (verdict-of (:check/want check) (:evidence/observed w))]
        (assoc base
               :check/status status
               :witness {:evidence-id (:evidence/id w)
                         :source      (:evidence/source w)
                         :observed    (:evidence/observed w)
                         :at          (:evidence/at w)}
               :reason reason)))))

;; ── the declared DAG ─────────────────────────────────────────────────────────

(defn- ancestor-closure
  "Transitive `deps-of` from `id`, excluding `id` itself. Cycle-safe."
  [deps-of id]
  (loop [todo (vec (deps-of id)) seen #{}]
    (if-let [x (peek todo)]
      (if (contains? seen x)
        (recur (pop todo) seen)
        (recur (into (pop todo) (deps-of x)) (conj seen x)))
      (disj seen id))))

(defn- dag-index [rows]
  (let [by-id (into {} (keep (fn [r] (when (:check/id r) [(:check/id r) r]))) rows)]
    {:by-id   by-id
     :deps-of (fn [id] (get-in by-id [id :check/depends-on] []))
     :failed? (fn [id] (= :failed (get-in by-id [id :check/status])))}))

(defn- reaches?
  "Does `from` reach `to` through :check/depends-on? Cycle-safe."
  [deps-of from to]
  (contains? (ancestor-closure deps-of from) to))

(defn- explaining-ancestors
  "The failed predecessors that genuinely EXPLAIN `id`: those that reach it and
   are not in its own dependency cycle.

   Two checks that depend on each other are one failure, not two causes: neither
   is the other's antecedent, since a cycle has no first member. Excluding mutual
   reachability makes the rule well defined on a graph that is not a DAG, which
   a declaration mistaken enough to cycle still is."
  [deps-of failed? id]
  (->> (ancestor-closure deps-of id)
       (filter failed?)
       ;; MUTUAL reachability is the cycle test: an ancestor is dropped only
       ;; when it also reaches back to `id`. One-way reachability is what
       ;; makes it an ancestor in the first place, so testing that direction
       ;; would drop every ancestor and explain nothing.
       (remove #(reaches? deps-of % id))
       sort))

(defn earliest-failures
  "The demonstrated ROOT failures: failed rows with no failed ancestor that
   genuinely explains them (see `explaining-ancestors`).

   An `:incomplete` ancestor does not explain a failure and does not absorb it:
   an unwitnessed check is not a cause, so the failure keeps its own evidence
   rather than being blamed on a check nobody saw. Hence several independent
   branches each yield a failure."
  [rows]
  (let [{:keys [deps-of failed?]} (dag-index rows)]
    (->> rows
         (filter #(= :failed (:check/status %)))
         (filter #(empty? (explaining-ancestors deps-of failed? (:check/id %))))
         vec)))

(defn explained-failures
  "Failed rows a demonstrated ancestor failure accounts for, each naming the
   failed ancestor that explains it (lowest id order, for stability)."
  [rows]
  (let [{:keys [deps-of failed?]} (dag-index rows)]
    (->> rows
         (filter #(= :failed (:check/status %)))
         (keep (fn [r]
                 (when-let [ancs (seq (explaining-ancestors deps-of failed? (:check/id r)))]
                   {:check/id     (:check/id r)
                    :explained-by (first (map str ancs))})))
         vec)))

;; ── sensors: instrument gap vs dependency outage ─────────────────────────────

(defn- sensor-rows [run-id sensors]
  (filter #(= run-id (:sensor/run %)) sensors))

(defn sensor-findings
  "Readiness findings, keeping the three failures apart.

     :sensor/status :absent            -> :sensor-absent          (never there)
     :sensor/status :dependency-failed -> :dependency-unavailable (present, down)
     :sensor/status :ready             -> no finding

   Each finding is `{:kind .. :sensor/id .. :affects [check-id ..]}`."
  [run-id sensors]
  (into []
        (keep (fn [s]
                (case (:sensor/status s)
                  :absent
                  {:kind :sensor-absent
                   :sensor/id (:sensor/id s)
                   :affects (vec (:sensor/witnesses s))}
                  :dependency-failed
                  {:kind :dependency-unavailable
                   :sensor/id (:sensor/id s)
                   :dependency (:sensor/dependency s)
                   :affects (vec (:sensor/witnesses s))}
                  nil)))
        (sensor-rows run-id sensors)))

(defn- incomplete-cause
  "Why a check has no witness, told apart from a real boundary failure. A check
   whose sensor was absent is an INSTRUMENTATION gap; one whose sensor failed on
   a dependency is an observed infrastructure failure.

   ALWAYS a keyword, and ALWAYS one of :no-witness, :sensor-absent or
   :dependency-unavailable. When a dependency is named, the finding itself (which
   carries :sensor/id and :dependency) is in `:report/sensors`; keeping the cause
   a token makes `get-in` on `:report/causes` total, so a caller never has to
   branch on whether it got a keyword or a pair."
  [check-id findings]
  (let [hit (filter #(some #{check-id} (:affects %)) findings)
        dep (first (filter #(= :dependency-unavailable (:kind %)) hit))]
    (cond
      dep                                       :dependency-unavailable
      (some #(= :sensor-absent (:kind %)) hit)  :sensor-absent
      :else                                     :no-witness)))

;; ── the report ───────────────────────────────────────────────────────────────

(defn diagnose
  "Normalise a run and diagnose its failed boundaries. Pure; returns plain EDN.

   `run-id`  the run under judgement.
   `plan`    its expected checks (see the ns docstring).
   `run`     `{:evidence [..] :sensors [..]}`, or a producing adapter's raw map
             (normalised by `read-run`).

   Returns

     {:report/run        run-id
      :report/status     :passed | :failed | :incomplete
      :report/pass?      bool
      :report/checks     [row ..]        ; every check, judged
      :report/failures   [failure ..]    ; earliest demonstrated only
      :report/explained  [..]            ; failures a predecessor accounts for
      :report/incomplete [check-id ..]
      :report/causes     {check-id cause}
      :report/rejected   [..]            ; witnesses refused by identity
      :report/sensors    [finding ..]}

   `:report/status :incomplete` means nothing was demonstrated to fail and at
   least one check was never witnessed -- strictly different from `:passed`."
  [run-id plan run]
  (let [run       (if (or (contains? run :evidence) (contains? run :sensors))
                    run
                    (read-run run))
        evidence  (vec (:evidence run))
        sensors   (vec (map normalize-sensor (:sensors run)))
        findings  (sensor-findings run-id sensors)
        rows      (mapv #(judge-check run-id % evidence) plan)
        rejected  (into [] (mapcat :rejected) rows)
        failures  (earliest-failures rows)
        explained (explained-failures rows)
        incomplete (into [] (comp (filter #(= :incomplete (:check/status %)))
                                  (map :check/id))
                         rows)
        causes    (into {} (map (fn [id] [id (incomplete-cause id findings)])) incomplete)
        any-failed? (boolean (some #(= :failed (:check/status %)) rows))]
    {:report/run        run-id
     :report/status     (cond any-failed? :failed
                              (seq incomplete) :incomplete
                              :else :passed)
     :report/pass?      (and (not any-failed?) (empty? incomplete))
     :report/checks     rows
     :report/failures   failures
     :report/explained  explained
     :report/incomplete incomplete
     :report/causes     causes
     :report/rejected   rejected
     :report/sensors    findings}))

;; ── boundary verdicts ────────────────────────────────────────────────────────

(defn boundary
  "One earliest failure reduced to its boundary and the provenance behind it."
  [failure]
  (let [w (:witness failure)]
    {:check/id  (:check/id failure)
     :layer     (:check/layer failure)
     :operation (:check/operation failure)
     :reason    (:reason failure)
     :source    (:source w)
     :observed  (:observed w)
     :at        (:at w)}))

(defn boundaries
  "Earliest failures reduced to boundaries, deduplicated by (layer, operation) so
   two checks breaking on one boundary read once."
  [report]
  (reduce (fn [acc b]
            (if (some #(and (= (:layer %) (:layer b))
                            (= (:operation %) (:operation b)))
                      acc)
              acc
              (conj acc b)))
          [] (map boundary (:report/failures report))))

(defn summary
  "A one-line, human-readable account of a report -- for logs, not for parsing."
  [report]
  (let [n  (fn [k] (count (get report k)))
        st (:report/status report)]
    (str "run " (pr-str (:report/run report)) " " (name st)
         " -- " (n :report/failures) " earliest failure(s), "
         (n :report/incomplete) " incomplete, "
         (n :report/rejected) " rejected witness(es)"
         (when-let [bs (seq (boundaries report))]
           (str "; boundaries: " (str/join ", " (map (comp name :layer) bs)))))))

(mc/=> judge-check      [:=> [:cat :any :map [:sequential :map]] :map])
(mc/=> earliest-failures [:=> [:cat [:sequential :map]] [:sequential :map]])
(mc/=> sensor-findings  [:=> [:cat :any [:sequential :map]] [:sequential :map]])
(mc/=> read-run         [:=> [:cat :map] :map])
(mc/=> normalize-sensor [:=> [:cat [:maybe :map]] :map])
(mc/=> normalize-observation [:=> [:cat [:maybe :map]] :map])
(mc/=> check-problems
       [:=> [:cat :any] [:sequential [:map [:path [:vector :any]] [:problem :string]]]])
(mc/=> plan-problems
       [:=> [:cat :any] [:vector [:map [:path [:vector :any]] [:problem :string]]]])
(mc/=> valid-plan? [:=> [:cat :any] :boolean])
(mc/=> identity-mismatch
       [:=> [:cat :any :map :map]
        [:maybe [:enum :foreign-run :foreign-operation :foreign-request
                 :stale-revision :foreign-provenance]]])
(mc/=> explained-failures
       [:=> [:cat [:sequential :map]]
        [:vector [:map [:check/id :keyword] [:explained-by :string]]]])
(mc/=> diagnose
       [:=> [:cat :any [:sequential :map] :map]
        [:map [:report/run :any]
         [:report/status [:enum :passed :failed :incomplete]]
         [:report/pass? :boolean]
         [:report/checks [:vector :map]]
         [:report/failures [:vector :map]]
         [:report/explained [:vector :map]]
         [:report/incomplete [:vector :keyword]]
         [:report/causes :map]
         [:report/rejected [:vector :map]]
         [:report/sensors [:vector :map]]]])
(mc/=> boundary [:=> [:cat :map] :map])
(mc/=> boundaries [:=> [:cat :map] [:vector :map]])
(mc/=> summary [:=> [:cat :map] :string])
