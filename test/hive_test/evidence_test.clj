(ns hive-test.evidence-test
  "hive-test.evidence over a real Planos-shaped run, and the five cases the plan
   names: mixed identity, absence, bad readiness, a stale UI, and two parallel
   failures. Plus the DAG rules (a missing witness accuses nobody), the reader
   edge that folds the compose fixture-evidence vocabulary, and the persisted
   form of the same verdicts through the store port.

   Plan: [[20261128195557-2102d684]] step evidence-diagnosis."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.evidence :as ev]
            [hive-test.evidence.port :as port]
            [hive-test.evidence.store :as store]
            [hive-test.evidence.store-contract :as sc]
            [clojure.set :as set]))

;; SPDX-License-Identifier: MIT

(def ^:private run :run/planos-1)

;; ── a Planos writer plan ─────────────────────────────────────────────────────
;; client -> api -> persistence -> read-model -> render, in that order, which is
;; also the order a failure propagates. One infrastructure check nobody watches.

(defn- check [id layer & {:as opts}]
  (merge {:check/id id
          :check/case :flowers/create-item
          :check/operation :flowers/create-item
          :check/request :req/create-post
          :check/revision 7
          :check/layer layer
          :check/want :present}
         opts))

(def writer-plan
  [{:check/id :c/dispatch :check/case :flowers/create-item :check/step 1
    :check/operation :flowers/create-item :check/request :req/create-post
    :check/revision 7 :check/layer :client :check/want :present}
   (check :c/api-post :api :check/depends-on [:c/dispatch])
   (check :c/persisted :persistence :check/depends-on [:c/api-post])
   (check :c/readback :read-model :check/depends-on [:c/persisted])
   (check :c/rendered :render :check/depends-on [:c/readback])
   (check :c/infra :infrastructure :check/depends-on [])])

(defn- obs
  "One observation of `check` in this run.

   `operation` defaults to the operation the plan's writer checks pin; a plan
   with other operations passes its own, because identity matching compares the
   operation exactly and an invented one would be refused as foreign."
  ([id observed] (obs id observed {}))
  ([id observed {:keys [revision source operation request run* at]
                 :or   {revision 7 source :browser operation :flowers/create-item
                        request :req/create-post run* run at 1000}}]
   {:evidence/id (random-uuid)
    :evidence/run run*
    :evidence/check-id id
    :evidence/operation operation
    :evidence/request request
    :evidence/revision revision
    :evidence/source source
    :evidence/observed observed
    :evidence/at at}))

(defn- obs-for
  "An observation whose operation, request and run are read OFF `check` -- the
   right witness for a check, whatever operation it pins."
  [check observed]
  (obs (:check/id check) observed
       {:operation (:check/operation check)
        :request   (:check/request check)}))

;; ── all green ────────────────────────────────────────────────────────────────

(deftest a-fully-observed-run-passes
  (let [r (ev/diagnose run writer-plan
                       {:evidence (mapv #(obs-for % :ok) writer-plan)
                        :sensors  []})]
    (is (= :passed (:report/status r)))
    (is (true? (:report/pass? r)))
    (is (empty? (:report/failures r)))
    (is (empty? (:report/incomplete r)))))

;; ── 1. mixed identity: stale, foreign, wrong-op, wrong-provenance ────────────

(deftest a-foreign-run-never-witnesses
  (let [r (ev/diagnose run writer-plan
                       {:evidence [(obs :c/dispatch :ok {:run* :run/other})]
                        :sensors  []})]
    (testing "the client check has no witness of its own"
      (is (= :incomplete (:check/status (first (:report/checks r))))))
    (testing "and the foreign one is reported, not silently dropped"
      (is (= [:foreign-run] (map :reason (:report/rejected r)))))))

(deftest a-stale-revision-is-a-stale-ui-not-a-failure
  (let [r (ev/diagnose run writer-plan
                       {:evidence [(obs :c/rendered :ok {:revision 6})]
                        :sensors  []})]
    (is (= :incomplete (:report/status r))
        "nothing demonstrated a failure; the witness was refused")
    (is (= [:stale-revision] (map :reason (:report/rejected r))))
    (is (= :incomplete (:check/status (last (:report/checks r)))))
    (is (= :no-witness (get-in r [:report/causes :c/rendered])))))

(deftest a-harness-probe-is-not-a-browser-witness
  (let [plan [(assoc (check :c/dispatch :client) :check/sources #{:browser})]
        r    (ev/diagnose run plan
                          {:evidence [(obs :c/dispatch :ok {:source :harness})]})]
    (is (= :incomplete (:report/status r)))
    (is (= [:foreign-provenance] (map :reason (:report/rejected r))))))

(deftest wrong-operation-and-request-are-identity-breaks
  (let [r (ev/diagnose run [(check :c/api-post :api)]
                       {:evidence [(obs :c/api-post :ok {:operation :op/other})
                                   (obs :c/api-post :ok {:request :req/other})]})]
    (is (= [:foreign-operation :foreign-request]
           (map :reason (:report/rejected r))))))

;; ── 2. absence: no witness, and a positive :absent ───────────────────────────

(deftest a-positive-absence-satisfies-a-want-absent-check
  (let [plan [{:check/id :c/no-dup :check/operation :flowers/create-item
               :check/revision 7 :check/layer :persistence :check/want :absent}]
        r    (ev/diagnose run plan {:evidence [(obs :c/no-dup :absent)]})]
    (is (= :passed (:report/status r)))
    (is (true? (:report/pass? r)))))

(deftest exact-positive-witness-defeats-expected-absence
  (let [plan [{:check/id :c/no-dup :check/operation :flowers/create-item
               :check/revision 7 :check/layer :persistence :check/want :absent}]
        r    (ev/diagnose run plan
                          {:evidence [(obs :c/no-dup :absent {:at 1000})
                                      (obs :c/no-dup :ok {:at 2000})]})
        row  (first (:report/checks r))]
    (is (= :failed (:report/status r)))
    (is (= :expected-absent-found-present (:reason row)))
    (is (= :ok (get-in row [:witness :observed])))
    (is (= 2000 (get-in row [:witness :at])))))

(deftest malformed-dependencies-are-reported-without-traversal
  (let [check {:check/id :c/invalid-deps :check/operation :op/invalid-deps
               :check/revision 7 :check/layer :client :check/want :present
               :check/depends-on 5}]
    (is (= [{:path [:checks 0 :check/depends-on]
             :problem "depends-on must be a vector of check ids"}]
           (ev/plan-problems [check])))))

(deftest absence-where-presence-was-required-is-a-failure
  (let [r (ev/diagnose run [(check :c/persisted :persistence)]
                       {:evidence [(obs :c/persisted :absent)]})]
    (is (= :failed (:report/status r)))
    (is (= [:expected-present-found-absent] (map :reason (:report/failures r))))))

(deftest no-witness-and-an-absent-observation-are-not-the-same
  (let [watched (ev/diagnose run [(check :c/persisted :persistence)]
                             {:evidence [(obs :c/persisted :absent)]})
        unwatched (ev/diagnose run [(check :c/persisted :persistence)]
                               {:evidence []})]
    (is (= :failed (:report/status watched)))
    (is (= :incomplete (:report/status unwatched)))
    (is (= :no-witness (get-in unwatched [:report/causes :c/persisted])))))

;; ── 3. bad readiness: absent sensor vs failed dependency ─────────────────────

(deftest an-absent-sensor-is-an-instrumentation-gap
  (let [r (ev/diagnose run [(check :c/rendered :render)]
                       {:evidence []
                        :sensors  [{:sensor/id :sensor/browser :sensor/run run
                                    :sensor/status :absent
                                    :sensor/witnesses [:c/rendered]}]})]
    (is (= :incomplete (:report/status r)))
    (is (= [:sensor-absent] (map :kind (:report/sensors r))))
    (is (= :sensor-absent (get-in r [:report/causes :c/rendered])))))

(deftest a-failed-dependency-is-an-observed-infrastructure-failure
  (let [r (ev/diagnose run [(check :c/persisted :persistence)]
                       {:evidence []
                        :sensors  [{:sensor/id :sensor/db :sensor/run run
                                    :sensor/status :dependency-failed
                                    :sensor/dependency :svc/postgres
                                    :sensor/witnesses [:c/persisted]}]})]
    (is (= :incomplete (:report/status r)))
    (is (= [:dependency-unavailable] (map :kind (:report/sensors r))))
    (testing "the cause names the dependency, not a bare gap"
      (is (= :dependency-unavailable (get-in r [:report/causes :c/persisted])))
      (is (= :svc/postgres
             (:dependency (first (:report/sensors r))))))))

(deftest absence-and-dependency-failure-are-distinguished
  (let [r (ev/diagnose run [(check :c/rendered :render) (check :c/persisted :persistence)]
                       {:evidence []
                        :sensors  [{:sensor/id :sensor/browser :sensor/run run
                                    :sensor/status :absent :sensor/witnesses [:c/rendered]}
                                   {:sensor/id :sensor/db :sensor/run run
                                    :sensor/status :dependency-failed
                                    :sensor/dependency :svc/postgres
                                    :sensor/witnesses [:c/persisted]}]})
        kinds (into #{} (map :kind (:report/sensors r)))]
    (is (= #{:sensor-absent :dependency-unavailable} kinds))
    (is (= :sensor-absent (get-in r [:report/causes :c/rendered])))
    (is (= :dependency-unavailable (get-in r [:report/causes :c/persisted])))))

;; ── 4. two parallel failures keep both, and neither is blamed on the other ───

(defn- fork-plan []
  [{:check/id :c/root :check/operation :op/root :check/revision 7
    :check/layer :client :check/want :present}
   {:check/id :c/left :check/operation :op/left :check/revision 7
    :check/layer :api :check/want :present :check/depends-on [:c/root]}
   {:check/id :c/left-deep :check/operation :op/left-deep :check/revision 7
    :check/layer :persistence :check/want :present :check/depends-on [:c/left]}
   {:check/id :c/right :check/operation :op/right :check/revision 7
    :check/layer :render :check/want :present :check/depends-on [:c/root]}
   {:check/id :c/right-deep :check/operation :op/right-deep :check/revision 7
    :check/layer :read-model :check/want :present :check/depends-on [:c/right]}])

(defn- obs-of
  "Witness `id` of the fork plan, carrying that check's own operation."
  [id observed]
  (obs-for (first (filter #(= id (:check/id %)) (fork-plan))) observed))

(deftest two-independent-branches-fail-independently
  (let [r (ev/diagnose run (fork-plan)
                       {:evidence [(obs-of :c/root :ok)
                                   (obs-of :c/left :error)
                                   (obs-of :c/left-deep :fail)
                                   (obs-of :c/right :fail)
                                   (obs-of :c/right-deep :fail)]})
        earliest (set (map :check/id (:report/failures r)))]
    (is (= :failed (:report/status r)))
    (is (= #{:c/left :c/right} earliest)
        "the two branch roots are the earliest; their descendants are explained")
    (is (= #{:c/left-deep :c/right-deep}
           (set (map :check/id (:report/explained r))))
        "both descendants are attributed to a demonstrated ancestor")))

(deftest a-missing-witness-never-explains-a-failure
  (let [plan (fork-plan)
        ;; :c/root is UNWITNESSED and :c/left's only ancestor. Nothing is
        ;; attributed to :c/root -- it is not a cause, it is unmeasured -- so
        ;; :c/left stands as an earliest failure in its own right, and only
        ;; :c/left-deep, whose OWN ancestor (:c/left) was demonstrated failed,
        ;; is explained.
        r (ev/diagnose run plan
                       {:evidence [(obs-of :c/left :fail)
                                   (obs-of :c/left-deep :fail)]})]
    (is (= :failed (:report/status r))
        "a demonstrated failure outranks an unmeasured check")
    (is (= [:c/left] (map :check/id (:report/failures r)))
        "the unwitnessed ancestor explains nothing, so :c/left is earliest")
    (is (= [{:check/id :c/left-deep :explained-by ":c/left"}]
           (:report/explained r))
        "only a DEMONSTRATED ancestor explains a descendant")
    (is (= [:c/root :c/right :c/right-deep]
           (->> (:report/checks r)
                (filter #(= :incomplete (:check/status %)))
                (map :check/id)))
        "every unwitnessed check is incomplete")))

(deftest a-failure-under-an-incomplete-ancestor-still-stands-alone
  (let [r (ev/diagnose run (fork-plan)
                       {:evidence [(obs-of :c/left :fail)
                                   (obs-of :c/left-deep :fail)
                                   (obs-of :c/root :fail)]})]
    (is (= :failed (:report/status r)))
    (is (= [:c/root] (map :check/id (:report/failures r)))
        ":c/root is demonstrated failed and absorbs its descendants")))

(deftest cycles-terminate
  (let [plan [{:check/id :c/a :check/operation :op/a :check/revision 7
               :check/layer :client :check/want :present :check/depends-on [:c/b]}
              {:check/id :c/b :check/operation :op/b :check/revision 7
               :check/layer :api :check/want :present :check/depends-on [:c/a]}]
        ;; both carry their OWN operation: the cycle is in :check/depends-on,
        ;; the identity comparison is unaffected by it
        r (ev/diagnose run plan
                       {:evidence [(obs :c/a :fail {:operation :op/a})
                                   (obs :c/b :fail {:operation :op/b})]})]
    (is (= :failed (:report/status r)))
    (is (= 2 (count (:report/checks r))))
    (is (= 2 (count (:report/failures r)))
        "a cycle has no first member, so both stand as earliest")))

;; ── boundaries ──────────────────────────────────────────────────────────────

(deftest the-earliest-failure-names-its-boundary-and-witness
  (let [r (ev/diagnose run writer-plan
                       {:evidence (concat (mapv #(obs-for % :ok)
                                                (take 3 writer-plan))
                                          [(obs :c/persisted :fail)
                                           (obs :c/readback :fail)])
                        :sensors []})
        bs (ev/boundaries r)]
    (is (= :failed (:report/status r)))
    (is (= [(dissoc (ev/boundary (first (:report/failures r))) :at)]
           (map #(dissoc % :at) bs)))
    (is (= {:check/id :c/persisted :layer :persistence
            :operation :flowers/create-item :reason :observed-failure
            :source :browser :observed :fail}
           (dissoc (first bs) :at)))
    (is (= 1 (count bs)) "one boundary, read once")))

;; ── the reader edge: the compose adapter's vocabulary ───────────────────────

(deftest the-compose-fixture-vocabulary-folds-onto-the-portable-one
  (let [raw {:fixture/run run
             :fixture/readiness {:readiness/ready? false
                                 :readiness/required [:db :web]
                                 :readiness/not-ready {:db {:state :down}}}
             :fixture/sensors {:http {:sensor/status :available}
                               :browser {:sensor/status :unavailable
                                         :sensor/reason :compose/no-browser-harness}
                               :trace {:sensor/status :dependency-failed
                                       :sensor/reason :compose/timeout}}
             :fixture/readbacks [{:readback/id :c/readback
                                  :readback/source :api
                                  :readback/expected 1
                                  :readback/observed 1
                                  :readback/agree? true}]
             :fixture/joins [{:join/run run :join/test-id :c/rendered
                              :join/operation :flowers/create-item
                              :join/revision 7 :join/errors 0}]}
        norm (ev/read-run raw)]
    (is (= {:sensor/http :ready :sensor/browser :absent}
           (into {} (map (juxt :sensor/id :sensor/status))
                 (filter #(#{:sensor/http :sensor/browser} (:sensor/id %))
                         (:sensors norm))))
        ":available -> :ready, :unavailable -> :absent")
    (is (some #(and (= :dependency-failed (:sensor/status %))
                    (= :sensor/trace (:sensor/id %)))
              (:sensors norm)))
    (testing "the not-ready service becomes a failed-dependency sensor"
      (is (some #(and (= :dependency-failed (:sensor/status %))
                      (= :db (:sensor/dependency %)))
                (:sensors norm))))
    (testing "a readback is an observation, not readiness"
      (let [rb (first (filter #(= :c/readback (:evidence/check-id %))
                              (:evidence norm)))]
        (is (= :ok (:evidence/observed rb)))
        (is (= :api (:evidence/source rb)))))
    (testing "a join is a harness observation"
      (let [j (first (filter #(= :c/rendered (:evidence/check-id %))
                             (:evidence norm)))]
        (is (= :ok (:evidence/observed j)))
        (is (= :harness (:evidence/source j)))))))

(deftest a-compose-run-diagnoses-through-read-run
  (let [raw {:fixture/run run
             :fixture/sensors {:browser {:sensor/status :available}}
             ;; a join must name the operation it witnessed, or it witnesses
             ;; nothing (it is refused as :foreign-operation, by design)
             :fixture/joins [{:join/run run :join/test-id :c/rendered
                              :join/operation :flowers/create-item
                              :join/revision 7 :join/errors 0}]}
        ;; a join carries no request id, so this check pins none: identity
        ;; matching compares the request only when the check names one.
        plan [(dissoc (check :c/rendered :render) :check/request)]
        r   (ev/diagnose run plan raw)]
    (is (= :passed (:report/status r))
        "a healthy join witnesses the render check")
    (is (= :harness (get-in r [:report/checks 0 :witness :source]))
        "recorded as harness evidence, not as a browser request")))

;; ── persisted: the same verdicts over the store port ────────────────────────

(deftest the-store-yields-the-same-answer-as-the-pure-core
  (let [evidence (mapv #(obs (:check/id %) :ok) (take 4 writer-plan))
        pure     (ev/diagnose run writer-plan {:evidence evidence})
        s        (store/memory-store)
        _        (store/store-plan! s run writer-plan)
        _        (store/store-run! s run {:evidence evidence :sensors []})
        persisted (ev/diagnose run writer-plan
                               {:evidence (port/-facts-of s run)
                                :sensors  []})]
    (is (= (:report/status pure) (:report/status persisted)))
    (is (= (set (map :check/status (:report/checks pure)))
           (set (map :check/status (:report/checks persisted)))))))

(deftest a-datalog-query-over-the-persisted-run-answers-the-run-facts
  (let [s (store/memory-store)]
    (store/store-plan! s run writer-plan)
    (store/store-run! s run {:evidence [(obs :c/dispatch :ok)
                                       (obs :c/api-post :fail)] :sensors []})
    (testing "which checks has this run observed?"
      (is (= #{[:c/dispatch] [:c/api-post]}
             (port/-query s '{:find [?c]
                              :where [[?e :fact/run ?r]
                                      [?e :evidence/check-id ?c]]} [run]))))
    (testing "and which of those failed?"
      (is (= #{[:c/api-post]}
             (port/-query s '{:find [?c]
                              :where [[?e :fact/run ?r]
                                      [?e :evidence/check-id ?c]
                                      [?e :evidence/observed :fail]]} [run]))))))

;; ── the store itself passes the shipped conformance suite ───────────────────

(deftest the-memory-store-passes-the-conformance-suite
  (binding [sc/*store-factory* store/memory-store]
    (let [{:keys [fail error]} (clojure.test/run-tests
                                'hive-test.evidence.store-contract)]
      (is (zero? (+ fail error)) "the default store conforms to its own port"))))

;; ── a stable check id across runs: two runs, two snapshots, neither evicted ──

(deftest the-same-check-id-in-two-runs-preserves-both
  (let [s     (store/memory-store)
        other :run/planos-2
        ;; ONE check id, stable -- it identifies the DECLARED check, not a run.
        plan  [(check :c/persisted :persistence)]
        _     (store/store-plan! s run plan)
        _     (store/store-run! s run {:evidence [(obs :c/persisted :ok)] :sensors []})
        ;; a second run replays the same check and FAILS it; the first passed.
        _     (store/store-plan! s other plan)
        _     (store/store-run! s other {:evidence [(obs :c/persisted :fail
                                                         {:run* other})]
                                        :sensors []})]
    (testing "each run keeps its own snapshot of the shared check id"
      (is (some #(and (= :check (:fact/kind %)) (= :c/persisted (:check/id %)))
                (port/-facts-of s run)))
      (is (some #(and (= :check (:fact/kind %)) (= :c/persisted (:check/id %)))
                (port/-facts-of s other))))
    (testing "a replay answers with ITS run, not the latest case written"
      (is (= :passed (:report/status
                      (ev/diagnose run plan {:evidence (port/-facts-of s run)
                                             :sensors  []}))))
      (is (= :failed (:report/status
                      (ev/diagnose other plan
                                   {:evidence (port/-facts-of s other)
                                    :sensors  []})))))))

(deftest the-store-stamps-its-own-kind-and-nothing-else-decides-it
  (let [s (store/memory-store)
        ;; a caller LIES about the kind; the store must overrule it by identity
        lie (assoc (check :c/persisted :persistence) :fact/kind :evidence)
        _   (port/-store-facts! s run [lie])
        f   (first (port/-facts-of s run))]
    (is (= :check (:fact/kind f)) "kind is stamped from the identity key, not trusted")
    (is (= run (:fact/run f)))))

(deftest store-metadata-is-not-observable-without-naming-it
  (let [s (store/memory-store)
        _ (store/store-plan! s run [(check :c/dispatch :client)])
        _ (store/store-run! s run {:evidence [(obs :c/dispatch :ok)] :sensors []})
        public-keys (into #{} (mapcat keys (port/-facts-of s run)))]
    (testing "the portable read surface answers run/check/observation facts"
      (is (contains? public-keys :evidence/check-id))
      (is (contains? public-keys :evidence/observed)))
    (testing "internal store/database metadata is NOT observable"
      ;; the attribute is a legal keyword, so the grammar accepts it; the
      ;; guarantee is that no internal metadata is ever a FACT, so the answer
      ;; is an honest empty set -- never a leaked :db/id, entity id or hash.
      (doseq [q ['{:find [?h] :where [[?e :db/id ?h]]}
                 '{:find [?h] :where [[?e :db/hash ?h]]}
                 '{:find [?h] :where [[?e :nrepl/port ?h]]}]]
        (is (empty? (port/-query s q []))
            (str "no internal metadata leaks for " (pr-str q))))
      (is (not-any? #(contains? % :db/id) (port/-facts-of s run))))
    (testing "and the PUBLIC facts still join and match"
      (is (= #{[:c/dispatch :ok]}
             (port/-query s '{:find [?c ?o]
                              :where [[?e :check/id ?c]
                                      [?f :evidence/check-id ?c]
                                      [?f :evidence/observed ?o]]} []))))))

;; ── properties ──────────────────────────────────────────────────────────────

(def ^:private layers-l (vec ev/layers))

(defn- gen-plan []
  (let [ids (mapv #(keyword "c" (str "k" %)) (range 1 5))]
    (gen/fmap
     (fn [specs]
       (mapv (fn [id [layer deps]]
               {:check/id id :check/operation (keyword "op" (name id))
                :check/revision 7 :check/layer layer :check/want :present
                :check/depends-on (vec deps)})
             ids specs))
     (gen/vector (gen/tuple (gen/elements layers-l)
                            (gen/elements [[] [:c/k1] [:c/k2]])) 4))))

(defn- acyclic? [plan]
  (let [deps  (into {} (map (juxt :check/id :check/depends-on) plan))
        reach (fn reach [id seen]
                (if (seen id)
                  true
                  (boolean (some #(reach % (conj seen id)) (get deps id)))))]
    (not-any? #(reach % #{}) (map :check/id plan))))

(defspec earliest-failures-is-a-subset-of-failures 100
  (prop/for-all [plan (gen-plan)
                 modes (gen/vector (gen/elements [:ok :fail]) 4)]
    (let [evidence (mapv (fn [c m]
                          {:evidence/id (random-uuid) :evidence/run run
                           :evidence/check-id (:check/id c)
                           :evidence/operation (:check/operation c)
                           :evidence/revision 7 :evidence/source :browser
                           :evidence/observed m :evidence/at 1})
                        plan modes)
          r (ev/diagnose run plan {:evidence evidence})
          fails (into #{} (map :check/id (:report/failures r)))
          all-failed (into #{} (comp (filter #(= :failed (:check/status %)))
                                     (map :check/id))
                           (:report/checks r))]
      (and (set/subset? fails all-failed)
           (or (empty? all-failed) (seq fails))
           (= all-failed
              (into fails (map :check/id (:report/explained r))))))))
