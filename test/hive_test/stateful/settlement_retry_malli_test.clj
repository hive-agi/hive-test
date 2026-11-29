(ns hive-test.stateful.settlement-retry-malli-test
  "Executable reference producer: a projected Malli command contract drives the
   existing stateful checker, with an independent exactly-once model oracle."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-test.stateful :as sf]
            [malli.core :as m]
            [malli.registry :as mr]))

;; This fixture is deliberately test-owned: production contracts and command IDs
;; are projected together into hive-schemas' registry, without adding a dependency
;; on hive-domain or changing either shared producer.
(def ^:private command-schema-key ::CommandId)
(def ^:private args-schema-key ::CommandArgs)
(def ^:private model-schema-key ::SettlementState)
(def ^:private projected-schemas
  {::OperationKey [:string {:min 1 :max 24}]
   ;; This enum is the authoritative command-ID projection; consumers derive IDs
   ;; from it using command-ids rather than declaring a second list.
   command-schema-key [:enum :submit :commit :lose-reply :retry]
   args-schema-key [:map [:operation-key ::OperationKey]]
   model-schema-key
   [:map [:submitted? :boolean]
    [:reply [:enum :none :pending :lost :received]]
    [:effects [:vector ::OperationKey]]
    [:seen-keys [:set ::OperationKey]]
    [:operation-key [:maybe ::OperationKey]]]
   ::UnavailableGenerator [:fn {:error/message "no generator for this predicate"}
                           (constantly true)]})

(defn- projected-registry []
  (mr/composite-registry (m/default-schemas) projected-schemas))

(defn- compile-projection [schema]
  (m/schema (get projected-schemas schema) {:registry (projected-registry)}))

(defn- command-ids
  "Command identifiers from the projected Malli enum."
  []
  (vec (m/children (compile-projection command-schema-key))))

(defn- draw
  "Compile the projected form against Malli defaults + this consumer's registry,
   then feed the compiled Schema to hive-schemas' seeded-cases API. Invalid
   refs and valid-but-unavailable generators remain distinct outcomes."
  [schema seed n]
  (if-not (contains? projected-schemas schema)
    {:status :invalid :schema schema}
    (try
      {:status :generated
       :values (vec (vals (hst/seeded-cases (compile-projection schema) seed n)))}
      (catch Exception e
        {:status :unavailable :schema schema
         :cause (.getMessage e) :data (ex-data e)}))))

(defn- commit-effect
  "Model one durable effect, keyed by the caller's operation key."
  [model operation-key deduplicate?]
  (let [already-seen? (contains? (:seen-keys model) operation-key)]
    (-> model
        (assoc :reply :pending)
        (cond-> (or (not deduplicate?) (not already-seen?))
          (update :effects conj operation-key))
        (update :seen-keys conj operation-key))))

(defn- settlement-machine
  "Independent finite model for a lost reply and retry. `deduplicate?` false is
   the deliberately incorrect implementation: the retry repeats the durable
   effect instead of using the already-recorded idempotency key."
  [operation-key deduplicate?]
  (let [args {:operation-key operation-key}
        with-args (fn [_id] (fn [_] [args]))]
    {:init (fn [] {:submitted? false
                   :reply :none
                   :effects []
                   :seen-keys #{}
                   :operation-key nil})
     :commands
     {:submit {:args (with-args :submit)
               :pre (fn [{:keys [submitted?]} _] (not submitted?))
               :next (fn [m {:keys [operation-key]}]
                       (assoc m :submitted? true :operation-key operation-key))}
      :commit {:args (with-args :commit)
               :pre (fn [m a]
                      (and (:submitted? m) (= :none (:reply m))
                           (= (:operation-key m) (:operation-key a))))
               :next (fn [m {:keys [operation-key]}]
                       (commit-effect m operation-key deduplicate?))}
      :lose-reply {:args (with-args :lose-reply)
                   :pre (fn [{:keys [reply]} _] (= :pending reply))
                   :next (fn [m _] (assoc m :reply :lost))}
      :retry {:args (with-args :retry)
              :pre (fn [m a]
                     (and (= :lost (:reply m))
                          (= (:operation-key m) (:operation-key a))))
              :next (fn [m {:keys [operation-key]}]
                      (-> (commit-effect m operation-key deduplicate?)
                          (assoc :reply :received)))}}
     :invariants
     {;; Structural contract oracle consumes the same projected Malli form.
      :state-conforms? (hst/model-step (compile-projection model-schema-key))
      ;; Independent business oracle: one durable effect per operation key.
      :at-most-one-effect-per-operation
      (fn [{:keys [effects]}]
        (= (count effects) (count (distinct effects))))}
     :goals {:reply-received (fn [{:keys [reply]}] (= :received reply))}}))

(defn- check-with-seed [seed deduplicate?]
  (let [{:keys [values] :as drawn} (draw args-schema-key seed 1)]
    (when (= :generated (:status drawn))
      (sf/check (settlement-machine (:operation-key (first values)) deduplicate?)))))

(deftest projected-malli-command-contract-drives-stateful-retry-check
  (testing "projected registry compiles and seeded command/value draws replay"
    (let [command-ids (command-ids)
          seed 20261129
          first-draw (draw args-schema-key seed 4)
          replay (draw args-schema-key seed 4)
          command-samples (draw command-schema-key seed 32)
          ids (set (:values command-samples))]
      (is (= :generated (:status first-draw)) (pr-str first-draw))
      (is (= (:values first-draw) (:values replay)))
      (is (= 4 (count (:values first-draw))))
      (is (every? #(m/validate (compile-projection args-schema-key) %) (:values first-draw)))
      (is (= :generated (:status command-samples)))
      (is (= (set command-ids) ids))
      (is (every? #(m/validate (compile-projection command-schema-key) %) ids))))
  (testing "invalid contract refs and unavailable generators are distinct outcomes"
    (is (= :invalid (:status (draw ::NotRegistered 7 2))))
    (is (= :unavailable (:status (draw ::UnavailableGenerator 7 2))))
    (is (= :generated (:status (draw args-schema-key 7 2)))))
  (testing "the independent exactly-once oracle passes good retries and kills a duplicate"
    (let [seed 20261129
          args (first (:values (draw args-schema-key seed 1)))
          good (check-with-seed seed true)
          bad (check-with-seed seed false)
          violation (first (:invariant-violations bad))
          expected [[:submit args] [:commit args] [:lose-reply args] [:retry args]]]
      (is (:ok? good) (sf/report-str good))
      (is (= 5 (:states good)))
      (is (false? (:truncated? good)))
      (is (false? (:ok? bad)))
      (is (= :at-most-one-effect-per-operation (:invariant violation)))
      (is (= expected (:path violation)))
      (is (= expected (:path (first (:invariant-violations
                                     (check-with-seed seed false))))))
      (is (re-find #"INVARIANT BROKEN" (sf/report-str bad))))))
