(ns hive-test.evidence.store
  "The default evidence store: EDN facts in memory, behind `IEvidenceStore`.

   This is the portable core's own backend, and the ORACLE an adapter is proven
   against: `-query` here is just `port/solve`, so a host adapter that agrees
   with this store on the same facts and the same query is answering the same
   question. Nothing in this namespace touches a database, and it is the reason
   hive-test can ship a diagnosis without shipping a store.

   Facts are held as an ordered map of `[run-id fact-key] -> fact`, so re-storing
   a fact of the same identity REPLACES it, while the same identity written for a
   different run is a DIFFERENT row. That second half is load-bearing: a check id
   is stable across runs, so keying on the identity alone would let a later run's
   copy evict an earlier run's snapshot and a replay would silently answer with
   the wrong run's case. The run is the retention boundary, so it is part of the
   key."
  (:require [hive-test.contract :as mc]
            [hive-test.evidence.port :as port]))

;; SPDX-License-Identifier: MIT

(defrecord MemoryStore [state]
  port/IEvidenceStore
  (-store-facts! [this run-id facts]
    (swap! state update :facts
           (fn [m]
             (reduce (fn [m f]
                       (let [f (port/stamp run-id f)]
                         (assoc m [run-id (port/fact-key f)] f)))
                     m facts)))
    ;; The port promises the STORE, so the caller can thread it. Returning the
    ;; internal state atom was a contract break: a caller handed it would be
    ;; holding the store's guts, and an adapter that returned ITSelf would
    ;; disagree with this one on the same call.
    this)

  (-facts-of [_ run-id]
    ;; The stamped facts are returned AS STORED, :fact/run and :fact/kind
    ;; included: they are facts of the store, and an adapter that dropped them
    ;; would answer a different question from the same write. `diagnose` reads
    ;; the :check/*, :evidence/* and :sensor/* keys and ignores the stamp.
    (into [] (filter #(= run-id (:fact/run %))) (vals (:facts @state))))

  (-query [_ q inputs]
    (port/check-query! q)
    (port/solve (vals (:facts @state)) q inputs))

  (-clear-facts! [this]
    (reset! state {:facts {}})
    this))

(defn memory-store
  "A fresh in-memory evidence store."
  []
  (->MemoryStore (atom {:facts {}})))

(defn store-plan!
  "Store a plan's checks for `run-id` (a check is run-independent; the run id is
   only the store's retention boundary)."
  [store run-id checks]
  (port/-store-facts! store run-id checks))

(defn store-run!
  "Store a normalised run (`{:evidence .. :sensors ..}`) for `run-id`."
  [store run-id run]
  (port/-store-facts! store run-id
                      (concat (:evidence run) (:sensors run))))

(mc/=> memory-store [:=> [:cat] port/EvidenceStore])
(mc/=> store-plan!
       [:=> [:cat port/EvidenceStore :any [:sequential :map]] port/EvidenceStore])
(mc/=> store-run!
       [:=> [:cat port/EvidenceStore :any :map] port/EvidenceStore])
