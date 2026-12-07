(ns hive-test.conformance.refusal-test
  "Refusal conformance over a two-id todo store: a toggle of a removed id is
   disabled by the model. A store that creates a phantom entry fails, naming
   the command, the model state and the changed field; a store that refuses
   passes; a store that silently ignores passes by default and fails under
   :must-refuse."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-test.conformance.refusal :as r]
            [hive-test.stateful :as sf]))

;; ── the model: ids :a and :b, each absent, open or done ────────────────────

(def ^:private ids [:a :b])

(def store-model
  {:init     (fn [] {})
   :commands {:add    {:args (fn [_] ids)
                       :pre  (fn [m id] (not (contains? m id)))
                       :next (fn [m id] (assoc m id :open))}
              :remove {:args (fn [_] ids)
                       :pre  (fn [m id] (contains? m id))
                       :next (fn [m id] (dissoc m id))}
              :toggle {:args (fn [_] ids)
                       :pre  (fn [m id] (contains? m id))
                       :next (fn [m id] (update m id {:open :done :done :open}))}}})

;; ── implementations: entries as {id {:done? bool}} ─────────────────────────

(defn- abstract [s] (update-vals s #(if (:done? %) :done :open)))

(defn- refuse [what id] (throw (ex-info (str "refused: " what) {:refused what :id id})))

(def correct
  "Refuses a command on an id it does not hold, or adding one it holds."
  {:init     (fn [] {})
   :commands {:add    (fn [s id] (if (contains? s id) (refuse :add id) (assoc s id {:done? false})))
              :remove (fn [s id] (if (contains? s id) (dissoc s id) (refuse :remove id)))
              :toggle (fn [s id] (if (contains? s id) (update-in s [id :done?] not) (refuse :toggle id)))}
   :abstract abstract})

(def phantom
  "Toggling a removed id creates it: `update-in` on a missing key."
  (assoc-in correct [:commands :toggle] (fn [s id] (update-in s [id :done?] not))))

(def silent
  "Ignores a command on an id it does not hold, without saying so."
  (-> correct
      (assoc-in [:commands :toggle] (fn [s id] (if (contains? s id) (update-in s [id :done?] not) s)))
      (assoc-in [:commands :remove] (fn [s id] (dissoc s id)))
      (assoc-in [:commands :add] (fn [s id] (if (contains? s id) s (assoc s id {:done? false}))))))

(def tombstone
  "Remove marks the entry deleted, :abstract hides it, and toggle checks only
   that the key is present: toggling a REMOVED id revives it, done. Correct on
   every id that was never added, so only history exposes it."
  {:init     (fn [] {})
   :commands {:add    (fn [s id] (if (and (contains? s id) (not (get-in s [id :deleted?])))
                                   (refuse :add id)
                                   (assoc s id {:done? false})))
              :remove (fn [s id] (if (and (contains? s id) (not (get-in s [id :deleted?])))
                                   (assoc-in s [id :deleted?] true)
                                   (refuse :remove id)))
              :toggle (fn [s id] (if (contains? s id)
                                   (-> s (update-in [id :done?] not) (update id dissoc :deleted?))
                                   (refuse :toggle id)))}
   :abstract (fn [s] (abstract (into {} (remove (comp :deleted? val)) s)))})

;; ── the gate ───────────────────────────────────────────────────────────────

(deftest a-phantom-entry-fails-naming-command-state-and-field
  (let [res (r/check phantom store-model)
        f   (:failure res)]
    (is (= :failed (:status res)))
    (is (= :state-changed (:reason f)))
    (is (= :toggle (:command f)))
    (is (not (contains? (:model f) (:input f))) "the toggled id is absent in the model state")
    (is (= {(:input f) [nil :done]} (:changes f)) "the changed field, old to new")
    (is (= (:model f) (reduce (fn [m [cmd a]] ((get-in store-model [:commands cmd :next]) m a))
                              {} (:path f)))
        "the path reaches the model state")
    (is (nil? (r/tested-evidence res)))))

(deftest toggling-a-removed-id-fails-naming-command-state-and-field
  (testing "the gate: a store that toggles a REMOVED id, reached only by add then remove"
    (let [res (r/check tombstone store-model)
          f   (:failure res)]
      (is (= :failed (:status res)) (r/report-str res))
      (is (= :state-changed (:reason f)))
      (is (= :toggle (:command f)))
      (is (= :a (:input f)))
      (is (= {} (:model f)) "the model state: the id is gone")
      (is (= [[:add :a] [:remove :a]] (:path f)) "the history that removed it")
      (is (= {:a [nil :done]} (:changes f)) "the changed field, old to new")
      (is (nil? (r/tested-evidence res)))))
  (testing "under :must-refuse too"
    (is (= :state-changed (:reason (:failure (r/check tombstone store-model {:must-refuse true}))))))
  (testing "the correct store passes the same run"
    (is (= :tested (:status (r/check correct store-model {:must-refuse true})))))
  (testing "a tombstoning store that refuses a deleted id passes: history alone is no failure"
    (let [live?  (fn [s id] (and (contains? s id) (not (get-in s [id :deleted?]))))
          kept   (assoc-in tombstone [:commands :toggle]
                           (fn [s id] (if (live? s id) (update-in s [id :done?] not) (refuse :toggle id))))
          res    (r/check kept store-model {:must-refuse true})]
      (is (= :tested (:status res)) (r/report-str res))
      (is (< 24 (:disabled-commands-tried res))
          "states its tombstones make distinct are checked as well"))))

(deftest a-store-that-refuses-passes
  (let [res (r/check correct store-model)]
    (is (= :tested (:status res)) (r/report-str res))
    (is (= 9 (:states res)) "3 x 3 id states")
    (is (= 24 (:disabled-commands-tried res))
        "per id: absent in 3 states (remove, toggle disabled), present in 6 (add disabled)")
    (is (= #{} (:uncovered res)))
    (is (= {:depth 20 :explored-states 9 :truncated? false :dropped-checks 0} (:bounds res)))
    (is (= :tested (:status (r/check correct store-model {:must-refuse true}))))
    (is (= (select-keys res [:states :disabled-commands-tried :bounds :uncovered])
           (r/tested-evidence res)))))

(deftest a-silent-store-passes-unless-refusal-is-required
  (is (= :tested (:status (r/check silent store-model))))
  (let [f (:failure (r/check silent store-model {:must-refuse true}))]
    (is (= :accepted-disabled (:reason f)))
    (is (= {:value (:model f)} (update (:outcome f) :value abstract)) "what it returned: the state, unchanged")))

(deftest refusal-is-recognised-by-the-callers-predicate
  (let [by-data (fn [outcome] (some? (get-in outcome [:error :data :refused])))]
    (is (= :tested (:status (r/check correct store-model {:must-refuse true :refused? by-data}))))))

;; ── what it counts, and refusing to call nothing tested ────────────────────

(deftest zero-checks-is-not-tested
  (testing "a model with no :pre disables nothing"
    (let [m   {:init (fn [] 0) :commands {:inc {:next (fn [x _] (min 2 (inc x)))}}}
          res (r/check {:init (fn [] 0) :commands {:inc (fn [x _] (min 2 (inc x)))} :abstract identity} m)]
      (is (= :failed (:status res)))
      (is (= {:reason :no-checks} (:failure res)))
      (is (= #{:inc} (:uncovered res)))
      (is (nil? (r/tested-evidence res))))))

(deftest a-cap-is-reported-never-silent
  (let [res (r/check correct store-model {:max-checks 5})]
    (is (= :tested (:status res)))
    (is (= 5 (:disabled-commands-tried res)))
    (is (= {:truncated? true :dropped-checks 19} (select-keys (:bounds res) [:truncated? :dropped-checks])))))

(deftest a-diverging-implementation-is-a-mismatch-on-the-way
  (let [off (assoc-in correct [:commands :add] (fn [s id] (assoc s id {:done? true})))]
    (is (= :mismatch (:reason (:failure (r/check off store-model)))))))

(deftest every-state-is-reached-once-along-the-parent-tree
  (let [g     (sf/explore store-model {})
        order (r/bfs-order g)]
    (is (= (set (keys (:states g))) (set order)))
    (is (= (count order) (count (distinct order))))
    (is (every? (fn [[i id]] (or (zero? i) (< (.indexOf order (first (get-in g [:parent id]))) i)))
                (map-indexed vector order))
        "each state comes after its parent")))

(deftest reasons-are-a-closed-keyword-set
  (is (= #{:state-changed :accepted-disabled :mismatch :error :no-checks} r/reasons)))

(def ^:private grid
  "Two bounded counters, 45 x 45: 2025 states, each with disabled commands at
   the edges."
  {:init     (fn [] [0 0])
   :commands {:a {:pre (fn [[a _] _] (< a 44)) :next (fn [[a b] _] [(inc a) b])}
              :b {:pre (fn [[_ b] _] (< b 44)) :next (fn [[a b] _] [a (inc b)])}}})

(deftest about-2000-states-within-a-time-bound
  (let [impl  {:init (fn [] [0 0])
               :commands {:a (fn [[a b] _] (if (< a 44) [(inc a) b] (throw (ex-info "full" {}))))
                          :b (fn [[a b] _] (if (< b 44) [a (inc b)] (throw (ex-info "full" {}))))}
               :abstract identity}
        start (System/nanoTime)
        res   (r/check impl grid {:explore {:max-states 100000 :max-depth 1000}})
        ms    (quot (- (System/nanoTime) start) 1000000)]
    (is (= :tested (:status res)))
    (is (= 2025 (:states res)))
    (is (= 90 (:disabled-commands-tried res)))
    (is (< ms 20000) (str "refusal check took " ms " ms"))))
