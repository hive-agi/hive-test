(ns hive-test.reachability-unresolved-test
  "An unresolved transport on a reached action is not a missing UI.

   The fixture is the inventory flowers Edit case: the Save control is mounted
   and dispatches :flowers/save-item, whose http method the extractor could not
   pin. Four golden cases keep the verdicts apart: unknown method, known
   method, missing control and absent route. The properties state what an
   :unresolved-http entry may and may not change."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.reachability :as r]
            [hive-test.reachability.unresolved :as unresolved]))

;; ── fixture: the flowers Edit action ─────────────────────────────────────────

(def ^:private update-item 'inventory.flowers.handlers/update-flower-item-handler)
(def ^:private list-items 'inventory.flowers.handlers/list-flower-items-handler)
(def ^:private purchase 'inventory.flowers.handlers/record-purchase-handler)

(def ^:private item-path ["/api/flowers/items/" 'id])
(def ^:private save-src {:file "src/inventory/flowers/events.cljs" :line 103})

(def ^:private edit-base
  "One page, the Save control, and three routes. The save event has no
   transport yet: each case below gives it one."
  {:service  :inventory
   :roots    [{:id [:page :flowers]}]
   :controls [{:id :flowers/save :root [:page :flowers] :label "Salvar"
               :dispatch [:flowers/save-item]
               :src {:file "src/inventory/flowers/list.cljs" :line 414}}]
   :events   {:flowers/save-item {:dispatch [:flowers/fetch-all] :src save-src}
              :flowers/fetch-all {:http [{:method :get :path "/api/flowers/items"}]}}
   :routes   [{:method :get :path "/api/flowers/items" :handler list-items}
              {:method :put :path "/api/flowers/items/:id" :handler update-item}
              {:method :post :path "/api/flowers/purchases" :handler purchase}]})

(defn- with-save [graph transport]
  (update-in graph [:events :flowers/save-item] merge transport))

(def unknown-method
  "The path is read, the method is not."
  (with-save edit-base {:unresolved-http [{:path item-path :reason :method}]}))

(def known-method
  (with-save edit-base {:http [{:method :put :path item-path}]}))

(def missing-control
  "The same unresolved transport, but no control dispatches the event."
  (assoc unknown-method :controls []))

(def absent-route
  "A reached unresolved call whose path no route has, under any method."
  (with-save edit-base {:unresolved-http [{:path "/api/flowers/archive" :reason :method}]}))

(defn- by-id [graph]
  (into {} (map (juxt :id :verdict)) (r/verdicts graph)))

(defn- verdict-for [graph id]
  (first (filter #(= id (:id %)) (r/verdicts graph))))

;; ── golden cases ─────────────────────────────────────────────────────────────

(deftest-golden the-four-transport-cases "test/golden/reachability/unresolved-transport.edn"
  (into (sorted-map)
        (map (fn [[label graph]] [label {:validate (r/validate graph) :report (r/report graph)}]))
        {:unknown-method unknown-method
         :known-method known-method
         :missing-control missing-control
         :absent-route absent-route}))

(deftest an-unknown-method-on-a-reached-action-is-unresolved-transport
  (let [v (verdict-for unknown-method update-item)]
    (is (= :unresolved-transport (:verdict v)))
    (is (= :error (:severity v)))
    (testing "the verdict names the call, what is known of it and where it was read"
      (is (= [{:event :flowers/save-item :path item-path :reason :method
               :src save-src :known :path}]
             (:calls v))))
    (testing "the call is also reported on its own, with the handler as candidate"
      (is (= {:verdict :unresolved-call :severity :warning :known :path
              :reason :method :src save-src :candidates [update-item]}
             (dissoc (verdict-for unknown-method {:event :flowers/save-item :path item-path})
                     :id))))
    (testing "an action no unresolved call is compatible with is still missing its UI"
      (is (= :missing-ui (get (by-id unknown-method) purchase))))
    (testing "the gate still fails: an unproven action does not pass"
      (is (false? (:pass? (r/report unknown-method))))
      (is (= #{update-item purchase}
             (into #{} (map :id) (:blocking (r/report unknown-method))))))))

(deftest a-known-method-covers-the-action
  (is (= :covered (get (by-id known-method) update-item)))
  (is (= [:flowers/save-item] (:via (verdict-for known-method update-item))))
  (is (not-any? #{:unresolved-transport :unresolved-call} (vals (by-id known-method)))))

(deftest without-a-reached-control-the-action-is-missing-its-ui
  (is (= :missing-ui (get (by-id missing-control) update-item)))
  (testing "an unreached event's unresolved call is not reported"
    (is (not-any? #{:unresolved-transport :unresolved-call} (vals (by-id missing-control))))))

(deftest an-unresolved-call-no-route-could-serve-has-no-candidate
  (let [v (verdict-for absent-route {:event :flowers/save-item :path "/api/flowers/archive"})]
    (is (= :unresolved-call (:verdict v)))
    (is (= [] (:candidates v))))
  (testing "it excuses no action"
    (is (= :missing-ui (get (by-id absent-route) update-item)))
    (is (= :missing-ui (get (by-id absent-route) purchase)))))

;; ── what is known decides compatibility ──────────────────────────────────────

(deftest compatibility-uses-only-what-is-known
  (let [put-item {:method :put :path "/api/flowers/items/:id"}]
    (is (unresolved/compatible? put-item {:path item-path}))
    (is (unresolved/compatible? put-item {:method :put}))
    (is (unresolved/compatible? put-item {}))
    (is (not (unresolved/compatible? put-item {:method :post})))
    (is (not (unresolved/compatible? put-item {:path "/api/flowers/items"})))
    (is (not (unresolved/compatible? put-item {:method :delete :path item-path}))))
  (is (= [:path :path :method :opaque]
         (mapv unresolved/knowledge [{:path "/a"} {:path "/a" :method :put} {:method :put} {}]))))

(deftest a-method-only-call-reaches-only-the-routes-of-that-method
  (let [g (with-save edit-base {:unresolved-http [{:method :put :reason :path}]})]
    (is (= :unresolved-transport (get (by-id g) update-item)))
    (is (= :missing-ui (get (by-id g) purchase)))))

(deftest an-opaque-call-leaves-every-unreached-action-unresolved
  (let [g (with-save edit-base {:unresolved-http [{}]})]
    (is (= :unresolved-transport (get (by-id g) update-item)))
    (is (= :unresolved-transport (get (by-id g) purchase)))
    (is (= [:opaque] (mapv :known (:calls (verdict-for g purchase)))))
    (testing "a covered action stays covered"
      (is (= :covered (get (by-id g) list-items))))))

;; ── waivers, validation, ratchet, legacy input ───────────────────────────────

(deftest waivers-apply-to-the-new-verdicts
  (testing "a waived route never yields :unresolved-transport"
    (let [g (assoc unknown-method :waivers [{:handler update-item :reason "edited by import only"}])]
      (is (nil? (get (by-id g) update-item)))))
  (testing "an :event waiver silences the call's own verdict, not the action's"
    (let [g (assoc unknown-method :waivers [{:event :flowers/save-item :reason "method resolved at runtime"}])]
      (is (not-any? #{:unresolved-call} (vals (by-id g))))
      (is (= :unresolved-transport (get (by-id g) update-item))))))

(deftest a-malformed-unresolved-call-is-a-validation-problem
  (is (true? (:valid? (r/validate unknown-method))))
  (is (true? (:valid? (r/validate (with-save edit-base {:unresolved-http [{}]})))))
  (doseq [bad [:http-xhrio {:method :PUT} {:path 42}]]
    (let [result (r/validate (with-save edit-base {:unresolved-http [bad]}))]
      (is (false? (:valid? result)) (pr-str bad))
      (is (= [[:events :flowers/save-item :unresolved-http 0]]
             (distinct (map :path (:problems result))))))))

(deftest the-baseline-keeps-the-two-verdicts-apart
  (let [base (:new (:baseline-diff (r/report unknown-method)))]
    (is (true? (:pass? (r/report unknown-method {:baseline base}))))
    (testing "resolving the method fixes the entry instead of renaming it"
      (let [d (:baseline-diff (r/report known-method {:baseline base}))]
        (is (= [] (:new d)))
        (is (contains? (set (:fixed d)) {:verdict :unresolved-transport :id update-item}))))
    (testing "losing the control turns it into a new :missing-ui failure"
      (let [rep (r/report missing-control {:baseline base})]
        (is (false? (:pass? rep)))
        (is (contains? (set (:new (:baseline-diff rep)))
                       {:verdict :missing-ui :id update-item}))
        (is (contains? (set (:fixed (:baseline-diff rep)))
                       {:verdict :unresolved-transport :id update-item}))))))

(deftest the-legacy-unresolved-key-changes-nothing
  (let [legacy (with-save edit-base {:unresolved [:http-xhrio]})]
    (is (= (r/verdicts edit-base) (r/verdicts legacy)))
    (is (= :missing-ui (get (by-id legacy) update-item)))))

;; ── properties ───────────────────────────────────────────────────────────────

(def ^:private event-ids [:e/a :e/b :e/c :e/d])
(def ^:private handlers ['h/one 'h/two 'h/three])
(def ^:private http-methods [:get :post :put :delete])
(def ^:private call-paths ["/a" "/a/:id" "/b" ["/a/" 'id] "/zzz"])

(def ^:private gen-unresolved
  (gen/fmap (fn [[method path]] (cond-> {} method (assoc :method method) path (assoc :path path)))
            (gen/tuple (gen/one-of [(gen/return nil) (gen/elements http-methods)])
                       (gen/one-of [(gen/return nil) (gen/elements call-paths)]))))

(def ^:private gen-graph
  (gen/hash-map
   :roots    (gen/return [{:id :r/mounted}])
   :controls (gen/vector (gen/hash-map :id gen/small-integer
                                       :root (gen/elements [:r/mounted :r/unmounted])
                                       :dispatch (gen/vector (gen/elements event-ids) 0 2))
                         0 4)
   :events   (gen/fmap #(into {} %)
                       (gen/vector
                        (gen/tuple (gen/elements event-ids)
                                   (gen/hash-map
                                    :http (gen/vector (gen/hash-map :method (gen/elements http-methods)
                                                                    :path (gen/elements call-paths))
                                                      0 2)
                                    :dispatch (gen/vector (gen/elements event-ids) 0 2)
                                    :unresolved-http (gen/vector gen-unresolved 0 2)))
                        0 4))
   :routes   (gen/vector (gen/hash-map :method (gen/elements http-methods)
                                       :path (gen/elements ["/a" "/a/:id" "/b" "/c/:k"])
                                       :handler (gen/elements handlers))
                         0 5)))

(defn- resolved-only [graph]
  (update graph :events update-vals #(dissoc % :unresolved-http)))

(defn- ids-of [kinds vs]
  (into #{} (comp (filter #(contains? kinds (:verdict %))) (map :id)) vs))

(defspec unresolved-calls-only-relabel-missing-ui 300
  (prop/for-all [g gen-graph]
    (let [with (r/verdicts g)
          without (r/verdicts (resolved-only g))
          old-kinds #{:covered :missing-ui :dead-alias :orphan-event :broken :unmounted-table}]
      (and (= (ids-of #{:covered} without) (ids-of #{:covered} with))
           (= (ids-of #{:missing-ui} without)
              (ids-of #{:missing-ui :unresolved-transport} with))
           (empty? (set/intersection (ids-of #{:missing-ui} with)
                                     (ids-of #{:unresolved-transport} with)))
           (= (filterv #(contains? (disj old-kinds :missing-ui) (:verdict %)) without)
              (filterv #(contains? (disj old-kinds :missing-ui) (:verdict %)) with))
           (= (:pass? (r/report (resolved-only g))) (:pass? (r/report g)))))))

(defspec an-unresolved-transport-verdict-has-a-reached-compatible-witness 300
  (prop/for-all [g gen-graph]
    (let [reached (:events (r/reachable g))]
      (every? (fn [v]
                (and (seq (:calls v))
                     (every? (fn [call]
                               (and (contains? reached (:event call))
                                    (some #(unresolved/compatible? % call) (:routes v))))
                             (:calls v))))
              (filter #(= :unresolved-transport (:verdict %)) (r/verdicts g))))))

(defspec a-missing-ui-verdict-has-no-reached-compatible-call 300
  (prop/for-all [g gen-graph]
    (let [open (unresolved/reached-calls (:events g) (:events (r/reachable g)))]
      (every? (fn [v] (empty? (unresolved/suspects open (:routes v))))
              (filter #(= :missing-ui (:verdict %)) (r/verdicts g))))))
