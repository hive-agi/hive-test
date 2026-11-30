(ns hive-test.reachability.unresolved
  "Unresolved transport: an http call an extractor SAW on an event but could
   not pin to a method, a path, or either.

   An event lists such calls under :unresolved-http, beside its resolved :http:

     {:flowers/save-item
      {:unresolved-http [{:path [\"/api/flowers/items/\" id] :reason :method}]}}

   An entry holds what IS known (:method and :path are both optional), an
   optional :reason and an optional :src. An empty entry is an opaque call.

   This matters to the sweep because a mounted control that reaches such an
   event may well perform the action. Reporting the action as missing its UI
   would then be a false finding; the honest answer is that the transport is
   unresolved. Nothing here guesses the unknown part: a call is only ever
   COMPATIBLE with a route, never said to hit it."
  (:require [hive-test.contract :as mc]
            [hive-test.reachability.path :as path]))

;; SPDX-License-Identifier: MIT

(defn compatible?
  "True when nothing known about the unresolved `call` rules `route` out: a
   known method equals the route's, and a known path matches its template."
  [route call]
  (and (or (not (contains? call :method)) (= (:method route) (:method call)))
       (or (not (contains? call :path))
           (path/path-serves? (:path route) (:path call)))))

(defn knowledge
  "What an unresolved call still tells: :path (the path is known, with or
   without the method), :method (only the method is) or :opaque (nothing)."
  [call]
  (cond
    (contains? call :path) :path
    (contains? call :method) :method
    :else :opaque))

(defn reached-calls
  "The unresolved calls of the reached events, each tagged with :event and
   carrying the event's :src when it has none of its own. Events in key order
   and calls in declared order, so the result is deterministic."
  [events reached-events]
  (vec (for [k (sort-by pr-str reached-events)
             call (get-in events [k :unresolved-http])]
         (cond-> (assoc call :event k)
           (and (not (contains? call :src)) (get-in events [k :src]))
           (assoc :src (get-in events [k :src]))))))

(defn suspects
  "The `calls` compatible with at least one of `routes`."
  [calls routes]
  (filterv (fn [call] (some #(compatible? % call) routes)) calls))

(defn call-ref
  "An unresolved call as reported: its event, what is known, why it is
   unresolved, and where it was read."
  [call]
  (assoc (select-keys call [:event :method :path :reason :src])
         :known (knowledge call)))

(defn candidates
  "The handlers of the `routes` compatible with `call`, sorted. Empty when no
   route could serve it whatever the unknown part turns out to be."
  [routes call]
  (vec (into (sorted-set-by #(compare (pr-str %1) (pr-str %2)))
             (comp (filter #(compatible? % call)) (map :handler))
             routes)))

(def ^:private http-methods #{:get :post :put :patch :delete :head :options})

(defn problems
  "Structural problems of one :unresolved-http entry at `path`, as
   {:path :problem} rows. An empty map is a valid, opaque call."
  [path call]
  (let [bad (fn [msg] {:path path :problem msg})]
    (if-not (map? call)
      [(bad "an unresolved call is a map")]
      (cond-> []
        (and (contains? call :method) (not (contains? http-methods (:method call))))
        (conj (bad "a known :method is a lower-case http method"))
        (and (contains? call :path) (not (or (string? (:path call)) (vector? (:path call)))))
        (conj (bad "a known :path is a string or a vector"))))))

(def ^:private Known [:enum :path :method :opaque])

(mc/=> compatible?   [:=> [:cat :map :map] :boolean])
(mc/=> knowledge     [:=> [:cat :map] Known])
(mc/=> reached-calls [:=> [:cat [:map-of :keyword :map] [:set :keyword]] [:vector :map]])
(mc/=> suspects      [:=> [:cat [:sequential :map] [:sequential :map]] [:vector :map]])
(mc/=> call-ref      [:=> [:cat :map] [:map [:known Known]]])
(mc/=> candidates    [:=> [:cat [:sequential :map] :map] [:vector :any]])
(mc/=> problems      [:=> [:cat [:vector :any] :any]
                      [:vector [:map [:path [:vector :any]] [:problem :string]]]])
