(ns hive-test.evidence.port
  "The narrow seam between the portable run-evidence core and whatever persists
   a run's facts.

   Two backends must answer the SAME question. The default one is the in-memory
   EDN store in `hive-test.evidence.store` (facts as maps, a join, a pure
   projection). The other is a host store that already speaks Datalog --
   Datahike, and the knowledge graphs built on it -- where the same facts are
   entities and the same question is `d/q`.

   A Datahike adapter belongs to its HOST, not to this project. hive-test lands
   on the :test classpath of most of the fleet, so it declares no database
   coordinate and will not grow one (see deps.edn). The adapter lives next to
   the store it adapts, implements `IEvidenceStore`, and is proven by
   `hive-test.evidence.store-contract` -- the same suite the EDN store passes,
   bound through `*store-factory*`. Which adapter a host uses is the host's
   call, made at its own composition boundary.

   THE QUERY is a conjunctive subset of Datalog, small enough that both backends
   can be honest about it:

     {:find  [?v ...]                        ; projected variables, order kept
      :in    [?a ...]                        ; positional bindings, by value
      :where [[?e :attr ?v-or-literal] ...]} ; patterns, joined on shared vars

   No :or, no rules, no aggregates, no calls, no :with, no :keys. A pattern's
   attribute must be a keyword and must be PRESENT on the entity: `[?e :a ?v]`
   does not match a fact lacking :a. Each element of a fact map is one
   attribute; the fact itself is the entity. `:find` returns a SET of tuples.

   A backend that cannot answer a query must REFUSE it -- `query-problems` is
   the shared gate, and a refusal is an exception, never an empty result. An
   empty answer and an unasked question are precisely the two things this
   namespace exists to keep apart: a store that quietly returns nothing is
   indistinguishable from a run in which nothing was observed."
  (:require [clojure.string :as str]
            [hive-test.contract :as mc]))

;; SPDX-License-Identifier: MIT

;; ── the port ─────────────────────────────────────────────────────────────────

(defprotocol IEvidenceStore
  "Facts in, the same facts out, and a conjunctive query over them.

   A fact is a map with an identity key. `:check/id` identifies a check,
   `:evidence/id` an observation, `:sensor/id` a sensor and `:receipt/id`
   a sealed receipt. The store stamps `:fact/run` and `:fact/kind` on write."

  (-store-facts! [store run-id facts]
    "Persist `facts` for `run-id`, stamping `:fact/run` and `:fact/kind`.
     Re-storing a fact of the same identity REPLACES it (retries are
     idempotent). Returns the store.")

  (-facts-of [store run-id]
    "Every fact this store holds for `run-id`, as a sequence of maps. Order is
     not part of the contract; callers sort what they report.")

  (-query [store q inputs]
    "Answer `q` (see the ns docstring) with `inputs` bound positionally to its
     `:in`. Returns a set of tuples. REFUSES an unanswerable query by throwing
     an ex-info carrying `:problems` from `query-problems`.")

  (-clear-facts! [store]
    "Drop every fact. Returns the store."))

(def EvidenceStore
  "Contract for values implementing the evidence store port."
  [:fn #(satisfies? IEvidenceStore %)])

;; ── fact identity ────────────────────────────────────────────────────────────

(defn fact-kind
  "Which fact kind `fact` is, by its identity key."
  [fact]
  (cond
    (contains? fact :check/id)    :check
    (contains? fact :evidence/id) :evidence
    (contains? fact :sensor/id)   :sensor
    (contains? fact :receipt/id)  :receipt
    :else                         :unknown))

(defn fact-key
  "A stable identity for `fact`, so re-storing replaces rather than duplicates.

   A sensor is scoped to its run (the same sensor id is one RUN's readiness), a
   check is global (a plan is not per-run), and evidence is identified by its
   own id. A receipt has one identity within the run’s retention boundary."
  [fact]
  (cond
    (:check/id fact)    [:check (:check/id fact)]
    (:evidence/id fact) [:evidence (:evidence/id fact)]
    (:sensor/id fact)   [:sensor (:sensor/id fact) (:sensor/run fact)]
    (:receipt/id fact)  [:receipt (:receipt/id fact)]
    :else               [:anon (hash fact)]))

(defn stamp
  "`fact` with the store's own `:fact/run` and `:fact/kind` written on it.

   The kind is decided by the fact's identity key, never by the caller: a store
   that let a caller label a check as an observation would break the very
   distinction the diagnosis rests on."
  [run-id fact]
  (assoc fact :fact/run run-id :fact/kind (fact-kind fact)))

;; ── the query grammar, and its shared validator ──────────────────────────────

(defn variable?
  "A query variable: a symbol whose name starts with ?."
  [x]
  (and (symbol? x) (str/starts-with? (name x) "?")))

(def query-keys
  "The only keys a query may carry. Anything else names a Datalog feature this
   subset does not implement, and is refused rather than ignored."
  #{:find :in :where})

(defn- problem [path msg] {:path path :problem msg})

(defn- pattern-problems
  "Problems with one :where pattern at index `i`."
  [p i]
  (let [path [:where i]]
    (cond
      (not (vector? p))
      [(problem path "a pattern is a vector [?e :attr ?v]")]

      (not= 3 (count p))
      [(problem path (str "a pattern is [?e :attr ?v], got "
                          (count p) " element(s)"))]

      (not (variable? (nth p 0)))
      [(problem (conj path 0) "the entity position must be a variable, e.g. ?e")]

      (variable? (nth p 1))
      [(problem (conj path 1)
                "the attribute must be a literal keyword, not a variable")]

      (not (keyword? (nth p 1)))
      [(problem (conj path 1)
                (str "the attribute must be a keyword, got " (pr-str (nth p 1))))]

      :else [])))

(defn- var-vector-problems
  "Problems with a vector-of-variables slot at `path`."
  [path xs kind required?]
  (cond
    (not (vector? xs))
    [(problem path (str "must be a vector of " kind))]

    (and required? (empty? xs))
    [(problem path (str "must name at least one " kind))]

    :else
    (into []
          (comp (map-indexed
                 (fn [i x]
                   (when-not (variable? x)
                     (problem (conj path i)
                              (str kind " must be a ?variable, got " (pr-str x))))))
                (remove nil?))
          xs)))

(defn query-problems
  "Structural problems with query `q`, as [{:path [...] :problem str} ...].

   Every backend runs this before answering, so a query the portable core can
   express is one every adapter must answer, and one outside the subset is
   refused loudly instead of silently returning nothing."
  [q]
  (if-not (map? q)
    [(problem [] "a query is a map {:find .. :where ..}")]
    (let [{:keys [find in where]} q
          ps (concat
              ;; Only :find, :in and :where exist in this subset. An unknown
              ;; key (:rules, :with, :keys, :offset ...) names a Datalog feature
              ;; this seam does NOT implement, so it must be refused: silently
              ;; ignoring it would answer a different question than was asked.
              (for [k (sort (remove query-keys (keys q)))]
                (problem [k]
                         (str (pr-str k) " is not part of the evidence query subset "
                              (pr-str (vec query-keys)))))
              (var-vector-problems [:find] find "a projected variable" true)
                     (when (contains? q :in)
                       (var-vector-problems [:in] in "an input variable" false))
                     (if (vector? where)
                       (mapcat (fn [i p] (pattern-problems p i)) (range) where)
                       [(problem [:where] "must be a vector of patterns")]))]
      (if (seq ps)
        (vec ps)
        (let [bound   (into (set in)
                            (mapcat (fn [[e _ v]]
                                      (cond-> [e] (variable? v) (conj v))))
                            where)
              unbound (remove bound (concat find in))]
          (vec (for [v unbound]
                 (problem [:find]
                          (str (pr-str v) " is never bound by :in or :where")))))))))

(defn valid-query? [q] (empty? (query-problems q)))

(defn check-query!
  "Throw unless `q` is answerable; the ex-info carries `:problems`."
  [q]
  (when-let [ps (seq (query-problems q))]
    (throw (ex-info (str "unanswerable evidence query: "
                         (str/join "; " (map :problem ps)))
                    {:type ::invalid-query :query q :problems ps})))
  q)

;; ── the reference solver ─────────────────────────────────────────────────────

(defn solve
  "Evaluate `q` against `facts` and `inputs`: the reference answer every adapter
   must reproduce. Pure, and deliberately naive -- a nested-loop join over the
   patterns in order.

   Shared, not private: an adapter may call it as a fallback oracle, and the
   conformance suite diffs an adapter's answer against it."
  [facts q inputs]
  (check-query! q)
  (let [{:keys [find where]} q
        seeds (if-let [in (:in q)]
                (if (= (count in) (count inputs))
                  [(zipmap in inputs)]
                  (throw (ex-info (str "query :in names " (count in)
                                       " variable(s) but " (count inputs)
                                       " input(s) were supplied")
                                  {:type ::arity :in in :inputs inputs})))
                [{}])]
    (->> (reduce (fn [rows [e a v]]
                   (into []
                         (mapcat (fn [row]
                                   (keep (fn [f]
                                           (when (contains? f a)
                                             (let [val (get f a)
                                                   row (if (variable? e)
                                                         (if (contains? row e)
                                                           (when (= (get row e) f) row)
                                                           (assoc row e f))
                                                         (when (= e f) row))]
                                               (when row
                                                 (cond
                                                   (not (variable? v)) (when (= v val) row)
                                                   (contains? row v)   (when (= (get row v) val) row)
                                                   :else               (assoc row v val))))))
                                         facts)))
                         rows))
                 seeds
                 where)
         (map (fn [row] (mapv #(get row %) find)))
         set)))

(defn query
  "`q` over `store`, answered by `-query`."
  [store q inputs]
  (-query store q inputs))

(mc/=> fact-kind [:=> [:cat :map] [:enum :check :evidence :sensor :receipt :unknown]])
(mc/=> fact-key [:=> [:cat :map] [:vector :any]])
(mc/=> stamp [:=> [:cat :any :map] :map])
(mc/=> variable? [:=> [:cat :any] :boolean])
(mc/=> query-problems
       [:=> [:cat :any] [:vector [:map [:path [:vector :any]] [:problem :string]]]])
(mc/=> valid-query? [:=> [:cat :any] :boolean])
(mc/=> check-query! [:=> [:cat :any] :map])
(mc/=> solve
       [:=> [:cat [:maybe [:sequential :map]] :any [:maybe [:sequential :any]]]
        [:set [:vector :any]]])
(mc/=> query
       [:=> [:cat EvidenceStore :any [:maybe [:sequential :any]]] [:set [:vector :any]]])
