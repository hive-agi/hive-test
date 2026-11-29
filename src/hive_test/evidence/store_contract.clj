(ns hive-test.evidence.store-contract
  "Backend-agnostic conformance suite for `IEvidenceStore`.

   Bind `*store-factory*` to a zero-arg fn returning a FRESH store, then run
   this namespace's tests:

     (binding [sc/*store-factory* #(my-host-adapter/create-store)]
       (clojure.test/run-tests 'hive-test.evidence.store-contract))

   The suite is a SHIPPED namespace under src/, not test scaffolding: a host
   adapter (Datahike and the graphs built on it) lives in its own repo on that
   repo's classpath, and a test/ directory is never on a consumer's classpath.
   `hive-test.evidence.store/memory-store` passes it; an adapter must pass the
   same one or it is not an evidence store, only a database.

   What is checked, and why each part is here rather than in the adapter:

   - each fact kind round-trips through the port with the store stamping
     :fact/run and :fact/kind by identity key, so an adapter cannot relabel an
     observation as a check;
   - re-storing replaces (retries are idempotent), never duplicates;
   - a query answers EXACTLY what `port/solve` answers over the same facts --
     the adapter's answer and the oracle's are set-equal, not merely non-empty;
   - a query outside the subset is REFUSED (throws), never silently empty;
   - a pattern does not match a fact lacking the attribute, and joins on shared
     variables across patterns.

   `diagnose` itself is proven separately in test/hive_test/evidence_test.clj;
   this suite is about the SEAM, so it stays useful to a backend with no opinion
   on diagnosis."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.evidence.port :as port]
            [hive-test.contract :as mc]))

;; SPDX-License-Identifier: MIT

(def ^:dynamic *store-factory*
  "Zero-arg fn returning a fresh IEvidenceStore. Must be bound before running
   these tests."
  nil)

(defn store-factory-fixture
  "Skip gracefully when *store-factory* is not bound."
  [f]
  (if *store-factory* (f) nil))

(mc/=> store-factory-fixture [:=> [:cat [:fn {:gen/return (fn [] nil)} ifn?]] :any])

(use-fixtures :each store-factory-fixture)

;; ── fixtures ─────────────────────────────────────────────────────────────────

(defn- fresh []
  (let [s (*store-factory*)]
    (port/-clear-facts! s)
    s))

(def ^:private run :run/contract-1)

(def ^:private u1 #uuid "00000000-0000-0000-0000-000000000001")
(def ^:private u2 #uuid "00000000-0000-0000-0000-000000000002")
(def ^:private u3 #uuid "00000000-0000-0000-0000-000000000003")
(def ^:private u4 #uuid "00000000-0000-0000-0000-000000000004")
(def ^:private u5 #uuid "00000000-0000-0000-0000-000000000005")
(def ^:private u6 #uuid "00000000-0000-0000-0000-000000000006")
(def ^:private ua #uuid "00000000-0000-0000-0000-00000000000a")
(def ^:private ub #uuid "00000000-0000-0000-0000-00000000000b")

(defn- check-fact [id]
  {:check/id id :check/operation :op/create :check/revision 3
   :check/layer :api :check/want :present})

(defn- evidence-fact [id observed]
  {:evidence/id id :evidence/run run :evidence/check-id :ck/one
   :evidence/operation :op/create :evidence/revision 3
   :evidence/source :browser :evidence/observed observed})

(defn- sensor-fact [id status]
  {:sensor/id id :sensor/run run :sensor/status status
   :sensor/witnesses [:ck/one]})

;; ── kinds and stamping ───────────────────────────────────────────────────────

(deftest facts-are-stamped-by-identity-key
  (let [s (fresh)]
    (port/-store-facts! s run [(check-fact :ck/one)
                               (evidence-fact u1 :ok)
                               (sensor-fact :sensor/browser :ready)
                               {:receipt/id run :receipt/body "{:result :ready}"}])
    (is (= #{:check :evidence :sensor :receipt}
           (into #{} (map :fact/kind (port/-facts-of s run))))
        "each fact carries the kind its identity key names")))

(deftest a-receipt-has-a-stable-run-local-identity
  (let [store (fresh)
        query '{:find [?body]
                :in [?run]
                :where [[?receipt :fact/run ?run]
                        [?receipt :receipt/id ?run]
                        [?receipt :receipt/body ?body]]}]
    (port/-store-facts! store run [{:receipt/id run :receipt/body "first"}])
    (port/-store-facts! store run [{:receipt/id run :receipt/body "second"}])
    (is (= #{["second"]} (port/-query store query [run])))
    (is (= 1 (count (port/-facts-of store run))))
    (is (empty? (port/-query store query [:run/foreign])))))

(deftest a-store-stamps-run-and-kind-itself
  (let [s (fresh)
        _ (port/-store-facts! s run [(check-fact :ck/one)])
        f (first (port/-facts-of s run))]
    (is (= :check (:fact/kind f)))
    (is (= :ck/one (:check/id f)))))

(deftest re-storing-replaces-rather-than-duplicates
  (let [s (fresh)]
    (port/-store-facts! s run [(evidence-fact u2 :fail)])
    (port/-store-facts! s run [(evidence-fact u2 :ok)])
    (let [fs (filter #(= u2 (:evidence/id %)) (port/-facts-of s run))]
      (is (= 1 (count fs)) "one identity, one fact")
      (is (= :ok (:evidence/observed (first fs))) "the later write wins"))))

(deftest the-same-check-id-in-two-runs-keeps-both-snapshots
  ;; A check id is stable: it identifies the DECLARED check, not a run. The same
  ;; id written under two runs is two persisted facts. An adapter that keys only
  ;; on the id silently lets the later run evict the earlier one, and a replay
  ;; then answers with the wrong run's case.
  (let [s     (fresh)
        other :run/contract-2]
    (port/-store-facts! s run [(check-fact :ck/shared)])
    (port/-store-facts! s other [(check-fact :ck/shared)])
    (is (= [:ck/shared] (map :check/id (port/-facts-of s run))))
    (is (= [:ck/shared] (map :check/id (port/-facts-of s other))))
    (is (= run (:fact/run (first (port/-facts-of s run)))))
    (is (= other (:fact/run (first (port/-facts-of s other)))))
    (testing "each run's copy is independently queryable"
      (is (= #{[:ck/shared]}
             (port/-query s '{:find [?c]
                              :in [?r]
                              :where [[?e :fact/run ?r]
                                      [?e :check/id ?c]]} [run]))))))

(deftest facts-are-scoped-to-their-run
  (let [s     (fresh)
        other :run/contract-2]
    (port/-store-facts! s run [(evidence-fact u3 :ok)])
    (port/-store-facts! s other [(evidence-fact u4 :ok)])
    (is (= 1 (count (port/-facts-of s run))))
    (is (= 1 (count (port/-facts-of s other))))
    (is (empty? (port/-facts-of s :run/nobody)))))

(deftest writes-return-the-store-not-its-internals
  ;; IEvidenceStore promises the STORE back from -store-facts! and
  ;; -clear-facts!, so a caller can thread writes. Returning an internal atom
  ;; (or a raw connection) breaks the port: the next adapter disagrees on the
  ;; same call, and the caller is handed the store's guts.
  (let [s (fresh)]
    (is (identical? s (port/-store-facts! s run [(check-fact :ck/one)]))
        "-store-facts! returns the store itself")
    (is (identical? s (port/-clear-facts! s))
        "-clear-facts! returns the store itself")
    (testing "and the returned value is usable as the store"
      (let [again (port/-store-facts! (port/-clear-facts! s) run [(check-fact :ck/two)])]
        (is (= [:ck/two] (map :check/id (port/-facts-of again run))))))))

;; ── query: the adapter must equal the oracle ─────────────────────────────────

(deftest a-query-answers-what-the-portable-oracle-answers
  (let [s (fresh)
        _ (port/-store-facts! s run [(check-fact :ck/one) (check-fact :ck/two)
                                     (evidence-fact u5 :ok) (evidence-fact u6 :fail)])
        stored (port/-facts-of s run)]
    (doseq [q ['{:find [?c] :where [[?e :check/id ?c]]}
               '{:find [?c ?o] :where [[?e :evidence/check-id ?c]
                                       [?e :evidence/observed ?o]]}]]
      (is (= (port/solve stored q [])
             (port/-query s q []))
          (str "adapter and oracle must agree on " (pr-str q))))))

(deftest a-query-joins-on-shared-variables
  (let [s (fresh)
        _ (port/-store-facts! s run [(check-fact :ck/one) (check-fact :ck/two)
                                     (evidence-fact u1 :ok)])
        rows (port/-query s '{:find [?c ?o]
                              :where [[?e :check/id ?c]
                                      [?f :evidence/check-id ?c]
                                      [?f :evidence/observed ?o]]} [])]
    (is (= #{[:ck/one :ok]} rows)
        "only the check an observation names joins; :ck/two has none")))

(deftest an-input-binds-positionally
  (let [s (fresh)
        _ (port/-store-facts! s run [(evidence-fact u1 :ok) (evidence-fact u2 :fail)])
        rows (port/-query s '{:find [?id]
                              :in [?o]
                              :where [[?e :evidence/observed ?o]
                                      [?e :evidence/id ?id]]} [:fail])]
    (is (= #{[u2]} rows))))

(deftest a-pattern-does-not-match-a-missing-attribute
  (let [s (fresh)
        _ (port/-store-facts! s run [(check-fact :ck/one)])
        rows (port/-query s '{:find [?c]
                              :where [[?e :check/id ?c]
                                      [?e :check/request ?r]]} [])]
    (is (empty? rows)
        "a check without :check/request is not a match for that pattern")))

(deftest a-literal-value-matches-exactly
  (let [s (fresh)
        _ (port/-store-facts! s run [(evidence-fact ua :ok) (evidence-fact ub :fail)])
        rows (port/-query s '{:find [?id]
                              :where [[?e :evidence/observed :ok]
                                      [?e :evidence/id ?id]]} [])]
    (is (= #{[ua]} rows))))

;; ── refusal: an unanswerable query is loud ───────────────────────────────────

(deftest an-out-of-subset-query-is-refused-not-empty
  (let [s (fresh)]
    (doseq [q ['{:find [?e] :where [[?e :a ?v] [?e :b ?w] :or]}   ; stray element
               '{:find [?e] :where [[?e :a ?v]] :rules []}        ; rules
               '{:find [?e] :where [[?e ?attr ?v]]}               ; var attribute
               '{:find [?x] :where [[?e :a ?v]]}                  ; unbound find
               '{:find [] :where [[?e :a ?v]]}]]                  ; empty find
      (is (thrown? Exception (port/-query s q []))
          (str "must refuse " (pr-str q))))))

(deftest query-problems-names-the-fault
  (is (seq (port/query-problems '{:find [?e] :where [[?e ?a ?v]]})))
  (is (seq (port/query-problems '{:find [?e] :where [[?e :a]]})))
  (is (seq (port/query-problems '{:find [?e] :where [[?e :a ?v] [?e :b ?w] :or]})))
  (is (empty? (port/query-problems '{:find [?e] :where [[?e :a ?v]]}))))

;; ── clear ────────────────────────────────────────────────────────────────────

(deftest clear-drops-every-fact
  (let [s (fresh)]
    (port/-store-facts! s run [(check-fact :ck/one)])
    (is (seq (port/-facts-of s run)))
    (port/-clear-facts! s)
    (is (empty? (port/-facts-of s run)))))

;; ── a property: any in-subset query equals the oracle ───────────────────────
;; Generated facts are drawn from a small domain so joins actually hit; the
;; property is the general statement, not a fixture.

(def ^:private attrs [:check/id :check/operation :evidence/check-id :evidence/observed])
(def ^:private domain [:ck/one :ck/two :op/create :ok :fail])

(defn- gen-fact []
  (gen/fmap (fn [pairs] (into {} pairs))
            (gen/vector (gen/tuple (gen/elements attrs) (gen/elements domain)) 1 3)))

(defn- gen-query []
  (gen/let [n (gen/choose 1 3)
            pats (gen/vector (gen/tuple (gen/return '?e)
                                        (gen/elements attrs)
                                        (gen/elements (conj domain '?v))) n)]
    {:find ['?e] :where (mapv vec pats)}))

(defspec a-query-equals-solve-on-generated-facts 100
  (prop/for-all [facts (gen/vector (gen-fact) 0 6)
                 q (gen-query)]
    (or (not (port/valid-query? q))
        (let [s (fresh)
              _ (port/-store-facts! s run facts)
              stored (port/-facts-of s run)]
          (= (port/solve stored q [])
             (port/-query s q []))))))
