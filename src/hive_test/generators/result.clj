(ns hive-test.generators.result
  "Generators for the Result DSL (ok/err monadic type).
   Extracted from hive-mcp result_property_test.clj."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.contract :as mc]))

;; Assorted error-category keywords for SHAPE fuzzing of the Result DSL.
;; NOT the category truth: the single source of registered error categories is
;; hive-dsl.result.taxonomy/registered-categories. This sample DELIBERATELY
;; includes non-registered keywords (e.g. :drone/spawn-failed, :vessel/not-connected)
;; to exercise the PERMISSIVE err shape (any qualified keyword). For canonical
;; known-category generation, source the taxonomy directly — see
;; hive-spi.schema.result-agreement-test/known-category-gen (MALLI-P4).
;;
;; :vessel/not-connected is the vessel-neutral spelling of the old
;; :emacs/not-connected sample: the failure is that NO vessel answered, not
;; that Emacs in particular did not. It stays an UNREGISTERED sample on
;; purpose — the shape fuzz must exercise the permissive err shape.
(def error-categories
  "Sample error-category keywords for SHAPE fuzzing (NOT the taxonomy — see ns note)."
  [:io/timeout :io/read-failure
   :sdk/invalid-request
   :kg/node-not-found
   :chroma/connection-failed
   :parse/invalid-json
   :effect/exception
   :transport/timeout
   :drone/spawn-failed
   :vessel/not-connected])

(def gen-err-category
  "Generator for error category keywords."
  (gen/elements error-categories))

(def gen-ok-value
  "Generator for ok result values (any printable scalar)."
  gen/any-printable)

(defn gen-ok
  "Generator for ok Results. Requires ok constructor fn.
   Usage: (gen-ok r/ok)"
  [ok-fn]
  (gen/fmap ok-fn gen/any-printable))

(defn gen-err
  "Generator for err Results. Requires err constructor fn.
   Usage: (gen-err r/err)"
  [err-fn]
  (gen/fmap err-fn gen-err-category))

(defn gen-result
  "Generator for any Result (ok or err). Requires constructors.
   Usage: (gen-result r/ok r/err)"
  [ok-fn err-fn]
  (gen/one-of [(gen-ok ok-fn) (gen-err err-fn)]))

(defn gen-result-fn
  "Generator for functions that return Results.
   Produces fns: (any-value -> Result). Requires constructors.
   Usage: (gen-result-fn r/ok r/err)"
  [ok-fn err-fn]
  (gen/elements [(fn [x] (ok-fn x))
                 (fn [x] (ok-fn (str x)))
                 (fn [_] (err-fn :test/generated))
                 (fn [x] (ok-fn [x]))
                 (fn [x] (ok-fn {:wrapped x}))]))

(defn gen-plain-fn
  "Generator for pure (non-Result) functions."
  []
  (gen/elements [identity
                 str
                 (fn [x] [x])
                 (fn [x] {:v x})
                 (fn [_] 42)]))

(defn gen-err-with-extras
  "Generator for err Results with extra metadata fields.
   Usage: (gen-err-with-extras)"
  []
  (gen/let [cat gen-err-category
            extras (gen/map gen/keyword-ns gen/any-printable {:max-elements 3})]
    (-> extras
        (dissoc :ok)
        (assoc :error cat))))

;; Contracts: registered only when malli is on the classpath (hive-test.contract).
(def ^:private TcGen
  "A test.check generator. Generates constant generators."
  [:fn {:gen/schema :int :gen/fmap gen/return} gen/generator?])

(def ^:private Ctor
  "A Result constructor, e.g. hive-dsl.result/ok."
  [:fn {:gen/elements [(fn [v] {:ok v}) (fn [c] {:error c})]} ifn?])

(mc/=> gen-ok              [:=> [:cat Ctor] TcGen])
(mc/=> gen-err             [:=> [:cat Ctor] TcGen])
(mc/=> gen-result          [:=> [:cat Ctor Ctor] TcGen])
(mc/=> gen-result-fn       [:=> [:cat Ctor Ctor] TcGen])
(mc/=> gen-plain-fn        [:=> [:cat] TcGen])
(mc/=> gen-err-with-extras [:=> [:cat] TcGen])
