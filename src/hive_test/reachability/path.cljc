(ns hive-test.reachability.path
  "The path join of hive-test.reachability: does a front-end call hit a route
   template? Pure string work, no IO.

   A path is normalised to segments. A literal segment stays a string; a
   non-literal one (`:id`, `{id}`, `*rest`, or a non-string element of a vector
   FE path) becomes :param. A BE :param takes any FE segment; a BE literal takes
   only the equal FE literal."
  (:require [clojure.string :as str]
            [hive-test.contract :as mc]))

;; SPDX-License-Identifier: MIT

;; pattern-exempt: moved verbatim from hive-test.reachability. hive-test is a
;; standalone MIT library with no hive-system dependency, so the two one-char
;; split patterns below cannot be hive-system.pattern constructs.

(def ^:private param-marker
  "Stands in for a non-string element of a vector FE path while it is rendered."
  "{*}")

(defn- param-segment?
  "True for a template segment that is not a literal: `:id` (pedestal, reitit),
   `{id}` (Go, OpenAPI), `*rest` (wildcards), or one holding a rendered
   non-literal part."
  [s]
  (or (str/starts-with? s ":")
      (str/starts-with? s "*")
      (str/includes? s "{")))

(defn- render-path
  "A path as one string: vector elements are concatenated, non-strings
   becoming the param marker. The query string is dropped."
  [path]
  (let [s (if (string? path)
            path
            (apply str (map #(if (string? %) % param-marker) path)))]
    (first (str/split s #"\?" 2))))

(defn segments
  "A path normalised to segments: literal segments stay strings, a non-literal
   one becomes :param. Accepts a template string (\"/flowers/stock/:id\") or an
   FE path vector ([\"/flowers/stock/\" id-form]); empty segments are dropped,
   so leading, trailing and doubled slashes do not matter."
  [path]
  (into []
        (comp (remove str/blank?)
              (map #(if (param-segment? %) :param %)))
        (str/split (render-path path) #"/")))

(defn segments-match?
  "FE segments `fe` hit the BE template segments `be`: same length, a BE :param
   takes any FE segment, a BE literal only the equal FE literal."
  [fe be]
  (and (= (count fe) (count be))
       (every? true? (map (fn [f b] (or (= :param b) (= f b))) fe be))))

(defn path-serves?
  "True when the route template `route-path` takes the FE `call-path`."
  [route-path call-path]
  (segments-match? (segments call-path) (segments route-path)))

(defn serves?
  "True when `route` serves the FE `call`: the same method and a path that
   matches the route's template segment by segment."
  [route call]
  (and (= (:method route) (:method call))
       (path-serves? (:path route) (:path call))))

(def ^:private Path
  "A template string, or an FE path vector with non-literal elements."
  [:or :string [:vector :any]])

(def ^:private Segments [:vector [:or :string [:= :param]]])

(mc/=> segments        [:=> [:cat Path] Segments])
(mc/=> segments-match? [:=> [:cat Segments Segments] :boolean])
(mc/=> path-serves?    [:=> [:cat Path Path] :boolean])
(mc/=> serves?         [:=> [:cat :map :map] :boolean])
