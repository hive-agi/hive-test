(ns hive-test.resolve-lint
  "Resolve lint: every literal `requiring-resolve`, `resolve` and `ns-resolve`
   target, and every contract-registration target, names a var that exists.

   A literal target is a quoted symbol argument:

     (requiring-resolve 'a.b/c)   (resolve 'a.b/c)   (ns-resolve 'a.b 'c)

   and the function symbol of a contract form whose head is `=>` in a namespace
   the file's ns aliases map to `malli.core` or `hive-test.contract`:

     (m/=> f [:=> [:cat] :int])   ; target: <this file's namespace>/f

   A non-literal argument (a computed symbol, an unquoted expression) is not
   checked; it is reported under :skipped, so a gate can tell an empty scan from
   a repository that has nothing to check.

   A SAME-REPO target never passes silently: its namespace is a scanned source's
   namespace, or shares its first segment with one, and then it must name a var
   and cannot be allowlisted. A cross-repo target may be allowlisted with the
   reason it is optional by design (an addon that may be absent), in an EDN map

     {\"some.cross.repo/var\" \"why it is optional\"}

   An entry with no reason, one for a same-repo target, and one that matches no
   target are each a violation (:allowlist/no-reason, :allowlist/same-repo,
   :allowlist/unused), so the file cannot rot.

   rewrite-clj is not a dependency of hive-test: a consumer that runs this gate
   declares rewrite-clj/rewrite-clj in its own :test alias, as for
   hive-test.ratchet.complexity.

   Stages: `read-sources`, `read-allowlist`, `resolve-status` and `scan` are the
   boundary; `analyze-source`, `verdicts` and `explain` are pure and take
   values. A consumer's test:

     (deftest literal-targets-exist
       (let [{:keys [targets violations]} (rl/lint {:roots [\"src\"]})]
         (is (seq targets) \"the gate sees the repository's literal targets\")
         (is (empty? violations) (rl/explain violations))))"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-test.contract :as mc]
            [rewrite-clj.zip :as z]))

;; SPDX-License-Identifier: MIT

(def ^:private contract-namespaces
  "Contract namespaces whose `=>` names a var that must exist."
  #{'malli.core 'hive-test.contract})

(def ^:private data-tags
  "Zipper tags whose subtree is data, never a call."
  #{:quote :syntax-quote :uneval :reader-macro})

;; =============================================================================
;; Zipper helpers
;; =============================================================================

(defn- safe-sexpr [loc]
  (when loc
    (try (z/sexpr loc) (catch Throwable _ nil))))

(defn- child-locs [loc]
  (when-let [d (z/down loc)]
    (loop [l d acc []]
      (if (nil? l) acc (recur (z/right l) (conj acc l))))))

(defn- quote-form? [loc]
  (and (= :list (z/tag loc))
       (= 'quote (some-> (z/down loc) safe-sexpr))))

(defn- walk-nodes
  "Call `f` on `loc` and, depth first, on every node below it, descending into
   neither a quoted form nor a data tag."
  [loc f]
  (f loc)
  (when-not (or (contains? data-tags (z/tag loc)) (quote-form? loc))
    (doseq [c (child-locs loc)]
      (walk-nodes c f))))

(defn- plain-symbol [x]
  (when (and (symbol? x) (nil? (namespace x))) x))

(defn- quoted-sym
  "The symbol a node quotes: `'a/b` or `(quote a/b)`. nil otherwise."
  [loc]
  (when loc
    (if (= :quote (z/tag loc))
      (let [c (some-> (z/down loc) safe-sexpr)]
        (when (symbol? c) c))
      (when (quote-form? loc)
        (let [c (some-> (second (child-locs loc)) safe-sexpr)]
          (when (symbol? c) c))))))

(defn- node-line [loc]
  (first (z/position loc)))

;; =============================================================================
;; Reading a source text (pure)
;; =============================================================================

(defn namespace-of
  "The namespace a source text declares, or nil."
  [text]
  (when text
    (loop [l (z/of-string text)]
      (when l
        (if (and (= :list (z/tag l)) (= 'ns (some-> (z/down l) safe-sexpr)))
          (plain-symbol (some-> (z/down l) z/right safe-sexpr))
          (recur (z/right l)))))))

(defn alias-map
  "The libspec aliases of a source text's ns form:
   {alias-symbol namespace-symbol}."
  [text]
  (let [root (when text
               (loop [l (z/of-string text)]
                 (when l
                   (if (and (= :list (z/tag l)) (= 'ns (some-> (z/down l) safe-sexpr)))
                     l
                     (recur (z/right l))))))
        acc  (atom {})]
    (when root
      (walk-nodes
       root
       (fn [l]
         (when (= :vector (z/tag l))
           (let [v (safe-sexpr l)
                 ns-sym (some-> v first plain-symbol)
                 idx (.indexOf ^java.util.List v :as)
                 alias (when (and ns-sym (nat-int? idx)) (plain-symbol (nth v (inc idx) nil)))]
             (when (and ns-sym alias) (swap! acc assoc alias ns-sym)))))))
    @acc))

(defn- contract-head?
  "True when `head` is a `=>` symbol of a contract namespace, spelled through
   one of `aliases` or with its full namespace."
  [head aliases]
  (boolean
   (when-let [p (namespace head)]
     (and (= "=>" (name head))
          (contains? contract-namespaces (get aliases (symbol p) (symbol p)))))))

(defn- target
  "One literal target as data; nil when it names no namespace."
  [{:keys [file line kind head sym]}]
  (when (and (symbol? sym) (namespace sym))
    {:file file :line line :kind kind :head (str head)
     :target (str sym) :ns (namespace sym) :symbol (name sym)}))

(defn- skip-map [file line kind]
  {:file file :line line :kind kind :reason :non-literal})

(defn- list-targets
  "What one list form contributes: a seq of target maps, each either a target
   or a skip (a :reason key and no :target)."
  [loc {:keys [self-ns file]}]
  (let [parts (child-locs loc)
        head  (safe-sexpr (first parts))
        args  (rest parts)
        line  (node-line loc)
        of    (fn [kind sym] (target {:file file :line line :kind kind :head head :sym sym}))]
    (when (symbol? head)
      (cond
        (= 'requiring-resolve head)
        (if-let [s (quoted-sym (first args))]
          (keep identity [(of :requiring-resolve s)])
          [(skip-map file line :requiring-resolve)])

        (= 'resolve head)
        (if-let [s (quoted-sym (first args))]
          (let [q (if (namespace s) s (when self-ns (symbol (str self-ns) (name s))))]
            (keep identity [(of :resolve q)]))
          [(skip-map file line :resolve)])

        (= 'ns-resolve head)
        (let [n (quoted-sym (first args))
              v (quoted-sym (second args))]
          (if (and n v)
            (keep identity [(of :ns-resolve
                                (if (namespace v) v (symbol (str n) (name v))))])
            [(skip-map file line :ns-resolve)]))

        :else nil))))

(defn analyze-source
  "Every literal target and every non-literal skip of one source
   {:file path :text text}, as {:ns ns-symbol :targets [...] :skipped [...]}."
  [{:keys [file text]}]
  (let [self-ns (namespace-of text)
        aliases (alias-map text)
        out     (atom [])
        emit    (fn [loc]
                  (when (= :list (z/tag loc))
                    (let [head (some-> loc z/down safe-sexpr)]
                      (swap! out into (list-targets loc {:self-ns self-ns :file file}))
                      (when (and (symbol? head) (contract-head? head aliases))
                        (let [a (some-> loc z/down z/right)
                              f (or (quoted-sym a)
                                    (let [s (safe-sexpr a)] (when (symbol? s) s)))
                              q (when f (if (namespace f) f
                                            (when self-ns (symbol (str self-ns) (name f)))))]
                          (swap! out conj (if q
                                            (target {:file file :line (node-line loc)
                                                     :kind :contract :head head :sym q})
                                            (skip-map file (node-line loc) :contract))))))))]
    (when text
      (loop [loc (z/of-string text {:track-position? true})]
        (when (and loc (not (z/end? loc)))
          (walk-nodes loc emit)
          (recur (z/right loc)))))
    {:ns self-ns
     :targets (vec (remove :reason @out))
     :skipped (vec (filter :reason @out))}))

;; =============================================================================
;; Rules (pure)
;; =============================================================================

(defn same-repo?
  "True when `ns-name` is a scanned source namespace of the repository, or
   shares its first segment with one."
  [repo-nses ns-name]
  (let [seg (fn [s] (first (str/split (str s) #"\." 2)))
        n (str ns-name)]
    (or (contains? (set (map str repo-nses)) n)
        (contains? (set (map seg repo-nses)) (seg n)))))

(defn- blank-reason? [r]
  (or (not (string? r)) (str/blank? r)))

(defn- allowlist-violations
  "Allowlist hygiene: an entry needs a reason, must not name a same-repo
   target, and must match a target the scan saw."
  [allowlist targets namespaces]
  (let [seen (set (map :target targets))]
    (vec
     (mapcat
      (fn [[k reason]]
        (let [t (str k)]
          (cond-> []
            (blank-reason? reason)
            (conj {:kind :allowlist/no-reason :target t
                   :message (str "  allowlist entry " (pr-str t)
                                 " has no reason; say why the target is optional")})
            (same-repo? namespaces (some-> t (str/split #"/" 2) first))
            (conj {:kind :allowlist/same-repo :target t :reason reason
                   :message (str "  " (pr-str t)
                                 " is a SAME-REPO target and must resolve; it cannot be allowlisted")})
            (not (contains? seen t))
            (conj {:kind :allowlist/unused :target t
                   :message (str "  allowlist entry " (pr-str t)
                                 " matches no literal target under the scanned roots; drop it")}))))
      (into (sorted-map) allowlist)))))

(defn verdicts
  "The violations of a scan against an allowlist, decided by the pure
   `:resolve?` (a target string, truthy when its var exists). Each violation is
   a map with :kind and :message, and for a dangling target the :file, :line
   and :kind of the form that names it. Kinds: :allowlist/no-reason,
   :allowlist/same-repo, :allowlist/unused, :target/dangling."
  [{:keys [targets allowlist namespaces resolve?]}]
  (let [al (or allowlist {})
        dangling (keep (fn [{:keys [target] :as t}]
                         (when (and (not (contains? al target)) (not (resolve? target)))
                           (assoc t :kind-of-target (:kind t)
                                  :kind :target/dangling
                                  :message (str "  " target " ("
                                                (name (:kind t)) ") at " (:file t)
                                                ":" (:line t) " names no var"))))
                       targets)]
    (into (allowlist-violations al targets namespaces) dangling)))

(defn explain
  "One readable text for the violations `verdicts` answered; \"\" when none."
  [violations]
  (if (empty? violations)
    ""
    (str "resolve lint (" (count violations) "):\n"
         (str/join "\n" (map :message violations))
         "\nallowlist optional cross-repo targets in the gate's allowlist file")))

;; =============================================================================
;; Boundary: files in, resolution on the classpath
;; =============================================================================

(defn- source-file? [^java.io.File f]
  (and (.isFile f) (boolean (re-find #"\.clj[cs]?$" (.getName f)))))

(defn read-sources
  "Sorted map {path text} of the Clojure files (.clj .cljc .cljs) under
   `roots`; a root that is not a directory is skipped."
  [roots]
  (into (sorted-map)
        (comp (map io/file)
              (filter #(.isDirectory ^java.io.File %))
              (mapcat file-seq)
              (filter source-file?)
              (map (fn [^java.io.File f]
                     [(str/replace (.getPath f) java.io.File/separator "/") (slurp f)])))
        roots))

(defn read-allowlist
  "The allowlist {target reason} at `path`; {} when the file is absent."
  [path]
  (let [f (when path (io/file path))]
    (if (and f (.exists f)) (edn/read-string (slurp f)) {})))

(defn resolve-status
  "Whether `target` names a var after its namespace is required on this
   classpath: {:ok? true}, or {:ok? false :reason ...} with :reason
   :unqualified, :no-var, :no-classpath or :load-error. Never throws: a
   namespace that fails to load is NOT ok."
  [target]
  (let [sym (if (symbol? target) target (symbol (str target)))
        n   (some-> (namespace sym) symbol)]
    (if (nil? n)
      {:ok? false :reason :unqualified}
      (try
        (require n)
        (if (ns-resolve n (symbol (name sym)))
          {:ok? true}
          {:ok? false :reason :no-var
           :message (str n " has no var " (name sym))})
        (catch Throwable e
          {:ok? false
           :reason (cond
                     (find-ns n) :no-var
                     (re-find #"Could not locate" (str (ex-message e))) :no-classpath
                     :else :load-error)
           :message (str (ex-message e))})))))

(defn resolves?
  "True when `target` names a var of a namespace that loads on this classpath."
  [target]
  (boolean (:ok? (resolve-status target))))

(defn scan
  "The scan of every Clojure source under `roots`:
   {:targets [...] :skipped [...] :namespaces #{symbol ...}}."
  [roots]
  (let [results (map (fn [[file text]] (analyze-source {:file file :text text}))
                     (read-sources roots))]
    {:targets    (vec (mapcat :targets results))
     :skipped    (vec (mapcat :skipped results))
     :namespaces (into #{} (keep :ns results))}))

(defn lint
  "The full report of a gate over `:roots` (default [\"src\"]): {:targets [...]
   :skipped [...] :allowlist {...} :violations [...]}. `:allowlist` is a map,
   `:allowlist-file` the path of one; `:resolve?` replaces `resolves?`
   (target string -> truthy). Every unique target resolves at most once. A scan
   that saw no target and no skip is a :sources/none violation, so the gate is
   never vacuous."
  [opts]
  (let [{:keys [roots allowlist allowlist-file resolve?]} (merge {:roots ["src"]} opts)
        {:keys [targets skipped namespaces]} (scan roots)
        al   (or allowlist (read-allowlist allowlist-file))
        res  (or resolve? resolves?)
        memo (atom {})
        r?   (fn [t] (if (contains? @memo t)
                       (get @memo t)
                       (let [v (boolean (res t))]
                         (swap! memo assoc t v)
                         v)))
        vs   (verdicts {:targets targets :allowlist al :namespaces namespaces
                        :resolve? r?})]
    {:targets targets :skipped skipped :allowlist al
     :namespaces namespaces
     :violations (if (and (empty? targets) (empty? skipped))
                   (conj (vec vs) {:kind :sources/none
                                   :message (str "  no Clojure source or literal target under "
                                                 (pr-str roots))})
                   vs)}))

(defn gate
  "The violations (see `verdicts`) of the sources under `:roots` against the
   `:allowlist-file` or `:allowlist`; [] when every literal target names a var."
  [opts]
  (:violations (lint opts)))

;; Contracts: `mc/=>` registers each only when malli is on the classpath
;; (see hive-test.contract); hive-test itself never depends on malli.

(mc/=> namespace-of [:=> [:cat :string] [:maybe :symbol]])
(mc/=> alias-map [:=> [:cat :string] [:map-of :symbol :symbol]])
(mc/=> same-repo? [:=> [:cat [:sequential [:or :symbol :string]] :any] :boolean])
(mc/=> analyze-source [:=> [:cat :map] :map])
(mc/=> verdicts [:=> [:cat :map] [:vector :map]])
(mc/=> explain [:=> [:cat [:sequential :map]] :string])
(mc/=> read-sources [:=> [:cat [:sequential :string]] [:map-of :string :string]])
(mc/=> read-allowlist [:=> [:cat [:maybe :string]] :map])
(mc/=> resolve-status [:=> [:cat [:or :symbol :string]] :map])
(mc/=> resolves? [:=> [:cat [:or :symbol :string]] :boolean])
(mc/=> scan [:=> [:cat [:sequential :string]] :map])
(mc/=> lint [:=> [:cat [:maybe :map]] :map])
(mc/=> gate [:=> [:cat [:maybe :map]] [:vector :map]])
