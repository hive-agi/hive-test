(ns hive-test.ratchet.complexity
  "Complexity ratchet: counts the branch forms of every top-level defn and
   defn- under the source roots, straight from the files, with no hive runtime
   and no carto index, and compares the count with a baseline file.

   rewrite-clj is not a dependency of hive-test: a consumer that runs this gate
   declares rewrite-clj/rewrite-clj in its own :test alias (and its :ratchet
   alias).

   The counter repeats the rule of the hive-carto complexity detector
   (hive-carto.cartography.detectors.complexity) over the same rewrite-clj
   zipper walk, form for form with hive-ratchet.complexity.

   Metrics, per top-level defn/defn- (a metric is over budget when it is
   STRICTLY greater than its limit in `thresholds`):

     :cyclomatic     1 + decision points: if if-not if-let if-some when
                     when-not when-let when-some when-first doseq for loop
                     while catch (1 each), a cond test/expr pair other than
                     :else, a case/condp branch other than the trailing
                     default, and (count args)-1 for and/or.
     :nesting-depth  deepest nest of control-flow and binding forms
                     (see `nesting-heads`; #() nests; and/or/->/do do not).
     :arity          widest fixed arglist (& is not counted).
     :body-loc       lines of the whole defn text.
     :rebinding      most times one symbol is re-bound in one let/loop.

   The baseline file lists every function over budget, with the metrics that
   are over budget, as {\"file::name\" {metric n}}. Two more sections are
   optional and off unless the file names them:

     :namespaces  {:max-lines 400 :over {\"src/x.clj\" 657}}
                  files under the source roots longer than :max-lines lines
     :with-redefs {:count 4 :where {\"test/a_test.clj\" 4}}
                  with-redefs forms under the redefs roots (default: the
                  source roots)

   `gate` answers the violations as data: a function over budget and not
   listed, a listed metric that grew or another metric over budget, a
   namespace over the limit and not listed or longer than listed, a with-redefs
   count above :count, and every listed number above the live one (a row that
   shrank or whose function, or file, is gone): that one fails until the
   baseline is lowered.

   Stages: `read-sources`, `read-baseline` and `write-baseline!` are the
   boundary; `live-of`, `violations`, `initial` and `lowered` are pure and take
   values.

   Rewrite the baseline (the consumer's :ratchet alias passes --baseline and
   --roots):

     clojure -M:ratchet          ; lowers and drops rows; never adds or raises
     clojure -M:ratchet --init   ; writes every live row (first run only)"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-test.contract :as mc]
            [rewrite-clj.zip :as z]))

;; SPDX-License-Identifier: MIT

(def thresholds
  "Limits of the hive-carto detector (default-thresholds); strictly greater
   is over budget."
  {:cyclomatic 9 :nesting-depth 6 :arity 4 :body-loc 48 :rebinding 0})

;; =============================================================================
;; Zipper vocabulary (the rules of hive-carto's action-algebra.zip)
;; =============================================================================

(defn- safe-sexpr [loc]
  (try (z/sexpr loc) (catch Exception _ nil)))

(defn- children [loc]
  (some->> (z/down loc) (iterate z/right) (take-while some?)))

(defn- head-sym [loc]
  (when (contains? #{:list :fn} (z/tag loc))
    (let [s (some-> (z/down loc) safe-sexpr)]
      (when (symbol? s) (symbol (name s))))))

(defn- core-head [loc]
  (when (= :list (z/tag loc))
    (let [s (some-> (z/down loc) safe-sexpr)]
      (when (and (symbol? s) (contains? #{nil "clojure.core"} (namespace s)))
        (symbol (name s))))))

(defn- defn-loc? [loc]
  (boolean (and loc (contains? '#{defn defn-} (core-head loc)))))

(def ^:private nesting-heads
  '#{if if-not if-let if-some
     when when-not when-let when-some when-first
     cond condp case let letfn loop doseq for
     try binding with-open with-redefs with-local-vars fn fn*})

(defn- nests? [loc]
  (or (= :fn (z/tag loc))
      (contains? nesting-heads (head-sym loc))))

(def ^:private unit-branch-heads
  '#{if if-not if-let if-some
     when when-not when-let when-some when-first
     doseq for loop while catch})

;; =============================================================================
;; Metrics
;; =============================================================================

(defn- cond-points [loc]
  (->> (rest (children loc))
       (partition 2)
       (remove #(= :else (safe-sexpr (first %))))
       count))

(defn- clause-points [loc drop-n]
  (quot (count (drop drop-n (children loc))) 2))

(defn- decision-points [loc]
  (let [h (head-sym loc)]
    (cond
      (nil? h)                        0
      (contains? unit-branch-heads h) 1
      (= 'cond h)                     (cond-points loc)
      (= 'case h)                     (clause-points loc 2)
      (= 'condp h)                    (clause-points loc 3)
      (or (= 'and h) (= 'or h))       (max 0 (- (count (children loc)) 2))
      :else                           0)))

(defn- cyclomatic* [loc]
  (inc (reduce + 0 (map #(+ (decision-points %) (dec (cyclomatic* %)))
                        (children loc)))))

(defn- max-depth* [loc d]
  (let [d' (if (nests? loc) (inc d) d)]
    (reduce max d' (map #(max-depth* % d') (children loc)))))

(defn- unwrap-meta [loc]
  (if (= :meta (z/tag loc))
    (recur (z/rightmost (z/down loc)))
    loc))

(defn- vector-kid? [c]
  (= :vector (z/tag (unwrap-meta c))))

(defn- first-arglist [loc]
  (some-> (filter vector-kid? (children loc)) first unwrap-meta))

(defn- arglist-locs [root]
  (let [kids (children root)]
    (cond
      (not (defn-loc? root)) []
      (some vector-kid? kids) [(first-arglist root)]
      :else (into [] (keep (fn [kid]
                             (when (and (= :list (z/tag kid))
                                        (some-> (z/down kid) vector-kid?))
                               (first-arglist kid))))
                  kids))))

(defn- param-count [vec-loc]
  (->> (children vec-loc)
       (map safe-sexpr)
       (remove #(= '& %))
       count))

(defn- binding-run [loc]
  (if-let [bv (first (filter #(= :vector (z/tag %)) (children loc)))]
    (->> (children bv)
         (partition 2)
         (map (comp safe-sexpr first))
         (filter symbol?)
         frequencies
         vals
         (reduce max 0)
         dec
         (max 0))
    0))

(defn- max-rebinding* [loc]
  (let [here (if (contains? '#{let loop} (head-sym loc)) (binding-run loc) 0)]
    (reduce max here (map max-rebinding* (children loc)))))

(defn metrics-of
  "Metrics map of the source text of one defn, nil when it does not parse."
  [source]
  (when-let [root (try (z/of-string source) (catch Exception _ nil))]
    {:cyclomatic    (cyclomatic* root)
     :nesting-depth (max-depth* root 0)
     :arity         (reduce max 0 (map param-count (arglist-locs root)))
     :body-loc      (count (str/split-lines source))
     :rebinding     (max-rebinding* root)}))

(defn over-budget
  "The entries of `metrics` strictly above their limit, as a sorted map; {}
   when the function is within budget."
  [metrics]
  (into (sorted-map)
        (filter (fn [[k v]] (> v (get thresholds k Long/MAX_VALUE))))
        metrics))

;; =============================================================================
;; Collect: source text -> rows (pure; the text comes from `read-sources`)
;; =============================================================================

(defn file-defns
  "Vector of [name source-text] of the top-level defn/defn- forms of the
   source `text` of the file at `path`, in file order. Text that does not
   parse throws, naming `path`, so the gate never skips what it cannot read."
  [path text]
  (try
    (loop [loc (z/of-string text) acc []]
      (if (or (nil? loc) (z/end? loc))
        acc
        (recur (z/right loc)
               (if (defn-loc? loc)
                 (let [nm (some-> loc z/down z/right safe-sexpr)]
                   (if (symbol? nm) (conj acc [(name nm) (z/string loc)]) acc))
                 acc))))
    (catch Exception e
      (throw (ex-info (str "complexity ratchet cannot read " path) {:file path} e)))))

(defn- keyed
  "Row keys \"file::name\"; a second defn of one name in a file is
   \"file::name#2\"."
  [path defns]
  (loop [[[nm src] & more] defns seen {} acc []]
    (if-not nm
      acc
      (let [n (inc (get seen nm 0))]
        (recur more (assoc seen nm n)
               (conj acc [(str path "::" nm (when (> n 1) (str "#" n))) src]))))))

(defn function-census
  "Sorted map {\"file::name\" {over-budget-metric n}} for every defn over
   budget in `sources`, a map {path text}."
  [sources]
  (into (sorted-map)
        (keep (fn [[k src]]
                (when-let [m (metrics-of src)]
                  (let [over (over-budget m)]
                    (when (seq over) [k over])))))
        (mapcat (fn [[path text]] (keyed path (file-defns path text)))
                (into (sorted-map) sources))))

(defn line-count
  "Lines of a source text, as `wc -l` counts them for a file ending in a
   newline."
  [text]
  (count (str/split-lines text)))

(defn namespace-census
  "Sorted map {path lines} of the `sources` ({path text}) longer than
   `max-lines` lines."
  [sources max-lines]
  (into (sorted-map)
        (keep (fn [[path text]]
                (let [n (line-count text)]
                  (when (> n max-lines) [path n]))))
        sources))

(defn with-redefs-count
  "Number of (with-redefs ...) forms anywhere in the source `text` at `path`;
   a string or a comment that mentions it does not count. Text that does not
   parse throws, naming `path`."
  [path text]
  (try
    (loop [loc (z/of-string text) n 0]
      (if (or (nil? loc) (z/end? loc))
        n
        (recur (z/next loc) (if (= 'with-redefs (head-sym loc)) (inc n) n))))
    (catch Exception e
      (throw (ex-info (str "complexity ratchet cannot read " path) {:file path} e)))))

(defn redefs-census
  "Sorted map {path count} of the `sources` ({path text}) holding at least
   one with-redefs form."
  [sources]
  (into (sorted-map)
        (keep (fn [[path text]]
                (let [n (with-redefs-count path text)]
                  (when (pos? n) [path n]))))
        sources))

(defn live-of
  "The live numbers the `baseline` asks for: {:functions census} always,
   :namespaces when the baseline names [:namespaces :max-lines], :with-redefs
   when `redefs-sources` ({path text}) is given."
  [baseline sources redefs-sources]
  (let [max-lines (get-in baseline [:namespaces :max-lines])]
    (cond-> {:functions (function-census sources)}
      max-lines      (assoc :namespaces (namespace-census sources max-lines))
      redefs-sources (assoc :with-redefs (redefs-census redefs-sources)))))

;; =============================================================================
;; The rule (pure)
;; =============================================================================

(defn growth-violations
  "Rows for functions over budget in `live` that `baseline` does not allow:
   not listed, a metric above its listed number, or a metric over budget that
   the row does not list."
  [baseline live]
  (into []
        (keep (fn [[k m]]
                (let [b (get baseline k)
                      worse (into (sorted-map)
                                  (filter (fn [[d v]] (> v (get b d (get thresholds d)))))
                                  m)]
                  (when (seq worse)
                    {:key k :listed? (some? b) :live m :waived b :worse worse}))))
        live))

(defn loose-rows
  "Rows of `baseline` whose function is gone, within budget, or has a listed
   number above its live one."
  [baseline live]
  (into []
        (keep (fn [[k b]]
                (let [m (get live k)
                      lower (into (sorted-map)
                                  (filter (fn [[d v]] (< (get m d (get thresholds d)) v)))
                                  b)]
                  (when (seq lower)
                    {:key k :live m :waived b}))))
        baseline))

(defn- describe-growth [{:keys [key listed? live waived worse]}]
  (str "  " key
       (if listed? " grew: " " is over budget and not in the baseline: ")
       (str/join ", " (map (fn [[d v]]
                             (str (name d) " " v
                                  (if-let [w (get waived d)]
                                    (str " > " w " waived")
                                    (str " > " (get thresholds d) " limit"))))
                           worse))
       (when-not (= live worse) (str "  (live " (pr-str live) ")"))))

(defn- describe-loose [{:keys [key live waived]}]
  (str "  " key
       (if live " got simpler: " " is gone or within budget, row waives ")
       (pr-str waived)
       (when live (str ", live " (pr-str live)))))

(defn namespace-violations
  "{:growth [..] :loose [..]} of the namespaces section: a file over
   :max-lines that :over does not list, or longer than listed, grows; a listed
   file that is shorter, within the limit, or gone is loose."
  [{:keys [max-lines over]} live]
  {:growth (into [] (keep (fn [[path n]]
                            (let [w (get over path)]
                              (when (or (nil? w) (> n w))
                                {:key path :live n :waived w :max-lines max-lines}))))
                 live)
   :loose  (into [] (keep (fn [[path w]]
                            (let [n (get live path)]
                              (when (or (nil? n) (< n w))
                                {:key path :live n :waived w}))))
                 over)})

(defn redefs-violations
  "{:growth [..] :loose [..]} of the with-redefs section: the live total above
   :count (0 when absent) grows, below it is loose."
  [section live]
  (let [waived (or (:count section) 0)
        total  (reduce + 0 (vals live))
        row    {:key "with-redefs" :live total :waived waived :where live}]
    {:growth (if (> total waived) [row] [])
     :loose  (if (< total waived) [row] [])}))

(defn- failure [kind row message]
  (assoc row :kind kind :message message))

(defn- function-failures [baseline live]
  (concat
   (map #(failure (if (:listed? %) :function/grew :function/over-budget) % (describe-growth %))
        (growth-violations (:functions baseline) (:functions live)))
   (map #(failure :function/loose % (describe-loose %))
        (loose-rows (:functions baseline) (:functions live)))))

(defn- namespace-failures [baseline live]
  (when-let [section (:namespaces baseline)]
    (let [{:keys [growth loose]} (namespace-violations section (:namespaces live))]
      (concat
       (map #(failure :namespace/grew %
                      (str "  " (:key %) " has " (:live %) " lines > "
                           (or (:waived %) (:max-lines %))
                           (if (:waived %) " waived" " limit")))
            growth)
       (map #(failure :namespace/loose %
                      (str "  " (:key %) " is listed at " (:waived %) " lines, live "
                           (or (:live %) "within the limit or gone")))
            loose)))))

(defn- redefs-failures [baseline live]
  (when-let [section (:with-redefs baseline)]
    (let [{:keys [growth loose]} (redefs-violations section (:with-redefs live))]
      (concat
       (map #(failure :with-redefs/grew %
                      (str "  with-redefs forms: " (:live %) " > " (:waived %)
                           " waived  (live " (pr-str (:where %)) ")"))
            growth)
       (map #(failure :with-redefs/loose %
                      (str "  with-redefs forms: " (:live %) " < " (:waived %) " listed"))
            loose)))))

(defn- baseline-failures [baseline]
  (cond
    (not (map? baseline))
    [(failure :baseline/missing {} "  no baseline file: write it with --init")]

    (not= thresholds (:thresholds baseline))
    [(failure :baseline/thresholds {:waived (:thresholds baseline) :live thresholds}
              "  the baseline was written under other limits")]

    (not (re-matches #"\d{4}-\d{2}-\d{2}" (str (:since baseline))))
    [(failure :baseline/since {:waived (:since baseline)} "  :since names the baseline date")]

    :else []))

(defn violations
  "Every failure of `live` (see `live-of`) against `baseline`, as data: a
   vector of maps with :kind, :key, :live, :waived and a :message line. Kinds:
   :baseline/missing :baseline/thresholds :baseline/since,
   :function/over-budget (not listed) :function/grew :function/loose,
   :namespace/grew :namespace/loose, :with-redefs/grew :with-redefs/loose.
   A *loose kind fails too: a listed number above the live one, or a row whose
   function or file is gone, is lowered or dropped with the :ratchet alias."
  [baseline live]
  (let [bad (baseline-failures baseline)]
    (if (seq bad)
      bad
      (vec (concat (function-failures baseline live)
                   (namespace-failures baseline live)
                   (redefs-failures baseline live))))))

(defn explain
  "One readable text for the failures `violations` answered; \"\" when none."
  [failures]
  (if (empty? failures)
    ""
    (str "complexity ratchet (" (count failures) "):\n"
         (str/join "\n" (map :message failures))
         "\nsplit what grew (a baseline row is only ever lowered); lower loose rows with"
         " the :ratchet alias")))

;; =============================================================================
;; Promote: the next baseline (pure)
;; =============================================================================

(defn initial
  "The baseline that lists every live row of `live`, dated `since`; keeps
   the configuration of the sections `previous` (or nil) names."
  [previous live since]
  (cond-> (assoc (or previous {}) :since since :thresholds thresholds
                 :functions (:functions live))
    (:namespaces live)  (assoc-in [:namespaces :over] (:namespaces live))
    (:with-redefs live) (update :with-redefs assoc
                                :count (reduce + 0 (vals (:with-redefs live)))
                                :where (:with-redefs live))))

(defn lowered
  "{:ok? true :baseline b'} with every row of `baseline` lowered or dropped to
   `live`; {:ok? false :failures [..]} when something grew, since lowering
   never adds or raises a row."
  [baseline live]
  (let [bad (filterv #(not (contains? #{:function/loose :namespace/loose :with-redefs/loose}
                                      (:kind %)))
                     (violations baseline live))]
    (if (seq bad)
      {:ok? false :failures bad}
      {:ok? true
       :baseline
       (cond-> (assoc baseline :functions
                      (into (sorted-map)
                            (filter (fn [[k _]] (contains? (:functions baseline) k)))
                            (:functions live)))
         (:namespaces baseline)
         (assoc-in [:namespaces :over]
                   (into (sorted-map)
                         (filter (fn [[k _]] (contains? (get-in baseline [:namespaces :over]) k)))
                         (:namespaces live)))
         (:with-redefs baseline)
         (update :with-redefs assoc
                 :count (reduce + 0 (vals (:with-redefs live)))
                 :where (:with-redefs live)))})))

(defn baseline-text
  "Deterministic text of a baseline: one function per line, sorted by key,
   then the optional :namespaces and :with-redefs sections. A baseline with
   functions only is written byte for byte as hive-ratchet.complexity writes it."
  [{:keys [since functions namespaces with-redefs]}]
  (let [sorted-section (fn [m k] (if (map? (get m k)) (update m k #(into (sorted-map) %)) m))]
    (str "{:since " (pr-str since) "\n"
         " :thresholds " (pr-str (into (sorted-map) thresholds)) "\n"
         " :functions\n {"
         (str/join "\n  " (map (fn [[k m]] (str (pr-str k) " " (pr-str (into (sorted-map) m))))
                              (into (sorted-map) functions)))
         "}"
         (when namespaces
           (str "\n :namespaces " (pr-str (sorted-section (into (sorted-map) namespaces) :over))))
         (when with-redefs
           (str "\n :with-redefs " (pr-str (sorted-section (into (sorted-map) with-redefs) :where))))
         "}\n")))

;; =============================================================================
;; Boundary: files in, baseline file out
;; =============================================================================

(defn- source-file? [^java.io.File f]
  (and (.isFile f) (boolean (re-find #"\.clj[cs]?$" (.getName f)))))

(defn read-sources
  "Sorted map {relative-path text} of the Clojure files (.clj .cljc .cljs)
   under `roots`; a root that is not a directory is skipped."
  [roots]
  (into (sorted-map)
        (comp (map io/file)
              (filter #(.isDirectory ^java.io.File %))
              (mapcat file-seq)
              (filter source-file?)
              (map (fn [^java.io.File f]
                     [(str/replace (.getPath f) java.io.File/separator "/") (slurp f)])))
        roots))

(defn read-baseline
  "The baseline map {:since :thresholds :functions ...} at `path`; nil when
   the file is absent."
  [path]
  (let [f (io/file path)]
    (when (.exists f) (edn/read-string (slurp f)))))

(defn write-baseline!
  "Write `baseline` to `path` as `baseline-text`."
  [path baseline]
  (io/make-parents (io/file path))
  (spit path (baseline-text baseline)))

(defn measure
  "The live numbers under `roots` that `baseline` asks for (see `live-of`).
   The with-redefs section counts under its own :roots, default `roots`."
  [baseline roots]
  (let [redefs (:with-redefs baseline)]
    (live-of baseline (read-sources roots)
             (when redefs (read-sources (or (:roots redefs) roots))))))

(defn gate
  "The violations (see `violations`) of the source files under `:roots`
   against the baseline file at `:baseline-file`, as data; [] when the gate
   holds. Roots holding no Clojure file are a :sources/none violation, so the
   gate is never vacuous. A consumer's test:

     (deftest complexity-ratchet
       (let [v (ratchet/gate {:baseline-file \"test/resources/complexity_baseline.edn\"
                              :roots [\"src\"]})]
         (is (empty? v) (ratchet/explain v))))"
  [{:keys [baseline-file roots]}]
  (if (empty? (read-sources roots))
    [(failure :sources/none {:waived roots} (str "  no Clojure source under " (pr-str roots)))]
    (let [baseline (read-baseline baseline-file)]
      (violations baseline (when (map? baseline) (measure baseline roots))))))

(defn init!
  "Write every live row to `:baseline-file` (first run only: it can raise
   numbers). Sections the existing file names are kept and filled. Answers
   the baseline written."
  [{:keys [baseline-file roots since]}]
  (let [previous (read-baseline baseline-file)
        live     (measure previous roots)
        baseline (initial previous live (or since (str (java.time.LocalDate/now))))]
    (write-baseline! baseline-file baseline)
    baseline))

(defn ratchet-down!
  "Lower or drop the rows of `:baseline-file` to the live numbers. Answers
   `lowered`'s map; writes the file only when :ok?."
  [{:keys [baseline-file roots]}]
  (let [baseline (read-baseline baseline-file)
        result   (lowered baseline (when (map? baseline) (measure baseline roots)))]
    (when (:ok? result) (write-baseline! baseline-file (:baseline result)))
    result))

(defn parse-args
  "{:baseline-file :roots :init? :errors} of the :ratchet alias arguments:
   --baseline PATH, --roots a,b (default src) and --init."
  [args]
  (loop [[a b & more :as args] args opts {:roots ["src"] :init? false :errors []}]
    (cond
      (empty? args)                 (cond-> opts (nil? (:baseline-file opts))
                                      (update :errors conj "--baseline PATH is required"))
      (= "--init" a)                (recur (rest args) (assoc opts :init? true))
      (and (= "--baseline" a) b)    (recur more (assoc opts :baseline-file b))
      (and (= "--roots" a) b)       (recur more (assoc opts :roots (str/split b #",")))
      :else                         (recur (rest args) (update opts :errors conj (str "unknown argument " a))))))

(defn -main
  "The :ratchet alias: `--baseline PATH [--roots src,dev]` lowers the rows,
   adding `--init` writes every live row."
  [& args]
  (let [{:keys [errors init? baseline-file] :as opts} (parse-args args)]
    (cond
      (seq errors)
      (do (run! println errors)
          (println "usage: clojure -M:ratchet --baseline PATH [--roots src,dev] [--init]")
          (System/exit 2))

      init?
      (let [b (init! opts)]
        (println "wrote" (count (:functions b)) "function rows to" baseline-file))

      :else
      (let [before (count (:functions (read-baseline baseline-file)))
            {:keys [ok? baseline failures]} (ratchet-down! opts)]
        (if ok?
          (println "baseline" before "->" (count (:functions baseline)) "function rows")
          (do (println "refusing to rewrite: above the baseline:")
              (println (explain failures))
              (System/exit 1)))))
    (shutdown-agents)))

;; Contracts: `mc/=>` registers each only when malli is on the classpath
;; (see hive-test.contract); hive-test itself never depends on malli.

(def Metrics
  "Metric name -> number."
  [:map-of :keyword :int])

(def Sources
  "Relative path -> source text."
  [:map-of :string :string])

(def Census
  "Row key (\"file::name\" or a path) -> metrics or a number."
  [:map-of :string :any])

(def Failure
  "One violation."
  [:map [:kind :keyword] [:message :string]])

(def Options
  "Where the gate reads and writes."
  [:map [:baseline-file :string] [:roots [:sequential :string]]
   [:since {:optional true} :string]])

(mc/=> metrics-of [:=> [:cat :string] [:maybe Metrics]])
(mc/=> over-budget [:=> [:cat Metrics] Metrics])
(mc/=> file-defns [:=> [:cat :string :string] [:vector [:tuple :string :string]]])
(mc/=> function-census [:=> [:cat Sources] Census])
(mc/=> line-count [:=> [:cat :string] :int])
(mc/=> namespace-census [:=> [:cat Sources :int] Census])
(mc/=> with-redefs-count [:=> [:cat :string :string] :int])
(mc/=> redefs-census [:=> [:cat Sources] Census])
(mc/=> live-of [:=> [:cat [:maybe :map] Sources [:maybe Sources]] :map])
(mc/=> growth-violations [:=> [:cat [:maybe Census] Census] [:vector :map]])
(mc/=> loose-rows [:=> [:cat [:maybe Census] [:maybe Census]] [:vector :map]])
(mc/=> namespace-violations [:=> [:cat :map [:maybe Census]] :map])
(mc/=> redefs-violations [:=> [:cat :map [:maybe Census]] :map])
(mc/=> violations [:=> [:cat :any [:maybe :map]] [:vector Failure]])
(mc/=> explain [:=> [:cat [:sequential Failure]] :string])
(mc/=> initial [:=> [:cat [:maybe :map] :map :string] :map])
(mc/=> lowered [:=> [:cat :any [:maybe :map]] :map])
(mc/=> baseline-text [:=> [:cat :map] :string])
(mc/=> read-sources [:=> [:cat [:sequential :string]] Sources])
(mc/=> read-baseline [:=> [:cat :string] [:maybe :map]])
(mc/=> write-baseline! [:=> [:cat :string :map] :nil])
(mc/=> measure [:=> [:cat [:maybe :map] [:sequential :string]] :map])
(mc/=> gate [:=> [:cat Options] [:vector Failure]])
(mc/=> init! [:=> [:cat Options] :map])
(mc/=> ratchet-down! [:=> [:cat Options] :map])
(mc/=> parse-args [:=> [:cat [:maybe [:sequential :string]]] :map])
(mc/=> -main [:=> [:cat [:* :string]] :nil])
