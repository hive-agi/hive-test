(ns hive-test.fixtures
  "Shell and git fixtures for tests that need a real process or a real
   repository.

   Run a command in a directory and FAIL LOUDLY: a non-zero exit, a deadline
   or a program that cannot start throws an ex-info whose message carries the
   command, the exit code and both output streams, so a red fixture explains
   itself instead of surfacing three assertions later.

     sh-raw!   dir & argv      -> {:exit :out :err :timed-out?}, or throw
     sh!       dir & argv      -> trimmed stdout, or throw
     exec!     opts dir argv   -> like sh-raw! with {:timeout-ms n :env {..}}
     git!      dir & args      -> sh-raw! of git with the fixed test identity
     git-in!   cfg dir & args  -> git! plus extra `-c k=v` settings
     commit-file! repo file content [message]
     init-repo!    dir [{:branch ..}]
     call-with-git-repo [opts] (fn [workspace repo] ..)
     with-git-repo      [ws repo opts?] & body
     rm-rf!    path

   The identity is the same on every machine and commit signing is off, so a
   fixture repository neither depends on nor leaks the developer's git config
   and never asks for a key.

   Only the JDK is used: hive-test lands on the test classpath of most of the
   fleet and adds no dependency for it.

   Not a test namespace (no -test suffix), so the runner does not pick it up."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-test.contract :as mc])
  (:import [java.io File]
           [java.util.concurrent TimeUnit]))

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

(def identity-name
  "The author and committer name of every fixture commit."
  "hive-test fixture")

(def identity-email
  "The author and committer email of every fixture commit."
  "test@hive.local")

(def ^:private default-timeout-ms 30000)

(def Result
  "What a finished command answers."
  [:map [:exit :int] [:out :string] [:err :string] [:timed-out? :boolean]])

(defn- drain
  "Read `stream` to the end on its own thread, so a full pipe never blocks the
   process."
  [stream]
  (future (try (slurp stream) (catch Throwable _ ""))))

(defn- kill-tree! [^Process p]
  (try (.forEach (.descendants p)
                 (reify java.util.function.Consumer
                   (accept [_ d] (.destroyForcibly ^java.lang.ProcessHandle d))))
       (catch Throwable _ nil))
  (.destroyForcibly p))

(defn- exec
  "Run `argv` in `dir`; never throws for the command's own failure."
  [{:keys [timeout-ms env] :or {timeout-ms default-timeout-ms}} dir argv]
  (let [argv (mapv str argv)
        pb   (ProcessBuilder. ^java.util.List argv)]
    (when dir (.directory pb (io/file dir)))
    (doseq [[k v] env] (.put (.environment pb) (str k) (str v)))
    (try
      (let [p    (.start pb)
            out  (drain (.getInputStream p))
            err  (drain (.getErrorStream p))
            _    (.close (.getOutputStream p))
            done (.waitFor p (long timeout-ms) TimeUnit/MILLISECONDS)]
        (when-not done (kill-tree! p))
        {:exit (if done (.exitValue p) -1)
         :out (deref out 5000 "")
         :err (deref err 5000 "")
         :timed-out? (not done)})
      (catch java.io.IOException e
        {:exit -2 :out "" :err (str (.getMessage e)) :timed-out? false}))))

(defn- describe-failure [r dir argv timeout-ms]
  (str "fixture command failed ("
       (cond (:timed-out? r) (str "timed out after " timeout-ms "ms")
             :else (str "exit " (:exit r)))
       ") in " dir ": " (str/join " " argv)
       (when (seq (:out r)) (str "\n--- stdout ---\n" (:out r)))
       (when (seq (:err r)) (str "\n--- stderr ---\n" (:err r)))))

(defn exec!
  "Run `argv` in `dir` under `opts` ({:timeout-ms n, default 30000; :env
   {name value}}). The result map, or an ex-info naming the command, the exit
   and the output when the exit is not 0 or the deadline passes. The ex-data
   carries :cmd :dir :exit :out :err :timed-out?."
  [opts dir argv]
  (let [r (exec opts dir argv)]
    (when-not (and (zero? (:exit r)) (not (:timed-out? r)))
      (throw (ex-info (describe-failure r dir argv (or (:timeout-ms opts) default-timeout-ms))
                      (assoc r :cmd (mapv str argv) :dir dir))))
    r))

(defn sh-raw!
  "Run `args` in `dir`; the result map {:exit :out :err :timed-out?}, or throw
   when the exit is not 0."
  [dir & args]
  (exec! {} dir args))

(defn sh!
  "Run `args` in `dir`; trimmed stdout, or throw when the exit is not 0."
  [dir & args]
  (str/trim (:out (exec! {} dir args))))

(defn- identity-config [extra]
  (into [] (mapcat (fn [[k v]] ["-c" (str k "=" v)]))
        (concat extra
                [["commit.gpgsign" "false"]
                 ["tag.gpgsign" "false"]
                 ["user.email" identity-email]
                 ["user.name" identity-name]])))

(defn git-in!
  "Run git in `dir` with the fixed identity, signing off and the extra
   settings `cfg` ({\"protocol.file.allow\" \"always\"}) passed as -c. The
   sh-raw! result map, or throw."
  [cfg dir & args]
  (exec! {} dir (concat ["git"] (identity-config cfg) args)))

(defn git!
  "Run git in `dir` with the fixed identity and signing off. The sh-raw!
   result map, or throw."
  [dir & args]
  (apply git-in! {} dir args))

(defn rm-rf!
  "Delete the file tree at `path`; nil, also when it is already gone."
  [path]
  (doseq [^File f (reverse (file-seq (io/file path)))] (.delete f)))

(defn init-repo!
  "Create `dir` (parents too) and `git init` it on a branch (default main),
   writing the fixed identity and signing off into the repository's own
   config. No commit. Returns `dir`."
  ([dir] (init-repo! dir {}))
  ([dir {:keys [branch] :or {branch "main"}}]
   (.mkdirs (io/file dir))
   (sh! dir "git" "init" "-q" "-b" branch)
   (sh! dir "git" "config" "user.email" identity-email)
   (sh! dir "git" "config" "user.name" identity-name)
   (sh! dir "git" "config" "commit.gpgsign" "false")
   dir))

(defn commit-file!
  "Write `content` to `filename` under `repo`, add it and commit on the
   current branch; the message is `message`, else \"add <filename>\". Returns
   `repo`."
  ([repo filename content] (commit-file! repo filename content (str "add " filename)))
  ([repo filename content message]
   (let [f (io/file repo filename)]
     (when-let [parent (.getParentFile f)] (.mkdirs parent))
     (spit f content))
   (git! repo "add" filename)
   (git! repo "commit" "-q" "-m" message)
   repo))

(defn call-with-git-repo
  "Call (f workspace repo) with a fresh temporary workspace holding one git
   repository, then delete the workspace, also when `f` throws. `repo` is
   <workspace>/<name>; both paths are canonical. opts: :prefix of the
   workspace directory (default \"hive-test-git\"), :name of the repository
   directory (\"app\"), :branch (\"main\"), :commit? false to skip the first
   commit (README.md holding \"base\\n\"). Returns what `f` returns."
  ([f] (call-with-git-repo {} f))
  ([{:keys [prefix name commit?] :or {prefix "hive-test-git" name "app" commit? true} :as opts} f]
   (let [ws   (.getCanonicalPath
               (io/file (System/getProperty "java.io.tmpdir")
                        (str prefix "-" (System/nanoTime))))
         repo (str ws "/" name)]
     (try
       (init-repo! repo (select-keys opts [:branch]))
       (when commit? (commit-file! repo "README.md" "base\n" "base"))
       (f ws repo)
       (finally (rm-rf! ws))))))

(defmacro with-git-repo
  "binding: [ws repo] or [ws repo opts]. Binds `ws` to a fresh temporary
   workspace and `repo` to the git repository inside it (see
   call-with-git-repo), runs `body`, and always deletes the workspace."
  [[ws repo & [opts]] & body]
  `(call-with-git-repo ~(or opts {}) (fn [~ws ~repo] ~@body)))

;; Contracts: registered only when malli is on the classpath (hive-test.contract).
(def ^:private Argv [:* :any])

(mc/=> exec! [:=> [:cat [:map [:timeout-ms {:optional true} :int] [:env {:optional true} :map]]
                  :any [:sequential :any]]
             Result])
(mc/=> sh-raw! [:=> [:cat :any Argv] Result])
(mc/=> sh! [:=> [:cat :any Argv] :string])
(mc/=> git-in! [:=> [:cat [:map-of :string :string] :any Argv] Result])
(mc/=> git! [:=> [:cat :any Argv] Result])
(mc/=> rm-rf! [:=> [:cat :any] :nil])
(mc/=> init-repo! [:function [:=> [:cat :string] :string]
                   [:=> [:cat :string [:map [:branch {:optional true} :string]]] :string]])
(mc/=> commit-file! [:function [:=> [:cat :string :string :any] :string]
                     [:=> [:cat :string :string :any :string] :string]])
(mc/=> call-with-git-repo
       [:function [:=> [:cat ifn?] :any]
        [:=> [:cat [:map [:prefix {:optional true} :string] [:name {:optional true} :string]
                    [:branch {:optional true} :string] [:commit? {:optional true} :boolean]]
             ifn?] :any]])
