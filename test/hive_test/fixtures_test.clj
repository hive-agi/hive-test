(ns hive-test.fixtures-test
  "The shell and git fixtures: a command that fails says so with its output,
   a temporary repository has a fixed identity and is gone afterwards."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-test.fixtures :as fx]))

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

(def ^:private tmp (System/getProperty "java.io.tmpdir"))

(deftest sh-returns-trimmed-stdout
  (is (= "hi" (fx/sh! tmp "sh" "-c" "echo hi")))
  (testing "raw keeps exit, stdout and stderr apart"
    (let [r (fx/sh-raw! tmp "sh" "-c" "echo out; echo err 1>&2")]
      (is (= 0 (:exit r)))
      (is (= "out\n" (:out r)))
      (is (= "err\n" (:err r))))))

(deftest sh-runs-in-the-given-directory
  (let [d (str (.getCanonicalPath (io/file tmp)))]
    (is (= d (fx/sh! d "pwd")))))

(deftest a-failing-command-fails-loudly-with-its-output
  (let [e (try (fx/sh! tmp "sh" "-c" "echo to-out; echo to-err 1>&2; exit 3")
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e) "a non-zero exit throws")
    (is (str/includes? (ex-message e) "exit 3"))
    (is (str/includes? (ex-message e) "to-out") "stdout is in the message")
    (is (str/includes? (ex-message e) "to-err") "stderr is in the message")
    (is (= 3 (:exit (ex-data e))))
    (is (= ["sh" "-c" "echo to-out; echo to-err 1>&2; exit 3"] (:cmd (ex-data e))))))

(deftest a-command-past-its-deadline-fails-loudly
  (let [e (try (fx/exec! {:timeout-ms 200} tmp ["sleep" "5"])
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e))
    (is (true? (:timed-out? (ex-data e))))))

(deftest a-missing-directory-or-program-is-an-error-not-a-hang
  (is (thrown? clojure.lang.ExceptionInfo
               (fx/sh! tmp "hive-test-no-such-program-xyz"))))

(deftest a-temporary-repository-has-a-fixed-identity
  (fx/call-with-git-repo
   (fn [ws repo]
     (is (= (str ws "/app") repo))
     (is (= "main" (fx/sh! repo "git" "rev-parse" "--abbrev-ref" "HEAD")))
     (is (= fx/identity-email (fx/sh! repo "git" "log" "-1" "--format=%ae")))
     (is (= fx/identity-name (fx/sh! repo "git" "log" "-1" "--format=%an")))
     (is (= "base\n" (slurp (io/file repo "README.md"))))
     (is (= "false" (fx/sh! repo "git" "config" "commit.gpgsign"))))))

(deftest commit-file-commits-on-the-current-branch
  (fx/call-with-git-repo
   (fn [_ repo]
     (fx/commit-file! repo "a.txt" "a\n")
     (is (= "add a.txt" (fx/sh! repo "git" "log" "-1" "--format=%s")))
     (is (= "" (fx/sh! repo "git" "status" "--porcelain"))))))

(deftest git-bang-carries-the-identity-without-repo-config
  (let [dir (str (.getCanonicalPath (io/file tmp)) "/hive-test-fx-" (System/nanoTime))]
    (try
      (.mkdirs (io/file dir))
      (fx/git! dir "init" "-q" "-b" "main")
      (spit (io/file dir "f") "x")
      (fx/git! dir "add" "f")
      (fx/git! dir "commit" "-q" "-m" "one")
      (is (= fx/identity-name
             (str/trim (:out (fx/git! dir "log" "-1" "--format=%an")))))
      (testing "extra -c settings ride along"
        (is (= "always"
               (str/trim (:out (fx/git-in! {"protocol.file.allow" "always"} dir
                                           "config" "--get" "protocol.file.allow"))))))
      (finally (fx/rm-rf! dir)))))

(deftest the-repository-is-removed-afterwards
  (let [seen (atom nil)]
    (fx/call-with-git-repo (fn [ws _] (reset! seen ws)))
    (is (not (.exists (io/file @seen)))))
  (testing "even when the body throws"
    (let [seen (atom nil)]
      (is (thrown? clojure.lang.ExceptionInfo
                   (fx/call-with-git-repo
                    (fn [ws _] (reset! seen ws) (throw (ex-info "boom" {}))))))
      (is (not (.exists (io/file @seen)))))))

(deftest options-name-the-repository-and-skip-the-first-commit
  (fx/call-with-git-repo
   {:prefix "hive-test-opt" :name "lib" :commit? false}
   (fn [ws repo]
     (is (str/includes? ws "hive-test-opt"))
     (is (= (str ws "/lib") repo))
     (is (= "" (fx/sh! repo "git" "branch" "--list")) "no commit, so no branch yet"))))

(deftest rm-rf-removes-a-tree-and-tolerates-a-missing-one
  (let [d (io/file tmp (str "hive-test-rm-" (System/nanoTime)))]
    (.mkdirs (io/file d "a" "b"))
    (spit (io/file d "a" "b" "f") "x")
    (fx/rm-rf! (str d))
    (is (not (.exists d)))
    (is (nil? (fx/rm-rf! (str d))))))
