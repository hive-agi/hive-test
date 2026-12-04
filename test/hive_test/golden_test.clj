(ns hive-test.golden-test
  "Tests for golden/characterization testing macros.

   Throwaway goldens are written under a fresh temporary directory and only
   that directory is removed; the tracked golden of `simple-golden-macro`
   (test/golden/test-artifacts/macro-test.edn) is never written or deleted."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [hive-test.golden :as golden])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private tracked-golden "test/golden/test-artifacts/macro-test.edn")

(defn- temp-dir!
  "A fresh, empty temporary directory."
  ^File []
  (.toFile (Files/createTempDirectory "hive-test-golden" (make-array FileAttribute 0))))

(defn- delete-tree!
  "Delete `f` and, when it is a directory, everything under it."
  [^File f]
  (doseq [child (reverse (file-seq f))]
    (.delete ^File child)))

(defn- with-throwaway-golden
  "Call `(f path)` with `path` a golden file named `file-name` inside a fresh
   temporary directory, which is removed afterwards."
  [file-name f]
  (let [dir (temp-dir!)]
    (try
      (f (.getPath (File. dir ^String file-name)))
      (finally
        (delete-tree! dir)))))

;; --- assert-golden: creates file on first run ---

(deftest assert-golden-creates-file-test
  (testing "assert-golden creates golden file when it doesn't exist"
    (with-throwaway-golden "create-test.edn"
      (fn [path]
        (golden/assert-golden path {:a 1 :b [2 3]})
        (is (.exists (File. ^String path)) "golden file created")
        (is (= {:a 1 :b [2 3]} (edn/read-string (slurp path)))
            "file contains correct EDN")))))

;; --- assert-golden: matches on second run ---

(deftest assert-golden-matches-existing-test
  (testing "assert-golden passes when value matches stored snapshot"
    (with-throwaway-golden "match-test.edn"
      (fn [path]
        ;; First run: creates snapshot; second run: must match
        (golden/assert-golden path {:x 42})
        (golden/assert-golden path {:x 42})))))

;; --- assert-golden: detects drift ---

(deftest assert-golden-detects-mismatch-test
  (testing "assert-golden fails when value diverges from snapshot"
    (with-throwaway-golden "mismatch-test.edn"
      (fn [path]
        (golden/assert-golden path {:original true})
        (let [results (atom {:pass 0 :fail 0})]
          (binding [clojure.test/report
                    (fn [{:keys [type]}]
                      (case type
                        :pass (swap! results update :pass inc)
                        :fail (swap! results update :fail inc)
                        nil))]
            (golden/assert-golden path {:changed true}))
          (is (pos? (:fail @results))
              "mismatch should produce a test failure"))))))

;; --- update-golden! ---

(deftest update-golden-overwrites-test
  (testing "update-golden! overwrites existing snapshot"
    (with-throwaway-golden "update-test.edn"
      (fn [path]
        (golden/assert-golden path {:v1 true})
        (golden/update-golden! path {:v2 true})
        (is (= {:v2 true} (edn/read-string (slurp path)))
            "file updated to new value")))))

;; --- deftest-golden macro ---

(golden/deftest-golden simple-golden-macro
  "test/golden/test-artifacts/macro-test.edn"
  (sorted-map :a 1 :b 2 :c 3))

;; --- the tracked golden survives the throwaway tests ---

(deftest throwaway-goldens-leave-the-tracked-golden-alone
  (testing "running every throwaway-golden test keeps the tracked golden byte-identical"
    (let [before (slurp tracked-golden)]
      (binding [clojure.test/report (fn [_])]
        (doseq [t [assert-golden-creates-file-test assert-golden-matches-existing-test
                   assert-golden-detects-mismatch-test update-golden-overwrites-test]]
          (t)))
      (is (.exists (File. ^String tracked-golden)) "tracked golden still exists")
      (is (= before (when (.exists (File. ^String tracked-golden)) (slurp tracked-golden)))
          "tracked golden unchanged"))))
