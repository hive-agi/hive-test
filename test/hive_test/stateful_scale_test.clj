(ns hive-test.stateful-scale-test
  "Exploration cost stays linear in the reachable states: a 45 x 45 grid
   (2025 states) is explored and checked well inside a generous bound.

   Measured 2026-12-03 on a host at load 40: explore 12-80 ms, check about
   50 ms for 2025 states; 119 ms for 16129. A visited set scanned linearly
   would take minutes here."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-test.stateful :as sf]))

(def ^:private side 45)

(def ^:private grid
  "Two bounded counters; every pair (a, b) below `side` is reachable."
  {:init     (fn [] {:a 0 :b 0})
   :commands {:a {:pre (fn [m _] (< (:a m) (dec side))) :next (fn [m _] (update m :a inc))}
              :b {:pre (fn [m _] (< (:b m) (dec side))) :next (fn [m _] (update m :b inc))}}
   :goals    {:corner (fn [m] (= m {:a (dec side) :b (dec side)}))}})

(def ^:private bound-ms 20000)

(defn- elapsed-ms
  "`[ms value]` of calling `f`."
  [f]
  (let [start (System/nanoTime)
        value (f)]
    [(quot (- (System/nanoTime) start) 1000000) value]))

(deftest about-2000-states-explore-within-the-bound
  (testing "explore"
    (let [[ms g] (elapsed-ms #(sf/explore grid {:max-states 100000 :max-depth 1000}))]
      (is (= (* side side) (count (:states g))))
      (is (false? (:truncated? g)))
      (is (< ms bound-ms) (str "explore took " ms " ms"))))
  (testing "check"
    (let [[ms r] (elapsed-ms #(sf/check grid {:max-states 100000 :max-depth 1000}))]
      (is (:ok? r) (sf/report-str r))
      (is (< ms bound-ms) (str "check took " ms " ms")))))
