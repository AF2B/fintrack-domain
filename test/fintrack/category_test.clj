(ns fintrack.category-test
  (:require
   [clojure.test :refer [are deftest is]]
   [fintrack.category :as category]
   [fintrack.direction :as direction]))

(def ^:private known 22)
(def ^:private custom "custom-6f2c1f0e-8f0b-4c39-9d5e-0a1b2c3d4e5f")

(deftest every-built-in-category-reads-back
  (is (every? #(= (:id %) (category/parse (:id %))) category/builtins)))

(deftest no-two-categories-share-a-code-or-a-label
  (is (= known (count (distinct (map :id category/builtins)))))
  (is (= known (count (distinct (map :label category/builtins))))))

(deftest a-custom-category-reads-back
  (is (= custom (category/parse custom)))
  (is (= custom (category/custom (category/custom-id custom))))
  (is (nil? (category/custom-id category/other))))

(deftest an-unknown-category-is-refused
  (are [written] (nil? (category/parse written))
    nil "" "Moradia" "custom-" "custom-x" "custom-1-1-1-1-1"))

(deftest every-direction-reads-back
  (is (= #{:income :expense} (set direction/every)))
  (doseq [one direction/every]
    (is (= one (direction/parse (direction/code one))))
    (is (= one (direction/parse-label (direction/label one))))))
