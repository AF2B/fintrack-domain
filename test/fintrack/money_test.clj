(ns fintrack.money-test
  (:require
   [clojure.test :refer [are deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.money :as money]))

(def ^:private tries 200)

(deftest the-last-part-takes-the-difference
  (is (= [3333 3333 3334] (money/split 10000 3))))

(deftest no-part-is-empty
  (are [parts] (nil? (money/split 2 parts))
    -1
    0
    3))

(deftest a-brazilian-reads-the-amount
  (are [amount written] (= written (money/render amount))
    0                    "R$ 0,00"
    5                    "R$ 0,05"
    123456               "R$ 1.234,56"
    -100000000           "-R$ 1.000.000,00"
    1000000000000000000  "R$ 10.000.000.000.000.000,00"))

(deftest half-a-cent-goes-away-from-zero
  (are [written amount] (= amount (money/parse-decimal written))
    "1500.0"             150000
    "33.333333333333336" 3333
    "0.005"              1
    "-0.005"             -1
    "0.00499999"         0
    "1.5e3"              150000
    "1000000000"         100000000000))

(deftest what-is-not-a-decimal-is-refused
  (are [written] (= :invalid (money/parse-decimal written))
    "" "abc" "1,50" "NaN" "Inf" "0x10" "1/3" "1e999999999" "." "-" "1e" "٣"))

(deftest above-the-limit-is-refused
  (are [written] (= :out-of-range (money/parse-decimal written))
    "1000000000.01"
    "-1e300"))

(deftest a-proportion-is-rounded-to-the-nearest
  (are [part whole points] (= points (money/share part whole))
    1   3   3333
    2   3   6667
    550 500 11000
    1000000000000000000 1000000000000000000 10000
    10  0   0
    -10 5   0))

(deftest an-amount-never-wraps
  (is (thrown? ArithmeticException (money/total [Long/MAX_VALUE 1]))))

(check/defspec the-parts-add-up-to-the-total tries
  (prop/for-all [parts (gen/choose 1 420)
                 extra (gen/large-integer* {:min 0 :max 1000000000000000})]
    (let [amount (+ parts extra)
          split  (money/split amount parts)]
      (and (= parts (count split))
           (= amount (money/total split))
           (every? pos? split)
           (< (- (apply max split) (apply min split)) parts)))))

(check/defspec an-accepted-decimal-respects-the-limit tries
  (prop/for-all [letters (gen/vector (gen/elements "0123456789.eE+-") 0 30)]
    (let [result (money/parse-decimal (apply str letters))]
      (or (keyword? result)
          (and (seq letters)
               (<= (money/magnitude result) money/max-amount))))))
