(ns fintrack.identifier-test
  (:require
   [clojure.test :refer [are deftest is]]
   [fintrack.identifier :as identifier]))

(set! *warn-on-reflection* true)

(def ^:private random-length 10)

(deftest it-has-the-moment-the-version-and-the-variant
  (is (= #uuid "01234567-89ab-7fff-bfff-ffffffffffff"
         (identifier/at 0x0123456789AB
                        (byte-array (repeat random-length -1))))))

(deftest two-are-never-the-same
  (let [made (repeatedly 1000 identifier/create)]
    (is (apply distinct? made))
    (is (every? #(= 7 (.version ^java.util.UUID %)) made))))

(deftest only-the-usual-form-is-read
  (is (= #uuid "0199a1b2-0000-7000-8000-000000000001"
         (identifier/parse "0199A1B2-0000-7000-8000-000000000001")))
  (are [written] (nil? (identifier/parse written))
    nil "" "x" "1-1-1-1-1" " 0199a1b2-0000-7000-8000-000000000001"))
