(ns fintrack.table.amount-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.money :as money]
   [fintrack.table.amount :as amount]
   [fintrack.table.build :as build]))

(def ^:private tries 300)

(def ^:private accepted
  {"10" 1000, "10,5" 1050, "10,50" 1050, "10.50" 1050, "0,01" 1, "0.5" 50
   "1.234" 123400, "1.234,56" 123456, "1,234.56" 123456
   "1.234.567" 123456700, "1.234.567,89" 123456789
   "R$ 1.234,56" 123456, "R$\u00a010,50" 1050, "10,5000" 1050, "+10,50" 1050
   ",50" 50, ".5" 50, "R$ ,05" 5
   "-10,50" -1050, "- R$ 10,50" -1050, "R$ -10,50" -1050, "(10,50)" -1050
   "10,50-" -1050, "-,50" -50
   "(R$ 10,50)" -1050, "R$ (10,50)" -1050, "BRL (1.234,56)" -123456
   "\u221210,50" -1050, "\u201310,50" -1050, "\u2014 10,50" -1050
   "10,50\u2013" -1050
   "10,50 D" -1050, "10,50 C" 1050, "10,50 (-)" -1050, "10,50 (+)" 1050
   "10,50 DB" -1050, "10,50DR" -1050, "10,50 CR" 1050})

(def ^:private refused
  ["" "-" "R$" "abc" "10,505" "1,234" "1.23.456" "12.34,56" "1.234,567" "1,2,3"
   "." "," "-," ",505" "1e3" "10,50x" "99999999999999999999" "1000000000,01"
   "D" "()"])

(deftest every-way-that-people-write
  (doseq [[written expected] accepted]
    (testing written
      (is (= expected (amount/parse :dot-groups (build/written written)))))))

(deftest what-is-unclear-is-refused
  (doseq [written refused]
    (testing written
      (is (nil? (amount/parse :dot-groups (build/written written)))))))

(deftest a-number-is-never-rounded
  (doseq [[number expected] {"1234.56"             123456
                             "0.30000000000000004" 30
                             "-1.5E+3"             -150000}]
    (is (= expected (amount/parse :dot-groups (build/numeric number)))))
  (doseq [number ["1.234" "1.005" "1e30" "NaN" "1e999999999"]]
    (is (nil? (amount/parse :dot-groups (build/numeric number))))))

(deftest the-column-tells-what-a-comma-means
  (is (= :comma-groups
         (amount/convention-of (build/column ["1,234" "10.50"]) [0])))
  (is (= :dot-groups
         (amount/convention-of (build/column ["1,234" "10.50" "10,50"]) [0])))
  (is (= 123400 (amount/parse :comma-groups (build/written "1,234"))))
  (is (nil? (amount/parse :comma-groups (build/written "1.234"))))
  (is (nil? (amount/parse :dot-groups (build/written "1,234")))))

(check/defspec every-way-of-writing-gives-back-the-same-cents tries
  (prop/for-all [cents (gen/large-integer* {:min -100000000000
                                            :max 100000000000})]
    (let [brazilian (money/render cents)
          english   (str/escape brazilian {\. "," \, "."})
          plain     (str/replace brazilian "." "")]
      (every? #(= cents (amount/parse :dot-groups (build/written %)))
              [brazilian english plain]))))

(check/defspec an-accepted-amount-respects-the-limit tries
  (prop/for-all [letters (gen/vector (gen/elements "0123456789.,-()eERr$ dDcC")
                                     0
                                     24)
                 cell    (gen/elements [build/written build/numeric])]
    (let [cents (amount/parse :dot-groups (cell (apply str letters)))]
      (or (nil? cents)
          (<= (money/magnitude cents) money/max-amount)))))
