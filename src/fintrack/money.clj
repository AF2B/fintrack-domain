(ns fintrack.money
  "Amounts of money in cents of real, as whole numbers, so that no value is ever
   rounded by accident. The arithmetic of Clojure throws when a number does not
   fit: an amount never wraps in silence."
  (:require
   [clojure.string :as str]
   [fintrack.decimal :as decimal])
  (:import
   (java.math RoundingMode)))

(set! *warn-on-reflection* true)

(def max-amount
  "The largest amount that one entry may carry: one billion reais."
  100000000000)

(def whole-share
  "The proportion of the total, in basis points: 100%."
  10000)

(def ^:private cents-per-real 100)
(def ^:private digits-per-group 3)
(def ^:private decimal-places 2)

(defn total
  "Adds up amounts.
   - amounts: amounts in cents"
  [amounts]
  (reduce + 0 amounts))

(defn magnitude
  "Returns an amount without its sign.
   - amount: an amount in cents"
  [amount]
  (abs amount))

(defn split
  "Divides an amount into parts whose sum is exactly the original, or returns
   nil when some part would be zero. Every part is rounded down and the last one
   takes the difference.
   - amount: the amount to divide, in cents
   - parts: how many parts"
  [amount parts]
  (when (and (pos? parts) (<= parts amount))
    (let [part   (quot amount parts)
          others (dec parts)]
      (conj (vec (repeat others part))
            (- amount (* part others))))))

(defn- grouped
  "Writes a number with a dot between its thousands."
  [number]
  (->> (str number)
       reverse
       (partition-all digits-per-group)
       (map #(apply str (reverse %)))
       reverse
       (str/join ".")))

(defn render
  "Writes an amount for a Brazilian reader: R$ 1.234,56.
   - amount: an amount in cents"
  [amount]
  (let [size (magnitude amount)]
    (str (when (neg? amount) "-")
         "R$ "
         (grouped (quot size cents-per-real))
         (format ",%02d" (rem size cents-per-real)))))

(defn- rounded
  "Rounds to the nearest whole number; exactly half goes away from zero."
  ^BigDecimal [^BigDecimal number]
  (.setScale number 0 RoundingMode/HALF_UP))

(defn reais->cents
  "Converts a decimal number of reais to cents, rounding half a cent away from
   zero, or returns nil when it is above the largest amount.
   - reais: a BigDecimal"
  [^BigDecimal reais]
  (let [cents (.movePointRight reais decimal-places)]
    (when (<= (abs cents) max-amount)
      (.longValueExact (rounded cents)))))

(defn parse-decimal
  "Converts a text such as 33.335, a decimal number of reais, to cents. It
   exists for files written with decimals. Returns :invalid when it is not a
   number, and :out-of-range when it is above the largest amount.
   - text: a number with a dot as the separator; an exponent is accepted"
  [text]
  (if-let [reais (decimal/parse text)]
    (or (reais->cents reais) :out-of-range)
    :invalid))

(defn share
  "Returns how much of the whole a part is, in basis points, rounded to the
   nearest one. It is zero when either amount is not positive.
   - part: the amount that is measured, which may exceed the whole
   - whole: the amount that means 100%"
  [part whole]
  (if (and (pos? part) (pos? whole))
    ;; A sum of many years times ten thousand may not fit in 64 bits.
    (long (quot (+ (* (bigint part) whole-share) (quot whole 2)) whole))
    0))
