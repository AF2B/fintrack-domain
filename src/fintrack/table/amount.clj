(ns fintrack.table.amount
  "Reads the amounts of money that people and banks write in a spreadsheet.

   A convention tells what a dot or a comma with three digits after it means, as
   in 1.234: :dot-groups when the dot separates thousands, as a Brazilian
   writes, and :comma-groups when the comma does, as in English."
  (:require
   [clojure.string :as str]
   [fintrack.decimal :as decimal]
   [fintrack.money :as money]
   [fintrack.table.sheet :as sheet]
   [fintrack.text :as text])
  (:import
   (java.math RoundingMode)))

(set! *warn-on-reflection* true)

(def ^:private group-marks
  {:dot-groups   "."
   :comma-groups ","})

(def ^:private max-digits 16)
(def ^:private cents-places 2)

(def ^:private noise
  "How far from a whole number of cents a binary fraction may put an amount."
  0.001M)

(def ^:private printed-minus
  "What a text editor writes for the minus: its own sign, an en dash or an em
   dash."
  #"[\u2212\u2013\u2014]")

(def ^:private marks
  "What is written around an amount and does not change it, except for the sign
   that some banks put in parentheses."
  [["(-)" "-"]
   ["(+)" ""]
   ["r$" ""]
   ["brl" ""]
   ["+" ""]
   [" " ""]
   ["\u00a0" ""]
   ["\u202f" ""]])

(def ^:private direction-marks
  "What is written after an amount to tell a debit from a credit; true is a
   debit. The longest ones come first."
  [["db" true] ["dr" true] ["cr" false] ["d" true] ["-" true] ["c" false]])

(defn grouped?
  "Tells an amount with one separator and three digits after it, such as 1.234.
   It may be a thousand, or one with three decimal places.
   - written: the amount"
  [written]
  (boolean (re-matches #"-?[1-9][0-9]{0,2}[.,][0-9]{3}" written)))

(defn- decimal-separator
  "Returns the separator of the cents, or nil when there is none, or when it
   cannot be told from a separator of thousands."
  [written]
  (let [found (re-seq #"[.,]" written)
        mark  (last found)]
    (when (and mark
               (= 1 (count (filter #{mark} found)))
               (or (< 1 (count (distinct found)))
                   (not (grouped? written))))
      mark)))

(defn- take-parentheses
  [written]
  (if-let [[_ inner] (re-matches #"(?s)\((.*)\)" written)]
    {:digits inner :negative? true}
    {:digits written :negative? false}))

(defn- take-direction
  [amount]
  (or (some (fn [[mark debit?]]
              (when-let [digits (text/without-suffix (:digits amount) mark)]
                {:digits    digits
                 :negative? (or (:negative? amount) debit?)}))
            direction-marks)
      amount))

(defn- take-minus
  [amount]
  (if-let [digits (text/without-prefix (:digits amount) "-")]
    {:digits digits :negative? true}
    amount))

(defn- unsigned
  "Takes out everything that is not a digit or a separator, and tells whether
   the amount is negative."
  [written]
  (let [lower (str/replace (text/lower (text/strip written)) printed-minus "-")]
    (-> (reduce (fn [current [mark replacement]]
                  (str/replace current mark replacement))
                lower
                marks)
        take-parentheses
        take-direction
        take-minus)))

(defn convention-of
  "Learns from some columns how their amounts are written. Most amounts speak
   for themselves, such as 1,234.56; they decide for the few that do not, such
   as 1,234.
   - table: a sheet
   - columns: the columns with amounts, counted from 0"
  [table columns]
  (let [separators (into #{}
                         (comp (mapcat (fn [row]
                                         (map #(sheet/cell-at row %) columns)))
                               (remove :numeric?)
                               (keep (comp decimal-separator :digits unsigned
                                           :text)))
                         (:rows table))]
    (if (and (separators ".") (not (separators ",")))
      :comma-groups
      :dot-groups)))

(defn- join-groups
  "Takes out the separators of thousands, which must be in the right places and
   all the same."
  [written]
  (when (re-matches #"[0-9]+|[0-9]{1,3}([.,])[0-9]{3}(?:\1[0-9]{3})*" written)
    (str/replace written #"[.,]" "")))

(defn- two-places
  "Returns exactly two digits of cents. More places are fine as long as they add
   nothing: 10,5000."
  [fraction]
  (when (re-matches #"[0-9]{0,2}0*" fraction)
    (subs (str fraction "00") 0 cents-places)))

(defn- split-at-last
  [^String written mark]
  (if mark
    (let [position (.lastIndexOf written ^String mark)]
      [(subs written 0 position) (subs written (inc position))])
    [written ""]))

(defn- parse-digits
  "Reads an amount whose sign was taken out."
  [convention written]
  (let [separator        (decimal-separator written)
        [whole fraction] (split-at-last written separator)
        reais            (join-groups (if (and (= "" whole) (seq fraction))
                                        "0"
                                        whole))
        cents            (two-places fraction)]
    (when (and (or separator
                   (not (grouped? written))
                   (str/includes? written (group-marks convention)))
               reais
               cents
               (<= (count reais) max-digits))
      (parse-long (str reais cents)))))

(defn- parse-number
  "Reads a number that the file already holds as one. A program that keeps it as
   a binary fraction adds some noise, which is accepted."
  [written]
  (when-let [reais (decimal/parse written)]
    (let [exact   (.movePointRight reais cents-places)
          rounded (.setScale exact 0 RoundingMode/HALF_UP)]
      (when (and (<= (abs rounded) money/max-amount)
                 (<= (abs (.subtract exact rounded)) noise))
        (.longValueExact rounded)))))

(defn parse
  "Returns the amount of a cell in cents, negative when it is written -1,00,
   (1,00) or 1,00 D, as banks do for a debit. Returns nil when the cell has no
   amount, or one that is not a whole number of cents: nothing is rounded.
   - convention: what `convention-of` returns
   - cell: a cell of a sheet"
  [convention cell]
  (if (:numeric? cell)
    (parse-number (:text cell))
    (let [{:keys [digits negative?]} (unsigned (:text cell))
          cents                      (parse-digits convention digits)]
      (when (and cents (<= cents money/max-amount))
        (if negative? (- cents) cents)))))
