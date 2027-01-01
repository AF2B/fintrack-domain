(ns fintrack.table.date
  "Reads the dates that people and programs write in a spreadsheet.

   A convention is a map of :from-1904? and :order, which tells what comes first
   in 04/05/2026: :day-first or :month-first."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.decimal :as decimal]
   [fintrack.table.sheet :as sheet]
   [fintrack.text :as text])
  (:import
   (java.math RoundingMode)
   (java.time LocalDate)))

(set! *warn-on-reflection* true)

(def brazilian
  "Reads 04/05/2026 as a Brazilian does: the fourth of May."
  {:from-1904? false :order :day-first})

(def ^:private year-digits 4)
(def ^:private months-in-year 12)

(def ^:private last-serial
  "The last day that Excel knows: 31/12/9999."
  2958465)

(def ^:private false-leap-day
  "Excel believes that 1900 had a February 29, so the days before it are one
   ahead."
  60)

(def ^:private start-of-1900 (LocalDate/of 1899 12 30))
(def ^:private start-of-1904 (LocalDate/of 1904 1 1))

(def ^:private first-year-of-last-century
  "A year of two digits is of this century up to the one before this."
  70)

(def ^:private part-form
  "The letters and the numbers of a date. The ordinal of \"1º de abril\" counts
   as a letter of Unicode, and divides here."
  #"[\p{L}\p{N}&&[^º]]+")

(def ^:private hour-form
  "A time without a colon, such as 10h30 and 10h."
  #"[0-9]+h[0-9]*")

(def ^:private silent-words
  "Words around a date that say nothing that the date does not."
  #{"de" "às" "as"
    "feira" "domingo" "segunda" "terça" "quarta" "quinta" "sexta" "sábado"
    "sabado"
    "dom" "seg" "ter" "qua" "qui" "sex" "sáb" "sab"
    "sunday" "monday" "tuesday" "wednesday" "thursday" "friday" "saturday"
    "sun" "mon" "tue" "wed" "thu" "fri" "sat"})

(def ^:private months
  "The months by the start of their names, in Portuguese and in English."
  (merge (zipmap ["jan" "fev" "mar" "abr" "mai" "jun"
                  "jul" "ago" "set" "out" "nov" "dez"]
                 (range 1 (inc months-in-year)))
         {"feb" 2 "apr" 4 "may" 5 "aug" 8 "sep" 9 "oct" 10 "dec" 12}))

(def ^:private month-name-length 3)

(defn- number
  [written]
  (text/whole-number written year-digits))

(defn- without-clock
  "Takes out a time such as 10:30, which must come after the date. Returns nil
   when it does not."
  [^String written]
  (let [colon (.indexOf written ":")]
    (if (neg? colon)
      written
      (loop [position (dec colon)]
        (cond
          (neg? position)
          nil

          (contains? #{\space \T \,} (.charAt written position))
          (subs written 0 position)

          :else
          (recur (dec position)))))))

(defn- parts-of
  "Returns the parts of a date, without the time, the day of the week and the
   words that join them."
  [written]
  (->> (or (without-clock written) "")
       (re-seq part-form)
       (remove (fn [part]
                 (let [lower (text/lower part)]
                   (or (re-matches hour-form lower)
                       (silent-words lower)))))
       vec))

(defn- full-year
  "Completes a year of two digits."
  [written]
  (when-let [year (number written)]
    (condp = (count written)
      year-digits year
      2           (+ year (if (< year first-year-of-last-century) 2000 1900))
      nil)))

(defn- month-by-name
  [written]
  (months (text/at-most (text/lower written) month-name-length)))

(defn- assemble
  [year
   month
   day]
  (let [year  (full-year year)
        month (or (number month) (month-by-name month))
        day   (number day)]
    (when (and year month day)
      (calendar/make-date year month day))))

(defn- parse-parts
  [convention [one two three :as parts]]
  (when (= 3 (count parts))
    (cond
      (= year-digits (count one))
      (assemble one two three)

      (or (= :month-first (:order convention))
          (Character/isLetter (char (first one))))
      (assemble three one two)

      :else
      (assemble three two one))))

(defn- parse-compact
  "Reads a date without separators, as some banks write it: 20260415."
  [written]
  (when-let [[_ year month day]
             (re-matches #"([0-9]{4})([0-9]{2})([0-9]{2})" written)]
    (calendar/parse-date (str year "-" month "-" day))))

(defn- parse-serial
  "Reads the number of days that Excel keeps for a date."
  [convention written]
  (when-let [serial (decimal/parse written)]
    (when (and (not (neg? serial)) (<= serial last-serial))
      (let [days       (.longValueExact (.setScale serial 0 RoundingMode/FLOOR))
            correction (if (and (not (:from-1904? convention))
                                (< serial false-leap-day))
                         1
                         0)]
        (calendar/accepted
         (calendar/add-days (if (:from-1904? convention)
                              start-of-1904
                              start-of-1900)
                            (+ days correction)))))))

(defn parse
  "Returns the day of a cell, or nil: a date of Excel, 2026-04-15, 15/04/2026,
   15/04/26, \"15 de abril de 2026\" and the like, with or without the time.
   - convention: what `convention-of` returns
   - cell: a cell of a sheet"
  [convention cell]
  (or (parse-compact (:text cell))
      (if (:numeric? cell)
        (parse-serial convention (:text cell))
        (parse-parts convention (parts-of (:text cell))))))

(defn parse-month
  "Returns the month of a cell, or nil: 2026-04, 04/2026, \"abril de 2026\", or
   the month of a date.
   - convention: what `convention-of` returns
   - cell: a cell of a sheet"
  [convention cell]
  (let [[one two :as parts] (parts-of (:text cell))]
    (some-> (if (and (not (:numeric? cell)) (= 2 (count parts)))
              (if (= year-digits (count one))
                (assemble one two "1")
                (assemble two one "1"))
              (parse convention cell))
            calendar/month-of)))

(defn- first-numbers
  "Returns the two first numbers of a date such as 04/05/2026, or nil."
  [cell]
  (let [[one two :as parts] (parts-of (:text cell))]
    (when (and (not (:numeric? cell))
               (= 3 (count parts))
               (not= year-digits (count one)))
      (let [pair [(number one) (number two)]]
        (when (every? some? pair)
          pair)))))

(defn convention-of
  "Learns from a column how its dates are written. The month only comes first
   when some date cannot be read otherwise, such as 04/15/2026, and none denies
   it.
   - table: a sheet
   - column: the column, counted from 0"
  [table column]
  (let [pairs (keep #(first-numbers (sheet/cell-at % column)) (:rows table))
        late? #(< months-in-year %)]
    {:from-1904? (:from-1904? table)
     :order      (if (and (some (comp late? second) pairs)
                          (not-any? (comp late? first) pairs))
                   :month-first
                   :day-first)}))
