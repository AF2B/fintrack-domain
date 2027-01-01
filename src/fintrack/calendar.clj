(ns fintrack.calendar
  "Days and months without a time zone, as a financial record needs them: a day
   is a java.time.LocalDate and a month is a java.time.YearMonth. Both are
   written as people sort them, 2026-04-15 and 2026-04.

   What comes from outside goes through `parse-date` and `parse-month`, which
   only accept the years that leave room for any plan in months."
  (:import
   (java.time DateTimeException LocalDate YearMonth)
   (java.time.temporal ChronoUnit)))

(set! *warn-on-reflection* true)

(def ^:private first-year 1900)
(def ^:private last-year 2200)

(def ^:private month-form #"([0-9]{4})-([0-9]{2})")
(def ^:private date-form #"([0-9]{4})-([0-9]{2})-([0-9]{2})")

(defn- accepted-year?
  [year]
  (<= first-year year last-year))

(defn make-month
  "Builds a month of an accepted year, or returns nil.
   - year: the year
   - month: the month, from 1 to 12"
  ^YearMonth [year month]
  (when (and (accepted-year? year) (<= 1 month 12))
    (YearMonth/of (int year) (int month))))

(defn make-date
  "Builds a day of an accepted year, or returns nil when it does not exist.
   - year: the year
   - month: the month, from 1 to 12
   - day: the day of the month"
  ^LocalDate [year
              month
              day]
  (when (accepted-year? year)
    (try
      (LocalDate/of (int year) (int month) (int day))
      (catch DateTimeException _ nil))))

(defn accepted
  "Returns a day when its year is accepted, and nil otherwise.
   - date: a LocalDate"
  [^LocalDate date]
  (when (accepted-year? (.getYear date))
    date))

(defn parse-month
  "Reads a month such as 2026-04, or returns nil.
   - text: what may be a month"
  ^YearMonth [text]
  (when-let [[_ year month] (and (string? text) (re-matches month-form text))]
    (make-month (parse-long year) (parse-long month))))

(defn parse-date
  "Reads a day such as 2026-04-15, which must exist, or returns nil.
   - text: what may be a day"
  ^LocalDate [text]
  (when-let [[_ year month day]
             (and (string? text) (re-matches date-form text))]
    (make-date (parse-long year) (parse-long month) (parse-long day))))

(defn month-of
  "Returns the month that a day belongs to.
   - date: a LocalDate"
  ^YearMonth [date]
  (YearMonth/from date))

(defn day-of-month
  "Returns the day within its month, from 1.
   - date: a LocalDate"
  [^LocalDate date]
  (.getDayOfMonth date))

(defn first-day
  "Returns the first day of a month.
   - month: a YearMonth"
  ^LocalDate [^YearMonth month]
  (.atDay month 1))

(defn last-day
  "Returns the last day of a month.
   - month: a YearMonth"
  ^LocalDate [^YearMonth month]
  (.atEndOfMonth month))

(defn day-in
  "Returns a day of a month. A day that the month does not have becomes the
   closest one.
   - month: a YearMonth
   - day: the day wanted"
  ^LocalDate [^YearMonth month day]
  (.atDay month (int (max 1 (min day (.lengthOfMonth month))))))

(defn add-months
  "Moves a month forward, or backward when the count is negative.
   - month: a YearMonth
   - months: how many months"
  ^YearMonth [^YearMonth month months]
  (.plusMonths month (long months)))

(defn add-months-to-date
  "Keeps the day of the month, or takes the last one when the other month is
   shorter: January 31 plus one month is the last day of February.
   - date: a LocalDate
   - months: how many months"
  ^LocalDate [^LocalDate date months]
  (.plusMonths date (long months)))

(defn add-days
  "Moves a day forward, or backward when the count is negative.
   - date: a LocalDate
   - days: how many days"
  ^LocalDate [^LocalDate date days]
  (.plusDays date (long days)))

(defn months-between
  "Counts the months from one to another. It is negative when the second one
   comes first.
   - start: the YearMonth where the count starts
   - end: the YearMonth where it ends"
  [^YearMonth start ^YearMonth end]
  (.until start end ChronoUnit/MONTHS))

(defn days-between
  "Counts the days from one to another. It is negative when the second one
   comes first.
   - start: the LocalDate where the count starts
   - end: the LocalDate where it ends"
  [^LocalDate start ^LocalDate end]
  (.until start end ChronoUnit/DAYS))

(defn months-from
  "Returns a month and the ones that follow it, as a vector.
   - start: the first YearMonth
   - size: how many months"
  [start size]
  (mapv #(add-months start %) (range size)))

(defn before?
  "Tells whether a day or a month comes before another one.
   - one: a LocalDate or a YearMonth
   - other: another one of the same kind"
  [one other]
  (neg? (compare one other)))

(defn after?
  "Tells whether a day or a month comes after another one.
   - one: a LocalDate or a YearMonth
   - other: another one of the same kind"
  [one other]
  (pos? (compare one other)))
