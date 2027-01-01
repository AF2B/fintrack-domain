(ns fintrack.calendar-test
  (:require
   [clojure.test :refer [are deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.calendar :as calendar])
  (:import
   (java.time LocalDate)))

(set! *warn-on-reflection* true)

(def ^:private tries 500)
(def ^:private first-day (LocalDate/of 1900 1 1))
(def ^:private last-day (LocalDate/of 2200 12 31))
(def ^:private april (calendar/parse-month "2026-04"))

(deftest a-day-that-does-not-exist-becomes-the-last-one-of-the-month
  (are [start months end]
       (= end (str (calendar/add-months-to-date (calendar/parse-date start)
                                                months)))
    "2026-04-15" 1  "2026-05-15"
    "2026-01-31" 1  "2026-02-28"
    "2028-01-31" 1  "2028-02-29"
    "2026-01-31" 2  "2026-03-31"
    "2026-12-31" 1  "2027-01-31"
    "2026-03-31" -1 "2026-02-28"))

(deftest months-cross-the-year
  (is (= "2027-01" (str (calendar/add-months april 9))))
  (is (= "2025-12" (str (calendar/add-months april -4))))
  (is (= 8 (calendar/months-between april (calendar/parse-month "2026-12"))))
  (is (= -4 (calendar/months-between april (calendar/parse-month "2025-12"))))
  (is (= "2026-04-30" (str (calendar/day-in april 31))))
  (is (= "2026-04-01" (str (calendar/day-in april 0)))))

(deftest text-that-is-not-a-day-is-refused
  (are [written] (nil? (calendar/parse-date written))
    nil "" "2026-02-30" "2026-4-1" "0001-01-01" "2026-01-01x" "2201-01-01"
    " 2026-01-01" "2026-00-10"))

(deftest text-that-is-not-a-month-is-refused
  (are [written] (nil? (calendar/parse-month written))
    nil "" "2026-13" "2026-04-01" "9999-01" "2026-4" "1899-12"))

(check/defspec every-accepted-day-reads-back tries
  (prop/for-all [days (gen/choose 0 (calendar/days-between first-day last-day))]
    (let [date (calendar/add-days first-day days)]
      (= date (calendar/parse-date (str date))))))
