(ns fintrack.table.date-test
  (:require
   [clojure.test :refer [are deftest is testing]]
   [fintrack.calendar :as calendar]
   [fintrack.table.build :as build]
   [fintrack.table.date :as date]
   [fintrack.table.name :as table-name])
  (:import
   (java.time LocalDate)
   (java.time.format DateTimeFormatter)
   (java.util Locale)))

(set! *warn-on-reflection* true)

(def ^:private fifth-of-april
  ["2026-04-05" "2026/04/05" "2026-04-05T10:30:00Z" "2026-04-05 10:30"
   "20260405" "05/04/2026" "5/4/2026" "05/04/26"
   "05-04-2026" "5 de abril de 2026" "Apr 5, 2026" "5 April 2026"
   "domingo, 5 de abril de 2026" "Dom 05/04/2026" "05/04/2026 (dom)"
   "Sunday, April 5, 2026" "05/04/2026 às 10:30"
   "5 de abril de 2026 às 10:30" "05/04/2026 10h30" "05/04/2026 às 10h"])

(def ^:private not-dates
  ["" "Total" "31/02/2026" "2026-13-01" "04/15/2026" "05/04" "1/1/1" "10:30"
   "5 xyz 2026" "46117" "Sexto 05/04/2026" ":" "1::"])

(def ^:private weekdays
  ["segunda-feira" "terça-feira" "quarta-feira" "quinta-feira" "SEXTA-FEIRA"
   "sábado" "domingo"
   "seg" "ter" "qua" "qui" "sex" "sáb" "dom"
   "Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"])

(defn- day
  [written]
  (some-> (date/parse date/brazilian (build/written written)) str))

(defn- month
  [written]
  (some-> (date/parse-month date/brazilian (build/written written)) str))

(defn- serial
  [number]
  (some-> (date/parse date/brazilian (build/numeric number)) str))

(defn- first-of
  [contents]
  (str (date/parse (date/convention-of (build/column contents) 0)
                   (build/written (first contents)))))

(deftest every-way-that-people-write
  (doseq [written fifth-of-april]
    (testing written
      (is (= "2026-04-05" (day written))))))

(deftest the-first-day-has-an-ordinal
  (are [written] (= "2026-04-01" (day written))
    "1º/04/2026"
    "1º de abril de 2026"
    "1° de abril de 2026"))

(deftest the-day-of-the-week-says-nothing-new
  (doseq [[number weekday] (map vector (cycle (range 6 13)) weekdays)]
    (testing weekday
      (is (= (format "2026-04-%02d" number)
             (day (str weekday ", " number " de abril de 2026")))))))

(deftest what-is-not-a-date-is-refused
  (doseq [written not-dates]
    (testing written
      (is (nil? (day written))))))

(deftest a-number-is-a-day-of-excel
  (is (= "2026-04-05" (serial "46117")))
  (is (= "2026-04-05" (serial "46117.75")))
  (is (= "1900-01-01" (serial "1")))
  (is (= "1900-03-01" (serial "61")))
  (is (nil? (serial "3000000")))
  (is (nil? (serial "-1"))))

(deftest the-column-tells-what-comes-first
  (is (= "2026-05-04" (first-of ["04/05/2026"])))
  (is (= "2026-04-05" (first-of ["04/05/2026" "04/15/2026"])))
  (is (= "2026-05-04" (first-of ["04/05/2026" "04/15/2026" "15/04/2026"]))))

(deftest a-month-alone-or-of-a-date
  (are [written] (= "2026-04" (month written))
    "2026-04" "04/2026" "4/26" "abr/2026" "Abril de 2026" "2026-04-15"
    "15/04/2026")
  (are [written] (nil? (month written))
    "" "2026" "13/2026" "2026-13" "abril"))

(deftest every-accepted-day-reads-back-in-each-order
  (let [start (LocalDate/of 1900 1 1)
        days  (map #(calendar/add-days start %)
                   (range (inc (calendar/days-between
                                start
                                (LocalDate/of 2200 12 31)))))]
    (doseq [[layout evidence] {"dd/MM/yyyy" "31/01/2026"
                               "MM/dd/yyyy" "01/31/2026"
                               "yyyy-MM-dd" ""
                               "d/MMM/yyyy" ""}]
      (testing layout
        (let [convention (date/convention-of (build/column [evidence]) 0)
              formatter  (DateTimeFormatter/ofPattern layout Locale/ENGLISH)]
          (is (empty? (remove (fn [^LocalDate one]
                                (= one
                                   (date/parse convention
                                               (build/written
                                                (.format one formatter)))))
                              days))))))))

(deftest names-are-compared-without-accents-marks-and-parentheses
  (are [written folded] (= folded (table-name/fold written))
    "Valor (R$)" "valor"
    " VALOR: "   "valor"
    "Descrição"  "descricao"
    "Data_Mov."  "data mov"
    "("          ""))
