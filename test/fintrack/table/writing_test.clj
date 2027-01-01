(ns fintrack.table.writing-test
  (:require
   [clojure.test :refer [deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.calendar :as calendar]
   [fintrack.table.amount :as amount]
   [fintrack.table.build :as build]
   [fintrack.table.date :as date]
   [fintrack.table.writing :as writing]
   [fintrack.text :as text])
  (:import
   (java.time LocalDate)))

(set! *warn-on-reflection* true)

(def ^:private tries 200)

(defn- written
  [sheets]
  (build/sheets-in (writing/workbook sheets)))

(defn- written-row
  [cells]
  (written [{:name "A" :widths [] :rows [cells]}]))

(deftest the-sheets-keep-their-names-their-order-and-their-lines
  (is (= [["Um & \"dois\"" [[1 ["Nome"]] [3 ["7"]]]]
          ["Vazia" []]]
         (for [one (written [{:name   "Um & \"dois\""
                              :widths [10]
                              :rows   [[[:heading "Nome"]] [] [[:count 7]]]}
                             {:name "Vazia" :widths [] :rows []}])]
           [(:name one)
            (map (juxt :number #(mapv :text (:cells %))) (:rows one))]))))

(deftest what-a-file-cannot-hold-is-left-out
  (is (= [[["abc"]]]
         (map build/texts-of
              (written-row [[:label "a\u0007b\u0000c\uFFFF"]])))))

(def ^:private letters
  "Any character, the ones out of the basic plane included."
  (gen/fmap (fn [points]
              (let [all (StringBuilder.)]
                (run! #(.appendCodePoint all (int %)) points)
                (str all)))
            (gen/vector (gen/one-of [(gen/choose 0x20 0xD7FF)
                                     (gen/elements [0x9 0xA 0xD])
                                     (gen/choose 0xE000 0xFFFD)
                                     (gen/choose 0x10000 0x10FFFF)])
                        1
                        30)))

(check/defspec every-text-comes-back tries
  (prop/for-all [content letters]
    (let [visible (str "x" (text/strip content) "x")]
      (= [[[visible "end"]]]
         (map build/texts-of
              (written-row [[:label visible] [:label "end"]]))))))

(check/defspec every-amount-and-every-day-come-back tries
  (prop/for-all [cents (gen/large-integer* {:min -99999999999 :max 99999999999})
                 days  (gen/choose 1 109000)]
    (let [day           (calendar/add-days (LocalDate/of 1901 1 1) days)
          [one another] (-> (written-row [[:amount cents] [:day day]])
                            first
                            :rows
                            first
                            :cells)]
      (and (= cents (amount/parse :dot-groups one))
           (= day (date/parse date/brazilian another))))))
