(ns fintrack.direction
  "Tells money that comes in, :income, from money that goes out, :expense."
  (:require
   [clojure.set :as set]))

(def ^:private codes
  {:income  "entrada"
   :expense "saida"})

(def ^:private labels
  {:income  "Entrada"
   :expense "Saída"})

(def ^:private code->direction (set/map-invert codes))
(def ^:private label->direction (set/map-invert labels))

(def every
  "The directions that money can take."
  [:income :expense])

(defn code
  "Returns the code that databases and services exchange.
   - direction: :income or :expense"
  [direction]
  (codes direction))

(defn parse
  "Reads what `code` writes, or returns nil.
   - text: what may be a code"
  [text]
  (code->direction text))

(defn label
  "Returns the text that a person reads.
   - direction: :income or :expense"
  [direction]
  (labels direction))

(defn parse-label
  "Reads what `label` writes, as in a cell of a spreadsheet, or returns nil.
   - text: what may be a label"
  [text]
  (label->direction text))
