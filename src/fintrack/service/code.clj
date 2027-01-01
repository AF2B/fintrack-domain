(ns fintrack.service.code
  "The text that a keyword has outside of a program, in the JSON and in the
   database."
  (:require
   [fintrack.direction :as direction]))

(defn text
  "Returns the text of a keyword: its name, or the code of a direction.
   - value: a keyword"
  ^String [value]
  (or (direction/code value)
      (name value)))
