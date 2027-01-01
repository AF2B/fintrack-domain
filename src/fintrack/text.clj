(ns fintrack.text
  "What the readers of files need from a text. A space here is any space of
   Unicode, the one that does not break included: spreadsheets and pages are
   full of them, and the functions of the platform leave them there."
  (:require
   [clojure.string :as str])
  (:import
   (java.util Locale)))

(set! *warn-on-reflection* true)

(defn space?
  "Tells whether a letter is a space.
   - letter: a character"
  [letter]
  (let [code (int (char letter))]
    (or (Character/isWhitespace code)
        (Character/isSpaceChar code))))

(defn strip-start
  "Takes out the spaces before a text.
   - text: any text"
  ^String [^String text]
  (let [size (.length text)]
    (loop [start 0]
      (if (and (< start size) (space? (.charAt text start)))
        (recur (inc start))
        (.substring text start)))))

(defn strip
  "Takes out the spaces around a text.
   - text: any text"
  ^String [^String text]
  (let [^String from-start (strip-start text)]
    (loop [end (.length from-start)]
      (if (and (pos? end) (space? (.charAt from-start (dec end))))
        (recur (dec end))
        (.substring from-start 0 end)))))

(defn squeeze
  "Takes out the spaces around a text, and makes one of each group of spaces
   inside it.
   - text: any text"
  ^String [^String text]
  (let [stripped (strip text)
        written  (StringBuilder. (.length stripped))]
    (dotimes [position (.length stripped)]
      (let [letter (.charAt stripped position)]
        (if (space? letter)
          (when-not (space? (.charAt stripped (dec position)))
            (.append written \space))
          (.append written letter))))
    (str written)))

(defn lower
  "Writes a text in lower case, whatever the language of the machine.
   - text: any text"
  ^String [^String text]
  (.toLowerCase text Locale/ROOT))

(defn without-prefix
  "Returns what comes after a prefix, or nil when the text does not start with
   it.
   - text: any text
   - prefix: what it may start with"
  [^String text ^String prefix]
  (when (str/starts-with? text prefix)
    (.substring text (.length prefix))))

(defn without-suffix
  "Returns what comes before a suffix, or nil when the text does not end with
   it.
   - text: any text
   - suffix: what it may end with"
  [^String text ^String suffix]
  (when (str/ends-with? text suffix)
    (.substring text 0 (- (.length text) (.length suffix)))))

(defn at-most
  "Returns the start of a text.
   - text: any text
   - size: the most letters to keep"
  ^String [^String text size]
  (.substring text 0 (min (.length text) (long size))))

(defn digits?
  "Tells whether a text has only the digits from 0 to 9. An empty one does.
   - text: any text"
  [text]
  (boolean (re-matches #"[0-9]*" text)))

(defn whole-number
  "Reads a text that has only digits, and no more of them than a limit, or
   returns nil.
   - text: any text
   - max-digits: the most digits accepted, up to 18"
  [text max-digits]
  (when (and (<= 1 (count text) max-digits) (digits? text))
    (parse-long text)))
