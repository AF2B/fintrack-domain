(ns fintrack.table.entity
  "Characters written as entities in a page, such as &amp; and &#231;."
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def ^:private names
  "Every name that HTML defines and that ends with a semicolon."
  (delay (edn/read-string (slurp (io/resource "fintrack/table/entities.edn")))))

(def ^:private form
  "No character needs more than seven digits."
  #"&(?:#([0-9]{1,7})|#[xX]([0-9a-fA-F]{1,7})|([0-9a-zA-Z]+));")

(def ^:private hexadecimal 16)
(def ^:private decimal 10)

(defn- character
  "Returns the character with a number, or nil."
  [^String digits radix]
  (let [code (Integer/parseInt digits (int radix))]
    (when (and (pos? code) (<= code Character/MAX_CODE_POINT))
      (Character/toString code))))

(defn decode
  "Writes the characters of the entities of a text. HTML also accepts some
   without the semicolon, but there the text is of who did not escape it:
   B&REG LTDA.
   - text: a text of a page"
  ^String [text]
  (if (str/includes? text "&")
    (str/replace text
                 form
                 (fn [[written in-decimal in-hexadecimal entity-name]]
                   (or (cond
                         in-decimal     (character in-decimal decimal)
                         in-hexadecimal (character in-hexadecimal hexadecimal)
                         :else          (@names entity-name))
                       written)))
    text))
