(ns fintrack.table.document
  "Reads the .ods files of LibreOffice."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.decimal :as decimal]
   [fintrack.result :as result]
   [fintrack.table.archive :as archive]
   [fintrack.table.sheet :as sheet]
   [fintrack.table.xml :as xml]
   [fintrack.text :as text])
  (:import
   (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def ^:private document-part "content.xml")
(def ^:private manifest-part "META-INF/manifest.xml")
(def ^:private encryption-mark "encryption-data")

(def ^:private number-types #{"float" "currency" "percentage"})
(def ^:private date-type "date")
(def ^:private date-length (count "2026-04-10"))

(def ^:private max-repetition-digits 9)

(def ^:private same-word
  "The elements that go on with the same word: a change of style, and a link.
   Any other one is a new paragraph, a tab or a space."
  #{"span" "a"})

(defn document?
  "Tells an .ods file from the other zip files, such as an .xlsx.
   - container: the file, as fintrack.table.archive opens it"
  [container]
  (archive/part? container document-part))

(defn- encrypted?
  [container]
  (let [manifest (archive/read-part container manifest-part)]
    (and (bytes? manifest)
         (str/includes? (String. ^bytes manifest StandardCharsets/ISO_8859_1)
                        encryption-mark))))

(defn- repetitions
  "Returns how many times a line or a cell repeats: once, unless the file says
   otherwise."
  [reader attribute-name]
  (max 1 (or (text/whole-number (xml/attribute reader attribute-name)
                                max-repetition-digits)
             1)))

(defn- read-text!
  "Reads the text of the cell that has just started. The comments that a person
   leaves on a cell are not its content."
  [reader]
  (let [written (StringBuilder.)]
    (xml/walk-element! reader
                       (fn [element]
                         (if (= "annotation" element)
                           (xml/skip-element! reader)
                           (do (when-not (same-word element)
                                 (.append written " "))
                               false)))
                       (fn [^String piece] (.append written piece)))
    (text/squeeze (str written))))

(defn- read-cell!
  "Reads the cell that has just started. The value is preferred to the text,
   which is how the person sees it."
  [reader]
  (let [value-type (xml/attribute reader "value-type")
        value      (xml/attribute reader "value")
        day        (xml/attribute reader "date-value")
        content    (read-text! reader)]
    (cond
      (and (number-types value-type) (decimal/parse value))
      (sheet/number-cell value)

      (and (= date-type value-type) (seq day))
      (sheet/text-cell (text/at-most day date-length))

      :else
      (sheet/text-cell content))))

(defn- read-row!
  [reader]
  (let [cells (volatile! [])]
    (xml/walk-element!
     reader
     (fn [_element]
       (let [times (repetitions reader "number-columns-repeated")
             cell  (read-cell! reader)
             room  (- sheet/max-columns (count @cells))]
         (vswap! cells into (repeat (min times room) cell))
         true))
     (constantly nil))
    @cells))

(defn- add-repeated
  "Adds a line as many times as the file repeats it. The blank lines up to the
   end of the sheet come as one that repeats a million times."
  [progress
   times
   cells]
  (let [{:keys [builder line]} progress
        after (+ line times)]
    (if (every? #(= "" (:text %)) cells)
      (assoc progress :line after)
      (let [added (reduce (fn [current number]
                            (let [added (sheet/add-row current number cells)]
                              (if (railway/left? added)
                                (reduced added)
                                added)))
                          builder
                          (range (inc line) (inc after)))]
        (if (railway/left? added)
          added
          (assoc progress :builder added :line after))))))

(defn- step
  [progress
   element
   reader]
  (case element
    "style"
    (assoc progress :style (xml/attribute reader "name"))

    "table-properties"
    (if (= "false" (xml/attribute reader "display"))
      (update progress :hidden conj (:style progress))
      progress)

    "table"
    (if ((:hidden progress) (xml/attribute reader "style-name"))
      (do (xml/skip-element! reader)
          progress)
      (-> progress
          (assoc :line 0)
          (update :builder
                  sheet/open-sheet
                  (xml/attribute reader "name")
                  false)))

    "table-row"
    (let [times (repetitions reader "number-rows-repeated")
          cells (read-row! reader)]
      (add-repeated progress times cells))

    progress))

(defn read-sheets
  "Returns the visible sheets of a file, or a failure.
   - container: the file, as fintrack.table.archive opens it"
  [container]
  (if (encrypted? container)
    sheet/protected
    (result/attempt [content  (archive/read-part container document-part)
                     progress (xml/reduce-elements step
                                                   {:builder sheet/no-sheets
                                                    :style   ""
                                                    :hidden  #{}
                                                    :line    0}
                                                   content)]
      (get-in progress [:builder :sheets]))))
