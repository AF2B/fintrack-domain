(ns fintrack.table.workbook
  "Reads the .xlsx and .xlsm files of Excel since 2007."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.decimal :as decimal]
   [fintrack.result :as result]
   [fintrack.table.amount :as amount]
   [fintrack.table.archive :as archive]
   [fintrack.table.sheet :as sheet]
   [fintrack.table.xml :as xml]
   [fintrack.text :as text]))

(set! *warn-on-reflection* true)

(def ^:private workbook-part "xl/workbook.xml")
(def ^:private relations-part "xl/_rels/workbook.xml.rels")

(def ^:private visible-states #{"" "visible"})
(def ^:private true-values #{"1" "true"})

(def ^:private last-line
  "Of a sheet of Excel."
  1048576)

(def ^:private letters-in-alphabet 26)
(def ^:private max-index-digits 9)

(defn- step-workbook
  "Keeps the visible sheets, with the relation that names the part of each."
  [workbook
   element
   reader]
  (case element
    "workbookPr"
    (assoc workbook
           :from-1904? (contains? true-values
                                  (xml/attribute reader "date1904")))

    "sheet"
    (if (visible-states (xml/attribute reader "state"))
      (update workbook :sheets conj {:name     (xml/attribute reader "name")
                                     :relation (xml/attribute reader "id")})
      workbook)

    workbook))

(defn- part-name
  "Returns the name of a part: a target is absolute, or relative to the folder
   of the workbook."
  [target]
  (or (text/without-prefix target "/")
      (str "xl/" target)))

(defn- step-relations
  [relations
   element
   reader]
  (if (= "Relationship" element)
    (assoc relations
           (xml/attribute reader "Id")
           {:kind   (last (str/split (xml/attribute reader "Type") #"/"))
            :target (part-name (xml/attribute reader "Target"))})
    relations))

(defn- read-texts!
  "Reads the texts of the element that has just started, a cell or a shared
   text, up to its end: the value, and the pieces that each have a font of their
   own. The pronunciation that Asian languages write over a word is left out."
  [reader]
  (let [value  (StringBuilder.)
        pieces (StringBuilder.)]
    (xml/walk-element! reader
                       (fn [element]
                         (case element
                           "v"   (xml/append-text! reader value)
                           "t"   (xml/append-text! reader pieces)
                           "rPh" (xml/skip-element! reader)
                           false))
                       (constantly nil))
    {:value (str value) :pieces (str pieces)}))

(defn- read-strings
  "Returns the texts that the cells share; a file without any text does not have
   them."
  [relations container]
  (let [shared (some (fn [relation]
                       (when (= "sharedStrings" (:kind relation))
                         (:target relation)))
                     (vals relations))]
    (if (and shared (archive/part? container shared))
      (result/attempt [content (archive/read-part container shared)]
        (xml/reduce-elements (fn [strings element reader]
                               (if (= "si" element)
                                 (conj strings (:pieces (read-texts! reader)))
                                 strings))
                             []
                             content))
      [])))

(defn- typed
  "Returns the cell of a text. A number that somebody typed as a text is still a
   number. Only 1.234 changes its meaning: a thousand when it is a text, a
   little more than one when it is a number."
  [content]
  (let [cell    (sheet/text-cell content)
        written (:text cell)]
    (if (and (decimal/parse written) (not (amount/grouped? written)))
      (sheet/number-cell written)
      cell)))

(defn- plain
  "Returns the cell of a value without a type of its own, which is a number
   almost always."
  [value]
  (let [written (text/strip value)]
    (if (decimal/parse written)
      (sheet/number-cell written)
      (sheet/text-cell written))))

(defn- read-cell!
  [strings
   cell-type
   reader]
  (let [{:keys [value pieces]} (read-texts! reader)]
    (case cell-type
      "s"         (typed (nth strings
                              (or (text/whole-number (text/strip value)
                                                     max-index-digits)
                                  -1)
                              ""))
      "inlineStr" (typed pieces)
      "str"       (typed value)
      (plain value))))

(defn- column-of
  "Returns the column of a cell such as AB12, counted from 0, or the next one
   when the cell does not tell."
  [reference next-column]
  (if-let [[_ letters] (re-matches #"([A-Z]{1,3})[0-9]*" reference)]
    (dec (reduce (fn [total letter]
                   (+ (* total letters-in-alphabet)
                      (inc (- (int letter) (int \A)))))
                 0
                 letters))
    next-column))

(defn- with-gaps
  "Adds blank cells to a line up to a column."
  [cells column]
  (into cells (repeat (- column (count cells)) sheet/empty-cell)))

(defn- read-row!
  "Reads the cells of the line that has just started, up to its end."
  [strings reader]
  (let [cells (volatile! [])]
    (xml/walk-element!
     reader
     (fn [element]
       (when (= "c" element)
         (let [width     (count @cells)
               column    (column-of (xml/attribute reader "r") width)
               cell-type (xml/attribute reader "t")
               cell      (read-cell! strings cell-type reader)]
           (when (<= width column (dec sheet/max-columns))
             (vreset! cells (conj (with-gaps @cells column) cell)))
           true)))
     (constantly nil))
    @cells))

(defn- line-of
  "Returns the number of a line, or the next one when the line does not tell."
  [written next-line]
  (let [line (text/whole-number written max-index-digits)]
    (if (and line (<= next-line line last-line))
      line
      next-line)))

(defn- add-rows
  [builder
   strings
   content]
  (let [line (volatile! 0)]
    (xml/reduce-elements
     (fn [current element reader]
       (if (= "row" element)
         (let [number (line-of (xml/attribute reader "r") (inc @line))]
           (vreset! line number)
           (sheet/add-row current number (read-row! strings reader)))
         current))
     builder
     content)))

(defn- add-sheet
  "Adds the lines of a sheet. A chart and a sheet of macros have none."
  [builder
   listed
   {:keys [container relations strings from-1904?]}]
  (let [relation (relations (:relation listed))]
    (cond
      (nil? relation)
      (sheet/unreadable (str "no part for the sheet " (:name listed)))

      (not= "worksheet" (:kind relation))
      builder

      :else
      (result/attempt [content (archive/read-part container (:target relation))]
        (add-rows (sheet/open-sheet builder (:name listed) from-1904?)
                  strings
                  content)))))

(defn- add-sheets
  "Returns a builder with every sheet, or the first failure."
  [listed
   shared]
  (reduce (fn [builder one]
            (let [added (add-sheet builder one shared)]
              (if (railway/left? added)
                (reduced added)
                added)))
          sheet/no-sheets
          listed))

(defn read-sheets
  "Returns the visible sheets of a file, or a failure.
   - container: the file, as fintrack.table.archive opens it"
  [container]
  (result/attempt [workbook  (archive/read-part container workbook-part)
                   listed    (xml/reduce-elements step-workbook
                                                  {:sheets [] :from-1904? false}
                                                  workbook)
                   links     (archive/read-part container relations-part)
                   relations (xml/reduce-elements step-relations {} links)
                   strings   (read-strings relations container)]
    (let [shared {:container  container
                  :relations  relations
                  :strings    strings
                  :from-1904? (:from-1904? listed)}]
      (result/attempt [builder (add-sheets (:sheets listed) shared)]
        (:sheets builder)))))
