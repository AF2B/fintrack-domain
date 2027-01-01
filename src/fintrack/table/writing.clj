(ns fintrack.table.writing
  "Writes the files of Excel that a person takes from FinTrack."
  (:require
   [clojure.string :as str]
   [fintrack.calendar :as calendar]
   [fintrack.money :as money])
  (:import
   (java.io ByteArrayOutputStream)
   (java.nio.charset StandardCharsets)
   (java.time LocalDate LocalDateTime)
   (java.util.zip ZipEntry ZipOutputStream)))

(set! *warn-on-reflection* true)

(def ^:private declaration
  "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n")

(def ^:private main-names
  "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
(def ^:private document-names
  "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(def ^:private package-names
  "http://schemas.openxmlformats.org/package/2006/")
(def ^:private types-of-sheet
  "application/vnd.openxmlformats-officedocument.spreadsheetml.")

(def ^:private first-moment
  "The same content always gives the same file."
  (LocalDateTime/of 1980 1 1 0 0))

(def ^:private day-zero
  "How Excel counts the days: the first of March of 1900 is the day 61."
  (LocalDate/of 1899 12 30))

(def ^:private cents-per-real 100)

(def ^:private styles
  "The looks of the cells. A cell names one by its position in cellXfs: see
   `look`."
  (str "<styleSheet xmlns=\"" main-names "\">"
       "<numFmts count=\"1\">"
       "<numFmt numFmtId=\"164\" formatCode=\"yyyy\\-mm\\-dd\"/></numFmts>"
       "<fonts count=\"2\"><font><sz val=\"11\"/><name val=\"Calibri\"/></font>"
       "<font><b/><sz val=\"11\"/><name val=\"Calibri\"/></font></fonts>"
       "<fills count=\"2\"><fill><patternFill patternType=\"none\"/></fill>"
       "<fill><patternFill patternType=\"gray125\"/></fill></fills>"
       "<borders count=\"1\"><border><left/><right/><top/><bottom/><diagonal/>"
       "</border></borders>"
       "<cellStyleXfs count=\"1\">"
       "<xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/>"
       "</cellStyleXfs>"
       "<cellXfs count=\"4\">"
       "<xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\""
       " xfId=\"0\"/>"
       "<xf numFmtId=\"0\" fontId=\"1\" fillId=\"0\" borderId=\"0\""
       " xfId=\"0\""
       " applyFont=\"1\"/>"
       "<xf numFmtId=\"4\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\""
       " applyNumberFormat=\"1\"/>"
       "<xf numFmtId=\"164\" fontId=\"0\" fillId=\"0\" borderId=\"0\""
       " xfId=\"0\""
       " applyNumberFormat=\"1\"/>"
       "</cellXfs></styleSheet>"))

(defn- escaped
  "Writes a text inside the file. What XML cannot hold, such as a bell, is left
   out."
  [written]
  (-> written
      (str/replace #"[\x00-\x08\x0B\x0C\x0E-\x1F\uFFFE\uFFFF]" "")
      (str/escape {\&      "&amp;"
                   \<      "&lt;"
                   \>      "&gt;"
                   \"      "&quot;"
                   \return "&#13;"})))

(defn- sheet-file
  [index]
  (str "sheet" index ".xml"))

(defn- content-types
  [indexes]
  (letfn [(override [path kind]
            (str "<Override PartName=\"" path "\" ContentType=\""
                 types-of-sheet kind "+xml\"/>"))]
    (str "<Types xmlns=\"" package-names "content-types\">"
         "<Default Extension=\"rels\" ContentType=\"application/"
         "vnd.openxmlformats-package.relationships+xml\"/>"
         "<Default Extension=\"xml\" ContentType=\"application/xml\"/>"
         (override "/xl/workbook.xml" "sheet.main")
         (override "/xl/styles.xml" "styles")
         (str/join (map #(override (str "/xl/worksheets/" (sheet-file %))
                                   "worksheet")
                        indexes))
         "</Types>")))

(defn- relationships
  "Says which files a file uses, by number."
  [links]
  (str "<Relationships xmlns=\"" package-names "relationships\">"
       (str/join (map (fn [[index kind target]]
                        (str "<Relationship Id=\"rId" index "\" Type=\""
                             document-names "/" kind
                             "\" Target=\"" target "\"/>"))
                      links))
       "</Relationships>"))

(defn- sheet-list
  [sheets]
  (str "<workbook xmlns=\"" main-names "\" xmlns:r=\"" document-names
       "\"><sheets>"
       (str/join (map-indexed (fn [position sheet]
                                (let [index (inc position)]
                                  (str "<sheet name=\"" (escaped (:name sheet))
                                       "\" sheetId=\"" index
                                       "\" r:id=\"rId" index "\"/>")))
                              sheets))
       "</sheets></workbook>"))

(defn- reais
  "Writes an exact amount in the unit that the file shows."
  [amount]
  (let [size (money/magnitude amount)]
    (str (when (neg? amount) "-")
         (quot size cents-per-real)
         (format ".%02d" (rem size cents-per-real)))))

(defn- look
  "Writes the rest of a cell: the position of its style, and its value."
  [[kind value]]
  (letfn [(inline [written]
            (str " t=\"inlineStr\"><is><t xml:space=\"preserve\">"
                 (escaped written)
                 "</t></is>"))
          (numeric [written]
            (str "><v>" written "</v>"))]
    (case kind
      :heading (str " s=\"1\"" (inline value))
      :label   (inline value)
      :count   (numeric value)
      :amount  (str " s=\"2\"" (numeric (reais value)))
      :day     (str " s=\"3\""
                    (numeric (calendar/days-between day-zero value))))))

(defn- write-row
  [^StringBuilder written
   number
   cells]
  (.append written (str "<row r=\"" number "\">"))
  (doseq [[position cell] (map-indexed vector cells)]
    (.append written (str "<c r=\"" (char (+ (int \A) position)) number "\""
                          (look cell)
                          "</c>")))
  (.append written "</row>"))

(defn- columns
  [widths]
  (when (seq widths)
    (str "<cols>"
         (str/join (map-indexed (fn [position width]
                                  (let [index (inc position)]
                                    (str "<col min=\"" index "\" max=\"" index
                                         "\" width=\"" width
                                         "\" customWidth=\"1\"/>")))
                                widths))
         "</cols>")))

(defn- worksheet
  [{:keys [widths rows]}]
  (let [written (StringBuilder.)]
    (.append written (str "<worksheet xmlns=\"" main-names "\">"
                          (columns widths)
                          "<sheetData>"))
    (doseq [[position cells] (map-indexed vector rows)]
      (write-row written (inc position) cells))
    (.append written "</sheetData></worksheet>")
    (str written)))

(defn- parts-of
  [sheets]
  (let [indexes (range 1 (inc (count sheets)))]
    (into [["[Content_Types].xml" (content-types indexes)]
           ["_rels/.rels" (relationships [[1 "officeDocument"
                                           "xl/workbook.xml"]])]
           ["xl/workbook.xml" (sheet-list sheets)]
           ["xl/_rels/workbook.xml.rels"
            (relationships (into [[(inc (count sheets)) "styles" "styles.xml"]]
                                 (map (fn [index]
                                        [index
                                         "worksheet"
                                         (str "worksheets/"
                                              (sheet-file index))]))
                                 indexes))]
           ["xl/styles.xml" styles]]
          (map (fn [index sheet]
                 [(str "xl/worksheets/" (sheet-file index)) (worksheet sheet)])
               indexes
               sheets))))

(defn workbook
  "Returns the whole file, a byte array.
   - sheets: the sheets, each one a map of :name, :widths, how many letters fit
     in each column, and :rows, vectors of cells. A cell is a pair: [:heading
     text] for the name of a column, [:label text], [:count number], [:amount
     cents] for a number that Excel can sum, or [:day date]"
  ^bytes [sheets]
  (let [written (ByteArrayOutputStream.)]
    (with-open [zip (ZipOutputStream. written)]
      (doseq [[path content] (parts-of sheets)]
        (.putNextEntry zip (doto (ZipEntry. ^String path)
                             (.setTimeLocal first-moment)))
        (.write zip
                (.getBytes (str declaration content) StandardCharsets/UTF_8))
        (.closeEntry zip)))
    (.toByteArray written)))
