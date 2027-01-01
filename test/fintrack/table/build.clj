(ns fintrack.table.build
  "Builds cells, sheets and files for the tests."
  (:require
   [borba.railway :as railway]
   [clojure.java.io :as io]
   [fintrack.table :as table]
   [fintrack.table.sheet :as sheet])
  (:import
   (java.io ByteArrayOutputStream InputStream)
   (java.nio.charset StandardCharsets)
   (java.util.zip ZipEntry ZipOutputStream)))

(set! *warn-on-reflection* true)

(defn utf-8
  "Returns the bytes of a text.
   - written: the text"
  ^bytes [^String written]
  (.getBytes written StandardCharsets/UTF_8))

(defn file-bytes
  "Returns the content of a file of the tests.
   - file-name: its name in test/data"
  ^bytes [file-name]
  (with-open [^InputStream stream (io/input-stream
                                   (str "test/data/" file-name))]
    (.readAllBytes stream)))

(defn written
  "Returns a cell with a text that a person typed.
   - content: the text"
  [content]
  (sheet/->Cell content false))

(defn numeric
  "Returns a cell with a number.
   - content: the number"
  [content]
  (sheet/->Cell content true))

(defn column
  "Returns a sheet with only one column.
   - contents: the texts of the column"
  [contents]
  {:name       ""
   :from-1904? false
   :rows       (mapv (fn [number content]
                       {:number number :cells [(written content)]})
                     (iterate inc 1)
                     contents)})

(defn sheets-in
  "Reads a file that must be good.
   - content: a text or a byte array"
  [content]
  (let [sheets (table/read-sheets (if (string? content)
                                    (utf-8 content)
                                    content))]
    (if (railway/left? sheets)
      (throw (ex-info "the file cannot be read" (railway/unwrap sheets)))
      sheets)))

(defn failure-of
  "Returns the failure of a file that must be wrong, or nil when it is good.
   - content: a text or a byte array"
  [content]
  (let [sheets (table/read-sheets (if (string? content)
                                    (utf-8 content)
                                    content))]
    (when (railway/left? sheets)
      (railway/unwrap sheets))))

(defn texts-of
  "Returns the texts of a sheet, line by line.
   - one: a sheet"
  [one]
  (mapv #(mapv :text (:cells %)) (:rows one)))

(defn zipped
  "Returns a zip file.
   - parts: pairs of a name and a text"
  ^bytes [parts]
  (let [content (ByteArrayOutputStream.)]
    (with-open [zip (ZipOutputStream. content)]
      (doseq [[part-name part] parts]
        (.putNextEntry zip (ZipEntry. ^String part-name))
        (.write zip (utf-8 part))
        (.closeEntry zip)))
    (.toByteArray content)))
