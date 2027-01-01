(ns fintrack.table.plain
  "Reads the files that are a text: lines with separators, pages and
   statements."
  (:require
   [clojure.string :as str]
   [fintrack.table.binary :as binary]
   [fintrack.table.page :as page]
   [fintrack.table.separated :as separated]
   [fintrack.table.sheet :as sheet]
   [fintrack.table.statement :as statement])
  (:import
   (java.nio ByteBuffer)
   (java.nio.charset CharacterCodingException Charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def ^:private ^Charset windows (Charset/forName "windows-1252"))

(def ^:private little-endian-mark (binary/bytes-of [0xFF 0xFE]))
(def ^:private big-endian-mark (binary/bytes-of [0xFE 0xFF]))
(def ^:private utf-8-mark (binary/bytes-of [0xEF 0xBB 0xBF]))

(defn- after-mark
  ^bytes [^bytes content ^bytes mark]
  (binary/slice content (alength mark) (alength content)))

(defn- whole-letters
  "Leaves out a last byte without its pair."
  ^bytes [^bytes content]
  (binary/slice content 0 (* 2 (quot (alength content) 2))))

(defn- decode-unmarked
  "Returns the text of a file that does not tell its encoding. One that is not
   UTF-8 comes from Windows."
  [^bytes content]
  (try
    ;; A decoder made here fails on a wrong byte, and String does not.
    (str (.decode (.newDecoder StandardCharsets/UTF_8)
                  (ByteBuffer/wrap content)))
    (catch CharacterCodingException _
      (String. content windows))))

(defn- decode
  ^String [content]
  (cond
    (binary/starts-with? content little-endian-mark)
    (String. (whole-letters (after-mark content little-endian-mark))
             StandardCharsets/UTF_16LE)

    (binary/starts-with? content big-endian-mark)
    (String. (whole-letters (after-mark content big-endian-mark))
             StandardCharsets/UTF_16BE)

    (binary/starts-with? content utf-8-mark)
    (decode-unmarked (after-mark content utf-8-mark))

    :else
    (decode-unmarked content)))

(defn read-sheets
  "Returns the only sheet of a text, in a vector, after finding out what it is,
   or a failure.
   - content: the whole file, a byte array"
  [content]
  (let [written (decode content)]
    (cond
      (str/includes? written "\u0000") (sheet/unreadable "binary content")
      (statement/statement? written)   (statement/read-sheets written)
      (page/page? written)             (page/read-sheets written)
      :else                            (separated/read-sheets written))))
