(ns fintrack.service.file
  "Files that go out as the body of an answer, and the ones that a browser sends
   in a form."
  (:require
   [clojure.string :as str])
  (:import
   (java.net URLEncoder)
   (java.nio.charset StandardCharsets)
   (java.util Arrays)))

(set! *warn-on-reflection* true)

(def excel
  "The media type of a file .xlsx."
  "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")

(def pdf
  "The media type of a PDF."
  "application/pdf")

(def ^:private status-ok 200)
(def ^:private last-ascii 126)

(defn- plain-name
  "Returns the name of a file without what its header cannot have."
  [file-name]
  (str/join (map (fn [letter]
                   (let [code (int letter)]
                     (if (and (<= (int \space) code last-ascii)
                              (not (#{\" \\} letter)))
                       letter
                       \_)))
                 file-name)))

(defn- disposition
  "Tells a browser whether to keep a file or to show it, and its name. An old
   one only understands the plain name."
  [purpose
   file-name]
  (let [plain (plain-name file-name)
        kind  (case purpose
                :download "attachment"
                :show     "inline")]
    (str kind "; filename=\"" plain "\""
         (when (not= plain file-name)
           (str "; filename*=UTF-8''"
                (-> (URLEncoder/encode ^String file-name StandardCharsets/UTF_8)
                    (str/replace "+" "%20")
                    (str/replace "*" "%2A")))))))

(defn response
  "Returns the answer that is a file. Nobody on the way may keep it, and the
   browser may not guess that it is something else.
   - file-name: the name to keep it with
   - media-type: what it is
   - purpose: :download, or :show to open it in the browser
   - content: its bytes"
  [{:keys [file-name media-type purpose content]}]
  {:status  status-ok
   :headers {"Content-Type"           media-type
             "Content-Disposition"    (disposition purpose file-name)
             "X-Content-Type-Options" "nosniff"
             "Cache-Control"          "private, no-store"}
   :body    content})

;; Forms

(def ^:private line-end "\r\n")
(def ^:private headers-end "\r\n\r\n")
(def ^:private field "files")

(defn- utf-8
  "Reads as UTF-8 a text that was cut from bytes, one letter for each."
  ^String [^String raw]
  (String. (.getBytes raw StandardCharsets/ISO_8859_1) StandardCharsets/UTF_8))

(defn- parameter
  "Returns a parameter of a header, such as filename=\"a.csv\", or nil."
  [header
   parameter-name]
  (let [[_ quoted bare] (re-find (re-pattern
                                  (str "(?i)[;\\s]" parameter-name
                                       "=(?:\"([^\"]*)\"|([^;\\s]+))"))
                                 header)]
    (or quoted bare)))

(defn- disposition-line
  [headers]
  (first (filter #(str/starts-with? (str/lower-case %) "content-disposition:")
                 (str/split headers #"\r\n"))))

(defn- parts
  "Returns the headers of each part of a form, with where its content starts and
   ends, or nil when the form is broken."
  [^String raw delimiter]
  (loop [from  (when (str/starts-with? raw (subs delimiter 2))
                 (- (count delimiter) 2))
         found []]
    (cond
      (nil? from)                      nil
      (.startsWith raw "--" (int from)) found

      :else
      (let [headers-stop (.indexOf raw ^String headers-end (int from))
            start        (+ headers-stop (count headers-end))
            stop         (.indexOf raw ^String delimiter (int (- start 2)))]
        (when-not (or (neg? headers-stop) (neg? stop))
          (recur (+ stop (count delimiter))
                 (conj found {:headers (utf-8 (subs raw from headers-stop))
                              :start   start
                              :stop    (max start stop)})))))))

(defn uploaded
  "Returns the files of a form, each one as a map of :file-name and :content, or
   nil when the body is not a form, or is a broken one. Only the field \"files\"
   counts.
   - content-type: the media type of the body, with the boundary of the form
   - body: the bytes of the body"
  [content-type ^bytes body]
  (when (and content-type
             (str/starts-with? (str/lower-case content-type)
                               "multipart/form-data"))
    (when-let [boundary (parameter content-type "boundary")]
      (some->> (parts (String. body StandardCharsets/ISO_8859_1)
                      (str line-end "--" boundary))
               (keep (fn [{:keys [headers start stop]}]
                       (let [line (or (disposition-line headers) "")]
                         (when (= field (parameter line "name"))
                           {:file-name (or (parameter line "filename") "")
                            :content   (Arrays/copyOfRange body
                                                           (int start)
                                                           (int stop))}))))
               vec))))
