(ns fintrack.table.archive
  "The zip files that hold the parts of a new spreadsheet. The list at the end
   of the file tells where each part is: only the parts that are asked for
   expand, and none of them beyond a limit, whatever size it claims."
  (:require
   [fintrack.table.binary :as binary]
   [fintrack.table.sheet :as sheet])
  (:import
   (java.io ByteArrayOutputStream)
   (java.nio.charset StandardCharsets)
   (java.util.zip DataFormatException Inflater)))

(set! *warn-on-reflection* true)

(def signature
  "How a zip file starts."
  (binary/bytes-of [0x50 0x4B 0x03 0x04]))

(def ^:private max-part-bytes (* 64 1024 1024))

(def ^:private end-mark 0x06054B50)
(def ^:private end-size 22)
(def ^:private max-comment-size 0xFFFF)
(def ^:private entry-mark 0x02014B50)
(def ^:private entry-size 46)
(def ^:private local-size 30)

(def ^:private encrypted-flag 0)
(def ^:private stored-method 0)
(def ^:private deflated-method 8)

(def ^:private buffer-size 65536)

(defn- end-offset
  "Returns where the end of the list of the parts is, or nil."
  [^bytes content]
  (let [last-offset  (- (alength content) end-size)
        first-offset (max 0 (- last-offset max-comment-size))]
    (loop [offset last-offset]
      (cond
        (< offset first-offset)                       nil
        (= end-mark (binary/word32-at content offset)) offset
        :else                                         (recur (dec offset))))))

(defn- part-at
  "Returns the part that an entry of the list describes."
  [^bytes content offset]
  (let [name-size (binary/word16-at content (+ offset 28))
        part-name (String. ^bytes (binary/slice content
                                                (+ offset entry-size)
                                                name-size)
                           StandardCharsets/UTF_8)]
    {:name       part-name
     :encrypted? (bit-test (binary/word16-at content (+ offset 8))
                           encrypted-flag)
     :method     (binary/word16-at content (+ offset 10))
     :size       (binary/word32-at content (+ offset 20))
     :start      (binary/word32-at content (+ offset 42))
     :next       (+ offset
                    entry-size
                    name-size
                    (binary/word16-at content (+ offset 30))
                    (binary/word16-at content (+ offset 32)))}))

(defn open-archive
  "Reads the list of the parts of a zip file, and returns what `part?` and
   `read-part` take, or a failure.
   - content: the whole file, a byte array"
  [^bytes content]
  (if-let [end (end-offset content)]
    (loop [remaining (binary/word16-at content (+ end 10))
           offset    (binary/word32-at content (+ end 16))
           parts     {}]
      (if (and (pos? remaining)
               (= entry-mark (binary/word32-at content offset)))
        (let [part (part-at content offset)]
          (recur (dec remaining)
                 (long (:next part))
                 (assoc parts (:name part) part)))
        {:content content :parts parts}))
    (sheet/unreadable "a zip file without its list")))

(defn part?
  "Tells whether a file has a part with a name.
   - archive: what `open-archive` returns
   - part-name: the name of the part"
  [archive part-name]
  (contains? (:parts archive) part-name))

(defn- inflate
  "Expands the bytes of a part, or returns a failure."
  [^bytes packed]
  (let [inflater (Inflater. true)
        buffer   (byte-array buffer-size)
        expanded (ByteArrayOutputStream. (* 4 (alength packed)))]
    (try
      (.setInput inflater packed)
      (loop []
        (let [size (.inflate inflater buffer)]
          (.write expanded buffer 0 size)
          (cond
            (> (.size expanded) max-part-bytes) sheet/too-long
            (.finished inflater)                (.toByteArray expanded)
            (zero? size)                        (sheet/unreadable
                                                 "a part that ends too soon")
            :else                               (recur))))
      (catch DataFormatException _
        (sheet/unreadable "a part that does not expand"))
      (finally
        (.end inflater)))))

(defn read-part
  "Returns the bytes of a part, or a failure.
   - archive: what `open-archive` returns
   - part-name: the name of the part"
  [archive part-name]
  (let [{:keys [^bytes content parts]} archive
        part (parts part-name)]
    (cond
      (nil? part)
      (sheet/unreadable (str "no part " part-name))

      (:encrypted? part)
      sheet/protected

      :else
      (let [start  (:start part)
            offset (+ start
                      local-size
                      (binary/word16-at content (+ start 26))
                      (binary/word16-at content (+ start 28)))
            packed (binary/slice content offset (:size part))]
        (condp = (:method part)
          stored-method   (if (> (alength ^bytes packed) max-part-bytes)
                            sheet/too-long
                            packed)
          deflated-method (inflate packed)
          (sheet/unreadable "a part packed in an unknown way"))))))
