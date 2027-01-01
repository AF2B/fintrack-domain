(ns fintrack.table.compound
  "The container of an old file of Microsoft Office: a small file system with
   sectors and a directory. The names are the ones of [MS-CFB], the public
   specification."
  (:require
   [fintrack.table.binary :as binary])
  (:import
   (java.io ByteArrayOutputStream)
   (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def signature
  "How such a file starts."
  (binary/bytes-of [0xD0 0xCF 0x11 0xE0 0xA1 0xB1 0x1A 0xE1]))

(def ^:private usual-sector-size 512)
(def ^:private large-sector-size 4096)
(def ^:private large-sector-shift 12)
(def ^:private small-sector-size 64)

(def ^:private first-mark
  "The numbers from it are marks, such as the end of a chain, and not sectors."
  0xFFFFFFFA)

(def ^:private tables-in-header 109)
(def ^:private number-size 4)

(def ^:private entry-size 128)
(def ^:private entry-name-size 64)
(def ^:private stream-kind 2)
(def ^:private root-kind 5)

(defn- sector-at
  ^bytes [^bytes sectors
          size
          sector]
  (binary/slice sectors (* sector size) size))

(defn- numbers
  "Returns the numbers of four bytes of a content."
  [^bytes content]
  (let [found (long-array (quot (alength content) number-size))]
    (dotimes [index (alength found)]
      (aset found index (binary/word32-at content (* number-size index))))
    found))

(defn- chain
  "Returns the sectors from one, each found by a function of the one before. A
   chain that comes back to itself ends there."
  [sectors
   size
   first-sector
   next-sector]
  (loop [sector first-sector
         seen   #{}
         found  []]
    (let [content (if (and (< sector first-mark) (not (seen sector)))
                    (sector-at sectors size sector)
                    (byte-array 0))]
      (if (zero? (alength content))
        found
        (recur (next-sector sector content)
               (conj seen sector)
               (conj found content))))))

(defn- join
  ^bytes [contents]
  (let [written (ByteArrayOutputStream.)]
    (doseq [^bytes content contents]
      (.writeBytes written content))
    (.toByteArray written)))

(defn- follow
  "Joins the sectors of a chain that a table tells."
  ^bytes [{:keys [^longs table size sectors]} first-sector]
  (join (chain sectors
               size
               first-sector
               (fn [sector _]
                 (if (< sector (alength table))
                   (aget table sector)
                   first-mark)))))

(defn- read-table
  "Returns the sector that comes after each one. Its own sectors are listed in
   the header, and in others when they do not fit there."
  [^bytes file
   ^bytes sectors
   size]
  (let [in-header (map #(binary/word32-at file (+ 76 (* number-size %)))
                       (range tables-in-header))
        last-one  (- size number-size)
        in-others (mapcat (fn [content]
                            ;; The last number tells the next sector of the
                            ;; list.
                            (butlast (numbers content)))
                          (chain sectors
                                 size
                                 (binary/word32-at file 68)
                                 (fn [_ content]
                                   (binary/word32-at content last-one))))]
    (->> (concat in-header in-others)
         (take-while #(< % first-mark))
         (map #(sector-at sectors size %))
         join
         numbers)))

(defn- entry-at
  [^bytes directory index]
  (let [offset  (* index entry-size)
        letters (String. ^bytes (binary/slice directory offset entry-name-size)
                         StandardCharsets/UTF_16LE)]
    {:name  (re-find #"^[^\u0000]*" letters)
     :kind  (binary/byte-at directory (+ offset 66))
     :start (binary/word32-at directory (+ offset 116))
     :size  (binary/word32-at directory (+ offset 120))}))

(defn streams
  "Returns the streams of a container, each one a map of :name and :content, a
   byte array. A broken file gives fewer streams, or shorter ones.
   - file: the whole file, a byte array"
  [^bytes file]
  (let [size       (if (= large-sector-shift (binary/word16-at file 30))
                     large-sector-size
                     usual-sector-size)
        sectors    (binary/slice file size (alength file))
        usual      {:sectors sectors
                    :size    size
                    :table   (read-table file sectors size)}
        directory  (follow usual (binary/word32-at file 48))
        entries    (mapv #(entry-at directory %)
                         (range (quot (alength directory) entry-size)))
        content-in (fn [place entry]
                     (binary/slice (follow place (:start entry))
                                   0
                                   (:size entry)))
        root       (first (filter #(= root-kind (:kind %)) entries))
        small      {:sectors (if root (content-in usual root) (byte-array 0))
                    :size    small-sector-size
                    :table   (numbers
                              (follow usual (binary/word32-at file 60)))}
        least      (binary/word32-at file 56)]
    (into []
          (comp (filter #(= stream-kind (:kind %)))
                (map (fn [entry]
                       {:name    (:name entry)
                        :content (content-in (if (<= least (:size entry))
                                               usual
                                               small)
                                             entry)})))
          entries)))
