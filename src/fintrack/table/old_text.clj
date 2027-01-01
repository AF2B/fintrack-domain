(ns fintrack.table.old-text
  "The texts of an old Excel file. A long list of them goes on through many
   records, so a place in it is a cursor: the records, the index of one of them
   and an offset in it. After the last one, everything is zero."
  (:require
   [fintrack.table.binary :as binary])
  (:import
   (java.nio.charset Charset StandardCharsets)))

(set! *warn-on-reflection* true)

;; Flags of a text: two bytes for each letter, data of Asian languages after the
;; letters, and changes of font after them.
(def ^:private wide-flag 0)
(def ^:private extra-flag 2)
(def ^:private format-flag 3)

(def ^:private format-run-size 4)
(def ^:private header-size 3)

(defn- left-in
  "Returns how many bytes the record of a cursor still has."
  [{:keys [records index offset]}]
  (if (< index (count records))
    (- (alength ^bytes (nth records index)) offset)
    0))

(defn- done?
  "Tells whether nothing is left from a cursor on."
  [{:keys [records index] :as cursor}]
  (and (zero? (left-in cursor))
       (every? #(zero? (alength ^bytes %)) (drop (inc index) records))))

(defn- forward
  "Moves a cursor some bytes, even across records."
  [cursor size]
  (let [left (left-in cursor)]
    (cond
      (<= size left)
      (update cursor :offset + size)

      (<= (count (:records cursor)) (:index cursor))
      cursor

      :else
      (recur (assoc cursor :index (inc (:index cursor)) :offset 0)
             (- size left)))))

(defn- peek-bytes
  "Returns the next bytes of a cursor, even across records."
  ^bytes [cursor size]
  (let [taken (byte-array size)]
    (loop [current cursor
           filled  0]
      (if (or (= filled size) (<= (count (:records current)) (:index current)))
        (binary/slice taken 0 filled)
        (let [part  (min (- size filled) (left-in current))
              piece (nth (:records current) (:index current))]
          (System/arraycopy piece (:offset current) taken filled part)
          (recur (if (< (+ filled part) size)
                   (assoc current :index (inc (:index current)) :offset 0)
                   current)
                 (+ filled (long part))))))))

(defn- letters
  "Reads the letters of a text, and returns them with the cursor after them.
   When they go on in the next record, it starts by telling again how wide they
   are."
  [cursor
   size
   wide?]
  (let [written (StringBuilder. (int size))]
    (loop [current cursor
           left    size
           wide?   wide?]
      (if (or (zero? left) (<= (count (:records current)) (:index current)))
        [(str written) current]
        (let [width            (if wide? 2 1)
              taken            (min left (quot (left-in current) width))
              ^Charset charset (if wide?
                                 StandardCharsets/UTF_16LE
                                 StandardCharsets/ISO_8859_1)
              ^bytes record    (nth (:records current) (:index current))]
          (.append written (String. record
                                    (int (:offset current))
                                    (int (* width taken))
                                    charset))
          (if (= taken left)
            [(str written) (update current :offset + (* width taken))]
            (let [following (assoc current
                                   :index (inc (:index current))
                                   :offset 0)
                  flags     (binary/byte-at (peek-bytes following 1) 0)]
              (recur (forward following 1)
                     (- left taken)
                     (bit-test flags wide-flag)))))))))

(defn- text-at
  "Reads a whole text, and returns it with the cursor after it."
  [cursor]
  (let [header        (peek-bytes cursor header-size)
        flags         (binary/byte-at header 2)
        after-header  (forward cursor header-size)
        formatted?    (bit-test flags format-flag)
        runs          (if formatted?
                        (binary/word16-at (peek-bytes after-header 2) 0)
                        0)
        after-runs    (if formatted? (forward after-header 2) after-header)
        extra?        (bit-test flags extra-flag)
        extra         (if extra?
                        (binary/word32-at (peek-bytes after-runs 4) 0)
                        0)
        after-extra   (if extra? (forward after-runs 4) after-runs)
        [found after] (letters after-extra
                               (binary/word16-at header 0)
                               (bit-test flags wide-flag))]
    [found (forward after (+ (* runs format-run-size) extra))]))

(defn- cursor-at-start
  [records]
  {:records records :index 0 :offset 0})

(defn many
  "Returns every shared text of a workbook, as a vector: a cell only keeps the
   number of its text.
   - records: the body of the record and of the ones that continue it, as a
     vector of byte arrays"
  [records]
  (let [start  (cursor-at-start records)
        ;; How many cells have a text comes first, and says nothing useful.
        amount (binary/word32-at (peek-bytes start 8) 4)]
    (loop [cursor (forward start 8)
           found  (transient [])]
      (if (or (= amount (count found)) (done? cursor))
        (persistent! found)
        (let [[one after] (text-at cursor)]
          (recur after (conj! found one)))))))

(defn one
  "Returns the text of a record that has only one.
   - body: the body of the record, a byte array"
  [body]
  (first (text-at (cursor-at-start [body]))))

(defn short-text
  "Returns the name of a sheet, whose length takes one byte.
   - body: a byte array that starts with the length"
  [^bytes body]
  (first (letters (cursor-at-start [(binary/slice body 2 (alength body))])
                  (binary/byte-at body 0)
                  (bit-test (binary/byte-at body 1) wide-flag))))
