(ns fintrack.table.binary
  "Numbers inside a binary file, with the smallest byte first. After the end of
   the content they are zero: a broken file gives strange values, and never an
   exception."
  (:import
   (java.util Arrays)))

(set! *warn-on-reflection* true)

(defn byte-at
  "Returns one byte, never negative.
   - content: a byte array
   - offset: where it is"
  ^long [^bytes content ^long offset]
  (if (and (<= 0 offset) (< offset (alength content)))
    (bit-and 0xFF (aget content offset))
    0))

(defn word16-at
  "Returns a number of two bytes, never negative.
   - content: a byte array
   - offset: where it starts"
  ^long [^bytes content ^long offset]
  (if (> (+ offset 2) (alength content))
    0
    (bit-or (byte-at content offset)
            (bit-shift-left (byte-at content (+ offset 1)) 8))))

(defn word32-at
  "Returns a number of four bytes, never negative.
   - content: a byte array
   - offset: where it starts"
  ^long [^bytes content ^long offset]
  (if (> (+ offset 4) (alength content))
    0
    (bit-or (word16-at content offset)
            (bit-shift-left (word16-at content (+ offset 2)) 16))))

(defn signed32-at
  "Returns a number of four bytes with a sign.
   - content: a byte array
   - offset: where it starts"
  ^long [^bytes content ^long offset]
  (long (unchecked-int (word32-at content offset))))

(defn double-at
  "Returns a floating point number of eight bytes.
   - content: a byte array
   - offset: where it starts"
  ^double [^bytes content ^long offset]
  (Double/longBitsToDouble
   (bit-or (word32-at content offset)
           (bit-shift-left (word32-at content (+ offset 4)) 32))))

(defn slice
  "Returns a part of a content, shorter when the content ends before it.
   - content: a byte array
   - offset: where the part starts
   - size: how many bytes it has"
  ^bytes [^bytes content
          ^long offset
          ^long size]
  (let [length (alength content)
        start  (max 0 (min offset length))
        end    (max start (min length (+ start (max 0 size))))]
    (Arrays/copyOfRange content start end)))

(defn starts-with?
  "Tells whether a content starts with some bytes.
   - content: a byte array
   - mark: another one"
  [^bytes content ^bytes mark]
  (Arrays/equals ^bytes (slice content 0 (alength mark)) mark))

(defn bytes-of
  "Returns a byte array with some values.
   - values: the bytes, as numbers from 0 to 255"
  ^bytes [values]
  (byte-array (map unchecked-byte values)))
