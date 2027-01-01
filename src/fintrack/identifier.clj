(ns fintrack.identifier
  "Identifiers that sort by the moment when they were made, as RFC 9562 defines
   in version 7: an index of a database grows at its end."
  (:import
   (java.nio ByteBuffer)
   (java.security MessageDigest SecureRandom)
   (java.util UUID)))

(set! *warn-on-reflection* true)

(def ^:private random-length 10)
(def ^:private timestamp-shift 16)
(def ^:private version-bits (bit-shift-left 7 12))
(def ^:private random-high-mask 0x0FFF)
(def ^:private variant-bits Long/MIN_VALUE)
(def ^:private random-low-mask 0x3FFFFFFFFFFFFFFF)

(def ^:private uuid-length 16)
(def ^:private named-version-bits (bit-shift-left 5 12))
(def ^:private outside-the-version (bit-not 0xF000))

(def ^:private ^SecureRandom random (SecureRandom.))

(def ^:private written
  #"[0-9a-fA-F]{8}(?:-[0-9a-fA-F]{4}){3}-[0-9a-fA-F]{12}")

(def nobody
  "The identifier that names nobody."
  (UUID. 0 0))

(defn at
  "Returns the identifier of a moment.
   - milliseconds: the milliseconds since 1970
   - random-bytes: ten random bytes"
  ^UUID [milliseconds ^bytes random-bytes]
  (let [buffer (ByteBuffer/wrap random-bytes)
        high   (bit-and (long (.getShort buffer)) random-high-mask)
        low    (bit-and (.getLong buffer) random-low-mask)]
    (UUID. (bit-or (bit-shift-left (long milliseconds) timestamp-shift)
                   version-bits
                   high)
           (bit-or variant-bits low))))

(defn create
  "Makes an identifier."
  ^UUID []
  (let [random-bytes (byte-array random-length)]
    (.nextBytes random random-bytes)
    (at (System/currentTimeMillis) random-bytes)))

(defn named
  "Returns the identifier of a place inside another one, as RFC 9562 defines in
   version 5: the same place always gives the same one.
   - space: the identifier that the place belongs to
   - place: a number"
  ^UUID [^UUID space place]
  (let [source (-> (ByteBuffer/allocate (+ uuid-length Long/BYTES))
                   (.putLong (.getMostSignificantBits space))
                   (.putLong (.getLeastSignificantBits space))
                   (.putLong (long place))
                   (.array))
        digest (ByteBuffer/wrap (.digest (MessageDigest/getInstance "SHA-1")
                                         source))
        high   (.getLong digest)
        low    (.getLong digest)]
    (UUID. (bit-or (bit-and high outside-the-version) named-version-bits)
           (bit-or (bit-and low random-low-mask) variant-bits))))

(defn parse
  "Reads an identifier in its usual form, or returns nil. The platform also
   accepts forms with missing digits, which nobody writes.
   - text: what may be an identifier"
  [text]
  (when (and (string? text) (re-matches written text))
    (parse-uuid text)))
