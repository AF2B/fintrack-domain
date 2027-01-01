(ns fintrack.decimal
  "Decimal numbers written as text, read exactly."
  (:import
   (java.math BigInteger)))

(set! *warn-on-reflection* true)

(def ^:private max-length
  "Longer than any number a person or a program writes for money."
  400)

(def ^:private max-exponent
  "The size of the exponents accepted: a float of 64 bits has none beyond it. A
   larger one would exhaust the memory when the number becomes digits."
  400)

(def ^:private max-exponent-digits 3)

(def ^:private number-form
  #"([+-]?)([0-9]*)(?:\.([0-9]*))?(?:[eE]([+-]?)0*([0-9]+))?")

(defn- exponent
  "Returns the exponent of a number, or nil when it is too large."
  [sign
   digits]
  (cond
    (nil? digits)
    0

    (<= (count digits) max-exponent-digits)
    (let [size (parse-long digits)]
      (when (<= size max-exponent)
        (if (= "-" sign) (- size) size)))

    :else
    nil))

(defn parse
  "Reads a number such as 33.335, -1.5e3 or .5, with a dot as the separator, and
   returns a BigDecimal. Returns nil for any other form, or for an exponent that
   no program writes.
   - text: the number, without spaces and without thousands"
  ^BigDecimal [text]
  (when (<= (count text) max-length)
    (when-let [[_ sign whole fraction exponent-sign exponent-digits]
               (re-matches number-form text)]
      (let [digits (str whole fraction)
            shift  (exponent exponent-sign exponent-digits)]
        (when (and (seq digits) shift)
          (let [magnitude (BigDecimal. (BigInteger. ^String digits)
                                       (int (- (count fraction) shift)))]
            (if (= "-" sign) (.negate magnitude) magnitude)))))))

(defn render
  "Writes a number without an exponent and without zeros that add nothing.
   - number: a BigDecimal"
  ^String [^BigDecimal number]
  (.toPlainString (.stripTrailingZeros number)))
