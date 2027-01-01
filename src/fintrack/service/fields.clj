(ns fintrack.service.fields
  "Reads what comes from outside into the values of the domain.

   A reader is a function that takes a value, as JSON or an address has it, and
   returns what it means, or `wrong`. Readers make larger ones:

     (def entry
       (object {:description  (required text)
                :amount-cents (required integer)
                :account      (optional identifier)
                :note         (default text \"\")}))

   An object refuses the names that it does not know: a wrong name is a mistake
   of who sends it, which silence would hide."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.category :as category]
   [fintrack.direction :as direction]
   [fintrack.identifier :as identifier]
   [fintrack.service.json :as json]))

(def wrong
  "What a reader returns for a value that it cannot read."
  ::wrong)

(defn wrong?
  "Tells whether a reader could not read a value.
   - result: what the reader returned"
  [result]
  (identical? wrong result))

(defn reading
  "Returns a reader from a function that returns nil for what is not valid.
   - parse: the function"
  [parse]
  (fn [value]
    (let [result (parse value)]
      (if (nil? result) wrong result))))

(defn- of-text
  [parse]
  (reading #(when (string? %) (parse %))))

(def text
  "Reads a text."
  (of-text identity))

(def integer
  "Reads a whole number that fits in 64 bits."
  (reading #(when (int? %) (long %))))

(def decimal
  "Reads a number, with or without a part after the dot."
  (reading #(when (number? %) (bigdec %))))

(def truth
  "Reads true or false."
  (reading #(when (boolean? %) %)))

(def identifier
  "Reads the identifier of something."
  (of-text identifier/parse))

(def date
  "Reads a day, such as 2026-04-15."
  (of-text calendar/parse-date))

(def month
  "Reads a month, such as 2026-04."
  (of-text calendar/parse-month))

(def direction
  "Reads whether money comes in or goes out."
  (of-text direction/parse))

(def category
  "Reads the code of a category."
  (of-text category/parse))

(def whole-text
  "Reads a whole number that an address writes, such as 20."
  (of-text parse-long))

(defn many
  "Returns a reader of a list.
   - reader: the reader of each value"
  [reader]
  (fn [values]
    (if (sequential? values)
      (reduce (fn [found value]
                (let [result (reader value)]
                  (if (wrong? result)
                    (reduced wrong)
                    (conj found result))))
              []
              values)
      wrong)))

(defn nullable
  "Returns a reader that also takes the absence of a value.
   - reader: the reader of the value"
  [reader]
  (fn [value]
    (when (some? value)
      (reader value))))

(defn required
  "Returns a field that must be there.
   - reader: the reader of its value"
  [reader]
  {:reader reader :required? true})

(defn optional
  "Returns a field that is nil when it is not there.
   - reader: the reader of its value"
  [reader]
  {:reader reader :required? false :absent nil})

(defn default
  "Returns a field that has a usual value when it is not there.
   - reader: the reader of its value
   - usual: the value when there is none"
  [reader
   usual]
  {:reader reader :required? false :absent usual})

(defn- field-value
  "Returns what a field of an object means."
  [{:keys [reader required? absent]}
   value]
  (cond
    (some? value) (reader value)
    required?     wrong
    :else         absent))

(defn object
  "Returns a reader of an object, which gives a map with the keys of the
   fields.
   - fields: a map from each key, in kebab-case, to a `required`, an `optional`
     or a `default` field"
  [fields]
  (let [named (mapv (fn [[field description]]
                      [field (keyword (json/field-name field)) description])
                    fields)
        known (into #{} (map second) named)]
    (fn [value]
      (if (and (map? value) (every? known (keys value)))
        (reduce (fn [result [field outside description]]
                  (let [found (field-value description (get value outside))]
                    (if (wrong? found)
                      (reduced wrong)
                      (assoc result field found))))
                {}
                named)
        wrong))))

(defn part
  "Returns a reader of the part of an object that matters, as `object` does, but
   which ignores the names that it does not know. It is for the answer of
   another service, which may start to tell more at any time.
   - fields: the fields, as `object` takes them"
  [fields]
  (let [read-part (object fields)
        names     (mapv (comp keyword json/field-name) (keys fields))]
    (fn [value]
      (read-part (if (map? value)
                   (select-keys value names)
                   value)))))
