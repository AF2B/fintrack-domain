(ns fintrack.table.xml
  "Walks an XML text from the start to the end, without keeping it in memory as
   a tree. Names come without the prefix of their namespace, and a text never
   brings in another file."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.table.sheet :as sheet])
  (:import
   (java.io ByteArrayInputStream)
   (javax.xml.stream XMLInputFactory XMLStreamConstants XMLStreamException
                     XMLStreamReader)))

(set! *warn-on-reflection* true)

(def ^:private ^XMLInputFactory factory
  (doto (XMLInputFactory/newDefaultFactory)
    (.setProperty XMLInputFactory/SUPPORT_DTD false)
    (.setProperty XMLInputFactory/IS_SUPPORTING_EXTERNAL_ENTITIES false)
    (.setProperty XMLInputFactory/IS_NAMESPACE_AWARE false)))

(defn- without-prefix
  [^String qualified]
  (let [colon (.indexOf qualified ":")]
    (if (neg? colon)
      qualified
      (.substring qualified (inc colon)))))

(defn attribute
  "Returns the value of an attribute of the element that has just started, or an
   empty text when it does not have it.
   - reader: the reader that a step receives
   - attribute-name: the name, without a prefix"
  ^String [^XMLStreamReader reader attribute-name]
  (let [size (.getAttributeCount reader)]
    (loop [position 0]
      (cond
        (= position size)
        ""

        (= attribute-name (without-prefix (.getAttributeLocalName reader
                                                                  position)))
        (.getAttributeValue reader position)

        :else
        (recur (inc position))))))

(defn walk-element!
  "Walks the content of the element that has just started, up to its end.
   - reader: the reader that a step receives
   - on-start: called with the name of each element that starts inside it; true
     means that the call read that element up to its end
   - on-text: called with each piece of text"
  [^XMLStreamReader reader
   on-start
   on-text]
  (loop [depth 1]
    (when (pos? depth)
      (let [event (.next reader)]
        (cond
          (= XMLStreamConstants/START_ELEMENT event)
          (recur (if (on-start (without-prefix (.getLocalName reader)))
                   depth
                   (inc depth)))

          (= XMLStreamConstants/END_ELEMENT event)
          (recur (dec depth))

          (or (= XMLStreamConstants/CHARACTERS event)
              (= XMLStreamConstants/CDATA event)
              (= XMLStreamConstants/SPACE event))
          (do (on-text (.getText reader))
              (recur depth))

          :else
          (recur depth))))))

(defn skip-element!
  "Walks to the end of the element that has just started. Returns true.
   - reader: the reader that a step receives"
  [reader]
  (walk-element! reader (constantly false) (constantly nil))
  true)

(defn append-text!
  "Appends the text of the element that has just started, and walks to its end.
   Returns true.
   - reader: the reader that a step receives
   - written: a StringBuilder"
  [reader ^StringBuilder written]
  (walk-element! reader
                 (constantly false)
                 (fn [^String piece] (.append written piece)))
  true)

(defn reduce-elements
  "Calls a step with each element that starts, in order, and returns what the
   last call returned, or a failure when the text is broken. A step that returns
   a failure ends the walk.
   - step: a function of the value so far, the name of the element and the
     reader, which the step may use to read the element up to its end
   - initial: the value before the first element
   - content: the text, a byte array"
  [step
   initial
   ^bytes content]
  (try
    (let [reader (.createXMLStreamReader factory
                                         (ByteArrayInputStream. content))]
      (loop [value initial]
        (cond
          (railway/left? value)
          value

          (not (.hasNext reader))
          value

          (= XMLStreamConstants/START_ELEMENT (.next reader))
          (recur (step value (without-prefix (.getLocalName reader)) reader))

          :else
          (recur value))))
    (catch XMLStreamException broken
      (sheet/unreadable (first (str/split-lines (str (ex-message broken))))))))
