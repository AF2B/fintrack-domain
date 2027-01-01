(ns fintrack.service.json
  "The JSON that the services speak. Inside a program a key is a keyword in
   kebab-case, with a question mark when it tells something true or false; in
   the JSON it is in snake_case, without the mark:

     {:amount-cents 150 :archived? true}
     {\"amount_cents\": 150, \"archived\": true}

   A key that is a string, such as the code of a category, is data, and stays
   as it is."
  (:require
   [borba.handlers.json :as json]
   [clojure.string :as str]
   [jsonista.core :as jsonista])
  (:import
   (com.fasterxml.jackson.core JsonProcessingException)
   (com.fasterxml.jackson.databind ObjectMapper)))

(set! *warn-on-reflection* true)

(def media-type
  "The media type of what this namespace writes."
  "application/json")

(defn field-name
  "Returns the name that a key has in the JSON.
   - field: a keyword in kebab-case"
  [field]
  (-> (name field)
      (str/replace #"\?$" "")
      (str/replace "-" "_")))

(def ^:private ^ObjectMapper mapper
  (jsonista/object-mapper {:encode-key-fn field-name}))

(defn write
  "Returns the JSON of a value, as bytes.
   - value: data; a day, a month and an instant are written as ISO 8601"
  ^bytes [value]
  (jsonista/write-value-as-bytes value mapper))

(defn parse
  "Reads one JSON value, with its keys as keywords, or returns :invalid. It is
   strict: nothing may follow the value, and no object has a key twice.
   - source: a text or bytes"
  [source]
  (try
    (json/read-json source)
    (catch JsonProcessingException _
      :invalid)))
