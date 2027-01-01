(ns fintrack.service.problem
  "What a service answers when it does not do what was asked, as RFC 9457 tells
   it. A problem is a map of :status, :code, which a program can compare, and
   :title, which a person can read. It may name the :fields that were not
   accepted, or the :lines of the files."
  (:require
   [borba.railway :as railway]
   [fintrack.service.json :as json]))

(def media-type
  "The media type of a problem."
  "application/problem+json")

(def ^:private max-lines
  "The most lines that an answer tells. A person fixes a file from the start."
  100)

(defn problem
  "Returns a problem.
   - status: the HTTP status
   - code: what a program compares
   - title: what a person reads"
  [status
   code
   title]
  {:status status :code code :title title})

(def invalid-request
  "The body, a parameter or a header cannot be read."
  (problem 400 "invalid_request" "The request cannot be read"))

(def unauthenticated
  "Nobody is behind the request."
  (problem 401 "unauthenticated" "The request has no owner"))

(def not-found
  "Nothing has the address, or it belongs to someone else."
  (problem 404 "not_found" "The resource does not exist"))

(def too-large
  "The body is above the limit of its route."
  (problem 413 "too_large" "The request is too large"))

(def invalid-value
  "The request is readable, and a rule refuses it."
  (problem 422 "invalid_value" "Some values are not valid"))

(def internal-error
  "The service broke. The log has the cause."
  (problem 500 "internal_error" "Something went wrong"))

(def unavailable
  "The service cannot answer now."
  (problem 503 "unavailable" "The service is not ready"))

(defn refuse
  "Returns the failure that answers with a problem.
   - reason: the problem"
  [reason]
  (railway/left reason))

(defn invalid-fields
  "Returns the failure that names the fields that a rule refused.
   - fields: their names in the JSON"
  [fields]
  (refuse (assoc invalid-value :fields (vec fields))))

(defn invalid-lines
  "Returns the failure that names the lines of the files that a rule refused.
   - lines: maps of :file or :sheet, :line and :column"
  [lines]
  (refuse (assoc invalid-value :lines (into [] (take max-lines) lines))))

(defn response
  "Returns the HTTP response that tells a problem.
   - reason: the problem
   - request-id: the identifier of the request"
  [reason
   request-id]
  {:status  (:status reason)
   :headers {"Content-Type" media-type}
   :body    (json/write (-> (select-keys reason
                                         [:status :code :title :fields :lines])
                            (assoc :request-id request-id)))})
