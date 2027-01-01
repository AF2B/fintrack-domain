(ns fintrack.service.http
  "What a handler needs to read a request and to answer it.

   A handler of borba.handlers.registry is made with `owned`, for somebody, or
   with `open`, for anybody. What it returns is a response, or a failure with a
   problem of fintrack.service.problem:

     (defmethod registry/handler :order/create
       [_ {:keys [database]}]
       (http/owned
        (fn [{:keys [owner] :as request}]
          (result/attempt [draft (http/body request draft)
                           order (store/create! database owner draft)]
            (http/created order)))))"
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.identifier :as identifier]
   [fintrack.service.fields :as fields]
   [fintrack.service.file :as file]
   [fintrack.service.json :as json]
   [fintrack.service.log :as log]
   [fintrack.service.problem :as problem])
  (:import
   (java.util.concurrent Callable ExecutionException ExecutorService Executors
                         TimeUnit TimeoutException)))

(set! *warn-on-reflection* true)

(def owner-header
  "Who the request is for. Only the gateway writes it."
  "x-owner-id")

(def request-id-header
  "The identifier of the request, the same in every service."
  "x-request-id")

(def ^:private request-key-header "idempotency-key")

(def ^:private usual-time-limit-ms 30000)

(def ^:private status-ok 200)
(def ^:private status-created 201)
(def ^:private status-no-content 204)

;; Answering

(defn- data-response
  [status value]
  {:status  status
   :headers {"Content-Type" json/media-type}
   :body    (json/write value)})

(defn ok
  "Returns the answer that tells a value.
   - value: data, which is written as JSON"
  [value]
  (data-response status-ok value))

(defn created
  "Returns the answer that tells what was created.
   - value: data, which is written as JSON"
  [value]
  (data-response status-created value))

(def recorded
  "The answer of what was created and has nothing to tell."
  {:status status-created})

(def done
  "The answer of what was done and has nothing to tell."
  {:status status-no-content})

;; Running

(def ^:private ^ExecutorService actions
  "Each action has a thread of its own, which is cheap: it is a virtual one."
  (Executors/newVirtualThreadPerTaskExecutor))

(defn- within
  "Runs an action for a limited time. When it takes longer, it is interrupted,
   and the request does not wait for it."
  [time-limit-ms
   action
   too-slow]
  (let [running (.submit actions ^Callable action)]
    (try
      (.get running (long time-limit-ms) TimeUnit/MILLISECONDS)
      (catch TimeoutException _
        (.cancel running true)
        (too-slow))
      (catch ExecutionException failure
        (throw (ex-cause failure))))))

(defn- answered
  "Returns the response of a result: itself, or the one of its problem."
  [result
   request-id]
  (if (railway/left? result)
    (problem/response (railway/unwrap result) request-id)
    result))

(defn open
  "Returns a handler for anybody, with a time limit: the :time-limit-ms of the
   components of the service, or 30 seconds.
   - action: a function of the request that returns a response or a failure"
  [action]
  (fn [{:keys [components request-id] :as request}]
    (let [time-limit-ms (:time-limit-ms components usual-time-limit-ms)]
      (answered (within time-limit-ms
                        #(action request)
                        (fn []
                          (log/warning "request took too long"
                                       {:request-id request-id})
                          (problem/refuse problem/unavailable)))
                request-id))))

(defn- owner-of
  "Returns who the request is for, or nil."
  [{:keys [header-params]}]
  (let [owner (identifier/parse (get header-params owner-header))]
    (when (not= identifier/nobody owner)
      owner)))

(defn owned
  "Returns a handler for somebody, who is the :owner of the request. A request
   without one is refused. It has the time limit of `open`.
   - action: a function of the request that returns a response or a failure"
  [action]
  (open (fn [request]
          (if-let [owner (owner-of request)]
            (action (assoc request :owner owner))
            (problem/refuse problem/unauthenticated)))))

;; Reading

(defn- read-or
  [reader
   value
   reason]
  (let [result (reader value)]
    (if (fields/wrong? result)
      (problem/refuse reason)
      (railway/right result))))

(defn body
  "Returns what the JSON body means, or the failure of one that cannot be read.
   - request: the request
   - reader: a reader of fintrack.service.fields"
  [request
   reader]
  (read-or reader (:body-params request) problem/invalid-request))

(defn path
  "Returns what a part of the path means. One that cannot be read names nothing,
   so its failure is that the resource does not exist.
   - request: the request
   - part: the name of the part in the route, such as :id
   - reader: a reader of fintrack.service.fields"
  [request
   part
   reader]
  (read-or reader (get-in request [:path-params part]) problem/not-found))

(defn- present
  "Leaves out the parameters without a value: a form sends all of them."
  [parameters]
  (into {} (remove (comp #{""} val)) parameters))

(defn query
  "Returns the parameters of the address as a map, or the failure of ones that
   cannot be read. An empty one is absent, and an unknown one does not count.
   - request: the request
   - wanted: the fields, as `fields/object` takes them"
  [request
   wanted]
  (let [names (map (comp keyword json/field-name) (keys wanted))]
    (read-or (fields/object wanted)
             (present (select-keys (:query-params request) names))
             problem/invalid-request)))

(defn files
  "Returns the files of the form that a request has, or the failure of a body
   that is not one. The handler asks for the body as bytes.
   - request: the request"
  [request]
  (or (file/uploaded (get-in request [:header-params "content-type"])
                     (:body-bytes request))
      (problem/refuse problem/invalid-request)))

(defn request-key
  "Returns the identifier that the caller gave to the request, to send it again
   without doing it twice: nil when there is none, or the failure of one that
   cannot be read.
   - request: the request"
  [request]
  (let [written (get-in request [:header-params request-key-header])]
    (if (str/blank? written)
      (railway/right nil)
      (read-or fields/identifier written problem/invalid-request))))
