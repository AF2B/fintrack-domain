(ns fintrack.service.client
  "Asks another service for something, in the name of an owner. It waits for a
   limited time, and whatever goes wrong is one problem: who called cannot do
   anything about the cause, which goes to the log."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]
   [fintrack.service.json :as json]
   [fintrack.service.log :as log]
   [fintrack.service.problem :as problem])
  (:import
   (java.io IOException)
   (java.net URI URLEncoder)
   (java.net.http HttpClient HttpClient$Version HttpRequest HttpRequest$Builder
                  HttpRequest$BodyPublishers HttpResponse
                  HttpResponse$BodyHandlers)
   (java.nio.charset StandardCharsets)
   (java.time Duration)
   (java.util.concurrent CompletionException ExecutionException TimeUnit
                         TimeoutException)))

(set! *warn-on-reflection* true)

(def ^:private max-answer-bytes
  "The largest answer that is read."
  (* 64 1024 1024))

(defn create
  "Returns the client of a service.
   - address: where it is, such as http://ledger:8081
   - time-limit-ms: the longest wait for an answer
   - on-failure: the problem of a service that does not help"
  [{:keys [address time-limit-ms on-failure]}]
  {:address       address
   :time-limit-ms time-limit-ms
   :on-failure    on-failure
   :http          (-> (HttpClient/newBuilder)
                      (.version HttpClient$Version/HTTP_1_1)
                      (.connectTimeout (Duration/ofMillis time-limit-ms))
                      (.build))})

(defn close!
  "Closes a client.
   - client: the client"
  [client]
  (.close ^HttpClient (:http client)))

(defn query-string
  "Returns the parameters of an address, with its question mark, or an empty
   text.
   - parameters: pairs of a name and a value; one that is nil is left out"
  [parameters]
  (let [written (for [[parameter value] parameters
                      :when (some? value)]
                  (str (name parameter)
                       "="
                       (URLEncoder/encode (str value)
                                          StandardCharsets/UTF_8)))]
    (if (seq written)
      (str "?" (str/join "&" written))
      "")))

(defn- http-request
  ^HttpRequest [client
                {:keys [owner request-id method path query headers body]
                 :or   {method "GET"}}]
  (let [builder (HttpRequest/newBuilder
                 (URI/create (str (:address client)
                                  path
                                  (query-string query))))]
    (doseq [[header value] (cond-> (or headers {})
                             owner      (assoc http/owner-header (str owner))
                             request-id (assoc http/request-id-header
                                               request-id))]
      (.header ^HttpRequest$Builder builder header value))
    (-> builder
        (.method method
                 (if body
                   (HttpRequest$BodyPublishers/ofByteArray ^bytes body)
                   (HttpRequest$BodyPublishers/noBody)))
        (.build))))

(defn- unusable
  "Records why another service did not help, and refuses the request."
  [client
   {:keys [path request-id]}
   cause]
  (log/warning "another service did not answer"
               (assoc cause :path path :request-id request-id))
  (problem/refuse (:on-failure client)))

(defn exchange
  "Sends a request and returns its :status, its :headers and its :body, as
   bytes, whatever they are, or the failure of a service that did not answer.
   - client: the client
   - request: a map of :owner, :request-id, :method (default GET), :path,
     :query, :headers and :body, as bytes"
  [client
   request]
  (let [sending (.sendAsync ^HttpClient (:http client)
                            (http-request client request)
                            (HttpResponse$BodyHandlers/limiting
                             (HttpResponse$BodyHandlers/ofByteArray)
                             max-answer-bytes))]
    (try
      (let [^HttpResponse response (.get sending
                                         (long (:time-limit-ms client))
                                         TimeUnit/MILLISECONDS)]
        (railway/right {:status  (.statusCode response)
                        :headers (into {}
                                       (map (fn [[header values]]
                                              [header (first values)]))
                                       (.map (.headers response)))
                        :body    (.body response)}))
      (catch TimeoutException _
        (.cancel sending true)
        (unusable client request {:error "no answer in time"}))
      (catch ExecutionException failure
        (let [cause (ex-cause failure)]
          (if (or (instance? IOException cause)
                  (instance? CompletionException cause))
            (unusable client request {:error (str (class cause) ": "
                                                  (ex-message cause))})
            (throw cause)))))))

(defn- good?
  [status]
  (<= 200 status 299))

(defn send-request
  "Sends a request and returns the body of a good answer, as bytes, or the
   failure of any other one.
   - client: the client
   - request: a request, as `exchange` takes it"
  [client
   request]
  (result/attempt [{:keys [status body]} (exchange client request)]
    (if (good? status)
      (railway/right body)
      (unusable client request {:status status}))))

(defn fetch
  "Reads something in JSON, or returns the failure of an answer that is not what
   was expected.
   - client: the client
   - request: a request, as `exchange` takes it
   - reader: a reader of fintrack.service.fields"
  [client
   request
   reader]
  (result/attempt [content (send-request client request)]
    (let [value  (json/parse content)
          result (if (= :invalid value) fields/wrong (reader value))]
      (if (fields/wrong? result)
        (unusable client request {:error "the answer is not what was expected"})
        (railway/right result)))))
