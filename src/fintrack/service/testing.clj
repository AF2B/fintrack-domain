(ns fintrack.service.testing
  "Asks a whole service for something in a test, over HTTP, as the gateway does.
   It is in the library so that the tests of each service use the same."
  (:require
   [borba.core.system :as system]
   [borba.railway :as railway]
   [fintrack.identifier :as identifier]
   [fintrack.service.database :as database]
   [fintrack.service.http :as http]
   [fintrack.service.json :as json]
   [fintrack.service.log :as log]
   [fintrack.service.migration :as migration]
   [fintrack.service.settings :as settings])
  (:import
   (java.io ByteArrayOutputStream)
   (java.net URI)
   (java.net.http HttpClient HttpClient$Version HttpRequest
                  HttpRequest$Builder HttpRequest$BodyPublishers HttpResponse
                  HttpResponse$BodyHandlers)))

(set! *warn-on-reflection* true)

(def ^:private any-port "127.0.0.1:0")
(def ^:private boundary "limit")

(def ^:private ^HttpClient http-client
  (-> (HttpClient/newBuilder)
      (.version HttpClient$Version/HTTP_1_1)
      (.build)))

(def ^:private response-body (HttpResponse$BodyHandlers/ofByteArray))

(defn- good
  "Returns what is inside a success, or ends the test."
  [result]
  (if (railway/left? result)
    (throw (ex-info "the service cannot be tested" (railway/unwrap result)))
    (railway/unwrap result)))

(defn- prepare-tables!
  [config]
  (let [{:keys [directory steps]} (:fintrack/migrations config)
        address                   (get-in config
                                          [:ig/system :fintrack/database])]
    (when address
      (let [opened (database/open address)]
        (try
          (good (migration/migrate! opened directory steps))
          (finally
            (database/close! opened)))))))

(defn serving
  "Runs a scenario with a service that is answering, and stops it after that.
   Its tables are made first, and its log only tells what broke.
   - source: the resource of its configuration
   - environment: a map from the names of the variables to their values; the
     ports are any free ones
   - change: a function of its configuration, for what a test replaces
     (default: nothing)
   - scenario: a function of the running system, with the :address of the
     service in it"
  [{:keys [source environment change]
    :or   {change identity}}
   scenario]
  (log/configure! {:level "error" :stream System/err})
  (let [config  (-> (merge {"LISTEN_ADDRESS" any-port
                            "ADMIN_ADDRESS"  any-port}
                           environment)
                    (settings/read-config source)
                    settings/check
                    good
                    change)
        _       (prepare-tables! config)
        running (system/init config)
        port    (:port (running [:fintrack/public :server/http]))]
    (try
      (scenario (assoc running :address (str "http://127.0.0.1:" port)))
      (finally
        (system/halt running)))))

(defn new-person
  "Returns somebody new, who has nothing yet.
   - address: where the service answers"
  [address]
  {:address address :owner (identifier/create)})

(defn- content-of
  ^bytes [body]
  (cond
    (nil? body)    nil
    (bytes? body)  body
    (string? body) (.getBytes ^String body "UTF-8")
    :else          (json/write body)))

(defn ask
  "Sends a request and returns its answer: the :status, the :headers, with
   lower-case names, and the :body, as bytes.
   - person: who asks: the :address of the service and the :owner, when there
     is somebody
   - method: :get, :post, :put or :delete
   - path: the path, with its query
   - body: data, which goes as JSON, or a text or bytes, which go as they are
     (optional)
   - headers: more headers (optional)"
  ([person
    method
    path]
   (ask person method path nil {}))
  ([person
    method
    path
    body]
   (ask person method path body {}))
  ([person
    method
    path
    body
    headers]
   (let [{:keys [address owner]} person

         content (content-of body)
         builder (HttpRequest/newBuilder (URI/create (str address path)))
         headers (merge {"Content-Type" json/media-type}
                        (when owner {http/owner-header (str owner)})
                        headers)]
     (doseq [[header value] headers]
       (.header ^HttpRequest$Builder builder header value))
     (.method builder
              (.toUpperCase (name method))
              (if content
                (HttpRequest$BodyPublishers/ofByteArray content)
                (HttpRequest$BodyPublishers/noBody)))
     (let [^HttpResponse response (.send http-client
                                         (.build builder)
                                         response-body)]
       {:status  (.statusCode response)
        :headers (into {}
                       (map (fn [[header values]] [header (first values)]))
                       (.map (.headers response)))
        :body    (.body response)}))))

(defn form
  "Returns the body of a form with files, and its media type, as a browser would
   send them.
   - files: pairs of a name and a content, which is a text or bytes"
  [files]
  (let [content (ByteArrayOutputStream.)
        add     #(.writeBytes content (content-of %))]
    (doseq [[file-name file] files]
      (add (str "--" boundary "\r\n"
                "Content-Disposition: form-data; name=\"files\"; filename=\""
                file-name "\"\r\n\r\n"))
      (add file)
      (add "\r\n"))
    (add (str "--" boundary "--\r\n"))
    {:body       (.toByteArray content)
     :media-type (str "multipart/form-data; boundary=" boundary)}))

(defn send-files
  "Sends files in a form and returns the answer.
   - person: who sends
   - path: the path, with its query
   - files: pairs of a name and a content"
  [person
   path
   files]
  (let [{:keys [body media-type]} (form files)]
    (ask person :post path body {"Content-Type" media-type})))

(defn text
  "Returns the body of an answer as a text.
   - reply: the answer"
  ^String [reply]
  (String. ^bytes (:body reply) "UTF-8"))

(defn data
  "Returns the JSON of an answer, with its names as keywords, as they are.
   - reply: the answer"
  [reply]
  (json/parse ^bytes (:body reply)))

(defn refusal
  "Returns the status and the code of an answer.
   - reply: the answer"
  [reply]
  [(:status reply) (:code (data reply))])

(defn refused-fields
  "Returns the status of an answer and the fields that it names.
   - reply: the answer"
  [reply]
  [(:status reply) (:fields (data reply))])
