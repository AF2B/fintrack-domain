(ns fintrack.service.report
  "Sends the errors of the log to Sentry, which groups them and warns somebody.

   It never holds a request: the errors wait in a short queue, and when it is
   full the next ones are only in the log. What goes is the message, the error
   and the identifier of the request, and no other field."
  (:require
   [clojure.string :as str]
   [fintrack.identifier :as identifier]
   [fintrack.service.json :as json])
  (:import
   (java.net URI)
   (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
                  HttpResponse$BodyHandlers)
   (java.time Duration)
   (java.util.concurrent ArrayBlockingQueue TimeUnit)))

(set! *warn-on-reflection* true)

(def ^:private max-waiting 100)
(def ^:private wait-for-error-ms 200)
(def ^:private flush-ms 2000)
(def ^:private ^Duration send-timeout (Duration/ofSeconds 5))
(def ^:private media-type "application/x-sentry-envelope")
(def ^:private client-name "fintrack/1.0")

(defn- envelope
  "Returns a report in the format of Sentry: three JSON documents, each one in
   a line."
  ^bytes [{:keys [environment version]} {:keys [msg error request_id]}]
  (let [event-id (str/replace (str (identifier/create)) "-" "")
        lines    [{:event-id event-id}
                  {:type "event"}
                  {:event-id    event-id
                   :level       "error"
                   :platform    "other"
                   :environment environment
                   :release     version
                   :message     (if error (str msg ": " error) msg)
                   :tags        (if request_id {:request-id request_id} {})}]]
    (.getBytes ^String (str/join "\n" (map #(String. (json/write %) "UTF-8")
                                           lines))
               "UTF-8")))

(defn- request
  ^HttpRequest [{:keys [destination] :as options} line]
  (-> (HttpRequest/newBuilder (URI/create (:url destination)))
      (.timeout send-timeout)
      (.header "Content-Type" media-type)
      (.header "X-Sentry-Auth"
               (str "Sentry sentry_version=7, sentry_client=" client-name
                    ", sentry_key=" (:key destination)))
      (.POST (HttpRequest$BodyPublishers/ofByteArray (envelope options line)))
      (.build)))

(defn- send-reports
  "Sends what the queue receives, until it is closed and empty."
  [options
   ^ArrayBlockingQueue queue
   open?]
  (with-open [client (-> (HttpClient/newBuilder)
                         (.connectTimeout send-timeout)
                         (.build))]
    (loop []
      (let [line (.poll queue wait-for-error-ms TimeUnit/MILLISECONDS)]
        (when line
          ;; A report that does not go has nobody to tell: its error is in the
          ;; log already.
          (try
            (.send client
                   (request options line)
                   (HttpResponse$BodyHandlers/discarding))
            (catch java.io.IOException _
              nil)))
        (when (or line @open?)
          (recur))))))

(defn start
  "Starts to send reports, and returns a map of :report, the function that
   receives the lines of the log, and :stop, which waits a moment for the ones
   that are on their way.
   - destination: the :url and the :key of the project in Sentry
   - environment: where the service runs
   - version: the version of the service"
  [{:keys [destination environment version]}]
  (let [queue  (ArrayBlockingQueue. max-waiting)
        open?  (volatile! true)
        sender (.start (Thread/ofVirtual)
                       #(send-reports {:destination destination
                                       :environment environment
                                       :version     version}
                                      queue
                                      open?))]
    {:report (fn [line]
               (when (= "error" (:level line))
                 (.offer queue line)))
     :stop   (fn []
               (vreset! open? false)
               (.join sender (Duration/ofMillis flush-ms)))}))
