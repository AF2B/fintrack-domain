(ns fintrack.service.component
  "The components that every service has: the clock, the metrics, how an error
   is answered and the health. They go around the ones of the Borba framework;
   resources/fintrack/service/base.edn puts them together."
  (:require
   [borba.handlers.registry :as registry]
   [clojure.string :as str]
   [fintrack.service.database :as database]
   [fintrack.service.http :as http]
   [fintrack.service.log :as log]
   [fintrack.service.metrics :as metrics]
   [fintrack.service.problem :as problem]
   [integrant.core :as ig]
   [io.pedestal.http.route.definition.table :as table])
  (:import
   (java.io IOException InputStream)
   (java.time Clock)
   (org.eclipse.jetty.server HttpConnectionFactory Server ServerConnector)))

(set! *warn-on-reflection* true)

(def ^:private nanos-per-second 1e9)
(def ^:private milliseconds-per-second 1000.0)
(def ^:private unmatched "unmatched")

(def ^:private idle-timeout-ms
  "How long a connection may be quiet. It is longer than any action."
  120000)

(def ^:private max-drained-bytes
  "How much of a refused body is still received. A caller that is cut while it
   sends never reads the answer."
  (* 128 1024 1024))

(def ^:private piece-bytes (int 65536))

(defmethod ig/init-key :service/components
  [_ components]
  components)

(defmethod ig/init-key :fintrack/clock
  [_ zone]
  (Clock/system zone))

(defmethod ig/init-key :fintrack/metrics
  [_ _options]
  (metrics/create))

;; Errors

(def ^:private problems
  "What each status of the framework is for who called."
  {400 problem/invalid-request
   404 problem/not-found
   413 problem/too-large
   415 problem/invalid-request})

(defmethod ig/init-key :fintrack/error-response
  [_ _options]
  (fn [{:keys [status request-id]}]
    (problem/response (get problems status problem/internal-error)
                      request-id)))

;; Every request

(defn- route-pattern
  "Returns the route of a request as the metrics name it: GET /orders/{id}. An
   address would make a new metric for each order."
  [{:keys [path method route-name]}]
  (if (or (nil? path) (= "borba" (namespace route-name)))
    unmatched
    (str (str/upper-case (name method))
         " "
         (str/replace path #":([a-z-]+)" "{$1}"))))

(defn- observe
  "Returns the interceptor that measures and tells each request."
  [metrics]
  {:name  ::observe
   :enter (fn [ctx]
            (assoc ctx ::started-at (System/nanoTime)))
   :leave (fn [ctx]
            (let [seconds (/ (- (System/nanoTime) (long (::started-at ctx)))
                             nanos-per-second)
                  route   (route-pattern (:route ctx))
                  status  (get-in ctx [:response :status])
                  headers (get-in ctx [:response :headers])]
              (metrics/observe! metrics route status seconds)
              (log/info "request finished"
                        {:request-id  (get headers "X-Request-Id")
                         :route       route
                         :status      status
                         :duration-ms (* seconds milliseconds-per-second)})
              ctx))})

(def ^:private drain
  "Receives what is left of a body that was refused for its size."
  {:name  ::drain
   :leave (fn [ctx]
            (let [body (get-in ctx [:request :body])]
              (when (and (= (:status problem/too-large)
                            (get-in ctx [:response :status]))
                         (instance? InputStream body))
                (try
                  (loop [left max-drained-bytes]
                    (let [piece (alength (.readNBytes ^InputStream body
                                                      piece-bytes))]
                      (when (and (pos? piece) (< piece left))
                        (recur (- left piece)))))
                  (catch IOException _
                    nil)))
              ctx))})

(defmethod ig/init-key :fintrack/observer
  [_ {:keys [metrics]}]
  [(observe metrics) drain])

(defmethod ig/init-key :fintrack/jetty
  [_ _options]
  {:configurator
   (fn [^Server server]
     (doseq [^ServerConnector connector (.getConnectors server)]
       (.setIdleTimeout connector idle-timeout-ms)
       (when-let [factory (.getConnectionFactory connector
                                                 HttpConnectionFactory)]
         (.setSendServerVersion (.getHttpConfiguration
                                 ^HttpConnectionFactory factory)
                                false)))
     server)})

;; Health and metrics

(defmethod registry/handler :health/alive
  [_ _components]
  (http/open (constantly http/done)))

(defmethod registry/handler :health/ready
  [_ {:keys [database]}]
  (http/open
   (fn [{:keys [request-id]}]
     (if (or (nil? database) (database/answers? database))
       http/done
       (do (log/warning "a dependency does not answer" {:request-id request-id})
           (problem/refuse problem/unavailable))))))

(defmethod ig/init-key :fintrack/admin-routes
  [_ {:keys [metrics]}]
  (table/table-routes
   [["/metrics"
     :get
     {:name  ::metrics
      :enter (fn [ctx]
               (assoc ctx
                      :response
                      {:status  200
                       :headers {"Content-Type" metrics/media-type}
                       :body    (metrics/text metrics)}))}
     :route-name ::metrics]]))
