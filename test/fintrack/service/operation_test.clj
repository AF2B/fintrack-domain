(ns fintrack.service.operation-test
  "What nobody asks for and every service does: the log, the reports and a
   clean end."
  (:require
   [borba.core.system :as system]
   [borba.handlers.registry :as registry]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [fintrack.service.file :as file]
   [fintrack.service.http :as http]
   [fintrack.service.json :as json]
   [fintrack.service.log :as log]
   [fintrack.service.program :as program]
   [fintrack.service.report :as report]
   [fintrack.service.testing :as testing])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.io ByteArrayOutputStream)
   (java.net InetAddress InetSocketAddress)
   (java.time Instant)))

(set! *warn-on-reflection* true)

(def ^:private patience-ms 5000)

(defn- answering
  "Runs a scenario with the address of a server that gives each request to a
   function, which returns the status and the text of its answer."
  [answer scenario]
  (let [server (HttpServer/create
                (InetSocketAddress. (InetAddress/getLoopbackAddress) 0)
                0)]
    (.createContext server
                    "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (let [[status text] (answer exchange)
                              content       (.getBytes ^String text "UTF-8")]
                          (.sendResponseHeaders exchange
                                                status
                                                (alength content))
                          (.write (.getResponseBody exchange) content)
                          (.close exchange)))))
    (.start server)
    (try
      (scenario (str "127.0.0.1:" (.getPort (.getAddress server))))
      (finally
        (.stop server 0)))))

(defn- lines-of
  "Returns what a scenario writes to the log, as data."
  [level scenario]
  (let [stream (ByteArrayOutputStream.)]
    (log/configure! {:level level :stream stream})
    (scenario)
    (log/configure! {:level "error" :stream System/err})
    (mapv json/parse (str/split-lines (str stream)))))

(deftest a-line-of-the-log-is-one-object-above-the-least-level
  (let [lines (lines-of "info"
                        (fn []
                          (log/debug "hidden" {})
                          (log/info "order created"
                                    {:request-id "request-1" :count 2})))]
    (is (= [{:level "info" :msg "order created" :request_id "request-1"
             :count 2}]
           (map #(dissoc % :time) lines)))
    (is (some? (Instant/parse (:time (first lines)))))))

(deftest a-report-has-the-error-and-the-request-and-no-other-field
  (let [received (promise)
        sentry   (fn [^HttpExchange exchange]
                   (deliver received
                            (slurp (.getRequestBody exchange)))
                   [200 ""])]
    (answering
     sentry
     (fn [address]
       (let [{:keys [report stop]}
             (report/start {:destination {:url (str "http://" address
                                                    "/api/1/envelope/")
                                          :key "key"}
                            :environment "test"
                            :version     "v1"})]
         (report {:level "warning" :msg "not worth a report"})
         (report {:level      "error"
                  :msg        "charge failed"
                  :error      "payment refused"
                  :request_id "request-1"
                  :email      "ada@example.com"})
         (stop)
         (let [sent (deref received patience-ms "nothing came")]
           (is (str/includes? sent "charge failed: payment refused"))
           (is (str/includes? sent "request-1"))
           (is (not (str/includes? sent "ada@example.com")))
           (is (= 3 (count (str/split-lines sent))))))))))

(def ^:private started (atom nil))
(def ^:private may-answer (atom nil))

(defmethod registry/handler :order/slow
  [_ _components]
  (http/open
   (fn [_request]
     (deliver @started true)
     (deref @may-answer patience-ms nil)
     (file/response {:file-name  "done.txt"
                     :media-type "text/plain"
                     :purpose    :show
                     :content    "done"}))))

(deftest a-service-finishes-the-requests-in-progress-before-it-ends
  (reset! started (promise))
  (reset! may-answer (promise))
  (testing/serving
   {:source      "fintrack/service/orders.edn"
    :environment {}
    :change      #(-> %
                      (assoc-in [:ig/system :http/routes :routes]
                                [["/slow" :get :order/slow]])
                      (assoc-in [:ig/system :service/components
                                 :time-limit-ms]
                                patience-ms))}
   (fn [service]
     (let [reply  (future (testing/ask service :get "/slow"))
           _      (deref @started patience-ms nil)
           ending (future (system/halt (dissoc service :address)))]
       (Thread/sleep 100)
       (is (not (realized? ending)))
       (deliver @may-answer true)
       (is (= "done" (testing/text @reply)))
       @ending))))

(defn- told
  "Returns the exit status of a command line, and what it wrote."
  [arguments environment]
  (let [errors (java.io.StringWriter.)
        status (atom nil)
        output (with-out-str
                 (binding [*err* errors]
                   (reset! status
                           (program/run
                            {:version  "v1"
                             :services [{:name    "orders"
                                         :summary "Orders"
                                         :config
                                         "fintrack/service/orders.edn"}
                                        {:name    "other"
                                         :summary "Other"
                                         :config  "none"}]}
                            arguments
                            environment))))]
    [@status output (str errors)]))

(deftest the-command-line-tells-what-is-wrong-with-it
  (is (= [0 "v1\n" ""] (told ["version"] {})))
  (is (str/includes? (second (told [] {})) "orders     Orders"))
  (is (= [2 ""] (take 2 (told ["nothing"] {}))))
  (is (= [2 ""] (take 2 (told ["serve"] {}))))
  (is (= [2 ""] (take 2 (told ["orders" "serve" "now"] {}))))
  (is (= [1 "" "LOG_LEVEL must be one of debug, info, warning and error\n"]
         (told ["orders" "serve"] {"LOG_LEVEL" "loud"})))
  (is (= [1 "" "DATABASE_URL is not set\n"]
         (told ["orders" "migrate"] {}))))
