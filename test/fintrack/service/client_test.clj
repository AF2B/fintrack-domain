(ns fintrack.service.client-test
  (:require
   [borba.railway :as railway]
   [clojure.test :refer [deftest is testing]]
   [fintrack.identifier :as identifier]
   [fintrack.service.client :as client]
   [fintrack.service.fields :as fields]
   [fintrack.service.problem :as problem])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.net InetAddress InetSocketAddress ServerSocket)))

(set! *warn-on-reflection* true)

(def ^:private unavailable
  (problem/problem 502 "service_unavailable" "A service does not answer"))

(def ^:private order (fields/object {:total (fields/required fields/integer)}))
(def ^:private owner (identifier/create))

(defn- asking
  "Runs a scenario with a client of an address."
  [address scenario]
  (let [opened (client/create {:address       address
                               :time-limit-ms 500
                               :on-failure    unavailable})]
    (try
      (scenario opened)
      (finally
        (client/close! opened)))))

(defn- serving
  "Runs a scenario with a client of a server that always answers the same, and
   returns what the scenario did and the request that the server saw."
  [status ^String text scenario]
  (let [seen   (atom nil)
        server (HttpServer/create
                (InetSocketAddress. (InetAddress/getLoopbackAddress) 0)
                0)]
    (.createContext server
                    "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (let [content (.getBytes text "UTF-8")
                              headers (.getRequestHeaders
                                       ^HttpExchange exchange)]
                          (reset! seen
                                  {:uri     (str (.getRequestURI exchange))
                                   :request (.getFirst headers "X-Request-ID")
                                   :owner   (.getFirst headers "X-Owner-ID")})
                          (.sendResponseHeaders exchange
                                                status
                                                (alength content))
                          (.write (.getResponseBody exchange) content)
                          (.close exchange)))))
    (.start server)
    (try
      [(asking (str "http://127.0.0.1:" (.getPort (.getAddress server)))
               scenario)
       @seen]
      (finally
        (.stop server 0)))))

(defn- fetch-order
  [opened]
  (client/fetch opened
                {:owner      owner
                 :request-id "the-request"
                 :path       "/orders"
                 :query      [[:month "2026-04"] [:note nil] [:text "a b&c"]]}
                order))

(deftest it-learns-the-owner-and-the-identifier-of-the-request
  (is (= [(railway/right {:total 1})
          {:uri     "/orders?month=2026-04&text=a+b%26c"
           :request "the-request"
           :owner   (str owner)}]
         (serving 200 "{\"total\":1}" fetch-order))))

(deftest a-service-that-does-not-help-is-one-problem
  (doseq [[situation status text] [["another status" 503 "{\"total\":1}"]
                                   ["not JSON" 200 "<html>"]
                                   ["another shape" 200 "{\"total\":\"1\"}"]]]
    (testing situation
      (is (= (problem/refuse unavailable)
             (first (serving status text fetch-order))))))
  (testing "nobody listens"
    (is (= (problem/refuse unavailable)
           (asking "http://127.0.0.1:1" fetch-order)))))

(defn- raw-server
  "Runs a scenario with a client of a server that writes a text to whoever
   connects, and then closes the connection, or keeps it in silence."
  [^String text close? scenario]
  (with-open [server (ServerSocket. 0 1 (InetAddress/getLoopbackAddress))]
    (let [answer (future
                   (let [socket (.accept server)]
                     (.write (.getOutputStream socket)
                             (.getBytes text "UTF-8"))
                     (when close?
                       (.close socket))
                     socket))
          result (asking (str "http://127.0.0.1:" (.getLocalPort server))
                         scenario)]
      (.close ^java.net.Socket @answer)
      result)))

(deftest an-answer-that-stops-in-the-middle
  (is (= (problem/refuse unavailable)
         (raw-server "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n{"
                     true
                     fetch-order)))
  (is (= (problem/refuse unavailable)
         (raw-server "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n{"
                     false
                     fetch-order))))

(deftest any-status-can-be-read
  (let [[answer _seen] (serving 422
                                "what is wrong"
                                #(client/exchange % {:owner owner
                                                     :path  "/orders"}))
        {:keys [status body]} (railway/unwrap answer)]
    (is (= [422 "what is wrong"] [status (String. ^bytes body)]))))
