(ns fintrack.service.http-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [are deftest is use-fixtures]]
   [fintrack.identifier :as identifier]
   [fintrack.service.testing :as testing]))

(set! *warn-on-reflection* true)

(def ^:private order "0199a1b2-0000-7000-8000-000000000001")
(def ^:private megabyte (* 1024 1024))

(def ^:dynamic *service*
  "The service that every test here asks."
  nil)

(use-fixtures
  :once
  (fn [run-tests]
    (testing/serving {:source "fintrack/service/orders.edn" :environment {}}
                     (fn [service]
                       (binding [*service* service]
                         (run-tests))))))

(defn- somebody
  []
  (testing/new-person (:address *service*)))

(defn- nobody
  []
  {:address (:address *service*)})

(defn- spaces
  ^bytes [size]
  (byte-array size (byte 32)))

(deftest who-does-not-tell-the-owner-is-refused
  (are [owner]
       (= [401 "unauthenticated"]
          (testing/refusal (testing/ask (assoc (nobody) :owner owner)
                                        :get
                                        (str "/orders/" order))))
    nil
    "x"
    identifier/nobody))

(deftest an-identifier-that-is-not-valid-names-nothing
  (are [path] (= [404 "not_found"]
                 (testing/refusal (testing/ask (somebody) :get path)))
    "/orders/x"
    (str "/orders/" order)
    "/nothing"
    "/"))

(deftest what-cannot-be-read-is-refused
  (are [path] (= [400 "invalid_request"]
                 (testing/refusal (testing/ask (somebody) :get path)))
    "/orders/recent"
    "/orders/recent?size=x"
    "/orders/recent?size=1&size=2")
  (are [body] (= [400 "invalid_request"]
                 (testing/refusal
                  (testing/ask (somebody) :post "/orders" body)))
    "" "{" "[1]]" "[\"1\"]" "[1.5]" "{}")
  (is (= [400 "invalid_request"]
         (testing/refusal (testing/ask (somebody)
                                       :post
                                       "/orders"
                                       [1]
                                       {"Idempotency-Key" "x"})))))

(deftest a-body-has-a-limit-for-each-route
  (let [person (somebody)]
    (is (= [413 "too_large"]
           (testing/refusal (testing/ask person
                                         :post
                                         "/orders"
                                         (spaces (inc megabyte))))))
    (is (= (* 2 megabyte)
           (testing/data (testing/ask person
                                      :put
                                      "/files"
                                      (spaces (* 2 megabyte))))))
    (is (= [413 "too_large"]
           (testing/refusal (testing/ask person
                                         :put
                                         "/files"
                                         (spaces (inc (* 2 megabyte)))))))))

(deftest a-body-that-is-refused-before-it-arrives-still-gets-its-answer
  (let [person (somebody)]
    ;; A connection that breaks does not break every time.
    (is (= (repeat 10 [413 "too_large"])
           (repeatedly 10 #(testing/refusal
                            (testing/ask person
                                         :put
                                         "/files"
                                         (spaces (* 5 megabyte)))))))))

(deftest a-form-carries-files-with-their-names
  (let [person (somebody)]
    (is (= [["a.csv" 2] ["ação.csv" 0]]
           (testing/data (testing/send-files person
                                             "/imports"
                                             {"a.csv"    "12"
                                              "ação.csv" ""}))))
    (is (= [] (testing/data (testing/send-files person "/imports" []))))
    (is (= [413 "too_large"]
           (testing/refusal (testing/send-files person
                                                "/imports"
                                                {"a.csv"
                                                 (spaces megabyte)}))))
    (is (= [400 "invalid_request"]
           (testing/refusal (testing/ask person :post "/imports" "12"))))
    (is (= [400 "invalid_request"]
           (testing/refusal
            (testing/ask person
                         :post
                         "/imports"
                         "--limit\r\nbroken"
                         {"Content-Type"
                          "multipart/form-data; boundary=limit"}))))))

(deftest an-empty-value-is-the-same-as-an-absent-one
  (are [path limit] (= {:limit limit}
                       (testing/data (testing/ask (nobody) :get path)))
    "/search"                 nil
    "/search?limit="          nil
    "/search?limit=3"         3
    "/search?limit=3&other=x" 3)
  (is (= 201 (:status (testing/ask (somebody)
                                   :post
                                   "/orders"
                                   [1]
                                   {"Idempotency-Key" ""})))))

(deftest a-good-request-is-answered
  (let [person (somebody)
        reply  (testing/ask person :post "/orders" [1 2])]
    (is (= [201 3] [(:status reply) (testing/data reply)]))
    (is (= 7 (testing/data
              (testing/ask person :get "/orders/recent?size=7"))))
    (is (= 404 (:status (testing/ask person :delete "/files"))))))

(deftest at-most-a-hundred-lines-are-told
  (let [reply (testing/ask (somebody) :post "/orders" [])]
    (is (= [422 "invalid_value"] (testing/refusal reply)))
    (is (= 100 (count (:lines (testing/data reply)))))))

(deftest a-failure-of-the-service-keeps-its-cause
  (let [reply (testing/ask (nobody) :get "/break")]
    (is (= [500 "internal_error"] (testing/refusal reply)))
    (is (not (str/includes? (testing/text reply) "s3cret")))))

(deftest a-slow-action-does-not-hold-the-request
  (is (= [503 "unavailable"]
         (testing/refusal (testing/ask (nobody) :get "/wait")))))

(deftest the-identifier-of-the-request-is-kept
  (let [kept     (testing/ask (nobody) :get "/break" nil {"X-Request-ID" order})
        replaced (testing/ask (nobody) :get "/healthz" nil
                              {"X-Request-ID" "not safe"})]
    (is (= order
           (get-in kept [:headers "x-request-id"])
           (:request_id (testing/data kept))))
    (is (uuid? (identifier/parse (get-in replaced
                                         [:headers "x-request-id"]))))))

(deftest the-health-and-the-metrics
  (let [admin (str "http://127.0.0.1:"
                   (:port (*service* [:fintrack/admin :server/http])))]
    (is (= 204 (:status (testing/ask (nobody) :get "/healthz"))))
    (is (= 204 (:status (testing/ask (nobody) :get "/readyz"))))
    (testing/ask (somebody) :get (str "/orders/" order))
    (is (str/includes?
         (testing/text (testing/ask {:address admin} :get "/metrics"))
         "_count{route=\"GET /orders/{id}\",status=\"404\"} "))
    (is (= 404 (:status (testing/ask {:address admin} :get "/orders"))))
    (is (= 404 (:status (testing/ask (nobody) :get "/metrics"))))))
