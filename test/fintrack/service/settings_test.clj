(ns fintrack.service.settings-test
  (:require
   [borba.railway :as railway]
   [clojure.test :refer [are deftest is]]
   [fintrack.service.fields :as fields]
   [fintrack.service.json :as json]
   [fintrack.service.settings :as settings]))

(defn- load-with
  [environment]
  (railway/unwrap
   (settings/check
    (settings/read-config environment "fintrack/service/orders.edn"))))

(defn- chosen
  [environment]
  (let [{:fintrack/keys [log] :ig/keys [system]} (load-with environment)]
    (into (mapv (juxt :host :port)
                [(system [:fintrack/public :server/http])
                 (system [:fintrack/admin :server/http])])
          ((juxt :level :environment) log))))

(deftest the-defaults-are-enough
  (is (= [["0.0.0.0" 8081] ["127.0.0.1" 9091] "info" "development"]
         (chosen {}))))

(deftest the-environment-wins
  (is (= [["127.0.0.1" 9000] ["127.0.0.1" 9091] "warning" "development"]
         (chosen {"LISTEN_ADDRESS" "127.0.0.1:9000"
                  "LOG_LEVEL"      "warning"
                  "ENVIRONMENT"    ""}))))

(deftest a-configuration-goes-over-another-one
  (let [port-of (fn [source]
                  (get-in (settings/read-config {} source)
                          [:ig/system [:fintrack/public :server/http] :port]))]
    (is (= 8081 (port-of "fintrack/service/orders.edn")))
    (is (= 7000 (port-of ["fintrack/service/orders.edn"
                          "fintrack/service/over.edn"])))))

(deftest every-wrong-setting-is-told-and-never-its-value
  (is (= {:error    :invalid-settings
          :messages
          ["LISTEN_ADDRESS must be an address such as 127.0.0.1:8080"
           "LOG_LEVEL must be one of debug, info, warning and error"
           "SENTRY_DSN must be an address of Sentry"
           "TIME_ZONE must be a time zone such as America/Sao_Paulo"]}
         (load-with {"LISTEN_ADDRESS" "localhost"
                     "LOG_LEVEL"      "loud"
                     "TIME_ZONE"      "Mars/Base"
                     "SENTRY_DSN"     "s3cret"}))))

(defn- setting
  [kind written]
  (settings/setting {"X" written} [kind "X"]))

(deftest an-address-needs-a-port-that-exists
  (are [written] (= "X must be an address such as 127.0.0.1:8080"
                    (:message (setting :port written)))
    ":" "a:b" ":65536" ":80x"))

(deftest another-service-has-a-scheme-and-a-host
  (is (= "http://ledger:8081" (setting :service "http://ledger:8081/")))
  (are [written] (= "X must be an address such as http://ledger:8081"
                    (:message (setting :service written)))
    "ledger:8081" "http://" "http:///x"))

(deftest a-required-setting-must-have-a-value
  (are [written] (= "X is not set" (:message (setting :database written)))
    nil
    ""))

(deftest the-address-of-a-database-becomes-the-options-of-its-pool
  (is (= {:jdbc-url (str "jdbc:postgresql://db:5433/fintrack"
                         "?logServerErrorDetail=false&sslmode=disable")
          :username "ana"
          :password "a+b@c"}
         (setting :database
                  "postgres://ana:a+b%40c@db:5433/fintrack?sslmode=disable")))
  (is (= "jdbc:postgresql://db:5432/fintrack?logServerErrorDetail=false"
         (:jdbc-url (setting :database "postgresql://db/fintrack")))))

(deftest the-address-of-sentry-has-a-key-and-a-project
  (is (= {:url "https://errors.example/api/12/envelope/" :key "abc"}
         (setting :report "https://abc@errors.example/12"))))

(deftest a-direction-and-a-category-are-written-as-they-are-read
  (let [entry  {:direction :income :category "mercado" :cause :statement}
        reader (fields/object {:direction (fields/required fields/direction)
                               :category  (fields/required fields/category)
                               :cause     (fields/optional fields/text)})]
    (is (= {:direction "entrada" :category "mercado" :cause "statement"}
           (json/parse (json/write entry))))
    (is (= {:direction :income :category "mercado" :cause "statement"}
           (reader (json/parse (json/write entry)))))
    (is (fields/wrong? (reader {:direction "income" :category "mercado"})))
    (is (fields/wrong? (reader {:direction "saida" :category "none"})))))

(deftest an-object-has-only-the-fields-that-it-knows
  (let [pair (fields/object {:first-one (fields/default fields/integer 0)
                             :second?   (fields/optional fields/truth)})]
    (are [value result] (= result (pair value))
      {:first_one 1 :second true} {:first-one 1 :second? true}
      {:first_one 1 :second nil}  {:first-one 1 :second? nil}
      {}                          {:first-one 0 :second? nil}
      {:first_one 1 :c 2}         fields/wrong
      {:first-one 1}              fields/wrong
      []                          fields/wrong
      {:first_one "1"}            fields/wrong)))

(deftest what-another-service-starts-to-tell-is-ignored
  (let [reader (fields/part {:total-cents (fields/required fields/integer)})]
    (is (= {:total-cents 5} (reader {:total_cents 5 :new "x"})))
    (is (fields/wrong? (reader {:new "x"})))
    (is (fields/wrong? (reader [5])))))
