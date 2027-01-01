(ns fintrack.service.database-test
  "It needs PostgreSQL, at the address of TEST_DATABASE_URL."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [fintrack.calendar :as calendar]
   [fintrack.identifier :as identifier]
   [fintrack.service.database :as database]
   [fintrack.service.migration :as migration]
   [fintrack.service.settings :as settings]))

(set! *warn-on-reflection* true)

(def ^:private day (calendar/parse-date "2026-04-15"))
(def ^:private april (calendar/parse-month "2026-04"))
(def ^:private changes 40)
(def ^:private readers 10)

(def ^:private cut-connections
  (str "SELECT bool_or(pg_terminate_backend(pid, 5000)) AS cut"
       " FROM pg_stat_activity"
       " WHERE datname = current_database() AND pid <> pg_backend_pid()"
       " AND backend_type = 'client backend'"))

(defn- test-address
  []
  (railway/unwrap
   (settings/check (settings/setting (System/getenv)
                                     [:database "TEST_DATABASE_URL"]))))

(defn- with-database
  [address scenario]
  (let [opened (database/open address)]
    (try
      (scenario opened)
      (finally
        (database/close! opened)))))

(defn- script!
  [opened text]
  (database/write! opened #(database/script! % text)))

(defn- reset-tables!
  [opened]
  (script! opened "DROP TABLE IF EXISTS sample_counters, schema_migrations"))

(defn- migrate!
  [opened]
  (migration/migrate! opened
                      "fintrack/service/steps"
                      ["000001_create" "000002_add_day"]))

(defn- insert!
  [transaction owner]
  (database/execute!
   transaction
   ["INSERT INTO sample_counters (owner_id, total, day) VALUES ($1, 0, $2)"
    owner day]))

(defn- counter-of
  [opened owner]
  (database/reading
   opened
   #(database/row
     %
     ["SELECT total, day FROM sample_counters WHERE owner_id = ANY ($1)"
      [owner]])))

(defn- add-one!
  "Reads the total and then writes it: without turns, some would be lost."
  [transaction owner]
  (let [total (database/value
               transaction
               ["SELECT total FROM sample_counters WHERE owner_id = $1" owner])]
    (database/execute!
     transaction
     ["UPDATE sample_counters SET total = $2 WHERE owner_id = $1"
      owner (inc total)])))

(defn- at-once
  "Runs an action many times at the same time, and waits for all of them."
  [times action]
  (run! deref (doall (repeatedly times #(future (action))))))

(deftest ^:integration steps-changes-and-turns
  (with-database
    (test-address)
    (fn [opened]
      (let [owner (identifier/create)]
        (reset-tables! opened)
        (testing "the steps are applied once"
          (is (= (railway/right 2) (migrate! opened)))
          (is (= (railway/right 2) (migrate! opened))))

        (testing "what is written comes back"
          (is (= 1 (database/change! opened owner #(insert! % owner))))
          (is (= {:total 0 :day day} (counter-of opened owner)))
          (is (= (railway/left :duplicate)
                 (database/change!
                  opened
                  owner
                  (fn [transaction]
                    (database/when-unique (railway/left :duplicate)
                                          #(insert! transaction owner)))))))

        (testing "a refused change, or one that was only tried, leaves nothing"
          (is (= (railway/left :no)
                 (database/change! opened
                                   owner
                                   (fn [transaction]
                                     (add-one! transaction owner)
                                     (railway/left :no)))))
          (is (= 1 (database/try-change opened owner #(add-one! % owner))))
          (is (= 0 (:total (counter-of opened owner)))))

        (testing "the changes of an owner are one at a time"
          (at-once changes
                   #(database/change! opened
                                      owner
                                      (fn [transaction]
                                        (add-one! transaction owner))))
          (is (= changes (:total (counter-of opened owner)))))

        (testing "it survives a restart of the database"
          (at-once readers #(counter-of opened owner))
          (is (with-database (test-address)
                #(database/reading % (fn [transaction]
                                       (database/value transaction
                                                       [cut-connections])))))
          (is (database/answers? opened))
          (is (= 1 (database/change! opened owner #(add-one! % owner)))))

        (testing "a step that was left in the middle stops everything"
          (script! opened "UPDATE schema_migrations SET dirty = true")
          (is (= (railway/failure :unfinished {:version 2})
                 (migrate! opened))))
        (reset-tables! opened)))))

(deftest ^:integration values-go-and-come-back
  (with-database
    (test-address)
    (fn [opened]
      (let [one   (identifier/create)
            found (database/reading
                   opened
                   #(database/row
                     %
                     [(str "SELECT $1::uuid[] AS ids, $2::bigint[] AS numbers,"
                           " $3::text[] AS codes, $4::date[] AS days,"
                           " $5::date AS month_start, $6::text AS code,"
                           " $7::uuid[] AS nobody, $8::text[] AS empty,"
                           " $2::bigint[] AS again, '?' AS mark,"
                           " $9::text AS absent, '{\"a\":1}'::bytea AS content,"
                           " $10::bytea[] AS files, $11::bigint[] AS counts,"
                           " 1::bigint AS quantity_e4,"
                           " $12::boolean[] AS truths")
                      [one nil] [1 2] ["a,\"b" "{"] [day april]
                      april :expense
                      [nil nil] []
                      nil
                      [(.getBytes "file" "UTF-8")] [(count "abc")]
                      [false true]]))]
        (is (= {:ids         [one nil]
                :numbers     [1 2]
                :codes       ["a,\"b" "{"]
                :days        [day (calendar/first-day april)]
                :month-start (calendar/first-day april)
                :code        "saida"
                :nobody      [nil nil]
                :empty       []
                :again       [1 2]
                :mark        "?"
                :absent      nil
                :counts      [3]
                :quantity-e4 1
                :truths      [false true]}
               (dissoc found :content :files)))
        (is (= ["file"] (map #(String. ^bytes %) (:files found))))
        (is (= "{\"a\":1}" (String. ^bytes (:content found))))))))

(deftest a-database-that-is-down-is-told-without-its-password
  (with-database
    (-> (settings/setting {"X" "postgres://ana:s3cret@127.0.0.1:1/none"}
                          [:database "X"])
        (assoc :connection-timeout-ms 300))
    (fn [opened]
      (is (not (database/answers? opened)))
      (let [failure (try
                      (database/reading opened
                                        #(database/value % ["SELECT 1 AS a"]))
                      (catch Exception cause
                        cause))]
        (is (instance? Exception failure))
        (is (not (str/includes? (str failure (ex-cause failure))
                                "s3cret")))))))
