(ns fintrack.service.database
  "PostgreSQL: queries written by hand, transactions, and one turn for each
   owner. A database that fails is an exception, which becomes the answer 500.

   A statement is a vector of the SQL, with its values as $1, $2 and so on, and
   the values:

     [\"SELECT id FROM orders WHERE owner_id = $1 AND day < $2\" owner day]

   A value may be a day, a month, which is its first day, a keyword, which is
   the text that fintrack.service.code gives it, or a vector, which is an array.
   A row is a map with the names of the columns in kebab-case."
  (:require
   [borba.railway :as railway]
   [borba.sql-client :as sql]
   [borba.sql-client.pool :as pool]
   [clojure.string :as str]
   [fintrack.calendar :as calendar]
   [fintrack.service.code :as code]
   [fintrack.service.log :as log]
   [integrant.core :as ig]
   [next.jdbc :as jdbc]
   [next.jdbc.connection :as connection]
   [next.jdbc.date-time :as date-time]
   [next.jdbc.prepare :as prepare]
   [next.jdbc.result-set :as rs])
  (:import
   (clojure.lang IPersistentVector Keyword)
   (com.zaxxer.hikari HikariDataSource)
   (java.sql Array Connection Date PreparedStatement SQLException Types)
   (java.time Instant LocalDate YearMonth)
   (java.util UUID)
   (java.util.concurrent.locks ReentrantLock)
   (java.util.regex Matcher)))

(set! *warn-on-reflection* true)

(def ^:private max-connections
  "The sum over every instance must stay below the limit of the database."
  10)

(def ^:private connection-timeout-ms 10000)

;; Values

(defn- column-value
  "Returns a value as the driver takes it."
  [value]
  (cond
    (instance? YearMonth value) (calendar/first-day value)
    (keyword? value)            (code/text value)
    :else                       value))

(def ^:private array-types
  "The type of an array of each class."
  {UUID      "uuid"
   Long      "int8"
   Integer   "int8"
   String    "text"
   Boolean   "bool"
   LocalDate "date"
   Instant   "timestamptz"
   byte/1    "bytea"})

(defn- array-type
  ^String [value]
  (or (array-types (class value))
      (throw (ex-info "no type of array for the class of the value"
                      {:class (class value)}))))

(defn- untyped-array
  "An array without any value does not tell its type: the statement does."
  [size]
  (str "{" (str/join "," (repeat size "NULL")) "}"))

(defn- array-of
  "Returns the values as the driver takes them in an array. It does not take
   files in an array of anything."
  ^objects [values known]
  (if (bytes? known)
    (into-array byte/1 values)
    (object-array values)))

(extend-protocol prepare/SettableParameter
  YearMonth
  (set-parameter [month ^PreparedStatement statement ^long index]
    (.setObject statement index (calendar/first-day month)))

  Keyword
  (set-parameter [value ^PreparedStatement statement ^long index]
    (.setString statement index (code/text value)))

  IPersistentVector
  (set-parameter [values ^PreparedStatement statement ^long index]
    (let [found (mapv column-value values)]
      (if-some [known (first (remove nil? found))]
        (.setArray statement
                   index
                   (.createArrayOf (.getConnection statement)
                                   (array-type known)
                                   (array-of found known)))
        (.setObject statement
                    index
                    (untyped-array (count found))
                    Types/OTHER)))))

(defn- array-value
  [^Array array]
  (mapv #(if (instance? Date %) (.toLocalDate ^Date %) %) (.getArray array)))

(extend-protocol rs/ReadableColumn
  Array
  (read-column-by-label [array _label] (array-value array))
  (read-column-by-index [array _metadata _index] (array-value array)))

(defn- read-times!
  "Makes a moment come as an Instant and a day as a LocalDate. The library reads
   both as an Instant, and a day is not a moment."
  []
  (date-time/read-as-instant)
  (extend-protocol rs/ReadableColumn
    Date
    (read-column-by-label [^Date day _label] (.toLocalDate day))
    (read-column-by-index [^Date day _metadata _index] (.toLocalDate day))))

;; Statements

(def ^:private special-part
  "What changes in a statement: a text between quotes, which stays as it is, a
   question mark, which is an operator, and a numbered value."
  #"'[^']*'|\?|\$(\d+)")

(defn- for-jdbc
  [[part number]]
  (cond
    number       "?"
    (= "?" part) "??"
    :else        part))

(def ^:private positional
  "Turns the numbered values of a statement into the question marks of JDBC, and
   returns it with the place of the value that each one takes."
  (memoize
   (fn [text]
     [(str/replace text special-part (comp Matcher/quoteReplacement for-jdbc))
      (into [] (keep (comp #(some-> % parse-long dec) second))
            (re-seq special-part text))])))

(defn- prepared
  [[text & values]]
  (let [[sql places] (positional text)
        values       (vec values)]
    (into [sql] (map values) places)))

(def ^:private reading-options
  {:builder-fn (fn [result options]
                 (rs/as-unqualified-modified-maps
                  result
                  (assoc options :label-fn #(str/replace % "_" "-"))))})

(defn rows
  "Runs a statement and returns its rows.
   - transaction: the transaction
   - statement: the statement with its values"
  [transaction
   statement]
  (sql/execute! transaction (prepared statement) reading-options))

(defn row
  "Runs a statement and returns its first row, or nil.
   - transaction: the transaction
   - statement: the statement with its values"
  [transaction
   statement]
  (sql/execute-one! transaction (prepared statement) reading-options))

(defn value
  "Runs a statement that gives one column, and returns it from the first row, or
   nil.
   - transaction: the transaction
   - statement: the statement with its values"
  [transaction
   statement]
  (some-> (row transaction statement) vals first))

(defn execute!
  "Runs a statement and returns how many rows it changed.
   - transaction: the transaction
   - statement: the statement with its values"
  [transaction
   statement]
  (:next.jdbc/update-count (row transaction statement) 0))

(defn script!
  "Runs commands that take no value and give nothing, such as the ones that
   change the tables.
   - transaction: the transaction
   - text: the commands"
  [transaction ^String text]
  (with-open [statement (.createStatement ^Connection transaction)]
    (.execute statement text)
    nil))

;; Transactions

(def ^:private stripes
  "How many turns there are. Two owners may share one, and then one of them
   waits a little more than necessary."
  1024)

(defn- create-turns
  []
  (into [] (repeatedly stripes #(ReentrantLock. true))))

(defn- turn-of
  ^ReentrantLock [turns owner]
  (nth turns (mod (hash owner) stripes)))

(defn- with-turn
  "Runs an action when no other change of the owner is running here."
  [turns
   owner
   action]
  (let [turn (turn-of turns owner)]
    (.lockInterruptibly turn)
    (try
      (action)
      (finally
        (.unlock turn)))))

(defn reading
  "Reads from one version of the data, even with many statements, and returns
   what the action returned.
   - database: the database
   - action: a function of the transaction"
  [database
   action]
  (jdbc/transact (:datasource database)
                 action
                 {:isolation :repeatable-read :read-only true}))

(defn- writing
  "Changes the data. Nothing stays when the action fails, or when it is not to
   be kept."
  [{:keys [datasource]}
   kept?
   action]
  (jdbc/transact datasource
                 (fn [^Connection transaction]
                   (let [result (action transaction)]
                     (when (or (railway/left? result) (not kept?))
                       (.rollback transaction))
                     result))))

(defn- owned
  "Changes the data of an owner, one change at a time. The rules that read
   before they write need no other lock.

   The changes also wait for each other before they take a connection. The
   database alone would keep them apart, but there each one waits with a
   connection in hand: a few of one person, behind a slow one, would leave none
   for everybody else."
  [{:keys [turns] :as database}
   owner
   kept?
   action]
  (with-turn turns
    owner
    #(writing database
              kept?
              (fn [transaction]
                (rows transaction
                      [(str "SELECT pg_advisory_xact_lock("
                            "hashtextextended($1::text, 0)) IS NULL AS taken")
                       owner])
                (action transaction)))))

(defn change!
  "Changes the data of an owner, and returns what the action returned. A failure
   leaves everything as it was.
   - database: the database
   - owner: who the data belongs to
   - action: a function of the transaction"
  [database
   owner
   action]
  (owned database owner true action))

(defn try-change
  "Finds out whether a change is possible: it is done, and then undone. Returns
   what the action returned.
   - database: the database
   - owner: who the data belongs to
   - action: a function of the transaction"
  [database
   owner
   action]
  (owned database owner false action))

(defn write!
  "Changes what belongs to nobody, such as the tables.
   - database: the database
   - action: a function of the transaction"
  [database
   action]
  (writing database true action))

(defn when-unique
  "Runs a part of a change, and returns a failure when it repeats what must be
   unique.
   - failure: what to return then
   - action: a function without arguments"
  [failure
   action]
  (try
    (action)
    (catch SQLException cause
      (if (= :unique-violation (:error (sql/error-data cause)))
        failure
        (throw cause)))))

(defn answers?
  "Tells whether the database answers.
   - database: the database"
  [database]
  (sql/ready? (:datasource database)))

;; The component

(def ^:private always-check-property
  "For how long HikariCP trusts a connection without asking. With none, whoever
   restarts the database breaks no request, for the price of one round trip."
  "com.zaxxer.hikari.aliveBypassWindowMs")

(defn open
  "Opens a database. It connects on the first use: a service starts, and tells
   that it is not ready, while the database is down.
   - address: the options of borba.sql-client.pool"
  [address]
  (read-times!)
  (System/setProperty always-check-property "0")
  (let [config (-> (merge {:max-pool-size         max-connections
                           :min-idle              0
                           :connection-timeout-ms connection-timeout-ms
                           :pool-name             "fintrack"}
                          address)
                   pool/pool-config
                   ;; HikariCP reads a negative one as: do not try it now.
                   (assoc :initializationFailTimeout -1))]
    {:datasource (connection/->pool HikariDataSource config)
     :turns      (create-turns)}))

(defn close!
  "Closes a database.
   - database: the database"
  [database]
  (.close ^HikariDataSource (:datasource database)))

(defmethod ig/init-key :fintrack/database
  [_ address]
  (log/info "database" {:address (pool/redact (:jdbc-url address))})
  (open address))

(defmethod ig/halt-key! :fintrack/database
  [_ database]
  (close! database))
