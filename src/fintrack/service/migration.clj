(ns fintrack.service.migration
  "Brings the tables to the version of the program. Everything happens in one
   transaction: either every step is there, or none.

   The steps are resources named NNNNNN_name.up.sql, and the table of versions
   is the one of golang-migrate, which made the first tables."
  (:require
   [borba.railway :as railway]
   [clojure.java.io :as io]
   [fintrack.service.database :as database]))

(def ^:private lock
  "Names the turn of who changes the tables."
  7241987034)

(defn- version-of
  "Returns the number that the name of a step starts with."
  [step]
  (parse-long (re-find #"^\d+" step)))

(defn- content-of
  [directory
   step]
  (slurp (or (io/resource (str directory "/" step ".up.sql"))
             (throw (ex-info "a step of the tables is missing"
                             {:directory directory :step step})))))

(defn- apply-steps!
  [transaction
   directory
   steps]
  (database/rows transaction
                 ["SELECT pg_advisory_xact_lock($1) IS NULL AS taken"
                  lock])
  (database/script! transaction
                    (str "CREATE TABLE IF NOT EXISTS schema_migrations ("
                         "version bigint NOT NULL PRIMARY KEY,"
                         " dirty boolean NOT NULL)"))
  (let [{:keys [version dirty]}
        (database/row transaction
                      ["SELECT version, dirty FROM schema_migrations"])

        current (or version 0)
        ahead   (filterv #(< current (version-of %)) steps)]
    (cond
      dirty
      (railway/failure :unfinished {:version current})

      (empty? ahead)
      (railway/right current)

      :else
      (let [latest (version-of (peek ahead))]
        (run! #(database/script! transaction (content-of directory %)) ahead)
        (database/script! transaction "TRUNCATE schema_migrations")
        (database/execute! transaction
                           ["INSERT INTO schema_migrations VALUES ($1, false)"
                            latest])
        (railway/right latest)))))

(defn migrate!
  "Applies the steps that are ahead of the tables, and returns the version where
   they are now, or the failure :unfinished when a step was left in the middle.
   Running it again changes nothing.
   - database: the database
   - directory: where the steps are, in the resources
   - steps: the names of the steps, in order, such as 000001_create_orders"
  [database
   directory
   steps]
  (database/write! database #(apply-steps! % directory steps)))
