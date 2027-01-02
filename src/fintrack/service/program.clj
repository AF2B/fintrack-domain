(ns fintrack.service.program
  "The command line of the services.

     fintrack orders serve     answers the requests
     fintrack orders migrate   brings the tables to the version of this program
     fintrack version          tells the version

   A program with only one service does not need its name. What is expected to
   go wrong is told in one line, and the exit status tells that it did."
  (:require
   [borba.core.main :as main]
   [borba.core.system :as system]
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.result :as result]
   [fintrack.service.database :as database]
   [fintrack.service.log :as log]
   [fintrack.service.migration :as migration]
   [fintrack.service.report :as report]
   [fintrack.service.settings :as settings]))

(set! *warn-on-reflection* true)

(def ^:private exit-ok 0)
(def ^:private exit-failed 1)
(def ^:private exit-wrong-usage 2)

(def ^:private unlimited-statement-ms
  "How long a step of the tables may take: a day, which is no limit."
  86400000)

(defn- told
  "Writes the lines of a problem where errors go, and returns the exit status."
  [lines status]
  (binding [*out* *err*]
    (run! println lines))
  status)

(defn- failed
  "Tells why a command could not do its work."
  [{:keys [error messages version]}]
  (told (case error
          :invalid-settings messages
          :unfinished       [(str "the version " version " of the tables is not"
                                  " finished: repair it and try again")])
        exit-failed))

;; The commands

(defn- start-log!
  "Starts the log, and returns the function that ends it."
  [{:keys [level destination environment]} version]
  (if destination
    (let [{:keys [report stop]} (report/start {:destination destination
                                               :environment environment
                                               :version     version})]
      (log/configure! {:level level :report report})
      stop)
    (do (log/configure! {:level level})
        (constantly nil))))

(defn- stopping
  "Returns what the process does when it is told to stop: it ends the system,
   and the log after it."
  ^Thread [stop-log]
  (let [^Thread stop-system (main/shutdown-hook)]
    (Thread. ^Runnable (fn []
                         (.run stop-system)
                         (stop-log)))))

(defn- serve
  "Answers the requests until the process is told to stop. It does not return
   unless the service cannot start."
  [service
   version
   environment]
  (let [loaded (settings/check
                (settings/read-config environment (:config service)))]
    (if (railway/left? loaded)
      (failed (railway/unwrap loaded))
      (let [config   (railway/unwrap loaded)
            stop-log (start-log! (:fintrack/log config) version)]
        (try
          (system/start! config)
          (.addShutdownHook (Runtime/getRuntime)
                            (stopping stop-log))
          (log/info "service started" {:service (:name service)
                                       :version version})
          @(promise)
          (catch Exception cause
            (log/error "the service cannot start"
                       {:error (str (ex-message cause)
                                    (some->> (ex-cause cause)
                                             ex-message
                                             (str ": ")))})
            (stop-log)
            exit-failed))))))

(defn- migrate
  "Brings the tables of a service to the version of this program."
  [service
   _version
   environment]
  ;; The result is one line: the log only tells what goes wrong.
  (log/configure! {:level "warning"})
  (let [{:keys [directory steps]}
        (:fintrack/migrations
         (settings/read-config environment (:config service)))

        result
        (result/attempt
         [address (settings/check
                   (settings/setting environment
                                     [:database "DATABASE_URL"]))]
          (let [opened (database/open
                        (assoc address
                               :statement-timeout-ms
                               unlimited-statement-ms))]
            (try
              (migration/migrate! opened directory steps)
              (finally
                (database/close! opened)))))]
    (if (railway/left? result)
      (failed (railway/unwrap result))
      (do (println "the tables are at version" (railway/unwrap result))
          exit-ok))))

(def ^:private commands
  {"serve"   {:run serve :summary "Answer the requests"}
   "migrate" {:run     migrate
              :summary "Bring the tables to the version of this program"}})

;; The command line

(defn- usage
  "Returns the lines that tell how to use a program."
  [services]
  (concat ["FinTrack, a personal finance application"
           ""
           "Usage: fintrack <service> <command>"
           "       fintrack version"
           ""
           "Services:"]
          (map #(format "  %-10s %s" (:name %) (:summary %)) services)
          ["" "Commands:"]
          (map (fn [[command {:keys [summary]}]]
                 (format "  %-10s %s" command summary))
               (sort-by key commands))))

(defn run
  "Runs what the command line asks, and returns the exit status.
   - version: the version of the program
   - services: its services, each one with its :name, its :summary and the
     resource of its :config, or a vector of them, each one over the others
   - arguments: the words of the command line
   - environment: a map from the names of the variables to their values"
  [{:keys [version services]}
   arguments
   environment]
  (let [by-name       (into {} (map (juxt :name identity)) services)
        named?        (contains? by-name (first arguments))
        service       (if named?
                        (by-name (first arguments))
                        (when (= 1 (count services)) (first services)))
        [word & more] (if named? (rest arguments) arguments)
        command       (commands word)]
    (cond
      (= ["version"] arguments)
      (do (println version)
          exit-ok)

      (or (empty? arguments) (= ["help"] arguments) (= ["--help"] arguments))
      (do (println (str/join "\n" (usage services)))
          exit-ok)

      (and service command (empty? more))
      ((:run command) service version environment)

      :else
      (told (usage services) exit-wrong-usage))))

(defn start
  "Runs what the command line asks, and ends the process.
   - program: a program, as `run` takes it
   - arguments: the words of the command line"
  [program
   arguments]
  (let [status (run program arguments (System/getenv))]
    (shutdown-agents)
    (System/exit status)))
