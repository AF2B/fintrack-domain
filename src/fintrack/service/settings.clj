(ns fintrack.service.settings
  "Settings that come from the environment, checked when the program starts.

   A configuration names a setting with a tag, where the value goes:

     {:server/http {:host #setting [:host \"LISTEN_ADDRESS\" \":8081\"]
                    :port #setting [:port \"LISTEN_ADDRESS\" \":8081\"]}}

   It has the kind of the value, the name of the variable and, when the setting
   may be absent, the usual value. Every problem is told together, and never
   with the value: it may be a secret."
  (:require
   [aero.core :as aero]
   [borba.railway :as railway]
   [clojure.java.io :as io]
   [clojure.string :as str]
   ;; It brings the readers of the tags of Integrant.
   [integrant.core])
  (:import
   (java.net URI URISyntaxException URLDecoder)
   (java.nio.charset StandardCharsets)
   (java.time DateTimeException ZoneId)))

(set! *warn-on-reflection* true)

(def ^:private max-port 65535)
(def ^:private usual-database-port 5432)

(defrecord ^{:doc "What is wrong with a setting."} Problem [message])

(def levels
  "How much the log tells, from the most to the least."
  ["debug" "info" "warning" "error"])

(defn- address-parts
  "Splits an address such as 127.0.0.1:8080. Without a host it is every one."
  [written]
  (when-let [[_ host port] (re-matches #"([^:]*):([0-9]{1,5})" written)]
    (let [port (parse-long port)]
      (when (<= port max-port)
        {:host (if (= "" host) "0.0.0.0" host)
         :port port}))))

(defn- uri
  "Returns an address when it has a host and one of the schemes."
  ^URI [schemes written]
  (try
    (let [address (URI. ^String written)]
      (when (and (contains? schemes (.getScheme address))
                 (.getHost address))
        address))
    (catch URISyntaxException _
      nil)))

(defn- service-address
  [written]
  (when (uri #{"http" "https"} written)
    (str/replace written #"/+$" "")))

(defn- report-address
  "Reads the address that Sentry gives to a project: its key is the user, and
   its number is the path."
  [written]
  (when-let [address (uri #{"http" "https"} written)]
    (let [[_ project] (re-matches #"/([0-9]+)" (str (.getPath address)))
          public-key  (.getUserInfo address)]
      (when (and project public-key)
        {:url (str (.getScheme address) "://" (.getHost address)
                   (when (pos? (.getPort address))
                     (str ":" (.getPort address)))
                   "/api/" project "/envelope/")
         :key public-key}))))

(defn- decoded
  [^String written]
  (URLDecoder/decode (str/replace written "+" "%2B") StandardCharsets/UTF_8))

(defn- database-address
  "Reads the address of a database as the options of its pool. An error of the
   database never tells the values of a line."
  [written]
  (when-let [address (uri #{"postgres" "postgresql"} written)]
    (let [[username password] (some-> (.getRawUserInfo address)
                                      (str/split #":" 2))
          query               (.getRawQuery address)
          port                (.getPort address)]
      {:jdbc-url (str "jdbc:postgresql://" (.getHost address)
                      ":" (if (pos? port) port usual-database-port)
                      (.getRawPath address)
                      "?logServerErrorDetail=false"
                      (when query (str "&" query)))
       :username (some-> username decoded)
       :password (some-> password decoded)})))

(defn- zone
  [written]
  (try
    (ZoneId/of written)
    (catch DateTimeException _
      nil)))

(def ^:private kinds
  "How each kind of setting is read, and what a good one looks like."
  (let [address "an address such as 127.0.0.1:8080"]
    {:text     {:parse identity :expected "a text"}
     :host     {:parse (comp :host address-parts) :expected address}
     :port     {:parse (comp :port address-parts) :expected address}
     :level    {:parse    (set levels)
                :expected "one of debug, info, warning and error"}
     :report   {:parse report-address :expected "an address of Sentry"}
     :zone     {:parse    zone
                :expected "a time zone such as America/Sao_Paulo"}
     :service  {:parse    service-address
                :expected "an address such as http://ledger:8081"}
     :database {:parse database-address
                :expected
                (str "an address such as"
                     " postgres://user:password@host:5432/name")}}))

(defn setting
  "Returns the value of a setting, or the problem that it has. An empty
   variable is the same as an absent one.
   - environment: a map from the names of the variables to their values
   - kind: one of :text, :host, :port, :level, :report, :zone, :service and
     :database
   - variable: the name of the variable
   - usual: for one that may be absent, the value that it has then, written as
     the environment would have it"
  [environment
   [kind variable & usual]]
  (let [{:keys [parse expected]} (kinds kind)
        written (or (not-empty (get environment variable)) (first usual))]
    (cond
      (some? written) (or (parse written)
                          (->Problem (str variable " must be " expected)))
      (seq usual)     nil
      :else           (->Problem (str variable " is not set")))))

(defmethod aero/reader 'setting
  [{:keys [environment]} _tag description]
  (setting environment description))

(defn- problem?
  [value]
  (instance? Problem value))

(defn check
  "Returns a configuration, or the failure with every problem of its settings.
   - config: any data, where a setting that is wrong has left its problem"
  [config]
  (let [messages (->> (tree-seq #(and (coll? %) (not (problem? %))) seq config)
                      (filter problem?)
                      (map :message)
                      (into (sorted-set)))]
    (if (seq messages)
      (railway/failure :invalid-settings {:messages (vec messages)})
      (railway/right config))))

(defn- joined
  "Joins two configurations: maps are merged, vectors are one after the other,
   and any other value of the second one wins."
  [base
   override]
  (cond
    (and (map? base) (map? override))       (merge-with joined base override)
    (and (vector? base) (vector? override)) (into base override)
    :else                                   override))

(def ^:private base
  "The configuration that every service has."
  "fintrack/service/base.edn")

(defn read-config
  "Reads the configuration of a service, over the one that every service has. A
   setting that is wrong leaves its problem there: see `check`.
   - environment: a map from the names of the variables to their values
   - source: the name of the resource, such as fintrack/orders/config.edn, or a
     vector of them, where each one goes over the ones before"
  [environment
   source]
  (transduce (map #(aero/read-config (io/resource %)
                                     {:environment environment}))
             (completing joined)
             {}
             (cons base (if (vector? source) source [source]))))
