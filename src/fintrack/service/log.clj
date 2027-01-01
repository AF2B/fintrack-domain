(ns fintrack.service.log
  "The log of a service: one JSON object in each line of the standard output,
   with the moment, the level, the message and the fields that explain it.

   A message is a text that never changes. What changes is a field, and no
   field has the data of a person: only identifiers."
  (:require
   [clojure.string :as str]
   [fintrack.service.json :as json])
  (:import
   (ch.qos.logback.classic Level Logger LoggerContext)
   (ch.qos.logback.classic.spi ILoggingEvent IThrowableProxy
                               StackTraceElementProxy)
   (ch.qos.logback.core Appender AppenderBase)
   (java.io OutputStream)
   (java.time Instant)
   (org.slf4j LoggerFactory)
   (org.slf4j.event KeyValuePair)
   (org.slf4j.spi LoggingEventBuilder)))

(set! *warn-on-reflection* true)

(def ^:private own-logger "fintrack")

(def ^:private told-frames
  "How many places of the code a failure tells."
  12)

(def ^:private level-names
  {Level/DEBUG "debug" Level/INFO "info" Level/WARN "warning"
   Level/ERROR "error"})

(def ^:private level-of
  (into {} (map (fn [[level level-name]] [level-name level])) level-names))

(def ^:private quiet-loggers
  "Who tells less than the rest. The requests are told by
   fintrack.service.http, with their route and never with their address."
  {"borba.handlers.interceptors" Level/WARN
   "org.eclipse.jetty"           Level/WARN
   "io.pedestal"                 Level/WARN
   "com.zaxxer.hikari"           Level/WARN})

;; Writing

(defn- write!
  [^LoggingEventBuilder builder
   message
   fields]
  (.log ^LoggingEventBuilder
   (reduce-kv (fn [^LoggingEventBuilder current field value]
                (.addKeyValue current
                              ^String (json/field-name field)
                              ^Object value))
              builder
              fields)
        ^String message))

(defn debug
  "Tells something that only helps who writes the service.
   - message: a text that never changes
   - fields: a map of what changes"
  [message
   fields]
  (write! (.atDebug (LoggerFactory/getLogger ^String own-logger))
          message
          fields))

(defn info
  "Tells something that is expected.
   - message: a text that never changes
   - fields: a map of what changes"
  [message
   fields]
  (write! (.atInfo (LoggerFactory/getLogger ^String own-logger))
          message
          fields))

(defn warning
  "Tells something that is not expected, and that the service endures.
   - message: a text that never changes
   - fields: a map of what changes"
  [message
   fields]
  (write! (.atWarn (LoggerFactory/getLogger ^String own-logger))
          message
          fields))

(defn error
  "Tells something that somebody must look at.
   - message: a text that never changes
   - fields: a map of what changes, with the :error"
  [message
   fields]
  (write! (.atError (LoggerFactory/getLogger ^String own-logger))
          message
          fields))

;; Reading an event

(defn- failure-fields
  "Returns what a line tells about an exception: its chain of causes, and where
   the first one happened."
  [^IThrowableProxy failure]
  (let [causes (take-while some? (iterate #(.getCause ^IThrowableProxy %)
                                          failure))]
    {:error (str/join "; caused by "
                      (map (fn [^IThrowableProxy cause]
                             (str (.getClassName cause)
                                  ": "
                                  (.getMessage cause)))
                           causes))
     :stack (into []
                  (comp (take told-frames)
                        (map #(.getSTEAsString ^StackTraceElementProxy %)))
                  (.getStackTraceElementProxyArray failure))}))

(defn event->line
  "Returns what a line of the log tells, as data.
   - event: an event of Logback"
  [^ILoggingEvent event]
  (let [failure (.getThrowableProxy event)
        logger  (.getLoggerName event)]
    (cond-> (into {:time  (Instant/ofEpochMilli (.getTimeStamp event))
                   :level (level-names (.getLevel event))
                   :msg   (.getFormattedMessage event)}
                  (map (fn [^KeyValuePair pair]
                         [(keyword (.-key pair)) (.-value pair)]))
                  (.getKeyValuePairs event))
      (not= own-logger logger) (assoc :logger logger)
      failure                  (merge (failure-fields failure)))))

(defn- appender
  "Returns an appender that gives each line to a function."
  ^Appender [receive]
  (proxy [AppenderBase] []
    (append [event]
      (receive (event->line event)))))

(defn- writer
  "Returns the function that writes lines to a stream. Each one goes at once:
   what a program said before it broke is what matters the most."
  [^OutputStream stream]
  (fn [line]
    (let [content (json/write line)]
      (locking stream
        (.write stream content)
        (.write stream (int \newline))
        (.flush stream)))))

(defn configure!
  "Sends the log of the whole process to a stream.
   - level: the least level that is told, one of `settings/levels`
   - stream: where the lines go (default: the standard output)
   - report: a function that also receives each line (optional)"
  [{:keys [level stream report]
    :or   {stream System/out}}]
  (let [context (LoggerFactory/getILoggerFactory)
        root    (.getLogger ^LoggerContext context Logger/ROOT_LOGGER_NAME)
        write   (writer stream)
        target  (appender (fn [line]
                            (write line)
                            (when report
                              (report line))))]
    (.reset ^LoggerContext context)
    (.setContext target context)
    (.start target)
    (.setLevel root (level-of level))
    (.addAppender root target)
    (doseq [[logger-name least] quiet-loggers]
      (.setLevel (.getLogger ^LoggerContext context ^String logger-name)
                 least))))
