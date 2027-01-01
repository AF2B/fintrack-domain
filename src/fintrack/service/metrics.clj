(ns fintrack.service.metrics
  "The metrics of a service, in the text format of Prometheus. The duration of
   the requests is a histogram: its count gives the rate and the errors, and its
   buckets give the percentiles."
  (:require
   [clojure.string :as str])
  (:import
   (java.lang.management GarbageCollectorMXBean ManagementFactory)
   (java.util.concurrent ConcurrentHashMap)
   (java.util.concurrent.atomic DoubleAdder LongAdder)
   (java.util.function Function)))

(set! *warn-on-reflection* true)

(def media-type
  "The media type of the text."
  "text/plain; version=0.0.4")

(def ^:private buckets
  "The durations that are counted, in seconds: the usual ones of Prometheus."
  [0.005 0.01 0.025 0.05 0.1 0.25 0.5 1.0 2.5 5.0 10.0])

(def ^:private duration-name "http_request_duration_seconds")
(def ^:private milliseconds-per-second 1000.0)

(defrecord ^:private Series [counts ^LongAdder total ^DoubleAdder sum])

(defn- series
  []
  (->Series (into [] (repeatedly (count buckets) #(LongAdder.)))
            (LongAdder.)
            (DoubleAdder.)))

(def ^:private ^Function new-series
  (reify Function
    (apply [_ _] (series))))

(defn create
  "Returns a place for the metrics of a service, which starts empty."
  []
  (ConcurrentHashMap.))

(defn observe!
  "Counts a request.
   - metrics: the place
   - route: the pattern of its route, such as GET /orders/{id}
   - status: the HTTP status of the answer
   - seconds: how long it took"
  [^ConcurrentHashMap metrics
   route
   status
   seconds]
  (let [found (.computeIfAbsent metrics [route status] new-series)]
    (dorun (map (fn [limit ^LongAdder counter]
                  (when (<= (double seconds) (double limit))
                    (.increment counter)))
                buckets
                (:counts found)))
    (.increment ^LongAdder (:total found))
    (.add ^DoubleAdder (:sum found) (double seconds))))

(defn- escaped
  [label]
  (str/escape label {\\ "\\\\" \" "\\\"" \newline "\\n"}))

(defn- duration-lines
  [[[route status] {:keys [counts ^LongAdder total ^DoubleAdder sum]}]]
  (let [labels (str "route=\"" (escaped route) "\",status=\"" status "\"")]
    (concat
     (map (fn [limit ^LongAdder counter]
            (str duration-name "_bucket{" labels ",le=\"" limit "\"} "
                 (.sum counter)))
          buckets
          counts)
     [(str duration-name "_bucket{" labels ",le=\"+Inf\"} " (.sum total))
      (str duration-name "_sum{" labels "} " (.sum sum))
      (str duration-name "_count{" labels "} " (.sum total))])))

(defn- metric
  [metric-name
   kind
   help
   lines]
  (concat [(str "# HELP " metric-name " " help)
           (str "# TYPE " metric-name " " kind)]
          lines))

(defn- runtime-lines
  "Returns what the virtual machine tells about itself."
  []
  (let [heap       (.getHeapMemoryUsage (ManagementFactory/getMemoryMXBean))
        collectors (ManagementFactory/getGarbageCollectorMXBeans)
        paused-ms  (transduce (map #(.getCollectionTime
                                     ^GarbageCollectorMXBean %))
                              +
                              collectors)]
    (concat
     (metric "jvm_heap_used_bytes" "gauge" "Memory of the heap in use."
             [(str "jvm_heap_used_bytes " (.getUsed heap))])
     (metric "jvm_heap_committed_bytes" "gauge" "Memory given to the heap."
             [(str "jvm_heap_committed_bytes " (.getCommitted heap))])
     (metric "jvm_gc_seconds_total" "counter"
             "Time spent collecting the memory that nobody uses."
             [(str "jvm_gc_seconds_total "
                   (/ paused-ms milliseconds-per-second))])
     (metric "jvm_threads" "gauge" "Threads of the platform that are alive."
             [(str "jvm_threads "
                   (.getThreadCount (ManagementFactory/getThreadMXBean)))]))))

(defn text
  "Returns every metric in the format of Prometheus.
   - metrics: the place"
  [metrics]
  (str (str/join "\n"
                 (concat
                  (metric duration-name
                          "histogram"
                          (str "Duration of the HTTP requests; its count gives"
                               " rate and errors.")
                          (mapcat duration-lines
                                  (sort-by key (into {} metrics))))
                  (runtime-lines)))
       "\n"))
