(ns fintrack.service.orders
  "The handlers of a service that only the tests know."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.file :as file]
   [fintrack.service.http :as http]
   [fintrack.service.problem :as problem]))

(set! *warn-on-reflection* true)

(def ^:private upload-limit (* 2 1024 1024))
(def ^:private import-limit (* 1024 1024))
(def ^:private longer-than-the-limit-ms 5000)

(defmethod registry/handler :order/find
  [_ _components]
  (http/owned
   (fn [request]
     (result/attempt [_id (http/path request :id fields/identifier)]
       (problem/refuse problem/not-found)))))

(defmethod registry/handler :order/recent
  [_ _components]
  (http/owned
   (fn [request]
     (result/attempt [{:keys [size]} (http/query
                                      request
                                      {:size (fields/required
                                              fields/whole-text)})]
       (http/ok size)))))

(defmethod registry/handler :order/create
  [_ _components]
  (http/owned
   (fn [request]
     (result/attempt [_key    (http/request-key request)
                      numbers (http/body request (fields/many fields/integer))]
       (if (empty? numbers)
         (problem/invalid-lines (repeat 200 {:file   "a.csv"
                                             :line   2
                                             :column "Valor"}))
         (http/created (reduce + numbers)))))))

(defmethod registry/handler-body :file/upload
  [_]
  {:kind :bytes :max-body-bytes upload-limit})

(defmethod registry/handler :file/upload
  [_ _components]
  (http/owned
   (fn [{:keys [body-bytes]}]
     (http/ok (alength ^bytes body-bytes)))))

(defmethod registry/handler-body :file/import
  [_]
  {:kind :bytes :max-body-bytes import-limit})

(defmethod registry/handler :file/import
  [_ _components]
  (http/owned
   (fn [request]
     (result/attempt [files (http/files request)]
       (http/ok (mapv (fn [{:keys [file-name content]}]
                        [file-name (alength ^bytes content)])
                      files))))))

(defmethod registry/handler :order/search
  [_ _components]
  (http/open
   (fn [request]
     (result/attempt [wanted (http/query
                              request
                              {:limit (fields/optional fields/whole-text)})]
       (http/ok wanted)))))

(defmethod registry/handler :order/break
  [_ _components]
  (http/open
   (fn [_request]
     (throw (ex-info "the password is s3cret" {})))))

(defmethod registry/handler :order/wait
  [_ _components]
  (http/open
   (fn [_request]
     (Thread/sleep (long longer-than-the-limit-ms))
     (file/response {:file-name  "late.txt"
                     :media-type "text/plain"
                     :purpose    :show
                     :content    "late"}))))
