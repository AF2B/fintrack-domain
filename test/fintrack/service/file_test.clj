(ns fintrack.service.file-test
  (:require
   [clojure.test :refer [are deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.service.file :as file]
   [fintrack.service.testing :as testing]))

(set! *warn-on-reflection* true)

(def ^:private tries 200)

(defn- disposition
  [file-name purpose]
  (get-in (file/response {:file-name  file-name
                          :media-type file/pdf
                          :purpose    purpose
                          :content    "x"})
          [:headers "Content-Disposition"]))

(deftest the-name-of-a-file-is-safe-in-its-header
  (is (= "inline; filename=\"a b.pdf\"" (disposition "a b.pdf" :show)))
  (are [file-name header] (= header (disposition file-name :download))
    "relatório.pdf"
    (str "attachment; filename=\"relat_rio.pdf\";"
         " filename*=UTF-8''relat%C3%B3rio.pdf")

    "a\"\r\n*.pdf"
    "attachment; filename=\"a___*.pdf\"; filename*=UTF-8''a%22%0D%0A%2A.pdf"))

(check/defspec every-file-of-a-form-comes-back tries
  (prop/for-all [files (gen/vector
                        (gen/tuple (gen/fmap #(str % ".csv")
                                             gen/string-alphanumeric)
                                   gen/bytes)
                        0
                        5)]
    (let [{:keys [body media-type]} (testing/form files)]
      (= (map (fn [[file-name content]] [file-name (vec content)]) files)
         (map (juxt :file-name (comp vec :content))
              (file/uploaded media-type body))))))

(check/defspec a-broken-form-never-crashes tries
  (prop/for-all [noise (gen/vector (gen/elements ["--limit" "\r\n" "\r\n\r\n"
                                                  "--" "a" "name=\"files\""
                                                  "Content-Disposition: x;"])
                                   0
                                   12)]
    (let [body (.getBytes ^String (apply str noise) "UTF-8")]
      (or (nil? (file/uploaded "multipart/form-data; boundary=limit" body))
          (vector? (file/uploaded "multipart/form-data; boundary=limit"
                                  body))))))
