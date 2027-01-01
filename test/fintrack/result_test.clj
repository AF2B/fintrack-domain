(ns fintrack.result-test
  (:require
   [borba.railway :as railway]
   [clojure.test :refer [deftest is]]
   [fintrack.result :as result])
  (:import
   (java.util.concurrent CyclicBarrier TimeUnit)))

(set! *warn-on-reflection* true)

(def ^:private failure (railway/failure :closed))

(deftest the-first-failure-ends-the-steps
  (let [done (atom [])]
    (is (= failure
           (result/attempt [_ (swap! done conj :first)
                            _ failure
                            _ (swap! done conj :third)]
             :finished)))
    (is (= [:first] @done))))

(deftest a-success-is-bound-to-what-is-inside-it
  (is (= 3 (result/attempt [one (railway/right 1)
                            two 2]
             (+ one two)))))

(deftest steps-run-at-the-same-time
  ;; Each step waits for the other one: one after the other, they never end.
  (let [barrier (CyclicBarrier. 2)
        step    (fn [value]
                  (fn []
                    (.await barrier 10 TimeUnit/SECONDS)
                    (railway/right value)))]
    (is (= [:a :b] (result/at-once (step :a) (step :b))))))

(deftest one-of-the-steps-may-fail
  (is (= failure
         (result/at-once (constantly 1)
                         (constantly failure)
                         (constantly 3)))))
