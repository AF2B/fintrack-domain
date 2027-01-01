(ns fintrack.result
  "Steps that may fail, one after the other, over borba.railway: a failure is a
   value, and the first one ends the sequence."
  (:require
   [borba.railway :as railway]))

(defmacro attempt
  "Binds names as `let` does, and stops at the first failure, which is then the
   value of the whole form. A success is bound to what is inside it, and any
   other value to itself. The value of the body is returned as it is.

     (attempt [order (find-order id)
               _     (check-open order)]
       (close order))

   - bindings: a vector of names and expressions, in pairs
   - body: what to do with the names when nothing failed"
  [bindings & body]
  (if (empty? bindings)
    `(do ~@body)
    (let [[binding-form expression & others] bindings]
      `(let [result# ~expression]
         (if (railway/left? result#)
           result#
           (let [~binding-form (if (railway/right? result#)
                                 (railway/unwrap result#)
                                 result#)]
             (attempt ~(vec others) ~@body)))))))

(defn attempt-all
  "Applies a step to each item, in order, and returns what the steps gave as a
   vector, or the first failure.
   - step: a function of an item that may fail
   - items: the items"
  [step items]
  (reduce (fn [done item]
            (let [result (step item)]
              (if (railway/left? result)
                (reduced result)
                (conj done (if (railway/right? result)
                             (railway/unwrap result)
                             result)))))
          []
          items))
