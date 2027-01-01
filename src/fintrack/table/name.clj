(ns fintrack.table.name
  "Compares the names that people give to columns, sheets and categories."
  (:require
   [fintrack.text :as text])
  (:import
   (java.text Normalizer Normalizer$Form)))

(set! *warn-on-reflection* true)

(defn- mark?
  "Tells whether a letter is only the accent of the one before it."
  [letter]
  (= Character/NON_SPACING_MARK (Character/getType (char letter))))

(defn fold
  "Reduces a name to what matters to compare it: \"Valor (R$)\", \"valor\" and
   \"VALOR:\" are all \"valor\", and \"Descrição\" is \"descricao\". What is in
   parentheses is left out.
   - written: the name as somebody wrote it"
  [written]
  (let [^String letters (Normalizer/normalize written Normalizer$Form/NFD)
        size            (.length letters)
        folded          (StringBuilder. size)]
    (loop [position 0
           depth    0]
      (when (< position size)
        (let [letter (.charAt letters position)
              after  (inc position)]
          (cond
            (= \( letter)
            (recur after (inc depth))

            (and (= \) letter) (pos? depth))
            (recur after (dec depth))

            (or (pos? depth) (mark? letter))
            (recur after depth)

            :else
            (do (.append folded (if (Character/isLetterOrDigit letter)
                                  (Character/toLowerCase letter)
                                  \space))
                (recur after depth))))))
    (text/squeeze (str folded))))
