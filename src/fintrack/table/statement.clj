(ns fintrack.table.statement
  "Reads an OFX file, which a bank exports for a financial program: a list of
   transactions between tags, which the first version of the format never
   closes."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.decimal :as decimal]
   [fintrack.result :as result]
   [fintrack.table.entity :as entity]
   [fintrack.table.sheet :as sheet]
   [fintrack.text :as text])
  (:import
   (java.util Locale)))

(set! *warn-on-reflection* true)

(def ^:private letters-before-mark
  "Far above what comes before the mark of the format."
  4096)

(def ^:private start-mark "<stmttrn>")
(def ^:private end-marks ["</stmttrn>" start-mark "</banktranlist>"])
(def ^:private literal-start "<![CDATA[")
(def ^:private literal-end "]]>")

(def ^:private date-length (count "20260410"))
(def ^:private without-name "Sem descrição")

(def ^:private header
  "The columns, named as a person would. The two last ones keep the direction."
  (mapv sheet/text-cell ["Data" "Descrição" "Entrada" "Saída"]))

(def ^:private debit-types
  "The types of a transaction that take money out, by the specification of the
   format."
  #{"DEBIT" "PAYMENT" "CHECK" "ATM" "POS" "CASH" "FEE" "SRVCHG" "DIRECTDEBIT"
    "REPEATPMT"})

(defn- lower-tags
  "Changes only the letters of the tags, and never the size of the text: a
   position in one is the same in the other."
  ^String [^String content]
  (let [letters (.toCharArray content)]
    (dotimes [position (alength letters)]
      (let [letter (aget letters position)]
        (when (<= (int \A) (int letter) (int \Z))
          (aset letters position (char (+ (int letter) 32))))))
    (String. letters)))

(defn statement?
  "Tells whether a text is an OFX file. The root may have attributes.
   - content: the text"
  [content]
  (boolean (re-find #"^(?:(?!<ofx)[\s\S])*+<ofx[> \t\r\n]"
                    (lower-tags (text/at-most content letters-before-mark)))))

(defn- index-of
  "Returns where a mark is from a position, or the end of the text."
  [^String content
   ^String mark
   position]
  (let [found (.indexOf content mark (int position))]
    (if (neg? found)
      (.length content)
      found)))

(defn- count-lines
  [^String content
   start
   end]
  (loop [position (int start)
         found    0]
    (let [line-end (.indexOf content "\n" position)]
      (if (or (neg? line-end) (<= end line-end))
        found
        (recur (inc line-end) (inc found))))))

(defn- transactions
  "Returns the text of each transaction and the line where it starts. Some banks
   forget to end them, so the start of the next one, or the end of the list,
   ends it too."
  [^String content ^String lower]
  (loop [position 0
         line     1
         found    []]
    (let [mark-at (long (index-of lower start-mark position))]
      (if (= mark-at (.length lower))
        found
        (let [start (+ mark-at (count start-mark))
              end   (long (apply min (map #(index-of lower % start)
                                          end-marks)))
              here  (+ line (long (count-lines lower position mark-at)))]
          (recur end
                 (+ here (long (count-lines lower mark-at end)))
                 (conj found {:line  here
                              :body  (subs content start end)
                              :lower (subs lower start end)})))))))

(defn- literal-in
  "Returns the text of a literal section of XML, or nil."
  [value]
  (when-let [literal (text/without-prefix (text/strip value) literal-start)]
    (text/strip (subs literal 0 (index-of literal literal-end 0)))))

(defn- tag-value
  "Returns what comes after a tag, up to the next one or the end of the line."
  [{:keys [^String body ^String lower]} tag]
  (let [mark  (str "<" tag ">")
        found (index-of lower mark 0)
        value (subs body (min (count body) (+ found (count mark))))]
    (or (literal-in value)
        (text/strip (entity/decode (re-find #"^[^<\r\n]*" value))))))

(defn- name-in
  "Joins the name and the note of a transaction, unless one repeats the other."
  [transaction]
  (let [payee  (tag-value transaction "name")
        memo   (tag-value transaction "memo")
        joined (cond
                 (str/includes? memo payee) memo
                 (str/includes? payee memo) payee
                 :else                      (str payee " " memo))]
    (if (= "" joined) without-name joined)))

(defn- amount-in
  "Writes the amount with a dot, since some banks use the comma. The format has
   no thousands, but some banks write them: with both separators, the last one
   is of the cents."
  [written]
  (let [^String joined (str/replace written #"\p{Z}|\s" "") ; "- 10.00"
        last-dot       (.lastIndexOf joined ".")
        last-comma     (.lastIndexOf joined ",")
        amount         (if (and (<= 0 last-dot) (<= 0 last-comma))
                         (-> joined
                             (str/replace (if (< last-dot last-comma) "." ",")
                                          "")
                             (str/replace "," "."))
                         (str/replace-first joined "," "."))]
    (if (decimal/parse amount)
      amount
      (sheet/unreadable "a transaction without an amount"))))

(defn- negative-amount?
  [lower]
  (boolean (re-find #"<trnamt>\s*-" lower)))

(defn- cells-of
  "Returns the cells of a transaction. What goes out is negative, as the format
   asks; in a file where no amount has a sign, the type of the transaction tells
   it."
  [transaction signed?]
  (result/attempt [amount (amount-in (tag-value transaction "trnamt"))]
    (let [trn-type (.toUpperCase ^String (tag-value transaction "trntype")
                                 Locale/ROOT)
          expense? (or (str/starts-with? amount "-")
                       (and (not signed?) (debit-types trn-type)))
          quantity (sheet/number-cell (str/replace amount #"^[+-]+" ""))]
      (into [(sheet/text-cell (text/at-most (tag-value transaction "dtposted")
                                            date-length))
             (sheet/text-cell (name-in transaction))]
            (if expense?
              [sheet/empty-cell quantity]
              [quantity sheet/empty-cell])))))

(defn read-sheets
  "Returns the transactions as the sheet that a person could have written, in a
   vector, or a failure.
   - content: the text of the file"
  [content]
  (let [lower   (lower-tags content)
        signed? (negative-amount? lower)
        start   (sheet/add-row (sheet/open-sheet sheet/no-sheets "" false)
                               1
                               header)
        filled  (reduce
                 (fn [{:keys [builder last-line]} transaction]
                   ;; Some files have everything in one line.
                   (let [line  (max (:line transaction) (inc last-line))
                         added (result/attempt
                                [cells   (cells-of transaction signed?)
                                 builder (sheet/add-row builder line cells)]
                                 {:builder builder :last-line line})]
                     (if (railway/left? added)
                       (reduced added)
                       added)))
                 {:builder start :last-line 1}
                 (transactions content lower))]
    (result/attempt [done filled]
      (get-in done [:builder :sheets]))))
