(ns fintrack.table.old-workbook
  "Reads the .xls files of Excel 97 to 2003. The names of the records are the
   ones of [MS-XLS], the public specification of Microsoft."
  (:require
   [borba.railway :as railway]
   [fintrack.decimal :as decimal]
   [fintrack.result :as result]
   [fintrack.table.binary :as binary]
   [fintrack.table.compound :as compound]
   [fintrack.table.old-text :as old-text]
   [fintrack.table.sheet :as sheet]))

(set! *warn-on-reflection* true)

(def ^:private kinds
  "The records that matter here."
  {0x0809 :beginning-of-file
   0x000A :end-of-file
   0x0022 :date-1904
   0x002F :file-pass
   0x0085 :bound-sheet
   0x00FC :shared-strings
   0x003C :continue
   0x00FD :label-shared
   0x0204 :label
   0x0203 :number
   0x027E :compressed
   0x00BD :many-compressed
   0x0006 :formula
   0x0207 :formula-text
   ;; The text that alike formulas share.
   0x04BC :shared-formula
   0x0221 :shared-formula
   0x0236 :shared-formula})

(def ^:private excel-97 0x0600)

(def ^:private record-header-size 4)
(def ^:private sheet-header-size 6)

(def ^:private cell-header-size
  "Line, column and format."
  6)

(def ^:private not-a-number 0xFFFF)
(def ^:private text-result 0)

(def ^:private hundredths-flag 0)
(def ^:private integer-flag 1)

(defn- records-from
  "Returns the records from a position to the end of a stream."
  [^bytes stream position]
  (lazy-seq
   (let [start (+ position record-header-size)
         size  (binary/word16-at stream (+ position 2))
         end   (+ start size)]
     (when (<= end (alength stream))
       (cons {:kind (kinds (binary/word16-at stream position) :other)
              :body (binary/slice stream start size)}
             (records-from stream end))))))

(defn- workbook-stream
  [streams]
  (let [by-name (into {} (map (juxt :name :content)) streams)]
    (cond
      ;; A new file, with a password.
      (contains? by-name "EncryptedPackage") sheet/protected
      (contains? by-name "Workbook")         (by-name "Workbook")
      :else                                  (sheet/unreadable
                                              "no workbook inside"))))

(defn- add-listed
  "Keeps a visible sheet of cells: there are also charts and macros."
  [workbook ^bytes body]
  (if (or (< (alength body) sheet-header-size)
          (not (zero? (binary/byte-at body 4)))
          (not (zero? (binary/byte-at body 5))))
    workbook
    (update workbook
            :sheets
            conj
            {:name     (old-text/short-text
                        (binary/slice body sheet-header-size (alength body)))
             :position (binary/word32-at body 0)})))

(defn- read-globals
  "Reads what the sheets share."
  [records]
  (let [start (first records)]
    (if (and (= :beginning-of-file (:kind start))
             (= excel-97 (binary/word16-at (:body start) 0)))
      (loop [[{:keys [kind body]} & others] (rest records)
             workbook                       {:sheets     []
                                             :strings    []
                                             :from-1904? false}]
        (case kind
          (nil :end-of-file)
          workbook

          :file-pass
          sheet/protected

          :date-1904
          (recur others (assoc workbook
                               :from-1904? (= 1 (binary/word16-at body 0))))

          :bound-sheet
          (recur others (add-listed workbook body))

          :shared-strings
          (let [[more after] (split-with #(= :continue (:kind %)) others)]
            (recur after
                   (assoc workbook
                          :strings
                          (old-text/many (into [body] (map :body) more)))))

          (recur others workbook)))
      (sheet/unreadable "older than Excel 97"))))

(defn- number-cell
  [number]
  (if (Double/isFinite number)
    (sheet/number-cell (decimal/render (BigDecimal. (Double/toString number))))
    sheet/empty-cell))

(defn- expand
  "Returns the number that a cell keeps in 32 bits: 30 of them, and two flags."
  [^bytes content offset]
  (let [compressed (binary/word32-at content offset)
        number     (if (bit-test compressed integer-flag)
                     (double (bit-shift-right
                              (binary/signed32-at content offset)
                              2))
                     (Double/longBitsToDouble
                      (bit-shift-left (bit-and compressed (bit-not 3)) 32)))]
    (if (bit-test compressed hundredths-flag)
      (/ number 100.0)
      number)))

(defn- many-compressed
  "Returns the numbers of a record with many: a format and a number each,
   between the position of the first one and the column of the last."
  [^bytes body]
  (map #(number-cell (expand body (+ 2 %)))
       (range 4 (- (alength body) 7) 6)))

(defn- formula-result
  "Returns the result of a formula, or nil. A text comes in the next record that
   is not of a formula."
  [^bytes body others]
  (cond
    (not= not-a-number (binary/word16-at body (+ cell-header-size 6)))
    (number-cell (binary/double-at body cell-header-size))

    (not= text-result (binary/byte-at body cell-header-size))
    nil

    :else
    (let [following (if (= :shared-formula (:kind (first others)))
                      (second others)
                      (first others))]
      (when (= :formula-text (:kind following))
        (sheet/text-cell (old-text/one (:body following)))))))

(defn- cells-in
  "Returns the cells of a record, from its column on. The other records are
   formats, errors and everything else that a sheet has."
  [strings
   {:keys [kind ^bytes body]}
   others]
  (when (<= cell-header-size (alength body))
    (case kind
      :label-shared    (when-let [written (get strings
                                               (binary/word32-at
                                                body
                                                cell-header-size))]
                         [(sheet/text-cell written)])
      :label           [(sheet/text-cell
                         (old-text/one (binary/slice body
                                                     cell-header-size
                                                     (alength body))))]
      :number          [(number-cell (binary/double-at body cell-header-size))]
      :compressed      [(number-cell (expand body cell-header-size))]
      :many-compressed (many-compressed body)
      :formula         (some-> (formula-result body others) vector)
      nil)))

(defn- place-cells
  "Adds cells to a grid, by line and by column. They come line by line in most
   files, but nothing requires it. The first one of a place stays."
  [grid
   ^bytes body
   cells]
  (let [line   (binary/word16-at body 0)
        column (binary/word16-at body 2)]
    (reduce (fn [current [position cell]]
              (if (or (<= sheet/max-columns position)
                      (get-in current [line position]))
                current
                (assoc-in current [line position] cell)))
            grid
            (map vector (iterate inc column) cells))))

(defn- grid-of
  "Returns the cells of a sheet, up to its end. A chart inside it has a start
   and an end of its own."
  [strings records]
  (loop [[record & others] records
         depth             0
         grid              (sorted-map)]
    (case (:kind record)
      nil                grid
      :beginning-of-file (recur others (inc depth) grid)
      :end-of-file       (if (<= depth 1)
                           grid
                           (recur others (dec depth) grid))
      (recur others
             depth
             (if (= 1 depth)
               (place-cells grid
                            (:body record)
                            (cells-in strings record others))
               grid)))))

(defn- row-of
  "Returns the cells of a line, with the blank ones between them."
  [cells]
  (mapv #(get cells % sheet/empty-cell)
        (range (inc (apply max (keys cells))))))

(defn- add-sheet
  [builder
   ^bytes stream
   {:keys [strings from-1904?]}
   listed]
  (if (< (alength stream) (:position listed))
    (sheet/unreadable "a sheet out of the file")
    (reduce (fn [current [line cells]]
              (let [added (sheet/add-row current (inc line) (row-of cells))]
                (if (railway/left? added)
                  (reduced added)
                  added)))
            (sheet/open-sheet builder (:name listed) from-1904?)
            (grid-of strings (records-from stream (:position listed))))))

(defn read-sheets
  "Returns the visible sheets of a file, or a failure.
   - content: the whole file, a byte array"
  [content]
  (result/attempt [stream   (workbook-stream (compound/streams content))
                   workbook (read-globals (records-from stream 0))
                   builder  (reduce (fn [current listed]
                                      (let [added (add-sheet current
                                                             stream
                                                             workbook
                                                             listed)]
                                        (if (railway/left? added)
                                          (reduced added)
                                          added)))
                                    sheet/no-sheets
                                    (:sheets workbook))]
    (:sheets builder)))
