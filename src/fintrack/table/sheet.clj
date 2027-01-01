(ns fintrack.table.sheet
  "The cells of a file, whatever its format, and the limits that a file must
   respect.

   A sheet is {:name text :rows [row] :from-1904? boolean}: the name is empty in
   a text, which has only one sheet, and the days of some old files of Excel for
   Mac are counted from 1904. A row is {:number n :cells [cell]}: a line that
   has some content, with the number that the program that opens the file shows.
   A cell is {:text text :numeric? boolean}: its text has no spaces around it,
   and a number of the file is written with a dot and no thousands. In any other
   cell, the separators depend on who typed them.

   A file that cannot be read is a failure of borba.railway with the :error
   :unreadable (and its :reason), :protected or :too-long."
  (:require
   [borba.railway :as railway]
   [fintrack.text :as text]))

(set! *warn-on-reflection* true)

(def max-rows
  "The most lines of a sheet. It leaves room for decades of entries."
  100000)

(def max-columns
  "The most columns read from a line."
  256)

(def ^:private max-cells
  "The most cells of a file. It stops a small file that expands without end."
  2000000)

(defrecord ^{:doc "The content of a cell."} Cell [text numeric?])

(def empty-cell
  "A cell without content."
  (->Cell "" false))

(defn text-cell
  "Returns a cell that holds a text.
   - content: the text, whose surrounding spaces are left out"
  [content]
  (let [stripped (text/strip content)]
    (if (= "" stripped)
      empty-cell
      (->Cell stripped false))))

(defn number-cell
  "Returns a cell that holds a number.
   - content: the number, written with a dot"
  [content]
  (->Cell content true))

(defn cell-at
  "Returns the cell of a column. One that the line does not have is empty.
   - row: a row of a sheet
   - column: the column, counted from 0"
  [row column]
  (nth (:cells row) column empty-cell))

(defn unreadable
  "Returns the failure of a file that is not a spreadsheet.
   - reason: why, for who looks for a problem"
  [reason]
  (railway/failure :unreadable {:reason reason}))

(def protected
  "The failure of a file that asks for a password."
  (railway/failure :protected))

(def too-long
  "The failure of a file that is longer than the limits allow."
  (railway/failure :too-long))

(def no-sheets
  "A file without any sheet yet, which `open-sheet` and `add-row` fill."
  {:sheets [] :cell-count 0})

(defn open-sheet
  "Starts a sheet, which receives the next lines.
   - builder: what `no-sheets` starts
   - sheet-name: the name of the sheet
   - from-1904?: whether its days are counted from 1904"
  [builder
   sheet-name
   from-1904?]
  (update builder :sheets conj {:name       sheet-name
                                :rows       []
                                :from-1904? from-1904?}))

(defn sheet?
  "Tells whether some sheet was started.
   - builder: what `no-sheets` starts"
  [builder]
  (boolean (seq (:sheets builder))))

(defn- blank?
  [cell]
  (= "" (:text cell)))

(defn- without-end
  "Takes out the blank cells at the end of a line, and the ones beyond the last
   column."
  [cells]
  (loop [size (min max-columns (count cells))]
    (cond
      (zero? size)                     []
      (blank? (nth cells (dec size))) (recur (dec size))
      :else                            (subvec cells 0 size))))

(defn add-row
  "Keeps a line of the last sheet, unless it is blank, and returns the builder,
   or the failure of a file that is too long.
   - builder: what `no-sheets` starts
   - number: the number of the line, from 1
   - cells: its cells, as a vector"
  [builder
   number
   cells]
  (let [kept       (without-end cells)
        position   (dec (count (:sheets builder)))
        cell-count (+ (:cell-count builder) (count kept))]
    (cond
      (or (empty? kept) (neg? position))
      builder

      (or (= max-rows (count (get-in builder [:sheets position :rows])))
          (> cell-count max-cells))
      too-long

      :else
      (-> builder
          (assoc :cell-count cell-count)
          (update-in [:sheets position :rows] conj {:number number
                                                    :cells  kept})))))
