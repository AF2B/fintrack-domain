(ns fintrack.table.header
  "Finds what each column of a sheet is for by its name, wherever the program
   that wrote the file put it.

   A header is the line that names the columns and the ones that follow it. The
   names that a column may have are a vector of texts as
   fintrack.table.name/fold writes them: when a sheet has two of them, the first
   one of the vector wins."
  (:require
   [clojure.string :as str]
   [fintrack.table.name :as table-name]
   [fintrack.table.sheet :as sheet]))

(def ^:private max-lines-before
  "How many lines may come before the header: banks write the name, the account
   and the period there."
  40)

(def ^:private dollars "US$")

(defn- positions-of
  "Returns where each name is. When two columns have the same name, the first
   one is used. A column in dollars, which some cards write next to the one in
   reais, has no name here."
  [row]
  (reduce (fn [positions [place cell]]
            (let [column-name (if (str/includes? (:text cell) dollars)
                                ""
                                (table-name/fold (:text cell)))]
              (if (contains? positions column-name)
                positions
                (assoc positions column-name place))))
          {}
          (map-indexed vector (:cells row))))

(defn position
  "Returns where a column is, counted from 0, or nil when the sheet does not
   have it.
   - header: a header of a sheet
   - names: the names that the column may have"
  [header names]
  (some (:positions header) names))

(defn column?
  "Tells whether the sheet has a column.
   - header: a header of a sheet
   - names: the names that the column may have"
  [header names]
  (some? (position header names)))

(defn find-header
  "Returns the first line that names what is wanted, as a map of :titles, its
   row, :rows-below and :positions, or nil when the sheet is about something
   else.
   - wanted?: a function of a header
   - table: a sheet"
  [wanted? table]
  (let [rows (:rows table)]
    (->> (range (min max-lines-before (count rows)))
         (map (fn [index]
                {:titles     (nth rows index)
                 :rows-below (subvec rows (inc index))
                 :positions  (positions-of (nth rows index))}))
         (filter wanted?)
         first)))

(defn cell-of
  "Returns the cell of a line in a column. It is empty when the sheet has no
   such column.
   - header: a header of a sheet
   - names: the names that the column may have
   - row: the line"
  [header
   names
   row]
  (if-let [place (position header names)]
    (sheet/cell-at row place)
    sheet/empty-cell))

(defn title-of
  "Returns the name of a column as the file writes it, or nil.
   - header: a header of a sheet
   - names: the names that the column may have"
  [header names]
  (when-let [place (position header names)]
    (:text (sheet/cell-at (:titles header) place))))
