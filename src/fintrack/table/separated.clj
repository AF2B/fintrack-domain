(ns fintrack.table.separated
  "Reads lines whose cells are divided by a separator, such as the files .csv."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.table.sheet :as sheet]
   [fintrack.text :as text]))

(set! *warn-on-reflection* true)

(def ^:private separators
  "The separators that people use, the most likely in Brazil first."
  [\; \, \tab \|])

(def ^:private max-quoted-length
  "The most letters of a cell with quotes, above what Excel holds in one cell."
  (* 64 1024))

(def ^:private max-loose-quotes
  "The most quotes that are not doubled in one cell, far above what a person
   writes. Both limits stop a broken file that would make every quote look ahead
   until the end."
  64)

(def ^:private sampled-lines
  "Enough to pass the lines that a bank puts before the table."
  50)

(def ^:private sampled-letters (* 256 1024))

(defn- with-line-ends
  "Ends each line with a line feed. The old Mac ends a line with a return only."
  [content]
  (if (str/includes? content "\n")
    (str/replace content "\r\n" "\n")
    (str/replace content "\r" "\n")))

(defn- line-breaks
  "Counts the line feeds between two positions of a text."
  [^String content
   start
   end]
  (loop [position (long start)
         found    0]
    (if (< position (long end))
      (recur (inc position)
             (if (= \newline (.charAt content position)) (inc found) found))
      found)))

(defn- after-spaces
  [^String content start]
  (loop [position (long start)]
    (if (and (< position (.length content))
             (= \space (.charAt content position)))
      (recur (inc position))
      position)))

(defn- ends-cell?
  "Tells whether a cell ends at a position."
  [^String content
   separator
   position]
  (or (= position (.length content))
      (let [letter (Character/valueOf (.charAt content position))]
        (or (.equals letter separator) (= \newline letter)))))

(defn- quoted-cell
  "Reads a cell that starts with a quote, and returns it with the position after
   it. Returns nil when it does not, or when the quote never closes. Such a
   quote is a letter: it must not take the next lines with it.

   A quote inside the cell that is not doubled is a mistake that many programs
   make. It is accepted in one line only: past the end of the line, it is the
   sign that the first quote is not closed."
  [^String content
   separator
   start]
  (let [opening (long (after-spaces content start))
        size    (.length content)]
    (when (and (< opening size) (= \" (.charAt content opening)))
      (let [limit   (min size (+ opening 1 max-quoted-length))
            written (StringBuilder.)]
        (loop [position    (inc opening)
               loose       0
               line-break? false]
          (let [quote-at (.indexOf content (int \") (int position) (int limit))]
            (when (and (<= 0 quote-at) (< loose max-loose-quotes))
              (let [broken? (or line-break?
                                (pos? (line-breaks content position quote-at)))
                    after   (inc quote-at)]
                (when (or (zero? loose) (not broken?))
                  (.append written content (int position) (int quote-at))
                  (cond
                    (ends-cell? content separator after)
                    [(str written) after]

                    ;; After a loose quote, the doubled ones are in doubt too.
                    (= \" (.charAt content after))
                    (do (.append written \")
                        (when (<= (inc after) limit)
                          (recur (inc after) (+ loose (min loose 1)) broken?)))

                    :else
                    (do (.append written \")
                        (recur after (inc loose) broken?))))))))))))

(defn- plain-cell
  "Reads a cell up to the separator or the end of the line."
  [^String content
   separator
   start]
  (loop [position (long start)]
    (if (ends-cell? content separator position)
      [(.substring content start position) position]
      (recur (inc position)))))

(defn- read-line-at
  "Reads the cells of a line, and returns them with the position after it."
  [^String content
   separator
   start]
  (loop [position start
         cells    []]
    (let [[cell after] (or (quoted-cell content separator position)
                           (plain-cell content separator position))
          read-cells   (conj cells (sheet/text-cell cell))]
      (if (and (< after (.length content))
               (.equals (Character/valueOf (.charAt content after))
                        separator))
        (recur (inc after) read-cells)
        [read-cells (min (.length content) (inc after))]))))

(defn- count-outside-quotes
  [^String line separator]
  (loop [position 0
         quoted?  false
         found    0]
    (if (< position (.length line))
      (let [letter (Character/valueOf (.charAt line position))]
        (recur (inc position)
               (if (= \" letter) (not quoted?) quoted?)
               (if (and (not quoted?) (.equals letter separator))
                 (inc found)
                 found)))
      found)))

(defn- regularity
  "Returns how many lines have the most common number of separators, and that
   number."
  [lines separator]
  (->> lines
       (map #(count-outside-quotes % separator))
       (filter pos?)
       frequencies
       (map (fn [[size times]] [times size]))
       (reduce (fn [best candidate]
                 (if (pos? (compare candidate best)) candidate best))
               [0 0])))

(defn- most-regular
  "Returns the separator that divides the most lines in the same way. A comma of
   cents is in many lines too, but never as many times as the real separator."
  [content]
  (let [lines (->> (str/split (text/at-most content sampled-letters) #"\n")
                   (take sampled-lines)
                   vec)]
    (second (reduce (fn [[best _ :as chosen] separator]
                      (let [found (regularity lines separator)]
                        (if (pos? (compare found best))
                          [found separator]
                          chosen)))
                    [[0 0] (first separators)]
                    separators))))

(defn- named-separator
  "Returns the separator that the first line names, or nil. Excel understands
   such a line, and some programs write it: sep=;"
  [first-line]
  (when-let [[_ written] (re-matches #"(?i)sep=(.)\r*" first-line)]
    (some #{(first written)} separators)))

(defn- find-layout
  "Returns the separator of a text, where its cells start and how many lines
   come before them."
  [^String content]
  (let [line-end (.indexOf content "\n")
        end      (if (neg? line-end) (.length content) line-end)]
    (if-let [separator (named-separator (.substring content 0 end))]
      {:separator separator
       :start     (min (.length content) (inc end))
       :skipped   1}
      {:separator (most-regular content) :start 0 :skipped 0})))

(defn read-sheets
  "Returns the only sheet of a text, in a vector, or a failure.
   - content: the text"
  [content]
  (let [^String lines (with-line-ends content)
        {:keys [separator start skipped]} (find-layout lines)]
    (loop [builder  (sheet/open-sheet sheet/no-sheets "" false)
           position start
           number   (inc skipped)]
      (cond
        (railway/left? builder)
        builder

        (= position (.length lines))
        (:sheets builder)

        :else
        (let [[cells after] (read-line-at lines separator position)]
          (recur (sheet/add-row builder number cells)
                 after
                 ;; A cell with quotes may have many lines.
                 (+ number (max 1 (line-breaks lines position after)))))))))
