(ns fintrack.table.page
  "Reads the tables of a page. Some banks export one with the name .xls, which
   Excel opens."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.table.entity :as entity]
   [fintrack.table.sheet :as sheet]
   [fintrack.text :as text]))

(set! *warn-on-reflection* true)

(def ^:private attribute-form
  #"([^\s=/>\"']+)(?:\s*=\s*(?:\"([^\"]*)\"|'([^']*)'|([^\s>]+)))?")

(def ^:private cell-tags #{"td" "th"})
(def ^:private raw-tags #{"script" "style"})
(def ^:private max-span-digits 9)

(defn- attributes-of
  [written]
  (into {}
        (map (fn [[_ attribute-name & values]]
               [(text/lower attribute-name)
                (entity/decode (or (some identity values) ""))]))
        (re-seq attribute-form written)))

(defn- tag-end
  "Returns where a tag ends, outside the quotes of its attributes."
  [^String page start]
  (let [size (.length page)]
    (loop [position (long start)
           open     nil]
      (if (= position size)
        size
        (let [letter (Character/valueOf (.charAt page position))]
          (cond
            (.equals letter open) (recur (inc position) nil)
            open                (recur (inc position) open)
            (#{\" \'} letter)   (recur (inc position) letter)
            (= \> letter)       position
            :else               (recur (inc position) nil)))))))

(defn- index-after
  "Returns the position after a mark, or the end of the page without it."
  [^String page
   ^String mark
   start]
  (let [found (.indexOf page mark (int start))]
    (if (neg? found)
      (.length page)
      (+ found (.length mark)))))

(defn- tag-at
  "Reads the tag at a position, and returns it with the position after it: a
   start, an end, or nothing for a comment and a declaration."
  [^String page start]
  (if (.startsWith page "<!--" (int start))
    [nil (index-after page "-->" (+ start 4))]
    (let [end     (long (tag-end page (inc start)))
          content (.substring page (inc start) end)
          after   (min (.length page) (inc end))
          [_ closing tag-name rest-of-tag]
          (re-matches #"(?s)(/?)([a-zA-Z][^\s/>]*)(.*)" content)]
      (if (nil? tag-name)
        [nil after]
        (let [tag (text/lower tag-name)]
          (cond
            (= "/" closing)
            [{:kind :end :tag tag} after]

            (raw-tags tag)
            [nil (index-after page (str "</" tag-name) after)]

            :else
            [{:kind :start :tag tag :attributes (attributes-of rest-of-tag)}
             after]))))))

(defn- starts-tag?
  "Tells whether the < at a position starts a tag: otherwise it is a letter."
  [^String page position]
  (let [after (inc position)]
    (and (< after (.length page))
         (let [letter (.charAt page after)]
           (or (Character/isLetter letter) (= \/ letter) (= \! letter)
               (= \? letter))))))

(defn- text-end
  [^String page start]
  (loop [position (long start)]
    (let [found (.indexOf page "<" (int position))]
      (cond
        (neg? found)             (.length page)
        (starts-tag? page found) found
        :else                    (recur (inc found))))))

(defn- pieces
  "Returns the tags and the texts of a page, in order."
  ([page]
   (pieces page 0))
  ([^String page start]
   (lazy-seq
    (when (< start (.length page))
      (let [end (long (text-end page start))]
        (if (< start end)
          (cons {:kind :text :text (entity/decode (.substring page start end))}
                (pieces page end))
          (let [[tag after] (tag-at page start)]
            (if tag
              (cons tag (pieces page after))
              (pieces page after)))))))))

(defn- span-of
  "Returns how many columns or lines a cell takes: one, unless it is merged."
  [attributes attribute-name]
  (max 1 (or (text/whole-number (text/strip (attributes attribute-name ""))
                                max-span-digits)
             1)))

(defn- first-free
  "Returns the first column from one that no cell of the lines above takes."
  [taken column]
  (if (and (< column sheet/max-columns) (contains? taken column))
    (recur taken (inc column))
    column))

(defn- end-cell
  "Places the open cell after the ones that come from the lines above, and
   leaves blank the others that it takes."
  [page]
  (if-let [{:keys [written columns lines]} (:open page)]
    (let [position (first-free (:taken page) (count (:cells page)))
          size     (min columns (- sheet/max-columns position))
          closed   (assoc page :open nil)]
      (if (pos? size)
        (-> closed
            (update :cells into (repeat (- position (count (:cells page)))
                                        sheet/empty-cell))
            (update :cells conj (sheet/text-cell (text/squeeze (str written))))
            (update :cells into (repeat (dec size) sheet/empty-cell))
            (update :taken into (map #(vector % lines))
                    (range position (+ position size))))
        closed))
    page))

(defn- start-row
  "Starts a line. A merged cell goes on for one line less."
  [page]
  (-> page
      (update :line inc)
      (assoc :row? true)
      (update :taken (fn [taken]
                       (into {}
                             (keep (fn [[column lines]]
                                     (when (< 1 lines) [column (dec lines)])))
                             taken)))))

(defn- end-row
  [page]
  (let [ended (end-cell page)
        built (sheet/add-row (:builder ended) (:line ended) (:cells ended))]
    (if (railway/left? built)
      built
      (assoc ended :builder built :cells [] :row? false))))

(defn- start-cell
  "Opens a cell. Some pages forget to open the line before it."
  [page attributes]
  (-> (if (:row? page) page (start-row page))
      (assoc :open {:written (StringBuilder.)
                    :columns (span-of attributes "colspan")
                    :lines   (span-of attributes "rowspan")})))

(defn- write-text
  [page ^String content]
  (when-let [open (:open page)]
    (.append ^StringBuilder (:written open) content))
  page)

(defn- start-tag
  "The end tags are optional in HTML, so the start of a cell also ends the
   previous one."
  [page {:keys [tag attributes]}]
  (cond
    (= "table" tag) (let [ended (end-row page)]
                      (if (railway/left? ended)
                        ended
                        (assoc ended :taken {})))
    (= "tr" tag)    (let [ended (end-row page)]
                      (if (railway/left? ended)
                        ended
                        (start-row ended)))
    (cell-tags tag) (start-cell (end-cell page) attributes)
    (= "br" tag)    (write-text page " ")
    :else           page))

(defn- step
  [page piece]
  (let [after (case (:kind piece)
                :text  (write-text page (:text piece))
                :start (start-tag page piece)
                :end   (if (cell-tags (:tag piece)) (end-cell page) page))]
    (if (railway/left? after)
      (reduced after)
      after)))

(defn read-sheets
  "Returns every table of a page as the lines of one sheet, in a vector, or a
   failure.
   - content: the text of the page"
  [content]
  (let [walked (reduce step
                       {:builder (sheet/open-sheet sheet/no-sheets "" false)
                        :line    0
                        :cells   []
                        :row?    false
                        :open    nil
                        ;; In how many lines, by column, a merged cell still is.
                        :taken   {}}
                       (pieces content))
        page   (if (railway/left? walked) walked (end-row walked))]
    (cond
      (railway/left? page) page
      (zero? (:line page)) (sheet/unreadable "a page without a table")
      :else                (get-in page [:builder :sheets]))))

(defn page?
  "Tells whether a text is a page.
   - content: the text"
  [content]
  (str/starts-with? (text/strip-start content) "<"))
