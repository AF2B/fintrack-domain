(ns fintrack.table.text-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.table.build :as build]
   [fintrack.table.sheet :as sheet])
  (:import
   (java.nio.charset Charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def ^:private tries 300)

(def ^:private semicolons
  "Data;Descrição;Valor\n15/04/2026;Pão, café;10,50\n")

(defn- encoded
  "Returns the bytes of a text in an encoding, after its mark."
  ^bytes [mark ^String content ^Charset charset]
  (byte-array (concat (map unchecked-byte mark) (.getBytes content charset))))

(def ^:private variants
  {"semicolon" semicolons
   "comma"
   (str "Data,Descrição,Valor\r\n"
        "15/04/2026,\"Pão, café\",\"10,50\"\r\n")
   "comma and space"
   (str "\"Data\", \"Descrição\", \"Valor\"\n"
        "15/04/2026, \"Pão, café\", \"10,50\"\n")
   "tab" "Data\tDescrição\tValor\n15/04/2026\tPão, café\t10,50"
   "bar" "Data|Descrição|Valor\n15/04/2026|Pão, café|10,50"
   "named by the first line" (str "sep=;\r\n" semicolons)
   "old Mac" (str/replace semicolons "\n" "\r")
   "mark of UTF-8"
   (encoded [0xEF 0xBB 0xBF] semicolons StandardCharsets/UTF_8)
   "Windows" (encoded [] semicolons (Charset/forName "windows-1252"))
   "UTF-16" (encoded [0xFF 0xFE] semicolons StandardCharsets/UTF_16LE)
   "UTF-16 with the largest byte first"
   (encoded [0xFE 0xFF] semicolons StandardCharsets/UTF_16BE)})

(def ^:private quotes
  {"until the end"
   ["a;\"Loja;1\nb;Bar;2\nc;Feira;3\n"
    [["a" "\"Loja" "1"] ["b" "Bar" "2"] ["c" "Feira" "3"]]]
   "until another quote"
   ["a;\"Loja\r\nb;\"Bar; x\";2\r\n"
    [["a" "\"Loja"] ["b" "Bar; x" "2"]]]
   "in the last line"
   ["a;1\nb;\"Loja;2"
    [["a" "1"] ["b" "\"Loja" "2"]]]
   "a line break that closes"
   ["a;\"x\ny\";1\nb;\"\"\"z\"\"\";2\n"
    [["a" "x\ny" "1"] ["b" "\"z\"" "2"]]]
   "quotes inside a cell"
   ["a;\"x \"y\" z\";1\nb;x\"y;2\n"
    [["a" "x \"y\" z" "1"] ["b" "x\"y" "2"]]]})

(def ^:private merged-page
  (str "<table>\n<tr><td colspan=\"2\">Extrato</td><td>x</td></tr>\n"
       "<tr><td rowspan=\"3\">10/04/2026</td><td>Bar</td><td>1</td></tr>\n"
       "<tr><td>Feira</td><td rowspan=2 colspan=2>2</td><td>a</td></tr>\n"
       "<tr><td>Loja</td><td>b</td></tr>\n"
       "<tr><td>11/04/2026</td><td>Café</td><td>3</td></tr></table>\n"
       "<table><tr><td rowspan=\"9\">c</td></tr></table>"
       "<table><tr><td colspan=\"0\" rowspan=\"x\">d</td><td>e</td></tr>"
       "</table>"))

(defn- cells-in
  [content]
  (mapv build/texts-of (build/sheets-in content)))

(defn- line-numbers
  [content]
  (map :number (mapcat :rows (build/sheets-in content))))

(deftest separators-and-encodings
  (doseq [[situation content] variants]
    (testing situation
      (is (= [[["Data" "Descrição" "Valor"]
               ["15/04/2026" "Pão, café" "10,50"]]]
             (cells-in content))))))

(deftest the-number-of-the-line-is-the-one-a-person-sees
  (is (= [2 4 6]
         (line-numbers "sep=;\nBanco Exemplo\n\nData;Valor\n;\n1;2\n")))
  (is (= [1 3] (line-numbers "a;\"x\ny\";1\nb;2;3\n"))))

(deftest a-quote-that-never-closes-is-a-letter
  (doseq [[situation [content cells]] quotes]
    (testing situation
      (is (= [cells] (cells-in content))))))

(deftest a-page
  (is (= [[["Data" "Descrição" "Valor"]
           ["15/04/2026" "Pão café" "10,50"]]]
         (cells-in
          (str "<html><head><style>td{color:red}</style></head><body><table>\n"
               "<tr><th>Data<th>Descri&ccedil;&atilde;o<th>Valor</tr>\n"
               "<tr><td>15/04/2026</td><td><b>P&atilde;o</b><br>caf&eacute;"
               "</td><td>&nbsp;10,50</td></tr></table>")))))

(deftest a-merged-cell-takes-the-place-of-others
  (is (= [[["Extrato" "" "x"]
           ["10/04/2026" "Bar" "1"]
           ["" "Feira" "2" "" "a"]
           ["" "Loja" "" "" "b"]
           ["11/04/2026" "Café" "3"]
           ["c"]
           ["d" "e"]]]
         (cells-in merged-page))))

(deftest an-entity-is-decoded-once
  (is (= [[["B&REG LTDA" "A&amp;B" "A & B"]]]
         (cells-in (str "<table><tr><td>B&amp;REG LTDA<td>A&amp;amp;B"
                        "<td>A &amp; B</table>")))))

(deftest what-is-not-a-table-is-refused
  (is (= "a page without a table"
         (:reason (build/failure-of "<html><p>x</p></html>"))))
  (is (= "binary content" (:reason (build/failure-of "a\u0000b"))))
  (is (= :too-long
         (:error (build/failure-of
                  (str/join (repeat (inc sheet/max-rows) "a;b\n")))))))

(def ^:private fragments
  ["a" "1,5" ";" "," "\t" "|" "\"" "\n" "\r\n" " " "<table>" "<tr>" "<td>"
   "</td>" "<td colspan=300>" "<td rowspan=3>" "&amp;" "&#233;" "&" "<OFX>"
   "<STMTTRN>" "</STMTTRN>" "<TRNAMT>" "<MEMO>" "sep=," "é"])

(check/defspec whatever-the-text-the-lines-come-in-order-and-with-content tries
  (prop/for-all [pieces (gen/vector (gen/elements fragments) 0 40)]
    (let [content (str/join pieces)]
      (or (some? (build/failure-of content))
          (every? (fn [one]
                    (let [numbers (map :number (:rows one))]
                      (and (or (empty? numbers) (apply < numbers))
                           (every? seq (map :cells (:rows one))))))
                  (build/sheets-in content))))))
