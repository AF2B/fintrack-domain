(ns fintrack.table.workbook-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.table.amount :as amount]
   [fintrack.table.build :as build]
   [fintrack.table.date :as date]))

(set! *warn-on-reflection* true)

(def ^:private tries 1000)
(def ^:private entries 700)

(defn- lines-of
  [sheets]
  (for [one sheets
        row (:rows one)]
    [(:number row) (:cells row)]))

(defn- description
  [index]
  (str/trim (str "Compra número " index " "
                 (str/join (repeat (inc (mod index 9))
                                   (if (zero? (mod index 3))
                                     "Привет €"
                                     "ção"))))))

;; The files .xls were written by another program (xlwt), with synthetic data.
(deftest excel-97-to-2003
  (let [sheets  (build/sheets-in (build/file-bytes "entries.xls"))
        one     (first sheets)
        texts   (build/texts-of one)
        dates   (date/convention-of one 0)
        amounts (amount/convention-of one [4])]
    (is (= ["Lançamentos" "Resumo"] (map :name sheets)))
    (is (= (+ entries 3) (count (:rows one))))
    (is (= ["Data" "Descrição" "Categoria" "Tipo" "Valor" "Notas"]
           (nth texts 1)))
    (is (= ["" "Total" "" "" "12.5"] (peek texts)))
    (doseq [[index row] (map vector (range entries) (drop 2 (:rows one)))]
      (let [[day written _ _ cents] (:cells row)]
        (is (= (description index) (:text written)))
        (is (= (format "2026-04-%02d" (inc (mod index 30)))
               (str (date/parse dates day))))
        (is (= (nth [1234 123400 150000055 10] (mod index 4))
               (amount/parse amounts cents)))))))

(deftest days-counted-from-1904
  (let [one (first (build/sheets-in (build/file-bytes "from1904.xls")))]
    (is (= "2026-04-01"
           (str (date/parse (date/convention-of one 0)
                            (-> one :rows (nth 2) :cells first)))))))

;; The place 2393 once had the number of a text that is above every integer.
(deftest a-number-of-a-text-that-does-not-exist
  (let [broken (build/file-bytes "from1904.xls")]
    (aset-byte broken 2396 -1)
    (is (sequential? (build/sheets-in broken)))))

(check/defspec a-broken-file-never-crashes tries
  (let [content (build/file-bytes "from1904.xls")]
    (prop/for-all [position (gen/choose 8 (dec (alength content)))
                   noise    (gen/vector gen/byte 1 8)]
      (let [broken (aclone content)
            length (min (count noise) (- (alength content) position))]
        (System/arraycopy (byte-array noise) 0 broken position length)
        (or (some? (build/failure-of broken))
            (sequential? (build/sheets-in broken)))))))

(defn- workbook
  [cells]
  (build/zipped
   [["xl/_rels/workbook.xml.rels"
     (str "<Relationships>"
          "<Relationship Id=\"r1\" Type=\"x/worksheet\" Target=\"sheet.xml\"/>"
          "<Relationship Id=\"r2\" Type=\"x/worksheet\""
          " Target=\"/xl/sheet.xml\"/>"
          "<Relationship Id=\"r3\" Type=\"x/sharedStrings\""
          " Target=\"strings.xml\"/></Relationships>")]
    ["xl/workbook.xml"
     (str "<x:workbook><x:sheets><x:sheet name=\"a\" r:id=\"r1\"/>"
          "<x:sheet name=\"b\" state=\"hidden\" r:id=\"r2\"/>"
          "</x:sheets></x:workbook>")]
    ["xl/strings.xml"
     (str "<sst><si><t>1.</t><rPh><t>x</t></rPh><r><t>234</t></r></si>"
          "<si><t>10</t></si></sst>")]
    ["xl/sheet.xml"
     (str "<?xml version=\"1.0\"?><worksheet>" cells "</worksheet>")]]))

(deftest the-type-of-a-cell-tells-a-thousand-from-a-little-more-than-one
  (is (= [[2 [(build/written "1.234")
              (build/written "")
              (build/numeric "1.234")
              (build/written "1.500")
              (build/numeric "1.500")
              (build/numeric "10")
              (build/written "a b")]]]
         (lines-of
          (build/sheets-in
           (workbook
            (str "<sheetData><row r=\"2\">"
                 "<c r=\"A2\" t=\"s\"><v>0</v></c>"
                 "<c r=\"C2\"><v>1.234</v></c>"
                 "<c r=\"D2\" t=\"str\"><f>TEXT(1500,\"#.##0\")</f>"
                 "<v>1.500</v></c>"
                 "<c r=\"E2\"><f>3/2</f><v>1.500</v></c>"
                 "<c r=\"F2\" t=\"s\"><v>1</v></c>"
                 "<c r=\"G2\" t=\"inlineStr\"><is><r><t> a </t></r>"
                 "<r><t>b&#160;</t></r></is></c></row><row r=\"3\"/>"
                 "</sheetData>")))))))

(deftest a-sheet-without-any-content-has-no-line
  (is (= [[]] (map build/texts-of
                   (build/sheets-in (workbook "<sheetData/>"))))))

;; The file .ods was written by another program (odfpy), with synthetic data.
(deftest repeated-lines-and-cells
  (let [sheets (build/sheets-in (build/file-bytes "entries.ods"))
        again  (mapv build/written ["11/04/2026" "" "1.234"])]
    (is (= ["Lançamentos"] (map :name sheets)))
    (is (= [[1 [(build/written "Minhas contas")]]
            [4 (mapv build/written ["Data" "Descrição" "Valor" "Observação"])]
            [5 [(build/written "2026-04-10")
                (build/written "Feira do sábado na praça")
                (build/numeric "-1234.5")]]
            [6 again]
            [7 again]]
           (lines-of sheets)))))

(deftest a-document-that-cannot-be-read
  (is (= :protected
         (:error (build/failure-of
                  (build/zipped [["META-INF/manifest.xml" "<encryption-data/>"]
                                 ["content.xml" "\u0001"]])))))
  (is (= :too-long
         (:error (build/failure-of
                  (build/zipped
                   [["content.xml"
                     (str "<table name=\"a\">"
                          "<table-row number-rows-repeated=\"999999\">"
                          "<table-cell><p>x</p></table-cell></table-row>"
                          "</table>")]])))))
  (is (= :unreadable
         (:error (build/failure-of
                  (build/zipped
                   [["content.xml" "<table><table-row><table-cell>"]]))))))

(deftest what-only-looks-like-a-workbook-is-refused
  (doseq [start [[0x50 0x4B 0x03 0x04]
                 [0xD0 0xCF 0x11 0xE0 0xA1 0xB1 0x1A 0xE1]]]
    (is (= :unreadable
           (:error (build/failure-of
                    (byte-array (concat (map unchecked-byte start)
                                        (build/utf-8 " broken")))))))))
