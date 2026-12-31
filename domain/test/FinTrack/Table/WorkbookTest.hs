module FinTrack.Table.WorkbookTest (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import FinTrack.Calendar qualified as Calendar
import FinTrack.Money qualified as Money
import FinTrack.Table (Cell (..), Row (..), Sheet (..), TableError (..), cellAt)
import FinTrack.Table qualified as Table
import FinTrack.Table.Amount qualified as Amount
import FinTrack.Table.Build (numeric, sheetsIn, textsOf, written, zipped)
import FinTrack.Table.Date qualified as Date
import Hedgehog (Property, forAll, property)
import Hedgehog qualified
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "workbooks"
    [ testGroup
        "Excel 97 to 2003"
        [ testCase "shared texts, numbers and formulas" oldWorkbook
        , testCase "days counted from 1904" oldWorkbookFrom1904
        , testProperty "a broken file never crashes" brokenOldWorkbook
        ]
    , testGroup
        "Excel since 2007"
        [ testCase "the type of a cell tells a thousand from a little more than one" newWorkbook
        , testCase "a sheet without any content has no line" $ do
            sheets <- sheetsIn (workbook "<sheetData/>")
            map textsOf sheets @?= [[]]
        ]
    , testGroup
        "LibreOffice"
        [ testCase "repeated lines and cells" document
        , testCase "a file with a password" $
            Table.readSheets (zipped [("META-INF/manifest.xml", "<encryption-data/>"), ("content.xml", "\x01")])
              @?= Left Protected
        , testCase "a line that repeats without end" $
            Table.readSheets (zipped [("content.xml", endless)]) @?= Left TooLong
        , testCase "a file cut in the middle" $
            isUnreadable (zipped [("content.xml", "<table><table-row><table-cell>")])
        ]
    , testCase "what only looks like a workbook is refused" $
        for_ ["PK\x03\x04 broken", "\xd0\xcf\x11\xe0\xa1\xb1\x1a\xe1 broken"] isUnreadable
    ]
 where
  endless =
    "<table name=\"a\"><table-row number-rows-repeated=\"999999\"><table-cell><p>x</p></table-cell></table-row></table>"

isUnreadable :: ByteString -> Assertion
isUnreadable content = case Table.readSheets content of
  Left (Unreadable _) -> pure ()
  other -> assertFailure (show other)

-- The files .xls were written by another program (xlwt), with synthetic data.
oldWorkbook :: Assertion
oldWorkbook = do
  sheets <- Bytes.readFile "test/data/entries.xls" >>= sheetsIn
  map (.name) sheets @?= ["Lançamentos", "Resumo"]
  for_ (take 1 sheets) $ \sheet -> do
    length sheet.rows @?= entries + 3
    drop 1 (take 2 (textsOf sheet)) @?= [["Data", "Descrição", "Categoria", "Tipo", "Valor", "Notas"]]
    drop (entries + 2) (textsOf sheet) @?= [["", "Total", "", "", "12.5"]]
    let dates = Date.conventionOf 0 sheet
        amounts = Amount.conventionOf [4] sheet
    for_ (zip [0 .. entries - 1] (drop 2 sheet.rows)) $ \(index, row) -> do
      (cellAt 1 row).text @?= description index
      fmap Calendar.renderDate (Date.parse dates (cellAt 0 row))
        @?= Just ("2026-04-" <> Text.justifyRight 2 '0' (Text.show (index `mod` 30 + 1)))
      Amount.parse amounts (cellAt 4 row)
        @?= lookup (index `mod` 4) (zip [0 ..] (map Money.cents [1234, 123400, 150000055, 10]))
 where
  entries = 700
  description :: Int -> Text
  description index =
    Text.strip
      ( "Compra número "
          <> Text.show index
          <> " "
          <> Text.replicate (1 + index `mod` 9) (if index `mod` 3 == 0 then "Привет €" else "ção")
      )

oldWorkbookFrom1904 :: Assertion
oldWorkbookFrom1904 = do
  sheets <- Bytes.readFile "test/data/from1904.xls" >>= sheetsIn
  let days =
        [ Calendar.renderDate day
        | sheet <- take 1 sheets
        , row <- drop 2 sheet.rows
        , Just day <- [Date.parse (Date.conventionOf 0 sheet) (cellAt 0 row)]
        ]
  take 1 days @?= ["2026-04-01"]

brokenOldWorkbook :: Property
brokenOldWorkbook = property $ do
  content <- Hedgehog.evalIO (Bytes.readFile "test/data/from1904.xls")
  position <- forAll $ Gen.int (Range.constant 8 (Bytes.length content - 1))
  bytes <- forAll $ Gen.bytes (Range.linear 1 8)
  let (before, after) = Bytes.splitAt position content
  Hedgehog.eval
    ( either
        (const 0)
        (sum . map (length . (.rows)))
        (Table.readSheets (before <> bytes <> Bytes.drop (Bytes.length bytes) after))
    )
    >>= Hedgehog.assert . (>= 0)

newWorkbook :: Assertion
newWorkbook = do
  sheets <- sheetsIn (workbook cells)
  [(row.number, Vector.toList row.cells) | sheet <- sheets, row <- sheet.rows]
    @?= [
          ( 2
          ,
            [ written "1.234"
            , emptyText
            , numeric "1.234"
            , written "1.500"
            , numeric "1.500"
            , numeric "10"
            , written "a b"
            ]
          )
        ]
 where
  emptyText = written ""
  cells =
    "<sheetData><row r=\"2\"><c r=\"A2\" t=\"s\"><v>0</v></c><c r=\"C2\"><v>1.234</v></c>\
    \<c r=\"D2\" t=\"str\"><f>TEXT(1500,\"#.##0\")</f><v>1.500</v></c><c r=\"E2\"><f>3/2</f><v>1.500</v></c>\
    \<c r=\"F2\" t=\"s\"><v>1</v></c><c r=\"G2\" t=\"inlineStr\"><is><r><t> a </t></r><r><t>b&#160;</t></r></is></c></row><row r=\"3\"/></sheetData>"

workbook :: ByteString -> ByteString
workbook cells =
  zipped
    [
      ( "xl/_rels/workbook.xml.rels"
      , "<Relationships><Relationship Id=\"r1\" Type=\"x/worksheet\" Target=\"sheet.xml\"/><Relationship Id=\"r2\" Type=\"x/worksheet\" Target=\"/xl/sheet.xml\"/>\
        \<Relationship Id=\"r3\" Type=\"x/sharedStrings\" Target=\"strings.xml\"/></Relationships>"
      )
    ,
      ( "xl/workbook.xml"
      , "<x:workbook><x:sheets><x:sheet name=\"a\" r:id=\"r1\"/><x:sheet name=\"b\" state=\"hidden\" r:id=\"r2\"/></x:sheets></x:workbook>"
      )
    ,
      ( "xl/strings.xml"
      , "<sst><si><t>1.</t><rPh><t>x</t></rPh><r><t>234</t></r></si><si><t>10</t></si></sst>"
      )
    , ("xl/sheet.xml", "<?xml version=\"1.0\"?><worksheet>" <> cells <> "</worksheet>")
    ]

-- The file .ods was written by another program (odfpy), with synthetic data.
document :: Assertion
document = do
  sheets <- Bytes.readFile "test/data/entries.ods" >>= sheetsIn
  map (.name) sheets @?= ["Lançamentos"]
  [(row.number, Vector.toList row.cells) | sheet <- sheets, row <- sheet.rows]
    @?= [ (1, [written "Minhas contas"])
        , (4, map written ["Data", "Descrição", "Valor", "Observação"])
        , (5, [written "2026-04-10", written "Feira do sábado na praça", numeric "-1234.5"])
        , (6, [written "11/04/2026", written "", written "1.234"])
        , (7, [written "11/04/2026", written "", written "1.234"])
        ]
