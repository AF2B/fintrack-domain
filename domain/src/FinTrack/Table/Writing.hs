-- | Writes the files of Excel that a person takes from FinTrack.
module FinTrack.Table.Writing
  ( SheetOut (..)
  , CellOut (..)
  , workbook
  )
where

import Codec.Archive.Zip (Archive (zEntries), emptyArchive, fromArchive, toEntry)
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.Builder (Builder)
import Data.Text.Lazy.Builder qualified as Builder
import Data.Text.Lazy.Builder.Int (decimal)
import Data.Text.Lazy.Encoding (encodeUtf8)
import Data.Time.Calendar (diffDays, fromGregorian)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | A sheet to write.
data SheetOut = SheetOut
  { name :: Text
  , widths :: [Int]
  -- ^ how many letters fit in each column, from the first one
  , rows :: [[CellOut]]
  }

-- | The content of a cell and how it looks.
data CellOut
  = -- | the name of a column
    Heading Text
  | Label Text
  | Count Int
  | -- | a number that Excel can sum
    Amount Cents
  | Day Date

-- | Builds the whole file.
workbook :: [SheetOut] -> ByteString
workbook sheets = fromArchive emptyArchive{zEntries = map entry parts}
 where
  entry (path, content) = toEntry path 0 (encodeUtf8 (Builder.toLazyText (declaration <> content)))
  declaration = "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n"
  numbered = zip [1 ..] sheets
  parts =
    [ ("[Content_Types].xml", contentTypes (map fst numbered))
    , ("_rels/.rels", relationships [(1, "officeDocument", "xl/workbook.xml")])
    , ("xl/workbook.xml", sheetList [(index, sheet.name) | (index, sheet) <- numbered])
    , ("xl/_rels/workbook.xml.rels", relationships (stylesLink : map (sheetLink . fst) numbered))
    , ("xl/styles.xml", styles)
    ]
      <> [("xl/worksheets/" <> sheetFile index, worksheet sheet) | (index, sheet) <- numbered]
  sheetLink index = (index, "worksheet", "worksheets/" <> Text.pack (sheetFile index))
  stylesLink = (length sheets + 1, "styles", "styles.xml")

sheetFile :: Int -> FilePath
sheetFile index = "sheet" <> show index <> ".xml"

contentTypes :: [Int] -> Builder
contentTypes indexes =
  "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">\
  \<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>\
  \<Default Extension=\"xml\" ContentType=\"application/xml\"/>"
    <> override "/xl/workbook.xml" "sheet.main"
    <> override "/xl/styles.xml" "styles"
    <> foldMap (\index -> override ("/xl/worksheets/" <> Text.pack (sheetFile index)) "worksheet") indexes
    <> "</Types>"
 where
  override path kind =
    "<Override PartName=\""
      <> Builder.fromText path
      <> "\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml."
      <> kind
      <> "+xml\"/>"

-- | Says which files a file uses, by number.
relationships :: [(Int, Text, Text)] -> Builder
relationships links =
  "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
    <> foldMap relationship links
    <> "</Relationships>"
 where
  relationship (index, kind, target) =
    "<Relationship Id=\"rId"
      <> decimal index
      <> "\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
      <> Builder.fromText kind
      <> "\" Target=\""
      <> Builder.fromText target
      <> "\"/>"

sheetList :: [(Int, Text)] -> Builder
sheetList sheets =
  "<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" \
  \xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\"><sheets>"
    <> foldMap item sheets
    <> "</sheets></workbook>"
 where
  item (index, name) =
    "<sheet name=\""
      <> escaped name
      <> "\" sheetId=\""
      <> decimal index
      <> "\" r:id=\"rId"
      <> decimal index
      <> "\"/>"

-- | The looks of the cells. A cell names one by its position in @cellXfs@: see 'look'.
styles :: Builder
styles =
  "<styleSheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\">\
  \<numFmts count=\"1\"><numFmt numFmtId=\"164\" formatCode=\"yyyy\\-mm\\-dd\"/></numFmts>\
  \<fonts count=\"2\"><font><sz val=\"11\"/><name val=\"Calibri\"/></font>\
  \<font><b/><sz val=\"11\"/><name val=\"Calibri\"/></font></fonts>\
  \<fills count=\"2\"><fill><patternFill patternType=\"none\"/></fill>\
  \<fill><patternFill patternType=\"gray125\"/></fill></fills>\
  \<borders count=\"1\"><border><left/><right/><top/><bottom/><diagonal/></border></borders>\
  \<cellStyleXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/></cellStyleXfs>\
  \<cellXfs count=\"4\">\
  \<xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\"/>\
  \<xf numFmtId=\"0\" fontId=\"1\" fillId=\"0\" borderId=\"0\" xfId=\"0\" applyFont=\"1\"/>\
  \<xf numFmtId=\"4\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\" applyNumberFormat=\"1\"/>\
  \<xf numFmtId=\"164\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\" applyNumberFormat=\"1\"/>\
  \</cellXfs></styleSheet>"

worksheet :: SheetOut -> Builder
worksheet sheet =
  "<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\">"
    <> columns
    <> "<sheetData>"
    <> mconcat (zipWith line [1 ..] sheet.rows)
    <> "</sheetData></worksheet>"
 where
  columns
    | null sheet.widths = mempty
    | otherwise = "<cols>" <> mconcat (zipWith width [1 ..] sheet.widths) <> "</cols>"
  width index letters =
    "<col min=\""
      <> decimal (index :: Int)
      <> "\" max=\""
      <> decimal index
      <> "\" width=\""
      <> decimal letters
      <> "\" customWidth=\"1\"/>"

line :: Int -> [CellOut] -> Builder
line number cells = "<row r=\"" <> decimal number <> "\">" <> mconcat (zipWith cell ['A' ..] cells) <> "</row>"
 where
  cell column content = "<c r=\"" <> Builder.singleton column <> decimal number <> "\"" <> look content <> "</c>"

-- | The rest of a cell: the position of its style, and its value.
look :: CellOut -> Builder
look = \case
  Heading text -> " s=\"1\"" <> inline text
  Label text -> inline text
  Count number -> numeric (decimal number)
  Amount amount -> " s=\"2\"" <> numeric (reais amount)
  Day date -> " s=\"3\"" <> numeric (decimal (serial date))
 where
  inline text = " t=\"inlineStr\"><is><t xml:space=\"preserve\">" <> escaped text <> "</t></is>"
  numeric number = "><v>" <> number <> "</v>"

-- | Writes an exact amount in the unit that the file shows.
reais :: Cents -> Builder
reais amount = sign <> decimal whole <> "." <> Builder.fromText (Text.justifyRight 2 '0' (Text.show fraction))
 where
  sign = if amount < Money.zero then "-" else ""
  (whole, fraction) = Money.toInteger (Money.magnitude amount) `divMod` 100

-- | How Excel counts the days: the first of March of 1900 is the day 61.
serial :: Date -> Integer
serial date = diffDays (Calendar.toDay date) (fromGregorian 1899 12 30)

-- | Writes a text inside the file. What XML cannot hold, such as a bell, is left out.
escaped :: Text -> Builder
escaped = Builder.fromLazyText . LazyText.concatMap escape . LazyText.fromStrict . Text.filter isAllowed
 where
  isAllowed letter = letter `elem` ['\t', '\n', '\r'] || (letter >= ' ' && letter `notElem` ['\xFFFE', '\xFFFF'])
  escape = \case
    '&' -> "&amp;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    '"' -> "&quot;"
    '\r' -> "&#13;"
    letter -> LazyText.singleton letter
