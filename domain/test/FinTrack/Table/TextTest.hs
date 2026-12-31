module FinTrack.Table.TextTest (tests) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Bytes
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf16BE, encodeUtf16LE, encodeUtf8)
import FinTrack.Table (Row (..), Sheet (..), TableError (..))
import FinTrack.Table qualified as Table
import FinTrack.Table.Build (sheetsIn, textsOf)
import Hedgehog (Property, assert, forAll, property)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "texts and pages"
    [ testGroup
        "separators and encodings"
        [testCase name (reads' content table) | (name, content) <- variants]
    , testCase "the number of the line is the one a person sees" $ do
        sheets <- sheetsIn "sep=;\nBanco Exemplo\n\nData;Valor\n;\n1;2\n"
        [row.number | sheet <- sheets, row <- sheet.rows] @?= [2, 4, 6]
    , testCase "a cell with many lines moves the count" $ do
        sheets <- sheetsIn "a;\"x\ny\";1\nb;2;3\n"
        [row.number | sheet <- sheets, row <- sheet.rows] @?= [1, 3]
    , testGroup
        "a quote that never closes is a letter"
        [testCase name (reads' content cells) | (name, content, cells) <- quotes]
    , testCase "a page" $
        reads'
          "<html><head><style>td{color:red}</style></head><body><table>\n<tr><th>Data<th>Descri&ccedil;&atilde;o<th>Valor</tr>\n<tr><td>15/04/2026</td><td><b>P&atilde;o</b><br>caf&eacute;</td><td>&nbsp;10,50</td></tr></table>"
          [["Data", "Descrição", "Valor"], ["15/04/2026", "Pão café", "10,50"]]
    , testCase "a merged cell takes the place of others" $ reads' mergedPage mergedCells
    , testCase "an entity is decoded once" $
        reads'
          "<table><tr><td>B&amp;REG LTDA<td>A&amp;amp;B<td>A &amp; B</table>"
          [["B&REG LTDA", "A&amp;B", "A & B"]]
    , testCase "a page without a table is refused" $
        refusal "<html><p>x</p></html>" @?= Just "a page without a table"
    , testCase "a binary content is refused" $ refusal "a\0b" @?= Just "binary content"
    , testCase "a file too long is refused" $
        Table.readSheets (Bytes.concat (replicate (Table.maximumRows + 1) "a;b\n")) @?= Left TooLong
    , testProperty "whatever the text, the lines come in order and with content" anyTextIsSafe
    ]
 where
  refusal content = case Table.readSheets content of
    Left (Unreadable reason) -> Just reason
    _ -> Nothing

reads' :: ByteString -> [[Text]] -> Assertion
reads' content cells = do
  sheets <- sheetsIn content
  map textsOf sheets @?= [cells]

table :: [[Text]]
table = [["Data", "Descrição", "Valor"], ["15/04/2026", "Pão, café", "10,50"]]

variants :: [(String, ByteString)]
variants =
  [ ("semicolon", encodeUtf8 semicolons)
  , ("comma", encodeUtf8 "Data,Descrição,Valor\r\n15/04/2026,\"Pão, café\",\"10,50\"\r\n")
  ,
    ( "comma and space"
    , encodeUtf8 "\"Data\", \"Descrição\", \"Valor\"\n15/04/2026, \"Pão, café\", \"10,50\"\n"
    )
  , ("tab", encodeUtf8 "Data\tDescrição\tValor\n15/04/2026\tPão, café\t10,50")
  , ("bar", encodeUtf8 "Data|Descrição|Valor\n15/04/2026|Pão, café|10,50")
  , ("named by the first line", encodeUtf8 ("sep=;\r\n" <> semicolons))
  , ("old Mac", encodeUtf8 (Text.replace "\n" "\r" semicolons))
  , ("mark of UTF-8", "\xef\xbb\xbf" <> encodeUtf8 semicolons)
  , ("Windows", Bytes.pack (Text.unpack semicolons))
  , ("UTF-16", "\xff\xfe" <> encodeUtf16LE semicolons)
  , ("UTF-16 with the largest byte first", "\xfe\xff" <> encodeUtf16BE semicolons)
  ]
 where
  semicolons = "Data;Descrição;Valor\n15/04/2026;Pão, café;10,50\n"

quotes :: [(String, ByteString, [[Text]])]
quotes =
  [
    ( "until the end"
    , "a;\"Loja;1\nb;Bar;2\nc;Feira;3\n"
    , [["a", "\"Loja", "1"], ["b", "Bar", "2"], ["c", "Feira", "3"]]
    )
  , ("until another quote", "a;\"Loja\r\nb;\"Bar; x\";2\r\n", [["a", "\"Loja"], ["b", "Bar; x", "2"]])
  , ("in the last line", "a;1\nb;\"Loja;2", [["a", "1"], ["b", "\"Loja", "2"]])
  ,
    ( "a line break that closes"
    , "a;\"x\ny\";1\nb;\"\"\"z\"\"\";2\n"
    , [["a", "x\ny", "1"], ["b", "\"z\"", "2"]]
    )
  ,
    ( "quotes inside a cell"
    , "a;\"x \"y\" z\";1\nb;x\"y;2\n"
    , [["a", "x \"y\" z", "1"], ["b", "x\"y", "2"]]
    )
  ]

mergedPage :: ByteString
mergedPage =
  "<table>\n<tr><td colspan=\"2\">Extrato</td><td>x</td></tr>\n\
  \<tr><td rowspan=\"3\">10/04/2026</td><td>Bar</td><td>1</td></tr>\n\
  \<tr><td>Feira</td><td rowspan=2 colspan=2>2</td><td>a</td></tr>\n\
  \<tr><td>Loja</td><td>b</td></tr>\n\
  \<tr><td>11/04/2026</td><td>Caf\xc3\xa9</td><td>3</td></tr></table>\n\
  \<table><tr><td rowspan=\"9\">c</td></tr></table><table><tr><td colspan=\"0\" rowspan=\"x\">d</td><td>e</td></tr></table>"

mergedCells :: [[Text]]
mergedCells =
  [ ["Extrato", "", "x"]
  , ["10/04/2026", "Bar", "1"]
  , ["", "Feira", "2", "", "a"]
  , ["", "Loja", "", "", "b"]
  , ["11/04/2026", "Café", "3"]
  , ["c"]
  , ["d", "e"]
  ]

anyTextIsSafe :: Property
anyTextIsSafe = property $ do
  pieces <- forAll $ Gen.list (Range.linear 0 40) (Gen.element fragments)
  case Table.readSheets (encodeUtf8 (Text.concat pieces)) of
    Left _ -> pure ()
    Right sheets -> for_ sheets $ \sheet -> do
      let numbers = map (.number) sheet.rows
      assert (and (zipWith (<) numbers (drop 1 numbers)))
      assert (not (any null (textsOf sheet)))
 where
  fragments =
    [ "a"
    , "1,5"
    , ";"
    , ","
    , "\t"
    , "|"
    , "\""
    , "\n"
    , "\r\n"
    , " "
    , "<table>"
    , "<tr>"
    , "<td>"
    , "</td>"
    , "<td colspan=300>"
    , "<td rowspan=3>"
    ]
      <> ["&amp;", "&#233;", "&", "<OFX>", "<STMTTRN>", "</STMTTRN>", "<TRNAMT>", "<MEMO>", "sep=,", "é"]
