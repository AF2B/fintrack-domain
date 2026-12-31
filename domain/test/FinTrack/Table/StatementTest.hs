module FinTrack.Table.StatementTest (tests) where

import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import FinTrack.Table (Row (..), Sheet (..), TableError (..))
import FinTrack.Table qualified as Table
import FinTrack.Table.Build (sheetsIn, textsOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "statements of a bank"
    ( [testCase name (transactions content cells) | (name, content, cells) <- statements]
        <> [ testCase "the line is the one of the file" $ do
               sheets <- sheetsIn (encodeUtf8 unclosed)
               [row.number | sheet <- sheets, row <- sheet.rows] @?= [1, 7, 13]
           , testCase "an amount is never invented" $
               Table.readSheets (encodeUtf8 (open <> "<STMTTRN><DTPOSTED>20260410</STMTTRN>"))
                 @?= Left (Unreadable "a transaction without an amount")
           ]
    )
 where
  transactions content cells = do
    sheets <- sheetsIn (encodeUtf8 content)
    map textsOf sheets @?= [["Data", "Descrição", "Entrada", "Saída"] : cells]

open :: Text
open = "OFXHEADER:100\r\nDATA:OFXSGML\r\nCHARSET:1252\r\n\r\n<OFX>\n<BANKTRANLIST>\n"

unclosed :: Text
unclosed =
  open
    <> "<STMTTRN>\n<TRNTYPE>DEBIT\n<DTPOSTED>20260410120000[-3:BRT]\n<TRNAMT>-1234.50\n<MEMO>PADARIA & CIA\n</STMTTRN>\n"
    <> "<STMTTRN>\n<DTPOSTED>20260411\n<TRNAMT>10,5\n<NAME>JOANA\n<MEMO>PIX RECEBIDO\n</STMTTRN>\n</BANKTRANLIST>"

statements :: [(String, Text, [[Text]])]
statements =
  [
    ( "tags that never close"
    , unclosed
    , [["20260410", "PADARIA & CIA", "", "1234.50"], ["20260411", "JOANA PIX RECEBIDO", "10.5"]]
    )
  ,
    ( "one line, in the second version"
    , "<?xml version=\"1.0\"?><?OFX OFXHEADER=\"200\"?><OFX><STMTTRN><DTPOSTED>20260410</DTPOSTED><TRNAMT>-1</TRNAMT><NAME>A &amp; B</NAME><MEMO>A &amp; B LTDA</MEMO></STMTTRN></OFX>"
    , [["20260410", "A & B LTDA", "", "1"]]
    )
  ,
    ( "without the end of the transactions"
    , open
        <> "<STMTTRN><DTPOSTED>20260410<TRNAMT>+1<MEMO>a\n<STMTTRN><DTPOSTED>20260411<TRNAMT>-2<MEMO>b\n</BANKTRANLIST><MEMO>c"
    , [["20260410", "a", "1"], ["20260411", "b", "", "2"]]
    )
  ,
    ( "letters that change size in lower case"
    , open <> "ȺȺȺİİ<stmttrn><trnamt>1<memo>é"
    , [["", "é", "1"]]
    )
  ,
    ( "thousands, as a person writes them"
    , open
        <> "<STMTTRN><DTPOSTED>20260410<TRNAMT>-1.050,10<MEMO>a</STMTTRN><STMTTRN><DTPOSTED>20260411<TRNAMT>2,001,050.10<MEMO>b</STMTTRN>"
    , [["20260410", "a", "", "1050.10"], ["20260411", "b", "2001050.10"]]
    )
  ,
    ( "without any sign, the type tells the direction"
    , open
        <> "<STMTTRN><TRNTYPE>DEBIT<TRNAMT>5<MEMO>a</STMTTRN><STMTTRN><TRNTYPE>CREDIT<TRNAMT>6<MEMO>b</STMTTRN><STMTTRN><TRNTYPE>fee<TRNAMT>2<MEMO>c</STMTTRN><STMTTRN><TRNTYPE>DIRECTDEBIT<TRNAMT>4<MEMO>d</STMTTRN>"
    , [["", "a", "", "5"], ["", "b", "6"], ["", "c", "", "2"], ["", "d", "", "4"]]
    )
  ,
    ( "with signs, the type does not matter"
    , open
        <> "<STMTTRN><TRNTYPE>DEBIT<TRNAMT>5<MEMO>a</STMTTRN><STMTTRN><TRNTYPE>DEBIT<TRNAMT>-6<MEMO>b</STMTTRN>"
    , [["", "a", "5"], ["", "b", "", "6"]]
    )
  ,
    ( "a text that is not markup"
    , open
        <> "<STMTTRN><DTPOSTED><![CDATA[20260410]]></DTPOSTED><TRNAMT>-1</TRNAMT><MEMO> <![CDATA[A & <B> &amp; C]]></MEMO></STMTTRN>"
    , [["20260410", "A & <B> &amp; C", "", "1"]]
    )
  ,
    ( "attributes in the root"
    , "<?xml version=\"1.0\"?>\n<OFX xmlns=\"http://ofx.net/types/2003/04\">\n<STMTTRN><DTPOSTED>20260410</DTPOSTED><TRNAMT>-1</TRNAMT><MEMO>a</MEMO></STMTTRN></OFX>"
    , [["20260410", "a", "", "1"]]
    )
  ,
    ( "a space after the sign"
    , open
        <> "<STMTTRN><DTPOSTED>20260410<TRNAMT>- 1.050,10<MEMO>a</STMTTRN><STMTTRN><DTPOSTED>20260411<TRNAMT>+ 2<MEMO>b</STMTTRN>"
    , [["20260410", "a", "", "1050.10"], ["20260411", "b", "2"]]
    )
  ,
    ( "an ampersand of the bank"
    , open <> "<STMTTRN><DTPOSTED>20260410<TRNAMT>-1<MEMO>B&REG LTDA &lt;1&gt; &#233;</STMTTRN>"
    , [["20260410", "B&REG LTDA <1> é", "", "1"]]
    )
  , ("no description", open <> "<STMTTRN><TRNAMT>1</STMTTRN>", [["", "Sem descrição", "1"]])
  , ("no transaction", open, [])
  ]
