-- | Measures the reading of a file with ten thousand entries.
module Main (main) where

import Data.ByteString qualified as Bytes
import Data.Text.Encoding (encodeUtf8)
import FinTrack.Table (Sheet (..))
import FinTrack.Table qualified as Table
import Test.Tasty.Bench (bench, bgroup, defaultMain, whnf)

main :: IO ()
main =
  defaultMain
    [ bgroup
        "10,000 lines"
        [bench "text" (whnf countRows text), bench "statement" (whnf countRows statement)]
    ]
 where
  countRows = either (const 0) (sum . map (length . (.rows))) . Table.readSheets
  text =
    Bytes.concat
      (encodeUtf8 "Data;Descrição;Valor\n" : replicate lines' "15/04/2026;Mercado;1.234,56\n")
  statement =
    Bytes.concat
      ("<OFX>" : replicate lines' "<STMTTRN><DTPOSTED>20260410<TRNAMT>-1.50<MEMO>Mercado</STMTTRN>\n")
  lines' = 10_000
