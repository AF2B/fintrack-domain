-- | Reads the spreadsheets that people have: files of Excel, new and old, and of
-- LibreOffice, texts with separators and the OFX statements of banks. It returns cells
-- and what they mean as money and dates; what each column is for belongs to who calls
-- it. It does no I/O: the whole file comes in memory.
module FinTrack.Table
  ( readSheets
  , Sheet (..)
  , Row (..)
  , Cell (..)
  , cellAt
  , TableError (..)
  , maximumRows
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import FinTrack.Table.Archive qualified as Archive
import FinTrack.Table.Compound qualified as Compound
import FinTrack.Table.Document qualified as Document
import FinTrack.Table.OldWorkbook qualified as OldWorkbook
import FinTrack.Table.Plain qualified as Plain
import FinTrack.Table.Sheet
import FinTrack.Table.Workbook qualified as Workbook

-- | Reads the visible sheets of a file. The content tells its kind, not the name: many
-- banks give the name @.xls@ to something else.
readSheets :: ByteString -> Either TableError [Sheet]
readSheets content
  | Archive.signature `Bytes.isPrefixOf` content = do
      archive <- Archive.open content
      if Document.isDocument archive then Document.readSheets archive else Workbook.readSheets archive
  | Compound.signature `Bytes.isPrefixOf` content = OldWorkbook.readSheets content
  | otherwise = Plain.readSheets content
