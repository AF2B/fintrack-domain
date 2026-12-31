-- | Reads the @.xls@ files of Excel 97 to 2003. The names of the records are the ones of
-- [MS-XLS], the public specification of Microsoft.
module FinTrack.Table.OldWorkbook
  ( readSheets
  )
where

import Control.Monad (foldM)
import Data.Bits (complement, shiftL, shiftR, testBit, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (find)
import Data.Scientific (fromFloatDigits)
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Word (Word64)
import FinTrack.Decimal qualified as Decimal
import FinTrack.Table.Binary (byteAt, doubleAt, signed32At, word16At, word32At)
import FinTrack.Table.Compound (Stream (..))
import FinTrack.Table.Compound qualified as Compound
import FinTrack.Table.OldText qualified as OldText
import FinTrack.Table.Sheet
import GHC.Float (castWord64ToDouble)

-- | Reads the visible sheets of the file.
readSheets :: ByteString -> Either TableError [Sheet]
readSheets content = do
  stream <- workbookStream (Compound.streams content)
  workbook <- readGlobals (recordsFrom 0 stream)
  sheetsOf <$> foldM (readSheet stream workbook) noSheets (reverse workbook.sheets)

workbookStream :: [Stream] -> Either TableError ByteString
workbookStream streams
  | any ((== "EncryptedPackage") . (.name)) streams = Left Protected -- a new file, with a password
  | otherwise =
      maybe
        (Left (Unreadable "no workbook inside"))
        (Right . (.content))
        (find ((== "Workbook") . (.name)) streams)

-- | What the sheets share.
data Workbook = Workbook
  { sheets :: [Listed]
  -- ^ the last one first
  , strings :: Vector Text
  , isFrom1904 :: Bool
  }

-- | Where a visible sheet starts.
data Listed = Listed
  { name :: Text
  , position :: Int
  }

-- | A piece of the file.
data Record = Record
  { kind :: Kind
  , body :: ByteString
  }

-- | The records that matter here.
data Kind
  = BeginningOfFile
  | EndOfFile
  | Date1904
  | FilePass
  | BoundSheet
  | SharedStrings
  | Continue
  | LabelShared
  | Label
  | Number
  | Compressed
  | ManyCompressed
  | Formula
  | FormulaText
  | -- | The text that alike formulas share.
    SharedFormula
  | OtherKind
  deriving stock (Eq)

kindOf :: Int -> Kind
kindOf = \case
  0x0809 -> BeginningOfFile
  0x000A -> EndOfFile
  0x0022 -> Date1904
  0x002F -> FilePass
  0x0085 -> BoundSheet
  0x00FC -> SharedStrings
  0x003C -> Continue
  0x00FD -> LabelShared
  0x0204 -> Label
  0x0203 -> Number
  0x027E -> Compressed
  0x00BD -> ManyCompressed
  0x0006 -> Formula
  0x0207 -> FormulaText
  0x04BC -> SharedFormula
  0x0221 -> SharedFormula
  0x0236 -> SharedFormula
  _ -> OtherKind

-- | The records from a position to the end of the stream.
recordsFrom :: Int -> ByteString -> [Record]
recordsFrom position stream
  | Bytes.length rest < headerSize || Bytes.length body < size = []
  | otherwise =
      Record{kind = kindOf (word16At 0 rest), body} : recordsFrom (position + headerSize + size) stream
 where
  headerSize = 4
  rest = Bytes.drop position stream
  size = word16At 2 rest
  body = Bytes.take size (Bytes.drop headerSize rest)

readGlobals :: [Record] -> Either TableError Workbook
readGlobals = \case
  first : records | first.kind == BeginningOfFile, word16At 0 first.body == excel97 -> go records noGlobals
  _ -> Left (Unreadable "older than Excel 97")
 where
  excel97 = 0x0600
  noGlobals = Workbook{sheets = [], strings = Vector.empty, isFrom1904 = False}
  go records workbook = case records of
    [] -> Right workbook
    record : rest -> case record.kind of
      EndOfFile -> Right workbook
      FilePass -> Left Protected
      Date1904 -> go rest workbook{isFrom1904 = word16At 0 record.body == 1}
      BoundSheet -> go rest workbook{sheets = listed record.body <> workbook.sheets}
      SharedStrings ->
        let (continuations, others) = span ((== Continue) . (.kind)) rest
         in go others workbook{strings = OldText.many (map (.body) (record : continuations))}
      _ -> go rest workbook

-- | Keeps the visible sheets of cells: there are also charts and macros.
listed :: ByteString -> [Listed]
listed body
  | Bytes.length body < headerSize || byteAt 4 body /= 0 || byteAt 5 body /= 0 = []
  | otherwise =
      [Listed{name = OldText.short (Bytes.drop headerSize body), position = word32At 0 body}]
 where
  headerSize = 6

readSheet :: ByteString -> Workbook -> Builder -> Listed -> Either TableError Builder
readSheet stream workbook builder sheet
  | sheet.position > Bytes.length stream = Left (Unreadable "a sheet out of the file")
  | otherwise =
      foldM addLine (openSheet sheet.name workbook.isFrom1904 builder) (IntMap.toAscList grid)
 where
  grid = gridOf (cellsOf workbook.strings 0 (recordsFrom sheet.position stream))
  addLine current (line, cells) = addRow (line + 1) (fillGaps cells) current

data Placed = Placed
  { line :: Int
  , column :: Int
  , cell :: Cell
  }

-- | The cells by line and by column. They come line by line in most files, but nothing
-- requires it.
gridOf :: [Placed] -> IntMap (IntMap Cell)
gridOf = foldl' place IntMap.empty
 where
  place grid placed
    | placed.column >= maximumColumns = grid
    | otherwise = IntMap.insertWith (<>) placed.line (IntMap.singleton placed.column placed.cell) grid

fillGaps :: IntMap Cell -> [Cell]
fillGaps cells = case IntMap.lookupMax cells of
  Nothing -> []
  Just (lastColumn, _) -> [IntMap.findWithDefault emptyCell column cells | column <- [0 .. lastColumn]]

-- | The cells of a sheet, up to its end. A chart inside it has a start and an end of its
-- own.
cellsOf
  :: Vector Text
  -- ^ the texts that the cells share
  -> Int
  -- ^ how many starts have no end yet
  -> [Record]
  -> [Placed]
cellsOf strings depth = \case
  [] -> []
  record : rest -> case record.kind of
    BeginningOfFile -> cellsOf strings (depth + 1) rest
    EndOfFile
      | depth <= 1 -> []
      | otherwise -> cellsOf strings (depth - 1) rest
    _
      | depth == (1 :: Int) -> placedIn strings record rest <> cellsOf strings depth rest
      | otherwise -> cellsOf strings depth rest

-- | The cells of a record. The other records are formats, errors and everything else
-- that a sheet has.
placedIn :: Vector Text -> Record -> [Record] -> [Placed]
placedIn strings record rest
  | Bytes.length record.body < headerSize = []
  | otherwise = case record.kind of
      LabelShared -> maybe [] (at 0 . textCell) (strings Vector.!? word32At headerSize record.body)
      Label -> at 0 (textCell (OldText.one (Bytes.drop headerSize record.body)))
      Number -> at 0 (fromDouble (doubleAt headerSize record.body))
      Compressed -> at 0 (fromDouble (expand (Bytes.drop headerSize record.body)))
      ManyCompressed -> concat (zipWith at [0 ..] (manyCompressed record.body))
      Formula -> maybe [] (at 0) (resultOf (Bytes.drop headerSize record.body) rest)
      _ -> []
 where
  headerSize = 6 -- line, column and format
  at offset cell = [Placed{line = word16At 0 record.body, column = word16At 2 record.body + offset, cell}]

-- | The numbers of a record with many: a format and a number each, between the position
-- of the first one and the column of the last.
manyCompressed :: ByteString -> [Cell]
manyCompressed body = [fromDouble (expand (Bytes.drop (start + 2) body)) | start <- [4, 10 .. Bytes.length body - 8]]

-- | The result of a formula. A text comes in the next record that is not of a formula.
resultOf :: ByteString -> [Record] -> Maybe Cell
resultOf result rest
  | word16At 6 result /= isNotNumber = Just (fromDouble (doubleAt 0 result))
  | byteAt 0 result /= isText = Nothing
  | otherwise = case dropShared rest of
      next : _ | next.kind == FormulaText -> Just (textCell (OldText.one next.body))
      _ -> Nothing
 where
  isNotNumber = 0xFFFF
  isText = 0
  -- A cell has at most one of them.
  dropShared = \case
    next : others | next.kind == SharedFormula -> others
    records -> records

fromDouble :: Double -> Cell
fromDouble number
  | isNaN number || isInfinite number = emptyCell
  | otherwise = numberCell (Decimal.render (fromFloatDigits number))

-- | The number that a cell keeps in 32 bits: 30 of them, and two flags.
expand :: ByteString -> Double
expand content = if testBit compressed hundredthsFlag then number / 100 else number
 where
  compressed = word32At 0 content
  (hundredthsFlag, integerFlag) = (0, 1)
  number
    | testBit compressed integerFlag = fromIntegral (signed32At 0 content `shiftR` 2)
    | otherwise = castWord64ToDouble (fromIntegral (compressed .&. complement 3) `shiftL` 32 :: Word64)
