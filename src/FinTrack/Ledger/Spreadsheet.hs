-- | Writes the entries in a file of Excel, which the reader accepts back.
module FinTrack.Ledger.Spreadsheet
  ( write
  )
where

import Data.ByteString.Lazy (LazyByteString)
import Data.Map.Strict qualified as Map
import FinTrack.Category (Info (..))
import FinTrack.Direction (Direction (..))
import FinTrack.Direction qualified as Direction
import FinTrack.Ledger.Account (Account (..), Details (..))
import FinTrack.Ledger.Category (OwnedCategory (..))
import FinTrack.Ledger.Entry (Entry (..))
import FinTrack.Ledger.Spreadsheet.Words (Column (..), entriesSheet)
import FinTrack.Ledger.Spreadsheet.Words qualified as Words
import FinTrack.Ledger.Summary (Summary (..), summarize)
import FinTrack.Table.Writing (CellOut (..), SheetOut (..), workbook)

-- | Creates a file with a sheet of entries and a sheet of totals.
write
  :: [Entry]
  -- ^ in the order to write
  -> [OwnedCategory]
  -- ^ every one that the entries may have
  -> [Account]
  -- ^ every one that the entries may have
  -> LazyByteString
write entries categories accounts = workbook [entriesSheetOf entries categories accounts, totalsSheet (summarize entries)]

entriesSheetOf :: [Entry] -> [OwnedCategory] -> [Account] -> SheetOut
entriesSheetOf entries categories accounts =
  SheetOut
    { name = entriesSheet
    , widths = numberWidth : map (const textWidth) columns
    , rows = (Heading "#" : map (Heading . (.usual)) columns) : zipWith line [1 ..] entries
    }
 where
  columns =
    [ Words.date
    , Words.description
    , Words.category
    , Words.direction
    , Words.amount
    , Words.note
    , Words.account
    ]
  line number entry =
    [ Count number
    , Day entry.date
    , Label entry.description
    , Label (Map.findWithDefault "" entry.category categoryNames)
    , Label (Direction.label entry.direction)
    , Amount entry.amount
    , Label entry.note
    , Label (maybe "" (\account -> Map.findWithDefault "" account accountNames) entry.account)
    ]
  categoryNames = Map.fromList [(one.info.category, one.info.label) | one <- categories]
  accountNames = Map.fromList [(one.identifier, one.details.name) | one <- accounts]

totalsSheet :: Summary -> SheetOut
totalsSheet summary =
  SheetOut
    { name = "Resumo"
    , widths = [textWidth, textWidth]
    , rows =
        [ [Heading "Métrica", Heading "Valor (R$)"]
        , [totalOf Income, Amount summary.income]
        , [totalOf Expense, Amount summary.expense]
        , [Label "Saldo Final", Amount summary.balance]
        ]
    }
 where
  totalOf direction = Label ("Total " <> Direction.label direction <> "s")

-- | In letters.
numberWidth, textWidth :: Int
numberWidth = 9
textWidth = 28
