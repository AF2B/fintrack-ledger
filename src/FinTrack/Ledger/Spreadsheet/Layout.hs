-- | Finds out where a sheet keeps each thing, and how it writes it.
module FinTrack.Ledger.Spreadsheet.Layout
  ( Layout (..)
  , Signs (..)
  , layoutOf
  , cellIn
  , hasColumn
  , titleOf
  , amountIn
  )
where

import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import FinTrack.Ledger.Spreadsheet.Words (Column (..))
import FinTrack.Ledger.Spreadsheet.Words qualified as Words
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Table (Cell (..), Row, Sheet)
import FinTrack.Table.Amount qualified as Amount
import FinTrack.Table.Date qualified as Date
import FinTrack.Table.Header (Header)
import FinTrack.Table.Header qualified as Header

-- | What the lines of a sheet share.
data Layout = Layout
  { header :: Header
  , dates :: Date.Convention
  , amounts :: Amount.Convention
  , signs :: Signs
  }

-- | How a sheet tells the direction of an entry.
data Signs
  = -- | A column says it.
    ByWord
  | -- | One column has what comes in, and another has what goes out.
    ByColumn
  | -- | What goes out is negative.
    ByMinus
  | -- | The statement of a credit card: what was spent is positive.
    ByCard
  | -- | Every amount is positive, and nothing tells the direction.
    BySpending
  deriving stock (Eq, Show)

-- | Looks for the first line that names a date and an amount, and learns from the whole
-- sheet what one line does not tell. Nothing means that the sheet has no entries.
layoutOf :: Sheet -> Maybe Layout
layoutOf sheet = learn <$> Header.find hasEntries sheet
 where
  hasEntries header =
    header `has` Words.date && any (has header) [Words.amount, Words.credit, Words.debit]
  learn header = Layout{header, dates, amounts, signs = signsOf header dates amounts sheet}
   where
    dates = maybe Date.brazilian (`Date.conventionOf` sheet) (Header.position header Words.date.names)
    amounts = amountsOf header sheet [Words.amount, Words.credit, Words.debit]

has :: Header -> Column -> Bool
has header column = Header.hasColumn header column.names

amountsOf :: Header -> Sheet -> [Column] -> Amount.Convention
amountsOf header sheet columns =
  Amount.conventionOf (mapMaybe (Header.position header . (.names)) columns) sheet

-- | The cell of a line in a column.
cellIn :: Layout -> Column -> Row -> Cell
cellIn layout column = Header.cellOf layout.header column.names

-- | Whether the sheet has a column.
hasColumn :: Layout -> Column -> Bool
hasColumn layout = has layout.header

-- | The name of a column as the file writes it.
titleOf :: Layout -> Column -> Maybe Text
titleOf layout column = Header.titleOf layout.header column.names

-- | The amount of a line in a column. Nothing means that the cell has none.
amountIn :: Layout -> Column -> Row -> Maybe Cents
amountIn layout column = Amount.parse layout.amounts . cellIn layout column

signsOf :: Header -> Date.Convention -> Amount.Convention -> Sheet -> Signs
signsOf header dates amounts sheet
  | not (header `has` Words.amount) = ByColumn
  | any (isJust . Words.directionNamed . (.text) . cell Words.direction) lines' = ByWord
  | isCard = ByCard
  | any isNegative lines' = ByMinus
  -- It would have a minus, had anything gone out.
  | balanceRises amounts header sheet = ByMinus
  -- No word is known, so every line reports it.
  | header `has` Words.direction = ByWord
  | otherwise = BySpending
 where
  lines' = Header.rowsBelow header
  cell column = Header.cellOf header column.names
  -- No other statement uses these names together, nor tells the last digits of a card.
  isCard =
    map (titleIn header) [Words.date, Words.description, Words.amount]
      == map Just ["date", "title", "amount"]
      || Header.hasColumn header ["final do cartao"]
  -- Only an entry counts: a list of expenses may end with a negative sum.
  isNegative row =
    isJust (Date.parse dates (cell Words.date row))
      && not (Words.isBalance (cell Words.description row).text)
      && maybe False (< Money.zero) (Amount.parse amounts (cell Words.amount row))

titleIn :: Header -> Column -> Maybe Text
titleIn header column = Header.titleOf header column.names

-- | Whether each amount was added to the balance of the line before, or of the line after
-- when the newest comes first. It is false when the sheet has no balance, or when the
-- amounts could also have been taken away.
balanceRises :: Amount.Convention -> Header -> Sheet -> Bool
balanceRises amounts header sheet =
  any (.rises) [oldestFirst, newestFirst] && not (any (.falls) [oldestFirst, newestFirst])
 where
  balances = amountsOf header sheet [Words.balance]
  cell column = Header.cellOf header column.names
  -- A line without an amount, such as the balance of before, adds nothing.
  balanced row = do
    balance <- Amount.parse balances (cell Words.balance row)
    pure Balanced{amount = fromMaybe Money.zero (Amount.parse amounts (cell Words.amount row)), balance}
  known = mapMaybe balanced (Header.rowsBelow header)
  oldestFirst = trendOf known
  newestFirst = trendOf (reverse known)

-- | A line with the balance that it left.
data Balanced = Balanced
  { amount :: Cents
  , balance :: Cents
  }

-- | What every line of a sheet did to the balance.
data Trend = Trend
  { rises :: Bool
  , falls :: Bool
  }

-- | Compares each line with the one before it in time.
trendOf :: [Balanced] -> Trend
trendOf known =
  Trend
    { rises = isMoving && and [change == amount | (change, amount) <- steps]
    , falls = isMoving && and [change == Money.negate amount | (change, amount) <- steps]
    }
 where
  steps =
    zipWith
      (\before after -> (Money.subtract before.balance after.balance, after.amount))
      known
      (drop 1 known)
  isMoving = any ((/= Money.zero) . snd) steps
