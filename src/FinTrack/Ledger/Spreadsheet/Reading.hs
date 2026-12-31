-- | Reads the entries of any spreadsheet, whoever made it: the columns are found by their
-- names.
module FinTrack.Ledger.Spreadsheet.Reading
  ( Known (..)
  , readFrom
  , unknownAccount
  )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Either (partitionEithers)
import Data.Foldable (asum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import FinTrack.Category (Builtin (Other), Category (..), Info (..), infoOf)
import FinTrack.Category qualified as Category
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Account (Account (..), Details (..), byName)
import FinTrack.Ledger.Account qualified as Account
import FinTrack.Ledger.Category (OwnedCategory (..))
import FinTrack.Ledger.Check (maximumDescription, maximumNote)
import FinTrack.Ledger.Entry (Draft (..), Entry)
import FinTrack.Ledger.Entry qualified as Entry
import FinTrack.Ledger.Review (UnknownAccount (..))
import FinTrack.Ledger.Spreadsheet.Layout
import FinTrack.Ledger.Spreadsheet.Words (Column (..))
import FinTrack.Ledger.Spreadsheet.Words qualified as Words
import FinTrack.Ledger.Suggestion (Suggestions, suggest)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Problem (LineError (..), Place (..))
import FinTrack.Table (Cell (..), Row (..), Sheet (..), explain, readSheets)
import FinTrack.Table.Date qualified as Date
import FinTrack.Table.Header qualified as Header
import FinTrack.Table.Name (fold)

-- | What the ledger knows about the owner of a file.
data Known = Known
  { categories :: [OwnedCategory]
  -- ^ every one, the removed ones included
  , accounts :: [Account]
  -- ^ every one, the removed ones included
  , suggestions :: Suggestions
  -- ^ find the category of a line that names none
  }

-- | Reads a file, all of it or nothing.
--
-- A category that the owner does not have is not a problem: the entry goes to 'Other', and
-- its note keeps the name. The note also keeps the name of an unknown account.
readFrom
  :: Known
  -> Text
  -- ^ the name of the file, to report its problems
  -> ByteString
  -> Either [LineError] [Entry]
  -- ^ every problem, or the entries
readFrom known name content = do
  sheets <- first (wholeFile . explain) (readSheets content)
  entries <- case chosen (withLayouts sheets) of
    [] -> Left (wholeFile "nenhuma aba tem uma coluna de data e uma de valor")
    [(_, layout)] -> readLines finder name layout
    many -> gathered [readLines finder (name <> " (" <> sheet <> ")") layout | (sheet, layout) <- many]
  if null entries then Left (wholeFile "a planilha não tem lançamentos") else Right entries
 where
  finder = finderOf known
  withLayouts sheets = [(sheet.name, layout) | sheet <- sheets, Just layout <- [layoutOf sheet]]
  wholeFile problem = [LineError{place = InFile name, line = 0, column = problem}]

-- | A file of FinTrack has the entries in one sheet, and the others only repeat them in
-- another way.
chosen :: [(Text, Layout)] -> [(Text, Layout)]
chosen layouts = case filter ((== Words.entriesSheet) . fst) layouts of
  own : _ -> [own]
  [] -> layouts

-- | Everything that was read, or every problem.
gathered :: [Either [problem] [item]] -> Either [problem] [item]
gathered results = case partitionEithers results of
  ([], items) -> Right (concat items)
  (problems, _) -> Left (concat problems)

readLines :: Finder -> Text -> Layout -> Either [LineError] [Entry]
readLines finder source layout =
  gathered
    [ pure <$> readLine finder source layout row
    | row <- Header.rowsBelow layout.header
    , isEntry layout row
    ]

-- | Leaves out the lines that nobody would call an entry: sums, balances, a header that
-- repeats on each page and the notes of the bank at the end. Banks also list what moved no
-- money, such as a waived fee.
isEntry :: Layout -> Row -> Bool
isEntry layout row
  -- A sum, or the number of a line that was left blank.
  | Text.null date && Text.null description = False
  | row.cells == (Header.titles layout.header).cells = False
  | isSum = False
  -- Typed by a person: anything that is missing is a mistake.
  | hasColumn layout Words.category && layout.signs /= ByCard = True
  | otherwise =
      any movesMoney [Words.amount, Words.credit, Words.debit] && not (Words.isBalance description)
 where
  date = (cellIn layout Words.date row).text
  description = (cellIn layout Words.description row).text
  hasDate = isJust (Date.parse layout.dates (cellIn layout Words.date row))
  isSum = not hasDate && (Words.isTotal date || Words.isTotal description)
  -- The person must know about an amount that nobody can read.
  movesMoney column =
    not (Text.null (cellIn layout column row).text) && amountIn layout column row /= Just Money.zero

-- | What cannot be read stays empty: the rules of the entry then report it together with
-- everything else.
readLine :: Finder -> Text -> Layout -> Row -> Either [LineError] Entry
readLine finder source layout row = first (map problemIn) (Entry.check draft)
 where
  textIn column = (cellIn layout column row).text
  (category, categoryNote) = categoryOf finder (textIn Words.category) (textIn Words.note)
  (description, descriptionNote) = fitted (descriptionOf layout row) categoryNote
  -- The last part of the note: 'unknownAccount' reads it back.
  (account, note) = accountOf finder (textIn Words.account) descriptionNote
  (direction, amount) = moneyOf layout category.isIncome row
  draft =
    Draft
      { description
      , category = Just (if Text.null (textIn Words.category) then suggested else category.category)
      , direction
      , amount
      , date = Date.parse layout.dates (cellIn layout Words.date row)
      , note
      , account
      }
  suggested = maybe (Builtin Other) (\known -> suggest finder.suggestions known description) direction
  problemIn field = LineError{place = InFile source, line = row.number, column = columnOf layout field}

-- | The category names the entry when nothing else does. The line only has a problem when
-- the file has descriptions and this one is missing.
descriptionOf :: Layout -> Row -> Text
descriptionOf layout row
  | not (Text.null description) = description
  | not (Text.null category) = category
  | hasColumn layout Words.description = ""
  | otherwise = "Lançamento"
 where
  description = (cellIn layout Words.description row).text
  category = (cellIn layout Words.category row).text

-- | Shortens a description that is too long. The note then keeps the whole one.
fitted :: Text -> Text -> (Text, Text)
fitted description note
  | Text.length description <= maximumDescription = (description, note)
  | otherwise = (Text.take maximumDescription description, withNote note description)

-- | Adds a text to the note of a line, unless both do not fit.
withNote :: Text -> Text -> Text
withNote note added
  | Text.length kept > maximumNote = note
  | otherwise = kept
 where
  kept = if Text.null note then added else note <> noteSeparator <> added

noteSeparator, unknownCategoryNote, unknownAccountNote :: Text
noteSeparator = " · "
unknownCategoryNote = "Categoria no arquivo: "
unknownAccountNote = "Conta no arquivo: "

-- | The category of a line, and its note.
categoryOf :: Finder -> Text -> Text -> (Info, Text)
categoryOf finder name note
  | Text.null name = (infoOf Other, note)
  | otherwise =
      maybe (infoOf Other, withNote note (unknownCategoryNote <> name)) (,note) (findCategory finder name)

-- | The account of a line, and its note. A bank writes the number of the account in every
-- line: that is not a name to keep.
accountOf :: Finder -> Text -> Text -> (Maybe UUID, Text)
accountOf finder name note
  | Text.null name || isJust found || startsWithDigit = (found, note)
  | otherwise = (Nothing, withNote note (unknownAccountNote <> name))
 where
  found = findAccount finder name
  startsWithDigit = maybe False (isDigit . fst) (Text.uncons name)

-- | Reads back the account that a note keeps because the owner does not have it. There is
-- none when it could not be created.
unknownAccount :: Text -> Maybe UnknownAccount
unknownAccount note = do
  let (before, name) = Text.breakOnEnd unknownAccountNote note
  start <- Text.stripSuffix unknownAccountNote before
  -- A person may have written it in the middle of a sentence.
  rest <- if Text.null start then Just "" else Text.stripSuffix noteSeparator start
  details <-
    either (const Nothing) Just (Account.check Details{name, initial = Money.zero, card = Nothing})
  pure UnknownAccount{name = details.name, note = rest}

-- | The direction and the amount of a line. What is not clear is absent, or zero.
moneyOf
  :: Layout
  -> Bool
  -- ^ whether the category is only for money that comes in
  -> Row
  -> (Maybe Direction, Cents)
moneyOf layout isIncome row = case layout.signs of
  ByWord -> worded (Words.directionNamed (cellIn layout Words.direction row).text) amount
  ByColumn -> divided (amountOf Words.credit) (amountOf Words.debit)
  ByMinus -> signed amount
  ByCard -> signed (Money.negate amount)
  BySpending -> (Just (if isIncome then Income else Expense), amount)
 where
  amount = amountOf Words.amount
  amountOf column = fromMaybe Money.zero (amountIn layout column row)

-- | Accepts the minus of an expense, which the word already tells. In what comes in, it
-- contradicts the word.
worded :: Maybe Direction -> Cents -> (Maybe Direction, Cents)
worded direction amount = case direction of
  Just Expense -> (direction, Money.magnitude amount)
  _ -> (direction, amount)

signed :: Cents -> (Maybe Direction, Cents)
signed amount
  | amount < Money.zero = (Just Expense, Money.negate amount)
  | otherwise = (Just Income, amount)

-- | Reads the amount from the column that has one. The other may be empty or zero, but a line
-- with both is not one entry.
divided :: Cents -> Cents -> (Maybe Direction, Cents)
divided credit debit
  | credit /= Money.zero && debit /= Money.zero = (Just Expense, Money.zero)
  | credit /= Money.zero = (Just Income, credit)
  | otherwise = worded (Just Expense) debit

-- | Names the column of a field as the file does, or by its usual name.
columnOf :: Layout -> Text -> Text
columnOf layout field = fromMaybe column.usual (asum (map (titleOf layout) (column : others)))
 where
  (column, others) = case field of
    "date" -> (Words.date, [])
    "description" -> (Words.description, [])
    "category" -> (Words.category, [])
    "direction" -> (Words.direction, [])
    "note" -> (Words.note, [])
    _ -> (Words.amount, [Words.debit, Words.credit])

-- | Finds what a cell names.
data Finder = Finder
  { categoriesByName :: Map Text Info
  , categoriesByCode :: Map Text Info
  , accountsByName :: Map Text UUID
  -- ^ two accounts may only differ in an accent
  , accountsByKey :: Map Text UUID
  , suggestions :: Suggestions
  }

finderOf :: Known -> Finder
finderOf known =
  Finder
    { categoriesByName =
        Map.fromList [(nameKey one.info.label, one.info) | one <- currentLast known.categories]
    , categoriesByCode =
        Map.fromList [(Category.code one.info.category, one.info) | one <- known.categories]
    , accountsByName = byName known.accounts
    , accountsByKey =
        Map.fromList [(nameKey one.details.name, one.identifier) | one <- currentLast known.accounts]
    , suggestions = known.suggestions
    }
 where
  -- A removed one gives way to a current one with the same name, and the first of each kind
  -- wins: the last one of a list stays in a map.
  currentLast items = reverse (filter (not . (.isRemoved)) items <> filter (.isRemoved) items)

-- | Looks for the exact name first: what the person created wins over what a word usually
-- means.
findCategory :: Finder -> Text -> Maybe Info
findCategory finder name =
  Map.lookup (nameKey name) finder.categoriesByName
    <|> Map.lookup (Text.toLower name) finder.categoriesByCode
    <|> (infoOf <$> Words.categoryNamed name)

findAccount :: Finder -> Text -> Maybe UUID
findAccount finder name =
  Map.lookup (Text.toLower (Text.strip name)) finder.accountsByName
    <|> Map.lookup (nameKey name) finder.accountsByKey

-- | Keeps a name that has only symbols, such as an emoji.
nameKey :: Text -> Text
nameKey name = if Text.null folded then Text.strip name else folded
 where
  folded = fold name
