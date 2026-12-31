-- | Tags that a person writes in a note, as in @#férias@.
module FinTrack.Ledger.Tag
  ( tagsOf
  , mark
  , hasTag
  , TagTotal (..)
  , totalTags
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Char (GeneralCategory (DecimalNumber, NonSpacingMark), generalCategory, isAlpha)
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Ledger.Entry (Entry (..))
import FinTrack.Ledger.Summary (Totals (..), totalOf)
import FinTrack.Ledger.Words (plain)
import FinTrack.Money (Cents)

-- | The tags of a note, in lower case, without the mark and in the order they were
-- written. A tag that repeats, with or without accents, comes once.
--
-- A tag has at least one letter, so that @pedido #123@ has none.
tagsOf :: Text -> [Text]
tagsOf note = nubOrdOn plain (concat (zipWith tagAfter pieces (drop 1 pieces)))
 where
  pieces = Text.splitOn (Text.singleton mark) note

-- | The mark that starts a tag.
mark :: Char
mark = '#'

-- | The tag right after a mark, if there is one.
tagAfter
  :: Text
  -- ^ what comes before the mark: a tag does not start in the middle of a word
  -> Text
  -- ^ what comes after it
  -> [Text]
tagAfter before after
  | endsInWord before || not (Text.any isAlpha tag) = []
  | otherwise = [Text.toLower tag]
 where
  tag = Text.takeWhile isTagLetter after
  endsInWord = maybe False (isTagLetter . snd) . Text.unsnoc

-- | Accents may come as a mark after the letter.
isTagLetter :: Char -> Bool
isTagLetter letter =
  letter == '-'
    || letter == '_'
    || isAlpha letter
    || generalCategory letter `elem` [DecimalNumber, NonSpacingMark]

-- | Whether a note has a tag, whatever its case and accents.
hasTag :: Text -> Text -> Bool
hasTag wanted note = plain wanted `elem` map plain (tagsOf note)

-- | What the entries with one tag add up to. An entry with two tags counts in both, so
-- the totals of the tags do not add up to the month.
data TagTotal = TagTotal
  { tag :: Text
  -- ^ as it was written for the first time
  , count :: Int
  , income :: Cents
  , expense :: Cents
  }
  deriving stock (Eq, Show)

-- | Adds up the entries of each tag, from the largest total to the smallest.
totalTags :: [Entry] -> [TagTotal]
totalTags entries =
  sortOn (\tagged -> (Down (tagged.income <> tagged.expense), tagged.tag)) (Map.elems totals)
 where
  totals =
    Map.fromListWith
      (flip join)
      [(plain tag, one tag entry) | entry <- entries, tag <- tagsOf entry.note]

one :: Text -> Entry -> TagTotal
one tag entry = TagTotal{tag, count = 1, income = totals.income, expense = totals.expense}
 where
  totals = totalOf entry.direction entry.amount

join :: TagTotal -> TagTotal -> TagTotal
join first second =
  TagTotal
    { tag = first.tag
    , count = first.count + second.count
    , income = first.income <> second.income
    , expense = first.expense <> second.expense
    }

instance ToJSON TagTotal where
  toJSON tagged =
    object
      [ "tag" .= tagged.tag
      , "count" .= tagged.count
      , "income_cents" .= tagged.income
      , "expense_cents" .= tagged.expense
      ]
