-- | The routes of the entries.
module FinTrack.Ledger.Api.Entries
  ( EntryRoutes
  , entryRoutes
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, object, (.=))
import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Direction (Direction)
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Change (Changes, compareMonths)
import FinTrack.Ledger.Entry (Transaction (..))
import FinTrack.Ledger.Entry qualified as Entry
import FinTrack.Ledger.Month (AccountFilter (..), Filter (..), Found, MonthView, search, viewMonth)
import FinTrack.Ledger.Request
import FinTrack.Ledger.Store.Entries qualified as Entries
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators
import FinTrack.Service.Problem qualified as Problem
import GHC.Generics (Generic)
import Servant.API
import Servant.Server.Generic (AsServerT)

-- | What selects entries. Each condition is optional, and all of them apply together.
type Filtered route =
  QueryParam "search" Text
    :> QueryParam "tag" Text
    :> QueryParam "account" AccountChosen
    :> QueryParam "category" Category
    :> QueryParam "direction" Direction
    :> QueryParam "from" Date
    :> QueryParam "to" Date
    :> route

-- | The entries of each month, and what a person does to one or to many of them.
data EntryRoutes mode = EntryRoutes
  { months :: mode :- "months" :> Get '[JSON] Value
  , changes :: mode :- "months" :> Capture "month" Month :> "changes" :> Get '[JSON] Changes
  , month :: mode :- "transactions" :> InMonth :> Filtered (Get '[JSON] MonthView)
  , searchAll :: mode :- "transactions" :> "search" :> Filtered (Get '[JSON] Found)
  , create
      :: mode :- "transactions" :> RequestKey :> JsonBody 1 EntryContent :> PostCreated '[JSON] Transaction
  , update :: mode :- "transactions" :> Id :> JsonBody 1 EntryContent :> PutNoContent
  , delete :: mode :- "transactions" :> Id :> DeleteNoContent
  , takeBack :: mode :- "transactions" :> Id :> "restore" :> PostNoContent
  , clear :: mode :- "transactions" :> DeleteNoContent
  , createMany :: mode :- "transactions" :> "batch" :> RequestKey :> JsonBody 32 Batch :> PostNoContent
  , setCategory :: mode :- "transactions" :> "category" :> JsonBody 1 CategoryChoice :> PostNoContent
  , setAccount :: mode :- "transactions" :> "account" :> JsonBody 1 AccountChoice :> PostNoContent
  , deleteMany :: mode :- "transactions" :> "delete" :> JsonBody 1 Selection :> PostNoContent
  , takeBackMany :: mode :- "transactions" :> "restore" :> JsonBody 1 Selection :> PostNoContent
  }
  deriving stock (Generic)

-- | Answers the routes of the entries.
entryRoutes :: Dependencies -> Owner -> EntryRoutes (AsServerT Action)
entryRoutes dependencies owner =
  EntryRoutes
    { months = do
        today <- currentDay dependencies
        monthsToOpen (Calendar.monthOf today) <$> liftIO (Entries.months database owner)
    , changes = \month -> do
        today <- currentDay dependencies
        compareMonths today month <$> entriesOf month <*> entriesOf (Calendar.addMonths (-1) month)
    , month = \month -> filtered $ \wanted -> viewMonth month wanted <$> liftIO (Entries.ofMonth database owner month)
    , searchAll = filtered $ \wanted -> search wanted <$> liftIO (Entries.ofEveryMonth database owner)
    , create = \request content -> do
        entry <- checkedEntry content
        accepted (Entries.create database owner request entry)
    , update = \identifier content -> do
        entry <- checkedEntry content
        done (Entries.update database owner identifier entry)
    , delete = \identifier -> done (Entries.delete database owner [identifier])
    , takeBack = \identifier -> done (Entries.takeBack database owner [identifier])
    , clear = done (Entries.clear database owner)
    , createMany = \request batch -> do
        entries <- checkedBatch batch
        done (Entries.createBatch database owner request entries)
    , setCategory = \choice -> do
        entries <- selected choice.entries
        category <- checked (maybe (Left ["category"]) Right choice.category)
        done (Entries.setCategory database owner entries category)
    , setAccount = \choice -> do
        entries <- selected choice.entries
        done (Entries.setAccount database owner entries choice.account)
    , deleteMany = \(Selection entries) -> selected entries >>= done . Entries.delete database owner
    , takeBackMany = \(Selection entries) -> selected entries >>= done . Entries.takeBack database owner
    }
 where
  database = dependencies.database
  entriesOf month = map (.entry) <$> liftIO (Entries.ofMonth database owner month)

-- | The months that a person can open, from the newest: every one with entries, and always the
-- current one and the next, to plan it.
monthsToOpen :: Month -> [Month] -> Value
monthsToOpen current recorded = object ["current" .= current, "months" .= sortOn Down (nubOrd months)]
 where
  months = current : Calendar.addMonths 1 current : recorded

-- | Gives an action the filter that the parameters describe.
filtered
  :: (Filter -> Action a)
  -> Maybe Text
  -> Maybe Text
  -> Maybe AccountChosen
  -> Maybe Category
  -> Maybe Direction
  -> Maybe Date
  -> Maybe Date
  -> Action a
filtered action text tag account category direction from to =
  action
    Filter
      { text = fromMaybe "" text
      , tag
      , account = maybe AnyAccount (\(AccountChosen chosen) -> chosen) account
      , category
      , direction
      , from
      , to
      }

checkedEntry :: EntryContent -> Action Entry.Entry
checkedEntry (EntryContent draft) = checked (Entry.check draft)

-- | Accepts every entry, or none.
checkedBatch :: Batch -> Action [Entry.Entry]
checkedBatch (Batch contents)
  | null contents || length contents > maximumBatch = invalid ["entries"]
  | otherwise = case partitionEithers [Entry.check draft | EntryContent draft <- contents] of
      ([], entries) -> pure entries
      (problems, _) -> invalid (nubOrd (concat problems))
 where
  invalid = Action.refuseWith . Problem.invalidFields
