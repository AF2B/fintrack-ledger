-- | The routes of the categories.
module FinTrack.Ledger.Api.Categories
  ( CategoryRoutes
  , categoryRoutes
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, object, (.=))
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import FinTrack.Category (Builtin (Other), Category (..))
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Category (Label, OwnedCategory, checkNew)
import FinTrack.Ledger.Store.Categories qualified as Categories
import FinTrack.Ledger.Store.Entries qualified as Entries
import FinTrack.Ledger.Suggestion (Suggestions, learn, suggest)
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators
import FinTrack.Service.Problem qualified as Problem
import GHC.Generics (Generic)
import Servant.API
import Servant.Server.Generic (AsServerT)

-- | The categories, and which one an entry probably has.
data CategoryRoutes mode = CategoryRoutes
  { list :: mode :- "categories" :> Get '[JSON] [OwnedCategory]
  , suggestion
      :: mode :- "categories" :> "suggestion" :> QueryParam "description" Text :> Get '[JSON] Value
  , create :: mode :- "categories" :> JsonBody 1 Label :> PostCreated '[JSON] OwnedCategory
  , remove :: mode :- "categories" :> Capture "id" Category :> DeleteNoContent
  }
  deriving stock (Generic)

-- | Answers the routes of the categories.
categoryRoutes :: Dependencies -> Owner -> CategoryRoutes (AsServerT Action)
categoryRoutes dependencies owner =
  CategoryRoutes
    { list = everyCategory dependencies owner
    , suggestion = \description -> do
        categories <- everyCategory dependencies owner
        uses <- liftIO (Entries.categoryUses database owner)
        pure (suggestionFor (learn uses categories) (fromMaybe "" description))
    , create = \label -> do
        valid <- checkNew label `Action.orRefuse` explain
        accepted (Categories.create database owner valid)
    , remove = \case
        -- Nobody can remove a built-in category, so for this route it does not exist.
        Builtin _ -> Action.refuse Problem.notFound
        Custom identifier -> done (Categories.remove database owner identifier)
    }
 where
  database = dependencies.database

-- | The category that an entry probably has. An expense comes first, since it is what people
-- record the most. Without a guess, both fields are null.
suggestionFor :: Suggestions -> Text -> Value
suggestionFor suggestions description =
  object ["category" .= fmap snd guess, "direction" .= fmap fst guess]
 where
  guess =
    find
      ((/= Builtin Other) . snd)
      [(direction, suggest suggestions direction description) | direction <- [Expense, Income]]
