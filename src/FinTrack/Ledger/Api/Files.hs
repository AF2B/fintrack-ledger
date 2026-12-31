-- | The routes of the spreadsheets and of the history that they and the closed months make.
module FinTrack.Ledger.Api.Files
  ( FileRoutes
  , fileRoutes
  )
where

import Control.Applicative ((<|>))
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, object, (.=))
import Data.Either (partitionEithers)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Calendar (Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Account (Account, AccountBalance (..))
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Archive (History, ImportedFile (..), closingName, viewHistory)
import FinTrack.Ledger.Entry (Entry (..), Transaction (..))
import FinTrack.Ledger.Review (ReviewedEntry (..), reviewFiles)
import FinTrack.Ledger.Spreadsheet qualified as Spreadsheet
import FinTrack.Ledger.Spreadsheet.Reading (Known (..), readFrom, unknownAccount)
import FinTrack.Ledger.Store.Accounts qualified as Accounts
import FinTrack.Ledger.Store.Archives qualified as Archives
import FinTrack.Ledger.Store.Entries qualified as Entries
import FinTrack.Ledger.Suggestion qualified as Suggestion
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators
import FinTrack.Service.Http.File (File (..), Purpose (..), SendFile, excel)
import FinTrack.Service.Problem (LineError (..), Place (..))
import FinTrack.Service.Problem qualified as Problem
import GHC.Generics (Generic)
import Servant.API
import Servant.Server.Generic (AsServerT)

-- | Closed months, imported files and the spreadsheets that go out and come in.
data FileRoutes mode = FileRoutes
  { close :: mode :- "months" :> Capture "month" Month :> "close" :> PostNoContent
  , reopen :: mode :- "months" :> Capture "month" Month :> "reopen" :> PostNoContent
  , exportMonth :: mode :- "months" :> Capture "month" Month :> "export" :> SendFile
  , history :: mode :- "archives" :> Get '[JSON] History
  , clearHistory :: mode :- "archives" :> DeleteNoContent
  , deleteImport :: mode :- "archives" :> Id :> DeleteNoContent
  , archived :: mode :- "archives" :> "transactions" :> Get '[JSON] [Transaction]
  , exportHistory :: mode :- "archives" :> "export" :> SendFile
  , bring :: mode :- "archives" :> FilesBody 32 :> PostNoContent
  , review :: mode :- "transactions" :> "review" :> FilesBody 32 :> Post '[JSON] Value
  }
  deriving stock (Generic)

-- | Answers the routes of the files and of the history.
fileRoutes :: Dependencies -> Owner -> FileRoutes (AsServerT Action)
fileRoutes dependencies owner =
  FileRoutes
    { close = \month -> currentDay dependencies >>= done . Archives.closeMonth database owner month
    , reopen = done . Archives.reopenMonth database owner
    , exportMonth = \month ->
        liftIO (Entries.ofMonth database owner month) >>= spreadsheet dependencies owner (closingName month)
    , history =
        liftIO (viewHistory <$> Archives.archives database owner <*> Archives.totals database owner)
    , clearHistory = done (Archives.clear database owner)
    , deleteImport = done . Archives.deleteImport database owner
    , archived = liftIO (Entries.archived database owner)
    , exportHistory =
        liftIO (Entries.archived database owner) >>= spreadsheet dependencies owner "historico.xlsx"
    , bring = \uploads -> do
        (files, _) <- readFiles dependencies owner uploads
        checkNames files
        today <- currentDay dependencies
        done (Archives.importFiles database owner (NonEmpty.toList files) today)
    , review = \uploads -> do
        (files, accounts) <- readFiles dependencies owner uploads
        entries <- reviewed dependencies owner files accounts
        pure (object ["entries" .= entries])
    }
 where
  database = dependencies.database

-- | Writes entries in a file to download.
spreadsheet
  :: Dependencies
  -> Owner
  -> Text
  -- ^ the name of the file
  -> [Transaction]
  -> Action File
spreadsheet dependencies owner name transactions = do
  categories <- everyCategory dependencies owner
  accounts <- everyAccount dependencies owner
  pure
    File
      { name
      , mediaType = excel
      , purpose = Download
      , content = Spreadsheet.write (map (.entry) transactions) categories accounts
      }

-- | Compares the entries of some files with the ones that the owner has. It records nothing:
-- the person chooses which ones to send.
reviewed
  :: Dependencies
  -> Owner
  -> NonEmpty ImportedFile
  -> [Account]
  -> Action [ReviewedEntry]
reviewed dependencies owner files@(file :| _) accounts = case concatMap (.entries) files of
  [] -> pure []
  first : others
    | length others >= maximumBatch -> refuseFile file tooMany
    | otherwise -> do
        let months = Calendar.monthOf . (.date) <$> first :| others
            -- A bank may record a purchase in the month after it, or before.
            from = Calendar.addMonths (-1) (minimum months)
            to = Calendar.addMonths 1 (maximum months)
        stored <- liftIO (Entries.ofMonths dependencies.database owner from to)
        pure (map withUnknownAccount (reviewFiles (NonEmpty.toList files) stored accounts))
 where
  tooMany = "mais de 5.000 lançamentos: divida em arquivos menores, ou importe no Histórico"
  withUnknownAccount one
    | isNothing one.entry.account = one{unknown = unknownAccount one.entry.note}
    | otherwise = one

-- | Reads every file, so that all the problems are told at once, and also the accounts that
-- their lines were compared with.
readFiles :: Dependencies -> Owner -> [Upload] -> Action (NonEmpty ImportedFile, [Account])
readFiles dependencies owner uploads = do
  sent <- checked (maybe (Left ["files"]) Right (NonEmpty.nonEmpty uploads))
  categories <- everyCategory dependencies owner
  uses <- liftIO (Entries.categoryUses dependencies.database owner)
  accounts <- everyAccount dependencies owner
  let known = Known{categories, accounts, suggestions = Suggestion.learn uses categories}
  files <- allOf (readUpload known <$> sent) `Action.orRefuse` Problem.invalidLines
  pure (files, accounts)
 where
  allOf results = case partitionEithers (NonEmpty.toList results) of
    ([], _) -> sequence results
    (problems, _) -> Left (concat problems)

readUpload :: Known -> Upload -> Either [LineError] ImportedFile
readUpload known upload = (\entries -> ImportedFile{name, entries}) <$> readFrom known name upload.content
 where
  -- Some browsers send the folder too.
  name = Text.take maximumName (Text.takeWhileEnd (/= '/') upload.name)
  maximumName = 200

-- | Refuses two files with the same name: an import replaces the one that had its name, and
-- the first of them would be lost.
checkNames :: NonEmpty ImportedFile -> Action ()
checkNames files = mapM_ (`refuseFile` sameName) (firstRepeated (NonEmpty.toList files))
 where
  sameName = "outro arquivo deste envio tem o mesmo nome: mude um deles"
  firstRepeated = \case
    [] -> Nothing
    file : others -> find ((== file.name) . (.name)) others <|> firstRepeated others

refuseFile :: ImportedFile -> Text -> Action a
refuseFile file problem =
  Action.refuseWith
    (Problem.invalidLines [LineError{place = InFile file.name, line = 0, column = problem}])

-- | Every account of the owner, the removed ones included.
everyAccount :: Dependencies -> Owner -> Action [Account]
everyAccount dependencies owner = do
  today <- currentDay dependencies
  map (.account) <$> liftIO (Accounts.accounts dependencies.database owner today)
