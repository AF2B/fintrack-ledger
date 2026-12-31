{-# LANGUAGE TemplateHaskell #-}

-- | Keeps the ledger in PostgreSQL, in one module for each subject. Every query starts with
-- the owner: none can reach the data of someone else.
module FinTrack.Ledger.Store
  ( migrations
  )
where

import Data.FileEmbed (embedDir)
import FinTrack.Service.Migration (Migration)
import FinTrack.Service.Migration qualified as Migration

-- | The steps that build the tables.
migrations :: [Migration]
migrations = Migration.fromFiles $(embedDir "migrations")
