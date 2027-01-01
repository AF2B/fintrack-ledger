-- | Why the rules of the ledger refuse a change.
module FinTrack.Ledger.Refusal
  ( Refusal (..)
  )
where

import Data.Text (Text)

-- | Every reason.
data Refusal
  = -- | The owner has no such thing.
    NotFound
  | -- | The names of the fields that are not valid, never their values.
    Invalid [Text]
  | -- | The owner already has one like it.
    Duplicate
  | -- | The same request was recorded with other values.
    AlreadySent
  | -- | A later change would be lost.
    ChangedSince
  | -- | The plan no longer has the installments that the person was looking at.
    PlanChanged
  | -- | The plan has no installment ahead to settle or to anticipate.
    NothingAhead
  | -- | The month is closed.
    MonthClosed
  | -- | The month has nothing to close.
    MonthEmpty
  | -- | The files of the owner have no room for another one.
    ReceiptsFull
  deriving stock (Eq, Show)
