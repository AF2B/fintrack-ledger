module FinTrack.Ledger.AllowanceTest (tests) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Word (Word64)
import FinTrack.Calendar (Date)
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Account
  ( Account (..)
  , AccountBalance (..)
  , Details (..)
  , Transfer (..)
  , TransferDetails (..)
  )
import FinTrack.Ledger.Allowance
import FinTrack.Ledger.Allowance qualified as Known (Known (..))
import FinTrack.Ledger.Card (Card (..), Due (..), Position (..), chargeOf, dues)
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), inAccount)
import FinTrack.Ledger.Forecast (Expected (..))
import FinTrack.Ledger.Recurring (Recurring (..))
import FinTrack.Ledger.Recurring qualified as Details (Details (..))
import FinTrack.Ledger.Recurring qualified as Recurring
import FinTrack.Ledger.Sample
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import Hedgehog (Gen, Property, assert, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "what can be spent"
    [ testCase "everything, when nothing is ahead" $ do
        let found = allow today nobody{Known.starting = cents 1_000}
        (found.amount, found.missing, found.cash) @?= (cents 1_000, cents 0, cents 1_000)
        (found.until, found.tightest, found.movements) @?= (date "2026-05-10", today, [])
    , testCase "the bills until the salary are left out" billsUntilTheSalary
    , testCase "a small income does not end the wait" $ do
        let found =
              allow
                today
                nobody
                  { Known.starting = cents 500
                  , Known.recurring = [salary, rent, repeats 3 "Aluguel da vaga" Income 50 12]
                  }
        (found.amount, found.until) @?= (cents 250, date "2026-04-29")
        map (.change) found.movements @?= [cents 50, cents (-300)]
    , testCase "an income that did not arrive does not count" $ do
        let found =
              allow today nobody{Known.starting = cents 100, Known.recurring = [repeats 1 "Salário" Income 900 5]}
        (found.amount, map (.entry.date) found.late) @?= (cents 100, [date "2026-04-05"])
        fmap (.entry.date) found.income @?= Just (date "2026-05-05")
    , testCase "a late bill is paid today" $ do
        let found =
              allow today nobody{Known.starting = cents 1_000, Known.recurring = [repeats 1 "Luz" Expense 80 5]}
        -- And again in the next month.
        map (\one -> (one.date, one.isRecorded)) found.movements
          @?= [(today, False), (date "2026-05-05", False)]
        found.amount @?= cents 840
    , testCase "what is missing is told" $ do
        let found =
              allow today nobody{Known.starting = cents 100, Known.reserved = cents 30, Known.recurring = [rent]}
        (found.amount, found.missing, found.tightest) @?= (cents 0, cents 230, date "2026-04-20")
    , testGroup "credit cards" cards
    , testProperty "no day goes below zero, and one more cent would" isTheLargest
    , testProperty "what is put aside leaves the amount" reservedLeaves
    ]

billsUntilTheSalary :: IO ()
billsUntilTheSalary = do
  let known =
        nobody
          { Known.starting = cents 1_000
          , Known.recurring = [salary, rent]
          , Known.transactions =
              [ recorded (spent "Mercado" "mercado" 200 "2026-04-08")
              , recorded (spent "Dentista" "saude" 150 "2026-04-25")
              , recorded (spent "Viagem" "lazer" 400 "2026-04-30")
              ]
          }
      found = allow today known
  found.cash @?= cents 800
  found.amount @?= cents 350
  (found.until, found.tightest) @?= (date "2026-04-29", date "2026-04-25")
  fmap (.entry.description) found.income @?= Just "Salário"
  map (\one -> (one.date, one.description, one.change, one.isRecorded)) found.movements
    @?= [ (date "2026-04-20", "Aluguel", cents (-300), False)
        , (date "2026-04-25", "Dentista", cents (-150), True)
        ]

cards :: [TestTree]
cards =
  [ testCase "a statement leaves on its due day" $ do
      -- The purchases of March are in the statement that closed on March 25.
      let found = allow today (withCard [("2026-03-10", 120), ("2026-04-02", 70)] (-190))
      found.cash @?= cents 1_000
      map (\one -> (one.date, one.description, one.cause, one.change)) found.movements
        @?= [ (today, "Cartão", StatementDue, cents (-120))
            , (date "2026-05-05", "Cartão", StatementDue, cents (-70))
            ]
      found.amount @?= cents 810
  , testCase "a payment that is already scheduled counts once" $ do
      let known = withCard [("2026-03-10", 120)] (-120)
          found =
            allow
              today
              known
                { Known.accounts = map (bringing 120) known.accounts
                , Known.transfers = [payment 120 "2026-04-18"]
                }
      map (\one -> (one.date, one.cause, one.change)) found.movements
        @?= [(date "2026-04-18", CardTransfer, cents (-120))]
      found.amount @?= cents 880
  , testCase "what repeats on the card is in its statement" $ do
      let streaming = repeats 9 "Streaming" Expense 40 20
          onCard =
            Recurring
              { identifier = streaming.identifier
              , details = streaming.details{Details.account = Just (key 7)}
              , lastMonth = Nothing
              , applied = []
              , first = Nothing
              }
          known = withCard [("2026-04-02", 70)] (-70)
          found = allow today known{Known.recurring = [onCard]}
      map (\one -> (one.date, one.change)) found.movements @?= [(date "2026-05-05", cents (-110))]
  , testCase "a refund is taken from the next statements" $ do
      let charges = [chargeOf (spent "x" "outro" 100 "2026-04-02"), chargeOf (earned "x" "outro" 30 "2026-04-28")]
      -- It comes back after the open statement closes.
      map (\due -> (due.on, due.amount)) (dues card today (owing 100) Money.zero charges)
        @?= [ (date "2026-03-05", cents 0)
            , (date "2026-04-05", cents 0)
            , (date "2026-05-05", cents 100)
            , (date "2026-06-05", cents 0)
            , (date "2026-07-05", cents 0)
            , (date "2026-08-05", cents 0)
            ]
  , testCase "a debt from before the card was registered has no day" $
      for_ [0, 25] $ \bought -> do
        let charges = [chargeOf (spent "x" "outro" bought "2026-04-02") | bought > 0]
            found = dues card today (owing (500 + bought)) (cents (-500)) charges
        Money.total (map (.amount) found) @?= cents bought
  , testProperty "the statements ask for what is owed" $ property $ do
      bought <-
        forAll
          (Gen.list (Range.linear 0 20) ((,) <$> Gen.element (onDays 120 (date "2026-02-01")) <*> genPrice))
      paid <- forAll (Gen.integral (Range.linear 0 3_000))
      let charges = [chargeOf (onDay day (spent "x" "outro" price "2026-04-01")) | (day, price) <- bought]
          already = sum [price | (day, price) <- bought, day <= today]
          later = sum [price | (day, price) <- bought, day > today]
          found = dues card today (owing (already - paid)) Money.zero charges
      Money.total (map (.amount) found) === cents (max 0 (already + later - paid))
      assert (all ((>= Money.zero) . (.amount)) found)
  ]

-- | Spending the amount leaves every day at zero or more, and one more cent does not, unless
-- the amount is already zero.
isTheLargest :: Property
isTheLargest = property $ do
  known <- forAll genKnown
  let found = allow today (knownOf known)
      spending more = allow today (knownOf known{starting' = known.starting' - Money.toInteger found.amount - more})
  if found.missing > Money.zero
    then found.amount === Money.zero
    else do
      ((spending 0).amount, (spending 0).missing) === (Money.zero, Money.zero)
      (spending 1).missing === cents 1

reservedLeaves :: Property
reservedLeaves = property $ do
  known <- forAll genKnown
  aside <- forAll genPrice
  let net found = Money.subtract found.missing found.amount
      without = allow today (knownOf known)
      with = allow today (knownOf known){Known.reserved = cents aside}
  net with === Money.subtract (cents aside) (net without)

-- | What a generated person has, in a form that a failure can show.
data Sample = Sample
  { starting' :: Integer
  , entries :: [(Direction, Integer, Date)]
  , repeated :: [(Direction, Integer, Int)]
  }
  deriving stock (Show)

genKnown :: Gen Sample
genKnown =
  Sample
    <$> Gen.integral (Range.linearFrom 0 (-5_000) 50_000)
    <*> Gen.list
      (Range.linear 0 15)
      ((,,) <$> direction <*> genPrice <*> Gen.element (onDays 61 (date "2026-04-01")))
    <*> Gen.list (Range.linear 0 6) ((,,) <$> direction <*> genPrice <*> Gen.int (Range.linear 1 31))
 where
  direction = Gen.element [Income, Expense]

knownOf :: Sample -> Known
knownOf sample =
  nobody
    { Known.starting = cents sample.starting'
    , Known.transactions =
        [recorded (onDay day (entryOf direction amount)) | (direction, amount, day) <- sample.entries]
    , Known.recurring =
        [ repeats number "Fixo" direction amount day
        | (number, (direction, amount, day)) <- zip [1 ..] sample.repeated
        ]
    }
 where
  entryOf direction amount = case direction of
    Income -> earned "Avulso" "outro" amount "2026-04-01"
    Expense -> spent "Avulso" "outro" amount "2026-04-01"

genPrice :: Gen Integer
genPrice = Gen.integral (Range.linear 1 1_000)

today :: Date
today = date "2026-04-10"

nobody :: Known
nobody =
  Known
    { starting = Money.zero
    , transactions = []
    , recurring = []
    , accounts = []
    , cardEntries = []
    , transfers = []
    , reserved = Money.zero
    }

salary, rent :: Recurring
salary = repeats 1 "Salário" Income 900 30
rent = repeats 2 "Aluguel" Expense 300 20

repeats :: Word64 -> Text -> Direction -> Integer -> Int -> Recurring
repeats identifier description direction amount day =
  Recurring
    { identifier = key identifier
    , details =
        Recurring.Details
          { description
          , category = category "outro"
          , direction
          , amount = cents amount
          , note = ""
          , account = Nothing
          , day
          }
    , lastMonth = Nothing
    , applied = []
    , first = Nothing
    }

-- | Closes on the day 25, and is due on the day 5.
card :: Card
card = Card{closingDay = 25, dueDay = 5}

owing :: Integer -> Position
owing amount = Position{balance = cents (negate amount), scheduled = Money.zero}

-- | Somebody with 1.000 in the bank, and purchases on a card.
withCard
  :: [(Text, Integer)]
  -- ^ the day and the price of each purchase
  -> Integer
  -- ^ the balance of the card
  -> Known
withCard bought balance =
  nobody
    { Known.starting = cents (1_000 - sum [price | (day, price) <- bought, date day < date "2026-04-01"])
    , Known.transactions = [one | one <- purchases, one.entry.date >= date "2026-04-01"]
    , Known.cardEntries = purchases
    , Known.accounts =
        [AccountBalance{account, position = Position{balance = cents balance, scheduled = Money.zero}}]
    }
 where
  purchases = [recorded (inAccount (Just (key 7)) (spent "Livro" "outro" price day)) | (day, price) <- bought]
  account =
    Account
      { identifier = key 7
      , details = Details{name = "Cartão", initial = Money.zero, card = Just card}
      , isRemoved = False
      }

bringing :: Integer -> AccountBalance -> AccountBalance
bringing amount known =
  AccountBalance
    { account = known.account
    , position = Position{balance = known.position.balance, scheduled = cents amount}
    }

payment :: Integer -> Text -> Transfer
payment amount day =
  Transfer
    { identifier = key 20
    , details = TransferDetails{from = key 8, to = key 7, amount = paid, date = date day, note = ""}
    }
 where
  paid = cents amount :: Cents
