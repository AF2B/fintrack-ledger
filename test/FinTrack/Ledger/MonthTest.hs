module FinTrack.Ledger.MonthTest (tests) where

import Data.Foldable (for_)
import Data.Text (Text)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Builtin, Category (..))
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Archive
import FinTrack.Ledger.Change
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), inAccount)
import FinTrack.Ledger.Month
import FinTrack.Ledger.Month qualified as Month
import FinTrack.Ledger.Sample
import FinTrack.Ledger.Summary
import FinTrack.Ledger.Tag (TagTotal (..))
import FinTrack.Money (BasisPoints (..))
import FinTrack.Money qualified as Money
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "months"
    [ testGroup
        "one month"
        [ testCase "totals, spending and balance" oneMonth
        , testCase "a filter lists without changing the totals" filteredMonth
        , testCase "a search forgives accents and reads the note" forgivingSearch
        , testCase "tags add up" tagTotals
        , testProperty "spending adds up to the expenses" spendingAddsUp
        ]
    , testGroup
        "every month"
        [ testCase "counts everything and lists the latest" wholeSearch
        , testProperty "a search agrees with the page of the month" searchAgrees
        , testProperty "a search in parts finds the same" searchInParts
        ]
    , testGroup
        "two months"
        [ testCase "a month that is over counts whole" $ do
            let changes = compareMonths (date "2026-05-02") april current before
            (changes.previous, changes.until) @?= (month "2026-03", Nothing)
            changes.expense @?= changed 134_000 125_000
            changes.categories @?= [groceries, rides, cinema]
        , testCase "the month that is going on counts until today" $ do
            let changes = compareMonths (date "2026-04-15") april current before
            changes.until @?= Just (date "2026-04-15")
            changes.expense @?= changed 132_000 120_000
            changes.categories @?= [groceries]
        , testCase "the last day makes the month whole" $ do
            let changes = compareMonths (date "2026-04-30") april current before
            changes.until @?= Nothing
            changes.expense.previous @?= cents 125_000
        , testProperty "the categories explain the whole difference" changesAddUp
        ]
    , testGroup
        "history"
        [ testCase "origins read back" $
            for_ [minBound .. maxBound] (\origin -> parseOrigin (originCode origin) @?= Just origin)
        , testCase "archives, months and spending" history
        , testCase "years are compared by the months that they have" years
        ]
    ]
 where
  groceries = CategoryChange{category = category "mercado", change = changed 42_000 30_000}
  rides = CategoryChange{category = category "transporte", change = changed 0 5_000}
  cinema = CategoryChange{category = category "lazer", change = changed 2_000 0}
  before =
    [ spent "Mercado" "mercado" 30_000 "2026-03-05"
    , spent "Aluguel" "moradia" 90_000 "2026-03-10"
    , spent "Uber" "transporte" 5_000 "2026-03-31"
    ]
  current =
    [ earned "Salário" "salario" 500_000 "2026-04-05"
    , spent "Mercado" "mercado" 42_000 "2026-04-05"
    , spent "Aluguel" "moradia" 90_000 "2026-04-10"
    , spent "Cinema" "lazer" 2_000 "2026-04-20"
    ]
  april = month "2026-04"

changed :: Integer -> Integer -> Change
changed total previous = Change{total = cents total, previous = cents previous}

summaryIn :: Integer -> Integer -> Int -> Summary
summaryIn income expense rate =
  Summary
    { income = cents income
    , expense = cents expense
    , balance = cents (income - expense)
    , spendingRate = BasisPoints (fromIntegral rate)
    }

oneMonth :: IO ()
oneMonth = do
  let transactions =
        map
          recorded
          [ earned "Salário" "outro" 100_000 "2026-04-05"
          , spent "Mercado" "alimentacao" 30_000 "2026-04-05"
          , spent "Restaurante" "alimentacao" 10_000 "2026-04-10"
          , spent "Uber" "transporte" 10_000 "2026-04-20"
          ]
      view = viewMonth (month "2026-04") everything transactions
  view.count @?= 4
  view.transactions @?= transactions
  view.closed @?= False
  view.summary @?= summaryIn 100_000 50_000 5_000
  view.spending
    @?= [ CategoryTotal{category = category "alimentacao", total = cents 40_000, share = BasisPoints 8_000}
        , CategoryTotal{category = category "transporte", total = cents 10_000, share = BasisPoints 2_000}
        ]
  map (\point -> (Calendar.renderDate point.date, point.balance)) view.balance
    @?= [("2026-04-05", cents 70_000), ("2026-04-10", cents 60_000), ("2026-04-20", cents 50_000)]

filteredMonth :: IO ()
filteredMonth =
  for_ filters $ \(wanted, names) -> do
    let view = viewMonth (month "2026-04") wanted transactions
    map (.entry.description) view.transactions @?= names
    (view.count, view.summary.balance) @?= (3, cents 60_000)
 where
  transactions =
    map
      recorded
      [ earned "Salário" "outro" 100_000 "2026-04-05"
      , inAccount (Just (key 7)) (spent "Mercado" "alimentacao" 30_000 "2026-04-10")
      , spent "Uber" "transporte" 10_000 "2026-04-20"
      ]
  filters =
    [ (everything{Month.text = " MERC "}, ["Mercado"])
    , (everything{Month.category = Just (category "transporte")}, ["Uber"])
    , (everything{Month.direction = Just Income}, ["Salário"])
    ,
      ( everything{Month.from = Just (date "2026-04-10"), Month.to = Just (date "2026-04-20")}
      , ["Mercado", "Uber"]
      )
    , (everything{Month.account = OnlyAccount (key 7)}, ["Mercado"])
    , (everything{Month.account = WithoutAccount}, ["Salário", "Uber"])
    , (everything{Month.text = "x"}, [])
    ]

forgivingSearch :: IO ()
forgivingSearch =
  for_ searches $ \(text, wanted) ->
    length (viewMonth (month "2026-04") everything{Month.text} transactions).transactions @?= wanted
 where
  transactions =
    map
      recorded
      [ spent "Farmácia São João" "saude" 1 "2026-04-01"
      , noted "Presente da Mãe" (spent "Padaria" "mercado" 1 "2026-04-01")
      ]
  searches :: [(Text, Int)]
  searches =
    [ ("farmacia", 1)
    , ("FARMÁCIA", 1)
    , ("sao joao", 1)
    , ("Sa\x0303o", 1)
    , ("padária", 1)
    , ("mae", 1)
    , ("a", 2)
    , ("", 2)
    , ("mercado", 0)
    ]

tagTotals :: IO ()
tagTotals = do
  let view = viewMonth (month "2026-04") everything{Month.tag = Just "FERIAS"} transactions
  length view.transactions @?= 2
  view.tags
    @?= [ TagTotal{tag = "férias", count = 2, income = cents 10_000, expense = cents 50_000}
        , TagTotal{tag = "trabalho", count = 1, income = cents 10_000, expense = cents 0}
        , TagTotal{tag = "casa", count = 1, income = cents 0, expense = cents 7_000}
        ]
 where
  transactions =
    map
      recorded
      [ noted "#Férias" (spent "Hotel" "viagem" 50_000 "2026-04-05")
      , noted "#ferias #trabalho" (earned "Reembolso" "outro" 10_000 "2026-04-06")
      , noted "#casa" (spent "Tinta" "moradia" 7_000 "2026-04-07")
      , spent "Mercado" "mercado" 3_000 "2026-04-08"
      ]

-- | Entries of April, sorted by day.
genMonth :: Gen [Entry]
genMonth = do
  days <- Gen.list (Range.linear 0 30) (Gen.element (onDays 30 (date "2026-04-01")))
  mapM entryOn (foldr insertSorted [] days)
 where
  insertSorted day days = takeWhile (< day) days <> [day] <> dropWhile (< day) days
  entryOn day = do
    direction <- Gen.element [Income, Expense]
    chosen <- Gen.element [minBound .. maxBound :: Builtin]
    amount <- genAmount
    description <- genText 12
    pure
      Entry
        { description
        , category = Builtin chosen
        , direction
        , amount = cents amount
        , date = day
        , note = ""
        , account = Nothing
        }

spendingAddsUp :: Property
spendingAddsUp = property $ do
  entries <- forAll genMonth
  let view = viewMonth (month "2026-04") everything (map recorded entries)
  Money.total (map (.total) view.spending) === view.summary.expense
  view.summary.balance === Money.subtract view.summary.expense view.summary.income
  map (.balance) (drop (length view.balance - 1) view.balance)
    === [view.summary.balance | not (null entries)]

wholeSearch :: IO ()
wholeSearch = do
  let day = date "2020-01-15"
      ofMonth ago =
        [ onDay (Calendar.addMonthsToDate (-ago) day) (spent "FARMACIA" "saude" 100 "2020-01-15")
        , onDay (Calendar.addMonthsToDate (-ago) day) (spent "Mercado" "mercado" 100 "2020-01-15")
        ]
      refund = noted "farmácia" (earned "Estorno" "outro" 500 "1980-01-01")
      found =
        search
          everything{Month.text = " farmácia "}
          (map recorded (concatMap ofMonth [0 .. 249] <> [refund]))
  found.count @?= 251
  length found.transactions @?= maximumFound
  map (.entry.date) (take 1 found.transactions) @?= [day]
  found.totals @?= Totals{income = cents 500, expense = cents 25_000}

searchAgrees :: Property
searchAgrees = property $ do
  transactions <- map recorded <$> forAll genMonth
  text <- forAll (genText 2)
  let wanted = everything{Month.text}
      found = search wanted transactions
      view = viewMonth (month "2026-04") wanted transactions
  found.transactions === view.transactions
  summaryOf found.totals === summarize (map (.entry) view.transactions)

searchInParts :: Property
searchInParts = property $ do
  transactions <- map recorded . concat <$> forAll (Gen.list (Range.linear 0 12) genMonth)
  cut <- forAll (Gen.int (Range.linear 0 (length transactions)))
  let (newest, oldest) = splitAt cut transactions
  search everything newest <> search everything oldest === search everything transactions

changesAddUp :: Property
changesAddUp = property $ do
  current <- forAll genMonth
  before <- map inMarch <$> forAll genMonth
  today <- forAll (Gen.element (onDays 40 (date "2026-04-01")))
  let changes = compareMonths today (month "2026-04") current before
  Money.total (map (.change.total) changes.categories)
    === Money.subtract (unchangedIn changes current today) changes.expense.total
 where
  inMarch entry = onDay (Calendar.addMonthsToDate (-1) entry.date) entry
  -- What did not change is not listed, and explains nothing.
  unchangedIn changes current today =
    Money.total
      [ entry.amount
      | entry <- current
      , entry.direction == Expense
      , entry.date <= today
      , entry.category `notElem` map (.category) changes.categories
      ]

history :: IO ()
history = do
  let archives =
        [ Archive
            { identifier = key 1
            , name = "2026-04.xlsx"
            , origin = Closing
            , month = Just (month "2026-04")
            , registeredOn = date "2026-05-01"
            }
        , Archive
            { identifier = key 2
            , name = "old.xlsx"
            , origin = Import
            , month = Nothing
            , registeredOn = date "2026-05-01"
            }
        ]
      view =
        viewHistory
          archives
          [ archived 2 "2026-05" "outro" Expense 3_000
          , archived 2 "2026-05" "lazer" Expense 1_000
          , archived 1 "2026-04" "outro" Income 10_000
          , archived 1 "2026-04" "lazer" Expense 2_000
          ]
  view.count @?= 4
  view.summary.balance @?= cents 4_000
  map (.summary.balance) view.archives @?= [cents 8_000, cents (-4_000)]
  map (.count) view.archives @?= [2, 2]
  map (\one -> (one.month, one.accumulated)) view.months
    @?= [(month "2026-04", cents 8_000), (month "2026-05", cents 4_000)]
  map (.total) view.spending @?= [cents 3_000, cents 3_000]
  let empty = viewHistory [] []
  (empty.count, length empty.months, length empty.years) @?= (0, 0, 0)

archived :: Int -> Text -> Text -> Direction -> Integer -> ArchivedTotal
archived archive name code direction amount =
  ArchivedTotal
    { archive = key (fromIntegral archive)
    , month = month name
    , category = category code
    , direction
    , amount = cents amount
    , count = 1
    }

years :: IO ()
years =
  (viewHistory [] totals).years
    @?= [ YearHistory
            { year = 2025
            , monthCount = 3
            , summary = summaryIn 1_000 200 2_000
            , monthlyIncome = cents 333
            , monthlyExpense = cents 66
            }
        , YearHistory
            { year = 2026
            , monthCount = 1
            , summary = summaryIn 500 0 0
            , monthlyIncome = cents 500
            , monthlyExpense = cents 0
            }
        ]
 where
  totals =
    [ archived 1 "2026-01" "outro" Income 500
    , archived 1 "2025-12" "outro" Expense 100
    , archived 1 "2025-01" "outro" Income 1_000
    , archived 1 "2025-06" "outro" Expense 100
    ]
