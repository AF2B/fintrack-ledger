module FinTrack.Ledger.ReviewTest (tests) where

import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Text (Text)
import FinTrack.Category (Builtin (..), Category (..), Info (..), infoOf)
import FinTrack.Category qualified as Category
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Archive (ImportedFile (..))
import FinTrack.Ledger.Category
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), inAccount)
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Review
import FinTrack.Ledger.Sample
import FinTrack.Ledger.Suggestion
import FinTrack.Money qualified as Money
import Hedgehog (Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "files"
    [ testGroup
        "repeated entries"
        [ testCase "each line repeats one entry at most" repeatedOnce
        , testCase "income is not an expense" $
            repeatsOf [earned "Loja" "outro" 500 april] [recorded (spent "Loja" "outro" 500 april)]
              @?= [Nothing]
        , testCase "entries of different accounts are not the same" $
            for_ accounts $ \(ofFile, ofLedger, wanted) ->
              repeatsOf
                [inAccount ofFile (spent "Mercado" "mercado" 5_000 april)]
                [recorded (inAccount ofLedger (spent "Mercado" "mercado" 5_000 april))]
                @?= [wanted]
        , testCase "the bank records later a purchase with a coupon" $
            for_ purchases $ \(days, wanted) ->
              repeatsOf [spent "COMPRA CARTAO" "outro" 9_000 day | day <- days] withCoupons @?= wanted
        , testProperty "a file that was imported is all repeated" importedIsRepeated
        ]
    , testGroup
        "suggestions"
        [ testCase "usual words" $
            for_ usualWords $ \(description, direction, wanted) ->
              Category.code (suggest unlearned direction description) @?= wanted
        , testCase "what the person did wins" whatThePersonDid
        , testCase "uses of the same store count together" $ do
            let uses =
                  [ use "Loja Zeta" "lazer" 2 "2026-04-30"
                  , use "LOJA ZETA 11" "transporte" 1 "2026-04-01"
                  , use "LOJA ZETA 12" "transporte" 1 "2026-04-02"
                  , use "LOJA *ZETA 13" "transporte" 1 "2026-04-03"
                  ]
            suggest (learn uses (allCategories [])) Expense "Loja Zeta 99" @?= category "transporte"
        ]
    , testGroup
        "categories"
        [ testCase "a new one" $ do
            fmap labelPair (checkNew Label{name = "  Violão ", icon = ""}) @?= Right ("Violão", "🏷️")
            fmap labelPair (checkNew Label{name = "moradia", icon = ""}) @?= Left Duplicate
            fmap labelPair (checkNew Label{name = "", icon = "xxxxxxxxxxxxxxxxx"})
              @?= Left (Invalid ["label", "icon"])
        , testCase "one that is older than the built-in replaces it" $ do
            let pets = own 1 "pets"
                inUse known = [one.info.category | one <- known, one.info.label `elem` ["pets", "Pets"], not one.isRemoved]
            inUse (allCategories [pets]) @?= [pets.info.category]
            inUse (allCategories [pets{isRemoved = True}]) @?= [Builtin Pets]
        ]
    ]
 where
  april = "2026-04-10"
  labelPair label = (label.name, label.icon)
  accounts =
    [ (Just (key 1), Just (key 1), Just "Mercado")
    , (Just (key 2), Just (key 1), Nothing)
    , (Nothing, Just (key 1), Just "Mercado")
    , (Just (key 2), Nothing, Just "Mercado")
    ]
  purchase day hasCoupon = (recorded (spent ("Feira " <> day) "outro" 9_000 day)){hasCoupon}
  withCoupons = [purchase "2026-04-30" True, purchase "2026-05-01" True, purchase "2026-05-08" False]
  purchases =
    [ (["2026-05-02"], [Just "Feira 2026-05-01"])
    , (["2026-05-02", "2026-05-03"], [Just "Feira 2026-05-01", Just "Feira 2026-04-30"])
    , (["2026-05-05"], [Nothing])
    , (["2026-05-09"], [Nothing])
    ]
  unlearned = learn [] (allCategories [])

usualWords :: [(Text, Direction, Text)]
usualWords =
  [ ("UBER *TRIP 8842", Expense, "transporte")
  , ("Uber Eats", Expense, "alimentacao")
  , ("COMPRA CARTAO 1234 FARMÁCIA SÃO JOÃO", Expense, "saude")
  , ("PÃO DE AÇÚCAR-0021", Expense, "mercado")
  , ("MERCADO LIVRE", Expense, "outro")
  , ("Salário", Income, "salario")
  , ("Salário", Expense, "outro")
  , ("Estorno farmácia", Income, "outro")
  , ("Metropolitana", Expense, "outro")
  , ("12345", Expense, "outro")
  , ("", Expense, "outro")
  , ("aluguel", Expense, "moradia")
  , ("internet", Expense, "contas")
  , ("supermercado", Expense, "mercado")
  , ("restaurante", Expense, "alimentacao")
  , ("escola", Expense, "educacao")
  , ("creche", Expense, "filhos")
  , ("petz", Expense, "pets")
  , ("roupas", Expense, "vestuario")
  , ("barbearia", Expense, "beleza")
  , ("cinema", Expense, "lazer")
  , ("netflix", Expense, "assinatura")
  , ("hotel", Expense, "viagem")
  , ("iptu", Expense, "impostos")
  , ("seguradora", Expense, "seguros")
  , ("financiamento", Expense, "dividas")
  , ("cdb", Expense, "investimentos")
  , ("dividendos", Income, "renda-extra")
  ]

own :: Int -> Text -> OwnedCategory
own identifier label =
  OwnedCategory
    { info = (infoOf Other){category = Custom (key (fromIntegral identifier)), label} :: Info
    , isRemoved = False
    }

use :: Text -> Text -> Int -> Text -> CategoryUse
use description code count day =
  CategoryUse{description, direction = Expense, category = category code, count, lastUse = date day}

whatThePersonDid :: IO ()
whatThePersonDid =
  for_
    [ (Expense, "LOJA 77", hobby.info.category) -- the most frequent one
    , (Income, "LOJA 77", Builtin Other) -- learned from what goes out
    , (Expense, "posto", Builtin Transport) -- the latest one of a draw
    , (Expense, "feira", Builtin Other) -- never a removed category
    , (Expense, "456", Builtin Other) -- a number is not a name
    , (Expense, "petz", pets.info.category) -- the one that replaced the built-in
    ]
    $ \(direction, description, wanted) -> suggest suggestions direction description @?= wanted
 where
  hobby = own 1 "Violão"
  gone = (own 2 "Antiga"){isRemoved = True} :: OwnedCategory
  pets = own 3 "pets"
  suggestions = learn uses (allCategories [hobby, gone, pets])
  codeOf one = Category.code one.info.category
  uses =
    [ use "Loja 1" "transporte" 2 "2026-04-30"
    , use "Loja 2" (codeOf hobby) 3 "2026-01-01"
    , use "Posto" (codeOf hobby) 1 "2026-01-01"
    , use "Posto!" "transporte" 1 "2026-01-02"
    , use "Feira" (codeOf gone) 9 "2026-01-02"
    , use "123" (codeOf hobby) 9 "2026-01-02"
    ]

fileWith :: [Entry] -> ImportedFile
fileWith entries = ImportedFile{name = "a.csv", entries}

repeatsOf :: [Entry] -> [Transaction] -> [Maybe Text]
repeatsOf entries stored = map (.repeats) (reviewFiles [fileWith entries] stored [])

repeatedOnce :: IO ()
repeatedOnce =
  map
    (\one -> (one.entry.description, one.repeats, one.isClosed))
    (reviewFiles [first, second] stored [])
    @?= [ ("Outro café", Nothing, False) -- the only stored one is the line below
        , ("CAFE 123", Just "Café", False)
        , ("COMPRA HORTIFRUTI", Just "Feira do sábado", False)
        , ("Café", Nothing, False)
        , ("Café", Just "Café", False)
        , ("Café", Just "Outro café", False) -- came in the first file
        , ("Café", Nothing, False)
        , ("Livro", Nothing, True)
        , ("Livro", Just "Livro", True)
        ]
 where
  april = "2026-04-10"
  may = "2026-05-02"
  stored =
    [ recorded (spent "Café" "outro" 500 april)
    , recorded (spent "Feira do sábado" "outro" 9_000 april)
    , (recorded (spent "Aluguel" "outro" 100 may)){isArchived = True}
    ]
  first =
    fileWith
      [ spent "Livro" "outro" 700 may
      , spent "Outro café" "outro" 500 april
      , spent "CAFE 123" "outro" 500 april
      , spent "COMPRA HORTIFRUTI" "outro" 9_000 april
      , spent "Café" "outro" 501 april
      ]
  second =
    fileWith
      (spent "Livro" "outro" 700 may : replicate 3 (spent "Café" "outro" 500 april))

-- | Whatever is in a file, nothing is lost, and importing it again finds every line.
importedIsRepeated :: Property
importedIsRepeated = property $ do
  entries <- forAll (Gen.list (Range.linear 0 30) genEntry)
  let alone = reviewFiles [fileWith entries] [] []
  Money.total (map (.entry.amount) alone) === Money.total (map (.amount) entries)
  -- A file never repeats itself.
  map (.repeats) alone === map (const Nothing) entries
  map isJust (repeatsOf entries (map recorded entries)) === map (const True) entries
 where
  genEntry = do
    description <- Gen.element ["Café", "CAFE 2", "Feira"]
    amount <- Gen.integral (Range.linear 1 4)
    pure (spent description "outro" amount "2026-04-10")
