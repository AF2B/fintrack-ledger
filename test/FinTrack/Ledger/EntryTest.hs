module FinTrack.Ledger.EntryTest (tests) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Ledger.Entry (Draft (..), Entry (..), check)
import FinTrack.Ledger.Entry qualified as Entry (Draft (..))
import FinTrack.Ledger.Sample
import FinTrack.Ledger.Tag (hasTag, tagsOf)
import FinTrack.Money qualified as Money
import Hedgehog (Property, assert, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "entries"
    [ testCase "the text around is left out" $
        check (draftOf entry){Entry.description = "  Mercado ", Entry.note = " x "}
          @?= Right (noted "x" entry)
    , testCase "every invalid field is told" $
        check
          Draft
            { description = ""
            , category = Nothing
            , direction = Nothing
            , amount = Money.zero
            , date = Nothing
            , note = Text.replicate 1_001 "x"
            , account = Nothing
            }
          @?= Left ["description", "note", "category", "direction", "amount_cents", "date"]
    , testCase "the amount has a limit" $ do
        check (draftOf (costing Money.maximumAmount entry)) @?= Right (costing Money.maximumAmount entry)
        for_ [cents (-1), Money.zero, Money.maximumAmount <> cents 1] $ \amount ->
          check (draftOf (costing amount entry)) @?= Left ["amount_cents"]
    , testCase "a character that the database refuses" $
        check (draftOf (noted "a\0b" entry)) @?= Left ["note"]
    , testGroup "tags" (map tagsCase notes)
    , testProperty "tags that are written again read back" tagsReadBack
    , testCase "a tag matches whole, whatever the accents" $ do
        hasTag "FERIAS" "hotel #férias" @?= True
        hasTag "fer" "hotel #férias" @?= False
    ]
 where
  entry = spent "Mercado" "alimentacao" 1 "2026-04-05"
  tagsCase (name, note, wanted) = testCase name (tagsOf note @?= wanted)

draftOf :: Entry -> Draft
draftOf entry =
  Draft
    { description = entry.description
    , category = Just entry.category
    , direction = Just entry.direction
    , amount = entry.amount
    , date = Just entry.date
    , note = entry.note
    , account = entry.account
    }

notes :: [(String, Text, [Text])]
notes =
  [ ("none", "dividido com a família", [])
  , ("one", "hotel #férias", ["férias"])
  , ("many, in order", "#Praia e #casa-nova, #bebê_2027.", ["praia", "casa-nova", "bebê_2027"])
  , ("repeated, with or without accents", "#férias #FERIAS", ["férias"])
  , ("glued to each other", "#a#b", ["a"])
  , ("number of an order", "pedido #123", [])
  , ("in the middle of a word", "c#sharp", [])
  , ("mark alone", "# #", [])
  , ("doubled mark", "##obra", ["obra"])
  ]

tagsReadBack :: Property
tagsReadBack = property $ do
  tags <- tagsOf <$> forAll (Gen.filter (Text.isInfixOf "#") (genText 40))
  tagsOf (Text.unwords (map ("#" <>) tags)) === tags
  assert (all (`hasTag` Text.unwords (map ("#" <>) tags)) tags)
