{-# LANGUAGE OverloadedStrings #-}

-- | The files of a process model, sent as what they say.
module RecipeSaidSpec (spec) where

import Data.Aeson (Object, Value (..), (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (for_)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Database.RecipeFile (FileName (..))
import Database.RecipeSaid
import RecipeFixture

spec :: Spec
spec = describe "RecipeSaid" $ do
    it "leaves each file of a model as it is when it is sent back as what it says" $
        for_ (M.toList chainFiles) $ \(file, text) ->
            (saidBy file text >>= textSent file (Just text) . AsSaid) `shouldBe` Right text

    it "changes one cell of a table, and nothing else of its text" $ do
        let kept = "bakery, power\nnorth,900\n\"south\",700\n"
        textSent (FileName "bakery.csv") (Just kept) (AsSaid (table ["bakery", "power"] [["north", "950"], ["south", "700"]]))
            `shouldBe` Right "bakery, power\nnorth,950\n\"south\",700\n"

    it "changes one amount of a recipe, and keeps its comments" $ do
        let file = FileName "farm.toml"
            kept = "# From the survey\n" <> M.findWithDefault "" file chainFiles
            asked = KM.insert "place" (String "FR") <$> saidBy file kept
        (asked >>= textSent file (Just kept) . AsSaid) `shouldBe` Right (T.replace "\"{place}\"" "\"FR\"" kept)

    it "writes a file the database does not keep" $
        textSent (FileName "bakery.csv") Nothing (AsSaid (table ["bakery"] [["north"]])) `shouldBe` Right "bakery\nnorth\n"

    it "takes a text as it is sent" $
        textSent (FileName "bakery.csv") (Just "bakery\n") (AsText "anything") `shouldBe` Right "anything"

    it "refuses a table that says anything but its columns and its rows, and a name that is neither" $ do
        textSent (FileName "bakery.csv") Nothing (AsSaid (KM.insert "row" Null (table ["bakery"] []))) `shouldSatisfy` refusedFor "row"
        textSent (FileName "bakery.csv") Nothing (AsSaid (KM.delete "rows" (table ["bakery"] []))) `shouldSatisfy` refusedFor "rows"
        textSent (FileName "bakery.txt") Nothing (AsSaid KM.empty) `shouldSatisfy` refusedFor ".csv or .toml"
  where
    refusedFor :: Text -> Either Text Text -> Bool
    refusedFor word = either (T.isInfixOf word) (const False)

table :: [Text] -> [[Text]] -> Object
table columns rows = KM.fromList ["columns" .= columns, "rows" .= rows]
