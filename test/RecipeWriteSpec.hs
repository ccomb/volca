{-# LANGUAGE OverloadedStrings #-}

{- | Writing a process model into a database: what a write resolved, and the
database it gives.
-}
module RecipeWriteSpec (spec) where

import Control.Monad (void)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Database.Rebuild (RecipesWritten (..), applyRecipes)
import Database.RecipeFile (FileName, bookTexts)
import RecipeFixture
import Types

spec :: Spec
spec = describe "RecipeWrite" $
    describe "applyRecipes" $ do
        it "gives an empty database the processes of the model, with all they need" $ do
            db <- built (applyRecipes (judgedIn emptyDb) firstWrite)
            keysOf db `shouldBe` S.fromList (map snd mintedMade)
            linesOf (minted "farm" "IN organic") db `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
            linesOf (minted "ginning" "IN organic") db `shouldBeNear` [(prActivity (minted "farm" "IN organic"), seedCotton), (prActivity gridInRef, 180 * share / 340 / 3.6), (prActivity lorryRef, 30 * share / 340)]
            supplierHeld (minted "ginning" "IN organic") (minted "farm" "IN organic") db `shouldBe` [True]
            bookTexts (rsBook (dbRecipes db)) `shouldBe` chainFiles

        it "gives the same whether two writes are applied together or one after the other" $ do
            one <- built (applyRecipes (judgedIn emptyDb) firstWrite)
            after <- built (applyRecipes (judgedIn one) renamedWrite)
            together <- built (applyRecipes (judgedIn emptyDb) (firstWrite <> renamedWrite))
            keysOf after `shouldBe` S.insert (minted "ginning" "TR conventional") (keysOf one)
            M.keys (bookTexts (rsBook (dbRecipes after))) `shouldBe` M.keys (M.insert "growing.toml" "" (M.delete "farm.toml" chainFiles))
            together `shouldHoldAs` after

        it "refuses an identifier that the texts of its variant do not give, naming both" $
            applying firstWrite{rwMade = M.adjust (M.insert "IN organic" farmRef) "farm" (rwMade firstWrite)}
                `shouldBe` Left ("the recipe farm for IN organic does not make " <> processRefText farmRef <> ": its name, its place, its product and its unit give another identifier")

        it "refuses a variant that no longer computes, naming the cell" $
            applying (firstWrite <> rewriting (changed "chain.csv" "IN,1700" "IN," chainFiles)) `shouldBe` Left "chain.csv, IN organic: yield is empty"

        it "refuses files that mean nothing, naming the file" $
            applying (firstWrite <> firstWrite{rwFiles = M.singleton "place.csv" Nothing}) `shouldSatisfy` either ("ginning.toml, line electricity: no table is named place" `T.isInfixOf`) (const False)

        it "takes a column that nothing reads: only the person who writes is told" $
            applying (firstWrite <> rewriting (changed "place.csv" "place,electricity\nIN,grid_in\nTR,grid_tr" "place,electricity,altitude\nIN,grid_in,12\nTR,grid_tr,900" chainFiles)) `shouldBe` Right ()
  where
    applying :: RecipesWritten -> Either Text ()
    applying = void . applyRecipes (judgedIn emptyDb)

-- | The model written into a database that knows nothing yet.
firstWrite :: RecipesWritten
firstWrite = (rewriting chainFiles){rwFlows = adopted}

rewriting :: M.Map FileName Text -> RecipesWritten
rewriting files = RecipesWritten{rwFiles = M.map Just files, rwFlows = mempty, rwMade = rsMade (madeOf chainFiles mintedMade)}

-- | The farm recipe under another file name, and one variant more.
renamedWrite :: RecipesWritten
renamedWrite =
    RecipesWritten
        { rwFiles =
            M.fromList
                [ ("farm.toml", Nothing)
                , ("growing.toml", M.lookup "farm.toml" chainFiles)
                , ("ginning.toml", M.lookup "ginning.toml" (changed "ginning.toml" "recipe = \"farm\"" "recipe = \"growing\"" chainFiles))
                , ("chain.csv", M.lookup "chain.csv" (changed "chain.csv" "210,,25" "210,0,25" chainFiles))
                ]
        , rwFlows = mempty
        , rwMade =
            M.fromList
                [ ("growing", M.fromList [(key, minted "farm" key) | key <- ["IN organic", "TR conventional"]])
                , ("ginning", M.fromList [(key, minted "ginning" key) | key <- ["IN organic", "TR conventional"]])
                ]
        }
