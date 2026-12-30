{-# LANGUAGE OverloadedStrings #-}

-- | What the files of a process model say, and what is refused in them.
module RecipeFileSpec (spec) where

import Data.Foldable (for_)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Database.RecipeFile
import RecipeFixture
import Types (ProcessRef (..), processRefText)

spec :: Spec
spec = describe "RecipeFile tables" $ do
    it "tells what a table is from its columns and its rows" $ do
        tables <- read' chainFiles
        M.map tbShape (tsTables tables)
            `shouldBe` M.fromList [("chain", Keyed), ("place", Keyed), ("fertiliser", Keyed), ("fertiliser_use", Listed), ("common", Everywhere)]

    it "names a row by its key, and the row of a list by its number" $ do
        tables <- read' chainFiles
        rowNames "chain" tables `shouldBe` ["IN organic", "TR conventional"]
        rowNames "fertiliser_use" tables `shouldBe` ["1", "2"]

    it "numbers the rows a list leaves without a number, after the largest" $ do
        added <- read' (changed "fertiliser_use.csv" "2,TR" "7,TR" (addedTo "fertiliser_use.csv" ",IN organic,urea,12\n" chainFiles))
        rowNames "fertiliser_use" added `shouldBe` ["1", "7", "8"]
        unnumbered <- read' (M.insert "fertiliser_use.csv" "chain,fertiliser,quantity\nIN organic,compost,5000\nIN organic,urea,2\n" chainFiles)
        rowNames "fertiliser_use" unnumbered `shouldBe` ["1", "2"]

    it "reads a supplier with its identifier, in this database when none is named" $ do
        let own = changed "suppliers.csv" "compost,background" "compost," chainFiles
            supplier home = Ordinary (SupplierWords{swProcess = "compost production", swPlace = "IN", swProduct = "compost", swUnit = "kg", swDatabase = home})
            identified home = Just SupplierId{siHome = home, siActivity = prActivity compostRef, siProduct = prProduct compostRef}
        sent <- read' sentFiles
        found <- read' chainFiles
        here <- read' own
        M.lookup "compost" (tsSuppliers sent) `shouldBe` Just (supplier (In "background") Nothing)
        M.lookup "compost" (tsSuppliers found) `shouldBe` Just (supplier (In "background") (identified (In "background")))
        M.lookup "compost" (tsSuppliers here) `shouldBe` Just (supplier Here (identified Here))

    it "reads a supplier that is a variant" $ do
        tables <- read' (addedTo "suppliers.csv" "farm_in,,,,,,,farm,IN organic\n" chainFiles)
        M.lookup "farm_in" (tsSuppliers tables) `shouldBe` Just (Made Variant{vrRecipe = "farm", vrKey = "IN organic"})

    it "reads a flow, and the reason one has to be created" $ do
        tables <- read' (addedTo "flows.csv" "tannins,\"Tannins, vegetable\",water,,kg,,,no such flow\n" chainFiles)
        flId <$> M.lookup "n2o" (tsFlows tables) `shouldBe` Just (Just n2oId)
        (flName <$> M.lookup "tannins" (tsFlows tables)) `shouldBe` Just "Tannins, vegetable"
        (M.lookup "tannins" (tsFlows tables) >>= fmap cellReasonText . flNew) `shouldBe` Just "no such flow"

    for_ refused $ \(files, why) ->
        it ("refuses " <> T.unpack why) $ refusals files `shouldBe` [why]

    it "gives the faults of two files together" $
        refusals (changed "place.csv" "TR,grid_tr" "IN,grid_tr" (changed "chain.csv" ",seed," ",yield," chainFiles))
            `shouldBe` ["chain.csv: two columns are named yield", "place.csv: two rows are named IN"]
  where
    read' :: M.Map FileName Text -> IO Tables
    read' files = either (fail . T.unpack . T.intercalate "\n" . NE.toList) pure (readTables files)

    refusals :: M.Map FileName Text -> [Text]
    refusals = either NE.toList (const []) . readTables

    rowNames :: TableName -> Tables -> [RowKey]
    rowNames name = maybe [] (map trName . tbRows) . M.lookup name . tsTables

    addedTo :: FileName -> Text -> M.Map FileName Text -> M.Map FileName Text
    addedTo file row = M.adjust (<> row) file

    compost :: Text -> M.Map FileName Text
    compost cells = changed "suppliers.csv" ("background,compost production,IN,compost,kg," <> processRefText compostRef <> ",,") cells chainFiles

    refused :: [(M.Map FileName Text, Text)]
    refused =
        [ (M.insert "my table.csv" "a\n1\n" chainFiles, "my table.csv: a file is named with letters, digits and _, then .csv or .toml")
        , (M.insert "Place.csv" "Place\nIN\n" chainFiles, "Place.csv and place.csv differ only by case")
        , (changed "chain.csv" ",seed," ",yield," chainFiles, "chain.csv: two columns are named yield")
        , (changed "chain.csv" ",seed," ",Yield," chainFiles, "chain.csv: yield and Yield differ only by case")
        , (changed "chain.csv" ",seed," ",seed (kg)," chainFiles, "chain.csv: a column is named with letters, digits and _, not seed (kg)")
        , (changed "chain.csv" "TR conventional" "IN organic" chainFiles, "chain.csv: two rows are named IN organic")
        , (changed "chain.csv" "TR conventional" "" chainFiles, "chain.csv, line 3: chain is empty")
        , (changed "place.csv" "," ";" chainFiles, "place.csv: the cells are parted by semicolons: part them with commas")
        , (changed "fertiliser_use.csv" "2,TR" "1,TR" chainFiles, "fertiliser_use.csv: two rows are numbered 1")
        , (changed "fertiliser_use.csv" "2,TR" "b,TR" chainFiles, "fertiliser_use.csv, line 3: row is b, which is not a whole number")
        , (compost ("background,compost production,IN,compost,kg," <> processRefText compostRef <> ",farm,IN organic"), "suppliers.csv, compost: names both a process and a variant")
        , (compost ",,,,,,farm,", "suppliers.csv, compost: names a recipe without its variant")
        , (compost ",,,,,,,IN organic", "suppliers.csv, compost: names a variant without its recipe")
        , (compost "background,,,,,,,", "suppliers.csv, compost: names no process")
        , (compost "background,compost production,IN,compost,kg,abc,,", "suppliers.csv, compost: id is not the identifier of a process")
        , (M.insert "suppliers.csv" "suppliers,database,process,product,unit,id,recipe,variant\ncompost,background,compost production,compost,kg,,,\n" chainFiles, "suppliers.csv: the column place is missing")
        , (M.adjust (T.unlines . zipWith (<>) ("price," : repeat ",") . T.lines) "suppliers.csv" chainFiles, "suppliers.csv: unknown column price")
        , (M.insert "flows.csv" "flows,name,compartment,subcompartment,unit,cas,id,new\nn2o,Dinitrogen monoxide,air,,kg,,abc,\n" chainFiles, "flows.csv, n2o: id is not the identifier of a flow")
        , (M.insert "flows.csv" "flows,name,compartment,subcompartment,unit,cas,id,new\nn2o,,air,,kg,,,\n" chainFiles, "flows.csv, n2o: names no flow")
        ]
