{-# LANGUAGE OverloadedStrings #-}

-- | What the files of a process model say, and what is refused in them.
module RecipeFileSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Store (PeekException, decode, encode)
import Data.Text (Text)
import qualified Data.Text as T
import System.Timeout (timeout)
import Test.Hspec

import Database.RecipeFile
import RecipeFixture
import Types (ProcessRef (..), processRefText)

spec :: Spec
spec = tables *> recipes *> judged

tables :: Spec
tables = describe "RecipeFile tables" $ do
    it "tells what a table is from its columns and its rows" $ do
        found <- read' chainFiles
        M.map tbShape (tsTables found)
            `shouldBe` M.fromList [("chain", Keyed), ("place", Keyed), ("fertiliser", Keyed), ("fertiliser_use", Listed), ("common", Everywhere)]

    it "names a row by its key, and the row of a list by its number" $ do
        found <- read' chainFiles
        rowNames "chain" found `shouldBe` ["IN organic", "TR conventional"]
        rowNames "fertiliser_use" found `shouldBe` ["1", "2"]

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
        found <- read' (addedTo "suppliers.csv" "farm_in,,,,,,,farm,IN organic\n" chainFiles)
        M.lookup "farm_in" (tsSuppliers found) `shouldBe` Just (Made Variant{vrRecipe = "farm", vrKey = "IN organic"})

    it "reads a flow, and the reason one has to be created" $ do
        found <- read' (addedTo "flows.csv" "tannins,\"Tannins, vegetable\",water,,kg,,,no such flow\n" chainFiles)
        flId <$> M.lookup "n2o" (tsFlows found) `shouldBe` Just (Just n2oId)
        (flName <$> M.lookup "tannins" (tsFlows found)) `shouldBe` Just "Tannins, vegetable"
        (M.lookup "tannins" (tsFlows found) >>= fmap cellReasonText . flNew) `shouldBe` Just "no such flow"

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

    refused :: [(M.Map FileName Text, Text)]
    refused =
        [ (M.insert "my table.csv" "a\n1\n" chainFiles, "my table.csv: a file is named with letters, digits and _, then .csv or .toml")
        , (M.insert "Place.csv" "Place\nIN\n" chainFiles, "Place.csv and place.csv differ only by case")
        , (M.mapKeys (\file -> if file == "suppliers.csv" then "Suppliers.csv" else file) chainFiles, "Suppliers.csv: name it suppliers.csv")
        , (changed "chain.csv" ",seed," ",yield," chainFiles, "chain.csv: two columns are named yield")
        , (changed "chain.csv" ",seed," ",Yield," chainFiles, "chain.csv: yield and Yield differ only by case")
        , (changed "chain.csv" ",seed," ",seed (kg)," chainFiles, "chain.csv: a column is named with letters, digits and _, not seed (kg)")
        , (changed "chain.csv" "TR conventional" "IN organic" chainFiles, "chain.csv: two rows are named IN organic")
        , (changed "chain.csv" "TR conventional" "" chainFiles, "chain.csv, line 3: chain is empty")
        , (changed "place.csv" "," ";" chainFiles, "place.csv: the cells are parted by semicolons: part them with commas")
        , (changed "fertiliser_use.csv" "2,TR" "1,TR" chainFiles, "fertiliser_use.csv: two rows are numbered 1")
        , (changed "fertiliser_use.csv" "2,TR" "b,TR" chainFiles, "fertiliser_use.csv, line 3: row is b, which is not a whole number")
        , (compostAs ("background,compost production,IN,compost,kg," <> processRefText compostRef <> ",farm,IN organic") chainFiles, "suppliers.csv, compost: names both a process and a variant")
        , (compostAs ",,,,,,farm," chainFiles, "suppliers.csv, compost: names a recipe without its variant")
        , (compostAs ",,,,,,,IN organic" chainFiles, "suppliers.csv, compost: names a variant without its recipe")
        , (compostAs "background,,,,,,," chainFiles, "suppliers.csv, compost: names no process")
        , (compostAs "background,compost production,IN,compost,kg,abc,," chainFiles, "suppliers.csv, compost: id is not the identifier of a process")
        , (M.insert "suppliers.csv" "suppliers,database,process,product,unit,id,recipe,variant\ncompost,background,compost production,compost,kg,,,\n" chainFiles, "suppliers.csv: the column place is missing")
        , (M.adjust (T.unlines . zipWith (<>) ("price," : repeat ",") . T.lines) "suppliers.csv" chainFiles, "suppliers.csv: unknown column price")
        , (M.insert "flows.csv" "flows,name,compartment,subcompartment,unit,cas,id,new\nn2o,Dinitrogen monoxide,air,,kg,,abc,\n" chainFiles, "flows.csv, n2o: id is not the identifier of a flow")
        , (M.insert "flows.csv" "flows,name,compartment,subcompartment,unit,cas,id,new\nn2o,,air,,kg,,,\n" chainFiles, "flows.csv, n2o: names no flow")
        ]

recipes :: Spec
recipes = describe "RecipeFile recipes" $ do
    it "names a recipe by its file" $
        (M.keys . shRecipes . bookSheets <$> readBook chainFiles) `shouldBe` Right ["farm", "ginning"]

    it "gives back the texts as they were written, comments and quotes included" $ do
        let commented = M.adjust ("# Grown on a farm.\n" <>) "farm.toml" (changed "chain.csv" "TR conventional" "\"TR conventional\"" chainFiles)
        (bookTexts <$> readBook commented) `shouldBe` Right commented

    it "leaves aside the mark a spreadsheet puts first" $
        (bookTexts <$> readBook (M.adjust ("\xFEFF" <>) "chain.csv" chainFiles)) `shouldBe` Right chainFiles

    it "is stored as its texts, and read again from them" $ do
        book <- reading chainFiles
        (decode (encode book) :: Either PeekException RecipeBook) `shouldBe` Right book
        (decode (encode (changed "farm.toml" "variants" "variant" chainFiles)) :: Either PeekException RecipeBook) `shouldSatisfy` isLeft

    it "keeps the sources of a cell and those of a column" $ do
        book <- reading (sourced ["chain,IN organic,yield,kg/ha,Field survey 2025", "chain,,yield,kg/ha,Statistics", "chain,,yield,,Second opinion"])
        shSources (bookSheets book)
            `shouldBe` M.fromList
                [ (SourcedCell "chain" (Just "IN organic") "yield", "Field survey 2025" :| [])
                , (SourcedCell "chain" Nothing "yield", "Statistics" :| ["Second opinion"])
                ]

    it "lets a cell stay empty, and a column be shown and read as a number" $
        faults (changed "farm.toml" "production, {chain}" "production, {chain}, {yield}" (changed "chain.csv" "IN organic,IN,1700" "IN organic,IN," chainFiles)) `shouldBe` []

    it "gives a fault of a recipe and one of a table together, by file" $
        faults (changed "farm.toml" "quantity / yield" "quantity / yeild" (changed "chain.csv" "0,30" "none,30" chainFiles))
            `shouldBe` ["chain.csv, IN organic: lpg_ginning is none, which is not a number", "farm.toml, line fertilisers: no column and no computed value is named yeild"]

    for_ refused $ \(files, why) ->
        it ("refuses " <> T.unpack why) $ unless (any (why `T.isPrefixOf`) (faults files)) (faults files `shouldContain` [why])

    describe "an exception" $ do
        it "changes what it says of a line, for its variant alone" $ do
            recipe <- ginningWith ["line = \"electricity\"", "replace = { supplier = \"grid_tr\" }"]
            before <- ginningWith []
            let (kept, changed') = (lineNamed "electricity" "IN organic" before, lineNamed "electricity" "IN organic" recipe)
            fmap rlTarget changed' `shouldBe` Just (Buys AsInput (FromSupplier (ByKey "grid_tr")))
            (rlAmount <$> changed', rlUnit <$> changed') `shouldBe` (rlAmount <$> kept, rlUnit <$> kept)
            map vlLine (linesFor recipe "TR conventional") `shouldBe` rcLines before

        it "takes a line out, and adds one, for its variant alone" $ do
            removed <- ginningWith ["line = \"lpg\"", "remove = true"]
            map (rlName . vlLine) (linesFor removed "IN organic") `shouldBe` ["seed_cotton", "electricity", "lorry"]
            added <- ginningWith ["line = \"train\"", "add = { kind = \"input\", supplier = \"lorry\", amount = \"0.02 * fibre_share\", unit = \"t*km\" }"]
            map (rlName . vlLine) (linesFor added "IN organic") `shouldBe` ["seed_cotton", "electricity", "lpg", "lorry", "train"]
            map (rlName . vlLine) (linesFor added "TR conventional") `shouldBe` ["seed_cotton", "electricity", "lpg", "lorry"]

        it "is given with the line it made, and with its reason" $ do
            recipe <- ginningWith ["line = \"electricity\"", "replace = { amount = 2 }"]
            [(rlName line, cellReasonText (exReason why)) | VariantLine line (ReplacedBy _ why) <- linesFor recipe "IN organic"] `shouldBe` [("electricity", "Told by the mill")]

        it "can be made to several lines of one variant, and to one line of several" $
            faults (excepting "ginning.toml" "IN organic" ["line = \"lpg\"", "remove = true"] (excepting "ginning.toml" "TR conventional" ["line = \"lpg\"", "remove = true"] (excepting "ginning.toml" "IN organic" ["line = \"lorry\"", "remove = true"] chainFiles)))
                `shouldBe` []

        it "is not blamed for what is wrong in the line it changes" $
            faults (misspelt (except ["line = \"electricity\"", "replace = { supplier = \"grid_tr\" }"])) `shouldBe` faults (misspelt chainFiles)

        it "is told with the line it changes when both name what does not exist" $
            faults (misspelt (except ["line = \"electricity\"", "replace = { amount = \"elec_gining / 3.6\" }"]))
                `shouldMatchList` ["ginning.toml, line electricity: no column and no computed value is named elec_gining", "ginning.toml, exception IN organic, electricity: no column and no computed value is named elec_gining"]

        for_ refusedExceptions $ \(files, why) ->
            it ("is refused: " <> T.unpack why) $ faults files `shouldBe` [why]

    it "reads at once computed values that each name the next one twice, under a check with an accepted value" $
        timeout 5000000 (evaluate (length (faults doubling))) `shouldReturn` Just 1

    it "begins the refusal of a text that is not TOML with its file" $
        faults (M.insert "farm.toml" "name = \n" chainFiles) `shouldSatisfy` any ("farm.toml: " `T.isPrefixOf`)
  where
    reading :: M.Map FileName Text -> IO RecipeBook
    reading = either (fail . T.unpack . T.intercalate "\n" . NE.toList) pure . readBook

    faults :: M.Map FileName Text -> [Text]
    faults = either NE.toList (const []) . readBook

    -- The recipe of the ginning, with one exception for its first variant.
    ginningWith :: [Text] -> IO Recipe
    ginningWith said = do
        book <- reading (if null said then chainFiles else excepting "ginning.toml" "IN organic" said chainFiles)
        maybe (fail "no ginning") pure (M.lookup "ginning" (shRecipes (bookSheets book)))

    lineNamed :: LineName -> RowKey -> Recipe -> Maybe RecipeLine
    lineNamed name variant recipe = lookup name [(rlName line, line) | line <- map vlLine (linesFor recipe variant)]

    misspelt :: M.Map FileName Text -> M.Map FileName Text
    misspelt = changed "ginning.toml" "elec_ginning" "elec_gining"

    except :: [Text] -> M.Map FileName Text
    except said = excepting "ginning.toml" "IN organic" said chainFiles

    mass :: M.Map FileName Text
    mass = ginning "[[inputs]]\nline   = \"seed_cotton\"" "[[checks]]\ncheck = \"mass\"\nname = \"Mass\"\nleft = \"fibre\"\nright = \"seed\"\nwithin = 1000\n\n[[inputs]]\nline   = \"seed_cotton\""

    refusedExceptions :: [(M.Map FileName Text, Text)]
    refusedExceptions =
        [ (changed "ginning.toml" "left = \"fibre\"" "left = 1000" (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "accept = 1000"] mass), "ginning.toml, exception IN organic, mass: the left side of this check reads no column, so that an accepted value would always pass: turn its two sides round")
        , (computing "bale = 1000" (changed "ginning.toml" "left = \"fibre\"" "left = \"bale\"" (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "accept = 1000"] mass)), "ginning.toml, exception IN organic, mass: the left side of this check reads no column, so that an accepted value would always pass: turn its two sides round")
        , (M.adjust (<> "\n[[exceptions]]\nvariant = \"IN organic\"\nline = \"lpg\"\nremove = true\n") "ginning.toml" chainFiles, "ginning.toml, exception IN organic, lpg: reason is missing")
        , (M.adjust (<> "\n[[exceptions]]\nvariant = \"IN organic\"\nline = \"lpg\"\nremove = true\nreason = \" \"\n") "ginning.toml" chainFiles, "ginning.toml, exception IN organic, lpg: reason is empty")
        , (M.adjust (<> "\n[[exceptions]]\nline = \"lpg\"\nremove = true\nreason = \"why\"\n") "ginning.toml" chainFiles, "ginning.toml, exceptions 1: variant is missing")
        , (except ["line = \"lpg\""], "ginning.toml, exception IN organic, lpg: says neither replace, remove, add nor accept")
        , (except ["line = \"lpg\"", "remove = true", "replace = { amount = 1 }"], "ginning.toml, exception IN organic, lpg: says replace and remove: an exception does one thing")
        , (except ["line = \"lpg\"", "remove = false"], "ginning.toml, exception IN organic, lpg: remove is not true")
        , (except ["line = \"lpg\"", "replace = {}"], "ginning.toml, exception IN organic, lpg: replace says nothing: give supplier, flow, amount or unit")
        , (except ["line = \"lpg\"", "replace = { suplier = \"lorry\" }"], "ginning.toml, exception IN organic, lpg: unknown key suplier")
        , (except ["line = \"lpg\"", "replace = { flow = \"n2o\" }"], "ginning.toml, exception IN organic, lpg: this line takes a supplier, not a flow")
        , (excepting "farm.toml" "IN organic" ["line = \"n2o\"", "replace = { supplier = \"urea\" }"] chainFiles, "farm.toml, exception IN organic, n2o: this line takes a flow, not a supplier")
        , (except ["line = \"lpg\"", "replace = { supplier = \"wood\" }"], "ginning.toml, exception IN organic, lpg: supplier is wood, which suppliers.csv does not hold")
        , (excepting "farm.toml" "IN organic" ["line = \"n2o\"", "replace = { flow = \"no2\" }"] chainFiles, "farm.toml, exception IN organic, n2o: flow is no2, which flows.csv does not hold")
        , (except ["line = \"lpg\"", "replace = { amount = \"fibr\" }"], "ginning.toml, exception IN organic, lpg: no column and no computed value is named fibr")
        , (except ["line = \"gas\"", "remove = true"], "ginning.toml, exception IN organic, gas: no line is named gas")
        , (changed "ginning.toml" "line     = \"lpg\"" "line     = \"gas\"" (except ["line = \"lpg\"", "replace = { amount = 1 }"]), "ginning.toml, exception IN organic, lpg: no line is named lpg")
        , (excepting "farm.toml" "IN organic" ["line = \"fertilisers\"", "remove = true"] chainFiles, "farm.toml, exception IN organic, fertilisers: this line is repeated over fertiliser_use.csv: say the difference in its rows")
        , (excepting "ginning.toml" "FR" ["line = \"lpg\"", "remove = true"] chainFiles, "ginning.toml, exception FR, lpg: chain.csv has no row FR")
        , (except ["line = \"lpg\"", "add = { kind = \"input\", supplier = \"urea\", amount = 1, unit = \"kg\" }"], "ginning.toml, exception IN organic, lpg: the recipe has a line of this name")
        , (except ["line = \"tea\"", "add = { supplier = \"urea\", amount = 1, unit = \"kg\" }"], "ginning.toml, exception IN organic, tea: kind is missing")
        , (except ["line = \"tea\"", "add = { kind = \"inputs\", supplier = \"urea\", amount = 1, unit = \"kg\" }"], "ginning.toml, exception IN organic, tea: kind is inputs: write input, waste, emission or resource")
        , (except ["line = \"tea\"", "add = { kind = \"input\", supplier = \"urea\", unit = \"kg\" }"], "ginning.toml, exception IN organic, tea: amount is missing")
        , (except ["line = \"tea\"", "add = { kind = \"input\", supplier = \"urea\", amount = 1 }"], "ginning.toml, exception IN organic, tea: unit is missing")
        , (except ["line = \"tea\"", "add = { kind = \"emission\", flow = \"n2o\", supplier = \"urea\", amount = 1, unit = \"kg\" }"], "ginning.toml, exception IN organic, tea: unknown key supplier")
        , (excepting "ginning.toml" "IN organic" ["line = \"lpg\"", "remove = true"] (except ["line = \"lpg\"", "replace = { amount = 1 }"]), "ginning.toml: two exceptions are made for IN organic to the line lpg")
        , (except ["check = \"mass\"", "accept = 340"], "ginning.toml, exception IN organic, mass: no check is named mass")
        , (excepting "ginning.toml" "IN organic" ["line = \"lpg\"", "accept = 340"] mass, "ginning.toml, exception IN organic, lpg: check is missing")
        , (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "remove = true"] mass, "ginning.toml, exception IN organic, mass: line is missing")
        , (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "line = \"lpg\"", "accept = 340"] mass, "ginning.toml, exception IN organic, lpg: names both a line and a check")
        , (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "accept = 340"] (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "accept = 341"] mass), "ginning.toml: two exceptions are made for IN organic to the check mass")
        ]

    -- Followed at each mention, the last of these values would be read some 10^12 times.
    doubling :: M.Map FileName Text
    doubling =
        computing (T.unlines (["bale = \"b1 + b1\""] <> ["b" <> number n <> " = \"b" <> number (n + 1) <> " + b" <> number (n + 1) <> "\"" | n <- [1 .. 39]] <> ["b40 = 1000"])) $
            changed "ginning.toml" "left = \"fibre\"" "left = \"bale\"" (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "accept = 1000"] mass)

    number :: Int -> Text
    number = T.pack . show

    computing :: Text -> M.Map FileName Text -> M.Map FileName Text
    computing value = changed "ginning.toml" "[computed]" ("[computed]\n" <> value)

    farm, ginning :: Text -> Text -> M.Map FileName Text
    farm old new = changed "farm.toml" old new chainFiles
    ginning old new = changed "ginning.toml" old new chainFiles

    sourced :: [Text] -> M.Map FileName Text
    sourced rows = M.insert "sources.csv" (T.unlines ("table,row,column,unit,source" : rows)) chainFiles

    -- The ginning buys the seed cotton of the chain its column seed_from names.
    seedFrom :: Text -> M.Map FileName Text
    seedFrom named =
        changed "chain.csv" "haul_ginning\n" "haul_ginning,seed_from\n"
            . changed "chain.csv" ",0,30\n" (",0,30," <> named <> "\n")
            . changed "chain.csv" ",,25\n" ",,25,\n"
            $ ginning "recipe = \"farm\"" "recipe = \"farm\"\nvariant = \"seed_from\""

    store :: Text -> M.Map FileName Text
    store line =
        M.insert
            "store.toml"
            (T.unlines ["name = \"Seed cotton, stored\"", "variants = \"place\"", "process = \"storage, {place}\"", "place = \"{place}\"", "product = { name = \"stored cotton\", amount = 1, unit = \"kg\" }", "", "[[inputs]]", "line = \"cotton\"", "amount = 1", "unit = \"kg\"", line])
            chainFiles

    unnumbered :: M.Map FileName Text -> M.Map FileName Text
    unnumbered = M.insert "fertiliser_use.csv" "chain,fertiliser,quantity\nIN organic,compost,5000\nTR conventional,urea,150\n"

    refused :: [(M.Map FileName Text, Text)]
    refused =
        [ (M.adjust ("title = \"Farm\"\n" <>) "farm.toml" chainFiles, "farm.toml: unknown key title")
        , (farm "name     = \"Seed cotton, at farm\"" "", "farm.toml: name is missing")
        , (farm "\"Seed cotton, at farm\"" "12", "farm.toml: name is not a text")
        , (farm "supplier = " "suplier = ", "farm.toml, line fertilisers: unknown key suplier")
        , (farm "supplier = " "suplier = ", "farm.toml, line fertilisers: names neither a supplier nor a recipe")
        , (farm "line     = \"fertilisers\"\n" "", "farm.toml, inputs 1: line is missing")
        , (farm "\"fertiliser.supplier\"" "\"the supplier\"", "farm.toml, line fertilisers: supplier names no cell: write a column, or table.column")
        , (farm "quantity / yield" "quantity / yeild", "farm.toml, line fertilisers: no column and no computed value is named yeild")
        , (farm "\"fertiliser.supplier\"" "\"supplied\"", "farm.toml, line fertilisers: no column is named supplied")
        , (farm "fertiliser.n_content" "fertiliser.nitrogen", "farm.toml, line n2o: fertiliser.csv has no column nitrogen")
        , (farm "fertiliser.n_content" "soil.n_content", "farm.toml, line n2o: no table is named soil")
        , (farm "* 44/28 / yield" "* fertiliser.n_content", "farm.toml, line n2o: no column fertiliser says which row of fertiliser.csv is meant")
        , (farm "* 44/28 / yield" "* fertiliser_use.quantity", "farm.toml, line n2o: fertiliser_use.csv is a list: read it with for_each or total")
        , (M.insert "irrigation.csv" "chain,water\nIN organic,5000\n" (farm "* 44/28 / yield" "* irrigation.water"), "farm.toml, line n2o: irrigation.csv is a list: read it with for_each or total")
        , (farm "for_each = \"fertiliser_use\"" "for_each = \"fertiliser\"", "farm.toml, line fertilisers: fertiliser.csv is not a list: its column fertiliser names its rows")
        , (changed "fertiliser_use.csv" "row,chain," "row,field," chainFiles, "farm.toml, line fertilisers: fertiliser_use.csv has no column chain, which says the variant of each row")
        , (changed "fertiliser_use.csv" "2,TR conventional" "2," chainFiles, "fertiliser_use.csv, row 2: chain is empty")
        , (changed "fertiliser_use.csv" "2,TR conventional" "2,TR" chainFiles, "fertiliser_use.csv, row 2: chain is TR, which chain.csv does not hold")
        , (ginning "recipe = \"farm\"" "recipe = \"farms\"", "ginning.toml, line seed_cotton: no recipe is named farms")
        , (ginning "recipe = \"farm\"" "recipe = \"farm\"\nsupplier = \"common.lorry\"", "ginning.toml, line seed_cotton: names both a supplier and a recipe")
        , (ginning "supplier = \"common.lorry\"" "supplier = \"common.lorry\"\nvariant = \"chain\"", "ginning.toml, line lorry: names a variant without its recipe")
        , (ginning "line     = \"lpg\"" "line     = \"lorry\"", "ginning.toml: two lines are named lorry")
        , (farm "variants = \"chain\"" "variants = \"chains\"", "farm.toml: no table is named chains")
        , (farm "variants = \"chain\"" "variants = \"common\"", "farm.toml: common.csv has no column common, which names each variant")
        , (changed "chain.csv" ",seed," ",quantity," chainFiles, "farm.toml, line fertilisers: quantity is in chain.csv and in fertiliser_use.csv")
        , (farm "quantity / yield\"" "quantity / total(fertiliser_use; quantity)\"", "farm.toml, line fertilisers: for_each already goes over fertiliser_use.csv, so no total can be taken over it there: put the total in [computed]")
        , (ginning "\"fibre * price_fibre / (fibre" "\"fibre_share * price_fibre / (fibre", "ginning.toml: fibre_share needs its own value")
        , (ginning "fibre_share = " "fibre = ", "ginning.toml: fibre is a computed value and a column of chain.csv")
        , (ginning "fibre_share = " "\"fibre share\" = ", "ginning.toml: a computed value is named with letters, digits and _, not fibre share")
        , (M.adjust (T.replace "[[inputs]]" "[computed]\nquantity = 1\n\n[[inputs]]") "farm.toml" chainFiles, "farm.toml, line fertilisers: quantity is a computed value and a column of fertiliser_use.csv")
        , (farm "production, {chain}" "production, {price}", "farm.toml, process: chain.csv has no column price")
        , (farm "production, {chain}" "production, {chain", "farm.toml: process has a brace that is not closed")
        , (farm "amount = 1," "amount = 0,", "farm.toml: the amount of the product is 0")
        , (farm "quantity / yield\"" "quantity / \"", "farm.toml, line fertilisers: amount does not read")
        , (ginning "elec_ginning *" "place.electricity *", "place.csv: electricity is read as a supplier and as a number")
        , (changed "fertiliser.csv" "0.46" "\"0,46\"" chainFiles, "fertiliser.csv, urea: n_content is 0,46: write 0.46")
        , (changed "fertiliser.csv" "0.46" "high" chainFiles, "fertiliser.csv, urea: n_content is high, which is not a number")
        , (changed "fertiliser.csv" "urea,urea" "urea,none" chainFiles, "fertiliser.csv, urea: supplier is none without its reason: write none: and why")
        , (changed "fertiliser.csv" "urea,urea" "urea,elsewhere:" chainFiles, "fertiliser.csv, urea: supplier is elsewhere without its reason: write elsewhere: and why")
        , (changed "fertiliser.csv" "urea,urea" "urea,urae" chainFiles, "fertiliser.csv, urea: supplier is urae, which suppliers.csv does not hold")
        , (changed "common.csv" "lpg_heat,n2o\nlorry,lpg_heat,n2o" "lpg_heat,n2o\nlorry,lpg_heat,no2" chainFiles, "common.csv: n2o is no2, which flows.csv does not hold")
        , (changed "chain.csv" "IN organic,IN" "IN organic,XX" chainFiles, "chain.csv, IN organic: place is XX, which place.csv does not hold")
        , (compostAs ",,,,,,farm,IN organi" chainFiles, "suppliers.csv, compost: farm has no variant IN organi")
        , (compostAs ",,,,,,farms,IN organic" chainFiles, "suppliers.csv, compost: no recipe is named farms")
        , (seedFrom "TR conv", "chain.csv, IN organic: seed_from is TR conv, and farm has no such variant")
        , (store "recipe = \"farm\"", "store.toml, line cotton: the variants of farm are in chain.csv: name in variant the column that says which one")
        , (sourced ["farmm,,yield,,Survey"], "sources.csv, line 2: no table is named farmm")
        , (sourced ["chain,,yeild,,Survey"], "sources.csv, line 2: chain.csv has no column yeild")
        , (sourced ["chain,IN,yield,,Survey"], "sources.csv, line 2: chain.csv has no row IN")
        , (sourced ["fertiliser_use,3,quantity,,Survey"], "sources.csv, line 2: fertiliser_use.csv has no row 3")
        , (unnumbered (sourced ["fertiliser_use,1,quantity,,Survey"]), "fertiliser_use.csv: sources.csv points into it: send it with its column row")
        ]

judged :: Spec
judged = describe "RecipeFile judge" $ do
    it "says nothing of a model whose every part serves, were it only a variant that lacks a value" $
        judge' chainFiles `shouldReturn` []

    it "counts a column shown in a text as read" $
        judge' (changed "farm.toml" "production, {chain}" "production, {chain}, {altitude}" altitude) `shouldReturn` []

    it "says nothing of the names of the rows, whatever reads them" $
        judge' farmAlone `shouldReturn` []

    it "counts the suppliers and the flows that an exception alone names" $
        judge' (excepting "farm.toml" "IN organic" ["line = \"gas\"", "add = { kind = \"emission\", flow = \"co2\", amount = 1, unit = \"kg\" }"] (excepting "ginning.toml" "IN organic" ["line = \"lorry\"", "replace = { supplier = \"rail\" }"] (addedTo "flows.csv" "co2,Carbon dioxide,air,,kg,,,\n" (addedTo "suppliers.csv" "rail,background,rail transport,GLO,rail transport,t*km,,,\n" chainFiles))))
            `shouldReturn` []

    for_ said $ \(files, words') ->
        it ("says that " <> T.unpack (T.intercalate " and " words')) $ judge' files `shouldReturn` words'
  where
    judge' :: M.Map FileName Text -> IO [Text]
    judge' = either (fail . T.unpack . T.intercalate "\n" . NE.toList) (pure . judge) . readBook

    altitude :: M.Map FileName Text
    altitude = M.insert "chain.csv" "chain,place,yield,ef_n2o,fibre,seed,price_fibre,price_seed,elec_ginning,lpg_ginning,haul_ginning,altitude\nIN organic,IN,1700,0.01,340,560,1.60,0.25,180,0,30,400\n" (changed "fertiliser_use.csv" "2,TR conventional" "2,IN organic" chainFiles)

    -- The place is read by nothing but the text that shows it.
    farmAlone :: M.Map FileName Text
    farmAlone =
        M.insert "chain.csv" "chain,place,yield,ef_n2o\nIN organic,IN,1700,0.01\nTR conventional,TR,3800,0.01\n"
            . M.insert "place.csv" "place\nIN\nTR\n"
            . M.insert "common.csv" "n2o\nn2o\n"
            . M.adjust (T.unlines . filter (\line -> not (any (`T.isPrefixOf` line) ["grid_", "lorry", "lpg_"])) . T.lines) "suppliers.csv"
            $ M.delete "ginning.toml" chainFiles

    seedNamed :: Text -> M.Map FileName Text
    seedNamed name = changed "chain.csv" ",seed," ("," <> name <> ",") (changed "ginning.toml" "+ seed *" ("+ " <> name <> " *") chainFiles)

    said :: [(M.Map FileName Text, [Text])]
    said =
        [ (altitude, ["chain.csv: altitude is read by no recipe"])
        , (M.insert "colour.csv" "colour,shade\nred,dark\n" chainFiles, ["colour.csv is read by no recipe"])
        , (addedTo "suppliers.csv" "rail,background,rail transport,GLO,rail transport,t*km,,,\n" chainFiles, ["suppliers.csv: rail is used by no cell"])
        , (addedTo "flows.csv" "co2,Carbon dioxide,air,,kg,,,\n" chainFiles, ["flows.csv: co2 is used by no cell"])
        , (seedNamed "max", ["chain.csv: a column cannot be named max, which is a function"])
        , (seedNamed "total", ["chain.csv: a column cannot be named total, which is a function"])
        , (changed "ginning.toml" "fibre_share" "round" chainFiles, ["ginning.toml: a computed value cannot be named round, which is a function"])
        ]

addedTo :: FileName -> Text -> M.Map FileName Text -> M.Map FileName Text
addedTo file row = M.adjust (<> row) file

-- | The files with these cells after the key of the compost.
compostAs :: Text -> M.Map FileName Text -> M.Map FileName Text
compostAs = changed "suppliers.csv" ("background,compost production,IN,compost,kg," <> processRefText compostRef <> ",,")
