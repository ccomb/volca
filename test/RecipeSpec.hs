{-# LANGUAGE OverloadedStrings #-}

-- | The processes a model makes, with their amounts, and what keeps a variant from being one.
module RecipeSpec (spec) where

import qualified Data.ByteString as BS
import Data.Either (fromLeft)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUID5
import Test.Hspec

import CrossDBRegionalLCIAFixture (mkUUID)
import Database.ActivityEntry (EntryKind (..), EntryText (..), readEntry)
import Database.Line (ProcessTexts (..), unitConfigOf, unitRefusal, unitRowsOf, unitTable)
import Database.Recipe
import Database.RecipeFile
import RecipeFixture
import SubstanceRegistry (Cas (..))
import Types (Activity (..), BioDirection (..), Exchange (..), ProcessRef (..), Unit (..), WasteFlow (..), exchangeAmount, exchangeComment, exchangeFlowId, exchangeIsReference, exchanges, processRefText, statedSupplier)

spec :: Spec
spec = describe "Recipe" $ do
    it "calls each process, its place and its product by the texts of its recipe" $ do
        book <- reading chainFiles
        fmap (either (map blockingText . NE.toList) (\d -> [ptName (dsTexts d), ptPlace (dsTexts d), dsProduct d, dsUnit d])) (M.lookup farmIn (described book))
            `shouldBe` Just ["seed cotton production, IN organic", "IN", "seed cotton", "kg"]
        M.keys (described book) `shouldBe` [farmIn, farmTr, ginningIn, ginningTr]

    it "computes the lines of each variant" $ do
        made <- generated chainFiles
        amountsOf farmIn made `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
        amountsOf farmTr made `shouldBeNear` [(prActivity ureaRef, 150 / 3800), (n2oId, 150 * 0.46 * 0.01 * 44 / 28 / 3800)]
        amountsOf ginningIn made `shouldBeNear` [(prActivity farmRef, seedCotton), (prActivity gridInRef, 180 * share / 340 / 3.6), (prActivity lorryRef, 30 * share / 340)]
        blockedBy ginningTr made `shouldBe` ["chain.csv, TR conventional: lpg_ginning is empty"]
        gnUncounted made `shouldBe` []

    it "gives each process its texts, its identifier and its reference line" $ do
        made <- generated (farm "place    = " (T.unlines ["description = [\"Grown in {place}.\", \"Chain {chain}.\"]", "classification = { \"CPC\" = \"01921: Cotton, {chain}\" }"] <> "place    = "))
        process <- readyOf farmIn made
        let activity = gpActivity process
        gpProcess process `shouldBe` farmRef
        (activityName activity, activityLocation activity, activityUnit activity) `shouldBe` ("seed cotton production, IN organic", "IN", "kg")
        activityDescription activity `shouldBe` ["Grown in IN.", "Chain IN organic."]
        activityClassification activity `shouldBe` M.fromList [("CPC", "01921: Cotton, IN organic")]
        [(techFlowId line, techActivityLinkId line, techAmount line) | line <- exchanges activity, exchangeIsReference line] `shouldBe` [(prProduct farmRef, Just (prActivity farmRef), 1)]

    describe "what blocks a variant" $ do
        it "is an empty supplier cell, even where the amount is 0" $
            changed "common.csv" "\nlorry,lpg_heat" "\nlorry," chainFiles `blocks` (ginningIn, ["common.csv: lpg_heat is empty"])

        it "is a supplier or a flow without its identifier" $ do
            without heatRef `blocks` (ginningIn, ["suppliers.csv, lpg_heat: no process is recorded"])
            let unfound = changed "flows.csv" (UUID.toText n2oId) "" chainFiles
            unfound `blocks` (farmIn, ["flows.csv, n2o: no flow is recorded"])
            unfound `blocks` (farmTr, ["flows.csv, n2o: no flow is recorded"])

        it "is a cell that holds only spaces" $
            changed "chain.csv" "210,,25" "210,  ,25" chainFiles `blocks` (ginningTr, ["chain.csv, TR conventional: lpg_ginning is empty"])

        it "is a cell of the branch a formula does not take" $
            farm "quantity / yield\"" "if(seed > 0; 1; lpg_ginning)\"" `blocks` (farmTr, ["chain.csv, TR conventional: lpg_ginning is empty"])

        it "is a unit the database does not have" $ do
            let refusal = unitRefusal (vcUnits vocabulary) "kgs"
            farm "/ yield\"\nunit     = \"kg\"" "/ yield\"\nunit     = \"kgs\"" `blocks` (farmIn, ["farm.toml, line fertilisers: " <> refusal])
            farm "amount = 1, unit = \"kg\"" "amount = 1, unit = \"kgs\"" `blocks` (farmIn, ["farm.toml, product: " <> refusal])

        it "is a unit that does not convert to the one of what is bought" $
            farm "/ yield\"\nunit     = \"kg\"" "/ yield\"\nunit     = \"kWh\"" `blocks` (farmIn, ["farm.toml, line fertilisers: kWh does not convert to kg, the unit of compost"])

        it "is a supplier whose product the database does not have" $ do
            book <- reading chainFiles
            blockedBy farmIn (generate vocabulary{vcTech = M.delete (prProduct compostRef) (vcTech vocabulary)} book (asked book))
                `shouldBe` ["suppliers.csv, compost: its product is not a flow of this database"]

        it "is an amount that is not finite" $
            changed "chain.csv" "IN,1700" "IN,0" chainFiles
                `blocks` (farmIn, ["farm.toml, line fertilisers: the amount is not a finite number", "farm.toml, line n2o: the amount is not a finite number"])

        it "is a computed value that is not finite, whatever reads it" $
            changed "farm.toml" "\"quantity / yield\"" "\"min(land * 10; 50)\"" (changed "chain.csv" "IN,1700" "IN,0" (farm "\n[[inputs]]" "\n[computed]\nland = \"1 / yield\"\n\n[[inputs]]"))
                `blocks` (farmIn, ["farm.toml, land: the value is not a finite number", "farm.toml, line n2o: the amount is not a finite number"])

        it "is a value it states of itself that does not read" $
            farm "[[inputs]]" "[qualityRating]\n\"inventoryValues.precision\" = \"9\"\n\n[[inputs]]"
                `blocks` (farmIn, ["farm.toml, qualityRating: " <> fromLeft "" (readEntry (EntryText QualityRatings "inventoryValues.precision" (Just "9")))])

        it "reaches the variants that buy from it, with the same reason" $ do
            let empty = changed "chain.csv" "IN,1700" "IN," chainFiles
            empty `blocks` (farmIn, ["chain.csv, IN organic: yield is empty"])
            empty `blocks` (ginningIn, ["chain.csv, IN organic: yield is empty"])

        it "is a name that cannot be written, for the variant and for those that buy from it" $ do
            let nowhere = changed "chain.csv" "IN organic,IN," "IN organic,," chainFiles
            book <- reading nowhere
            either (map blockingText . NE.toList) (const []) <$> M.lookup farmIn (described book) `shouldBe` Just ["chain.csv, IN organic: place is empty"]
            nowhere `blocks` (farmIn, ["chain.csv, IN organic: place is empty"])
            nowhere `blocks` (ginningIn, ["chain.csv, IN organic: place is empty"])

        it "is what the caller holds against it, and so against those that buy from it" $ do
            book <- reading chainFiles
            let failed = generate vocabulary book (M.adjust (\one -> one{vaProcess = Left (NE.singleton (Blocking "a check"))}) farmIn (asked book))
            blockedBy farmIn failed `shouldBe` ["a check"]
            blockedBy ginningIn failed `shouldBe` ["a check"]

        it "is a supplier it may not use, unless its amount is 0" $ do
            book <- reading chainFiles
            let withheld key = generate vocabulary book (M.map (\one -> one{vaWithheld = M.singleton key (Blocking "gone")}) (asked book))
            blockedBy ginningIn (withheld "lpg_heat") `shouldBe` []
            blockedBy ginningIn (withheld "grid_in") `shouldBe` ["gone"]

        it "is a process nobody asked for, unless its amount is 0" $ do
            book <- reading chainFiles
            let alone files variant = (\b -> generate vocabulary b (M.filterWithKey (\one _ -> one == variant) (asked b))) <$> reading files
            blockedBy ginningIn (generate vocabulary book (M.delete farmIn (asked book))) `shouldBe` ["farm, IN organic: no process is made of it"]
            unbought <- alone (changed "ginning.toml" "1000 / fibre * fibre_share" "0" chainFiles) ginningIn
            M.keys (gnReady unbought) `shouldBe` [ginningIn]

        it "is that the model does not have it" $ do
            book <- reading chainFiles
            let strangers = generate vocabulary book (M.fromList [(variant, VariantAsked (Right farmRef) M.empty) | variant <- [Variant "farm" "BR", Variant "loom" "IN organic"]])
            blockedBy (Variant "farm" "BR") strangers `shouldBe` ["the model has no variant BR of farm"]
            blockedBy (Variant "loom" "IN organic") strangers `shouldBe` ["the model has no variant IN organic of loom"]

    describe "what a line reaches" $ do
        it "is nothing where a cell says so, and the line is told" $ do
            unbought <- generated (seedFrom "none: bought ginned")
            map fst (amountsOf ginningIn unbought) `shouldBe` map prActivity [gridInRef, lorryRef]
            map told (gnUncounted unbought) `shouldBe` [(ginningIn, "seed_cotton", "none: bought ginned", "kg")]
            map (\one -> ((), ucAmount one)) (gnUncounted unbought) `shouldBeNear` [((), seedCotton)]

            homemade <- generated (changed "fertiliser.csv" "compost,compost" "compost,elsewhere: made on the farm" chainFiles)
            map fst (amountsOf farmIn homemade) `shouldBe` [n2oId]
            map told (gnUncounted homemade) `shouldBe` [(farmIn, "fertilisers", "elsewhere: made on the farm", "kg")]
            map (\one -> ((), ucAmount one)) (gnUncounted homemade) `shouldBeNear` [((), 5000 / 1700)]

        it "is the variant a column names" $ do
            made <- generated (seedFrom "TR conventional")
            amountsOf ginningIn made `shouldBeNear` [(prActivity farmTrRef, seedCotton), (prActivity gridInRef, 180 * share / 340 / 3.6), (prActivity lorryRef, 30 * share / 340)]

        it "is the variant a supplier stands for" $ do
            made <- generated (changed "suppliers.csv" ("compost,background,compost production,IN,compost,kg," <> processRefText compostRef <> ",,") "compost,,,,,,,farm,TR conventional" chainFiles)
            amountsOf farmIn made `shouldBeNear` [(prActivity farmTrRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]

        it "can be a variant that buys from it in return" $ do
            made <- generated (M.union (M.fromList [("mix.toml", buying "mix" "store"), ("store.toml", buying "store" "mix")]) chainFiles)
            M.keys (gnReady made) `shouldContain` [Variant "mix" "IN organic", Variant "mix" "TR conventional", Variant "store" "IN organic", Variant "store" "TR conventional"]

        it "is a treatment for a waste, whose own product is negative" $ do
            made <- generated (M.insert "treatment.toml" treatment (farm "[[emissions]]" (T.unlines ["[[wastes]]", "line = \"effluent\"", "recipe = \"treatment\"", "variant = \"place\"", "amount = 2", "unit = \"m3\"", "", "[[emissions]]"])))
            treated <- readyOf (Variant "treatment" "IN") made
            [techAmount line | line <- exchanges (gpActivity treated), exchangeIsReference line] `shouldBe` [-1]
            grown <- readyOf farmIn made
            [(waActivityLinkId line, waFlowId line, waAmount line, waIsInput line) | line@WasteExchange{} <- exchanges (gpActivity grown)]
                `shouldBe` [(Just (prActivity (gpProcess treated)), prProduct (gpProcess treated), 2, False)]

        it "is a treatment of another database, once its product is a waste here" $ do
            let discarded = farm "[[inputs]]" "[[wastes]]"
            discarded `blocks` (farmIn, ["suppliers.csv, compost: its product is not a flow of this database"])
            book <- reading discarded
            let waste = WasteFlow{wfId = prProduct compostRef, wfName = "compost", wfUnitId = mkUUID 901, wfSynonyms = M.empty, wfCAS = CasAbsent, wfSubstanceId = Nothing}
            made <- readyOf farmIn (generate vocabulary{vcWaste = M.singleton (wfId waste) waste} book (asked book))
            [statedSupplier line | line@WasteExchange{} <- exchanges (gpActivity made)] `shouldBe` [Just (prActivity compostRef)]

        it "is drawn from nature for a resource" $ do
            made <- generated (farm "[[emissions]]" "[[resources]]") >>= readyOf farmIn
            [(bioFlowId line, bioDirection line) | line@BiosphereExchange{} <- exchanges (gpActivity made)] `shouldBe` [(n2oId, Resource)]

        it "is counted in its own unit, whatever the unit of the line" $ do
            made <- generated (farm "/ yield\"\nunit     = \"kg\"" "/ yield / 1000\"\nunit     = \"t\"")
            amountsOf farmIn made `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]

        it "is counted in its own unit, were the unit of the line one the database does not record" $ do
            book <- reading (farm "/ yield\"\nunit     = \"kg\"" "/ yield / 1000\"\nunit     = \"t\"")
            let recorded = unitTable (unitConfigOf (vcUnits vocabulary)) (M.filter ((/= "t") . unitName) (unitRowsOf (vcUnits vocabulary)))
            amountsOf farmIn (generate vocabulary{vcUnits = recorded} book (asked book)) `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]

    it "reads a computed value once, however many others read it" $ do
        let doubled = T.unlines ["x" <> T.pack (show n) <> " = \"x" <> T.pack (show (n - 1)) <> " + x" <> T.pack (show (n - 1)) <> "\"" | n <- [1 :: Int .. 60]]
        made <- generated (farm "[[inputs]]" ("[computed]\nx0 = \"lpg_ginning\"\n" <> doubled <> "\n[[resources]]\nline = \"uptake\"\nflow = \"common.n2o\"\namount = \"x60\"\nunit = \"kg\"\n\n[[inputs]]"))
        blockedBy farmTr made `shouldBe` ["chain.csv, TR conventional: lpg_ginning is empty"]
        blockedBy farmIn made `shouldBe` []

    describe "lines that meet" $ do
        it "are one line, in the unit of what they reach" $ do
            made <- generated (compost [("2", "kg"), ("0.001", "t")])
            amountsOf farmIn made `shouldBeNear` [(prActivity compostRef, 3), n2oOfCompost]

        it "are one line when two suppliers name one process" $ do
            made <- generated (secondGrid ("grid_bis,background,electricity supply,IN,electricity,kWh," <> processRefText gridInRef <> ",,\n") "grid_bis" chainFiles)
            filter ((== prActivity gridInRef) . fst) (amountsOf ginningIn made) `shouldBeNear` [(prActivity gridInRef, 180 * share / 340 / 3.6 + 1)]

        it "are two lines when two processes make one product" $ do
            made <- generated (secondGrid "" "grid_tr" chainFiles)
            filter ((`elem` [prActivity gridInRef, prActivity gridTrRef]) . fst) (amountsOf ginningIn made)
                `shouldBeNear` [(prActivity gridInRef, 180 * share / 340 / 3.6), (prActivity gridTrRef, 1)]

        it "are two lines when one emits what the other draws" $ do
            made <- generated (farm "[[emissions]]" "[[resources]]\nline = \"uptake\"\nflow = \"common.n2o\"\namount = 1\nunit = \"kg\"\n\n[[emissions]]") >>= readyOf farmIn
            [bioDirection line | line@BiosphereExchange{} <- exchanges (gpActivity made)] `shouldBe` [Emission, Resource]

        it "are none when they cancel, and each is told" $ do
            made <- generated (compost [("0.1", "kg"), ("0.2", "kg"), ("-0.3", "kg")])
            amountsOf farmIn made `shouldBeNear` [n2oOfCompost]
            [(ucLine one, ucWhy one, ucAmount one) | one <- gnUncounted made, ucVariant one == farmIn] `shouldBe` [("part 1", Cancelled, 0.1), ("part 2", Cancelled, 0.2), ("part 3", Cancelled, -0.3)]

        it "are none when they cancel, so that their supplier may be one that is withheld" $ do
            book <- reading (compost [("1", "kg"), ("-1", "kg")])
            blockedBy farmIn (generate vocabulary book (M.map (\one -> one{vaWithheld = M.singleton "compost" (Blocking "gone")}) (asked book))) `shouldBe` []

        it "are one line however little is left of them" $ do
            made <- generated (compost [("1", "kg"), ("-0.999999999", "kg")])
            lookup (prActivity compostRef) (amountsOf farmIn made) `shouldBe` Just (1 - 0.999999999)

    describe "the comment of a line" $ do
        it "is the sources of the cells it read, each once" $ do
            made <- generated (sourced ["chain,IN organic,yield,kg/ha,Field survey 2025", "fertiliser_use,1,quantity,kg/ha,Field survey 2025", "fertiliser,compost,n_content,,Analysis"]) >>= readyOf farmIn
            commentOf (prActivity compostRef) made `shouldBe` Just "Field survey 2025"
            commentOf n2oId made `shouldBe` Just "Field survey 2025; Analysis"

        it "follows a computed value" $ do
            made <- generated (sourced ["chain,IN organic,price_fibre,,Price list"]) >>= readyOf ginningIn
            commentOf (prActivity lorryRef) made `shouldBe` Just "Price list"

        it "is the source of the column where the cell has none of its own" $ do
            let files = sourced ["chain,,yield,kg/ha,Statistics", "chain,IN organic,yield,kg/ha,Field survey 2025"]
            made <- generated files
            own <- readyOf farmIn made
            shared <- readyOf farmTr made
            (commentOf (prActivity compostRef) own, commentOf (prActivity ureaRef) shared) `shouldBe` (Just "Field survey 2025", Just "Statistics")

        it "is nothing where no source is given" $ do
            made <- generated chainFiles >>= readyOf farmIn
            commentOf (prActivity compostRef) made `shouldBe` Nothing

    describe "where the lines of a process come from" $ do
        it "is the formula of each, its value, and each cell it read, once, with its source" $ do
            origins <- originsFrom farmIn (sourced ["chain,IN organic,yield,kg/ha,Field survey 2025", "fertiliser,,n_content,,Analysis"])
            map lineOf origins `shouldBe` [("fertilisers", Just "quantity / yield", "kg"), ("n2o", Just "total(fertiliser_use; quantity * fertiliser.n_content * ef_n2o) * 44/28 / yield", "kg")]
            map (\one -> ((), gvStated one)) origins `shouldBeNear` [((), 5000 / 1700), ((), 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
            foldMap gvCells (take 1 origins)
                `shouldBe` [ CellRead "fertiliser_use" (Just "1") "fertiliser" "compost" []
                           , CellRead "fertiliser" (Just "compost") "supplier" "compost" []
                           , CellRead "fertiliser_use" (Just "1") "quantity" "5000" []
                           , CellRead "chain" (Just "IN organic") "yield" "1700" ["Field survey 2025"]
                           ]
            [crSources cell | one <- origins, cell <- gvCells one, crColumn cell == "n_content"] `shouldBe` [["Analysis"]]

        it "goes through what the recipe computes, down to the cells" $ do
            origins <- originsFrom ginningIn chainFiles
            [S.fromList [column | CellRead{crColumn = ColumnName column} <- gvCells one] | one <- origins, vlName one == "lorry"]
                `shouldBe` [S.fromList ["lorry", "haul_ginning", "fibre", "seed", "price_fibre", "price_seed"]]

        it "is two answers for two lines that are one in the process, whose amounts add up to it" $ do
            origins <- originsFrom farmIn (compost [("2", "kg"), ("0.001", "t")])
            [(stText (rlAmount (vlLine (gvLine one))), gvStated one) | one <- take 2 origins] `shouldBe` [(Nothing, 2), (Nothing, 0.001)]
            [((), coAmount counted) | Right counted <- map gvCounts (take 2 origins)] `shouldBeNear` [((), 2), ((), 1)]

        it "says which exception made the line, and gives the formula of that one" $ do
            origins <- originsFrom ginningIn (except ["line = \"lorry\"", "replace = { amount = \"2 * haul_ginning\" }"])
            [(stText (rlAmount (vlLine (gvLine one))), stText (rlAmount before)) | one <- origins, ReplacedBy before _ <- [vlMade (gvLine one)]]
                `shouldBe` [(Just "2 * haul_ginning", Just "haul_ginning * fibre_share / fibre")]

        it "says why a line gives nothing, with the cell that says so" $ do
            origins <- originsFrom ginningIn (seedFrom "none: bought ginned")
            [(notCountedText why, [crColumn cell | cell <- gvCells one, crColumn cell == "seed_from"]) | one@Given{gvCounts = Left why} <- origins] `shouldBe` [("none: bought ginned", ["seed_from"])]
            cancelled <- originsFrom farmIn (compost [("1", "kg"), ("-1", "kg")])
            [() | Left Cancelled <- map gvCounts cancelled] `shouldBe` [(), ()]

        it "is what blocks the process where it cannot be computed" $ do
            book <- reading chainFiles
            either (map blockingText . NE.toList) (const []) (originsOf vocabulary book ginningTr) `shouldBe` ["chain.csv, TR conventional: lpg_ginning is empty"]

    describe "an exception" $ do
        it "buys from another supplier for its variant, the amount as in the recipe" $ do
            made <- generated (except ["line = \"electricity\"", "replace = { supplier = \"grid_tr\" }"])
            amountsOf ginningIn made `shouldBeNear` [(prActivity farmRef, seedCotton), (prActivity gridTrRef, 180 * share / 340 / 3.6), (prActivity lorryRef, 30 * share / 340)]

        it "leaves the other variants as they are" $ do
            made <- generated (excepting "ginning.toml" "TR conventional" ["line = \"lpg\"", "remove = true"] chainFiles)
            before <- generated chainFiles
            amountsOf ginningIn made `shouldBe` amountsOf ginningIn before
            blockedBy ginningTr made `shouldBe` []

        it "that replaces an empty cell no longer blocks its variant" $ do
            made <- generated (excepting "ginning.toml" "TR conventional" ["line = \"lpg\"", "replace = { amount = \"2 * fibre_share\", unit = \"kWh\" }"] chainFiles)
            blockedBy ginningTr made `shouldBe` []
            let shareTr = 400 * 1.70 / (400 * 1.70 + 550 * 0.30)
            lookup (prActivity heatRef) (amountsOf ginningTr made) `shouldSatisfy` maybe False (\x -> abs (x - 2 * shareTr * 3.6) < 1e-9)

        it "adds a line that reads what the recipe computes" $ do
            made <- generated (except ["line = \"manure\"", "add = { kind = \"input\", supplier = \"compost\", amount = \"3 * fibre_share\", unit = \"kg\" }"])
            filter ((== prActivity compostRef) . fst) (amountsOf ginningIn made) `shouldBeNear` [(prActivity compostRef, 3 * share)]
            gnTwice made `shouldBe` []

        it "that adds a line for what the variant already takes is told, with the line to correct" $ do
            made <- generated (except ["line = \"rail\"", "add = { kind = \"input\", supplier = \"lorry\", amount = 1, unit = \"t*km\" }"])
            gnTwice made `shouldBe` [Twice{twVariant = ginningIn, twAdded = "rail", twLine = "lorry"}]

        it "is named, and not the line of the recipe, by what goes wrong in the line it makes" $ do
            replaced <- generated (except ["line = \"lorry\"", "replace = { unit = \"kWh\" }"])
            blockedBy ginningIn replaced `shouldBe` ["ginning.toml, exception IN organic, lorry: kWh does not convert to t*km, the unit of lorry"]
            added <- generated (except ["line = \"manure\"", "add = { kind = \"input\", supplier = \"compost\", amount = 3, unit = \"MJ\" }"])
            blockedBy ginningIn added `shouldBe` ["ginning.toml, exception IN organic, manure: MJ does not convert to kg, the unit of compost"]

        it "is not named by what goes wrong in what it leaves as the recipe says" $ do
            let inKwh = changed "ginning.toml" "unit     = \"t*km\"" "unit     = \"kWh\""
            made <- generated (inKwh (except ["line = \"lorry\"", "replace = { amount = 2 }"]))
            blockedBy ginningIn made `shouldBe` ["ginning.toml, line lorry: kWh does not convert to t*km, the unit of lorry"]
            blockedBy ginningTr made `shouldContain` blockedBy ginningIn made

    describe "a check" $ do
        it "passes on the value an exception accepts, and fails again once it moves away" $ do
            let accepting value = excepting "farm.toml" "IN organic" ["check = \"mass\"", "accept = " <> value] (mass "fibre + seed" "60")
            failed (accepting "900") `shouldReturn` []
            failed (accepting "840") `shouldReturn` []
            failed (accepting "839") `shouldReturn` [(farmIn, ["farm.toml, check mass: 900 where 839 is accepted, within 60"])]

        it "whose other value is missing passes on the value an exception accepts" $ do
            let files = changed "farm.toml" "right = 1000" "right = \"lpg_ginning\"" (mass "fibre + seed" "60")
            failed files >>= (`shouldSatisfy` any ((== farmTr) . fst))
            failed (excepting "farm.toml" "TR conventional" ["check = \"mass\"", "accept = 950"] files) >>= (`shouldSatisfy` all ((/= farmTr) . fst))

        it "fails for the variant whose two values are apart, and says both" $
            failed (mass "fibre + seed" "60") `shouldReturn` [(farmIn, ["farm.toml, check mass: 900 where 1000 is expected, within 60"])]

        it "holds up to the distance it allows" $
            failed (mass "fibre + seed" "100") `shouldReturn` []

        it "has not passed where a value is missing" $
            failed (mass "fibre + seed + 0 * lpg_ginning" "100") `shouldReturn` [(farmTr, ["chain.csv, TR conventional: lpg_ginning is empty"])]

        it "does not keep a process from being computed" $
            generated (mass "fibre + seed" "60") >>= (`shouldBe` []) . blockedBy farmIn

farmIn, farmTr, ginningIn, ginningTr :: Variant
farmIn = Variant "farm" "IN organic"
farmTr = Variant "farm" "TR conventional"
ginningIn = Variant "ginning" "IN organic"
ginningTr = Variant "ginning" "TR conventional"

reading :: M.Map FileName Text -> IO RecipeBook
reading = either (fail . T.unpack . T.intercalate "\n" . NE.toList) pure . readBook

-- | Every variant of the model, each under an identifier unless its name cannot be written.
asked :: RecipeBook -> M.Map Variant VariantAsked
asked = M.mapWithKey (\variant found -> VariantAsked{vaProcess = refOf variant <$ found, vaWithheld = M.empty}) . described

refOf :: Variant -> ProcessRef
refOf variant@(Variant (RecipeName recipe) (RowKey key)) = M.findWithDefault (ProcessRef (named "process") (named "product")) variant (M.fromList [(farmIn, farmRef), (farmTr, farmTrRef), (ginningIn, ginningRef)])
  where
    named :: Text -> UUID
    named what = UUID5.generateNamed UUID5.namespaceURL (BS.unpack (TE.encodeUtf8 (T.intercalate "/" [what, recipe, key])))

generated :: M.Map FileName Text -> IO Generated
generated files = (\book -> generate vocabulary book (asked book)) <$> reading files

originsFrom :: Variant -> M.Map FileName Text -> IO [Given]
originsFrom variant files = do
    book <- reading files
    either (fail . show) pure (originsOf vocabulary book variant)

vlName :: Given -> LineName
vlName = rlName . vlLine . gvLine

lineOf :: Given -> (LineName, Maybe Text, Text)
lineOf one = (vlName one, stText (rlAmount line), rlUnit line)
  where
    line :: RecipeLine
    line = vlLine (gvLine one)

readyOf :: Variant -> Generated -> IO GeneratedProcess
readyOf variant made = maybe (fail (show variant <> " is not ready: " <> show (blockedBy variant made))) pure (M.lookup variant (gnReady made))

-- | What each line of a process reaches, its product aside, and how much.
amountsOf :: Variant -> Generated -> [(UUID, Double)]
amountsOf variant made = [reached line | process <- foldMap pure (M.lookup variant (gnReady made)), line <- exchanges (gpActivity process), not (exchangeIsReference line)]
  where
    reached :: Exchange -> (UUID, Double)
    reached line = (supplierOrFlow line, exchangeAmount line)

supplierOrFlow :: Exchange -> UUID
supplierOrFlow line = fromMaybe (exchangeFlowId line) (statedSupplier line)

blockedBy :: Variant -> Generated -> [Text]
blockedBy variant = maybe [] (map blockingText . NE.toList) . M.lookup variant . gnBlocked

blocks :: M.Map FileName Text -> (Variant, [Text]) -> Expectation
blocks files (variant, reasons) = generated files >>= (`shouldBe` reasons) . blockedBy variant

told :: Uncounted -> (Variant, LineName, Text, Text)
told one = (ucVariant one, ucLine one, why, ucUnit one)
  where
    why :: Text
    why = case ucWhy one of
        WrittenNone reason -> "none: " <> cellReasonText reason
        CountedElsewhere reason -> "elsewhere: " <> cellReasonText reason
        Cancelled -> "cancelled"

-- | The files with one exception for the ginning of the first chain.
except :: [Text] -> M.Map FileName Text
except said = excepting "ginning.toml" "IN organic" said chainFiles

farm :: Text -> Text -> M.Map FileName Text
farm old new = changed "farm.toml" old new chainFiles

without :: ProcessRef -> M.Map FileName Text
without ref = changed "suppliers.csv" (processRefText ref) "" chainFiles

-- | The ginning of the first chain buys the seed cotton its column seed_from says.
seedFrom :: Text -> M.Map FileName Text
seedFrom named =
    changed "chain.csv" "haul_ginning\n" "haul_ginning,seed_from\n"
        . changed "chain.csv" ",0,30\n" (",0,30," <> named <> "\n")
        . changed "chain.csv" ",,25\n" ",,25,\n"
        $ changed "ginning.toml" "recipe = \"farm\"" "recipe = \"farm\"\nvariant = \"seed_from\"" chainFiles

buying :: Text -> Text -> Text
buying made bought =
    T.unlines
        [ "name = \"" <> made <> "\""
        , "variants = \"chain\""
        , "process = \"" <> made <> ", {chain}\""
        , "place = \"{place}\""
        , "product = { name = \"" <> made <> "\", amount = 1, unit = \"kg\" }"
        , "[[inputs]]"
        , "line = \"other\""
        , "recipe = \"" <> bought <> "\""
        , "amount = 0.1"
        , "unit = \"kg\""
        ]

-- | The farm buying compost in several lines of its recipe, each with its amount and unit.
compost :: [(Text, Text)] -> M.Map FileName Text
compost parts = farm (one "\"fertilisers\"" "\"quantity / yield\"" "\"kg\"") (T.intercalate "\n[[inputs]]\n" [one ("\"part " <> T.pack (show n) <> "\"") amount ("\"" <> unit <> "\"") | (n, (amount, unit)) <- zip [1 :: Int ..] parts])
  where
    one :: Text -> Text -> Text -> Text
    one line amount unit = "line     = " <> line <> "\nfor_each = \"fertiliser_use\"\nsupplier = \"fertiliser.supplier\"\namount   = " <> amount <> "\nunit     = " <> unit <> "\n"

n2oOfCompost :: (UUID, Double)
n2oOfCompost = (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)

-- | The ginning with one more kilowatt-hour, from the supplier of this key, and one more row of suppliers.
secondGrid :: Text -> Text -> M.Map FileName Text -> M.Map FileName Text
secondGrid row key =
    M.adjust (<> row) "suppliers.csv"
        . M.insert "lighting.csv" ("lamp\n" <> key <> "\n")
        . M.adjust (<> "\n[[inputs]]\nline = \"lighting\"\nsupplier = \"lighting.lamp\"\namount = 1\nunit = \"kWh\"\n") "ginning.toml"

mass :: Text -> Text -> M.Map FileName Text
mass left within = M.adjust (<> "\n[[checks]]\ncheck = \"mass\"\nname = \"Mass of a bale\"\nleft = \"" <> left <> "\"\nright = 1000\nwithin = " <> within <> "\n") "farm.toml" chainFiles

failed :: M.Map FileName Text -> IO [(Variant, [Text])]
failed files = map (fmap (map blockingText . NE.toList)) . M.toList . failedChecks <$> reading files

sourced :: [Text] -> M.Map FileName Text
sourced rows = M.insert "sources.csv" (T.unlines ("table,row,column,unit,source" : rows)) chainFiles

commentOf :: UUID -> GeneratedProcess -> Maybe Text
commentOf reached made = firstOf [exchangeComment line | line <- exchanges (gpActivity made), supplierOrFlow line == reached]
  where
    firstOf :: [Maybe Text] -> Maybe Text
    firstOf = foldr const Nothing

treatment :: Text
treatment =
    T.unlines
        [ "name = \"Treatment\""
        , "variants = \"place\""
        , "process = \"wastewater treatment, {place}\""
        , "place = \"{place}\""
        , "product = { name = \"wastewater\", amount = -1, unit = \"m3\" }"
        ]
