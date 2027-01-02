{-# LANGUAGE OverloadedStrings #-}

{- | A process model proposed from processes already written: once written with
them taken over, none of them changes.
-}
module RecipeFromSpec (spec, boiler, boilerRef, input) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Monad (forM_, void)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import CrossDBRegionalLCIAFixture (mkUUID)
import Data.JournalFile (noOrigin)
import Database.ActivityEntry (EntryKind (..), EntryText (..), readEntry)
import Database.Author
import Database.Block (heldRows, productKey)
import Database.Edit (RecipesSent (..), WriteVerb (..), createDatabase, refusalMessage, writeActivities, writeRecipes)
import Database.Journal (nothingStated)
import Database.Line (Quantity (..), productLine, recorded, supplierLine)
import Database.Manager (DatabaseManager (..), LoadedDatabase (..), getDatabase, unloadDatabase)
import Database.Rebuild (insertActivities)
import Database.Recipe (blockingText)
import Database.RecipeFile (DatabaseName (..), FileName (..), SupplierHome (..))
import Database.RecipeFrom
import Database.RecipeSaid (textSent)
import Database.RecipeWrite (RecipesAsked (..), RecipesReport (..), filesAlone)
import RecipeFixture
import RecipeTransferSpec (handWritten, sending, trying)
import RecipeTrial (Trial (..), TriedProcess (..))
import SubstanceRegistry (Cas (..))
import TestHelpers (mkActivity)
import Types

spec :: Spec
spec = describe "RecipeFrom" $ do
    filesSpec
    namesSpec
    roundTripSpec
    fromFilesSpec
    lossSpec
    refusalSpec

filesSpec :: Spec
filesSpec = describe "the files that make given processes" $ do
    it "hold what the processes share once, and the rest in a row for each" $
        withEmptyModel $ \manager -> do
            handWritten manager [boiler "gas" "IN" [input heatRef 3, input gridInRef 0.5, emitted 0.1], boiler "oil" "TR" [input heatRef 3, input gridTrRef 0.7, emitted 0.2]]
            texts <- proposedTexts manager [boilerRef "gas" "IN", boilerRef "oil" "TR"]
            M.lookup "boiler.csv" texts
                `shouldBe` Just "boiler,place,electricity_supplier,electricity,dinitrogen_monoxide\ngas,IN,boiler_electricity,0.5,0.1\noil,TR,boiler_electricity_2,0.7,0.2\n"
            M.lookup "boiler_common.csv" texts `shouldBe` Just "heat_supplier,dinitrogen_monoxide_flow\nboiler_heat,boiler_dinitrogen_monoxide\n"
            M.lookup "boiler.toml" texts
                `shouldBe` Just
                    ( T.unlines
                        [ "name = \"boiler\""
                        , "variants = \"boiler\""
                        , "process = \"boiler, {boiler}\""
                        , "place = \"{place}\""
                        , ""
                        , "[product]"
                        , "name = \"steam\""
                        , "amount = 1"
                        , "unit = \"kg\""
                        , ""
                        , "[[inputs]]"
                        , "line = \"heat\""
                        , "supplier = \"boiler_common.heat_supplier\""
                        , "amount = 3"
                        , "unit = \"MJ\""
                        , ""
                        , "[[inputs]]"
                        , "line = \"electricity\""
                        , "supplier = \"electricity_supplier\""
                        , "amount = \"electricity\""
                        , "unit = \"kWh\""
                        , ""
                        , "[[emissions]]"
                        , "line = \"Dinitrogen monoxide\""
                        , "flow = \"boiler_common.dinitrogen_monoxide_flow\""
                        , "amount = \"dinitrogen_monoxide\""
                        , "unit = \"kg\""
                        ]
                    )
            unmoved manager [boilerRef "gas" "IN", boilerRef "oil" "TR"]

    it "say that a process lacks a line, whose supplier the others have each their own" $
        withEmptyModel $ \manager -> do
            handWritten manager [boiler "gas" "IN" [input gridInRef 0.5], boiler "oil" "TR" [input gridTrRef 0.7], boiler "wood" "FR" [input heatRef 1]]
            let refs = [boilerRef "gas" "IN", boilerRef "oil" "TR", boilerRef "wood" "FR"]
            texts <- proposedTexts manager refs
            M.lookup "boiler.csv" texts
                `shouldBe` Just "boiler,place,electricity_supplier,electricity,heat\ngas,IN,boiler_electricity,0.5,0\noil,TR,boiler_electricity_2,0.7,0\nwood,FR,none: the process has no such line,0,1\n"
            unmoved manager refs

    it "have a line for each supplier where one process buys the same product twice" $
        withEmptyModel $ \manager -> do
            handWritten manager [boiler "gas" "IN" [input gridInRef 0.5, input gridTrRef 0.2, input gridInRef 0.25], boiler "oil" "TR" [input gridTrRef 0.7]]
            let refs = [boilerRef "gas" "IN", boilerRef "oil" "TR"]
            texts <- proposedTexts manager refs
            M.lookup "boiler.csv" texts `shouldBe` Just "boiler,place,electricity,electricity_2\ngas,IN,0.75,0.2\noil,TR,0,0.7\n"
            unmoved manager refs

    it "leave out the lines that add up to zero, and hold every other amount to its last digit" $
        withEmptyModel $ \manager -> do
            let amounts = [1 / 3, 0.1 + 0.2, 1.0e-9, 1.234e-14, 6.02e23, -0.7]
                refs = [boilerRef (T.pack (show n)) "IN" | n <- [1 .. length amounts]]
            handWritten manager [boiler (T.pack (show n)) "IN" [input heatRef amount, input ureaRef 2, input compostRef (1 / 7), input ureaRef (-2)] | (n, amount) <- zip [1 :: Int ..] amounts]
            before <- heldModel manager
            texts <- proposedTexts manager refs
            forM_ (M.elems texts) (`shouldNotSatisfy` ("urea" `T.isInfixOf`))
            unmoved manager refs
            takenOver manager refs
            after <- heldModel manager
            map (`boughtBy` after) refs `shouldBe` map (filter ((/= Just (prActivity ureaRef)) . fst) . (`boughtBy` before)) refs

    it "make one process of a single one, which another place can join" $
        withEmptyModel $ \manager -> do
            handWritten manager [boiler "gas" "IN" [input heatRef 3]]
            texts <- proposedTexts manager [boilerRef "gas" "IN"]
            M.lookup "boiler_gas.csv" texts `shouldBe` Just "boiler_gas,place\nIN,IN\n"
            unmoved manager [boilerRef "gas" "IN"]
            told <- sending manager (filesAlone (Just <$> M.adjust (<> "FR,FR\n") "boiler_gas.csv" texts)){raTakeOver = [processRefText (boilerRef "gas" "IN")]}
            M.elems (rtMade told) `shouldBe` [boilerRef "gas" "FR"]

namesSpec :: Spec
namesSpec = describe "the names they are given" $ do
    forM_
        [ ("a function", "log", "log_2")
        , ("a digit first", "2-propanol", "v_2_propanol")
        , ("no letter a formula writes", "丙酮", "v")
        , ("the name of the variants", "boiler", "boiler_2")
        , ("the column of the place", "Place", "place_2")
        ]
        $ \(what, product', column) ->
            it ("stay apart from what a formula reads otherwise: " <> what) $
                withSold product' $ \manager -> do
                    handWritten manager [boiler "gas" "IN" [input diggerRef 1], boiler "oil" "IN" [input diggerRef 2]]
                    let refs = [boilerRef "gas" "IN", boilerRef "oil" "IN"]
                    texts <- proposedTexts manager refs
                    (T.takeWhile (/= '\n') <$> M.lookup "boiler.csv" texts) `shouldBe` Just ("boiler,place," <> column)
                    unmoved manager refs

    it "stay apart from the function that adds lines up" $
        withEmptyModel $ \manager -> do
            handWritten manager [(boiler "gas" "IN" [input heatRef 1]){aaName = "Total"}]
            let refs = [ProcessRef (authoredActivityUUID "Total" "IN") (authoredProductUUID "steam" "kg")]
            texts <- proposedTexts manager refs
            M.lookup "total_2.csv" texts `shouldBe` Just "total_2,place\nIN,IN\n"
            unmoved manager refs

    it "stay apart from one another when only a capital tells them apart" $
        withSold "Heat" $ \manager -> do
            handWritten manager [boiler "gas" "IN" [input heatRef 1, input diggerRef 1], boiler "oil" "IN" [input heatRef 2, input diggerRef 2]]
            let refs = [boilerRef "gas" "IN", boilerRef "oil" "IN"]
            texts <- proposedTexts manager refs
            (T.takeWhile (/= '\n') <$> M.lookup "boiler.csv" texts) `shouldBe` Just "boiler,place,heat,heat_2"
            unmoved manager refs

    it "stay apart from the files, the columns and the rows of the model there is, which none of its processes feels" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            let named' name place = (boiler "" place [input heatRef 1, input gridInRef 1, emitted 0.3]){aaName = name}
                refOf' name place = ProcessRef (authoredActivityUUID name place) (authoredProductUUID "steam" "kg")
            forM_ [("Chain", "chain_2"), ("Suppliers", "suppliers_2"), ("Yield", "yield")] $ \(name, called) -> do
                handWritten manager [named' name "IN", named' name "TR"]
                proposal <- proposing manager [refOf' name "IN", refOf' name "TR"]
                M.keys (prFiles proposal) `shouldContain` [FileName (called <> ".csv")]
                trial <- trying manager (accepting proposal)
                (map tpProcess (tlProcesses trial), tlRefusals trial) `shouldBe` ([], [])
            before <- heldModel manager
            texts <- proposedTexts manager [refOf' "Chain" "IN", refOf' "Chain" "TR"]
            -- The heat and the electricity of India have their rows there already.
            M.lookup "suppliers.csv" texts `shouldBe` Nothing
            M.lookup "flows.csv" texts `shouldBe` Nothing
            takenOver manager [refOf' "Chain" "IN", refOf' "Chain" "TR"]
            after <- heldModel manager
            forM_ (map snd mintedMade) $ \ref -> linesOf ref after `shouldBe` linesOf ref before

    it "leave a row of the same word to the process it names" $
        withEmptyModel $ \manager -> do
            writes manager (M.map (T.replace "lpg_heat" "boiler_urea") sentFiles)
            handWritten manager [boiler "gas" "IN" [input ureaRef 1, input laterOne 2], boiler "oil" "IN" [input laterOne 1]]
            unmoved manager [boilerRef "gas" "IN", boilerRef "oil" "IN"]
  where
    laterOne :: ProcessRef
    laterOne = lorryRef

roundTripSpec :: Spec
roundTripSpec = describe "the processes once taken over" $ do
    it "are as they were, one of them buying from another" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            let refs = map snd mintedMade
            _ <- sending manager RecipesAsked{raFiles = M.map (const Nothing) sentFiles, raTakeOver = [], raKeep = map processRefText refs}
            unmoved manager refs
            before <- heldModel manager
            takenOver manager refs
            after <- heldModel manager
            M.elems (M.fromList (madeVariants (dbRecipes after))) `shouldMatchList` refs
            forM_ refs $ \ref -> linesOf ref after `shouldBeNear` linesOf ref before
            reloaded manager >>= (`shouldBeAs` after)

    it "are as they were, buying from a process that the model makes already" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            let farm = minted "farm" "IN organic"
            handWritten manager [boiler "gas" "IN" [input farm 1], boiler "oil" "IN" [input farm 2]]
            texts <- proposedTexts manager [boilerRef "gas" "IN", boilerRef "oil" "IN"]
            -- Named by its variant, for it to be bought still when the model makes it otherwise.
            M.lookup "suppliers.csv" texts `shouldSatisfy` maybe False ("boiler_seed_cotton,,,,,,,farm,IN organic\n" `T.isSuffixOf`)
            unmoved manager [boilerRef "gas" "IN", boilerRef "oil" "IN"]

    it "are as they were, with one emission filed in two places" $
        withCreated waterBackground $ \manager _ -> do
            let water flow amount = line AuthoredBio{abFlow = FlowById flow, abDirection = Resource, abAmount = amount, abUnit = Just "m3", abComment = Nothing, abSpread = Nothing}
            handWritten manager [boiler "gas" "IN" [water waterId 1, water riverId 2], boiler "oil" "IN" [water waterId 3]]
            unmoved manager [boilerRef "gas" "IN", boilerRef "oil" "IN"]

    it "are as they were, handing a waste to its treatment" $
        withCreated treating $ \manager _ -> do
            let waste amount = line AuthoredWasteOutput{awProvider = processRefText treatmentRef, awAmount = amount, awUnit = Nothing, awComment = Nothing, awSpread = Nothing}
            handWritten manager [boiler "gas" "IN" [waste 1], boiler "oil" "IN" [waste 3]]
            texts <- proposedTexts manager [boilerRef "gas" "IN", boilerRef "oil" "IN"]
            M.lookup "boiler.toml" texts `shouldSatisfy` maybe False ("[[wastes]]" `T.isInfixOf`)
            unmoved manager [boilerRef "gas" "IN", boilerRef "oil" "IN"]

    it "are as they were when their names share nothing, hold a brace, or part at a blank" $
        forM_ [("dryer -gas", "dryer - oil"), ("dryer Gas", "dryer gas"), ("Forge", "Kiln"), ("oven {old}", "oven {new}"), ("dryer }", "dryer")] $ \(one, other) ->
            withEmptyModel $ \manager -> do
                let called name amount = (boiler "" "IN" [input heatRef amount]){aaName = name}
                    refs = [ProcessRef (authoredActivityUUID name "IN") (authoredProductUUID "steam" "kg") | name <- [one, other]]
                handWritten manager [called one 1, called other 2]
                unmoved manager refs

    it "are the same in another database, which buys from theirs" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            handWritten manager [boiler "gas" "IN" [input heatRef 3, input (minted "farm" "IN organic") 1], boiler "oil" "TR" [input gridTrRef 0.7]]
            source <- heldModel manager
            void (built =<< createDatabase manager "copy" ["background", "model"])
            holding <- ldDatabase <$> loadedAs manager "copy"
            let ids = boilerRef "gas" "IN" :| [boilerRef "oil" "TR"]
                places = Places{plHolding = Loaded (DatabaseName "copy") holding, plSource = Just (unlicensed (Loaded (DatabaseName "model") source)), plUnits = fixtureUnits}
            proposal <- told' (proposed places (NE.map processRefText ids))
            prTakeOver proposal `shouldBe` []
            _ <- built . first refusalMessage =<< writeRecipes manager "copy" noOrigin RecipesSent{stStated = nothingStated, stAsked = accepting proposal}
            copied <- ldDatabase <$> loadedAs manager "copy"
            forM_ ids $ \ref -> boughtBy ref copied `shouldBeNear` boughtBy ref source

    it "are the same in the database that theirs buys from, which holds their supplier itself" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            void (built =<< createDatabase manager "copy" ["background", "model"])
            let farm = minted "farm" "IN organic"
            _ <- built . first refusalMessage =<< writeActivities manager "copy" noOrigin nothingStated CreateActivities [boiler "gas" "IN" [input farm 1]]
            source <- ldDatabase <$> loadedAs manager "copy"
            holding <- heldModel manager
            proposal <- told' (proposed Places{plHolding = Loaded (DatabaseName "model") holding, plSource = Just (unlicensed (Loaded (DatabaseName "copy") source)), plUnits = fixtureUnits} (NE.singleton (processRefText (boilerRef "gas" "IN"))))
            void (built =<< unloadDatabase manager "copy")
            void (sending manager (accepting proposal))
            after <- heldModel manager
            boughtBy (boilerRef "gas" "IN") after `shouldBe` [(Just (prActivity farm), 1)]

fromFilesSpec :: Spec
fromFilesSpec = describe "a process read from the files of the database" $ do
    it "has variants in that database, where it stays, and its copy waits for another name or place" $
        withEmptyModel $ \manager -> do
            readingFiles manager fromItsFiles
            before <- heldModel manager
            proposal <- proposing manager [readRef]
            prTakeOver proposal `shouldBe` []
            trial <- trying manager (accepting proposal)
            (map tpProcess (tlProcesses trial), tlRefusals trial, waiting (tlReport trial)) `shouldBe` ([], [], [alreadyThere])
            report <- sending manager (accepting proposal)
            (M.elems (rtMade report), waiting report) `shouldBe` ([], [alreadyThere])
            after <- heldModel manager
            keysOf after `shouldBe` keysOf before

    it "is unchanged beside a variant of another place, which buys the same" $
        withEmptyModel $ \manager -> do
            readingFiles manager fromItsFiles
            before <- heldModel manager
            texts <- proposedTexts manager [readRef]
            report <- sending manager (filesAlone (M.map Just (changed "boiler_gas.csv" "IN,IN" "FR,FR" texts)))
            (M.elems (rtMade report), waiting report) `shouldBe` ([boilerRef "gas" "FR"], [])
            after <- heldModel manager
            linesOf readRef after `shouldBe` linesOf readRef before
            linesOf (boilerRef "gas" "FR") after `shouldBeNear` linesOf readRef before

    it "holds back its own copy alone, and is still what the others buy" $
        withEmptyModel $ \manager -> do
            readingFiles manager fromItsFiles
            handWritten manager [boiler "oil" "IN" [input readRef 2]]
            report <- proposing manager [readRef, boilerRef "oil" "IN"] >>= sending manager . accepting
            (M.elems (rtTaken report), M.elems (rtMade report)) `shouldBe` ([boilerRef "oil" "IN"], [])
            after <- heldModel manager
            boughtBy (boilerRef "oil" "IN") after `shouldBe` [(Just (prActivity readRef), 2)]

    it "lets through a variant of its name and its place that makes another product" $
        withEmptyModel $ \manager -> do
            readingFiles manager fromItsFiles
            texts <- proposedTexts manager [readRef]
            report <- sending manager (filesAlone (M.map Just (changed "boiler_gas.toml" "name = \"steam\"" "name = \"hot water\"" texts)))
            (M.size (rtMade report), waiting report) `shouldBe` (1, [])

    it "has the copy of a process of another database wait beside it too" $
        withEmptyModel $ \manager -> do
            void (built =<< createDatabase manager "source" ["background"])
            _ <- built . first refusalMessage =<< writeActivities manager "source" noOrigin nothingStated CreateActivities [boiler "gas" "IN" [input heatRef 3]]
            source <- ldDatabase <$> loadedAs manager "source"
            readingFiles manager fromItsFiles
            holding <- heldModel manager
            proposal <- told' (proposed Places{plHolding = Loaded (DatabaseName "model") holding, plSource = Just (unlicensed (Loaded (DatabaseName "source") source)), plUnits = fixtureUnits} (NE.singleton (processRefText (boilerRef "gas" "IN"))))
            report <- sending manager (accepting proposal)
            (M.elems (rtMade report), waiting report) `shouldBe` ([], [alreadyThere])

    it "waits too when the files write the same name with a blank more" $
        withEmptyModel $ \manager -> do
            readingFiles manager fromItsFiles
            texts <- proposedTexts manager [readRef]
            withEmptyModel $ \other -> do
                readingFiles other fromItsFiles{activityName = "boiler, gas "}
                report <- sending other (filesAlone (M.map Just texts))
                (M.elems (rtMade report), waiting report) `shouldBe` ([], [alreadyThere])

    it "has its copy take of itself what it takes of itself" $
        withEmptyModel $ \manager -> do
            readingFiles manager fromItsFiles{activityLines = packExchanges (supplierLine (recorded Here readRef) (Quantity 0.05 (unitIdOf "kg") Nothing) : exchanges fromItsFiles)}
            texts <- proposedTexts manager [readRef]
            void (sending manager (filesAlone (M.map Just (changed "boiler_gas.csv" "IN,IN" "FR,FR" (changed "suppliers.csv" "boiler_gas,IN" "boiler_gas,FR" texts)))))
            after <- heldModel manager
            boughtBy (boilerRef "gas" "FR") after `shouldMatchList` [(Just (prActivity (boilerRef "gas" "FR")), 0.05), (Just (prActivity heatRef), 3)]
            boughtBy readRef after `shouldMatchList` [(Just (prActivity readRef), 0.05), (Just (prActivity heatRef), 3)]

    it "does not undo a process made before it was told apart" $
        withEmptyModel $ \manager -> do
            handWritten manager [boiler "gas" "IN" [input heatRef 3]]
            takenOver manager [boilerRef "gas" "IN"]
            readingFiles manager fromItsFiles
            report <- sending manager (filesAlone M.empty)
            waiting report `shouldBe` []
            after <- heldModel manager
            M.elems (M.fromList (madeVariants (dbRecipes after))) `shouldBe` [boilerRef "gas" "IN"]
  where
    alreadyThere :: Text
    alreadyThere = "the recipe boiler_gas for IN: this database already holds boiler, gas (IN), read from its files: give the variant another name or place"

    waiting :: RecipesReport -> [Text]
    waiting = map blockingText . M.keys . rtBlocked

    -- The boiler of gas in India, under an identifier that its name and its place do not give.
    readRef :: ProcessRef
    readRef = ProcessRef (mkUUID 401) (mkUUID 402)

    readingFiles :: DatabaseManager -> Activity -> IO ()
    readingFiles manager read' = do
        db <- heldModel manager
        holding <- built (insertActivities fixtureUnits [inserted readRef read'] db{dbTechFlows = M.insert (prProduct readRef) steam (M.union (dbTechFlows db) (sdbTechFlows background)), dbUnits = M.union (dbUnits db) (sdbUnits background)})
        atomically $ modifyTVar' (dmLoadedDbs manager) (M.adjust (\loaded -> loaded{ldDatabase = holding}) "model")

    fromItsFiles :: Activity
    fromItsFiles =
        (mkActivity "boiler, gas" [productLine ReferenceProduct readRef (Quantity 1 (unitIdOf "kg") Nothing), supplierLine (recorded (In "background") heatRef) (Quantity 3 (unitIdOf "MJ") Nothing)])
            { activityLocation = "IN"
            , activityUnit = "kg"
            }

    steam :: TechnosphereFlow
    steam = TechnosphereFlow{tfId = prProduct readRef, tfName = "steam", tfUnitId = unitIdOf "kg", tfSynonyms = M.empty, tfCAS = CasAbsent, tfSubstanceId = Nothing}

lossSpec :: Spec
lossSpec = describe "what a model does not state" $ do
    it "is none of the descriptions, the classifications and the comments" $
        withEmptyModel $ \manager -> do
            let noted text amount = line AuthoredTechInput{atiProvider = processRefText heatRef, atiAmount = amount, atiUnit = Nothing, atiComment = Just text, atiSpread = Nothing}
                shared = line AuthoredTechInput{atiProvider = processRefText ureaRef, atiAmount = 1, atiUnit = Nothing, atiComment = Just "The same everywhere", atiSpread = Nothing}
                documented kind name value = either (error . T.unpack) id (readEntry (EntryText kind name (Just value)))
                saying fuel place page = (boiler fuel place [noted page 3, shared]){aaDescription = ["Measured {twice}.", "In " <> place], aaEntries = [documented Classification "sector" "energy", documented Documentation "Technology" ("Burns " <> fuel)]}
                refs = [boilerRef "gas" "IN", boilerRef "oil" "TR"]
            handWritten manager [saying "gas" "IN" "Survey, page 1", saying "oil" "TR" "Survey, page 2"]
            proposal <- proposing manager refs
            prLost proposal `shouldBe` M.empty
            before <- heldModel manager
            report <- sending manager (accepting proposal)
            rtWarnings report `shouldBe` []
            after <- heldModel manager
            forM_ refs $ \ref -> saidOf ref after `shouldBe` saidOf ref before

    it "is listed for each process, as the write says it" $
        withEmptyModel $ \manager -> do
            let rough amount = line AuthoredTechInput{atiProvider = processRefText heatRef, atiAmount = amount, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing}
                weighed = (made "steam" 1){apDryMass = Just (StatedAmount "kg" 0.9)}
                refs = [boilerRef "gas" "IN", boilerRef "oil" "IN"]
            handWritten manager [(boiler "gas" "IN" [rough 3]){aaDescription = ["Measured."]}, (boiler "oil" "IN" [rough 4]){aaProducts = OneProduct weighed}]
            proposal <- proposing manager refs
            M.map NE.toList (prLost proposal) `shouldBe` M.fromList [(boilerRef "gas" "IN", ["the description"]), (boilerRef "oil" "IN", ["the price and the masses of its product"])]
            report <- sending manager (accepting proposal)
            rtWarnings report `shouldMatchList` ["boiler, gas (IN) is made by the model from now on, which does not state the description it had", "boiler, oil (IN) is made by the model from now on, which does not state the price and the masses of its product it had"]
  where
    saidOf :: ProcessRef -> Database -> Maybe ([Text], M.Map Text Text, [Maybe Text])
    saidOf ref db = (\act -> (activityDescription act, activityClassification act, map exchangeComment (exchanges act))) <$> M.lookup (productKey ref) (heldRows db)

refusalSpec :: Spec
refusalSpec = describe "what no model makes" $
    it "is refused, each process by its name and all at once" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            let press = (boiler "" "IN" []){aaName = "Press", aaProducts = SharedByShares (AtLeastTwo (SharedProduct (made "compost" 2) 40) (SharedProduct (made "oil" 1) 60) [])}
                farm = minted "farm" "IN organic"
                nowhere = (boiler "gas" "IN" [input heatRef 1]){aaLocation = ""}
                nowhereRef = ProcessRef (authoredActivityUUID "boiler, gas" "") (authoredProductUUID "steam" "kg")
                larger = (boiler "oil" "IN" []){aaProducts = OneProduct (made "steam" 10)}
            handWritten manager [press, nowhere, larger, boiler "gas" "IN" [input heatRef 1]]
            whys manager [farm, pressed "oil", diggerRef]
                `shouldReturn` [ "start from " <> processRefText farm <> ": the recipe farm for IN organic makes it already"
                               , "start from " <> processRefText (pressed "oil") <> ": a process of several products is not made by a model"
                               , "start from " <> processRefText diggerRef <> ": this database holds no such process"
                               ]
            whys manager [nowhereRef] `shouldReturn` ["boiler, gas () has no place"]
            whys manager [boilerRef "gas" "IN", boilerRef "oil" "IN"] `shouldReturn` ["variants make one same amount of product: boiler, gas (IN) makes 1 kg, and boiler, oil (IN) makes 10 kg"]

-- | A process that makes steam, written by its author.
boiler :: Text -> Text -> [AuthoredLine] -> AuthoredActivity
boiler fuel place lines' = AuthoredActivity{aaName = "boiler, " <> fuel, aaLocation = place, aaDescription = [], aaProducts = OneProduct (made "steam" 1), aaExchanges = lines', aaEntries = []}

boilerRef :: Text -> Text -> ProcessRef
boilerRef fuel place = ProcessRef (authoredActivityUUID ("boiler, " <> fuel) place) (authoredProductUUID "steam" "kg")

line :: AuthoredExchange -> AuthoredLine
line said = AuthoredLine said FromCall

input :: ProcessRef -> Double -> AuthoredLine
input ref amount = line AuthoredTechInput{atiProvider = processRefText ref, atiAmount = amount, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing}

emitted :: Double -> AuthoredLine
emitted amount = line AuthoredBio{abFlow = FlowById n2oId, abDirection = Emission, abAmount = amount, abUnit = Just "kg", abComment = Nothing, abSpread = Nothing}

-- | What a process buys, and how much, whether its author or a model wrote it.
boughtBy :: ProcessRef -> Database -> [(Maybe UUID, Double)]
boughtBy ref db = [(statedSupplier one, exchangeAmount one) | one <- inputsOf ref db]

-- | An engine whose background database also sells this product.
withSold :: Text -> (DatabaseManager -> IO a) -> IO a
withSold name act = withCreated background{sdbActivities = M.insert (productKey diggerRef) (activityMaking name sold) (sdbActivities background), sdbTechFlows = M.insert (prProduct sold) flow (sdbTechFlows background)} (const . act)
  where
    sold :: ProcessRef
    sold = diggerRef

    flow :: TechnosphereFlow
    flow = TechnosphereFlow{tfId = prProduct sold, tfName = name, tfUnitId = unitIdOf "kg", tfSynonyms = M.empty, tfCAS = CasAbsent, tfSubstanceId = Nothing}

proposing :: DatabaseManager -> [ProcessRef] -> IO Proposal
proposing manager refs = asking manager refs >>= told'

asking :: DatabaseManager -> [ProcessRef] -> IO (Either (NonEmpty Text) Proposal)
asking manager refs = do
    holding <- heldModel manager
    ids <- maybe (fail "no process") pure (NE.nonEmpty (map processRefText refs))
    pure (proposed Places{plHolding = Loaded (DatabaseName "model") holding, plSource = Nothing, plUnits = fixtureUnits} ids)

whys :: DatabaseManager -> [ProcessRef] -> IO [Text]
whys manager refs = either NE.toList (const []) <$> asking manager refs

-- | Another database that states no licence.
unlicensed :: Loaded -> OtherDatabase
unlicensed held = OtherDatabase{odLoaded = held, odAdded = Nothing, odLicence = LicenceUnstated}

told' :: Either (NonEmpty Text) a -> IO a
told' = built . first (T.intercalate "; " . NE.toList)

accepting :: Proposal -> RecipesAsked
accepting proposal = RecipesAsked{raFiles = M.map Just (prFiles proposal), raTakeOver = map processRefText (prTakeOver proposal), raKeep = []}

-- | The files proposed, as texts written from nothing or over those there are.
proposedTexts :: DatabaseManager -> [ProcessRef] -> IO (M.Map FileName Text)
proposedTexts manager refs = proposing manager refs >>= built . M.traverseWithKey (`textSent` Nothing) . prFiles

-- | Written with these processes taken over, the files refuse nothing and change none of them.
unmoved :: DatabaseManager -> [ProcessRef] -> Expectation
unmoved manager refs = do
    proposal <- proposing manager refs
    trial <- trying manager (accepting proposal)
    (map tpProcess (tlProcesses trial), tlRefusals trial, M.elems (rtTaken (tlReport trial))) `shouldSatisfy` \(moved, refusals, taken) -> null moved && null refusals && length taken == length refs

takenOver :: DatabaseManager -> [ProcessRef] -> Expectation
takenOver manager refs = proposing manager refs >>= void . sending manager . accepting

writes :: DatabaseManager -> M.Map FileName Text -> IO ()
writes manager = void . sending manager . filesAlone . M.map Just

loadedAs :: DatabaseManager -> Text -> IO LoadedDatabase
loadedAs manager name = getDatabase manager name >>= maybe (fail (T.unpack name <> " is not loaded")) pure

-- | The background and the treatment of a waste.
treating :: SimpleDatabase
treating =
    background
        { sdbActivities = M.insert (productKey treatmentRef) treatment (sdbActivities background)
        , sdbTechFlows = M.insert (prProduct treatmentRef) sludge (sdbTechFlows background)
        }
  where
    treatment :: Activity
    treatment = (mkActivity "sludge treatment" [productLine ReferenceInput treatmentRef (Quantity 1 (unitIdOf "kg") Nothing)]){activityLocation = "IN", activityUnit = "kg"}

    sludge :: TechnosphereFlow
    sludge = TechnosphereFlow{tfId = prProduct treatmentRef, tfName = "sludge", tfUnitId = unitIdOf "kg", tfSynonyms = M.empty, tfCAS = CasAbsent, tfSubstanceId = Nothing}

treatmentRef :: ProcessRef
treatmentRef = ProcessRef (mkUUID 301) (mkUUID 302)
