{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A whole process kept as written, and its products' processes divided from
it by the rebuild alone.

One kilogram of white sugar at 595 EUR/t, 0.253 kg of molasses at 182 and
0.373 kg of dried pulp at 136 bring in 0.692 EUR, 86 % of it from the sugar:
the sugar takes 5.74 of the 6.67 kg of beet.
-}
module WholeProcessSpec (spec) where

import API.MCP.Brief (briefProcesses)
import API.Types (ActivityForAPI (..), ActivityInfo (..), ActivitySummary (..), ExchangeWithUnit (..), SearchResults (..), Substitution (..), SubstitutionScope (..), WholeProcessAPI (..), toSelector)
import Control.Monad (forM, forM_, void)
import CrossDBRegionalLCIAFixture (mkUUID)
import Data.Aeson (Value (..), parseJSON, withObject, (.:))
import Data.Aeson.Types (parseEither)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing, mapMaybe, maybeToList)
import qualified Data.Set as S
import Data.Store (decode, encode)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Database.ActivityEntry (EntryKind (..), EntryText (..), readEntry)
import Database.Author (ActivityText (..), AmountFrom (..), AtLeastTwo (..), AuthorContext (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredPrice (..), AuthoredProduct (..), AuthoredProducts (..), EditedActivity (..), ExchangeEdit (..), ExchangeSelector (..), FlowRef (..), ResolvedInsert (..), SpreadEdit (..), applyExchangeEdits, authoredActivityUUID, authoredProductUUID, mapProducts, oneProduct, productsOf, validateAuthored)
import Database.Block (Row (..), Written (..), blockProducts, partOfWhole, processesAlone, writtenOf)
import Database.Journal (EditLine (..), FlowLine (..), JournalOp (..), Prior (..), Refiling (..), applyOp)
import Database.Loader (findAllCrossDBLinks)
import Database.Rebuild (deleteActivities, insertActivities, rebuildFromActivities)
import Database.Upload (DatabaseFormat (..))
import Matrix (Inventory, computeInventoryMatrix)
import ReadBackFixture (databaseFormats, throughFile)
import Service (ActivityFilterCore (..), SearchFilter (..), ServiceError (..), SortOrder (..), computeScalingVectorWithSubstitutionsCrossDB, getActivityInfo, noExclusions, resolveScorable, searchActivities)
import Test.Hspec
import TestHelpers (kgUnit, loadSampleDatabase, mkActivity, mkDepLookupFromMap, mkSolverFromDb, mkTechFlow, reference, shippedGeographies, techInput, withinTolerance)
import Types
import UnitConversion (defaultUnitConfig)
import WholeProcessFixture

spec :: Spec
spec = describe "WholeProcess" $ do
    describe "divided" $ do
        it "gives each product its part of every line, by price" $ do
            db <- opened (sugarFactory (By Price))
            amountsOf "sugar beet" db >>= near [5.737, 0.444, 0.489]
            amountsOf "carbon dioxide" db >>= near [0.0584, 0.0045, 0.0050]

        it "gives them other parts by wet mass" $ do
            db <- opened (sugarFactory (By WetMass))
            amountsOf "sugar beet" db >>= near [4.102, 1.038, 1.530]

        it "gives them the shares typed" $ do
            db <- opened (sharedAt [70, 20, 10])
            amountsOf "sugar beet" db >>= near [4.669, 1.334, 0.667]

        it "gives a product its part by price whatever share was left on it" $ do
            db <- opened (sharedAt [100, 0, 0]){blKey = By Price}
            amountsOf "sugar beet" db >>= near [5.737, 0.444, 0.489]

        it "records on each product the share applied" $ do
            db <- opened (sugarFactory (By Price))
            shares <- forM products $ \ref -> do
                act <- processOf ref db
                pure [dsPercent share | ex <- exchanges act, exchangeIsReference ex, Just share <- [exchangeDeclaredShare ex]]
            zipWith (map . withinTolerance 0.005) [86.01, 6.66, 7.33] shares `shouldBe` [[True], [True], [True]]

        it "keeps the whole process as written" $ do
            db <- opened (sugarFactory (By Price))
            (lineAmount "sugar beet" . blWhole =<< M.lookup factoryId (dbBlocks db)) `shouldBe` Just 6.67
            (blockProducts factoryId <$> M.lookup factoryId (dbBlocks db)) `shouldBe` Just products

        it "answers a consumer of a coproduct" $ do
            db <- opened (sugarFactory (By Price))
            consumer <- pidOf candy db
            supplier <- pidOf molasses db
            [(i, amount) | SparseTriple i j amount <- U.toList (dbTechnosphereTriples db), j == consumer] `shouldBe` [(supplier, 0.1)]

        it "adds up to the process written with one product" $ do
            let whole = blWhole (sugarFactory (By Price))
                sugarAlone = whole{activityLines = packExchanges [ex | ex <- exchanges whole, exchangeFlowId ex `notElem` map prProduct [molasses, driedPulp]]}
                others = M.delete (prActivity candy, prProduct candy) neighbours
            db <- opened (sugarFactory (By Price))
            alone <- built (kitchenOf (processesAlone (M.insert (factoryId, prProduct whiteSugar) sugarAlone others)))
            expected <- inventoryOf whiteSugar alone
            parts <- forM (zip products [1, 0.253, 0.373]) $ \(ref, amount) -> M.map (amount *) <$> inventoryOf ref db
            let total = M.unionsWith (+) parts
            sum expected `shouldSatisfy` (> 0.7)
            M.keys total `shouldBe` M.keys expected
            M.elems (M.intersectionWith (withinTolerance 1e-9) expected total) `shouldSatisfy` and

    describe "refused" $ do
        it "refuses a price that is missing, naming the product" $
            refusal (withProduct molasses withoutPrice (sugarFactory (By Price)))
                `shouldBe` Left "Sugar factory (FR) cannot be shared by price: molasses has no price"

        forM_ undivided $ \(why, block, expected) ->
            it ("says all at once " <> why) $ refusal block `shouldBe` Left ("Sugar factory (FR) cannot be shared by " <> expected)

        it "refuses a whole process beside a process of the same activity" $ do
            let pulpAlone = M.insert (factoryId, prProduct driedPulp) (blWhole (sugarFactory (By Price))) neighbours
            void (kitchenOf Written{wrProcesses = pulpAlone, wrBlocks = M.singleton factoryId (sugarFactory (By Price)), wrRecipes = noRecipes})
                `shouldBe` Left "Sugar factory (FR) is a whole process: dried pulp cannot have a process of its own beside it"

        it "names in one sentence every process standing beside a whole process" $ do
            let whole = blWhole (sugarFactory (By Price))
                twoAlone = M.union neighbours (M.fromList [((factoryId, prProduct product'), whole) | product' <- [molasses, driedPulp]])
            void (kitchenOf Written{wrProcesses = twoAlone, wrBlocks = M.singleton factoryId (sugarFactory (By Price)), wrRecipes = noRecipes})
                `shouldBe` Left "Sugar factory (FR) is a whole process: molasses and dried pulp cannot have a process of their own beside it"

        it "refuses a whole process of one product" $
            refusal (makingOnly [whiteSugar])
                `shouldBe` Left "Sugar factory (FR) is a whole process that makes white sugar alone: it takes two products or more to share one"

        it "refuses a whole process of no product" $
            refusal (makingOnly [])
                `shouldBe` Left "Sugar factory (FR) is a whole process that makes no product: it takes two products or more to share one"

    describe "rebuilt" $ do
        it "rebuilds a database that has none as before" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            again <- built (rebuildFromActivities defaultUnitConfig db (writtenOf db))
            sameProcesses db again

        it "rebuilds a database that has one as before" $ do
            db <- opened (sugarFactory (By Price))
            again <- built (kitchenOf (writtenOf db))
            sameProcesses db again

        it "keeps no whole process its writer did not hand over" $ do
            db <- opened (sugarFactory (By Price))
            again <- built (rebuildFromActivities defaultUnitConfig db (processesAlone M.empty))
            M.size (dbBlocks again) `shouldBe` 0

        it "keeps the whole process and its products when another process is written" $ do
            db <- opened (sugarFactory (By Price))
            let mill = ProcessRef (mkUUID 105) (mkUUID 209)
                flour = mkActivity "Mill" [reference (prProduct mill)]
                row = ResolvedInsert{riRow = ProcessRow mill flour, riNewTechFlows = [mkTechFlow (prProduct mill) "flour"], riNewWasteFlows = [], riNewBioFlows = []}
            after <- built (insertActivities defaultUnitConfig [row] db)
            expected <- built (kitchenOf (writtenOf db){wrProcesses = M.insert (prActivity mill, prProduct mill) flour neighbours})
            M.keys (dbBlocks after) `shouldBe` [factoryId]
            sameProcesses after expected

        it "comes back whole from its cache" $ do
            db <- opened (sugarFactory (By Price))
            back <- either (fail . show) pure (decode (encode db))
            M.keys (dbBlocks back) `shouldBe` [factoryId]
            sameProcesses db back
            encode back `shouldBe` encode db

    describe "deleted" $ do
        it "keeps the supplier of a process that consumes molasses when another process is deleted" $ do
            db <- opened (sugarFactory (By Price))
            farm <- pidOf beetFarm db
            after <- built (deleteActivities [farm] db)
            linksOf <$> processOf candy after `shouldReturn` [factoryId]

        it "takes the supplier off the whole process and its products when the beet is deleted" $ do
            db <- opened (sugarFactory (By Price))
            farm <- pidOf beetFarm db
            after <- built (deleteActivities [farm] db)
            whole <- wholeOf after
            boughtOf beetFarm whole `shouldBe` [(Nothing, "DE")]
            lineAmount "sugar beet" whole `shouldBe` Just 6.67
            linksOf whole `shouldSatisfy` ((== 2) . length)
            forM_ products $ \ref -> do
                piece <- processOf ref after
                boughtOf beetFarm piece `shouldBe` [(Nothing, "DE")]
            amountsOf "sugar beet" after >>= near [5.737, 0.444, 0.489]

        it "deletes the whole process with its three products" $ do
            let others = M.delete (prActivity candy, prProduct candy) neighbours
            before <- built (kitchenOf (processesAlone others))
            db <- built (kitchenOf Written{wrProcesses = others, wrBlocks = M.singleton factoryId (sugarFactory (By Price)), wrRecipes = noRecipes})
            pids <- forM products (`pidOf` db)
            after <- built (deleteActivities pids db)
            M.keys (dbBlocks after) `shouldBe` []
            sameProcesses after before

        it "leaves on a consumer the place its molasses came from when the whole process is deleted" $ do
            db <- opened (sugarFactory (By Price))
            pids <- forM products (`pidOf` db)
            after <- built (deleteActivities pids db)
            boughtOf molasses <$> processOf candy after `shouldReturn` [(Nothing, "FR")]

        it "refuses to delete some of its products" $ do
            db <- opened (sugarFactory (By Price))
            sugar <- pidOf whiteSugar db
            void (deleteActivities [sugar] db)
                `shouldBe` Left "Sugar factory makes white sugar, molasses and dried pulp: delete the three, or change its products."

        it "says how many products to delete" $ do
            db <- opened (sugarFactory (By Price))
            let making made = partOfWhole (dbTechFlows db) Written{wrProcesses = M.empty, wrBlocks = M.singleton factoryId made, wrRecipes = noRecipes} (S.singleton (factoryId, prProduct whiteSugar))
                five = foldr alsoMaking (sugarFactory (By Price)) [candy, beetFarm]
            making (makingOnly [whiteSugar, molasses]) `shouldBe` ["Sugar factory makes white sugar and molasses: delete both, or change its products."]
            making five `shouldBe` ["Sugar factory makes candy, sugar beet, white sugar, molasses and dried pulp: delete the 5, or change its products."]

    describe "corrected" $ do
        it "gives the database that writing it so from the start gives" $ do
            let otherFarm = ProcessRef (mkUUID 106) (prProduct beetFarm)
                suppliers = M.insert (prActivity otherFarm, prProduct otherFarm) (mkActivity "Other beet farm" [reference (prProduct otherFarm)]) (M.delete (prActivity candy, prProduct candy) neighbours)
                beetFrom farm' amount comment = AuthoredTechInput{atiProvider = processRefText farm', atiAmount = amount, atiUnit = Just "kg", atiComment = comment, atiSpread = Nothing}
                soldAt price made = made{apPrice = Just (AuthoredPrice price "EUR" Nothing)}
                factory molassesPrice lines' =
                    (writtenFactory (SharedByProperty Price (AtLeastTwo (soldAt 0.595 sugarMade) (soldAt molassesPrice molassesMade) [soldAt 0.136 pulpMade])))
                        { aaExchanges = map (`AuthoredLine` FromCall) lines'
                        }
            fields <- built (kitchenOf (processesAlone suppliers))
            emitted <- maybe (fail "no emission") pure (S.lookupMin (M.keysSet (dbBioFlows fields)))
            let carbonDioxide amount = AuthoredBio{abFlow = FlowById emitted, abDirection = Emission, abAmount = amount, abUnit = Nothing, abComment = Nothing, abSpread = Nothing}
                beet = SelectInput . processRefText
            before <- writtenIn fields (factory 0.182 [beetFrom beetFarm 6.67 Nothing, carbonDioxide 0.0679])
            after <-
                corrected
                    (UUID.toText (authoredActivityUUID "Sugar factory" "FR"))
                    [ SetAmount (beet beetFarm) 6.8 FromCall KeepSpread
                    , SetComment (beet beetFarm) (Just "page 9")
                    , SetSupplier (beet beetFarm) (processRefText otherFarm)
                    , RemoveExchange (SelectBiosphere emitted)
                    , AddExchange (carbonDioxide 0.07) FromCall
                    , SetProperty Price (authoredProductUUID "molasses" "kg") (Just (StatedAmount "EUR" 0.2))
                    ]
                    before
            writtenIn fields (factory 0.2 [beetFrom otherFarm 6.8 (Just "page 9"), carbonDioxide 0.07]) >>= sameProcesses after

        it "reaches the whole process with a text sent to one product" $ do
            db <- opened (sugarFactory (By Price))
            rated <- either (fail . T.unpack) pure (readEntry (EntryText QualityRatings "inventoryValues.precision" (Just "2.0")))
            let texts = [SetText (ActivityDescription ["From the 2024 campaign."]), SetText (ActivityStates rated)]
                stated act = (activityDescription act, activityQuality act)
            after <- corrected (processRefText molasses) texts db
            whole <- wholeOf after
            activityDescription whole `shouldBe` ["From the 2024 campaign."]
            activityQuality whole `shouldNotBe` noQualityRating
            forM_ products $ \ref -> stated <$> processOf ref after `shouldReturn` stated whole
            corrected (UUID.toText factoryId) texts db >>= sameProcesses after

        it "files a flow of the whole process once" $ do
            db <- opened (sugarFactory (By Price))
            (flow, water) <- maybe (fail "no emission") pure (M.lookupMin (dbBioFlows db))
            let filedId = mkUUID 209
                resource sub = water{bfCompartment = Just (Compartment NaturalResource sub)}
                unfiled = db{dbBioFlows = M.fromList [(flow, resource Nothing), (filedId, (resource (Just "in river")){bfId = filedId})]}
                -- The factory, and each of its three suppliers.
                filing = FlowsEdited [SubcompartmentLine (Refiling flow (NamedSubcompartment "in river") filedId 4)]
                biosphere act = [bioFlowId ex | ex@BiosphereExchange{} <- exchanges act]
            after <- built (applyOp (kitchenContext unfiled) filing)
            biosphere <$> wholeOf after `shouldReturn` [filedId]
            forM_ products $ \ref -> biosphere <$> processOf ref after `shouldReturn` [filedId]

    describe "given other products" $ do
        let byPrice = SharedByProperty Price (perKilogram <$> threeMade)
            byWetMass = SharedByProperty WetMass (perKilogram <$> threeMade)
            sugarAlone = OneProduct (perKilogram sugarMade)
            beetOf db names = forM names $ \name -> lineAmount "sugar beet" <$> processOf (madeHere name) db
            three = ["white sugar", "molasses", "dried pulp"]

        it "adds molasses to a process of one product, whose sugar keeps its identifier" $ do
            alone <- usingBeet sugarAlone
            beetOf alone ["white sugar"] >>= near [6.67]
            both <- givenProducts (SharedByProperty Price (perKilogram <$> AtLeastTwo sugarMade molassesMade [])) alone
            beetOf both ["white sugar", "molasses"] >>= near [6.191, 0.479]

        it "gives the database that writing the three products from the start gives" $ do
            after <- usingBeet sugarAlone >>= givenProducts byPrice
            usingBeet byPrice >>= sameProcesses after

        it "shares by mass what was shared by price, the prices kept" $ do
            byMass <- usingBeet byPrice >>= givenProducts (withoutPrices byWetMass)
            beetOf byMass three >>= near [4.102, 1.038, 1.530]
            again <- givenProducts (withoutPrices byPrice) byMass
            beetOf again three >>= near [5.737, 0.444, 0.489]

        it "forgets a typed share of 0 once shared by price" $ do
            after <- usingBeet (mapProducts perKilogram (byShares 100 0 0)) >>= givenProducts byPrice
            beetOf after three >>= near [5.737, 0.444, 0.489]
            [exchangeDeclaredShare ex | block <- M.elems (dbBlocks after), ex <- exchanges (blWhole block), exchangeIsProductOutput ex] `shouldBe` [Nothing, Nothing, Nothing]

        it "comes back to one product, which carries everything" $ do
            after <- usingBeet byPrice >>= givenProducts sugarAlone
            beetOf after ["white sugar"] >>= near [6.67]
            M.size (dbBlocks after) `shouldBe` 0
            [ref | ref <- keysOf after, prActivity ref == prActivity (madeHere "white sugar")] `shouldBe` [madeHere "white sugar"]
            usingBeet sugarAlone >>= sameProcesses after

        it "corrects the amount of a product others consume" $ do
            let more = SharedByProperty Price (perKilogram <$> AtLeastTwo sugarMade molassesMade{apAmount = 0.3} [pulpMade])
            after <- usingBeet byPrice >>= consumedByCandy >>= givenProducts more
            usingBeet more >>= consumedByCandy >>= sameProcesses after

        it "moves the score of what consumes molasses with the key, and leaves its lines alone" $ do
            before <- usingBeet byPrice >>= consumedByCandy
            byMass <- givenProducts (withoutPrices byWetMass) before
            commented <- corrected writtenKey [SetComment (SelectInput (processRefText beetFarm)) (Just "page 9")] before
            let candyRow db = encode . activityLines <$> processOf writtenCandy db
                emitted db = sum . M.elems <$> inventoryOf writtenCandy db
            candyRow before >>= shouldReturn (candyRow byMass)
            [first', shared, same] <- traverse emitted [before, byMass, commented]
            -- The molasses takes 1.038 of the 6.67 kg of beet by mass, 0.444 by price.
            shared `shouldSatisfy` withinTolerance 1e-2 (first' * 1.038 / 0.444)
            same `shouldBe` first'

        it "keeps everything the process says that is not a product" $ do
            entries <-
                either (fail . T.unpack) pure $
                    traverse
                        readEntry
                        [ EntryText QualityRatings "inventoryValues.precision" (Just "2.0")
                        , EntryText Documentation "Technology" (Just "Diffusion, then crystallisation.")
                        , EntryText Classification "ISIC" (Just "1072")
                        ]
            let
                -- No text sets the native type: only a file gives one.
                typed db = db{dbActivities = V.map (\act -> act{activityNativeType = Just (SimaProProcessType "Unit process")}) (dbActivities db)}
                notProducts act = encode act{activityLines = packExchanges (filter (not . exchangeIsProductOutput) (exchanges act))}
                saidBy db = map (notProducts . blWhole) (M.elems (dbBlocks db))
            alone <- typed <$> (usingBeet sugarAlone >>= corrected writtenKey (SetText (ActivityDescription ["From the 2024 campaign."]) : map (SetText . ActivityStates) entries))
            before <- processOf (madeHere "white sugar") alone
            (length (activityDocumentation before), M.toList (activityClassification before)) `shouldBe` (1, [("ISIC", "1072")])
            byPriced <- givenProducts byPrice alone
            saidBy byPriced `shouldBe` [notProducts before]
            byMass <- givenProducts (withoutPrices byWetMass) byPriced
            saidBy byMass `shouldBe` [notProducts before]

    describe "sending a waste to a treatment"
        $ forM_
            [ (many, made, written, around)
            | (many, made) <-
                [ ("one product", OneProduct (perKilogram sugarMade))
                , ("several products", SharedByProperty Price (perKilogram <$> threeMade))
                ]
            , (written, around) <- [("giving out minus the waste", givingOutItsWaste), ("taking the waste in", neighbours)]
            ]
        $ \(many, made, written, around) ->
            it ("counts as a burden what a treatment written as " <> written <> " emits, in a process of " <> many) $ do
                plant <- built (kitchenOf (processesAlone (M.delete (prActivity candy, prProduct candy) around)))
                db <- writtenIn plant (writtenFactory made){aaExchanges = [AuthoredLine AuthoredWasteOutput{awProvider = processRefText treatment, awAmount = 0.1, awUnit = Nothing, awComment = Nothing, awSpread = Nothing} FromCall]}
                emitted <- forM (productsOf made) $ \product' -> (apAmount product' *) . sum . M.elems <$> inventoryOf (madeHere (apName product')) db
                -- 0.1 m3, at 0.3 kg for each one treated.
                sum emitted `shouldSatisfy` withinTolerance 1e-9 0.03

    describe "written in a file and read again" $ do
        let priced = sugarFactory (By Price)
            sendingNoWaste = priced{blWhole = (blWhole priced){activityLines = packExchanges (filter (not . isWasteExchange) (exchanges (blWhole priced)))}}
            allKept format db = do
                again <- throughFile kitchenUnits format db
                forM_ ["white sugar", "molasses", "dried pulp", "candy"] $ \name -> do
                    both <- (,) <$> contentOf name again <*> contentOf name db
                    both `shouldSatisfy` uncurry sameContent

        -- The waste is apart: a format may write it as the treatment bought.
        forM_ databaseFormats $ \format ->
            it ("leaves each product its lines and its emissions, in " <> show format) $ do
                db <- built (kitchenOf Written{wrProcesses = M.delete (prActivity treatment, prProduct treatment) neighbours, wrBlocks = M.singleton factoryId sendingNoWaste, wrRecipes = noRecipes})
                allKept format db

        forM_ [EcoSpold2, OpenLcaPackage] $ \format ->
            it ("leaves each product its waste sent to a treatment, in " <> show format) $ do
                db <- built (kitchenOf Written{wrProcesses = givingOutItsWaste, wrBlocks = M.singleton factoryId priced, wrRecipes = noRecipes})
                allKept format db

        let suppliers = M.delete (prActivity candy, prProduct candy) neighbours
            noPlant = M.delete (prActivity treatment, prProduct treatment) suppliers
            -- These three write no process whose reference is an input.
            linkingTreatments = filter (`notElem` [EcoSpold2, EcoSpold1, BrightwayExcel]) databaseFormats
        forM_
            [ ("giving out minus the waste", processesAlone givingOutItsWaste, databaseFormats)
            , ("taking the waste in", processesAlone neighbours, linkingTreatments)
            , ("one product of two", Written{wrProcesses = noPlant, wrBlocks = M.singleton (prActivity treatment) sellingItsSweets, wrRecipes = noRecipes}, databaseFormats)
            ]
            $ \(written, around, formats) -> forM_ formats $ \format ->
                it ("leaves each product its part of the treatment of the waste, written as " <> written <> ", in " <> show format) $ do
                    db <- built (kitchenOf around{wrBlocks = M.insert factoryId priced (wrBlocks around)})
                    again <- throughFile kitchenUnits format db
                    forM_ ["white sugar", "molasses", "dried pulp"] $ \name -> do
                        both <- (,) <$> (coEmitted <$> contentOf name again) <*> (coEmitted <$> contentOf name db)
                        both `shouldSatisfy` uncurry (withinTolerance 1e-9)

    describe "read" $ do
        it "reads the whole process by its activity, with the amounts as written" $ do
            db <- opened (sugarFactory (By Price))
            whole <- readAs (UUID.toText factoryId) db
            pfaProcessId whole `shouldBe` UUID.toText factoryId
            [exchangeAmount (ewuExchange line) | line <- pfaExchanges whole, ewuFlowName line == "sugar beet"] `shouldBe` [6.67]
            [ewuTargetProcessId line | line <- pfaExchanges whole, ewuFlowName line == "sugar beet"] `shouldBe` [Just (processRefText beetFarm)]
            map prsProductName (pfaAllProducts whole) `shouldBe` ["white sugar", "molasses", "dried pulp"]
            map prsProcessId (pfaAllProducts whole) `shouldBe` map processRefText products
            near [86.01, 6.66, 7.33] (map (fmap hundredths . prsAllocationPercent) (pfaAllProducts whole))
            map prsAllocationBy (pfaAllProducts whole) `shouldBe` replicate 3 (Just Price)
            wholeNamedBy whole `shouldBe` Just (UUID.toText factoryId, By Price)

        it "lists its products in the order written" $ do
            db <- opened (reordered [molasses, whiteSugar, driedPulp] (sugarFactory (By Price)))
            forM_ [UUID.toText factoryId, processRefText driedPulp] $ \processId ->
                map prsProductName . pfaAllProducts <$> readAs processId db `shouldReturn` ["molasses", "white sugar", "dried pulp"]

        it "says of a product which whole process it comes from" $ do
            db <- opened (sharedAt [70, 20, 10]){blKey = By Price}
            sugar <- readAs (processRefText whiteSugar) db
            near [5.737] [Just (exchangeAmount (ewuExchange line)) | line <- pfaExchanges sugar, ewuFlowName line == "sugar beet"]
            wholeNamedBy sugar `shouldBe` Just (UUID.toText factoryId, By Price)

        it "says when the shares were typed" $ do
            db <- opened (sharedAt [70, 20, 10])
            whole <- readAs (UUID.toText factoryId) db
            wholeNamedBy whole `shouldBe` Just (UUID.toText factoryId, ByShares)
            map (\made -> (prsAllocationPercent made, prsAllocationBy made)) (pfaAllProducts whole) `shouldBe` [(Just 70, Nothing), (Just 20, Nothing), (Just 10, Nothing)]

        it "says nothing of the kind of a process read from a file" $ do
            db <- opened (sugarFactory (By Price))
            candied <- readAs (processRefText candy) db
            wholeNamedBy candied `shouldBe` Nothing
            sample <- loadSampleDatabase "SAMPLE.min3"
            forM_ (V.toList (dbProcessIdTable sample)) $ \key ->
                wholeNamedBy <$> readAs (processRefText (uncurry ProcessRef key)) sample `shouldReturn` Nothing

        it "gives its lines the selectors that reach them" $ do
            db <- opened (sugarFactory (By Price))
            whole <- wholeOf db
            lines' <- pfaExchanges <$> readAs (UUID.toText factoryId) db
            [ewuFlowName line | line <- lines', isNothing (ewuSelector line)] `shouldBe` ["white sugar", "molasses", "dried pulp"]
            let reached selector = eaMatched <$> applyExchangeEdits AuthorContext{acDb = db, acDeps = [], acUnitConfig = defaultUnitConfig} [RemoveExchange selector] whole
            [either (Left . map T.unpack) (Right . reached) (toSelector selector) | Just selector <- map ewuSelector lines'] `shouldBe` replicate 4 (Right (Right [1]))

        it "refuses the whole process a score" $ do
            db <- opened (sugarFactory (By Price))
            let made name ref = name <> " (" <> processRefText ref <> ")"
            ambiguity (resolveScorable db (UUID.toText factoryId))
                `shouldBe` Just ("Sugar factory makes 3 products, and each has its own score: " <> T.intercalate ", " (zipWith made ["white sugar", "molasses", "dried pulp"] products) <> ".")

        it "refuses a substitution by the whole process of a dependency in the same words" $ do
            db <- opened (sugarFactory (By Price))
            solver <- mkSolverFromDb db "kitchen"
            candied <- pidOf candy db
            let swap = Substitution{subFrom = processRefText molasses, subTo = "factories::" <> UUID.toText factoryId, subScope = OneEdge (processRefText candy)}
                lookup' = mkDepLookupFromMap (M.singleton "factories" (db, solver))
            solved <- computeScalingVectorWithSubstitutionsCrossDB defaultUnitConfig lookup' db "kitchen" solver candied [swap]
            ambiguity solved `shouldSatisfy` isJust
            ambiguity solved `shouldBe` ambiguity (resolveScorable db (UUID.toText factoryId))

        it "names the supplier another database gives a line, as one product does" $ do
            farms <- built (kitchenOf (processesAlone (M.singleton farm (mkActivity "Beet farm" [(reference (prProduct beetFarm)){techLocation = "DE"}]){activityLocation = "DE"})))
            alone <- built (kitchenOf Written{wrProcesses = M.delete farm neighbours, wrBlocks = M.singleton factoryId (sugarFactory (By Price)), wrRecipes = noRecipes})
            let links = cdlLinks (findAllCrossDBLinks (suppliedBy farms) (toSimpleDatabase alone))
                linked = alone{dbCrossDBLinks = links, dbDependsOn = ["farms"]}
                supplier processId = do
                    lines' <- pfaExchanges <$> readAs processId linked
                    pure [(ewuTargetActivityName line, ewuTargetLocation line, ewuTargetProcessId line) | line <- lines', ewuFlowName line == "sugar beet"]
            ofSugar <- supplier (processRefText whiteSugar)
            ofSugar `shouldBe` [(Just "sugar beet", Just "DE", Just ("farms::" <> processRefText beetFarm))]
            supplier (UUID.toText factoryId) `shouldReturn` ofSugar

        it "keeps the refusal of an activity read from a file as several rows" $ do
            let rows = M.fromList [((factoryId, prProduct ref), mkActivity "Sugar factory" [reference (prProduct ref)]) | ref <- products]
            db <- built (kitchenOf (processesAlone rows))
            ambiguity (resolveScorable db (UUID.toText factoryId))
                `shouldBe` Just (UUID.toText factoryId <> " names an activity written as 3 processes, one per product it makes. Name one of them as activityUUID_productUUID.")
            ambiguity (getActivityInfo db (UUID.toText factoryId)) `shouldBe` ambiguity (resolveScorable db (UUID.toText factoryId))

        it "says in a search which process treats a waste" $ do
            db <- opened (sugarFactory (By Price))
            answer <- searchActivities shippedGeographies db everyProcess >>= either (fail . show) pure
            found <- either fail pure (parseEither parseJSON answer)
            [(prsProcessId row, prsTreatsWaste row) | row <- srResults found, prsProcessId row `elem` map processRefText [treatment, beetFarm, molasses]]
                `shouldMatchList` [(processRefText treatment, Just True), (processRefText beetFarm, Just False), (processRefText molasses, Just False)]
            -- A short answer says it of a treatment alone.
            brief <- either fail pure (parseEither (withObject "answer" (.: "results")) (briefProcesses "results" answer))
            [(M.lookup "processId" row, said) | row <- brief :: [M.Map Text Value], Just said <- [M.lookup "treatsWaste" row]] `shouldBe` [(Just (String (processRefText treatment)), Bool True)]

        it "says it of a treatment written as giving out minus the waste it takes" $ do
            db <- built (kitchenOf Written{wrProcesses = givingOutItsWaste, wrBlocks = M.empty, wrRecipes = noRecipes})
            answer <- searchActivities shippedGeographies db everyProcess >>= either (fail . show) pure
            found <- either fail pure (parseEither parseJSON answer)
            [prsProcessId row | row <- srResults found, prsTreatsWaste row == Just True] `shouldBe` [processRefText treatment]

-- | The processes around the factory, the treatment written as giving out minus the waste it takes.
givingOutItsWaste :: M.Map (UUID, UUID) Activity
givingOutItsWaste = M.adjust (\act -> act{activityLines = packExchanges (map givenOut (exchanges act))}) (prActivity treatment, prProduct treatment) neighbours
  where
    givenOut :: Exchange -> Exchange
    givenOut ex = if exchangeIsReference ex then ex{techRole = ReferenceProduct, techAmount = -1} else ex

-- | The treatment as a whole process of two products: it sells the treatment of the waste, and candy, half its emissions each.
sellingItsSweets :: Block
sellingItsSweets = Block{blWhole = mkActivity "Wastewater plant" (half treatment ReferenceProduct : half candy Coproduct : filter (not . exchangeIsReference) (foldMap exchanges plant)), blKey = ByShares}
  where
    plant :: Maybe Activity
    plant = M.lookup (prActivity treatment, prProduct treatment) neighbours

    half :: ProcessRef -> TechRole -> Exchange
    half ref role = (techInput (prProduct ref) 1){techRole = role, techUnitId = unitOf ref, techShare = Just (ShareDeclared (DeclaredShare 50 Nothing Nothing))}

    unitOf :: ProcessRef -> UUID
    unitOf ref = if ref == treatment then cubicMetre else kgUnit

-- | A line of a process: what it brings or takes, and how much of it.
data Line = Line
    { liName :: Text
    , liSupplier :: Maybe Text
    -- ^ A format may name an input by the process it comes from.
    , liUnit :: Text
    , liAmount :: Double
    }
    deriving (Show)

-- | What a file says of the process of a product.
data Content = Content
    { coMade :: Double
    , coLines :: [Line]
    , coEmitted :: Double
    -- ^ By one unit of the product, its suppliers included.
    }
    deriving (Show)

contentOf :: Text -> Database -> IO Content
contentOf name db = case [(pid, act) | (pid, act) <- zip [0 ..] (V.toList (dbActivities db)), any makes (exchanges act)] of
    [(pid, act)] -> do
        emission <- computeInventoryMatrix db pid >>= either (fail . T.unpack) (pure . sum)
        pure
            Content
                { coMade = sum [exchangeAmount ex | ex <- exchanges act, exchangeIsReference ex]
                , coLines = sortOn (\line -> (liUnit line, liAmount line)) [Line (nameOf ex) (supplierOf ex) (unitOf ex) (exchangeAmount ex) | ex <- exchanges act, not (exchangeIsReference ex)]
                , coEmitted = emission
                }
    found -> fail (show (length found) <> " processes make " <> T.unpack name)
  where
    makes :: Exchange -> Bool
    makes ex = exchangeIsReference ex && maybe False (T.isPrefixOf name . T.toLower . tfName) (M.lookup (exchangeFlowId ex) (dbTechFlows db))

    nameOf :: Exchange -> Text
    nameOf = maybe "no name" (T.toLower . flowKindName) . lookupExchangeFlow db

    supplierOf :: Exchange -> Maybe Text
    supplierOf ex = do
        activity <- exchangeActivityLinkId ex
        T.toLower . activityName <$> (getActivity db =<< findProcessId db activity (exchangeFlowId ex))

    unitOf :: Exchange -> Text
    unitOf ex = maybe "no unit" unitName (M.lookup (exchangeUnitId ex) (dbUnits db))

-- | Whether the content read back is the one written. A name may have gained the place, or the process making it.
sameContent :: Content -> Content -> Bool
sameContent readBack written =
    length (coLines readBack) == length (coLines written)
        && and (zipWith sameLine (coLines readBack) (coLines written))
        && and (zipWith (withinTolerance 1e-9) (amounts readBack) (amounts written))
  where
    sameLine :: Line -> Line -> Bool
    sameLine back line = liUnit back == liUnit line && any (`T.isPrefixOf` liName back) (liName line : maybeToList (liSupplier line))

    amounts :: Content -> [Double]
    amounts content = coMade content : coEmitted content : map liAmount (coLines content)

-- | The context a write or an edit of this database is judged in.
kitchenContext :: Database -> AuthorContext
kitchenContext db = AuthorContext{acDb = db, acDeps = [], acUnitConfig = defaultUnitConfig}

writtenIn :: Database -> AuthoredActivity -> IO Database
writtenIn db activity = do
    (inserts, _) <- either (fail . show) pure (validateAuthored (kitchenContext db) [activity])
    built (insertActivities defaultUnitConfig inserts db)

-- | The database once these edits of one process, each reaching one line, are replayed from its journal.
corrected :: Text -> [ExchangeEdit] -> Database -> IO Database
corrected target edits db = built (applyOp (kitchenContext db) (Edited target [EditLine one 1 PriorUnknown | one <- edits]))

-- | The factory an author states, using the beet of the farm, in a database of its suppliers alone.
usingBeet :: AuthoredProducts -> IO Database
usingBeet made = do
    fields <- built (kitchenOf (processesAlone (M.delete (prActivity candy, prProduct candy) neighbours)))
    writtenIn fields (writtenFactory made){aaExchanges = [inputOf (processRefText beetFarm) 6.67]}

-- | The database with a candy an author states, made of the molasses of that factory.
consumedByCandy :: Database -> IO Database
consumedByCandy db =
    writtenIn db (writtenFactory (oneProduct "candy" 1 "kg")){aaName = "Candy", aaExchanges = [inputOf (processRefText (madeHere "molasses")) 0.1]}

writtenCandy :: ProcessRef
writtenCandy = ProcessRef (authoredActivityUUID "Candy" "FR") (authoredProductUUID "candy" "kg")

inputOf :: Text -> Double -> AuthoredLine
inputOf provider amount = AuthoredLine AuthoredTechInput{atiProvider = provider, atiAmount = amount, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing} FromCall

-- | The database once the line giving the factory these products is replayed from its journal.
givenProducts :: AuthoredProducts -> Database -> IO Database
givenProducts made db = either (fail . show) (built . applyOp (kitchenContext db)) (productsSetAs (kitchenContext db) writtenKey made)

keysOf :: Database -> [ProcessRef]
keysOf = map (uncurry ProcessRef) . V.toList . dbProcessIdTable

-- | What the engine answers of the process this identifier names.
readAs :: Text -> Database -> IO ActivityForAPI
readAs processId db = either (fail . show) (either fail (pure . piActivity) . parseEither parseJSON) (getActivityInfo db processId)

-- | The key of the beet farm among the processes of a database.
farm :: (UUID, UUID)
farm = (prActivity beetFarm, prProduct beetFarm)

-- | What a refusal says of an identifier that names several processes.
ambiguity :: Either ServiceError a -> Maybe Text
ambiguity = \case
    Left (AmbiguousActivity told) -> Just told
    _ -> Nothing

wholeNamedBy :: ActivityForAPI -> Maybe (Text, BlockKey)
wholeNamedBy read' = (\whole -> (wpaProcessId whole, wpaSharedBy whole)) <$> pfaWholeProcess read'

-- | A percentage as a table shows it.
hundredths :: Double -> Double
hundredths percent = fromIntegral (round (percent * 100) :: Int) / 100

everyProcess :: SearchFilter
everyProcess =
    SearchFilter
        { sfCore = ActivityFilterCore{afcName = Nothing, afcLocation = Nothing, afcProduct = Nothing, afcClassifications = [], afcExcluded = noExclusions, afcLimit = Nothing, afcOffset = Nothing, afcSort = Nothing, afcOrder = Forward}
        , sfExactMatch = False
        }

-- | The whole process with its products written in this order.
reordered :: [ProcessRef] -> Block -> Block
reordered order block = block{blWhole = whole{activityLines = packExchanges ([ex | ref <- order, ex <- exchanges whole, exchangeFlowId ex == prProduct ref] <> filter (not . exchangeIsProductOutput) (exchanges whole))}}
  where
    whole :: Activity
    whole = blWhole block

products :: [ProcessRef]
products = [whiteSugar, molasses, driedPulp]

-- | What keeps the factory from being divided, and how it is said.
undivided :: [(String, Block, Text)]
undivided =
    [ ("every price that is missing", withProduct driedPulp withoutPrice (withProduct molasses withoutPrice (sugarFactory (By Price))), "price: molasses has no price; dried pulp has no price")
    , ("every dry mass that is missing", sugarFactory (By DryMass), "dry mass: white sugar has no dry mass; molasses has no dry mass; dried pulp has no dry mass")
    , ("a product that is not in a mass", withProduct molasses inLitres (sugarFactory (By WetMass)), "wet mass: molasses is in L, which is not a mass, and has no wet mass")
    , ("a product that weighs nothing", withProduct molasses (weighing (StatedAmount "kg" 0)) (sugarFactory (By WetMass)), "wet mass: molasses weighs 0 kg")
    , ("prices in two currencies", withProduct molasses (priced (StatedAmount "USD" 0.2)) (sugarFactory (By Price)), "price: the prices are in EUR and USD")
    , ("prices that are all nothing", foldr (`withProduct` priced (StatedAmount "EUR" 0)) (sugarFactory (By Price)) products, "price: every price is 0")
    , ("every share that is missing", sugarFactory ByShares, "shares: white sugar has no share; molasses has no share; dried pulp has no share")
    , ("an amount of nothing", withProduct molasses (\ex -> ex{techAmount = 0}) (sugarFactory (By Price)), "price: molasses has an amount of 0")
    , ("a wet mass that is not one", withProduct molasses (weighing (StatedAmount "MJ" 1)) (sugarFactory (By WetMass)), "wet mass: the wet mass of molasses is in MJ, which is not a mass")
    , ("a dry mass that is not one", withProduct molasses (dried (StatedAmount "MJ" 1)) (foldr (`withProduct` dried (StatedAmount "kg" 1)) (sugarFactory (By DryMass)) products), "dry mass: the dry mass of molasses is in MJ, which is not a mass")
    , ("a price below nothing", withProduct molasses (priced (StatedAmount "EUR" (-0.2))) (sugarFactory (By Price)), "price: the price of molasses is below 0")
    , ("a mass below nothing", withProduct molasses (weighing (StatedAmount "kg" (-1))) (sugarFactory (By WetMass)), "wet mass: molasses weighs less than 0 kg")
    , ("what the division alone finds", withProduct molasses (\ex -> (priced (StatedAmount "EUR" 0.5) ex){techAmount = -1}) (sugarFactory (By Price)), "price: price: a product brings in -0.5")
    ]
  where
    inLitres, withNoProperty :: Exchange -> Exchange
    inLitres ex = (withNoProperty ex){techUnitId = litre}
    withNoProperty ex = ex{techProperties = noProperties}

    priced, weighing, dried :: StatedAmount -> Exchange -> Exchange
    priced amount ex = ex{techProperties = noProperties{epPrice = Just (StatedPrice amount)}}
    weighing amount ex = ex{techProperties = noProperties{epWetMass = Just amount}}
    dried amount ex = ex{techProperties = noProperties{epDryMass = Just amount}}

withoutPrice :: Exchange -> Exchange
withoutPrice ex = ex{techProperties = noProperties}

makingOnly :: [ProcessRef] -> Block
makingOnly kept = block{blWhole = whole{activityLines = packExchanges [ex | ex <- exchanges whole, not (exchangeIsProductOutput ex) || exchangeFlowId ex `elem` map prProduct kept]}}
  where
    block :: Block
    block = sugarFactory (By Price)

    whole :: Activity
    whole = blWhole block

-- | The whole process with one more product, first in its lines.
alsoMaking :: ProcessRef -> Block -> Block
alsoMaking ref block = block{blWhole = whole{activityLines = packExchanges ((reference (prProduct ref)){techRole = Coproduct} : filter ((/= prProduct ref) . exchangeFlowId) (exchanges whole))}}
  where
    whole :: Activity
    whole = blWhole block

refusal :: Block -> Either Text ()
refusal = void . kitchen

built :: Either Text Database -> IO Database
built = either (fail . T.unpack) pure

opened :: Block -> IO Database
opened = built . kitchen

pidOf :: ProcessRef -> Database -> IO ProcessId
pidOf ref db = maybe (fail ("no process " <> show ref)) pure (findProcessId db (prActivity ref) (prProduct ref))

processOf :: ProcessRef -> Database -> IO Activity
processOf ref db = pidOf ref db >>= maybe (fail ("no row for " <> show ref)) pure . getActivity db

wholeOf :: Database -> IO Activity
wholeOf db = maybe (fail "no whole process") (pure . blWhole) (M.lookup factoryId (dbBlocks db))

linksOf :: Activity -> [UUID]
linksOf = mapMaybe exchangeActivityLinkId . exchanges

-- | The link and the place of each line that consumes this product.
boughtOf :: ProcessRef -> Activity -> [(Maybe UUID, ExchangeLocation)]
boughtOf supplier act = [(link, place) | TechnosphereExchange{techFlowId = flow, techActivityLinkId = link, techLocation = place} <- exchanges act, flow == prProduct supplier]

-- | The amount of one line in the process of each product, for the amount that product makes.
amountsOf :: Text -> Database -> IO [Maybe Double]
amountsOf name db = forM products $ \ref -> lineAmount name <$> processOf ref db

near :: [Double] -> [Maybe Double] -> Expectation
near expected actual
    | length expected == length actual, and (zipWith (maybe False . withinTolerance 1e-3) expected actual) = pure ()
    | otherwise = actual `shouldBe` map Just expected

inventoryOf :: ProcessRef -> Database -> IO Inventory
inventoryOf ref db = pidOf ref db >>= computeInventoryMatrix db >>= either (fail . T.unpack) pure
