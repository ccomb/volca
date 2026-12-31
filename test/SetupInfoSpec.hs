{-# LANGUAGE OverloadedStrings #-}

module SetupInfoSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Monad (forM_)
import Data.Bifunctor (first)
import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..))
import Test.Hspec

import Config (DatabaseConfig (..), Dependencies (..), defaultConfig)
import Database (buildDatabaseWithMatrices)
import Database.Loader (GapEntry (..), GapReport (..))
import Database.Manager (
    CachePolicy (..),
    DatabaseManager (..),
    DatabaseSetupInfo (..),
    DependencyEdit (..),
    LoadedDatabase (..),
    MissingSupplier (..),
    RelinkResult (..),
    SetupError (..),
    buildLoadedSetupInfo,
    databaseGapReport,
    finalizeDatabase,
    getDatabaseSetupInfo,
    initDatabaseManager,
    relinkDatabase,
    removeDependencyFromStaged,
 )
import SharedSolver (createSharedSolver)
import System.IO.Temp (withSystemTempDirectory)
import TestHelpers (withDataDirAt)
import Types
import UnitConversion (defaultUnitConfig)
import WholeProcessFixture (boiler, kitchenLacking, sugarFactory, withProduct)

-- ---------------------------------------------------------------------------
-- Minimal fixtures
-- ---------------------------------------------------------------------------

consumerAct, consumerProd, supplierAct, supplierProd, missingAct, gapProdA, gapProdB :: UUID.UUID
consumerAct = read "cccccccc-0000-0000-0000-000000000001"
consumerProd = read "aaaaaaaa-0000-0000-0000-000000000001"
supplierAct = read "cccccccc-0000-0000-0000-000000000002"
supplierProd = read "bbbbbbbb-0000-0000-0000-000000000002"
missingAct = read "dddddddd-0000-0000-0000-000000000099"
gapProdA = read "bbbbbbbb-0000-0000-0000-000000000003"
gapProdB = read "bbbbbbbb-0000-0000-0000-000000000004"

minimalFlow :: UUID.UUID -> Text -> TechnosphereFlow
minimalFlow fid name =
    TechnosphereFlow
        { tfId = fid
        , tfName = name
        , tfUnitId = UUID.nil
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

minimalActivity :: Text -> [Exchange] -> Activity
minimalActivity name exs =
    Activity
        { activityName = name
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "GLO"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines = packExchanges exs
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

refExchange :: UUID.UUID -> Exchange
refExchange fid =
    TechnosphereExchange
        { techFlowId = fid
        , techAmount = 1.0
        , techUnitId = UUID.nil
        , techRole = ReferenceProduct
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = "GLO"
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

-- | A technosphere input for @prodId@ linked to producer activity @actId@.
linkedInput :: UUID.UUID -> UUID.UUID -> Exchange
linkedInput actId prodId =
    TechnosphereExchange
        { techFlowId = prodId
        , techAmount = 0.5
        , techUnitId = UUID.nil
        , techRole = Input
        , techActivityLinkId = Just actId
        , -- An EcoSpold 2 row: the identifier is both what the source said and
          -- what the load resolved it to.
          techSupplierClaim = ClaimById actId
        , techLocation = "GLO"
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

{- | A loaded database has no UI picker; only its name/path matter to the setup
info, so a permissive stub config suffices.
-}
stubConfig :: DatabaseConfig
stubConfig =
    DatabaseConfig
        { dcName = "test"
        , dcDisplayName = "Test DB"
        , dcPath = ""
        , dcDescription = Nothing
        , dcLoad = True
        , dcDefault = False
        , dcDepends = Unsettled
        , dcLocationAliases = M.empty
        , dcFormat = Nothing
        , dcIsUploaded = False
        , dcDeletable = False
        , dcGeographyPolicy = GeoGlobal
        , dcReading = FromFiles ReadDeclared
        , dcPatches = []
        , dcSource = Nothing
        , dcLicence = LicenceUnstated
        , dcRelease = Nothing
        , dcRequires = []
        , dcAdded = Nothing
        }

buildDb :: [((UUID.UUID, UUID.UUID), Activity)] -> [(UUID.UUID, Text)] -> IO Database
buildDb acts flows = do
    res <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = M.fromList acts
                , sdbTechFlows = M.fromList [(fid, minimalFlow fid name) | (fid, name) <- flows]
                , sdbBioFlows = M.empty
                , sdbWasteFlows = M.empty
                , sdbUnits = M.empty
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    case res of
        Left err -> error ("buildDatabaseWithMatrices failed: " <> show err)
        Right db -> pure db

-- | Setup info for a self-contained loaded database (no deps, no other DBs).
setupInfoFor :: Database -> DatabaseSetupInfo
setupInfoFor db = buildLoadedSetupInfo stubConfig db M.empty M.empty

{- | Setup info for a database whose linker refused one product the given ways.
Written onto the stats rather than provoked through a fixture: the reasons are
what is under test, and a fixture producing a chosen pair of them would be
three databases of scaffolding.
-}
refusedAs :: M.Map LinkBlocker Int -> IO DatabaseSetupInfo
refusedAs blockers = requestsRefused [(SupplierRequest "wheat" Nothing LocationNone Nothing, blockers)]

-- | Setup info for a database whose linker refused each request the given ways.
requestsRefused :: [(SupplierRequest, M.Map LinkBlocker Int)] -> IO DatabaseSetupInfo
requestsRefused refused = do
    db <- readyDb
    let stats = (dbLinkingStats db){cdlUnresolvedRequests = M.fromList [(r, UnresolvedProduct b) | (r, b) <- refused]}
    return (setupInfoFor db{dbLinkingStats = stats})

-- | The missing-supplier rows that matter here: reason, count, detail.
missingRows :: DatabaseSetupInfo -> [(Text, Int, Maybe Text)]
missingRows info = [(msReason s, msCount s, msDetail s) | s <- dsiMissingSuppliers info]

{- | Install a built database as a LoadedDatabase under @name@: solver, config,
loaded map, and available map. Mirrors what the load path does, without disk
I/O.
-}
installLoaded :: DatabaseManager -> Text -> Database -> IO ()
installLoaded manager name db = do
    let triples = dbTechnosphereTriples db
        config = stubConfig{dcName = name, dcDisplayName = name}
    solver <- createSharedSolver name triples (fromIntegral (dbActivityCount db))
    let loaded = LoadedDatabase{ldDatabase = db, ldSharedSolver = solver, ldConfig = config, ldSupplierMapping = Nothing}
    atomically $ do
        modifyTVar' (dmLoadedDbs manager) (M.insert name loaded)
        modifyTVar' (dmAvailableDbs manager) (M.insert name config)

-- | A fresh manager with @db@ installed as a loaded database named "test".
managerWithLoaded :: Database -> IO DatabaseManager
managerWithLoaded db = do
    manager <- initDatabaseManager defaultConfig NoCache
    installLoaded manager "test" db
    pure manager

-- | The partial-import shape: a dangling background link no dependency ships.
partialDb :: IO Database
partialDb =
    buildDb
        [
            ( (consumerAct, consumerProd)
            , minimalActivity
                "lyocell fibre"
                [refExchange consumerProd, linkedInput missingAct supplierProd]
            )
        ]
        [(consumerProd, "lyocell fibre"), (supplierProd, "chemical, inorganic")]

-- | The self-contained shape: every input resolves internally.
readyDb :: IO Database
readyDb =
    buildDb
        [
            ( (consumerAct, consumerProd)
            , minimalActivity
                "lyocell fibre"
                [refExchange consumerProd, linkedInput supplierAct supplierProd]
            )
        , ((supplierAct, supplierProd), minimalActivity "chemical, inorganic" [refExchange supplierProd])
        ]
        [(consumerProd, "lyocell fibre"), (supplierProd, "chemical, inorganic")]

-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
    -- A single-.spold import: the foreground consumer carries a non-nil
    -- activityLinkId to a background activity it doesn't ship. The matrix
    -- builder drops that input, so a loaded database (which bypasses the
    -- finalize gate) must report as not-ready with 0% completeness and name the
    -- missing background product, never a green "ready" badge over a silently
    -- zero score.
    describe "buildLoadedSetupInfo (partial EcoSpold2 import)" $ do
        it "reports a dangling background link as not ready / 0% / named" $ do
            info <- setupInfoFor <$> partialDb
            dsiIsReady info `shouldBe` False
            dsiCompleteness info `shouldBe` 0.0
            map msProductName (dsiMissingSuppliers info) `shouldBe` ["chemical, inorganic"]

    -- The same shape, but the background activity is present: every input
    -- resolves internally, so the database stays ready at 100% with no gaps.
    describe "buildLoadedSetupInfo (well-formed self-contained database)" $ do
        it "reports a fully resolved database as ready / 100% / no gaps" $ do
            info <- setupInfoFor <$> readyDb
            dsiIsReady info `shouldBe` True
            dsiCompleteness info `shouldBe` 100.0
            dsiMissingSuppliers info `shouldBe` []

    -- Two gaps with different demand counts, alphabetically ordered against
    -- the count order: the list must rank by demand, not map order.
    describe "buildLoadedSetupInfo (missing-supplier ranking)" $ do
        it "ranks missing suppliers by demanding-input count, descending" $ do
            let consumer =
                    minimalActivity
                        "lyocell fibre"
                        [ refExchange consumerProd
                        , linkedInput missingAct gapProdA
                        , linkedInput missingAct gapProdB
                        , linkedInput missingAct gapProdB
                        ]
            db <-
                buildDb
                    [((consumerAct, consumerProd), consumer)]
                    [(consumerProd, "lyocell fibre"), (gapProdA, "aaa gap"), (gapProdB, "zzz gap")]
            let info = setupInfoFor db
            [(msProductName s, msCount s) | s <- dsiMissingSuppliers info]
                `shouldBe` [("zzz gap", 2), ("aaa gap", 1)]

    -- A product is routinely refused several ways: two demands in a unit the
    -- dependency does not ship it in, three more at a location the geography
    -- policy rejects. One row carrying five would name a cause that raised
    -- two of them and hide the one that raised three.
    describe "buildLoadedSetupInfo (a product refused two ways)" $ do
        it "lists the product once per reason, biggest first" $ do
            info <- refusedAs (M.fromList [(UnitIncompatible "m3" "kg", 2), (LocationUnavailable "FR", 3)])
            missingRows info
                `shouldBe` [ ("location_unavailable", 3, Just "FR")
                           , ("unit_incompatible", 2, Just "m3 vs kg")
                           ]

        -- A product demanded at forty locations no dependency serves would be
        -- forty rows on a page that shows ten products. One reason refused all
        -- of them, and the row lists where.
        it "counts one reason once, whatever locations it was refused at" $ do
            info <-
                requestsRefused
                    [ (SupplierRequest "wheat" Nothing (fromString loc) Nothing, M.singleton (LocationUnavailable (T.pack loc)) 1)
                    | loc <- ["FR", "DE", "IT"]
                    ]
            missingRows info `shouldBe` [("location_unavailable", 3, Nothing)]
            map msLocations (dsiMissingSuppliers info) `shouldBe` [["DE", "FR", "IT"]]

    -- The dangling-import shape, but its matching background is loaded as a
    -- dependency: the input resolves cross-DB by activityLinkId, recorded in
    -- 'dbCrossDBLinks'. Readiness must follow the matrix (ready at 100% with no
    -- gaps) not keep reporting the now-supplied product as missing.
    -- A workbook row names the activity it buys from and the location it buys
    -- at. A row naming only the product leaves the user guessing which
    -- dataset of the dependency is missing.
    describe "buildLoadedSetupInfo (requests naming an activity)" $ do
        it "names the activity, and the locations each reason refused it at" $ do
            let lime place = SupplierRequest "lime" (Just "market for lime") place Nothing
            info <-
                requestsRefused
                    [ (lime "RoW", M.singleton NoNameMatch 2)
                    , (lime "Europe without Switzerland", M.singleton NoNameMatch 4)
                    , (lime "CH", M.singleton (UnitIncompatible "m3" "kg") 1)
                    ]
            [(msProductName s, msSupplierActivity s, msReason s, msLocations s, msCount s) | s <- dsiMissingSuppliers info]
                `shouldBe` [ ("lime", Just "market for lime", "no_name_match", ["Europe without Switzerland", "RoW"], 6)
                           , ("lime", Just "market for lime", "unit_incompatible", ["CH"], 1)
                           ]

        it "lists each activity a product was asked from apart" $ do
            info <-
                requestsRefused
                    [ (SupplierRequest "lime" (Just "market for lime") "RoW" Nothing, M.singleton NoNameMatch 2)
                    , (SupplierRequest "lime" (Just "lime production") "RoW" Nothing, M.singleton NoNameMatch 1)
                    ]
            map msSupplierActivity (dsiMissingSuppliers info) `shouldBe` [Just "market for lime", Just "lime production"]

        -- The page shows ten products, however many activities or locations
        -- each was asked at.
        it "keeps ten products however many requests one of them makes" $ do
            let electricity = [(SupplierRequest "electricity" Nothing (fromString ('L' : show i)) Nothing, M.singleton NoNameMatch 5) | i <- [1 .. 12 :: Int]]
                others = [(SupplierRequest ("product " <> T.pack (show i)) Nothing LocationNone Nothing, M.singleton NoNameMatch 1) | i <- [1 .. 10 :: Int]]
            info <- requestsRefused (electricity <> others)
            let products = map msProductName (dsiMissingSuppliers info)
            length products `shouldBe` 10
            length (nub products) `shouldBe` 10
            map (length . msLocations) (take 1 (dsiMissingSuppliers info)) `shouldBe` [12]

    describe "buildLoadedSetupInfo (partial import + loaded background)" $ do
        it "reports a cross-DB-supplied background link as ready / 100% / no gaps" $ do
            let consumer =
                    minimalActivity
                        "lyocell fibre"
                        [refExchange consumerProd, linkedInput missingAct supplierProd]
                link =
                    CrossDBLink
                        { cdlConsumerActUUID = consumerAct
                        , cdlConsumerProdUUID = consumerProd
                        , cdlConsumerFlowId = supplierProd
                        , cdlSupplierActUUID = supplierAct
                        , cdlSupplierProdUUID = supplierProd
                        , cdlCoefficient = 0.5
                        , cdlExchangeUnit = "kg"
                        , cdlFlowName = "chemical, inorganic"
                        , cdlLocation = "GLO"
                        , cdlSourceDatabase = "background"
                        , cdlTiedAlternatives = []
                        , cdlAnswers = Nothing
                        }
            db <-
                buildDb
                    [((consumerAct, consumerProd), consumer)]
                    [(consumerProd, "lyocell fibre"), (supplierProd, "chemical, inorganic")]
            let info = setupInfoFor db{dbCrossDBLinks = [link]}
            dsiIsReady info `shouldBe` True
            dsiCompleteness info `shouldBe` 100.0
            dsiMissingSuppliers info `shouldBe` []

        {- A link answers one demand at most, and an input of zero is no demand
        ('Loader.isSupplierDemand'). Counted as links, the one made for the
        zero input cancelled the demand left unanswered beside it, and the page
        reported a database the impact routes refuse as complete and ready.
        -}
        it "does not let a link made for an input of zero answer another demand" $ do
            let consumer =
                    minimalActivity
                        "lyocell fibre"
                        [ refExchange consumerProd
                        , linkedInput missingAct supplierProd
                        , (linkedInput missingAct gapProdA){techAmount = 0}
                        ]
                link =
                    CrossDBLink
                        { cdlConsumerActUUID = consumerAct
                        , cdlConsumerProdUUID = consumerProd
                        , cdlConsumerFlowId = gapProdA
                        , cdlSupplierActUUID = supplierAct
                        , cdlSupplierProdUUID = gapProdA
                        , cdlCoefficient = 0
                        , cdlExchangeUnit = "kg"
                        , cdlFlowName = "dye"
                        , cdlLocation = "GLO"
                        , cdlSourceDatabase = "background"
                        , cdlTiedAlternatives = []
                        , cdlAnswers = Nothing
                        }
            db <-
                buildDb
                    [((consumerAct, consumerProd), consumer)]
                    [(consumerProd, "lyocell fibre"), (supplierProd, "chemical, inorganic"), (gapProdA, "dye")]
            let info = setupInfoFor db{dbCrossDBLinks = [link]}
            dsiCrossDBLinks info `shouldBe` 0
            dsiUnresolvedLinks info `shouldBe` 1
            dsiIsReady info `shouldBe` False

        {- The same product asked for twice at one consumer, once at zero and
        answered, once for real and not: the two demands share a triple, so the
        cap alone would let the answer to the first stand for the second. The
        solve drops the link carrying no amount, and so does this count.
        -}
        it "does not let a link carrying no amount answer a sibling asking for the same product" $ do
            let consumer =
                    minimalActivity
                        "lyocell fibre"
                        [ refExchange consumerProd
                        , linkedInput missingAct supplierProd
                        , (linkedInput supplierAct supplierProd){techAmount = 0}
                        ]
                link =
                    CrossDBLink
                        { cdlConsumerActUUID = consumerAct
                        , cdlConsumerProdUUID = consumerProd
                        , cdlConsumerFlowId = supplierProd
                        , cdlSupplierActUUID = supplierAct
                        , cdlSupplierProdUUID = supplierProd
                        , cdlCoefficient = 0
                        , cdlExchangeUnit = "kg"
                        , cdlFlowName = "chemical, inorganic"
                        , cdlLocation = "GLO"
                        , cdlSourceDatabase = "background"
                        , cdlTiedAlternatives = []
                        , cdlAnswers = Nothing
                        }
            db <-
                buildDb
                    [((consumerAct, consumerProd), consumer)]
                    [(consumerProd, "lyocell fibre"), (supplierProd, "chemical, inorganic")]
            let info = setupInfoFor db{dbCrossDBLinks = [link]}
            dsiCrossDBLinks info `shouldBe` 0
            dsiUnresolvedLinks info `shouldBe` 1
            dsiIsReady info `shouldBe` False

    -- The wire-level contract between GET /setup and POST /finalize: the two
    -- must never disagree about a loaded database.
    describe "setup / finalize coherence (loaded databases)" $ do
        it "reports a loaded database as loaded" $ do
            manager <- managerWithLoaded =<< readyDb
            result <- getDatabaseSetupInfo manager "test"
            fmap dsiIsLoaded result `shouldBe` Right True

        it "refuses to finalize a loaded database the setup reports as not ready" $ do
            manager <- managerWithLoaded =<< partialDb
            setup <- getDatabaseSetupInfo manager "test"
            fmap dsiIsReady setup `shouldBe` Right False
            finalized <- finalizeDatabase manager "test"
            case finalized of
                Left msg -> msg `shouldBe` "Cannot finalize: 1 unresolved inputs. Add dependencies to resolve them first."
                Right _ -> expectationFailure "expected finalize to refuse a not-ready loaded database"

        it "finalizes a ready loaded database as a no-op success" $ do
            manager <- managerWithLoaded =<< readyDb
            setup <- getDatabaseSetupInfo manager "test"
            fmap dsiIsReady setup `shouldBe` Right True
            finalized <- finalizeDatabase manager "test"
            case finalized of
                Left msg -> expectationFailure ("expected no-op finalize to succeed, got: " <> show msg)
                Right loaded -> dcName (ldConfig loaded) `shouldBe` "test"

        it "answers not-loaded for a configured database that was never loaded" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            let config = stubConfig{dcName = "cfg", dcDisplayName = "cfg"}
            atomically $ modifyTVar' (dmAvailableDbs manager) (M.insert "cfg" config)
            result <- getDatabaseSetupInfo manager "cfg"
            case result of
                Left (SetupNotLoaded name) -> name `shouldBe` "cfg"
                other -> expectationFailure ("expected SetupNotLoaded, got: " <> show (fmap dsiName other))

    -- What nothing supplies asks once, however many products share it, whether
    -- its line names its supplier by identity or by the product alone.
    describe "a process of several products" $
        forM_ [("by its identity", id), ("by its product alone", withProduct boiler (\ex -> ex{techActivityLinkId = Nothing, techSupplierClaim = ClaimByProduct}))] $ \(named, heated) ->
            it ("counts it once on the setup page, loaded and in preparation, its supplier named " <> named) $
                withSystemTempDirectory "volca-setup" $ \dir -> withDataDirAt dir $ do
                    manager <- managerWithLoaded =<< either (fail . T.unpack) pure (kitchenLacking boiler (heated (sugarFactory (By Price))))
                    relinked <- relinkDatabase manager "test"
                    fmap rresUnresolvedAfter relinked `shouldBe` Right (if named == "by its identity" then 0 else 1)
                    loaded <- getDatabaseSetupInfo manager "test"
                    -- Editing the dependencies of a loaded database puts it back in preparation.
                    staged <- removeDependencyFromStaged manager DependencyEdit{deDatabase = "test", deDependency = "nowhere"}
                    fmap dsiIsLoaded staged `shouldBe` Right False
                    let counted info = ((dsiActivityCount info, dsiInputCount info, dsiInternalLinks info, dsiUnresolvedLinks info), [(msProductName s, msCount s) | s <- dsiMissingSuppliers info])
                    first (const ()) (counted <$> loaded) `shouldBe` Right ((6, 4, 3, 1), [("heat", 1)])
                    first (const ()) (counted <$> staged) `shouldBe` Right ((6, 4, 3, 1), [("heat", 1)])
                    report <- databaseGapReport manager "test"
                    fmap (\r -> (grTotalInputs r, [(geFlowName e, geEdges e, geDemandSum e) | e <- grGaps r])) report `shouldBe` Right (4, [("heat", 1, 4.65)])
