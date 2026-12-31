{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | Tests for the endpoints that change a database's activities
('API.DatabaseHandlers.createActivitiesHandler',
'API.DatabaseHandlers.replaceActivityHandler' and
'API.DatabaseHandlers.editExchangesHandler').

What the HTTP layer owns, and what these pin, is the mapping from a refusal to
a status a client can act on: a request a caller can fix is a 400 carrying
every complaint at once, writing over a row that exists is a 409, addressing
one that does not is a 404, and a database the engine only reads is refused
outright. The validation itself is "AuthorSpec"'s subject, not this file's.
-}
module ActivityWriteHandlerSpec (spec, sent, sentAsking, withWritableDb, withFactory, withDb, buildFixture, uploadedConfig, create, cheese, keyOf, supplierPid, factoryKey, activitiesOf) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Lens (at, (^.))
import Control.Monad (foldM, forM_, void)
import Data.Aeson (Key, Value (..), decode, eitherDecode, encode, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Bifunctor (first, second)
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Either (isLeft)
import Data.Foldable (fold, toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, isInfixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.OpenApi (Referenced (..))
import qualified Data.OpenApi.Lens as OA
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Network.HTTP.Types as HTTP
import Network.Wai (defaultRequest, pathInfo, queryString, requestHeaders, requestMethod, setRequestBodyChunks)
import Network.Wai.Internal (Response (..), ResponseReceived (..))
import Servant (ServerError, errBody, errHTTPCode, getResponse, runHandler, serve)
import SubstanceRegistry (Cas (..), readCas)
import System.Directory (createDirectory, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import API.DatabaseHandlers (createActivitiesHandler, databaseHistoryHandler, editExchangesHandler, exportDatabaseHandler, packageDatabaseHandler, replaceActivityHandler)
import Codec.Archive.Zip (filesInArchive, findEntryByPath, fromEntry, toArchive)
import Database.Author (ActivityText (..), AmountFrom (..), AtLeastTwo (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredPrice (..), AuthoredProduct (..), AuthoredProducts (..), ExchangeEdit (..), ExchangeSelector (..), FlowEdit (..), FlowRef (..), SharedProduct (..), SpreadEdit (..), authoredActivityUUID, authoredProductUUID, mapProducts, oneProduct)

import API.MCP (callTool, noRequestId)
import API.Routes (PanelAsk (..), ScoreLines (..), activityLCIABatchH, getActivityInfo, lcaAPI, lcaServer, volcaOpenApi)
import API.Types (
    ActivityForAPI (..),
    ActivityInfo (..),
    ActivityInput (..),
    ActivityWriteRequest (..),
    ActivityWriteResponse (..),
    BioExchangeAPI (..),
    DatabaseExportRequest (..),
    DatabaseHistoryEntry (..),
    EntryAPI (..),
    ExchangeEditRequest (..),
    ExchangeEditResponse (..),
    ExchangeSelectorAPI (..),
    ExchangeWithUnit (..),
    LCIABatchResult (..),
    LCIAResult (..),
    MadeInput (..),
    SetAmountAPI (..),
    SetCommentAPI (..),
    SetDryMassAPI (..),
    SetPriceAPI (..),
    SetSupplierAPI (..),
    SetWetMassAPI (..),
    TechInputAPI (..),
    WholeProcessAPI (..),
    toExchangeEdits,
 )
import App.Env (AppEnv (..), AppM, runApp)
import Config (DatabaseConfig (..), Dependencies (..), defaultConfig)
import Data.JournalFile (Author (..), journalPath, noOrigin, sourceFrom)
import Database (buildDatabaseWithMatrices)
import Database.Block (Written (..))
import Database.Crate (Opened (..), openPackage, saveWork)
import Database.Edit (EditReport (..), FlowsReport (..), MissingRequest (..), WriteVerb (..), editActivities, editFlows, refusalMessage, setProducts, supplyMissing, writeActivities)
import Database.Journal (Change (..), CreatedProcess (..), Entry (..), JournalOp (..), ProductsChange (..), nothingStated, readJournal, replayJournal)
import Database.Manager (CachePolicy (..), CollectionName (..), DatabaseManager (..), LoadedDatabase (..), addDatabase, authorContext, databaseModification, editHome, getDatabase, initDatabaseManager, loadDatabase)
import Database.Upload (DatabaseFormat (..), extractArchiveFile)
import Method.Mapping (LongTermMode (..))
import Method.Types (Method (..), MethodCF (..), MethodCollection (..), noFlowUnits, noPackageFlows)
import qualified Method.Types as MT
import Service (qualityRatingForAPI)
import SharedSolver (createSharedSolver)
import TestHelpers (drained, withDataDirAt)
import Types (
    Activity (..),
    AllocationProperty (..),
    BioDirection (..),
    BiosphereFlow (..),
    Block (..),
    BlockKey (..),
    BuildInputs (..),
    Compartment (..),
    Database (..),
    DatasetDates (..),
    DocSection (..),
    Edition (..),
    Exchange (..),
    ExchangeProperties (..),
    FileReading (..),
    GeographyPolicy (..),
    Licence (..),
    LocationSource (..),
    Medium (..),
    Modification (..),
    NamedSubcompartment (..),
    Parameter (..),
    ParameterDefinition (..),
    Price (..),
    ProcessRef (..),
    QualityRating (..),
    Reading (..),
    ReferenceConvention (..),
    SimpleDatabase (..),
    StatedAmount (StatedAmount),
    SupplierClaim (..),
    TechRole (..),
    TechnosphereFlow (..),
    UUID,
    Uncertainty (..),
    Unit (..),
    dbActivityCount,
    exchangeComment,
    exchanges,
    gradeFromHalves,
    noDates,
    noDocumentation,
    noEdition,
    noProperties,
    noQualityRating,
    noRecipes,
    packExchanges,
    processRefText,
    yearNumber,
 )
import UnitConversion (defaultUnitConfig)
import Usage (anonymous)
import WholeProcessFixture (boiler, byShares, factoryId, kitchenOf, madeHere, molassesMade, neighbours, perKilogram, pulpMade, sameProcesses, sugarFactory, sugarMade, threeMade, withoutPrices, writtenFactory, writtenKey)

spec :: Spec
spec = do
    describe "an amount set on the wire" $
        it "replaces the distribution with spread, removes it with removeSpread, and refuses both" $ do
            let lognormal = Lognormal 3 1.5
                set spread removing = toExchangeEdits noEdits{eerSetAmounts = [SetAmountAPI{saSelect = bioSelector co2Id, saAmount = 3, saSpread = spread, saRemoveSpread = removing}]}
                spreadOf = fmap (map (\case SetAmount _ _ _ edit -> Just edit; _ -> Nothing))
            spreadOf (set Nothing Nothing) `shouldBe` Right [Just KeepSpread]
            spreadOf (set (Just lognormal) Nothing) `shouldBe` Right [Just (ReplaceSpread lognormal)]
            spreadOf (set Nothing (Just True)) `shouldBe` Right [Just RemoveSpread]
            spreadOf (set (Just lognormal) (Just True)) `shouldBe` Left ["an amount set gives a distribution or removes it, not both"]
    writingSpec
    editingSpec
    documentingSpec
    severalProductsSpec
    productsGivenSpec
    overHttpSpec

writingSpec :: Spec
writingSpec = describe "writing activities over HTTP" $ do
    it "writes a batch and answers with the process ids it can now be asked for" $
        withWritableDb $ \env -> do
            res <- create env "authored" [cheese]
            case res of
                Left err -> expectationFailure ("expected a successful write: " <> showErr err)
                Right written -> do
                    awpTransient written `shouldBe` False
                    -- The identity is the pair, and it is the caller's handle
                    -- on the row from here on.
                    awpWritten written `shouldBe` [keyOf cheese]

    it "reports every defect of a batch at once, as a 400" $
        withWritableDb $ \env -> do
            let broken =
                    cheese
                        { aiMakes = MakesOne "cheese" 1 "furlong"
                        , aiInputs = [TechInputAPI{tiProvider = "nope", tiAmount = 1, tiUnit = Nothing, tiComment = Nothing, tiSpread = Nothing}]
                        }
            res <- create env "authored" [broken]
            case res of
                Right _ -> expectationFailure "expected the batch to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    -- Both complaints travel together: fixing a ten-line
                    -- inventory should take one round trip, not ten.
                    bodyOf err `shouldSatisfy` isInfixOf "unknown supplier"
                    bodyOf err `shouldSatisfy` isInfixOf "unknown unit \"furlong\""

    it "answers 409 when the batch would write over a row that already exists" $
        withWritableDb $ \env -> do
            let cream = cheese{aiName = "cream, at dairy", aiMakes = MakesOne "cream" 1 "kg"}
                named ai = T.unpack (aiName ai <> " {" <> aiLocation ai <> "} (" <> keyOf ai <> ")")
            _ <- create env "authored" [cheese, cream]
            res <- create env "authored" [cheese, cream]
            case res of
                Right _ -> expectationFailure "expected the second write to conflict"
                Left err -> do
                    errHTTPCode err `shouldBe` 409
                    bodyOf err `shouldBe` "Already in this database: " <> named cheese <> "; " <> named cream

    it "answers 404 when rewriting an activity the database does not hold" $
        withWritableDb $ \env -> do
            res <- replace env "authored" (keyOf cheese) cheese
            case res of
                Right _ -> expectationFailure "expected the rewrite to find nothing"
                Left err -> errHTTPCode err `shouldBe` 404

    it "rewrites in place once the activity is there" $
        withWritableDb $ \env -> do
            _ <- create env "authored" [cheese]
            res <- replace env "authored" (keyOf cheese) cheese{aiMakes = MakesOne "cheese" 2 "kg"}
            case res of
                Left err -> expectationFailure ("expected the rewrite to land: " <> showErr err)
                Right written -> awpWritten written `shouldBe` [keyOf cheese]

    it "drops the spaces around a new process's name, place and product" $
        withWritableDb $ \env -> do
            spaced <- create env "authored" [cheese{aiName = " cheese, at dairy", aiLocation = " FR ", aiMakes = MakesOne "cheese " 1 "kg"}]
            either (Left . showErr) (Right . awpWritten) spaced `shouldBe` Right [keyOf cheese]
            again <- create env "authored" [cheese]
            either (Left . errHTTPCode) (Right . awpWritten) again `shouldBe` Left 409
            rewritten <- replace env "authored" (keyOf cheese) cheese{aiName = " cheese, at dairy", aiLocation = " FR ", aiMakes = MakesOne "cheese " 1 "kg"}
            either (Left . showErr) (Right . awpWritten) rewritten `shouldBe` Right [keyOf cheese]

    it "accepts the bare activity UUID as the PUT address, like every read does" $
        -- A process is addressed by the canonical pair or by the bare
        -- activity UUID when it is unambiguous; the handle a caller got from
        -- a read must work on the rewrite too.
        withWritableDb $ \env -> do
            _ <- create env "authored" [cheese]
            let bare = UUID.toText (authoredActivityUUID (aiName cheese) (aiLocation cheese))
            res <- replace env "authored" bare cheese{aiMakes = MakesOne "cheese" 2 "kg"}
            case res of
                Left err -> expectationFailure ("expected the rewrite to land: " <> showErr err)
                Right written -> awpWritten written `shouldBe` [keyOf cheese]

    it "refuses a body whose identity is not the one the path addresses" $
        -- Identity comes from the name, location, product and unit, so a body
        -- that would land elsewhere must not be written to a second row.
        withWritableDb $ \env -> do
            _ <- create env "authored" [cheese]
            res <- replace env "authored" (keyOf cheese) cheese{aiName = "butter, at dairy"}
            case res of
                Right _ -> expectationFailure "expected the mismatch to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "Identity comes from the name"

    it "refuses to author into a database the engine only reads" $
        -- Configured databases are background data the whole installation
        -- shares; authoring belongs in a database of one's own.
        withDb buildFixture (\name dataDir -> (uploadedConfig name dataDir){dcIsUploaded = False}) $ \env -> do
            res <- create env "authored" [cheese]
            case res of
                Right _ -> expectationFailure "expected authoring into a configured database to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "reads from its configuration"

    it "refuses an empty batch instead of rewriting the database for nothing" $
        -- Committing re-serializes the whole database and rebuilds its
        -- solver; an empty batch would pay all of that to write nothing.
        withWritableDb $ \env -> do
            res <- create env "authored" []
            case res of
                Right _ -> expectationFailure "expected the empty batch to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "nothing to write"

    it "answers 404 for a database that is not loaded" $
        withWritableDb $ \env -> do
            res <- create env "no-such-db" [cheese]
            case res of
                Right _ -> expectationFailure "expected a 404"
                Left err -> errHTTPCode err `shouldBe` 404

    it "refuses a biosphere line that names its flow twice, or not at all" $
        withWritableDb $ \env -> do
            let bio flow name = cheese{aiBiosphere = [emission{beFlow = flow, beName = name}]}
            both <- create env "authored" [bio (Just (UUID.toText co2Id)) (Just "Carbon dioxide")]
            void both `shouldSatisfy` refusedWith "not both"
            neither <- create env "authored" [bio Nothing Nothing]
            void neither `shouldSatisfy` refusedWith "needs either a flow identifier"

    it "reports every shape defect of a batch at once, each naming its activity" $
        -- Shape complaints accumulate like the validator's do: a batch with a
        -- bad direction in one activity and a doubly-named flow in another is
        -- fixed in one round trip, and each line says where to look.
        withWritableDb $ \env -> do
            let badDirection =
                    cheese
                        { aiName = "yogurt, at dairy"
                        , aiBiosphere = [emission{beName = Just "Carbon dioxide", beDirection = "released"}]
                        }
                doublyNamed =
                    cheese
                        { aiName = "butter, at dairy"
                        , aiBiosphere = [emission{beFlow = Just (UUID.toText co2Id), beName = Just "Carbon dioxide"}]
                        }
            res <- create env "authored" [badDirection, doublyNamed]
            case res of
                Right _ -> expectationFailure "expected the batch to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "yogurt, at dairy {FR}: unknown direction"
                    bodyOf err `shouldSatisfy` isInfixOf "butter, at dairy {FR}: "

    it "refuses a named biosphere flow that comes without its unit" $
        -- The unit is half of a named flow's identity, so it cannot be
        -- defaulted; the complaint says so instead of "unknown unit \"\"".
        withWritableDb $ \env -> do
            res <- create env "authored" [cheese{aiBiosphere = [emission{beName = Just "Dust", beUnit = Nothing}]}]
            void res `shouldSatisfy` refusedWith "\"Dust\" needs a unit"

editingSpec :: Spec
editingSpec = describe "editing an activity's exchanges over HTTP" $ do
    -- The fixture's milk activity is an imported row: no description mints its
    -- identity, so a PUT cannot address it and only this endpoint can change it.
    it "changes the inventory of an activity the database already holds" $
        withWritableDb $ \env -> do
            res <- edit env "authored" supplierPid noEdits{eerRemove = [bioSelector co2Id]}
            case res of
                Left err -> expectationFailure ("expected the edit to land: " <> showErr err)
                Right report -> do
                    eepRemoved report `shouldBe` [1]
                    eepAdded report `shouldBe` 0
                    eepTransient report `shouldBe` False

    it "reads a document that states only the lists it uses" $
        -- The same leniency the assistant tool has: a document that only
        -- removes a line does not say four times that it does nothing else.
        case decode "{\"remove\":[{\"kind\":\"biosphere\",\"flow\":\"f-1\"}]}" of
            Nothing -> expectationFailure "expected the document to be read"
            Just req -> do
                map esKind (eerRemove req) `shouldBe` ["biosphere"]
                let unstated =
                        [ length (eerSetAmounts req)
                        , length (eerAddInputs req)
                        , length (eerAddBiosphere req)
                        , length (eerAddWasteOutputs req)
                        ]
                unstated `shouldBe` [0, 0, 0, 0]

    it "reports each part of an edit separately" $
        withWritableDb $ \env -> do
            let addMilk = TechInputAPI{tiProvider = supplierPid, tiAmount = 2, tiUnit = Nothing, tiComment = Nothing, tiSpread = Nothing}
            res <-
                edit env "authored" supplierPid $
                    noEdits
                        { eerSetAmounts = [SetAmountAPI{saSelect = bioSelector co2Id, saAmount = 3, saSpread = Nothing, saRemoveSpread = Nothing}]
                        , eerAddInputs = [addMilk]
                        }
            case res of
                Left err -> expectationFailure ("expected the edit to land: " <> showErr err)
                Right report -> do
                    eepRemoved report `shouldBe` []
                    eepAmountsSet report `shouldBe` [1]
                    eepAdded report `shouldBe` 1

    it "accepts the bare activity UUID as the address, like every read does" $
        withWritableDb $ \env -> do
            res <- edit env "authored" (UUID.toText supplierActId) noEdits{eerRemove = [bioSelector co2Id]}
            case res of
                Left err -> expectationFailure ("expected the edit to land: " <> showErr err)
                Right report -> eepRemoved report `shouldBe` [1]

    it "answers 404 for an activity the database does not hold" $
        withWritableDb $ \env -> do
            res <- edit env "authored" (keyOf cheese) noEdits{eerRemove = [bioSelector co2Id]}
            case res of
                Right _ -> expectationFailure "expected the edit to find nothing"
                Left err -> errHTTPCode err `shouldBe` 404

    it "answers 400 when a selector reaches no exchange" $
        -- Never a no-op: an edit that changed nothing reads exactly like one
        -- that worked, and only the caller can tell the two apart.
        withWritableDb $ \env -> do
            res <- edit env "authored" supplierPid noEdits{eerRemove = [bioSelector (mkUUID 998)]}
            case res of
                Right _ -> expectationFailure "expected the selector to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "matches no exchange"

    it "refuses a selector whose kind and key disagree" $
        withWritableDb $ \env -> do
            let confused = (bioSelector co2Id){esProvider = Just supplierPid}
                both = (bioSelector co2Id){esKind = "input", esProvider = Just supplierPid}
            res <- edit env "authored" supplierPid noEdits{eerRemove = [confused]}
            void res `shouldSatisfy` refusedWith "names its flow, and nothing else"
            res' <- edit env "authored" supplierPid noEdits{eerRemove = [both]}
            void res' `shouldSatisfy` refusedWith "names its supplier, or its flow"

    it "refuses to edit a database the engine only reads" $
        withDb buildFixture (\name dataDir -> (uploadedConfig name dataDir){dcIsUploaded = False}) $ \env -> do
            res <- edit env "authored" supplierPid noEdits{eerRemove = [bioSelector co2Id]}
            case res of
                Right _ -> expectationFailure "expected editing a configured database to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "reads from its configuration"

    it "restates the texts of an imported activity, under the process id it had" $
        -- What a reader correcting a copy needs: the identity its parser
        -- minted stays, so the copy still pairs with its source.
        withWritableDb $ \env -> do
            res <-
                edit env "authored" supplierPid $
                    noEdits
                        { eerSetName = Just "  milk production, corrected "
                        , eerSetLocation = Just "CH"
                        , eerSetDescription = Just ["From the 2024 farm survey."]
                        }
            either (expectationFailure . ("expected the edit to land: " <>) . showErr) (\r -> eepTextsSet r `shouldBe` ["name", "location", "description"]) res
            texts <- fmap textsOf . find (\a -> activityName a == "milk production, corrected") <$> activitiesOf env "authored"
            texts `shouldBe` Just ("CH", LocationDeclared, ["From the 2024 farm survey."])
            stillThere <- edit env "authored" supplierPid noEdits{eerSetDescription = Just []}
            either (expectationFailure . ("expected the same process id to answer: " <>) . showErr) (const (pure ())) stillThere

    it "restates the texts on every product of the activity, not on the one row addressed" $
        withDb buildTwoProducts uploadedConfig $ \env -> do
            res <- edit env "authored" supplierPid noEdits{eerSetName = Just "dairy, corrected", eerSetLocation = Just "CH"}
            either (expectationFailure . ("expected the edit to land: " <>) . showErr) (const (pure ())) res
            rows <- activitiesOf env "authored"
            map (\a -> (activityName a, activityLocation a)) rows `shouldBe` replicate 2 ("dairy, corrected", "CH")

    it "refuses a blank name rather than leave an activity nothing to be found by" $
        withWritableDb $ \env -> do
            res <- edit env "authored" supplierPid noEdits{eerSetName = Just "  "}
            case res of
                Right _ -> expectationFailure "expected the blank name to be refused"
                Left err -> bodyOf err `shouldSatisfy` isInfixOf "name cannot be blank"

    it "refuses to rename an activity written here, whose name makes its identity" $
        withWritableDb $ \env -> do
            _ <- create env "authored" [cheese]
            res <- edit env "authored" (keyOf cheese) noEdits{eerSetName = Just "butter, at dairy"}
            case res of
                Right _ -> expectationFailure "expected the rename to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "rewrite it"
            described <- edit env "authored" (keyOf cheese) noEdits{eerSetDescription = Just ["A note."]}
            either (expectationFailure . ("expected its description to change: " <>) . showErr) (const (pure ())) described

    it "sets what a process states about itself, on every product, and leaves the rest" $
        withDb buildTwoProducts uploadedConfig $ \env -> do
            res <-
                edit env "authored" supplierPid $
                    noEdits
                        { eerSetDocumentation = [EntryAPI "Technology" (Just "Machine milking.")]
                        , eerSetClassifications = [EntryAPI "ISIC" (Just "0141")]
                        , eerSetDates = [EntryAPI "created" (Just "2025-11-02")]
                        , eerSetEdition = [EntryAPI "referenceYear" (Just "2025")]
                        }
            either (expectationFailure . ("expected the edit to land: " <>) . showErr) (\r -> eepTextsSet r `shouldBe` ["documentation: Technology", "classification: ISIC", "date: created", "edition: referenceYear"]) res
            rows <- activitiesOf env "authored"
            map statedBy rows `shouldBe` replicate 2 (["Machine milking."], ["0141"], Just "2025-11-02", Just 2025)

    it "warns of a section to erase that the process does not have" $
        withWritableDb $ \env -> do
            res <- edit env "authored" supplierPid noEdits{eerSetDocumentation = [EntryAPI "Tecnology" Nothing]}
            either (expectationFailure . showErr) (\r -> eepWarnings r `shouldSatisfy` any (T.isInfixOf "Tecnology")) res

    it "refuses one section given twice, and the system model, which is the database's" $
        withWritableDb $ \env -> do
            twice <- edit env "authored" supplierPid noEdits{eerSetDocumentation = [EntryAPI "Technology" (Just "A."), EntryAPI "Technology " (Just "B.")]}
            void twice `shouldSatisfy` refusedWith "twice"
            res <- create env "authored" [cheese{aiDocumentation = Just [EntryAPI "System model" (Just "Cut-off")]}]
            either errHTTPCode (const 200) res `shouldBe` 400
            written <- filter ((== "cheese, at dairy") . activityName) <$> activitiesOf env "authored"
            length written `shouldBe` 0

    it "writes what a new process states about itself, and a rewrite keeps what it does not restate" $
        withWritableDb $ \env -> do
            let documented = cheese{aiDocumentation = Just [EntryAPI "Technology" (Just "Pressed.")], aiClassifications = Just [EntryAPI "ISIC" (Just "1050")], aiEdition = Just [EntryAPI "referenceYear" (Just "2025")]}
                stated = map statedBy . filter ((== "cheese, at dairy") . activityName) <$> activitiesOf env "authored"
            _ <- create env "authored" [documented]
            stated `shouldReturn` [(["Pressed."], ["1050"], Nothing, Just 2025)]
            _ <- replace env "authored" (keyOf cheese) cheese
            stated `shouldReturn` [(["Pressed."], ["1050"], Nothing, Just 2025)]
            _ <- replace env "authored" (keyOf cheese) cheese{aiDocumentation = Just [EntryAPI "Technology" (Just "Brined.")], aiClassifications = Just [EntryAPI "ISIC" Nothing]}
            stated `shouldReturn` [(["Brined."], [], Nothing, Just 2025)]

    it "reads a process written before it could state these, and refuses a value left out" $ do
        let body = "{\"name\":\"a\",\"location\":\"FR\",\"description\":[],\"productName\":\"p\",\"productAmount\":1,\"productUnit\":\"kg\",\"inputs\":[],\"biosphere\":[],\"wasteOutputs\":[]}"
            entry = fmap (\e -> (eyName e, eyValue e)) . eitherDecode
        fmap aiName (eitherDecode body) `shouldBe` Right "a"
        entry "{\"name\":\"referenceYear\",\"value\":2025}" `shouldBe` Right ("referenceYear", Just "2025")
        entry "{\"name\":\"Technology\",\"value\":null}" `shouldBe` Right ("Technology", Nothing)
        entry "{\"name\":\"Technology\"}" `shouldSatisfy` isLeft

    it "gives each process of a batch what it states itself" $
        withWritableDb $ \env -> do
            let other = cheese{aiName = "butter, at dairy", aiDocumentation = Just [EntryAPI "Technology" (Just "Churned.")]}
                statedOf name = map statedBy . filter ((== name) . activityName) <$> activitiesOf env "authored"
            _ <- create env "authored" [cheese, other]
            statedOf "cheese, at dairy" `shouldReturn` [([], [], Nothing, Nothing)]
            statedOf "butter, at dairy" `shouldReturn` [(["Churned."], [], Nothing, Nothing)]

    it "leaves what the other products of the activity state, and warns of a value to erase that it does not have" $
        withWritableDb $ \env -> do
            let saying text = Just [EntryAPI "Technology" (Just text)]
                whey = cheese{aiMakes = MakesOne "whey" 1 "kg"}
                sections = sort . map (map docText . activityDocumentation) . filter ((== "cheese, at dairy") . activityName) <$> activitiesOf env "authored"
            _ <- create env "authored" [cheese{aiDocumentation = saying "A."}, whey{aiDocumentation = saying "B."}]
            sections `shouldReturn` [["A."], ["B."]]
            res <- replace env "authored" (keyOf cheese) cheese{aiDocumentation = saying "C.", aiClassifications = Just [EntryAPI "ISIC" Nothing]}
            sections `shouldReturn` [["B."], ["C."]]
            either (expectationFailure . showErr) (\r -> awpWarnings r `shouldSatisfy` any (T.isInfixOf "ISIC")) res

    it "takes each list under its own name, from a tool call as from a request" $
        withWritableDb $ \env -> do
            let entry name value = object ["name" .= (name :: Text), "value" .= (value :: Text)]
                lists prefix =
                    [ (prefix "documentation", toJSON [entry "Technology" "Pressed."])
                    , (prefix "classifications", toJSON [entry "ISIC" "1050"])
                    , (prefix "dates", toJSON [entry "created" "2025-11-02"])
                    , (prefix "edition", toJSON [entry "referenceYear" "2025"])
                    , (prefix "quality_rating", toJSON [entry "inventoryValues.precision" "2.5"])
                    ]
                said = (["Pressed."], ["1050"], Just "2025-11-02", Just 2025)
                statedOf name = map statedBy . filter ((== name) . activityName) <$> activitiesOf env "authored"
                tool name args = callTool anonymous (aeDbManager env) [] Nothing Nothing noRequestId name (KM.fromList (("database", String "authored") : args))
                cheeseFields = [("name", String "cheese, at dairy"), ("location", String "FR"), ("product_name", String "cheese"), ("product_amount", Number 1), ("product_unit", String "kg")]
            _ <- tool "create_activities" [("activities", toJSON [Object (KM.fromList (cheeseFields <> lists id))])]
            statedOf "cheese, at dairy" `shouldReturn` [said]
            map (qrInventoryPrecision . activityQuality) . filter ((== "cheese, at dairy") . activityName) <$> activitiesOf env "authored" `shouldReturn` [gradeFromHalves 5]
            _ <- tool "edit_exchanges" (("process_id", String supplierPid) : lists ("set_" <>))
            supplierStates <- map statedBy . filter ((/= "cheese, at dairy") . activityName) <$> activitiesOf env "authored"
            supplierStates `shouldSatisfy` elem said
            let erased name = object ["name" .= (name :: Text), "value" .= Null]
            _ <- tool "edit_exchanges" [("process_id", String supplierPid), ("set_documentation", toJSON [erased "Technology"]), ("set_edition", toJSON [erased "referenceYear"])]
            afterErasing <- map statedBy . filter ((/= "cheese, at dairy") . activityName) <$> activitiesOf env "authored"
            afterErasing `shouldSatisfy` elem ([], ["1050"], Just "2025-11-02", Nothing)
            let requested = eitherDecode (encode (object ["setDocumentation" .= [entry "a" "1"], "setClassifications" .= [entry "b" "2"], "setDates" .= [entry "c" "3"], "setEdition" .= [entry "d" "4"], "setQualityRating" .= [entry "e" "5"]]))
            fmap (\r -> map (map eyName) [eerSetDocumentation r, eerSetClassifications r, eerSetDates r, eerSetEdition r, eerSetQualityRating r]) requested
                `shouldBe` Right [["a"], ["b"], ["c"], ["d"], ["e"]]

    it "rates a process criterion by criterion, answers it in the same words, and says a rewrite kept a rating of the inventory it replaced" $
        withWritableDb $ \env -> do
            let rated = cheese{aiQualityRating = Just [EntryAPI "inventoryValues.precision" (Just "2.5"), EntryAPI "dataConnections.representativeness" (Just "not applicable")]}
                ratingOf = map activityQuality . filter ((== "cheese, at dairy") . activityName) <$> activitiesOf env "authored"
            _ <- create env "authored" [rated]
            ratings <- ratingOf
            map qualityRatingForAPI ratings `shouldBe` [M.fromList [("inventoryValues.precision", "2.5"), ("dataConnections.representativeness", "not applicable")]]
            res <- replace env "authored" (keyOf cheese) cheese
            either (expectationFailure . showErr) (\w -> awpWarnings w `shouldSatisfy` any (T.isInfixOf "quality rating is kept")) res
            ratingOf `shouldReturn` ratings
            refused <- create env "authored" [cheese{aiName = "butter, at dairy", aiQualityRating = Just [EntryAPI "inventoryValues.precision" (Just "not applicable")]}]
            either errHTTPCode (const 200) refused `shouldBe` 400

    it "refuses an edit that names nothing instead of rebuilding for nothing" $
        withWritableDb $ \env -> do
            res <- edit env "authored" supplierPid noEdits
            case res of
                Right _ -> expectationFailure "expected the empty edit to be refused"
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    bodyOf err `shouldSatisfy` isInfixOf "nothing to change"

-- ---------------------------------------------------------------------------
-- Driving the handlers
-- ---------------------------------------------------------------------------

activitiesOf :: AppEnv -> Text -> IO [Activity]
activitiesOf env dbName = maybe [] (V.toList . dbActivities . ldDatabase) <$> getDatabase (aeDbManager env) dbName

textsOf :: Activity -> (Text, LocationSource, [Text])
textsOf a = (activityLocation a, activityLocationSource a, activityDescription a)

-- | What a process states about itself: its documentation, classifications, creation day and reference year.
statedBy :: Activity -> ([Text], [Text], Maybe String, Maybe Int)
statedBy a =
    ( map docText (activityDocumentation a)
    , M.elems (activityClassification a)
    , show <$> datesCreated (activityDates a)
    , yearNumber <$> edReferenceYear (activityEdition a)
    )

create :: AppEnv -> Text -> [ActivityInput] -> IO (Either ServerError ActivityWriteResponse)
create env dbName activities =
    runHandler (runApp env (createActivitiesHandler dbName (ActivityWriteRequest activities Nothing Nothing)))

replace :: AppEnv -> Text -> Text -> ActivityInput -> IO (Either ServerError ActivityWriteResponse)
replace env dbName processId body =
    runHandler (runApp env (replaceActivityHandler dbName processId Nothing Nothing body))

edit :: AppEnv -> Text -> Text -> ExchangeEditRequest -> IO (Either ServerError ExchangeEditResponse)
edit env dbName processId body =
    runHandler (runApp env (editExchangesHandler dbName processId body))

-- | An edit that names nothing, for a test to fill in the one part it is about.
noEdits :: ExchangeEditRequest
noEdits =
    ExchangeEditRequest
        { eerRemove = []
        , eerSetAmounts = []
        , eerAddInputs = []
        , eerAddBiosphere = []
        , eerAddWasteOutputs = []
        , eerSetName = Nothing
        , eerSetLocation = Nothing
        , eerSetDescription = Nothing
        , eerSetDocumentation = []
        , eerSetClassifications = []
        , eerSetDates = []
        , eerSetEdition = []
        , eerSetQualityRating = []
        , eerSetParameters = []
        , eerSetFormulas = []
        , eerSetPrices = []
        , eerSetDryMasses = []
        , eerSetWetMasses = []
        , eerSetSuppliers = []
        , eerSetComments = []
        , eerRemoveParameters = []
        , eerSetProducts = Nothing
        , eerNote = Nothing
        , eerSource = Nothing
        }

bioSelector :: UUID -> ExchangeSelectorAPI
bioSelector flowId =
    ExchangeSelectorAPI{esKind = "biosphere", esProvider = Nothing, esFlow = Just (UUID.toText flowId), esLocation = Nothing}

refusedWith :: String -> Either ServerError () -> Bool
refusedWith needle = either ((needle `isInfixOf`) . bodyOf) (const False)

severalProductsSpec :: Spec
severalProductsSpec = describe "correcting a process of several products" $ do
    let sugar = madeHere "white sugar"
        molasses = madeHere "molasses"
        madeHere product' = factoryKey <> "_" <> UUID.toText (authoredProductUUID product' "kg")
        milk = SelectInput supplierPid
        moreMilk = SetAmount milk 6.8 FromCall KeepSpread
        description = SetText (ActivityDescription ["From the 2024 campaign."])
        priced product' = SetProperty Price (authoredProductUUID product' "kg")
        noFormula = "Sugar factory makes 3 products: a process of several products takes no formula and no parameter, write its amounts."
        final = "The name and the place of Sugar factory are final: they make its identity."
        ofSugar = "White sugar is one of the 3 products of Sugar factory. Its amounts are 86.0 % of the whole process: correct the whole process, " <> factoryKey <> "."
        ofMolasses = "Molasses is one of the 3 products of Sugar factory. Its amounts are 6.7 % of the whole process: correct the whole process, " <> factoryKey <> "."
        correcting env target edits = first refusalMessage . void <$> editActivities (aeDbManager env) "authored" noOrigin nothingStated (pure (target, edits))
        recorded env = do
            config <- maybe (fail "no authored database") pure . M.lookup "authored" =<< readTVarIO (dmAvailableDbs (aeDbManager env))
            home <- maybe (fail "no home") pure =<< editHome config
            readJournal home >>= either (fail . T.unpack) pure
        held env = getDatabase (aeDbManager env) "authored" >>= maybe (fail "no authored database") (pure . ldDatabase)
        -- The refusal, once nothing is found changed.
        refusedFor env act = do
            before <- held env
            written <- recorded env
            told <- act
            recorded env `shouldReturn` written
            held env >>= sameProcesses before
            pure told

    it "records the edit under the whole process, and replays it" $
        withFactory $ \env -> do
            res <- edit env "authored" factoryKey noEdits{eerSetAmounts = [SetAmountAPI{saSelect = milkSelector, saAmount = 6.8, saSpread = Nothing, saRemoveSpread = Nothing}]}
            fmap eepAmountsSet res `shouldSatisfy` either (const False) (== [1])
            correcting env factoryKey [priced "molasses" (Just (StatedAmount "EUR" 0.2))] `shouldReturn` Right ()
            journal <- recorded env
            [target | Edited target _ <- map (changeOp . jeOp) journal] `shouldBe` [factoryKey, factoryKey]
            untouched <- buildFixture
            ctx <- authorContext (aeDbManager env) untouched
            replayed <- either (fail . T.unpack) pure (replayJournal ctx journal)
            held env >>= sameProcesses replayed

    it "files elsewhere a flow of the whole process, and replays it" $
        withFactoryIn riverFixture $ \env -> do
            correcting env factoryKey [AddExchange AuthoredBio{abFlow = FlowById waterId, abDirection = Resource, abAmount = 0.5, abUnit = Nothing, abComment = Nothing, abSpread = Nothing} FromCall] `shouldReturn` Right ()
            filed <- editFlows (aeDbManager env) "authored" noOrigin nothingStated [SetSubcompartment waterId (NamedSubcompartment "in river")]
            fmap frSubcompartmentSet (first refusalMessage filed) `shouldBe` Right [waterId]
            after <- held env
            let flowsOf act = [(bioFlowId ex, bioAmount ex) | ex@BiosphereExchange{} <- exchanges act]
            map (flowsOf . blWhole) (M.elems (dbBlocks after)) `shouldBe` [[(co2Id, 0.0679), (riverWaterId, 0.5)]]
            journal <- recorded env
            untouched <- riverFixture
            ctx <- authorContext (aeDbManager env) untouched
            replayed <- either (fail . T.unpack) pure (replayJournal ctx journal)
            sameProcesses replayed after

    it "gives it a supplier on the whole process" $
        withDb otherwiseHeated uploadedConfig $ \env -> do
            outcome <- supplyMissing (aeDbManager env) "authored" noOrigin nothingStated (MissingRequest "heat" Nothing (processRefText gasBoiler))
            fmap (map erSuppliersSet . toList . fst) (first refusalMessage outcome) `shouldBe` Right [[1]]
            after <- held env
            let heatOf act = [(techActivityLinkId ex, techAmount ex) | ex@TechnosphereExchange{} <- exchanges act, techFlowId ex == prProduct gasBoiler]
            map (heatOf . blWhole) (M.elems (dbBlocks after)) `shouldBe` [[(Just (prActivity gasBoiler), 4.65)]]
            made <- filter ((== "Sugar factory") . activityName) <$> activitiesOf env "authored"
            map (map fst . heatOf) made `shouldBe` replicate 3 [Just (prActivity gasBoiler)]
            journal <- recorded env
            [target | Edited target _ <- map (changeOp . jeOp) journal] `shouldBe` [UUID.toText factoryId]
            untouched <- otherwiseHeated
            ctx <- authorContext (aeDbManager env) untouched
            replayed <- either (fail . T.unpack) pure (replayJournal ctx journal)
            sameProcesses replayed after

    it "tells the line and the process in the history, as of any process" $
        withFactory $ \env -> do
            correcting env factoryKey [moreMilk] `shouldReturn` Right ()
            told <- either (fail . showErr) pure =<< runHandler (runApp env (databaseHistoryHandler "authored"))
            [(dheSummary line, dheDetails line) | line <- drop 1 told]
                `shouldBe` [("Edited \"Sugar factory\" (FR)", ["Input from \"milk production\" (FR): amount from 6.67 set to 6.8"])]

    it "records a text sent to one product under the whole process" $
        withFactory $ \env -> do
            correcting env molasses [description] `shouldReturn` Right ()
            journal <- recorded env
            [target | Edited target _ <- map (changeOp . jeOp) journal] `shouldBe` [factoryKey]
            described <- filter ((== "Sugar factory") . activityName) <$> activitiesOf env "authored"
            map activityDescription described `shouldBe` replicate 3 ["From the 2024 campaign."]

    it "records the bare identifier of a process of one product under its product, as before" $
        withWritableDb $ \env -> do
            correcting env (UUID.toText supplierActId) [SetAmount (SelectBiosphere co2Id) 3 FromCall KeepSpread] `shouldReturn` Right ()
            journal <- recorded env
            [target | Edited target _ <- map (changeOp . jeOp) journal] `shouldBe` [supplierPid]

    forM_
        [ ("an amount of one product", sugar, [moreMilk], ofSugar)
        , ("a price of one product", molasses, [priced "molasses" (Just (StatedAmount "EUR" 0.2))], ofMolasses)
        , ("a comment of one product", sugar, [SetComment milk (Just "page 9")], ofSugar)
        , ("a text sent with a line of one product", sugar, [description, moreMilk], ofSugar)
        , ("a formula", factoryKey, [SetFormula milk (Just "2 * 3")], noFormula)
        , ("a formula sent to one product", sugar, [SetFormula milk (Just "2 * 3")], noFormula)
        , ("a parameter taken away from one product", sugar, [RemoveParameter "yield"], noFormula)
        , ("a name", factoryKey, [SetText (ActivityName "Refinery")], final)
        , ("a place sent to one product", sugar, [SetText (ActivityLocation "DE")], final)
        , ("a line consuming one of its own products", factoryKey, [AddExchange AuthoredTechInput{atiProvider = sugar, atiAmount = 0.1, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing} FromCall], "a line consumes white sugar, which this process makes")
        , ("a line given one of its own products as its supplier", factoryKey, [SetSupplier milk molasses], "a line consumes molasses, which this process makes")
        , ("a price taken away from a process shared by price", factoryKey, [priced "molasses" Nothing], "molasses has no price")
        ]
        $ \(what, target, edits, why) ->
            it ("refuses " <> what <> ", and writes nothing") $
                withFactory $
                    \env -> refusedFor env (correcting env target edits) `shouldReturn` Left why

    it "refuses a mass taken away from a process shared by mass, and writes nothing" $
        withFactoryMaking (SharedByProperty DryMass ((\p -> p{apDryMass = Just (StatedAmount "kg" (apAmount p))}) . perKilogram <$> threeMade)) buildFixture $ \env ->
            refusedFor env (correcting env factoryKey [SetProperty DryMass (authoredProductUUID "molasses" "kg") Nothing])
                `shouldReturn` Left "molasses has no dry mass"

    it "answers 400 to an edit of the lines of one product" $
        withFactory $ \env -> do
            res <- edit env "authored" sugar noEdits{eerRemove = [milkSelector]}
            either errHTTPCode (const 200) res `shouldBe` 400
            void res `shouldSatisfy` refusedWith (T.unpack ofSugar)

    it "refuses the process and one of its products edited in one request" $
        withFactory $ \env -> do
            twice <- refusedFor env (first refusalMessage . void <$> editActivities (aeDbManager env) "authored" noOrigin nothingStated ((factoryKey, [moreMilk]) :| [(molasses, [description])]))
            twice `shouldBe` Left ("The activity " <> factoryKey <> " is named more than once; edit each activity once per request.")

    it "refuses to be replaced" $
        withFactory $ \env ->
            forM_ [factoryKey, sugar] $ \target ->
                forM_ [writtenFactory (oneProduct "white sugar" 1 "kg"), severalMade] $ \body ->
                    refusedFor env (first refusalMessage . void <$> writeActivities (aeDbManager env) "authored" noOrigin nothingStated (ReplaceActivity target) [body])
                        `shouldReturn` Left ("Sugar factory makes 3 products: edit " <> factoryKey <> ", its lines or its products, instead of replacing it.")
  where
    milkSelector :: ExchangeSelectorAPI
    milkSelector = ExchangeSelectorAPI{esKind = "input", esProvider = Just supplierPid, esFlow = Nothing, esLocation = Nothing}

-- | The bare identifier of the factory 'withFactory' writes.
factoryKey :: Text
factoryKey = UUID.toText (authoredActivityUUID "Sugar factory" "FR")

severalMade :: AuthoredActivity
severalMade = writtenFactory (SharedByProperty Price (perKilogram <$> threeMade))

-- | The writable database, with a factory of three products that uses milk.
withFactory :: (AppEnv -> IO ()) -> IO ()
withFactory = withFactoryIn buildFixture

withFactoryIn :: IO Database -> (AppEnv -> IO ()) -> IO ()
withFactoryIn = withFactoryMaking (SharedByProperty Price (perKilogram <$> threeMade))

withFactoryMaking :: AuthoredProducts -> IO Database -> (AppEnv -> IO ()) -> IO ()
withFactoryMaking products build act = withDb build uploadedConfig $ \env -> do
    let using =
            [ AuthoredTechInput{atiProvider = supplierPid, atiAmount = 6.67, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing}
            , AuthoredBio{abFlow = FlowById co2Id, abDirection = Emission, abAmount = 0.0679, abUnit = Nothing, abComment = Nothing, abSpread = Nothing}
            ]
    written <- writeActivities (aeDbManager env) "authored" noOrigin nothingStated CreateActivities [(writtenFactory products){aaExchanges = map (`AuthoredLine` FromCall) using}]
    either (fail . T.unpack . refusalMessage) (const (act env)) written

-- | The database, knowing water drawn from nowhere said and water drawn from a river.
riverFixture :: IO Database
riverFixture = knowing <$> buildFixture
  where
    knowing :: Database -> Database
    knowing db = db{dbBioFlows = M.union (M.fromList [(waterId, water waterId Nothing), (riverWaterId, water riverWaterId (Just "in river"))]) (dbBioFlows db)}

    water :: UUID -> Maybe Text -> BiosphereFlow
    water flowId place = co2Flow{bfId = flowId, bfName = "Water", bfCAS = CasAbsent, bfCompartment = Just (Compartment NaturalResource place)}

-- | A sugar factory whose heat comes from a boiler the database does not hold, beside one it holds.
otherwiseHeated :: IO Database
otherwiseHeated = either (fail . T.unpack) pure (kitchenOf Written{wrProcesses = M.mapKeys replaced neighbours, wrBlocks = M.singleton factoryId (sugarFactory (By Price)), wrRecipes = noRecipes})
  where
    replaced :: (UUID, UUID) -> (UUID, UUID)
    replaced key
        | key == (prActivity boiler, prProduct boiler) = (prActivity gasBoiler, prProduct gasBoiler)
        | otherwise = key

gasBoiler :: ProcessRef
gasBoiler = boiler{prActivity = mkUUID 110}

waterId, riverWaterId :: UUID
waterId = mkUUID 5
riverWaterId = mkUUID 6

productsGivenSpec :: Spec
productsGivenSpec = describe "giving a process other products" $ do
    let manager = aeDbManager
        sugarAlone = OneProduct (perKilogram sugarMade)
        byPrice = SharedByProperty Price (perKilogram <$> threeMade)
        withoutMolasses = SharedByProperty Price (perKilogram <$> AtLeastTwo sugarMade pulpMade [])
        given env target made = fmap erProducts . first refusalMessage <$> setProducts (manager env) "authored" noOrigin nothingStated target made
        writing env activity = writeActivities (manager env) "authored" noOrigin nothingStated CreateActivities [activity] >>= either (fail . T.unpack . refusalMessage) (const (pure ()))
        correcting env target edits = editActivities (manager env) "authored" noOrigin nothingStated (pure (target, edits)) >>= either (fail . T.unpack . refusalMessage) (const (pure ()))
        consuming name product' = (writtenFactory (oneProduct "candy" 1 "kg")){aaName = name, aaExchanges = [AuthoredLine AuthoredTechInput{atiProvider = processRefText (madeHere product'), atiAmount = 0.1, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing} FromCall]}
        journalOf env = do
            config <- maybe (fail "no authored database") pure . M.lookup "authored" =<< readTVarIO (dmAvailableDbs (manager env))
            home <- maybe (fail "no home") pure =<< editHome config
            readJournal home >>= either (fail . T.unpack) pure
        held env = getDatabase (manager env) "authored" >>= maybe (fail "no authored database") (pure . ldDatabase)
        refusedWithout env target made = do
            before <- held env
            written <- journalOf env
            told <- given env target made
            journalOf env `shouldReturn` written
            held env >>= sameProcesses before
            pure told

    it "answers the products in the order they are stated, records one line, and replays it" $
        withFactoryMaking sugarAlone buildFixture $ \env -> do
            given env writtenKey byPrice `shouldReturn` Right (map (processRefText . madeHere) ["white sugar", "molasses", "dried pulp"])
            journal <- journalOf env
            [pcProcess change | ProductsSet change <- map (changeOp . jeOp) journal] `shouldBe` [writtenKey]
            untouched <- buildFixture
            ctx <- authorContext (manager env) untouched
            replayed <- either (fail . T.unpack) pure (replayJournal ctx journal)
            held env >>= sameProcesses replayed
            told <- either (fail . showErr) pure =<< runHandler (runApp env (databaseHistoryHandler "authored"))
            [(dheSummary line, dheDetails line) | line <- drop 1 told]
                `shouldBe` [("Changed the products of \"Sugar factory\" (FR)", ["shared by price", "now makes molasses", "now makes dried pulp"])]

    it "takes the identifier of one of the products for the whole process" $
        withFactory $ \env ->
            given env (processRefText (madeHere "molasses")) sugarAlone `shouldReturn` Right [processRefText (madeHere "white sugar")]

    it "asks for the prices neither the change nor the process states, and takes nothing from the former shares" $
        withFactoryMaking (withoutPrices (byShares 70 20 10)) buildFixture $ \env ->
            refusedWithout env writtenKey (withoutPrices byPrice)
                `shouldReturn` Left "Sugar factory {FR}: white sugar has no price\nSugar factory {FR}: molasses has no price\nSugar factory {FR}: dried pulp has no price"

    it "refuses to take away a product others consume, each consumer named once" $
        withFactory $ \env -> do
            writing env (consuming "Candy" "molasses")
            refusedWithout env writtenKey withoutMolasses `shouldReturn` Left "Candy (FR) still consumes molasses: give it another supplier first."
            writing env (consuming "Distillery" "molasses"){aaProducts = SharedByProperty Price (perKilogram <$> AtLeastTwo sugarMade{apName = "rum"} pulpMade{apName = "vinasse"} [])}
            refusedWithout env writtenKey sugarAlone
                `shouldReturn` Left "Candy (FR) and Distillery (FR) still consume molasses: give them another supplier first."

    it "refuses to take away the treatment of a waste others hand to it" $
        withFactoryMaking (oneProduct "spent syrup" (-1) "kg") buildFixture $ \env -> do
            writing env (consuming "Candy" "spent syrup"){aaExchanges = [AuthoredLine AuthoredWasteOutput{awProvider = processRefText (madeHere "spent syrup"), awAmount = 0.1, awUnit = Nothing, awComment = Nothing, awSpread = Nothing} FromCall]}
            refusedWithout env writtenKey byPrice `shouldReturn` Left "Candy (FR) still consumes spent syrup: give it another supplier first."

    it "refuses to turn a product others consume into a waste it treats" $
        withFactory $ \env -> do
            writing env (consuming "Candy" "white sugar")
            refusedWithout env writtenKey (oneProduct "white sugar" (-1) "kg") `shouldReturn` Left "Candy (FR) still consumes white sugar: give it another supplier first."

    it "refuses a process one of whose lines consumes what it makes" $
        withFactoryMaking sugarAlone buildFixture $ \env -> do
            correcting env writtenKey [AddExchange AuthoredTechInput{atiProvider = processRefText (madeHere "white sugar"), atiAmount = 0.1, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing} FromCall]
            refusedWithout env writtenKey byPrice `shouldReturn` Left "a line consumes white sugar, which this process makes"

    it "tells a price that alone changes in the words of an edit of a price" $
        withFactory $ \env -> do
            let dearer p = if apName p == "molasses" then p{apPrice = Just (AuthoredPrice 200 "EUR" (Just "t"))} else p{apPrice = Nothing}
            void (given env writtenKey (mapProducts dearer byPrice))
            told <- either (fail . showErr) pure =<< runHandler (runApp env (databaseHistoryHandler "authored"))
            [(dheSummary line, dheDetails line) | line <- drop 1 told] `shouldBe` [("Changed the products of \"Sugar factory\" (FR)", ["Product \"molasses\": price set to 0.2 EUR"])]

    it "refuses one product given to a process of one product" $
        withFactoryMaking sugarAlone buildFixture $ \env ->
            refusedWithout env writtenKey (oneProduct "white sugar" 2 "kg") `shouldReturn` Left "Sugar factory makes one product, whose name, amount and unit are final."

    it "refuses a process read from a file" $
        withFactory $ \env ->
            refusedWithout env supplierPid byPrice `shouldReturn` Left "milk production comes from a file: only a process written here can be given other products."

    it "refuses one of two processes of the same name and place" $
        withFactoryMaking sugarAlone buildFixture $ \env -> do
            writing env (writtenFactory (oneProduct "molasses" 1 "kg"))
            refusedWithout env (processRefText (madeHere "white sugar")) byPrice
                `shouldReturn` Left "Sugar factory (FR) is written as 2 processes, each with its own lines: delete one before giving the other several products."

    forM_ [("a formula", SetFormula (SelectInput supplierPid) (Just "2 * 3")), ("a parameter", SetParameter "yield" Parameter{parameterDefinition = InputParameter 0.8 Nothing, parameterUnit = Nothing, parameterDescription = ""})] $ \(what, added) ->
        it ("refuses a process that has " <> what) $
            withFactoryMaking sugarAlone buildFixture $ \env -> do
                correcting env writtenKey [added]
                refusedWithout env writtenKey byPrice
                    `shouldReturn` Left "Sugar factory has formulas or parameters, which a process of several products does not take: remove them first."

    it "refuses what the products themselves lack" $
        withFactoryMaking sugarAlone buildFixture $ \env ->
            refusedWithout env writtenKey (byShares 70 20 5) `shouldReturn` Left "Sugar factory {FR}: the shares add up to 95.0 %; they must add up to 100 %"

    it "answers that a process the database does not hold is not there" $
        withFactory $ \env ->
            refusedWithout env (UUID.toText (mkUUID 999)) byPrice `shouldReturn` Left ("Not in this database: " <> UUID.toText (mkUUID 999))

    it "refuses the products the process already makes, shared as they are" $
        withFactory $ \env ->
            forM_ [byPrice, withoutPrices byPrice] $ \same ->
                refusedWithout env writtenKey same `shouldReturn` Left "There is nothing to change: the process already makes these products, shared this way."

    it "names the process in the lines recorded under a product taken away since" $
        withFactoryMaking sugarAlone buildFixture $ \env -> do
            correcting env (processRefText (madeHere "white sugar")) [SetAmount (SelectInput supplierPid) 6.8 FromCall KeepSpread]
            void (either (fail . T.unpack) pure =<< given env writtenKey (SharedByProperty Price (perKilogram <$> AtLeastTwo molassesMade pulpMade [])))
            told <- either (fail . showErr) pure =<< runHandler (runApp env (databaseHistoryHandler "authored"))
            [(dheSummary line, dheDetails line) | line <- drop 1 told]
                `shouldBe` [ ("Edited \"Sugar factory\" (FR), " <> processRefText (madeHere "white sugar"), ["Input from \"milk production\" (FR): amount from 6.67 set to 6.8"])
                           , ("Changed the products of \"Sugar factory\" (FR)", ["shared by price", "now makes molasses", "now makes dried pulp", "no longer makes white sugar"])
                           ]

-- | Asked and answered as a client does it, so that what does not read is refused as it is there.
overHttpSpec :: Spec
overHttpSpec = describe "a process of several products over HTTP" $ do
    let byName = map (processRefText . madeHere)
        three = byName ["white sugar", "molasses", "dried pulp"]
        sold amount = object ["amount" .= (amount :: Double), "unit" .= ("EUR" :: Text), "per" .= ("kg" :: Text)]
        made name amount more = object (["name" .= (name :: Text), "amount" .= (amount :: Double), "unit" .= ("kg" :: Text)] <> more)
        sugar = made "white sugar" 1 ["price" .= sold 0.595]
        molasses = made "molasses" 0.253 ["price" .= sold 0.182]
        pulp = made "dried pulp" 0.373 ["price" .= sold 0.136]
        sharing products key = ["products" .= (products :: [Value]), "sharedBy" .= (key :: Text)]
        alone = ["productName" .= ("white sugar" :: Text), "productAmount" .= (1 :: Double), "productUnit" .= ("kg" :: Text)]
        milk = ["inputs" .= [object ["provider" .= supplierPid, "amount" .= (6.67 :: Double)]]]
        factory lines' makes = object (["name" .= ("Sugar factory" :: Text), "location" .= ("FR" :: Text), "description" .= ([] :: [Text]), "biosphere" .= ([] :: [Value]), "wasteOutputs" .= ([] :: [Value])] <> lines' <> makes)
        sugarFactoryMaking = factory milk
        batch activities = object ["activities" .= (activities :: [Value])]
        creating env activities = sent env "POST" ["authored", "activities"] (batch activities)
        editing env processId change = sent env "POST" ["authored", "activity", processId, "exchanges"] (object change)
        setProducts' makes = ["setProducts" .= object makes]
        recorded env = do
            config <- maybe (fail "no authored database") pure . M.lookup "authored" =<< readTVarIO (dmAvailableDbs (aeDbManager env))
            home <- maybe (fail "no home") pure =<< editHome config
            map (changeOp . jeOp) <$> (readJournal home >>= either (fail . T.unpack) pure)

    it "writes a process of three products, and names the three and the whole" $
        withWritableDb $ \env -> do
            (status, answer) <- creating env [toJSON cheese, sugarFactoryMaking (sharing [sugar, molasses, pulp] "price")]
            (status, decode answer)
                `shouldBe` (200, Just (object ["written" .= (keyOf cheese : three), "transient" .= False, "warnings" .= ([] :: [Text]), "wholeProcesses" .= [object ["processId" .= writtenKey, "products" .= three]]]))
            shown <- answered env (getActivityInfo "authored" writtenKey)
            (wpaSharedBy <$> pfaWholeProcess (piActivity shown)) `shouldBe` Just (By Price)

    it "reads the price, the masses and the share of each product" $
        withWritableDb $ \env -> do
            let weighed name amount share = made name amount ["price" .= sold 0.5, "wetMass" .= object ["amount" .= (1.1 :: Double), "unit" .= ("kg" :: Text)], "dryMass" .= object ["amount" .= (0.9 :: Double), "unit" .= ("kg" :: Text)], "share" .= (share :: Double)]
                stated name amount = AuthoredProduct{apName = name, apAmount = amount, apUnit = "kg", apPrice = Just (AuthoredPrice 0.5 "EUR" (Just "kg")), apWetMass = Just (StatedAmount "kg" 1.1), apDryMass = Just (StatedAmount "kg" 0.9)}
            (status, _) <- creating env [sugarFactoryMaking (sharing [weighed "white sugar" 1 70, weighed "molasses" 0.253 30] "shares")]
            status `shouldBe` 200
            ops <- recorded env
            [aaProducts (cdActivity process) | Created processes <- ops, process <- processes]
                `shouldBe` [SharedByShares (AtLeastTwo (SharedProduct (stated "white sugar" 1) 70) (SharedProduct (stated "molasses" 0.253) 30) [])]

    it "answers a process of one product as before" $
        withWritableDb $ \env -> do
            (status, answer) <- creating env [sugarFactoryMaking alone]
            (status, decode answer)
                `shouldBe` (200, Just (object ["written" .= byName ["white sugar"], "transient" .= False, "warnings" .= ([] :: [Text]), "wholeProcesses" .= ([] :: [Value])]))

    it "reads and writes the request of a process of one product as before" $ do
        let body = "{\"name\":\"a\",\"location\":\"FR\",\"description\":[],\"productName\":\"p\",\"productAmount\":1,\"productUnit\":\"kg\",\"inputs\":[],\"biosphere\":[],\"wasteOutputs\":[]}"
            unstated = KM.fromList [(field, Null) | field <- ["documentation", "classifications", "dates", "edition", "qualityRating"]]
        (toJSON <$> (decode body :: Maybe ActivityInput)) `shouldBe` (Object . (<> unstated) <$> decode body)

    it "takes one product stated in products, and a field left null as one left out" $
        forM_ [["products" .= [sugar]], ["products" .= [sugar], "sharedBy" .= Null, "productName" .= Null, "productAmount" .= Null, "productUnit" .= Null], alone <> ["products" .= Null, "sharedBy" .= Null]] $ \makes ->
            withWritableDb $ \env -> do
                (status, answer) <- creating env [sugarFactoryMaking makes]
                (status, KM.lookup "written" =<< decode answer) `shouldBe` (200, Just (toJSON (byName ["white sugar"])))

    it "says of a process whether it was written here, since one of a file takes no other products" $
        withFactory $ \env -> do
            said <- mapM (fmap (pfaWrittenHere . piActivity) . answered env . getActivityInfo "authored") (supplierPid : writtenKey : three)
            said `shouldBe` (False : map (const True) (writtenKey : three))

    it "changes the key with setProducts" $
        withFactory $ \env -> do
            let dried name amount mass = made name amount ["dryMass" .= object ["amount" .= (mass :: Double), "unit" .= ("kg" :: Text)]]
                nothing = [field .= ([] :: [Value]) | field <- ["removed", "amountsSet", "textsSet", "formulasSet", "pricesSet", "dryMassesSet", "wetMassesSet", "suppliersSet", "commentsSet", "parametersSet", "parametersRemoved", "restated", "warnings"]]
            (status, answer) <- editing env writtenKey (("note" .= ("Prices move too much" :: Text)) : setProducts' (sharing [dried "white sugar" 1 0.99, dried "molasses" 0.253 0.18, dried "dried pulp" 0.373 0.33] "dry mass"))
            (status, decode answer) `shouldBe` (200, Just (object (["products" .= three, "added" .= (0 :: Int), "transient" .= False] <> nothing)))
            shown <- answered env (getActivityInfo "authored" writtenKey)
            (wpaSharedBy <$> pfaWholeProcess (piActivity shown)) `shouldBe` Just (By DryMass)
            history <- answered env (databaseHistoryHandler "authored")
            map dheNote (drop 1 history) `shouldBe` [Just "Prices move too much"]

    it "names no product in the answer to an edit of lines" $
        withFactory $ \env -> do
            (status, answer) <- editing env writtenKey ["setAmounts" .= [object ["select" .= object ["kind" .= ("input" :: Text), "provider" .= supplierPid], "amount" .= (6.8 :: Double)]]]
            (status, KM.lookup "products" =<< decode answer) `shouldBe` (200, Just (toJSON ([] :: [Text])))

    it "creates a database holding a process of three products" $
        withWritableDb $ \env -> do
            (status, answer) <- sent env "POST" ["mill", "create"] (object ["depends" .= ([] :: [Text]), "write" .= batch [factory ["inputs" .= ([] :: [Value])] (sharing [sugar, molasses, pulp] "price")]])
            status `shouldBe` 200
            (KM.lookup "write" =<< decode answer)
                `shouldBe` Just (object ["written" .= three, "transient" .= False, "warnings" .= ([] :: [Text]), "wholeProcesses" .= [object ["processId" .= writtenKey, "products" .= three]]])

    it "refuses a price or a mass set per something else, or beside its object, and writes nothing" $
        withFactory $ \env -> do
            let perTonne unit = ["amount" .= (600 :: Double), "unit" .= (unit :: Text), "per" .= ("t" :: Text)]
                ofSugar value = [object (("product" .= UUID.toText (authoredProductUUID "white sugar" "kg")) : value)]
                misread =
                    [ ("setPrices" .= ofSugar ["price" .= object (perTonne "EUR")], "setPrices[0].price: a price set here is for one unit of the product, as its line counts it: to give a price per another unit, edit this process alone, with setProducts")
                    , ("setDryMasses" .= ofSugar ["dryMass" .= object (perTonne "kg")], "setDryMasses[0].dryMass: a dry mass set here is for one unit of the product, as its line counts it")
                    , ("setWetMasses" .= ofSugar ["wetMass" .= object (perTonne "kg")], "setWetMasses[0].wetMass: a wet mass set here is for one unit of the product, as its line counts it")
                    , ("setPrices" .= ofSugar ["price" .= object ["amount" .= (600 :: Double), "unit" .= ("EUR" :: Text), "currency" .= ("EUR" :: Text)]], "setPrices[0].price: parsing Types.StatedAmount(StatedAmount) failed, unknown fields: [\"currency\"]")
                    , ("setPrices" .= ofSugar ["amount" .= (600 :: Double), "unit" .= ("EUR" :: Text)], "setPrices[0]: parsing API.Types.Authoring.SetPriceAPI(SetPriceAPI) failed, unknown fields: [\"amount\",\"unit\"]")
                    , ("setDryMasses" .= ofSugar ["dry_mass" .= object []], "setDryMasses[0]: parsing API.Types.Authoring.SetDryMassAPI(SetDryMassAPI) failed, unknown fields: [\"dry_mass\"]")
                    , ("setWetMasses" .= ofSugar ["wet_mass" .= object []], "setWetMasses[0]: parsing API.Types.Authoring.SetWetMassAPI(SetWetMassAPI) failed, unknown fields: [\"wet_mass\"]")
                    ]
            before <- recorded env
            forM_ misread $ \(change, told) -> do
                one <- editing env writtenKey [change]
                second bodyText one `shouldBe` (400, "Error in $." <> told)
                several <- sent env "POST" ["authored", "activities", "exchanges"] (object ["edits" .= [object ["processId" .= writtenKey, change]]])
                second bodyText several `shouldBe` (400, "Error in $.edits[0]." <> told)
            recorded env `shouldReturn` before

    it "is deleted by the bare identifier of the whole, once when one of its products is named beside it" $
        withFactory $ \env -> do
            let deleting ids more = second decode <$> sent env "POST" ["authored", "delete"] (object (["classifications" .= none, "keep" .= none, "extra" .= none, "spare" .= False, "ids" .= (ids :: [Text])] <> more))
                none = [] :: [Text]
                counted = fmap (KM.lookup "deleted" =<<)
            counted <$> deleting [writtenKey] ["dryRun" .= True] `shouldReturn` (200, Just (toJSON (3 :: Int)))
            counted <$> deleting (writtenKey : take 1 three) [] `shouldReturn` (200, Just (toJSON (3 :: Int)))
            ops <- recorded env
            [targets | Deleted targets <- ops] `shouldSatisfy` \case
                [targets] -> sort targets == sort three
                _ -> False

    let noProduct = "no product is given: state productName, productAmount and productUnit, or products"
        bothForms = "products is given beside productName, productAmount or productUnit: state one form or the other"
        bare name = made name 1 []
        perTonne = object ["amount" .= (750 :: Double), "unit" .= ("kg" :: Text), "per" .= ("t" :: Text)]
        refusals =
            [ ("neither one product nor several", [], "Error in $.activities[0]: " <> noProduct)
            , ("what it is shared by, and no product", ["sharedBy" .= ("price" :: Text)], "Error in $.activities[0]: " <> noProduct)
            , ("one product and several", alone <> sharing [sugar, molasses] "price", "Error in $.activities[0]: " <> bothForms)
            , ("one field of the product alone and several", ["productUnit" .= ("kg" :: Text)] <> sharing [sugar, molasses] "price", "Error in $.activities[0]: " <> bothForms)
            , ("a product alone without its amount", ["productName" .= ("white sugar" :: Text), "productUnit" .= ("kg" :: Text)], "Error in $.activities[0]: key \"productAmount\" not found")
            , ("no product at all", ["products" .= ([] :: [Value])], "Sugar factory {FR}: a process makes at least one product")
            , ("two products with nothing to share it by", ["products" .= [sugar, molasses]], "Sugar factory {FR}: say how the process is shared between its products: price, wet mass, dry mass or shares")
            , ("one product shared", sharing [sugar] "price", "Sugar factory {FR}: sharedBy is for two products or more")
            , ("one product shared, stated by its three fields", ("sharedBy" .= ("price" :: Text)) : alone, "Sugar factory {FR}: sharedBy is for two products or more")
            , ("a share under another key", sharing [sugar, made "molasses" 0.253 ["share" .= (20 :: Double)]] "price", "Sugar factory {FR}: molasses has a share, which counts only when the process is shared by shares")
            , ("every share under another key", sharing [made "white sugar" 1 ["share" .= (80 :: Double)], made "molasses" 0.253 ["share" .= (20 :: Double)]] "price", "Sugar factory {FR}: white sugar has a share, which counts only when the process is shared by shares\nSugar factory {FR}: molasses has a share, which counts only when the process is shared by shares")
            , ("every share missing", sharing [bare "white sugar", made "molasses" 1 ["share" .= (20 :: Double)], bare "dried pulp"] "shares", "Sugar factory {FR}: white sugar has no share\nSugar factory {FR}: dried pulp has no share")
            , ("every price missing", sharing [bare "white sugar", molasses, bare "dried pulp"] "price", "Sugar factory {FR}: white sugar has no price\nSugar factory {FR}: dried pulp has no price")
            , ("a product with no name", sharing [sugar, made " " 0 ["price" .= sold 0.182]] "price", "Sugar factory {FR}: the name of product 2 is empty\nSugar factory {FR}: the amount of product 2 is 0.0; it must be above 0")
            , ("an amount that is no number", sharing [sugar, object ["name" .= ("molasses" :: Text), "amount" .= ("much" :: Text), "unit" .= ("kg" :: Text)]] "price", "Error in $.activities[0].products[1].amount: ")
            , ("a price with no unit", sharing [sugar, made "molasses" 0.253 ["price" .= object ["amount" .= (0.182 :: Double)]]] "price", "Error in $.activities[0].products[1].price: ")
            , ("a mass under a name nobody reads", sharing [sugar, made "molasses" 0.253 ["mass" .= object ["amount" .= (1 :: Double), "unit" .= ("kg" :: Text)]]] "price", "Error in $.activities[0].products[1]: ")
            , ("a dry mass per something else than the unit of its product", sharing [sugar, made "molasses" 0.253 ["price" .= sold 0.182, "dryMass" .= perTonne]] "price", "Error in $.activities[0].products[1].dryMass: ")
            , ("a wet mass per something else than the unit of its product", sharing [sugar, made "molasses" 0.253 ["price" .= sold 0.182, "wetMass" .= perTonne]] "price", "Error in $.activities[0].products[1].wetMass: ")
            , ("a key nobody knows", sharing [sugar, molasses] "energy", "Error in $.activities[0].sharedBy: ")
            ]
    forM_ refusals $ \(what, makes, told) ->
        it ("refuses " <> what) $
            withWritableDb $ \env -> do
                (status, answer) <- creating env [sugarFactoryMaking makes]
                (status, T.take (T.length told) (bodyText answer)) `shouldBe` (400, told)
                recorded env `shouldReturn` []

    it "refuses setProducts beside any other change, and in an edit of several processes" $
        withFactory $ \env -> do
            let given = setProducts' (sharing [sugar, molasses] "price")
                select = object ["kind" .= ("input" :: Text), "provider" .= supplierPid]
                entry = [object ["name" .= ("Technology" :: Text), "value" .= ("Pressed." :: Text)]]
                property field = [object ["product" .= UUID.toText (authoredProductUUID "molasses" "kg"), field .= object ["amount" .= (1 :: Double), "unit" .= ("kg" :: Text)]]]
                others =
                    [ "remove" .= [select]
                    , "setAmounts" .= [object ["select" .= select, "amount" .= (1 :: Double)]]
                    , "addInputs" .= [object ["provider" .= supplierPid, "amount" .= (1 :: Double)]]
                    , "addBiosphere" .= [object ["flow" .= co2Id, "direction" .= ("emission" :: Text), "amount" .= (1 :: Double)]]
                    , "addWasteOutputs" .= [object ["provider" .= supplierPid, "amount" .= (1 :: Double)]]
                    , "setName" .= ("Refinery" :: Text)
                    , "setLocation" .= ("DE" :: Text)
                    , "setDescription" .= ([] :: [Text])
                    , "setDocumentation" .= entry
                    , "setClassifications" .= entry
                    , "setDates" .= entry
                    , "setEdition" .= entry
                    , "setQualityRating" .= entry
                    , "setParameters" .= [object ["name" .= ("yield" :: Text), "value" .= (1 :: Double)]]
                    , "setFormulas" .= [object ["select" .= select, "formula" .= ("2 * 3" :: Text)]]
                    , "setPrices" .= property "price"
                    , "setDryMasses" .= property "dryMass"
                    , "setWetMasses" .= property "wetMass"
                    , "setSuppliers" .= [object ["select" .= select, "provider" .= supplierPid]]
                    , "setComments" .= [object ["select" .= select, "comment" .= ("page 9" :: Text)]]
                    , "removeParameters" .= ["yield" :: Text]
                    ]
            before <- recorded env
            forM_ others $ \other -> do
                (status, answer) <- editing env writtenKey (other : given)
                (fst other, status, bodyText answer) `shouldBe` (fst other, 400, "setProducts goes alone")
            (status, answer) <- sent env "POST" ["authored", "activities", "exchanges"] (object ["edits" .= [object (("processId" .= writtenKey) : given)]])
            (status, bodyText answer) `shouldBe` (400, writtenKey <> ": setProducts goes alone")
            recorded env `shouldReturn` before

    it "refuses setProducts in the words of a creation, and of the process it is sent to" $
        withFactory $ \env -> do
            let giving target makes = second bodyText <$> editing env target (setProducts' makes)
            giving writtenKey ["products" .= [sugar, molasses]]
                `shouldReturn` (400, "say how the process is shared between its products: price, wet mass, dry mass or shares")
            giving writtenKey (sharing [bare "white sugar", bare "molasses"] "shares")
                `shouldReturn` (400, "white sugar has no share\nmolasses has no share")
            giving writtenKey ["sharedBy" .= ("price" :: Text)]
                >>= (`shouldBe` (400, "Error in $.setProducts: ")) . second (T.take 24)
            giving "nowhere" (sharing [sugar, molasses] "price") `shouldReturn` (404, "Not in this database: nowhere")

    it "refuses to replace a product of a whole process, or a process by one of several products" $
        withFactory $ \env -> do
            let putting target makes = second bodyText <$> sent env "PUT" ["authored", "activity", target] (sugarFactoryMaking makes)
            forM_ [writtenKey, processRefText (madeHere "molasses")] $ \target ->
                putting target alone `shouldReturn` (400, "Sugar factory makes 3 products: edit " <> writtenKey <> ", its lines or its products, instead of replacing it.")
            putting supplierPid (sharing [sugar, molasses] "price")
                `shouldReturn` (400, "A process is replaced by one of the same single product: change its products by an edit.")

    it "says in the published spec the two forms, the four words, and that setProducts goes alone" $ do
        let described name = toJSON <$> volcaOpenApi ^. OA.components . OA.schemas . at name
            under keys value = foldM (\found key -> case found of Object fields -> KM.lookup key fields; _ -> Nothing) value (keys :: [Key])
            input = described "ActivityInput"
        (under ["properties", "sharedBy", "enum"] =<< input) `shouldBe` Just (toJSON (["price", "wet mass", "dry mass", "shares"] :: [Text]))
        forM_ ["productName", "productAmount", "productUnit", "products", "sharedBy"] $ \field ->
            (field, under ["properties", field, "description"] =<< input) `shouldSatisfy` \case
                (_, Just (String text)) -> "products" `T.isInfixOf` text
                _ -> False
        (under ["required"] =<< input) `shouldBe` Just (toJSON (["name", "location", "description", "inputs", "biosphere", "wasteOutputs"] :: [Text]))
        (under ["properties", "makes"] =<< input) `shouldBe` Nothing
        (under ["properties", "setProducts"] =<< described "ExchangeEditRequest") `shouldSatisfy` isJust
        (under ["description"] =<< described "ProductsInput") `shouldSatisfy` \case
            Just (String text) -> "alone" `T.isInfixOf` text
            _ -> False
        (under ["properties", "setProducts"] =<< described "ActivityEditAPI") `shouldBe` Nothing

    it "says in the published spec what a share and a mass count, what an edit keeps of a product, and the four words where they are read" $ do
        let published name = volcaOpenApi ^. OA.components . OA.schemas . at name
            said name = fold ((^. OA.description) =<< published name)
            fourWords name = [read' | Just whole <- [published name], Just (Inline field) <- [whole ^. OA.properties . at "sharedBy"], Just read' <- [field ^. OA.enum_]]
        forM_ ["share is a percentage", "wetMass and dryMass are those of one unit of the product"] $ \text ->
            said "ProductInput" `shouldSatisfy` T.isInfixOf text
        forM_ ["A price or a mass left out of a product already made stays as it was", "a product left out is no longer made"] $ \text ->
            said "ProductsInput" `shouldSatisfy` T.isInfixOf text
        published "BlockKey" `shouldBe` Nothing
        forM_ ["ProductsInput", "WholeProcessAPI"] $ \name ->
            fourWords name `shouldBe` [["price", "wet mass", "dry mass", "shares"]]
  where
    bodyText :: BSL.ByteString -> Text
    bodyText = T.decodeUtf8 . BSL.toStrict

-- | The status and the body the engine answers a request to this address under @db@, sent without a network.
sent :: AppEnv -> HTTP.Method -> [Text] -> Value -> IO (Int, BSL.ByteString)
sent env verb address = sentAsking env verb address []

-- | The same, with the parameters after the question mark.
sentAsking :: AppEnv -> HTTP.Method -> [Text] -> HTTP.QueryText -> Value -> IO (Int, BSL.ByteString)
sentAsking env verb address asked body = do
    unread <- newIORef (BSL.toStrict (encode body))
    answer <- newIORef Nothing
    let request = defaultRequest{requestMethod = verb, pathInfo = ["api", "v1", "db"] <> address, queryString = HTTP.queryTextToQuery asked, requestHeaders = [("Content-Type", "application/json")]}
    _ <- serve lcaAPI (lcaServer env) (setRequestBodyChunks (atomicModifyIORef' unread ("",)) request) $ \response ->
        ResponseReceived <$ writeIORef answer (Just response)
    readIORef answer >>= \case
        Just (ResponseBuilder status _ said) -> pure (HTTP.statusCode status, toLazyByteString said)
        _ -> fail "the engine answered with no plain body"

documentingSpec :: Spec
documentingSpec = describe "documenting the changes made to a database" $ do
    let setCo2 amount note = noEdits{eerSetAmounts = [SetAmountAPI{saSelect = bioSelector co2Id, saAmount = amount, saSpread = Nothing, saRemoveSpread = Nothing}], eerNote = note}
        history env = fmap (map (\h -> (dheNote h, dheDetails h))) <$> runHandler (runApp env (databaseHistoryHandler "authored"))
        modification env = do
            configs <- readTVarIO (dmAvailableDbs (aeDbManager env))
            maybe (fail "no authored database") (databaseModification configs) (M.lookup "authored" configs)
        export env metadata = traverse drained =<< runHandler (runApp env (exportDatabaseHandler "authored" (DatabaseExportRequest "ecospold2" metadata Nothing Nothing Nothing Nothing)))
        packageAsking original names env = do
            -- The database is made in memory: this stands for the file it was uploaded with.
            configs <- readTVarIO (dmAvailableDbs (aeDbManager env))
            forM_ (M.lookup "authored" configs) $ \config -> writeFile (dcPath config </> "authored.spold") "<ecoSpold/>"
            traverse drained =<< runHandler (runApp env (packageDatabaseHandler "authored" original names))
        package = packageAsking False []

    it "keeps each change's reason and the amounts it replaced" $
        withWritableDb $ \env -> do
            void (edit env "authored" supplierPid (setCo2 3 (Just "Measured on site")))
            void (edit env "authored" supplierPid (setCo2 4 (Just "   ")))
            history env
                `shouldReturn` Right
                    [ (Just "Measured on site", ["Flow \"Carbon dioxide\": amount from 1.2 set to 3.0"])
                    , (Nothing, ["Flow \"Carbon dioxide\": amount from 3.0 set to 4.0"])
                    ]

    it "signs each change with the account the server in front named, and leaves it unsigned otherwise" $
        withWritableDb $ \env -> do
            let signed = env{aeAuthor = Just (Author "acc-1" "ana")}
            void (edit signed "authored" supplierPid (setCo2 3 (Just "Measured on site")))
            void (edit env "authored" supplierPid (setCo2 4 Nothing))
            fmap (map dheBy) <$> runHandler (runApp env (databaseHistoryHandler "authored"))
                `shouldReturn` Right [Just "ana", Nothing]

    describe "the comment of a line" $ do
        let milk = object ["kind" .= ("input" :: Text), "provider" .= supplierPid]
            carbonDioxide = object ["kind" .= ("biosphere" :: Text), "flow" .= co2Id]
            commenting select comment = requestOf (object ["setComments" .= [object ["select" .= select, "comment" .= (comment :: Text)]]])
            requestOf = either fail pure . eitherDecode . encode
            commentsShown env dbName processId = do
                shown <- answered env (getActivityInfo dbName processId)
                pure [exchangeComment (ewuExchange line) | line <- pfaExchanges (piActivity shown)]

        it "is written on a line already there, counted, shown when the process is read again, and told in the history" $
            withWritableDb $ \env -> do
                void (create env "authored" [cheese])
                res <- edit env "authored" (keyOf cheese) =<< commenting milk "page 9"
                either (expectationFailure . showErr) ((`shouldBe` [1]) . eepCommentsSet) res
                commentsShown env "authored" (keyOf cheese) `shouldReturn` [Nothing, Just "page 9"]
                lastDetails <- fmap (map snd . drop 1) <$> history env
                lastDetails `shouldBe` Right [["Input from \"milk production\" (FR): comment set to \"page 9\""]]

        it "is taken away by a comment left out, null or blank, the history saying so" $ do
            let taken = map (fmap scmComment . eerSetComments) . toList . (decode :: BSL.ByteString -> Maybe ExchangeEditRequest)
            taken "{\"setComments\":[{\"select\":{\"kind\":\"input\",\"provider\":\"a_b\"}},{\"select\":{\"kind\":\"input\",\"provider\":\"a_b\"},\"comment\":null}]}" `shouldBe` [[Nothing, Nothing]]
            withWritableDb $ \env -> do
                void (edit env "authored" supplierPid =<< commenting carbonDioxide "   ")
                history env `shouldReturn` Right [(Nothing, ["Flow \"Carbon dioxide\": comment removed"])]

        it "is written on a line the same edit moves to another supplier, named by the one it had, as an amount is" $
            withWritableDb $ \env -> do
                let butter = cheese{aiName = "butter, at dairy"}
                void (create env "authored" [cheese, butter])
                moving <-
                    requestOf $
                        object
                            [ "setAmounts" .= [object ["select" .= milk, "amount" .= (4 :: Double)]]
                            , "setComments" .= [object ["select" .= milk, "comment" .= ("page 9" :: Text)]]
                            , "setSuppliers" .= [object ["select" .= milk, "provider" .= keyOf butter]]
                            ]
                res <- edit env "authored" (keyOf cheese) moving
                either (expectationFailure . showErr) ((`shouldBe` [1]) . eepCommentsSet) res
                commentsShown env "authored" (keyOf cheese) `shouldReturn` [Nothing, Just "page 9"]

        it "leaves a process typed in scoring as the same process loaded from a file, its comments kept" $
            withWritableDb $ \env -> do
                let typedIn = cheese{aiBiosphere = [emission{beFlow = Just (UUID.toText co2Id), beCompartment = Nothing, beUnit = Nothing}, emission{beName = Just "Methane"}]}
                    manager = aeDbManager env
                    scores dbName = map lrScore . lbrResults <$> answered env (activityLCIABatchH dbName (keyOf typedIn) (CollectionName "two") (PanelAsk Nothing IncludeLongTerm WithoutLines Nothing))
                atomically $ modifyTVar' (dmLoadedMethods manager) (M.insert "two" twoCategories)
                void (create env "authored" [typedIn])
                void (edit env "authored" (keyOf typedIn) =<< commenting milk "page 9")
                void (edit env "authored" (keyOf typedIn) =<< commenting carbonDioxide "measured on site")
                exported <- either (fail . showErr) (pure . getResponse) =<< export env Nothing
                withSystemTempDirectory "loaded-again" $ \dir -> do
                    BSL.writeFile (dir </> "export.zip") exported
                    createDirectory (dir </> "files")
                    extractArchiveFile (dir </> "export.zip") (dir </> "files") `shouldReturn` Right ()
                    addDatabase manager (uploadedConfig "again" (dir </> "files"))
                    loadDatabase manager "again" >>= either (fail . T.unpack) (const (pure ()))
                    typedScores <- scores "authored"
                    loadedScores <- scores "again"
                    length typedScores `shouldBe` 2
                    typedScores `shouldSatisfy` all (> 0)
                    and (zipWith (\a b -> abs (a - b) <= 1e-9 * abs a) typedScores loadedScores) `shouldBe` True
                    length loadedScores `shouldBe` 2
                    typedComments <- commentsShown env "authored" (keyOf typedIn)
                    typedComments `shouldMatchList` [Nothing, Just "page 9", Just "measured on site", Nothing]
                    commentsShown env "again" (keyOf typedIn) >>= (`shouldMatchList` typedComments)

    describe "what a change came through and where its figures come from" $ do
        let camplone = either (const Nothing) Just (sourceFrom "Camplone 2025" (Just 7) (Just "63 kg N/ha"))
            cited = object ["document" .= ("Camplone 2025" :: Text), "page" .= (7 :: Int), "passage" .= ("63 kg N/ha" :: Text)]
            recorded env = fmap (map (\h -> (dheVia h, dheSource h))) <$> runHandler (runApp env (databaseHistoryHandler "authored"))
            setAmounts = toJSON [SetAmountAPI{saSelect = bioSelector co2Id, saAmount = 3, saSpread = Nothing, saRemoveSpread = Nothing}]
            call env name args = callTool anonymous (aeDbManager env) [] Nothing Nothing noRequestId name (KM.fromList (("database", String "authored") : args))
            mcpEdit env args = call env "edit_exchanges" ([("process_id", String supplierPid), ("set_amounts", setAmounts)] <> args)
            refused = isInfixOf "\"isError\":true"
            reply = BSL.unpack . encode

        it "records a change made over HTTP as such, with its source" $
            withWritableDb $ \env -> do
                void (edit env "authored" supplierPid (setCo2 3 Nothing){eerSource = camplone})
                recorded env `shouldReturn` Right [(Just "http", camplone)]

        it "records a change made by a tool call as such, with its source" $
            withWritableDb $ \env -> do
                resp <- mcpEdit env [("source", cited)]
                reply resp `shouldNotSatisfy` refused
                recorded env `shouldReturn` Right [(Just "mcp", camplone)]

        it "refuses a tool call whose source cannot be kept, and writes nothing" $
            withWritableDb $ \env -> do
                let attempts =
                        [ (object ["document" .= ("  " :: Text)], "document")
                        , (object ["document" .= ("d" :: Text), "page" .= (0 :: Int)], "page")
                        , (object ["document" .= ("d" :: Text), "pages" .= (7 :: Int)], "pages")
                        ]
                forM_ attempts $ \(source, named) -> do
                    resp <- mcpEdit env [("source", source)]
                    reply resp `shouldSatisfy` refused
                    reply resp `shouldContain` named
                recorded env `shouldReturn` Right []

        it "refuses a source given on one edit of several, and writes nothing" $
            withWritableDb $ \env -> do
                resp <- call env "edit_activities" [("edits", toJSON [object ["process_id" .= supplierPid, "set_amounts" .= setAmounts, "source" .= cited]])]
                reply resp `shouldSatisfy` refused
                reply resp `shouldContain` "a source is given once"
                recorded env `shouldReturn` Right []

    it "prices a product, keeping the price on the activity and the change in the history" $
        withWritableDb $ \env -> do
            let milkPrice = StatedAmount "EUR2005" 0.42
                setPrice = SetPriceAPI{sprProduct = UUID.toText supplierProdId, sprPrice = Just milkPrice}
            res <- edit env "authored" supplierPid noEdits{eerSetPrices = [setPrice], eerNote = Just "Farm-gate price"}
            fmap eepPricesSet res `shouldSatisfy` either (const False) (== [1])
            activities <- activitiesOf env "authored"
            [epPrice (techProperties ex) | act <- activities, ex@TechnosphereExchange{techRole = ReferenceProduct} <- exchanges act]
                `shouldBe` [Just (StatedPrice milkPrice)]
            history env `shouldReturn` Right [(Just "Farm-gate price", ["Product \"milk\": price set to 0.42 EUR2005"])]

    it "reads a price as the document states it" $
        fmap (map (\sp -> (sprProduct sp, sprPrice sp)) . eerSetPrices) (decode "{\"setPrices\":[{\"product\":\"p-1\",\"price\":{\"amount\":0.42,\"unit\":\"EUR2005\"}},{\"product\":\"p-2\",\"price\":null}]}")
            `shouldBe` Just [("p-1", Just (StatedAmount "EUR2005" 0.42)), ("p-2", Nothing)]

    it "states a product's dry mass, keeping it on the activity and the change in the history" $
        withWritableDb $ \env -> do
            let milkDryMass = StatedAmount "kg" 0.13
                setDryMass = SetDryMassAPI{sdmProduct = UUID.toText supplierProdId, sdmDryMass = Just milkDryMass}
            res <- edit env "authored" supplierPid noEdits{eerSetDryMasses = [setDryMass], eerNote = Just "13 % dry matter"}
            fmap eepDryMassesSet res `shouldSatisfy` either (const False) (== [1])
            activities <- activitiesOf env "authored"
            [epDryMass (techProperties ex) | act <- activities, ex@TechnosphereExchange{techRole = ReferenceProduct} <- exchanges act]
                `shouldBe` [Just milkDryMass]
            history env `shouldReturn` Right [(Just "13 % dry matter", ["Product \"milk\": dry mass set to 0.13 kg"])]

    it "reads a supplier change as the document states it" $
        fmap (map (\ss -> (esKind (ssSelect ss), esProvider (ssSelect ss), ssProvider ss)) . eerSetSuppliers) (decode "{\"setSuppliers\":[{\"select\":{\"kind\":\"input\",\"provider\":\"a_b\"},\"provider\":\"c_d\"}]}")
            `shouldBe` Just [("input", Just "a_b", "c_d")]

    it "reads a dry mass as the document states it" $
        fmap (map (\sd -> (sdmProduct sd, sdmDryMass sd)) . eerSetDryMasses) (decode "{\"setDryMasses\":[{\"product\":\"p-1\",\"dryMass\":{\"amount\":0.13,\"unit\":\"kg\"}},{\"product\":\"p-2\",\"dryMass\":null}]}")
            `shouldBe` Just [("p-1", Just (StatedAmount "kg" 0.13)), ("p-2", Nothing)]

    it "states a product's wet mass, keeping it on the activity and the change in the history" $
        withWritableDb $ \env -> do
            let milkWetMass = StatedAmount "kg" 1.03
                setWetMass = SetWetMassAPI{swmProduct = UUID.toText supplierProdId, swmWetMass = Just milkWetMass}
            res <- edit env "authored" supplierPid noEdits{eerSetWetMasses = [setWetMass], eerNote = Just "density of milk"}
            fmap eepWetMassesSet res `shouldSatisfy` either (const False) (== [1])
            activities <- activitiesOf env "authored"
            [epWetMass (techProperties ex) | act <- activities, ex@TechnosphereExchange{techRole = ReferenceProduct} <- exchanges act]
                `shouldBe` [Just milkWetMass]
            history env `shouldReturn` Right [(Just "density of milk", ["Product \"milk\": wet mass set to 1.03 kg"])]

    it "reads a wet mass as the document states it" $
        fmap (map (\sw -> (swmProduct sw, swmWetMass sw)) . eerSetWetMasses) (decode "{\"setWetMasses\":[{\"product\":\"p-1\",\"wetMass\":{\"amount\":0.92,\"unit\":\"kg\"}},{\"product\":\"p-2\",\"wetMass\":null}]}")
            `shouldBe` Just [("p-1", Just (StatedAmount "kg" 0.92)), ("p-2", Nothing)]

    it "reads each edit of a batch against the amounts the edits before it left" $
        withWritableDb $ \env -> do
            void (edit env "authored" supplierPid noEdits{eerSetAmounts = [SetAmountAPI{saSelect = bioSelector co2Id, saAmount = 3, saSpread = Nothing, saRemoveSpread = Nothing}, SetAmountAPI{saSelect = bioSelector co2Id, saAmount = 4, saSpread = Nothing, saRemoveSpread = Nothing}]})
            history env
                `shouldReturn` Right [(Nothing, ["Flow \"Carbon dioxide\": amount from 1.2 set to 3.0", "Flow \"Carbon dioxide\": amount from 3.0 set to 4.0"])]

    it "says a database is modified once it holds a change" $
        withWritableDb $ \env -> do
            modification env `shouldReturn` Modification{modificationEdited = False, modificationReallocated = False, modificationOriginal = Nothing}
            void (edit env "authored" supplierPid (setCo2 3 Nothing))
            modification env `shouldReturn` Modification{modificationEdited = True, modificationReallocated = False, modificationOriginal = Just "authored"}

    it "exports a modified database only with its changes report" $
        withWritableDb $ \env -> do
            void (edit env "authored" supplierPid (setCo2 3 (Just "Measured on site")))
            plain <- export env (Just False)
            either (Just . errHTTPCode) (const Nothing) plain `shouldBe` Just 400
            either bodyOf (const "") plain `shouldSatisfy` isInfixOf "\"metadata\": false"
            exported <- export env Nothing
            case getResponse <$> exported of
                Left err -> expectationFailure ("expected a package: " <> showErr err)
                Right bytes -> do
                    let report = maybe "" (BSL.unpack . fromEntry) (findEntryByPath "CHANGES.md" (toArchive bytes))
                    report `shouldSatisfy` isInfixOf "not endorsed by the publisher of the original"
                    report `shouldSatisfy` isInfixOf "Reason: Measured on site"

    it "ships the journal of a modified database in its package for Volca, as written, and not in its export" $
        withWritableDb $ \env -> do
            void (edit env "authored" supplierPid (setCo2 3 (Just "Measured on site")))
            configs <- readTVarIO (dmAvailableDbs (aeDbManager env))
            home <- maybe (fail "no home") pure =<< maybe (pure Nothing) editHome (M.lookup "authored" configs)
            written <- BSL.readFile (journalPath home)
            packaged <- package env
            exported <- export env Nothing
            case getResponse <$> packaged of
                Left err -> expectationFailure ("expected a package: " <> showErr err)
                Right bytes -> fromEntry <$> findEntryByPath "journal.jsonl" (toArchive bytes) `shouldBe` Just written
            fmap (findEntryByPath "journal.jsonl" . toArchive . getResponse) exported `shouldSatisfy` either (const False) isNothing

    it "packages a database nobody changed, with its files, an empty journal and no report of changes" $
        withWritableDb $ \env -> do
            packaged <- package env
            case toArchive . getResponse <$> packaged of
                Left err -> expectationFailure ("expected a package: " <> showErr err)
                Right archive -> do
                    fromEntry <$> findEntryByPath "journal.jsonl" archive `shouldBe` Just ""
                    fromEntry <$> findEntryByPath "original/data/authored.spold" archive `shouldBe` Just "<ecoSpold/>"
                    findEntryByPath "CHANGES.md" archive `shouldSatisfy` isNothing
            asked <- packageAsking True [] env
            fmap (filesInArchive . toArchive . getResponse) asked `shouldSatisfy` either (const False) ((== (filesInArchive . toArchive . getResponse <$> either (const Nothing) Just packaged)) . Just)

    it "packages a database without the names asked for, in none of its files, and is read back" $
        withWritableDb $ \env -> do
            let signing account name = env{aeAuthor = Just (Author account name)}
            void (edit (signing "acc-1" "ana-martin") "authored" supplierPid (setCo2 3 (Just "Measured on site")))
            void (edit (signing "acc-2" "ben") "authored" supplierPid (setCo2 4 Nothing))
            packaged <- packageAsking False ["ana-martin"] env
            case getResponse <$> packaged of
                Left err -> expectationFailure ("expected a package: " <> showErr err)
                Right bytes -> do
                    let held path = maybe "" (BSL.unpack . fromEntry) (findEntryByPath path (toArchive bytes))
                    forM_ (filesInArchive (toArchive bytes)) $ \path -> do
                        held path `shouldNotContain` "ana-martin"
                        held path `shouldNotContain` "acc-1"
                    held "CHANGES.md" `shouldContain` "Reason: Measured on site"
                    held "CHANGES.md" `shouldContain` "By: @ben"
                    withSystemTempDirectory "arrival" $ \dir -> do
                        BSL.writeFile (dir </> "upload") bytes
                        openPackage (dir </> "upload") >>= \case
                            Right (Just (WorkPackage work)) -> saveWork (dir </> "upload") work dir `shouldReturn` Right ()
                            _ -> expectationFailure "not read as a work package"
            unknown <- packageAsking False ["anna"] env
            either (Just . errHTTPCode) (const Nothing) unknown `shouldBe` Just 400
            either bodyOf (const "") unknown `shouldContain` "@anna"

    it "exports a database nobody changed as it always did" $
        withWritableDb $ \env -> do
            plain <- export env (Just False)
            either (Just . errHTTPCode) (const Nothing) plain `shouldBe` Nothing

-- | What a handler answers, a refusal failing the test.
answered :: AppEnv -> AppM a -> IO a
answered env handler = runHandler (runApp env handler) >>= either (fail . showErr) pure

-- | Two impact categories, which the carbon dioxide and the methane of a process both count in.
twoCategories :: MethodCollection
twoCategories = MethodCollection [category 1 "Climate change" 1 28, category 2 "Ozone formation" 0.001 0.01] [] [] noFlowUnits noPackageFlows
  where
    category n name carbonDioxide methane =
        Method
            { methodId = mkUUID n
            , methodName = name
            , methodDescription = Nothing
            , methodUnit = "kg eq"
            , methodCategory = name
            , methodMethodology = Nothing
            , methodFactors = [factor "Carbon dioxide" carbonDioxide, factor "Methane" methane]
            }
    factor substance value = MethodCF (mkUUID 0) substance MT.Output value (Just (MT.Compartment "air" "unspecified" "")) CasAbsent "kg" Nothing

bodyOf :: ServerError -> String
bodyOf = BSL.unpack . errBody

showErr :: ServerError -> String
showErr err = show (errHTTPCode err) <> " " <> bodyOf err

-- | An environment holding one writable EcoSpold 2 database called @authored@.
withWritableDb :: (AppEnv -> IO ()) -> IO ()
withWritableDb = withDb buildFixture uploadedConfig

withDb :: IO Database -> (Text -> FilePath -> DatabaseConfig) -> (AppEnv -> IO ()) -> IO ()
withDb build mkConfig act =
    withSystemTempDirectory "volca-write" $ \root ->
        withDataDirAt root $ do
            let dataDir = root </> "uploads" </> "databases" </> "authored" </> "data"
            createDirectoryIfMissing True dataDir
            dbm <- initDatabaseManager defaultConfig NoCache
            db <- build
            solver <- createSharedSolver "authored" (dbTechnosphereTriples db) (fromIntegral (dbActivityCount db))
            let config = mkConfig "authored" dataDir
                loaded = LoadedDatabase{ldDatabase = db, ldSharedSolver = solver, ldConfig = config, ldSupplierMapping = Nothing}
            atomically $ do
                modifyTVar' (dmLoadedDbs dbm) (M.insert "authored" loaded)
                modifyTVar' (dmAvailableDbs dbm) (M.insert "authored" config)
            act
                AppEnv
                    { aeDbManager = dbm
                    , aeMaxTreeDepth = 10
                    , aePassword = Nothing
                    , aeHostingConfig = Nothing
                    , aeClassificationPresets = []
                    , aeDataVersion = Nothing
                    , aeUsageLog = Nothing
                    , aeReader = Nothing
                    , aeAuthor = Nothing
                    }

uploadedConfig :: Text -> FilePath -> DatabaseConfig
uploadedConfig name dataDir =
    DatabaseConfig
        { dcName = name
        , dcDisplayName = name
        , dcPath = dataDir
        , dcDescription = Nothing
        , dcLoad = True
        , dcDefault = False
        , dcDepends = Unsettled
        , dcLocationAliases = M.empty
        , dcFormat = Just EcoSpold2
        , dcIsUploaded = True
        , dcDeletable = True
        , dcGeographyPolicy = GeoGlobal
        , dcReading = FromFiles ReadDeclared
        , dcPatches = []
        , dcSource = Nothing
        , dcLicence = LicenceUnstated
        , dcRelease = Nothing
        , dcRequires = []
        , dcAdded = Nothing
        }

-- ---------------------------------------------------------------------------
-- Request fixtures
-- ---------------------------------------------------------------------------

cheese :: ActivityInput
cheese =
    ActivityInput
        { aiName = "cheese, at dairy"
        , aiLocation = "FR"
        , aiDescription = []
        , aiDocumentation = Nothing
        , aiClassifications = Nothing
        , aiDates = Nothing
        , aiEdition = Nothing
        , aiQualityRating = Nothing
        , aiMakes = MakesOne "cheese" 1 "kg"
        , aiInputs = [TechInputAPI{tiProvider = supplierPid, tiAmount = 8, tiUnit = Nothing, tiComment = Nothing, tiSpread = Nothing}]
        , aiBiosphere = []
        , aiWasteOutputs = []
        }

emission :: BioExchangeAPI
emission =
    BioExchangeAPI
        { beFlow = Nothing
        , beName = Nothing
        , beCompartment = Just "air"
        , beSubCompartment = Nothing
        , beDirection = "emission"
        , beAmount = 0.5
        , beUnit = Just "kg"
        , beComment = Nothing
        , beSpread = Nothing
        }

{- | The identity the engine will mint for an activity input, the same
function 'Database.Author' uses, restated here as the caller's expectation
rather than borrowed, so a change to the minting rule fails this test loudly.
-}
keyOf :: ActivityInput -> Text
keyOf ai = case aiMakes ai of
    MakesOne name _ unit -> UUID.toText (authoredActivityUUID (aiName ai) (aiLocation ai)) <> "_" <> UUID.toText (authoredProductUUID name unit)
    Makes _ -> error "a process of several products has one identifier per product"

-- ---------------------------------------------------------------------------
-- Database fixture
-- ---------------------------------------------------------------------------

buildFixture :: IO Database
buildFixture = buildFrom (M.singleton (supplierActId, supplierProdId) milkActivity) (M.singleton supplierProdId milkFlow)

{- | The milk activity read with a second product, as a block with two outputs
is: two rows under one activity UUID.
-}
buildTwoProducts :: IO Database
buildTwoProducts =
    buildFrom
        (M.fromList [((supplierActId, supplierProdId), milkActivity), ((supplierActId, creamProdId), creamRow)])
        (M.fromList [(supplierProdId, milkFlow), (creamProdId, milkFlow{tfId = creamProdId, tfName = "cream"})])
  where
    creamRow = milkActivity{activityLines = packExchanges (map toCream (exchanges milkActivity))}
    toCream ex@TechnosphereExchange{techRole = ReferenceProduct} = ex{techFlowId = creamProdId}
    toCream ex = ex

buildFrom :: M.Map (UUID, UUID) Activity -> M.Map UUID TechnosphereFlow -> IO Database
buildFrom activities techFlows = do
    r <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = activities
                , sdbTechFlows = techFlows
                , sdbBioFlows = M.singleton co2Id co2Flow
                , sdbWasteFlows = M.empty
                , sdbUnits = unitTable
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . show) pure r

mkUUID :: Int -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

supplierActId, supplierProdId, co2Id, creamProdId, kgUnitId :: UUID
supplierActId = mkUUID 1
supplierProdId = mkUUID 2
co2Id = mkUUID 3
creamProdId = mkUUID 4
kgUnitId = mkUUID 10

supplierPid :: Text
supplierPid = UUID.toText supplierActId <> "_" <> UUID.toText supplierProdId

unitTable :: M.Map UUID Unit
unitTable = M.singleton kgUnitId Unit{unitId = kgUnitId, unitName = "kg", unitSymbol = "kg", unitComment = ""}

milkFlow :: TechnosphereFlow
milkFlow =
    TechnosphereFlow
        { tfId = supplierProdId
        , tfName = "milk"
        , tfUnitId = kgUnitId
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

co2Flow :: BiosphereFlow
co2Flow =
    BiosphereFlow
        { bfId = co2Id
        , bfName = "Carbon dioxide"
        , bfUnitId = kgUnitId
        , bfSynonyms = M.empty
        , bfCAS = readCas "124-38-9"
        , bfSubstanceId = Nothing
        , bfCompartment = Just Compartment{compartmentName = Air, compartmentSub = Nothing}
        }

milkActivity :: Activity
milkActivity =
    Activity
        { activityName = "milk production"
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "FR"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = supplierProdId
                    , techAmount = 1.0
                    , techUnitId = kgUnitId
                    , techRole = ReferenceProduct
                    , techActivityLinkId = Just supplierActId
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = ""
                    , techComment = Nothing
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
                , BiosphereExchange
                    { bioFlowId = co2Id
                    , bioAmount = 1.2
                    , bioUnitId = kgUnitId
                    , bioDirection = Emission
                    , bioLocation = ""
                    , bioComment = Nothing
                    , bioPedigree = Nothing
                    , bioFormula = Nothing
                    , bioSpread = Nothing
                    }
                ]
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }
