{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Tests for making an edit outlive the process
('Database.Edit.mutateUploadedDatabase' and "Database.Journal").

Editing used to be transient by design: the sources and the matrix cache still
held the pre-edit database, so an unload and reload deliberately undid the
change. That is defensible for a database the engine reads from configuration
and does not own, and wrong for one it does.

What replaced it is not a rewrite of the sources, which only a format that
records process identity could survive. The sources are left exactly as their
author uploaded them and the edits are recorded beside them, so what follows
uses an EcoSpold 1 database on purpose: it is the format whose identities are
derived from the position of a dataset in its file, and the one a rewrite
would move.
-}
module PersistenceSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Monad (forM, forM_, void, when, (>=>))
import Data.Bifunctor (first)
import Data.Either (fromLeft, isRight)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.JournalFile (Author (..), Channel (..), Origin (..), noOrigin)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text, isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import SubstanceRegistry (CASNumber, Cas (..), CasDefect (..), readCas)
import System.Directory (copyFile, createDirectoryIfMissing, createFileLink, doesDirectoryExist, doesFileExist, listDirectory, removeDirectoryRecursive, removeFile, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import Test.Hspec

import API.Types.Database (DepLoadResult (..))
import Conduit (runConduit, sinkLazy, (.|))
import Config (Config (..), DatabaseConfig (..), Dependencies (..), DependencyOrigin (..), declaredDepends, defaultConfig)
import qualified Data.ByteString.Lazy as BL
import Data.Time.Calendar (fromGregorian)
import Database (buildDatabaseWithMatrices)
import Database.Arrival (Arrival (..), OriginRetained (..), Retained (..))
import Database.Author (AmountFrom (..), AtLeastTwo (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProduct (..), AuthoredProducts (..), ExchangeEdit (..), ExchangeSelector (..), FlowEdit (..), FlowRef (..), ResolvedInsert, SpreadEdit (..), authoredActivityUUID, authoredProductUUID, oneProduct)
import Database.Crate (CarriedOriginal (..), Changes (..), CrateInput (..), Dependency (..), FilesRead (..), Opened (..), OriginalFiles (..), PackageOriginal (..), Replay (..), Replays (..), ReplaysOn (..), Required (..), Shipped (..), Work (..), WorkOrigin (..), openPackage, packageWork, saveCarried, saveWork, workCarries)
import Database.Cutoffs (ChainRefusal (..))
import Database.DependencyChoices (Keeper (..), Kept (..), readKept)
import Database.Edit (
    DeleteOutcome (..),
    DeleteRequest (..),
    DeleteRun (..),
    Derivation (..),
    EditReport (..),
    FlowsReport (..),
    ImportRefusal,
    Imported (..),
    Intake (..),
    MissingRequest (..),
    MutationOutcome (..),
    Naming (..),
    RecipesSent (..),
    SpareChoice (..),
    WriteReport (..),
    WriteVerb (..),
    copyDatabase,
    createDatabase,
    databaseHistory,
    deleteActivitiesInDB,
    deriveDatabase,
    editActivities,
    editFlows,
    importRefusalText,
    importWork,
    mutateUploadedDatabase,
    refusalMessage,
    setProducts,
    supplyMissing,
    writeActivities,
    writeRecipes,
 )
import Database.History (Carried (..), HistoryLine (..), Journal (..), Original (..))
import Database.Journal (Change (..), Entry (..), JournalOp (..), ProductsChange (..), Stated (..), journalPath, journalStamp, noteFrom, noteText, nothingStated, readJournal, writeAppliedStamp)
import Database.Line (Quantity (..), productLine)
import Database.Loader (matrixCacheFile)
import Database.Manager (
    CachePolicy (..),
    DatabaseManager (..),
    DatabaseSetupInfo (..),
    DatabaseStatus (..),
    DependencyEdit (..),
    LoadedDatabase (..),
    MissingSupplier (..),
    PackageOffer (..),
    RelativeDataPath (..),
    SetupError (..),
    addDatabase,
    addDependencyToStaged,
    carryingOriginal,
    databaseModification,
    filesOf,
    finalizeDatabase,
    getDatabase,
    getDatabaseSetupInfo,
    getMergedFlowMetadata,
    getMergedUnitConfig,
    initDatabaseManager,
    listDatabases,
    loadDatabase,
    mkDepSolverLookup,
    relinkDatabase,
    relinkDatabaseWithMapping,
    removeDatabase,
    removeDependencyFromStaged,
    setDataPath,
    unloadDatabase,
    workPackage,
 )
import Database.Rebuild (insertActivities)
import Database.RecipeWrite (RecipesReport (..), filesAlone)
import Database.RelinkMapping (SupplierMapping, readSupplierMapping)
import Database.Upload (DatabaseFormat (..))
import Database.UploadedDatabase (UploadMeta (..), getDatabaseUploadsDir, metaVersion, readUploadMeta, writeUploadMeta)
import Impact (checkSolution)
import RecipeFixture (background, chainRecipes, coldStore, farmRef, fixtureUnits, heatRef, heldModel, inserted, keysOf, modelDb, shouldHoldAs, unitIdOf, withModel, withModelBeside)
import Service (noExclusions)
import SharedSolver (CrossDBSolution (..), SharedSolver, computeInventoryMatrixWithDepsCached, createSharedSolver)
import TestHelpers (casNumber, heldOpen, logOf, mkActivity, modelDividingBy, techInput, withDataDirAt, withinTolerance)
import Types (
    Activity (..),
    AllocationProperty (..),
    BioDirection (..),
    BiosphereFlow (..),
    Block (..),
    BlockKey (..),
    BuildInputs (..),
    Compartment (..),
    CrossDBLink (..),
    Database (..),
    Exchange (..),
    FileReading (..),
    FlowsByCAS (..),
    GeographyPolicy (..),
    Licence (..),
    LocationSource (..),
    Medium (..),
    Modification (..),
    NamedSubcompartment (..),
    Permission (..),
    ProcessRef (..),
    Reading (..),
    ReferenceConvention (..),
    Release (..),
    SimpleDatabase (..),
    SupplierClaim (..),
    TechRole (..),
    TechnosphereFlow (..),
    UUID,
    Unit (..),
    dbActivityCount,
    exchanges,
    findProcessId,
    flowCasIn,
    noDates,
    noDocumentation,
    noEdition,
    noProperties,
    noQualityRating,
    packExchanges,
    parseProcessRef,
    processRefText,
 )
import UnitConversion (defaultUnitConfig)
import WholeProcessFixture (madeHere, molassesMade, perKilogram, pulpMade, sameProcesses, sugarMade, threeMade, withoutPrices, writtenFactory, writtenKey)

spec :: Spec
spec = describe "persisting an edit" $ do
    describe "an uploaded database" $ do
        it "records the edit beside its sources, and leaves the sources alone" $
            withEcoSpold1Database $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                outcome <- deleteFirst manager "bafu-like" keys
                doPersisted outcome `shouldBe` True
                -- What the author uploaded is what is still there: the edit is
                -- a line beside the files, not a rewrite of them.
                listDirectory (home </> "data") >>= (`shouldSatisfy` ((== 2) . length))
                journal <- readJournal home
                fmap length journal `shouldBe` Right 1

        it "writes nothing when a delete is only a dry run" $
            withEcoSpold1Database $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                r <- deleteActivitiesInDB manager "bafu-like" noOrigin (deleteIds [head' keys]){drRun = DryRun}
                fmap doRemoved r `shouldBe` Right 1
                processKeysOf manager "bafu-like" `shouldReturn` keys
                journal <- readJournal home
                fmap length journal `shouldBe` Right 0

        it "reloads to what was written, under the identities it was written with" $
            -- The point of the whole path. EcoSpold 1 derives its identities
            -- from dataset and exchange numbers, so a writer that renumbered
            -- them would give the surviving activity a different process id
            -- and every reference anyone kept would point elsewhere.
            withEcoSpold1Database $ \manager _ -> do
                keys <- processKeysOf manager "bafu-like"
                length keys `shouldBe` 2
                _ <- deleteFirst manager "bafu-like" keys
                reloadOf manager "bafu-like" `shouldReturn` drop 1 keys

        it "replays the journal when the cache cannot say that it holds it" $
            -- A crash between recording an edit and saving the cache leaves a
            -- cache that predates the journal. Only the stamp says otherwise,
            -- so without it the sources are read again and the journal
            -- replayed over them.
            withEcoSpold1Database $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                _ <- deleteFirst manager "bafu-like" keys
                removeFile (home </> "journal.applied")
                reloadOf manager "bafu-like" `shouldReturn` drop 1 keys

        it "says that the stamp of the cache cannot be read, and reads the sources again" $
            withEcoSpold1Database $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                _ <- deleteFirst manager "bafu-like" keys
                BL.writeFile (home </> "journal.applied") "\xff\xfe"
                said <- logOf home (reloadOf manager "bafu-like" `shouldReturn` drop 1 keys)
                said `shouldSatisfy` any (("Could not read which edits the cache of" `isInfixOf`) . T.pack)

        it "refuses to load at all when the journal names something it cannot apply" $
            -- Half-applying it would hand back a database that silently
            -- disagrees with its own record of what was done to it.
            withEcoSpold1Database $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                _ <- deleteFirst manager "bafu-like" keys
                TIO.appendFile (journalPath home) (deleteLineFor (head' keys) <> "\n")
                removeFile (home </> "journal.applied")
                unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                reloaded <- loadDatabase manager "bafu-like"
                void reloaded `shouldSatisfy` failsWith "Unknown process id"

        it "keeps refusing a journal it cannot apply, once its cache is gone" $
            -- The stamp says the cache holds the journal. Read again from its
            -- files, the database must not be cached before the journal is
            -- replayed over it: a refused replay would leave behind a cache
            -- without the edits, which the next load takes at its word.
            withEcoSpold1Database $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                _ <- deleteFirst manager "bafu-like" keys
                TIO.appendFile (journalPath home) (deleteLineFor (head' keys) <> "\n")
                journalStamp home >>= writeAppliedStamp home
                unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                removeFile (cacheOf home "bafu-like")
                refused <- loadDatabase manager "bafu-like"
                void refused `shouldSatisfy` failsWith "Unknown process id"
                doesFileExist (cacheOf home "bafu-like") `shouldReturn` False
                refusedAgain <- loadDatabase manager "bafu-like"
                void refusedAgain `shouldSatisfy` failsWith "Unknown process id"

        it "is not prepared from its files while it is closed, which would leave its edits out" $
            withEcoSpold1Database $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                _ <- deleteFirst manager "bafu-like" keys
                unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                removeFile (cacheOf home "bafu-like")
                (void <$> getDatabaseSetupInfo manager "bafu-like") `shouldReturn` Left (SetupNotLoaded "bafu-like")
                mustLoad manager "bafu-like"
                processKeysOf manager "bafu-like" `shouldReturn` drop 1 keys

        it "is not prepared from its parent's files when a system model divides it" $
            withEcoSpold1Database $ \manager home -> do
                addDatabase manager (uploadedConfig "child" (home </> "data")){dcSource = Just "bafu-like", dcReading = ByModel (modelDividingBy WetMass)}
                (void <$> getDatabaseSetupInfo manager "child") `shouldReturn` Left (SetupNotLoaded "child")

    describe "a database relinked by a mapping" $ do
        it "names the dependency where a restart reads it, and links to it again once its cache is gone" $
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                suppliersOf manager "bakery" `shouldReturn` Set.singleton "mill"
                keptFor "bakery" `shouldReturn` Just (Kept ByClick ["mill"])
                restarted <- initDatabaseManager defaultConfig UseCache
                removeFile (cacheOf (homeOf dataRoot "bakery") "bakery")
                mustLoad restarted "bakery"
                suppliersOf restarted "bakery" `shouldReturn` Set.singleton "mill"

        it "is read again from files that sit at the root of its home, beside the mapping it keeps there" $
            withBakeryAt "" $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                restarted <- initDatabaseManager defaultConfig UseCache
                removeFile (matrixCacheFile "bakery" (homeOf dataRoot "bakery"))
                mustLoad restarted "bakery"
                suppliersOf restarted "bakery" `shouldReturn` Set.singleton "mill"

        it "is not prepared from its files while it is closed, which would leave its mapping out" $
            withBakeryAndMill $ \_ manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                unloadDatabase manager "bakery" `shouldReturn` Right ()
                (void <$> getDatabaseSetupInfo manager "bakery") `shouldReturn` Left (SetupNotLoaded "bakery")

        it "keeps its data path while it is closed, rather than move it and then answer that it is not loaded" $
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                unloadDatabase manager "bakery" `shouldReturn` Right ()
                let home = homeOf dataRoot "bakery"
                createDirectoryIfMissing True (home </> "other")
                TIO.writeFile (home </> "other" </> "process.xml") (datasetBuying 1 "bread" "kg" [])
                (void <$> setDataPath manager "bakery" (RelativeDataPath "other")) `shouldReturn` Left "Database not loaded: bakery"
                fmap umDataPath <$> readUploadMeta home `shouldReturn` Right "data"

        it "keeps its data path when its meta.toml cannot be read, and says why" $
            withBakeryAndMill $ \dataRoot manager -> do
                let home = homeOf dataRoot "bakery"
                createDirectoryIfMissing True (home </> "other")
                TIO.writeFile (home </> "other" </> "process.xml") (datasetBuying 1 "bread" "kg" [])
                moved <- heldOpen (home </> "meta.toml") (setDataPath manager "bakery" (RelativeDataPath "other"))
                moved `shouldSatisfy` failsWith "cannot be read"

        it "replays an edit that names a supplier in the dependency" $
            -- The edit was accepted against the dependencies the database had
            -- when it was made, so the replay judges it against the same ones.
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                oats <- processIdNamedIn manager "mill" "rolled oats"
                outcome <- supplyMissing manager "bakery" noOrigin nothingStated (MissingRequest "oats" Nothing oats)
                void (first refusalMessage outcome) `shouldBe` Right ()
                restarted <- initDatabaseManager defaultConfig UseCache
                removeFile (cacheOf (homeOf dataRoot "bakery") "bakery")
                reloaded <- loadDatabase restarted "bakery"
                void reloaded `shouldBe` Right ()

        it "keeps as found a dependency that only its cache still named, and loads it" $
            -- How a database relinked before the engine kept dependencies stands.
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                writeUpload dataRoot "bakery" [] bakery
                removeFile (dataRoot </> "uploads" </> "dependencies.toml")
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "bakery"
                keptFor "bakery" `shouldReturn` Just (Kept ByLinking ["mill"])
                M.member "mill" <$> readTVarIO (dmLoadedDbs restarted) `shouldReturn` True
                suppliersOf restarted "bakery" `shouldReturn` Set.singleton "mill"

        it "reads the file an earlier engine kept at the root of the data directory, and moves it at the first change" $
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                let kept = dataRoot </> "uploads" </> "dependencies.toml"
                    former = dataRoot </> "dependencies.toml"
                before <- keptFor "bakery"
                before `shouldSatisfy` isJust
                renameFile kept former
                keptFor "bakery" `shouldReturn` before
                relinkDatabaseWithMapping manager "bakery" "mill" allMilled >>= (`shouldSatisfy` isRight)
                doesFileExist former `shouldReturn` False
                keptFor "bakery" `shouldReturn` before

        it "reads its own file when an earlier engine's is there too, and leaves that one as it is" $
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                let former = dataRoot </> "dependencies.toml"
                before <- keptFor "bakery"
                before `shouldSatisfy` isJust
                TIO.writeFile former ""
                keptFor "bakery" `shouldReturn` before
                relinkDatabaseWithMapping manager "bakery" "mill" allMilled >>= (`shouldSatisfy` isRight)
                doesFileExist former `shouldReturn` True

        it "loads alone once its dependency is removed and unloaded, at this load and the next" $
            -- The list's Load, not the setup page's: the setup page will not
            -- load a database with inputs left unresolved.
            withBakeryAndMill $ \_ manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" allMilled >>= (`shouldSatisfy` isRight)
                suppliersOf manager "bakery" `shouldReturn` Set.singleton "mill"
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "mill")) `shouldReturn` Right ()
                unloadDatabase manager "mill" `shouldReturn` Right ()
                mustLoad manager "bakery"
                suppliersOf manager "bakery" `shouldReturn` Set.empty
                M.member "mill" <$> readTVarIO (dmLoadedDbs manager) `shouldReturn` False
                void (reloadOf manager "bakery")
                M.member "mill" <$> readTVarIO (dmLoadedDbs manager) `shouldReturn` False

        it "loads alone once its dependency is removed, while that dependency stays loaded, and after a restart" $
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" allMilled >>= (`shouldSatisfy` isRight)
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "mill")) `shouldReturn` Right ()
                keptFor "bakery" `shouldReturn` Just (Kept ByClick [])
                mustLoad manager "bakery"
                suppliersOf manager "bakery" `shouldReturn` Set.empty
                void (reloadOf manager "bakery")
                suppliersOf manager "bakery" `shouldReturn` Set.empty
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "bakery"
                suppliersOf restarted "bakery" `shouldReturn` Set.empty
                M.member "mill" <$> readTVarIO (dmLoadedDbs restarted) `shouldReturn` False
                -- Its files read again, it still links to nothing.
                unloadDatabase restarted "bakery" `shouldReturn` Right ()
                removeFile (cacheOf (homeOf dataRoot "bakery") "bakery")
                mustLoad restarted "mill"
                mustLoad restarted "bakery"
                suppliersOf restarted "bakery" `shouldReturn` Set.empty

        it "keeps nothing for a database loaded alone, and what it found once it links" $
            withDataDir $ \dataRoot -> do
                writeUpload dataRoot "granary" [] [datasetBuying 1 "barley" "kg" []]
                writeUpload dataRoot "bakery" [] [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
                manager <- initDatabaseManager defaultConfig UseCache
                mustLoad manager "bakery"
                keptFor "bakery" `shouldReturn` Nothing
                unloadDatabase manager "bakery" `shouldReturn` Right ()
                mustLoad manager "granary"
                mustLoad manager "bakery"
                keptFor "bakery" `shouldReturn` Just (Kept ByLinking ["granary"])
                unloadDatabase manager "bakery" `shouldReturn` Right ()
                unloadDatabase manager "granary" `shouldReturn` Right ()
                mustLoad manager "bakery"
                M.member "granary" <$> readTVarIO (dmLoadedDbs manager) `shouldReturn` True
                suppliersOf manager "bakery" `shouldReturn` Set.singleton "granary"

        it "links to what loads with it once its cache, written alone, is read with a supplier loaded" $
            -- The cache is not thrown away for it: the relink finds the supplier.
            withDataDir $ \dataRoot -> do
                writeUpload dataRoot "granary" [] [datasetBuying 1 "barley" "kg" []]
                writeUpload dataRoot "bakery" [] [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
                manager <- initDatabaseManager defaultConfig UseCache
                mustLoad manager "bakery"
                unloadDatabase manager "bakery" `shouldReturn` Right ()
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "granary"
                mustLoad restarted "bakery"
                suppliersOf restarted "bakery" `shouldReturn` Set.singleton "granary"
                keptFor "bakery" `shouldReturn` Just (Kept ByLinking ["granary"])

        it "goes along with a copy that kept no dependency, after a restart too" $
            withBakeryAndMill $ \_ manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" allMilled >>= (`shouldSatisfy` isRight)
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "mill")) `shouldReturn` Right ()
                mustLoad manager "bakery"
                (void <$> copyDatabase manager "bakery" "hybrid") `shouldReturn` Right ()
                keptFor "hybrid" `shouldReturn` Just (Kept ByClick [])
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "hybrid"
                suppliersOf restarted "hybrid" `shouldReturn` Set.empty
                M.member "mill" <$> readTVarIO (dmLoadedDbs restarted) `shouldReturn` False

        it "links to a database loaded after its setup page was opened, where nobody chose its dependencies" $
            withDataDir $ \dataRoot -> do
                -- The granary sells, under its very name, what the bakery buys.
                writeUpload dataRoot "granary" [] [datasetBuying 1 "barley" "kg" []]
                writeUpload dataRoot "bakery" [] [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
                manager <- initDatabaseManager defaultConfig UseCache
                -- Opening its setup page stages it, linked to nothing.
                (void <$> getDatabaseSetupInfo manager "bakery") `shouldReturn` Right ()
                mustLoad manager "granary"
                mustLoad manager "bakery"
                suppliersOf manager "bakery" `shouldReturn` Set.singleton "granary"

        it "goes along with a copy, which links as its source does when it is loaded again" $
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                (void <$> copyDatabase manager "bakery" "hybrid") `shouldReturn` Right ()
                unloadDatabase manager "hybrid" `shouldReturn` Right ()
                let cache = cacheOf (homeOf dataRoot "bakery") "hybrid"
                doesFileExist cache >>= (`when` removeFile cache)
                mustLoad manager "hybrid"
                suppliersOf manager "hybrid" `shouldReturn` Set.singleton "mill"

    describe "the dependencies a database is given" $ do
        it "are the ones it links to, and no other, even one that would supply it" $
            withDataDir $ \dataRoot -> do
                writeUpload dataRoot "barley-farm" [] [datasetBuying 1 "barley" "kg" [], dataset 2 "electricity production, wind"]
                writeUpload dataRoot "oat-farm" [] [datasetBuying 1 "oats" "kg" [], dataset 2 "electricity production, solar"]
                writeUpload dataRoot "bakery" ["barley-farm"] [datasetBuying 1 "bread" "kg" [("barley, output", 2), ("oats, output", 1)], dataset 2 "electricity production, hydro"]
                manager <- initDatabaseManager defaultConfig UseCache
                forM_ ["barley-farm", "oat-farm", "bakery"] (mustLoad manager)
                suppliersOf manager "bakery" `shouldReturn` Set.singleton "barley-farm"

        it "leave a whole process as it is when they change, after a restart too" $
            withWholeProcess $ \manager whole -> do
                (void <$> addDependencyToStaged manager (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                (void <$> finalizeDatabase manager "bakery") `shouldReturn` Right ()
                loadedAs manager "bakery" >>= sameProcesses whole
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "bakery"
                loadedAs restarted "bakery" >>= sameProcesses whole

        it "leave a whole process as it is when they change after a restart, which its setup page opens on once loaded" $
            withWholeProcess $ \_ whole -> do
                restarted <- initDatabaseManager defaultConfig UseCache
                (void <$> getDatabaseSetupInfo restarted "bakery") `shouldReturn` Left (SetupNotLoaded "bakery")
                forM_ ["granary", "bakery"] (mustLoad restarted)
                (void <$> getDatabaseSetupInfo restarted "bakery") `shouldReturn` Right ()
                (void <$> addDependencyToStaged restarted (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                (void <$> finalizeDatabase restarted "bakery") `shouldReturn` Right ()
                loadedAs restarted "bakery" >>= sameProcesses whole

        it "are linked again at start, when the dependency has come to supply what its cache left unresolved" $
            withDataDir $ \dataRoot -> do
                let config =
                        defaultConfig
                            { cfgDatabases =
                                [ configuredAt dataRoot "granary" Unsettled
                                , configuredAt dataRoot "bakery" (declaredDepends ["granary"])
                                ]
                            }
                    granaryDir = dataRoot </> "configured" </> "granary"
                writeDatasets granaryDir [datasetBuying 1 "oats" "kg" []]
                writeDatasets (dataRoot </> "configured" </> "bakery") [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
                -- The second start leaves its cache standing on the granary, with the barley unresolved.
                forM_ [(), ()] $ \() -> do
                    manager <- initDatabaseManager config UseCache
                    suppliersOf manager "bakery" `shouldReturn` Set.empty
                writeDatasets granaryDir [datasetBuying 1 "barley" "kg" []]
                let granaryCache = matrixCacheFile "granary" granaryDir
                doesFileExist granaryCache >>= (`when` removeFile granaryCache)
                restarted <- initDatabaseManager config UseCache
                suppliersOf restarted "bakery" `shouldReturn` Set.singleton "granary"

        it "are shown on its setup page after a restart, loaded and selected, when it has no cache yet" $
            withGranaryAndBakery $ \_ manager -> do
                (void <$> getDatabaseSetupInfo manager "bakery") `shouldReturn` Right ()
                mustLoad manager "granary"
                (void <$> addDependencyToStaged manager (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                restarted <- initDatabaseManager defaultConfig UseCache
                info <- getDatabaseSetupInfo restarted "bakery"
                M.member "granary" <$> readTVarIO (dmLoadedDbs restarted) `shouldReturn` True
                fmap dsiCrossDBLinks info `shouldBe` Right 1

        it "load at start, when a configured database was given an upload on its setup page" $
            withDataDir $ \dataRoot -> do
                writeUpload dataRoot "granary" [] [datasetBuying 1 "barley" "kg" []]
                writeDatasets (dataRoot </> "configured" </> "bakery") [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
                let config = defaultConfig{cfgDatabases = [configuredAt dataRoot "bakery" Unsettled]}
                manager <- initDatabaseManager config UseCache
                mustLoad manager "granary"
                (void <$> addDependencyToStaged manager (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                restarted <- initDatabaseManager config UseCache
                M.member "granary" <$> readTVarIO (dmLoadedDbs restarted) `shouldReturn` True
                suppliersOf restarted "bakery" `shouldReturn` Set.singleton "granary"

        it "give way to one removed on the setup page of a configured database, at the next start" $
            withDataDir $ \dataRoot -> do
                let config =
                        defaultConfig
                            { cfgDatabases =
                                [ configuredAt dataRoot "granary" Unsettled
                                , configuredAt dataRoot "bakery" (declaredDepends ["granary"])
                                ]
                            }
                writeDatasets (dataRoot </> "configured" </> "granary") [datasetBuying 1 "barley" "kg" []]
                writeDatasets (dataRoot </> "configured" </> "bakery") [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
                manager <- initDatabaseManager config UseCache
                suppliersOf manager "bakery" `shouldReturn` Set.singleton "granary"
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                restarted <- initDatabaseManager config UseCache
                M.member "granary" <$> readTVarIO (dmLoadedDbs restarted) `shouldReturn` True
                suppliersOf restarted "bakery" `shouldReturn` Set.empty
                void (reloadOf restarted "bakery")
                suppliersOf restarted "bakery" `shouldReturn` Set.empty

        it "grow by no relink, while a database that would supply it is loaded" $
            withGranaryAndBakery $ \_ manager -> do
                mustLoad manager "bakery"
                mustLoad manager "granary"
                relinkDatabase manager "bakery" >>= (`shouldSatisfy` isRight)
                suppliersOf manager "bakery" `shouldReturn` Set.empty
                keptFor "bakery" `shouldReturn` Nothing

        it "are shown on its setup page, opened after a restart, rather than those its cache was written with" $
            withGranaryAndBakery $ \_ manager -> do
                mustLoad manager "granary"
                mustLoad manager "bakery"
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "granary"
                info <- getDatabaseSetupInfo restarted "bakery"
                fmap dsiCrossDBLinks info `shouldBe` Right 0
                fmap dsiUnresolvedLinks info `shouldBe` Right 1

        it "are forgotten with the database, so one uploaded again under its name links again" $
            withGranaryAndBakery $ \dataRoot manager -> do
                mustLoad manager "granary"
                mustLoad manager "bakery"
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                removeDatabase manager "bakery" `shouldReturn` Right ()
                keptFor "bakery" `shouldReturn` Nothing
                writeUpload dataRoot "bakery" [] [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "granary"
                mustLoad restarted "bakery"
                suppliersOf restarted "bakery" `shouldReturn` Set.singleton "granary"

    describe "a copy" $ do
        it "gets a home of its own at once, holding no data" $
            -- A copy shares the source's value and reads the source's files;
            -- what it owns is a directory with its own identity and, once it
            -- is edited, its own journal.
            withEcoSpold1Database $ \manager home -> do
                (void <$> copyDatabase manager "bafu-like" "bafu-mine") `shouldReturn` Right ()
                let uploads = uploadsDirOf home
                meta <- readUploadMeta (uploads </> "bafu-mine")
                fmap umSource meta `shouldBe` Right (Just "bafu-like")
                fmap umDataPath meta `shouldBe` Right (home </> "data")
                listDirectory (uploads </> "bafu-mine") `shouldReturn` ["meta.toml"]

        it "answers the name it was registered under, the slug of the one asked" $
            -- The caller typed a name; finding the copy again needs the slug.
            withEcoSpold1Database $ \manager _ ->
                (fmap (dcName . ldConfig) <$> copyDatabase manager "bafu-like" "BAFU mine") `shouldReturn` Right "bafu-mine"

        it "forks from the source as it stands, not as it was uploaded" $
            -- What was copied is the source's value after its edits, but the
            -- source's files never carry them: the copy starts from a snapshot
            -- of the source's journal, or a reload would quietly resurrect
            -- everything the source had removed before the copy was made.
            withEcoSpold1Database $ \manager _ -> do
                keys <- processKeysOf manager "bafu-like"
                _ <- deleteFirst manager "bafu-like" keys
                (void <$> copyDatabase manager "bafu-like" "bafu-mine") `shouldReturn` Right ()
                reloadOf manager "bafu-mine" `shouldReturn` drop 1 keys

        it "keeps the database it was copied from from being deleted" $
            withEcoSpold1Database $ \manager home -> do
                (void <$> copyDatabase manager "bafu-like" "bafu-mine") `shouldReturn` Right ()
                unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                let uploads = uploadsDirOf home
                removed <- removeDatabase manager "bafu-like"
                removed `shouldSatisfy` failsWith "made from it"
                listDirectory (uploads </> "bafu-like") >>= (`shouldSatisfy` elem "data")

        -- The files deleted would be the ones it reads: once its own file is repaired, it must still load.
        it "keeps it all the same while its own meta.toml, or the system model beside it, does not read" $
            withEcoSpold1Database $ \manager home -> do
                (void <$> copyDatabase manager "bafu-like" "bafu-mine") `shouldReturn` Right ()
                unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                let copied = uploadsDirOf home </> "bafu-mine"
                    meta = copied </> "meta.toml"
                    refusedWhile file = heldOpen file (removeDatabase manager "bafu-like") >>= (`shouldSatisfy` failsWith "bafu-mine")
                refusedWhile meta
                said <- TIO.readFile meta
                TIO.writeFile meta (T.replace "allocation = \"declared\"" "system_model_file = \"system-model.toml\"" said)
                refusedWhile (copied </> "system-model.toml")
                doesDirectoryExist (home </> "data") `shouldReturn` True

    describe "a database created empty" $ do
        it "holds no process, and a home saying it is read from its journal" $
            withBakeryAndMill $ \dataRoot manager -> do
                created <- createDatabase manager "Lyocell study" ["mill"]
                fmap (dcName . ldConfig . fst) created `shouldBe` Right "lyocell-study"
                processKeysOf manager "lyocell-study" `shouldReturn` []
                meta <- readUploadMeta (homeOf dataRoot "lyocell-study")
                fmap umReading meta `shouldBe` Right FromJournal
                fmap umDepends meta `shouldBe` Right ["mill"]
                -- Empty because nothing was written yet, not because a read failed.
                fmap dsiIsReady <$> getDatabaseSetupInfo manager "lyocell-study" `shouldReturn` Right True

        it "takes a process supplied by its dependency, and keeps it across a restart" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                milled <- head' <$> processKeysOf manager "mill"
                written <- writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge milled]
                fmap (length . wrWritten) (first refusalMessage written) `shouldBe` Right 1
                keys <- processKeysOf manager "lyocell"
                suppliersOf manager "lyocell" `shouldReturn` Set.singleton "mill"
                -- What a restart finds is the home alone: no file, the journal.
                restarted <- initDatabaseManager defaultConfig UseCache
                (void <$> getDatabaseSetupInfo restarted "lyocell") `shouldReturn` Left (SetupNotLoaded "lyocell")
                mustLoad restarted "lyocell"
                processKeysOf restarted "lyocell" `shouldReturn` keys
                suppliersOf restarted "lyocell" `shouldReturn` Set.singleton "mill"

        it "lets its last process go, and loads empty after a restart" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                milled <- head' <$> processKeysOf manager "mill"
                written <- writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge milled]
                fmap (length . wrWritten) (first refusalMessage written) `shouldBe` Right 1
                keys <- processKeysOf manager "lyocell"
                (void <$> deleteActivitiesInDB manager "lyocell" noOrigin (deleteIds keys)) `shouldReturn` Right ()
                processKeysOf manager "lyocell" `shouldReturn` []
                restarted <- initDatabaseManager defaultConfig UseCache
                mustLoad restarted "lyocell"
                processKeysOf restarted "lyocell" `shouldReturn` []

        it "is deleted with its home" $
            withBakeryAndMill $ \dataRoot manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                unloadDatabase manager "lyocell" `shouldReturn` Right ()
                removeDatabase manager "lyocell" `shouldReturn` Right ()
                doesDirectoryExist (homeOf dataRoot "lyocell") `shouldReturn` False

        it "leaves a copy of it loading once it is deleted" $
            -- The copy holds its own snapshot of the journal and reads no
            -- file, so nothing of it lives in the home that goes.
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge milled]
                (void <$> copyDatabase manager "lyocell" "lyocell-v2") `shouldReturn` Right ()
                keys <- processKeysOf manager "lyocell"
                forM_ ["lyocell", "lyocell-v2"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                removeDatabase manager "lyocell" `shouldReturn` Right ()
                mustLoad manager "lyocell-v2"
                processKeysOf manager "lyocell-v2" `shouldReturn` keys

        it "modifies no original's data, where a copy of it modifies its own" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge milled]
                (void <$> copyDatabase manager "lyocell" "lyocell-v2") `shouldReturn` Right ()
                configs <- readTVarIO (dmAvailableDbs manager)
                let originalOfDb known name = maybe (pure Nothing) (fmap modificationOriginal . databaseModification known) (M.lookup name known)
                originalOfDb configs "lyocell" `shouldReturn` Nothing
                originalOfDb configs "lyocell-v2" `shouldReturn` Just "lyocell"
                -- Its data are still the original's once the original is gone.
                forM_ ["lyocell", "lyocell-v2"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                removeDatabase manager "lyocell" `shouldReturn` Right ()
                remaining <- readTVarIO (dmAvailableDbs manager)
                originalOfDb remaining "lyocell-v2" `shouldReturn` Just "lyocell"

        it "packages a changed copy for another Volca on its original's files" $
            withBakeryAndMill $ \_ manager -> do
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "mill" noOrigin nothingStated CreateActivities [porridge milled]
                (void <$> copyDatabase manager "mill" "mill-v2") `shouldReturn` Right ()
                let replaysOn = \case
                        Right Replay{rpJournal = Shipped{shReplays = OnOriginal files}} -> Just (frOriginal files)
                        _ -> Nothing
                    packagedOn name = do
                        known <- readTVarIO (dmAvailableDbs manager)
                        maybe (pure (Left "absent")) (workPackage known) (M.lookup name known)
                (replaysOn <$> packagedOn "mill-v2") `shouldReturn` Just "mill"
                -- The original cannot go while the copy reads its files, so the package never names the copy in its place.
                forM_ ["bakery", "mill", "mill-v2"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                removeDatabase manager "mill" >>= (`shouldSatisfy` failsWith "read its files") . void

        it "does not load while a database it depends on is missing, rather than link elsewhere" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                unloadDatabase manager "lyocell" `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcDepends = Settled Clicked ["mill", "granary"]}) "lyocell")
                loadDatabase manager "lyocell" >>= (`shouldSatisfy` failsWith "depends on granary, which this engine does not hold") . void

        it "loads with all that it needs, each database after those it needs itself" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                (void <$> createDatabase manager "jacket" ["lyocell"]) `shouldReturn` Right ()
                forM_ ["bakery", "jacket", "lyocell", "mill"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                (fmap (\(_, needed) -> [name | DepLoaded name <- needed]) <$> loadDatabase manager "jacket") `shouldReturn` Right ["mill", "lyocell"]
                M.keys <$> readTVarIO (dmLoadedDbs manager) `shouldReturn` ["jacket", "lyocell", "mill"]

        it "does not load a dependency loaded for another while its own is missing" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                (void <$> createDatabase manager "jacket" ["lyocell"]) `shouldReturn` Right ()
                forM_ ["bakery", "jacket", "lyocell", "mill"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcDepends = Settled Clicked ["mill", "granary"]}) "lyocell")
                loadDatabase manager "jacket" >>= (`shouldSatisfy` failsWith "lyocell depends on granary, which this engine does not hold") . void
                M.member "lyocell" <$> readTVarIO (dmLoadedDbs manager) `shouldReturn` False

        it "refuses databases that need each other, rather than load one after the other without end" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                (void <$> createDatabase manager "jacket" ["lyocell"]) `shouldReturn` Right ()
                forM_ ["bakery", "jacket", "lyocell", "mill"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcDepends = Settled Clicked ["jacket"]}) "lyocell")
                void <$> loadDatabase manager "jacket" `shouldReturn` Left "jacket depends on lyocell, which is not loaded: load lyocell first. lyocell did not load: lyocell depends on jacket, which is not loaded: load jacket first."

        it "tries once a database that two others need, and says once why it does not load" $
            withBakeryAndMill $ \_ manager -> do
                forM_ ["lyocell", "viscose"] $ \name -> (void <$> createDatabase manager name ["mill"]) `shouldReturn` Right ()
                (void <$> createDatabase manager "jacket" ["lyocell", "viscose"]) `shouldReturn` Right ()
                forM_ ["bakery", "jacket", "lyocell", "viscose", "mill"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcDepends = Settled Clicked ["granary"]}) "mill")
                refused <- fromLeft "" <$> loadDatabase manager "jacket"
                T.count "mill did not load" refused `shouldBe` 1

        it "loads with a database in preparation those it was linked to, which its configuration does not name yet" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> addDependencyToStaged manager (DependencyEdit "bakery" "mill")) `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcDepends = Unsettled}) "bakery")
                unloadDatabase manager "mill" `shouldReturn` Right ()
                (fmap (\(_, needed) -> [name | DepLoaded name <- needed]) <$> loadDatabase manager "bakery") `shouldReturn` Right ["mill"]

        it "does not finalize a staged dependency of another once its own dependency is gone" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "jacket" ["bakery"]) `shouldReturn` Right ()
                unloadDatabase manager "jacket" `shouldReturn` Right ()
                (void <$> addDependencyToStaged manager (DependencyEdit "bakery" "mill")) `shouldReturn` Right ()
                unloadDatabase manager "mill" `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.delete "mill")
                loadDatabase manager "jacket" >>= (`shouldSatisfy` failsWith "bakery depends on mill, which this engine does not hold") . void
                M.member "bakery" <$> readTVarIO (dmLoadedDbs manager) `shouldReturn` False

        it "sets up a database read from its files on what remains when a dependency is gone, then loads it" $
            withBakeryAndMill $ \_ manager -> do
                unloadDatabase manager "bakery" `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcDepends = Settled Clicked ["mill", "granary"]}) "bakery")
                loadDatabase manager "bakery" >>= (`shouldSatisfy` failsWith "depends on granary") . void
                (void <$> getDatabaseSetupInfo manager "bakery") `shouldReturn` Right ()
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "granary")) `shouldReturn` Right ()
                mustLoad manager "bakery"

        it "loads a database with a history once a database of its missing dependency's name is uploaded" $
            withBakeryAndMill $ \dataRoot _ -> do
                writeUpload dataRoot "granary" [] [datasetBuying 3 "barley" "kg" []]
                before <- initDatabaseManager defaultConfig UseCache
                forM_ ["mill", "granary"] (mustLoad before)
                (void <$> createDatabase before "lyocell" ["mill", "granary"]) `shouldReturn` Right ()
                -- Taken away by hand, as an engine before this one let a dependency be deleted.
                removeDirectoryRecursive (homeOf dataRoot "granary")
                stranded <- initDatabaseManager defaultConfig UseCache
                loadDatabase stranded "lyocell" >>= (`shouldSatisfy` failsWith "upload a database under that name first") . void
                writeUpload dataRoot "granary" [] [datasetBuying 3 "barley" "kg" []]
                restored <- initDatabaseManager defaultConfig UseCache
                mustLoad restored "lyocell"

        it "keeps a database while another depends on it, until it is taken out of their dependencies" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                (void <$> addDependencyToStaged manager (DependencyEdit "bakery" "mill")) `shouldReturn` Right ()
                forM_ ["lyocell", "mill"] $ \name -> unloadDatabase manager name `shouldReturn` Right ()
                removeDatabase manager "mill" >>= (`shouldSatisfy` failsWith "bakery, lyocell depend on it") . void
                removeDatabase manager "lyocell" `shouldReturn` Right ()
                mustLoad manager "bakery"
                (void <$> removeDependencyFromStaged manager (DependencyEdit "bakery" "mill")) `shouldReturn` Right ()
                unloadDatabase manager "mill" `shouldReturn` Right ()
                removeDatabase manager "mill" `shouldReturn` Right ()

        it "is made again from its work package under another name, its processes the same once loaded" $
            withBakeryAndMill $ \dataRoot manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge milled]
                -- Packaged where the mill was named otherwise: found here by its release.
                let flour = Release{releaseName = "Flour", releaseVersion = "1", releaseSystemModel = Nothing}
                    work = Work{wkJournal = "", wkRelink = Nothing, wkLicence = LicenceUnstated, wkDepends = [Dependency "flour-mill" (Declared flour)], wkOrigin = NoOrigin}
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcRelease = Just flour}) "mill")
                (fmap (map rtHere . arDepends . imArrival) <$> importWork manager (Naming "lyocell again" Nothing) (savingOnly (journalFrom (homeOf dataRoot "lyocell"))) work) `shouldReturn` Right ["mill"]
                mustLoad manager "lyocell-again"
                again <- processKeysOf manager "lyocell-again"
                again `shouldNotBe` []
                processKeysOf manager "lyocell" `shouldReturn` again

        it "is made again on its original's files from its work package, its processes the same once loaded" $
            withBakeryAndMill $ \dataRoot manager -> do
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "mill" noOrigin nothingStated CreateActivities [porridge milled]
                let work = Work{wkJournal = "", wkRelink = Nothing, wkLicence = LicenceUnstated, wkDepends = [], wkOrigin = AnOriginal (ReplaysOn (Dependency "mill" (Undeclared "mill")) ReadDeclared Nothing)}
                (fmap (fmap orHere . arOrigin . imArrival) <$> importWork manager (Naming "mill again" Nothing) (savingOnly (journalFrom (homeOf dataRoot "mill"))) work) `shouldReturn` Right (Just "mill")
                -- Written on no database, it links to none, rather than to whatever is loaded beside it.
                fmap dcDepends . M.lookup "mill-again" <$> readTVarIO (dmAvailableDbs manager) `shouldReturn` Just (Settled Clicked [])
                keptFor "mill-again" `shouldReturn` Just (Kept ByClick [])
                mustLoad manager "mill-again"
                again <- processKeysOf manager "mill-again"
                processKeysOf manager "mill" `shouldReturn` again

        it "is made again on the original's files its work package carries, beside it under a free name" $
            withBakeryAndMill $ \dataRoot manager -> do
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "mill" noOrigin nothingStated CreateActivities [porridge milled]
                -- Packaged as earlier engines did a database edited in place too: its original bears the very name the import must not take.
                (void <$> copyDatabase manager "mill" "mill-v2") `shouldReturn` Right ()
                configs <- readTVarIO (dmAvailableDbs manager)
                let copied = configs M.! "mill-v2"
                    packaged = CrateInput{ciName = "Mill", ciDescription = Nothing, ciPublished = fromGregorian 2026 12 17, ciLicence = LicenceUnstated, ciRequires = [], ciChanges = Just Changes{chReport = "# Changes\n", chOriginal = Just (Original "mill" Nothing)}}
                Right replay <- workPackage configs copied
                -- A matrix cache lies beside the data, below the home: another database's, which must not travel.
                BL.writeFile (homeOf dataRoot "mill" </> "data" </> "volca.cache.mill-copy.bin.zst") "cache"
                Right original <- filesOf (configs M.! "mill")
                filter (("volca.cache." `isInfixOf`) . T.pack) (ogFiles original) `shouldBe` []
                Right carried <- carryingOriginal configs copied replay
                bytes <- runConduit (packageWork packaged carried .| sinkLazy)
                withSystemTempDirectory "package" $ \dir -> do
                    let upload = dir </> "upload"
                    BL.writeFile upload bytes
                    Right (Just (WorkPackage work)) <- openPackage upload
                    imported <- importWork manager (Naming "mill again" Nothing) Intake{inRoom = const (pure Nothing), inSaveWork = saveWork upload work, inSaveOriginal = saveCarried upload} work
                    (fmap (\o -> (orHere o, orCarried o)) . arOrigin . imArrival <$> imported) `shouldBe` Right (Just ("mill-original", True))
                -- The original's home holds its files and none of the engine's own.
                doesFileExist (homeOf dataRoot "mill-original" </> "journal.jsonl") `shouldReturn` False
                fmap dcDisplayName . M.lookup "mill-again" <$> readTVarIO (dmAvailableDbs manager) `shouldReturn` Just "mill again"
                mustLoad manager "mill-again"
                again <- processKeysOf manager "mill-again"
                processKeysOf manager "mill" `shouldReturn` again

        it "comes back from its package as one database, never edited, relink mapping included" $
            withBakeryAndMill $ \dataRoot manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                before <- M.keysSet <$> readTVarIO (dmAvailableDbs manager)
                (imported, asked) <- importedFrom manager (needing [Dependency "mill" (Undeclared "mill")]) =<< packagedFrom manager "bakery"
                after <- M.keysSet <$> readTVarIO (dmAvailableDbs manager)
                Set.difference after before `shouldBe` Set.singleton "bakery-again"
                (arOrigin . imArrival <$> imported) `shouldBe` Right Nothing
                asked `shouldBe` [1]
                mapping <- BL.readFile (homeOf dataRoot "bakery" </> "relink.csv")
                BL.readFile (homeOf dataRoot "bakery-again" </> "relink.csv") `shouldReturn` mapping
                mustLoad manager "bakery-again"
                suppliersOf manager "bakery-again" `shouldReturn` Set.singleton "mill"
                processKeysOf manager "bakery" >>= (processKeysOf manager "bakery-again" `shouldReturn`)
                emissionsBy manager "bakery" >>= (emissionsBy manager "bakery-again" `shouldReturn`)
                -- From its own meta.toml, once restarted.
                restarted <- initDatabaseManager defaultConfig UseCache
                forM_ ["mill", "bakery-again"] (mustLoad restarted)
                suppliersOf restarted "bakery-again" `shouldReturn` Set.singleton "mill"
                fmap dcSource . M.lookup "bakery-again" <$> readTVarIO (dmAvailableDbs restarted) `shouldReturn` Just Nothing

        it "comes back from its package as one database, edited in place, with its history" $
            withBakeryAndMill $ \dataRoot manager -> do
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "mill" noOrigin nothingStated CreateActivities [porridge milled]
                before <- M.keysSet <$> readTVarIO (dmAvailableDbs manager)
                (imported, _) <- importedFrom manager (needing []) =<< packagedFrom manager "mill"
                (imOriginal <$> imported) `shouldBe` Right Nothing
                after <- M.keysSet <$> readTVarIO (dmAvailableDbs manager)
                Set.difference after before `shouldBe` Set.singleton "bakery-again"
                mustLoad manager "bakery-again"
                processKeysOf manager "mill" >>= (processKeysOf manager "bakery-again" `shouldReturn`)
                let changes name = fmap (map jeOp) <$> readJournal (homeOf dataRoot name)
                changes "mill" >>= (changes "bakery-again" `shouldReturn`)
                (fmap length <$> changes "bakery-again") `shouldReturn` Right 1

        it "is kept in a cache once imported and loaded, never edited" $
            withBakeryAndMill $ \dataRoot manager -> do
                (imported, _) <- importedFrom manager (needing []) =<< packagedFrom manager "mill"
                (imName <$> imported) `shouldBe` Right "bakery-again"
                mustLoad manager "bakery-again"
                doesFileExist (cacheOf (homeOf dataRoot "bakery-again") "bakery-again") `shouldReturn` True

        it "gives the same files, reading, mapping and journal when packaged again after an import" $
            withBakeryAndMill $ \_ manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                let input = needing [Dependency "mill" (Undeclared "mill")]
                    said work = (wkJournal work, wkRelink work, (\c -> (caFiles c, caDataPath c, caReading c)) <$> workCarries work)
                first' <- packagedFrom manager "bakery"
                (imName <$>) . fst <$> importedFrom manager input first' `shouldReturn` Right "bakery-again"
                mustLoad manager "bakery-again"
                again <- packagedFrom manager "bakery-again"
                departed <- openedWork input first'
                (said <$> openedWork input again) `shouldReturn` said departed
                (length . caFiles <$> workCarries departed) `shouldBe` Just 2

        it "travels when its files lie at the root of its home, leaving the engine files behind" $
            withBakeryAt "" $ \_ manager -> do
                relinkDatabaseWithMapping manager "bakery" "mill" barleyIsMilled >>= (`shouldSatisfy` isRight)
                replay <- packagedFrom manager "bakery"
                ownFilesOf replay `shouldSatisfy` maybe False (\files -> length files == 2 && all (T.isPrefixOf "process_" . T.pack) files)
                (imported, _) <- importedFrom manager (needing [Dependency "mill" (Undeclared "mill")]) replay
                (imName <$> imported) `shouldBe` Right "bakery-again"
                mustLoad manager "bakery-again"
                processKeysOf manager "bakery" >>= (processKeysOf manager "bakery-again" `shouldReturn`)

        it "comes back from its package empty, created and never written" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                (imported, _) <- importedFrom manager (needing [Dependency "mill" (Undeclared "mill")]) =<< packagedFrom manager "lyocell"
                (imName <$> imported) `shouldBe` Right "bakery-again"
                fmap dcReading . M.lookup "bakery-again" <$> readTVarIO (dmAvailableDbs manager) `shouldReturn` Just FromJournal
                mustLoad manager "bakery-again"
                processKeysOf manager "bakery-again" `shouldReturn` []

        it "packages a parent nothing was changed in, on the files of its original kept whole" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> copyDatabase manager "mill" "mill-whole") `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcReading = FromFiles ReadWhole}) "mill-whole")
                work <- openedWork (needing []) =<< packagedFrom manager "mill-whole"
                wkOrigin work `shouldBe` AnOriginal (ReplaysOn (Dependency "mill" (Undeclared "mill")) ReadWhole Nothing)

        it "packages a copy nothing was changed in, naming the release of its original" $
            withBakeryAndMill $ \_ manager -> do
                let flour = Release{releaseName = "Flour", releaseVersion = "1", releaseSystemModel = Just "cut-off"}
                (void <$> copyDatabase manager "mill" "mill-v2") `shouldReturn` Right ()
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\c -> c{dcRelease = Just flour}) "mill")
                work <- openedWork (needing []) =<< packagedFrom manager "mill-v2"
                wkOrigin work `shouldBe` AnOriginal (ReplaysOn (Dependency "mill" (Declared flour)) ReadDeclared Nothing)

        it "has no package while its files are not on the disk, or their folder is empty" $
            withBakeryAndMill $ \dataRoot manager -> do
                let refused = do
                        known <- readTVarIO (dmAvailableDbs manager)
                        workPackage known (known M.! "bakery") >>= (`shouldSatisfy` failsWith "are not on this engine's disk") . void
                removeDirectoryRecursive (homeOf dataRoot "bakery" </> "data")
                refused
                createDirectoryIfMissing True (homeOf dataRoot "bakery" </> "data")
                refused

        it "has no package while a file of its takes a name the engine keeps, in another case" $
            withBakeryAt "" $ \dataRoot manager -> do
                -- Not Meta.toml: a disk that ignores case would write it over the engine's own.
                TIO.writeFile (homeOf dataRoot "bakery" </> "Relink.csv") "the bakery's own"
                known <- readTVarIO (dmAvailableDbs manager)
                workPackage known (known M.! "bakery") >>= (`shouldSatisfy` failsWith "Relink.csv") . void

        it "says in its status what its package carries" $
            withBakeryAndMill $ \dataRoot manager -> do
                (void <$> copyDatabase manager "mill" "mill-v2") `shouldReturn` Right ()
                (void <$> createDatabase manager "lyocell" ["mill"]) `shouldReturn` Right ()
                removeDirectoryRecursive (homeOf dataRoot "bakery" </> "data")
                statuses <- listDatabases manager
                M.map (first (const ())) (M.fromList [(dsName s, dsPackage s) | s <- statuses])
                    `shouldBe` M.fromList
                        [ ("mill", Right OfferItsFiles)
                        , ("mill-v2", Right (OfferOriginal PackageOriginal{poName = "mill", poDisplayName = "mill", poRefusal = Nothing}))
                        , ("lyocell", Right OfferJournalAlone)
                        , ("bakery", Left ())
                        ]

        it "refuses a package hiding a file under a name the engine keeps, and writes nothing" $
            withBakeryAndMill $ \dataRoot manager ->
                -- No file of a Windows disk ends in a dot, so none can be packaged there.
                forM_ (["journal.jsonl", "relink.csv", "Meta.toml", "scenarios/journal.jsonl", "data/volca.cache.bakery-again.bin.zst"] <> ["meta.toml." | os /= "mingw32"]) $ \planted ->
                    withSystemTempDirectory "planted" $ \dir -> do
                        createDirectoryIfMissing True (takeDirectory (dir </> planted))
                        writeDatasets (dir </> "data") bakery
                        -- Listed before the file is planted: on Windows, one planted among them would be there under two names.
                        data' <- map ("data" </>) <$> listDirectory (dir </> "data")
                        TIO.writeFile (dir </> planted) "planted"
                        let files = OriginalFiles{ogRoot = dir, ogFiles = Set.toList (Set.insert planted (Set.fromList data')), ogDataPath = "data", ogDisplayName = "Bakery", ogReading = "declared"}
                            ofOriginal = OnOriginal FilesRead{frOriginal = "granary", frRelease = Nothing, frReading = "declared", frPatches = Nothing, frCarried = Just files}
                        forM_ [OnItsFiles files, ofOriginal] $ \replays -> do
                            (imported, _) <- importedFrom manager (needing []) (replayedOn replays)
                            first importRefusalText (void imported) `shouldSatisfy` failsWith "a name the engine keeps for itself"
                            forM_ ["bakery-again", "granary"] $ \name -> doesDirectoryExist (homeOf dataRoot name) `shouldReturn` False

        it "leaves behind the flows the engine keeps read beside an ILCD folder's, when it leaves as when it arrives" $
            withBakeryAndMill $ \dataRoot manager -> do
                files <- filesOfBakery dataRoot
                let kept = "data" </> "flows" </> ".volca.flows.v4.cache.zst"
                createDirectoryIfMissing True (takeDirectory (homeOf dataRoot "bakery" </> kept))
                TIO.writeFile (homeOf dataRoot "bakery" </> kept) "planted"
                (fmap Set.fromList . ownFilesOf <$> packagedFrom manager "bakery") `shouldReturn` Just (Set.fromList (ogFiles files))
                -- Engines up to 0.21.0 let it travel: their packages still arrive.
                (imported, _) <- importedFrom manager (needing [Dependency "mill" (Undeclared "mill")]) (replayedOn (OnItsFiles files{ogFiles = kept : ogFiles files}))
                first importRefusalText (void imported) `shouldBe` Right ()
                doesFileExist (homeOf dataRoot "bakery-again" </> kept) `shouldReturn` False

        it "refuses a package carrying its own files whose dependency is missing, or held twice, and writes nothing" $
            withBakeryAndMill $ \dataRoot manager -> do
                files <- filesOfBakery dataRoot
                let flour = Release{releaseName = "Flour", releaseVersion = "1", releaseSystemModel = Nothing}
                    refusedNeeding needed said = do
                        (imported, _) <- importedFrom manager (needing [needed]) (replayedOn (OnItsFiles files))
                        first importRefusalText (void imported) `shouldSatisfy` failsWith said
                        doesDirectoryExist (homeOf dataRoot "bakery-again") `shouldReturn` False
                refusedNeeding (Dependency "granary" (Undeclared "Granary")) "Granary, under the name granary"
                atomically $ modifyTVar' (dmAvailableDbs manager) (M.map (\c -> c{dcRelease = Just flour}))
                refusedNeeding (Dependency "flour-mill" (Declared flour)) "held here by bakery and mill"

        it "derives a parent from a database imported unedited without saying edits stay behind" $
            withBakeryAndMill $ \dataRoot manager -> do
                files <- filesOfBakery dataRoot
                (imported, _) <- importedFrom manager (needing []) (replayedOn (OnItsFiles files))
                (imName <$> imported) `shouldBe` Right "bakery-again"
                mustLoad manager "bakery-again"
                said <- logOf "bakery-again stay behind" $ do
                    -- Refused only once read again whole: no process of the bakery has several products.
                    deriveDatabase manager "bakery-again" "bakery-whole" AsParent >>= (`shouldSatisfy` failsWith "kept no process") . void
                said `shouldBe` []

        it "carries none of the engine's own files of its original, and refuses a link that leads out of them" $
            withBakeryAndMill $ \dataRoot manager -> do
                milled <- head' <$> processKeysOf manager "mill"
                _ <- writeActivities manager "mill" noOrigin nothingStated CreateActivities [porridge milled]
                configs <- readTVarIO (dmAvailableDbs manager)
                let mill = configs M.! "mill"
                Right carried <- filesOf mill
                filter (`elem` ["meta.toml", "journal.jsonl", "journal.applied"]) (ogFiles carried) `shouldBe` []
                ogFiles carried `shouldSatisfy` (not . null)
                TIO.writeFile (dataRoot </> "outside.txt") "not the mill's"
                createFileLink (dataRoot </> "outside.txt") (homeOf dataRoot "mill" </> "leak.spold")
                filesOf mill >>= (`shouldSatisfy` either (T.isInfixOf "leak.spold is a link") (const False)) . void

        it "refuses a work package whose dependency this engine does not hold, and writes nothing" $
            withBakeryAndMill $ \dataRoot manager -> do
                let work = Work{wkJournal = "", wkRelink = Nothing, wkLicence = LicenceUnstated, wkDepends = [Dependency "granary" (Undeclared "Granary")], wkOrigin = NoOrigin}
                importWork manager (Naming "lyocell" Nothing) (savingOnly (const (pure (Right ())))) work >>= (`shouldSatisfy` failsWith "Granary, under the name granary") . first importRefusalText . void
                doesDirectoryExist (homeOf dataRoot "lyocell") `shouldReturn` False

        it "refuses a work package whose journal this engine does not read, and takes its home away" $
            withBakeryAndMill $ \dataRoot manager -> do
                let work = Work{wkJournal = "", wkRelink = Nothing, wkLicence = LicenceUnstated, wkDepends = [Dependency "mill" (Undeclared "mill")], wkOrigin = NoOrigin}
                    newer home = Right () <$ TIO.writeFile (home </> "journal.jsonl") "{\"v\":999,\"at\":\"2026-12-01T10:00:00Z\",\"op\":\"edit\"}\n"
                importWork manager (Naming "lyocell" Nothing) (savingOnly newer) work >>= (`shouldSatisfy` failsWith "journal does not read") . first importRefusalText . void
                doesDirectoryExist (homeOf dataRoot "lyocell") `shouldReturn` False

        it "does not take over a home left on disk that no registry names" $
            -- A meta.toml this engine cannot read leaves its database out of
            -- the registry, its files and journal still there.
            withBakeryAndMill $ \dataRoot manager -> do
                createDirectoryIfMissing True (homeOf dataRoot "lyocell")
                TIO.writeFile (homeOf dataRoot "lyocell" </> "journal.jsonl") "kept\n"
                createDatabase manager "lyocell" ["mill"] >>= (`shouldSatisfy` failsWith "already exists") . void
                TIO.readFile (homeOf dataRoot "lyocell" </> "journal.jsonl") `shouldReturn` "kept\n"

        it "is refused a dependency not loaded, or a name taken" $
            withBakeryAndMill $ \_ manager -> do
                createDatabase manager "lyocell" ["nowhere"] >>= (`shouldSatisfy` failsWith "Load nowhere first") . void
                createDatabase manager "bakery" ["mill"] >>= (`shouldSatisfy` failsWith "already exists") . void

    describe "a process of several products" $ do
        let severalProducts = writtenFactory (SharedByProperty Price (perKilogram <$> threeMade))
            alone product' = writtenFactory (oneProduct product' 1 "kg")
            molassesFirst = writtenFactory (SharedByProperty Price (perKilogram <$> AtLeastTwo molassesMade sugarMade [pulpMade]))
            withStudy act = withStudyRefusing (\manager _ -> act manager)
            -- What a write is refused for, the journal and the processes found as they were.
            withStudyRefusing act = withBakeryAndMill $ \dataRoot manager -> do
                (void <$> createDatabase manager "study" []) `shouldReturn` Right ()
                act manager $ \verb activity -> do
                    let kept = (,) <$> readJournal (homeOf dataRoot "study") <*> processKeysOf manager "study"
                    before <- kept
                    answer <- writeActivities manager "study" noOrigin nothingStated verb [activity]
                    kept `shouldReturn` before
                    pure (either refusalMessage (const "written") answer)

        it "answers the identifier of each product, and comes back from its journal" $
            withStudy $ \manager -> do
                writtenIn manager "study" [molassesFirst]
                    `shouldReturn` [processRefText (ProcessRef (authoredActivityUUID "Sugar factory" "FR") (authoredProductUUID name "kg")) | name <- ["molasses", "white sugar", "dried pulp"]]
                written <- loadedAs manager "study"
                restarted <- initDatabaseManager defaultConfig NoCache
                mustLoad restarted "study"
                loadedAs restarted "study" >>= sameProcesses written

        it "is not written beside a process of the same name and place, nor one beside it" $ do
            withStudyRefusing $ \manager refusedFor -> do
                void (writtenIn manager "study" [alone "white sugar"])
                refusedFor CreateActivities severalProducts
                    `shouldReturn` "Already in this database: Sugar factory (FR), which makes white sugar: change its products instead of writing it again"
            withStudyRefusing $ \manager refusedFor -> do
                void (writtenIn manager "study" [molassesFirst])
                forM_ [alone "white sugar", alone "syrup", molassesFirst] $ \again ->
                    refusedFor CreateActivities again
                        `shouldReturn` "Already in this database: Sugar factory (FR), which makes molasses, white sugar and dried pulp: change its products instead of writing it again"

        it "is suggested, not required, when one product is written after another" $
            withStudy $ \manager -> do
                void (writtenIn manager "study" [alone "white sugar"])
                second <- writeActivities manager "study" noOrigin nothingStated CreateActivities [alone "molasses"]
                fmap wrWarnings (first refusalMessage second) `shouldBe` Right ["Sugar factory (FR) already makes white sugar: this is another process, with its own lines."]
                length <$> processKeysOf manager "study" `shouldReturn` 2

        it "is refused by a database that keeps such processes whole for its children" $
            withStudyRefusing $ \manager refusedFor -> do
                atomically $ modifyTVar' (dmLoadedDbs manager) (M.adjust (\loaded -> loaded{ldConfig = (ldConfig loaded){dcReading = FromFiles ReadWhole}}) "study")
                refusedFor CreateActivities severalProducts
                    `shouldReturn` "This database keeps its processes of several products whole, for its children to divide. Write this one in another database."
                void (writtenIn manager "study" [writtenFactory (OneProduct (perKilogram sugarMade))])
                before <- loadedAs manager "study"
                given <- setProducts manager "study" noOrigin nothingStated writtenKey (aaProducts severalProducts)
                first refusalMessage (void given)
                    `shouldBe` Left "This database keeps its processes of several products whole, for its children to divide. Write this one in another database."
                loadedAs manager "study" >>= sameProcesses before

        it "does not replace a process of one product" $
            withStudyRefusing $ \manager refusedFor -> do
                key <- head' <$> writtenIn manager "study" [alone "white sugar"]
                refusedFor (ReplaceActivity key) severalProducts
                    `shouldReturn` "A process is replaced by one of the same single product: change its products by an edit."

        it "keeps a correction made on the whole, after a restart from the journal too" $
            withWholeProcess $ \manager whole -> do
                let limes = [processRefText key | (key, act) <- zip (map (uncurry ProcessRef) (V.toList (dbProcessIdTable whole))) (V.toList (dbActivities whole)), activityName act == aaName kiln]
                    limeOf db = [techAmount ex | block <- M.elems (dbBlocks db), ex@TechnosphereExchange{techRole = Input} <- exchanges (blWhole block)]
                factory <- maybe (fail "no whole process") (pure . UUID.toText) (listToMaybe (M.keys (dbBlocks whole)))
                limeOf whole `shouldBe` [0.02]
                outcome <- editActivities manager "bakery" noOrigin nothingStated (pure (factory, [SetAmount (SelectInput lime) 0.03 FromCall KeepSpread | lime <- limes]))
                void (first refusalMessage outcome) `shouldBe` Right ()
                edited <- loadedAs manager "bakery"
                limeOf edited `shouldBe` [0.03]
                restarted <- initDatabaseManager defaultConfig NoCache
                mustLoad restarted "bakery"
                loadedAs restarted "bakery" >>= sameProcesses edited

        it "keeps the products it was given after an edit of its bare identifier, and a correction made since, after a restart from the journal too" $
            withBakeryAndMill $ \_ manager -> do
                limed <- head' <$> writtenIn manager "bakery" [kiln]
                sugar <- writtenIn manager "bakery" [(factoryUsing limed){aaProducts = OneProduct (perKilogram sugarMade)}]
                let factory = UUID.toText (authoredActivityUUID "Sugar factory" "FR")
                    limeOf amount = editActivities manager "bakery" noOrigin nothingStated (pure (factory, [SetAmount (SelectInput limed) amount FromCall KeepSpread]))
                (first refusalMessage . void <$> limeOf 0.03) `shouldReturn` Right ()
                given <- setProducts manager "bakery" noOrigin nothingStated factory (SharedByProperty Price (perKilogram <$> threeMade))
                fmap (take 1 . erProducts) (first refusalMessage given) `shouldBe` Right sugar
                (first refusalMessage . void <$> limeOf 0.04) `shouldReturn` Right ()
                corrected <- loadedAs manager "bakery"
                M.size (dbBlocks corrected) `shouldBe` 1
                restarted <- initDatabaseManager defaultConfig NoCache
                mustLoad restarted "bakery"
                loadedAs restarted "bakery" >>= sameProcesses corrected

        it "keeps its supplier in another database once shared otherwise, and scores as if written so from the start" $
            withBakeryAndMill $ \_ manager -> do
                milled <- head' <$> processKeysOf manager "mill"
                let byPrice = SharedByProperty Price (perKilogram <$> threeMade)
                    byMass = SharedByProperty WetMass (perKilogram <$> threeMade)
                    writtenAs name products = do
                        (void <$> createDatabase manager name ["mill"]) `shouldReturn` Right ()
                        void (writtenIn manager name [(factoryUsing milled){aaProducts = products}])
                    linksOf name = dbCrossDBLinks <$> loadedAs manager name
                    suppliers = map (\link -> (cdlSourceDatabase link, processRefText (ProcessRef (cdlSupplierActUUID link) (cdlSupplierProdUUID link))))
                writtenAs "study" byPrice
                writtenAs "by-mass" byMass
                priced <- emittedByEach manager "study"
                priced `shouldSatisfy` all (> 0)
                given <- setProducts manager "study" noOrigin nothingStated writtenKey (withoutPrices byMass)
                first refusalMessage (void given) `shouldBe` Right ()
                links <- linksOf "study"
                suppliers links `shouldBe` replicate 3 ("mill", milled)
                linksOf "by-mass" `shouldReturn` links
                shared <- emittedByEach manager "study"
                shared `shouldNotBe` priced
                emittedByEach manager "by-mass" `shouldReturn` shared

        it "leaves nothing behind when deleted with what consumes it, after a restart from the journal too" $
            withWholeProcess $ \manager whole -> do
                let consumers = [processRefText key | (key, act) <- zip (map (uncurry ProcessRef) (V.toList (dbProcessIdTable whole))) (V.toList (dbActivities whole)), activityName act `elem` ["porridge", "Sugar factory"]]
                length consumers `shouldBe` 4
                (void <$> deleteActivitiesInDB manager "bakery" noOrigin (deleteIds consumers)) `shouldReturn` Right ()
                without <- loadedAs manager "bakery"
                M.size (dbBlocks without) `shouldBe` 0
                restarted <- initDatabaseManager defaultConfig NoCache
                mustLoad restarted "bakery"
                loadedAs restarted "bakery" >>= sameProcesses without

        it "is the same database after a restart, from its cache and from its journal" $
            withWholeProcess $ \manager whole -> do
                scored <- emittedByEach manager "bakery"
                scored `shouldSatisfy` all (> 0)
                uploads <- getDatabaseUploadsDir
                let restart = do
                        restarted <- initDatabaseManager defaultConfig UseCache
                        mustLoad restarted "granary"
                        fromCache <- logOf "Matrix cache loaded" (mustLoad restarted "bakery")
                        loadedAs restarted "bakery" >>= sameProcesses whole
                        emittedByEach restarted "bakery" `shouldReturn` scored
                        pure (length fromCache)
                restart `shouldReturn` 1
                removeFile (cacheOf (uploads </> "bakery") "bakery")
                restart `shouldReturn` 0

        it "travels with a copy, and with its package" $
            withWholeProcess $ \manager whole -> do
                scored <- emittedByEach manager "bakery"
                (void <$> copyDatabase manager "bakery" "bakery-mine") `shouldReturn` Right ()
                (imported, _) <- importedFrom manager (needing [Dependency "granary" (Undeclared "granary")]) =<< packagedFrom manager "bakery"
                (imName <$> imported) `shouldBe` Right "bakery-again"
                mustLoad manager "bakery-again"
                restarted <- initDatabaseManager defaultConfig NoCache
                forM_ ["granary", "bakery-mine", "bakery-again"] (mustLoad restarted)
                forM_ [(engine, name) | engine <- [manager, restarted], name <- ["bakery-mine", "bakery-again"]] $ \(engine, name) -> do
                    loadedAs engine name >>= sameProcesses whole
                    emittedByEach engine name `shouldReturn` scored

        it "is left alone by the changes of a copy, and leaves alone the copy when it changes" $
            withWholeProcess $ \manager whole -> do
                scored <- emittedByEach manager "bakery"
                (void <$> copyDatabase manager "bakery" "bakery-mine") `shouldReturn` Right ()
                (first refusalMessage . void <$> setProducts manager "bakery-mine" noOrigin nothingStated writtenKey (withoutPrices (SharedByProperty WetMass (perKilogram <$> threeMade)))) `shouldReturn` Right ()
                byMass <- loadedAs manager "bakery-mine"
                map blKey (M.elems (dbBlocks byMass)) `shouldBe` [By WetMass]
                loadedAs manager "bakery" >>= sameProcesses whole
                emittedByEach manager "bakery" `shouldReturn` scored
                (void <$> deleteActivitiesInDB manager "bakery" noOrigin (deleteIds factoryProducts)) `shouldReturn` Right ()
                without <- loadedAs manager "bakery"
                M.size (dbBlocks without) `shouldBe` 0
                loadedAs manager "bakery-mine" >>= sameProcesses byMass
                restarted <- initDatabaseManager defaultConfig NoCache
                forM_ [("bakery", without), ("bakery-mine", byMass)] $ \(name, expected) -> do
                    mustLoad restarted name
                    loadedAs restarted name >>= sameProcesses expected

        it "stays right beside another it buys from and sells to, both corrected then deleted in either order" $
            withWholeProcess $ \manager _ -> do
                fed <- writtenIn manager "bakery" [feedMill]
                limed <- processIdNamedIn manager "bakery" "kiln"
                let mill = authoredActivityUUID "Feed mill" "FR"
                    changing name process edits = (first refusalMessage . void <$> editActivities manager name noOrigin nothingStated (pure (process, edits))) `shouldReturn` Right ()
                    moreLime name = changing name writtenKey [SetAmount (SelectInput limed) 0.03 FromCall KeepSpread]
                    morePulp name = changing name (UUID.toText mill) [SetAmount (SelectInput (processRefText (madeHere "dried pulp"))) 3 FromCall KeepSpread]
                    deleting name ids = (void <$> deleteActivitiesInDB manager name noOrigin (deleteIds ids)) `shouldReturn` Right ()
                    linesOf name = concatMap (exchanges . blWhole) . M.elems . dbBlocks <$> loadedAs manager name
                    suppliers held = [techActivityLinkId ex | ex@TechnosphereExchange{techRole = Input} <- held]
                changing "bakery" writtenKey [AddExchange (AuthoredTechInput (fed !! 1) 0.1 Nothing Nothing Nothing) FromCall]
                (void <$> copyDatabase manager "bakery" "other") `shouldReturn` Right ()

                moreLime "bakery" >> morePulp "bakery"
                morePulp "other" >> moreLime "other"
                corrected <- loadedAs manager "bakery"
                loadedAs manager "other" >>= sameProcesses corrected
                -- What the products of each emit together is what its lines emit together.
                emitted <- M.fromList <$> (zip <$> processKeysOf manager "bakery" <*> emittedByEach manager "bakery")
                let together amounts = sum [amount * emitted M.! process | (process, amount) <- amounts]
                together (zip factoryProducts [1, 0.253, 0.373]) `shouldSatisfy` withinTolerance 1e-9 (together [(limed, 0.03), (fed !! 1, 0.1)])
                together (zip fed [1, 0.5]) `shouldSatisfy` withinTolerance 1e-9 (together [(processRefText (madeHere "dried pulp"), 3)])

                deleting "bakery" factoryProducts
                suppliers <$> linesOf "bakery" `shouldReturn` [Nothing]
                deleting "bakery" fed
                deleting "other" fed
                suppliers <$> linesOf "other" `shouldReturn` [listToMaybe [prActivity ref | Just ref <- [parseProcessRef limed]], Nothing]
                deleting "other" factoryProducts
                without <- loadedAs manager "bakery"
                M.size (dbBlocks without) `shouldBe` 0
                loadedAs manager "other" >>= sameProcesses without
                restarted <- initDatabaseManager defaultConfig NoCache
                forM_ ["bakery", "other"] $ \name -> do
                    mustLoad restarted name
                    loadedAs restarted name >>= sameProcesses without

        it "is deleted by the bare identifier of the whole, as by those of its products" $
            withWholeProcess $ \manager _ -> do
                (void <$> copyDatabase manager "bakery" "other") `shouldReturn` Right ()
                let deleting name request = fmap (\done -> (doRemoved done, doSpared done, doWarnings done)) <$> deleteActivitiesInDB manager name noOrigin request
                    factoryAlone = (deleteIds []){drIds = Nothing, drName = Just "Sugar factory"}
                    toldLast name = fmap (map (\line -> (hlSummary line, hlDetails line)) . take 1 . reverse . journalLines . carriedOwn) <$> databaseHistory manager name
                trial <- deleting "bakery" (deleteIds [writtenKey]){drRun = DryRun}
                deleting "bakery" factoryAlone{drRun = DryRun} `shouldReturn` trial
                deleting "bakery" factoryAlone{drKeep = [writtenKey], drRun = DryRun} `shouldReturn` Right (0, 0, [])
                deleting "bakery" (deleteIds []){drExtra = [writtenKey], drRun = DryRun} `shouldReturn` trial
                named <- deleting "bakery" (deleteIds (writtenKey : take 1 factoryProducts))
                named `shouldBe` trial
                deleting "other" (deleteIds factoryProducts) `shouldReturn` named
                fmap (\(removed, _, _) -> removed) named `shouldBe` Right 3
                toldLast "bakery" >>= (toldLast "other" `shouldReturn`)
                without <- loadedAs manager "bakery"
                M.size (dbBlocks without) `shouldBe` 0
                loadedAs manager "other" >>= sameProcesses without
                restarted <- initDatabaseManager defaultConfig NoCache
                mustLoad restarted "granary"
                mustLoad restarted "bakery"
                loadedAs restarted "bakery" >>= sameProcesses without

        it "tells in the history who wrote it, changed it and deleted it, each with the note they left" $
            withWholeProcess $ \manager _ -> do
                (void <$> createDatabase manager "study" []) `shouldReturn` Right ()
                [limed] <- writtenIn manager "study" [kiln]
                let by name = Origin (Just (Author ("account of " <> name) name)) (Just ThroughMcp)
                    saying note = Stated (noteFrom note) Nothing
                    done = (`shouldReturn` Right ()) . fmap (first refusalMessage . void)
                done (writeActivities manager "study" (by "ana") (saying "From the 2024 report") CreateActivities [factoryUsing limed])
                done (editActivities manager "study" (by "bea") (saying "Table 3") (pure (writtenKey, [SetAmount (SelectInput limed) 0.03 FromCall KeepSpread])))
                done (setProducts manager "study" (by "carl") (saying "The prices move too much") writtenKey (withoutPrices (SharedByProperty WetMass (perKilogram <$> threeMade))))
                let changes =
                        [ (Just "ana", Just "From the 2024 report", "Added 1 process", ["Sugar factory (FR), which makes white sugar, molasses and dried pulp, shared by price"])
                        , (Just "bea", Just "Table 3", "Edited \"Sugar factory\" (FR)", ["Input from \"kiln\" (FR): amount from 2.0e-2 set to 3.0e-2"])
                        , (Just "carl", Just "The prices move too much", "Changed the products of \"Sugar factory\" (FR)", ["shared by wet mass, was by price"])
                        ]
                    told = fmap (map (\line -> (authorHandle <$> hlBy line, noteText <$> hlNote line, hlSummary line, hlDetails line)) . drop 1 . journalLines . carriedOwn) <$> databaseHistory manager "study"
                told `shouldReturn` Right changes
                (void <$> deleteActivitiesInDB manager "study" (by "dora") (deleteIds factoryProducts){drStated = saying "Not ours"}) `shouldReturn` Right ()
                afterwards <- told >>= either (fail . T.unpack) pure
                -- What is deleted has no name left, only its identifiers.
                [(who, note) | (who, note, _, _) <- afterwards] `shouldBe` [(who, note) | (who, note, _, _) <- changes] <> [(Just "dora", Just "Not ours")]
                [(summary, length details) | (_, _, summary, details) <- drop 3 afterwards] `shouldBe` [("Deleted 3 processes", 3)]

    describe "a database that holds a process model" $ do
        it "keeps it when its dependencies change on its settings page, and in its cache" $
            withModel $ \manager -> do
                -- A database its journal writes is never read from its cache; one read from files is.
                readFromFiles manager "model"
                before <- heldModel manager
                (void <$> createDatabase manager "spare" []) `shouldReturn` Right ()
                (void <$> addDependencyToStaged manager (DependencyEdit "model" "spare")) `shouldReturn` Right ()
                (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()
                after <- heldModel manager
                Set.fromList (dbDependsOn after) `shouldBe` Set.fromList ["background", "spare"]
                after `holdsModelOf` before
                unloadDatabase manager "model" `shouldReturn` Right ()
                fromCache <- logOf "Matrix cache loaded" (mustLoad manager "model")
                length fromCache `shouldBe` 1
                heldModel manager >>= (`holdsModelOf` before)

        it "says on its settings page that a supplier of its model is gone, and searches none by name" $
            withModel $ \manager -> do
                withoutBackground manager
                missing <- dsiMissingSuppliers <$> setupOf manager "model"
                Set.fromList (map (\row -> (msReason row, msDetail row, msSupplierActivity row)) missing) `shouldBe` Set.singleton ("supplier_lost", Just "background", Nothing)
                sum [msCount row | row <- missing, msProductName row == "electricity"] `shouldBe` 1

        describe "written into an uploaded database" $ do
            it "comes back from its cache, and from its files and its journal once the cache is gone" $
                withEcoSpold1Database $ \manager home -> do
                    keys <- processKeysOf manager "bafu-like"
                    live <- storedCold manager
                    keysOf live `shouldSatisfy` ((== length keys + 1) . Set.size)
                    unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                    fromCache <- logOf "Matrix cache loaded" (mustLoad manager "bafu-like")
                    length fromCache `shouldBe` 1
                    uploadHeld manager >>= (`shouldHoldAs` live)
                    unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                    removeFile (cacheOf home "bafu-like")
                    mustLoad manager "bafu-like"
                    uploadHeld manager >>= (`shouldHoldAs` live)

            it "is not left out by its settings page, which is not prepared from the files alone" $
                withEcoSpold1Database $ \manager home -> do
                    live <- storedCold manager
                    unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                    removeFile (cacheOf home "bafu-like")
                    (void <$> getDatabaseSetupInfo manager "bafu-like") `shouldReturn` Left (SetupNotLoaded "bafu-like")
                    mustLoad manager "bafu-like"
                    uploadHeld manager >>= (`shouldHoldAs` live)

        -- Four lines buy from the background: the heat of the ginning is at zero, and asks for nothing.
        describe "once a supplier of the model is gone" $ do
            it "opens, says how many it lost, and refuses the score of what bought from them" $
                withModel $ \manager -> do
                    withoutBackground manager
                    (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()
                    info <- setupOf manager "model"
                    (dsiIsLoaded info, dsiIsReady info, dsiLostSuppliers info, dsiUnresolvedLinks info) `shouldBe` (True, True, 4, 0)
                    refusalOf manager "model" farmRef `shouldReturn` Just (ReachesCutoffs 1 ["compost"])

            it "still names them on its settings page, opened from its cache" $
                withModel $ \manager -> do
                    readFromFiles manager "model"
                    withoutBackground manager
                    (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()
                    unloadDatabase manager "model" `shouldReturn` Right ()
                    info <- setupOf manager "model"
                    (dsiIsLoaded info, dsiIsReady info, dsiLostSuppliers info) `shouldBe` (False, True, 4)
                    [msCount row | row <- dsiMissingSuppliers info, msReason row == "supplier_lost"] `shouldBe` [1, 1, 1, 1]

            it "stays closed for an input written by hand that nothing supplies" $
                withModelBeside background (modelDb chainRecipes >>= insertActivities fixtureUnits [dryer]) $ \manager -> do
                    withoutBackground manager
                    info <- setupOf manager "model"
                    (dsiIsReady info, dsiLostSuppliers info, dsiUnresolvedLinks info) `shouldBe` (False, 4, 1)
                    (void <$> finalizeDatabase manager "model") `shouldReturn` Left "Cannot finalize: 1 unresolved inputs. Add dependencies to resolve them first."

            it "stays closed while several databases answer for the supplier it recorded" $
                withModel $ \manager -> do
                    forM_ ["release-1", "release-2"] $ \release -> do
                        (void <$> copyDatabase manager "background" release) `shouldReturn` Right ()
                        (void <$> addDependencyToStaged manager (DependencyEdit "model" release)) `shouldReturn` Right ()
                    withoutBackground manager
                    info <- setupOf manager "model"
                    (dsiLostSuppliers info, dsiUnresolvedLinks info) `shouldBe` (0, 4)
                    (void <$> finalizeDatabase manager "model") `shouldReturn` Left "Cannot finalize: 4 unresolved inputs. Add dependencies to resolve them first."

    describe "a database created with no dependency" $ do
        it "keeps a process of emissions alone across a restart, and stays with none" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "Kiln study" []) `shouldReturn` Right ()
                dependenciesOf manager "kiln-study" `shouldReturn` Just (Settled Clicked [])
                written <- writeActivities manager "kiln-study" noOrigin nothingStated CreateActivities [kiln]
                fmap (length . wrWritten) (first refusalMessage written) `shouldBe` Right 1
                keys <- processKeysOf manager "kiln-study"
                unloadDatabase manager "kiln-study" `shouldReturn` Right ()
                mustLoad manager "kiln-study"
                processKeysOf manager "kiln-study" `shouldReturn` keys
                dependenciesOf manager "kiln-study" `shouldReturn` Just (Settled Clicked [])
                restarted <- initDatabaseManager defaultConfig UseCache
                dependenciesOf restarted "kiln-study" `shouldReturn` Just (Settled Clicked [])
                mustLoad restarted "kiln-study"
                processKeysOf restarted "kiln-study" `shouldReturn` keys

        it "takes no supplier from a database loaded beside it" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" []) `shouldReturn` Right ()
                milled <- head' <$> processKeysOf manager "mill"
                written <- writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge milled]
                first refusalMessage (void written) `shouldSatisfy` either (isInfixOf milled) (const False)
                unloadDatabase manager "lyocell" `shouldReturn` Right ()
                mustLoad manager "lyocell"
                dependenciesOf manager "lyocell" `shouldReturn` Just (Settled Clicked [])

        it "links two processes of its own" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" []) `shouldReturn` Right ()
                (first refusalMessage . void <$> writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [kiln]) `shouldReturn` Right ()
                burnt <- head' <$> processKeysOf manager "lyocell"
                written <- writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge burnt]
                fmap (\report -> (length (wrWritten report), wrWarnings report)) (first refusalMessage written) `shouldBe` Right (1, [])

        it "takes a dependency later, keeping what it holds" $
            withBakeryAndMill $ \_ manager -> do
                (void <$> createDatabase manager "lyocell" []) `shouldReturn` Right ()
                (first refusalMessage . void <$> writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [kiln]) `shouldReturn` Right ()
                keys <- processKeysOf manager "lyocell"
                (void <$> addDependencyToStaged manager (DependencyEdit "lyocell" "mill")) `shouldReturn` Right ()
                mustLoad manager "lyocell"
                processKeysOf manager "lyocell" `shouldReturn` keys
                milled <- head' <$> processKeysOf manager "mill"
                (first refusalMessage . void <$> writeActivities manager "lyocell" noOrigin nothingStated CreateActivities [porridge milled]) `shouldReturn` Right ()
                suppliersOf manager "lyocell" `shouldReturn` Set.singleton "mill"
                unloadDatabase manager "lyocell" `shouldReturn` Right ()
                mustLoad manager "lyocell"
                suppliersOf manager "lyocell" `shouldReturn` Set.singleton "mill"

    describe "deleting an uploaded database" $
        it "leaves no directory behind when its data sits in a subdirectory" $
            -- Its cache sits beside the data, inside the upload: deleting the
            -- cache after the upload must not make the directory again.
            withEcoSpold1Database $ \manager home -> do
                unloadDatabase manager "bafu-like" `shouldReturn` Right ()
                removeDatabase manager "bafu-like" `shouldReturn` Right ()
                doesDirectoryExist home `shouldReturn` False

    describe "a database the engine only reads" $ do
        it "says the edit is not saved, and is given no home" $
            withDataDir $ \dataRoot -> do
                manager <- initDatabaseManager defaultConfig NoCache
                db <- buildTwoActivityFixture
                install manager "configured" db (configuredConfig "configured")
                r <- mutateUploadedDatabase manager "configured" noOrigin (pure dropSecond)
                case r of
                    Left err -> expectationFailure ("mutateUploadedDatabase: " <> show err)
                    Right outcome -> do
                        moPersisted outcome `shouldBe` False
                        -- A configured database owns its files through the
                        -- config file, and the engine writes none of its own.
                        listDirectory (dataRoot </> "uploads" </> "databases") `shouldReturn` []

    describe "edits of several activities at once" $ do
        it "edits every activity named, one journal line each" $
            withEcoSpold1DatabaseOf threeDatasets $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                co2 <- co2Of manager
                outcome <- editActivities manager "bafu-like" noOrigin nothingStated (setCo2 co2 keys)
                void (first refusalMessage outcome) `shouldBe` Right ()
                emissionsBy manager "bafu-like" `shouldReturn` M.fromList (zip keys [[1], [2], [3]])
                journal <- readJournal home
                fmap (map (opTarget . changeOp . jeOp)) journal `shouldBe` Right (map Just keys)

        it "writes nothing when one of the edits is refused" $
            withEcoSpold1DatabaseOf threeDatasets $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                co2 <- co2Of manager
                before <- emissionsBy manager "bafu-like"
                let missing = SetAmount (SelectBiosphere (mkUUID 999)) 5 FromCall KeepSpread
                    requests = case setCo2 co2 keys of
                        first' :| (second' : rest) -> first' :| ((fst second', [missing]) : rest)
                        whole -> whole
                outcome <- editActivities manager "bafu-like" noOrigin nothingStated requests
                void (first refusalMessage outcome) `shouldSatisfy` failsWith (keys !! 1)
                readJournal home `shouldReturn` Right []
                emissionsBy manager "bafu-like" `shouldReturn` before

        it "refuses an activity named twice" $
            withEcoSpold1DatabaseOf threeDatasets $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                co2 <- co2Of manager
                let twice = head' keys
                outcome <- editActivities manager "bafu-like" noOrigin nothingStated ((twice, [SetAmount (SelectBiosphere co2) 1 FromCall KeepSpread]) :| [(twice, [SetAmount (SelectBiosphere co2) 2 FromCall KeepSpread])])
                void (first refusalMessage outcome) `shouldSatisfy` failsWith "more than once"
                readJournal home `shouldReturn` Right []

        it "replays to the database the edits left" $
            withEcoSpold1DatabaseOf threeDatasets $ \manager home -> do
                keys <- processKeysOf manager "bafu-like"
                co2 <- co2Of manager
                _ <- editActivities manager "bafu-like" noOrigin nothingStated (setCo2 co2 keys)
                live <- emissionsBy manager "bafu-like"
                -- Without the stamp the cache is not trusted, so the reload
                -- reads the sources and replays the journal over them.
                removeFile (home </> "journal.applied")
                _ <- reloadOf manager "bafu-like"
                emissionsBy manager "bafu-like" `shouldReturn` live

    describe "a flow given its CAS number" $ do
        it "keeps it across a restart, reading the sources again" $
            withEcoSpold1Datasets sulfur $ \manager home -> do
                flow <- co2Of manager
                flowCas manager "bafu-like" flow `shouldReturn` [CasInvalid "0" NotACasShape]
                outcome <- editFlows manager "bafu-like" noOrigin nothingStated [SetCas flow sulfurDioxide]
                fmap frCasSet (first refusalMessage outcome) `shouldBe` Right [flow]
                flowCas manager "bafu-like" flow `shouldReturn` [CasValid sulfurDioxide]
                removeFile (home </> "journal.applied")
                _ <- reloadOf manager "bafu-like"
                flowCas manager "bafu-like" flow `shouldReturn` [CasValid sulfurDioxide]

        it "links the flow to what the methods say of that number" $
            withEcoSpold1Datasets sulfur $ \manager _ -> do
                flow <- co2Of manager
                -- Read once before the edit, so an answer kept from then would show.
                _ <- getMergedFlowMetadata manager "bafu-like"
                _ <- editFlows manager "bafu-like" noOrigin nothingStated [SetCas flow sulfurDioxide]
                (merged, _) <- getMergedFlowMetadata manager "bafu-like"
                fmap bfCAS (M.lookup flow merged) `shouldBe` Just (CasValid sulfurDioxide)
                loadedDbs <- readTVarIO (dmLoadedDbs manager)
                fmap (map bfId) (M.lookup sulfurDioxide . unFlowsByCAS . dbFlowsByCAS . ldDatabase =<< M.lookup "bafu-like" loadedDbs)
                    `shouldBe` Just [flow]

        it "writes nothing when the flow has that number already" $
            withEcoSpold1Datasets sulfur $ \manager home -> do
                flow <- co2Of manager
                _ <- editFlows manager "bafu-like" noOrigin nothingStated [SetCas flow sulfurDioxide]
                again <- editFlows manager "bafu-like" noOrigin nothingStated [SetCas flow sulfurDioxide]
                fmap (\report -> (frCasSet report, frCasUnchanged report)) (first refusalMessage again) `shouldBe` Right ([], [flow])
                fmap length <$> readJournal home `shouldReturn` Right 1

        it "refuses a flow the database does not hold, and one named twice" $
            withEcoSpold1Datasets sulfur $ \manager home -> do
                flow <- co2Of manager
                unknown <- editFlows manager "bafu-like" noOrigin nothingStated [SetCas flow sulfurDioxide, SetCas (mkUUID 999) sulfurDioxide]
                void (first refusalMessage unknown) `shouldSatisfy` failsWith (UUID.toText (mkUUID 999))
                twice <- editFlows manager "bafu-like" noOrigin nothingStated [SetCas flow sulfurDioxide, SetCas flow sulfurDioxide]
                void (first refusalMessage twice) `shouldSatisfy` failsWith "more than once"
                readJournal home `shouldReturn` Right []

    describe "a flow filed at a subcompartment" $ do
        it "hands its exchanges to the flow filed there, and keeps that across a restart" $
            withEcoSpold1Datasets coalTwins $ \manager home -> do
                (unplaced, inGround) <- coalPair manager
                outcome <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "In ground")]
                fmap frSubcompartmentSet (first refusalMessage outcome) `shouldBe` Right [unplaced]
                coalFlows manager `shouldReturn` [inGround, inGround, inGround]
                removeFile (home </> "journal.applied")
                _ <- reloadOf manager "bafu-like"
                coalFlows manager `shouldReturn` [inGround, inGround, inGround]

        it "writes nothing for a flow already filed there" $
            withEcoSpold1Datasets coalTwins $ \manager home -> do
                (_, inGround) <- coalPair manager
                again <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment inGround (NamedSubcompartment "in ground")]
                fmap (\report -> (frSubcompartmentSet report, frSubcompartmentUnchanged report)) (first refusalMessage again) `shouldBe` Right ([], [inGround])
                readJournal home `shouldReturn` Right []

        it "refuses a subcompartment the database files no such flow at, saying where it does" $
            withEcoSpold1Datasets coalTwins $ \manager home -> do
                (unplaced, _) <- coalPair manager
                refused <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "in water")]
                void (first refusalMessage refused) `shouldSatisfy` failsWith "it files it \"in ground\""
                readJournal home `shouldReturn` Right []

        it "refuses a subcompartment two flows of that name are filed at, naming them" $
            withEcoSpold1Datasets (coalTwins <> [coalAt "coal, hard" "in ground" 4 "electricity production, coal"]) $ \manager home -> do
                (unplaced, inGround) <- coalPair manager
                refused <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "in ground")]
                void (first refusalMessage refused) `shouldSatisfy` failsWith "2 flows"
                void (first refusalMessage refused) `shouldSatisfy` failsWith (UUID.toText inGround)
                readJournal home `shouldReturn` Right []

        it "refuses a subcompartment where the database files the name only in another unit, saying so" $
            withEcoSpold1Datasets [coalAt "Coal, hard" "unspecified" 1 "electricity production, wind", T.replace "unit=\"kg\" meanValue=\"0.01\"" "unit=\"m3\" meanValue=\"0.01\"" (coalAt "Coal, hard" "in ground" 2 "electricity production, solar")] $ \manager home -> do
                (unplaced, _) <- coalPair manager
                refused <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "in ground")]
                void (first refusalMessage refused) `shouldSatisfy` failsWith "only in another unit"
                readJournal home `shouldReturn` Right []

        it "refuses another subcompartment once the exchanges went to the first" $
            withEcoSpold1Datasets (coalTwins <> [coalAt "Coal, hard" "in water" 4 "electricity production, coal"]) $ \manager home -> do
                (unplaced, _) <- coalPair manager
                _ <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "in ground")]
                refused <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "in water")]
                void (first refusalMessage refused) `shouldSatisfy` failsWith "was filed \"in ground\" already"
                fmap (fmap length) (readJournal home) `shouldReturn` Right 1

        it "answers unchanged when asked again, once the exchanges are gone" $
            withEcoSpold1Datasets coalTwins $ \manager home -> do
                (unplaced, _) <- coalPair manager
                _ <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "in ground")]
                again <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment unplaced (NamedSubcompartment "in ground")]
                fmap (\report -> (frSubcompartmentSet report, frSubcompartmentUnchanged report)) (first refusalMessage again) `shouldBe` Right ([], [unplaced])
                fmap (fmap length) (readJournal home) `shouldReturn` Right 1

        it "refuses an emission, whose subcompartment changes its damage" $
            withEcoSpold1Datasets farm $ \manager home -> do
                loadedDbs <- readTVarIO (dmLoadedDbs manager)
                emission <- maybe (fail "the fixture has an emission") pure (listToMaybe (maybe [] (M.keys . dbBioFlows . ldDatabase) (M.lookup "bafu-like" loadedDbs)))
                refused <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment emission (NamedSubcompartment "high population density")]
                void (first refusalMessage refused) `shouldSatisfy` failsWith "only a resource that states no subcompartment"
                readJournal home `shouldReturn` Right []

        it "refuses a flow that is not a resource" $
            withEcoSpold1Datasets farm $ \manager home -> do
                loadedDbs <- readTVarIO (dmLoadedDbs manager)
                product' <- maybe (fail "the fixture has products") pure (listToMaybe (maybe [] (M.keys . dbTechFlows . ldDatabase) (M.lookup "bafu-like" loadedDbs)))
                refused <- editFlows manager "bafu-like" noOrigin nothingStated [SetSubcompartment product' (NamedSubcompartment "in ground")]
                void (first refusalMessage refused) `shouldSatisfy` failsWith "is not a resource"
                readJournal home `shouldReturn` Right []

    describe "a missing product given a supplier" $ do
        it "moves every line that asks for it, keeps their amounts, and leaves the others alone" $
            withEcoSpold1Datasets farm $ \manager home -> do
                missingCount manager "barley" `shouldReturn` Just 2
                provider <- processIdNamed manager "barley grain, milled"
                outcome <- supplyMissing manager "bafu-like" noOrigin nothingStated (MissingRequest "barley" Nothing provider)
                void (first refusalMessage outcome) `shouldBe` Right ()
                bought <- boughtBy manager
                M.lookup "bread" bought `shouldBe` Just [(Just provider, 2), (Nothing, 1)]
                M.lookup "beer" bought `shouldBe` Just [(Just provider, 3)]
                missingCount manager "barley" `shouldReturn` Nothing
                missingCount manager "oats" `shouldReturn` Just 1
                journal <- readJournal home
                fmap length journal `shouldBe` Right 2

        it "refuses the whole change when the provider cannot supply a line in its unit" $
            withEcoSpold1Datasets farm $ \manager home -> do
                provider <- processIdNamed manager "electricity production, wind"
                outcome <- supplyMissing manager "bafu-like" noOrigin nothingStated (MissingRequest "barley" Nothing provider)
                void (first refusalMessage outcome) `shouldSatisfy` failsWith ("input from \"" <> provider <> "\": ")
                readJournal home `shouldReturn` Right []
                missingCount manager "barley" `shouldReturn` Just 2

        it "says so when no input asks for the product" $
            withEcoSpold1Datasets farm $ \manager home -> do
                provider <- processIdNamed manager "barley grain, milled"
                outcome <- supplyMissing manager "bafu-like" noOrigin nothingStated (MissingRequest "rye" Nothing provider)
                void (first refusalMessage outcome) `shouldSatisfy` failsWith "No input of this database asks for rye"
                readJournal home `shouldReturn` Right []

    describe "refusals that protect the value" $ do
        it "refuses a second edit while one is in progress" $
            withDataDir $ \_ -> do
                manager <- initDatabaseManager defaultConfig NoCache
                db <- buildTwoActivityFixture
                install manager "busy" db (configuredConfig "busy")
                atomically $ modifyTVar' (dmStagingDbs manager) (Set.insert "busy")
                r <- mutateUploadedDatabase manager "busy" noOrigin (pure dropSecond)
                void r `shouldSatisfy` failsWith "already in progress"

        it "refuses while another loaded database depends on this one" $
            withDataDir $ \_ -> do
                manager <- initDatabaseManager defaultConfig NoCache
                db <- buildTwoActivityFixture
                install manager "background" db (configuredConfig "background")
                install manager "foreground" db{dbDependsOn = ["background"]} (configuredConfig "foreground")
                r <- mutateUploadedDatabase manager "background" noOrigin (pure dropSecond)
                void r `shouldSatisfy` failsWith "still required by"

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

failsWith :: Text -> Either Text a -> Bool
failsWith needle = either (isInfixOf needle) (const False)

{- | Point the engine's data directory at a scratch tree for the duration of
one example, so nothing is written next to the sources.
-}
withDataDir :: (FilePath -> IO ()) -> IO ()
withDataDir act =
    withSystemTempDirectory "volca-persist" $ \dir ->
        withDataDirAt dir (act dir)

-- | The uploads directory a database's home sits in.
uploadsDirOf :: FilePath -> FilePath
uploadsDirOf = takeDirectory

{- | An uploaded EcoSpold 1 database of two datasets, loaded and ready to
edit. Each dataset is a file named after the identifier it carries, the layout
a published EcoSpold 1 collection uses.
-}
withEcoSpold1Database :: (DatabaseManager -> FilePath -> IO ()) -> IO ()
withEcoSpold1Database = withEcoSpold1DatabaseOf ["electricity production, wind", "electricity production, solar"]

-- | The same, with one dataset per name.
withEcoSpold1DatabaseOf :: [Text] -> (DatabaseManager -> FilePath -> IO ()) -> IO ()
withEcoSpold1DatabaseOf names = withEcoSpold1Datasets (zipWith dataset [1 ..] names)

-- | The same, with these datasets, each the file of its own.
withEcoSpold1Datasets :: [Text] -> (DatabaseManager -> FilePath -> IO ()) -> IO ()
withEcoSpold1Datasets datasets act =
    withDataDir $ \dataRoot -> do
        let home = dataRoot </> "uploads" </> "databases" </> "bafu-like"
            dataDir = home </> "data"
        createDirectoryIfMissing True dataDir
        forM_ (zip [1 :: Int ..] datasets) $ \(number, text) ->
            TIO.writeFile (dataDir </> "process_" <> T.unpack (UUID.toText (mkUUID (100 + number))) <> ".xml") text
        manager <- initDatabaseManager defaultConfig UseCache
        addDatabase manager (uploadedConfig "bafu-like" dataDir)
        loaded <- loadDatabase manager "bafu-like"
        case loaded of
            Left err -> expectationFailure ("loading the fixture: " <> show err)
            Right _ -> act manager home

threeDatasets :: [Text]
threeDatasets = ["electricity production, wind", "electricity production, solar", "electricity production, hydro"]

-- | A dataset whose one emission carries a number that is not a CAS number.
sulfur :: [Text]
sulfur = [T.replace "name=\"Carbon dioxide, fossil\"" "name=\"Sulfur gas\" CASNumber=\"0\"" (dataset 1 "electricity production, wind")]

-- | A resource drawn under a name, at a subcompartment, by one dataset.
coalAt :: Text -> Text -> Int -> Text -> Text
coalAt name sub number product' =
    T.replace "<outputGroup>4</outputGroup>" "<inputGroup>4</inputGroup>" $
        T.replace
            "name=\"Carbon dioxide, fossil\" category=\"air\" subCategory=\"low population density\""
            ("name=\"" <> name <> "\" category=\"resource\" subCategory=\"" <> sub <> "\"")
            (dataset number product')

-- | Two processes drawing coal filed nowhere in the ground, one drawing it filed in ground.
coalTwins :: [Text]
coalTwins =
    [ coalAt "Coal, hard" "unspecified" 1 "electricity production, wind"
    , coalAt "Coal, hard" "in ground" 2 "electricity production, solar"
    , coalAt "Coal, hard" "unspecified" 3 "electricity production, hydro"
    ]

-- | The coal filed nowhere, and the coal filed in ground.
coalPair :: DatabaseManager -> IO (UUID, UUID)
coalPair manager = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    let flows = maybe [] (M.elems . dbBioFlows . ldDatabase) (M.lookup "bafu-like" loadedDbs)
        at sub = [bfId flow | flow <- flows, bfName flow == "Coal, hard", (compartmentSub =<< bfCompartment flow) == Just sub]
    case (at "unspecified", at "in ground") of
        ([unplaced], [inGround]) -> pure (unplaced, inGround)
        other -> fail ("the fixture should file one coal nowhere and one in ground, not " <> show other)

-- | The flow of every biosphere exchange, process after process.
coalFlows :: DatabaseManager -> IO [UUID]
coalFlows manager = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    pure [bioFlowId ex | Just loaded <- [M.lookup "bafu-like" loadedDbs], activity <- V.toList (dbActivities (ldDatabase loaded)), ex@BiosphereExchange{} <- exchanges activity]

sulfurDioxide :: CASNumber
sulfurDioxide = casNumber "7446-09-5"

-- | What a loaded database says of a flow's CAS number.
flowCas :: DatabaseManager -> Text -> UUID -> IO [Cas]
flowCas manager dbName flow =
    maybe [] (\loaded -> flowCasIn (ldDatabase loaded) flow) . M.lookup dbName <$> readTVarIO (dmLoadedDbs manager)

-- | One EcoSpold 1 dataset: a reference product and one emission.
dataset :: Int -> Text -> Text
dataset number name = datasetBuying number name "kWh" []

{- | The same, in this unit, buying each of these products by name, in kg, from
no supplier in particular.
-}
datasetBuying :: Int -> Text -> Text -> [(Text, Double)] -> Text
datasetBuying number name unit bought =
    T.unlines $
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"" <> T.pack (show number) <> "\" generator=\"Test\" timestamp=\"2026-01-01T00:00:00\">"
        , "    <metaInformation><processInformation>"
        , "      <referenceFunction name=\"" <> name <> "\" category=\"Energy\" subCategory=\"Electricity\" unit=\"" <> unit <> "\" />"
        , "      <geography location=\"DE\" />"
        , "    </processInformation></metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"" <> name <> ", output\" category=\"Energy\" subCategory=\"Electricity\" unit=\"" <> unit <> "\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\" category=\"air\" subCategory=\"low population density\" unit=\"kg\" meanValue=\"0.01\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        ]
            <> concat
                [ [ "      <exchange number=\"" <> T.pack (show n) <> "\" name=\"" <> product' <> "\" category=\"Agriculture\" subCategory=\"Crops\" unit=\"kg\" meanValue=\"" <> T.pack (show amount) <> "\">"
                  , "        <inputGroup>5</inputGroup>"
                  , "      </exchange>"
                  ]
                | (n, (product', amount)) <- zip [3 :: Int ..] bought
                ]
            <> [ "    </flowData>"
               , "  </dataset>"
               , "</ecoSpold>"
               ]

{- | A bakery and a brewery buying barley from nobody, the bakery oats too, and
a mill whose product is named otherwise, so nothing links to it by name.
-}
farm :: [Text]
farm =
    [ datasetBuying 1 "bread" "kg" [("barley", 2), ("oats", 1)]
    , datasetBuying 2 "beer" "kg" [("barley", 3)]
    , datasetBuying 3 "barley grain, milled" "kg" []
    , dataset 4 "electricity production, wind"
    ]

{- | An upload as a restart finds it: its datasets under its home, and the
meta.toml that names the databases it depends on.
-}
writeUpload :: FilePath -> Text -> [Text] -> [Text] -> IO ()
writeUpload = writeUploadAt "data"

{- | The same, its datasets where this path leads from its home: @""@ is the
home itself, as for an archive whose files sit at its root.
-}
writeUploadAt :: FilePath -> FilePath -> Text -> [Text] -> [Text] -> IO ()
writeUploadAt dataPath dataRoot name depends datasets = do
    let home = homeOf dataRoot name
    createDirectoryIfMissing True (home </> dataPath)
    forM_ (zip [1 :: Int ..] datasets) $ \(number, text) ->
        TIO.writeFile (home </> dataPath </> "process_" <> T.unpack (UUID.toText (mkUUID (100 + number))) <> ".xml") text
    writeUploadMeta
        home
        UploadMeta
            { umVersion = metaVersion
            , umDisplayName = name
            , umDescription = Nothing
            , umFormat = EcoSpold1
            , umDataPath = dataPath
            , umDepends = depends
            , umSource = Nothing
            , umReading = FromFiles ReadDeclared
            , umBuiltIn = Nothing
            , umLicence = LicenceUnstated
            , umRelease = Nothing
            , umRequires = []
            , umPackageMethod = Nothing
            , umAdded = Nothing
            }

homeOf :: FilePath -> Text -> FilePath
homeOf dataRoot name = dataRoot </> "uploads" </> "databases" </> T.unpack name

-- | Where a database of this name keeps its matrix cache, beside the data of this home.
cacheOf :: FilePath -> Text -> FilePath
cacheOf home name = matrixCacheFile name (home </> "data")

{- | A bakery whose barley and oats no database supplies under those names, and
a mill selling both under other names, each an upload with its meta.toml, both
loaded.
-}
withBakeryAndMill :: (FilePath -> DatabaseManager -> IO ()) -> IO ()
withBakeryAndMill = withBakeryAt "data"

-- | The same, the bakery's datasets where this path leads from its home.
withBakeryAt :: FilePath -> (FilePath -> DatabaseManager -> IO ()) -> IO ()
withBakeryAt dataPath act =
    withDataDir $ \dataRoot -> do
        writeUpload dataRoot "mill" [] [datasetBuying 1 "milled barley" "kg" [], datasetBuying 2 "rolled oats" "kg" []]
        writeUploadAt dataPath dataRoot "bakery" [] bakery
        manager <- initDatabaseManager defaultConfig UseCache
        forM_ ["mill", "bakery"] (mustLoad manager)
        act dataRoot manager

{- | A granary selling barley under the very name a bakery buys it, each an
upload nothing settled, neither loaded.
-}
withGranaryAndBakery :: (FilePath -> DatabaseManager -> IO ()) -> IO ()
withGranaryAndBakery act =
    withDataDir $ \dataRoot -> do
        writeUpload dataRoot "granary" [] [datasetBuying 1 "barley" "kg" []]
        writeUpload dataRoot "bakery" [] [datasetBuying 1 "bread" "kg" [("barley, output", 2)]]
        initDatabaseManager defaultConfig UseCache >>= act dataRoot

{- | A granary, and a bakery where a sugar factory was written, both loaded,
with the bakery as it stands. The factory uses the lime of a kiln written with
it, and porridge is made of its molasses.
-}
withWholeProcess :: (DatabaseManager -> Database -> IO ()) -> IO ()
withWholeProcess act =
    withGranaryAndBakery $ \_ manager -> do
        forM_ ["granary", "bakery"] (mustLoad manager)
        limed <- writtenIn manager "bakery" [kiln]
        made <- writtenIn manager "bakery" [factoryUsing (head' limed)]
        void (writtenIn manager "bakery" [porridge (made !! 1)])
        whole <- loadedAs manager "bakery"
        M.size (dbBlocks whole) `shouldBe` 1
        act manager whole

-- | The factory, its prices per kilogram, using lime of this process.
factoryUsing :: Text -> AuthoredActivity
factoryUsing lime = (writtenFactory (SharedByProperty Price (perKilogram <$> threeMade))){aaExchanges = [AuthoredLine (AuthoredTechInput lime 0.02 Nothing Nothing Nothing) FromCall]}

-- | The identifiers of the products of the factory.
factoryProducts :: [Text]
factoryProducts = [processRefText (madeHere name) | name <- ["white sugar", "molasses", "dried pulp"]]

-- | A mill making feed and bran of the dried pulp of the factory, shared by price.
feedMill :: AuthoredActivity
feedMill =
    (writtenFactory (SharedByProperty Price (perKilogram <$> AtLeastTwo pulpMade{apName = "feed", apAmount = 1} molassesMade{apName = "bran", apAmount = 0.5} [])))
        { aaName = "Feed mill"
        , aaExchanges = [AuthoredLine (AuthoredTechInput (processRefText (madeHere "dried pulp")) 2 Nothing Nothing Nothing) FromCall]
        }

-- | Write these processes, and say the identifiers they got.
writtenIn :: DatabaseManager -> Text -> [AuthoredActivity] -> IO [Text]
writtenIn manager name activities = writeActivities manager name noOrigin nothingStated CreateActivities activities >>= either (fail . T.unpack . refusalMessage) (pure . wrWritten)

-- | A database as the engine holds it.
loadedAs :: DatabaseManager -> Text -> IO Database
loadedAs manager name = readTVarIO (dmLoadedDbs manager) >>= maybe (fail (T.unpack name <> " is not loaded")) (pure . ldDatabase) . M.lookup name

-- | What one unit of each process of a database emits, through the databases its links reach.
emittedByEach :: DatabaseManager -> Text -> IO [Double]
emittedByEach manager name = do
    loaded <- readTVarIO (dmLoadedDbs manager) >>= maybe (fail (T.unpack name <> " is not loaded")) pure . M.lookup name
    units <- getMergedUnitConfig manager
    forM [0 .. fromIntegral (V.length (dbActivities (ldDatabase loaded))) - 1] $
        computeInventoryMatrixWithDepsCached units (mkDepSolverLookup manager) (ldDatabase loaded) name (ldSharedSolver loaded)
            >=> either (fail . T.unpack) (pure . sum . csInventory)

-- | An import that has room, and whose package carries its journal only.
savingOnly :: (FilePath -> IO (Either Text ())) -> Intake
savingOnly save = Intake{inRoom = const (pure Nothing), inSaveWork = save, inSaveOriginal = \_ _ -> pure (Left "This package carries no original.")}

-- | The files the bakery was uploaded with, as its package carries them.
filesOfBakery :: FilePath -> IO OriginalFiles
filesOfBakery dataRoot = do
    names <- filter (not . ("volca.cache." `isInfixOf`) . T.pack) <$> listDirectory (homeOf dataRoot "bakery" </> "data")
    pure OriginalFiles{ogRoot = homeOf dataRoot "bakery", ogFiles = map ("data" </>) names, ogDataPath = "data", ogDisplayName = "Bakery", ogReading = "declared"}

-- | An unedited database's package, its empty journal replaying on this.
replayedOn :: Replays -> Replay
replayedOn replays = Replay{rpJournal = Shipped "" "0.21.0 (abc)" replays, rpRelink = Nothing, rpScenariosLeft = False}

-- | A database's package, as the request for it makes it, but written nowhere yet.
packagedFrom :: DatabaseManager -> Text -> IO Replay
packagedFrom manager name = do
    known <- readTVarIO (dmAvailableDbs manager)
    either (fail . T.unpack) pure =<< workPackage known (known M.! name)

-- | The files a package carries because they are its database's own.
ownFilesOf :: Replay -> Maybe [FilePath]
ownFilesOf replay = case shReplays (rpJournal replay) of
    OnItsFiles files -> Just (ogFiles files)
    OnNothing -> Nothing
    OnOriginal _ -> Nothing

-- | A package written, then read back as an upload is.
openedWork :: CrateInput -> Replay -> IO Work
openedWork input replay = withSystemTempDirectory "package" $ \dir -> writtenWork input replay (dir </> "upload")

writtenWork :: CrateInput -> Replay -> FilePath -> IO Work
writtenWork input replay upload = do
    BL.writeFile upload =<< runConduit (packageWork input replay .| sinkLazy)
    openPackage upload >>= \case
        Right (Just (WorkPackage work)) -> pure work
        _ -> fail "not read as a work package"

-- | An unedited bakery's description, linking to these databases.
needing :: [Dependency] -> CrateInput
needing requires = CrateInput{ciName = "Bakery", ciDescription = Nothing, ciPublished = fromGregorian 2026 12 17, ciLicence = LicenceUnstated, ciRequires = requires, ciChanges = Nothing}

{- | Write this package, and import it here as `bakery again`: what came of it,
and the numbers of databases it asked room for.
-}
importedFrom :: DatabaseManager -> CrateInput -> Replay -> IO (Either ImportRefusal Imported, [Int])
importedFrom manager input replay = withSystemTempDirectory "package" $ \dir -> do
    let upload = dir </> "upload"
    work <- writtenWork input replay upload
    asked <- newIORef []
    let room count = Nothing <$ modifyIORef' asked (count :)
    imported <- importWork manager (Naming "bakery again" Nothing) Intake{inRoom = room, inSaveWork = saveWork upload work, inSaveOriginal = saveCarried upload} work
    (,) imported <$> readIORef asked

-- | Write the journal of the database at this home where a work package's import puts it, as the package's would be.
journalFrom :: FilePath -> FilePath -> IO (Either Text ())
journalFrom source home = Right () <$ copyFile (source </> "journal.jsonl") (home </> "journal.jsonl")

-- | A kiln stated with its emission alone.
kiln :: AuthoredActivity
kiln =
    (porridge "")
        { aaName = "kiln"
        , aaProducts = oneProduct "lime" 1 "kg"
        , aaExchanges = [AuthoredLine (AuthoredBio (FlowByName "carbon dioxide, fossil" air "kg") Emission 0.7 Nothing Nothing Nothing) FromCall]
        }

dependenciesOf :: DatabaseManager -> Text -> IO (Maybe Dependencies)
dependenciesOf manager name = fmap dcDepends . M.lookup name <$> readTVarIO (dmAvailableDbs manager)

-- | Porridge of the mill's product, written where the mill is a dependency.
porridge :: Text -> AuthoredActivity
porridge milled =
    AuthoredActivity
        { aaName = "porridge"
        , aaLocation = "FR"
        , aaDescription = []
        , aaProducts = oneProduct "porridge" 1 "kg"
        , aaExchanges = [AuthoredLine (AuthoredTechInput milled 0.5 Nothing Nothing Nothing) FromCall]
        , aaEntries = []
        }

bakery :: [Text]
bakery =
    [ datasetBuying 1 "bread" "kg" [("barley", 2), ("oats", 1)]
    , datasetBuying 2 "beer" "kg" [("barley", 3)]
    ]

-- | The bakery's barley is the mill's milled barley: only the mapping says so.
barleyIsMilled :: SupplierMapping
barleyIsMilled = either (error . show) id (readSupplierMapping defaultUnitConfig "source_name,target_name\nbarley,\"milled barley, output\"\n")

-- | Both the bakery's grains are the mill's.
allMilled :: SupplierMapping
allMilled = either (error . show) id (readSupplierMapping defaultUnitConfig "source_name,target_name\nbarley,\"milled barley, output\"\noats,\"rolled oats, output\"\n")

-- | The databases a loaded database's links between databases reach.
suppliersOf :: DatabaseManager -> Text -> IO (Set.Set Text)
suppliersOf manager name =
    maybe Set.empty (Set.fromList . map cdlSourceDatabase . dbCrossDBLinks . ldDatabase) . M.lookup name <$> readTVarIO (dmLoadedDbs manager)

-- | The dependencies the engine keeps for a database, in the data directory.
keptFor :: Text -> IO (Maybe Kept)
keptFor name = either (fail . T.unpack) (pure . M.lookup name) =<< readKept

-- | Datasets in a directory of their own, as a configured database reads them.
writeDatasets :: FilePath -> [Text] -> IO ()
writeDatasets dir datasets = do
    createDirectoryIfMissing True dir
    forM_ (zip [1 :: Int ..] datasets) $ \(number, text) ->
        TIO.writeFile (dir </> "process_" <> T.unpack (UUID.toText (mkUUID (100 + number))) <> ".xml") text

-- | A database of the configuration, loaded at start, reading the datasets written for it.
configuredAt :: FilePath -> Text -> Dependencies -> DatabaseConfig
configuredAt dataRoot name deps =
    (configuredConfig name)
        { dcPath = dataRoot </> "configured" </> T.unpack name
        , dcFormat = Just EcoSpold1
        , dcLoad = True
        , dcDepends = deps
        }

-- | The process id of the activity of this name.
processIdNamed :: DatabaseManager -> Text -> IO Text
processIdNamed manager = processIdNamedIn manager "bafu-like"

-- | The same, in the database of this name.
processIdNamedIn :: DatabaseManager -> Text -> Text -> IO Text
processIdNamedIn manager dbName name = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    let found =
            [ processRefText (uncurry ProcessRef key)
            | Just loaded <- [M.lookup dbName loadedDbs]
            , let db = ldDatabase loaded
            , (key, activity) <- zip (V.toList (dbProcessIdTable db)) (V.toList (dbActivities db))
            , activityName activity == name
            ]
    case found of
        [pid] -> pure pid
        _ -> fail ("the fixture should hold one activity named " <> T.unpack name)

-- | Each activity's inputs, by activity name: the supplier each names, and its amount.
boughtBy :: DatabaseManager -> IO (M.Map Text [(Maybe Text, Double)])
boughtBy manager = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    pure $ case M.lookup "bafu-like" loadedDbs of
        Nothing -> M.empty
        Just loaded ->
            let db = ldDatabase loaded
             in M.fromList
                    [ (activityName activity, [(supplierOf ex, techAmount ex) | ex@TechnosphereExchange{techRole = Input} <- exchanges activity])
                    | activity <- V.toList (dbActivities db)
                    ]
  where
    supplierOf ex = (\act -> processRefText (ProcessRef act (techFlowId ex))) <$> techActivityLinkId ex

-- | How many lines the missing-supplier table counts for this product, if it lists it.
missingCount :: DatabaseManager -> Text -> IO (Maybe Int)
missingCount manager product' = do
    setup <- getDatabaseSetupInfo manager "bafu-like"
    case setup of
        Left err -> fail ("setup: " <> show err)
        Right info -> pure $ case [msCount row | row <- dsiMissingSuppliers info, msProductName row == product'] of
            [] -> Nothing
            counts -> Just (sum counts)

-- | The process ids a loaded database currently holds, in table order.
processKeysOf :: DatabaseManager -> Text -> IO [Text]
processKeysOf manager dbName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    pure $ case M.lookup dbName loadedDbs of
        Nothing -> []
        Just loaded -> map (processRefText . uncurry ProcessRef) (V.toList (dbProcessIdTable (ldDatabase loaded)))

-- | Delete the first process, through the request path a client uses.
deleteFirst :: DatabaseManager -> Text -> [Text] -> IO DeleteOutcome
deleteFirst manager dbName keys = do
    r <- deleteActivitiesInDB manager dbName noOrigin (deleteIds [head' keys])
    either (fail . T.unpack) pure r

{- | Load a database, failing the example when it is refused.
| The same files of the model, the same processes made of them, buying from the same suppliers.
-}
holdsModelOf :: Database -> Database -> Expectation
holdsModelOf db wanted = do
    dbRecipes db `shouldBe` dbRecipes wanted
    keysOf db `shouldBe` keysOf wanted
    Set.fromList (dbCrossDBLinks db) `shouldBe` Set.fromList (dbCrossDBLinks wanted)

-- | The uploaded database once a model that buys its electricity is written into it.
storedCold :: DatabaseManager -> IO Database
storedCold manager = do
    written <- writeRecipes manager "bafu-like" noOrigin RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just (M.insert "suppliers.csv" suppliers (coldStore "wind")))}
    fmap (M.size . rtMade) (first refusalMessage written) `shouldBe` Right 1
    uploadHeld manager
  where
    suppliers :: Text
    suppliers = "suppliers,database,process,place,product,unit,id,recipe,variant\nwind,,\"electricity production, wind\",DE,\"electricity production, wind, output\",kWh,,,\n"

uploadHeld :: DatabaseManager -> IO Database
uploadHeld manager = getDatabase manager "bafu-like" >>= maybe (fail "the uploaded database is not loaded") (pure . ldDatabase)

-- | Take the database the model buys from out of its dependencies, on its settings page.
withoutBackground :: DatabaseManager -> Expectation
withoutBackground manager = (void <$> removeDependencyFromStaged manager (DependencyEdit "model" "background")) `shouldReturn` Right ()

setupOf :: DatabaseManager -> Text -> IO DatabaseSetupInfo
setupOf manager name = getDatabaseSetupInfo manager name >>= either (fail . show) pure

-- | Why the score of a process is refused, when it is.
refusalOf :: DatabaseManager -> Text -> ProcessRef -> IO (Maybe ChainRefusal)
refusalOf manager name ref = do
    loaded <- readTVarIO (dmLoadedDbs manager) >>= maybe (fail (T.unpack name <> " is not loaded")) pure . M.lookup name
    units <- getMergedUnitConfig manager
    pid <- maybe (fail "no such process") pure (findProcessId (ldDatabase loaded) (prActivity ref) (prProduct ref))
    solution <- computeInventoryMatrixWithDepsCached units (mkDepSolverLookup manager) (ldDatabase loaded) name (ldSharedSolver loaded) pid >>= either (fail . T.unpack) pure
    either Just (const Nothing) <$> checkSolution manager SeeDetailedScores solution

-- | A process its author wrote, burning a heat that the background sells and naming no supplier for it.
dryer :: ResolvedInsert
dryer = inserted ref (mkActivity "Dryer" [productLine ReferenceProduct ref (Quantity 1 (unitIdOf "kg") Nothing), techInput (prProduct heatRef) 1])
  where
    ref :: ProcessRef
    ref = ProcessRef (UUID.fromWords64 25 0) (UUID.fromWords64 125 0)

-- | Have a database be one its files are read for.
readFromFiles :: DatabaseManager -> Text -> IO ()
readFromFiles manager name = atomically $ do
    modifyTVar' (dmAvailableDbs manager) (M.adjust reading name)
    modifyTVar' (dmLoadedDbs manager) (M.adjust (\loaded -> loaded{ldConfig = reading (ldConfig loaded)}) name)
  where
    reading :: DatabaseConfig -> DatabaseConfig
    reading config = config{dcReading = FromFiles ReadDeclared}

mustLoad :: DatabaseManager -> Text -> IO ()
mustLoad manager dbName = loadDatabase manager dbName >>= either (fail . T.unpack) (const (pure ()))

-- | Unload, load again, and say which processes came back.
reloadOf :: DatabaseManager -> Text -> IO [Text]
reloadOf manager dbName = do
    unloadDatabase manager dbName >>= either (fail . T.unpack) pure
    mustLoad manager dbName
    processKeysOf manager dbName

-- | Each process's biosphere amounts, by process id.
emissionsBy :: DatabaseManager -> Text -> IO (M.Map Text [Double])
emissionsBy manager dbName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    pure $ case M.lookup dbName loadedDbs of
        Nothing -> M.empty
        Just loaded ->
            let db = ldDatabase loaded
             in M.fromList
                    [ (processRefText (uncurry ProcessRef key), [bioAmount ex | ex@BiosphereExchange{} <- exchanges activity])
                    | (key, activity) <- zip (V.toList (dbProcessIdTable db)) (V.toList (dbActivities db))
                    ]

-- | The fixture's one biosphere flow.
co2Of :: DatabaseManager -> IO UUID
co2Of manager = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    case maybe [] (M.keys . dbBioFlows . ldDatabase) (M.lookup "bafu-like" loadedDbs) of
        [flow] -> pure flow
        flows -> fail ("the fixture should have one biosphere flow, not " <> show (length flows))

-- | Set the emission of each process to its rank: 1, 2, 3.
setCo2 :: UUID -> [Text] -> NonEmpty (Text, [ExchangeEdit])
setCo2 co2 keys = case zipWith (\key amount -> (key, [SetAmount (SelectBiosphere co2) amount FromCall KeepSpread])) keys [1 ..] of
    request : rest -> request :| rest
    [] -> ("the fixture has no processes", []) :| []

opTarget :: JournalOp -> Maybe Text
opTarget = \case
    Edited target _ -> Just target
    Created _ -> Nothing
    Replaced _ _ -> Nothing
    Deleted _ -> Nothing
    ParametersEdited _ -> Nothing
    FlowsEdited _ -> Nothing
    ProductsSet change -> Just (pcProcess change)
    RecipesChanged _ -> Nothing
    RecipesTransferred _ -> Nothing

deleteLineFor :: Text -> Text
deleteLineFor target =
    "{\"v\":1,\"at\":\"2026-08-03T00:00:00Z\",\"op\":\"delete\",\"targets\":[\"" <> target <> "\"]}"

head' :: [Text] -> Text
head' (x : _) = x
head' [] = "the fixture has no processes"

{- | Remove the second activity of the two-activity fixture: any edit will do
here, and a deletion is the one every database supports, so these examples pin
the mutation path itself rather than what happened to be edited.
-}
dropSecond :: Change
dropSecond = Change nothingStated (Deleted [processRefText (ProcessRef otherActId supplierProdId)])

deleteIds :: [Text] -> DeleteRequest
deleteIds ids =
    DeleteRequest
        { drName = Nothing
        , drLocation = Nothing
        , drProduct = Nothing
        , drClassifications = []
        , drExactName = False
        , drKeep = []
        , drExtra = []
        , drIds = Just ids
        , drExcluded = noExclusions
        , drSpare = CutSuppliers
        , drRun = RealRun
        , drStated = nothingStated
        }

install :: DatabaseManager -> Text -> Database -> DatabaseConfig -> IO ()
install manager name db config = do
    solver <- mkSolver name db
    let loaded = LoadedDatabase{ldDatabase = db, ldSharedSolver = solver, ldConfig = config, ldSupplierMapping = Nothing}
    atomically $ do
        modifyTVar' (dmLoadedDbs manager) (M.insert name loaded)
        modifyTVar' (dmAvailableDbs manager) (M.insert name config)

mkSolver :: Text -> Database -> IO SharedSolver
mkSolver name db =
    let triples = dbTechnosphereTriples db
     in createSharedSolver name triples (fromIntegral (dbActivityCount db))

baseConfig :: Text -> DatabaseConfig
baseConfig name =
    DatabaseConfig
        { dcName = name
        , dcDisplayName = name
        , dcPath = ""
        , dcDescription = Nothing
        , dcLoad = True
        , dcDefault = False
        , dcDepends = Unsettled
        , dcLocationAliases = M.empty
        , dcFormat = Just EcoSpold2
        , dcIsUploaded = False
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

uploadedConfig :: Text -> FilePath -> DatabaseConfig
uploadedConfig name dataDir =
    (baseConfig name){dcPath = dataDir, dcIsUploaded = True, dcFormat = Just EcoSpold1}

configuredConfig :: Text -> DatabaseConfig
configuredConfig = baseConfig

-- ---------------------------------------------------------------------------
-- In-memory fixture, for the refusals that never reach a file
-- ---------------------------------------------------------------------------

buildTwoActivityFixture :: IO Database
buildTwoActivityFixture =
    buildFrom $
        M.fromList
            [ ((supplierActId, supplierProdId), milkActivity "milk production")
            , ((otherActId, supplierProdId), milkActivity "milk production, organic")
            ]

buildFrom :: M.Map (UUID, UUID) Activity -> IO Database
buildFrom activities = do
    r <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = activities
                , sdbTechFlows = M.singleton supplierProdId milkFlow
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

supplierActId, otherActId, supplierProdId, co2Id, kgUnitId :: UUID
supplierActId = mkUUID 1
otherActId = mkUUID 4
supplierProdId = mkUUID 2
co2Id = mkUUID 3
kgUnitId = mkUUID 10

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

air :: Compartment
air = Compartment{compartmentName = Air, compartmentSub = Nothing}

co2Flow :: BiosphereFlow
co2Flow =
    BiosphereFlow
        { bfId = co2Id
        , bfName = "Carbon dioxide"
        , bfUnitId = kgUnitId
        , bfSynonyms = M.empty
        , bfCAS = readCas "124-38-9"
        , bfSubstanceId = Nothing
        , bfCompartment = Just air
        }

milkActivity :: Text -> Activity
milkActivity name =
    Activity
        { activityName = name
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
