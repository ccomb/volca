{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Database.Edit
Description : In-memory database editing primitives (copy, delete-by-selection)

Shared home for operations that produce a *new* loaded database from an
existing one without touching disk.

COPY is construction, not mutation. 'Database' is a pure, immutable value
(see "Types"), so duplicating it is just sharing the same persistent
structure under a second registry key: nothing observable can alias because
nothing is mutable. The only fresh allocation is the solver (it holds an
'MVar' factorization cache keyed by name); reusing the source solver would
let the two registry entries share a factorization cache, so the copy gets
its own.

What an edit does to the activity set itself is pure and lives in
"Database.Rebuild"; this module is the effectful half around it, which
database, under what reservation, written where, swapped into the registry
how.

Memory cost (copy): the copy keeps the source 'Database' alive for as long as
it is loaded. Structural sharing means we don't re-allocate the activity/flow
vectors, but a large database that would otherwise be unloaded stays resident
while any copy of it is loaded.
-}
module Database.Edit (
    copyDatabase,
    createDatabase,
    createDatabaseHolding,
    NewDatabase (..),
    Imported (..),
    Naming (..),
    ImportRefusal (..),
    Intake (..),
    importRefusalText,
    importWork,
    deriveDatabase,
    Derivation (..),
    derivationOf,
    resolveDeleteSelection,
    DeleteSelection (..),
    SpareChoice (..),
    DeletePlan (..),
    planDeletion,
    DeleteRequest (..),
    DeleteRun (..),
    DeleteOutcome (..),
    deleteActivitiesInDB,
    MutationOutcome (..),
    mutateUploadedDatabase,
    WriteVerb (..),
    WriteRefusal (..),
    WriteReport (..),
    SeveralWritten (..),
    writeActivities,
    judgeWrite,
    JudgedWrite (..),
    RecipesSent (..),
    writeRecipes,
    EditReport (..),
    editExchanges,
    editActivities,
    judgeActivities,
    JudgedEdit,
    MissingRequest (..),
    supplyMissing,
    supplyEdits,
    setProducts,
    ParametersReport (..),
    editDatabaseParameters,
    FlowsReport (..),
    editFlows,
    authorContext,
    writeContext,
    stillRequired,
    reachable,
    refusalMessage,
    databaseHistory,
    databaseRecipes,
    recipesSheet,
    recipesFrom,
    ProcessesOf (..),
    databaseProvenance,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM (STM, atomically, modifyTVar', readTVar, readTVarIO)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when, (>=>))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Bifunctor (bimap, first)
import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight, lefts, partitionEithers)
import Data.Indexing (groupInOrder, repeated)
import qualified Data.IntSet as IS
import Data.List (find, nub, partition)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, makeAbsolute, removePathForcibly)
import System.FilePath ((</>))

import Config (DatabaseConfig (..), Dependencies (..), DependencyOrigin (..), dependsNames, licenceOf)
import Data.JournalFile (Origin)
import Database (Geographies)
import Database.ActivityEntry (EntryKind (..), EntryText (..), absentEntry, entryText, kindName)
import Database.Allocation (Allocating (..), describePropertyRefusal, keptWhole, producerCandidatesBy, producerKeyOf, propertyKeyRefusals)
import Database.Arrival (Arrival (..), Asked (..), FilesFrom (..), Landed (..), Landing (..), LandsOn (..), OriginRetained (..), Retained (..), arrivalOf, writeArrival)
import Database.Author (
    ActivityText (..),
    AuthorContext (..),
    AuthoredActivity (..),
    AuthoredProduct (..),
    AuthoredProducts,
    EditedActivity (..),
    ExchangeEdit (..),
    ExchangeSelector,
    FlowEdit (..),
    Minted (..),
    NewProducts (..),
    ResolvedInsert (..),
    RestatedLine (..),
    WithIdentity (..),
    amountsBeforeEach,
    applyExchangeEdits,
    editTarget,
    inputSelector,
    lineSelector,
    mapProducts,
    retextsAuthoredIdentity,
    sharedBy,
    validateRecorded,
    withProducts,
 )
import Database.Block (MadeBy (..), ResolvedRow (..), Row (..), askedFor, blockProducts, heldRows, listed, madeByModel, madeProcesses, partOfWhole, processName, productKey, productName, refuseMade, resolveRow, rowActivity, rowActivityId, rowProducts, rowText, undividable, writtenOf, writtenRow)
import Database.Crate (CarriedFile (..), CarriedOriginal (..), Work (..), underFolder)
import Database.History (Carried, Journal (..), Original (..), Provenance (..), describeJournal, namerFor)
import Database.Journal (
    Change (..),
    CreatedProcess (..),
    EditLine (..),
    FlowLine (..),
    HandedOver (..),
    JournalOp (..),
    ParameterLine (..),
    Prior (..),
    Refiling (..),
    Stated,
    appendEvents,
    applyOps,
    filingTarget,
    filings,
    handedOver,
    journalHasEntries,
    journalPath,
    journalStamp,
    productsSet,
    readJournal,
    recipesOp,
    writeAppliedStamp,
 )
import qualified Database.Loader as Loader
import Database.Manager (
    DatabaseManager (..),
    DepLoadResult,
    LoadedDatabase (..),
    RelinkOutcome (..),
    RelinkResult (..),
    authorContext,
    clearMethodMappingCacheForDb,
    deleteUpload,
    dependencyNames,
    editHome,
    filesOwner,
    getDatabase,
    getMergedSynonymDB,
    getMergedUnitConfig,
    journalsCarried,
    linkedAgain,
    loadDatabase,
    managerGeographies,
    originalOf,
    parentOf,
    publishLoaded,
    recordDependencies,
    relinkSummary,
    scenariosHome,
    solverFor,
    supplierMappingPath,
    takesKeptName,
    unloadDatabase,
    uploadMetaToConfig,
    withReservedName,
    withRuntime,
 )
import Database.Rebuild (Transfer, processKey, resolveProcess)
import Database.RecipeFile (DatabaseName (..), Sheets (..), SupplierHome (..), SupplierId (..), SupplierKey (..), SupplierRow (..), Variant, bookSheets)
import Database.RecipeFrom (Loaded (..), OtherDatabase (..), Places (..), Proposal, proposed)
import Database.RecipeWrite (Background (..), RecipePlan (..), RecipesAsked, RecipesReport (..), Sheet (..), WriteContext (..), planRecipes, readRecipes, sheetOf)
import Database.RelinkMapping (SupplierMapping (..), readSupplierMapping)
import Database.SystemModel (parseSystemModel, severalProducts)
import Database.Upload (DatabaseFormat (..), detectDatabaseFormat, slugify)
import qualified Database.UploadedDatabase as UploadedDB
import Method.FlowResolver (isFlowCache)
import Parametric (editedParameters)
import Progress (ProgressLevel (..), reportProgress, withLogScope)
import Service (ActivityFilterCore (..), Exclusions, SearchFilter (..), SortOrder (..), activityMatches, idleExclusions, noExclusions, placeReading)
import SubstanceRegistry (Cas (..))
import Types (
    Activity (..),
    AddedAt,
    AllocationKey (..),
    AllocationProperty (..),
    BiosphereFlow (..),
    Block (..),
    ClassificationFilter,
    CrossDBLink (..),
    Database (..),
    Exchange (..),
    FileReading (..),
    Licence (..),
    NamedSubcompartment (..),
    Parameter,
    ProcessId,
    ProcessRef (..),
    Reading (..),
    Recipes (..),
    SpareChoice (..),
    SystemModel (..),
    addedNow,
    allocationKeyText,
    exchangeActivityLinkId,
    exchangeFlowId,
    exchanges,
    findProcessIdByActivityUUID,
    flowCasIn,
    flowSubcompartment,
    getActivity,
    madeVariants,
    modelOf,
    noQualityRating,
    nonPlainExchanges,
    parseProcessRef,
    processIdToRef,
    processRefText,
    readingKey,
    sameSubcompartment,
 )
import UnitConversion (UnitConfig)

{- | Copy a loaded database into the runtime registry under the slugified
@newName@.

Looks up the loaded source, builds an independent 'LoadedDatabase' (renamed
config + fresh solver: 'Database' is immutable, so the value itself is shared
safely) and inserts it into the loaded / available / indexed maps.

@newName@ is slugified to the same charset as uploaded databases: the copy is
registered as uploaded (see 'renameConfig'), and uploaded databases are later
deleted by name via 'removeDirectoryRecursive', so an unsanitised name (e.g.
@"../x"@ or @""@) would let the eventual delete escape the uploads directory.

Fails (Left) when the source is not loaded, when @newName@ slugifies to empty,
or when the name already designates a loaded, configured, or in-flight
database: a copy must never silently overwrite an existing entry. The name is
reserved atomically (in 'dmStagingDbs') across the slow solver build, so two
concurrent copies of the same name cannot both pass the existence check.

Answers the copy as loaded, under the name it was registered as: a caller who
typed "My draft" must learn it is @my-draft@ to find it again.
-}
copyDatabase :: DatabaseManager -> Text -> Text -> IO (Either Text LoadedDatabase)
copyDatabase manager srcName newName = do
    let slug = slugify newName
    if T.null slug
        then pure $ Left $ "Invalid copy name (no usable characters): " <> newName
        else
            getDatabase manager srcName >>= \case
                Nothing -> pure $ Left $ "Database not loaded: " <> srcName
                Just src ->
                    withReservedName manager slug (nameIsFree manager slug) $ \() ->
                        registerCopy manager slug src

{- | Whether a name designates nothing yet: not loaded, not configured, and
not being written under by somebody else.

Read inside the transaction that claims it, which is what leaves no window
between finding a name free and taking it.
-}
nameIsFree :: DatabaseManager -> Text -> STM (Either Text ())
nameIsFree manager slug = do
    loadedDbs <- readTVar (dmLoadedDbs manager)
    availableDbs <- readTVar (dmAvailableDbs manager)
    stagingDbs <- readTVar (dmStagingDbs manager)
    pure $
        if M.member slug loadedDbs || M.member slug availableDbs || S.member slug stagingDbs
            then Left ("Database already exists: " <> slug)
            else Right ()

{- | Create an empty database of one's own under @newName@, for an author to
write processes into, their suppliers taken from @depends@ and from itself.

It has no file: its home holds a @meta.toml@ saying it is read from its
journal, and the journal its writes fill. It is loaded the way a restart
loads it, so the two cannot disagree. Every dependency must be loaded
already: a database links only to what is in memory, and a load of several
minutes is not something a create should start unasked.
-}
createDatabase :: DatabaseManager -> Text -> [Text] -> IO (Either Text (LoadedDatabase, [DepLoadResult]))
createDatabase manager newName asked =
    bimap refusalMessage (\made -> (ndDatabase made, ndDependencies made)) <$> creating manager newName asked (const (pure (Right ())))

-- | A database just created, how its dependencies loaded, and what filled it.
data NewDatabase a = NewDatabase
    { ndDatabase :: LoadedDatabase
    , ndDependencies :: [DepLoadResult]
    , ndFilled :: a
    }

{- | Create a database as 'createDatabase' does and write its first processes,
or do neither: when one is refused, the database is taken away and its name is
free again. The name stays reserved in between, so nobody writes in a database
that may still go.
-}
createDatabaseHolding ::
    DatabaseManager ->
    Text ->
    [Text] ->
    Origin ->
    Stated ->
    [AuthoredActivity] ->
    IO (Either WriteRefusal (NewDatabase WriteReport))
createDatabaseHolding manager newName asked origin stated authored =
    creating manager newName asked $ \slug ->
        writeThrough (mutateReserved manager slug origin) manager slug stated CreateActivities authored

-- | Create a database and fill it, under one reservation of its name.
creating ::
    DatabaseManager ->
    Text ->
    [Text] ->
    (Text -> IO (Either WriteRefusal a)) ->
    IO (Either WriteRefusal (NewDatabase a))
creating manager newName asked fill = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    case filter (`M.notMember` loadedDbs) depends of
        _ | T.null slug -> refused ("Invalid name (no usable characters): " <> newName)
        missing@(_ : _) -> refused ("Load " <> T.intercalate ", " missing <> " first: a database depends only on loaded ones")
        [] -> withReservedName manager slug (first WriteFailed <$> nameIsFree manager slug) $ \() -> runExceptT $ do
            (_, deps) <- ExceptT (first WriteFailed <$> loadCreated manager slug depends)
            filled <- ExceptT (fill slug >>= either (\refusal -> Left refusal <$ discardDerived manager slug) (pure . Right))
            -- Read again: what filled it left another value in the registry.
            loaded <- ExceptT (maybe (Left (NotLoaded slug)) Right <$> getDatabase manager slug)
            pure NewDatabase{ndDatabase = loaded, ndDependencies = deps, ndFilled = filled}
  where
    refused :: Text -> IO (Either WriteRefusal b)
    refused = pure . Left . WriteFailed

    slug :: Text
    slug = slugify newName
    depends :: [Text]
    depends = filter (not . T.null . T.strip) asked

{- | Give the created database its home, register it and load it, or take
everything back when the load refuses it.
-}
loadCreated :: DatabaseManager -> Text -> [Text] -> IO (Either Text (LoadedDatabase, [DepLoadResult]))
loadCreated manager slug depends =
    recordCreated slug depends >>= \case
        Left err -> pure (Left err)
        Right recorded -> do
            -- An empty list in meta.toml reads as not settled, which links to
            -- every database loaded beside it: that there is none is kept apart.
            let none = Settled Clicked []
                config = if null depends then recorded{dcDepends = none} else recorded
            atomically $ modifyTVar' (dmAvailableDbs manager) (M.insert slug config)
            when (null depends) $
                keepDependencies manager slug none
            loadDatabase manager slug >>= \case
                Left err -> Left err <$ discardDerived manager slug
                Right result -> pure (Right result)

-- | Keep the dependencies of a database for the next start; a failure is said in the log, since they hold until then.
keepDependencies :: DatabaseManager -> Text -> Dependencies -> IO ()
keepDependencies manager slug =
    recordDependencies manager slug >=> either (reportProgress Warning . T.unpack . (("the dependencies of " <> slug <> " hold until the restart only: ") <>)) pure

{- | Write the created database's home, and the config a restart reads back
from it, so the database is the same before and after one.
-}
recordCreated :: Text -> [Text] -> IO (Either Text DatabaseConfig)
recordCreated slug depends = inNewHome slug $ \home -> do
    added <- addedNow
    let meta =
            UploadedDB.UploadMeta
                { UploadedDB.umVersion = UploadedDB.metaVersion
                , UploadedDB.umDisplayName = slug
                , UploadedDB.umDescription = Nothing
                , UploadedDB.umFormat = UnknownFormat
                , UploadedDB.umDataPath = "."
                , UploadedDB.umDepends = depends
                , UploadedDB.umSource = Nothing
                , UploadedDB.umReading = FromJournal
                , UploadedDB.umBuiltIn = Nothing
                , UploadedDB.umLicence = LicenceUnstated
                , UploadedDB.umRelease = Nothing
                , UploadedDB.umRequires = []
                , UploadedDB.umPackageMethod = Nothing
                , UploadedDB.umAdded = Just added
                }
    UploadedDB.writeUploadMeta home meta
    pure (Right (uploadMetaToConfig slug home meta))

{- | Run @write@ in a new home for the database @slug@, taken away again when
it fails: a refused database leaves nothing on disk.

A home already on disk is refused even when no registry names it: a
@meta.toml@ this engine cannot read leaves its database out of the registry,
on disk for a binary that reads it, and its journal would be replayed into the
database written there.
-}
inNewHome :: Text -> (FilePath -> IO (Either Text a)) -> IO (Either Text a)
inNewHome slug write = do
    home <- (</> T.unpack slug) <$> UploadedDB.getDatabaseUploadsDir
    taken <- doesDirectoryExist home
    if taken
        then pure (Left ("Database already exists: " <> slug <> " (its directory is on disk)"))
        else do
            written <- either (\(err :: SomeException) -> Left ("could not record the database " <> slug <> ": " <> T.pack (show err))) id <$> try (createDirectoryIfMissing True home >> write home)
            written <$ when (isLeft written) (removePathForcibly home)

-- | The name a database is made again under, and its description.
data Naming = Naming
    { nmName :: !Text
    , nmDescription :: !(Maybe Text)
    }

-- | A database made again from a work package: its name here, what the package asked for and what stands for it, and the database made of the original's files the package carried, if it made one.
data Imported = Imported
    { imName :: !Text
    , imArrival :: !Arrival
    , imOriginal :: !(Maybe Text)
    }

{- | What an import needs from its caller: why there is no room for that many
more databases, if there is none, and how the package's files are written into
a home: its journal and mapping, and the files it carries for them to replay
on.
-}
data Intake = Intake
    { inRoom :: !(Int -> IO (Maybe Text))
    , inSaveWork :: !(FilePath -> IO (Either Text ()))
    , inSaveOriginal :: !(CarriedOriginal -> FilePath -> IO (Either Text ()))
    }

-- | The original a work package's journal replays on, and the database of this engine that stands for it.
data StandingOrigin = StandingOrigin
    { soLanded :: !Landed
    , soConfig :: !DatabaseConfig
    }

-- | A database an import wrote, not yet registered, and what the package asked for and what stands for it.
data Recorded = Recorded
    { rcConfig :: !DatabaseConfig
    , rcArrival :: !Arrival
    }

-- | Why a work package was not imported: no room for the databases it makes, which a plan decides, or anything else.
data ImportRefusal = NoRoom !Text | CannotImport !Text
    deriving (Eq, Show)

-- | The reason, whichever it is.
importRefusalText :: ImportRefusal -> Text
importRefusalText = \case
    NoRoom reason -> reason
    CannotImport reason -> reason

-- | Why a name was not claimed: another took it first, or the action under it failed.
data NameClaim = NameTaken | ClaimFailed !Text

{- | Make again the database a work package carries: its journal and relink
mapping written to a home of its own, replayed on the databases of this engine
that stand for the ones it was written on, on the files the database was
uploaded with, which lie in its home as its upload left them, or on the files
of its original: those of a database held here, or those the package carries,
made a database of their own beside it. Nothing is written until each is
found: a package lacking one is refused whole, naming them all. Both databases
are written before either is registered, and registered together: an import
that fails leaves neither. Registered and not loaded: its Load replays it, and refuses
while a database it needs is not loaded.
-}
importWork :: DatabaseManager -> Naming -> Intake -> Work -> IO (Either ImportRefusal Imported)
importWork manager Naming{nmName = newName, nmDescription = description} intake work = do
    configs <- readTVarIO (dmAvailableDbs manager)
    case arrivalOf configs work of
        _ | T.null slug -> pure (Left (CannotImport ("Invalid name (no usable characters): " <> newName)))
        Left refusal -> pure (Left (CannotImport refusal))
        Right Landing{lnDepends = depends, lnOrigin = origin} -> case origin of
            OnLanded landed@Landed{lgFiles = InPackage carried} ->
                withRoom 2 . reserving slug . claimOriginalName (askName (lgAsked landed)) $ \name ->
                    inNewHome
                        name
                        ( \home -> runExceptT $ do
                            original <- ExceptT (recordOriginal name landed carried home)
                            recorded <- ExceptT (inNewHome slug (recordWork configs depends (Just (StandingOrigin landed original))))
                            pure (recorded, original)
                        )
                        >>= traverse (\(recorded, original) -> register recorded (Just original))
            OnLanded landed@Landed{lgFiles = HeldHere config} ->
                withRoom 1 . reserving slug $ inNewHome slug (recordWork configs depends (Just (StandingOrigin landed config))) >>= traverse (`register` Nothing)
            OnItsOwn carried ->
                withRoom 1 . reserving slug $ inNewHome slug (recordOwn depends carried) >>= traverse (`register` Nothing)
            OnNoFiles ->
                withRoom 1 . reserving slug $ inNewHome slug (recordWork configs depends Nothing) >>= traverse (`register` Nothing)
  where
    slug :: Text
    slug = slugify newName

    withRoom :: Int -> IO (Either Text Imported) -> IO (Either ImportRefusal Imported)
    withRoom count act = inRoom intake count >>= maybe (first CannotImport <$> act) (pure . Left . NoRoom)

    reserving :: Text -> IO (Either Text a) -> IO (Either Text a)
    reserving name act = withReservedName manager name (nameIsFree manager name) (const act)

    {- The original's name where it was packaged, else suffixed: the copy itself
    may be taking it, as a database edited in place is its own original. Each
    is claimed as it is found free, here and on the disk, so no other import
    takes it between.
    -}
    claimOriginalName :: forall a. Text -> (Text -> IO (Either Text a)) -> IO (Either Text a)
    claimOriginalName asked act = claim (base : [base <> "-original" <> suffix | suffix <- "" : map (("-" <>) . T.pack . show) [2 :: Int ..]])
      where
        base :: Text
        base = slugify asked

        claim :: [Text] -> IO (Either Text a)
        claim [] = pure (Left ("No name is free for the files of " <> asked <> "."))
        claim (candidate : rest) = do
            onDisk <- doesDirectoryExist . (</> T.unpack candidate) =<< UploadedDB.getDatabaseUploadsDir
            if candidate == slug || onDisk
                then claim rest
                else
                    withReservedName manager candidate (first (const NameTaken) <$> nameIsFree manager candidate) (const (first ClaimFailed <$> act candidate)) >>= \case
                        Left NameTaken -> claim rest
                        Left (ClaimFailed err) -> pure (Left err)
                        Right done -> pure (Right done)

    register :: Recorded -> Maybe DatabaseConfig -> IO Imported
    register Recorded{rcConfig = config, rcArrival = arrival} original = do
        atomically $ do
            mapM_ (\o -> modifyTVar' (dmAvailableDbs manager) (M.insert (dcName o) o)) original
            modifyTVar' (dmAvailableDbs manager) (M.insert slug config)
        -- It links where the package said, after a restart too: one written on no database links to none.
        keepDependencies manager slug (dcDepends config)
        pure Imported{imName = slug, imArrival = arrival, imOriginal = dcName <$> original}

    -- The original's files, as the package carries them, made a database of their own: its dependencies left to choose, as an upload's are.
    recordOriginal :: Text -> Landed -> CarriedOriginal -> FilePath -> IO (Either Text DatabaseConfig)
    recordOriginal name Landed{lgAsked = asked} carried home = do
        added <- addedNow
        runExceptT $ do
            format <- saveFiles carried home
            let meta =
                    UploadedDB.UploadMeta
                        { UploadedDB.umVersion = UploadedDB.metaVersion
                        , UploadedDB.umDisplayName = caDisplayName carried <> (if name == slugify (askName asked) then "" else " (original)")
                        , UploadedDB.umDescription = Nothing
                        , UploadedDB.umFormat = format
                        , UploadedDB.umDataPath = caDataPath carried
                        , UploadedDB.umDepends = []
                        , UploadedDB.umSource = Nothing
                        , UploadedDB.umReading = FromFiles (caReading carried)
                        , UploadedDB.umBuiltIn = Nothing
                        , UploadedDB.umLicence = wkLicence work
                        , UploadedDB.umRelease = askRelease asked
                        , UploadedDB.umRequires = []
                        , UploadedDB.umPackageMethod = Nothing
                        , UploadedDB.umAdded = Just added
                        }
            liftIO (UploadedDB.writeUploadMeta home meta)
            pure (uploadMetaToConfig name home meta)

    -- The database on the files it was uploaded with, in its own home as an upload leaves them.
    recordOwn :: [Retained] -> CarriedOriginal -> FilePath -> IO (Either Text Recorded)
    recordOwn depends carried home = do
        added <- addedNow
        let arrival :: Arrival
            arrival = Arrival{arOrigin = Nothing, arDepends = depends}
        runExceptT $ do
            format <- saveFiles carried home
            saveHistory home
            let meta =
                    UploadedDB.UploadMeta
                        { UploadedDB.umVersion = UploadedDB.metaVersion
                        , UploadedDB.umDisplayName = newName
                        , UploadedDB.umDescription = description
                        , UploadedDB.umFormat = format
                        , UploadedDB.umDataPath = caDataPath carried
                        , UploadedDB.umDepends = map rtHere depends
                        , UploadedDB.umSource = Nothing
                        , UploadedDB.umReading = FromFiles (caReading carried)
                        , UploadedDB.umBuiltIn = Nothing
                        , UploadedDB.umLicence = wkLicence work
                        , UploadedDB.umRelease = Nothing
                        , UploadedDB.umRequires = []
                        , UploadedDB.umPackageMethod = Nothing
                        , UploadedDB.umAdded = Just added
                        }
            liftIO $ do
                UploadedDB.writeUploadMeta home meta
                writeArrival home arrival
            pure Recorded{rcConfig = (uploadMetaToConfig slug home meta){dcDepends = Settled Clicked (map rtHere depends)}, rcArrival = arrival}

    {- The files a package carries, written into this home, and their format.
    None may take a name the engine keeps there: a matrix cache or a journal
    planted among them would be read as the engine's own. The flows of an ILCD
    folder kept read, which engines up to 0.21.0 let travel, are left behind.
    -}
    saveFiles :: CarriedOriginal -> FilePath -> ExceptT Text IO DatabaseFormat
    saveFiles carried home = do
        let files = filter (not . isFlowCache . cfPath) (caFiles carried)
        forM_ files $ \CarriedFile{cfPath = path} ->
            when (maybe False takesKeptName (underFolder path)) $
                throwE ("The package names " <> T.pack path <> ", a name the engine keeps for itself: it is not one a Volca made.")
        ExceptT (inSaveOriginal intake carried{caFiles = files} home)
        let dataPath = home </> caDataPath carried
        present <- liftIO (doesPathExist dataPath)
        -- Refused here, not met at the first load.
        unless present (throwE ("The package's files are read at " <> T.pack (caDataPath carried) <> ", which the package does not carry."))
        -- Read from the files, as discovery reads it again at every restart.
        liftIO (detectDatabaseFormat dataPath)

    -- The journal and relink mapping a package carries, written into this home and read as a load reads them: one that does not read is refused here, not met at the first load.
    saveHistory :: FilePath -> ExceptT Text IO ()
    saveHistory home = do
        ExceptT (inSaveWork intake home)
        _ <- withExceptT ("The package's journal does not read: " <>) (ExceptT (readJournal home))
        relinked <- liftIO (doesFileExist (supplierMappingPath home))
        when relinked $ do
            units <- liftIO (getMergedUnitConfig manager)
            bytes <- liftIO (BS.readFile (supplierMappingPath home))
            void . withExceptT ("The package's relink mapping does not read: " <>) . except $
                first (T.pack . show) (TE.decodeUtf8' bytes) >>= readSupplierMapping units

    recordWork :: M.Map Text DatabaseConfig -> [Retained] -> Maybe StandingOrigin -> FilePath -> IO (Either Text Recorded)
    recordWork configs depends origin home = do
        -- The files are those of the database at the end of the original's chain of sources, and so are their patches.
        let owner :: Maybe DatabaseConfig
            owner = filesOwner configs . soConfig <$> origin
            arrival :: Arrival
            arrival = Arrival{arOrigin = retainedOrigin <$> origin, arDepends = depends}
        dataPath <- maybe (pure ".") (makeAbsolute . dcPath) owner
        added <- addedNow
        runExceptT $ do
            saveHistory home
            let meta =
                    UploadedDB.UploadMeta
                        { UploadedDB.umVersion = UploadedDB.metaVersion
                        , UploadedDB.umDisplayName = newName
                        , UploadedDB.umDescription = description
                        , UploadedDB.umFormat = fromMaybe UnknownFormat (dcFormat =<< owner)
                        , UploadedDB.umDataPath = dataPath
                        , UploadedDB.umDepends = map rtHere depends
                        , UploadedDB.umSource = dcName . soConfig <$> origin
                        , UploadedDB.umReading = maybe FromJournal (FromFiles . lgReading . soLanded) origin
                        , UploadedDB.umBuiltIn = Nothing
                        , -- The terms in force for the files it reads, kept for the day their database is gone, as a copy keeps them.
                          UploadedDB.umLicence = maybe (wkLicence work) (licenceOf configs . soConfig) origin
                        , UploadedDB.umRelease = Nothing
                        , UploadedDB.umRequires = []
                        , UploadedDB.umPackageMethod = Nothing
                        , UploadedDB.umAdded = Just added
                        }
            liftIO $ do
                UploadedDB.writeUploadMeta home meta
                writeArrival home arrival
            -- Discovery gives it the patches again at the next restart.
            pure Recorded{rcConfig = (uploadMetaToConfig slug home meta){dcDepends = Settled Clicked (map rtHere depends), dcPatches = foldMap dcPatches owner}, rcArrival = arrival}

    retainedOrigin :: StandingOrigin -> OriginRetained
    retainedOrigin StandingOrigin{soLanded = landed, soConfig = config} =
        OriginRetained
            { orAsked = lgAsked landed
            , orHere = dcName config
            , orCarried = case lgFiles landed of
                InPackage _ -> True
                HeldHere _ -> False
            }

{- | Make a parent of a database read from its files, or a child of a parent,
and register it under @newName@.

Not a copy. A copy shares the source's value as it stands, and the division
is what produced that value: it decides the inventory of every process the load
produces. A parent reads the source's files again with every block of several
products kept whole; a child divides the parent as it stands in memory, edits
and all, by its system model. Either is a full load -- tens of seconds where a
copy is instantaneous -- which is why this hands back what a load hands back
rather than what a copy does.

The home it writes is a copy's home: no data of its own, 'umDataPath' pointing
at the source's files and 'umSource' naming whose they are, plus how it is
read, without which a restart would rebuild it as @declared@ under a name
promising otherwise; a child's model is kept beside it. The journal of a
source read from files is deliberately left behind: an edit is recorded
against a process its shares produced, and kept whole that process need not
exist. The load says so when there is one.
-}
deriveDatabase ::
    DatabaseManager ->
    Text ->
    Text ->
    Derivation ->
    IO (Either Text (LoadedDatabase, [DepLoadResult]))
deriveDatabase manager srcName newName derivation = do
    availableDbs <- readTVarIO (dmAvailableDbs manager)
    case M.lookup srcName availableDbs of
        Nothing -> pure (Left ("Database not found: " <> srcName))
        Just srcConfig
            | T.null slug -> pure (Left ("Invalid name (no usable characters): " <> newName))
            | Just refusal <- unfit (dcReading srcConfig) -> pure (Left refusal)
            | otherwise ->
                withReservedName manager slug (nameIsFree manager slug) $ \() ->
                    loadDerived manager slug srcConfig derivation
  where
    slug :: Text
    slug = slugify newName

    -- A parent is read from files declaring their shares; a child is divided
    -- from a parent. Anything else is that database under another name, or a
    -- reading that no longer exists.
    unfit :: Reading -> Maybe Text
    unfit reading = case (derivation, reading) of
        (AsParent, FromFiles ReadDeclared) -> Nothing
        (AsParent, FromFiles ReadWhole) -> Just (srcName <> " is already a parent: the result would be that database under another name")
        (AsParent, ByModel _) -> Just (srcName <> " is a child: derive the parent from the database whose files it reads")
        (AsChild _, FromFiles ReadWhole) -> Nothing
        (AsChild _, FromFiles ReadDeclared) -> Just notParent
        (AsChild _, ByModel _) -> Just notParent
        (AsParent, FromJournal) -> Just fromJournal
        (AsChild _, FromJournal) -> Just fromJournal
    notParent = srcName <> " is not a parent: derive a parent from it first, then the child from that parent"
    fromJournal = srcName <> " is written by its journal and reads no file: there is nothing to divide again"

-- | What a derivation makes of its source.
data Derivation
    = -- | A parent: the source's files read again, every block of several products kept whole.
      AsParent
    | -- | A child: the parent divided by a system model.
      AsChild !SystemModel

{- | The derivation a request asks for: a parent, or a child with the text of
its system model. Exactly one: a request naming both, or neither, says
nothing a derivation could follow.
-}
derivationOf :: Bool -> Maybe Text -> Either Text Derivation
derivationOf parent model = case (parent, model) of
    (True, Nothing) -> Right AsParent
    (False, Just text) -> AsChild <$> parseSystemModel text
    (True, Just _) -> Left "ask for a parent or give a system model, not both"
    (False, Nothing) -> Left "ask for a parent, or give the text of the system model that divides a child from its parent"

-- | How the derived database is read.
derivedReading :: Derivation -> Reading
derivedReading derivation = case derivation of
    AsParent -> FromFiles ReadWhole
    AsChild model -> ByModel model

{- | Give the derived database a home, register it, load it, and keep it only
if the key actually divided something.

A key that divided no block leaves a database identical to its source, under a
name saying its shares were recomputed, and costing a second database in
memory and a second matrix cache on disk. There is no way to know that without
loading -- what a property divides depends on what each block states -- so the
load happens and is then thrown away, home and cache with it.
-}
loadDerived ::
    DatabaseManager ->
    Text ->
    DatabaseConfig ->
    Derivation ->
    IO (Either Text (LoadedDatabase, [DepLoadResult]))
loadDerived manager slug srcConfig derivation = do
    -- The terms in force, recorded so a derived database whose source is
    -- later gone keeps the ones it was served under.
    inForce <- licenceOf <$> readTVarIO (dmAvailableDbs manager) <*> pure srcConfig
    recordDerived slug srcConfig{dcLicence = inForce} (derivedReading derivation) >>= \case
        Left err -> pure (Left err)
        Right derivedConfig -> do
            atomically $ modifyTVar' (dmAvailableDbs manager) (M.insert slug derivedConfig)
            -- It links where its source does, after a restart too: a source
            -- left with no dependency on its setup page leaves it none.
            keepDependencies manager slug (dcDepends derivedConfig)
            loadDatabase manager slug >>= \case
                Left err -> Left err <$ discardDerived manager slug
                Right (loaded, deps) -> do
                    unitConfig <- getMergedUnitConfig manager
                    case dividedRefusal unitConfig (derivedReading derivation) (dcName srcConfig) (ldDatabase loaded) of
                        Nothing -> pure (Right (loaded, deps))
                        Just refusal -> Left refusal <$ discardDerived manager slug

{- | Why the key divided nothing worth keeping, when it did.

The coproducts a key divided share an activity, so a block it divided is
several processes under one activity and a block it could not is the single
process it came in as. Counting the first is the only measure of what a key did
to a database, and both numbers are named: @0 of 4087@ says the source carries
blocks and none of them could be weighed, where @0 of 0@ would say it carries
none at all.
-}
dividedRefusal :: UnitConfig -> Reading -> Text -> Database -> Maybe Text
dividedRefusal unitConfig reading srcName db = case reading of
    -- Kept whole rather than divided: a parent worth keeping holds at least
    -- one block every product of which declares a share, the blocks the
    -- source's own shares divide. One missing a share is whole under both.
    FromFiles ReadWhole
        | any keptWhole (dbActivities db) -> Nothing
        | otherwise -> Just ("none kept no process of several products whole in " <> srcName <> sameDatabase)
    -- A substitution changes the blocks it takes, divided or not; a method parameter the processes it moves.
    ByModel model | not (null (smSubstitutions model)) || not (null (smParameters model)) -> Nothing
    _
        | divided > 0 -> Nothing
        | otherwise ->
            Just $
                allocationKeyText key
                    <> " divided 0 of the "
                    <> T.pack (show wholeBlocks)
                    <> " blocks of "
                    <> srcName
                    <> sameDatabase
                    <> reasons
  where
    key :: AllocationKey
    key = readingKey reading

    -- A block the key could not weigh is still whole in the derived database,
    -- so weighing it again names what it lacks. A child's exceptions answer
    -- for their own blocks when it is divided; its default names the rest.
    reasons :: Text
    reasons = case key of
        Declared -> ""
        Unallocated -> ""
        ByProperty prop -> case propertyKeyRefusals (Allocating key unitConfig (dbUnits db)) (V.toList (dbActivities db)) of
            [] -> ""
            refused ->
                ". "
                    <> T.intercalate "; " [name <> " -- " <> describePropertyRefusal prop reason | (name, reason) <- take 3 refused]
                    <> (if length refused > 3 then "; and " <> T.pack (show (length refused - 3)) <> " more" else "")

    sameDatabase :: Text
    sameDatabase = ": the result would be that database under another name"

    blocks :: M.Map UUID.UUID (NonEmpty ProcessId)
    blocks = dbActivityUUIDIndex db

    divided :: Int
    divided = length (filter ((> 1) . NE.length) (M.elems blocks))

    -- With none divided, each block of several products is still one process
    -- making them all; a process of one product was never a block to divide.
    wholeBlocks :: Int
    wholeBlocks = V.length (V.filter severalProducts (dbActivities db))

{- | Undo a derivation that will not be kept: unload it, then take its home
and its cache. 'deleteUpload' rather than 'removeDatabase': nothing was made
from a database this young, so another upload that does not read is no reason
to keep it.

The unload is skipped when the load is what failed, since nothing was
registered to unload and the refusal it answers would be a second warning
saying so beside the real one.

What is left behind if a step fails is a registry entry or a directory nobody
asked for, so both are reported: the caller is already on its way to returning
the refusal that brought us here.
-}
discardDerived :: DatabaseManager -> Text -> IO ()
discardDerived manager slug = do
    loaded <- M.member slug <$> readTVarIO (dmLoadedDbs manager)
    unloaded <- if loaded then unloadDatabase manager slug else pure (Right ())
    warnLeftover "unload" unloaded
    known <- M.lookup slug <$> readTVarIO (dmAvailableDbs manager)
    when (isRight unloaded) $ mapM_ (deleteUpload manager >=> warnLeftover "delete") known
  where
    warnLeftover :: Text -> Either Text () -> IO ()
    warnLeftover step =
        either
            (\err -> reportProgress Warning . T.unpack $ "could not " <> step <> " " <> slug <> ": " <> err)
            pure

{- | Write the derived database's home and return the config it loads from.

The path is the source's own, made absolute for the same reason a copy's is:
it is read back from a home of its own, where a path relative to the working
directory would mean somewhere else.
-}
recordDerived :: Text -> DatabaseConfig -> Reading -> IO (Either Text DatabaseConfig)
recordDerived slug srcConfig reading = do
    written <- try $ do
        uploadsDir <- UploadedDB.getDatabaseUploadsDir
        let home = uploadsDir </> T.unpack slug
        createDirectoryIfMissing True home
        sourcePath <- makeAbsolute (dcPath srcConfig)
        added <- addedNow
        edited <- journalHasEntries (uploadsDir </> T.unpack (dcName srcConfig))
        -- A parent's edits are not left behind by its child: it is divided
        -- from the parent as it stands in memory.
        when (edited && isNothing (modelOf reading)) . reportProgress Warning . T.unpack $
            "the edits recorded on "
                <> dcName srcConfig
                <> " stay behind: each names a process its shares produced, and "
                <> slug
                <> " reads the same files kept whole"
        UploadedDB.writeUploadMeta
            home
            UploadedDB.UploadMeta
                { UploadedDB.umVersion = UploadedDB.metaVersion
                , UploadedDB.umDisplayName = slug
                , UploadedDB.umDescription = dcDescription srcConfig
                , UploadedDB.umFormat = fromMaybe UnknownFormat (dcFormat srcConfig)
                , UploadedDB.umDataPath = sourcePath
                , UploadedDB.umDepends = dependsNames (dcDepends srcConfig)
                , UploadedDB.umSource = Just (dcName srcConfig)
                , UploadedDB.umReading = reading
                , UploadedDB.umBuiltIn = Nothing
                , UploadedDB.umLicence = dcLicence srcConfig
                , UploadedDB.umRelease = Nothing
                , UploadedDB.umRequires = dcRequires srcConfig
                , UploadedDB.umPackageMethod = Nothing
                , UploadedDB.umAdded = Just added
                }
        pure
            srcConfig
                { dcName = slug
                , dcAdded = Just added
                , dcDisplayName = slug
                , dcPath = sourcePath
                , dcLoad = False
                , dcDefault = False
                , dcIsUploaded = True
                , dcDeletable = True
                , dcReading = reading
                , dcSource = Just (dcName srcConfig)
                , dcRelease = Nothing
                }
    pure $ case written of
        Right config -> Right config
        Left (err :: SomeException) ->
            Left $ "could not record the derived database " <> slug <> ": " <> T.pack (show err)

{- | Build the copy's solver/index and insert it under @slug@. Caller holds the
'dmStagingDbs' reservation for @slug@.

The home is written before anything is registered: a copy that cannot be
recorded on disk would work until the restart and then be gone, which is the
kind of quiet loss this ordering exists to refuse. Nothing after the write can
fail into an inconsistent state: the registry swap is a pure STM commit.
-}
registerCopy :: DatabaseManager -> Text -> LoadedDatabase -> IO (Either Text LoadedDatabase)
registerCopy manager slug loaded = do
    -- The terms and dependencies in force, not the ones the source was loaded
    -- with: a change since reached the registry and not the loaded config.
    configs <- readTVarIO (dmAvailableDbs manager)
    let srcConfig = ldConfig loaded
        deps = maybe (dcDepends srcConfig) dcDepends (M.lookup (dcName srcConfig) configs)
        src = loaded{ldConfig = srcConfig{dcLicence = licenceOf configs srcConfig, dcDepends = deps}}
    added <- addedNow
    recordCopy slug added src >>= \case
        Left err -> pure (Left err)
        Right () -> do
            let copiedDb = ldDatabase src
                newConfig = renameConfig slug added (ldConfig src)
            -- Fresh solver: a distinct name keys a distinct factorization cache.
            solver <- solverFor slug copiedDb
            let copied =
                    LoadedDatabase
                        { ldDatabase = copiedDb
                        , ldSharedSolver = solver
                        , ldConfig = newConfig
                        , ldSupplierMapping = ldSupplierMapping src
                        }
            atomically $ do
                publishLoaded manager slug copied
                modifyTVar' (dmAvailableDbs manager) (M.insert slug newConfig)
            clearMethodMappingCacheForDb manager slug
            -- The copy links where its source does, after a restart too: a
            -- source left with no dependency on its setup page keeps none.
            keepDependencies manager slug (dcDepends newConfig)
            pure (Right copied)

{- | Give the copy a home: a directory of its own holding the @meta.toml@ that
describes it and, once it is edited, its journal.

It is written now rather than at the first edit, so a copy survives a restart
from the moment it exists. The home holds no data: @dataPath@ points at the
source's own files, which the copy reads and never writes, and @source@ names
whose they are so a delete can refuse to take files a copy still needs. That
is what makes a copy cost a directory rather than a second database.

The copy forks from the source as it stands, not as it was uploaded: what was
copied is the source's value /after/ its edits, but its files never carry
them, so the copy starts from a snapshot of the source's journal and a load
replays the source's edits before its own. Edits the source makes later
belong to the source alone. Its saved scenarios come along the same way: they
are work on that data.
-}
recordCopy :: Text -> AddedAt -> LoadedDatabase -> IO (Either Text ())
recordCopy slug added src = do
    written <- try $ do
        uploadsDir <- UploadedDB.getDatabaseUploadsDir
        let home = uploadsDir </> T.unpack slug
            config = ldConfig src
            srcJournal = journalPath (uploadsDir </> T.unpack (dcName config))
        createDirectoryIfMissing True home
        -- The source's path may be relative to the working directory, while
        -- the copy's is read back from its own home; 'uploadMetaToConfig'
        -- keeps an absolute path as it is. A database read from its journal
        -- reads no file: its copy keeps to its own home, where the journal is.
        sourcePath <- case dcReading config of
            FromJournal -> pure "."
            FromFiles _ -> makeAbsolute (dcPath config)
            ByModel _ -> makeAbsolute (dcPath config)
        hasJournal <- doesFileExist srcJournal
        when hasJournal $ copyFile srcJournal (journalPath home)
        -- The mapping the source was relinked with, so a load of the copy links as the source does.
        forM_ (ldSupplierMapping src) $ \mapping ->
            BS.writeFile (supplierMappingPath home) (TE.encodeUtf8 (smCsv mapping))
        let srcScenarios = journalPath (scenariosHome (uploadsDir </> T.unpack (dcName config)))
        hasScenarios <- doesFileExist srcScenarios
        when hasScenarios $ do
            createDirectoryIfMissing True (scenariosHome home)
            copyFile srcScenarios (journalPath (scenariosHome home))
        UploadedDB.writeUploadMeta
            home
            UploadedDB.UploadMeta
                { UploadedDB.umVersion = UploadedDB.metaVersion
                , UploadedDB.umDisplayName = slug
                , UploadedDB.umDescription = dcDescription config
                , UploadedDB.umFormat = fromMaybe UnknownFormat (dcFormat config)
                , UploadedDB.umDataPath = sourcePath
                , UploadedDB.umDepends = dependsNames (dcDepends config)
                , UploadedDB.umSource = Just (dcName config)
                , -- A copy holds the source's value as it stands, which the
                  -- source's own key produced.
                  UploadedDB.umReading = dcReading config
                , UploadedDB.umBuiltIn = Nothing
                , UploadedDB.umLicence = dcLicence config
                , UploadedDB.umRelease = Nothing
                , UploadedDB.umRequires = dcRequires config
                , UploadedDB.umPackageMethod = Nothing
                , UploadedDB.umAdded = Just added
                }
    pure $ case written of
        Right () -> Right ()
        Left (err :: SomeException) ->
            Left $ "could not record the copy " <> slug <> ": " <> T.pack (show err)

{- | Rename a config for the copy: new internal name, derived display name, and
forced deletable/uploaded so the copy can be removed again via the normal
delete path (the source may be a TOML-pinned, non-deletable database).

The source it names is the one 'recordCopy' writes to the copy's home, so a
listing says the same thing before and after the restart that reads it back.
So is the moment it was made, which is the copy's own and not the source's.
-}
renameConfig :: Text -> AddedAt -> DatabaseConfig -> DatabaseConfig
renameConfig newName added cfg =
    cfg
        { dcName = newName
        , dcDisplayName = newName
        , dcIsUploaded = True
        , dcDeletable = True
        , dcSource = Just (dcName cfg)
        , dcRelease = Nothing
        , dcAdded = Just added
        }

-- ---------------------------------------------------------------------------
-- Writing authored activities
-- ---------------------------------------------------------------------------

{- | Which way a batch is meant to land: added to the collection, or written
over the one process the caller names.
-}
data WriteVerb = CreateActivities | ReplaceActivity Text

{- | Why a write did not happen, in the terms its caller has to answer in.

Each constructor exists because a different response is owed: an HTTP client
needs 404 apart from 409 apart from 400, and someone at a terminal needs to be
told which of "there is no such database", "that one is not yours to write"
and "your file has four problems" happened. A single error string would force
both to guess by reading it.
-}
data WriteRefusal
    = NotLoaded Text
    | NotWritable Text
    | Malformed [Text]
    | AlreadyPresent [Text]
    | NotPresent [Text]
    | WriteFailed Text

-- | What a write produced.
data WriteReport = WriteReport
    { wrWritten :: [Text]
    , wrWholes :: [SeveralWritten]
    -- ^ The processes of several products among them, in the order of the request.
    , wrPersisted :: Bool
    , wrWarnings :: [Text]
    }

-- | A process of several products just written: its bare identifier, and those of its products as stated.
data SeveralWritten = SeveralWritten
    { swProcess :: Text
    , swProducts :: [Text]
    }

{- | Validate a batch of authored activities against a loaded database and, if
nothing is wrong with it, write it.

This is the whole of authoring above the primitives, shared by the HTTP
endpoints and the command line so the two cannot drift on what is allowed.
Refusals are classified rather than stringly-typed, because the two callers
owe their users different answers to the same refusal.

A database the engine reads from its configuration is refused: that is
background data the whole installation shares, and a copy or an upload is
where authoring belongs.
-}
writeActivities ::
    DatabaseManager ->
    Text ->
    Origin ->
    Stated ->
    WriteVerb ->
    [AuthoredActivity] ->
    IO (Either WriteRefusal WriteReport)
writeActivities manager dbName origin = writeThrough (mutateUploadedDatabase manager dbName origin) manager dbName

-- | 'writeActivities', the change made by the function given: whether it reserves the name or its caller did is its affair.
writeThrough ::
    (NonEmpty Change -> IO (Either Text MutationOutcome)) ->
    DatabaseManager ->
    Text ->
    Stated ->
    WriteVerb ->
    [AuthoredActivity] ->
    IO (Either WriteRefusal WriteReport)
writeThrough mutate manager dbName stated verb authored =
    judgeWrite manager dbName verb authored >>= either (pure . Left) commit
  where
    -- Everything 'judgeWrite' judged was a snapshot taken before the reservation;
    -- 'mutateReserved' re-reads the database under it and validates the
    -- operation again against what is actually there, so a batch overtaken by
    -- a concurrent edit is refused rather than written with a supplier link
    -- that no longer resolves. In that rare interleaving the refusal degrades
    -- from a classified status to a 'WriteFailed' message, never to a dangling
    -- link. Identity minting is pure, so the keys cannot differ between the
    -- two runs.
    commit judged = do
        outcome <- mutate (pure (Change stated (jwOperation judged)))
        pure $ case outcome of
            Left err -> Left (WriteFailed err)
            Right done ->
                Right
                    WriteReport
                        { wrWritten = concatMap productsIn rows
                        , wrWholes = mapMaybe wholeWritten rows
                        , wrPersisted = moPersisted done
                        , wrWarnings = jwWarnings judged <> moWarnings done
                        }
      where
        rows :: [Row]
        rows = map riRow (jwResolved judged)

        productsIn :: Row -> [Text]
        productsIn = map processRefText . rowProducts

        wholeWritten :: Row -> Maybe SeveralWritten
        wholeWritten row = case row of
            WholeRow _ _ -> Just (SeveralWritten (rowText row) (productsIn row))
            ProcessRow _ _ -> Nothing

-- | What a person sends to write in a process model, and what they say of the change.
data RecipesSent = RecipesSent
    { stStated :: !Stated
    , stAsked :: !RecipesAsked
    }

{- | Write files of a process model into a database, and compute its processes
again. The database is read once its name is reserved: the write is judged,
and records what it changes, against the model held then, which another write
would have moved. A write that changes nothing leaves the journal as it is.
-}
writeRecipes :: DatabaseManager -> Text -> Origin -> RecipesSent -> IO (Either WriteRefusal RecipesReport)
writeRecipes manager dbName origin sent =
    withReservedName manager dbName (first WriteFailed <$> notAlreadyRunning manager dbName) $ \() ->
        getDatabase manager dbName >>= \case
            Nothing -> pure (Left (NotLoaded dbName))
            Just loaded
                | not (dcIsUploaded (ldConfig loaded)) -> pure (Left (NotWritable dbName))
                | otherwise -> do
                    given <- writeContext manager (ldDatabase loaded)
                    either (pure . Left . Malformed . NE.toList) commit (planRecipes given (stAsked sent))
  where
    commit :: RecipePlan -> IO (Either WriteRefusal RecipesReport)
    commit plan = bimap WriteFailed (told (plReport plan)) <$> maybe (pure (Right [])) record (plWritten plan)

    record :: Transfer -> IO (Either Text [Text])
    record written = fmap moWarnings <$> mutateReserved manager dbName origin (pure (Change (stStated sent) (recipesOp written)))

    told :: RecipesReport -> [Text] -> RecipesReport
    told report warnings = report{rtWarnings = rtWarnings report <> warnings}

-- | The process model a database keeps, and what a write of the same files would do now. A database without one keeps no file.
databaseRecipes :: DatabaseManager -> Text -> IO (Either WriteRefusal RecipesReport)
databaseRecipes manager dbName =
    getDatabase manager dbName >>= maybe (pure (Left (NotLoaded dbName))) (fmap (Right . readRecipes) . writeContext manager . ldDatabase)

-- | The model a database would keep with these files, line by line. Nothing is written, so one that takes no write is read too, and says it among the refusals.
recipesSheet :: DatabaseManager -> Text -> RecipesAsked -> IO (Either WriteRefusal Sheet)
recipesSheet manager dbName asked =
    getDatabase manager dbName >>= \case
        Nothing -> pure (Left (NotLoaded dbName))
        Just loaded -> do
            given <- writeContext manager (ldDatabase loaded)
            required <- stillRequired manager dbName
            let closed = [NotWritable dbName | not (dcIsUploaded (ldConfig loaded))] <> either pure (const []) required
            pure (bimap (Malformed . NE.toList) (\sheet -> sheet{shRefusals = map refusalMessage closed <> shRefusals sheet}) (sheetOf given asked))

-- | Processes already written, and the database they are in when it is not the one to write their model in.
data ProcessesOf = ProcessesOf
    { poProcesses :: !(NonEmpty Text)
    , poElsewhere :: !(Maybe Text)
    }

-- | The files of a model that would make these processes in this database. Nothing is written.
recipesFrom :: DatabaseManager -> Text -> ProcessesOf -> IO (Either WriteRefusal Proposal)
recipesFrom manager dbName asked = do
    units <- getMergedUnitConfig manager
    holding <- loaded dbName
    configs <- readTVarIO (dmAvailableDbs manager)
    source <- traverse (fmap (fmap (originIn configs)) . loaded) (find (/= dbName) (poElsewhere asked))
    pure $ do
        held <- holding
        from <- sequence source
        first (Malformed . NE.toList) (proposed Places{plHolding = Loaded (DatabaseName dbName) (ldDatabase held), plSource = from, plUnits = units} (poProcesses asked))
  where
    loaded :: Text -> IO (Either WriteRefusal LoadedDatabase)
    loaded name = maybe (Left (NotLoaded name)) Right <$> getDatabase manager name

    originIn :: M.Map Text DatabaseConfig -> LoadedDatabase -> OtherDatabase
    originIn configs held = OtherDatabase{odLoaded = Loaded (DatabaseName (dcName config)) (ldDatabase held), odAdded = dcAdded config, odLicence = licenceOf configs config}
      where
        config :: DatabaseConfig
        config = M.findWithDefault (ldConfig held) (dcName (ldConfig held)) configs

-- | What a model written in this database can buy from: itself, and those of the loaded databases it draws suppliers from.
writeContext :: DatabaseManager -> Database -> IO WriteContext
writeContext manager db = do
    -- Read together: a database is published with the index that links to it.
    (loadedDbs, indexedDbs) <- atomically ((,) <$> readTVar (dmLoadedDbs manager) <*> readTVar (dmIndexedDbs manager))
    units <- getMergedUnitConfig manager
    pure
        WriteContext
            { wcDatabase = db
            , wcBackgrounds = [Background{bgIndex = index, bgDatabase = ldDatabase loaded} | name <- dbDependsOn db, Just loaded <- [M.lookup name loadedDbs], Just index <- [M.lookup name indexedDbs]]
            , wcUnits = units
            }

-- | A batch judged and not yet written: what it was judged in, the rows it writes, their warnings, and the operation the journal records.
data JudgedWrite = JudgedWrite
    { jwContext :: AuthorContext
    , jwResolved :: [ResolvedInsert]
    , jwWarnings :: [Text]
    , jwOperation :: JournalOp
    }

{- | Judge a batch exactly as 'writeActivities' does, and write nothing. An
assistant tool judges a batch this way before asking a person for its missing
amounts, so nobody types a number for a process refused anyway.
-}
judgeWrite :: DatabaseManager -> Text -> WriteVerb -> [AuthoredActivity] -> IO (Either WriteRefusal JudgedWrite)
judgeWrite _ _ _ [] =
    -- Committing re-serializes the whole database and rebuilds its solver;
    -- an empty batch would pay all of that to write nothing.
    pure (Left (Malformed ["The batch is empty: there is nothing to write."]))
judgeWrite manager dbName verb stated =
    getDatabase manager dbName >>= \case
        Nothing -> pure (Left (NotLoaded dbName))
        Just loaded
            | not (dcIsUploaded (ldConfig loaded)) -> pure (Left (NotWritable dbName))
            | refusals@(_ : _) <- unfitHere loaded -> pure (Left (Malformed refusals))
            | otherwise -> do
                ctx <- authorContext manager (ldDatabase loaded)
                required <- stillRequired manager dbName
                pure $ do
                    (authored, (minted, warnings)) <- named ctx
                    required
                    JudgedWrite ctx (map miInsert minted) (warnings <> concat (zipWith (nothingToErase (ldDatabase loaded)) authored minted) <> concat (zipWith (staleRating (ldDatabase loaded)) authored minted)) <$> operation authored minted
  where
    -- What no correction of the process would make writable here, whatever it states.
    unfitHere :: LoadedDatabase -> [Text]
    unfitHere loaded = case verb of
        ReplaceActivity target
            | Just refusal <- notReplaced (ldDatabase loaded) target -> [refusal]
            | several -> ["A process is replaced by one of the same single product: change its products by an edit."]
            | otherwise -> []
        CreateActivities
            | several -> keptForChildren loaded
            | otherwise -> []

    several :: Bool
    several = any (isJust . sharedBy . aaProducts) stated

    -- Neither a process the model computes, nor one of several products or one of its products, is replaced.
    notReplaced :: Database -> Text -> Maybe Text
    notReplaced db target =
        resolveRow db target >>= \case
            MadeRow made -> Just (madeByModel made)
            WrittenRow row -> wholeAt (rowActivityId row) <$> M.lookup (rowActivityId row) (dbBlocks db)

    wholeAt :: UUID.UUID -> Block -> Text
    wholeAt activity block =
        activityName (blWhole block)
            <> " makes "
            <> T.pack (show (length (blockProducts activity block)))
            <> " products: edit "
            <> UUID.toText activity
            <> ", its lines or its products, instead of replacing it."

    -- A process is named without the spaces around what was typed: they would
    -- hide its place from the factors and make another identity. One rewritten
    -- under the very texts its identity was made from keeps them.
    named :: AuthorContext -> Either WriteRefusal ([AuthoredActivity], ([Minted], [Text]))
    named ctx = case verb of
        CreateActivities -> resolvedAs trimmed
        ReplaceActivity _ -> case resolvedAs stated of
            Left (Malformed _) -> resolvedAs trimmed
            other -> other
      where
        trimmed :: [AuthoredActivity]
        trimmed = [a{aaName = T.strip (aaName a), aaLocation = T.strip (aaLocation a), aaProducts = mapProducts (\p -> p{apName = T.strip (apName p)}) (aaProducts a)} | a <- stated]
        resolvedAs :: [AuthoredActivity] -> Either WriteRefusal ([AuthoredActivity], ([Minted], [Text]))
        resolvedAs authored = do
            (minted, warnings) <- first Malformed (validateRecorded ctx (map (`WithIdentity` (pure <$> addressed (acDb ctx))) authored))
            maybe (Right (authored, (minted, warnings <> besideWarnings (acDb ctx) verb minted))) Left (presenceRefusal (acDb ctx) verb minted)
    nothingToErase :: Database -> AuthoredActivity -> Minted -> [Text]
    nothingToErase db activity minted = map ((aaName activity <> ": ") <>) (mapMaybe (`absentEntry` fromMaybe (rowActivity (riRow (miInsert minted))) (held db minted)) (aaEntries activity))
    -- A replace keeps the quality rating, as it keeps the edition, but the rating judged the inventory it rewrites.
    staleRating :: Database -> AuthoredActivity -> Minted -> [Text]
    staleRating db activity minted =
        [ aaName activity <> ": its quality rating is kept, but it rated the inventory this replaces, so it may no longer hold"
        | ReplaceActivity _ <- [verb]
        , Just before <- [held db minted]
        , activityQuality before /= noQualityRating
        , all ((/= QualityRatings) . etKind . entryText) (aaEntries activity)
        ]
    held :: Database -> Minted -> Maybe Activity
    held db minted = getActivity db =<< M.lookup (productKey (NE.head (miProducts minted))) (dbProcessIdLookup db)
    -- A replace keeps the identity of the process it addresses, whichever
    -- spelling of its unit the body states.
    addressed :: Database -> Maybe ProcessRef
    addressed db = case verb of
        CreateActivities -> Nothing
        ReplaceActivity target -> parseProcessRef (canonicalTarget db target)
    {- The operation is what gets journalled and what gets applied - one
    description, so the record and the result cannot disagree. Its identities
    are the canonical ones minted here, which is also what a replay compares
    against. -}
    operation :: [AuthoredActivity] -> [Minted] -> Either WriteRefusal JournalOp
    operation authored minted = case (verb, zipWith CreatedProcess authored (map (fmap processRefText . miProducts) minted)) of
        -- Refused rather than journalled: a line recording that nothing
        -- happened would be replayed forever for nothing.
        (CreateActivities, []) -> Left (Malformed ["a create writes at least one process"])
        (CreateActivities, written) -> Right (Created written)
        (ReplaceActivity _, [CreatedProcess activity (key :| [])]) -> Right (Replaced key activity)
        (ReplaceActivity target, _) ->
            Left (Malformed ["a replace writes exactly one process over " <> target])

-- | Why a database takes no process of several products: one its children divide is not divided itself.
keptForChildren :: LoadedDatabase -> [Text]
keptForChildren loaded = case dcReading (ldConfig loaded) of
    FromFiles ReadWhole -> ["This database keeps its processes of several products whole, for its children to divide. Write this one in another database."]
    FromFiles ReadDeclared -> []
    ByModel _ -> []
    FromJournal -> []

-- | What an inventory edit produced, counted the way the request stated it.
data EditReport = EditReport
    { erRemoved :: [Int]
    , erAmountsSet :: [Int]
    , erAdded :: Int
    , erTextsSet :: [Text]
    -- ^ The texts rewritten: @name@, @location@, @description@, or a kind of entry and its name, @documentation: Technology@.
    , erFormulasSet :: [Int]
    , erPricesSet :: [Int]
    , erDryMassesSet :: [Int]
    , erWetMassesSet :: [Int]
    , erSuppliersSet :: [Int]
    , erCommentsSet :: [Int]
    , erParametersSet :: [Text]
    , erParametersRemoved :: [Text]
    , erRestated :: [RestatedLine]
    , erProducts :: [Text]
    -- ^ The process of each product the process now makes, in the order stated; none when its products were not given.
    , erPersisted :: Bool
    , erWarnings :: [Text]
    }

{- | Change the inventory of one activity a loaded database already holds.

The sibling of 'writeActivities', and refused for the same reasons in the same
order, but not a third 'WriteVerb': a write states a whole activity, an edit
states changes to one, and folding them into one verb would mean a payload
that is half ignored either way.

What it exists for is the activity a write cannot reach: one that came in from
a database file, whose identity no description mints. Here the identity is the
caller's target, never re-derived, and everything the edits do not name stays
as it is.
-}
editExchanges ::
    DatabaseManager ->
    Text ->
    Origin ->
    Stated ->
    Text ->
    [ExchangeEdit] ->
    IO (Either WriteRefusal EditReport)
editExchanges manager dbName origin stated target edits =
    fmap alone <$> editActivities manager dbName origin stated (pure (target, edits))
  where
    alone :: (NonEmpty EditReport, MutationOutcome) -> EditReport
    alone (reports, done) = let report = NE.head reports in report{erWarnings = erWarnings report <> moWarnings done}

{- | Change the inventories of several activities as one change: each judged
as 'editExchanges' judges one, all refused if any is, and the database
rebuilt, relinked and saved once rather than once per activity, which on a
large database is most of what an edit costs.

An activity is named at most once, two products of one activity included:
the second edit would be judged against what the first leaves, which nothing
here has computed yet. The reports come back in the order of the request,
each with its activity's own warnings; the warnings of the commit come once,
in the outcome.
-}
editActivities ::
    DatabaseManager ->
    Text ->
    Origin ->
    Stated ->
    NonEmpty (Text, [ExchangeEdit]) ->
    IO (Either WriteRefusal (NonEmpty EditReport, MutationOutcome))
editActivities manager dbName origin stated requests =
    judgeActivities manager dbName requests >>= either (pure . Left) (commit . snd)
  where
    commit :: NonEmpty JudgedEdit -> IO (Either WriteRefusal (NonEmpty EditReport, MutationOutcome))
    commit edits = do
        outcome <- mutateUploadedDatabase manager dbName origin (fmap (Change stated . journalled) edits)
        pure $ case outcome of
            Left err -> Left (WriteFailed err)
            Right done -> Right (fmap (reportOf done) edits, done)
    -- The process of one product is recorded under its pair even when the caller
    -- addressed it by its bare UUID, so the journal keeps naming the same process
    -- if that activity ever gains a second product. A whole process has no pair.
    journalled :: JudgedEdit -> JournalOp
    journalled (JudgedEdit row edits priors edited) =
        Edited (rowText row) (zipWith3 (\edit n prior -> EditLine edit n (Prior prior)) edits (eaMatched edited) priors)

{- | Judge an edit of several activities exactly as 'editActivities' does, and
write nothing: what it would refuse, or the context it was judged in with
each activity's edit judged. An assistant tool judges an edit this way before
asking a person for its missing amounts, so nobody types a number for an edit
refused anyway.
-}
judgeActivities ::
    DatabaseManager ->
    Text ->
    NonEmpty (Text, [ExchangeEdit]) ->
    IO (Either WriteRefusal (AuthorContext, NonEmpty JudgedEdit))
judgeActivities manager dbName requests
    | Just empties <- NE.nonEmpty [target | (target, []) <- NE.toList requests] =
        -- Committing re-serializes the database and rebuilds its solver; an
        -- empty edit would pay all of that to change nothing.
        pure (Left (Malformed [situate target "There is nothing to change: the edit names no exchange and no text." | target <- NE.toList empties]))
    | otherwise =
        getDatabase manager dbName >>= \case
            Nothing -> pure (Left (NotLoaded dbName))
            Just loaded
                | not (dcIsUploaded (ldConfig loaded)) -> pure (Left (NotWritable dbName))
                | otherwise -> do
                    ctx <- authorContext manager (ldDatabase loaded)
                    required <- stillRequired manager dbName
                    pure $ do
                        judgedEdits <- addressEdits ctx requests >>= traverse (judged ctx)
                        required
                        pure (ctx, judgedEdits)
  where
    -- A batch names the activity each complaint is about; one edit alone
    -- reads as it always has.
    situate :: Text -> Text -> Text
    situate target msg
        | length requests > 1 = target <> ": " <> msg
        | otherwise = msg
    judged :: AuthorContext -> Addressed Row -> Either WriteRefusal JudgedEdit
    judged ctx (Addressed target named edits) = first (Malformed . map (situate target)) $ do
        row <- first pure (editTarget (acDb ctx) named edits)
        case renaming row edits of
            Just refusal -> Left [refusal]
            Nothing -> Right ()
        edited <- applyExchangeEdits ctx edits (rowActivity row)
        case unshareable ctx row (eaActivity edited) of
            [] -> Right (JudgedEdit row edits (amountsBeforeEach ctx (rowActivity row) edits) edited)
            reasons@(_ : _) -> Left reasons
    -- Judged here and not by 'editTarget': a journal may hold a renaming older than its refusal.
    renaming :: Row -> [ExchangeEdit] -> Maybe Text
    renaming row edits = case row of
        ProcessRow key activity -> retextsAuthoredIdentity key activity edits
        WholeRow _ _ -> Nothing
    -- What the edits leave a whole process without, to be shared between its products.
    unshareable :: AuthorContext -> Row -> Activity -> [Text]
    unshareable ctx row edited = case row of
        ProcessRow _ _ -> []
        WholeRow _ block -> undividable (acUnitConfig ctx) (dbUnits (acDb ctx)) (dbTechFlows (acDb ctx)) block{blWhole = edited}

{- | Give a missing product a supplier: every input of the database that asks
for this product, naming this supplier activity or none, and that nothing
answers, moves to the provider, as one change of the activities holding them.
The journal records each activity's lines, not the search that found them, so
a replay moves the lines that were moved.
-}
supplyMissing ::
    DatabaseManager ->
    Text ->
    Origin ->
    Stated ->
    MissingRequest ->
    IO (Either WriteRefusal (NonEmpty EditReport, MutationOutcome))
supplyMissing manager dbName origin stated request =
    getDatabase manager dbName >>= \case
        Nothing -> pure (Left (NotLoaded dbName))
        Just loaded -> case supplyEdits (ldDatabase loaded) request of
            Left refusal -> pure (Left (Malformed [refusal]))
            Right (edits, wastes) -> fmap (fmap (warnSkipped wastes)) <$> editActivities manager dbName origin stated edits
  where
    -- A waste of the same name asks for a treatment, which this change does not give.
    warnSkipped :: Int -> MutationOutcome -> MutationOutcome
    warnSkipped wastes done
        | wastes == 0 = done
        | otherwise =
            done
                { moWarnings =
                    moWarnings done
                        <> [T.pack (show wastes) <> " waste output(s) named " <> mrProduct request <> " still name no treatment: a waste takes a treatment, not a supplier."]
                }

-- | A row of the missing-supplier table, and the provider chosen for it.
data MissingRequest = MissingRequest
    { mrProduct :: !Text
    , mrSupplierActivity :: !(Maybe Text)
    -- ^ The supplier activity the inputs named, as the row states it
    , mrProvider :: !Text
    }

{- | The edits 'supplyMissing' makes, one per process holding such a line, a
whole process once for its products, and how many waste outputs of that name it leaves: a waste names its treatment
rather than a supplier, so only inputs move.
-}
supplyEdits :: Database -> MissingRequest -> Either Text (NonEmpty (Text, [ExchangeEdit]), Int)
supplyEdits db (MissingRequest wanted named provider) =
    case NE.nonEmpty (M.toList byActivity) of
        Just activities -> Right (fmap (\(key, selectors) -> (edited key, [SetSupplier sel provider | sel <- nub (NE.toList selectors)])) activities, length wastes)
        Nothing
            | null demands -> Left ("No input of this database asks for " <> wanted <> asked <> " without a supplier.")
            | otherwise -> Left (wanted <> " is a waste: a waste names the treatment that takes it, not a supplier.")
  where
    demands :: [(ProcessRef, Exchange)]
    demands = Loader.unsuppliedDemands db wanted named
    inputs, wastes :: [(ProcessRef, ExchangeSelector)]
    (inputs, wastes) = partition (isRight . inputSelector . snd) [(key, sel) | (key, ex) <- demands, Just sel <- [lineSelector ex]]
    byActivity :: M.Map ProcessRef (NonEmpty ExchangeSelector)
    byActivity = groupInOrder inputs
    edited :: ProcessRef -> Text
    edited key = maybe (processRefText key) (rowText . WholeRow (prActivity key)) (M.lookup (prActivity key) (dbBlocks db))
    asked :: Text
    asked = maybe "" (" from " <>) named

-- | A process a request names, found in the database.
data Addressed row = Addressed Text row [ExchangeEdit]
    deriving (Functor, Foldable, Traversable)

-- | An edit judged valid against the database: what it changes, the amounts it found, and its result.
data JudgedEdit = JudgedEdit Row [ExchangeEdit] [[Double]] EditedActivity

{- | Find every activity a request names, refusing the ones the database does
not hold, all at once, then the ones its model computes, and an activity named
twice.
-}
addressEdits :: AuthorContext -> NonEmpty (Text, [ExchangeEdit]) -> Either WriteRefusal (NonEmpty (Addressed Row))
addressEdits ctx requests = do
    held <- first NotPresent (collect (fmap address requests))
    found <- first Malformed (collect (fmap (traverse writtenRow) held))
    case repeated [rowActivityId row | Addressed _ row _ <- NE.toList found] of
        [] -> Right found
        twice -> Left (Malformed ["The activity " <> UUID.toText activity <> " is named more than once; edit each activity once per request." | activity <- twice])
  where
    address :: (Text, [ExchangeEdit]) -> Either Text (Addressed ResolvedRow)
    address (target, edits) = maybe (Left target) (\row -> Right (Addressed target row edits)) (resolveRow (acDb ctx) target)
    collect :: NonEmpty (Either Text a) -> Either [Text] (NonEmpty a)
    collect results = case lefts (NE.toList results) of
        [] -> first pure (sequence results)
        missing -> Left missing

-- | What one activity's edit produced, counted the way the request stated it.
reportOf :: MutationOutcome -> JudgedEdit -> EditReport
reportOf done (JudgedEdit _ edits _ edited) =
    EditReport
        { erRemoved = [n | (RemoveExchange _, n) <- zip edits matched]
        , erAmountsSet = [n | (SetAmount{}, n) <- zip edits matched]
        , erAdded = length [() | AddExchange _ _ <- edits]
        , erTextsSet = [textField text | SetText text <- edits]
        , erFormulasSet = [n | (SetFormula _ _, n) <- zip edits matched]
        , erPricesSet = [n | (SetProperty Price _ _, n) <- zip edits matched]
        , erDryMassesSet = [n | (SetProperty DryMass _ _, n) <- zip edits matched]
        , erWetMassesSet = [n | (SetProperty WetMass _ _, n) <- zip edits matched]
        , erSuppliersSet = [n | (SetSupplier _ _, n) <- zip edits matched]
        , erCommentsSet = [n | (SetComment _ _, n) <- zip edits matched]
        , erParametersSet = [name | SetParameter name _ <- edits]
        , erParametersRemoved = [name | RemoveParameter name <- edits]
        , erRestated = eaRestated edited
        , erProducts = []
        , erPersisted = moPersisted done
        , erWarnings = eaWarnings edited
        }
  where
    matched = eaMatched edited

{- | Give a process written here the products stated, or another way to share
it ('withProducts'). Judged, recorded and applied as an edit of its lines is,
and refused for the same reasons in the same order.
-}
setProducts :: DatabaseManager -> Text -> Origin -> Stated -> Text -> AuthoredProducts -> IO (Either WriteRefusal EditReport)
setProducts manager dbName origin stated target products =
    getDatabase manager dbName >>= \case
        Nothing -> pure (Left (NotLoaded dbName))
        Just loaded
            | not (dcIsUploaded (ldConfig loaded)) -> pure (Left (NotWritable dbName))
            | isJust (sharedBy products)
            , refusals@(_ : _) <- keptForChildren loaded ->
                pure (Left (Malformed refusals))
            | otherwise -> do
                ctx <- authorContext manager (ldDatabase loaded)
                required <- stillRequired manager dbName
                either (pure . Left) commit $ do
                    row <- maybe (Left (NotPresent [target])) (first (Malformed . pure) . writtenRow) (resolveRow (acDb ctx) target)
                    new <- first Malformed (withProducts ctx Nothing row (trimmedBeside (acDb ctx) row))
                    -- Here and not in 'withProducts': a journal may hold such a line, and it replays.
                    when (npStated new == npBefore new) $
                        Left (Malformed ["There is nothing to change: the process already makes these products, shared this way."])
                    required
                    pure (row, new)
  where
    commit :: (Row, NewProducts) -> IO (Either WriteRefusal EditReport)
    commit (row, new) = bimap WriteFailed (reported new) <$> mutateUploadedDatabase manager dbName origin (pure (Change stated (productsSet row new)))

    -- As a write does, spaces typed around a name go, unless the process makes a product of that very name.
    trimmedBeside :: Database -> Row -> AuthoredProducts
    trimmedBeside db row = mapProducts (\p -> if apName p `elem` held then p else p{apName = T.strip (apName p)}) products
      where
        held :: [Text]
        held = map (productName (dbTechFlows db) . prProduct) (rowProducts row)

    reported :: NewProducts -> MutationOutcome -> EditReport
    reported new done =
        EditReport
            { erRemoved = []
            , erAmountsSet = []
            , erAdded = 0
            , erTextsSet = []
            , erFormulasSet = []
            , erPricesSet = []
            , erDryMassesSet = []
            , erWetMassesSet = []
            , erSuppliersSet = []
            , erCommentsSet = []
            , erParametersSet = []
            , erParametersRemoved = []
            , erRestated = []
            , erProducts = map processRefText (NE.toList (npWritten new))
            , erPersisted = moPersisted done
            , erWarnings = npWarnings new <> moWarnings done
            }

-- | What an edit of a database's parameters produced.
data ParametersReport = ParametersReport
    { prSet :: [Text]
    , prRemoved :: [Text]
    , prRestated :: [Text]
    -- ^ The processes whose amounts or parameter values followed, by process id.
    , prPersisted :: Bool
    , prWarnings :: [Text]
    }

{- | Set or remove parameters of a loaded database, each one set ('Just') or
removed, and restate every process that reads them. Refused for the reasons
an edit of one activity is, and checked whole before anything is written.
-}
editDatabaseParameters :: DatabaseManager -> Text -> Origin -> Stated -> [(Text, Maybe Parameter)] -> IO (Either WriteRefusal ParametersReport)
editDatabaseParameters _ _ _ _ [] = pure (Left (Malformed ["There is nothing to change: the edit names no parameter."]))
editDatabaseParameters manager dbName origin stated edits =
    getDatabase manager dbName >>= \case
        Nothing -> pure (Left (NotLoaded dbName))
        Just loaded
            | not (dcIsUploaded (ldConfig loaded)) -> pure (Left (NotWritable dbName))
            | otherwise -> case editedParameters (ldDatabase loaded) edits of
                Left errs -> pure (Left (Malformed errs))
                Right (_, moved) -> do
                    -- Each edit is read against the parameters the ones before it in the batch left.
                    let applied parameters (name, parameter) = maybe id (M.insert name) parameter (M.filterWithKey (\key _ -> T.toLower key /= T.toLower name) parameters)
                        priors = zipWith (\parameters (name, _) -> Prior (lookupParameter name parameters)) (scanl applied (dbParameters (ldDatabase loaded)) edits) edits
                        lines' = zipWith (\(name, parameter) prior -> ParameterLine name parameter prior) edits priors
                    outcome <- mutateUploadedDatabase manager dbName origin (pure (Change stated (ParametersEdited lines')))
                    pure $ case outcome of
                        Left err -> Left (WriteFailed err)
                        Right done ->
                            Right
                                ParametersReport
                                    { prSet = [name | (name, Just _) <- edits]
                                    , prRemoved = [name | (name, Nothing) <- edits]
                                    , prRestated = [processRefText key | Right key <- map (processKey (ldDatabase loaded)) (M.keys moved)]
                                    , prPersisted = moPersisted done
                                    , prWarnings = moWarnings done
                                    }

-- | What an edit of a database's flows produced.
data FlowsReport = FlowsReport
    { frCasSet :: [UUID.UUID]
    , frCasUnchanged :: [UUID.UUID]
    -- ^ The flows that already had the number asked
    , frSubcompartmentSet :: [UUID.UUID]
    -- ^ The flows whose exchanges went to the flow filed at the subcompartment asked
    , frSubcompartmentUnchanged :: [UUID.UUID]
    -- ^ The flows already filed at the subcompartment asked
    , frModelMoved :: Int
    -- ^ The exchanges that moved in the processes a model computes
    , frPersisted :: Bool
    , frWarnings :: [Text]
    }

-- | Why a correction of one flow cannot be made.
data FlowProblem
    = -- | The database has no such flow.
      FlowMissing Text
    | -- | It has the flow, and the correction does not apply to it.
      FlowRefused Text

{- | Correct flows of a loaded database, for every process that exchanges
them: give one a CAS number, or file one at a subcompartment. Checked whole before
anything is written; a database whose flows already are as asked is left as
it is.
-}
editFlows :: DatabaseManager -> Text -> Origin -> Stated -> [FlowEdit] -> IO (Either WriteRefusal FlowsReport)
editFlows _ _ _ _ [] = pure (Left (Malformed ["There is nothing to change: the edit names no flow."]))
editFlows manager dbName origin stated edits = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    case M.lookup dbName loadedDbs of
        Nothing -> pure (Left (NotLoaded dbName))
        Just loaded
            | not (dcIsUploaded (ldConfig loaded)) -> pure (Left (NotWritable dbName))
            | twice@(_ : _) <- repeated [flow | SetCas flow _ <- edits] <> repeated [flow | SetSubcompartment flow _ <- edits] ->
                pure (Left (Malformed ["The flow " <> UUID.toText flow <> " is named more than once for the same correction; ask it once." | flow <- twice]))
            | otherwise ->
                journalFilings (ldConfig loaded) >>= \case
                    Left why -> pure (Left (WriteFailed why))
                    Right done -> case partitionEithers (map (judged loadedDbs done (ldDatabase loaded)) edits) of
                        ([], found) -> record (ldDatabase loaded) found
                        (problems, _) -> pure (Left (refusalOf problems))
  where
    -- the filings the database's own journal holds, to answer a filing asked again
    journalFilings :: DatabaseConfig -> IO (Either Text [Refiling])
    journalFilings config = editHome config >>= maybe (pure (Right [])) (fmap (fmap filings) . readJournal)

    refusalOf :: [FlowProblem] -> WriteRefusal
    refusalOf problems = case [missing | FlowMissing missing <- problems] of
        [] -> Malformed [refused | FlowRefused refused <- problems]
        missing -> NotPresent missing

    -- A correction already true: the flow, as unchanged. Otherwise its line.
    judged :: M.Map Text LoadedDatabase -> [Refiling] -> Database -> FlowEdit -> Either FlowProblem (Either FlowEdit FlowLine)
    judged loadedDbs done db edit = case edit of
        SetCas flow cas -> case flowCasIn db flow of
            [] -> Left (FlowMissing (UUID.toText flow <> elsewhere loadedDbs flow))
            now
                | all (== CasValid cas) now -> Right (Left edit)
                | otherwise -> Right (Right (CasLine flow cas (mconcat now)))
        SetSubcompartment flow place -> case M.lookup flow (dbBioFlows db) of
            Nothing
                | null (flowCasIn db flow) -> Left (FlowMissing (UUID.toText flow <> elsewhere loadedDbs flow))
                | otherwise -> Left (FlowRefused ("The flow " <> UUID.toText flow <> " is not a resource: only a resource that states no subcompartment is filed at one."))
            Just found ->
                subcompartmentLine done db found place
                    >>= maybe (Right (Left edit)) (Right . Right)

    {- A resource filed at a subcompartment hands its exchanges to the flow
    'filingTarget' gives. Asked again once none is left, the journal says
    whether they went there: unchanged if so, refused otherwise. -}
    subcompartmentLine :: [Refiling] -> Database -> BiosphereFlow -> NamedSubcompartment -> Either FlowProblem (Maybe FlowLine)
    subcompartmentLine done db flow place
        | maybe False (sameSubcompartment place) (flowSubcompartment flow) = Right Nothing
        | otherwise = do
            target <- first FlowRefused (filingTarget db flow place)
            case (moved + length (drawnByModel db (bfId flow)), [rfSubcompartment earlier | earlier <- done, rfFlow earlier == bfId flow]) of
                (0, earlier)
                    | any (sameSubcompartment place) earlier -> Right Nothing
                    | null earlier -> Left (FlowRefused ("No process of this database exchanges " <> quoted (bfName flow) <> ": there is nothing to file."))
                    | otherwise -> Left (FlowRefused (quoted (bfName flow) <> " was filed " <> T.intercalate ", " (map (quoted . subcompartmentText) earlier) <> " already: no process exchanges it any more."))
                _ -> Right (Just (SubcompartmentLine (Refiling (bfId flow) place (bfId target) moved)))
      where
        moved :: Int
        moved = length [() | row <- handedOver db (M.singleton (bfId flow) (bfId flow)), _ <- hoFlows row]

    quoted :: Text -> Text
    quoted t = "\"" <> t <> "\""

    elsewhere :: M.Map Text LoadedDatabase -> UUID.UUID -> Text
    elsewhere loadedDbs flow =
        case [name | name <- dependencyNames loadedDbs dbName, Just dep <- [M.lookup name loadedDbs], not (null (flowCasIn (ldDatabase dep) flow))] of
            [] -> ""
            name : _ -> " (a flow of " <> name <> ", which this database depends on: correct it there)"

    record :: Database -> [Either FlowEdit FlowLine] -> IO (Either WriteRefusal FlowsReport)
    record before found = case partitionEithers found of
        (unchanged, []) -> pure (Right (report before unchanged [] MutationOutcome{moPersisted = True, moWarnings = []}))
        (unchanged, flowLines) -> do
            outcome <- mutateUploadedDatabase manager dbName origin (pure (Change stated (FlowsEdited flowLines)))
            pure (bimap WriteFailed (report before unchanged flowLines) outcome)

    report :: Database -> [FlowEdit] -> [FlowLine] -> MutationOutcome -> FlowsReport
    report before unchanged flowLines done =
        FlowsReport
            [flow | CasLine flow _ _ <- flowLines]
            [flow | SetCas flow _ <- unchanged]
            [rfFlow refiling | SubcompartmentLine refiling <- flowLines]
            [flow | SetSubcompartment flow _ <- unchanged]
            (length [() | SubcompartmentLine refiling <- flowLines, _ <- drawnByModel before (rfFlow refiling)])
            (moPersisted done)
            (moWarnings done)

    -- The lines of the processes the model computes that exchange this flow: they follow the files, not the journal's count.
    drawnByModel :: Database -> UUID.UUID -> [Exchange]
    drawnByModel db flow = [line | process <- madeProcesses db, line@BiosphereExchange{bioFlowId = drawn} <- exchanges (mbActivity process), drawn == flow]

-- | A parameter by name, spelt in any case, as an edit names it.
lookupParameter :: Text -> M.Map Text Parameter -> Maybe Parameter
lookupParameter name parameters = lookup (T.toLower name) [(T.toLower key, parameter) | (key, parameter) <- M.toList parameters]

textField :: ActivityText -> Text
textField = \case
    ActivityName _ -> "name"
    ActivityLocation _ -> "location"
    ActivityDescription _ -> "description"
    ActivityStates entry -> let EntryText kind name _ = entryText entry in kindName kind <> ": " <> name

{- | The two refusals only a verb can name: creating over a process that is
already there, and rewriting one that is not. Checked before the mutation so
the caller learns which happened rather than reading it out of a message.

'ReplaceActivity' also checks that the body describes the process the caller
addressed. Identity is minted from the name, location, product and unit, so a
body that mints elsewhere would silently become a second row.
-}
presenceRefusal :: Database -> WriteVerb -> [Minted] -> Maybe WriteRefusal
presenceRefusal db verb minted = case verb of
    CreateActivities -> case (mapMaybe madeThere minted, mapMaybe clash minted) of
        (refusals@(_ : _), _) -> Just (Malformed refusals)
        ([], clashes@(_ : _)) -> Just (AlreadyPresent clashes)
        ([], []) -> Nothing
    -- The mismatch is checked before presence on purpose: a body that mints
    -- elsewhere describes a process the database may well not have, and
    -- answering "no such activity" would send the author looking for the wrong
    -- mistake.
    ReplaceActivity target -> case filter ((/= canonicalTarget db target) . processRefText) keys of
        elsewhere@(_ : _) ->
            Just . Malformed $
                [ "This process's identity is "
                    <> processRefText wrong
                    <> ", not "
                    <> target
                    <> ". Identity comes from the name, location, product and unit, so\
                       \ writing this body here would address a different process."
                | wrong <- elsewhere
                ]
        [] -> case filter (not . present) keys of
            [] -> Nothing
            absent -> Just (NotPresent (map processRefText absent))
  where
    keys :: [ProcessRef]
    keys = concatMap (NE.toList . miProducts) minted
    present :: ProcessRef -> Bool
    present key = M.member (productKey key) (dbProcessIdLookup db)
    -- By name and place, whatever it makes: the model's process may have another identifier than the one minted here.
    madeThere :: Minted -> Maybe Text
    madeThere one = madeByModel <$> find ((== processName (rowActivity (riRow (miInsert one)))) . processName . mbActivity) made
    made :: [MadeBy]
    made = madeProcesses db
    clash :: Minted -> Maybe Text
    clash one =
        sameNameAndPlace db one >>= \there -> case riRow (miInsert one) of
            WholeRow _ _ -> Just (toChange there)
            ProcessRow key act
                | M.member (prActivity key) (dbBlocks db) -> Just (toChange there)
                | present key -> Just (activityName act <> " {" <> activityLocation act <> "} (" <> processRefText key <> ")")
                | otherwise -> Nothing
    toChange :: AlreadyMaking -> Text
    toChange there = amProcess there <> ", which makes " <> amProducts there <> ": change its products instead of writing it again"

{- | A process of one product written beside another of the same name and place:
two processes, where the author may have meant one with both products.
-}
besideWarnings :: Database -> WriteVerb -> [Minted] -> [Text]
besideWarnings db verb minted = case verb of
    ReplaceActivity _ -> []
    CreateActivities -> [amProcess there <> " already makes " <> amProducts there <> ": this is another process, with its own lines." | there <- mapMaybe (sameNameAndPlace db) minted]

-- | A process the database holds, and its products, as a person reads them.
data AlreadyMaking = AlreadyMaking
    { amProcess :: Text
    , amProducts :: Text
    }

-- | The process the database already holds under the name and place of this one.
sameNameAndPlace :: Database -> Minted -> Maybe AlreadyMaking
sameNameAndPlace db minted = do
    let activity = prActivity (NE.head (miProducts minted))
    pids <- M.lookup activity (dbActivityUUIDIndex db)
    act <- getActivity db (NE.head pids)
    let products = maybe (mapMaybe (processIdToRef db) (NE.toList pids)) (blockProducts activity) (M.lookup activity (dbBlocks db))
    pure AlreadyMaking{amProcess = processName act, amProducts = listed (map (productName (dbTechFlows db) . prProduct) products)}

{- | The PUT target in the currency 'processRefText' speaks. A process is addressed
by the canonical @activityUUID_productUUID@ pair, or by the bare activity UUID
the read endpoints also accept, so the handle a caller got from a read works
here too. A target that resolves to nothing is kept as sent: the presence
check owns that refusal.
-}
canonicalTarget :: Database -> Text -> Text
canonicalTarget db target = case parseProcessRef target of
    Just ref -> processRefText ref
    Nothing -> fromMaybe target $ do
        actUUID <- UUID.fromText target
        pid <- findProcessIdByActivityUUID db actUUID
        processRefText <$> processIdToRef db pid

{- | Plain-language rendering, for callers with nowhere to put a status code.
An HTTP caller maps the constructors to codes instead.
-}
refusalMessage :: WriteRefusal -> Text
refusalMessage = \case
    NotLoaded name -> "Database not loaded: " <> name
    NotWritable name ->
        name
            <> " is a database this engine reads from its configuration, so it is shared\
               \ background data rather than yours to write. Copy it, or upload a database\
               \ of your own, and work there; new processes can also go in an empty\
               \ database of your own, depending on this one if they take suppliers\
               \ from it."
    Malformed errs -> T.intercalate "\n" errs
    -- A semicolon parts them: a process's name may hold a comma.
    AlreadyPresent processes -> "Already in this database: " <> T.intercalate "; " processes
    NotPresent keys -> "Not in this database: " <> T.intercalate ", " keys
    WriteFailed err -> err

-- ---------------------------------------------------------------------------
-- Persisting an edit
-- ---------------------------------------------------------------------------

{- | What a mutation did.

'moPersisted' is the honest half: an edit to a configured (TOML) database
lives in memory only and is gone at the next unload, and the caller has to be
able to say so rather than let the user assume otherwise.
-}
data MutationOutcome = MutationOutcome
    { moPersisted :: Bool
    , moWarnings :: [Text]
    }

{- | Apply an edit to a loaded database and record it where a later load will
find it again.

The order is what makes an acknowledged edit durable:

  1. refuse while another loaded database depends on this one (a rebuild
     renumbers processes, and the dependent's cross-database links would
     resolve to the wrong rows or silently drop at solve time);
  2. apply the operation to the loaded value, which is where every refusal
     the author can act on comes from;
  3. append it to the database's journal, the commit point: it is the last
     step that can fail while nothing has been claimed yet;
  4. install the result - fresh solver, relink, registry swap;
  5. save the matrix cache, then stamp it with the journal it now holds.

A crash before step 3 leaves nothing behind. A crash after it leaves an edit
in the journal, which the next load replays: the same answer the caller was
given. A crash between 4 and 5 leaves a cache that predates the journal, and
the missing stamp is what makes the next load read the sources again rather
than trust it.

The database's own files are never rewritten. They are what their author
uploaded, and only some formats could be written back without moving every
process identity in them ("Database.Journal" says why).
-}
mutateUploadedDatabase ::
    DatabaseManager ->
    Text ->
    Origin ->
    NonEmpty Change ->
    IO (Either Text MutationOutcome)
mutateUploadedDatabase manager dbName origin changes =
    withReservedName manager dbName (notAlreadyRunning manager dbName) $ \() ->
        mutateReserved manager dbName origin changes

{- | Two concurrent edits of the same database would each apply to the value the
other started from, and both would land in the journal. An edit reserves the
name (the same reservation copy and staging use), and the second is refused
rather than queued: edits are interactive and rare.
-}
notAlreadyRunning :: DatabaseManager -> Text -> STM (Either Text ())
notAlreadyRunning manager dbName = do
    staging <- readTVar (dmStagingDbs manager)
    pure $
        if S.member dbName staging
            then Left ("An edit of " <> dbName <> " is already in progress. Retry when it finishes.")
            else Right ()

{- | The mutation proper. The caller holds the 'dmStagingDbs' reservation.
Several changes are applied, recorded and committed as one, and the database
is relinked and saved once. A refused change writes nothing; a crash during
the single journal write can still leave the first lines of the batch, each a
whole edit, which the next load replays.
-}
mutateReserved :: DatabaseManager -> Text -> Origin -> NonEmpty Change -> IO (Either Text MutationOutcome)
mutateReserved manager dbName origin changes =
    getDatabase manager dbName >>= \case
        Nothing -> pure $ Left $ "Database not loaded: " <> dbName
        Just loaded ->
            editedDatabase manager dbName loaded (fmap changeOp changes) >>= \case
                Left err -> pure (Left err)
                Right edited -> do
                    home <- editHome (ldConfig loaded)
                    recorded <- traverse (\h -> appendEvents h origin changes) home
                    case sequence recorded of
                        Left err -> pure (Left err)
                        Right _ -> Right <$> commitMutation manager dbName loaded edited home

{- | The database a loaded one becomes under these operations, or why they are
refused. A live edit commits what this returns, and the dry run of a delete only
reads it, so the two cannot disagree about what is refused.
-}
editedDatabase :: DatabaseManager -> Text -> LoadedDatabase -> NonEmpty JournalOp -> IO (Either Text Database)
editedDatabase manager dbName loaded ops = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    configs <- readTVarIO (dmAvailableDbs manager)
    ctx <- authorContext manager (ldDatabase loaded)
    pure (guardDependents configs dbName loadedDbs *> applyOps ctx ops)

-- | 'guardDependents' read from the manager, as a refusal: judging an edit refuses what committing it would.
stillRequired :: DatabaseManager -> Text -> IO (Either WriteRefusal ())
stillRequired manager dbName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    configs <- readTVarIO (dmAvailableDbs manager)
    pure (first WriteFailed (guardDependents configs dbName loadedDbs))

{- | Refuse an edit while another loaded database depends on this one. Shared
with the delete path, which has the same reason: rebuilding renumbers every
process, and a dependent's cross-database links would then resolve elsewhere
or drop silently at solve time. A child divided from this database depends on
it too: it would keep the shares the edit changed until it is loaded again.

What a dependent buys from the model is named here: once it is unloaded, nothing
tells the person that a variant they remove was bought.
-}
guardDependents :: M.Map Text DatabaseConfig -> Text -> M.Map Text LoadedDatabase -> Either Text ()
guardDependents configs dbName loadedDbs
    | M.null dependents = Right ()
    | otherwise =
        Left $
            "Cannot edit "
                <> dbName
                <> ": still required by "
                <> T.intercalate ", " (M.keys dependents)
                <> ". Unload dependents first."
                <> M.foldMapWithKey fromTheModel dependents
  where
    dependents :: M.Map Text LoadedDatabase
    dependents = M.filterWithKey (\name ld -> name /= dbName && (dbName `elem` dbDependsOn (ldDatabase ld) || parentOf configs (ldConfig ld) == Just dbName)) loadedDbs

    fromTheModel :: Text -> LoadedDatabase -> Text
    fromTheModel name dependent = case [askedFor variant | (variant, ref) <- made, ref `S.member` bought] of
        [] -> ""
        variants -> " " <> name <> " buys from " <> listed variants <> "."
      where
        bought :: S.Set ProcessRef
        bought = S.fromList [ProcessRef (cdlSupplierActUUID link) (cdlSupplierProdUUID link) | link <- dbCrossDBLinks (ldDatabase dependent), cdlSourceDatabase link == dbName]

    made :: [(Variant, ProcessRef)]
    made = foldMap (madeVariants . dbRecipes . ldDatabase) (M.lookup dbName loadedDbs)

{- | Install the edited database: rebuilt runtime indexes, a fresh solver, the
links that rebuilding cleared, the registry swap, and - for a database that has
a journal - a matrix cache the next load can trust. The swap comes once, with
the links: a calculation asked meanwhile would be refused for want of them.
-}
commitMutation ::
    DatabaseManager ->
    Text ->
    LoadedDatabase ->
    Database ->
    Maybe FilePath ->
    IO MutationOutcome
commitMutation manager dbName loaded edited home = do
    synonymDB <- getMergedSynonymDB manager
    (db, solver) <- withRuntime dbName synonymDB edited
    let unlinked = loaded{ldDatabase = db, ldSharedSolver = solver}
    case home of
        -- An edit kept in memory only returns to what the files say at the next load, its links with it. Say what that costs.
        Nothing -> do
            published unlinked
            pure MutationOutcome{moPersisted = False, moWarnings = unrelinkedWarnings edited}
        Just dir -> do
            outcome <- linkedAgain manager dbName unlinked
            published unlinked{ldDatabase = roDatabase outcome}
            when (rresLinksChanged (roResult outcome)) $
                withLogScope dbName (reportProgress Info (relinkSummary (roResult outcome)))
            Loader.saveCachedDatabaseWithMatrices dbName (dcPath (ldConfig loaded)) (roDatabase outcome)
            journalStamp dir >>= writeAppliedStamp dir
            pure MutationOutcome{moPersisted = True, moWarnings = []}
  where
    published :: LoadedDatabase -> IO ()
    published loaded' = do
        atomically (publishLoaded manager dbName loaded')
        clearMethodMappingCacheForDb manager dbName

-- | What an edit kept in memory only costs: the cross-database links it cleared stay cleared until the next load.
unrelinkedWarnings :: Database -> [Text]
unrelinkedWarnings edited =
    [ "the edit cleared the links to "
        <> T.intercalate ", " (dbDependsOn edited)
        <> "; they return at the next load, and a calculation whose chain reaches them is refused until then"
    | not (null (dbDependsOn edited))
    , null (dbCrossDBLinks edited)
    ]

-- ---------------------------------------------------------------------------
-- Selection resolver
-- ---------------------------------------------------------------------------

{- | A deletion request: the whole set matched by a filter, plus explicit
adjustments. @dsKeep@ rescues individuals the filter matched (checkbox
unticked); @dsExtra@ adds individuals the filter missed (checkbox ticked on a
row outside the current filter). 'ProcessId' lists, never paginated.
-}
data DeleteSelection = DeleteSelection
    { dsFiltered :: [ProcessId]
    -- ^ the full filtered set (pagination ignored)
    , dsKeep :: [ProcessId]
    -- ^ individuals to spare from deletion
    , dsExtra :: [ProcessId]
    -- ^ individuals to add to deletion
    }

{- | Final delete set = (filtered ∪ extra) \\ keep. Deduplicated; @keep@ wins
over both @filtered@ and @extra@ so an unticked checkbox always spares a row.
Order is not significant: the result is consumed as a set by
'deleteActivities'.
-}
resolveDeleteSelection :: DeleteSelection -> [ProcessId]
resolveDeleteSelection sel =
    map fromIntegral . IS.toList $
        IS.difference
            (IS.union (toSet (dsFiltered sel)) (toSet (dsExtra sel)))
            (toSet (dsKeep sel))
  where
    toSet = IS.fromList . map fromIntegral

-- | What a delete removes, and the matched processes it keeps because the remaining ones use them.
data DeletePlan = DeletePlan
    { dpDeleted :: [ProcessId]
    , dpSpared :: [ProcessId]
    }

{- | Split the matched processes into those a delete removes and those it
spares.

Sparing keeps every matched process the remaining ones reach, however far
upstream, through the links a delete would clear: every technosphere and
waste line carrying a link. The walk follows every producer the unlinking
could resolve a line to, not the single answer
'Database.Allocation.producerKeyOf' gives: a link that two whole blocks could
answer is answered by neither today, and a delete that kept one of them would
start answering it there, so both are spared. A walk through 'producerKeyOf'
alone would look simpler and let one of them go. The lines are read, not the
matrix, because the matrix holds no column for an activity the allocation
refuses, no entry for a coproduct bought from a block kept whole and none for
a linked line of amount zero, and the delete clears all three. Cut spares
nothing.
-}
planDeletion :: SpareChoice -> Database -> [ProcessId] -> DeletePlan
planDeletion choice db matched = case choice of
    CutSuppliers -> DeletePlan{dpDeleted = pids matchedSet, dpSpared = []}
    SpareSuppliers ->
        DeletePlan
            { dpDeleted = pids (IS.difference matchedSet used)
            , dpSpared = pids (IS.intersection matchedSet used)
            }
  where
    matchedSet :: IS.IntSet
    matchedSet = IS.fromList (map fromIntegral matched)

    remaining :: [Int]
    remaining = filter (`IS.notMember` matchedSet) [0 .. V.length (dbActivities db) - 1]

    used :: IS.IntSet
    used = reachable (linkedSuppliers db (heldRows db)) remaining

    pids :: IS.IntSet -> [ProcessId]
    pids = map fromIntegral . IS.toList

{- | The processes a process's lines are linked to, as a delete resolves them;
a link two whole blocks could answer reaches both.
-}
linkedSuppliers :: Database -> M.Map (UUID.UUID, UUID.UUID) Activity -> Int -> [Int]
linkedSuppliers db activities pid =
    [ fromIntegral supplier
    | Just act <- [dbActivities db V.!? pid]
    , ex <- nonPlainExchanges act
    , Just link <- [exchangeActivityLinkId ex]
    , key <- producerCandidatesBy id activities (link, exchangeFlowId ex)
    , Just supplier <- [M.lookup key (dbProcessIdLookup db)]
    ]

-- | Every node reachable from the given ones, through @next@, the given ones included.
reachable :: (Int -> [Int]) -> [Int] -> IS.IntSet
reachable next = go IS.empty
  where
    go :: IS.IntSet -> [Int] -> IS.IntSet
    go seen [] = seen
    go seen (node : rest)
        | IS.member node seen = go seen rest
        | otherwise = go (IS.insert node seen) (next node <> rest)

{- | Resolve a filter to the full set of matching 'ProcessId's, ignoring
pagination.

It is 'Service.activityMatches', the same funnel the listing and its tab
counters go through, with pagination and ordering left off: that is what makes
the UI's "delete the whole filtered set" button remove exactly the rows the
user saw, no more and no fewer. Answering the question a second way here would
mean every tier added to the search had to be remembered twice, and the day one
was not, the button would delete rows the table never showed.

Order is irrelevant: the result is consumed as a set.
-}
filteredProcessIds :: Geographies -> Database -> DeleteRequest -> [ProcessId]
filteredProcessIds geographies db req =
    map fst (activityMatches geographies db (SearchFilter core (drExactName req)))
  where
    core :: ActivityFilterCore
    core =
        ActivityFilterCore
            { afcName = drName req
            , afcLocation = drLocation req
            , afcProduct = drProduct req
            , afcClassifications = drClassifications req
            , afcExcluded = drExcluded req
            , afcLimit = Nothing
            , afcOffset = Nothing
            , afcSort = Nothing
            , afcOrder = Forward
            }

-- ---------------------------------------------------------------------------
-- Effectful entry point (registry swap)
-- ---------------------------------------------------------------------------

{- | One delete-by-selection request against a loaded database. Two exclusive
selection modes: the filter fields select the whole matching set (@drIds =
Nothing@), or @drIds@ names the set exactly: every filter field and exclusion
must then be absent, so a request can never silently mean two things. @drKeep@
spares and @drExtra@ adds explicit process ids in both modes. In the three, the
bare identifier of a whole process stands for its products. @drExcluded@
leaves processes out of the filtered set, and @drSpare@ says what happens to the
matched processes the remaining ones use.
-}
data DeleteRequest = DeleteRequest
    { drName :: Maybe Text
    , drLocation :: Maybe Text
    , drProduct :: Maybe Text
    , drClassifications :: [ClassificationFilter]
    , drExactName :: Bool
    , drKeep :: [Text]
    , drExtra :: [Text]
    , drIds :: Maybe [Text]
    , drExcluded :: Exclusions
    , drSpare :: SpareChoice
    , drRun :: DeleteRun
    , drStated :: Stated
    }

{- | Whether a delete happens, or only works out what would go and what would
be spared, changing nothing.
-}
data DeleteRun = DryRun | RealRun
    deriving (Eq, Show)

{- | What a delete-by-selection request did, or in a dry run would do: how many
processes go, how many are spared, and whether the database it edits keeps the
change past an unload.
-}
data DeleteOutcome = DeleteOutcome
    { doRemoved :: Int
    , doSpared :: Int
    , doPersisted :: Bool
    , doWarnings :: [Text]
    }

{- | What a request deletes and what it spares in a database: its selection
resolved ('drIds' verbatim, else the filter's full matching set), adjusted by
the explicit keep and extra process ids, then divided by 'planDeletion'. Pure,
so the delete and its dry run ask the same question and cannot disagree. A plan
that takes a part of a whole process is refused here rather than by the rebuild,
which does not know that a product was spared, and so is one that takes a
process the model computes.
-}
deletionPlan :: Geographies -> Database -> DeleteRequest -> Either Text DeletePlan
deletionPlan geographies db req = do
    keepPids <- concat <$> traverse processesNamed (drKeep req)
    extraPids <- concat <$> traverse processesNamed (drExtra req)
    filtered <- selection
    refuseIdle (idleExclusions geographies db (placeReading (drExactName req)) (drExcluded req))
    let plan = planDeletion (drSpare req) db (resolveDeleteSelection DeleteSelection{dsFiltered = filtered, dsKeep = keepPids, dsExtra = extraPids})
    deleted <- traverse (processKey db) (dpDeleted plan)
    refuseMade db (S.fromList (map productKey deleted))
    spared <- traverse (processKey db) (dpSpared plan)
    case partOfWhole (dbTechFlows db) (writtenOf db) (S.fromList (map productKey deleted)) of
        [] -> Right plan
        refusals@(_ : _) -> Left (T.unwords (refusals <> keptFor (partlyDeleted deleted spared)))
  where
    -- The bare identifier of a whole process names all its products, so that keeping or deleting it takes them together.
    processesNamed :: Text -> Either Text [ProcessId]
    processesNamed named = case resolveRow db named of
        Just (WrittenRow row) -> traverse (resolveProcess db . processRefText) (rowProducts row)
        Just (MadeRow made) -> pure <$> resolveProcess db (processRefText (mbProcess made))
        Nothing -> pure <$> resolveProcess db named

    -- A whole process stands alone under its activity, so a product spared under a deleted activity is one of its own.
    partlyDeleted :: [ProcessRef] -> [ProcessRef] -> [Text]
    partlyDeleted deleted spared =
        [ productName (dbTechFlows db) (prProduct ref)
        | let torn = M.restrictKeys (dbBlocks db) (S.fromList (map prActivity deleted))
        , ref <- spared
        , M.member (prActivity ref) torn
        ]

    keptFor :: [Text] -> [Text]
    keptFor = \case
        [] -> []
        [only] -> ["Kept because other processes use it: " <> only <> "."]
        several@(_ : _ : _) -> ["Kept because other processes use them: " <> listed several <> "."]

    -- The two selection modes are exclusive: ids name the set verbatim,
    -- filters compute it. A request carrying both is ambiguous, so it is
    -- refused rather than guessed at: exact included, since it only modifies
    -- name/classification matching.
    selection :: Either Text [ProcessId]
    selection = case drIds req of
        Just ids
            | hasFilter -> Left "ids cannot be combined with name/location/product/classification/exact filters or exclusions"
            | otherwise -> concat <$> traverse processesNamed ids
        Nothing -> Right (filteredProcessIds geographies db req)

    hasFilter :: Bool
    hasFilter =
        any isJust [drName req, drLocation req, drProduct req]
            || not (null (drClassifications req))
            || drExactName req
            || drExcluded req /= noExclusions

    refuseIdle :: [Text] -> Either Text ()
    refuseIdle = \case
        [] -> Right ()
        idle -> Left ("Leaving out " <> T.intercalate ", " idle <> " removes no process from this database. Check the spelling or remove it: an exclusion that matches nothing would let the delete take what it was meant to keep.")

{- | Delete a selection from a loaded database, in place under the same name.

Works out the plan ('deletionPlan'), then hands the deletion to
'mutateUploadedDatabase', which rebuilds, rewrites the sources of a database
that owns them, and swaps the result in. A dry run stops short of that: it
builds the reduced database through the same refusals ('editedDatabase') and
answers with the same counts, leaving the database, its sources and its
journal as they were. Fails (Left) when the database is not loaded, an
ids/keep/extra id is unknown, 'drIds' is combined with filter fields or
exclusions, a loaded database depends on this one, the format cannot record
what the edit produced, or the rebuild reports an inconsistency.

A deletion from a database with its own files now outlives the process: the
old behaviour left the sources and the matrix cache holding the pre-delete
set, so a restart quietly resurrected every removed activity. A configured
(TOML) database still edits in memory only, and 'doPersisted' says so.
-}
deleteActivitiesInDB ::
    DatabaseManager ->
    Text -> -- database name
    Origin ->
    DeleteRequest ->
    IO (Either Text DeleteOutcome)
deleteActivitiesInDB manager dbName origin req =
    getDatabase manager dbName >>= \case
        Nothing -> pure $ Left $ "Database not loaded: " <> dbName
        Just loaded ->
            either (pure . Left) (carryOut loaded) (deletionPlan (managerGeographies manager) (ldDatabase loaded) req)
  where
    carryOut :: LoadedDatabase -> DeletePlan -> IO (Either Text DeleteOutcome)
    carryOut loaded plan = case traverse (fmap processRefText . processKey (ldDatabase loaded)) (dpDeleted plan) of
        Left err -> pure (Left err)
        -- A plan that leaves nothing to delete changes nothing: no rebuild,
        -- and no line in the journal saying an empty deletion happened.
        Right [] -> pure (Right (outcome plan uploaded []))
        Right targets
            | drRun req == DryRun ->
                fmap (outcome plan uploaded . (unsupplied <>) . dryRunWarnings)
                    <$> editedDatabase manager dbName loaded (pure (Deleted targets))
            | otherwise ->
                fmap (\done -> outcome plan (moPersisted done) (unsupplied <> moWarnings done))
                    <$> mutateUploadedDatabase manager dbName origin (pure (Change (drStated req) (Deleted targets)))
      where
        uploaded :: Bool
        uploaded = dcIsUploaded (ldConfig loaded)

        unsupplied :: [Text]
        unsupplied = rowsLeftWithout (S.fromList (dpDeleted plan)) (ldDatabase loaded)

        -- A database with files relinks when the edit is saved; one without
        -- cannot, and the dry run says what the real call will warn.
        dryRunWarnings :: Database -> [Text]
        dryRunWarnings edited = if uploaded then [] else unrelinkedWarnings edited

    outcome :: DeletePlan -> Bool -> [Text] -> DeleteOutcome
    outcome plan persisted warnings =
        DeleteOutcome{doRemoved = length (dpDeleted plan), doSpared = length (dpSpared plan), doPersisted = persisted, doWarnings = warnings}

-- | The rows of @suppliers.csv@ that one of these processes supplies, which no other then does.
rowsLeftWithout :: S.Set ProcessId -> Database -> [Text]
rowsLeftWithout deleted db =
    [ "suppliers.csv, " <> key <> ": " <> processName activity <> " is its supplier, and nothing takes its place"
    | (SupplierKey key, Ordinary _ (Just SupplierId{siHome = Here, siActivity = made, siProduct = product'})) <- M.toList (shSuppliers (bookSheets (rsBook (dbRecipes db))))
    , Just producer <- [producerKeyOf held (made, product')]
    , maybe False (`S.member` deleted) (M.lookup producer (dbProcessIdLookup db))
    , Just activity <- [M.lookup producer held]
    ]
  where
    held :: M.Map (UUID.UUID, UUID.UUID) Activity
    held = heldRows db

{- | A database's changes, in its reader's words: those of the parent it is
divided from, then its own, each oldest first. A database read only from its
configuration was never changed here, and has none of its own. A journal that
cannot be read refuses the whole history rather than leave its lines out.
-}
databaseHistory :: DatabaseManager -> Text -> IO (Either Text (Carried (Journal DatabaseConfig)))
databaseHistory manager dbName = do
    configs <- readTVarIO (dmAvailableDbs manager)
    case M.lookup dbName configs of
        Nothing -> pure (Left ("Database not found: " <> dbName))
        Just config -> do
            loaded <- getDatabase manager dbName
            sequenceA <$> traverse (historyOf loaded) (journalsCarried configs config)
  where
    -- A child keys its pieces as its parent keys them, so it names the parent's lines when the parent is not loaded.
    historyOf :: Maybe LoadedDatabase -> DatabaseConfig -> IO (Either Text (Journal DatabaseConfig))
    historyOf loaded config = do
        named <- (<|> loaded) <$> getDatabase manager (dcName config)
        editHome config >>= \case
            Nothing -> pure (Right (Journal config []))
            Just home -> fmap (Journal config . describeJournal (namerFor (ldDatabase <$> named))) <$> readJournal home

-- | What a modified database's report cites as its original.
databaseProvenance :: M.Map Text DatabaseConfig -> DatabaseConfig -> Provenance
databaseProvenance configs config =
    Provenance
        { pvDatabase = dcDisplayName config
        , pvOriginal = cited <$> originalOf configs config
        , pvReallocated = if dcReading owner == dcReading config then Nothing else Just (dcReading config)
        }
  where
    owner = filesOwner configs config
    -- An original deleted since is cited by its name alone.
    cited :: Text -> Original
    cited name = maybe (Original name Nothing) (\original -> Original (dcDisplayName original) (dcRelease original)) (M.lookup name configs)
