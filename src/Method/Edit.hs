{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Method.Edit
Description : Copying or creating a method collection, and changing it through its journal

A collection the configuration declares, or one the engine carries, is never
changed in place: it is copied, and the copy lives under @uploads/methods/@
with a journal of its own. The copy reads its source's files, so it holds
nothing but that journal and the @meta.toml@ that points at them. A collection
created empty reads no file at all: its journal writes every category it holds.
A package of several methods, uploaded once, is read by one collection per
method in the same way: from a home that points at the package's files.
-}
module Method.Edit (
    MethodEditRefusal (..),
    refusalText,
    copyMethodCollection,
    createMethodCollection,
    MethodPackage (..),
    PackageCollection (..),
    splitMethodPackage,
    EditOutcome (..),
    editMethodFactors,
    editMethodCategories,
    editScoringSets,
    undoMethodEdit,
    HistoryLine (..),
    methodHistory,
) where

import Control.Concurrent.MVar (withMVar)
import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Exception (IOException, SomeException, evaluate, try)
import Control.Monad (filterM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, makeAbsolute, removeDirectoryRecursive)
import System.FilePath (makeRelative, takeDirectory, (</>))

import Builtin (builtinMethodName)
import Config (MethodConfig (..), MethodOrigin (..), methodFiles)
import Data.Indexing (repeated)
import Data.JournalFile (Author, Channel, Entry (..), Origin, appendEntry, journalPath, noOrigin, readEntries)
import Database.Manager (
    CachePolicy (..),
    CollectionName (..),
    DatabaseManager (..),
    LoadedDatabase (ldDatabase),
    PackageMethods (..),
    addMethodCollection,
    clearMethodCachesFor,
    configToScoringSet,
    getMergedCompartmentMap,
    getMergedUnitConfig,
    getMethodCollection,
    loadMethodCollectionFromConfig,
    loadMethodCollectionLocked,
    readPackageMethods,
 )
import Database.Upload (DatabaseFormat (OpenLcaImpactCategory, UnknownFormat), detectedFormatLabel, slugify)
import qualified Database.UploadedDatabase as UploadedDB
import Method.Cache (MethodRead (..))
import Method.EditPlan (CategoryEdit, EditEffect, FactorEdit, ScoringWords (..), Undo (..), blockedUndo, inEffect, inverseOf, planCategoryEdit, planEdit, restoreOf, seedLines, undoEffect, undoTarget)
import Method.Journal (LineKind (..), MethodLine (..), MethodOp (..), applyMethodOp, opCategory, replayMethodJournal)
import Method.Parser.OlcaSchema (OlcaImpactMethod (..))
import Method.ScoringEdit (ScoringEdit, planScoringEdit)
import Method.Types (Method (..), MethodCollection (mcMethods))
import Progress (ProgressLevel (..), reportProgress)
import Types (AddedAt, Database (dbBioFlows, dbUnits), FileReading (..), Licence (..), Reading (..), addedNow, getUnitNameForBioFlow)

-- | Why a change to a method collection was not made.
data MethodEditRefusal
    = CollectionNotFound Text
    | CollectionNotLoaded Text
    | NotEditable Text
    | NameTaken Text
    | EditRefused Text
    deriving (Eq, Show)

refusalText :: MethodEditRefusal -> Text
refusalText = \case
    CollectionNotFound n -> "Method collection not found: " <> n
    CollectionNotLoaded n -> "Load " <> n <> " first: a change applies to the method collection in use"
    NotEditable n -> n <> " is a method collection the configuration declares, or one built into the engine. Copy it, and change the copy."
    NameTaken n -> "A method collection is already named " <> n
    EditRefused t -> t

{- | Copy a collection under a new name, and load the copy. Gives the name the
copy is known by, the slug of the one asked for.
-}
copyMethodCollection :: DatabaseManager -> Text -> Text -> IO (Either MethodEditRefusal Text)
copyMethodCollection manager srcName newName = withMVar (dmMethodEditLock manager) $ \() -> runExceptT $ do
    available <- liftIO (readTVarIO (dmAvailableMethods manager))
    source <- maybe (throwE (CollectionNotFound srcName)) pure (M.lookup srcName available)
    installCollection manager newName (ExceptT (first EditRefused <$> journalSeed (dmCachePolicy manager) source)) (copyConfig source)

{- | Create an empty collection of one's own, read from its journal alone, and
load it. Gives the name it is known by, the slug of the one asked for.
-}
createMethodCollection :: DatabaseManager -> Text -> IO (Either MethodEditRefusal Text)
createMethodCollection manager newName =
    withMVar (dmMethodEditLock manager) $ \() -> runExceptT (installCollection manager newName (pure (SeedLines [])) authoredConfig)

{- | Give a new collection its home under a free name, register it and load
it, or take it all back. The seed is read once the name is known to be free,
since reading it may mean reading a source's files again.
-}
installCollection ::
    DatabaseManager ->
    Text ->
    ExceptT MethodEditRefusal IO JournalSeed ->
    (Text -> FilePath -> AddedAt -> MethodConfig) ->
    ExceptT MethodEditRefusal IO Text
installCollection manager newName readSeed configFor = do
    let slug = slugify newName
    when (T.null slug) $ throwE (EditRefused ("a method collection needs a name with letters or digits: " <> newName))
    available <- liftIO (readTVarIO (dmAvailableMethods manager))
    home <- liftIO ((</> T.unpack slug) <$> UploadedDB.getMethodUploadsDir)
    taken <- liftIO (doesDirectoryExist home)
    when (M.member slug available || taken) $ throwE (NameTaken slug)
    seed <- readSeed
    added <- liftIO addedNow
    let config = configFor slug home added
    recorded <- liftIO (recordMethodCopy home config seed)
    either (\err -> liftIO (discardCollection manager slug home) >> throwE (EditRefused err)) pure recorded
    liftIO (addMethodCollection manager config)
    loaded <- liftIO (loadMethodCollectionLocked manager slug)
    either (\err -> liftIO (discardCollection manager slug home) >> throwE (EditRefused err)) pure loaded
    pure slug

-- | An uploaded openLCA package of several methods, extracted under @uploads/methods/@.
data MethodPackage = MethodPackage
    { pkgName :: Text
    -- ^ The name it was uploaded under, which starts the name of each of its collections.
    , pkgDescription :: Maybe Text
    , pkgHome :: FilePath
    -- ^ The directory the upload was extracted to.
    , pkgRoot :: FilePath
    -- ^ The directory of it that holds @lcia_methods@.
    }

-- | A collection made from one method of a package.
data PackageCollection = PackageCollection
    { pcName :: Text
    , pcFactors :: Int
    }
    deriving (Eq, Show)

{- | Make one collection of each method of a package, named
"<name> · <method>". The package is kept once, where it was extracted, since
its methods share most of their flow files; each collection has a home of its
own that says which method it reads there, and the package goes with the last
of them. Every method is read before anything is written, and a collection
that cannot be recorded takes back those recorded before it. Reading a large
package takes a minute, so it is done before the lock is taken, and the names
are checked again under it.
-}
splitMethodPackage :: DatabaseManager -> MethodPackage -> IO (Either MethodEditRefusal [PackageCollection])
splitMethodPackage manager package = runExceptT $ do
    PackageMethods unreadable methods <- liftIO (readPackageMethods (pkgRoot package))
    refuseAny "these method collection files of the package could not be read: " unreadable
    uploads <- liftIO UploadedDB.getMethodUploadsDir
    added <- liftIO addedNow
    let configs = sortOn mcName (map (packageConfig package uploads added . oimName) methods)
    refuseAny "several method collections of the package would be stored under the same name: " (repeated (map (slugify . mcName) configs))
    refuseTaken uploads configs
    made <- traverse (ExceptT . readOne) configs
    ExceptT . withMVar (dmMethodEditLock manager) $ \() -> runExceptT (refuseTaken uploads configs >> record uploads configs)
    pure made
  where
    refuseTaken :: FilePath -> [MethodConfig] -> ExceptT MethodEditRefusal IO ()
    refuseTaken uploads configs = do
        available <- liftIO (readTVarIO (dmAvailableMethods manager))
        taken <- liftIO (filterM (\c -> (M.member (mcName c) available ||) <$> doesDirectoryExist (homeIn uploads (mcName c))) configs)
        refuseWith (NameTaken . T.intercalate ", ") (map mcName taken)

    record :: FilePath -> [MethodConfig] -> ExceptT MethodEditRefusal IO ()
    record uploads configs = do
        recorded <- liftIO . runExceptT $ do
            ExceptT (first unmarked <$> try (writeFile (pkgHome package </> UploadedDB.sharedPackageMarker) ""))
            mapM_ (\c -> ExceptT (recordMethodCopy (homeIn uploads (mcName c)) c (SeedLines []))) configs
        case recorded of
            Left err -> do
                liftIO $ filterM (doesDirectoryExist . homeIn uploads . mcName) configs >>= mapM_ (\c -> discardCollection manager (mcName c) (homeIn uploads (mcName c)))
                throwE (EditRefused err)
            Right () -> liftIO (mapM_ (addMethodCollection manager) configs)

    refuseWith :: ([Text] -> MethodEditRefusal) -> [Text] -> ExceptT MethodEditRefusal IO ()
    refuseWith refusal found = unless (null found) $ throwE (refusal found)

    refuseAny :: Text -> [Text] -> ExceptT MethodEditRefusal IO ()
    refuseAny why = refuseWith (EditRefused . (why <>) . T.intercalate ", ")

    -- Only the count is kept: a package can hold millions of factors.
    readOne :: MethodConfig -> IO (Either MethodEditRefusal PackageCollection)
    readOne config =
        loadMethodCollectionFromConfig NoCache config >>= \case
            Left err -> pure (Left (EditRefused (mcName config <> ": " <> err)))
            Right reading -> Right . PackageCollection (mcName config) <$> evaluate (sum (map (length . methodFactors) (mcMethods (mrCollection reading))))

    unmarked :: IOException -> Text
    unmarked err = "could not keep the package: " <> T.pack (show err)

homeIn :: FilePath -> Text -> FilePath
homeIn uploads name = uploads </> T.unpack (slugify name)

-- | The collection that reads one method of a package, as the registry lists it.
packageConfig :: MethodPackage -> FilePath -> AddedAt -> Text -> MethodConfig
packageConfig package uploads added method =
    MethodConfig
        { mcName = name
        , mcOrigin = MethodFromFile (pkgRoot package)
        , mcActive = False
        , mcDefault = False
        , mcHome = Just (homeIn uploads name)
        , mcSource = Nothing
        , mcDescription = pkgDescription package
        , mcAdded = Just added
        , mcFormat = detectedFormatLabel OpenLcaImpactCategory
        , mcScoringSets = []
        , mcGlobalMethods = []
        , mcPatches = []
        , mcPackageMethod = Just method
        }
  where
    name :: Text
    name = pkgName package <> " · " <> method

-- | Where a copy's journal starts.
data JournalSeed
    = -- | The journal of a source under @uploads/methods/@, taken as it is.
      CopiedJournal FilePath
    | -- | What the configuration adds to the files of a source it declares.
      SeedLines [MethodOp]

{- | A source already loaded has its configuration applied, hence the second
read of its files: it is what gives the number each patch touches on them,
which its line records.
-}
journalSeed :: CachePolicy -> MethodConfig -> IO (Either Text JournalSeed)
journalSeed policy source = case mcHome source of
    Just home -> pure (Right (CopiedJournal (journalPath home)))
    Nothing -> fmap (SeedLines . fromConfig . mrCollection) <$> loadMethodCollectionFromConfig policy source
  where
    fromConfig =
        seedLines
            (map configToScoringSet (mcScoringSets source))
            (mcPatches source)
            (mcGlobalMethods source)

{- | Write a copy's home: its journal, then its @meta.toml@, which only a
whole journal earns. A directory without @meta.toml@ is not discovered, so a
copy cut short leaves nothing a restart would take for one, and its caller
removes it. The @meta.toml@ says what the copy's own configuration does. A
created collection is a copy of nothing: no journal yet, no file to read.
-}
recordMethodCopy :: FilePath -> MethodConfig -> JournalSeed -> IO (Either Text ())
recordMethodCopy home copy seed = do
    written <- try . runExceptT $ do
        liftIO (createDirectoryIfMissing True home)
        case seed of
            CopiedJournal from -> liftIO $ do
                exists <- doesFileExist from
                when exists (copyFile from (journalPath home))
            SeedLines ops -> mapM_ (\op -> ExceptT (appendEntry home noOrigin (MethodLine op TakenFromConfiguration))) ops
        dataPath <- liftIO (traverse recordedPath (methodFiles (mcOrigin copy)))
        liftIO $
            UploadedDB.writeUploadMeta
                home
                UploadedDB.UploadMeta
                    { UploadedDB.umVersion = UploadedDB.metaVersion
                    , UploadedDB.umDisplayName = mcName copy
                    , UploadedDB.umDescription = mcDescription copy
                    , UploadedDB.umFormat = UnknownFormat
                    , UploadedDB.umDataPath = fromMaybe "" dataPath
                    , UploadedDB.umDepends = []
                    , UploadedDB.umSource = mcSource copy
                    , UploadedDB.umReading = readingOf (mcOrigin copy)
                    , UploadedDB.umBuiltIn = builtinOf (mcOrigin copy)
                    , UploadedDB.umLicence = LicenceUnstated
                    , UploadedDB.umRelease = Nothing
                    , UploadedDB.umRequires = []
                    , UploadedDB.umPackageMethod = mcPackageMethod copy
                    , UploadedDB.umAdded = mcAdded copy
                    }
    pure $ case written of
        Right result -> first (\err -> "could not record the method collection " <> mcName copy <> ": " <> err) result
        Left (err :: SomeException) -> Left ("could not record the method collection " <> mcName copy <> ": " <> T.pack (show err))
  where
    -- A source may lie anywhere. A package lies next to the collections made
    -- from it, and is found again when the data directory moves with them.
    recordedPath :: FilePath -> IO FilePath
    recordedPath files
        | Just _ <- mcSource copy = makeAbsolute files
        | otherwise = pure (".." </> makeRelative (takeDirectory home) files)

    builtinOf :: MethodOrigin -> Maybe Text
    builtinOf = \case
        MethodFromFile _ -> Nothing
        MethodBuiltIn b -> Just (builtinMethodName b)
        MethodFromJournal -> Nothing

    readingOf :: MethodOrigin -> Reading
    readingOf = \case
        MethodFromJournal -> FromJournal
        MethodFromFile _ -> FromFiles ReadDeclared
        MethodBuiltIn _ -> FromFiles ReadDeclared

-- | A created collection as the registry lists it, the same before and after a restart.
authoredConfig :: Text -> FilePath -> AddedAt -> MethodConfig
authoredConfig slug home added =
    MethodConfig
        { mcName = slug
        , mcOrigin = MethodFromJournal
        , mcActive = False
        , mcDefault = False
        , mcHome = Just home
        , mcSource = Nothing
        , mcDescription = Nothing
        , mcAdded = Just added
        , mcFormat = Nothing
        , mcScoringSets = []
        , mcGlobalMethods = []
        , mcPatches = []
        , mcPackageMethod = Nothing
        }

-- | The copy as the registry lists it: its source's files, nothing configured.
copyConfig :: MethodConfig -> Text -> FilePath -> AddedAt -> MethodConfig
copyConfig source slug home added =
    source
        { mcName = slug
        , mcActive = False
        , mcDefault = False
        , mcHome = Just home
        , mcSource = Just (mcName source)
        , mcAdded = Just added
        , mcScoringSets = []
        , mcGlobalMethods = []
        , mcPatches = []
        }

-- | A new collection that does not load is not kept.
discardCollection :: DatabaseManager -> Text -> FilePath -> IO ()
discardCollection manager slug home = do
    atomically (modifyTVar' (dmAvailableMethods manager) (M.delete slug))
    removed <- try (removeDirectoryRecursive home)
    either
        (\(err :: SomeException) -> reportProgress Warning ("could not remove the method collection " <> home <> " that did not load: " <> show err))
        pure
        removed

-- | What a change did, the journal line that records it, and the one category it names, if any.
data EditOutcome = EditOutcome
    { eoLine :: Int
    , eoEffect :: EditEffect
    , eoCategory :: Maybe UUID
    }
    deriving (Eq, Show)

-- | Change the factors of a loaded collection of one's own.
editMethodFactors :: DatabaseManager -> Text -> Origin -> FactorEdit -> IO (Either MethodEditRefusal EditOutcome)
editMethodFactors manager name origin edit = do
    units <- getMergedUnitConfig manager
    compartments <- getMergedCompartmentMap manager
    databases <- map ldDatabase . M.elems <$> readTVarIO (dmLoadedDbs manager)
    let flowUnits flow = [getUnitNameForBioFlow (dbUnits db) found | db <- databases, Just found <- [M.lookup flow (dbBioFlows db)]]
    editWith manager name origin (\collection -> planEdit (ScoringWords units compartments flowUnits) collection edit)

{- | Change a category of a loaded collection of one's own, as a factor is
changed. A new category's identifier is drawn here, so that planning stays
pure and the line records it: a replay gives it back the same one.
-}
editMethodCategories :: DatabaseManager -> Text -> Origin -> CategoryEdit -> IO (Either MethodEditRefusal EditOutcome)
editMethodCategories manager name origin edit = do
    fresh <- nextRandom
    editWith manager name origin (\collection -> planCategoryEdit fresh collection edit)

-- | A change to one of a collection's scoring sets, recorded as one line.
editScoringSets :: DatabaseManager -> Text -> Origin -> ScoringEdit -> IO (Either MethodEditRefusal EditOutcome)
editScoringSets manager name origin edit = editWith manager name origin (`planScoringEdit` edit)

{- | Change a loaded collection of one's own, and record the change where a
later load finds it again.

The order is what makes an acknowledged change durable, as for a database:
plan the change against the collection in use (every refusal the caller can
act on comes from there), append its line (the commit point), then swap the
result in and drop what was built from the old one. A crash before the append
leaves nothing; after it, the next load replays the line, which is the answer
the caller was given.
-}
editWith :: DatabaseManager -> Text -> Origin -> (MethodCollection -> Either Text (MethodOp, EditEffect)) -> IO (Either MethodEditRefusal EditOutcome)
editWith manager name origin plan = withMVar (dmMethodEditLock manager) $ \() -> runExceptT $ do
    (home, collection) <- ExceptT (editable manager name)
    entries <- ExceptT (first EditRefused <$> readEntries home)
    (op, effect) <- except (first EditRefused (plan collection))
    changed <- except (first EditRefused (applyMethodOp collection op))
    line <- ExceptT (commitLine manager name home origin entries (MethodLine op Change) changed)
    pure (EditOutcome line effect (opCategory op))

-- | The home and the collection in use of a collection one may change.
editable :: DatabaseManager -> Text -> IO (Either MethodEditRefusal (FilePath, MethodCollection))
editable manager name = do
    available <- readTVarIO (dmAvailableMethods manager)
    loaded <- getMethodCollection manager name
    pure $ case (mcHome <$> M.lookup name available, loaded) of
        (Nothing, _) -> Left (CollectionNotFound name)
        (Just Nothing, _) -> Left (NotEditable name)
        (Just (Just _), Nothing) -> Left (CollectionNotLoaded name)
        (Just (Just home), Just collection) -> Right (home, collection)

{- | Append a line after the ones already read, then install what it
produced, and give the line's number. The swap adjusts, never inserts: a
collection unloaded while the line was written stays unloaded, and its next
load replays the line. The number is counted from the lines read under the
lock: 'appendEntry' drops a torn tail exactly as 'readEntries' does, so the
two agree.
-}
commitLine :: DatabaseManager -> Text -> FilePath -> Origin -> [Entry MethodLine] -> MethodLine -> MethodCollection -> IO (Either MethodEditRefusal Int)
commitLine manager name home origin before line changed =
    appendEntry home origin line >>= \case
        Left err -> pure (Left (EditRefused err))
        Right () -> do
            atomically $ modifyTVar' (dmLoadedMethods manager) (M.adjust (const changed) name)
            clearMethodCachesFor manager (CollectionName name)
            pure (Right (length before + 1))

{- | Undo a line by writing its inverse. The journal never loses a line, so an
undo is a change like any other and can itself be undone, by naming its line.
-}
undoMethodEdit :: DatabaseManager -> Text -> Origin -> Maybe Int -> IO (Either MethodEditRefusal EditOutcome)
undoMethodEdit manager name origin requested = withMVar (dmMethodEditLock manager) $ \() -> runExceptT $ do
    (home, collection) <- ExceptT (editable manager name)
    entries <- ExceptT (first EditRefused <$> readEntries home)
    target <- except (first EditRefused (undoTarget (map jeOp entries) requested))
    undone <- except (first EditRefused (lineAt target entries))
    let blocked = EditRefused . blockedUndo collection (map jeOp entries) target
    inverse <-
        except (first blocked (inverseOf collection undone)) >>= \case
            UndoWith op -> pure op
            UndoSelector patch -> RestoreFactors . restoreOf patch <$> ExceptT (stateBefore manager name target entries)
    changed <- except (first blocked (applyMethodOp collection inverse))
    line <- ExceptT (commitLine manager name home origin entries (MethodLine inverse (Undoing target)) changed)
    pure (EditOutcome line (undoEffect inverse) (opCategory inverse))

-- | What line @k@ of a journal did; 'undoTarget' has already said it exists.
lineAt :: Int -> [Entry MethodLine] -> Either Text MethodOp
lineAt k entries = case drop (k - 1) entries of
    e : _ | k >= 1 -> Right (mlOp (jeOp e))
    _ -> Left ("the journal has no line " <> T.pack (show k))

{- | The collection just before a line: its files read again and the lines
before it replayed. Only a selector's undo asks for it, since its inverse is
the values it replaced. ponytail: reads the files at each such undo; keep the
parsed source in memory if that wait shows.
-}
stateBefore :: DatabaseManager -> Text -> Int -> [Entry MethodLine] -> IO (Either MethodEditRefusal MethodCollection)
stateBefore manager name target entries = do
    available <- readTVarIO (dmAvailableMethods manager)
    case M.lookup name available of
        Nothing -> pure (Left (CollectionNotFound name))
        Just mc -> do
            parsed <- loadMethodCollectionFromConfig (dmCachePolicy manager) mc
            pure (first EditRefused (parsed >>= \reading -> replayMethodJournal (mrCollection reading) (take (target - 1) entries)))

-- | One line of a collection's journal, as its history shows it.
data HistoryLine = HistoryLine
    { hlLine :: Int
    , hlAt :: Text
    , hlBy :: Maybe Author
    , hlVia :: Maybe Channel
    , hlOp :: MethodOp
    , hlKind :: LineKind
    , hlInEffect :: Bool
    }
    deriving (Eq, Show)

{- | A collection's journal, line by line. A collection the configuration
declares has none, which is an empty history rather than a refusal: the
history reads the same for every collection.
-}
methodHistory :: DatabaseManager -> Text -> IO (Either MethodEditRefusal [HistoryLine])
methodHistory manager name = do
    available <- readTVarIO (dmAvailableMethods manager)
    case mcHome <$> M.lookup name available of
        Nothing -> pure (Left (CollectionNotFound name))
        Just Nothing -> pure (Right [])
        Just (Just home) -> fmap describe . first EditRefused <$> readEntries home
  where
    describe :: [Entry MethodLine] -> [HistoryLine]
    describe entries =
        [ HistoryLine i (jeAt e) (jeBy e) (jeVia e) (mlOp (jeOp e)) (mlKind (jeOp e)) effective
        | (i, e, effective) <- zip3 [1 ..] entries (inEffect (map jeOp entries))
        ]
