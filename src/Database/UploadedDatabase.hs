{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.UploadedDatabase (
    -- * Types
    UploadMeta (..),
    DatabaseFormat (..),
    metaVersion,
    metaFileName,
    MetaFault (..),
    metaFaultText,

    -- * Meta file operations
    readUploadMeta,
    TableMeta (..),
    AtStart (..),
    readTableMeta,
    writeTableMeta,
    recordAtStart,
    writeUploadMeta,
    parseMetaToml,
    parseMetaTomlWith,
    formatMetaToml,
    parseFormat,

    -- * Discovery
    UploadFolder (..),
    databaseFolders,
    methodFolders,
    discoverUploadedDatabases,
    discoverUploadedMethods,
    getDatabaseUploadsDir,
    getMethodUploadsDir,
    sharedPackageMarker,
    getRefDataUploadsDir,

    -- * Data directory
    getDataDir,
    isUploadedPath,
) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (filterM, forM_, when)
import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, renameFile)
import System.Environment (lookupEnv)
import System.FilePath (splitDirectories, (</>))
import System.IO.Error (isDoesNotExistError)
import Text.Read (readMaybe)

-- Re-export DatabaseFormat from Database.Upload (single definition)

import Database.SystemModel (parseSystemModel)
import Database.Upload (DatabaseFormat (..))
import Progress (ProgressLevel (..), reportProgress)
import Types (AddedAt, Licence, LicenceKeys (..), Reading (..), Release (..), Requirement (..), SystemModel (..), addedText, allocationKeyText, fileReadingKey, licenceFromKeys, licenceKeys, modelOf, parseAdded, parseFileReading)

-- | Metadata for an uploaded database
data UploadMeta = UploadMeta
    { umVersion :: !Int -- Meta format version (for future compatibility)
    , umDisplayName :: !Text -- Human-readable name
    , umDescription :: !(Maybe Text) -- Optional description
    , umFormat :: !DatabaseFormat -- Detected database format
    , umDataPath :: !FilePath -- Relative path to data within upload dir
    , umDepends :: ![Text]
    {- ^ Names of the databases this one draws suppliers from. The only durable
    record of the pin: it otherwise lives in the staging registry and inside
    the binary matrix cache, so a restart between staging and finalizing used
    to lose it silently. A file written before this field existed reads back
    with no dependencies, which is what it meant.
    -}
    , umSource :: !(Maybe Text)
    {- ^ The database this one is a copy of, when it is one. A copy has no
    files: 'umDataPath' points at the source's, and this says whose they are,
    which is what lets a delete refuse to take the files a copy still reads.
    A file written before this field existed is not a copy, which is what it
    meant.
    -}
    , umBuiltIn :: !(Maybe Text)
    {- ^ The collection built into the engine a method copy reads, in place of
    a path: such a copy has no file to point at. A file written before this
    field existed reads none, which is what it meant.
    -}
    , umReading :: !Reading
    {- ^ How this database is read: its multi-output blocks divided by its files,
    or, for a child, by the system model kept beside this file; or, for a
    database read from its journal, from that journal alone. The only
    durable record of it: a child owns no files of its own, so nothing else
    on disk says the shares it loads are not the ones its source declares. A
    file written before @allocation@ existed reads back as declared, which is
    what it meant; one naming a property is refused, since that reading no
    longer exists.
    -}
    , umLicence :: !Licence
    {- ^ The licence as its owner set it; a copy records its source's when it
    is made. A file written before this field existed has none, which is what
    it meant.
    -}
    , umRelease :: !(Maybe Release)
    {- ^ Which published database this is, as its owner declared. A file
    written before this field existed declares none, which is what it meant.
    -}
    , umRequires :: ![Requirement]
    {- ^ The releases a package said this database was built on, each with the
    database its reader accepted in its place, if any. A file written before
    this field existed requires none, which is what it meant.
    -}
    , umPackageMethod :: !(Maybe Text)
    {- ^ For a method collection read from an openLCA package, the method of it
    the collection holds; 'umDataPath' then says where the package is, from
    the collection's own directory, since several collections read one. A copy
    keeps its source's. A file written before this
    field existed names none, which is what it meant.
    -}
    , umAdded :: !(Maybe AddedAt)
    {- ^ When the engine made it, set once by whatever creates it and kept by
    every rewrite. A file written before this field existed has none, which is
    what it meant, and so has one whose date nobody can read: the date is only
    shown, and a database is not refused over it.
    -}
    }
    deriving (Show, Eq, Generic)

{- | The @meta.toml@ shape this engine writes, stamped by every writer.
Version 3 added @source@, which is what tells a copy from an upload; version 4
added @allocation@, without which a re-keyed database came back declared after
a restart; version 5 added the licence (@licence@ for a standard one; @licence_text@,
@refuses@ and @attribution@ for an own one; a @downloads@ key, the switch
they replaced before any release, stops the file); version 6 added
@builtin@, the built-in collection a method copy reads; version 7 added the
release (@release_name@, @release_version@, @release_system_model@); version 8
added one @[[requires]]@ block per required release (@name@, @version@,
@system_model@, @substitute@), written after every other key since TOML puts
the keys that follow a header inside it. The parser reads every
version, taking absent fields to mean what their absence meant when they did
not exist. Version 9 writes @system_model_file@ in place of @allocation@
for a child, the model beside it, and no longer reads a property under
@allocation@. Version 10 added @added@, when the engine made it, to the second
and in UTC. Version 11 writes @reading = "journal"@ in place of @allocation@
for a database read from its journal, which reads no file.
-}
metaVersion :: Int
metaVersion = 11

-- | The file a child's system model is kept in, beside its @meta.toml@.
systemModelFileName :: FilePath
systemModelFileName = "system-model.toml"

-- | Name of the metadata file in each upload directory
metaFileName :: FilePath
metaFileName = "meta.toml"

{- | The file that says a directory of uploads holds a package several method
collections read, each from a home of its own, rather than a collection whose
@meta.toml@ is missing.
-}
sharedPackageMarker :: FilePath
sharedPackageMarker = "shared-package"

{- | Get the base data directory (uploads, cache, etc.)
Uses VOLCA_DATA_DIR env var, falls back to current directory
-}
getDataDir :: IO FilePath
getDataDir = do
    mdir <- lookupEnv "VOLCA_DATA_DIR"
    case mdir of
        Just d -> return d
        Nothing -> return "."

-- | Get the database uploads directory
getDatabaseUploadsDir :: IO FilePath
getDatabaseUploadsDir = do
    base <- getDataDir
    let dir = base </> "uploads" </> "databases"
    createDirectoryIfMissing True dir
    return dir

-- | Get the method uploads directory
getMethodUploadsDir :: IO FilePath
getMethodUploadsDir = do
    base <- getDataDir
    let dir = base </> "uploads" </> "methods"
    createDirectoryIfMissing True dir
    return dir

{- | Where one kind of uploaded reference data lives (@flow-synonyms@, @units@, ...).
Under the data directory like databases and methods, so that a container whose
working directory is not its data volume still finds, and keeps, what it wrote.
Not created: the callers that write do it.
-}
getRefDataUploadsDir :: FilePath -> IO FilePath
getRefDataUploadsDir subdir = do
    base <- getDataDir
    return (base </> "uploads" </> subdir)

-- | Check if a path belongs to the uploads directory
isUploadedPath :: FilePath -> Bool
isUploadedPath path =
    "uploads" `elem` splitDirectories path

-- | What the @meta.toml@ of a reference table says of it: shorter than a database's, with no format.
data TableMeta = TableMeta
    { tmDisplayName :: !(Maybe Text)
    , tmDescription :: !(Maybe Text)
    , tmAdded :: !(Maybe AddedAt)
    , tmAtStart :: !(Maybe AtStart)
    -- ^ Nothing in a file older than the @loaded@ key.
    }
    deriving (Show, Eq)

-- | What the next start does with a reference table: it finds it as it was left.
data AtStart = LoadAtStart | LeaveAtStart
    deriving (Show, Eq)

{- | Read the @meta.toml@ of a reference table. What it does not say is nothing,
and so is everything when there is no file: the table is still served, under
the name of its folder. A file that cannot be read says nothing either, but
leaves the table unloaded, which the log says.
-}
readTableMeta :: FilePath -> IO TableMeta
readTableMeta dir =
    readIfThere (dir </> metaFileName) >>= \case
        Left err -> (tableMetaOf Nothing){tmAtStart = Just LeaveAtStart} <$ reportProgress Warning (T.unpack (metaFaultText dir (MetaUnreadable err)) <> "; its name, description and date are left out, and the table is not loaded")
        Right content -> do
            forM_ (lookup "loaded" (tableKeys content)) $ \value ->
                when (isNothing (parseBool value)) $
                    reportProgress Warning ((dir </> metaFileName) <> ": loaded = " <> T.unpack value <> " is neither true nor false, so the table is not loaded")
            pure (tableMetaOf content)

tableKeys :: Maybe Text -> [(Text, Text)]
tableKeys = maybe [] (fst . requiresBlocks)

tableMetaOf :: Maybe Text -> TableMeta
tableMetaOf content =
    TableMeta
        { tmDisplayName = unquote <$> lookup "displayName" keys
        , tmDescription = unquote <$> lookup "description" keys
        , tmAdded = parseAdded . unquote =<< lookup "added" keys
        , tmAtStart = (\value -> if parseBool value == Just True then LoadAtStart else LeaveAtStart) <$> lookup "loaded" keys
        }
  where
    keys :: [(Text, Text)]
    keys = tableKeys content

{- | Keep for the next start how a table was left. The table is loaded or
unloaded whether or not this can be written, so a failure is a warning.
-}
recordAtStart :: FilePath -> AtStart -> IO ()
recordAtStart dir atStart =
    readIfThere (dir </> metaFileName) >>= \case
        Left err -> lost err
        Right content -> try (writeTableMeta dir (tableMetaOf content){tmAtStart = Just atStart}) >>= either lost pure
  where
    lost :: IOException -> IO ()
    lost err = reportProgress Warning ("The next start will not know whether the table in " <> dir <> " was loaded: " <> displayException err)

-- | Written beside and then renamed, so that a write cut short leaves the file as it was.
writeTableMeta :: FilePath -> TableMeta -> IO ()
writeTableMeta dir TableMeta{..} = do
    TIO.writeFile (path <> ".tmp") . T.unlines $
        "version = 1"
            : catMaybes
                [ ("displayName = " <>) . quoteToml <$> tmDisplayName
                , ("description = " <>) . quoteToml <$> tmDescription
                , ("added = " <>) . quoteToml . addedText <$> tmAdded
                , (\atStart -> "loaded = " <> if atStart == LoadAtStart then "true" else "false") <$> tmAtStart
                ]
    renameFile (path <> ".tmp") path
  where
    path :: FilePath
    path = dir </> metaFileName

-- | Why the @meta.toml@ of a folder gives no upload.
data MetaFault
    = -- | There is none.
      MetaAbsent
    | -- | It is there and cannot be read, so nothing is known of the upload.
      MetaUnreadable !IOException
    | -- | It was read and is not taken: the database it says it is a copy of, if any, and why.
      MetaRefused !(Maybe Text) !Text
    deriving (Show, Eq)

-- | A fault as a sentence naming the folder, for the log and for whoever asked.
metaFaultText :: FilePath -> MetaFault -> Text
metaFaultText dir = \case
    MetaAbsent -> T.pack dir <> " has no " <> T.pack metaFileName
    -- The error names the file.
    MetaUnreadable err -> T.pack metaFileName <> " cannot be read: " <> T.pack (displayException err)
    MetaRefused _ why -> T.pack (dir </> metaFileName) <> " is not taken: " <> why

-- | The text of a file, none when there is no such file.
readIfThere :: FilePath -> IO (Either IOException (Maybe Text))
readIfThere path =
    try (TIO.readFile path) >>= \case
        Right content -> pure (Right (Just content))
        Left err
            | isDoesNotExistError err -> pure (Right Nothing)
            | otherwise -> pure (Left err)

-- | Read the @meta.toml@ of an upload directory, with the system model beside it when it names one.
readUploadMeta :: FilePath -> IO (Either MetaFault UploadMeta)
readUploadMeta uploadDir =
    readIfThere (uploadDir </> metaFileName) >>= \case
        Left err -> pure (Left (MetaUnreadable err))
        Right Nothing -> pure (Left MetaAbsent)
        Right (Just content) -> first (MetaRefused (sourceOf content)) . (>>= (`parseMetaTomlWith` content)) <$> readModel content
  where
    readModel :: Text -> IO (Either Text (Maybe Text))
    readModel content = case lookup "system_model_file" (fst (requiresBlocks content)) of
        Nothing -> pure (Right Nothing)
        Just _ -> first (\err -> "its system model cannot be read: " <> T.pack (displayException err)) <$> readIfThere (uploadDir </> systemModelFileName)

    sourceOf :: Text -> Maybe Text
    sourceOf content = unquote <$> lookup "source" (fst (requiresBlocks content))

{- | Write meta.toml to an upload directory, and a child's system model
beside it, as its author wrote it.
-}
writeUploadMeta :: FilePath -> UploadMeta -> IO ()
writeUploadMeta uploadDir meta = do
    let metaPath = uploadDir </> metaFileName
    mapM_ (TIO.writeFile (uploadDir </> systemModelFileName) . smText) (modelOf (umReading meta))
    TIO.writeFile metaPath (formatMetaToml meta)

-- | 'parseMetaTomlWith' for a database that keeps no system model.
parseMetaToml :: Text -> Maybe UploadMeta
parseMetaToml = either (const Nothing) Just . parseMetaTomlWith Nothing

-- | The reading a meta.toml's keys name, with the system model kept beside it.
readingOf :: Maybe Text -> [(Text, Text)] -> Either Text Reading
readingOf model pairs = case (lookup "system_model_file" pairs, unquote <$> lookup "reading" pairs) of
    (Just _, _) -> maybe (Left ("its system model, " <> T.pack systemModelFileName <> ", is missing")) (fmap ByModel . parseSystemModel) model
    (Nothing, Just "journal") -> Right FromJournal
    (Nothing, Just other) -> Left ("reading = \"" <> other <> "\" is not a way to read a database; \"journal\" is the one this key names")
    (Nothing, Nothing) -> FromFiles <$> parseFileReading (maybe "declared" unquote (lookup "allocation" pairs))

{- | Parse meta.toml content, given the system model kept beside it if any, or
say which setting stops it. Simple key=value parser (not a full TOML parser)
-}
parseMetaTomlWith :: Maybe Text -> Text -> Either Text UploadMeta
parseMetaTomlWith model content = do
    version <- needed "version" (readMaybe . T.unpack)
    displayName <- needed "displayName" (Just . unquote)
    let description = unquote <$> getValue "description"
    format <- needed "format" (parseFormat . unquote)
    dataPath <- needed "dataPath" (Just . T.unpack . unquote)

    -- A key nobody wrote is the declared one, which is what every file
    -- written before this field existed means. A key nobody can read stops
    -- the whole file: dividing a database on a guess would restate its
    -- inventory in silence, where a database the scan refuses is named in
    -- the log and still on disk for a binary that knows the key.
    reading <- readingOf model top

    -- Same rule: a refusal nobody can read must not come back as granted.
    -- The downloads switch these keys replaced was never released, and stops
    -- the file rather than be read as no licence at all.
    licence <- case getValue "downloads" of
        Just _ -> Left "downloads is no setting: its licence says what may be downloaded"
        Nothing -> licenceFromKeys =<< licenceKeysOf

    -- A release missing its name or its version is no release: read as one,
    -- it would match whichever database shares the half that is there.
    release <- case (getValue "release_name", getValue "release_version") of
        (Nothing, Nothing) -> Right Nothing
        (Just name, Just ver) -> Right (Just Release{releaseName = unquote name, releaseVersion = unquote ver, releaseSystemModel = unquote <$> getValue "release_system_model"})
        _ -> Left "release_name and release_version are stated together or not at all"

    -- Same rule again: a requirement read without its version would accept
    -- every release of that name.
    requires <- maybe (Left "a [[requires]] block needs a name and a version") Right (traverse requirementOf blocks)

    return
        UploadMeta
            { umVersion = version
            , umDisplayName = displayName
            , umDescription = description
            , umFormat = format
            , umDataPath = dataPath
            , umDepends = maybe [] parseStringList (getValue "depends")
            , umSource = unquote <$> getValue "source"
            , umBuiltIn = unquote <$> getValue "builtin"
            , umReading = reading
            , umLicence = licence
            , umRelease = release
            , umRequires = requires
            , umPackageMethod = unquote <$> getValue "package_method"
            , umAdded = parseAdded . unquote =<< getValue "added"
            }
  where
    (top, blocks) = requiresBlocks content

    getValue :: Text -> Maybe Text
    getValue key = lookup key top

    setting :: Text -> (Text -> Maybe a) -> Either Text (Maybe a)
    setting key readIt = traverse (\raw -> maybe (Left (key <> " = " <> raw <> " does not read")) Right (readIt raw)) (getValue key)

    needed :: Text -> (Text -> Maybe a) -> Either Text a
    needed key readIt = setting key readIt >>= maybe (Left ("it states no " <> key)) Right

    -- A list or a flag nobody can read stops the file, as a bad key does.
    licenceKeysOf :: Either Text LicenceKeys
    licenceKeysOf =
        LicenceKeys (unquote <$> getValue "licence") (unquote <$> getValue "licence_text")
            <$> setting "refuses" parseStrictStringList
            <*> setting "attribution" parseBool
            <*> setting "accept" parseBool
            <*> pure (unquote <$> getValue "usage")

{- | The key-value pairs before the first @[[requires]]@ header, and those of
each block after one. A line-based reading, enough for the file the writer
below produces.
-}
requiresBlocks :: Text -> ([(Text, Text)], [[(Text, Text)]])
requiresBlocks content = (keyValues top, blocks rest)
  where
    (top, rest) = break (== requiresHeader) (filter meaningful (map T.strip (T.lines content)))

    blocks :: [Text] -> [[(Text, Text)]]
    blocks [] = []
    blocks (_ : ls) = let (block, more) = break (== requiresHeader) ls in keyValues block : blocks more

    meaningful :: Text -> Bool
    meaningful line = not (T.null line || T.isPrefixOf "#" line)

    keyValues :: [Text] -> [(Text, Text)]
    keyValues ls = [(T.strip k, T.strip (T.drop 1 v)) | (k, v) <- map (T.breakOn "=") ls, not (T.null v)]

requiresHeader :: Text
requiresHeader = "[[requires]]"

-- | A requirement needs its release's name and version; one missing either is no requirement.
requirementOf :: [(Text, Text)] -> Maybe Requirement
requirementOf keys = do
    name <- unquote <$> lookup "name" keys
    version <- unquote <$> lookup "version" keys
    pure
        Requirement
            { reqRelease = Release{releaseName = name, releaseVersion = version, releaseSystemModel = unquote <$> lookup "system_model" keys}
            , reqSubstitute = unquote <$> lookup "substitute" keys
            }

-- | One quote off each end: a value of its own may end in an escaped one.
unquote :: Text -> Text
unquote = unescapeToml . unwrap '"'

-- | The value between one delimiter at each end, or the value itself when it has none.
unwrap :: Char -> Text -> Text
unwrap c t = fromMaybe t (T.stripPrefix (T.singleton c) t >>= T.stripSuffix (T.singleton c))

-- | A text as a TOML string, which 'unquote' reads back.
quoteToml :: Text -> Text
quoteToml t = "\"" <> T.concatMap escape t <> "\""
  where
    escape :: Char -> Text
    escape = \case
        '"' -> "\\\""
        '\\' -> "\\\\"
        '\n' -> "\\n"
        '\r' -> "\\r"
        c -> T.singleton c

{- | Undo the escaping 'quoteToml' writes, so a value survives the round
trip it is written for.

A Windows path is why this is not academic: its separators are backslashes,
which the writer doubles as TOML requires, and a reader that took the value
verbatim handed back a path with every separator twice over.
-}
unescapeToml :: Text -> Text
unescapeToml = T.pack . unescape . T.unpack
  where
    unescape ('\\' : '"' : rest) = '"' : unescape rest
    unescape ('\\' : '\\' : rest) = '\\' : unescape rest
    unescape ('\\' : 'n' : rest) = '\n' : unescape rest
    unescape ('\\' : 'r' : rest) = '\r' : unescape rest
    unescape (c : rest) = c : unescape rest
    unescape [] = []

{- | Read a TOML inline array of strings, @["a", "b"]@. Entries that are not
quoted strings are skipped rather than failing the whole file: the key is
additive metadata, and a malformed dependency list must not make an otherwise
good database undiscoverable. The writer's escapes (@\"@, @\\@) are not
decoded, which is fine for database names: they are slugs and cannot contain
either character.
-}
parseStringList :: Text -> [Text]
parseStringList raw =
    [ T.dropAround (== '"') item
    | item <- map T.strip (T.splitOn "," (T.dropAround (`elem` ("[]" :: String)) (T.strip raw)))
    , not (T.null item)
    , T.isPrefixOf "\"" item
    ]

-- | 'parseStringList' for a key where a dropped entry would change the meaning: any entry that is not a quoted string refuses the whole list.
parseStrictStringList :: Text -> Maybe [Text]
parseStrictStringList raw = case T.strip raw of
    inner | T.isPrefixOf "[" inner && T.isSuffixOf "]" inner -> traverse entry (filter (not . T.null) (map T.strip (T.splitOn "," (T.drop 1 (T.dropEnd 1 inner)))))
    _ -> Nothing
  where
    entry :: Text -> Maybe Text
    entry item
        | T.length item >= 2 && T.isPrefixOf "\"" item && T.isSuffixOf "\"" item = Just (T.drop 1 (T.dropEnd 1 item))
        | otherwise = Nothing

parseBool :: Text -> Maybe Bool
parseBool "true" = Just True
parseBool "false" = Just False
parseBool _ = Nothing

{- | Parse a format string to a DatabaseFormat.
Inverse of 'formatMetaToml''s writer below – every slug it can write is read back
here. An unrecognized slug reads as 'UnknownFormat' rather than dropping the whole
collection, since the format is re-detected from the files anyway.
-}
parseFormat :: Text -> Maybe DatabaseFormat
parseFormat "ecospold2" = Just EcoSpold2
parseFormat "ecospold1" = Just EcoSpold1
parseFormat "simapro" = Just SimaProCSV
parseFormat "ilcd" = Just ILCDProcess
parseFormat "openlca-jsonld" = Just OpenLcaImpactCategory
parseFormat "openlca-package" = Just OpenLcaPackage
parseFormat "brightway-excel" = Just BrightwayExcel
parseFormat "columnar-csv" = Just ColumnarCSV
parseFormat _ = Just UnknownFormat

-- | Format meta.toml content
formatMetaToml :: UploadMeta -> Text
formatMetaToml UploadMeta{..} =
    T.unlines $
        [ "version = " <> T.pack (show umVersion)
        , "displayName = " <> quoteToml umDisplayName
        ]
            ++ maybe [] (\d -> ["description = " <> quoteToml d]) umDescription
            ++ [ "format = " <> quoteToml (formatToText umFormat)
               , "dataPath = " <> quoteToml (T.pack umDataPath)
               , "depends = [" <> T.intercalate ", " (map quoteToml umDepends) <> "]"
               , readingLine umReading
               ]
            ++ maybe [] (\s -> ["source = " <> quoteToml s]) umSource
            ++ maybe [] (\b -> ["builtin = " <> quoteToml b]) umBuiltIn
            ++ maybe [] (\m -> ["package_method = " <> quoteToml m]) umPackageMethod
            ++ maybe [] (\added -> ["added = " <> quoteToml (addedText added)]) umAdded
            ++ licenceLines (licenceKeys umLicence)
            ++ maybe [] releaseLines umRelease
            ++ concatMap requirementLines umRequires
  where
    readingLine :: Reading -> Text
    readingLine reading = case reading of
        FromFiles fr -> "allocation = " <> quoteToml (allocationKeyText (fileReadingKey fr))
        ByModel _ -> "system_model_file = " <> quoteToml (T.pack systemModelFileName)
        FromJournal -> "reading = " <> quoteToml "journal"

    requirementLines :: Requirement -> [Text]
    requirementLines Requirement{reqRelease = Release{..}, ..} =
        ["", requiresHeader, "name = " <> quoteToml releaseName, "version = " <> quoteToml releaseVersion]
            ++ maybe [] (\m -> ["system_model = " <> quoteToml m]) releaseSystemModel
            ++ maybe [] (\d -> ["substitute = " <> quoteToml d]) reqSubstitute

    releaseLines :: Release -> [Text]
    releaseLines Release{..} =
        ["release_name = " <> quoteToml releaseName, "release_version = " <> quoteToml releaseVersion]
            ++ maybe [] (\m -> ["release_system_model = " <> quoteToml m]) releaseSystemModel

    licenceLines :: LicenceKeys -> [Text]
    licenceLines LicenceKeys{..} =
        maybe [] (\l -> ["licence = " <> quoteToml l]) lkId
            ++ maybe [] (\t -> ["licence_text = " <> quoteToml t]) lkText
            ++ maybe [] (\ps -> ["refuses = [" <> T.intercalate ", " (map quoteToml ps) <> "]"]) lkRefuses
            ++ maybe [] (\a -> ["attribution = " <> if a then "true" else "false"]) lkAttribution
            ++ maybe [] (\a -> ["accept = " <> if a then "true" else "false"]) lkAccept
            ++ maybe [] (\u -> ["usage = " <> quoteToml u]) lkUsage

    formatToText EcoSpold2 = "ecospold2"
    formatToText EcoSpold1 = "ecospold1"
    formatToText SimaProCSV = "simapro"
    formatToText ILCDProcess = "ilcd"
    formatToText OpenLcaImpactCategory = "openlca-jsonld"
    formatToText OpenLcaPackage = "openlca-package"
    formatToText BrightwayExcel = "brightway-excel"
    formatToText ColumnarCSV = "columnar-csv"
    formatToText UnknownFormat = "unknown"

-- | A folder of the uploads directory, and what its @meta.toml@ gives.
data UploadFolder = UploadFolder
    { ufSlug :: !Text
    , ufPath :: !FilePath
    , ufMeta :: !(Either MetaFault UploadMeta)
    }

-- | Every folder of a directory of uploads.
foldersIn :: FilePath -> IO [UploadFolder]
foldersIn dir = do
    exists <- doesDirectoryExist dir
    if not exists
        then return []
        else do
            entries <- listDirectory dir
            named <- filterM (doesDirectoryExist . (dir </>)) entries
            mapM (\entry -> UploadFolder (T.pack entry) (dir </> entry) <$> readUploadMeta (dir </> entry)) named

-- | The uploads of these folders, the log saying why each other one is left out.
readable :: [UploadFolder] -> IO [(Text, FilePath, UploadMeta)]
readable folders = catMaybes <$> mapM kept folders
  where
    kept :: UploadFolder -> IO (Maybe (Text, FilePath, UploadMeta))
    kept UploadFolder{..} = case ufMeta of
        Right meta -> pure (Just (ufSlug, ufPath, meta))
        Left fault -> Nothing <$ reportProgress Warning (T.unpack (metaFaultText ufPath fault) <> "; it is left out")

{- | The folders of the uploaded databases: those of ./uploads/databases/, and,
when none of them reads, those older versions kept in ./uploads/ itself. A
folder there without a meta.toml is one of the engine's own, not an upload.
-}
databaseFolders :: IO [UploadFolder]
databaseFolders = do
    current <- foldersIn =<< getDatabaseUploadsDir
    if any (isRight . ufMeta) current
        then pure current
        else (current <>) . filter (not . absent) <$> (foldersIn . (</> "uploads") =<< getDataDir)

absent :: UploadFolder -> Bool
absent folder = case ufMeta folder of
    Left MetaAbsent -> True
    Left (MetaUnreadable _) -> False
    Left (MetaRefused _ _) -> False
    Right _ -> False

-- | Discover all uploaded databases, see 'databaseFolders'.
discoverUploadedDatabases :: IO [(Text, FilePath, UploadMeta)]
discoverUploadedDatabases = readable =<< databaseFolders

-- | The folders of ./uploads/methods/: the collections, and the packages several of them read.
methodFolders :: IO [UploadFolder]
methodFolders = foldersIn =<< getMethodUploadsDir

-- | Discover all uploaded methods by scanning the methods upload directory
discoverUploadedMethods :: IO [(Text, FilePath, UploadMeta)]
discoverUploadedMethods = do
    folders <- methodFolders
    readable =<< filterM (fmap not . holdsPackage) folders
  where
    -- A package several collections read has no meta.toml of its own.
    holdsPackage :: UploadFolder -> IO Bool
    holdsPackage folder
        | absent folder = doesFileExist (ufPath folder </> sharedPackageMarker)
        | otherwise = pure False
