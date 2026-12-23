{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Database.Upload (
    -- * Types
    UploadData (..),
    UploadResult (..),
    DatabaseFormat (..),
    WritableFormat (..),
    parseWritableFormat,
    writableKeyword,
    writtenAs,
    ArchiveFormat (..),
    ProgressEvent (..),

    -- * Upload handling
    handleUpload,
    UploadContent (..),
    extractArchiveFile,
    firstExtraction,
    InstallAdvice (..),
    archiveExtensions,
    detectArchiveFormat,
    detectDatabaseFormat,
    findDataDirectory,
    findAllDataDirectories,
    countDataFilesIn,
    anyDataFilesIn,
    supplierMappingFile,
    sourceEntries,

    -- * Filesystem helpers
    listDirectoryRecursive,
    visibleEntries,

    -- * Method directory detection
    findMethodDirectory,
    findAllMethodDirectories,
    isOlcaMethodPackage,
    countMethodFilesIn,
    anyMethodFilesIn,
    detectMethodFormat,
    detectedFormatLabel,
    formatDisplayText,
    referenceConventionOf,
    slugify,
) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, SomeException, displayException, try)
import Control.Monad (filterM, forM, unless)
import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.List (isPrefixOf, isSuffixOf, sort, sortOn)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeDirectoryRecursive, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile, withFile)
import System.IO.Error (isDoesNotExistError)
import System.Info (os)
import System.Process (CmdSpec (..), CreateProcess (cmdspec), proc, readCreateProcessWithExitCode)
import qualified "zip" Codec.Archive.Zip as ZipFile
import "zip-archive" Codec.Archive.Zip (findEntryByPath, toArchiveOrFail)

import qualified Method.Parser.OlcaSchema as OlcaSchema
import Method.ParserCSV (isLabelRow)
import qualified OlcaSchema.Package as OlcaPackage
import qualified Progress
import Types (ReferenceConvention (..))
import Zip (directoryFits)

-- | Detected database format
data DatabaseFormat
    = SimaProCSV -- SimaPro CSV export
    | EcoSpold1 -- EcoSpold v1 XML format
    | EcoSpold2 -- EcoSpold v2 XML format
    | ILCDProcess -- ILCD process dataset format
    | OpenLcaImpactCategory -- openLCA JSON-LD: a single ImpactCategory document, a method
    | OpenLcaPackage -- openLCA JSON-LD package: a whole database, with openlca.json at its root
    | BrightwayExcel -- Brightway Excel (.xlsx) inventory format
    | ColumnarCSV -- A method table: one row per flow, one column per impact category
    | UnknownFormat -- Could not detect format
    deriving (Show, Eq, Bounded, Enum, Generic)

instance ToJSON DatabaseFormat where
    toJSON EcoSpold2 = A.String "EcoSpold 2"
    toJSON EcoSpold1 = A.String "EcoSpold 1"
    toJSON SimaProCSV = A.String "SimaPro CSV"
    toJSON ILCDProcess = A.String "ILCD"
    toJSON OpenLcaImpactCategory = A.String "openLCA JSON-LD"
    toJSON OpenLcaPackage = A.String "openLCA package"
    toJSON BrightwayExcel = A.String "Brightway Excel"
    toJSON ColumnarCSV = A.String "Columnar CSV"
    toJSON UnknownFormat = A.String ""

-- | A format the engine writes a database in, the only formats an export or a @[[software]]@ entry can name.
data WritableFormat
    = WriteSimaPro
    | WriteEcoSpold1
    | WriteEcoSpold2
    | WriteIlcd
    | WriteBrightway
    | WriteOpenLca
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

-- | The word an export request, the command line and the configuration name a format by.
writableKeyword :: WritableFormat -> Text
writableKeyword = \case
    WriteSimaPro -> "simapro"
    WriteEcoSpold1 -> "ecospold1"
    WriteEcoSpold2 -> "ecospold2"
    WriteIlcd -> "ilcd"
    WriteBrightway -> "brightway"
    WriteOpenLca -> "openlca"

writtenAs :: WritableFormat -> DatabaseFormat
writtenAs = \case
    WriteSimaPro -> SimaProCSV
    WriteEcoSpold1 -> EcoSpold1
    WriteEcoSpold2 -> EcoSpold2
    WriteIlcd -> ILCDProcess
    WriteBrightway -> BrightwayExcel
    WriteOpenLca -> OpenLcaPackage

{- | Parse a format's keyword (case- and whitespace-insensitive). Shared by the
CLI, the HTTP handler and the configuration so the accepted spellings and the
error message stay in one place.
-}
parseWritableFormat :: Text -> Either Text WritableFormat
parseWritableFormat raw = maybe (Left unknown) Right (lookup word [(writableKeyword f, f) | f <- [minBound .. maxBound]])
  where
    word :: Text
    word = T.toLower (T.strip raw)
    unknown :: Text
    unknown = "unknown export format: " <> word <> " (expected " <> T.intercalate "|" (map writableKeyword [minBound .. maxBound]) <> ")"

{- | How a format writes a treatment, which is how its reader reads a line
sent to one, and how an export into it has to write that line.
-}
referenceConventionOf :: DatabaseFormat -> ReferenceConvention
referenceConventionOf = \case
    SimaProCSV -> PositiveReferences
    EcoSpold1 -> PositiveReferences
    ILCDProcess -> PositiveReferences
    EcoSpold2 -> SignedReferences
    OpenLcaPackage -> SignedReferences
    OpenLcaImpactCategory -> SignedReferences
    BrightwayExcel -> SignedReferences
    ColumnarCSV -> SignedReferences
    UnknownFormat -> SignedReferences

-- | Human-readable label for a format, straight from the 'ToJSON' instance above.
formatDisplayText :: DatabaseFormat -> Text
formatDisplayText fmt = case toJSON fmt of
    A.String t -> t
    _ -> ""

{- | Label for a format that was detected rather than declared.
'Nothing' when detection failed, so a caller can say so – or fall back to its own
guess – instead of advertising an empty format.
-}
detectedFormatLabel :: DatabaseFormat -> Maybe Text
detectedFormatLabel UnknownFormat = Nothing
detectedFormatLabel fmt = Just (formatDisplayText fmt)

instance FromJSON DatabaseFormat where
    parseJSON = withText "DatabaseFormat" $ \case
        "EcoSpold 2" -> pure EcoSpold2
        "EcoSpold 1" -> pure EcoSpold1
        "SimaPro CSV" -> pure SimaProCSV
        "ILCD" -> pure ILCDProcess
        "openLCA JSON-LD" -> pure OpenLcaImpactCategory
        "openLCA package" -> pure OpenLcaPackage
        "Brightway Excel" -> pure BrightwayExcel
        "Columnar CSV" -> pure ColumnarCSV
        _ -> pure UnknownFormat

-- | Progress event for upload/loading operations
data ProgressEvent = ProgressEvent
    { pePhase :: !Text -- Current phase (extracting, parsing, etc.)
    , pePercent :: !Int -- Progress percentage (0-100)
    , peMessage :: !Text -- Human-readable message
    }
    deriving (Show, Eq, Generic)

-- | Data for database upload
data UploadData = UploadData
    { udName :: !Text -- User-provided name
    , udDescription :: !(Maybe Text) -- Optional description
    , udContent :: !UploadContent
    }
    deriving (Generic)

-- | What an upload brings into its target directory.
data UploadContent
    = -- | The bytes uploaded, written there as their format asks.
      UploadedBytes BL.ByteString
    | {- | A writer of the bytes, given the file to write them to there: the
      export a package carries, which is never held whole in memory.
      -}
      WrittenBy (FilePath -> IO (Either Text ()))

-- | Result of successful upload
data UploadResult = UploadResult
    { urSlug :: !Text -- Generated slug (URL-safe identifier)
    , urPath :: !FilePath -- Path to extracted data
    , urFormat :: !DatabaseFormat -- Detected format
    , urFileCount :: !Int -- Number of data files
    }
    deriving (Show, Eq, Generic)

{- | Handle a database upload
Extracts ZIP archive to uploadsDir/{slug}/ and detects format
-}
handleUpload :: FilePath -> UploadData -> (ProgressEvent -> IO ()) -> IO (Either Text UploadResult)
handleUpload uploadsDir UploadData{..} reportProgress = do
    let slug = slugify udName

    -- Check for valid slug
    if T.null slug
        then return $ Left "Invalid database name - cannot generate slug"
        else do
            let targetDir = uploadsDir </> T.unpack slug

            -- Check if directory already exists
            exists <- doesDirectoryExist targetDir
            if exists
                then return $ Left $ "Database already exists: " <> slug
                else do
                    -- Create target directory
                    createDirectoryIfMissing True targetDir

                    reportProgress $ ProgressEvent "extracting" 10 "Extracting archive..."

                    result <- try $ case udContent of
                        UploadedBytes bytes -> extractUpload bytes targetDir
                        WrittenBy write -> do
                            let written = targetDir </> ".upload"
                            write written >>= either (pure . Left) (const (extractPlaced written targetDir))
                    case result of
                        Left (e :: SomeException) -> do
                            _ <- try @SomeException $ removeDirectoryRecursive targetDir
                            return $ Left $ "Failed to extract archive: " <> T.pack (show e)
                        Right (Left err) -> do
                            _ <- try @SomeException $ removeDirectoryRecursive targetDir
                            return $ Left err
                        Right (Right ()) -> do
                            -- Find the actual data directory (may be nested)
                            reportProgress $ ProgressEvent "locating" 70 "Locating data files..."
                            dataDir <- findDataDirectory targetDir

                            -- Detect format
                            reportProgress $ ProgressEvent "detecting" 80 "Detecting database format..."
                            format <- detectDatabaseFormat dataDir

                            -- Count data files
                            reportProgress $ ProgressEvent "counting" 90 "Counting data files..."
                            fileCount <- countDataFiles dataDir format

                            reportProgress $ ProgressEvent "complete" 100 "Upload complete!"

                            return $
                                Right
                                    UploadResult
                                        { urSlug = slug
                                        , urPath = dataDir
                                        , urFormat = format
                                        , urFileCount = fileCount
                                        }

-- | Supported archive format (detected by magic bytes)
data ArchiveFormat
    = ArchiveZip -- ZIP: 50 4B (PK)
    | ArchiveXlsx -- Brightway Excel .xlsx: an OOXML zip (50 4B) carrying xl/workbook.xml
    | Archive7z -- 7z:  37 7A BC AF 27 1C
    | ArchiveGzip -- gzip (tar.gz): 1F 8B
    | ArchiveXz -- XZ (tar.xz): FD 37 7A 58 5A 00
    | ArchivePlainXML -- Plain XML file (EcoSpold1)
    | ArchivePlainSpold -- Plain XML file of one EcoSpold 2 dataset
    | ArchivePlainJSON -- openLCA JSON-LD ImpactCategory document
    | ArchivePlainCSV
    | ArchiveUnknown
    deriving (Show, Eq)

-- | Detect archive format from magic bytes
detectArchiveFormat :: BL.ByteString -> ArchiveFormat
detectArchiveFormat content = formatOf (if isXlsx content then HoldsWorkbook else HoldsNoWorkbook) (BL.toStrict (BL.take 2048 content))

-- | 'detectArchiveFormat' of a file, read no further than its format needs.
detectFileFormat :: FilePath -> IO ArchiveFormat
detectFileFormat path = do
    header2k <- withBinaryFile path ReadMode (`BS.hGet` 2048)
    workbook <- if BS.pack [0x50, 0x4B] `BS.isPrefixOf` header2k then fileHoldsWorkbook else pure HoldsNoWorkbook
    pure (formatOf workbook header2k)
  where
    fileHoldsWorkbook :: IO Workbook
    fileHoldsWorkbook = case ZipFile.mkEntrySelector "xl/workbook.xml" of
        Nothing -> pure HoldsNoWorkbook
        Just workbook -> directoryFits path >>= either (const (pure HoldsNoWorkbook)) (const (either (\(_ :: ZipFile.ZipException) -> HoldsNoWorkbook) holds <$> try (ZipFile.withArchive path (ZipFile.doesEntryExist workbook))))

    holds :: Bool -> Workbook
    holds found = if found then HoldsWorkbook else HoldsNoWorkbook

{- | An .xlsx is a zip (same PK magic as a database archive), so it can only be
told apart by its contents: openpyxl/bw2io always writes xl/workbook.xml.
Routing it here keeps the package intact instead of letting extractZip
explode it into XML parts that detectDatabaseFormat can't recognise.
-}
isXlsx :: BL.ByteString -> Bool
isXlsx content = case toArchiveOrFail content of
    Left _ -> False
    Right archive -> isJust (findEntryByPath "xl/workbook.xml" archive)

-- | Whether a zip holds a workbook, which makes it an .xlsx.
data Workbook = HoldsWorkbook | HoldsNoWorkbook

{- | The format an upload's first 2 KB give, an .xlsx told from another zip by
whether it holds a workbook, which is asked of a zip only.
-}
formatOf :: Workbook -> BS.ByteString -> ArchiveFormat
formatOf workbook header2k
    | BS.null header2k = ArchiveUnknown
    | matchesMagic [0x50, 0x4B] = case workbook of
        HoldsWorkbook -> ArchiveXlsx
        HoldsNoWorkbook -> ArchiveZip
    | matchesMagic [0x37, 0x7A, 0xBC, 0xAF, 0x27, 0x1C] = Archive7z
    | matchesMagic [0x1F, 0x8B] = ArchiveGzip
    | matchesMagic [0xFD, 0x37, 0x7A, 0x58, 0x5A, 0x00] = ArchiveXz
    | isXmlFile = if isEcoSpold2 then ArchivePlainSpold else ArchivePlainXML -- Check XML before plain text
    | isOlcaImpactCategory = ArchivePlainJSON -- Route openLCA JSON-LD to its own branch before CSV
    | isPlainText = ArchivePlainCSV
    | otherwise = ArchiveUnknown
  where
    matchesMagic magic = BS.pack magic `BS.isPrefixOf` header2k
    -- Check for XML declaration "<?xml" (0x3C 0x3F 0x78 0x6D 0x6C)
    -- or "<ecoSpold" (0x3C 0x65 0x63 0x6F)
    -- or UTF-8 BOM (0xEF 0xBB 0xBF) followed by "<?xml"
    isXmlFile =
        matchesMagic [0x3C, 0x3F, 0x78, 0x6D, 0x6C]
            || matchesMagic [0x3C, 0x65, 0x63, 0x6F]
            || matchesMagic [0xEF, 0xBB, 0xBF, 0x3C, 0x3F]
    -- EcoSpold 1 and 2 are both XML whose root is <ecoSpold>; only the
    -- namespace on it, which names the version, tells them apart.
    isEcoSpold2 = BS.isInfixOf "EcoSpold02" header2k
    -- openLCA JSON-LD ImpactCategory sniff: a JSON object whose first ~2KB
    -- mentions both "@type" and the quoted "ImpactCategory" token. Quoting
    -- avoids false positives on prose mentions inside other openLCA entities
    -- (e.g. a Process whose description references ImpactCategory). Strict
    -- validation happens later in OlcaSchema.parseOlcaImpactCategoryBytes;
    -- this only routes the bytes to the right on-disk extension.
    firstNonSpace = BS.uncons (BS.dropWhile (\b -> b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D) header2k)
    isOlcaImpactCategory = case firstNonSpace of
        Just (0x7B, _) ->
            BS.isInfixOf "\"@type\"" header2k
                && BS.isInfixOf "\"ImpactCategory\"" header2k
        _ -> False
    -- Check if first byte is printable ASCII (plain text / CSV). 0x7B, the
    -- opening brace a JSON document starts with, sits inside that range and
    -- needs no disjunct of its own: the sniff above routes JSON-LD before
    -- this one is asked.
    isPlainText = case BS.uncons header2k of
        Just (b, _) -> b >= 0x20 && b < 0x7F
        Nothing -> False

{- | Extract an archive file on disk to a target directory.
Reuses extractUpload (reads file, detects format, extracts).
-}
extractArchiveFile :: FilePath -> FilePath -> IO (Either Text ())
extractArchiveFile archivePath targetDir = do
    content <- BL.readFile archivePath
    extractUpload content targetDir

{- | Extract upload data to target directory, archives it holds included.
Supports ZIP, 7z, tar.gz, tar.xz archives (auto-detected), plain XML, a single .spold dataset, and CSV files.
-}
extractUpload :: BL.ByteString -> FilePath -> IO (Either Text ())
extractUpload content targetDir =
    extractOne content targetDir >>= either (pure . Left) (const (unpackNested targetDir))

{- | Unpack the archives an extracted archive holds, each into the directory
it sits in.

A publisher may ship one archive per dataset inside a single one: a zip holding
a zip per flower. Unpacked beside where they sat, the datasets end up in one
directory, the one a loader reads. A file an inner archive holds under a name
already taken by other content is kept under the archive's name followed by its
own, so nothing is overwritten; the same content is kept once. An inner archive
that will not extract stays as it was, and the reading warns that it was left.
Nesting deeper than 'maxNestingDepth', or more than 'maxNestedArchives'
archives in all, refuses: an archive can hold itself.
-}
unpackNested :: FilePath -> IO (Either Text ())
unpackNested root = go maxNestingDepth 0 []
  where
    go :: Int -> Int -> [FilePath] -> IO (Either Text ())
    go depth unpacked leftAlone = do
        files <- listDirectoryRecursive root
        -- Sorted, so which of two clashing files keeps its name does not
        -- depend on the order the filesystem lists them in.
        case sort [f | f <- files, f `notElem` leftAlone, map toLower (takeExtension f) `elem` archiveExtensions] of
            [] -> pure (Right ())
            inner
                | depth == 0 ->
                    pure (Left ("The archive holds archives nested more than " <> T.pack (show maxNestingDepth) <> " deep. Unpack it and upload what it holds."))
                | unpacked + length inner > maxNestedArchives ->
                    pure (Left ("The archive holds more than " <> T.pack (show maxNestedArchives) <> " archives. Unpack it and upload what it holds."))
                | otherwise -> do
                    stayed <- catMaybes <$> mapM unpackOne inner
                    go (depth - 1) (unpacked + length inner) (leftAlone <> stayed)

    -- The archive itself when it stays where it was, unextracted.
    unpackOne :: FilePath -> IO (Maybe FilePath)
    unpackOne archive = do
        content <- BL.readFile archive
        let here = takeDirectory archive
            scratch = here </> ".temp-nested"
        createDirectoryIfMissing True scratch
        result <-
            if detectArchiveFormat content `elem` [ArchiveZip, Archive7z, ArchiveGzip, ArchiveXz]
                then either (Left . T.pack . show) id <$> try @SomeException (extractOne content scratch)
                else pure (Left "not an archive")
        case result of
            Right () -> do
                mapM_ (place here scratch (takeFileName archive)) =<< listDirectoryRecursive scratch
                removeDirectoryRecursive scratch
                removeFile archive
                pure Nothing
            Left reason -> do
                removeDirectoryRecursive scratch
                Progress.reportProgress Progress.Warning $ "Left " <> makeRelative root archive <> " packed, its datasets are not read: " <> T.unpack reason
                pure (Just archive)

    place :: FilePath -> FilePath -> String -> FilePath -> IO ()
    place here scratch archiveName file = do
        let relative = makeRelative scratch file
            wanted = here </> relative
        taken <- doesFileExist wanted
        same <- if taken then (==) <$> BS.readFile wanted <*> BS.readFile file else pure False
        let target
                | taken = here </> takeDirectory relative </> (archiveName <> "__" <> takeFileName relative)
                | otherwise = wanted
        createDirectoryIfMissing True (takeDirectory target)
        if same then removeFile file else renameFile file target

-- | The extensions an archive is recognised by, before its bytes are read.
archiveExtensions :: [String]
archiveExtensions = [".zip", ".7z", ".gz", ".xz"]

-- | How many archives deep an upload may nest its archives.
maxNestingDepth :: Int
maxNestingDepth = 3

-- | How many archives an upload may hold inside it, at every depth together.
maxNestedArchives :: Int
maxNestedArchives = 256

-- | Extract one upload to the target directory, leaving the archives it holds packed.
extractOne :: BL.ByteString -> FilePath -> IO (Either Text ())
extractOne content targetDir = case placeOf format of
    Nothing -> pure (Left unsupportedFormat)
    Just name -> BL.writeFile (targetDir </> name) content >> unpackPlaced format targetDir
  where
    format :: ArchiveFormat
    format = detectArchiveFormat content

{- | Extract an upload already written in the target directory, archives it
holds included. It moves to the name 'extractUpload' would have written it
under rather than being written a second time.
-}
extractPlaced :: FilePath -> FilePath -> IO (Either Text ())
extractPlaced file targetDir = do
    format <- detectFileFormat file
    case placeOf format of
        Nothing -> pure (Left unsupportedFormat)
        Just name -> do
            renameFile file (targetDir </> name)
            unpackPlaced format targetDir >>= either (pure . Left) (const (unpackNested targetDir))

unsupportedFormat :: Text
unsupportedFormat = "Unsupported file format. Please upload a ZIP, 7z, tar.gz, tar.xz archive, XML, SPOLD, CSV, or openLCA JSON-LD file."

{- | Where an upload of this format sits in the target directory: under the
name the loader reads it by, or, for an archive, under a dot-name its
extraction removes.
-}
placeOf :: ArchiveFormat -> Maybe FilePath
placeOf = \case
    -- Plain XML: write directly (e.g., EcoSpold1 multi-dataset file)
    ArchivePlainXML -> Just "data.xml"
    -- One EcoSpold 2 dataset: the .spold extension is what the loader
    -- and the format detection read it by, and the dataset names itself.
    ArchivePlainSpold -> Just "data.spold"
    -- openLCA JSON-LD: keep the .json extension so the loader dispatches
    -- through OlcaSchema instead of treating the blob as CSV.
    ArchivePlainJSON -> Just "data.json"
    -- Plain CSV: write directly
    ArchivePlainCSV -> Just "data.csv"
    -- Brightway Excel: keep the .xlsx (an OOXML zip) intact so the loader
    -- dispatches on the extension; extracting it would scatter the XML
    -- parts and detectDatabaseFormat would fall through to UnknownFormat.
    ArchiveXlsx -> Just "data.xlsx"
    Archive7z -> Just ".temp.7z"
    ArchiveZip -> Just ".temp.zip"
    ArchiveGzip -> Just ".temp.tar.gz"
    ArchiveXz -> Just ".temp.tar.xz"
    ArchiveUnknown -> Nothing

-- | Unpack an upload sitting at its 'placeOf' name, when it is an archive.
unpackPlaced :: ArchiveFormat -> FilePath -> IO (Either Text ())
unpackPlaced format targetDir = case format of
    Archive7z -> extract7z targetDir
    ArchiveZip -> extractZip targetDir
    ArchiveGzip -> extractArchive ArchiveGzip targetDir
    ArchiveXz -> extractArchive ArchiveXz targetDir
    ArchivePlainXML -> pure (Right ())
    ArchivePlainSpold -> pure (Right ())
    ArchivePlainJSON -> pure (Right ())
    ArchivePlainCSV -> pure (Right ())
    ArchiveXlsx -> pure (Right ())
    ArchiveUnknown -> pure (Left unsupportedFormat)

{- | Extract 7z archive using external 7z command
The Haskell libarchive package doesn't properly support 7z extraction
-}
extract7z :: FilePath -> IO (Either Text ())
extract7z targetDir = do
    -- The archive sits at its 'placeOf' name, written there by 'extractOne' or moved there by 'extractPlaced'
    let tempArchive = targetDir </> ".temp.7z"

    -- Get list of 7z commands to try (platform-specific)
    -- Checks for bundled binary first, then system paths
    commands <- get7zCommands

    result <- firstExtraction "7z" install7z [proc cmd ["x", "-y", "-o" ++ targetDir, tempArchive] | cmd <- commands]

    -- Clean up temp file
    _ <- try @SomeException $ removeFile tempArchive

    case result of
        Left err -> return $ Left err
        Right () -> do
            -- Verify files were extracted
            files <- listDirectory targetDir
            -- Filter out any remaining temp files
            let actualFiles = filter (not . isPrefixOf ".temp") files
            if null actualFiles
                then return $ Left "7z extraction produced no files. The archive may be empty or corrupted."
                else return $ Right ()
  where
    -- Get platform-specific 7z command candidates
    -- Checks for bundled binary in VOLCA_DATA_DIR first, then system paths
    get7zCommands :: IO [FilePath]
    get7zCommands = do
        mDataDir <- lookupEnv "VOLCA_DATA_DIR"
        let bundledPaths = case mDataDir of
                Just d ->
                    if isWindows
                        then [d </> "7z.exe", d </> "7z"]
                        else [d </> "7zz", d </> "7z"]
                Nothing -> []
        return $ bundledPaths ++ systemPaths
      where
        isWindows = os == "mingw32" || os == "windows"

        systemPaths
            | isWindows = windowsCommands
            | otherwise = unixCommands

        -- Windows: try common installation paths
        windowsCommands =
            [ "7z" -- If in PATH
            , "7z.exe"
            , "C:\\Program Files\\7-Zip\\7z.exe"
            , "C:\\Program Files (x86)\\7-Zip\\7z.exe"
            ]

        -- Unix/Linux/macOS: try various package names
        unixCommands =
            [ "7zz" -- 7-Zip standalone (newer)
            , "7z" -- p7zip-full
            , "7zr" -- p7zip (reduced, but supports 7z)
            , "7za" -- p7zip standalone
            ]

    install7z :: InstallAdvice
    install7z
        | os == "mingw32" || os == "windows" = InstallAdvice "Please install 7-Zip:\n  Windows: Download from https://7-zip.org/"
        | otherwise = InstallAdvice "Please install 7-Zip:\n  Linux: apt install 7zip (or p7zip-full)\n  macOS: brew install p7zip"

{- | Extract ZIP archive using external commands
The Haskell libarchive package produces null-byte files for ZIP extraction
-}
extractZip :: FilePath -> IO (Either Text ())
extractZip targetDir = do
    commands <- getUnzipCommands
    result <- firstExtraction "ZIP" installUnzip commands

    _ <- try @SomeException $ removeFile tempArchive

    case result of
        Left err -> return $ Left err
        Right () -> do
            files <- listDirectory targetDir
            let actualFiles = filter (not . isPrefixOf ".temp") files
            if null actualFiles
                then return $ Left "ZIP extraction produced no files."
                else return $ Right ()
  where
    tempArchive :: FilePath
    tempArchive = targetDir </> ".temp.zip"

    getUnzipCommands :: IO [CreateProcess]
    getUnzipCommands = do
        mDataDir <- lookupEnv "VOLCA_DATA_DIR"
        let bundled7z = case mDataDir of
                Just d ->
                    if isWindows
                        then [d </> "7z.exe", d </> "7z"]
                        else [d </> "7zz", d </> "7z"]
                Nothing -> []
        return $
            if isWindows
                then proc "tar" ["-xf", tempArchive, "-C", targetDir] : map sevenZip (bundled7z ++ ["7z", "7z.exe"])
                else proc "unzip" ["-o", "-q", tempArchive, "-d", targetDir] : map sevenZip (bundled7z ++ ["7zz", "7z"])

    isWindows :: Bool
    isWindows = os == "mingw32" || os == "windows"

    sevenZip :: FilePath -> CreateProcess
    sevenZip cmd = proc cmd ["x", "-y", "-o" ++ targetDir, tempArchive]

    installUnzip :: InstallAdvice
    installUnzip
        | isWindows = InstallAdvice "Please install an extraction tool:\n  Windows: tar should be built-in, or install 7-Zip from https://7-zip.org/"
        | otherwise = InstallAdvice "Please install an extraction tool:\n  Linux: apt install unzip\n  macOS: brew install unzip (usually pre-installed)"

-- | What to tell a reader who has none of the tools an archive needs.
newtype InstallAdvice = InstallAdvice Text

{- | Run each extraction command in turn until one succeeds. A command that
is not there is not installed, and the next is tried in silence. One that
starts and fails, or cannot be run, has a reason, and when no command
succeeds the first such reason is the answer: a full disk or a damaged
archive is not cured by installing another tool, and the tools tried after
the first mostly say the same thing again. The advice to install one stands
only when none was there.
-}
firstExtraction :: Text -> InstallAdvice -> [CreateProcess] -> IO (Either Text ())
firstExtraction kind (InstallAdvice advice) = go Nothing
  where
    go :: Maybe Text -> [CreateProcess] -> IO (Either Text ())
    go said [] = pure . Left $ maybe (kind <> " extraction failed. " <> advice) ((kind <> " extraction failed: ") <>) said
    go said (command : rest) =
        try @IOException (readCreateProcessWithExitCode command "") >>= \case
            Left e
                | isDoesNotExistError e -> go said rest
                | otherwise -> go (said <|> Just (tool command <> " could not be run: " <> T.pack (displayException e))) rest
            Right (ExitSuccess, _, _) -> pure (Right ())
            Right (ExitFailure code, out, err) -> go (said <|> Just (tool command <> " stopped with code " <> T.pack (show code) <> ": " <> T.strip (T.pack (if null err then out else err)))) rest
    tool :: CreateProcess -> Text
    tool command = case cmdspec command of
        RawCommand cmd _ -> T.pack (takeFileName cmd)
        ShellCommand line -> T.pack line

-- | Extract tar.gz/tar.xz archives using system tar command
extractArchive :: ArchiveFormat -> FilePath -> IO (Either Text ())
extractArchive format targetDir = do
    let ext = case format of
            ArchiveGzip -> ".tar.gz"
            ArchiveXz -> ".tar.xz"
            ArchiveZip -> ".tar"
            ArchiveXlsx -> ".tar"
            Archive7z -> ".tar"
            ArchivePlainXML -> ".tar"
            ArchivePlainSpold -> ".tar"
            ArchivePlainJSON -> ".tar"
            ArchivePlainCSV -> ".tar"
            ArchiveUnknown -> ".tar"
    let tempArchive = targetDir </> ".temp" <> ext
    result <- firstExtraction formatName (InstallAdvice "Please install tar.") [proc "tar" ["-xf", tempArchive, "-C", targetDir]]
    _ <- try @SomeException $ removeFile tempArchive
    case result of
        Left err -> return $ Left err
        Right () -> do
            files <- listDirectory targetDir
            let actualFiles = filter (not . isPrefixOf ".temp") files
            if null actualFiles
                then return $ Left $ formatName <> " extraction produced no files."
                else return $ Right ()
  where
    formatName :: Text
    formatName = case format of
        ArchiveGzip -> "tar.gz"
        ArchiveXz -> "tar.xz"
        ArchiveZip -> "archive"
        ArchiveXlsx -> "archive"
        Archive7z -> "archive"
        ArchivePlainXML -> "archive"
        ArchivePlainSpold -> "archive"
        ArchivePlainJSON -> "archive"
        ArchivePlainCSV -> "archive"
        ArchiveUnknown -> "archive"

{- | Find the actual data directory (picks the candidate with the most data files)
Archives often contain multiple folders (e.g., "datasets", "MasterData")
For ILCD: detects directories with a processes/ subdirectory first.
-}
findDataDirectory :: FilePath -> IO FilePath
findDataDirectory dir = do
    -- Check for ILCD format first (recursively find dirs with processes/ subdir)
    ilcdDir <- findILCDRoot dir
    case ilcdDir of
        Just d -> return d
        Nothing -> do
            candidates <- findAllDataDirectories dir
            case candidates of
                [] -> return dir
                [one] -> return one
                many -> pickByFileCount many
  where
    pickByFileCount dirs = do
        counts <- mapM (\d -> (,) d <$> countDataFilesIn d) dirs
        case sortOn (Down . snd) counts of
            (best : _) -> return (fst best)
            [] -> return dir

    -- Recursively find the first directory containing a processes/ subdirectory
    findILCDRoot d = do
        hasProcesses <- doesDirectoryExist (d </> "processes")
        if hasProcesses
            then return (Just d)
            else do
                findFirst =<< subdirectories d

    findFirst [] = return Nothing
    findFirst (d : ds) = do
        r <- findILCDRoot d
        case r of
            Just _ -> return r
            Nothing -> findFirst ds

{- | The directories one directory holds, where the directory of a database or
of a method is looked for. An archive made on macOS mirrors its own folders
under @__MACOSX@, with hidden files only, and the mirror could be the one found.
-}
subdirectories :: FilePath -> IO [FilePath]
subdirectories dir = filterM doesDirectoryExist . map (dir </>) . filter (/= "__MACOSX") =<< listDirectory dir

-- | Find all directories containing recognized data files under a root.
findAllDataDirectories :: FilePath -> IO [FilePath]
findAllDataDirectories = go
  where
    go dir = do
        result <- try @IOException $ do
            hasData <- anyDataFilesIn dir
            childResults <- concat <$> (mapM go =<< subdirectories dir)
            if hasData
                then return (dir : childResults)
                else return childResults
        case result of
            Right paths -> return paths
            -- No directory holds no data. One that cannot be listed may, and the others still count.
            Left err -> [] <$ unless (isDoesNotExistError err) (reportUnread err)

{- | The name a home keeps the mapping of its last relink under.

A home is also the data directory of an upload whose files sit at the root of
its archive, and this file is a CSV that is no part of the database: whatever
looks in a directory for a database's files leaves it out, or the database is
taken for a SimaPro export that holds nothing.
-}
supplierMappingFile :: FilePath
supplierMappingFile = "relink.csv"

-- | What a directory holds that may be a database's files.
sourceEntries :: FilePath -> IO [FilePath]
sourceEntries dir = filter (/= supplierMappingFile) <$> listDirectory dir

-- | Count files with data extensions (.spold, .xml, .csv) in a single directory (non-recursive).
countDataFilesIn :: FilePath -> IO Int
countDataFilesIn dir = do
    fs <- sourceEntries dir
    let exts = map (map toLower . takeExtension) fs
    return $ length $ filter isDataExt exts
  where
    isDataExt e = e == ".spold" || e == ".xml" || e == ".csv"

{- | Check if a directory contains any recognized data files directly.
Uses content-aware checks for XML and CSV to avoid false positives
(e.g. ILCD XML or non-SimaPro CSV files in sibling directories).
-}
anyDataFilesIn :: FilePath -> IO Bool
anyDataFilesIn d = do
    fs <- sourceEntries d
    -- ILCD detection: directory contains a processes/ subdirectory
    hasProcessesDir <- doesDirectoryExist (d </> "processes")
    if hasProcessesDir
        then return True
        else do
            let fullPaths = map (d </>) fs
                extensions = map (map toLower . takeExtension) fs
            if ".spold" `elem` extensions
                then return True
                else do
                    let xmlFiles = [p | p <- fullPaths, map toLower (takeExtension p) == ".xml"]
                    isEcoSpold <- if null xmlFiles then return False else checkForEcoSpold1 xmlFiles
                    if isEcoSpold
                        then return True
                        else do
                            let csvFiles = [p | p <- fullPaths, map toLower (takeExtension p) == ".csv"]
                            if null csvFiles then return False else checkForSimaProCSV csvFiles

{- | Find the best directory containing method files. An openLCA method
package wins, since it is read whole; otherwise the candidate with the most
method files (same pattern as findDataDirectory).
-}
findMethodDirectory :: FilePath -> IO FilePath
findMethodDirectory dir = do
    candidates <- findAllMethodDirectories dir
    packages <- filterM isOlcaMethodPackage candidates
    case candidates of
        _ | (package : _) <- packages -> return package
        [] -> return dir
        [one] -> return one
        many -> do
            counts <- mapM (\d -> (,) d <$> countMethodFilesIn d) many
            case sortOn (Down . snd) counts of
                (best : _) -> return (fst best)
                [] -> return dir

{- | Detect the format of a method collection from its method directory.
Looks at that one directory only (like 'anyMethodFilesIn'), never at the whole
extraction tree: a method package often ships companion spreadsheets that would
otherwise be mistaken for a Brightway Excel inventory.
-}
detectMethodFormat :: FilePath -> IO DatabaseFormat
detectMethodFormat dir = do
    listed <- try @IOException (visibleEntries dir)
    case listed of
        -- An unreadable directory is not a format guess, and must not abort the
        -- caller: discovery walks every uploaded collection in one pass.
        Left err -> do
            -- A copied collection names the file or the archive it reads, which is no folder.
            isFile <- doesFileExist dir
            UnknownFormat <$ unless isFile (reportUnread err)
        Right fs -> do
            let withExt e = [dir </> f | f <- fs, map toLower (takeExtension f) == e]
            firstMatch
                [ (OpenLcaImpactCategory, isOlcaMethodPackage dir)
                , (ILCDProcess, anyM isMethodXml (withExt ".xml"))
                , (OpenLcaImpactCategory, anyM isOlcaJsonFile (withExt ".json"))
                , -- Content-checked, like the two above: a stray spreadsheet
                  -- export next to the method files is not a SimaPro method.
                  (SimaProCSV, checkForSimaProCSV (withExt ".csv"))
                , (ColumnarCSV, anyM isColumnarMethodCSV (withExt ".csv"))
                ]
  where
    -- No fallback guess: an unrecognized directory stays UnknownFormat.
    firstMatch [] = return UnknownFormat
    firstMatch ((fmt, check) : rest) = check >>= \b -> if b then return fmt else firstMatch rest

-- | Find all directories containing ILCD method XML files under a root.
findAllMethodDirectories :: FilePath -> IO [FilePath]
findAllMethodDirectories = go
  where
    go dir = isOlcaMethodPackage dir >>= \package -> if package then return [dir] else scan dir
    scan dir = do
        hasMethod <- anyMethodFilesIn dir
        childResults <- concat <$> (mapM go =<< subdirectories dir)
        if hasMethod then return (dir : childResults) else return childResults

{- | Whether a directory is an openLCA method package: its methods and their
impact categories side by side. Such a directory is one method source, read
whole; its @lcia_categories@ alone would merge every method the package holds.
-}
isOlcaMethodPackage :: FilePath -> IO Bool
isOlcaMethodPackage dir = (&&) <$> doesDirectoryExist (dir </> "lcia_methods") <*> doesDirectoryExist (dir </> "lcia_categories")

-- | Count method files (ILCD XML, CSV, or openLCA JSON-LD) in a single directory (non-recursive).
countMethodFilesIn :: FilePath -> IO Int
countMethodFilesIn dir = do
    fs <- visibleEntries dir
    let xmlFiles = [dir </> f | f <- fs, map toLower (takeExtension f) == ".xml"]
        jsonFiles = [dir </> f | f <- fs, map toLower (takeExtension f) == ".json"]
        csvCount = length [f | f <- fs, map toLower (takeExtension f) == ".csv"]
    xmlCount <- sum <$> mapM (\f -> do b <- isMethodXml f; return $ if b then 1 else 0) xmlFiles
    jsonCount <- sum <$> mapM (\f -> do b <- isOlcaJsonFile f; return $ if b then 1 else 0) jsonFiles
    return $ xmlCount + csvCount + jsonCount

{- | Check if a directory contains method files (ILCD XML, CSV, or openLCA JSON-LD) directly.
Content-aware for XML and JSON: reads the first bytes to confirm the file is
actually a method, avoiding false positives on contacts/, flows/, etc.
-}
anyMethodFilesIn :: FilePath -> IO Bool
anyMethodFilesIn d = do
    fs <- visibleEntries d
    let csvFiles = [f | f <- fs, map toLower (takeExtension f) == ".csv"]
        xmlFiles = [d </> f | f <- fs, map toLower (takeExtension f) == ".xml"]
        jsonFiles = [d </> f | f <- fs, map toLower (takeExtension f) == ".json"]
    if not (null csvFiles)
        then return True
        else do
            hasMethodXml <- case xmlFiles of
                [] -> return False
                (f : _) -> isMethodXml f
            if hasMethodXml
                then return True
                else anyM isOlcaJsonFile jsonFiles

-- | Short-circuiting monadic 'any'.
anyM :: (a -> IO Bool) -> [a] -> IO Bool
anyM _ [] = return False
anyM p (x : xs) = p x >>= \b -> if b then return True else anyM p xs

-- | Check if an XML file is an ILCD LCIA method dataset
isMethodXml :: FilePath -> IO Bool
isMethodXml = fileReads (namesMethod . BS.take 2048)
  where
    namesMethod :: BS.ByteString -> Bool
    namesMethod header = BS.isInfixOf "LCIAMethodDataSet" header || BS.isInfixOf "lciamethods" header

-- | Check if a .json file is an openLCA ImpactCategory document.
isOlcaJsonFile :: FilePath -> IO Bool
isOlcaJsonFile = passes BS.readFile OlcaSchema.isOlcaImpactCategoryJson

{- | Whether a CSV file is a method table: a @substance;compartment@ label row
under its few header rows. Only the head of the file is read, since such a
table runs to tens of megabytes.
-}
isColumnarMethodCSV :: FilePath -> IO Bool
isColumnarMethodCSV = fileReads (any isLabelRow . take 4 . filter (\l -> not (BS.null l || BS8.isPrefixOf "#" l)) . BS8.lines)

-- | Count data files based on format
countDataFiles :: FilePath -> DatabaseFormat -> IO Int
countDataFiles d format = do
    fs <- listDirectoryRecursive d
    return $ length $ filter (isDataFile format) fs
  where
    isDataFile SimaProCSV f = ".csv" `isSuffixOf` map toLower f
    isDataFile EcoSpold1 f = ".xml" `isSuffixOf` map toLower f
    isDataFile EcoSpold2 f = ".spold" `isSuffixOf` map toLower f
    isDataFile ILCDProcess f = ".xml" `isSuffixOf` map toLower f
    isDataFile OpenLcaImpactCategory f = ".json" `isSuffixOf` map toLower f
    isDataFile OpenLcaPackage f = ".json" `isSuffixOf` map toLower f
    isDataFile BrightwayExcel f = ".xlsx" `isSuffixOf` map toLower f
    isDataFile ColumnarCSV f = ".csv" `isSuffixOf` map toLower f
    isDataFile UnknownFormat _ = True

{- | What a directory holds, hidden entries aside: macOS leaves a @._name@
beside each file it copies, with the extension of the file and none of its content.
-}
visibleEntries :: FilePath -> IO [FilePath]
visibleEntries dir = filter ((/= ".") . take 1) <$> listDirectory dir

-- | Recursively list all files in a directory
listDirectoryRecursive :: FilePath -> IO [FilePath]
listDirectoryRecursive d = do
    entries <- listDirectory d
    results <- forM entries $ \entry -> do
        let path = d </> entry
        isDir <- doesDirectoryExist path
        if isDir
            then listDirectoryRecursive path
            else return [path]
    return $ concat results

{- | Detect database format from extracted files or a single file.

The one detector: what a source is announced as and what it is loaded as both
come from here. Datasets and workbooks are found at any depth, since a package
or a zipped folder puts them one level down; EcoSpold 1 and CSV files only at
the top level, which is all the loader reads of them. Each of those two is
recognised by its content, so a lookup table beside EcoSpold 1 datasets, or a
notes file beside a SimaPro export, does not decide the format.
-}
detectDatabaseFormat :: FilePath -> IO DatabaseFormat
detectDatabaseFormat path = do
    isFile <- doesFileExist path
    isDir <- doesDirectoryExist path
    if isFile
        then fileFormat (map toLower (takeExtension path))
        else
            if isDir
                then maybe filesFormat pure =<< firstMatch layoutProbes
                else return UnknownFormat
  where
    fileFormat :: String -> IO DatabaseFormat
    fileFormat ext = case ext of
        ".spold" -> return EcoSpold2
        ".xlsx" -> return BrightwayExcel
        ".xml" -> orUnknown EcoSpold1 (checkForEcoSpold1 [path])
        ".csv" -> orUnknown SimaProCSV (checkForSimaProCSV [path])
        ".json" -> orUnknown OpenLcaImpactCategory (isOlcaJsonFile path)
        _ -> return UnknownFormat

    orUnknown :: DatabaseFormat -> IO Bool -> IO DatabaseFormat
    orUnknown fmt probe = (\b -> if b then fmt else UnknownFormat) <$> probe

    layoutProbes :: [(DatabaseFormat, IO Bool)]
    layoutProbes =
        [ -- An openLCA package has a processes/ folder too; its openlca.json is what tells it from ILCD.
          (OpenLcaPackage, OlcaPackage.isOlcaPackage path)
        , (ILCDProcess, doesDirectoryExist (path </> "processes"))
        ]

    filesFormat :: IO DatabaseFormat
    filesFormat = do
        deep <- filter (/= path </> supplierMappingFile) <$> listDirectoryRecursive path
        top <- map (path </>) <$> sourceEntries path
        let withExt ext = filter ((== ext) . map toLower . takeExtension)
            hasDeep ext = pure (not (null (withExt ext deep)))
        fromMaybe UnknownFormat
            <$> firstMatch
                [ -- .spold beats a CSV or a workbook at the package root: an EcoSpold package may ship either beside its datasets.
                  (EcoSpold2, hasDeep ".spold")
                , (BrightwayExcel, hasDeep ".xlsx")
                , (EcoSpold1, checkForEcoSpold1 top)
                , (SimaProCSV, checkForSimaProCSV top)
                , (OpenLcaImpactCategory, anyM isOlcaJsonFile (withExt ".json" deep))
                ]

    firstMatch :: [(DatabaseFormat, IO Bool)] -> IO (Maybe DatabaseFormat)
    firstMatch [] = return Nothing
    firstMatch ((fmt, probe) : rest) = probe >>= \b -> if b then return (Just fmt) else firstMatch rest

{- | Whether any of the XML files is EcoSpold 1. Any, not the first: the order
a directory lists its files in is not fixed, and a notes file beside the
datasets must not decide the answer.
-}
checkForEcoSpold1 :: [FilePath] -> IO Bool
checkForEcoSpold1 = anyM (fileReads isEcoSpold1) . withSuffix ".xml"
  where
    -- Bytes, as the parser reads them: EcoSpold 1 files are often Latin-1.
    isEcoSpold1 :: BS.ByteString -> Bool
    isEcoSpold1 c = BS.isInfixOf "EcoSpold01" c || BS.isInfixOf "ecoSpold" c

{- | Whether any of the CSV files is a SimaPro export: its first line, past the
blank lines the parser skips too, is a @{...}@ header, or the @Process@ that
opens a process block when the header lines were cut away, which the parser
reads all the same.
Uses ByteString to avoid UTF-8 encoding issues (SimaPro files often use Latin1)
-}
checkForSimaProCSV :: [FilePath] -> IO Bool
checkForSimaProCSV = anyM (fileReads (opensExport . BS8.dropWhile isSpace)) . withSuffix ".csv"
  where
    opensExport :: BS.ByteString -> Bool
    opensExport bytes = "{" `BS.isPrefixOf` bytes || BS8.strip (BS8.takeWhile (/= '\n') bytes) == "Process"

-- | The files whose (lowercased) name ends with the suffix.
withSuffix :: String -> [FilePath] -> [FilePath]
withSuffix suffix = filter ((suffix `isSuffixOf`) . map toLower)

{- | Whether the head of a file passes the test. Only the head: the checks try
every candidate, and a database or a method table runs to tens of megabytes,
while the marker they look for (the root element, the header line) sits at its
start.
-}
fileReads :: (BS.ByteString -> Bool) -> FilePath -> IO Bool
fileReads = passes (\f -> withFile f ReadMode (`BS.hGetSome` 65536))

{- | Whether what is read of a file passes the test. A file that cannot be read
does not, and the log says why: the refusal that follows would only say that
no known format was found.
-}
passes :: (FilePath -> IO BS.ByteString) -> (BS.ByteString -> Bool) -> FilePath -> IO Bool
passes readBytes test f = try @IOException (readBytes f) >>= either unread (pure . test)
  where
    unread :: IOException -> IO Bool
    unread err = do
        -- Candidates are taken by name, and a folder may be called "exports.csv".
        isFolder <- doesDirectoryExist f
        False <$ unless isFolder (reportUnread err)

-- | The error names the file or the directory itself.
reportUnread :: IOException -> IO ()
reportUnread err = Progress.reportProgress Progress.Warning ("Not searched for a database or a method, since it cannot be read: " <> displayException err)

-- | Convert name to URL-safe slug
slugify :: Text -> Text
slugify = T.intercalate "-" . filter (not . T.null) . T.split (not . isValidSlugChar) . T.toLower
  where
    isValidSlugChar c = isAlphaNum c || c == '-' || c == '_'
