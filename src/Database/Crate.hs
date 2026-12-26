{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RecordWildCards #-}

{- | A database exported as a package: the export itself, unchanged, beside an
RO-Crate description of it (<https://w3id.org/ro/crate/1.2>). The description
says what a reader needs before loading it: its licence, and the published
releases it was built on, so a reader's engine can tell whether it holds them.

Only schema.org terms are used, plus the RO-Crate @sha256@ term, declared in the
context itself so a reader does not depend on the published context carrying it.
-}
module Database.Crate (
    CrateInput (..),
    Flat (..),
    Replay (..),
    RenamedFlows (..),
    Changes (..),
    Shipped (..),
    Replays (..),
    FilesRead (..),
    OriginalFiles (..),
    carrying,
    carriedNameRefusal,
    PackageOriginal (..),
    originalFolder,
    journalFile,
    relinkFile,
    MadeFrom (..),
    Identity (..),
    Division (..),
    modelFile,
    traceFile,
    Packaging (..),
    packagingAsked,
    exportName,
    DownloadName (..),
    Shape (..),
    Required (..),
    Dependency (..),
    requiredReleases,
    Payload (..),
    payloadOf,
    Measured (..),
    crateMetadata,
    cratePreview,
    packageExport,
    workMetadata,
    workPreview,
    packageWork,
    workName,
    savePayload,
    saveWork,
    Package (..),
    Opened (..),
    Work (..),
    WorkOrigin (..),
    ReplaysOn (..),
    workCarries,
    underFolder,
    CarriedOriginal (..),
    CarriedFile (..),
    saveCarried,
    openPackage,
    described,
    workDescribed,
) where

import Codec.Archive.Zip.Conduit.Zip (ZipData (..))
import Conduit (ConduitT, MonadIO, MonadThrow, PrimMonad, ZipSink (..), foldlC, iterMC, lift, liftIO, sinkFile, sourceLazy, yield, yieldMany, (.|))
import Control.Exception (try)
import Control.Monad (forM, mfilter, unless, (<=<), (>=>))
import Crypto.Hash (Context, Digest, SHA256, hashFinalize, hashInit, hashUpdate, hashlazy)
import Data.Aeson (FromJSON, Object, Value, object, (.:), (.:?), (.=))
import qualified Data.Aeson as A
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAscii, toLower)
import Data.Either (isRight)
import Data.Indexing (groupInOrder)
import Data.Int (Int64)
import Data.List (find, intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Data.OpenApi (ToSchema)
import Data.Primitive.MutVar (modifyMutVar', newMutVar, readMutVar)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import GHC.Generics (Generic)
import Numeric (showFFloat)
import "zip" Codec.Archive.Zip (EntryDescription, EntrySelector, ZipArchive, ZipException (..), getEntries, getEntry, getEntryName, mkEntrySelector, sourceEntry, withArchive)

import API.JsonOptions (Stripped (..))
import Config (DatabaseConfig (..), SoftwareConfig (..))
import Database.ExportNote (ExportNote (..), ExportReport (..), NoteLevel (..))
import Database.FlowRenaming (renamingFile)
import Database.History (Original (..))
import Database.SystemModel (Traced (..), tracedRule)
import Database.Upload (DatabaseFormat (..), WritableFormat, formatDisplayText, slugify, supplierMappingFile, writableKeyword, writtenAs)
import Method.CSV (joinRow)
import System.Directory (createDirectoryIfMissing, getFileSize)
import System.FilePath (isAbsolute, joinPath, splitDirectories, takeDirectory, (</>))
import qualified System.FilePath.Windows as Windows
import Types (Attribution (..), FileReading, Licence (..), LicenceKeys (..), OwnLicence (..), ProcessRef (..), Release (..), StandardLicence, StandardTerms (..), SystemModel (..), acceptanceAsked, countedDisclosure, licenceFromKeys, licenceUsage, parseFileReading, permissionCode, processRefText, spdxId, standardTerms)
import Zip (Extent, directoryFits, zipStreamed)
import qualified Zip

-- | How an export is handed over: the bytes alone, or packaged with their description.
data Packaging = Plain | RoCrate
    deriving (Show, Eq)

-- | How an export request asks to be handed over: with its metadata unless it says @"metadata": false@.
packagingAsked :: Maybe Bool -> Packaging
packagingAsked metadata = if metadata == Just False then Plain else RoCrate

{- | The databases a package links to: each by its published release, or by
its name when it declares none, so the package says what it was built on as
far as the engine knows it.
-}
requiredReleases :: M.Map Text DatabaseConfig -> [Text] -> [Dependency]
requiredReleases configs = map (\dep -> Dependency dep (required dep))
  where
    required :: Text -> Required
    required dep = case M.lookup dep configs of
        Just config -> maybe (Undeclared (dcDisplayName config)) Declared (dcRelease config)
        Nothing -> Undeclared dep

-- | A database a package links to: its published release, or, when none is declared, its name alone.
data Required
    = Declared !Release
    | Undeclared !Text
    deriving (Eq, Show)

{- | A database a package links to, by its name in the engine that packaged
it, which another Volca finds it by when it holds no database of its release.
-}
data Dependency = Dependency
    { dpName :: !Text
    , dpRequired :: !Required
    }
    deriving (Eq, Show)

{- | What the description of a packaged database says, whichever package it
is: the database's data written for a software ('Flat'), or the journal
another Volca makes it again from ('Replay').
-}
data CrateInput = CrateInput
    { ciName :: !Text
    , ciDescription :: !(Maybe Text)
    , ciPublished :: !Day
    , ciLicence :: !Licence
    , ciRequires :: ![Dependency]
    -- ^ The databases its exchanges link to, in the order its suppliers are looked for in them
    , ciChanges :: !(Maybe Changes)
    -- ^ What was changed, for a database whose data differ from its original
    }

-- | A package holding the database's data written in a format, for a software to read.
data Flat = Flat
    { flFormat :: !DatabaseFormat
    , flMadeFrom :: !MadeFrom
    , flRenamedAfter :: !(Maybe RenamedFlows)
    -- ^ The target its elementary flows were renamed after, for an export that renamed them
    , flNotes :: ![ExportNote]
    -- ^ Every note the export made, each with every item it names
    , flSoftware :: !(Maybe Text)
    -- ^ The software the export was written for, by its display name
    }

{- | A package for another Volca to make the database again, with its history:
its journal, and the relink mapping it was loaded with, as the engine keeps
it. No data written in a format: the journal is the database.
-}
data Replay = Replay
    { rpJournal :: !Shipped
    , rpRelink :: !(Maybe BL.ByteString)
    , rpScenariosLeft :: !Bool
    -- ^ Whether the database holds saved scenarios, which the package does not carry
    }

{- | The files of the original a journal replays on, as a work package carries
them for an engine that holds no database of the original's release: each as
it lies under the folder it is named from, never written again, since the
journal names the original's processes by their ids. With them, what makes a
database of them again.
-}
data OriginalFiles = OriginalFiles
    { ogRoot :: !FilePath
    -- ^ On this disk
    , ogFiles :: ![FilePath]
    -- ^ Under the root, in the order they are packaged
    , ogDataPath :: !FilePath
    -- ^ Under the root, what the original reads: a file, a folder, or @.@ for the root itself
    , ogDisplayName :: !Text
    , ogReading :: !Text
    -- ^ How the original itself divides its multi-output processes, which a copy may not
    }

{- | The original a database's work package replays on, as its status says it:
by its name and the name it is shown by, and why its files cannot travel in
the package, when they cannot.
-}
data PackageOriginal = PackageOriginal
    { poName :: !Text
    , poDisplayName :: !Text
    , poRefusal :: !(Maybe Text)
    }
    deriving (Show, Eq, Generic)
    deriving (A.ToJSON, FromJSON, ToSchema) via (Stripped PackageOriginal)

-- | The folder of a work package holding its original's files.
originalFolder :: FilePath
originalFolder = "original"

-- | A path under the original's folder as a package names it: parted by @/@ on every system, as a zip's entries are.
inOriginalFolder :: FilePath -> FilePath
inOriginalFolder = intercalate "/" . (originalFolder :) . splitDirectories

-- | The target an export named its elementary flows after, and the report on every flow.
data RenamedFlows = RenamedFlows
    { rfTarget :: !Text
    , rfReport :: !Text
    }

{- | What a database was made from, named by digest so a reader can tell two
deliveries of it apart: its own files, or a parent and the model dividing it.
-}
data MadeFrom
    = ReadFrom !Identity
    | DividedFrom !Division

{- | A database read from files, by SHA-256 digest: the files, the patches its
configuration applies to them, and its journal of changes, with the reading
of their shares. A digest left out is a part the database does not have.
-}
data Identity = Identity
    { idFiles :: !Text
    , idPatches :: !(Maybe Text)
    , idJournal :: !(Maybe Text)
    , idReading :: !Text
    }

{- | A child, made from its parent by a system model. The parent's package
carries the same identity, and its changes.
-}
data Division = Division
    { dvParent :: !Text
    , dvParentIdentity :: !Identity
    , dvJournal :: !(Maybe Text)
    -- ^ The child's own journal of changes, made after the division
    , dvModel :: !SystemModel
    , dvEngine :: !Text
    , dvMade :: !(Maybe UTCTime)
    , dvTrace :: ![Traced]
    }

{- | What a modified database's package says of its changes: the report listing
each with its reason, and the original it was made from, which the package
cites; none for a database written from an empty one. The original is not a
release the package requires: the export holds every activity it needs.
-}
data Changes = Changes
    { chReport :: !Text
    , chOriginal :: !(Maybe Original)
    }

{- | A database's journal of changes as its package ships it: the lines as
the engine wrote them, the engine that exported them, and what they replay
on. Another engine makes the database again from them, where it holds what
they replay on.
-}
data Shipped = Shipped
    { shLines :: !BL.ByteString
    -- ^ As written, a line cut short by a crash included: the arrival drops it as this engine does
    , shEngine :: !Text
    , shReplays :: !Replays
    }

{- | What a journal replays on: nothing, for a database its journal wrote
whole; the files the database was uploaded with, which are its own and which
the package always carries; or the files of the original it is a copy of.
-}
data Replays
    = OnNothing
    | OnItsFiles !OriginalFiles
    | OnOriginal !FilesRead

{- | The original's files as a journal replays on them: the original, by its
name in the engine that exported it, its release when it declares one, how its multi-output processes are
divided, which the arrival must read them under, and the digest of the patches
the departure applied to them, when it applied any: said for the arrival to
know, which applies its own.
-}
data FilesRead = FilesRead
    { frOriginal :: !Text
    , frRelease :: !(Maybe Release)
    , frReading :: !Text
    , frPatches :: !(Maybe Text)
    , frCarried :: !(Maybe OriginalFiles)
    -- ^ Those files, when the package carries them
    }

-- | The package carrying the original's files, refused for a journal that replays on none, and as it is for one that carries its own.
carrying :: OriginalFiles -> Replay -> Either Text Replay
carrying files replay = case shReplays (rpJournal replay) of
    OnOriginal read' -> Right replay{rpJournal = (rpJournal replay){shReplays = OnOriginal read'{frCarried = Just files}}}
    OnItsFiles _ -> Right replay
    OnNothing -> Left "Its history replays on no original: its package already holds all it replays on."

-- | The files a package carries for its journal to replay on, if it carries them.
carriedOf :: Replay -> Maybe OriginalFiles
carriedOf replay = case shReplays (rpJournal replay) of
    OnOriginal read' -> frCarried read'
    OnItsFiles files -> Just files
    OnNothing -> Nothing

{- | Why these files of an original cannot travel in a package, if they cannot:
a name a zip entry cannot take, or two names a zip takes for one, since its
names are compared without case.
-}
carriedNameRefusal :: [FilePath] -> Maybe Text
carriedNameRefusal files = case ([f | f <- files, isNothing (mkEntrySelector (inOriginalFolder f))], repeatedIgnoringCase) of
    (bad : _, _) -> Just (T.pack bad <> " is a name no zip entry can take (it holds one of : ? * | < > \", or a name Windows reserves): rename it, then package again.")
    ([], twice : _) -> Just (T.pack twice <> " is there twice, its letters in another case, which a zip takes for one file: keep one, then package again.")
    ([], []) -> Nothing
  where
    repeatedIgnoringCase :: [FilePath]
    repeatedIgnoringCase = [f | (f, n) <- M.toList (M.fromListWith (+) [(map toLower f, 1 :: Int) | f <- files]), n > 1]

metadataFile :: FilePath
metadataFile = "ro-crate-metadata.json"

-- | The files a package may carry beside its export, which the export's own name must not take.
reservedFiles :: [FilePath]
reservedFiles = [metadataFile, previewFile, reportFile, changesFile, licenceFile, journalFile, relinkFile, modelFile, traceFile, renamingFile]

-- | The relink mapping a work package carries, under the name the engine keeps it by.
relinkFile :: FilePath
relinkFile = supplierMappingFile

previewFile, reportFile, changesFile, licenceFile, journalFile, modelFile, traceFile :: FilePath
previewFile = "ro-crate-preview.html"
reportFile = "EXPORT-REPORT.json"
changesFile = "CHANGES.md"
licenceFile = "LICENCE.txt"
journalFile = "journal.jsonl"
modelFile = "system-model.toml"
traceFile = "allocation.csv"

{- | The table tracing a child's processes back to the parent's blocks, one row
each, as RFC 4180 CSV.
-}
traceCsv :: [Traced] -> Text
traceCsv rows = T.concat (map line (header : map cells rows))
  where
    header :: [Text]
    header = ["process_id", "parent_process_id", "activity", "product", "share_percent", "rule"]

    cells :: Traced -> [Text]
    cells t@Traced{..} =
        [processRefText (uncurry ProcessRef trProcess), processRefText (uncurry ProcessRef trParent), trActivity, trProduct, maybe "" (\s -> T.pack (showFFloat Nothing s "")) trShare, tracedRule t]

    line :: [Text] -> Text
    line fields = joinRow ',' fields <> "\r\n"

-- | The licence in plain words, for a reader who opens no JSON.
licenceText :: Licence -> Maybe Text
licenceText = \case
    LicenceUnstated -> Nothing
    LicenceStandard l -> Just (stName (standardTerms l) <> "\n" <> spdxUrl l <> "\n")
    LicenceOwn own -> Just (ownText own)

-- | The files beside the export and its description, each with its content.
companions :: CrateInput -> Flat -> [(FilePath, BL.ByteString)]
companions input flat = (reportFile, report) : changesFiles input <> made <> [(renamingFile, utf8 (rfReport renamed)) | Just renamed <- [flRenamedAfter flat]]
  where
    -- Every note, every item: the answer's headers keep only what fits in them.
    report = encodePretty (ExportReport (flNotes flat) 0)
    made = case flMadeFrom flat of
        ReadFrom _ -> []
        -- The model as its author wrote it, comments and all, never written again from what was read.
        DividedFrom division -> [(modelFile, utf8 (smText (dvModel division))), (traceFile, utf8 (traceCsv (dvTrace division)))]

-- | The report of a modified database's changes, and its licence in plain words; nothing for an unchanged one.
changesFiles :: CrateInput -> [(FilePath, BL.ByteString)]
changesFiles input = case ciChanges input of
    -- An unchanged database's package keeps the one file engines already read.
    Nothing -> []
    Just changes -> (changesFile, utf8 (chReport changes)) : [(licenceFile, utf8 text) | Just text <- [licenceText (ciLicence input)]]

-- | The files of a work package, each with its content: the journal is the database.
workFiles :: CrateInput -> Replay -> [(FilePath, BL.ByteString)]
workFiles input replay = (journalFile, shLines (rpJournal replay)) : changesFiles input <> [(relinkFile, csv) | Just csv <- [rpRelink replay]]

utf8 :: Text -> BL.ByteString
utf8 = BL.fromStrict . T.encodeUtf8

-- | Where the export sits in the package, and what kind of file it is.
data Payload = Payload
    { payloadFile :: !FilePath
    , payloadMediaType :: !Text
    }

{- | The export's place in the package: at its root, where a reader sees it at
once, named after the database in plain letters and digits, which every
reader takes, with the extension and media type of what the format writes. A
database named like a file the package carries beside it takes @-data@, so the
two stay apart, whatever case the file system tells apart; so does one named
like a device Windows reserves (@aux@, @con@, @com1@...), a name zip readers
refuse as a file's.
-}
payloadOf :: Text -> DatabaseFormat -> Payload
payloadOf name format = Payload{payloadFile = if map toLower named `elem` map (map toLower) reservedFiles || not (Windows.isValid named) then stem <> "-data" <> extension else named, payloadMediaType = mediaType}
  where
    stem :: FilePath
    stem = T.unpack (fromMaybe "database" (fileSafe name))

    named :: FilePath
    named = stem <> extension

    (extension, mediaType) = fileKind format

{- | What a download is named after: the database, the day, the format and
the software it is for, and whether it is the export's own file or a zip.
-}
data DownloadName = DownloadName
    { dnDatabase :: !Text
    , dnDay :: !Day
    , dnFormat :: !WritableFormat
    , dnSoftware :: !(Maybe SoftwareConfig)
    , dnShape :: !Shape
    }

-- | Whether a download is the export's own file, or a zip holding it beside the files that describe it.
data Shape = FileAlone | Zipped
    deriving (Eq, Show)

{- | The name a download is saved under: @mydb.2026-12-01.csv@ for the file
alone, @mydb.2026-12-01.brightway.zip@ for a zip for a software's first
format, @mydb.2026-12-01.brightway.simapro.zip@ for another of its formats,
@mydb.2026-12-01.ecospold2.zip@ for no software. Plain letters and digits
only, so that the name crosses every file system and header unchanged.
-}
exportName :: DownloadName -> FilePath
exportName dn = T.unpack $ case dnShape dn of
    FileAlone -> stem <> T.pack (fst (fileKind (writtenAs (dnFormat dn))))
    Zipped -> stem <> foldMap ("." <>) (fileSafe . swName =<< dnSoftware dn) <> keyword <> ".zip"
  where
    stem :: Text
    stem = fromMaybe "database" (fileSafe (dnDatabase dn)) <> "." <> T.pack (iso8601Show (dnDay dn))

    keyword :: Text
    keyword = case dnSoftware dn of
        Just sw | NE.head (swFormats sw) == dnFormat dn -> ""
        _ -> "." <> writableKeyword (dnFormat dn)

-- | The name a work package is saved under: @mydb.2026-12-01.volca.zip@.
workName :: Text -> Day -> FilePath
workName database day = T.unpack (fromMaybe "database" (fileSafe database) <> "." <> T.pack (iso8601Show day) <> ".volca.zip")

-- | A name's plain letters and digits, lowered, every other run a dash; nothing when none is left.
fileSafe :: Text -> Maybe Text
fileSafe = mfilter (not . T.null) . Just . slugify . T.map (\c -> if isAscii c then c else ' ')

-- | The extension and media type of the file a format writes.
fileKind :: DatabaseFormat -> (FilePath, Text)
fileKind = \case
    EcoSpold2 -> (".zip", "application/zip")
    ILCDProcess -> (".zip", "application/zip")
    EcoSpold1 -> (".xml", "application/xml")
    SimaProCSV -> (".csv", "text/csv")
    BrightwayExcel -> (".xlsx", "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
    OpenLcaImpactCategory -> (".json", "application/ld+json")
    ColumnarCSV -> (".csv", "text/csv")
    OpenLcaPackage -> (".zip", "application/zip")
    UnknownFormat -> ("", "application/octet-stream")

{- | The page a person opens first in a package (@ro-crate-preview.html@):
the file to import and for which software, the licence, the databases it
links to, and every note of the export, most serious first. Static HTML, no
script, everything the data says escaped.
-}
cratePreview :: Text -> CrateInput -> Flat -> Text
cratePreview name input flat =
    previewPage input Page{pgIntro = intro, pgNotes = concatMap level [minBound .. maxBound], pgBeside = beside}
  where
    beside :: [Text]
    beside =
        ["<li><code>" <> T.pack reportFile <> "</code>: these notes, for a program to read.</li>"]
            <> ["<li><code>" <> T.pack renamingFile <> "</code>: the name each elementary flow had and the one it now has.</li>" | Just _ <- [flRenamedAfter flat]]
            <> changesLine input

    intro :: Text
    intro = "<p>Import <code>" <> escaped (T.pack (payloadFile (payloadOf name (flFormat flat)))) <> "</code>: " <> escaped (formatDisplayText (flFormat flat)) <> ", written " <> maybe "for no software in particular" (("for " <>) . escaped) (flSoftware flat) <> ".</p>"

    level :: NoteLevel -> [Text]
    level l = case [note | note <- flNotes flat, enLevel note == l] of
        [] -> []
        notes -> ("<h2>" <> heading l <> "</h2>") : htmlList (map noteLine notes) ""

    heading :: NoteLevel -> Text
    heading = \case
        Refused -> "A reader that checks the format may refuse the file"
        Unlinked -> "Flows the software will not link"
        Changed -> "What the file says less or differently than the source"

    noteLine :: ExportNote -> Text
    noteLine note = escaped (enSentence note) <> T.concat (htmlList (map escaped (enItems note)) "")

{- | The page a person opens first in a work package: what it is for, and how
another Volca makes the database again from it.
-}
workPreview :: CrateInput -> Replay -> Text
workPreview input replay =
    previewPage input Page{pgIntro = intro, pgNotes = [], pgBeside = beside}
  where
    beside :: [Text]
    beside =
        ["<li><code>" <> T.pack journalFile <> "</code>: " <> (if edited then "every change, as Volca replays them" else "empty, since nothing was changed") <> ".</li>"]
            <> changesLine input
            <> ["<li><code>" <> T.pack relinkFile <> "</code>: the suppliers the database is relinked to, after its changes.</li>" | Just _ <- [rpRelink replay]]
            <> ["<li><code>" <> T.pack originalFolder <> "/</code>: " <> files <> ", as they were read.</li>" | Just files <- [carriedFilesSaid]]
            <> ["<li>Its saved scenarios are not in it.</li>" | rpScenariosLeft replay]

    intro :: Text
    intro = "<p>A work package: import it in Volca, and Volca makes the database again" <> (if edited then " with its history, " else ", ") <> replaysOn <> ". It holds no data written for another software: export the database for that software instead.</p>"

    edited :: Bool
    edited = not (BL.null (shLines (rpJournal replay)))

    carriedFilesSaid :: Maybe Text
    carriedFilesSaid = case shReplays (rpJournal replay) of
        OnNothing -> Nothing
        OnItsFiles _ -> Just "the files it was uploaded with"
        OnOriginal read' -> (\files -> "the files of " <> escaped (ogDisplayName files) <> ", which its history replays on") <$> frCarried read'

    replaysOn :: Text
    replaysOn = case shReplays (rpJournal replay) of
        OnNothing -> "from an empty database"
        OnItsFiles _ -> "on the files it was uploaded with, which it carries"
        OnOriginal files
            | Just _ <- frCarried files -> "on the files of " <> escaped (frOriginal files) <> ", which it carries, unless the importing Volca holds the same release"
            | otherwise -> "on the files of " <> escaped (frOriginal files) <> ", which the importing Volca must hold"

-- | The line saying what a package's changes report lists, for a modified database.
changesLine :: CrateInput -> [Text]
changesLine input = ["<li><code>" <> T.pack changesFile <> "</code>: every change made" <> foldMap (const " to the original") (chOriginal changes) <> ", and its reason.</li>" | Just changes <- [ciChanges input]]

-- | What a package's first page says of it: what it holds, the notes of its export, and the lines of what lies beside it.
data Page = Page
    { pgIntro :: !Text
    , pgNotes :: ![Text]
    , pgBeside :: ![Text]
    }

-- | A package's first page: its name, what it holds, its licence, the databases it links to, and what lies beside it.
previewPage :: CrateInput -> Page -> Text
previewPage input page =
    T.unlines $
        [ "<!doctype html>"
        , "<html lang=\"en\">"
        , "<head><meta charset=\"utf-8\"><title>" <> escaped (ciName input) <> "</title></head>"
        , "<body>"
        , "<h1>" <> escaped (ciName input) <> "</h1>"
        , pgIntro page
        , "<h2>Licence</h2>"
        , "<p>" <> licenceLine (ciLicence input) <> "</p>"
        , "<h2>Databases it links to</h2>"
        ]
            <> htmlList (map (requiredLine . dpRequired) (ciRequires input)) "It links to no other database."
            <> pgNotes page
            <> ["<h2>Beside it</h2>", "<ul>"]
            <> pgBeside page
            <> ["</ul>", "</body>", "</html>"]
  where
    licenceLine :: Licence -> Text
    licenceLine = \case
        LicenceUnstated -> "No licence is stated."
        LicenceStandard l -> escaped (spdxId l)
        LicenceOwn own -> "Its own licence: " <> escaped (ownText own)

    requiredLine :: Required -> Text
    requiredLine = \case
        Declared release -> escaped (releaseName release <> " " <> releaseVersion release <> foldMap (\model -> " (" <> model <> ")") (releaseSystemModel release))
        Undeclared other -> escaped other <> ": its release is not declared"

htmlList :: [Text] -> Text -> [Text]
htmlList [] none = ["<p>" <> none <> "</p>" | not (T.null none)]
htmlList items _ = ["<ul>"] <> map (\item -> "<li>" <> item <> "</li>") items <> ["</ul>"]

escaped :: Text -> Text
escaped = T.concatMap $ \case
    '&' -> "&amp;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    '"' -> "&quot;"
    c -> T.singleton c

-- | What a package's description says of its export: its size in bytes and its SHA-256 digest.
data Measured = Measured
    { msSize :: !Int64
    , msDigest :: !Text
    }

-- | The size and digest of what has passed of an export, so far.
data Measuring = Measuring !(Context SHA256) !Int64

{- | The package, written as it is sent: the export at its 'payloadOf' place,
the files that go beside it, then the description of it. The export's size and
digest are taken while it passes, so the export is never held whole in memory;
the description, which gives them, comes last. The extent says what is known of
the export's size before it passes, which decides its zip header.
-}
packageExport :: (MonadThrow m, PrimMonad m) => Text -> CrateInput -> Flat -> Extent -> BL.ByteString -> ConduitT () BS.ByteString m ()
packageExport name input flat extent payload = zipStreamed (ciPublished input) extent $ do
    measuring <- lift (newMutVar (Measuring hashInit 0))
    yield (payloadFile (payloadOf name (flFormat flat)), ZipDataSource (sourceLazy payload .| iterMC (modifyMutVar' measuring . step)))
    yieldMany [(file, ZipDataByteString bytes) | (file, bytes) <- companions input flat <> [(previewFile, utf8 (cratePreview name input flat))]]
    Measuring context size <- lift (readMutVar measuring)
    yield (metadataFile, ZipDataByteString (encodePretty (crateMetadata name input flat (Measured size (T.pack (show (hashFinalize context)))))))
  where
    step :: BS.ByteString -> Measuring -> Measuring
    step chunk (Measuring context size) = Measuring (hashUpdate context chunk) (size + fromIntegral (BS.length chunk))

{- | A work package, for another Volca to make the database again with its
history: its journal, its changes report, its relink mapping and a first page,
each small and known before the zip is; then the original's files when it
carries them, read from disk as they pass, each measured on its way; then the
description of them all, which gives those measures.
-}
packageWork :: (MonadIO m, MonadThrow m, PrimMonad m) => CrateInput -> Replay -> ConduitT () BS.ByteString m ()
packageWork input replay = do
    sizes <- liftIO (traverse (getFileSize . fst) carried)
    zipStreamed (ciPublished input) (Zip.Measured (sum (map (BL.length . snd) files) + sum (map fromIntegral sizes))) $ do
        yieldMany [(file, ZipDataByteString bytes) | (file, bytes) <- files]
        measured <- forM carried $ \(onDisk, inPackage) -> do
            measuring <- lift (newMutVar (Measuring hashInit 0))
            bytes <- liftIO (BL.readFile onDisk)
            yield (inPackage, ZipDataSource (sourceLazy bytes .| iterMC (modifyMutVar' measuring . step)))
            Measuring context size <- lift (readMutVar measuring)
            pure (inPackage, Measured size (T.pack (show (hashFinalize context))))
        yield (metadataFile, ZipDataByteString (encodePretty (workMetadata input replay measured)))
  where
    files :: [(FilePath, BL.ByteString)]
    files = workFiles input replay <> [(previewFile, utf8 (workPreview input replay))]

    -- Each carried file where it lies on this disk, and where it lies in the package.
    carried :: [(FilePath, FilePath)]
    carried = [(ogRoot original </> file, inOriginalFolder file) | original <- maybeToList (carriedOf replay), file <- ogFiles original]

    step :: BS.ByteString -> Measuring -> Measuring
    step chunk (Measuring context size) = Measuring (hashUpdate context chunk) (size + fromIntegral (BS.length chunk))

{- | The @ro-crate-metadata.json@ describing a packaged export. The graph is
flat, as RO-Crate requires: every property value that is an object is an
entity of its own, referenced by its @\@id@.
-}
crateMetadata :: Text -> CrateInput -> Flat -> Measured -> Value
crateMetadata name input flat measured =
    crate (root : file : map companion (companions input flat) <> describedEntities input <> citedOriginal input <> madeFromEntities)
  where
    Payload{payloadFile = path, payloadMediaType = mediaType} = payloadOf name (flFormat flat)

    root :: Value
    root =
        object $
            rootFields input (foldMap renamedSentence (flRenamedAfter flat))
                <> [ "hasPart" .= refs (T.pack path : map (T.pack . fst) (companions input flat))
                   , "mainEntity" .= ref (T.pack path)
                   ]
                <> case flMadeFrom flat of
                    ReadFrom identity -> ["additionalProperty" .= refs (fst (identityProperties "#" identity))]
                    DividedFrom division ->
                        ["conformsTo" .= ref processRunCrate, "mentions" .= ref divisionId]
                            <> ["additionalProperty" .= ref ownJournalId | Just _ <- [dvJournal division]]

    madeFromEntities :: [Value]
    madeFromEntities = case flMadeFrom flat of
        ReadFrom identity -> snd (identityProperties "#" identity)
        DividedFrom division -> divisionEntities path division <> [property ownJournalId "journal sha256" (A.String digest) | Just digest <- [dvJournal division]]

    ownJournalId :: Text
    ownJournalId = "#journal-sha256"

    file :: Value
    file =
        object
            [ "@id" .= path
            , "@type" .= ("File" :: Text)
            , "name" .= (ciName input <> ", " <> formatDisplayText (flFormat flat))
            , "description" .= ("The " <> formatDisplayText (flFormat flat) <> " export of " <> ciName input <> "." :: Text)
            , "encodingFormat" .= mediaType
            , "contentSize" .= show (msSize measured)
            , "sha256" .= msDigest measured
            ]

    companion :: (FilePath, BL.ByteString) -> Value
    companion (companionPath, bytes) =
        fileEntity (companionPath, bytes) $
            ["about" .= ref (T.pack path) | companionPath == reportFile]
                <> ["description" .= ("Every note the export made, each with every item it names, by level." :: Text) | companionPath == reportFile]
                <> ["description" .= traceDescription | companionPath == traceFile]
                <> ["description" .= renamingDescription renamed | companionPath == renamingFile, Just renamed <- [flRenamedAfter flat]]

    renamedSentence :: RenamedFlows -> Text
    renamedSentence renamed = " Its emissions and resources are named after " <> rfTarget renamed <> "."

    renamingDescription :: RenamedFlows -> Text
    renamingDescription renamed =
        "Each emission and resource of the export, with the flow of " <> rfTarget renamed <> " it was renamed after, or why it kept its own name."

    traceDescription :: Text
    traceDescription =
        "Each process of this child that comes from a block of its parent, with its share and the rule that gave it, and each share below 100 the source declared on a process of one product. Any other process is the parent's as it stands. A block left whole is listed once, under its reference product."

{- | The @ro-crate-metadata.json@ of a work package. Its root names no main
entity: there is no file of data to read, and an engine that knows only
packages of data refuses it rather than take the journal for one.
-}
workMetadata :: CrateInput -> Replay -> [(FilePath, Measured)] -> Value
workMetadata input replay measured =
    crate
        ( root
            : map file (workFiles input replay)
                <> map carriedEntity measured
                <> describedEntities input
                <> replayedEntities
                <> [engineEntity (shEngine journal), property workMarker "replays on" (A.String marker)]
        )
  where
    -- What its journal replays on, for the arrival to know; an original the changes report cites stays cited beside the database's own files.
    replayedEntities :: [Value]
    replayedEntities = case shReplays journal of
        OnNothing -> citedOriginal input
        OnItsFiles files -> citedOriginal input <> ownFilesEntities (carriedFacts files)
        OnOriginal files ->
            originalEntities (Just files) (carriedFacts <$> frCarried files) (fromMaybe (Original (frOriginal files) (frRelease files)) (originalOfInput input))

    marker :: Text
    marker = case shReplays journal of
        OnNothing -> "nothing"
        OnItsFiles _ -> ownFilesMark
        OnOriginal _ -> "original"

    carriedEntity :: (FilePath, Measured) -> Value
    carriedEntity (path, Measured{..}) =
        object ["@id" .= path, "@type" .= ("File" :: Text), "contentSize" .= show msSize, "sha256" .= msDigest]

    carriedFacts :: OriginalFiles -> CarriedFacts
    carriedFacts original = CarriedFacts original (map (T.pack . fst) measured)

    journal :: Shipped
    journal = rpJournal replay

    root :: Value
    root =
        object $
            rootFields input (if rpScenariosLeft replay then " Its saved scenarios are not in it." else "")
                <> [ "hasPart" .= refs (map (T.pack . fst) (workFiles input replay) <> map (T.pack . fst) measured)
                   , "additionalProperty" .= ref workMarker
                   ]

    file :: (FilePath, BL.ByteString) -> Value
    file entry@(path, _) = fileEntity entry (said path)

    said :: FilePath -> [(A.Key, Value)]
    said path
        | path == journalFile =
            [ "description" .= ("The journal of changes this database is made of, one line per change, as Volca writes it. Replayed on " <> replayedOn <> ", then relinked by " <> T.pack relinkFile <> " when the package holds one, it makes the database again, with its history." :: Text)
            , "creator" .= ref engineId
            ]
                <> ["isBasedOn" .= ref files | Just files <- [replayedId]]
        | path == relinkFile = ["description" .= ("The relink mapping the database is loaded with: the supplier each row links to, applied after the journal." :: Text)]
        | otherwise = []

    replayedId :: Maybe Text
    replayedId = case shReplays journal of
        OnNothing -> Nothing
        OnItsFiles _ -> Just ownFilesId
        OnOriginal _ -> Just originalId

    replayedOn :: Text
    replayedOn = case shReplays journal of
        OnNothing -> "an empty database, its dependencies loaded"
        OnItsFiles _ -> "the files it was uploaded with, under " <> T.pack originalFolder <> "/, read as they say, its dependencies loaded"
        OnOriginal _ -> "the files of the original, read as the original says, its dependencies loaded"

-- | A description's frame: its context, its own descriptor, then the graph.
crate :: [Value] -> Value
crate graph =
    object
        [ "@context" .= [A.String "https://w3id.org/ro/crate/1.2/context", object ["sha256" .= ("https://w3id.org/ro/terms#sha256" :: Text)]]
        , "@graph" .= (descriptor : graph)
        ]
  where
    descriptor :: Value
    descriptor =
        object
            [ "@id" .= ("ro-crate-metadata.json" :: Text)
            , "@type" .= ("CreativeWork" :: Text)
            , "conformsTo" .= ref "https://w3id.org/ro/crate/1.2"
            , "about" .= ref "./"
            ]

{- | What every package's root says of the database: its name and what it is,
the day it was packaged, the releases it was built on, the original it
modifies and its licence. The sentence goes at the end of its description.
-}
rootFields :: CrateInput -> Text -> [(A.Key, Value)]
rootFields input sentence =
    [ "@id" .= ("./" :: Text)
    , "@type" .= ("Dataset" :: Text)
    , "name" .= ciName input
    , "description" .= (maybe plainDescription (\changes -> modified changes <> foldMap (" " <>) (ciDescription input)) (ciChanges input) <> sentence)
    , "datePublished" .= iso8601Show (ciPublished input)
    ]
        <> ["isBasedOn" .= refs (map releaseId [0 .. length (ciRequires input) - 1]) | not (null (ciRequires input))]
        <> ["citation" .= ref originalId | Just _ <- [originalOfInput input]]
        <> maybe [] (\l -> ["license" .= ref l]) (licenceId (ciLicence input))
  where
    plainDescription :: Text
    plainDescription = fromMaybe (ciName input <> ", packaged with the licence it is published under and the releases it was built on.") (ciDescription input)

    modified :: Changes -> Text
    modified changes =
        ciName input
            <> maybe ", written in Volca from an empty database. " modifiedFrom (chOriginal changes)
            <> T.pack changesFile
            <> " lists every change and its reason."

    modifiedFrom :: Original -> Text
    modifiedFrom from =
        ", modified from "
            <> originalName from
            <> foldMap ((" " <>) . releaseVersion) (originalRelease from)
            <> ". Modified data; not endorsed by the publisher of the original. "

-- | The entities every package's root refers to: its licence and the releases it was built on.
describedEntities :: CrateInput -> [Value]
describedEntities input =
    licenceEntities (ciName input) (ciLicence input)
        <> concat (zipWith releaseEntities [0 ..] (ciRequires input))

-- | The original a modified database's root cites, for a package whose journal does not replay on it.
citedOriginal :: CrateInput -> [Value]
citedOriginal input = foldMap (originalEntities Nothing Nothing) (originalOfInput input)

-- | What a work package says of the files it carries for its journal to replay on: the files, by their place in the package, and what makes a database of them again.
data CarriedFacts = CarriedFacts !OriginalFiles ![Text]

-- | The original modified data came from, which the package cites: none for a database written from an empty one.
originalOfInput :: CrateInput -> Maybe Original
originalOfInput input = chOriginal =<< ciChanges input

-- | A file of a package, by its size and digest, with what else is said of it.
fileEntity :: (FilePath, BL.ByteString) -> [(A.Key, Value)] -> Value
fileEntity (path, bytes) said =
    object $
        [ "@id" .= path
        , "@type" .= ("File" :: Text)
        , "encodingFormat" .= mediaTypeOf path
        , "contentSize" .= show (BL.length bytes)
        , "sha256" .= digestOf bytes
        ]
            <> said
  where
    mediaTypeOf :: FilePath -> Text
    mediaTypeOf file
        | file == reportFile = "application/json"
        | file == changesFile = "text/markdown"
        | file == modelFile = "application/toml"
        | file `elem` [traceFile, renamingFile, relinkFile] = "text/csv"
        | file == journalFile = "application/jsonl"
        | otherwise = "text/plain"

originalId :: Text
originalId = "#original"

-- | The files a work package's database was uploaded with, when its journal replays on them.
ownFilesId :: Text
ownFilesId = "#files"

{- | What the marker says of a journal that replays on the files its database
was uploaded with. Never @original@: an engine that does not know the value
refuses the package, where it would otherwise make an original no one asked for.
-}
ownFilesMark :: Text
ownFilesMark = "its own files"

-- | The property that marks a work package: what its journal replays on.
workMarker :: Text
workMarker = "#journal-replays-on"

{- | The original a modified database was made from, as its package cites it.
When a work package's journal replays on it, the original also gives its name
in the engine that exported it, its system model, how its multi-output
processes are divided, which the arrival reads its files under, and the digest
of the patches the departure applied, for the arrival to know. When the
package carries the original's files, the original names them, with the file
or folder it reads among them, its name as shown, its format and how it divides
its own multi-output processes.
-}
originalEntities :: Maybe FilesRead -> Maybe CarriedFacts -> Original -> [Value]
originalEntities filesRead carried original =
    object
        ( ["@id" .= originalId, "@type" .= ("Dataset" :: Text), "name" .= maybe (originalName original) releaseName (originalRelease original)]
            <> ["version" .= releaseVersion release | Just release <- [originalRelease original]]
            <> ["identifier" .= frOriginal files | Just files <- [filesRead]]
            <> ["hasPart" .= refs paths | Just (CarriedFacts _ paths) <- [carried]]
            <> ["additionalProperty" .= refs (map fst read') | not (null read')]
        )
        : [property propertyId name (A.String value) | (propertyId, (name, value)) <- read']
  where
    read' :: [(Text, (Text, Text))]
    read' = case filesRead of
        Nothing -> []
        Just files ->
            [(originalId <> "-system-model", ("system model", model)) | Just model <- [releaseSystemModel =<< originalRelease original]]
                <> [(originalId <> "-reading", ("reading", frReading files))]
                <> [(originalId <> "-patches-sha256", ("patches sha256", digest)) | Just digest <- [frPatches files]]
                <> foldMap (carriedProperties originalId) carried

-- | The files a work package's database was uploaded with: named as an original's carried files are, with what makes the database of them again.
ownFilesEntities :: CarriedFacts -> [Value]
ownFilesEntities facts@(CarriedFacts files paths) =
    object
        [ "@id" .= ownFilesId
        , "@type" .= ("Dataset" :: Text)
        , "name" .= ogDisplayName files
        , "hasPart" .= refs paths
        , "additionalProperty" .= refs (map fst said)
        ]
        : [property propertyId name (A.String value) | (propertyId, (name, value)) <- said]
  where
    said :: [(Text, (Text, Text))]
    said = carriedProperties ownFilesId facts

{- | What makes a database of carried files again, each property's id under the
one of the entity that names them.
-}
carriedProperties :: Text -> CarriedFacts -> [(Text, (Text, Text))]
carriedProperties holder (CarriedFacts files _) =
    [ (holder <> "-data-path", ("data path", T.pack (inOriginalFolder (ogDataPath files))))
    , (holder <> "-display-name", ("display name", ogDisplayName files))
    , (holder <> "-own-reading", ("own reading", ogReading files))
    ]

{- | An identity as properties, each id under the prefix, and the ids the
holder refers to them by.
-}
identityProperties :: Text -> Identity -> ([Text], [Value])
identityProperties prefix identity = (map fst named, map (\(propertyId, (name, value)) -> property propertyId name (A.String value)) named)
  where
    named :: [(Text, (Text, Text))]
    named =
        [ (prefix <> slug, (name, value))
        | (slug, name, Just value) <-
            [ ("files-sha256", "files sha256", Just (idFiles identity))
            , ("patches-sha256", "patches sha256", idPatches identity)
            , ("journal-sha256", "journal sha256", idJournal identity)
            , ("reading", "reading", Just (idReading identity))
            ]
        ]

divisionId, parentId, engineId, processRunCrate :: Text
divisionId = "#division"
parentId = "#parent"
engineId = "#engine"
processRunCrate = "https://w3id.org/ro/wfrun/process/0.5"

{- | The division of a child as a Process Run Crate action: the engine, given
the parent and the model, made the export and its table.
-}
divisionEntities :: FilePath -> Division -> [Value]
divisionEntities payloadPath division =
    [ object $
        [ "@id" .= divisionId
        , "@type" .= ("CreateAction" :: Text)
        , "name" .= ("Division of " <> dvParent division <> " by the system model " <> smName model <> " " <> smVersion model)
        , "instrument" .= ref engineId
        , "object" .= refs [parentId, T.pack modelFile]
        , "result" .= refs [T.pack payloadPath, T.pack traceFile]
        ]
            <> ["startTime" .= iso8601Show made | Just made <- [dvMade division]]
    , engineEntity (dvEngine division)
    , object
        [ "@id" .= parentId
        , "@type" .= ("Dataset" :: Text)
        , "name" .= dvParent division
        , "description" .= ("The parent this child was divided from, named by the digests of its files, of the patches applied to them and of its journal of changes. The parent's own package carries the same digests, and lists its changes." :: Text)
        , "additionalProperty" .= refs ids
        ]
    , object ["@id" .= processRunCrate, "@type" .= ("CreativeWork" :: Text), "name" .= ("Process Run Crate" :: Text), "version" .= ("0.5" :: Text)]
    ]
        <> parentProperties
  where
    model :: SystemModel
    model = dvModel division

    (ids, parentProperties) = identityProperties (parentId <> "-") (dvParentIdentity division)

-- | The engine that made what a package holds, by its version.
engineEntity :: Text -> Value
engineEntity version =
    object
        [ "@id" .= engineId
        , "@type" .= ("SoftwareApplication" :: Text)
        , "name" .= ("Volca" :: Text)
        , "url" .= ("https://volca.run" :: Text)
        , "softwareVersion" .= version
        ]

ref :: Text -> Value
ref target = object ["@id" .= target]

-- | References written as RO-Crate 1.2 recommends: one as a value, several as a list.
refs :: [Text] -> Value
refs [one] = ref one
refs several = A.toJSON (map ref several)

releaseId :: Int -> Text
releaseId n = "#release-" <> T.pack (show n)

{- | One database a package requires: the published dataset its release names,
and its system model; or, with no release declared, a dataset that says so.
-}
releaseEntities :: Int -> Dependency -> [Value]
releaseEntities n (Dependency registered (Undeclared name)) =
    [ object
        [ "@id" .= releaseId n
        , "@type" .= ("Dataset" :: Text)
        , "name" .= name
        , "identifier" .= registered
        , "description" .= ("Its release is not declared: a reader's engine cannot check whether it holds this database." :: Text)
        ]
    ]
releaseEntities n (Dependency registered (Declared release)) =
    object
        ( [ "@id" .= releaseId n
          , "@type" .= ("Dataset" :: Text)
          , "name" .= releaseName release
          , "version" .= releaseVersion release
          , "identifier" .= registered
          ]
            <> ["additionalProperty" .= ref modelId | Just _ <- [releaseSystemModel release]]
        )
        : [property modelId "system model" (A.String model) | Just model <- [releaseSystemModel release]]
  where
    modelId :: Text
    modelId = releaseId n <> "-system-model"

property :: Text -> Text -> Value -> Value
property propertyId name value = object ["@id" .= propertyId, "@type" .= ("PropertyValue" :: Text), "name" .= name, "value" .= value]

-- | Where the root's @license@ points, when a licence is stated.
licenceId :: Licence -> Maybe Text
licenceId LicenceUnstated = Nothing
licenceId (LicenceStandard l) = Just (spdxUrl l)
licenceId (LicenceOwn _) = Just ownLicenceId

spdxUrl :: StandardLicence -> Text
spdxUrl l = spdxPrefix <> spdxId l

ownLicenceId :: Text
ownLicenceId = "#licence"

{- | The licence as an entity of its own. An own licence carries what it refuses
and whether results must name the publisher, so a reader's engine applies the
same terms the publisher's did.
-}
licenceEntities :: Text -> Licence -> [Value]
licenceEntities _ LicenceUnstated = []
licenceEntities _ (LicenceStandard l) =
    [ object
        [ "@id" .= spdxUrl l
        , "@type" .= ("CreativeWork" :: Text)
        , "identifier" .= spdxId l
        , "name" .= stName (standardTerms l)
        ]
    ]
licenceEntities name licence@(LicenceOwn own) =
    [ object
        [ "@id" .= ownLicenceId
        , "@type" .= ("CreativeWork" :: Text)
        , "name" .= ("Licence of " <> name)
        , "description" .= ownText own
        , "additionalProperty" .= refs ([refusesId, attributionId, acceptId] <> (usageId <$ maybeToList usage))
        ]
    , property refusesId "refuses" (A.toJSON (map permissionCode (S.toList (ownRefused own))))
    , property attributionId "attribution" (A.Bool (ownAttribution own == AttributionRequired))
    , property acceptId "accept" (A.Bool (acceptanceAsked (ownAcceptance own)))
    ]
        <> [property usageId "usage" (A.toJSON d) | d <- maybeToList usage]
  where
    usage = countedDisclosure (licenceUsage licence)
    refusesId, attributionId, acceptId, usageId :: Text
    refusesId = ownLicenceId <> "-refuses"
    attributionId = ownLicenceId <> "-attribution"
    acceptId = ownLicenceId <> "-accept"
    usageId = ownLicenceId <> "-usage"

digestOf :: BL.ByteString -> Text
digestOf payload = T.pack (show (hashlazy payload :: Digest SHA256))

-- | What a package says, read back where it is uploaded.
data Package = Package
    { pkPayload :: !EntrySelector
    -- ^ The entry holding the export it carries
    , pkDigest :: !Text
    -- ^ The export's SHA-256 digest, as its description gives it, in lower case
    , pkLicence :: !Licence
    , pkRequires :: ![Required]
    }

{- | A package as uploaded: a database's data for any software, or a work
package another Volca made for this one to make the database again.
-}
data Opened
    = DataPackage !Package
    | WorkPackage !Work

{- | Read an upload as a package. 'Nothing' when it is not one: not a zip, or a
zip with no description at its root, which is any export uploaded as it is. A
package whose description cannot be read is refused, and so is one whose
files do not match their digests, which 'savePayload' and 'saveWork' check:
loaded anyway, it would be served under terms it may not carry, or be other
data than its description says.
-}
openPackage :: FilePath -> IO (Either Text (Maybe Opened))
openPackage archive = directoryFits archive >>= either (pure . Left) (const (either unreadable id <$> try (withArchive archive opened)))
  where
    -- A file that is no zip is no package; a zip that cannot be read is said.
    unreadable :: ZipException -> Either Text (Maybe Opened)
    unreadable = \case
        ParsingFailed _ _ -> Right Nothing
        e@(EntryDoesNotExist _ _) -> Left ("The package cannot be read: " <> T.pack (show e))
        e@(UnsupportedCompressionMethod _) -> Left ("The package cannot be read: " <> T.pack (show e))

    opened :: ZipArchive (Either Text (Maybe Opened))
    opened = do
        entries <- getEntries
        case mfilter (`M.member` entries) (mkEntrySelector metadataFile) of
            Nothing -> pure (Right Nothing)
            Just metadata -> fmap Just . readPackage entries <$> getEntry metadata

    readPackage :: M.Map EntrySelector EntryDescription -> BS.ByteString -> Either Text Opened
    readPackage entries metadata = do
        value <- cannotRead (A.eitherDecodeStrict metadata)
        -- Marked as a work package by what its journal replays on: one without the mark is read as data, as an engine before work packages reads it.
        if isRight (parseEither (graphOf >=> (`entityOf` workMarker)) value)
            then do
                work <- cannotRead (parseEither workDescribed value)
                mapM_ (held . cfPath) (carriedFiles work <> foldMap caFiles (workCarries work))
                Right (WorkPackage work)
            else do
                Described{..} <- cannotRead (parseEither described value)
                payload <- held dPath
                licence <- licenceOf dLicence
                Right (DataPackage Package{pkPayload = payload, pkDigest = T.toLower dDigest, pkLicence = licence, pkRequires = dRequires})
      where
        cannotRead :: Either String a -> Either Text a
        cannotRead = first (("The package description cannot be read: " <>) . T.pack)

        licenceOf :: LicenceKeys -> Either Text Licence
        licenceOf = first ("The package licence cannot be read: " <>) . licenceFromKeys

        held :: FilePath -> Either Text EntrySelector
        held path = maybe (Left ("The package holds no " <> T.pack path <> ", which its description names.")) Right (mfilter (`M.member` entries) (mkEntrySelector path))

-- | A file a work package carries for its database, by the name the engine keeps it under and its digest.
data CarriedFile = CarriedFile
    { cfPath :: !FilePath
    , cfDigest :: !Text
    }
    deriving (Eq, Show)

carriedFiles :: Work -> [CarriedFile]
carriedFiles work = CarriedFile journalFile (wkJournal work) : [CarriedFile relinkFile digest | Just digest <- [wkRelink work]]

{- | Write the export a package carries to a file, its digest checked as it
passes, so the export is read once and never held whole in memory.
-}
savePayload :: FilePath -> Package -> FilePath -> IO (Either Text ())
savePayload archive Package{pkPayload = payload, pkDigest = expected} = saveEntry archive payload expected

{- | Write the files a work package carries into the database's home, under
the names the engine keeps them by, each digest checked as it passes.
-}
saveWork :: FilePath -> Work -> FilePath -> IO (Either Text ())
saveWork archive work home = foldr saveNext (pure (Right ())) (carriedFiles work)
  where
    saveNext :: CarriedFile -> IO (Either Text ()) -> IO (Either Text ())
    saveNext CarriedFile{cfPath = file, cfDigest = digest} rest = case mkEntrySelector file of
        Nothing -> pure (Left ("The package names " <> T.pack file <> ", which no zip entry can be."))
        Just entry -> saveEntry archive entry digest (home </> file) >>= either (pure . Left) (const rest)

{- | Write the original's files a work package carries into a home of their
own, each where it lay under the original's folder, its digest checked as it
passes. Written as they were: the journal replays on them.
-}
saveCarried :: FilePath -> CarriedOriginal -> FilePath -> IO (Either Text ())
saveCarried archive carried home = either (pure . Left) (withArchive archive . foldr saveNext (pure (Right ()))) (traverse placed (caFiles carried))
  where
    -- Every name checked before the archive is opened.
    placed :: CarriedFile -> Either Text (EntrySelector, FilePath, Text)
    placed CarriedFile{cfPath = file, cfDigest = digest} =
        maybe (Left ("The package names " <> T.pack file <> ", which is no file of its original.")) Right $
            (,,) <$> mkEntrySelector file <*> underFolder file <*> pure digest

    saveNext :: (EntrySelector, FilePath, Text) -> ZipArchive (Either Text ()) -> ZipArchive (Either Text ())
    saveNext (entry, place, digest) rest = do
        liftIO (createDirectoryIfMissing True (takeDirectory (home </> place)))
        saveEntryIn entry digest (home </> place) >>= either (pure . Left) (const rest)

-- | Write one entry of a package to a file, its digest checked as it passes.
saveEntry :: FilePath -> EntrySelector -> Text -> FilePath -> IO (Either Text ())
saveEntry archive entry expected file = withArchive archive (saveEntryIn entry expected file)

-- | The same, in an archive already open.
saveEntryIn :: EntrySelector -> Text -> FilePath -> ZipArchive (Either Text ())
saveEntryIn entry expected file = do
    context <- sourceEntry entry (getZipSink (ZipSink (sinkFile file) *> ZipSink (foldlC hashUpdate (hashInit :: Context SHA256))))
    pure $
        if T.pack (show (hashFinalize context)) == expected
            then Right ()
            else Left ("The package's " <> getEntryName entry <> " does not match the digest its description gives: it was changed after it was packaged.")

-- | The description of a package, as far as loading it needs.
data Described = Described
    { dPath :: !FilePath
    , dDigest :: !Text
    , dLicence :: !LicenceKeys
    , dRequires :: ![Required]
    }

-- | A package's graph, its entities by @\@id@, and its root.
data Graph = Graph
    { grById :: !(M.Map Text (NonEmpty Object))
    , grRoot :: !Object
    }

-- | The entity of that @\@id@, there once.
entityOf :: Graph -> Text -> Parser Object
entityOf = entityIn . grById

entityIn :: M.Map Text (NonEmpty Object) -> Text -> Parser Object
entityIn byId target = case M.lookup target byId of
    Just (e :| []) -> pure e
    Nothing -> fail ("no entity " <> T.unpack target)
    Just _ -> fail ("several entities " <> T.unpack target)

-- | The properties an entity refers to.
propertiesOf :: Graph -> Object -> Parser [Object]
propertiesOf graph e = traverse (entityOf graph) =<< maybe (pure []) refsOf =<< e .:? "additionalProperty"

-- | A description's graph.
graphOf :: Value -> Parser Graph
graphOf = A.withObject "RO-Crate description" $ \o -> do
    entities <- o .: "@graph"
    let byId = groupInOrder [(target, e) | e <- entities, Just (A.String target) <- [KM.lookup "@id" e]]
    Graph byId <$> entityIn byId "./"

-- | The licence the root points at, as keys.
licenceKeysOf :: Graph -> Parser LicenceKeys
licenceKeysOf graph = maybe (pure (LicenceKeys Nothing Nothing Nothing Nothing Nothing Nothing)) (licenceOf <=< refOf) =<< grRoot graph .:? "license"
  where
    licenceOf :: Text -> Parser LicenceKeys
    licenceOf target = case T.stripPrefix spdxPrefix target of
        Just spdx -> pure (LicenceKeys (Just spdx) Nothing Nothing Nothing Nothing Nothing)
        Nothing -> do
            own <- entityOf graph target
            props <- propertiesOf graph own
            LicenceKeys Nothing <$> (Just <$> own .: "description") <*> propertyValue "refuses" props <*> propertyValue "attribution" props <*> propertyValue "accept" props <*> propertyValue "usage" props

-- | A database a description names: its release, or its name alone.
datasetOf :: Graph -> Text -> Parser Required
datasetOf graph target = do
    dataset <- entityOf graph target
    name <- dataset .: "name"
    version <- dataset .:? "version"
    case version of
        Just v -> Declared . Release name v <$> (propertyValue "system model" =<< propertiesOf graph dataset)
        Nothing -> pure (Undeclared name)

-- | A database a work package names, with its name where it was packaged: the arrival finds it by that name when it holds none of its release.
dependencyOf :: Graph -> Text -> Parser Dependency
dependencyOf graph target = do
    registered <- maybe (fail "a database it names gives no identifier") pure =<< (.:? "identifier") =<< entityOf graph target
    Dependency registered <$> datasetOf graph target

-- | The @\@id@ of each database the root is based on, in the order it names them.
basedOn :: Graph -> Parser [Text]
basedOn graph = maybe (pure []) refsOf =<< grRoot graph .:? "isBasedOn"

-- | Read back what 'crateMetadata' writes, following the graph's references.
described :: Value -> Parser Described
described value = do
    graph <- graphOf value
    let root = grRoot graph
    -- The export is the root's main entity; a package written before it named one holds it as the one part under payload/.
    mainEntity <- traverse refOf =<< root .:? "mainEntity"
    parts <- filter (T.isPrefixOf "payload/") <$> (refsOf =<< root .: "hasPart")
    path <- case (mainEntity, parts) of
        (Just named, _) -> pure named
        (Nothing, [one]) -> pure one
        (Nothing, several) -> fail ("expected one file under payload/ in hasPart, found " <> show (length several))
    file <- entityOf graph path
    Described (T.unpack path)
        <$> file .: "sha256"
        <*> licenceKeysOf graph
        <*> (traverse (datasetOf graph) =<< basedOn graph)

{- | What a work package says, read back where it is imported: the digests of
its journal and of its relink mapping, its licence, the databases it links to
in the order its suppliers are looked for in them, and what its journal
replays on.
-}
data Work = Work
    { wkJournal :: !Text
    -- ^ The journal's SHA-256 digest, in lower case
    , wkRelink :: !(Maybe Text)
    -- ^ The relink mapping's digest, when the package carries one
    , wkLicence :: !Licence
    , wkDepends :: ![Dependency]
    , wkOrigin :: !WorkOrigin
    }
    deriving (Eq, Show)

{- | What a work package's journal replays on: an empty database, the files the
package carries because they are the database's own, or an original's.
-}
data WorkOrigin
    = NoOrigin
    | ItsOwnFiles !CarriedOriginal
    | AnOriginal !ReplaysOn
    deriving (Eq, Show)

-- | The files a work package carries for its journal to replay on, if it carries them.
workCarries :: Work -> Maybe CarriedOriginal
workCarries work = case wkOrigin work of
    NoOrigin -> Nothing
    ItsOwnFiles carried -> Just carried
    AnOriginal on -> roCarried on

{- | The files a work package carries, its own or its original's: each by its
place in the package and its digest, the file or folder a database of them
reads among them, and what makes that database again.
-}
data CarriedOriginal = CarriedOriginal
    { caFiles :: ![CarriedFile]
    , caDataPath :: !FilePath
    -- ^ Under the folder that holds them
    , caDisplayName :: !Text
    , caReading :: !FileReading
    }
    deriving (Eq, Show)

-- | A path of a package under the folder that holds the files it carries, when it lies there and climbs nowhere out of it.
underFolder :: FilePath -> Maybe FilePath
underFolder path = case splitDirectories path of
    folder : rest@(_ : _) | folder == originalFolder, not (isAbsolute path), ".." `notElem` rest -> Just (joinPath rest)
    _ -> Nothing

-- | The original a work package's journal replays on: which database it is, and how its files are read.
data ReplaysOn = ReplaysOn
    { roDatabase :: !Dependency
    , roReading :: !FileReading
    , roCarried :: !(Maybe CarriedOriginal)
    -- ^ Its files, when the package carries them
    }
    deriving (Eq, Show)

-- | Read back what 'workMetadata' writes.
workDescribed :: Value -> Parser Work
workDescribed value = do
    graph <- graphOf value
    replays <- (.: "value") =<< entityOf graph workMarker
    parts <- refsOf =<< grRoot graph .: "hasPart"
    let carried :: FilePath -> Parser (Maybe Text)
        carried file
            | T.pack file `elem` parts = Just . T.toLower <$> ((.: "sha256") =<< entityOf graph (T.pack file))
            | otherwise = pure Nothing
    journal <- maybe (fail ("no " <> journalFile <> " in hasPart")) pure =<< carried journalFile
    relink <- carried relinkFile
    depends <- traverse (dependencyOf graph) =<< basedOn graph
    origin <- case replays :: Text of
        "nothing" -> pure NoOrigin
        mark | mark == ownFilesMark -> do
            entity <- entityOf graph ownFilesId
            props <- propertiesOf graph entity
            ItsOwnFiles <$> (carriedIn graph props =<< entity .: "hasPart")
        "original" -> do
            entity <- entityOf graph originalId
            database <- dependencyOf graph originalId
            props <- propertiesOf graph entity
            said <- maybe (fail "the original gives no reading") pure =<< propertyValue "reading" props
            reading <- readingOf said
            AnOriginal . ReplaysOn database reading <$> (traverse (carriedIn graph props) =<< entity .:? "hasPart")
        other -> fail ("its journal replays on " <> T.unpack other <> ", which this engine does not know")
    licence <- either (fail . T.unpack . ("its licence cannot be read: " <>)) pure . licenceFromKeys =<< licenceKeysOf graph
    pure Work{wkJournal = journal, wkRelink = relink, wkLicence = licence, wkDepends = depends, wkOrigin = origin}
  where
    readingOf :: Text -> Parser FileReading
    readingOf = either (fail . T.unpack . ("the files it replays on are read in a way this engine does not know: " <>)) pure . parseFileReading

    carriedIn :: Graph -> [Object] -> Value -> Parser CarriedOriginal
    carriedIn graph props parts = do
        paths <- refsOf parts
        files <- forM paths $ \path -> do
            unless (isJust (underFolder (T.unpack path))) (fail ("it names " <> T.unpack path <> ", which is no file under " <> originalFolder <> "/"))
            CarriedFile (T.unpack path) . T.toLower <$> ((.: "sha256") =<< entityOf graph path)
        let said :: Text -> Parser Text
            said name = maybe (fail ("the files it carries give no " <> T.unpack name)) pure =<< propertyValue name props
        dataPath <- said "data path"
        place <- maybe (fail ("its files are read at " <> T.unpack dataPath <> ", which is not under " <> originalFolder <> "/")) pure (dataPlace (T.unpack dataPath))
        display <- said "display name"
        own <- readingOf =<< said "own reading"
        pure CarriedOriginal{caFiles = files, caDataPath = place, caDisplayName = display, caReading = own}

    -- The folder itself, or a file or folder under it.
    dataPlace :: FilePath -> Maybe FilePath
    dataPlace path
        | path == originalFolder || path == originalFolder <> "/." = Just "."
        | otherwise = underFolder path

-- | The value of the property of that name, when there is one.
propertyValue :: (FromJSON a) => Text -> [Object] -> Parser (Maybe a)
propertyValue name = traverse (.: "value") . find ((== Just (A.String name)) . KM.lookup "name")

refOf :: Value -> Parser Text
refOf = A.withObject "reference" (.: "@id")

-- | One reference or a list of them, the two shapes 'refs' writes.
refsOf :: Value -> Parser [Text]
refsOf v@(A.Object _) = pure <$> refOf v
refsOf v = traverse refOf =<< A.parseJSON v

spdxPrefix :: Text
spdxPrefix = "https://spdx.org/licenses/"
