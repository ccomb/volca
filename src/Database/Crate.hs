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
    RenamedFlows (..),
    Changes (..),
    Shipped (..),
    Replays (..),
    journalFile,
    MadeFrom (..),
    Identity (..),
    Division (..),
    modelFile,
    traceFile,
    Packaging (..),
    parsePackaging,
    exportName,
    DownloadName (..),
    Shape (..),
    Required (..),
    requiredReleases,
    Payload (..),
    payloadOf,
    Measured (..),
    crateMetadata,
    cratePreview,
    packageExport,
    savePayload,
    Package (..),
    openPackage,
) where

import Codec.Archive.Zip.Conduit.Zip (ZipData (..))
import Conduit (ConduitT, MonadThrow, PrimMonad, ZipSink (..), foldlC, iterMC, lift, sinkFile, sourceLazy, yield, yieldMany, (.|))
import Control.Exception (try)
import Control.Monad (mfilter, (<=<))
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
import Data.Int (Int64)
import Data.List (find)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, maybeToList)
import Data.Primitive.MutVar (modifyMutVar', newMutVar, readMutVar)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Numeric (showFFloat)
import "zip" Codec.Archive.Zip (EntryDescription, EntrySelector, ZipArchive, ZipException (..), getEntries, getEntry, getEntryName, mkEntrySelector, sourceEntry, withArchive)

import Config (DatabaseConfig (..), SoftwareConfig (..))
import Database.ExportNote (ExportNote (..), ExportReport (..), NoteLevel (..))
import Database.FlowRenaming (renamingFile)
import Database.History (Original (..))
import Database.SystemModel (Traced (..), tracedRule)
import Database.Upload (DatabaseFormat (..), WritableFormat, formatDisplayText, slugify, writableKeyword, writtenAs)
import qualified System.FilePath.Windows as Windows
import Types (Attribution (..), Licence (..), LicenceKeys (..), OwnLicence (..), ProcessRef (..), Release (..), StandardLicence, StandardTerms (..), SystemModel (..), acceptanceAsked, countedDisclosure, licenceFromKeys, licenceUsage, permissionCode, processRefText, spdxId, standardTerms)
import Zip (Extent, directoryFits, zipStreamed)

-- | How an export is handed over: the bytes alone, or packaged with their description.
data Packaging = Plain | RoCrate
    deriving (Show, Eq)

{- | How an export request asks to be handed over: with its metadata unless it
says @"metadata": false@. A @package@ still reads, as the default it now is;
asked with @"metadata": false@ it contradicts it, and is refused.
-}
parsePackaging :: Maybe Text -> Maybe Bool -> Either Text Packaging
parsePackaging package metadata = case (package, metadata) of
    (Just _, Just False) -> Left "Ask either \"package\" or \"metadata\": false, not both: the first asks for the export with its metadata, the second for the file alone."
    (Just named', _) -> named (T.toLower (T.strip named'))
    (Nothing, Just False) -> Right Plain
    (Nothing, _) -> Right RoCrate
  where
    named :: Text -> Either Text Packaging
    named "ro-crate" = Right RoCrate
    named other = Left ("unknown package: " <> other <> " (expected ro-crate)")

{- | The databases a package links to: each by its published release, or by
its name when it declares none, so the package says what it was built on as
far as the engine knows it.
-}
requiredReleases :: M.Map Text DatabaseConfig -> [Text] -> [Required]
requiredReleases configs = map required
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

-- | What the description of a packaged database says.
data CrateInput = CrateInput
    { ciName :: !Text
    , ciDescription :: !(Maybe Text)
    , ciPublished :: !Day
    , ciLicence :: !Licence
    , ciRequires :: ![Required]
    -- ^ The releases of the databases its exchanges link to
    , ciFormat :: !DatabaseFormat
    , ciChanges :: !(Maybe Changes)
    -- ^ What was changed, for a database whose data differ from its original
    , ciMadeFrom :: !MadeFrom
    , ciRenamedAfter :: !(Maybe RenamedFlows)
    -- ^ The target its elementary flows were renamed after, for an export that renamed them
    , ciNotes :: ![ExportNote]
    -- ^ Every note the export made, each with every item it names
    , ciSoftware :: !(Maybe Text)
    -- ^ The software the export was written for, by its display name
    }

-- | The target an export named its elementary flows after, and the report on every flow.
data RenamedFlows = RenamedFlows
    { rfTarget :: !Text
    , rfReport :: !Text
    }

{- | What a database was made from, named by digest so a reader can tell two
deliveries of it apart: its own files, with the journal of its changes when it
ships one, or a parent and the model dividing it. A child ships no journal: its
package gives its parent and its model.
-}
data MadeFrom
    = ReadFrom !Identity !(Maybe Shipped)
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
whole, or the files of the original it changes, by the original's name in the
engine that exported it. The arrival must hold them read and patched as the
package's identity says.
-}
data Replays
    = OnNothing
    | OnOriginal !Text

metadataFile :: FilePath
metadataFile = "ro-crate-metadata.json"

-- | The files a package may carry beside its export, which the export's own name must not take.
reservedFiles :: [FilePath]
reservedFiles = [metadataFile, previewFile, reportFile, changesFile, licenceFile, journalFile, modelFile, traceFile, renamingFile]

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
    line fields = T.intercalate "," (map quoted fields) <> "\r\n"

    quoted :: Text -> Text
    quoted field
        | T.any (`elem` [',', '"', '\r', '\n']) field = "\"" <> T.replace "\"" "\"\"" field <> "\""
        | otherwise = field

-- | The licence in plain words, for a reader who opens no JSON.
licenceText :: Licence -> Maybe Text
licenceText = \case
    LicenceUnstated -> Nothing
    LicenceStandard l -> Just (stName (standardTerms l) <> "\n" <> spdxUrl l <> "\n")
    LicenceOwn own -> Just (ownText own)

-- | The files beside the export and its description, each with its content.
companions :: CrateInput -> [(FilePath, BL.ByteString)]
companions input = (reportFile, report) : changed <> made <> [(renamingFile, utf8 (rfReport renamed)) | Just renamed <- [ciRenamedAfter input]]
  where
    -- Every note, every item: the answer's headers keep only what fits in them.
    report = encodePretty (ExportReport (ciNotes input) 0)
    changed = case ciChanges input of
        -- An unchanged database's package keeps the one file engines already read.
        Nothing -> []
        Just changes -> (changesFile, utf8 (chReport changes)) : [(licenceFile, utf8 text) | Just text <- [licenceText (ciLicence input)]]
    made = case ciMadeFrom input of
        ReadFrom _ shipped -> [(journalFile, shLines s) | Just s <- [shipped]]
        -- The model as its author wrote it, comments and all, never written again from what was read.
        DividedFrom division -> [(modelFile, utf8 (smText (dvModel division))), (traceFile, utf8 (traceCsv (dvTrace division)))]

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
cratePreview :: Text -> CrateInput -> Text
cratePreview name input =
    T.unlines $
        [ "<!doctype html>"
        , "<html lang=\"en\">"
        , "<head><meta charset=\"utf-8\"><title>" <> escaped (ciName input) <> "</title></head>"
        , "<body>"
        , "<h1>" <> escaped (ciName input) <> "</h1>"
        , "<p>Import <code>" <> escaped (T.pack (payloadFile (payloadOf name (ciFormat input)))) <> "</code>: " <> escaped (formatDisplayText (ciFormat input)) <> ", written " <> maybe "for no software in particular" (("for " <>) . escaped) (ciSoftware input) <> ".</p>"
        , "<h2>Licence</h2>"
        , "<p>" <> licenceLine (ciLicence input) <> "</p>"
        , "<h2>Databases it links to</h2>"
        ]
            <> list (map requiredLine (ciRequires input)) "It links to no other database."
            <> concatMap level [minBound .. maxBound]
            <> ["<h2>Beside it</h2>", "<ul>"]
            <> ["<li><code>" <> T.pack reportFile <> "</code>: these notes, for a program to read.</li>"]
            <> ["<li><code>" <> T.pack renamingFile <> "</code>: the name each elementary flow had and the one it now has.</li>" | Just _ <- [ciRenamedAfter input]]
            <> ["<li><code>" <> T.pack changesFile <> "</code>: every change made" <> foldMap (const " to the original") (chOriginal changes) <> ", and its reason.</li>" | Just changes <- [ciChanges input]]
            <> ["<li><code>" <> T.pack journalFile <> "</code>: the same changes as VoLCA replays them, so another VoLCA makes the database again with its history.</li>" | Just _ <- [shippedOf input]]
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

    level :: NoteLevel -> [Text]
    level l = case [note | note <- ciNotes input, enLevel note == l] of
        [] -> []
        notes -> ("<h2>" <> heading l <> "</h2>") : list (map noteLine notes) ""

    heading :: NoteLevel -> Text
    heading = \case
        Refused -> "A reader that checks the format may refuse the file"
        Unlinked -> "Flows the software will not link"
        Changed -> "What the file says less or differently than the source"

    noteLine :: ExportNote -> Text
    noteLine note = escaped (enSentence note) <> T.concat (list (map escaped (enItems note)) "")

    list :: [Text] -> Text -> [Text]
    list [] none = ["<p>" <> none <> "</p>" | not (T.null none)]
    list items _ = ["<ul>"] <> map (\item -> "<li>" <> item <> "</li>") items <> ["</ul>"]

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
packageExport :: (MonadThrow m, PrimMonad m) => Text -> CrateInput -> Extent -> BL.ByteString -> ConduitT () BS.ByteString m ()
packageExport name input extent payload = zipStreamed (ciPublished input) extent $ do
    measuring <- lift (newMutVar (Measuring hashInit 0))
    yield (payloadFile (payloadOf name (ciFormat input)), ZipDataSource (sourceLazy payload .| iterMC (modifyMutVar' measuring . step)))
    yieldMany [(file, ZipDataByteString bytes) | (file, bytes) <- companions input <> [(previewFile, utf8 (cratePreview name input))]]
    Measuring context size <- lift (readMutVar measuring)
    yield (metadataFile, ZipDataByteString (encodePretty (crateMetadata name input (Measured size (T.pack (show (hashFinalize context)))))))
  where
    step :: BS.ByteString -> Measuring -> Measuring
    step chunk (Measuring context size) = Measuring (hashUpdate context chunk) (size + fromIntegral (BS.length chunk))

{- | The @ro-crate-metadata.json@ describing a packaged export. The graph is
flat, as RO-Crate requires: every property value that is an object is an
entity of its own, referenced by its @\@id@.
-}
crateMetadata :: Text -> CrateInput -> Measured -> Value
crateMetadata name input measured =
    object
        [ "@context" .= [A.String "https://w3id.org/ro/crate/1.2/context", object ["sha256" .= ("https://w3id.org/ro/terms#sha256" :: Text)]]
        , "@graph" .= (descriptor : root : file : map companion (companions input) <> licenceEntities (ciName input) (ciLicence input) <> concat (zipWith releaseEntities [0 ..] (ciRequires input)) <> foldMap (originalEntities replayedOriginal replaysOn) original <> madeFromEntities)
        ]
  where
    Payload{payloadFile = path, payloadMediaType = mediaType} = payloadOf name (ciFormat input)

    descriptor :: Value
    descriptor =
        object
            [ "@id" .= ("ro-crate-metadata.json" :: Text)
            , "@type" .= ("CreativeWork" :: Text)
            , "conformsTo" .= ref "https://w3id.org/ro/crate/1.2"
            , "about" .= ref "./"
            ]

    root :: Value
    root =
        object $
            [ "@id" .= ("./" :: Text)
            , "@type" .= ("Dataset" :: Text)
            , "name" .= ciName input
            , "description" .= (maybe plainDescription (\changes -> modified changes <> foldMap (" " <>) (ciDescription input)) (ciChanges input) <> foldMap renamedSentence (ciRenamedAfter input))
            , "datePublished" .= iso8601Show (ciPublished input)
            , "hasPart" .= refs (T.pack path : map (T.pack . fst) (companions input))
            , "mainEntity" .= ref (T.pack path)
            ]
                <> ["isBasedOn" .= refs (map releaseId [0 .. length (ciRequires input) - 1]) | not (null (ciRequires input))]
                <> ["citation" .= ref originalId | Just _ <- [original]]
                <> maybe [] (\l -> ["license" .= ref l]) (licenceId (ciLicence input))
                <> case ciMadeFrom input of
                    ReadFrom identity _ -> ["additionalProperty" .= refs (fst (identityProperties "#" identity))]
                    DividedFrom division ->
                        ["conformsTo" .= ref processRunCrate, "mentions" .= ref divisionId]
                            <> ["additionalProperty" .= ref ownJournalId | Just _ <- [dvJournal division]]

    madeFromEntities :: [Value]
    madeFromEntities = case ciMadeFrom input of
        ReadFrom identity shipped' -> snd (identityProperties "#" identity) <> foldMap (\s -> [engineEntity (shEngine s), replaysEntity s]) shipped'
        DividedFrom division -> divisionEntities path division <> [property ownJournalId "journal sha256" (A.String digest) | Just digest <- [dvJournal division]]

    ownJournalId :: Text
    ownJournalId = "#journal-sha256"

    shipped :: Maybe Shipped
    shipped = shippedOf input

    replayedOriginal :: Maybe Text
    replayedOriginal = case shReplays <$> shipped of
        Just (OnOriginal registered) -> Just registered
        Just OnNothing -> Nothing
        Nothing -> Nothing

    -- Read and patched as the root's identity says: one property each, which the original refers to.
    replaysOn :: [Text]
    replaysOn = case ciMadeFrom input of
        ReadFrom identity _ -> "#reading" : ["#patches-sha256" | Just _ <- [idPatches identity]]
        DividedFrom _ -> []

    journalFields :: Shipped -> [(A.Key, Value)]
    journalFields s =
        [ "description" .= ("The journal of changes this database is made of, one line per change, as VoLCA writes it. Replayed on " <> replayedOn <> ", it makes the database again, with its history. A relink mapping the database was loaded with is not part of it." :: Text)
        , "creator" .= ref engineId
        , "additionalProperty" .= ref replaysId
        ]
            <> ["isBasedOn" .= ref originalId | OnOriginal _ <- [shReplays s], Just _ <- [original]]
      where
        replayedOn :: Text
        replayedOn = case shReplays s of
            OnNothing -> "an empty database, its dependencies loaded"
            OnOriginal _ -> "the files of the original, read as the original says, its dependencies loaded"

    replaysEntity :: Shipped -> Value
    replaysEntity s = property replaysId "replays on" (A.String (case shReplays s of OnNothing -> "nothing"; OnOriginal _ -> "original"))

    replaysId :: Text
    replaysId = "#journal-replays-on"

    file :: Value
    file =
        object
            [ "@id" .= path
            , "@type" .= ("File" :: Text)
            , "name" .= (ciName input <> ", " <> formatDisplayText (ciFormat input))
            , "description" .= ("The " <> formatDisplayText (ciFormat input) <> " export of " <> ciName input <> "." :: Text)
            , "encodingFormat" .= mediaType
            , "contentSize" .= show (msSize measured)
            , "sha256" .= msDigest measured
            ]

    plainDescription :: Text
    plainDescription = fromMaybe (ciName input <> ", packaged with the licence it is published under and the releases it was built on.") (ciDescription input)

    -- The original modified data came from, which the package cites: none for a database written from an empty one.
    original :: Maybe Original
    original = chOriginal =<< ciChanges input

    modified :: Changes -> Text
    modified changes =
        ciName input
            <> maybe ", written in VoLCA from an empty database. " modifiedFrom (chOriginal changes)
            <> T.pack changesFile
            <> " lists every change and its reason."

    modifiedFrom :: Original -> Text
    modifiedFrom from =
        ", modified from "
            <> originalName from
            <> foldMap ((" " <>) . releaseVersion) (originalRelease from)
            <> ". Modified data; not endorsed by the publisher of the original. "

    companion :: (FilePath, BL.ByteString) -> Value
    companion (companionPath, bytes) =
        object $
            [ "@id" .= companionPath
            , "@type" .= ("File" :: Text)
            , "encodingFormat" .= mediaTypeOf companionPath
            , "contentSize" .= show (BL.length bytes)
            , "sha256" .= digestOf bytes
            ]
                <> ["about" .= ref (T.pack path) | companionPath == reportFile]
                <> ["description" .= ("Every note the export made, each with every item it names, by level." :: Text) | companionPath == reportFile]
                <> ["description" .= traceDescription | companionPath == traceFile]
                <> ["description" .= renamingDescription renamed | companionPath == renamingFile, Just renamed <- [ciRenamedAfter input]]
                <> concat [journalFields s | companionPath == journalFile, Just s <- [shipped]]

    mediaTypeOf :: FilePath -> Text
    mediaTypeOf companionPath
        | companionPath == reportFile = "application/json"
        | companionPath == changesFile = "text/markdown"
        | companionPath == modelFile = "application/toml"
        | companionPath == traceFile = "text/csv"
        | companionPath == renamingFile = "text/csv"
        | companionPath == journalFile = "application/jsonl"
        | otherwise = "text/plain"

    renamedSentence :: RenamedFlows -> Text
    renamedSentence renamed = " Its emissions and resources are named after " <> rfTarget renamed <> "."

    renamingDescription :: RenamedFlows -> Text
    renamingDescription renamed =
        "Each emission and resource of the export, with the flow of " <> rfTarget renamed <> " it was renamed after, or why it kept its own name."

    traceDescription :: Text
    traceDescription =
        "Each process of this child that comes from a block of its parent, with its share and the rule that gave it, and each share below 100 the source declared on a process of one product. Any other process is the parent's as it stands. A block left whole is listed once, under its reference product."

originalId :: Text
originalId = "#original"

{- | The original a modified database was made from, as its package cites it.
When the journal replays on it, the original also gives its name in the engine
that exported it, its system model, and the reading and patches of the root,
which it is read with.
-}
originalEntities :: Maybe Text -> [Text] -> Original -> [Value]
originalEntities registered readWith original =
    object
        ( ["@id" .= originalId, "@type" .= ("Dataset" :: Text), "name" .= maybe (originalName original) releaseName (originalRelease original)]
            <> ["version" .= releaseVersion release | Just release <- [originalRelease original]]
            <> ["identifier" .= name | Just name <- [registered]]
            <> ["additionalProperty" .= refs (map fst model <> readWith) | Just _ <- [registered]]
        )
        : [property propertyId "system model" (A.String value) | Just _ <- [registered], (propertyId, value) <- model]
  where
    model :: [(Text, Text)]
    model = [(originalId <> "-system-model", value) | Just value <- [releaseSystemModel =<< originalRelease original]]

-- | The journal a package ships, which only a database read from its own files or journal has.
shippedOf :: CrateInput -> Maybe Shipped
shippedOf input = case ciMadeFrom input of
    ReadFrom _ shipped -> shipped
    DividedFrom _ -> Nothing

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
        , "name" .= ("VoLCA" :: Text)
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
releaseEntities :: Int -> Required -> [Value]
releaseEntities n (Undeclared name) =
    [ object
        [ "@id" .= releaseId n
        , "@type" .= ("Dataset" :: Text)
        , "name" .= name
        , "description" .= ("Its release is not declared: a reader's engine cannot check whether it holds this database." :: Text)
        ]
    ]
releaseEntities n (Declared release) =
    object
        ( [ "@id" .= releaseId n
          , "@type" .= ("Dataset" :: Text)
          , "name" .= releaseName release
          , "version" .= releaseVersion release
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

{- | Read an upload as a package. 'Nothing' when it is not one: not a zip, or a
zip with no description at its root, which is any export uploaded as it is. A
package whose description cannot be read is refused, and so is one whose
export does not match its digest, which 'savePayload' checks: loaded anyway, it
would be served under terms it may not carry, or be other data than its
description says.
-}
openPackage :: FilePath -> IO (Either Text (Maybe Package))
openPackage archive = directoryFits archive >>= either (pure . Left) (const (either unreadable id <$> try (withArchive archive opened)))
  where
    -- A file that is no zip is no package; a zip that cannot be read is said.
    unreadable :: ZipException -> Either Text (Maybe Package)
    unreadable = \case
        ParsingFailed _ _ -> Right Nothing
        e@(EntryDoesNotExist _ _) -> Left ("The package cannot be read: " <> T.pack (show e))
        e@(UnsupportedCompressionMethod _) -> Left ("The package cannot be read: " <> T.pack (show e))

    opened :: ZipArchive (Either Text (Maybe Package))
    opened = do
        entries <- getEntries
        case mfilter (`M.member` entries) (mkEntrySelector metadataFile) of
            Nothing -> pure (Right Nothing)
            Just metadata -> fmap Just . readPackage entries <$> getEntry metadata

    readPackage :: M.Map EntrySelector EntryDescription -> BS.ByteString -> Either Text Package
    readPackage entries metadata = do
        Described{..} <- first (("The package description cannot be read: " <>) . T.pack) (parseEither described =<< A.eitherDecodeStrict metadata)
        payload <- maybe (Left ("The package holds no " <> T.pack dPath <> ", which its description names.")) Right (mfilter (`M.member` entries) (mkEntrySelector dPath))
        licence <- first ("The package licence cannot be read: " <>) (licenceFromKeys dLicence)
        Right Package{pkPayload = payload, pkDigest = T.toLower dDigest, pkLicence = licence, pkRequires = dRequires}

{- | Write the export a package carries to a file, its digest checked as it
passes, so the export is read once and never held whole in memory.
-}
savePayload :: FilePath -> Package -> FilePath -> IO (Either Text ())
savePayload archive Package{pkPayload = payload, pkDigest = expected} file = do
    context <- withArchive archive (sourceEntry payload (getZipSink (ZipSink (sinkFile file) *> ZipSink (foldlC hashUpdate (hashInit :: Context SHA256)))))
    pure $
        if T.pack (show (hashFinalize context)) == expected
            then Right ()
            else Left ("The package's " <> getEntryName payload <> " does not match the digest its description gives: it was changed after it was packaged.")

-- | The description of a package, as far as loading it needs.
data Described = Described
    { dPath :: !FilePath
    , dDigest :: !Text
    , dLicence :: !LicenceKeys
    , dRequires :: ![Required]
    }

-- | Read back what 'crateMetadata' writes, following the graph's references.
described :: Value -> Parser Described
described = A.withObject "RO-Crate description" $ \o -> do
    graph <- o .: "@graph"
    let entity :: Text -> Parser Object
        entity target = case filter ((== Just (A.String target)) . KM.lookup "@id") graph of
            [e] -> pure e
            [] -> fail ("no entity " <> T.unpack target)
            _ -> fail ("several entities " <> T.unpack target)
        properties :: Object -> Parser [Object]
        properties e = traverse entity =<< maybe (pure []) refsOf =<< e .:? "additionalProperty"
        licenceOf :: Text -> Parser LicenceKeys
        licenceOf target = case T.stripPrefix spdxPrefix target of
            Just spdx -> pure (LicenceKeys (Just spdx) Nothing Nothing Nothing Nothing Nothing)
            Nothing -> do
                own <- entity target
                props <- properties own
                LicenceKeys Nothing <$> (Just <$> own .: "description") <*> propertyValue "refuses" props <*> propertyValue "attribution" props <*> propertyValue "accept" props <*> propertyValue "usage" props
        releaseOf :: Text -> Parser Required
        releaseOf target = do
            dataset <- entity target
            name <- dataset .: "name"
            version <- dataset .:? "version"
            case version of
                Just v -> Declared . Release name v <$> (propertyValue "system model" =<< properties dataset)
                Nothing -> pure (Undeclared name)
    root <- entity "./"
    -- The export is the root's main entity; a package written before it named one holds it as the one part under payload/.
    mainEntity <- traverse refOf =<< root .:? "mainEntity"
    parts <- filter (T.isPrefixOf "payload/") <$> (refsOf =<< root .: "hasPart")
    path <- case (mainEntity, parts) of
        (Just named, _) -> pure named
        (Nothing, [one]) -> pure one
        (Nothing, several) -> fail ("expected one file under payload/ in hasPart, found " <> show (length several))
    file <- entity path
    Described (T.unpack path)
        <$> file .: "sha256"
        <*> (maybe (pure (LicenceKeys Nothing Nothing Nothing Nothing Nothing Nothing)) (licenceOf <=< refOf) =<< root .:? "license")
        <*> (maybe (pure []) (traverse releaseOf <=< refsOf) =<< root .:? "isBasedOn")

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
