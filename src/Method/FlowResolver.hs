{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- | Parse ILCD flow XML files to extract baseName, compartment, and CAS.

ILCD method packages contain a @flows/@ directory with one XML per flow.
Each XML has: UUID, baseName, elementaryFlowCategorization (compartment),
and optionally a CASNumber. This module builds a lookup map from UUID
to enrichment data, used to annotate MethodCFs during method parsing.

Parsed flow data is cached to disk (zstd-compressed) to avoid re-parsing
94K+ XML files on every startup (~30s → <1s).
-}
module Method.FlowResolver (
    ILCDFlowInfo (..),
    resolveFlowDirectory,
    parseFlowDirectory,
    readFlowDirectory,
    CachedFlows (..),
    isFlowCache,
    parseFlowXML,

    -- * Pure helpers (exported for testing)
    parseCompartment,
    splitIlcdSynonyms,
) where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.DeepSeq (NFData, force)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (forM_, guard, when)
import qualified Data.ByteString as BS
import Data.CacheFile (ReadFrom (..), readCacheFile, writeCacheFile)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Store (Store)
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, doesFileExist, removeFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified Xeno.SAX as X

import EcoSpold.Common (bsToText, decodeXmlEntitiesFull, distributeFiles, isElement)
import ILCD.Common (Claimed (..), Indexed (..), latestByUUID, listXMLFiles, readILCDFile, unreadLine)
import Method.Types (Compartment (..))
import Progress (ProgressLevel (..), reportProgress)
import SubstanceRegistry (Cas, readCas)

-- The on-disk flow cache below serializes a 'UUID', whose 'Store' instance is
-- an orphan living in "Types", imported along with the media.
import Types (Medium (NaturalResource), mediumText, parseMedium, statedAs, wholeNumber)

-- | Enrichment data extracted from an ILCD flow XML
data ILCDFlowInfo = ILCDFlowInfo
    { ilcdBaseName :: !Text
    , ilcdCompartment :: !(Maybe Compartment)
    , ilcdCAS :: !Cas
    , ilcdSynonyms :: ![Text] -- from <common:synonyms xml:lang="en">, semicolon-split
    , ilcdFlowType :: !Text -- "Elementary flow" / "Product flow" / "Waste flow"
    , ilcdFlowPropertyRef :: !(Maybe UUID) -- reference flow property UUID (for unit resolution)
    }
    deriving (Show, Generic, NFData, Store)

{- | Given a method directory (containing lciamethods/), find the sibling flows/ directory.
ILCD packages have structure: ILCD/{lciamethods/, flows/, ...}
-}
resolveFlowDirectory :: FilePath -> IO (Maybe FilePath)
resolveFlowDirectory methodDir = do
    -- methodDir is the directory containing method XMLs (e.g., .../ILCD/lciamethods)
    -- flows/ is a sibling: .../ILCD/flows
    let flowsDir = takeDirectory methodDir </> "flows"
    exists <- doesDirectoryExist flowsDir
    return $ if exists then Just flowsDir else Nothing

{- | Parse all flow XMLs in a directory, returning UUID → ILCDFlowInfo map,
or the refusal naming the files that do not read: the inventories would be
computed without those flows.
  Uses a zstd-compressed cache to skip re-parsing on subsequent startups.
  Falls back to worker-based parallel parsing on cache miss.
-}
parseFlowDirectory :: FilePath -> IO (Either Text (M.Map UUID ILCDFlowInfo))
parseFlowDirectory dir = do
    outcome <- readFlowDirectory dir
    -- The cache stands in for the directory read, so it has to stand in for
    -- what that read said as well: a file a newer version superseded is named
    -- on every start, not only on the one that happened to build the cache.
    mapM_ (mapM_ (reportProgress Warning . T.unpack) . cfSuperseded) outcome
    return (outcome >>= \flows -> maybe (Right (cfByUUID flows)) Left (unreadLine (cfUnread flows)))

{- | 'parseFlowDirectory' handing back the lines about superseded files where
it reports them, and the files that do not read where it refuses, for a caller
that keeps what a read said along with what it gave.
-}
readFlowDirectory :: FilePath -> IO (Either Text CachedFlows)
readFlowDirectory dir = do
    let cacheFile = flowCacheFile dir
    cached <- loadFlowCache cacheFile dir
    case cached of
        Just flows -> return (Right flows)
        Nothing -> do
            parsed <- parseFlowDirectoryFresh dir
            -- Repairing a file in place leaves the directory's date as it was,
            -- so a cache kept now would go on saying the file does not read.
            forM_ parsed $ \flows ->
                if null (cfUnread flows)
                    then saveFlowCache cacheFile flows
                    else reportProgress Warning ("[FLOWS-CACHE] " <> cacheFile <> " not saved, some files cannot be read: the next read of the flows will reparse them all")
            return parsed

{- | Parse all flow XMLs from scratch using worker-based parallelism.

The workers hand back what they read rather than a map each: merging maps made
the flow a duplicated UUID resolved to depend on which chunk each file fell
into, and therefore on the number of cores the machine has.
-}
parseFlowDirectoryFresh :: FilePath -> IO (Either Text CachedFlows)
parseFlowDirectoryFresh dir = do
    xmlFiles <- listXMLFiles dir
    numWorkers <- getNumCapabilities
    let workers = distributeFiles numWorkers xmlFiles
    workerResults <- mapConcurrently parseWorker workers
    outcome <- latestByUUID (concat workerResults)
    case outcome of
        Left err -> return (Left err)
        Right indexed -> return (Right (CachedFlows (ixByUUID indexed) (ixSuperseded indexed) (ixUnread indexed)))
  where
    parseWorker :: [FilePath] -> IO [Either FilePath (Claimed ILCDFlowInfo)]
    parseWorker = mapM parseOneFile
    parseOneFile :: FilePath -> IO (Either FilePath (Claimed ILCDFlowInfo))
    parseOneFile path = do
        whole <- readILCDFile path
        -- Parsed here and not where the result is used, or the whole directory
        -- would be parsed on whichever thread first looks at the list, with
        -- every file's bytes held until it does.
        parsed <- evaluate (force (parseFlowXML =<< whole))
        return (maybe (Left path) (Right . uncurry (Claimed path)) parsed)

{- | What a flows directory read comes to: one flow per UUID, the lines about
the files a newer version superseded, and the files that do not read.
-}
data CachedFlows = CachedFlows
    { cfByUUID :: !(M.Map UUID ILCDFlowInfo)
    , cfSuperseded :: ![Text]
    , cfUnread :: ![FilePath]
    }
    deriving (Generic, NFData, Store)

{- | Cache file path for a flows directory.

The name carries the shape of what is inside it. A cache written before the
directory read learnt to arbitrate between two files holds a flow that was
picked by the machine's core count, and it must not be read back as though the
arbitration had happened; one written before the categories openLCA writes for
SimaPro's flows were read holds those flows without a compartment; one written
before a flow's CAS was told apart from a text that is not one holds it as text;
one written before a file that does not read was named may lack flows unsaid;
one written before the number of a flow's reference property was read whole may
hold another property's unit.
-}
flowCacheFile :: FilePath -> FilePath
flowCacheFile dir = dir </> ".volca.flows.v6.cache.zst"

-- | Whether a file is the cache of a flows directory, whatever version wrote it.
isFlowCache :: FilePath -> Bool
isFlowCache = isPrefixOf ".volca.flows." . takeFileName

{- | The flows the cache keeps, when it is there and no older than the
directory; otherwise the log says why it is not used, and the directory is read.
-}
loadFlowCache :: FilePath -> FilePath -> IO (Maybe CachedFlows)
loadFlowCache cacheFile dir = do
    dropSupersededCache dir
    exists <- doesFileExist cacheFile
    if not exists
        then return Nothing
        else
            readCacheFile cacheFile (ReadFrom dir) >>= \case
                Left why -> Nothing <$ reportProgress Info ("[FLOWS-CACHE] " <> cacheFile <> " not used, reparsing: " <> why)
                Right flows -> do
                    result <- evaluate (force flows)
                    reportProgress Info $ "[FLOWS-CACHE] Loaded " <> show (M.size (cfByUUID result)) <> " flow definitions from cache"
                    return (Just result)

-- | Remove the caches left by versions that wrote a different shape.
dropSupersededCache :: FilePath -> IO ()
dropSupersededCache dir =
    forM_ [".volca.flows.cache.zst", ".volca.flows.v2.cache.zst", ".volca.flows.v3.cache.zst", ".volca.flows.v4.cache.zst", ".volca.flows.v5.cache.zst"] $ \name -> do
        let old = dir </> name
        stale <- doesFileExist old
        when stale $
            try @IOException (removeFile old)
                >>= either (\err -> reportProgress Warning ("[FLOWS-CACHE] Could not remove the superseded " <> old <> ": " <> show err)) pure

-- | Keep the flows read, for the next start.
saveFlowCache :: FilePath -> CachedFlows -> IO ()
saveFlowCache cacheFile flows =
    writeCacheFile cacheFile flows >>= \case
        Left why -> reportProgress Warning ("[FLOWS-CACHE] " <> cacheFile <> " could not be saved, every start will reparse: " <> why)
        Right () -> reportProgress Info $ "[FLOWS-CACHE] Saved " <> show (M.size (cfByUUID flows)) <> " flow definitions to cache"

-- | SAX parse state for flow XML
data FlowParseState = FlowParseState
    { fpsUUID :: !Text
    , fpsBaseName :: !Text
    , fpsCAS :: !Text
    , fpsCategories :: ![Text] -- category level="0", "1", "2" in order
    , fpsPath :: ![BS.ByteString]
    , fpsTextAccum :: ![BS.ByteString]
    , fpsInBaseName :: !Bool
    , fpsSynonyms :: ![Text] -- accumulated synonym names
    , fpsInSynonyms :: !Bool -- inside <common:synonyms>
    , fpsLangIsEn :: !Bool -- current synonyms element has xml:lang="en"
    , fpsFlowType :: !Text -- <typeOfDataSet> text
    , fpsRefFlowPropIdx :: !Int -- referenceToReferenceFlowProperty index
    , fpsCurrentFPIdx :: !Int -- current flowProperty dataSetInternalID
    , fpsFlowPropRef :: !(Maybe UUID) -- resolved flow property UUID
    , fpsInFlowProperty :: !Bool -- inside <flowProperty>
    , fpsNumberUnread :: !Bool -- a number saying which property is the reference does not read
    }

initialFlowState :: FlowParseState
initialFlowState = FlowParseState "" "" "" [] [] [] False [] False False "" 0 (-1) Nothing False False

{- | Split an ILCD @<synonyms>@ blob into individual names. The EF flow data packs
several names into one element separated by @;@, double-encodes entities
(@&amp;#039;@, @&amp;lt;@), and sometimes glues two names with the spaced literal
label @" othernames "@ in place of a @;@. Fully decode first
('decodeXmlEntitiesFull') so an entity's own @;@ is not mistaken for a separator,
then split on @;@ and on the word-bounded @" othernames "@ pseudo-delimiter – the
surrounding spaces keep a name that merely contains the substring intact.
-}
splitIlcdSynonyms :: Text -> [Text]
splitIlcdSynonyms =
    filter (not . T.null)
        . map T.strip
        . concatMap (T.splitOn " othernames ")
        . T.splitOn ";"
        . decodeXmlEntitiesFull

-- | Parse a single ILCD flow XML from bytes
parseFlowXML :: BS.ByteString -> Maybe (UUID, ILCDFlowInfo)
parseFlowXML bytes =
    case X.fold openTag attr endOpen txt closeTag cdata initialFlowState bytes of
        Left _ -> Nothing
        Right s -> buildFlowInfo s
  where
    openTag s tag =
        let !inSyn = isElement tag "synonyms" || fpsInSynonyms s
            !inBase = isElement tag "baseName" || fpsInBaseName s
            !inFP = isElement tag "flowProperty" || fpsInFlowProperty s
         in s
                { fpsPath = tag : fpsPath s
                , fpsTextAccum = []
                , fpsInBaseName = inBase
                , fpsInSynonyms = inSyn
                , fpsLangIsEn = not (isElement tag "synonyms") && fpsLangIsEn s
                , fpsInFlowProperty = inFP
                }

    attr s name value
        | fpsInSynonyms s && isElement name "lang" && bsToText value == "en" =
            s{fpsLangIsEn = True}
        | isElement name "dataSetInternalID" && fpsInFlowProperty s =
            either (const s{fpsNumberUnread = True}) (\n -> s{fpsCurrentFPIdx = fromMaybe (-1) n}) (statedAs wholeNumber (bsToText value))
        | isElement name "refObjectId"
            && fpsInFlowProperty s
            && fpsCurrentFPIdx s == fpsRefFlowPropIdx s =
            s{fpsFlowPropRef = UUID.fromText (bsToText value)}
        | isElement name "level" = s
        | otherwise = s

    endOpen s _ = s

    txt s content =
        let trimmed = BS.dropWhile (== 32) $ BS.dropWhileEnd (== 32) content
         in if BS.null trimmed
                then s
                else s{fpsTextAccum = trimmed : fpsTextAccum s}

    closeTag s tag
        | isElement tag "UUID" && T.null (fpsUUID s) =
            s{fpsPath = dropPath s, fpsUUID = accum s, fpsTextAccum = []}
        | isElement tag "baseName" =
            s
                { fpsPath = dropPath s
                , fpsBaseName = accum s
                , fpsTextAccum = []
                , fpsInBaseName = False
                }
        | isElement tag "CASNumber" =
            s{fpsPath = dropPath s, fpsCAS = accum s, fpsTextAccum = []}
        | isElement tag "typeOfDataSet" && T.null (fpsFlowType s) =
            s{fpsPath = dropPath s, fpsFlowType = accum s, fpsTextAccum = []}
        | isElement tag "referenceToReferenceFlowProperty" =
            let closed = s{fpsPath = dropPath s, fpsTextAccum = []}
             in either (const closed{fpsNumberUnread = True}) (\n -> closed{fpsRefFlowPropIdx = fromMaybe 0 n}) (statedAs wholeNumber (accum s))
        | isElement tag "flowProperty" =
            s{fpsPath = dropPath s, fpsTextAccum = [], fpsInFlowProperty = False}
        | isElement tag "synonyms" =
            let !syns =
                    if fpsLangIsEn s
                        then splitIlcdSynonyms (accum s)
                        else []
             in s
                    { fpsPath = dropPath s
                    , fpsTextAccum = []
                    , fpsInSynonyms = False
                    , fpsLangIsEn = False
                    , fpsSynonyms = fpsSynonyms s ++ syns
                    }
        | isElement tag "category" =
            s
                { fpsPath = dropPath s
                , fpsCategories = fpsCategories s ++ [accum s]
                , fpsTextAccum = []
                }
        | otherwise =
            s{fpsPath = dropPath s, fpsTextAccum = []}

    cdata = txt

    dropPath s = case fpsPath s of
        (_ : rest) -> rest
        [] -> []

    accum s = T.strip $ T.concat $ reverse $ map bsToText (fpsTextAccum s)

    buildFlowInfo s = do
        guard (not (fpsNumberUnread s))
        uuid <- UUID.fromText (fpsUUID s)
        let baseName = fpsBaseName s
        if T.null baseName
            then Nothing
            else
                Just
                    ( uuid
                    , ILCDFlowInfo
                        { ilcdBaseName = baseName
                        , ilcdCompartment = parseCompartment (fpsCategories s)
                        , ilcdCAS = readCas (fpsCAS s)
                        , ilcdSynonyms = fpsSynonyms s
                        , ilcdFlowType = fpsFlowType s
                        , ilcdFlowPropertyRef = fpsFlowPropRef s
                        }
                    )

{- | Parse compartment from ILCD category levels.
Level 0: "Emissions" or "Resources"
Level 1: "Emissions to air" → medium = "air"
Level 2: "Emissions to air, indoor" → subcompartment = "indoor"

openLCA files the elementary flows of a SimaPro database under the SimaPro
section, then the subcompartment: level 0 "Emissions to air", "Resources" or
"Final waste flows", level 1 "high. pop.", "in ground" or "unspecified". When
level 0 names the medium and level 1 does not, level 1 is the subcompartment,
kept as written. Only "Resources" opens both forms, and level 1 tells them
apart: "Resources from ground" names the medium again, "in ground" does not.
Under any other level 0, level 1 is the subcompartment whatever it reads, so a
final waste filed under "Resources recovered" stays a final waste.
-}
parseCompartment :: [Text] -> Maybe Compartment
parseCompartment [] = Nothing
parseCompartment (firstCat : rest)
    | Right medium <- parseMedium firstCat
    , not (medium == NaturalResource && any (("Resources" `T.isPrefixOf`) . T.strip) (take 1 rest)) =
        Just (Compartment (mediumText medium) (maybe "" T.strip (listToMaybe rest)) "")
parseCompartment cats@(firstCat : _) =
    let
        -- Level 1 typically contains medium: "Emissions to air", "Emissions to water", etc.
        medium = case drop 1 cats of
            (lvl1 : _) -> extractMedium lvl1
            [] -> extractMedium firstCat
        -- Level 2 is the subcompartment
        subcomp = case drop 2 cats of
            (lvl2 : _) -> extractSubcompartment lvl2
            [] -> ""
     in
        if T.null medium
            then Nothing
            else Just (Compartment medium subcomp "")
  where
    -- Extract medium from "Emissions to air" → "air", "Resources from ground" → "natural resource"
    extractMedium txt
        | "Emissions to air" `T.isPrefixOf` txt = "air"
        | "Emissions to water" `T.isPrefixOf` txt = "water"
        | "Emissions to soil" `T.isPrefixOf` txt = "soil"
        | "Resources" `T.isPrefixOf` txt = "natural resource"
        | "Emissions to fresh water" `T.isPrefixOf` txt = "water"
        | "Emissions to sea water" `T.isPrefixOf` txt = "water"
        | otherwise = T.toLower $ T.strip txt

    -- Extract subcompartment: take the last part after comma or "to X,"
    extractSubcompartment txt
        | "Emissions to air, " `T.isPrefixOf` txt =
            T.strip $ T.drop (T.length "Emissions to air, ") txt
        | "Emissions to water, " `T.isPrefixOf` txt =
            T.strip $ T.drop (T.length "Emissions to water, ") txt
        | "Emissions to soil, " `T.isPrefixOf` txt =
            T.strip $ T.drop (T.length "Emissions to soil, ") txt
        | "Emissions to " `T.isPrefixOf` txt =
            T.strip $ T.drop (T.length "Emissions to ") txt
        | "Immaterial emission, " `T.isPrefixOf` txt =
            T.strip $ T.drop (T.length "Immaterial emission, ") txt
        | "Resources " `T.isPrefixOf` txt =
            T.strip $ T.drop (T.length "Resources ") txt
        | otherwise = T.toLower $ T.strip txt
