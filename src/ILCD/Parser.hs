{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Parse ILCD process datasets into Volca's SimpleDatabase.

ILCD packages have structure: ILCD/{processes/, flows/, flowproperties/, unitgroups/}
This module parses all four to build a complete activity database.
-}
module ILCD.Parser (
    parseILCDDirectory,
    parseProcessXML,
    ReadParameters (..),
    readParameters,
    lineReading,
    formulaSaid,
    ILCDProcessRaw (..),
    ILCDExchangeRaw (..),
    ILCDDirection (..),
    buildSupplierIndex,
    ILCDProducer (..),
    ReferenceSide (..),
    fixActivityExchanges,
    propertyReferenceUnits,
    FlowClass (..),
    classifyFlowType,
) where

import Amount (readAmount, refusingUnread)
import Builtin (BuiltinTable (..), builtinContent)
import Control.Applicative ((<|>))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.DeepSeq (NFData (..), force)
import Control.Exception (evaluate)
import Control.Monad (foldM, forM_, guard, unless, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Char (isAlpha, isAlphaNum, isAscii)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight, isLeft, lefts, partitionEithers)
import Data.Function (on)
import Data.Indexing (groupInOrder)
import Data.List (find, groupBy, sortOn, uncons)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Maybe
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUID5
import Database.Allocation (Allocating (..), allocate, productsMade)
import Network.HTTP.Types.URI (urlDecode)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))
import Text.Printf (printf)
import UnitConversion (UnitConfig)
import qualified Xeno.SAX as X

import Database.Upload (DatabaseFormat (..), referenceConventionOf)
import EcoSpold.Common (bsToText, decodeNumericRefs, decodeXmlEntities, distributeFiles, isElement, pickComment)
import qualified Expr
import ILCD.Common (Claimed (..), CommentParts (..), Indexed (..), commentParts, latestByUUID, listXMLFiles, readILCDFile, schemaPercent, unreadLine)
import ILCD.DataQualityRating (StatedRating (..), readRatings)
import ILCD.LifeCycleModel (Connected (..), LineKey, ModelRaw, firstChoices, lineKeyOf, parseModelXML, productSystems)
import ILCD.Parameters (Spread (..), ilcdNames, statedUncertainty, uncertaintyOf)
import Method.FlowResolver (ILCDFlowInfo (..), parseFlowDirectory)
import qualified Method.Types as MT
import Progress (ProgressLevel (..), reportColdLoad, reportProgress)
import Types hiding (Spread)
import qualified Types (Spread)

-- | Raw parsed ILCD process (before conversion to Volca types)
data ILCDProcessRaw = ILCDProcessRaw
    { iprUUID :: !UUID
    , iprName :: !Text
    , iprLocation :: !Text
    , iprRefFlowIdx :: !Int -- dataSetInternalID of reference exchange
    , iprExchanges :: ![ILCDExchangeRaw]
    , iprClassifications :: !(M.Map Text Text)
    , iprProcessType :: !Text -- ILCD <typeOfDataSet> value (e.g. "Unit process, single operation"); "" when absent
    , iprLastRevised :: !(Maybe Day) -- dateOfLastRevision, else dataEntryBy/timeStamp, the last time the dataset was saved
    , iprUnreadDates :: ![Text] -- each of those two dates that does not read, naming its field
    , iprStaleComments :: ![Int] -- the dataSetInternalID of each line whose whole comment no longer goes with the one shown, which is kept
    , iprDocumentation :: ![DocSection] -- its technology and time period, then the source datasets it cites, one section per role
    , iprDescription :: ![Text] -- the general comment of its dataSetInformation, by paragraphs
    , iprEdition :: !EditionReading -- its reference year, the year it is valid until and its version
    , iprParameters :: ![ILCDParameterRaw] -- its <mathematicalRelations>, in the file's order
    , iprSpreadsUnread :: ![(Int, Text)] -- the exchanges whose distribution does not read, by internal ID, and why
    , iprFieldsUnread :: ![Text] -- the fields that state a value their reader does not know, each with its exchange or parameter
    , iprQuality :: !QualityRating -- the rating of the Environmental Footprint's extension, each criterion that reads
    , iprRatingsUnread :: ![Text] -- each criterion of that rating that does not read, and why
    }

-- | One @<variableParameter>@, as its fields state it.
data ILCDParameterRaw = ILCDParameterRaw
    { iparName :: !Text
    , iparFormula :: !(Maybe Text)
    , iparMean :: !(Maybe Double)
    , iparMinimum :: !(Maybe Double)
    , iparMaximum :: !(Maybe Double)
    , iparDistribution :: !Text
    , iparDeviation :: !(Maybe Text)
    , iparComment :: !Text
    }

-- | A parameter whose fields are yet to come.
noParameter :: ILCDParameterRaw
noParameter = ILCDParameterRaw "" Nothing Nothing Nothing Nothing "" Nothing ""

-- | The whole text of a line's comment, which the engine keeps in the line's extension slot when it cuts the comment.
newtype KeptWhole = KeptWhole Text

{- | A line's comment, given the one shown and the whole text the extension
slot keeps: the whole text while the comment shown is its beginning, and
otherwise (Left) the comment shown, since a tool that edits the comment may
keep the extension it does not read.
-}
wholeComment :: Maybe Text -> Maybe KeptWhole -> Either (Maybe Text) (Maybe Text)
wholeComment shown Nothing = Right shown
wholeComment shown (Just (KeptWhole whole)) = case commentParts whole of
    Cut{cpShown} | shown == Just cpShown -> Right (Just whole)
    _ -> Left shown

{- | Which way one exchange goes, as its @exchangeDirection@ element spells it.

Two constructors rather than the element's own text, because the file states the
direction once per exchange and a large process states it tens of thousands of
times: holding the word costs more than holding the fact, and every one of those
words is one of two.
-}
data ILCDDirection = DirectionInput | DirectionOutput
    deriving (Eq, Show)

-- | The direction an @exchangeDirection@ element states, in either case, or 'Nothing' for anything else.
readDirection :: Text -> Maybe ILCDDirection
readDirection written = case T.toCaseFold written of
    "input" -> Just DirectionInput
    "output" -> Just DirectionOutput
    _ -> Nothing

data ILCDExchangeRaw = ILCDExchangeRaw
    { ierInternalId :: !Int
    , ierFlowRef :: !UUID -- its flow, by the identity 'flowIdentity' gives the reference
    , ierDirection :: !(Maybe ILCDDirection)
    , ierAmount :: !Double
    , ierLocation :: !Text
    , ierComment :: !(Maybe Text) -- per-exchange <common:generalComment>
    , ierShare :: !(Maybe Double) -- <allocation allocatedFraction>, in percent, when the exchange allocates to itself
    , ierVariable :: !(Maybe Text) -- <referenceToVariable>, the parameter the amount is
    , ierMean :: !(Maybe Double) -- <meanAmount>, what that parameter is multiplied by
    , ierStated :: !Bool -- whether <resultingAmount> is given; without it 'ierAmount' is the mean amount
    , ierSpread :: !(Maybe Types.Spread) -- the distribution its fields state around its mean amount, in factors of it
    }

{- | Parse an ILCD directory into a SimpleDatabase.
Expects subdirectories: processes/, flows/, flowproperties/, unitgroups/
-}
parseILCDDirectory :: UnitConfig -> FileReading -> FilePath -> IO (Either Text SimpleDatabase)
parseILCDDirectory unitConfig key dir = runExceptT $ do
    liftIO $ reportProgress Info $ "Loading ILCD database from: " ++ dir

    -- Step 1: Parse unit groups and flow properties (small, sequential)
    unitGroupMap <- ExceptT $ parseUnitGroups (dir </> "unitgroups")
    flowPropMap <- ExceptT $ parseFlowProperties (dir </> "flowproperties")
    liftIO $ reportProgress Info $ printf "Parsed %d unit groups, %d flow properties" (M.size unitGroupMap) (M.size flowPropMap)

    -- Step 2: Parse flows (reuse FlowResolver, parallel + cached)
    flowInfoMap <- ExceptT $ parseFlowDirectory (dir </> "flows")
    liftIO $ reportProgress Info $ printf "Parsed %d flows" (M.size flowInfoMap)

    -- Step 3: Build TechFlowDB, BioFlowDB, WasteFlowDB and UnitDB from parsed data
    let (techFlowDB, bioFlowDB, wasteFlowDB, unitDB) = buildFlowAndUnitDB flowInfoMap flowPropMap unitGroupMap
    liftIO $ mapM_ (reportProgress Warning . T.unpack) (unplaceableMedia flowInfoMap)

    -- Step 4: Parse process XMLs in parallel, each into its activities
    processFiles <- liftIO $ listXMLFiles (dir </> "processes")
    liftIO $ reportProgress Info $ printf "Parsing %d ILCD process files..." (length processFiles)
    liftIO reportColdLoad
    let alloc = Allocating{alKey = fileReadingKey key, alUnitConfig = unitConfig, alUnitDB = unitDB}
    -- What each file left out of its edition stays beside its activities, for one warning once the superseded files are gone.
    claimedProcesses <- liftIO $ parseProcessFilesParallel (processRead flowInfoMap (keyedActivities alloc flowInfoMap techFlowDB bioFlowDB wasteFlowDB)) processFiles
    claimed <- ExceptT (oneDataSetPerUUID claimedProcesses)
    processes <- except (first T.pack (refusingUnread (concatMap prFieldsUnread (M.elems claimed)) claimed))
    liftIO $ mapM_ (reportProgress Warning . T.unpack) (editionWarning (map prLeftOut (M.elems processes)))
    -- One line each for the directory: a package can hold thousands of such exchanges.
    liftIO $ warnOfFirst "exchanges state a distribution that does not read, and keep a fixed amount" (foldMap prSpreadsUnread (M.elems processes))
    liftIO $ warnOfFirst "exchanges state no amount, and count for nothing" (foldMap prAmountless (M.elems processes))
    liftIO $ warnOfFirst "exchanges point at a flow the package does not describe, and are read as products without a name" (foldMap prFlowless (M.elems processes))
    liftIO $ warnOfFirst "processes are given per unknown, since the package does not say the unit of their product" (told [activityName act | p <- M.elems processes, (_, act) <- prKeyed p, activityUnit act == "unknown", any exchangeIsReference (nonPlainExchanges act)])

    liftIO $ reportProgress Info $ printf "Parsed %d processes" (M.size processes)

    -- Step 5: Build ActivityMap
    let activityMap = buildActivityMap (M.map prKeyed processes)
        -- The names a model's values must be looked up under, as each process's parameters were read.
        renamed = M.map prRenamed processes

    literature <- ExceptT $ parseSources (dir </> "sources")
    models <- liftIO $ readModels (dir </> "lifecyclemodels")

    -- Step 6: Fix supplier links (name-based, like SimaPro)
    let techFlows = withWasteReferences wasteFlowDB activityMap techFlowDB
        bioFlows = withFinalWastes wasteFlowDB activityMap bioFlowDB
        simpleDb = SimpleDatabase activityMap techFlows bioFlows wasteFlowDB unitDB noDocumentation{dbdocLiterature = literature} M.empty [] (referenceConventionOf ILCDProcess)
    fixedDb <- liftIO $ fixILCDActivityLinks renamed models simpleDb
    liftIO $
        reportProgress Info $
            printf
                "ILCD database loaded: %d activities, %d tech flows, %d bio flows, %d units"
                (M.size $ sdbActivities fixedDb)
                (M.size $ sdbTechFlows fixedDb)
                (M.size $ sdbBioFlows fixedDb)
                (M.size $ sdbUnits fixedDb)
    return fixedDb

-- | Lines to warn about: how many, and the first by name. A package can hold millions, so the others are not kept.
data Told = Told {toldLines :: !Int, toldFirst :: !Text}

instance Semigroup Told where
    a <> b = Told (toldLines a + toldLines b) (toldFirst a)

instance NFData Told where
    rnf (Told _ _) = ()

-- | The lines named, or nothing when there are none.
told :: [Text] -> Maybe Told
told named = Told (length named) <$> Data.Maybe.listToMaybe named

-- | One warning for all the lines told.
warnOfFirst :: String -> Maybe Told -> IO ()
warnOfFirst what = mapM_ (\t -> reportProgress Warning (show (toldLines t) <> " " <> what <> "; the first, " <> T.unpack (toldFirst t)))

{- | Read a directory of one kind of ILCD dataset into one value per UUID,
saying which files a newer version superseded and refusing when two files
declare one dataset at the same version, or when a file does not read.
-}
readDataSets :: FilePath -> (BS.ByteString -> Maybe (UUID, a)) -> IO (Either Text (M.Map UUID a))
readDataSets dir parse = oneDataSetPerUUID =<< claimsIn dir parse

-- | 'readDataSets', handing back the superseded files and those that do not read rather than saying or refusing them.
readIndexed :: FilePath -> (BS.ByteString -> Maybe (UUID, a)) -> IO (Either Text (Indexed a))
readIndexed dir parse = latestByUUID =<< claimsIn dir parse

-- | The dataset each file of the directory declares, with its file; the path alone of a file that does not read.
claimsIn :: FilePath -> (BS.ByteString -> Maybe (UUID, a)) -> IO [Either FilePath (Claimed a)]
claimsIn dir parse = do
    files <- listXMLFiles dir
    mapM (\f -> maybe (Left f) (Right . uncurry (Claimed f)) . (parse =<<) <$> readILCDFile f) files

{- | One dataset per UUID out of what a directory was read as, saying which
files a newer version superseded. A file that does not read is refused: the
inventories would be computed without it.
-}
oneDataSetPerUUID :: [Either FilePath (Claimed a)] -> IO (Either Text (M.Map UUID a))
oneDataSetPerUUID claims = do
    outcome <- latestByUUID claims
    case outcome of
        Left err -> return (Left err)
        Right indexed -> do
            mapM_ (reportProgress Warning . T.unpack) (ixSuperseded indexed)
            return (maybe (Right (ixByUUID indexed)) Left (unreadLine (ixUnread indexed)))

-- | Say which files a newer version superseded, and which do not read.
sayLeftOut :: Indexed a -> IO ()
sayLeftOut indexed = mapM_ (reportProgress Warning . T.unpack) (ixSuperseded indexed <> Data.Maybe.maybeToList (unreadLine (ixUnread indexed)))

--------------------------------------------------------------------------------
-- Unit Groups: unitGroupUUID → (refUnitName, refUnitInternalId)
--------------------------------------------------------------------------------

parseUnitGroups :: FilePath -> IO (Either Text (M.Map UUID (Text, Int)))
parseUnitGroups dir = readDataSets dir parseUnitGroupXML

data UGState = UGState
    { ugUUID :: !Text
    , ugRefIdx :: !Int
    , ugUnits :: ![(Int, Text)]
    , ugCurId :: !Int
    , ugCurName :: !Text
    , ugInUnit :: !Bool
    , ugNumberUnread :: !Bool -- a number saying which unit is the reference does not read
    , ugTextAccum :: ![BS.ByteString]
    }

parseUnitGroupXML :: BS.ByteString -> Maybe (UUID, (Text, Int))
parseUnitGroupXML bytes =
    case X.fold openTag attr endOpen txt closeTag cdata (UGState "" 0 [] (-1) "" False False []) bytes of
        Left _ -> Nothing
        Right s -> do
            guard (not (ugNumberUnread s))
            uuid <- UUID.fromText (ugUUID s)
            name <- lookup (ugRefIdx s) (ugUnits s)
            Just (uuid, (name, ugRefIdx s))
  where
    openTag s tag
        | isElement tag "unit" = s{ugInUnit = True, ugTextAccum = [], ugCurId = -1, ugCurName = ""}
        | otherwise = s{ugTextAccum = []}

    attr s name value
        | isElement name "dataSetInternalID" && ugInUnit s =
            either (const s{ugNumberUnread = True}) (maybe s (\n -> s{ugCurId = n})) (statedAs wholeNumber (bsToText value))
        | otherwise = s

    endOpen s _ = s

    txt s content =
        let trimmed = BS.dropWhile (== 32) $ BS.dropWhileEnd (== 32) content
         in if BS.null trimmed then s else s{ugTextAccum = trimmed : ugTextAccum s}

    closeTag s tag
        | isElement tag "UUID" && T.null (ugUUID s) =
            s{ugUUID = accum s, ugTextAccum = []}
        | isElement tag "referenceToReferenceUnit" =
            let closed = s{ugTextAccum = []}
             in either (const closed{ugNumberUnread = True}) (maybe closed (\n -> closed{ugRefIdx = n})) (statedAs wholeNumber (accum s))
        | isElement tag "name" && ugInUnit s =
            s{ugCurName = accum s, ugTextAccum = []}
        | isElement tag "unit" =
            s
                { ugInUnit = False
                , ugTextAccum = []
                , ugUnits = (ugCurId s, ugCurName s) : ugUnits s
                }
        | otherwise = s{ugTextAccum = []}

    cdata = txt
    accum s = T.strip $ T.concat $ reverse $ map bsToText (ugTextAccum s)

{- | Each flow property's reference unit, by name, in an ILCD package whose
@flowproperties/@ and @unitgroups/@ are in the directory given, with a line
per file a newer version superseded and the files that do not read; none for a
package without them, which then states no flow's unit.
-}
propertyReferenceUnits :: FilePath -> IO (Either Text (Indexed Text))
propertyReferenceUnits dir = runExceptT $ do
    unitGroups <- ExceptT $ readIfPresent parseUnitGroupXML (dir </> "unitgroups")
    properties <- ExceptT $ readIfPresent parseFlowPropertyXML (dir </> "flowproperties")
    pure
        Indexed
            { ixByUUID = M.mapMaybe (fmap fst . (`M.lookup` ixByUUID unitGroups)) (ixByUUID properties)
            , ixSuperseded = ixSuperseded unitGroups <> ixSuperseded properties
            , ixUnread = ixUnread unitGroups <> ixUnread properties
            }
  where
    readIfPresent :: (BS.ByteString -> Maybe (UUID, a)) -> FilePath -> IO (Either Text (Indexed a))
    readIfPresent parse sub = doesDirectoryExist sub >>= \present -> if present then readIndexed sub parse else pure (Right (Indexed M.empty [] []))

--------------------------------------------------------------------------------
-- Flow Properties: flowPropertyUUID → unitGroupUUID
--------------------------------------------------------------------------------

parseFlowProperties :: FilePath -> IO (Either Text (M.Map UUID UUID))
parseFlowProperties dir = readDataSets dir parseFlowPropertyXML

data FPState = FPState
    { fpUUID :: !Text
    , fpUnitGroupRef :: !Text
    , fpInQuantRef :: !Bool
    , fpTextAccum :: ![BS.ByteString]
    }

parseFlowPropertyXML :: BS.ByteString -> Maybe (UUID, UUID)
parseFlowPropertyXML bytes =
    case X.fold openTag attr endOpen txt closeTag cdata (FPState "" "" False []) bytes of
        Left _ -> Nothing
        Right s -> (,) <$> UUID.fromText (fpUUID s) <*> UUID.fromText (fpUnitGroupRef s)
  where
    openTag s tag
        | isElement tag "quantitativeReference" = s{fpInQuantRef = True, fpTextAccum = []}
        | otherwise = s{fpTextAccum = []}

    attr s name value
        | fpInQuantRef s && isElement name "refObjectId" && T.null (fpUnitGroupRef s) =
            s{fpUnitGroupRef = bsToText value}
        | otherwise = s

    endOpen s _ = s

    txt s content =
        let trimmed = BS.dropWhile (== 32) $ BS.dropWhileEnd (== 32) content
         in if BS.null trimmed then s else s{fpTextAccum = trimmed : fpTextAccum s}

    closeTag s tag
        | isElement tag "UUID" && T.null (fpUUID s) =
            s{fpUUID = accum s, fpTextAccum = []}
        | isElement tag "quantitativeReference" =
            s{fpInQuantRef = False, fpTextAccum = []}
        | otherwise = s{fpTextAccum = []}

    cdata = txt
    accum s = T.strip $ T.concat $ reverse $ map bsToText (fpTextAccum s)

--------------------------------------------------------------------------------
-- Sources: the publications, reports and pictures the processes cite
--------------------------------------------------------------------------------

{- | The sources a package documents, as its literature. A package without a
@sources/@ directory documents none.

Pictures, data set formats and compliance systems are left out: a logo, the
ILCD format or a conformity scheme is cited by every dataset of a package and
says nothing about where its numbers come from. No amount depends on a source,
so one that does not read is said and left out.
-}
parseSources :: FilePath -> IO (Either Text [LibraryDocument])
parseSources dir = do
    present <- doesDirectoryExist dir
    if present
        then readIndexed dir parseSourceXML >>= traverse documented
        else pure (Right [])
  where
    documented :: Indexed LibraryDocument -> IO [LibraryDocument]
    documented indexed = do
        sayLeftOut indexed
        pure (S.toList (S.fromList (filter worthReading (M.elems (ixByUUID indexed)))))

    worthReading :: LibraryDocument -> Bool
    worthReading d = documentCategory d `notElem` ["Images", "Data set formats", "Compliance systems"]

data SrcState = SrcState
    { srcUUID :: !Text
    , srcName :: !(Maybe (Text, Text))
    , srcClasses :: ![Text]
    , srcCitation :: !Text
    , srcComment :: !(Maybe (Text, Text))
    , srcFiles :: ![Text]
    , srcLang :: !Text
    , srcInFile :: !Bool
    , srcTextAccum :: ![BS.ByteString]
    }

{- | One source dataset as a literature entry: its short name, its class, then
its citation and its description, each a section when it says something. A file
it points at inside the package is listed by its path there, to be served; an
address, or a path leading out of the package, stays a link to read.
-}
parseSourceXML :: BS.ByteString -> Maybe (UUID, LibraryDocument)
parseSourceXML bytes =
    case X.fold openTag attr endOpen txt closeTag cdata (SrcState "" Nothing [] "" Nothing [] "" False []) bytes of
        Left _ -> Nothing
        Right s -> do
            uuid <- UUID.fromText (srcUUID s)
            (_, name) <- srcName s
            let (links, files) = partitionEithers (map packagePath (reverse (srcFiles s)))
            pure
                ( uuid
                , LibraryDocument
                    { documentName = name
                    , documentCategory = T.intercalate "/" (reverse (srcClasses s))
                    , documentSections =
                        [ DocSection label text
                        | (label, text) <-
                            [ ("Citation", srcCitation s)
                            , ("Description", maybe "" snd (srcComment s))
                            , ("Link", T.intercalate "\n" links)
                            ]
                        , not (T.null text)
                        ]
                    , documentFiles = files
                    }
                )
  where
    openTag s tag = s{srcLang = "", srcInFile = isElement tag "referenceToDigitalFile", srcTextAccum = []}

    attr s name value
        | isElement name "xml:lang" = s{srcLang = bsToText value}
        | isElement name "uri" && srcInFile s = s{srcFiles = bsToText value : srcFiles s}
        | otherwise = s

    endOpen s _ = s

    txt s content = s{srcTextAccum = content : srcTextAccum s}

    closeTag s tag
        | isElement tag "UUID" && T.null (srcUUID s) = s{srcUUID = accum s}
        | isElement tag "shortName" = s{srcName = pickComment (srcName s) (srcLang s) (accum s)}
        | isElement tag "class" = s{srcClasses = accum s : srcClasses s}
        | isElement tag "sourceCitation" = s{srcCitation = accum s}
        | isElement tag "sourceDescriptionOrComment" = s{srcComment = pickComment (srcComment s) (srcLang s) (accum s)}
        | otherwise = s

    cdata = txt

    -- Numeric references resolved before the named ones, so an escaped
    -- literal (@&amp;#13;@) stays the text it was written as.
    accum :: SrcState -> Text
    accum s = T.strip $ decodeXmlEntities $ decodeNumericRefs $ TE.decodeUtf8 $ BS.concat $ reverse (srcTextAccum s)

{- | Where a file a source dataset points at sits in the package, written from
the package's root with forward slashes, or the address itself when it is not
a file of the package: a web address, an absolute path (a Windows one
included), or one climbing out.

The source dataset lives in @sources/@, so its paths start from there. The
schema types the attribute as a URI, so a space may come percent-encoded.
-}
packagePath :: Text -> Either Text Text
packagePath uri
    | "://" `T.isInfixOf` uri || "/" `T.isPrefixOf` path || ":" `T.isPrefixOf` T.drop 1 path = Left uri
    | otherwise = maybe (Left uri) (Right . T.intercalate "/" . reverse) (foldM step [] ("sources" : T.splitOn "/" path))
  where
    path :: Text
    path = T.replace "\\" "/" (TE.decodeUtf8Lenient (urlDecode False (TE.encodeUtf8 uri)))

    step :: [Text] -> Text -> Maybe [Text]
    step dirs part
        | part `elem` ["", "."] = Just dirs
        | part == ".." = snd <$> uncons dirs
        | otherwise = Just (part : dirs)

--------------------------------------------------------------------------------
-- Build FlowDB and UnitDB from ILCD data
--------------------------------------------------------------------------------

{- | One line per medium the flow files name that this engine cannot place.

An ILCD category tree is open: 'Method.FlowResolver.parseCompartment' lowercases
whatever level 1 holds when it recognises none of its phrasings, and
'placed' places it only where the compartment table the binary carries does, as
land use. A flow placed neither way loads without a compartment, which costs it
every characterization factor, so the word that did it is named rather than
dropped.
-}
unplaceableMedia :: M.Map UUID ILCDFlowInfo -> [Text]
unplaceableMedia flowInfoMap =
    [ T.pack (unknownMedium got) <> ", on " <> T.pack (show n) <> " ILCD flow(s)"
    | (got, n) <- M.toList (M.fromListWith (+) [(got, 1 :: Int) | got <- refused])
    ]
  where
    refused :: [Text]
    refused =
        [ got
        | info <- M.elems flowInfoMap
        , Just stated <- [ilcdCompartment info]
        , Left got <- [placed stated]
        ]

{- | Where a flow sits, from the medium and subcompartment its categories give.
The method-side reader carries the medium as text, which names a medium as a
database does ("Emissions to air" read as air) except for categories of their
own, as land use, which the compartment table the engine ships places: under
natural resource, in land. A medium read as one keeps its subcompartment, so
no flow moves that already had a place.
-}
placed :: MT.Compartment -> Either Text Compartment
placed stated = direct stated <> direct (MT.normalizeCompartment shippedCompartments stated)
  where
    direct :: MT.Compartment -> Either Text Compartment
    direct (MT.Compartment m sc _) = (\medium -> Compartment medium (if T.null sc then Nothing else Just sc)) <$> parseMedium m

{- | The compartment table the binary carries. Reading places a flow by it, never
by a table a configuration names, so a database reads the same on every engine.
-}
shippedCompartments :: MT.CompartmentMap
shippedCompartments = fromRight mempty (MT.buildCompartmentMapFromCSV (builtinContent BuiltinCompartments))

buildFlowAndUnitDB ::
    M.Map UUID ILCDFlowInfo ->
    M.Map UUID UUID -> -- flowProperty UUID → unitGroup UUID
    M.Map UUID (Text, Int) -> -- unitGroup UUID → (refUnitName, refIdx)
    (TechFlowDB, BioFlowDB, WasteFlowDB, UnitDB)
buildFlowAndUnitDB flowInfoMap fpMap ugMap = (techFlows, bioFlows, wasteFlows, allUnits)
  where
    -- Partition flows by type at construction time. ILCD's standard flowType
    -- enumeration includes "Elementary flow", "Product flow", "Waste flow",
    -- "Other flow", and "Impact category". Everything that is neither
    -- elementary nor explicit-waste lands in the technosphere bucket.
    techFlows = M.fromList [(uuid, mkTechFlow uuid info) | (uuid, info) <- M.toList flowInfoMap, classify info == TechClass]
    bioFlows = M.fromList [(uuid, mkBioFlow uuid info) | (uuid, info) <- M.toList flowInfoMap, classify info == BioClass]
    wasteFlows = M.fromList [(uuid, mkWasteFlow uuid info) | (uuid, info) <- M.toList flowInfoMap, classify info == WasteClass]

    classify = classifyFlowType . ilcdFlowType

    -- Collect all unique units (keyed by unitGroup UUID)
    allUnits =
        M.fromList
            [ (ugId, Unit ugId uName uName "")
            | (ugId, (uName, _)) <- M.toList ugMap
            ]

    mkTechFlow uuid info =
        TechnosphereFlow
            { tfId = uuid
            , tfName = ilcdBaseName info
            , tfUnitId = resolveUnit info
            , tfSynonyms = M.empty
            , tfCAS = ilcdCAS info
            , tfSubstanceId = Nothing
            }

    mkBioFlow uuid info =
        BiosphereFlow
            { bfId = uuid
            , bfName = ilcdBaseName info
            , bfUnitId = resolveUnit info
            , bfSynonyms = M.empty
            , bfCAS = ilcdCAS info
            , bfSubstanceId = Nothing
            , bfCompartment = toCompartment (ilcdCompartment info)
            }

    mkWasteFlow uuid info =
        WasteFlow
            { wfId = uuid
            , wfName = ilcdBaseName info
            , wfUnitId = resolveUnit info
            , wfSynonyms = M.empty
            , wfCAS = ilcdCAS info
            , wfSubstanceId = Nothing
            }

    -- A flow whose categories 'placed' cannot place is left without a
    -- compartment rather than with one nothing can bucket.
    toCompartment = (either (const Nothing) Just . placed =<<)

    resolveUnit info =
        Data.Maybe.fromMaybe UUID.nil $
            ilcdFlowPropertyRef info >>= (`M.lookup` fpMap) >>= \ugId ->
                ugId <$ M.lookup ugId ugMap -- use unitGroup UUID as unit key

{- | ILCD flow classification: drives the partition of the flow tables, and the
shape of an exchange in buildActivity once its role is known.
-}
data FlowClass = TechClass | BioClass | WasteClass
    deriving (Eq)

{- | Classify an ILCD @flowType@ string. Tolerates whitespace and casing
variants ("Elementary flow", "ELEMENTARY_FLOW", "  waste  flow ", …) –
ILCD exporters in the wild are not strict about either, and the standard
enumeration values differ between ILCD 1.1 and newer formats. Anything
unrecognized lands in the technosphere bucket, matching the partition's
"product/other" default arm.
-}
classifyFlowType :: Text -> FlowClass
classifyFlowType raw =
    case T.unwords (T.words (T.toLower (T.replace "_" " " raw))) of
        "elementary flow" -> BioClass
        "waste flow" -> WasteClass
        _ -> TechClass

{- | Whether an ILCD @typeOfDataSet@ says LCI result: an inventory aggregated to
the boundary of its system, rather than a unit process.
-}
isLciResult :: Text -> Bool
isLciResult raw = T.unwords (T.words (T.toLower raw)) == "lci result"

{- | The product table, with each waste flow a treatment declares as its
reference: that is its product, as in EcoSpold 2. The flow stays in the waste
table, where a waste sent to treatment from another database finds it. Each
kind is looked up in its own table, so one flow in two of them is two readings,
not a clash.
-}
withWasteReferences :: WasteFlowDB -> ActivityMap -> TechFlowDB -> TechFlowDB
withWasteReferences wastes activities techs = M.union techs (asProduct <$> M.restrictKeys wastes references)
  where
    references :: S.Set UUID
    references = S.fromList [exchangeFlowId ex | act <- M.elems activities, ex <- nonPlainExchanges act, exchangeIsReference ex]

    asProduct :: WasteFlow -> TechnosphereFlow
    asProduct w = TechnosphereFlow{tfId = wfId w, tfName = wfName w, tfUnitId = wfUnitId w, tfSynonyms = wfSynonyms w, tfCAS = wfCAS w, tfSubstanceId = wfSubstanceId w}

-- | The biosphere table, with each waste flow an LCI result gives out, read as an elementary flow of medium Waste.
withFinalWastes :: WasteFlowDB -> ActivityMap -> BioFlowDB -> BioFlowDB
withFinalWastes wastes activities bios = M.union bios (asElementary <$> M.restrictKeys wastes given)
  where
    given :: S.Set UUID
    given = S.fromList [flow | act <- M.elems activities, (flow, _) <- elementaryLinesWith const act]

    asElementary :: WasteFlow -> BiosphereFlow
    asElementary w = BiosphereFlow{bfId = wfId w, bfName = wfName w, bfUnitId = wfUnitId w, bfSynonyms = wfSynonyms w, bfCAS = wfCAS w, bfSubstanceId = wfSubstanceId w, bfCompartment = Just (Compartment Waste Nothing)}

--------------------------------------------------------------------------------
-- Process XML Parsing
--------------------------------------------------------------------------------

{- | The pool's own copy of a code, adding it when the pool holds none. Equal
codes then share one string instead of one per exchange, which is what a file
writing the same location on every line of a process costs otherwise.
-}
pooled :: Text -> M.Map Text Text -> (Text, M.Map Text Text)
pooled t pool = case M.lookup t pool of
    Just held -> (held, pool)
    Nothing -> (t, M.insert t t pool)

-- | An exchange's distribution before its fields are read: none.
unstated :: Spread
unstated = Spread "" Nothing Nothing Nothing

data ProcState = ProcState
    { psUUID :: !Text
    , psBaseName :: !Text
    , psLocation :: !Text
    , psRefFlowIdx :: !Int
    , psExchanges :: ![ILCDExchangeRaw]
    , psInExchange :: !Bool
    , psSpreadsUnread :: ![(Int, Text)] -- the exchanges so far whose distribution does not read, reversed
    , psFieldsUnread :: ![Text] -- the fields so far that state a value their reader does not know, reversed
    , psExSpread :: !Spread -- the distribution the open exchange's fields state, as written
    , psExInternalId :: !Int
    , psInFlowRef :: !Bool -- inside the reference to the exchange's flow, as an exchange refers to its data source by the same attribute
    , psExFlowRef :: !Text
    , psExDirection :: !(Maybe ILCDDirection)
    , psExResulting :: !(Maybe Double)
    , psExLocation :: !Text
    , psLocationPool :: !(M.Map Text Text)
    {- ^ The location codes this file has stated, each held once. A process
    states one per exchange and a handful of distinct ones between them.
    -}
    , psExComment :: !(Maybe (Text, Text))
    {- ^ (xml:lang, comment text) for the open `<exchange>`. English wins;
    otherwise first non-empty. Reset on each `<exchange>` open.
    -}
    , psExFullText :: !(Maybe KeptWhole)
    -- ^ The whole comment of the open `<exchange>`, which the engine writes in its extension slot when the comment is cut ('commentParts').
    , psExExactShare :: !(Maybe Double)
    -- ^ The share of the open `<exchange>` the engine writes whole in its extension slot when the schema's percentage rounds it ('schemaPercent').
    , psStaleComments :: ![Int]
    , psExAllocations :: ![(Int, Double)]
    {- ^ Every (internalReferenceToCoProduct, allocatedFraction) of the open
    `<exchange>`. All of them, because how many there are is what says
    which of the format's two meanings the file is using.
    -}
    , psAllocRef :: !(Maybe Int)
    {- ^ The attributes of one `<allocation>` arrive separately, so they are
    paired at its close.
    -}
    , psAllocFraction :: !(Maybe Double)
    , psPendingCommentLang :: !Text
    {- ^ xml:lang on the currently-open `<common:generalComment>`. Reset
    on every comment open.
    -}
    , psTextAccum :: ![BS.ByteString]
    , psInName :: !Bool
    , psClassifications :: !(M.Map Text Text)
    , psPendingClassName :: !Text
    , psInClass :: !Bool
    , psProcessType :: !Text -- ILCD <typeOfDataSet>, or the <processType> of older exports (empty when absent)
    , psTimeStamp :: !Text -- <common:timeStamp> text (empty when absent)
    , psCitation :: !(Maybe Text)
    -- ^ The section the open citation of a source dataset belongs to.
    , psCitedName :: !(Maybe (Text, Text))
    -- ^ (xml:lang, short description) of the open citation, English winning.
    , psExVariable :: !(Maybe Text)
    , psExMean :: !(Maybe Double)
    , psParameter :: !(Maybe ILCDParameterRaw)
    -- ^ The open @<variableParameter>@.
    , psParameters :: ![ILCDParameterRaw]
    -- ^ Every parameter closed so far, latest first.
    , psInDataSetInformation :: !Bool
    -- ^ Inside @<dataSetInformation>@, whose general comment describes the process.
    , psDescription :: !(Maybe (Text, Text))
    -- ^ (xml:lang, text) of the process's general comment, English winning.
    , psTechnology :: !(Maybe (Text, Text))
    -- ^ (xml:lang, text) of @<technologyDescriptionAndIncludedProcesses>@, English winning.
    , psTimeDescription :: !(Maybe (Text, Text))
    -- ^ (xml:lang, text) of @<common:timeRepresentativenessDescription>@, English winning.
    , psReferenceYear :: !Text
    , psValidUntil :: !Text
    , psVersion :: !Text -- <common:dataSetVersion>, as written
    , psRevision :: !Text -- <common:dateOfLastRevision>, as written
    , psInRating :: !Bool -- inside the extension's dataSetDataQualityRating, whose names the review's own indicators share
    , psRatingType :: !Text -- the type of the dataQualityRatings open
    , psRatingOpen :: !(Maybe StatedRating) -- the dataQualityRating open
    , psRatings :: ![StatedRating] -- every one closed so far, latest first
    , psCited :: ![DocSection]
    {- ^ Every named citation closed so far, latest first, one source name under
    its section. One that states no short description is left out: it names
    nothing a reader could look for.
    -}
    }

parseProcessXML :: BS.ByteString -> Maybe ILCDProcessRaw
parseProcessXML bytes =
    case X.fold
        openTag
        attr
        endOpen
        txt
        closeTag
        cdata
        ( ProcState
            { psUUID = ""
            , psBaseName = ""
            , psLocation = ""
            , psRefFlowIdx = 0
            , psExchanges = []
            , psInExchange = False
            , psSpreadsUnread = []
            , psFieldsUnread = []
            , psExSpread = unstated
            , psExInternalId = -1
            , psInFlowRef = False
            , psExFlowRef = ""
            , psExDirection = Nothing
            , psExResulting = Nothing
            , psExLocation = ""
            , psLocationPool = M.empty
            , psExComment = Nothing
            , psExFullText = Nothing
            , psExExactShare = Nothing
            , psStaleComments = []
            , psExAllocations = []
            , psAllocRef = Nothing
            , psAllocFraction = Nothing
            , psPendingCommentLang = ""
            , psTextAccum = []
            , psInName = False
            , psClassifications = M.empty
            , psPendingClassName = ""
            , psInClass = False
            , psProcessType = ""
            , psTimeStamp = ""
            , psCitation = Nothing
            , psCitedName = Nothing
            , psExVariable = Nothing
            , psExMean = Nothing
            , psParameter = Nothing
            , psParameters = []
            , psInDataSetInformation = False
            , psDescription = Nothing
            , psTechnology = Nothing
            , psTimeDescription = Nothing
            , psReferenceYear = ""
            , psValidUntil = ""
            , psVersion = ""
            , psRevision = ""
            , psCited = []
            , psInRating = False
            , psRatingType = ""
            , psRatingOpen = Nothing
            , psRatings = []
            }
        )
        bytes of
        Left _ -> Nothing
        Right s -> buildProcess s
  where
    openTag s tag
        | isElement tag "dataSetDataQualityRating" = s{psInRating = True, psTextAccum = []}
        | psInRating s && isElement tag "dataQualityRatings" = s{psRatingType = "", psTextAccum = []}
        | psInRating s && isElement tag "dataQualityRating" = s{psRatingOpen = Just (StatedRating (psRatingType s) "" "" ""), psTextAccum = []}
        | isElement tag "exchange" =
            s
                { psInExchange = True
                , psTextAccum = []
                , psExInternalId = -1
                , psExFlowRef = ""
                , psExDirection = Nothing
                , psExResulting = Nothing
                , psExLocation = ""
                , psExComment = Nothing
                , psExFullText = Nothing
                , psExExactShare = Nothing
                , psExAllocations = []
                , psAllocRef = Nothing
                , psAllocFraction = Nothing
                , psExVariable = Nothing
                , psExMean = Nothing
                , psExSpread = unstated
                }
        | isElement tag "referenceToFlowDataSet" = s{psInFlowRef = True, psTextAccum = []}
        | isElement tag "variableParameter" && not (psInExchange s) =
            s{psParameter = Just noParameter, psTextAccum = []}
        | any (isElement tag) ["generalComment", "shortDescription", "technologyDescriptionAndIncludedProcesses", "timeRepresentativenessDescription"] =
            s{psPendingCommentLang = "", psTextAccum = []}
        | isElement tag "dataSetInformation" && not (psInExchange s) =
            s{psInDataSetInformation = True, psTextAccum = []}
        | not (psInExchange s)
        , Just section <- citationSection tag =
            s{psCitation = Just section, psCitedName = Nothing, psTextAccum = []}
        | isElement tag "name" && not (psInExchange s) =
            s{psInName = True, psTextAccum = []}
        | isElement tag "class" && not (psInExchange s) =
            s{psInClass = True, psTextAccum = []}
        | otherwise = s{psTextAccum = []}

    attr s name value
        | Just open <- psRatingOpen s = s{psRatingOpen = Just (ratingAttribute name (bsToText value) open)}
        | psInRating s && isElement name "type" = s{psRatingType = bsToText value}
        | isElement name "name"
        , Just param <- psParameter s =
            s{psParameter = Just param{iparName = bsToText value}}
        | isElement name "dataSetInternalID" && psInExchange s =
            let (stated, unread) = fieldIn "dataSetInternalID" wholeNumber (bsToText value) s
             in s{psExInternalId = Data.Maybe.fromMaybe (psExInternalId s) stated, psFieldsUnread = unread}
        | isElement name "refObjectId" && psInExchange s && psInFlowRef s =
            s{psExFlowRef = bsToText value}
        | isElement name "internalReferenceToCoProduct" && psInExchange s =
            let (stated, unread) = fieldIn "internalReferenceToCoProduct" wholeNumber (bsToText value) s
             in s{psAllocRef = stated, psFieldsUnread = unread}
        | isElement name "allocatedFraction" && psInExchange s =
            let (stated, unread) = fieldIn "allocatedFraction" readAmount (bsToText value) s
             in s{psAllocFraction = stated, psFieldsUnread = unread}
        | isElement name "location" && not (psInExchange s) && T.null (psLocation s) =
            s{psLocation = bsToText value}
        | isElement name "name" && not (psInExchange s) && not (psInName s) =
            s{psPendingClassName = bsToText value}
        | isElement name "xml:lang" =
            -- The language of the multilingual text now open, which its close
            -- reads to pick the best translation. Each of those texts resets it
            -- when it opens, so one element's language never passes to another.
            s{psPendingCommentLang = bsToText value}
        | otherwise = s

    endOpen s _ = s

    txt s content =
        let trimmed = BS.dropWhile (== 32) $ BS.dropWhileEnd (== 32) content
         in if BS.null trimmed then s else s{psTextAccum = trimmed : psTextAccum s}

    closeTag s tag
        | psInRating s && isElement tag "dataQualityRating" = s{psRatings = maybe id (:) (psRatingOpen s) (psRatings s), psRatingOpen = Nothing, psTextAccum = []}
        | isElement tag "dataSetDataQualityRating" = s{psInRating = False, psTextAccum = []}
        | Just param <- psParameter s = parameterField s param tag
        | isElement tag "shortDescription" && Data.Maybe.isJust (psCitation s) =
            s
                { psCitedName = pickComment (psCitedName s) (psPendingCommentLang s) (accum s)
                , psPendingCommentLang = ""
                , psTextAccum = []
                }
        | Just section <- psCitation s
        , citationSection tag == Just section =
            s
                { psCitation = Nothing
                , psCited = maybe id ((:) . DocSection section . snd) (psCitedName s) (psCited s)
                , psTextAccum = []
                }
        -- Under the prefix the engine writes it with: another tool's element of that name is not its own.
        | tag == "volca:fullText" && psInExchange s =
            s{psExFullText = Just (KeptWhole (accum s)), psTextAccum = []}
        | tag == "volca:allocatedFraction" && psInExchange s =
            let (stated, unread) = fieldIn "volca:allocatedFraction" readAmount (accum s) s
             in s{psExExactShare = stated, psFieldsUnread = unread, psTextAccum = []}
        | isElement tag "uncertaintyDistributionType" && psInExchange s =
            s{psExSpread = (psExSpread s){spDistribution = accum s}, psTextAccum = []}
        | isElement tag "minimumAmount" && psInExchange s =
            s{psExSpread = (psExSpread s){spMinimum = readAmount (accum s)}, psTextAccum = []}
        | isElement tag "maximumAmount" && psInExchange s =
            s{psExSpread = (psExSpread s){spMaximum = readAmount (accum s)}, psTextAccum = []}
        | isElement tag "relativeStandardDeviation95In" && psInExchange s =
            s{psExSpread = (psExSpread s){spDeviation = Just (accum s)}, psTextAccum = []}
        | isElement tag "generalComment" && psInExchange s =
            s
                { psExComment = pickComment (psExComment s) (psPendingCommentLang s) (accum s)
                , psPendingCommentLang = ""
                , psTextAccum = []
                }
        | isElement tag "generalComment" && psInDataSetInformation s =
            -- The process's own description. The comment of an impact score,
            -- outside both, is not read.
            s{psDescription = pickComment (psDescription s) (psPendingCommentLang s) (accum s), psPendingCommentLang = "", psTextAccum = []}
        | isElement tag "dataSetInformation" =
            s{psInDataSetInformation = False, psTextAccum = []}
        | isElement tag "technologyDescriptionAndIncludedProcesses" =
            s{psTechnology = pickComment (psTechnology s) (psPendingCommentLang s) (accum s), psPendingCommentLang = "", psTextAccum = []}
        | isElement tag "timeRepresentativenessDescription" =
            s{psTimeDescription = pickComment (psTimeDescription s) (psPendingCommentLang s) (accum s), psPendingCommentLang = "", psTextAccum = []}
        | isElement tag "referenceYear" = s{psReferenceYear = accum s, psTextAccum = []}
        | isElement tag "dataSetValidUntil" = s{psValidUntil = accum s, psTextAccum = []}
        | isElement tag "dataSetVersion" = s{psVersion = accum s, psTextAccum = []}
        | isElement tag "dateOfLastRevision" = s{psRevision = accum s, psTextAccum = []}
        | isElement tag "UUID" && T.null (psUUID s) =
            s{psUUID = accum s, psTextAccum = []}
        | isElement tag "baseName" && psInName s =
            s{psBaseName = accum s, psTextAccum = []}
        | isElement tag "name" && not (psInExchange s) =
            s{psInName = False, psTextAccum = []}
        | isElement tag "referenceToReferenceFlow" =
            let (stated, unread) = fieldIn "referenceToReferenceFlow" wholeNumber (accum s) s
             in s{psRefFlowIdx = Data.Maybe.fromMaybe (psRefFlowIdx s) stated, psFieldsUnread = unread, psTextAccum = []}
        | isElement tag "exchangeDirection" && psInExchange s =
            let (stated, unread) = fieldIn "exchangeDirection" readDirection (accum s) s
             in s{psExDirection = stated, psFieldsUnread = unread, psTextAccum = []}
        | isElement tag "resultingAmount" && psInExchange s =
            let (resulting, unread) = fieldIn "resultingAmount" readAmount (accum s) s
             in s{psExResulting = resulting, psFieldsUnread = unread, psTextAccum = []}
        | isElement tag "meanAmount" && psInExchange s =
            let (mean, unread) = fieldIn "meanAmount" readAmount (accum s) s
             in s{psExMean = mean, psFieldsUnread = unread, psTextAccum = []}
        | isElement tag "referenceToVariable" && psInExchange s =
            s{psExVariable = if T.null (accum s) then Nothing else Just (accum s), psTextAccum = []}
        | isElement tag "location" && psInExchange s =
            let (loc, pool) = pooled (accum s) (psLocationPool s)
             in s{psExLocation = loc, psLocationPool = pool, psTextAccum = []}
        | isElement tag "class" && psInClass s =
            let classVal = accum s
                key = psPendingClassName s
                existing = M.findWithDefault "" key (psClassifications s)
                val = if T.null existing then classVal else existing <> "/" <> classVal
             in s
                    { psClassifications =
                        if T.null classVal
                            then psClassifications s
                            else M.insert key val (psClassifications s)
                    , psInClass = False
                    , psTextAccum = []
                    }
        | isElement tag "classification" =
            s{psPendingClassName = "", psTextAccum = []}
        | (isElement tag "typeOfDataSet" || isElement tag "processType") && not (psInExchange s) && T.null (psProcessType s) =
            -- The schema's <modellingAndValidation><LCIMethodAndAllocation><typeOfDataSet>;
            -- <processType> is what packages this engine wrote before it followed the schema.
            -- A dataset states one type, so the first is the one.
            s{psProcessType = accum s, psTextAccum = []}
        | isElement tag "timeStamp" && not (psInExchange s) =
            s{psTimeStamp = accum s, psTextAccum = []}
        | isElement tag "referenceToFlowDataSet" = s{psInFlowRef = False, psTextAccum = []}
        | isElement tag "allocation" && psInExchange s =
            let paired = (,) <$> psAllocRef s <*> psAllocFraction s
             in s
                    { psExAllocations = maybe (psExAllocations s) (: psExAllocations s) paired
                    , psAllocRef = Nothing
                    , psAllocFraction = Nothing
                    , psTextAccum = []
                    }
        | isElement tag "exchange" =
            let ex =
                    ILCDExchangeRaw
                        { ierInternalId = psExInternalId s
                        , ierFlowRef = flowIdentity s
                        , ierDirection = psExDirection s
                        , ierAmount = amount
                        , ierLocation = psExLocation s
                        , ierComment = either id id comment
                        , ierShare = exactShare (psExExactShare s) <$> soleSelfAllocation (psExInternalId s) (psExAllocations s)
                        , ierVariable = psExVariable s
                        , ierMean = psExMean s
                        , ierStated = Data.Maybe.isJust (psExResulting s)
                        , ierSpread = fromRight Nothing spread
                        }
                amount = Data.Maybe.fromMaybe 0 (psExResulting s <|> psExMean s)
                comment = wholeComment (snd <$> psExComment s) (psExFullText s)
                -- The bounds are amounts of the mean, which a parameter multiplies.
                mean = Data.Maybe.fromMaybe amount (psExMean s)
                spread = statedUncertainty mean (psExSpread s) >>= maybe (Right Nothing) (statedAround mean)
             in s
                    { psInExchange = False
                    , psExchanges = ex : psExchanges s
                    , psStaleComments = [psExInternalId s | isLeft comment] ++ psStaleComments s
                    , psSpreadsUnread = either (\why -> ((psExInternalId s, why) :)) (const id) spread (psSpreadsUnread s)
                    , psTextAccum = []
                    }
        | otherwise = s{psTextAccum = []}

    -- \| The share an exchange declares for itself, and only when it is the
    --    only thing that exchange allocates.
    --
    --    The attribute carries two different meanings in ILCD. One entry pointing
    --    at the exchange itself is the ordinary form: "this product takes this
    --    share of the process". Several entries are the general form, where the
    --    exchange is distributed across the co-products and the entry pointing at
    --    itself is its own share of itself, which is 100 and says nothing about
    --    allocation. Reading that as a declared share would give every product
    --    100 % and hand each one the whole inventory.
    --
    --    So several entries yield no share at all, and the allocation gate refuses
    --    the dataset. Refused is the right answer for a form we cannot represent.

    -- The share kept whole beside the attribute, as long as the attribute is still what it rounds to.
    exactShare :: Maybe Double -> Double -> Double
    exactShare kept shown = case kept of
        Just whole | schemaPercent whole == shown -> whole
        _ -> shown

    soleSelfAllocation :: Int -> [(Int, Double)] -> Maybe Double
    soleSelfAllocation ownId allocations = case allocations of
        [(ref, fraction)] | ref == ownId -> Just fraction
        _ -> Nothing

    -- One field of the open parameter, or the parameter itself closing.
    parameterField s param tag
        | isElement tag "variableParameter" = s{psParameter = Nothing, psParameters = param : psParameters s, psTextAccum = []}
        | isElement tag "formula" = field param{iparFormula = if T.null (accum s) then Nothing else Just (accum s)}
        | isElement tag "meanValue" =
            let (stated, unread) = fieldIn "meanValue" readAmount (accum s) s
             in s{psParameter = Just param{iparMean = stated}, psFieldsUnread = unread, psTextAccum = []}
        | isElement tag "minimumValue" = field param{iparMinimum = readAmount (accum s)}
        | isElement tag "maximumValue" = field param{iparMaximum = readAmount (accum s)}
        | isElement tag "uncertaintyDistributionType" = field param{iparDistribution = accum s}
        | isElement tag "relativeStandardDeviation95In" = field param{iparDeviation = Just (accum s)}
        | isElement tag "comment" && T.null (iparComment param) = field param{iparComment = accum s}
        | otherwise = s{psTextAccum = []}
      where
        field param' = s{psParameter = Just param', psTextAccum = []}

    cdata = txt
    accum s = T.strip $ T.concat $ reverse $ map bsToText (psTextAccum s)

    -- The identity of the open exchange's flow. A reference that is no UUID, as
    -- some packages write "Cement", is a flow by that text, so that two lines
    -- share it only when they write the same. One that points at nothing, blank
    -- or all zeros, is a flow of its own.
    flowIdentity :: ProcState -> UUID
    flowIdentity s = case (written, UUID.fromText written) of
        ("", _) -> ofItsOwn
        (_, Nothing) -> minted ("text:" <> written)
        (_, Just flow) -> if UUID.null flow then ofItsOwn else flow
      where
        written = T.strip (psExFlowRef s)
        ofItsOwn = minted ("place:" <> psUUID s <> "/" <> T.pack (show (length (psExchanges s))))

    minted :: Text -> UUID
    minted = UUID5.generateNamed UUID5.namespaceURL . BS.unpack . TE.encodeUtf8 . ("volca:ilcd-flow:" <>)

    -- What a field states, and the fields so far that do not read, this one with them when its reader does not know its value.
    fieldIn :: Text -> (Text -> Maybe a) -> Text -> ProcState -> (Maybe a, [Text])
    fieldIn field readIt written s = case statedAs readIt written of
        Left unknown -> (Nothing, holder s <> field <> " \"" <> unknown <> "\"" : psFieldsUnread s)
        Right stated -> (stated, psFieldsUnread s)

    -- What the open field belongs to: a parameter, an exchange, or the process itself.
    holder :: ProcState -> Text
    holder s
        | Just param <- psParameter s = "parameter " <> iparName param <> ": "
        | psInExchange s, psExInternalId s >= 0 = "exchange " <> T.pack (show (psExInternalId s)) <> ": "
        | psInExchange s = "an exchange without a number: "
        | otherwise = ""

    buildProcess s = do
        uuid <- UUID.fromText (psUUID s)
        -- The date of last revision says just that; the time of entry stands in when it is absent or does not read.
        let (quality, ratingsUnread) = readRatings (reverse (psRatings s))
            revisedAt, enteredAt :: Either Text (Maybe Day)
            revisedAt = first ("dateOfLastRevision: " <>) (readIsoDate (psRevision s))
            enteredAt = first ("timeStamp: " <>) (readIsoDate (psTimeStamp s))
        if T.null (psBaseName s)
            then Nothing
            else
                Just
                    ILCDProcessRaw
                        { iprUUID = uuid
                        , iprName = psBaseName s
                        , iprLocation = psLocation s
                        , iprRefFlowIdx = psRefFlowIdx s
                        , iprExchanges = reverse (psExchanges s)
                        , iprClassifications = psClassifications s
                        , iprProcessType = psProcessType s
                        , iprLastRevised = fromRight Nothing revisedAt <|> fromRight Nothing enteredAt
                        , iprUnreadDates = lefts [void revisedAt, void enteredAt]
                        , iprStaleComments = reverse (psStaleComments s)
                        , iprSpreadsUnread = reverse (psSpreadsUnread s)
                        , iprFieldsUnread = reverse (psFieldsUnread s)
                        , iprDocumentation =
                            [DocSection technologyLabel t | Just (_, t) <- [psTechnology s]]
                                ++ [DocSection timePeriodLabel t | Just (_, t) <- [psTimeDescription s]]
                                ++ citationSections (reverse (psCited s))
                        , iprDescription = maybe [] (paragraphsOf . snd) (psDescription s)
                        , iprEdition = editionReading StatedEdition{seReferenceYear = leadingYear (psReferenceYear s), seValidUntil = leadingYear (psValidUntil s), seVersion = statedAs dottedVersion (psVersion s)}
                        , iprParameters = reverse (psParameters s)
                        , iprQuality = quality
                        , iprRatingsUnread = ratingsUnread
                        }

-- | A @dataQualityRating@ with one more of its attributes read.
ratingAttribute :: BS.ByteString -> Text -> StatedRating -> StatedRating
ratingAttribute name value open
    | isElement name "name" = open{srName = value}
    | isElement name "value" = open{srValue = value}
    | isElement name "numericValue" = open{srNumeric = value}
    | otherwise = open

{- | A text cut into its paragraphs at each blank line, as the writer joins a
description's paragraphs into one general comment.
-}
paragraphsOf :: Text -> [Text]
paragraphsOf = map (T.intercalate "\n") . filter (not . all blank) . groupBy ((==) `on` blank) . T.lines
  where
    blank :: Text -> Bool
    blank = T.null . T.strip

{- | The sections a process's citations of source datasets fill, by the element
citing them, in the order a reader wants them: where the data comes from, how it
was modelled and reviewed, then the documents and pictures around it.

The format and the compliance system a dataset cites are left out: every dataset
of a package cites the same ones, and they say how the file is written rather
than where its numbers come from. A citation inside an exchange is the source of
that one amount and is not read here.
-}
citationRoles :: [(BS.ByteString, Text)]
citationRoles =
    [ ("referenceToDataSource", "Data sources")
    , ("referenceToLCAMethodDetails", "LCA method")
    , ("referenceToDataHandlingPrinciples", "Data handling")
    , ("referenceToCompleteReviewReport", "Review report")
    , ("referenceToConvertedOriginalDataSetFrom", "Converted from")
    , ("referenceToUnchangedRepublication", "Republication of")
    , ("referenceToExternalDocumentation", "LCA report")
    , ("referenceToTechnologyFlowDiagrammOrPicture", "Flow diagram")
    , ("referenceToTechnologyPictogramme", "Pictogram")
    ]

-- | The section an element citing a source dataset fills, if it is one read here.
citationSection :: BS.ByteString -> Maybe Text
citationSection tag = snd <$> find (isElement tag . fst) citationRoles

-- | One section per role, naming each source it cites once, in the file's order.
citationSections :: [DocSection] -> [DocSection]
citationSections cited =
    [ DocSection section (T.intercalate "\n" names)
    | (_, section) <- citationRoles
    , let names = nubOrd [docText c | c <- cited, docLabel c == section]
    , not (null names)
    ]

{- | Parse process files in parallel using worker pattern, keeping of each
file what @built@ makes of it, or its path alone when it does not read.

A file is built as soon as it is read, and in full, so that its raw form dies
there. Kept until every file was read, the raw forms of a database of
aggregated inventories weigh several times what its activities do.
-}
parseProcessFilesParallel :: forall a. (NFData a) => (ILCDProcessRaw -> a) -> [FilePath] -> IO [Either FilePath (Claimed a)]
parseProcessFilesParallel built files = do
    numWorkers <- getNumCapabilities
    let workers = distributeFiles numWorkers files
    workerResults <- mapConcurrently parseWorker workers
    return (concat workerResults)
  where
    parseWorker :: [FilePath] -> IO [Either FilePath (Claimed a)]
    parseWorker = mapM parseOneFile
    parseOneFile :: FilePath -> IO (Either FilePath (Claimed a))
    parseOneFile path = do
        parsed <- (parseProcessXML =<<) <$> readILCDFile path
        forM_ (maybe [] iprUnreadDates parsed) $ \reason ->
            reportProgress Warning (path ++ ": " ++ T.unpack reason)
        forM_ (maybe [] iprRatingsUnread parsed) $ \reason ->
            reportProgress Warning (path ++ ": " ++ T.unpack reason ++ ", and is left out")
        forM_ (maybe [] iprStaleComments parsed) $ \i ->
            reportProgress Warning (path ++ ": exchange " ++ show i ++ ": its comment no longer begins the whole text kept beside it, so the comment is read as shown")
        forM_ (maybe [] formulaSaid parsed) $ \sentence ->
            reportProgress Warning (path ++ ": " ++ T.unpack sentence)
        -- The claim is evaluated too: left to be built later, it would hold the
        -- raw form for its UUID.
        maybe (pure (Left path)) (\raw -> fmap Right . evaluate . Claimed path (iprUUID raw) =<< evaluate (force (built raw))) parsed

--------------------------------------------------------------------------------
-- Build ActivityMap from raw processes
--------------------------------------------------------------------------------

-- | What one process file gives the load, kept by its UUID until the superseded files are gone.
data ProcessRead = ProcessRead
    { prLeftOut :: ![Text] -- what the file left out of its edition
    , prRenamed :: !(M.Map Text Text) -- its parameters renamed to Volca's
    , prSpreadsUnread :: !(Maybe Told) -- its exchanges whose distribution does not read, each named with its process and why
    , prFieldsUnread :: ![Text] -- its fields that do not read, each named with its process
    , prAmountless :: !(Maybe Told) -- its exchanges no amount is stated for, each named with its process
    , prFlowless :: !(Maybe Told) -- its exchanges whose flow no file of the package describes, each named with its process
    , prKeyed :: ![((UUID, UUID), Activity)]
    }

instance NFData ProcessRead where
    rnf (ProcessRead leftOut renamed unread amounts amountless flowless keyed) = rnf leftOut `seq` rnf renamed `seq` rnf unread `seq` rnf amounts `seq` rnf amountless `seq` rnf flowless `seq` rnf keyed

-- | What the load keeps of one process file, given the flows the package describes, its activities given by the function.
processRead :: M.Map UUID ILCDFlowInfo -> (ILCDProcessRaw -> [((UUID, UUID), Activity)]) -> ILCDProcessRaw -> ProcessRead
processRead described activitiesOf raw =
    ProcessRead
        { prLeftOut = erLeftOut (iprEdition raw)
        , prRenamed = rpRenamed reading
        , prSpreadsUnread = told [exchangeNamed i <> ": " <> why | (i, why) <- iprSpreadsUnread raw]
        , prFieldsUnread = [iprName raw <> ", " <> unread | unread <- iprFieldsUnread raw]
        , prAmountless = told [exchangeNamed (ierInternalId ex) | ex <- iprExchanges raw, amountless ex]
        , prFlowless = told [exchangeNamed (ierInternalId ex) | ex <- iprExchanges raw, M.notMember (ierFlowRef ex) described]
        , prKeyed = activitiesOf raw
        }
  where
    reading :: ReadParameters
    reading = readParameters raw

    exchangeNamed :: Int -> Text
    exchangeNamed i = iprName raw <> ", exchange " <> T.pack (show i)

    -- A parameter that reads gives the amount the line leaves out.
    amountless :: ILCDExchangeRaw -> Bool
    amountless ex = not (ierStated ex) && Data.Maybe.isNothing (ierMean ex) && maybe True isLeft (lineReading reading ex)

-- | The activity map of a directory, out of what each of its processes gave.
buildActivityMap :: M.Map UUID [((UUID, UUID), Activity)] -> ActivityMap
buildActivityMap = M.fromList . concat . M.elems

-- | The activities one process file gives, each under its key in the activity map.
keyedActivities ::
    Allocating ->
    M.Map UUID ILCDFlowInfo ->
    TechFlowDB ->
    BioFlowDB ->
    WasteFlowDB ->
    ILCDProcessRaw ->
    [((UUID, UUID), Activity)]
keyedActivities alloc flowInfoMap techFlowDB bioFlowDB wasteFlowDB p =
    [ ((iprUUID p, productKey activity), maybe activity (perReference activity) (referenceOf activity))
    | activity <- NE.toList (allocate alloc (buildActivity flowInfoMap techFlowDB bioFlowDB wasteFlowDB (alUnitDB alloc) p))
    ]
  where
    -- The process is keyed on its reference product; a dataset the gate will
    -- refuse for having none keeps the flow its file points at, or its own id.
    productKey :: Activity -> UUID
    productKey activity =
        maybe
            (maybe (iprUUID p) ierFlowRef (findRefExchange p))
            exchangeFlowId
            (referenceOf activity)

    referenceOf :: Activity -> Maybe Exchange
    referenceOf = find exchangeIsReference . nonPlainExchanges

    -- The reference may be another line than the file points at: the sole product of a file that points at none.
    perReference :: Activity -> Exchange -> Activity
    perReference activity reference = activity{activityUnit = getUnitNameForExchange (alUnitDB alloc) reference}

{- | A process's parameters as the engine keeps them, under names a formula
can hold, each computed one valued as its formula gives it; the names given
in place of those a formula cannot hold; the values line formulas read, by
lowercased name; and what reading them left aside or changed.
-}
data ReadParameters = ReadParameters
    { rpParameters :: !(M.Map Text Parameter)
    , rpRenamed :: !(M.Map Text Text)
    , rpValues :: !(M.Map Text Double)
    , rpSaid :: ![Text]
    }

{- | A process's parameters. A name two definitions share, whatever their
case, says neither value: both are left out. A formula Volca cannot read
leaves the value its parameter states, and a parameter with neither is not
kept. A name a formula cannot hold, such as one with a dash, which a formula
would read as a subtraction, takes one it can hold, in the formulas too.
-}
readParameters :: ILCDProcessRaw -> ReadParameters
readParameters p =
    ReadParameters
        { rpParameters = parameters
        , rpRenamed = renamed
        , rpValues = values
        , rpSaid = renamings <> repeats <> concat [said | (_, _, said) <- readings] <> unsettled <> disagreeing
        }
  where
    named :: [ILCDParameterRaw]
    named = filter (not . T.null . iparName) (iprParameters p)

    renamed :: M.Map Text Text
    renamed = M.filterWithKey (\name _ -> not (formulaName name)) (ilcdNames (map iparName named))

    renamings :: [Text]
    renamings = ["parameter " <> old <> " is read as " <> new <> ", a name a formula can hold" | (old, new) <- M.toList renamed]

    -- The definitions of each name, as formulas read names: whatever the case.
    grouped :: M.Map Text (NE.NonEmpty ILCDParameterRaw)
    grouped = groupInOrder [(T.toLower (M.findWithDefault (iparName raw) (iparName raw) renamed), raw) | raw <- named]

    repeats :: [Text]
    repeats = ["parameter " <> T.intercalate ", " (nubOrd (map iparName (NE.toList definitions))) <> " is defined more than once, and none of its definitions is kept" | definitions <- M.elems grouped, NE.length definitions > 1]

    readings :: [(Text, Maybe Parameter, [Text])]
    readings = map (ilcdParameter renamed) (M.elems (M.mapMaybe sole grouped))

    -- As the file states them; names are unique by 'grouped'.
    stated :: M.Map Text Parameter
    stated = M.mapMaybe sole (groupInOrder [(name, parameter) | (name, Just parameter, _) <- readings])

    values :: M.Map Text Double
    refused :: [(Text, Expr.Unsettled)]
    (values, refused) = Expr.settle Expr.Volca (M.mapKeys T.toLower (M.mapMaybe given stated)) [(T.toLower name, formula) | (name, Parameter{parameterDefinition = CalculatedParameter formula _}) <- M.toList stated]

    given :: Parameter -> Maybe Double
    given parameter = case parameterDefinition parameter of
        InputParameter value _ -> Just value
        CalculatedParameter _ _ -> Nothing

    parameters :: M.Map Text Parameter
    parameters = M.mapWithKey settled stated

    settled :: Text -> Parameter -> Parameter
    settled name parameter = case parameterDefinition parameter of
        CalculatedParameter formula mean -> parameter{parameterDefinition = CalculatedParameter formula (M.lookup (T.toLower name) values <|> mean)}
        InputParameter _ _ -> parameter

    unsettled :: [Text]
    unsettled = ["parameter " <> originalOf name <> ": " <> unsettledWhy why <> "; the value it states is kept" | (name, why) <- refused]

    originalOf :: Text -> Text
    originalOf name = Data.Maybe.fromMaybe name (find ((== name) . T.toLower) (M.keys stated))

    disagreeing :: [Text]
    disagreeing =
        [ "parameter " <> name <> ": its formula gives " <> T.pack (show value) <> ", not the value " <> T.pack (show mean) <> " it states; the formula's value is kept"
        | (name, Parameter{parameterDefinition = CalculatedParameter _ (Just mean)}) <- M.toList stated
        , Just value <- [M.lookup (T.toLower name) values]
        , not (Expr.agrees value mean)
        ]

-- | Why a computed parameter has no value, in words.
unsettledWhy :: Expr.Unsettled -> Text
unsettledWhy = \case
    Expr.NoValue refusal -> "its formula has no value (" <> Expr.describeRefusal refusal <> ")"
    Expr.Circular through -> "its formula needs its own value, through " <> T.intercalate ", " (NE.toList through)
    Expr.Ambiguous _ -> "it is defined more than once"

{- | One parameter as the engine keeps it, under the name it is read as: its
formula in Volca's language, valued at its mean, or its mean and the spread
its fields state; and what reading it left aside.
-}
ilcdParameter :: M.Map Text Text -> ILCDParameterRaw -> (Text, Maybe Parameter, [Text])
ilcdParameter renamed raw = (name, (\definition -> Parameter{parameterDefinition = definition, parameterUnit = Nothing, parameterDescription = iparComment raw}) <$> definition', said)
  where
    name :: Text
    name = M.findWithDefault (iparName raw) (iparName raw) renamed

    input :: Maybe ParameterDefinition
    input = (\mean -> InputParameter mean (uncertaintyOf mean (Spread (iparDistribution raw) (iparMinimum raw) (iparMaximum raw) (iparDeviation raw)))) <$> iparMean raw

    definition' :: Maybe ParameterDefinition
    said :: [Text]
    (definition', said) = case iparFormula raw of
        Nothing -> (input, ["parameter " <> name <> " states neither a value nor a formula, and is not kept" | Data.Maybe.isNothing input])
        Just formula -> case Expr.translate Expr.Ilcd (respellIn renamed formula) of
            Right text -> (Just (CalculatedParameter text (iparMean raw)), [])
            Left refusal ->
                ( input
                , ["parameter " <> name <> ": its formula " <> formula <> " cannot be read (" <> Expr.describeRefusal refusal <> ")" <> maybe ", and it states no value: it is not kept" (const "; the value it states is read") input]
                )

{- | How a line takes its amount from a parameter of its process, when it
refers to one: the formula it keeps and its amount, or why it keeps its own
amount alone. The amount is the parameter's value times the line's mean
amount when the file gives no resulting amount; otherwise the file's, which
the formula must give.
-}
lineReading :: ReadParameters -> ILCDExchangeRaw -> Maybe (Either Text (ExchangeFormula, Double))
lineReading reading raw = read' <$> ierVariable raw
  where
    read' :: Text -> Either Text (ExchangeFormula, Double)
    read' variable = do
        let name = M.findWithDefault variable variable (rpRenamed reading)
            mean = Data.Maybe.fromMaybe 1 (ierMean raw)
            text = if mean == 1 then name else Expr.times mean name
        _ <- maybe (Left ("an exchange refers to parameter " <> variable <> ", which the process does not define; its amount is read")) Right (find ((== T.toLower name) . T.toLower) (M.keys (rpParameters reading)))
        value <- either (\refusal -> Left ("an exchange reads parameter " <> variable <> ", which has no value (" <> Expr.describeRefusal refusal <> "); its amount is read")) Right (Expr.evaluate Expr.Volca (rpValues reading) text)
        settledAt variable (ExchangeFormula Nothing text) value

    -- Without a resulting amount, the formula's value is the amount; with one, the formula must give it.
    settledAt :: Text -> ExchangeFormula -> Double -> Either Text (ExchangeFormula, Double)
    settledAt variable formula value
        | not (ierStated raw) = Right (formula, value)
        | Expr.agrees value (ierAmount raw) = Right (formula, ierAmount raw)
        | otherwise = Left ("an exchange's amount, " <> T.pack (show (ierAmount raw)) <> ", is not what parameter " <> variable <> " gives, " <> T.pack (show value) <> "; its amount is read without the formula")

-- | What reading a process's parameters and line formulas left aside or changed.
formulaSaid :: ILCDProcessRaw -> [Text]
formulaSaid p = rpSaid reading <> [why | Just (Left why) <- map (lineReading reading) (iprExchanges p)]
  where
    reading :: ReadParameters
    reading = readParameters p

-- | Whether a formula can name a parameter so: a letter, then letters, digits or underscores.
formulaName :: Text -> Bool
formulaName name = case T.uncons name of
    Just (c, rest) -> isAscii c && isAlpha c && T.all (\x -> isAscii x && (isAlphaNum x || x == '_')) rest
    Nothing -> False

{- | A formula with each renamed parameter under its new name, the longest
names first, so that one name holding another is replaced whole; a name is
replaced only where no letter, digit or underscore touches it.
-}
respellIn :: M.Map Text Text -> Text -> Text
respellIn renamed formula = foldl (flip respell) formula (sortOn (Down . T.length . fst) (M.toList renamed))
  where
    respell :: (Text, Text) -> Text -> Text
    respell (old, new) = go
      where
        go :: Text -> Text
        go text = case T.breakOn old text of
            (before, after)
                | T.null after -> before
                | otherwise ->
                    let rest = T.drop (T.length old) after
                        alone = maybe True (not . nameChar . snd) (T.unsnoc before) && maybe True (not . nameChar . fst) (T.uncons rest)
                     in before <> (if alone then new else old) <> go rest

    nameChar :: Char -> Bool
    nameChar c = isAlphaNum c || c == '_'

findRefExchange :: ILCDProcessRaw -> Maybe ILCDExchangeRaw
findRefExchange p =
    case filter (\e -> ierInternalId e == iprRefFlowIdx p) (iprExchanges p) of
        (e : _) -> Just e
        [] -> Nothing

buildActivity :: M.Map UUID ILCDFlowInfo -> TechFlowDB -> BioFlowDB -> WasteFlowDB -> UnitDB -> ILCDProcessRaw -> Activity
buildActivity flowInfoMap techFlowDB bioFlowDB wasteFlowDB unitDB p =
    Activity
        { activityName = iprName p
        , activityDescription = iprDescription p
        , activityDocumentation = iprDocumentation p
        , activitySynonyms = M.empty
        , activityClassification = iprClassifications p
        , activityLocation = iprLocation p
        , activityLocationSource = declaredLocationSource (iprLocation p)
        , activityUnit = refUnit
        , activityLines = packExchanges (map line (iprExchanges p))
        , activityParameters = parameters
        , activityNativeType =
            if T.null (iprProcessType p)
                then Nothing
                else Just (ILCDProcessType{iptLabel = iprProcessType p})
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates{datesLastRevised = iprLastRevised p}
        , activityEdition = erEdition (iprEdition p)
        , activityQuality = iprQuality p
        }
  where
    -- What reading them leaves aside the load says ('formulaSaid').
    reading :: ReadParameters
    reading = readParameters p

    parameters :: M.Map Text Parameter
    parameters = rpParameters reading

    line :: ILCDExchangeRaw -> Exchange
    line raw = case lineReading reading raw of
        Just (Right (formula, amount)) -> withFormula (Just formula) (mkExchange (iprRefFlowIdx p) raw{ierAmount = amount})
        Just (Left _) -> mkExchange (iprRefFlowIdx p) raw
        Nothing -> mkExchange (iprRefFlowIdx p) raw

    -- \| The share the source declared for one product output, read from its
    --    own @<allocation allocatedFraction>@.
    --
    --    ILCD lets an exchange allocate to any co-product by internal id, which
    --    would be a matrix of shares. Only the entry pointing at the exchange
    --    itself is read, because that is the one that says "this product's share
    --    of the process" and the only one 'DeclaredShare' can hold. A dataset
    --    using the general form keeps no share here and the allocation gate
    --    refuses it, which is the honest outcome: better refused than split on a
    --    number that meant something else.
    --
    declaredShareOf :: TechRole -> ILCDExchangeRaw -> Maybe ProductShare
    declaredShareOf role raw = case role of
        ReferenceProduct -> shareOf raw
        Coproduct -> shareOf raw
        ReferenceInput -> Nothing
        Input -> Nothing
        AvoidedProduct -> Nothing

    -- \| The number itself, once the role says a share belongs on the exchange.
    shareOf :: ILCDExchangeRaw -> Maybe ProductShare
    shareOf raw = (\pct -> ShareDeclared (DeclaredShare pct Nothing Nothing)) <$> ierShare raw

    -- The unit of the reference flow, whichever table holds it: a product, a
    -- waste a treatment takes or gives out, or an elementary flow.
    refUnit = maybe "unknown" unitName (findRefExchange p >>= \re -> M.lookup (unitOf (ierFlowRef re)) unitDB)

    unitOf :: UUID -> UUID
    unitOf flow =
        Data.Maybe.fromMaybe UUID.nil $
            (tfUnitId <$> M.lookup flow techFlowDB)
                <|> (bfUnitId <$> M.lookup flow bioFlowDB)
                <|> (wfUnitId <$> M.lookup flow wasteFlowDB)

    -- An LCI result is an inventory aggregated to its system's boundary: the
    -- waste it still gives out is what leaves that system untreated, the
    -- elementary flow of medium Waste a SimaPro final waste flow is (#402).
    -- A unit process's waste goes on to a treatment, so it stays a waste
    -- output, which a process of the package taking that waste in answers
    -- ('fixActivityExchanges'), or else a treatment in another database.
    aggregated :: Bool
    aggregated = isLciResult (iprProcessType p)

    mkExchange refIdx raw =
        let flowUUID = ierFlowRef raw
            isInput = ierDirection raw == Just DirectionInput
            isRef = ierInternalId raw == refIdx
            flowClass = maybe TechClass (classifyFlowType . ilcdFlowType) (M.lookup flowUUID flowInfoMap)
            fUnitId = unitOf flowUUID
            techRoleFor
                | isRef && isInput = ReferenceInput
                | isRef = ReferenceProduct
                | isInput = Input
                | otherwise = Coproduct
            technosphere =
                TechnosphereExchange
                    { techFlowId = flowUUID
                    , techAmount = ierAmount raw
                    , techUnitId = fUnitId
                    , techRole = techRoleFor
                    , techActivityLinkId = Nothing
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = readExchangeLocation (ierLocation raw)
                    , techComment = ierComment raw
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = declaredShareOf techRoleFor raw
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = ierSpread raw
                    }
            elementary direction =
                BiosphereExchange
                    { bioFlowId = flowUUID
                    , bioAmount = ierAmount raw
                    , bioUnitId = fUnitId
                    , bioDirection = direction
                    , bioLocation = readExchangeLocation (ierLocation raw)
                    , bioComment = ierComment raw
                    , bioPedigree = Nothing
                    , bioFormula = Nothing
                    , bioSpread = ierSpread raw
                    }
         in case flowClass of
                BioClass -> elementary (if isInput then Resource else Emission)
                -- The role comes before the type, as in EcoSpold 2: a treatment
                -- whose reference is a waste flow keeps it as its reference.
                WasteClass
                    | not isRef, not isInput, aggregated -> elementary Emission
                    | isRef -> technosphere
                    | otherwise ->
                        WasteExchange
                            { waFlowId = flowUUID
                            , waAmount = ierAmount raw
                            , waUnitId = fUnitId
                            , waIsInput = isInput
                            , waActivityLinkId = Nothing
                            , waSupplierClaim = ClaimByProduct
                            , waLocation = readExchangeLocation (ierLocation raw)
                            , waComment = ierComment raw
                            , waPedigree = Nothing
                            , waFormula = Nothing
                            , waSpread = ierSpread raw
                            }
                TechClass -> technosphere

--------------------------------------------------------------------------------
-- Fix activity links (supplier resolution by name)
--------------------------------------------------------------------------------

{- | One process making a flow, as its reference or as a coproduct of a block
kept whole ('productsMade'), where it makes it, and whether its reference is
a flow it takes in rather than gives out.

The location is carried because an ILCD exchange states one of its own, and,
short of a life cycle model naming the supplier, that is the only thing in the
package that says which producer an input meant.
-}
data ILCDProducer = ILCDProducer
    { ipActivity :: !UUID
    , ipProduct :: !UUID
    , ipLocation :: !Text
    , ipReference :: !ReferenceSide
    {- ^ A treatment whose reference is the waste it takes in: another process
    taking in that waste is a second taker, not a buyer of it.
    -}
    }
    deriving (Eq, Show)

-- | Whether a process gives out its reference flow or takes it in.
data ReferenceSide = GivesOut | TakesIn
    deriving (Eq, Show)

{- | Flow UUID → every process making that flow ('productsMade'),
ranked so the head is the one an input that says nothing more is linked to.

Several is the ordinary shape rather than the exception: one product made in
two places is two processes declaring one product flow, and an ILCD exchange
names the flow, never the process.
-}
type SupplierIndex = M.Map UUID (NE.NonEmpty ILCDProducer)

{- | The database with each input linked: to the supplier the life cycle
models agree on, else by the line's location and the ranking; with each waste
given out linked to a process taking it in, by that location and ranking; and
with each model as a product system.
-}
fixILCDActivityLinks :: M.Map UUID (M.Map Text Text) -> M.Map UUID ModelRaw -> SimpleDatabase -> IO SimpleDatabase
fixILCDActivityLinks renamed models db = do
    let idx = buildSupplierIndex (sdbActivities db)
        connected = firstChoices (makes idx) productUnit (sdbActivities db) models
        (systems, systemNotes) = productSystems (sdbActivities db) renamed models
    reportProgress Info $ printf "Built supplier index with %d entries for ILCD linking" (M.size idx)
    mapM_ (reportProgress Warning) (sharedProducts idx)
    mapM_ (reportProgress Warning . T.unpack) (cnNotes connected <> systemNotes)
    unless (M.null models) $
        reportProgress Info $
            printf
                "Read %d life cycle model(s): %d input(s) linked as a model says, %d left to the ranking because models disagree, %d scenario(s)"
                (M.size models)
                (M.size (cnChoices connected))
                (cnDisputed connected)
                (length [() | s <- systems, not (null (systemSets s))])
    return db{sdbActivities = M.mapWithKey (fixActivityExchanges idx (cnChoices connected) . fst) (sdbActivities db), sdbProductSystems = systems}
  where
    makes :: SupplierIndex -> ProcessRef -> Bool
    makes idx (ProcessRef activity flow) = maybe False (any (\p -> ipActivity p == activity && ipReference p == GivesOut)) (M.lookup flow idx)

    productUnit :: Bool -> UUID -> Maybe UUID
    productUnit isTech flow
        | isTech = tfUnitId <$> M.lookup flow (sdbTechFlows db)
        | otherwise = wfUnitId <$> M.lookup flow (sdbWasteFlows db)

{- | The life cycle models of a package, by UUID, saying what could not be read.
A package without a @lifecyclemodels/@ directory has none.
-}
readModels :: FilePath -> IO (M.Map UUID ModelRaw)
readModels dir = do
    present <- doesDirectoryExist dir
    if not present
        then pure M.empty
        else do
            outcome <- readIndexed dir parseModelXML
            case outcome of
                Left why -> M.empty <$ reportProgress Warning ("The life cycle models are not read: " <> T.unpack why)
                Right indexed -> do
                    sayLeftOut indexed
                    let (unread, models) = M.mapEither id (ixByUUID indexed)
                    forM_ (M.toList unread) $ \(uuid, why) -> reportProgress Warning ("Life cycle model " <> UUID.toString uuid <> " is not read: " <> T.unpack why)
                    pure models

{- | How many product flows more than one process makes, said once.

One line per flow would be one line per product with a regional variant, which
is most of a package; the count is what tells a reader that the linking below
chose, and the ranking is what makes the choice the same everywhere.
-}
sharedProducts :: SupplierIndex -> [String]
sharedProducts idx =
    [ printf
        "%d product flow(s) are made by more than one process; an input stating a location is linked to a process there, and one that states none to the process still in service, then the first by name and location"
        shared
    | let shared = length [() | producers <- M.elems idx, NE.length producers > 1]
    , shared > 0
    ]

{- | Build a flow-UUID-keyed index of the processes producing each flow.

Ranked on what the datasets say - in service before retired, then the name and
the location - because the alternative is the order of the identifiers, which
ranks on the identity a file was minted with and can put a retired process
first. The activity UUID breaks the last tie so that two processes agreeing on
all of it still come out in the same order on every machine.
-}
buildSupplierIndex :: ActivityMap -> SupplierIndex
buildSupplierIndex activities =
    M.map (NE.map snd . NE.sortWith fst) $
        M.fromListWith
            (<>)
            [ (exchangeFlowId ex, (supplierOrder act actUUID prodUUID, producing act actUUID made ex) NE.:| [])
            | ((actUUID, prodUUID), act) <- M.toList activities
            , (made, ex) <- productsMade prodUUID act
            ]
  where
    producing :: Activity -> UUID -> UUID -> Exchange -> ILCDProducer
    producing act actUUID made ex = ILCDProducer actUUID made (activityLocation act) (if exchangeIsInput ex then TakesIn else GivesOut)

    supplierOrder :: Activity -> UUID -> UUID -> (Bool, Text, Text, UUID, UUID)
    supplierOrder act actUUID prodUUID =
        (activityIsObsolete act, activityName act, activityLocation act, actUUID, prodUUID)

fixActivityExchanges :: SupplierIndex -> M.Map LineKey ProcessRef -> UUID -> Activity -> Activity
fixActivityExchanges idx choices activity act =
    act{activityLines = packExchanges (map fixEx (exchanges act))}
  where
    -- Only relink plain @Input@ exchanges. @ReferenceInput@ is the activity's
    -- own waste-treatment reference flow – it appears in the supplier index
    -- (it is a reference exchange) but rewriting it would point the activity
    -- at itself and erase the role, breaking 'activityNormFactor'.
    fixEx ex@TechnosphereExchange{techFlowId = fid, techRole = Input, techLocation = loc} =
        case modelled ex <|> ranked (supplierFor loc fid) of
            Just (ProcessRef supplier product') ->
                ex
                    { techFlowId = product'
                    , techActivityLinkId = Just supplier
                    }
            Nothing -> ex
    fixEx ex@TechnosphereExchange{} = ex
    fixEx ex@BiosphereExchange{} = ex
    -- A waste input is bought from a process giving that waste out as its
    -- reference, by the same lookup as a technosphere input. A treatment
    -- taking it in is another taker of it, never its supplier.
    fixEx ex@WasteExchange{waFlowId = fid, waIsInput = True, waLocation = loc} =
        case modelled ex <|> ranked (supplierAmong ((== GivesOut) . ipReference) loc fid) of
            Just (ProcessRef supplier product') ->
                ex
                    { waFlowId = product'
                    , waActivityLinkId = Just supplier
                    }
            Nothing -> ex
    -- A waste given out goes to a process whose reference is taking that waste
    -- in, found by the same lookup, and to no process giving it out too. The
    -- models are not asked: they connect an input to what supplies it.
    fixEx ex@WasteExchange{waFlowId = fid, waIsInput = False, waLocation = loc} =
        case ranked (supplierAmong (\p -> ipReference p == TakesIn && ipActivity p /= activity) loc fid) of
            Just (ProcessRef treatment waste) ->
                ex
                    { waFlowId = waste
                    , waActivityLinkId = Just treatment
                    }
            Nothing -> ex

    -- The supplier the life cycle models agree on comes before any the file leaves to the reader.
    modelled :: Exchange -> Maybe ProcessRef
    modelled ex = M.lookup (lineKeyOf activity ex) choices

    ranked :: Maybe ILCDProducer -> Maybe ProcessRef
    ranked = fmap (\p -> ProcessRef (ipActivity p) (ipProduct p))

    {- Short of a model, the exchange's own location is the only thing an ILCD
    package says about which producer an input meant, so a process there answers ahead of the
    ranking. Where the file says nothing, or names a location no producer of
    that flow sits at, the ranking answers instead. -}
    supplierFor :: ExchangeLocation -> UUID -> Maybe ILCDProducer
    supplierFor = supplierAmong (const True)

    supplierAmong :: (ILCDProducer -> Bool) -> ExchangeLocation -> UUID -> Maybe ILCDProducer
    supplierAmong eligible loc fid = do
        producers <- NE.nonEmpty . NE.filter eligible =<< M.lookup fid idx
        pure (Data.Maybe.fromMaybe (NE.head producers) (Data.Maybe.listToMaybe (atLocation (locationCode loc) producers)))

    atLocation :: Text -> NE.NonEmpty ILCDProducer -> [ILCDProducer]
    atLocation loc producers
        | T.null declared = []
        | otherwise = NE.filter ((== declared) . ipLocation) producers
      where
        declared = T.strip loc
