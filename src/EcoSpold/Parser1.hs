{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

{- | EcoSpold1 SAX Parser for Ecoinvent 2.x formats
This parser handles the older EcoSpold1 XML format (.XML files)
used in Ecoinvent versions 2.x (e.g., 2.2)
-}
module EcoSpold.Parser1 (
    streamParseAllDatasetsFromFile1,

    -- * XML parsing (exported for testing)
    parseWithXeno,
    parseAllWithXeno,

    -- * Pure helpers (exported for testing)
    generateFlowUUID,
    generateUnitUUID,
) where

import Amount (readAmount)
import Control.Monad (forM_, mfilter)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Either (fromRight, lefts, rights)
import qualified Data.IntMap.Strict as IM
import Data.List (find, intercalate)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import qualified Data.UUID.V5 as UUID5
import Database.Allocation (asReference, noExchangeShares)
import EcoSpold.Allocation1 (Allocation1 (..), Division (..), divide)
import EcoSpold.Common (MadeUpDates (..), ParsedDataset (..), PeriodText (..), bsToText, docSection, isElement, joinParts, nonEmptyText, placeOfCode, readMadeUp, statedNumber, unstated)
import Progress (ProgressLevel (..), reportProgress)
import SubstanceRegistry (readCas)
import Types
import qualified Xeno.SAX as X

{- | Namespace UUID for generating deterministic UUIDs from EcoSpold1 numeric IDs
Using UUID v5 (SHA1-based) with a custom namespace
-}
ecospold1Namespace :: UUID
ecospold1Namespace = UUID5.generateNamed UUID5.namespaceURL (BS.unpack $ TE.encodeUtf8 "ecospold1.ecoinvent.org")

{- | Generate deterministic UUID from the exchange number, the full compartment
(category + subCategory) and the unit.

The exchange number is already the identity EcoSpold1 gives a flow across the
whole export: an elementary flow carries its substance number (@Water, fossil@
is 62793 in every dataset that draws it), and a technosphere input carries the
number of the dataset producing it, the same number that dataset stamps on its
own reference product (true of all 11947 datasets of the export measured here).
So the fields below name one flow, once, for the whole database.

The unit is in the key because a matrix row is summed without conversion. Real
exports record one substance in two units: the measured one writes @Heat,
waste@ in MJ in some datasets and in kWh in others, and @Natural gas, at
production@ in m3 and Nm3, 193 such flows in all. Merging those onto one row
would add MJ to kWh and report the total under whichever unit won the merge.
The SimaPro parser keys on the unit for the same reason.

The dataset a flow was *read from* is deliberately not part of the key. Keying
on it splintered every shared substance into one flow per dataset: the export
measured here carried 27935 biosphere flows for 2515 substances, and a single
inventory of it listed @Lead@ 150 times, once per dataset its supply chain
crossed that emits lead.

The subCategory is part of the key because it is part of a flow's identity: an
emission of one substance to two subcompartments (e.g. a leachate to both
@river@ and @groundwater, long-term@) is two distinct flows with distinct
environmental fates and distinct characterization factors. Dropping subCategory
collapsed them onto one UUID, so the matrix summed their amounts into a single
row carrying whichever subcompartment label happened to win the flow-map merge –
silently scoring gated groundwater/ocean mass at a surface-freshwater CF (or the
reverse). Keying on the full compartment keeps each subcompartment a separate row
scored at its own CF.
-}
generateFlowUUID :: Int -> Text -> Text -> Text -> Text -> UUID
generateFlowUUID exchangeNumber flowName category subCategory unitName =
    let key =
            T.intercalate
                ":"
                [ T.pack (show exchangeNumber)
                , flowName
                , category
                , subCategory
                , unitName
                ]
     in UUID5.generateNamed ecospold1Namespace (BS.unpack $ TE.encodeUtf8 key)

-- | Generate deterministic UUID for unit from unit name
generateUnitUUID :: Text -> UUID
generateUnitUUID unitName =
    UUID5.generateNamed ecospold1Namespace (BS.unpack $ TE.encodeUtf8 $ "unit:" <> unitName)

-- ============================================================================
-- Xeno SAX Parser Implementation for EcoSpold1
-- ============================================================================

-- | Element context tracker
data ElementContext
    = InReferenceFunction
    | InGeography
    | InExchange !ExchangeData
    | InInputGroup !ExchangeData -- Keep parent exchange data
    | InOutputGroup !ExchangeData -- Keep parent exchange data
    | InAllocation !PendingKey
    | Other
    deriving (Eq)

{- | An @\<allocation\>@ being read: what each of its parts said, 'Nothing'
where a number or the fraction does not read, so that 'closeAllocation' can
tell a key it cannot apply from one it never saw.
-}
data PendingKey = PendingKey
    { pkCoProduct :: !(Maybe Int)
    , pkFraction :: !(Maybe Double)
    , pkLines :: ![Maybe Int]
    -- ^ In reverse order of reading.
    }
    deriving (Eq)

emptyPendingKey :: PendingKey
emptyPendingKey = PendingKey Nothing Nothing []

{- | One exchange as the dataset files it: the number allocation keys name it
by, and whether it is an allocated product (output group 2), which a dataset
naming no reference picks its reference from. Strict, so that neither holds
the 'ExchangeData' it was read from.
-}
data ReadLine = ReadLine
    { rlNumber :: !Int
    , rlAllocated :: !Bool
    , rlExchange :: !Exchange
    }

{- | The group an EcoSpold 1 input is filed under, which is what the format
says about the kind of flow it carries: the first three are technosphere
purchases, the fourth is taken from the environment, and the fifth is what an
export files a flow under when its four classes do not fit.

Constructors rather than the element's own digit, because the digit was
compared as text: @== "4"@ decided whether a flow was elementary.
'InputGroupUnrecognised' keeps a number this parser does not know an input, as
a stated group always was.
-}
data InputGroup
    = InMaterialsFuels
    | InElectricityHeat
    | InServices
    | InFromNature
    | InFromTechnosphere
    | InputGroupUnrecognised
    deriving (Eq, Show)

{- | The group an EcoSpold 1 output is filed under: the reference product, a
product the dataset includes, one it allocates to, waste it sends for
treatment, or a release to the environment. 'OutputGroupUnrecognised' holds a
number this parser does not know, which names neither the reference product nor
a release, exactly as an unknown digit did.
-}
data OutputGroup
    = OutReferenceProduct
    | OutIncludedProduct
    | OutAllocatedProduct
    | OutWasteToTreatment
    | OutToNature
    | OutputGroupUnrecognised
    deriving (Eq, Show)

-- | The input group a stated number names, or 'Nothing' where none is stated.
readInputGroup :: Text -> Maybe InputGroup
readInputGroup "" = Nothing
readInputGroup "1" = Just InMaterialsFuels
readInputGroup "2" = Just InElectricityHeat
readInputGroup "3" = Just InServices
readInputGroup "4" = Just InFromNature
readInputGroup "5" = Just InFromTechnosphere
readInputGroup _ = Just InputGroupUnrecognised

-- | The output group a stated number names, or 'Nothing' where none is stated.
readOutputGroup :: Text -> Maybe OutputGroup
readOutputGroup "" = Nothing
readOutputGroup "0" = Just OutReferenceProduct
readOutputGroup "1" = Just OutIncludedProduct
readOutputGroup "2" = Just OutAllocatedProduct
readOutputGroup "3" = Just OutWasteToTreatment
readOutputGroup "4" = Just OutToNature
readOutputGroup _ = Just OutputGroupUnrecognised

{- | Exchange accumulator for EcoSpold1 format
All data comes from attributes on the <exchange> element
-}
data ExchangeData = ExchangeData
    { exNumber :: !Int -- Exchange number (numeric ID), 0 for none
    , exNumberUnread :: !(Maybe Text) -- What the row states for its number when that is no whole number
    , exName :: !Text -- Flow name
    , exCategory :: !Text -- Category
    , exSubCategory :: !Text -- Subcategory
    , exLocation :: !Text -- Location (for technosphere)
    , exUnit :: !Text -- Unit name
    , exMeanValue :: !(Maybe Double) -- Amount, absent when the row states none a reader can make sense of
    , exInputGroup :: !(Maybe InputGroup)
    , exOutputGroup :: !(Maybe OutputGroup)
    , exCASNumber :: !Text -- CAS number (optional)
    , exFormula :: !Text -- Chemical formula (optional)
    , exInfrastructure :: !Bool -- Infrastructure process flag
    , exComment :: !Text -- Free-text comment from `generalComment` attribute
    , exSpread :: !(M.Map Text Text) -- The attributes that state its distribution, as written
    }
    deriving (Eq)

-- | Initial exchange data
emptyExchangeData :: ExchangeData
emptyExchangeData = ExchangeData 0 Nothing "" "" "" "" "" Nothing Nothing Nothing "" "" False "" M.empty

{- | One @\<source\>@ of the dataset's own bibliography. EcoSpold1 numbers them
within the dataset, and @dataGeneratorAndPublication\@referenceToPublishedSource@
names the one the dataset was published in - the methodological report.
-}
data Source1 = Source1
    { s1Number :: !Int
    , s1FirstAuthor :: !Text
    , s1AdditionalAuthors :: !Text
    , s1Year :: !Text
    , s1Title :: !Text
    , s1TitleOfAnthology :: !Text -- Where ecoinvent puts "ecoinvent report No. 1"
    , s1Publisher :: !Text
    , s1Place :: !Text
    , s1Text :: !Text -- Where a converter that titled the source with a placeholder wrote its reference
    }
    deriving (Eq)

emptySource1 :: Source1
emptySource1 = Source1 0 "" "" "" "" "" "" "" ""

{- | The provenance a dataset states about itself, accumulated as the metadata
elements go by. Sources and persons are keyed by the number the dataset gives
them, because the elements referring to them (the published source, the
validator) may be read before or after the thing they name.
-}
data DatasetDocs = DatasetDocs
    { ddIncludedProcesses :: !Text
    , ddGeography :: !Text
    , ddTechnology :: !Text
    , ddTimePeriod :: !Text
    , ddPeriodStart :: !Text -- <startYear> or the more precise <startDate>
    , ddPeriodEnd :: !Text
    , ddSampling :: !Text
    , ddExtrapolations :: !Text
    , ddProductionVolume :: !Text
    , ddProofReading :: !Text
    , ddValidator :: !Int -- <person> number of the proof reader
    , ddPublishedSource :: !Int -- <source> number the dataset was published in
    , ddSources :: !(IM.IntMap Source1)
    , ddPersons :: !(IM.IntMap Text)
    , ddPendingSource :: !Source1 -- attributes of the open <source>
    , ddPendingPersonNumber :: !Int -- attributes of the open <person>
    , ddPendingPersonName :: !Text
    , ddTimestamp :: !Text -- <dataset timestamp>, when the dataset was created, as written
    , ddVersion :: !Text -- <dataSetInformation version>, as written
    }

emptyDatasetDocs :: DatasetDocs
emptyDatasetDocs = DatasetDocs "" "" "" "" "" "" "" "" "" "" 0 0 IM.empty IM.empty emptySource1 0 "" "" ""

-- | Parsing state accumulator
data ParseState = ParseState
    { psDatasetNumber :: !Int
    , psActivityName :: !(Maybe Text)
    , psActivityCategory :: !Text
    , psActivitySubCategory :: !Text
    , psInfrastructure :: !Bool -- the reference function states an infrastructure process
    , psLocation :: !(Maybe Text)
    , psRefUnit :: !(Maybe Text)
    , psDescription :: ![Text]
    , psExchanges :: ![ReadLine]
    -- ^ In reverse order of reading.
    , psKeys :: ![Maybe Allocation1]
    -- ^ The dataset's allocation keys, 'Nothing' for one that does not read, in reverse order.
    , psOddOutputs :: !(M.Map Text (S.Set Text))
    -- ^ The outputs read as coproducts although the group they carry does not say so, by what it says.
    , psTechFlows :: ![TechnosphereFlow]
    , psBioFlows :: ![BiosphereFlow]
    , psUnits :: ![Unit]
    , psPath :: ![BS.ByteString]
    , psContext :: !ElementContext
    , psTextAccum :: ![BS.ByteString]
    , psDocs :: !DatasetDocs -- Provenance the dataset states about itself
    , psUnplacedMedia :: !(S.Set Text)
    {- ^ The categories this dataset filed an elementary exchange under that
    'parseMedium' could not place. Such a flow carries no compartment, so no
    characterization factor reaches it and every method scores it zero: the
    reading names the word instead of letting the zero pass for an answer.
    -}
    , psUnreadableAmounts :: !(S.Set Text)
    {- ^ The exchanges of this dataset whose @meanValue@ is not a number. Such
    a row states no amount, so it is left out rather than read as zero: a zero
    row cannot be told apart from a flow the dataset really put at zero, and
    every score drawn from it would undercount without saying so.
    -}
    , psUnreadableSpreads :: ![(Text, Text)] -- exchange name and reason, reversed

    {- ^ The exchanges of this dataset whose distribution does not read, and
    why. The exchange is kept, with a fixed amount: an uncertainty analysis
    leaves it out of what it draws, and says so rather than letting a narrow
    interval pass for a sure result.
    -}
    , psUnreadableNumbers :: ![Text] -- each number that is no whole number, with what states it, reversed

    {- ^ A number names something: the dataset an input draws on, the line a key
    applies to, a source. One that does not read names nothing, and is said.
    -}
    , psCompletedActivities :: ![Either String ParsedDataset]
    }

-- | Initial parsing state
initialParseState :: ParseState
initialParseState =
    ParseState
        { psDatasetNumber = 0
        , psActivityName = Nothing
        , psActivityCategory = ""
        , psActivitySubCategory = ""
        , psInfrastructure = False
        , psLocation = Nothing
        , psRefUnit = Nothing
        , psDescription = []
        , psExchanges = []
        , psKeys = []
        , psOddOutputs = M.empty
        , psTechFlows = []
        , psBioFlows = []
        , psUnits = []
        , psPath = []
        , psContext = Other
        , psTextAccum = []
        , psDocs = emptyDatasetDocs
        , psUnplacedMedia = S.empty
        , psUnreadableAmounts = S.empty
        , psUnreadableSpreads = []
        , psUnreadableNumbers = []
        , psCompletedActivities = []
        }

-- ----------------------------------------------------------------------------
-- Shared SAX handlers (used by both parseWithXeno and parseAllWithXeno)
-- ----------------------------------------------------------------------------

-- | Drop the current element from the path, keeping accumulated text.
popPath :: ParseState -> ParseState
popPath s = s{psPath = drop 1 (psPath s)}

-- | Drop the current element from the path and clear accumulated text.
popElement :: ParseState -> ParseState
popElement s = s{psPath = drop 1 (psPath s), psTextAccum = []}

{- | Open tag: push the element onto the path and switch context on the
structural elements we care about. Groups only enter their context from
within an exchange; any other current context is preserved.
-}
onOpenTag :: ParseState -> BS.ByteString -> ParseState
onOpenTag state tagName =
    state{psPath = tagName : psPath state, psContext = newContext, psTextAccum = []}
  where
    enterGroup wrap = case psContext state of
        InExchange edata -> wrap edata
        ctx -> ctx
    newContext
        | isElement tagName "referenceFunction" = InReferenceFunction
        | isElement tagName "geography" = InGeography
        | isElement tagName "exchange" = InExchange emptyExchangeData
        | isElement tagName "inputGroup" = enterGroup InInputGroup
        | isElement tagName "outputGroup" = enterGroup InOutputGroup
        | isElement tagName "allocation" = InAllocation emptyPendingKey
        | otherwise = psContext state

-- | Attribute: route by current context to the matching field setter.
onAttribute :: ParseState -> BS.ByteString -> BS.ByteString -> ParseState
onAttribute state name value = case psContext state of
    InReferenceFunction -> setRefFunctionAttr name value state
    InGeography
        | isElement name "location" -> state{psLocation = Just (placeOfCode (bsToText value))}
        | isElement name "text" -> setDocs (\d -> d{ddGeography = bsToText value})
        | otherwise -> state
    InExchange edata -> state{psContext = InExchange (setExchangeAttr name value edata)}
    InInputGroup _ -> datasetNumberAttr
    InOutputGroup _ -> datasetNumberAttr
    InAllocation key
        | isElement name "referenceToCoProduct" -> state{psContext = InAllocation key{pkCoProduct = readKeyNumber (bsToText value)}}
        | isElement name "fraction" -> state{psContext = InAllocation key{pkFraction = readAmount (bsToText value)}}
        | otherwise -> state
    Other -> docAttr name value datasetNumberAttr
  where
    setDocs f = state{psDocs = f (psDocs state)}
    -- The dataset's numeric id lives on the <dataset> element itself, which is
    -- the head of the path. Accepting it anywhere under <dataset> let the
    -- metadata's own numbered elements (<source>, <person>) overwrite it, so
    -- what was recorded was really the last data generator's id.
    --
    -- A number that will not parse leaves the dataset with none, which drops
    -- it out of the supplier index the same way a dataset carrying no number
    -- does, rather than killing the whole load over one malformed attribute.
    datasetNumberAttr
        | isElement name "number"
        , currentElement : _ <- psPath state
        , isElement currentElement "dataset" =
            numbered "dataset number" (\n st -> st{psDatasetNumber = n}) value state
        | otherwise = state

{- | Attributes of the metadata elements a dataset states its provenance on.
EcoSpold1 writes each of them as one self-closing element carrying everything
in attributes, so the element currently open is what tells them apart - the
attribute names alone collide (@text@ is on both @\<geography\>@ and
@\<technology\>@, @number@ is on @\<dataset\>@, @\<source\>@ and @\<person\>@).
-}
docAttr :: BS.ByteString -> BS.ByteString -> ParseState -> ParseState
docAttr name value state
    | on "technology" "text" = setDocs (\d -> d{ddTechnology = txt})
    | on "timePeriod" "text" = setDocs (\d -> d{ddTimePeriod = txt})
    | on "representativeness" "samplingProcedure" = setDocs (\d -> d{ddSampling = txt})
    | on "representativeness" "extrapolations" = setDocs (\d -> d{ddExtrapolations = txt})
    | on "representativeness" "productionVolume" = setDocs (\d -> d{ddProductionVolume = txt})
    | on "validation" "proofReadingDetails" = setDocs (\d -> d{ddProofReading = txt})
    | on "validation" "proofReadingValidator" = setNumber "proofReadingValidator" (\n d -> d{ddValidator = n})
    | on "dataGeneratorAndPublication" "referenceToPublishedSource" = setNumber "referenceToPublishedSource" (\n d -> d{ddPublishedSource = n})
    | on "source" "number" = setNumber "source number" (\n d -> d{ddPendingSource = (ddPendingSource d){s1Number = n}})
    | on "source" "firstAuthor" = setSource (\s -> s{s1FirstAuthor = txt})
    | on "source" "additionalAuthors" = setSource (\s -> s{s1AdditionalAuthors = txt})
    | on "source" "year" = setSource (\s -> s{s1Year = txt})
    | on "source" "title" = setSource (\s -> s{s1Title = txt})
    | on "source" "titleOfAnthology" = setSource (\s -> s{s1TitleOfAnthology = txt})
    | on "source" "publisher" = setSource (\s -> s{s1Publisher = txt})
    | on "source" "placeOfPublications" = setSource (\s -> s{s1Place = txt})
    -- Some exporters write the line breaks of this text as a backslash and an n.
    | on "source" "text" = setSource (\s -> s{s1Text = T.strip (T.replace "\\n" "\n" txt)})
    | on "person" "number" = setNumber "person number" (\n d -> d{ddPendingPersonNumber = n})
    | on "person" "name" = setDocs (\d -> d{ddPendingPersonName = txt})
    | on "dataset" "timestamp" = setDocs (\d -> d{ddTimestamp = txt})
    | on "dataSetInformation" "version" = setDocs (\d -> d{ddVersion = txt})
    | otherwise = state
  where
    txt = bsToText value
    -- A number that will not parse leaves the reference at 0, which resolves to
    -- no source and no person rather than killing the load.
    setNumber :: Text -> (Int -> DatasetDocs -> DatasetDocs) -> ParseState
    setNumber what set = numbered what (\n st -> st{psDocs = set n (psDocs st)}) value state
    on element attr = case psPath state of
        current : _ -> isElement current element && isElement name attr
        [] -> False
    setDocs f = state{psDocs = f (psDocs state)}
    setSource f = setDocs (\d -> d{ddPendingSource = f (ddPendingSource d)})

-- | Set what an attribute numbers, at 0 when it states no whole number, which the dataset then says.
numbered :: Text -> (Int -> ParseState -> ParseState) -> BS.ByteString -> ParseState -> ParseState
numbered what set value state = case statedNumber value of
    Right n -> set (fromMaybe 0 n) state
    Left stated -> set 0 state{psUnreadableNumbers = (what <> " \"" <> stated <> "\"") : psUnreadableNumbers state}

-- | Apply a single referenceFunction attribute to the parse state.
setRefFunctionAttr :: BS.ByteString -> BS.ByteString -> ParseState -> ParseState
setRefFunctionAttr name value st
    | isElement name "name" = st{psActivityName = Just (bsToText value)}
    | isElement name "unit" = st{psRefUnit = Just (bsToText value)}
    | isElement name "category" = st{psActivityCategory = bsToText value}
    | isElement name "subCategory" = st{psActivitySubCategory = bsToText value}
    -- Read as openLCA reads it, which keys the process by it.
    | isElement name "infrastructureProcess" = st{psInfrastructure = value == "true" || value == "1"}
    | isElement name "generalComment"
    , not (BS.null value) =
        st{psDescription = bsToText value : psDescription st}
    | isElement name "includedProcesses" =
        st{psDocs = (psDocs st){ddIncludedProcesses = bsToText value}}
    | otherwise = st

-- | Apply a single exchange attribute to the in-progress exchange.
setExchangeAttr :: BS.ByteString -> BS.ByteString -> ExchangeData -> ExchangeData
setExchangeAttr name value e
    -- An unparseable number leaves the exchange at 0, which merges it with the
    -- other unnumbered exchanges of the same name and compartment rather than
    -- killing the load.
    | isElement name "number" = either (\stated -> e{exNumber = 0, exNumberUnread = Just stated}) (\n -> e{exNumber = fromMaybe 0 n}) (statedNumber value)
    | isElement name "name" = e{exName = bsToText value}
    | isElement name "category" = e{exCategory = bsToText value}
    | isElement name "subCategory" = e{exSubCategory = bsToText value}
    | isElement name "location" = e{exLocation = placeOfCode (bsToText value)}
    | isElement name "unit" = e{exUnit = bsToText value}
    -- The amount is the row's whole point, so a meanValue that will not read as
    -- a number is not stood in for: the row states none, and 'closeExchange'
    -- leaves it out.
    | isElement name "meanValue" = e{exMeanValue = readAmount (bsToText value)}
    | isElement name "CASNumber" = e{exCASNumber = bsToText value}
    | isElement name "formula" = e{exFormula = bsToText value}
    | isElement name "infrastructureProcess" = e{exInfrastructure = bsToText value == "true"}
    | isElement name "generalComment" = e{exComment = bsToText value}
    | Just key <- find (isElement name) spreadAttributes = e{exSpread = M.insert (bsToText key) (bsToText value) (exSpread e)}
    | otherwise = e

-- | The attributes of an exchange that state its distribution.
spreadAttributes :: [BS.ByteString]
spreadAttributes = ["uncertaintyType", "standardDeviation95", "minValue", "maxValue", "mostLikelyValue"]

{- | The distribution an exchange states, as factors of its amount. EcoSpold 1
numbers the kinds: 1 a lognormal whose @standardDeviation95@ is the square of
the geometric standard deviation, 2 a normal whose @standardDeviation95@ is
twice the standard deviation, 3 a triangular, 4 a uniform; 0 or nothing states
none. A distribution whose numbers spread nothing, zeros an exporter left in
the cells, states none either. One the reader cannot make sense of is the
reason, for the dataset's warnings.
-}
statedSpread :: Double -> M.Map Text Text -> Either Text (Maybe Spread)
statedSpread amount attributes = case M.lookup "uncertaintyType" attributes of
    -- The schema makes a lognormal the kind of a deviation stated with no type.
    Nothing
        | M.member "standardDeviation95" attributes -> stated (Lognormal amount . sqrt <$> number "standardDeviation95")
        | otherwise -> Right Nothing
    Just "0" -> Right Nothing
    Just "1" -> stated (Lognormal amount . sqrt <$> number "standardDeviation95")
    Just "2" -> stated (Normal amount . (/ 2) <$> number "standardDeviation95")
    Just "3" -> stated (Triangular <$> number "minValue" <*> likeliest <*> number "maxValue")
    Just "4" -> stated (Uniform <$> number "minValue" <*> number "maxValue")
    Just other -> Left ("uncertaintyType " <> other <> " names no distribution")
  where
    number :: Text -> Either Text Double
    number key = case M.lookup key attributes of
        Nothing -> Left ("no " <> key)
        Just written -> maybe (Left (key <> " \"" <> written <> "\" is not a number")) Right (readAmount written)
    -- A triangular that states no likeliest value has its amount for one.
    likeliest :: Either Text Double
    likeliest = maybe (Right amount) (const (number "mostLikelyValue")) (M.lookup "mostLikelyValue" attributes)
    stated :: Either Text Uncertainty -> Either Text (Maybe Spread)
    stated written = written >>= statedAround amount

-- | End of an opening tag: nothing to do for this format.
onEndOpen :: ParseState -> BS.ByteString -> ParseState
onEndOpen state _tagName = state

-- | Accumulate non-blank text content (also used for CDATA).
onText :: ParseState -> BS.ByteString -> ParseState
onText state content =
    let trimmed = BS.dropWhile (== 32) $ BS.dropWhileEnd (== 32) content
     in if BS.null trimmed
            then state
            else state{psTextAccum = trimmed : psTextAccum state}

-- | Close tag: finalise the element that is ending.
onCloseTag :: ParseState -> BS.ByteString -> ParseState
onCloseTag state tagName
    | isElement tagName "inputGroup" = closeGroup restoreInputGroup (\e t -> e{exInputGroup = readInputGroup t}) state
    | isElement tagName "outputGroup" = closeGroup restoreOutputGroup (\e t -> e{exOutputGroup = readOutputGroup t}) state
    | isElement tagName "exchange" = closeExchange state
    | isElement tagName "referenceToInputOutput" = closeKeyLine state
    | isElement tagName "allocation" = closeAllocation state
    | isElement tagName "referenceFunction" = (popElement state){psContext = Other}
    | isElement tagName "geography" = (popElement state){psContext = Other}
    | isElement tagName "source" = closeSource state
    | isElement tagName "person" = closePerson state
    | isElement tagName "startYear" = closeDocText (\d t -> d{ddPeriodStart = statedAsYear (ddPeriodStart d) t}) state
    | isElement tagName "endYear" = closeDocText (\d t -> d{ddPeriodEnd = statedAsYear (ddPeriodEnd d) t}) state
    | isElement tagName "startDate" = closeDocText (\d t -> d{ddPeriodStart = statedAsDate (ddPeriodStart d) t}) state
    | isElement tagName "endDate" = closeDocText (\d t -> d{ddPeriodEnd = statedAsDate (ddPeriodEnd d) t}) state
    | isElement tagName "dataset" = closeDataset state
    | otherwise = popPath state

{- | A number as an allocation key writes it, whole, around any spacing. A
number followed by anything else names no line: reading its leading digits
would apply the key to a line its author did not write.
-}
readKeyNumber :: Text -> Maybe Int
readKeyNumber t = case TR.signed TR.decimal (T.strip t) of
    Right (n, rest) | T.null rest -> Just n
    _ -> Nothing

-- | Close a @\<referenceToInputOutput\>@: one more line the open key applies to.
closeKeyLine :: ParseState -> ParseState
closeKeyLine state = case psContext state of
    InAllocation key -> (popElement state){psContext = InAllocation key{pkLines = readKeyNumber txt : pkLines key}}
    InReferenceFunction -> popElement state
    InGeography -> popElement state
    InExchange _ -> popElement state
    InInputGroup _ -> popElement state
    InOutputGroup _ -> popElement state
    Other -> popElement state
  where
    txt = T.concat (reverse (map bsToText (psTextAccum state)))

-- | Close an @\<allocation\>@: file the key with the dataset, or that it does not read.
closeAllocation :: ParseState -> ParseState
closeAllocation state = case psContext state of
    InAllocation key ->
        (popElement state)
            { psKeys = (Allocation1 <$> pkCoProduct key <*> pkFraction key <*> sequence (reverse (pkLines key))) : psKeys state
            , psContext = Other
            }
    InReferenceFunction -> popElement state
    InGeography -> popElement state
    InExchange _ -> popElement state
    InInputGroup _ -> popElement state
    InOutputGroup _ -> popElement state
    Other -> popElement state

{- | Close a @\<source\>@: file it under the number the dataset gave it, so
@referenceToPublishedSource@ can name it whichever order the two were read in.
An unnumbered source is dropped - nothing can refer to it, and it would
overwrite the previous one at key 0. So is the one the Volca writer cites for
the schema, which is no source of the dataset's.
-}
closeSource :: ParseState -> ParseState
closeSource state =
    let docs = psDocs state
        pending = ddPendingSource docs
        filed
            | s1Number pending == 0 || (s1FirstAuthor pending == unstated && s1Place pending == unstated) = ddSources docs
            | otherwise = IM.insert (s1Number pending) pending (ddSources docs)
     in (popElement state){psDocs = docs{ddSources = filed, ddPendingSource = emptySource1}}

-- | Close a @\<person\>@: file their name under their number, same as a source.
closePerson :: ParseState -> ParseState
closePerson state =
    let docs = psDocs state
        filed
            | ddPendingPersonNumber docs == 0 = ddPersons docs
            | otherwise = IM.insert (ddPendingPersonNumber docs) (ddPendingPersonName docs) (ddPersons docs)
     in (popElement state){psDocs = docs{ddPersons = filed, ddPendingPersonNumber = 0, ddPendingPersonName = ""}}

{- | A period bound the dataset states as a year. EcoSpold1 has both a
@\<startYear\>@ / @\<endYear\>@ pair and a @\<startDate\>@ / @\<endDate\>@ one
(the ESU/BAFU export writes dates on 338 of its 400 datasets, years on the
rest), so a dataset writing both states the same period twice and the year does
not overwrite a date already read.
-}
statedAsYear :: Text -> Text -> Text
statedAsYear existing t
    | T.null (T.strip existing) = T.strip t
    | otherwise = existing

-- | The same bound stated as a full date: the precise form, so it wins.
statedAsDate :: Text -> Text -> Text
statedAsDate existing t
    | T.null (T.strip t) = existing
    | otherwise = T.strip t

-- | Close an element whose documentation value is its text rather than an attribute.
closeDocText :: (DatasetDocs -> Text -> DatasetDocs) -> ParseState -> ParseState
closeDocText setField state =
    (popElement state){psDocs = setField (psDocs state) (T.strip $ T.concat $ reverse $ map bsToText (psTextAccum state))}

{- | Close an input/output group: fold its accumulated text into the parent
exchange's matching group field and return to the exchange context.
@ownGroup@ yields the exchange data to restore when the current context is
the group being closed (or, defensively, a bare exchange); any other context
just pops the element. The opposite group never restores, so a stray
</inputGroup> inside an <outputGroup> (malformed) is ignored, not merged.
-}
closeGroup :: (ElementContext -> Maybe ExchangeData) -> (ExchangeData -> Text -> ExchangeData) -> ParseState -> ParseState
closeGroup ownGroup setField state =
    case ownGroup (psContext state) of
        Just edata -> (popElement state){psContext = InExchange (setField edata txt)}
        Nothing -> popElement state
  where
    txt = T.strip $ T.concat $ reverse $ map bsToText (psTextAccum state)

{- | Exchange data to restore when closing an <inputGroup>: the group we opened,
or (defensively) a bare exchange. The opposite group does not restore.
-}
restoreInputGroup :: ElementContext -> Maybe ExchangeData
restoreInputGroup (InInputGroup edata) = Just edata
restoreInputGroup (InExchange edata) = Just edata
restoreInputGroup InOutputGroup{} = Nothing
restoreInputGroup InReferenceFunction = Nothing
restoreInputGroup InGeography = Nothing
restoreInputGroup InAllocation{} = Nothing
restoreInputGroup Other = Nothing

{- | Exchange data to restore when closing an <outputGroup>: the group we opened,
or (defensively) a bare exchange. The opposite group does not restore.
-}
restoreOutputGroup :: ElementContext -> Maybe ExchangeData
restoreOutputGroup (InOutputGroup edata) = Just edata
restoreOutputGroup (InExchange edata) = Just edata
restoreOutputGroup InInputGroup{} = Nothing
restoreOutputGroup InReferenceFunction = Nothing
restoreOutputGroup InGeography = Nothing
restoreOutputGroup InAllocation{} = Nothing
restoreOutputGroup Other = Nothing

{- | Close an exchange: build its exchange/flow/unit, accumulate them, and
record the supplier link for technosphere inputs.
-}
closeExchange :: ParseState -> ParseState
closeExchange state = case psContext state of
    InExchange edata
        | Just amount <- exMeanValue edata -> case statedSpread amount (exSpread edata) of
            Right spread -> accumulateExchange edata (spreadBy spread (buildExchange amount edata)) state
            Left reason -> accumulateExchange edata (buildExchange amount edata) state{psUnreadableSpreads = (exName edata, reason) : psUnreadableSpreads state}
        | otherwise ->
            (popElement state)
                { psUnreadableAmounts = S.insert (exName edata) (psUnreadableAmounts state)
                , psContext = Other
                }
    InInputGroup _ -> popPath state
    InOutputGroup _ -> popPath state
    InReferenceFunction -> popPath state
    InGeography -> popPath state
    InAllocation _ -> popPath state
    Other -> popPath state

{- | File one closed exchange with the dataset being read.

Matching the constructor is what forces it, and that is the point rather than a
detail: a 'ParseState' field is strict in its list, which forces the cons cell
and not the element, so an exchange left unevaluated here holds its whole
'ExchangeData' (a dozen freshly decoded 'Text's) alive. Nothing reads the
exchanges until the loader walks them, long after the file is folded, so a
file's worth of those records is resident at once and the parse costs several
times what its result does.
-}
accumulateExchange :: ExchangeData -> BuiltExchange -> ParseState -> ParseState
accumulateExchange edata BuiltExchange{beExchange = exchange, beFlow = parsedFlow, beUnit = unit} state =
    (popElement state)
        { psExchanges = ReadLine (exNumber edata) (exOutputGroup edata == Just OutAllocatedProduct) exchange : psExchanges state
        , psUnreadableNumbers = ["number \"" <> stated <> "\" of " <> exchangeNamed (exName edata) | Just stated <- [exNumberUnread edata]] <> psUnreadableNumbers state
        , psOddOutputs = case (exchange, oddOutputGroup (exOutputGroup edata)) of
            (TechnosphereExchange{techRole = Coproduct}, Just what) -> M.insertWith S.union what (S.singleton (exName edata)) (psOddOutputs state)
            _ -> psOddOutputs state
        , psTechFlows = techs
        , psBioFlows = bios
        , psUnits = unit : psUnits state
        , psUnplacedMedia = maybe id S.insert (unplacedMedium edata parsedFlow) (psUnplacedMedia state)
        , psContext = Other
        }
  where
    techs :: [TechnosphereFlow]
    bios :: [BiosphereFlow]
    (techs, bios) = case parsedFlow of
        ParsedTech tf -> (tf : psTechFlows state, psBioFlows state)
        ParsedBio bf -> (psTechFlows state, bf : psBioFlows state)

{- | What the group an output read as a coproduct says, when it is not the
format's group for one. Such a row is read as it always was: the files that
carry these groups, those this engine wrote before among them, mean a product
by it, and what the format meant by groups 1 and 3 it writes as inputs.
-}
oddOutputGroup :: Maybe OutputGroup -> Maybe Text
oddOutputGroup = \case
    Just OutAllocatedProduct -> Nothing
    Just OutReferenceProduct -> Nothing
    Just OutToNature -> Nothing
    Just OutIncludedProduct -> Just "group 1, an avoided product system, which the format writes as a negative input"
    Just OutWasteToTreatment -> Just "group 3, waste to treatment, which the format writes as an input"
    Just OutputGroupUnrecognised -> Just "a group the format does not define"
    Nothing -> Just "no group"

{- | A dataset naming no reference product but filing products in group 2,
the format's own way of writing a process of several products, takes the first
of them that makes something as its reference, which it returns: a block kept
whole is filed under its reference, and one with none would be filed under no
product. A product at zero is listed, not made, as the engine's own promotion
reads it.
-}
withAllocatedReference :: [ReadLine] -> ([ReadLine], Maybe Exchange)
withAllocatedReference rls
    | any (exchangeIsReference . rlExchange) rls = (rls, Nothing)
    | otherwise = case break candidate rls of
        (before, rl : after) -> (before <> (rl{rlExchange = asReference (rlExchange rl)} : after), Just (rlExchange rl))
        (_, []) -> (rls, Nothing)
  where
    candidate rl = rlAllocated rl && exchangeAmount (rlExchange rl) /= 0

-- | The outputs read as coproducts against their group, said once per group.
oddOutputsSeen :: ParseState -> [Text]
oddOutputsSeen st =
    [ datasetPrefix st <> "outputs " <> T.intercalate ", " (map named (S.toList names)) <> " carry " <> what <> ", and are read as coproducts"
    | (what, names) <- M.toList (psOddOutputs st)
    ]
  where
    named t = "\"" <> t <> "\""

{- | Close a dataset: snapshot the completed activity and reset per-dataset
accumulators for the next one (multi-dataset files).
-}
closeDataset :: ParseState -> ParseState
closeDataset state =
    let !result = buildResult state
     in popPath ((resetDataset state){psCompletedActivities = result : psCompletedActivities state})

{- | Clear per-dataset accumulators, preserving cross-dataset state
(psPath and psCompletedActivities).
-}
resetDataset :: ParseState -> ParseState
resetDataset state =
    state
        { psDatasetNumber = 0
        , psActivityName = Nothing
        , psActivityCategory = ""
        , psActivitySubCategory = ""
        , psInfrastructure = False
        , psLocation = Nothing
        , psRefUnit = Nothing
        , psDescription = []
        , psExchanges = []
        , psKeys = []
        , psOddOutputs = M.empty
        , psTechFlows = []
        , psBioFlows = []
        , psUnits = []
        , psContext = Other
        , psTextAccum = []
        , psDocs = emptyDatasetDocs
        , psUnplacedMedia = S.empty
        , psUnreadableAmounts = S.empty
        , psUnreadableSpreads = []
        , psUnreadableNumbers = []
        }

{- | The category an elementary exchange was filed under, when that word names
no medium this reader knows and the flow therefore came back with no
compartment. A technosphere row has no compartment to place, and says nothing.
-}
unplacedMedium :: ExchangeData -> ParsedFlow -> Maybe Text
unplacedMedium edata (ParsedBio flow)
    | isNothing (bfCompartment flow) = Just (exCategory edata)
    | otherwise = Nothing
unplacedMedium _ (ParsedTech _) = Nothing

{- | What reading one @\<exchange\>@ to its end yields: the exchange, the flow
it names and the unit it is measured in. Named fields rather than a triple, and
strict so that building one leaves nothing of the raw line behind.
-}
data BuiltExchange = BuiltExchange
    { beExchange :: !Exchange
    , beFlow :: !ParsedFlow
    , beUnit :: !Unit
    }

spreadBy :: Maybe Spread -> BuiltExchange -> BuiltExchange
spreadBy spread built = built{beExchange = withSpread spread (beExchange built)}

{- | Build exchange, flow, and unit from exchange data.

A row filed under @category="Final waste flows"@ is an elementary flow of
medium 'Waste' whatever group it carries, so it is read as biosphere
before the groups are consulted. Waste that does have a treatment is not
written that way and stays on the technosphere side.
-}
buildExchange :: Double -> ExchangeData -> BuiltExchange
buildExchange amount edata
    | isBiosphere = BuiltExchange bioEx (ParsedBio bioFlow) unit
    | otherwise = BuiltExchange techEx (ParsedTech techFlow) unit
  where
    flowId = generateFlowUUID (exNumber edata) (exName edata) category (exSubCategory edata) (exUnit edata)
    unitId = generateUnitUUID (exUnit edata)
    unit = Unit unitId (exUnit edata) (exUnit edata) ""

    isBiosphere = exInputGroup edata == Just InFromNature || exOutputGroup edata == Just OutToNature || isFinalWaste
    isInput = isJust (exInputGroup edata)
    isReferenceProduct = exOutputGroup edata == Just OutReferenceProduct
    -- Waste with no treatment modelled for it, which an EcoSpold1 export files
    -- under this category. It surfaces on inputGroup=5, the export's way of
    -- fitting a fifth flow class into a 4-type input/output model, but nothing
    -- treats it, so nothing produces it: it is an elementary flow, and reading
    -- it as an input would ask for a supplier no database can provide.
    isFinalWaste = exCategory edata == "Final waste flows"
    -- The medium a method characterizes it under, and what the flow stores.
    category = if isFinalWaste then mediumText Waste else exCategory edata

    -- Empty when the line states none: a technosphere line is then linked by
    -- name alone, and an elementary line is read at its process's place,
    -- wherever that process is later moved.
    exchangeLocation = exLocation edata

    cas = readCas (exCASNumber edata)

    -- EcoSpold1 never emits ReferenceInput (no waste-treatment encoding here).
    techRoleFor
        | isReferenceProduct = ReferenceProduct
        | isInput = Input
        | otherwise = Coproduct

    {- An EcoSpold 1 input carries the number the dataset producing it is
    published under, on the exchange's own @number@ attribute. An output
    carries its own number, which designates nobody. -}
    supplierClaim :: SupplierClaim
    supplierClaim
        | isInput, not isReferenceProduct, exNumber edata /= 0 = ClaimByDatasetNumber (exNumber edata)
        | otherwise = ClaimByProduct

    subCat = if T.null (exSubCategory edata) then Nothing else Just (exSubCategory edata)
    -- The medium of a group-4 exchange is its @category@, and EcoSpold 1 is
    -- written in more than one vocabulary there: one family of exports names
    -- the bare medium, another states the direction too. 'parseMedium' reads
    -- both. A category it still cannot place leaves the flow with no
    -- compartment, and 'unplacedMedium' carries the word to the dataset's
    -- warnings so the resulting zero score is not silent.
    compartment = case parseMedium category of
        Right medium -> Just (Compartment medium subCat)
        Left _ -> Nothing
    bioFlow = BiosphereFlow flowId (exName edata) unitId M.empty cas Nothing compartment
    bioEx =
        BiosphereExchange
            { bioFlowId = flowId
            , bioAmount = amount
            , bioUnitId = unitId
            , bioDirection = if exInputGroup edata == Just InFromNature then Resource else Emission
            , bioLocation = readExchangeLocation exchangeLocation
            , bioComment = nonEmptyText (exComment edata)
            , bioPedigree = Nothing
            , bioFormula = Nothing
            , bioSpread = Nothing
            }

    techFlow = TechnosphereFlow flowId (exName edata) unitId M.empty cas Nothing
    techEx =
        TechnosphereExchange
            { techFlowId = flowId
            , techAmount = amount
            , techUnitId = unitId
            , techRole = techRoleFor
            , techActivityLinkId = Nothing
            , techSupplierClaim = supplierClaim
            , techLocation = readExchangeLocation exchangeLocation
            , techComment = nonEmptyText (exComment edata)
            , techPedigree = Nothing
            , techFormula = Nothing
            , techShare = Nothing
            , techClassification = M.empty
            , techProperties = noProperties
            , techSpread = Nothing
            }

{- | One bibliographic line for a @\<source\>@. ecoinvent files put the
methodological report in @titleOfAnthology@ ("ecoinvent report No. 1"), which is
usually the piece a reader is after, so it follows the title directly.
-}
renderSource :: Source1 -> Text
renderSource s
    -- A converter that stands this placeholder in for the title leaves the
    -- fields empty and writes the reference in the source's text instead; a
    -- source that names its author is read from its fields as any other.
    -- With no text either, the source says nothing at all.
    | s1Title s == placeholderTitle, T.null (s1FirstAuthor s) = maybe "" T.strip (listToMaybe (T.lines (s1Text s)))
    | otherwise = case joinParts ". " [authors, s1Title s, s1TitleOfAnthology s, publisher] of
        "" -> ""
        line -> line <> "."
  where
    authors = joinParts " " [joinParts ", " [s1FirstAuthor s, s1AdditionalAuthors s], year]
    year = maybe "" (\y -> "(" <> y <> ")") (nonEmptyText (s1Year s))
    publisher = joinParts ", " [s1Publisher s, s1Place s]

-- | The title some converters give a source whose reference they wrote in its text.
placeholderTitle :: Text
placeholderTitle = "Created for EcoSpold 1 compatibility"

{- | A source as an entry of the database's literature: its title, and its
reference as its description, where SimaPro keeps a reference's text. A source
with no title, or a placeholder one, is named by its reference.

The rest of a source's text is left out: past its first line it repeats the
fields, or holds a word such as "Report" or "pdf", and would split one
reference into as many entries as there are ways of writing it.
-}
sourceDocument :: Source1 -> Maybe LibraryDocument
sourceDocument s = do
    reference <- nonEmptyText (renderSource s)
    pure
        LibraryDocument
            { documentName = fromMaybe reference (mfilter (/= placeholderTitle) (nonEmptyText (s1Title s)))
            , documentCategory = ""
            , documentSections = [DocSection "Description" reference]
            , documentFiles = []
            }

{- | The provenance sections of one dataset, in the order a reader wants them:
what the dataset covers, then how it was built, then where it was published and
who vouched for it. Given its place, whose name says nothing more when it is
all its geography says.
-}
documentationSections :: Text -> DatasetDocs -> [DocSection]
documentationSections place d =
    concat
        [ docSection includedProcessesLabel (ddIncludedProcesses d)
        , docSection geographyLabel (if ddGeography d == place then "" else ddGeography d)
        , docSection technologyLabel (ddTechnology d)
        , docSection timePeriodLabel (joinParts " " [if periodMadeUp d then "" else period, ptStated (readMadeUp (ddTimePeriod d))])
        , docSection samplingLabel (ddSampling d)
        , docSection extrapolationsLabel (ddExtrapolations d)
        , docSection productionVolumeLabel (ddProductionVolume d)
        , docSection "Published in" (maybe "" renderSource publishedIn)
        , docSection "Sources" (joinParts "\n" (map renderSource otherSources))
        , docSection "Review" (joinParts " " [ddProofReading d, reviewer])
        ]
  where
    period = joinParts " - " [ddPeriodStart d, ddPeriodEnd d]
    publishedIn = IM.lookup (ddPublishedSource d) (ddSources d)
    otherSources = IM.elems (IM.delete (ddPublishedSource d) (ddSources d))
    reviewer = maybe "" (\p -> "(" <> p <> ")") (IM.lookup (ddValidator d) (ddPersons d) >>= nonEmptyText)

{- | The number a dataset is published under, as the identifier its source gave
it. It is what an EcoSpold 1 file prints beside a process and what its own
exchanges name to reach it, so it is the string a reader has in hand.

Zero is 'psDatasetNumber' saying the dataset declared no number, or one that
would not parse, rather than a dataset numbered zero.
-}
datasetIdentifier :: Int -> Maybe NativeProcessId
datasetIdentifier 0 = Nothing
datasetIdentifier n = Just (NativeProcessId (T.pack (show n)))

{- | The fields the dataset left out and this reader stood in for.

A placeholder is indistinguishable downstream from a name the file really
carried, so the substitution is said out loud rather than merged into the data.
The geography is not among them: a dataset that declares none is recorded as
'LocationUnspecified', which says so in the type.
-}
placeholdersUsed :: ParseState -> [Text]
placeholdersUsed st =
    [ datasetPrefix st <> what
    | (what, absent) <-
        [ ("no activity name, read as \"Unknown Activity\"", isNothing (psActivityName st))
        , ("no reference unit, read as \"UNKNOWN_UNIT\"", isNothing (psRefUnit st))
        ]
    , absent
    ]

{- | What a warning about this dataset calls it. A dataset that declared no
number is left unnamed rather than called number zero, which is how
'datasetIdentifier' reads the same field.
-}
datasetPrefix :: ParseState -> Text
datasetPrefix st =
    maybe "" (\(NativeProcessId n) -> "dataset " <> n <> ": ") (datasetIdentifier (psDatasetNumber st))

{- | The compartment vocabularies this dataset used that the reader could not
place, said once for the dataset rather than once per exchange.

An elementary flow with no compartment is characterized by no method, so it
contributes zero to every score while looking like any other flow. The reading
names the words it could not place, which is what a reader needs to add them.
-}
unplacedMediaSeen :: ParseState -> [Text]
unplacedMediaSeen st
    | S.null media = []
    | otherwise =
        [ datasetPrefix st
            <> "elementary exchanges filed under "
            <> T.intercalate ", " (map quoted (S.toList media))
            <> " carry no compartment, so no method characterizes them"
        ]
  where
    media :: S.Set Text
    media = psUnplacedMedia st

    -- A group-4 row can carry no category at all, and "filed under \"\"" would
    -- name nothing; the absence is what there is to report about it.
    quoted :: Text -> Text
    quoted "" = "no category"
    quoted t = "\"" <> t <> "\""

-- A row can carry no name at all, and @exchange ""@ would name nothing.
exchangeNamed :: Text -> Text
exchangeNamed "" = "an exchange without a name"
exchangeNamed t = "exchange \"" <> t <> "\""

{- | The exchanges of this dataset that stated no amount a reader could make
sense of, said once for the dataset rather than once per row.

The row is left out, so the dataset is short a flow. Naming the rows is what
lets a reader tell that from a dataset that never carried them.
-}
unreadableAmountsSeen :: ParseState -> [Text]
unreadableAmountsSeen st
    | S.null names = []
    | otherwise =
        [ datasetPrefix st
            <> "exchanges named "
            <> T.intercalate ", " (map named (S.toList names))
            <> " state no amount that reads as a number, and are left out"
        ]
  where
    names :: S.Set Text
    names = psUnreadableAmounts st

    -- A row can carry no name at all, and "named \"\"" would name nothing.
    named :: Text -> Text
    named "" = "no name"
    named t = "\"" <> t <> "\""

-- | The exchanges whose distribution did not read, said once for the dataset.
unreadableSpreadsSeen :: ParseState -> [Text]
unreadableSpreadsSeen st
    | null spreads = []
    | otherwise =
        [ datasetPrefix st
            <> "exchanges whose distribution does not read keep a fixed amount: "
            <> T.intercalate "; " ["\"" <> name <> "\", " <> reason | (name, reason) <- reverse spreads]
        ]
  where
    spreads :: [(Text, Text)]
    spreads = psUnreadableSpreads st

{- | The edition a dataset states: the years its period starts and ends in,
and its version. A period the Volca writer made up is not the source's, and
gives no year.
-}
datasetEdition :: DatasetDocs -> EditionReading
datasetEdition d
    | periodMadeUp d = editionReading StatedEdition{seReferenceYear = Right Nothing, seValidUntil = Right Nothing, seVersion = version}
    | otherwise = editionReading StatedEdition{seReferenceYear = leadingYear (ddPeriodStart d), seValidUntil = leadingYear (ddPeriodEnd d), seVersion = version}
  where
    -- Version 0.0 is the one a dataset with no edition is given, by the Volca writer among others.
    version :: Either Text (Maybe DatasetVersion)
    version = mfilter (\v -> Just v /= mkDatasetVersion 0 0 0) <$> statedAs decimalVersion (ddVersion d)

-- | Whether the Volca writer made up the period a dataset states, by its creation or by the export.
periodMadeUp :: DatasetDocs -> Bool
periodMadeUp d = ptMadeUp (readMadeUp (ddTimePeriod d)) `elem` [Just CreationYear, Just ExportYear]

-- | Whether the Volca writer made up the day a dataset was created.
creationMadeUp :: DatasetDocs -> Bool
creationMadeUp d = ptMadeUp (readMadeUp (ddTimePeriod d)) `elem` [Just ExportYear, Just ExportDay]

{- | The version EcoSpold 1 states, a decimal number: @2.2@ is version 02.20,
@2.01@ is 02.01, @2@ is 02.00. A fraction of three digits or more has no place
in the two ILCD gives minor revisions, and reads as none.
-}
decimalVersion :: Text -> Maybe DatasetVersion
decimalVersion stated = case T.splitOn "." stated of
    [whole] -> wholeNumber whole >>= \major -> mkDatasetVersion major 0 0
    [whole, fraction]
        | T.length fraction `elem` [1, 2] -> do
            major <- wholeNumber whole
            minor <- wholeNumber (T.justifyLeft 2 '0' fraction)
            mkDatasetVersion major minor 0
    _ -> Nothing

-- | Build the final per-dataset result, applying the cut-off strategy.
buildResult :: ParseState -> Either String ParsedDataset
buildResult st =
    let name = fromMaybe "Unknown Activity" (psActivityName st)
        location = fromMaybe "GLO" (psLocation st)
        created
            | creationMadeUp (psDocs st) = Right Nothing
            | otherwise = readIsoDate (ddTimestamp (psDocs st))
        -- "GLO" above is this loader's stand-in, not something the dataset said:
        -- a dataset without a geography is recorded as declaring none.
        locationSource = maybe LocationUnspecified declaredLocationSource (psLocation st)
        refUnit = fromMaybe "UNKNOWN_UNIT" (psRefUnit st)
        description = reverse (psDescription st)
        edition = datasetEdition (psDocs st)
        flowNames = M.fromList ([(tfId f, tfName f) | f <- psTechFlows st] <> [(bfId f, bfName f) | f <- psBioFlows st])
        nameOf ex = M.findWithDefault "" (exchangeFlowId ex) flowNames
        readKeys = sequence (psKeys st)
        (readLines, chosenReference) = withAllocatedReference (reverse (psExchanges st))
        division =
            divide
                nameOf
                [(rlNumber rl, rlExchange rl) | rl <- readLines]
                (maybe [] reverse readKeys)
        classifications =
            M.fromList $
                filter
                    (not . T.null . snd)
                    [ ("Category", psActivityCategory st)
                    , ("SubCategory", psActivitySubCategory st)
                    , (infrastructureClassification, if psInfrastructure st then "true" else "")
                    ]
        activity =
            Activity
                { activityName = name
                , activityDescription = description
                , activityDocumentation = documentationSections location (psDocs st)
                , activitySynonyms = M.empty
                , activityClassification = classifications
                , activityLocation = location
                , activityLocationSource = locationSource
                , activityUnit = refUnit
                , activityLines = packExchanges (dvLines division)
                , activityParameters = M.empty
                , activityNativeType = Nothing
                , activityNativeId = datasetIdentifier (psDatasetNumber st)
                , activityFormulaCheck = Nothing
                , activityDates = noDates{datesCreated = fromRight Nothing created}
                , activityEdition = erEdition edition
                , activityQuality = noQualityRating
                }
        pack act =
            ParsedDataset
                { pdActivity = act
                , pdTechFlows = reverse (psTechFlows st)
                , pdBioFlows = reverse (psBioFlows st)
                , -- This format has no waste axis. Waste sent to treatment is a
                  -- technosphere input like any other, and waste with none is an
                  -- elementary flow, so nothing here builds a waste flow.
                  pdWasteFlows = []
                , pdUnits = reverse (psUnits st)
                , pdDatasetNumber = psDatasetNumber st
                , pdProductNumbers = [(rlNumber rl, exchangeFlowId (rlExchange rl)) | rl <- readLines, exchangeIsProductOutput (rlExchange rl)]
                , pdActivityId = Nothing
                , pdWarnings =
                    placeholdersUsed st
                        ++ unplacedMediaSeen st
                        ++ unreadableAmountsSeen st
                        ++ unreadableSpreadsSeen st
                        ++ [datasetPrefix st <> "these are no whole numbers, and are read as none: " <> T.intercalate "; " (reverse (psUnreadableNumbers st)) | not (null (psUnreadableNumbers st))]
                        ++ [datasetPrefix st <> "timestamp: " <> reason | Left reason <- [created]]
                        ++ oddOutputsSeen st
                        ++ [ datasetPrefix st <> "names no reference product, and takes its first allocated product with an amount, \"" <> nameOf ex <> "\", as its reference"
                           | Just ex <- [chosenReference]
                           ]
                        ++ [datasetPrefix st <> "an allocation key states a number or a fraction that does not read, so its keys are not applied and the block is kept whole" | Nothing <- [readKeys]]
                        ++ map (datasetPrefix st <>) (dvWarnings division)
                , pdEditionLeftOut = erLeftOut edition
                , pdLiterature = mapMaybe sourceDocument (IM.elems (ddSources (psDocs st)))
                , pdExchangeShares = dvPairs division
                }
     in -- A file that yields no exchange and names no product is not a
        -- dataset: a stray or truncated XML the SAX fold walked through without
        -- complaint. One that names its product is a process with no inventory,
        -- a placeholder an export ships for others of the file to draw on. A
        -- dataset whose every exchange was left out is a different story and
        -- says so: the reading is the reason, and the only thing a reader can
        -- act on, so it travels on the refusal rather than dying on the branch
        -- 'pdWarnings' never reaches.
        case (exchanges activity, unreadableAmountsSeen st, psActivityName st) of
            (_ : _, _, _) -> Right (pack activity)
            ([], [], Just named) -> Right (withReferenceOnly named (pack activity))
            ([], [], Nothing) -> Left "not an EcoSpold1 dataset: no exchange found"
            ([], reading, _) -> Left (T.unpack (T.intercalate "; " reading))
  where
    {- The reference product the dataset names, made in the amount of 1: with
    nothing drawn to make it, every score per unit is zero whatever the amount.
    No category on the row: the activity carries it, and a "Final waste flows"
    category would turn the row into an elementary exchange. -}
    withReferenceOnly :: Text -> ParsedDataset -> ParsedDataset
    withReferenceOnly named parsed =
        let reference =
                emptyExchangeData
                    { exNumber = psDatasetNumber st
                    , exName = named
                    , exLocation = fromMaybe "" (psLocation st)
                    , exUnit = fromMaybe "UNKNOWN_UNIT" (psRefUnit st)
                    , exOutputGroup = Just OutReferenceProduct
                    }
            BuiltExchange{beExchange = exchange, beFlow = flow, beUnit = unit} = buildExchange 1 reference
         in parsed
                { pdActivity = (pdActivity parsed){activityLines = packExchanges [exchange]}
                , pdExchangeShares = noExchangeShares
                , pdTechFlows = [tf | ParsedTech tf <- [flow]]
                , pdUnits = [unit]
                , pdWarnings =
                    pdWarnings parsed
                        ++ [datasetPrefix st <> "no inventory, read as a process making its reference product from nothing, so it scores zero"]
                }

-- | Run the shared SAX fold, surfacing any Xeno error as a String.
foldEcoSpold1 :: BS.ByteString -> Either String ParseState
foldEcoSpold1 =
    first show . X.fold onOpenTag onAttribute onEndOpen onText onCloseTag onText initialParseState

-- | Xeno SAX parser for EcoSpold1 – first dataset in the file.
parseWithXeno :: BS.ByteString -> Either String ParsedDataset
parseWithXeno xmlContent = do
    finalState <- foldEcoSpold1 xmlContent
    case psCompletedActivities finalState of
        (result : _) -> result
        [] -> buildResult finalState

{- | Parse ALL datasets from an EcoSpold1 file (multi-dataset support).
Outer Either = XML parse failure; inner Either = per-activity failure.
-}
parseAllWithXeno :: BS.ByteString -> Either String [Either String ParsedDataset]
parseAllWithXeno = fmap (reverse . psCompletedActivities) . foldEcoSpold1

-- | Send what a reading had to say to the progress log, the one place it can go.
reportReading :: FilePath -> ParsedDataset -> IO ()
reportReading path = mapM_ (reportProgress Warning . ((path ++ ": ") ++) . T.unpack) . pdWarnings

-- ============================================================================
-- Multi-dataset file support
-- ============================================================================

{- | Parse ALL datasets from a single EcoSpold1 file
Used for multi-dataset files where <ecoSpold> contains multiple <dataset> elements
Skips activities that fail (e.g. no reference product) and logs warnings

A file that yields not one dataset answers with the reason rather than with an
empty list: the caller has nothing to load and is going to say so, and the only
place the reason would otherwise be is a log line it cannot quote.
-}
streamParseAllDatasetsFromFile1 :: FilePath -> IO (Either String [ParsedDataset])
streamParseAllDatasetsFromFile1 path = do
    !xmlContent <- BS.readFile path
    case parseAllWithXeno xmlContent of
        Left err -> return $ Left (path ++ ": " ++ err)
        Right results -> do
            forM_ (lefts results) $ \e ->
                reportProgress Warning $ "Skipping dataset in " ++ path ++ ": " ++ e
            mapM_ (reportReading path) (rights results)
            return $ case rights results of
                [] -> Left (yieldedNothing path (lefts results))
                kept -> Right kept

{- | Why a file that parsed holds no process: what each of them was skipped
for, or that there were none to skip.
-}
yieldedNothing :: FilePath -> [String] -> String
yieldedNothing path [] = path ++ ": the file holds no process"
yieldedNothing path skipped = path ++ ": every process in it was skipped: " ++ intercalate "; " skipped
