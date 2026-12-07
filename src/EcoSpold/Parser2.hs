{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module EcoSpold.Parser2 (streamParseActivityAndFlowsFromFile, parseUnitConversions, MasterFlow (..), parseElementaryExchanges) where

import Amount (readAmount)
import Control.Applicative ((<|>))
import Control.Monad (mfilter, (<=<))
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight, lefts)
import Data.Indexing (uniqueIndex)
import Data.List (intercalate)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUID5
import Database.Allocation (noExchangeShares)
import EcoSpold.Common (ParsedDataset (..), bsToIntMaybe, bsToText, deducedPriceProperty, docSection, isElement, joinParts, nonEmptyText)
import qualified Expr
import Progress (ProgressLevel (..), reportProgress)
import SubstanceRegistry (nonEmptyCAS)
import Types
import qualified Xeno.DOM as XD
import qualified Xeno.SAX as X

{- | The identifier a row carries, absent where the file wrote none. An
EcoSpold 2 row says the same thing twice with it: it is what the source claims
and, at parse time, what the load has resolved.
-}
nonNil :: UUID.UUID -> Maybe UUID.UUID
nonNil linkUUID
    | linkUUID == UUID.nil = Nothing
    | otherwise = Just linkUUID

{- | Namespace UUID for generating deterministic UUIDs from invalid text
Using UUID v5 (SHA1-based) with a custom namespace for test data compatibility
-}
testDataNamespace :: UUID
testDataNamespace = UUID5.generateNamed UUID5.namespaceURL (BS.unpack $ TE.encodeUtf8 "acvengine.test")

{- | Helper to safely parse UUID from Text, generating deterministic UUID for invalid formats
This ensures test data with invalid UUIDs like "productX-uuid" get unique UUIDs
Returns (UUID, Maybe warning) to avoid unsafePerformIO in pure context
-}
parseUUID :: Text -> (UUID, Maybe String)
parseUUID txt = case UUID.fromText txt of
    Just uuid -> (uuid, Nothing)
    Nothing ->
        -- Generate deterministic UUID from the text using UUID v5
        -- This prevents deduplication issues where all invalid UUIDs would map to nil
        let generatedUUID = UUID5.generateNamed testDataNamespace (BS.unpack $ TE.encodeUtf8 txt)
            -- Only warn for non-empty invalid UUIDs (empty is expected for optional fields)
            warning =
                if T.null txt
                    then Nothing
                    else Just $ "Invalid UUID format: " ++ T.unpack txt ++ " - generated UUID: " ++ show generatedUUID
         in (generatedUUID, warning)

-- ============================================================================
-- Xeno SAX Parser Implementation (8-15x faster than xml-conduit)
-- ============================================================================

-- | Element context tracker - what element are we currently parsing?
data ElementContext
    = InActivityName
    | InGeographyShortname
    | InIntermediateExchange !IntermediateData
    | InElementaryExchange !ElementaryData
    | InGeneralCommentText
    | Other
    deriving (Eq)

{- | What the group an EcoSpold 2 exchange is filed under says about that
exchange. A dataset states one group per exchange, as an @inputGroup@ or an
@outputGroup@, and this reader takes two things from it: which side of the
activity the exchange sits on, and, for an intermediate output, whether the
group is the one that marks the reference product. The number itself names a
finer class (which kind of purchase, which kind of output) that nothing
downstream distinguishes.
-}
data ExchangeGroup
    = -- | an @inputGroup@, whatever number it states
      EntersActivity
    | {- | @outputGroup@ 0, which marks the reference product of an
      intermediate exchange and says nothing more on an elementary one
      -}
      LeavesAsReferenceProduct
    | -- | any other @outputGroup@
      LeavesActivity
    deriving (Eq, Show)

-- | The direction a biosphere exchange's group states, on its own.
sideOf :: ExchangeGroup -> BioDirection
sideOf EntersActivity = Resource
sideOf LeavesAsReferenceProduct = Emission
sideOf LeavesActivity = Emission

-- | The group a stated @inputGroup@ names, or 'Nothing' where none is stated.
readInputGroup :: Text -> Maybe ExchangeGroup
readInputGroup t
    | T.null t = Nothing
    | otherwise = Just EntersActivity

-- | The group a stated @outputGroup@ names, or 'Nothing' where none is stated.
readOutputGroup :: Text -> Maybe ExchangeGroup
readOutputGroup "" = Nothing
readOutputGroup "0" = Just LeavesAsReferenceProduct
readOutputGroup _ = Just LeavesActivity

-- | Intermediate exchange accumulator
data IntermediateData = IntermediateData
    { idFlowId :: !Text
    , idAmount :: !(Maybe Double)
    , idUnitId :: !Text
    , idFlowName :: !Text
    , idUnitName :: !Text
    , idGroup :: !(Maybe ExchangeGroup) -- group stated as an attribute on the exchange itself
    , idActivityLinkId :: !Text
    , idSynonyms :: !(M.Map Text (S.Set Text))
    , idComment :: !(Maybe (Text, Text)) -- (xml:lang, comment text) – English wins
    , idClassifications :: !(M.Map Text Text) -- per-exchange classifications (e.g. By-product classification → Waste)
    , idVariableName :: !Text -- variableName attribute (referencable from other formulas in the dataset)
    , idMathRel :: !Text -- mathematicalRelation attribute (formula defining the amount)
    , idProperties :: !ExchangeProperties -- <property> children, each per unit of the exchange amount
    , idUncertainty :: !PendingParam -- what its own <uncertainty> states
    }
    deriving (Eq)

-- | Elementary exchange accumulator
data ElementaryData = ElementaryData
    { edFlowId :: !Text
    , edAmount :: !(Maybe Double)
    , edUnitId :: !Text
    , edFlowName :: !Text
    , edUnitName :: !Text
    , edGroup :: !(Maybe ExchangeGroup) -- group stated as an attribute on the exchange itself
    , edCompartments :: ![Text]
    , edSubcompartments :: ![Text]
    , edSynonyms :: !(M.Map Text (S.Set Text))
    , edCAS :: !(Maybe Text)
    , edComment :: !(Maybe (Text, Text))
    , edVariableName :: !Text -- variableName attribute (referencable from other formulas in the dataset)
    , edMathRel :: !Text -- mathematicalRelation attribute (formula defining the amount)
    , edUncertainty :: !PendingParam -- what its own <uncertainty> states
    }
    deriving (Eq)

{- | Dataset-local formula metadata carried by an exchange: its own
@variableName@ (referencable from other formulas in the same dataset) and its
@mathematicalRelation@ (checked against the stored amount once the whole
dataset is parsed, since the variables it references may be declared after it
in the file).
-}
data FormulaAttributes = FormulaAttributes
    { efVariableName :: !(Maybe Text)
    , efMathRel :: !(Maybe Text)
    }

-- | Attribute and child accumulator for the currently-open @\<parameter\>@ element.
data PendingParam = PendingParam
    { ppVariableName :: !Text
    , ppAmount :: !(Maybe Double)
    , ppMathRel :: !Text
    , ppName :: !Text
    , ppUnit :: !Text
    , ppComment :: !Text
    , ppDistribution :: !Text -- the element under its @\<uncertainty\>@
    , ppSpread :: !(M.Map Text Double) -- that element's numeric attributes
    }
    deriving (Eq)

emptyPendingParam :: PendingParam
emptyPendingParam = PendingParam "" Nothing "" "" "" "" "" M.empty

-- | Note an attribute of the distribution an open @\<uncertainty\>@ states, if the element is one.
spreadAttribute :: ParseState -> BS.ByteString -> BS.ByteString -> PendingParam -> PendingParam
spreadAttribute st name value pending = case filter (\kind -> pathAt 0 kind st) ["lognormal", "normal", "triangular", "uniform", "beta", "gamma", "binomial", "undefined"] of
    kind : _ ->
        pending
            { ppDistribution = bsToText kind
            , ppSpread = maybe id (M.insert (bsToText name)) (readAmount (bsToText value)) (ppSpread pending)
            }
    [] -> pending

{- | The distribution a parameter's @\<uncertainty\>@ states, when it gives
every number: a lognormal's deviation is the exponential of the root of the
underlying variance, the one widened by the pedigree matrix when there is one.
-}
distribution :: PendingParam -> Maybe Uncertainty
distribution = spreading <=< fromRight Nothing . statedDistribution

{- | What an @\<uncertainty\>@ states: nothing, a distribution, or why it does
not read, which a parameter's reading drops and an exchange's reports. The
kinds VoLCA does not draw from (beta, gamma, binomial) are such a reason;
@undefined@, which gives bounds and no shape, states nothing.
-}
statedDistribution :: PendingParam -> Either Text (Maybe Uncertainty)
statedDistribution PendingParam{ppDistribution = kind, ppSpread = at} = case kind of
    "" -> Right Nothing
    "undefined" -> Right Nothing
    "lognormal" -> stated (Lognormal <$> (number "meanValue" <|> exp <$> number "mu") <*> (exp . sqrt <$> variance))
    "normal" -> stated (Normal <$> number "meanValue" <*> (sqrt <$> variance))
    "triangular" -> stated (Triangular <$> number "minValue" <*> number "mostLikelyValue" <*> number "maxValue")
    "uniform" -> stated (Uniform <$> number "minValue" <*> number "maxValue")
    other -> Left ("a " <> other <> " distribution, which VoLCA does not draw from")
  where
    number = (`M.lookup` at)
    variance = number "varianceWithPedigreeUncertainty" <|> number "variance"
    stated :: Maybe Uncertainty -> Either Text (Maybe Uncertainty)
    stated = maybe (Left ("a " <> kind <> " distribution short of one of its numbers")) (Right . Just)

{- | The distribution an exchange's own @\<uncertainty\>@ states, as factors of
its amount. One that does not read leaves the amount fixed, and says so.
-}
exchangeSpreadOf :: String -> Text -> Double -> PendingParam -> (Maybe Spread, [String])
exchangeSpreadOf kind flowId amount pending = case statedDistribution pending >>= maybe (Right Nothing) (statedAround amount) of
    Right spread -> (spread, [])
    Left reason -> (Nothing, ["[WARNING] Keeping a fixed amount on " ++ kind ++ " exchange with flow ID: " ++ T.unpack flowId ++ " - its distribution does not read: " ++ T.unpack reason])

{- | The @\<property\>@ currently open, assembled from its attributes and its
@\<name\>@ and @\<unitName\>@ children, which arrive in no fixed order and are
only complete when the element closes. A property with a @variableName@ is a
name the dataset's formulas read, as a @\<parameter\>@ is.
-}
data PendingProperty = PendingProperty
    { ppyName :: !Text
    , ppyUnit :: !Text
    , ppyVariable :: !PendingParam
    }

emptyPendingProperty :: PendingProperty
emptyPendingProperty = PendingProperty "" "" emptyPendingParam

{- | File a closed @\<property\>@ under the exchange property it names, if any.

The name is the one ecoinvent writes; a property this engine has no field for
is dropped rather than guessed at, and so is one whose @amount@ the file omits
or writes as something no number can be read from. The schema requires that
attribute, so a file missing it is malformed, and recording the zero the
absence would otherwise leave says the line weighs nothing.

The amount stays as the file states it, per unit of the exchange. A price
keeps its unit as written (@EUR2005@), currency and year together.
-}
recordProperty :: PendingProperty -> ExchangeProperties -> ExchangeProperties
recordProperty pending props = case (T.toLower (T.strip (ppyName pending)), ppAmount (ppyVariable pending)) of
    ("dry mass", Just amount) -> props{epDryMass = Just (stated amount)}
    ("wet mass", Just amount) -> props{epWetMass = Just (stated amount)}
    ("price", Just amount) -> props{epPrice = Just (StatedPrice (stated amount))}
    (name, Just amount) | name == deducedPriceProperty -> props{epPrice = Just (DeducedFromShare amount)}
    _ -> props
  where
    stated :: Double -> StatedAmount
    stated amount = StatedAmount{saUnit = T.strip (ppyUnit pending), saAmount = amount}

-- | One @\<review\>@ of the dataset: who read it, when, and what they said.
data Review = Review
    { rvReviewer :: !Text
    , rvDate :: !Text
    , rvText :: !Text
    }

emptyReview :: Review
emptyReview = Review "" "" ""

{- | The provenance a dataset states about itself, accumulated as the metadata
elements go by. Reviews are held in reverse arrival order and flipped back at
the end, the same way exchanges are.
-}
data DatasetDocs = DatasetDocs
    { ddIncludedStart :: !Text
    , ddIncludedEnd :: !Text
    , ddGeography :: !Text
    , ddTechnology :: !Text
    , ddTimePeriod :: !Text
    , ddStartDate :: !Text
    , ddEndDate :: !Text
    , ddSystemModel :: !Text
    , ddSampling :: !Text
    , ddExtrapolations :: !Text
    , ddPublishedAuthor :: !Text
    , ddPublishedYear :: !Text
    , ddPublishedPages :: !Text
    , ddReviews :: ![Review]
    , ddPendingReview :: !Review -- the open <review>, filed when it closes
    , ddElementLang :: !Text -- xml:lang of the element currently open, whichever it is
    , ddCreated :: !Text -- fileAttributes/@creationTimestamp, as written
    , ddLastEdited :: !Text -- fileAttributes/@lastEditTimestamp, as written
    , ddMajorRevision :: !Text -- fileAttributes/@majorRevision, as written
    , ddMinorRevision :: !Text -- fileAttributes/@minorRevision, as written
    }

emptyDatasetDocs :: DatasetDocs
emptyDatasetDocs = DatasetDocs "" "" "" "" "" "" "" "" "" "" "" "" "" [] emptyReview "" "" "" "" ""

{- | Update a comment slot with a newly seen `<comment xml:lang="…">` text.
Prefer English; otherwise keep the first non-empty entry. Empty / blank
incoming text never overwrites an existing slot.
-}
pickComment :: Maybe (Text, Text) -> Text -> Text -> Maybe (Text, Text)
pickComment existing lang txt =
    let s = T.strip txt
     in if T.null s
            then existing
            else case existing of
                Just ("en", _) -> existing
                _ | lang == "en" -> Just ("en", s)
                Nothing -> Just (lang, s)
                Just _ -> existing

-- | Parsing state accumulator for SAX parsing
data ParseState = ParseState
    { psActivityName :: !(Maybe Text)
    , psLocation :: !(Maybe Text)
    , psRefUnit :: !(Maybe Text)
    , psDescription :: ![Text]
    , psExchanges :: ![(Exchange, FormulaAttributes)]
    , psTechFlows :: ![TechnosphereFlow]
    , psBioFlows :: ![BiosphereFlow]
    , psWasteFlows :: ![WasteFlow]
    , psUnits :: ![Unit]
    , psPath :: ![BS.ByteString] -- Element path stack
    , psContext :: !ElementContext
    , psTextAccum :: ![BS.ByteString] -- Accumulated text content
    , psPendingGroup :: !(Maybe ExchangeGroup) -- group stated as a child element of the open exchange
    , psWarnings :: ![String] -- Accumulated warnings (emitted in IO after fold)
    , psClassifications :: !(M.Map Text Text) -- Classification system -> value
    , psPendingClassSystem :: !Text -- Current classification system name
    , psPendingCommentLang :: !Text -- xml:lang on the currently-open <comment>
    , psActivityType :: !(Maybe Int) -- ecospold2 <activity activityType="1..8"> attribute
    , psSpecialActivityType :: !(Maybe Int) -- ecospold2 <activity specialActivityType="…"> attribute
    , psActivityId :: !(Maybe UUID) -- ecospold2 <activity id="…"> attribute, when it is a UUID
    , psParams :: !(M.Map Text Double) -- <parameter> variableName → amount (amounts are pre-evaluated in the source)
    , psAmbiguousParams :: !(S.Set Text) -- variableNames declared twice with two amounts, struck from psParams at the end
    , psParamExprs :: !(M.Map Text Text) -- <parameter> variableName → mathematicalRelation (raw formula, for inspection)
    , psParamAbout :: !(M.Map Text PendingParam) -- <parameter> variableName → what the file says of it
    , psPendingParam :: !PendingParam -- attribute accumulator for the open <parameter>
    , psPendingProperty :: !PendingProperty -- attribute and child accumulator for the open <property>
    , psDocs :: !DatasetDocs -- Provenance the dataset states about itself
    }

-- | Initial parsing state
initialParseState :: ParseState
initialParseState =
    ParseState
        { psActivityName = Nothing
        , psLocation = Nothing
        , psRefUnit = Nothing
        , psDescription = []
        , psExchanges = []
        , psTechFlows = []
        , psBioFlows = []
        , psWasteFlows = []
        , psUnits = []
        , psPath = []
        , psContext = Other
        , psTextAccum = []
        , psPendingGroup = Nothing
        , psWarnings = []
        , psClassifications = M.empty
        , psPendingClassSystem = ""
        , psPendingCommentLang = ""
        , psActivityType = Nothing
        , psSpecialActivityType = Nothing
        , psActivityId = Nothing
        , psParams = M.empty
        , psAmbiguousParams = S.empty
        , psParamExprs = M.empty
        , psParamAbout = M.empty
        , psPendingParam = emptyPendingParam
        , psPendingProperty = emptyPendingProperty
        , psDocs = emptyDatasetDocs
        }

{- | Build the source-native activity-type record from the ecospold2
@activityType@ and @specialActivityType@ attribute values, both verbatim
integers from the XML. Returns 'Nothing' when the primary @activityType@
attribute is absent (we never fabricate a value).

Labels are the ecoinvent v3 schema's documented strings. Unknown codes
keep the integer and yield an empty label rather than a guess.
-}
ecoSpoldNativeType :: Maybe Int -> Maybe Int -> Maybe NativeActivityType
ecoSpoldNativeType Nothing _ = Nothing
ecoSpoldNativeType (Just code) special =
    Just
        EcoSpoldActivityType
            { eatCode = code
            , eatLabel = ecoSpoldActivityTypeLabel code
            , eatSpecialCode = special
            , eatSpecialLabel = ecoSpoldSpecialActivityTypeLabel <$> special
            }

{- | ecospold2 activityType enum labels (v3 schema). Unknown codes yield an
explicit "Unknown (code N)" sentinel so a future spec extension or a
parser bug is visible to consumers, not silently empty.
-}
ecoSpoldActivityTypeLabel :: Int -> Text
ecoSpoldActivityTypeLabel = \case
    1 -> "Ordinary transforming activity"
    2 -> "Market activity"
    3 -> "IO activity"
    4 -> "Residual activity"
    5 -> "Production mix"
    6 -> "Import activity"
    7 -> "Correction activity"
    8 -> "Market group"
    n -> "Unknown (code " <> T.pack (show n) <> ")"

{- | ecospold2 specialActivityType enum labels (v3 schema). Same unknown-code
treatment as 'ecoSpoldActivityTypeLabel'.
-}
ecoSpoldSpecialActivityTypeLabel :: Int -> Text
ecoSpoldSpecialActivityTypeLabel = \case
    0 -> "Default"
    1 -> "Hard link"
    2 -> "Pre-aggregation"
    3 -> "Combined production with byproducts"
    4 -> "Combined production without byproducts"
    5 -> "Combined production"
    6 -> "Import activity"
    n -> "Unknown (code " <> T.pack (show n) <> ")"

-- ============================================================================
-- SAX state combinators (pure, allocation-neutral – inlined into the fold)
-- ============================================================================

-- | Concatenated, entity-decoded text accumulated since the element opened.
accumText :: ParseState -> Text
accumText = T.concat . reverse . map bsToText . psTextAccum

-- | Pop one element off the path stack.
popPath :: ParseState -> ParseState
popPath st = st{psPath = drop 1 (psPath st)}

-- | The common close-tag epilogue: pop the path and discard accumulated text.
popText :: ParseState -> ParseState
popText st = (popPath st){psTextAccum = []}

{- | Transform the open @\<property\>@ accumulator and close the child that
carried the text, whichever child it was.
-}
onPendingProperty :: (PendingProperty -> PendingProperty) -> ParseState -> ParseState
onPendingProperty f st = (popText st){psPendingProperty = f (psPendingProperty st)}

-- | Is the element at the given depth (0 = currently-open tag) named @name@?
pathAt :: Int -> BS.ByteString -> ParseState -> Bool
pathAt depth name st = case drop depth (psPath st) of
    (e : _) -> isElement e name
    [] -> False

{- | Transform the open exchange accumulator, leaving non-exchange contexts
untouched. The exhaustive match lives here so the call sites stay wildcard-free.
-}
mapExchange ::
    (IntermediateData -> IntermediateData) ->
    (ElementaryData -> ElementaryData) ->
    ElementContext ->
    ElementContext
mapExchange fi fe = \case
    InIntermediateExchange d -> InIntermediateExchange (fi d)
    InElementaryExchange d -> InElementaryExchange (fe d)
    InActivityName -> InActivityName
    InGeographyShortname -> InGeographyShortname
    InGeneralCommentText -> InGeneralCommentText
    Other -> Other

-- | Apply per-kind updates to the open exchange accumulator, then pop path+text.
onExchange ::
    (IntermediateData -> IntermediateData) ->
    (ElementaryData -> ElementaryData) ->
    ParseState ->
    ParseState
onExchange fi fe st = popText st{psContext = mapExchange fi fe (psContext st)}

-- | The currently-open intermediate exchange, if any.
currentIntermediate :: ParseState -> Maybe IntermediateData
currentIntermediate st = case psContext st of
    InIntermediateExchange d -> Just d
    InElementaryExchange _ -> Nothing
    InActivityName -> Nothing
    InGeographyShortname -> Nothing
    InGeneralCommentText -> Nothing
    Other -> Nothing

-- | The currently-open elementary exchange, if any.
currentElementary :: ParseState -> Maybe ElementaryData
currentElementary st = case psContext st of
    InElementaryExchange d -> Just d
    InIntermediateExchange _ -> Nothing
    InActivityName -> Nothing
    InGeographyShortname -> Nothing
    InGeneralCommentText -> Nothing
    Other -> Nothing

-- | Are we inside a @generalComment@ @\<text\>@ element?
inGeneralComment :: ParseState -> Bool
inGeneralComment st = case psContext st of
    InGeneralCommentText -> True
    InIntermediateExchange _ -> False
    InElementaryExchange _ -> False
    InActivityName -> False
    InGeographyShortname -> False
    Other -> False

{- | Attributes of the metadata elements that carry the dataset's provenance:
the period it covers, where it was published, who reviewed it. Routed by the
element currently open, since the same attribute names appear in several blocks.
-}
docAttr :: BS.ByteString -> BS.ByteString -> ParseState -> ParseState
docAttr name value state
    | on "timePeriod" "startDate" = setDocs (\d -> d{ddStartDate = txt})
    | on "timePeriod" "endDate" = setDocs (\d -> d{ddEndDate = txt})
    | on "dataGeneratorAndPublication" "publishedSourceFirstAuthor" = setDocs (\d -> d{ddPublishedAuthor = txt})
    | on "dataGeneratorAndPublication" "publishedSourceYear" = setDocs (\d -> d{ddPublishedYear = txt})
    | on "dataGeneratorAndPublication" "pageNumbers" = setDocs (\d -> d{ddPublishedPages = txt})
    | on "review" "reviewerName" = setReview (\r -> r{rvReviewer = txt})
    | on "review" "reviewDate" = setReview (\r -> r{rvDate = txt})
    | on "fileAttributes" "creationTimestamp" = setDocs (\d -> d{ddCreated = txt})
    | on "fileAttributes" "lastEditTimestamp" = setDocs (\d -> d{ddLastEdited = txt})
    | on "fileAttributes" "majorRevision" = setDocs (\d -> d{ddMajorRevision = txt})
    | on "fileAttributes" "minorRevision" = setDocs (\d -> d{ddMinorRevision = txt})
    -- ecospold2 states the language on the element carrying the text, not on
    -- the <comment> around it, which is why 'psPendingCommentLang' does not
    -- see it. Kept for whichever element is open, since the multilingual ones
    -- are not only the <text> children.
    | isElement name "xml:lang" = setDocs (\d -> d{ddElementLang = txt})
    | otherwise = state
  where
    txt = bsToText value
    on element attr = pathAt 0 element state && isElement name attr
    setDocs f = state{psDocs = f (psDocs state)}
    setReview f = setDocs (\d -> d{ddPendingReview = f (ddPendingReview d)})

{- | The creation and the last edit a dataset's file attributes state. A
timestamp that is not one is reported and left out, never read as some other day.
-}
datasetDates :: DatasetDocs -> (DatasetDates, [Text])
datasetDates d =
    ( noDates{datesCreated = fromRight Nothing created, datesLastRevised = fromRight Nothing lastEdited}
    , lefts [created, lastEdited]
    )
  where
    created, lastEdited :: Either Text (Maybe Day)
    created = first ("creationTimestamp: " <>) (readIsoDate (ddCreated d))
    lastEdited = first ("lastEditTimestamp: " <>) (readIsoDate (ddLastEdited d))

{- | The edition a dataset states: the years its period starts and ends in,
and the revision its file attributes give, major and minor. The release is
the version of the format, not of the dataset, and is not read.
-}
datasetEdition :: DatasetDocs -> EditionReading
datasetEdition d = editionReading StatedEdition{seReferenceYear = leadingYear (ddStartDate d), seValidUntil = leadingYear (ddEndDate d), seVersion = revision}
  where
    revision :: Either Text (Maybe DatasetVersion)
    revision = case (T.strip (ddMajorRevision d), T.strip (ddMinorRevision d)) of
        ("", "") -> Right Nothing
        (major, minor) -> maybe (Left (major <> "." <> minor)) (Right . Just) $ do
            m <- wholeNumber major
            n <- wholeNumber minor
            mkDatasetVersion m n 0

{- | Which documentation field the element now closing belongs to, if any,
given how far up the path the element it documents sits. ecospold2 wraps a free
text in @\<comment\>\<text\>@ and a review's words in @\<details\>\<text\>@, so
closing a @\<text\>@ looks two levels up; files that write the text straight
into the @\<comment\>@ (the shape the exchange comments already accept) look
one level up.
-}
docTextTarget :: Int -> ParseState -> Maybe (DatasetDocs -> Text -> DatasetDocs)
docTextTarget depth state
    | documents "geography" = Just (\d t -> d{ddGeography = paragraph (ddGeography d) t})
    | documents "technology" = Just (\d t -> d{ddTechnology = paragraph (ddTechnology d) t})
    | documents "timePeriod" = Just (\d t -> d{ddTimePeriod = paragraph (ddTimePeriod d) t})
    | documents "review" = Just (\d t -> d{ddPendingReview = appendReview (ddPendingReview d) t})
    | otherwise = Nothing
  where
    documents element = pathAt depth element state
    appendReview r t = r{rvText = paragraph (rvText r) t}

-- | Successive @\<text index="…"\>@ elements are the paragraphs of one field.
paragraph :: Text -> Text -> Text
paragraph existing t = joinParts "\n" [existing, t]

{- | Capture a metadata text into the field it documents. A text stating a
language other than English is skipped, the same preference 'pickComment'
applies to exchange comments; ecospold2 states it on the @\<text\>@ when there
is one and on the @\<comment\>@ otherwise, so the caller passes whichever it
read.
-}
captureDocText :: Int -> Text -> ParseState -> ParseState
captureDocText depth lang state = case docTextTarget depth state of
    Just setField | readableAsEnglish lang -> state{psDocs = setField (psDocs state) (accumText state)}
    _ -> state

{- | Is a stated language one this reader keeps? An element stating none is
taken at its word; ecospold2 repeats a translated element once per language,
and keeping them all would leave whichever came last.
-}
readableAsEnglish :: Text -> Bool
readableAsEnglish lang = lang `elem` ["", "en"]

{- | Close an element whose whole text content is one documentation field.

@samplingProcedure@, @extrapolations@ and the rest state their language on
themselves rather than on a @\<text\>@ child, and a dataset that says the same
thing twice writes the element twice. Skipping the other languages is what
stops the German version from replacing the English one; refusing a blank is
what stops an empty repeat from erasing the section.
-}
closeDocText :: (DatasetDocs -> Text -> DatasetDocs) -> ParseState -> ParseState
closeDocText setField state = case nonEmptyText (accumText state) of
    Just txt | readableAsEnglish (ddElementLang (psDocs state)) -> popText state{psDocs = setField (psDocs state) txt}
    _ -> popText state

{- | Close a @\<review\>@, keeping what a person signed and dropping what the
database's own checker filed.

ecoinvent runs an automated check and files its report as a review under the
reviewer name @[System]@: mass-balance warnings and property deviations,
kilobytes per dataset addressed to the build process rather than to a reader.
Which of the two a review is cannot be read off its content - measured over
1500 ecoinvent datasets, 488 of those machine reports are written in
@\<details\>@ exactly like a person's, and 578 reviews signed by a named person
carry no text at all, only who passed the dataset and when. So the reviewer's
name is what decides, and the only other review dropped is one that says
nothing whatsoever.
-}
closeReview :: ParseState -> ParseState
closeReview state =
    let docs = psDocs state
        pending = ddPendingReview docs
        automated = T.strip (rvReviewer pending) == "[System]"
        saysNothing = T.null (joinParts " " [rvReviewer pending, rvDate pending, rvText pending])
        kept
            | automated || saysNothing = ddReviews docs
            | otherwise = pending : ddReviews docs
     in popText state{psDocs = docs{ddReviews = kept, ddPendingReview = emptyReview}}

{- | The provenance sections of one dataset, in the order a reader wants them:
what the dataset covers, then how it was built, then where it was published and
who vouched for it.
-}
documentationSections :: DatasetDocs -> [DocSection]
documentationSections d =
    concat
        [ docSection includedActivitiesLabel (joinParts " " [ddIncludedStart d, ddIncludedEnd d])
        , docSection "Geography" (ddGeography d)
        , docSection technologyLabel (ddTechnology d)
        , docSection timePeriodLabel (joinParts " " [period, ddTimePeriod d])
        , docSection systemModelLabel (ddSystemModel d)
        , docSection "Sampling procedure" (ddSampling d)
        , docSection "Extrapolations" (ddExtrapolations d)
        , docSection "Published in" (joinParts ", " [publishedBy, ddPublishedPages d])
        , docSection "Review" (joinParts "\n" (map renderReview (reverse (ddReviews d))))
        ]
  where
    period = joinParts " - " [ddStartDate d, ddEndDate d]
    publishedBy = joinParts " " [ddPublishedAuthor d, parenthesised (ddPublishedYear d)]
    renderReview r = joinParts ": " [joinParts " " [rvReviewer r, parenthesised (rvDate r)], rvText r]
    parenthesised = maybe "" (\t -> "(" <> t <> ")") . nonEmptyText

-- | Build a 'Unit', substituting placeholders for a missing unit name.
mkUnit :: UUID -> Text -> Unit
mkUnit uuid name
    | T.null name = Unit uuid "UNKNOWN_UNIT" "?" ""
    | otherwise = Unit uuid name name ""

{- | The group an exchange is filed under: what its own attribute states,
falling back to the child @\<inputGroup\>@ / @\<outputGroup\>@ element that
most exports write instead. 'Nothing' where the exchange states neither.
-}
resolveGroup :: Maybe ExchangeGroup -> ParseState -> Maybe ExchangeGroup
resolveGroup stated st = stated <|> psPendingGroup st

-- | Warning emitted (as a singleton, else empty) when an exchange has no unit name.
missingUnitWarning :: String -> Text -> Text -> [String]
missingUnitWarning kind flowId unitNm =
    [ "[WARNING] Missing unit name for "
        ++ kind
        ++ " exchange with flow ID: "
        ++ T.unpack flowId
        ++ " - using 'UNKNOWN_UNIT' placeholder"
    | T.null unitNm
    ]

{- | An exchange whose @amount@ attribute is not a number states no amount, so
it is left out of the dataset rather than read as zero. A zero row is
indistinguishable from a flow the dataset really put at zero, and every score
drawn from it would undercount without saying so.
-}
unreadableAmountWarning :: String -> Text -> [String]
unreadableAmountWarning kind flowId =
    [ "[WARNING] Dropping "
        ++ kind
        ++ " exchange with flow ID: "
        ++ T.unpack flowId
        ++ " - amount missing or not a number"
    ]

-- | Parse a UUID, treating the empty string as the nil UUID (no warning).
parseUUIDOrNil :: Text -> (UUID, Maybe String)
parseUUIDOrNil t
    | T.null t = (UUID.nil, Nothing)
    | otherwise = parseUUID t

-- | Second argument when non-blank, otherwise the fallback.
nonBlankOr :: Text -> Text -> Text
nonBlankOr fallback t = if T.null t then fallback else t

{- | File a read exchange, or the flow it names, with the dataset being read.

The bangs are what make a parse cost what its result costs. A 'ParseState' list
field is strict in the list, which forces the cons cell and leaves the element a
thunk holding every intermediate the line was read from; nothing looks at an
exchange until the loader walks it, long after the file is folded, so without
these a whole file's raw readings are resident at once. Each of these types is
strict in all its fields, so head-normal form is the whole value.
-}
addExchange :: Exchange -> FormulaAttributes -> ParseState -> ParseState
addExchange !ex !ef st = st{psExchanges = (ex, ef) : psExchanges st}

addTechFlow :: TechnosphereFlow -> ParseState -> ParseState
addTechFlow !f st = st{psTechFlows = f : psTechFlows st}

addBioFlow :: BiosphereFlow -> ParseState -> ParseState
addBioFlow !f st = st{psBioFlows = f : psBioFlows st}

addWasteFlow :: WasteFlow -> ParseState -> ParseState
addWasteFlow !f st = st{psWasteFlows = f : psWasteFlows st}

{- | Set a text of the open @\<parameter\>@ from one of its children: the
English one when the dataset repeats it per language, and never a blank.
-}
aboutParameter :: (PendingParam -> Text -> PendingParam) -> Text -> ParseState -> ParseState
aboutParameter set lang state = case nonEmptyText (accumText state) of
    Just txt | readableAsEnglish lang -> state{psPendingParam = set (psPendingParam state) txt}
    _ -> state

{- | Declare a name the dataset's formulas read, from a @\<parameter\>@ or a
@\<property\>@: its amount is pre-evaluated in the source. An entry with no
@variableName@ has nothing to contribute and is skipped; one with a
@variableName@ but no usable amount is dropped with a warning, since formulas
referencing it will fail to evaluate downstream.
-}
declareVariable :: String -> PendingParam -> ParseState -> ParseState
declareVariable element pending@PendingParam{ppVariableName = var, ppAmount = amt, ppMathRel = rel} state = case (nonEmptyText var, amt) of
    (Just v, Just a)
        | S.member v (psAmbiguousParams state) -> state
        | Just previous <- M.lookup v (psParams state)
        , previous /= a ->
            state
                { psAmbiguousParams = S.insert v (psAmbiguousParams state)
                , psWarnings = ("[WARNING] Ignoring <" ++ element ++ "> \"" ++ T.unpack v ++ "\" - declared twice with two amounts") : psWarnings state
                }
        | otherwise ->
            state
                { psParams = M.insert v a (psParams state)
                , psParamExprs = maybe (psParamExprs state) (\r -> M.insert v r (psParamExprs state)) (nonEmptyText rel)
                , psParamAbout = M.insert v pending (psParamAbout state)
                }
    (Just v, Nothing) ->
        state{psWarnings = ("[WARNING] Ignoring <" ++ element ++ "> \"" ++ T.unpack v ++ "\" - missing or unparseable amount") : psWarnings state}
    (Nothing, _) -> state

{- | Leave the exchange context: pop the path/text, clear the pending groups
and file whatever the reading has to say. The exchange itself contributes
nothing, which is what closing a dropped one amounts to.
-}
leaveExchange :: [String] -> ParseState -> ParseState
leaveExchange warns st =
    (popText st)
        { psContext = Other
        , psPendingGroup = Nothing
        , psWarnings = warns ++ psWarnings st
        }

{- | Leave the exchange context, recording the unit it named. The unit is
forced for the reason the accumulators above are: its name is read from the
exchange's own record, so an unforced one holds that record until the loader
walks the units.
-}
finishExchange :: Unit -> [String] -> ParseState -> ParseState
finishExchange !unit warns st = (leaveExchange warns st){psUnits = unit : psUnits st}

{- | Check exchange @mathematicalRelation@ formulas against the dataset-local
environment: the dataset's @\<parameter\>@ variables plus every exchange's own
@variableName@ bound to its stored amount.

The stored amount always stays authoritative. EcoSpold2 sources carry
pre-evaluated amounts, and this evaluator only supports a subset of the
formula language (no cross-dataset @Ref@, no @LiveLink@), so its result
serves as a consistency check, not a replacement. It reads that subset as this
language writes it and not as SimaPro does: a @\/\/@ has no meaning here, so a
relation carrying one is counted unevaluable rather than cut short at it.
Divergences are expected in real EcoSpold2 databases
(system-model exports rescale amounts without updating the copied formulas),
so nothing is logged: the outcome is recorded on the activity for the
database quality report.
-}
checkFormulas :: FormulaNames -> [(Exchange, Maybe Relation)] -> Maybe FormulaCheck
checkFormulas names relations = case checked of
    [] -> Nothing
    _ ->
        Just
            FormulaCheck
                { fcEvaluated = length evaluated
                , fcDivergent = length divergent
                , fcUnevaluable = length unevaluable
                , fcDivergentExample = listToMaybe (map example divergent)
                , fcUnevaluableExample = listToMaybe unevaluable
                }
  where
    unevaluable :: [Text]
    unevaluable = [refusal rel refused | (_, rel, Left refused) <- checked]
    declaredTwice :: Text -> Bool
    declaredTwice = isAmbiguous names
    refusal :: Text -> Expr.Refusal -> Text
    refusal rel refused = "\"" <> rel <> "\": " <> reason refused
    -- The evaluator can only call a name without a value unknown. For a name
    -- the file declares with two amounts that is not what happened, so those
    -- names are given apart, with what the file does say about them.
    reason :: Expr.Refusal -> Text
    reason = \case
        unreadable@(Expr.Unreadable _) -> Expr.describeRefusal unreadable
        Expr.Unresolved missing ->
            T.intercalate "; " $
                maybe [] (pure . Expr.describeRefusal . Expr.Unresolved) (NE.nonEmpty (NE.filter (not . declaredTwice) missing))
                    <> ["different amounts declared for " <> T.intercalate ", " twice | let twice = NE.filter declaredTwice missing, not (null twice)]
    checked = [(ex, rel, snd <$> reading) | (ex, Just (Relation rel reading)) <- relations]
    evaluated = [(ex, rel, v) | (ex, rel, Right v) <- checked]
    divergent = [(ex, rel, v) | (ex, rel, v) <- evaluated, not (nearlyEqual v (exchangeAmount ex))]
    example (ex, rel, v) =
        "\""
            <> rel
            <> "\" evaluates to "
            <> T.pack (show v)
            <> " but the process stores "
            <> T.pack (show (exchangeAmount ex))

-- | The quality check's judgement: within 1e-9 of the larger amount, and of 1 below it.
nearlyEqual :: Double -> Double -> Bool
nearlyEqual a b = abs (a - b) <= 1e-9 * max 1 (max (abs a) (abs b))

{- | The names a dataset's formulas read, with their values, and the unit
conversions of its database. A @\<parameter\>@ and an exchange
@variableName@ share one space of names, so both go in together, and a name
given two amounts, by the file or by two of its lines, has none.
-}
data FormulaNames = FormulaNames
    { fnValues :: !(M.Map Text Double)
    , fnAmbiguous :: !(S.Set Text)
    , fnConversions :: !Expr.UnitConversions
    }

formulaNames :: Expr.UnitConversions -> M.Map Text Double -> S.Set Text -> [(Exchange, FormulaAttributes)] -> FormulaNames
formulaNames conversions params struckParams pairs = FormulaNames values (S.map T.toLower struckParams <> S.difference (S.fromList (map (T.toLower . fst) declarations)) (M.keysSet values)) conversions
  where
    declarations :: [(Text, Double)]
    declarations = M.toList params ++ [(v, exchangeAmount ex) | (ex, ef) <- pairs, Just v <- [efVariableName ef]]

    values :: M.Map Text Double
    values = amountsAgreedOn declarations

isAmbiguous :: FormulaNames -> Text -> Bool
isAmbiguous names = (`S.member` fnAmbiguous names) . T.toLower

{- | A formula of the dataset in VoLCA's language, when it gives the amount
the dataset states at the dataset's values. Any other is not what gave that
amount, and keeping it would change the number at the next computation.
A system model writes a waste output's amount negated and leaves its formula
as it was, so a formula giving the opposite amount is kept negated.
-}
keptFormula :: Double -> Relation -> Maybe Text
keptFormula amount (Relation _ reading) = do
    (tree, value) <- either (const Nothing) Just reading
    text <- either (const Nothing) Just (Expr.written tree)
    listToMaybe ([text | Expr.agrees value amount] <> [Expr.render (Expr.Binary Expr.Multiply tree (Expr.Literal (-1))) | Expr.agrees value (negate amount)])

{- | A relation of the dataset, read once: the quality check and the kept
formula both start from this one reading, and the value is the one its tree
gives at the dataset's values.
-}
data Relation = Relation !Text (Either Expr.Refusal (Expr.Formula, Double))

-- | An exchange as read, with what the file says of its formula and that formula's one reading.
data ReadLine = ReadLine
    { rlExchange :: !Exchange
    , rlAttributes :: !FormulaAttributes
    , rlRelation :: !(Maybe Relation)
    }

relation :: FormulaNames -> Text -> Relation
relation names text = Relation text $ do
    tree <- Expr.readFormula (Expr.EcoSpold2 (fnConversions names)) text
    (,) tree <$> Expr.evaluateFormula (Expr.EcoSpold2 (fnConversions names)) (fnValues names) tree

{- | An exchange with what its amount follows: its relation, when kept, and
the name other formulas read it by, unless the dataset gives that name two
amounts. A named line whose relation is not kept follows its stated number.
-}
withKeptFormula :: FormulaNames -> ReadLine -> Exchange
withKeptFormula names ReadLine{rlExchange = ex, rlAttributes = ef, rlRelation = rel} = withFormula (kept <|> stated) ex
  where
    name :: Maybe Text
    name = efVariableName ef >>= \n -> if isAmbiguous names n then Nothing else Just n

    kept :: Maybe ExchangeFormula
    kept = ExchangeFormula name <$> (keptFormula (exchangeAmount ex) =<< rel)

    stated :: Maybe ExchangeFormula
    stated = (\n -> ExchangeFormula (Just n) (Expr.render (Expr.Literal (exchangeAmount ex)))) <$> name

{- | Bind each variable the declarations agree on, and leave the rest unbound.

Two declarations of one name with two amounts leave the formulas that use it no
single reading, and taking whichever was read last would make the check above
answer on a coin toss. Unbound, those formulas come back unevaluable, which is
what this check already reports when it cannot judge.

The names are folded to lower case because 'Expr.evaluate' looks them up that
way: judging agreement on the exact spelling would let @Water@ and @water@ both
bind, and the evaluator would then silently keep one of the two.
-}
amountsAgreedOn :: [(Text, Double)] -> M.Map Text Double
amountsAgreedOn kvs = M.mapMaybe agreed (M.fromListWith (++) [(T.toLower k, [v]) | (k, v) <- kvs])
  where
    agreed :: [Double] -> Maybe Double
    agreed [] = Nothing
    agreed (v : vs) = if all (== v) vs then Just v else Nothing

{- | The fields the dataset left out and this reader stood in for.

A placeholder is indistinguishable downstream from a name the file really
carried, so the substitution is said out loud rather than merged into the data.
The geography is not among them: a dataset that declares none is recorded as
'LocationUnspecified', which says so in the type.
-}
placeholdersUsed :: ParseState -> [Text]
placeholdersUsed st =
    [ what
    | (what, absent) <-
        [ ("no activity name, read as \"Unknown Activity\"", isNothing (psActivityName st))
        , ("no reference unit, read as \"UNKNOWN_UNIT\"", isNothing (psRefUnit st))
        ]
    , absent
    ]

-- | Xeno SAX parser implementation
parseWithXeno :: Expr.UnitConversions -> BS.ByteString -> Either String ParsedDataset
parseWithXeno conversions xmlContent = do
    finalState <- first show (X.fold openTag attribute endOpen text closeTag cdata initialParseState xmlContent)
    buildResult finalState
  where
    -- Open tag handler - update path and context
    openTag state tagName =
        let newPath = tagName : psPath state
            cleanState
                | isElement tagName "intermediateExchange" || isElement tagName "elementaryExchange" =
                    state{psPendingGroup = Nothing}
                | isElement tagName "comment" =
                    state{psPendingCommentLang = ""}
                | isElement tagName "parameter" =
                    state{psPendingParam = emptyPendingParam}
                | isElement tagName "property" =
                    state{psPendingProperty = emptyPendingProperty}
                | otherwise = state
            newContext
                | isElement tagName "activityName" = InActivityName
                | isElement tagName "shortname" && any (isElement "geography") (psPath cleanState) = InGeographyShortname
                | isElement tagName "intermediateExchange" =
                    InIntermediateExchange (IntermediateData "" Nothing "" "" "" Nothing "" M.empty Nothing M.empty "" "" noProperties emptyPendingParam)
                | isElement tagName "elementaryExchange" =
                    InElementaryExchange (ElementaryData "" Nothing "" "" "" Nothing [] [] M.empty Nothing Nothing "" "" emptyPendingParam)
                | isElement tagName "text" && any (isElement "generalComment") (psPath cleanState) = InGeneralCommentText
                -- Classification elements: don't switch context. Handled via psTextAccum + psPendingClassSystem.
                -- Switching context here would destroy InIntermediateExchange when classifications appear inside exchanges.
                -- DON'T switch context for child elements (synonym, compartment, etc) - keep parent exchange context
                | otherwise = psContext cleanState
         in -- The language is forgotten at every open tag, so an element
            -- stating none is read as unstated rather than as its
            -- predecessor's.
            cleanState
                { psPath = newPath
                , psContext = newContext
                , psTextAccum = []
                , psDocs = (psDocs cleanState){ddElementLang = ""}
                }

    -- Attribute handler - extract attributes
    attribute state name value =
        let isInsideProperty = pathAt 0 "property" state
            -- The amount and unit an open <property> states. The exchange arms
            -- above refuse both under the same guard, so this is the only
            -- reader of them.
            onProperty st
                | isInsideProperty && isElement name "amount" = variable st (\v -> v{ppAmount = readAmount (bsToText value)})
                | isInsideProperty && isElement name "variableName" = variable st (\v -> v{ppVariableName = bsToText value})
                | isInsideProperty && isElement name "mathematicalRelation" = variable st (\v -> v{ppMathRel = bsToText value})
                -- The language of a child of the property, which keeps the English one.
                | pathAt 1 "property" state && isElement name "xml:lang" = st{psDocs = (psDocs st){ddElementLang = bsToText value}}
                | pathAt 1 "uncertainty" state && pathAt 2 "property" state = variable st (spreadAttribute state name value)
                | otherwise = st
            variable :: ParseState -> (PendingParam -> PendingParam) -> ParseState
            variable st f = st{psPendingProperty = (psPendingProperty st){ppyVariable = f (ppyVariable (psPendingProperty st))}}
            -- xml:lang on the currently-open <comment>; remembered until closeTag.
            -- Attribute order is not significant for entity ref selection – we
            -- only need the lang at close-time.
            withLang st
                | pathAt 0 "comment" state && isElement name "xml:lang" = st{psPendingCommentLang = bsToText value}
                | otherwise = st
         in case psContext state of
                InIntermediateExchange idata ->
                    let updated
                            | isElement name "intermediateExchangeId" = idata{idFlowId = bsToText value}
                            | isElement name "amount" && not isInsideProperty = idata{idAmount = readAmount (bsToText value)}
                            | isElement name "unitId" && not isInsideProperty = idata{idUnitId = bsToText value}
                            | isElement name "inputGroup" = idata{idGroup = readInputGroup (bsToText value) <|> idGroup idata}
                            | isElement name "outputGroup" = idata{idGroup = readOutputGroup (bsToText value) <|> idGroup idata}
                            | isElement name "activityLinkId" = idata{idActivityLinkId = bsToText value}
                            | isElement name "variableName" && not isInsideProperty = idata{idVariableName = bsToText value}
                            | isElement name "mathematicalRelation" && not isInsideProperty = idata{idMathRel = bsToText value}
                            | pathAt 1 "uncertainty" state && pathAt 2 "intermediateExchange" state = idata{idUncertainty = spreadAttribute state name value (idUncertainty idata)}
                            | otherwise = idata
                     in onProperty (withLang state{psContext = InIntermediateExchange updated})
                InElementaryExchange edata ->
                    let updated
                            | isElement name "elementaryExchangeId" = edata{edFlowId = bsToText value}
                            | isElement name "amount" && not isInsideProperty = edata{edAmount = readAmount (bsToText value)}
                            | isElement name "unitId" && not isInsideProperty = edata{edUnitId = bsToText value}
                            | isElement name "inputGroup" = edata{edGroup = readInputGroup (bsToText value) <|> edGroup edata}
                            | isElement name "outputGroup" = edata{edGroup = readOutputGroup (bsToText value) <|> edGroup edata}
                            | isElement name "casNumber" = edata{edCAS = nonEmptyCAS (bsToText value)}
                            | isElement name "variableName" && not isInsideProperty = edata{edVariableName = bsToText value}
                            | isElement name "mathematicalRelation" && not isInsideProperty = edata{edMathRel = bsToText value}
                            | pathAt 1 "uncertainty" state && pathAt 2 "elementaryExchange" state = edata{edUncertainty = spreadAttribute state name value (edUncertainty edata)}
                            | otherwise = edata
                     in onProperty (withLang state{psContext = InElementaryExchange updated})
                InGeneralCommentText -> withLang state
                _ ->
                    -- Attributes on the <activity> opening tag carry the
                    -- ecospold2 activityType and specialActivityType enums;
                    -- attributes on a <parameter> carry its variableName,
                    -- pre-evaluated amount and mathematicalRelation formula.
                    let onActivity = pathAt 0 "activity" state
                        onParameter = pathAt 0 "parameter" state
                        pending = psPendingParam state
                        captured
                            | onActivity && isElement name "activityType" =
                                state{psActivityType = bsToIntMaybe value}
                            | onActivity && isElement name "specialActivityType" =
                                state{psSpecialActivityType = bsToIntMaybe value}
                            | onActivity && isElement name "id" =
                                state{psActivityId = UUID.fromText (bsToText value)}
                            | onParameter && isElement name "variableName" =
                                state{psPendingParam = pending{ppVariableName = bsToText value}}
                            | onParameter && isElement name "amount" =
                                state{psPendingParam = pending{ppAmount = readAmount (bsToText value)}}
                            | onParameter && isElement name "mathematicalRelation" =
                                state{psPendingParam = pending{ppMathRel = bsToText value}}
                            | pathAt 1 "uncertainty" state && pathAt 2 "parameter" state =
                                state{psPendingParam = spreadAttribute state name value pending}
                            | otherwise = docAttr name value state
                     in onProperty (withLang captured)

    -- End of opening tag - no action needed for SAX
    endOpen state _tagName = state

    -- Text content handler - accumulate text
    text state content =
        let trimmed = BS.dropWhile (== 32) $ BS.dropWhileEnd (== 32) content -- Trim spaces
         in if BS.null trimmed
                then state
                else state{psTextAccum = trimmed : psTextAccum state}

    -- Close tag handler - finalize elements
    closeTag state tagName
        | isElement tagName "activityName" =
            (popText state){psActivityName = Just (accumText state), psContext = Other}
        | isElement tagName "comment" && pathAt 1 "parameter" state =
            (popText (aboutParameter (\p t -> p{ppComment = t}) (psPendingCommentLang state) state)){psPendingCommentLang = ""}
        | isElement tagName "comment" =
            -- Capture <comment> text only when the immediate parent is the
            -- exchange itself, not a nested <property>. Property comments
            -- describe the property (e.g. "carbon content"), not the exchange.
            let txt = accumText state
                lang = psPendingCommentLang state
                st' =
                    onExchange
                        (\d -> if pathAt 1 "intermediateExchange" state then d{idComment = pickComment (idComment d) lang txt} else d)
                        (\d -> if pathAt 1 "elementaryExchange" state then d{edComment = pickComment (edComment d) lang txt} else d)
                        -- A metadata comment written without a <text> child is
                        -- captured here, before onExchange pops the path.
                        (captureDocText 1 lang state)
             in st'{psPendingCommentLang = ""}
        | isElement tagName "shortname" && psContext state == InGeographyShortname =
            (popText state){psLocation = Just (accumText state), psContext = Other}
        | isElement tagName "intermediateExchange" =
            case currentIntermediate state of
                Nothing -> popPath state
                Just idata
                    | Just amount <- idAmount idata ->
                        let group = resolveGroup (idGroup idata) state
                            isInput = group == Just EntersActivity
                            -- Reference products are identified ONLY by outputGroup="0"; this holds for
                            -- normal production (positive amount) and waste treatment (negative amount).
                            -- Negative inputs (e.g. wastewater discharge) are never reference products.
                            isReferenceProduct = group == Just LeavesAsReferenceProduct
                            -- The one waste marker EcoSpold2 carries: an intermediateExchange
                            -- classified (System='By-product classification', Value='Waste'), a waste
                            -- output that consumers treat via a treatment activity.
                            isWasteFlow = M.lookup "By-product classification" (idClassifications idata) == Just "Waste"
                            (flowUUID, flowWarn) = parseUUID (idFlowId idata)
                            (unitUUID, unitWarn) = parseUUID (idUnitId idata)
                            (linkUUID, linkWarn) = parseUUIDOrNil (idActivityLinkId idata)
                            (spread, spreadWarn) = exchangeSpreadOf "intermediate" (idFlowId idata) amount (idUncertainty idata)
                            warns =
                                catMaybes [flowWarn, unitWarn, linkWarn]
                                    ++ missingUnitWarning "intermediate" (idFlowId idata) (idUnitName idata)
                                    ++ spreadWarn
                            techRoleFor
                                | isReferenceProduct = ReferenceProduct
                                | isInput = Input
                                | otherwise = Coproduct
                            resolvedFlowName = nonBlankOr (idFlowId idata) (idFlowName idata)
                            unit = mkUnit unitUUID (idUnitName idata)
                            techExchange =
                                TechnosphereExchange
                                    { techFlowId = flowUUID
                                    , techAmount = amount
                                    , techUnitId = unitUUID
                                    , techRole = techRoleFor
                                    , techActivityLinkId = nonNil linkUUID
                                    , techSupplierClaim = maybe ClaimByProduct ClaimById (nonNil linkUUID)
                                    , techLocation = "" -- EcoSpold2: no per-exchange location
                                    , techComment = snd <$> idComment idata
                                    , techPedigree = Nothing
                                    , techFormula = Nothing
                                    , techShare = Nothing
                                    , -- A product's taxonomy (CPC, HS) is carried onto
                                      -- its process; the waste marker is not a taxonomy,
                                      -- and an input's classification describes another
                                      -- process's product, which that process carries.
                                      techClassification = if isInput then M.empty else M.delete "By-product classification" (idClassifications idata)
                                    , techProperties = idProperties idata
                                    , techSpread = spread
                                    }
                            techFlow = TechnosphereFlow flowUUID resolvedFlowName unitUUID (idSynonyms idata) Nothing Nothing
                            wasteExchange =
                                WasteExchange
                                    { waFlowId = flowUUID
                                    , waAmount = amount
                                    , waUnitId = unitUUID
                                    , waIsInput = isInput
                                    , waActivityLinkId = nonNil linkUUID
                                    , waSupplierClaim = maybe ClaimByProduct ClaimById (nonNil linkUUID)
                                    , waLocation = ""
                                    , waComment = snd <$> idComment idata
                                    , waPedigree = Nothing
                                    , waFormula = Nothing
                                    , waSpread = spread
                                    }
                            wasteFlow = WasteFlow flowUUID resolvedFlowName unitUUID (idSynonyms idata) Nothing Nothing
                            -- A waste-classified flow normally routes to the waste axis. The one
                            -- exception is the reference flow of a waste-treatment / market-for-waste
                            -- activity: it is itself waste (negative amount, outputGroup="0") yet it
                            -- IS the reference product. Diverting it to the waste axis leaves the
                            -- activity with no reference product, so 'applyCutoffStrategy' rejects it
                            -- and the whole dataset is dropped – silently severing every input that
                            -- links into the treatment subsystem.
                            refOnWasteAxis = isWasteFlow && not isReferenceProduct
                            -- A reference at zero is another product the file lists beside its
                            -- own ('Database.Allocation.normalise' drops it), so its unit is
                            -- taken only while no other has been read.
                            newRefUnit
                                | isReferenceProduct
                                , not (T.null (idUnitName idata))
                                , amount /= 0 || isNothing (psRefUnit state) =
                                    Just (idUnitName idata)
                                | otherwise = psRefUnit state
                            formula = FormulaAttributes (nonEmptyText (idVariableName idata)) (nonEmptyText (idMathRel idata))
                            base = (finishExchange unit warns state){psRefUnit = newRefUnit}
                         in if refOnWasteAxis
                                then addExchange wasteExchange formula (addWasteFlow wasteFlow base)
                                else addExchange techExchange formula (addTechFlow techFlow base)
                    | otherwise ->
                        leaveExchange (unreadableAmountWarning "intermediate" (idFlowId idata)) state
        | isElement tagName "elementaryExchange" =
            case currentElementary state of
                Nothing -> popPath state
                Just edata
                    | Just amount <- edAmount edata ->
                        let group = resolveGroup (edGroup edata) state
                            -- A missing compartment becomes 'Nothing', not an empty 'Compartment ""'
                            -- sentinel – the latter used to silently collide with method-side empty mediums.
                            -- A medium the reader cannot place is reported and the
                            -- compartment dropped, rather than carried as a string
                            -- nothing downstream can bucket.
                            mediumReading = case edCompartments edata of
                                (c : _) | not (T.null c) -> Just (parseMedium c)
                                _ -> Nothing
                            mCompName = mediumReading >>= either (const Nothing) Just
                            subCompartment = case edSubcompartments edata of
                                (s : _) | not (T.null s) -> Just s
                                _ -> Nothing
                            compartment = case (mCompName, subCompartment) of
                                (Nothing, Nothing) -> Nothing
                                (Just c, sc) -> Just (Compartment c sc)
                                (Nothing, Just _) -> Nothing -- sub without medium is meaningless; drop
                                -- Biosphere direction: prefer inputGroup/outputGroup, else fall back to the
                                -- compartment heuristic (natural-resource flows are extractions).
                                -- An inventory indicator is the exception: it counts what the activity
                                -- sends away, and a source writes the same indicator under both groups
                                -- from one dataset to the next, so the group is not information. Reading
                                -- it would make the direction of a flow depend on which dataset one
                                -- happens to look at, and cost the writers that reconstruct direction
                                -- from the compartment their round-trip.
                            fromCompartment = if mCompName == Just NaturalResource then Resource else Emission
                            direction
                                | isInventoryIndicator = Emission
                                | otherwise = maybe fromCompartment sideOf group
                            isInventoryIndicator = mCompName == Just InventoryIndicator
                            (flowUUID, flowWarn) = parseUUID (edFlowId edata)
                            (unitUUID, unitWarn) = parseUUID (edUnitId edata)
                            mediumWarn = case mediumReading of
                                Just (Left got) -> Just (unknownMedium got)
                                Just (Right _) -> Nothing
                                Nothing -> Nothing
                            (spread, spreadWarn) = exchangeSpreadOf "elementary" (edFlowId edata) amount (edUncertainty edata)
                            warns =
                                catMaybes [flowWarn, unitWarn, mediumWarn]
                                    ++ missingUnitWarning "elementary" (edFlowId edata) (edUnitName edata)
                                    ++ spreadWarn
                            resolvedFlowName = nonBlankOr (edFlowId edata) (edFlowName edata)
                            unit = mkUnit unitUUID (edUnitName edata)
                            bioExchange =
                                BiosphereExchange
                                    { bioFlowId = flowUUID
                                    , bioAmount = amount
                                    , bioUnitId = unitUUID
                                    , bioDirection = direction
                                    , bioLocation = "" -- EcoSpold2: no per-exchange location
                                    , bioComment = snd <$> edComment edata
                                    , bioPedigree = Nothing
                                    , bioFormula = Nothing
                                    , bioSpread = spread
                                    }
                            bioFlow = BiosphereFlow flowUUID resolvedFlowName unitUUID (edSynonyms edata) (edCAS edata) Nothing compartment
                            formula = FormulaAttributes (nonEmptyText (edVariableName edata)) (nonEmptyText (edMathRel edata))
                            base = finishExchange unit warns state
                         in addExchange bioExchange formula (addBioFlow bioFlow base)
                    | otherwise ->
                        leaveExchange (unreadableAmountWarning "elementary" (edFlowId edata)) state
        | isElement tagName "text" =
            if inGeneralComment state
                then
                    let txt = accumText state
                        withDesc = if T.null txt then state else state{psDescription = txt : psDescription state}
                     in (popText withDesc){psContext = Other}
                else popText (captureDocText 2 (ddElementLang (psDocs state)) state)
        | isElement tagName "includedActivitiesStart" = closeDocText (\d t -> d{ddIncludedStart = t}) state
        | isElement tagName "includedActivitiesEnd" = closeDocText (\d t -> d{ddIncludedEnd = t}) state
        | isElement tagName "systemModelName" = closeDocText (\d t -> d{ddSystemModel = t}) state
        | isElement tagName "samplingProcedure" = closeDocText (\d t -> d{ddSampling = t}) state
        | isElement tagName "extrapolations" = closeDocText (\d t -> d{ddExtrapolations = t}) state
        | isElement tagName "review" = closeReview state
        | isElement tagName "name" && pathAt 1 "parameter" state =
            popText (aboutParameter (\p t -> p{ppName = t}) (ddElementLang (psDocs state)) state)
        | isElement tagName "unitName" && pathAt 1 "parameter" state =
            popText (aboutParameter (\p t -> p{ppUnit = t}) (ddElementLang (psDocs state)) state)
        | isElement tagName "name" =
            let txt = accumText state
             in if pathAt 1 "property" state
                    then onPendingProperty (\pending -> if readableAsEnglish (ddElementLang (psDocs state)) then pending{ppyName = txt} else pending) state
                    else onExchange (\d -> d{idFlowName = txt}) (\d -> d{edFlowName = txt}) state
        | isElement tagName "unitName" =
            let txt = accumText state
             in if pathAt 1 "property" state
                    then onPendingProperty (\pending -> if readableAsEnglish (ddElementLang (psDocs state)) then pending{ppyUnit = txt} else pending) state
                    else onExchange (\d -> d{idUnitName = txt}) (\d -> d{edUnitName = txt}) state
        | isElement tagName "property" =
            let filed = case psContext state of
                    InIntermediateExchange idata ->
                        state{psContext = InIntermediateExchange idata{idProperties = recordProperty (psPendingProperty state) (idProperties idata)}}
                    InElementaryExchange _ -> state
                    InActivityName -> state
                    InGeographyShortname -> state
                    InGeneralCommentText -> state
                    Other -> state
                pending = psPendingProperty state
             in (popText (declareVariable "property" (ppyVariable pending){ppName = ppyName pending, ppUnit = ppyUnit pending} filed)){psPendingProperty = emptyPendingProperty}
        | isElement tagName "synonym" =
            let txt = T.strip (accumText state)
                ins m = if T.null txt then m else M.insertWith S.union "en" (S.singleton txt) m
             in onExchange (\d -> d{idSynonyms = ins (idSynonyms d)}) (\d -> d{edSynonyms = ins (edSynonyms d)}) state
        -- inputGroup / outputGroup: stash the pending value, keep the parent exchange context.
        | isElement tagName "inputGroup" =
            (popText state){psPendingGroup = readInputGroup (T.strip (accumText state)) <|> psPendingGroup state}
        | isElement tagName "outputGroup" =
            (popText state){psPendingGroup = readOutputGroup (T.strip (accumText state)) <|> psPendingGroup state}
        | isElement tagName "compartment" =
            let txt = T.strip (accumText state)
                add d = if T.null txt then d else d{edCompartments = txt : edCompartments d}
             in onExchange id add state
        | isElement tagName "subcompartment" =
            let txt = T.strip (accumText state)
                add d = if T.null txt then d else d{edSubcompartments = txt : edSubcompartments d}
             in onExchange id add state
        | isElement tagName "parameter" =
            popText (declareVariable "parameter" (psPendingParam state) state){psPendingParam = emptyPendingParam}
        | isElement tagName "classificationSystem" =
            (popText state){psPendingClassSystem = T.strip (accumText state)}
        | isElement tagName "classificationValue" =
            let txt = T.strip (accumText state)
                sys = psPendingClassSystem state
             in popText $
                    if T.null sys || T.null txt
                        then state
                        else case currentIntermediate state of
                            -- Exchange-scoped classification (e.g. By-product → Waste).
                            Just d -> state{psContext = InIntermediateExchange d{idClassifications = M.insert sys txt (idClassifications d)}}
                            -- Otherwise an activity-level classification.
                            Nothing -> state{psClassifications = M.insert sys txt (psClassifications state)}
        | otherwise =
            popPath state

    -- CDATA handler - treat as text
    cdata = text

    -- Build final result from parse state
    buildResult :: ParseState -> Either String ParsedDataset
    buildResult st =
        let name = fromMaybe "Unknown Activity" (psActivityName st)
            location = fromMaybe "GLO" (psLocation st)
            -- "GLO" above is this loader's stand-in, not something the dataset
            -- said: a dataset without a geography declares none.
            locationSource = maybe LocationUnspecified declaredLocationSource (psLocation st)
            description = reverse (psDescription st) -- Reverse to get correct order
            refUnit = fromMaybe "UNKNOWN_UNIT" (psRefUnit st)
            nativeType = ecoSpoldNativeType (psActivityType st) (psSpecialActivityType st)
            pairs = reverse (psExchanges st)
            -- A variable the file declared twice with two amounts names no
            -- value, so it is not one of the dataset's parameters.
            params = M.withoutKeys (psParams st) (psAmbiguousParams st)
            names = formulaNames conversions params (psAmbiguousParams st) pairs
            parameters = M.mapWithKey parameter params
            -- A calculated parameter's spread follows from what it reads.
            parameter var value =
                let pending = M.findWithDefault emptyPendingParam var (psParamAbout st)
                 in Parameter
                        { parameterDefinition = maybe (InputParameter value (distribution pending)) (\f -> CalculatedParameter f (Just value)) (keptFormula value . relation names =<< M.lookup var (psParamExprs st))
                        , parameterUnit = nonEmptyText (ppUnit pending)
                        , -- A name that is the variable's says nothing more, and written back as one it would grow at each read.
                          parameterDescription = joinParts "\n" [if T.toLower (ppName pending) == T.toLower var then "" else ppName pending, ppComment pending]
                        }
            -- Each relation read once, for the quality check and the kept formula alike.
            readings = [ReadLine ex ef (relation names <$> efMathRel ef) | (ex, ef) <- pairs]
            formulaCheck = checkFormulas names [(rlExchange r, rlRelation r) | r <- readings]
            (dates, dateWarnings) = datasetDates (psDocs st)
            edition = datasetEdition (psDocs st)
            -- Apply cutoff strategy to exchanges
            activity =
                Activity
                    { activityName = name
                    , activityDescription = description
                    , activityDocumentation = documentationSections (psDocs st)
                    , activitySynonyms = M.empty
                    , activityClassification = psClassifications st
                    , activityLocation = location
                    , activityLocationSource = locationSource
                    , activityUnit = refUnit
                    , activityLines = packExchanges (map (withKeptFormula names) readings)
                    , activityParameters = parameters
                    , activityNativeType = nativeType
                    , activityNativeId = Nothing
                    , activityFormulaCheck = formulaCheck
                    , activityDates = dates
                    , activityEdition = erEdition edition
                    }
         in -- A file that yields no exchange at all is not a dataset: a stray or
            -- truncated XML the SAX fold walked through without complaint. A
            -- dataset whose every exchange was left out is a different story and
            -- says so: the reading is the reason, and the only thing a reader can
            -- act on, so it travels on the refusal rather than dying on the branch
            -- 'pdWarnings' never reaches.
            case (exchanges activity, reverse (psWarnings st)) of
                ([], []) -> Left "not an EcoSpold2 dataset: no exchange found"
                ([], reading) -> Left (intercalate "; " reading)
                (_ : _, _) ->
                    Right
                        ParsedDataset
                            { pdActivity = activity
                            , pdTechFlows = reverse (psTechFlows st)
                            , pdBioFlows = reverse (psBioFlows st)
                            , pdWasteFlows = reverse (psWasteFlows st)
                            , pdUnits = reverse (psUnits st)
                            , -- This format addresses a supplier by UUID, so it
                              -- numbers no dataset and links none by number.
                              pdDatasetNumber = 0
                            , pdProductNumbers = []
                            , pdActivityId = psActivityId st
                            , pdWarnings = map T.pack (reverse (psWarnings st)) ++ placeholdersUsed st ++ dateWarnings
                            , pdEditionLeftOut = erLeftOut edition
                            , pdLiterature = []
                            , pdExchangeShares = noExchangeShares
                            }

-- | Parse EcoSpold file using Xeno SAX parser
streamParseActivityAndFlowsFromFile :: Expr.UnitConversions -> FilePath -> IO (Either String ParsedDataset)
streamParseActivityAndFlowsFromFile conversions path = do
    !xmlContent <- BS.readFile path
    -- The failure is named after its file like the warnings below: read across
    -- an archive of several thousand, a reason that names no file is a reason
    -- nobody can act on.
    let parsed = first ((path ++ ": ") ++) (parseWithXeno conversions xmlContent)
    either (const (pure ())) (reportReading path) parsed
    return parsed

{- | The factors of a database's master data files @UnitConversions.xml@,
which its formulas' @UnitConversion@ reads: one per @\<unitConversion\>@,
from its English @unitFromName@ to its English @unitToName@. Two rows giving
two factors from one unit to another, in one file or across them, leave no
single factor, so the tables are refused naming them.
-}
parseUnitConversions :: [BS.ByteString] -> Either String Expr.UnitConversions
parseUnitConversions files = do
    roots <- traverse (first show . XD.parse) files
    rows <- traverse conversion (concatMap (named "unitConversion") roots)
    first repeatedPairs (uniqueIndex (nubOrd rows))
  where
    repeatedPairs :: NE.NonEmpty (Text, Text) -> String
    repeatedPairs pairs = "more than one conversion from " <> intercalate ", " [T.unpack from <> " to " <> T.unpack to | (from, to) <- NE.toList pairs]

    conversion :: XD.Node -> Either String ((Text, Text), Double)
    conversion node = do
        let factorText = maybe "" bsToText (lookup "factor" (XD.attributes node))
        factor <- maybe (Left ("unit conversion factor is not a number: " <> T.unpack factorText)) Right (readAmount factorText)
        from <- side "unitFromName" node
        to <- side "unitToName" node
        Right ((from, to), factor)

    side :: BS.ByteString -> XD.Node -> Either String Text
    side element = maybe (Left ("unit conversion without an English " <> show element)) Right . englishText element

{- | An elementary flow as the master data file @ElementaryExchanges.xml@
describes it: what a table of characterization factors, which names its flows
by name and compartment alone, is missing to be read as a method.
-}
data MasterFlow = MasterFlow
    { mfId :: !Text
    -- ^ The @id@ attribute as written, empty when absent.
    , mfName :: !Text
    , mfCompartment :: !Text
    , mfSubcompartment :: !Text
    , mfUnit :: !Text
    , mfCAS :: !(Maybe Text)
    -- ^ As the file writes it, padding included; 'Nothing' when it states none.
    }
    deriving (Eq, Show)

-- | Every @\<elementaryExchange\>@ of an @ElementaryExchanges.xml@, by its English names.
parseElementaryExchanges :: BS.ByteString -> Either String [MasterFlow]
parseElementaryExchanges bytes = do
    root <- first show (XD.parse bytes)
    traverse flow (named "elementaryExchange" root)
  where
    flow :: XD.Node -> Either String MasterFlow
    flow node = do
        name <- required "name" node
        compartment <- maybe (Left (T.unpack name <> ": elementary exchange without a compartment")) Right (listToMaybe (named "compartment" node))
        top <- required "compartment" compartment
        unit <- required "unitName" node
        Right
            MasterFlow
                { mfId = maybe "" bsToText (lookup "id" (XD.attributes node))
                , mfName = name
                , mfCompartment = top
                , mfSubcompartment = fromMaybe "" (englishText "subcompartment" compartment)
                , mfUnit = unit
                , mfCAS = mfilter (not . T.null) (T.strip . bsToText <$> lookup "casNumber" (XD.attributes node))
                }
    required element node = maybe (Left ("elementary exchange without an English " <> show element)) Right (englishText element node)

-- | The stripped English text of the first child of that name.
englishText :: BS.ByteString -> XD.Node -> Maybe Text
englishText element node = case filter english (named element node) of
    found : _ -> Just (T.strip (T.concat [bsToText t | XD.Text t <- XD.contents found]))
    [] -> Nothing
  where
    english = readableAsEnglish . maybe "" bsToText . lookup "xml:lang" . XD.attributes

named :: BS.ByteString -> XD.Node -> [XD.Node]
named element = filter ((`isElement` element) . XD.name) . XD.children

-- | Send what a reading had to say to the progress log, the one place it can go.
reportReading :: FilePath -> ParsedDataset -> IO ()
reportReading path = mapM_ (reportProgress Warning . ((path ++ ": ") ++) . T.unpack) . pdWarnings
