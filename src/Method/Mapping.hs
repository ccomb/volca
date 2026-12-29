{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -O2 #-}

{- | Flow Mapping Engine

Maps characterization factor flows from LCIA methods to database flows
using a configurable cascade of MapperHandles (plugin architecture).
Default cascade: UUID → Name → Synonym → CAS.
-}
module Method.Mapping (
    -- * Mapping functions
    MapContext (..),
    MatchedLines (..),
    matchMethodFlows,
    lciaLine,
    resolveCF,
    isPatternCF,
    patternPrefix,
    viewFor,
    flowMediumSub,
    isExclusionCF,
    isLiteralCF,
    LineSubject (..),
    Selector (..),
    lineSubject,
    expandPatternCF,
    dropExcludedMappings,
    reachedWithout,
    exclusionWarning,
    compartmentGapWarning,
    Placing (..),
    buildMapContext,
    mapContextFor,

    -- * LCIA scoring
    CF (..),
    CFUnit (..),
    MethodTables (..),
    MethodVocabulary (..),
    methodVocabulary,
    withSynonymNames,
    SubReading (..),
    subReadings,
    readsLine,
    readMappings,
    foldSub,
    EnergyPrice (..),
    energyPriceOf,
    MethodIndex (..),
    LCIAOutcome (..),
    UncharacterizedFlow (..),
    SimilarCF (..),
    SimilarReason (..),
    UncharacterizedOpts (..),
    defaultUncharacterizedOpts,
    buildMethodTables,
    ContestedFactor (..),
    contestedFactors,
    buildMethodIndex,
    fillBroadcastVector,
    zeroedMatchedCFs,
    fillRegionalActivityWeights,
    reweigh,
    Participant (..),
    regionalizedContributionsCrossDB,
    regionalizedProcessContributions,
    RegionalActivityWeights (..),
    computeLCIAScore,
    computeLCIAScoreFromTables,
    LongTermMode (..),
    longTermModeFromExclude,
    excludeLongTermFlows,
    applyLongTermMode,
    isLongTermFlow,
    computeRegionalizedLCIAScore,
    sumRegionalizedLCIAScoreCrossDB,
    findUncharacterized,
    findSimilarCFs,
    FlowContribution (..),
    inventoryContributions,
    processContributionsFromTables,
    lookupCFForFlow,
    lookupEntryForFlow,
    characterizedFlowIds,
    SiblingLines (..),
    ProbableMiss (..),
    pmUpTo,
    probableMisses,
    synonymLines,
    missesWorthSaying,
    cascadeTrail,
    lookupCascadeEntry,
    RungId (..),
    RungOutcome (..),
    LoanDeclined (..),
    lendsToPackageFlow,
    definedByPackage,
    TableEntry (..),
    BuildProvenance (..),
    convertForCharacterization,
    characterizationOutcome,
    energyAwareOutcome,
    flowToCFOutcome,
    convertedQuantity,
    ConversionOutcome (..),
    FlowCFTag (..),
    UnitBridge (..),
    DensityDirection (..),
    RefusalReason (..),
    expandSynonymMappings,
    spreadLocatedRows,
    directionExcludedCFs,
    projectRegionalFlows,
    statedPlaceFactors,
    statedPlacesUnnamed,
    placedFactors,
    PlaceRead (..),
    factorsByPlace,
    locatedFactors,
    Substance (..),
    writtenIn,
    placeChain,
    nearestPlaced,
    expandProxyEdges,

    -- * Multi-method scoring
    MethodSetTables (..),
    MethodSetEntry (..),
    BatchedTables (..),
    buildMethodSetTables,
    computeLCIAScoreSetFromTables,
    rowFactorsOf,

    -- * Matching strategies
    MatchStrategy (..),
    Resolution (..),
    strategyToText,
    provenanceStrategyText,
    findFlowByUUID,
    findFlowByName,
    findFlowByNameComp,
    SynonymSearch (..),
    findFlowBySynonym,
    findFlowBySynonymComp,
    findFlowBySynonymMemo,
    findFlowByCAS,

    -- * Statistics
    MappingStats (..),
    computeMappingStats,
    entryPriority,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.DeepSeq (NFData)
import Control.Exception (evaluate)
import Control.Monad (guard, join, mfilter, unless, when)
import Control.Monad.ST (runST)
import Data.Aeson (ToJSON)
import Data.Either (lefts, rights)
import Data.Foldable (asum)
import Data.Int (Int32)
import Data.List (partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (Down (..))
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as MU
import Data.Word (Word8)
import GHC.Generics (Generic)

import BioRows (statedRowPlaces)
import qualified Data.Set as Set
import Geographies (dashParent, placeInName)
import Matrix (Inventory, Vector, applyBiosphereMatrix, chunksOf)
import Method.ChemSynonyms (ChemSynonyms, expandedTokens)
import Method.Types
import qualified SubstanceRegistry as SR
import SynonymDB
import Types (Activity (..), BioFlowDB, BioRow (..), BiosphereFlow (..), Database (..), FlowClosure (..), FlowsByCAS (..), FlowsByName (..), Medium (..), ProcessId, SparseTriple (..), Unit (..), UnitDB, dbActivityCount, dbBiosphereOrder, dbBiosphereTriples, ownFlowClosure, parseMedium)
import qualified Types as VT
import UnitConversion (UnitConfig, convertOntoFactorBasis, convertUnit, isKnownUnit, normalizeToCanonical, unitKey)

-- | Matching strategy used to find a flow
data MatchStrategy
    = -- | Exact UUID match
      ByUUID
    | -- | CAS number match
      ByCAS
    | -- | Normalized name match
      ByName
    | {- | Via a wildcard line ("Water*"): the flow's own name starts with the
      line's prefix. The line names the family, not a substance, so the
      synonym fan-out leaves it alone.
      -}
      ByPattern
    | -- | Via synonym group
      BySynonym
    | {- | Via a typed @ProxyFor@ edge: a CF borrowed from another flow, scaled
      by the edge's conversion factor. An approximation, ranked below every
      direct match so an explicit CF always wins.
      -}
      ByProxy
    deriving (Eq, Show)

-- | The database flow a method line attaches to, and the bridge that attached it.
data Resolution = Resolution
    { resFlow :: !BiosphereFlow
    , resStrategy :: !MatchStrategy
    }

{- | Per-strategy mapping counters. Forms a 'Monoid' (field-wise sum, all-zero
identity) so per-batch stats compose with '<>' and 'computeMappingStats'
is a single 'foldMap' pass over the mapping list.
-}
data MappingStats = MappingStats
    { msTotal :: !Int
    -- ^ Total CFs in method
    , msByUUID :: !Int
    -- ^ Matched by UUID
    , msByCAS :: !Int
    -- ^ Matched by CAS
    , msByName :: !Int
    -- ^ Matched by name
    , msBySynonym :: !Int
    -- ^ Matched by synonym
    , msByProxy :: !Int
    -- ^ Matched via a @ProxyFor@ edge
    , msUnmatched :: !Int
    -- ^ Not matched
    }
    deriving (Eq, Show)

instance Semigroup MappingStats where
    a <> b =
        MappingStats
            (msTotal a + msTotal b)
            (msByUUID a + msByUUID b)
            (msByCAS a + msByCAS b)
            (msByName a + msByName b)
            (msBySynonym a + msBySynonym b)
            (msByProxy a + msByProxy b)
            (msUnmatched a + msUnmatched b)

instance Monoid MappingStats where
    mempty = MappingStats 0 0 0 0 0 0 0

-- | Everything the CF matcher cascade needs, precomputed once per method.
data MapContext = MapContext
    { mcBioFlowsByUUID :: !BioFlowDB -- Biosphere flows by UUID (CF matching targets these)
    , mcBioFlowsByName :: !FlowsByName
    , mcBioFlowsByCAS :: !FlowsByCAS
    , mcSynonymDB :: !SynonymDB
    , mcActivities :: !(M.Map Text [Activity])
    , mcPlacing :: !Placing
    -- ^ What deciding the flow a row names reads; see 'Placing'.
    , mcSynGroupFlows :: !(M.Map (FlowDirection, Int) [BiosphereFlow])
    {- ^ Memoized @(direction, synonym-group id)@ → candidate flows, precomputed
    once per method by 'matchMethodFlows'. The synonym matcher resolves a CF whose
    name lands in a shared (often large) synonym group via a single lookup here,
    instead of re-expanding that group for every such CF. Keyed by direction
    because input-only and output-only bridges yield different groups. Empty when
    the cascade runs without the precompute; the matcher then falls back to
    expanding the group per call, so the result is unchanged either way.
    -}
    }

{- | What the cascade reads to decide which flow a method row names, among the
flows sharing its name: the compartment table both sides go through, and the
places the method's collection writes, which decide the @if_absent@ rows in
force ('ifAbsentInForce'). Without the first a row written "urban air" would
not meet a flow filed under "air", subcompartment "urban"; without the second
a row could be attached to a flow that does not read it, or miss the one that
does.
-}
data Placing = Placing
    { plCompartments :: !CompartmentMap
    , plVocabulary :: !MethodVocabulary
    }

instance Semigroup Placing where
    Placing c v <> Placing c' v' = Placing (c <> c') (v <> v')

instance Monoid Placing where
    mempty = Placing mempty mempty

{- | Build a MapContext over the flows a database's characterization has to
reach, which is its dependencies' as much as its own – see 'FlowClosure'.
-}
mapContextFor :: FlowClosure -> SynonymDB -> Placing -> MapContext
mapContextFor closure synDB place =
    MapContext
        { mcBioFlowsByUUID = clByUUID closure
        , mcBioFlowsByName = clByName closure
        , mcBioFlowsByCAS = clByCAS closure
        , mcSynonymDB = synDB
        , mcActivities = M.empty
        , mcPlacing = place
        , mcSynGroupFlows = M.empty
        }

{- | Build a MapContext from one Database alone. For callers holding no manager
and therefore no dependencies to close over – the CLI, and the tests.
-}
buildMapContext :: Placing -> Database -> MapContext
buildMapContext place db =
    mapContextFor (ownFlowClosure db) (fromMaybe emptySynonymDB (dbSynonymDB db)) place

{- | The factor lines of a method, each with the flow it resolves to, and what
is worth warning about, one line of the log each.
-}
data MatchedLines = MatchedLines
    { mlLines :: ![(MethodCF, Maybe Resolution)]
    , mlWarnings :: ![Text]
    }

-- | What the log says of a method while its tables are built.
lciaLine :: Method -> Text -> Text
lciaLine method body = "[LCIA " <> methodName method <> "] " <> body

{- | Map every method CF to a database biosphere flow via the built-in matcher
cascade ('resolveCF'). Each CF resolves independently (no cross-CF state), so
chunk the CFs across capabilities and resolve the chunks concurrently:
'mapConcurrently' preserves order, so the result – and every table built from it
– is identical to the serial 'mapM'; this is a pure speedup, not a behaviour
change. 'evaluate' forces each CF's resolution inside its own task so the lookups
run in parallel rather than as thunks the caller forces later. The chunking wins
on a cold single-method mapping; the method-set build already fans out across
methods, so there the inner parallelism mostly nests under that outer fan-out.
-}
matchMethodFlows :: MapContext -> Method -> IO MatchedLines
matchMethodFlows ctx0 method = do
    caps <- getNumCapabilities
    let (exclusionCFs, plainCFs) = partition isExclusionCF (methodFactors method)
        (patternCFs, cfs) = partition isPatternCF plainCFs
        n = length cfs
        -- Precompute the synonym-group → flows memo for the groups this method's
        -- CFs reference (each group expanded once), then resolve every CF against
        -- it. Without it the synonym matcher re-expands a shared group – often a
        -- large closure class – once per CF whose name lands in it.
        ctx = ctx0{mcSynGroupFlows = buildSynGroupFlows ctx0 cfs}
        resolve cf = (cf,) <$> evaluate (resolveCF ctx cf)
    concrete <-
        if caps <= 1 || n < parCfThreshold
            then mapM resolve cfs
            else concat <$> mapConcurrently (mapM resolve) (chunksOf (max 1 ((n + caps - 1) `div` caps)) cfs)
    let expanded = map (expandPatternCF (mcBioFlowsByUUID ctx0) exclusionCFs) patternCFs
    pure
        MatchedLines
            { mlLines = concrete ++ concatMap fst expanded
            , mlWarnings =
                map (lciaLine method) $
                    mapMaybe (exclusionWarning (mcBioFlowsByUUID ctx0)) exclusionCFs
                        <> maybeToList (compartmentGapWarning (plCompartments (mcPlacing ctx0)) (mcBioFlowsByName ctx0) concrete)
                        <> concatMap snd expanded
            }
  where
    parCfThreshold = 1000

{- | Each line, and once more for every flow it would go to if the ones an author
introduced were not there. A line goes to one flow, the best match, so an
emission written under the method's own name for a substance would otherwise take
the line from the flow that was counted by it through a synonym or a CAS number.
-}
reachedWithout :: (BiosphereFlow -> Bool) -> MapContext -> [(MethodCF, Maybe Resolution)] -> [(MethodCF, Maybe Resolution)]
reachedWithout introduced ctx0 = concatMap widened
  where
    widened :: (MethodCF, Maybe Resolution) -> [(MethodCF, Maybe Resolution)]
    widened (cf, found) = (cf, found) : [(cf, Just next) | next <- further ctx0 cf found]
    further :: MapContext -> MethodCF -> Maybe Resolution -> [Resolution]
    further ctx cf found = case found of
        Just r
            -- A line written for the flow itself goes to no other.
            | introduced (resFlow r) && bfId (resFlow r) /= mcfFlowRef cf && not (writtenForTheFlow (resStrategy r)) ->
                let less = withoutFlow (resFlow r) ctx
                    next = resolveCF less cf
                 in maybeToList next <> further less cf next
        _ -> []

withoutFlow :: BiosphereFlow -> MapContext -> MapContext
withoutFlow flow ctx =
    ctx
        { mcBioFlowsByUUID = M.delete (bfId flow) (mcBioFlowsByUUID ctx)
        , mcBioFlowsByName = FlowsByName (M.adjust others (normalizeName (bfName flow)) (unFlowsByName (mcBioFlowsByName ctx)))
        , mcBioFlowsByCAS = FlowsByCAS (maybe id (M.adjust others) (SR.validCas (bfCAS flow)) (unFlowsByCAS (mcBioFlowsByCAS ctx)))
        , mcSynGroupFlows = M.empty
        }
  where
    others :: [BiosphereFlow] -> [BiosphereFlow]
    others = filter ((/= bfId flow) . bfId)

{- | Resolve one method CF to a database biosphere flow. The built-in matchers
are tried in cascade order – UUID → name → synonym → CAS – and the first whose
target flow is present in the by-UUID index wins. A matcher resolving to a flow
absent from that index is skipped, so resolution falls through to the next.
-}
resolveCF :: MapContext -> MethodCF -> Maybe Resolution
resolveCF ctx cf =
    canon ByUUID (findFlowByUUID (mcBioFlowsByUUID ctx) (mcfFlowRef cf))
        <|> canon ByName (findFlowByNameComp (mcPlacing ctx) (mcBioFlowsByName ctx) (mcfFlowName cf) (mcfCompartment cf))
        <|> canon BySynonym (findFlowBySynonymMemo ctx cf)
        <|> canon ByCAS (findFlowByCASWithinSubstance ctx cf)
  where
    canon strat found = found >>= \flow -> (`Resolution` strat) <$> M.lookup (bfId flow) (mcBioFlowsByUUID ctx)

{- | The CAS match, kept within the row's own substance. A CAS number names a
molecule, and a method can split one molecule into substances the registry
keeps apart: EF charges fossil methane, biogenic methane and methane from land
transformation under the one CAS 74-82-8. A row whose name found no flow must
not land on a flow the registry files as another substance, or the land
transformation factor is charged on fossil methane – and, having matched by
CAS, is broadcast by 'mtCasCF' to every methane flow of the medium. When the
registry does not know one of the two names, nothing says they differ, and the
CAS number is the evidence there is.
-}
findFlowByCASWithinSubstance :: MapContext -> MethodCF -> Maybe BiosphereFlow
findFlowByCASWithinSubstance ctx cf =
    SR.validCas (mcfCAS cf) >>= (`M.lookup` unFlowsByCAS (mcBioFlowsByCAS ctx)) >>= \flows ->
        pickByCompartment ByCAS (mcPlacing ctx) (mcfFlowName cf) (filter (oneSubstance (mcSynonymDB ctx) cf) flows) (mcfCompartment cf)

{- | Whether nothing in the registry says the line and the flow are two
substances. A name that ends in a place (@"Methane, fossil, FR"@) is the
substance's name before it, unless the registry knows it whole.
-}
oneSubstance :: SynonymDB -> MethodCF -> BiosphereFlow -> Bool
oneSubstance synonyms cf flow = case (substanceOf (mcfFlowName cf), substanceOf (bfName flow)) of
    (Just row, Just other) -> row == other
    _ -> True
  where
    substanceOf :: Text -> Maybe Int
    substanceOf name = known name <|> known (fst (extractLocationSuffix name))
    known :: Text -> Maybe Int
    known = lookupSynonymGroup (viewFor (mcfDirection cf) synonyms)

{- | A CF whose substance is a wildcard pattern rather than a literal flow
name. A trailing @*@ makes the text before it a case-insensitive prefix
(@"Occupation, *"@ covers every occupation flow); a bare @"*"@ matches any
name, leaving the row's CAS and compartment cells as the whole predicate.
Pattern CFs never enter the matcher cascade – 'expandPatternCF' materializes
them against the database – so a method can declare an open family of flows
as one rule instead of a per-database list that silently goes stale.
-}
isPatternCF :: MethodCF -> Bool
isPatternCF cf = case lineSubject cf of
    Factor (Prefixed _) -> True
    Factor (Named _) -> False
    Exception _ -> False

{- | A row whose substance starts with @!@: an exception carved out of the
patterns declared for the same impact category. Some open families have members
that do not belong to the quantity the category counts – an occupation family
holds the sea floor as well as the fields – and no set of prefixes can separate
them, because @"Occupation, industrial area, benthos"@ shares its prefix with
real industrial land.

The substance after the @!@ reads exactly like a pattern's: a case-insensitive
name prefix, with the trailing @*@ optional since a full flow name is already
the prefix of nothing else. The value cell says which categories the exception
applies to; its magnitude is never used.

Exceptions narrow patterns only. A literal row is a deliberate statement about
one flow, so excluding it would be the method contradicting itself rather than
qualifying an open family.
-}
isExclusionCF :: MethodCF -> Bool
isExclusionCF cf = case lineSubject cf of
    Exception _ -> True
    Factor _ -> False

-- | A line that gives a factor to one flow by its name: neither a family nor an exception.
isLiteralCF :: MethodCF -> Bool
isLiteralCF cf = case lineSubject cf of
    Factor (Named _) -> True
    Factor (Prefixed _) -> False
    Exception _ -> False

-- | What a method line's substance cell selects, read from its markers.
data LineSubject
    = -- | A line that gives a factor.
      Factor !Selector
    | -- | A line written with a leading @!@, see 'isExclusionCF'.
      Exception !Selector

-- | The text of a substance cell once its markers are read, in the case it was written.
data Selector
    = {- | No trailing @*@: a whole flow name. An exception still reads it as a
      prefix, which a whole name is of nothing else (see 'isExclusionCF').
      -}
      Named !Text
    | -- | A trailing @*@: the prefix of a family of names, see 'isPatternCF'.
      Prefixed !Text

{- | The one reading of a substance cell's markers. Exactly one @!@ is taken
from its start and one @*@ from its end, so @"!!Foo"@ excepts names starting
with @"!Foo"@ and @"Foo**"@ selects names starting with @"Foo*"@.
-}
lineSubject :: MethodCF -> LineSubject
lineSubject cf = maybe (Factor (selector cell)) (Exception . selector) (T.stripPrefix "!" cell)
  where
    cell :: Text
    cell = mcfFlowName cf
    selector :: Text -> Selector
    selector text = maybe (Named text) Prefixed (T.stripSuffix "*" text)

{- | The case-insensitive name prefix a pattern or exclusion row selects on:
the substance cell without its @!@ marker and without its trailing @*@.
-}
patternPrefix :: MethodCF -> Text
patternPrefix cf = T.toCaseFold $ case selectorOf (lineSubject cf) of
    Named text -> text
    Prefixed text -> text

-- | What a line selects, whether it gives a factor or takes one back.
selectorOf :: LineSubject -> Selector
selectorOf (Factor s) = s
selectorOf (Exception s) = s

-- | The CAS registry number a flow states, if it states one.
flowCas :: BiosphereFlow -> Maybe SR.CASNumber
flowCas = SR.validCas . bfCAS

{- | Does a pattern-shaped row select that flow? Every predicate the row
carries must hold: name prefix, CAS, compartment medium and – when the row
states one – subcompartment. Shared by 'expandPatternCF' and by the exclusions
that narrow it, so a family and its exceptions are read by one rule.

A row whose CAS field holds a text that is not a CAS number selects nothing:
set aside, it would leave a row written for one substance to take every flow
of its prefix.
-}
selectsFlow :: MethodCF -> BiosphereFlow -> Bool
-- Written as a lambda over the flow so the row's own share of the work – case
-- folding its prefix – is done once per row rather than once per (row, flow)
-- pair: this runs over the whole biosphere.
selectsFlow cf = \f -> prefix `T.isPrefixOf` T.toCaseFold (bfName f) && casFits f && compFits f
  where
    prefix = patternPrefix cf
    casFits f = case mcfCAS cf of
        SR.CasAbsent -> True
        SR.CasValid number -> flowCas f == Just number
        SR.CasInvalid _ _ -> False
    compFits f = case mcfCompartment cf of
        Nothing -> True
        Just (Compartment med sub _) ->
            maybe False (\c -> mediumEq med (VT.compartmentName c) && subFits sub c) (bfCompartment f)
    -- A flow that states no subcompartment is an unspecified emission, as
    -- 'flowMediumSub' files it for every other reader.
    subFits sub c = subcompartmentFits sub (fromMaybe "unspecified" (mfilter (not . T.null) (VT.compartmentSub c)))
    -- The stated word against the flow's own value: a statement this reader
    -- cannot place names no medium the flow could be filed under.
    mediumEq :: Text -> Medium -> Bool
    mediumEq stated actual = parseMedium stated == Right actual

{- | The medium a word names, or 'Nothing' when this reader cannot place it.
The one conversion from a source's spelling to the value the tables key on.
-}
mediumKey :: Text -> MediumKey
mediumKey = either (const Nothing) Just . parseMedium

{- | The medium a factor states, after the compartment rules but before any
table: 'Nothing' when it names none, or none this reader can place.
-}
cfMedium :: MethodCF -> MediumKey
cfMedium cf = do
    Compartment med _ _ <- mcfCompartment cf
    mediumKey med

{- | The medium a source stated, or 'Nothing' where it stated none. The
scoring tables key on 'Medium' alone: 'cfMediumSub' leaves a factor without one
out of them rather than filing it under a medium it never claimed, so a flow
whose file gave it no compartment meets no factor there.
-}
type MediumKey = Maybe Medium

{- | Does a flow's medium satisfy the one a method row states? Equal after
the same value, as the scoring tables key it: 'buildMethodTables' indexes a
factor under the row's normalized medium and 'flowMediumSub' files a flow
under its own, so a match judged any looser here promises a factor the read
side never serves. Both sides read their words with 'parseMedium', so two
spellings of one medium meet in the value they name; "air" against "urban air"
is a vocabulary gap that only a compartment rule bridges, not a widening. An
empty statement constrains nothing.
-}
mediumFits :: Text -> MediumKey -> Bool
mediumFits stated actual
    | T.null stated = True
    | otherwise = either (const False) (\m -> actual == Just m) (parseMedium stated)

{- | Does a flow's subcompartment satisfy the one a method row states? A row
written for the whole medium constrains only the medium; any other must be the
flow's, folded in case and nothing more. "unspecified" is one of those: it is a
place, as it is in the tables, and the SimaPro readers already turn the
@(unspecified)@ that means the whole medium into an empty statement.
Containment would make a row written for "low. pop." the exact match of a flow
at "low. pop., long-term", a distinction every method that draws it draws on
purpose. Qualifiers are ignored, as 'buildMethodTables' ignores them.
-}
subcompartmentFits :: Text -> Text -> Bool
subcompartmentFits stated actual =
    T.null stated || T.toCaseFold stated == T.toCaseFold actual

{- | Is that flow taken back by any of these exclusion rows? The predicates are
built once for the row set, then run over as many flows as the caller has.
-}
excludedBy :: [MethodCF] -> BiosphereFlow -> Bool
excludedBy exclusions = \f -> any ($ f) predicates
  where
    predicates = map selectsFlow exclusions

{- | Is the row constrained by anything at all? A selector with no name prefix,
no CAS and no compartment would match the entire biosphere, which is never what
a method means.
-}
isConstrainedCF :: MethodCF -> Bool
isConstrainedCF cf =
    not (T.null (patternPrefix cf)) || mcfCAS cf /= SR.CasAbsent || isJust (mcfCompartment cf)

{- | Materialize one pattern CF against the database's biosphere: one concrete
CF per flow the row selects and no exclusion of the same category takes back.
Each concrete CF takes the flow's own identity (UUID, name, CAS, compartment) –
so every table built from the mapping lands exactly where the inventory flow
will look – and keeps the pattern row's value and unit. A database introducing
a new flow under the pattern is thus counted on its next mapping without
touching the method file.

Failure is loud, not silent: a pattern matching no flow comes back as an
unmatched row plus a warning (coverage then shows the gap instead of the
category quietly counting zero), and a bare @"*"@ constrained by nothing is
refused the same way – matching the entire biosphere is never intended. A
pattern whose every match is excluded is refused on the same grounds: a family
that survives as nothing is a method file that has stopped saying anything.
-}
expandPatternCF ::
    BioFlowDB ->
    -- | exclusions declared for this category, see 'isExclusionCF'
    [MethodCF] ->
    MethodCF ->
    ([(MethodCF, Maybe Resolution)], [Text])
expandPatternCF flows exclusions cf
    | not (isConstrainedCF cf) = refuse "has no name prefix, CAS or compartment; refusing to match every flow"
    | null selected = refuse "matches no flow in this database"
    | null matches = refuse "matches only flows its exclusions take back"
    | otherwise = ([(materialize f, Just (Resolution f ByPattern)) | f <- matches], [])
  where
    refuse why = ([(cf, Nothing)], ["wildcard CF '" <> mcfFlowName cf <> "' " <> why])
    selected = filter (selectsFlow cf) (M.elems flows)
    matches = filter (not . excludedBy exclusions) selected
    materialize f =
        cf
            { mcfFlowRef = bfId f
            , mcfFlowName = bfName f
            , mcfCAS = bfCAS f
            , mcfCompartment = fromFlowCompartment <$> bfCompartment f
            }
    fromFlowCompartment c =
        Compartment (VT.mediumText (VT.compartmentName c)) (fromMaybe "" (VT.compartmentSub c)) ""

{- | Take the exclusions' flows back out of a finished mapping list.

'expandPatternCF' already leaves them out when it materializes a family, but
the mappings scoring reads are that output re-expanded – synonym fan-out of
the literal lines, regional projection, proxy edges – and those expansions
travel by flow name, knowing nothing of the method's exceptions. A regional
water flow is projected onto every flow of its synonym group, whatever line it
came from. Applied after the expansions, this holds the exception wherever the
flow re-enters.
-}
dropExcludedMappings ::
    -- | exclusions declared for this category, see 'isExclusionCF'
    [MethodCF] ->
    [(MethodCF, Maybe Resolution)] ->
    [(MethodCF, Maybe Resolution)]
dropExcludedMappings [] = id
dropExcludedMappings exclusions = filter kept
  where
    excluded = excludedBy exclusions
    -- An unmatched row carries no flow to judge, and dropping it would hide the
    -- gap the coverage report exists to show.
    kept (_, Just (Resolution f _)) = not (excluded f)
    kept (_, Nothing) = True

{- | Why an exclusion row could not do its job, if it could not. An exclusion
that takes nothing back is almost always a misspelling, and left unsaid it
reads exactly like a category that never needed the exception.
-}
exclusionWarning :: BioFlowDB -> MethodCF -> Maybe Text
exclusionWarning flows cf
    | not (isConstrainedCF cf) = Just (why "has no name prefix, CAS or compartment; refusing to exclude every flow")
    | not (any (selectsFlow cf) (M.elems flows)) = Just (why "matches no flow in this database")
    | otherwise = Nothing
  where
    why reason = "exclusion CF '" <> mcfFlowName cf <> "' " <> reason

{- | The factors the cascade left unmatched although a flow of their name is
in the database, stated in a medium no flow of the database is filed under.
That is a vocabulary gap ("air" against "urban air"), which a compartment
mapping bridges and nothing else will: said once per method, with both
vocabularies, so the operator knows what to declare. A spelling that names
only a medium is not one of these, 'parseMedium' having read it already.

Judged on the whole database, not on the flows of that name: a substance the
database has in water and not in air leaves a factor stated in air unmatched
too, and that is the database's inventory, not its vocabulary.
-}
compartmentGapWarning :: CompartmentMap -> FlowsByName -> [(MethodCF, Maybe Resolution)] -> Maybe Text
compartmentGapWarning cmap flowsByName mappings
    | null gaps = Nothing
    | otherwise =
        Just $
            T.pack (show (length gaps))
                <> " factor(s) name a flow this database files under another compartment (impact category: "
                <> quoted (S.fromList (map fst gaps))
                <> "; database: "
                <> quoted (S.map VT.mediumText (S.unions (map snd gaps)))
                <> "). Declare a [[compartment-mappings]] table bridging them."
  where
    -- The gap is between vocabularies, so the method's side stays the word the
    -- method wrote: the ones worth reporting are precisely those this reader
    -- cannot place, and a value would have nothing left to print.
    statedMedium :: MethodCF -> Maybe Text
    statedMedium cf = do
        comp <- mcfCompartment cf
        let Compartment med _ _ = normalizeCompartment cmap comp
        pure med
    databaseMedia :: S.Set Medium
    databaseMedia =
        S.fromList (mapMaybe (fst . flowMediumSub cmap) (concat (M.elems (unFlowsByName flowsByName))))
    speaks :: Text -> Bool
    speaks med = either (const False) (`S.member` databaseMedia) (parseMedium med)
    gaps :: [(Text, S.Set Medium)]
    gaps =
        [ (stated, seen)
        | (cf, Nothing) <- mappings
        , Just stated <- [statedMedium cf]
        , not (speaks stated)
        , Just flows <- [M.lookup (normalizeName (mcfFlowName cf)) (unFlowsByName flowsByName)]
        , let seen = S.fromList (mapMaybe (fst . flowMediumSub cmap) flows)
        , not (S.null seen)
        ]
    quoted :: S.Set Text -> Text
    quoted = T.intercalate ", " . map (\t -> "\"" <> t <> "\"") . S.toList

-- | Wire name for a match strategy.
strategyToText :: MatchStrategy -> Text
strategyToText ByUUID = "uuid"
strategyToText ByCAS = "cas"
strategyToText ByName = "name"
strategyToText ByPattern = "pattern"
strategyToText BySynonym = "synonym"
strategyToText ByProxy = "proxy"

{- | How an entry was attached, as every surface that reports it words the
answer. An entry no build-side resolution reached reads @"none"@: it is filed
under the name the method itself uses, and the read cascade may still serve it.
-}
provenanceStrategyText :: BuildProvenance -> Text
provenanceStrategyText = maybe "none" strategyToText . bpStrategy

-- ──────────────────────────────────────────────
-- Low-level matching functions (used by built-in MapperHandles)
-- ──────────────────────────────────────────────

-- | Find flow by exact UUID match
findFlowByUUID :: M.Map UUID BiosphereFlow -> UUID -> Maybe BiosphereFlow
findFlowByUUID flowsByUUID uuid = M.lookup uuid flowsByUUID

-- | Find flow by CAS number with compartment preference.
findFlowByCAS :: Placing -> FlowsByCAS -> Text -> SR.Cas -> Maybe Compartment -> Maybe BiosphereFlow
findFlowByCAS place flowsByCAS name cas mComp =
    SR.validCas cas >>= (`M.lookup` unFlowsByCAS flowsByCAS) >>= \flows -> pickByCompartment ByCAS place name flows mComp

-- | Find flow by normalized name match (compartment-aware)
findFlowByName :: Placing -> FlowsByName -> Text -> Maybe BiosphereFlow
findFlowByName place flowsByName name = findFlowByNameComp place flowsByName name Nothing

-- | Find flow by normalized name with compartment preference
findFlowByNameComp :: Placing -> FlowsByName -> Text -> Maybe Compartment -> Maybe BiosphereFlow
findFlowByNameComp place flowsByName name mComp =
    M.lookup (normalizeName name) (unFlowsByName flowsByName) >>= \flows -> pickByCompartment ByName place name flows mComp

{- | What a synonym search reads: the group table it expands a name in, the
flows it can land on, and what it judges a landing with.
-}
data SynonymSearch = SynonymSearch
    { ssSynonyms :: !SynonymDB
    , ssFlowsByName :: !FlowsByName
    , ssPlacing :: !Placing
    }

-- | Find flow via synonym group (compartment-aware)
findFlowBySynonym :: SynonymSearch -> Text -> Maybe BiosphereFlow
findFlowBySynonym search name = findFlowBySynonymComp search name Nothing

-- | Find flow via synonym group with compartment preference
findFlowBySynonymComp :: SynonymSearch -> Text -> Maybe Compartment -> Maybe BiosphereFlow
findFlowBySynonymComp (SynonymSearch synDB flowsByName place) name =
    pickByCompartment BySynonym place name (concatMap (flowsNamed flowsByName) (synonymNames synDB name))

-- | The flows bearing one name, whatever its spelling.
flowsNamed :: FlowsByName -> Text -> [BiosphereFlow]
flowsNamed flowsByName syn = M.findWithDefault [] (normalizeName syn) (unFlowsByName flowsByName)

{- | The synonym view a CF resolves against: input-only bridges apply to INPUT
(resource) CFs, output-only to OUTPUT (emission) CFs. On untyped data both
views coincide with the union tables, so this is a no-op.
-}
viewFor :: FlowDirection -> SynonymDB -> SynonymDB
viewFor Input = inputView
viewFor Output = outputView

{- | Synonym match that reads a precomputed group → flows memo. When
'matchMethodFlows' has expanded this CF's group (the common path), the resolution
is a single map lookup plus the compartment pick; otherwise it falls back to
'findFlowBySynonymComp'. The memoized flow list is exactly that function's
inline @concatMap@ (same elements, same order), so the pick – and the flow it
returns – is identical: a pure speedup. The group is resolved in the CF's
direction view, and the memo is keyed by @(direction, group id)@ because the two
views number their groups independently. Takes the CF and context whole so
direction, name and compartment can never be mixed from different CFs.
-}
findFlowBySynonymMemo :: MapContext -> MethodCF -> Maybe BiosphereFlow
findFlowBySynonymMemo ctx cf =
    case lookupSynonymGroup dirDB name >>= \gid -> M.lookup (dir, gid) (mcSynGroupFlows ctx) of
        Just flows -> pickByCompartment BySynonym (mcPlacing ctx) name (flows ++ regionalFlows) mComp
        Nothing -> findFlowBySynonymComp (SynonymSearch dirDB (mcBioFlowsByName ctx) (mcPlacing ctx)) name mComp
  where
    regionalFlows :: [BiosphereFlow]
    regionalFlows = concatMap (flowsNamed (mcBioFlowsByName ctx)) (regionalSynonymNames dirDB name)
    dir = mcfDirection cf
    dirDB = viewFor dir (mcSynonymDB ctx)
    name = mcfFlowName cf
    mComp = mcfCompartment cf

{- | Expand, once per @(direction, synonym group)@, the candidate flows reachable
from that group's names – for exactly the groups the given CFs reference.
'matchMethodFlows' runs this before resolving a method's CFs, so the synonym matcher
reads a shared (often large) group's flows from the memo instead of re-expanding
it per CF. The per-group value is identical to 'findFlowBySynonymComp''s inline
@concatMap@. Keyed by direction because a CF resolves against its direction's view.
-}
buildSynGroupFlows :: MapContext -> [MethodCF] -> M.Map (FlowDirection, Int) [BiosphereFlow]
buildSynGroupFlows ctx cfs =
    M.fromList
        [ ((dir, gid), maybe [] (concatMap groupFlows) (getSynonyms (viewFor dir synDB) gid))
        | (dir, gid) <- keys
        ]
  where
    synDB = mcSynonymDB ctx
    flowsByName = mcBioFlowsByName ctx
    groupFlows syn = M.findWithDefault [] (normalizeName syn) (unFlowsByName flowsByName)
    keys =
        S.toList $
            S.fromList
                [ (mcfDirection cf, gid)
                | cf <- cfs
                , Just gid <- [lookupSynonymGroup (viewFor (mcfDirection cf) synDB) (mcfFlowName cf)]
                ]

{- | The flow a method row's compartment names, among the flows sharing its
name: the one that reads the row's place first, by the rule the tables read
with ('placesFor': a row found by its CAS reaches only the places an author
wrote). That is the flow at the very subcompartment the row
states; for a row written for the whole medium, any flow of that medium; then a
flow an @if_absent@ row in force sends to the row's subcompartment.

Between two that read it alike, the one bearing the row's own name, case aside.
Two rows can share a name once its unit suffix is dropped, as @Waste water@ and
@Waste water/m3@ do, and each then stays on the flow written in its own unit,
whatever order the index lists them in. Past that, the candidates bear one
name, the name tables serve every one of them under it, and which one is
attached decides only where a located row's factors go; that is the order of
the index.

A flow that would not read the row's factor is never the one it names: a
located row reaches only the flow it is attached to, and a row no flow reads is
unmatched, which the mapping counts then say. Attached to whichever flow of the
medium the index listed first, an ILCD row written at "unspecified" carried its
regional factors to a flow at "surface water" instead of the one at
"unspecified".

Both sides go through 'normalizeCompartment' first, which is what lets a row
written "urban air" meet a flow filed under "air", subcompartment "urban"; the
scoring tables read the same table, so the cascade and the tables agree on what
a compartment is.

A compartment a row states is a condition, not a preference. When no candidate
reads it this answers Nothing, so 'resolveCF' moves on to the next matcher.
-}
pickByCompartment :: MatchStrategy -> Placing -> Text -> [BiosphereFlow] -> Maybe Compartment -> Maybe BiosphereFlow
pickByCompartment _ _ _ [] _ = Nothing
pickByCompartment _ _ _ (f : _) Nothing = Just f
pickByCompartment strategy placing name flows (Just stated) =
    snd <$> listToMaybe (sortOn fst (mapMaybe reading flows))
  where
    readAt :: BiosphereFlow -> Maybe SubReading
    readAt = readsPlace placing strategy stated
    -- False sorts first: at one reading rank, the flow bearing the row's name.
    reading :: BiosphereFlow -> Maybe ((SubReading, Bool), BiosphereFlow)
    reading fl = (\r -> ((r, T.toCaseFold (bfName fl) /= T.toCaseFold name), fl)) <$> readAt fl

{- | The rank at which a flow reads a line written at this compartment, among
the places 'placesFor' lets it read; Nothing when it may not read there. The
one place that decides it: the cascade picks a line's flow by it, and the
located tables keep the pairs it accepts, so neither holds a flow the other
refuses.

The medium is a condition like the subcompartment. A line written for a whole
medium states no subcompartment, and read by its subcompartment alone it would
reach every medium: water withdrawn and water released are both "Water", and a
withdrawal's regional factor charged the release. An identifier names one flow,
wherever its database files it, so a line matched by it is not held to a medium
('heldToMedium'). Where such a line states a medium this reader cannot place,
its subcompartment is a word of the same unknown list, and constrains nothing
either: an openLCA line at "emission/air" still reaches the flow it identifies.

Both sides go through 'normalizeCompartment', so a compartments.csv rule that
rewrites a place can't desynchronise this from the broadcast tables and the
'lookupCascadeCF' read path, and both are case-folded.
-}
readsPlace :: Placing -> MatchStrategy -> Compartment -> BiosphereFlow -> Maybe SubReading
readsPlace (Placing cmap vocabulary) strategy stated = \flow -> do
    let (flowMed, flowSub) = flowMediumSub cmap flow
    guard (not (heldToMedium strategy) || mediumFits statedMed flowMed)
    listToMaybe [r | (r, s) <- placesFor (Just strategy) inForce flowMed flowSub, foldSub s == statedAt]
  where
    inForce :: M.Map (Medium, Subcompartment) Subcompartment
    inForce = ifAbsentInForce cmap vocabulary
    Compartment statedMed statedSub _ = normalizeCompartment cmap stated
    statedAt :: Subcompartment
    statedAt
        | heldToMedium strategy || isJust (mediumKey statedMed) = foldSub (Subcompartment statedSub)
        | otherwise = mediumWide

{- | Whether a line attached this way reaches only the flows of the medium it
states. One matched by identifier does not: the identifier says which flow is
meant, and 'mtUuidCF' reads it without looking at the medium.
-}
heldToMedium :: MatchStrategy -> Bool
heldToMedium ByUUID = False
heldToMedium ByName = True
heldToMedium ByPattern = True
heldToMedium BySynonym = True
heldToMedium ByCAS = True
heldToMedium ByProxy = True

{- | Per-strategy counts of mapping results in one pass.
Each 'MatchStrategy' must be named below – adding a new variant is a
compile error here until it gets a row.
-}
computeMappingStats :: [(MethodCF, Maybe Resolution)] -> MappingStats
computeMappingStats = foldMap (tally . fmap resStrategy . snd)
  where
    one = mempty{msTotal = 1}
    tally Nothing = one{msUnmatched = 1}
    tally (Just ByUUID) = one{msByUUID = 1}
    tally (Just ByCAS) = one{msByCAS = 1}
    tally (Just ByName) = one{msByName = 1}
    -- Counted with the name matches: the flow's own name is what the line selected.
    tally (Just ByPattern) = one{msByName = 1}
    tally (Just BySynonym) = one{msBySynonym = 1}
    tally (Just ByProxy) = one{msByProxy = 1}

{- | The unit a CF value is denominated in ('mcfUnit' as parsed – a flow
reference unit like @"kg"@, or an impact-result expression like @"kg CO2 eq"@).
A distinct type from the flow's own unit so the two sides of a
flow-unit → CF-unit conversion can't be silently swapped.
-}
newtype CFUnit = CFUnit Text
    deriving (Eq, Show)

{- | A characterization factor as stored in the lookup tables: the value and
the unit it is denominated in, kept together so they can't drift apart.
-}
data CF = CF
    { cfValue :: !Double
    , cfUnit :: !CFUnit
    }
    deriving (Eq, Show)

{- | How a method line got attached to a lookup-table key at build time.
'bpSource' shares the already-cached 'MethodCF' – a pointer, not a copy –
so keeping provenance in the tables costs a few words per entry.
-}
data BuildProvenance = BuildProvenance
    { bpStrategy :: !(Maybe MatchStrategy)
    {- ^ The bridge a build-side resolution took to attach the line to a
    database flow; 'Nothing' when the entry is keyed under the method's own
    flow name because no database flow resolved at build time (the read-time
    cascade can still serve it to a flow arriving at that key).
    -}
    , bpSource :: !MethodCF
    -- ^ The method line that authored the entry.
    }
    deriving (Eq, Show)

{- | A CF as served by the read-time lookup tables, together with its build
provenance. A score takes its value from 'teCF' alone; the line in the
provenance decides which flows may read an entry found by CAS number
('ofItsSubstance'). The rest is for explanations and the match-strategy the API
reports.
-}
data TableEntry = TableEntry
    { teCF :: !CF
    , teProvenance :: !BuildProvenance
    }
    deriving (Eq, Show)

{- | Precomputed CF lookup tables for one (database, method) pair.
Building these from raw mappings is O(n log n) over thousands of CFs, so they
should be computed once per method and reused across inventories.
-}
data MethodTables = MethodTables
    { mtUuidCF :: !(M.Map UUID TableEntry)
    -- ^ UUID-matched CFs: exact flow id → CF
    , mtUnitVariantCF :: !(M.Map (SR.NormName, Medium, Subcompartment) TableEntry)
    {- ^ (unit-suffix-preserving normalized name, medium, subcompartment) → CF, holding only
    rows whose name carries a SimaPro unit suffix (@"Gas, natural\/m3"@).
    'normalizeName' strips that suffix, so a method's own per-unit rows
    (@\/kg@ 43.1 vs @\/m3@ 34.5 – same substance, different densities)
    collapse onto one name key where a single winner is crowned; the losing
    variant's flow then reads a dimensionally incompatible CF and its unit
    conversion silently zeroes the score. This table keys each variant by its
    full name ('normalizeNameKeepUnit') so a suffixed flow finds the row
    declared in its own unit, and a flow named without a unit finds the row of
    its unit's dimension when the collapsed-name winner is in another.
    Consulted before the collapsed-name tables; same-key rows that disagree are
    dropped ('agreedValue' – never guess).
    -}
    , mtExactCF :: !(M.Map (SR.NormName, Medium, Subcompartment) TableEntry)
    {- ^ (normalized name, medium, subcompartment) → CF. A line written with no
    subcompartment is keyed at the empty one: it is the substance's factor for
    every subcompartment it has no line of its own for (see 'subReadings').
    -}
    , mtCasCF :: !(M.Map (SR.CASNumber, Medium, Subcompartment) (Maybe TableEntry))
    {- ^ (CAS, normalized medium, subcompartment) → CF, from non-regionalized
    CFs. Read-path fallback after UUID and name. Without it, a CF resolves to a
    single database flow at build time, so when many flows share one CAS in a
    compartment (e.g. every water flow shares 7732-18-5) only that one flow is
    characterized and the rest score zero. Keyed by the CF's own CAS, medium
    and subcompartment, and read at the places an author wrote
    ('writtenReadings'): where a name would, except a resource's line at
    @unspecified@, which only its own name reaches. A key with
    no entry is a place the substance has a line the bridge may not serve (one
    matched by name, see below): the place is taken all the same, so the walk
    stops there rather than reading the substance's line for the whole medium
    over it. Empty for methods whose CFs carry no CAS.
    -}
    , mtRegionalCasCF :: !(M.Map (SR.CASNumber, Medium, Subcompartment) (M.Map Location TableEntry))
    {- ^ (CAS, normalized medium, subcompartment) → (location → CF), from regionalized
    CFs. The regionalized analogue of 'mtCasCF': lets the regionalized build
    characterize every same-CAS flow per location, not just the one a CF
    resolved to. Empty for methods with no regionalized CAS-bearing CFs.
    -}
    , mtRegionalizedCF :: !(M.Map (UUID, Location) CF)
    {- ^ Regionalized cells of the C matrix: (DB flow UUID, consumer location) → CF.
    Empty for non-regionalized methods. When non-empty, callers should dispatch
    to the regionalized scoring path (see 'Matrix.computeRegionalizedLCIAScore').
    -}
    , mtStatedPlaceCF :: !(M.Map (UUID, Location) CF)
    {- ^ The factors a method writes under a name that ends in a place
    (@Ammonia, FR@), at that place, for the flows of the name before it: (flow,
    place) → CF. Read only by a row whose line states the place
    ('BioRows.placeStatedByLine'), never at its process's place, so a database
    whose lines state none is scored as the method's own software scores it.
    Filled per database ('statedPlaceFactors'); empty after 'buildMethodTables'.
    -}
    , mtIfAbsent :: !(M.Map (Medium, Subcompartment) Subcompartment)
    {- ^ The @if_absent@ rows of the compartment table that hold for this
    method: a flow at the key reads the factor written at the value, because
    the method's collection never writes the key's subcompartment. Keys are
    case-folded ('foldSub').
    -}
    , mtVocabulary :: !MethodVocabulary
    -- ^ The places the method's whole collection writes factors at.
    , mtCompartmentMap :: !CompartmentMap
    {- ^ Compartment-normalization rules (e.g. @"Emissions to air" → "air"@).
    Applied to both CF compartments at build time and database flow
    compartments at query time, so both sides converge to the same
    canonical form. Empty map = identity, no normalization.
    -}
    , mtEnergyPrice :: !EnergyPrice
    {- ^ What this method charges for one unit of energy taken out of the
    ground. An ILCD fossil-resource method states it on the carriers themselves,
    declared in MJ; a SimaPro adaptation of the same method states it on
    @"Energy, from …"@ lines. Both write @1@ per MJ, an indicator of primary
    energy counting the joule it finds.

    It is the whole of what a density-suffixed flow needs: its name states its
    energy content, the method states what a unit of energy costs, and the
    bridge multiplies the two. Nothing is matched by name, which is what keeps
    @"Uranium ore, 1.11 GJ per kg"@ from being served the factor of uranium
    metal on the strength of a shared first word.
    -}
    , mtEnergyDensities :: !EnergyDensityMap
    {- ^ Normalized flow name → physical content per native flow unit (a
    calorific value in MJ/kg, a mass density in m³/kg). Lets a CF denominated
    in the content's target unit (a JRC fossil CF in MJ, a water-scarcity CF
    in m³) characterize an inventory flow of another dimension (kg, Sm3): the
    flow quantity is bridged into the target unit before the CF multiply.
    Flows with no entry behave exactly as before – a cross-dimensional CF
    still yields a zero effective CF. Empty map = feature inactive.
    -}
    , mtUnitConfig :: !UnitConfig
    {- ^ The unit table the method is scored with. Turns a family's factor
    written per one unit into the unit its energy content is given per (80 000
    per tonne of brown coal is 80 per kg, a gas priced per m3 is priced per
    Sm3).
    -}
    , mtResolution :: !(M.Map UUID FlowCFTag)
    {- ^ How each broadcast-covered flow got its factor: the rung that served
    it, and the refusal if the flow→CF conversion could not be made. Filled in
    the same pass as 'mtBroadcast', which collapses a factor to one 'Double'
    and so cannot distinguish "no CF" from "CF refused on units" from "the
    method's own zero" – this map is what keeps those three apart. Absent key
    = the cascade found no CF at all.
    -}
    , mtJudged :: !(S.Set UUID)
    {- ^ The flows 'fillBroadcastVector' walked, the keys of the flow table it
    was given. Each went through the cascade, so one this set holds that
    'mtBroadcast' omits carries no factor and a scorer need not ask again; a
    flow outside it arrived after the fill (a what-if substitution into a
    database loaded since) and still takes the cascade. Only the keys are
    kept: the records themselves would outlive their database's unload.
    Empty until the fill.
    -}
    , mtSiblingLines :: M.Map UUID SiblingLines
    {- ^ The flows the cascade found no factor for whose substance the method
    writes in their medium at other subcompartments, where a flow never reads
    (see 'probableMisses'), and those 'synonymLines' adds when the tables are
    built for a database. Filled alongside 'mtBroadcast' and left lazy: the
    search at other subcompartments runs once, the first time a score asks, not
    at every warmup. The lines 'synonymLines' finds are read at the warmup, which
    names them in the log.
    -}
    , mtSynonyms :: !SynonymDB
    {- ^ The database's synonyms, through which a regional name reaches the line
    its substance has without a place ('RungRegionBase'). The name before the
    region may be one no database flow bears, so the expansions by flow name do
    not cover it. Empty after 'buildMethodTables', set per database.
    -}
    , mtBroadcast :: !(M.Map UUID Double)
    {- ^ Pre-multiplied broadcast CFs: flow UUID → effective CF (CF value × flow→CF unit conversion).
    Collapses the UUID/exact/fallback cascade into a single Map and absorbs unit conversion
    so the scoring hot path is a pure multiply-accumulate. Empty when 'buildMethodTables' is
    called directly without DB-level dependencies; fill with 'fillBroadcastVector' to enable
    the fast path (scoring falls back to the cascade when this Map is empty).
    -}
    , mtRegionalActivityWeights :: !(Maybe RegionalActivityWeights)
    {- ^ Optional per-activity-column precomputed weights for regionalized methods.
    When present, regionalized LCIA score collapses to a single dot product
    @w · s@ instead of walking the whole biosphere triples for every pid.
    Built by 'fillRegionalActivityWeights' against a specific 'Database'; Nothing
    when no factor depends on where a flow occurs ('placedFactors') or
    precomputation hasn't been run.
    -}
    }

{- | Per-matrix-column precomputed contributions for a regionalized method.

For every activity column @a@ in the technosphere matrix, @rawWeights[a]@ is
the inventory-weighted sum of regionalized CFs that activity emits in its own
location:

  @rawWeights[a] = Σ_f B[f,a] · CF(f, loc(a))@

With this in hand, a regionalized LCIA score for any scaling vector @s_k@
reduces to one dot product:

  @score_k = Σ_a rawWeights[a] · s_k[a]@

instead of re-walking the full biosphere triples once per pid.

@rawTainted[a] == 1@ means at least one biosphere triple at column @a@ has a
regionalized flow with no CF for @loc(a)@; the partial weight is still stored
(matching the existing surface where missing-CF activities under-count), but
callers can surface a 'Left' when any tainted column carries non-zero scaling.

@rawMissingPairs@ accumulates the deduplicated (flow, location) gaps so the
caller can emit one warning per gap rather than per pid × per method.
-}
data RegionalActivityWeights = RegionalActivityWeights
    { rawWeights :: !(U.Vector Double)
    , rawWeightsWithoutLongTerm :: !(U.Vector Double)
    {- ^ The same sum with the delayed long-term emissions left out. A column is
    not a flow, so dropping those from an inventory cannot reach a path that
    reads columns; summed here, in the walk that is happening anyway, it can.
    -}
    , rawTainted :: !(U.Vector Word8)
    , rawMissingPairs :: ![(UUID, Location)]
    , rawFactors :: !RegionalFactorTable
    {- ^ The factors the weights above were summed from, kept so a caller can
    fold the same numbers by flow instead of by column.
    -}
    , rawSummedOver :: !(U.Vector SparseTriple)
    {- ^ The biosphere triples the weights were summed over, so a caller
    holding a database at other parameter values can tell whether they still
    hold for it.
    -}
    }

{- | The characterization factor this method applies to each biosphere flow,
resolved per location and per unit of flow, unit conversion already applied.

One triple of the biosphere matrix is a flow emitted by an activity, and the
factor it meets depends on where that activity is. Resolving that per triple
costs a map lookup per triple and there are millions of them, so it is resolved
once here: a flow that is not regionalized has one factor whatever the
location ('rftUniversal'), and a flow that is regionalized has one per location
('rftRegional', a row of the grid per regionalized flow).

Reading it is two array indexes, which is what lets the score and the
per-flow contributions be summed from the same numbers - the score by column,
the contributions by flow - rather than from two walks that have to agree.

* 'rftRegionalRow' - a regionalized flow's row in the grid, @-1@ when the flow
  is not regionalized and 'rftUniversal' answers instead.
* 'rftGap' - true where a regionalized flow has no factor for that location,
  parents and the universal fallback included. Those columns are tainted and
  contribute nothing, here as in the score.
* 'rftColumnLocation' - the location slot of each matrix column, the grid's
  other coordinate.
* 'rftLongTerm' - true for a flow the method's consumer calls a delayed
  long-term emission, so a fold by flow can leave it out where a fold by
  column reads 'rawWeightsWithoutLongTerm' instead.
-}
data RegionalFactorTable = RegionalFactorTable
    { rftUniversal :: !(U.Vector Double)
    , rftRegionalRow :: !(U.Vector Int)
    , rftRegional :: !(U.Vector Double)
    , rftGap :: !(U.Vector Bool)
    , rftLocationCount :: !Int
    , rftColumnLocation :: !(U.Vector Int)
    , rftLongTerm :: !(U.Vector Bool)
    }

{- | Inverted indices over a 'Method' for the post-scoring suggester.

Built from the raw 'Method' (not 'MethodTables', which has lost the source CF
metadata after the lookup tables are constructed). Cached separately because
the suggester is opt-in and only consulted on the small uncharacterized tail.

* 'miCFs' – all CFs in source order; vector-indexed for cheap parallel arrays.
* 'miCFTokens' – parallel to 'miCFs', each CF's normalized-name tokens.
* 'miByMedium' – medium → indices into 'miCFs', for short-circuiting
  candidate scans to the same compartment medium. The 'Nothing' key holds the
  CFs whose compartment metadata names no medium this reader can place.
* 'miByCAS' – CAS number → indices into 'miCFs'. Multiple CFs can share a
  CAS (same substance in different compartments); caller picks the best.
-}
data MethodIndex = MethodIndex
    { miCFs :: !(V.Vector MethodCF)
    , miCFTokens :: !(V.Vector (S.Set Text))
    , miByMedium :: !(M.Map MediumKey [Int])
    , miByCAS :: !(M.Map SR.CASNumber [Int])
    }

{- | Result of scoring an inventory: the score plus diagnostics.

* 'loScore' – the LCIA score in the method's reference unit. Bit-equivalent
  to the previous Double-only return.
* 'loUncharacterized' – flows with non-trivial inventory weight but no
  matching CF, ranked by 'ucfAbsWeight'. Cap and threshold via
  'UncharacterizedOpts'. Empty list ⇒ no diagnostics requested OR no flows
  above threshold.
* 'loUnknownUuids' – non-zero inventory UUIDs with no record in 'flowDB'.
  These indicate merged-metadata gaps, not mapping bugs; surface
  separately so the caller can react (per the "no silent errors" rule).
-}
data LCIAOutcome = LCIAOutcome
    { loScore :: !Double
    , loUncharacterized :: ![UncharacterizedFlow]
    , loUnknownUuids :: ![UUID]
    }
    deriving (Eq, Show, Generic, NFData, ToJSON)

{- | A flow that carries inventory weight but found no matching CF.

The 'ucfSimilarCFs' field lets consumers distinguish the two cases:

* @[]@ – the method genuinely has no CF resembling this flow → legitimate gap.
* non-empty – the method has CFs that look homologous → likely mapping bug,
  worth a synonym entry in @data/flows.csv@ or a fresh PubChem regen.
-}
data UncharacterizedFlow = UncharacterizedFlow
    { ucfFlowId :: !UUID
    , ucfFlowName :: !Text
    , ucfCategory :: !Text
    , ucfSubcomp :: !(Maybe Text)
    , ucfFlowUnit :: !Text
    , ucfQuantity :: !Double
    , ucfAbsWeight :: !Double
    -- ^ |qty| / Σ|qty| over the whole inventory, in [0, 1].
    , ucfSimilarCFs :: ![SimilarCF]
    }
    deriving (Eq, Show, Generic, NFData, ToJSON)

-- | A candidate CF flagged by the suggester for an uncharacterized flow.
data SimilarCF = SimilarCF
    { scfMethodFlowName :: !Text
    , scfCAS :: !SR.Cas
    , scfCompartment :: !(Maybe Compartment)
    , scfScore :: !Double
    -- ^ Combined similarity in [0, 1] (max of the three signals).
    , scfReason :: !SimilarReason
    -- ^ Which signal produced this candidate – guides human validation.
    , scfCfValue :: !Double
    , scfCfUnit :: !Text
    }
    deriving (Eq, Show, Generic, NFData, ToJSON)

{- | Why a 'SimilarCF' was flagged. Carried through to the audit JSON so a
human reviewer knows what to verify (formula, CAS, or just the names).
-}
data SimilarReason
    = {- | Token-overlap Jaccard on normalized names. Catches word-order /
      punctuation variants like "Methane, biogenic" ↔ "Methane biogenic".
      -}
      SimByJaccard
    | {- | Token Jaccard after expanding via PubChem synonyms. Catches
      formula↔name pairs like "CO2" ↔ "Carbon dioxide".
      -}
      SimBySynonymExpansion
    | {- | The flow's CAS matched a CF's CAS even though names diverged.
      Highest-confidence reason.
      -}
      SimByCASBridge
    deriving (Eq, Show, Generic, NFData, ToJSON)

{- | Tunable knobs for uncharacterized-flow diagnostics.

* 'uoMinAbsWeight' – drop flows below this share of total |qty|. Defaults
  to 0.001 (0.1%) so noise doesn't drown signal.
* 'uoMaxSimilar' – top-N candidate CFs per uncharacterized flow. 0 disables
  the similarity scan (useful in hot paths).
* 'uoMaxFlows' – cap on the diagnostics list size, so payloads stay bounded
  even on inventories with many tiny gaps.
-}
data UncharacterizedOpts = UncharacterizedOpts
    { uoMinAbsWeight :: !Double
    , uoMaxSimilar :: !Int
    , uoMaxFlows :: !Int
    }
    deriving (Eq, Show)

defaultUncharacterizedOpts :: UncharacterizedOpts
defaultUncharacterizedOpts =
    UncharacterizedOpts
        { uoMinAbsWeight = 0.001
        , uoMaxSimilar = 3
        , uoMaxFlows = 50
        }

-- | Build a 'MethodIndex' from a raw 'Method'. Run once per method, cache.
buildMethodIndex :: Method -> MethodIndex
buildMethodIndex method =
    let cfs = V.fromList (methodFactors method)
        tokens = V.map cfTokens cfs
        indexed = zip [0 ..] (methodFactors method)
     in MethodIndex
            { miCFs = cfs
            , miCFTokens = tokens
            , miByMedium = M.fromListWith (++) [(cfMedium cf, [i]) | (i, cf) <- indexed]
            , miByCAS = M.fromListWith (++) [(cas, [i]) | (i, cf) <- indexed, Just cas <- [SR.validCas (mcfCAS cf)]]
            }
  where
    cfTokens :: MethodCF -> S.Set Text
    cfTokens = S.fromList . T.words . normalizeName . mcfFlowName

{- | Build 'MethodTables' from raw mappings and a 'CompartmentMap'.

The map is applied to each CF's compartment before keying the lookup
tables, so all keys land in canonical form. The same map is then stored
in the result so 'computeLCIAScoreFromTables' can normalize inventory-side
compartments at query time and meet at the same canonical keys.

Pass 'M.empty' for the compartment map when no normalization is desired
(behaves identically to the pre-CompartmentMap implementation).
-}

{- | Hand each located row to every flow of the same medium bearing the name of
the flow it resolved to. The cascade attaches a row to one flow, and the name tables serve
all the flows of that name through it; the regional table is keyed by flow
('mtRegionalizedCF'), so a located row would otherwise reach that one flow and
leave its namesakes at the global value. Which namesakes actually read the
row's place is still the regional table's call ('readsPlace'). The medium is
held here because the row keeps the way it was attached, and one attached by
identifier is held to no medium there.

An ILCD water line written at "unspecified" is located in some two hundred
countries; a database drawing on another, and both holding a water release at
unspecified, has two flows of that name, and only the one the cascade listed
first used to get the country factors.
-}
spreadLocatedRows ::
    FlowsByName ->
    [(MethodCF, Maybe Resolution)] ->
    [(MethodCF, Maybe Resolution)]
spreadLocatedRows flowsByName mappings =
    mappings
        ++ [ (cf, Just (Resolution namesake strategy))
           | (cf, Just (Resolution flow strategy)) <- mappings
           , isJust (mcfConsumerLocation cf)
           , namesake <- M.findWithDefault [] (normalizeName (bfName flow)) (unFlowsByName flowsByName)
           , bfId namesake /= bfId flow
           , medium namesake == medium flow
           ]
  where
    medium :: BiosphereFlow -> Maybe Medium
    medium = fmap VT.compartmentName . bfCompartment

{- | Fan out one-to-many synonym matches: for each CF, look up the
synonym group of the CF name and emit one extra @(cf, Just (peerFlow,
BySynonym))@ row per flow whose name is in the group, resolved in the
CF's direction view. The original mapping list is preserved.

A row a wildcard line materialized ('ByPattern') is not fanned out: the
line already took every flow of the database its prefix names, so the fan-out
could only add flows it does not name. @Energy, *@ takes @Energy, from
uranium@, and the registry ties that name to @Uranium@: fanning out would
count the uranium of a family meant for the flows written in MJ.

This is the missing piece when a method-side CF (e.g. ILCD's bare
@copper@) covers many inventory-side variants (@Copper, 2.19% in
sulfide, …@, @Copper, 1.18% in sulfide, …@, etc.). Without expansion,
@buildMethodTables@ would key the CF under a single matched-flow name
and the other variants would silently look up as @Nothing@. With
expansion, the CF is keyed under every group member, so every inventory
variant of the same substance finds the same CF.

The fan-out follows the registry's own closure classes, exactly as
'lookupSynonymGroup' reports them. A curated chain routinely pivots
through an alias that names no loaded flow (@Energy, from coal@ =
@hard coal@ = @Coal, hard@ – only the endpoints are flows), so the walk
must not require every intermediate to be a flow or CF name: an earlier
version re-closed the relation on that induced subgraph and silently
cut every such bridge. Keeping junk hubs out of the closure is the
ingestion layer's job – matching trusts only the curated registry plus
sources the user explicitly activates, and candidates pass
'excludeJunkSynonyms' / 'excludeOverFrequentSynonyms' with an
'oversizedClasses' audit before they can be activated.

A name that ends in a region (@"Water, unspecified natural origin, AU"@,
see 'extractLocationSuffix') also fans out to every synonym of the name
before it, at that same region: the class says two names are one
substance, and a substance is one wherever it is. So a database flow
@"Water, fresh, AU"@ reads the Australian factor a method writes only
under another name of fresh water, rather than falling back to the
world average its own name carries without a region.

Duplicates are harmless – 'buildMethodTables' uses @fromListWith
preferBetter@.
-}
expandSynonymMappings ::
    SynonymDB ->
    FlowsByName ->
    [(MethodCF, Maybe Resolution)] ->
    [(MethodCF, Maybe Resolution)]
expandSynonymMappings synDB flowsByName mappings =
    mappings ++ concatMap expand mappings
  where
    expand (_, Just (Resolution _ ByPattern)) = []
    expand (cf, _) =
        [ (cf, Just (Resolution flow BySynonym))
        | peer <- synonymNames (viewFor (mcfDirection cf) synDB) (mcfFlowName cf)
        , flow <- M.findWithDefault [] peer (unFlowsByName flowsByName)
        ]

{- | Every normalized name the registry holds for the same substance as this
one: its own class, then its 'regionalSynonymNames'. The match made when a
method loads and the fan-out both walk this list, so a flow a factor reaches
is one the factor is matched to, and the coverage counts say so.
-}
synonymNames :: SynonymDB -> Text -> [Text]
synonymNames dirDB name = synonymClass dirDB name ++ regionalSynonymNames dirDB name

-- | The names of a name's synonym class, none for a name the registry does not hold.
synonymClass :: SynonymDB -> Text -> [Text]
synonymClass dirDB name = fromMaybe [] (getSynonyms dirDB =<< lookupSynonymGroup dirDB name)

{- | For a name ending in a region, each name of the class of what precedes
the region, followed by that region: @"Water, unspecified natural origin, AU"@
gives @"water fresh au"@ when the two base names are synonyms.
-}
regionalSynonymNames :: SynonymDB -> Text -> [Text]
regionalSynonymNames dirDB name = case extractLocationSuffix name of
    (base, Just loc) -> [normalizeName (syn <> ", " <> loc) | syn <- synonymClass dirDB base]
    (_, Nothing) -> []

{- | Unmapped CFs whose name matches through the UNION synonym tables but not
through their own direction's view: the direction restriction alone stands
between them and a synonym match. Empty on untyped data, where the views
coincide. The typical cause is a parser that defaulted 'mcfDirection' (the
method carried no direction metadata), making a one-way bridge unreachable –
the loader surfaces these so the loss is distinguishable from a genuinely
uncharacterized flow, per the no-silent-misbehaviour rule.
-}
directionExcludedCFs ::
    Placing ->
    SynonymDB ->
    FlowsByName ->
    [(MethodCF, Maybe Resolution)] ->
    [MethodCF]
directionExcludedCFs place synDB flowsByName mappings =
    [ cf
    | (cf, Nothing) <- mappings
    , isJust (matchIn synDB cf)
    , isNothing (matchIn (viewFor (mcfDirection cf) synDB) cf)
    ]
  where
    matchIn :: SynonymDB -> MethodCF -> Maybe BiosphereFlow
    matchIn db cf =
        findFlowBySynonymComp (SynonymSearch db flowsByName place) (mcfFlowName cf) (mcfCompartment cf)

{- | Project a flow that names its region onto that region's located CF, in
the GLOBAL name tables. An ILCD method whose CFs carry a consumer location
keeps them out of the broadcast tables – they reach 'mtRegionalizedCF', keyed by
the ACTIVITY location. But a flow that encodes its region in the NAME
(@"Water, river, FR"@, @"Ammonia, FR"@) never reaches that table: the region
survives 'normalizeName', so the match to the unregioned base fails. A flow the
table does reach (by its CAS number) is read there at its row's place, which
the load sets to the place its name ends in ('BioRows.bioRowAt'), so both
answers are that place's. The converse, a flow of the base name on a line that
states a place the method names, is 'statedPlaceFactors'.

For each such flow, if located CFs of the same substance (by name or synonym
group) and medium carry that region, emit them as GLOBAL mappings (location
nulled), so the flow resolves to its region's factor in 'mtExactCF' – exactly
as a name-regionalized @"Ammonia, FR"@ CF (the SimaPro convention) does. The
name says where the emission happens, so it outranks the location of the
activity that emits it, in every medium: an unsuffixed @"Ammonia"@ already takes
the factor of its activity's country, and a suffixed one taking the world
average instead would make the factor depend on how the flow is spelled.
A method with no located CF – all-unlocated, like the name-regionalized SimaPro
one – is left alone.

The flow's region resolves through a fallback chain, picked once per
substance: its exact located CFs, then those of the wider places
'placeChain' gives, nearest first, as the regionalized grid walks them
(@"CN-SC"@ → @"CN"@, @"SERC"@ → the United States), then – for water and resources only – the method's own location-less
(world-average) factor. A sibling region's factor is never borrowed. The lines
of the chosen step are then emitted at each of their compartments: an air
substance carries one factor per subcompartment (indoor, urban, high stacks),
and the flow must read the one of its own place.

The world-average step matters for sign correctness: ILCD AWARE tabulates
locations by ISO-2 country only, while inventory names also carry sub-national
codes and aggregates (@"RoW"@, @"GLO"@, @"WEU"@). Without it, the release side
of such a water balance is fully counted – the bare @"Water"@ release CF is
reachable by name at score time – while the withdrawal side of the same volume
scores zero where the synonyms of its base name disagree, which the score-time
region fallback refuses to settle, flipping the sign of net water use. Outside
water, an untabulated region is left to that fallback, which declines to borrow
a name the collection writes itself.
-}
projectRegionalFlows ::
    M.Map Location [Location] ->
    SynonymDB ->
    M.Map UUID BiosphereFlow ->
    [(MethodCF, Maybe Resolution)] ->
    [(MethodCF, Maybe Resolution)]
projectRegionalFlows hier synDB bioFlows mappings =
    mappings ++ projected
  where
    flowMedium :: BiosphereFlow -> MediumKey
    flowMedium = fmap VT.compartmentName . VT.bfCompartment
    -- The synonym view a flow bridges through: a withdrawal (resource-medium)
    -- flow uses the input view, a release or an emission the output view, so
    -- an input-only bridge (@"river water"@ → @"Water, river"@) never lets a
    -- release flow inherit a withdrawal CF. On untyped data both views
    -- coincide, so this preserves today's grouping.
    dirView med = viewFor (if med == Just NaturalResource then Input else Output) synDB
    -- All the lines of one substance at one region, one per compartment. Two
    -- lines at one compartment keep the larger (more conservative,
    -- never-undercounting) factor whatever their order in 'mappings', the same
    -- value preference 'buildMethodTables' applies through 'preferBetter'.
    linesAt :: (Ord k) => [(k, MethodCF)] -> M.Map k (M.Map (Maybe Compartment) MethodCF)
    linesAt keyed =
        M.fromListWith (M.unionWith preferHigherCF) [(k, M.singleton (mcfCompartment cf) cf) | (k, cf) <- keyed]
    preferHigherCF a b = if mcfValue a >= mcfValue b then a else b
    -- CFs reached two ways: by synonym GROUP – a CF whose name is bridged to
    -- the flow (withdrawal @"river water"@ → @"Water, river"@) – and by the
    -- CF's own NAME – a CF whose name equals the flow's region-stripped base
    -- (the bare @"Water"@ release CF → @"Water, FR"@). The group is read from
    -- the CF's own name as well as from the flow it matched: a database that
    -- names a substance only with a region holds no flow for it to match.
    -- Keyed by 'Maybe' region: 'Just' entries are the located factors,
    -- 'Nothing' the method's own location-less (world-average) ones.
    byGroup :: M.Map (Int, MediumKey, Maybe Text) (M.Map (Maybe Compartment) MethodCF)
    byGroup =
        linesAt
            [ ((grp, med, mcfConsumerLocation cf), cf)
            | (cf, resolved) <- mappings
            , (med, name) <- (cfMedium cf, mcfFlowName cf) : [(flowMedium flow, bfName flow) | Just (Resolution flow _) <- [resolved]]
            , Just grp <- [lookupSynonymGroup (dirView med) name]
            ]
    byName :: M.Map (Text, MediumKey, Maybe Text) (M.Map (Maybe Compartment) MethodCF)
    byName =
        linesAt
            [ ((normalizeName (mcfFlowName cf), cfMedium cf, mcfConsumerLocation cf), cf)
            | (cf, _) <- mappings
            ]
    isWaterMedium med = med == Just NaturalResource || med == Just Water
    -- The world-average step opens only for a method with located CFs in the
    -- water media: a location on an air CF alone must not hand a water flow
    -- the world average.
    hasLocatedWaterCF =
        any (\(cf, _) -> isJust (mcfConsumerLocation cf) && isWaterMedium (cfMedium cf)) mappings
    -- Short-circuits without building the maps, so a method whose CFs are all
    -- unlocated skips the flow walk for free.
    hasLocatedCF = any (isJust . mcfConsumerLocation . fst) mappings
    projected
        | not hasLocatedCF = []
        | otherwise =
            [ (cf{mcfConsumerLocation = Nothing}, Just (Resolution flow BySynonym))
            | flow <- M.elems bioFlows
            , (base, Just loc) <- [extractLocationSuffix (bfName flow)]
            , let med = flowMedium flow
                  bname = normalizeName base
                  grp = lookupSynonymGroup (dirView med) base
                  atLoc l =
                    M.lookup (bname, med, l) byName
                        <|> (grp >>= \g -> M.lookup (g, med, l) byGroup)
                  worldAverage
                    | isWaterMedium med && hasLocatedWaterCF = atLoc Nothing
                    | otherwise = Nothing
            , Just regionLines <- [asum [atLoc (Just place) | Location place <- placeChain hier (Location loc)] <|> worldAverage]
            , cf <- M.elems regionLines
            ]

-- No compartment filter here on purpose: 'buildMethodTables' keys
-- entries by the CF's compartment (after 'normalizeCompartment'), and
-- 'lookupCFForFlowAt' looks up by the inventory flow's compartment, so
-- mismatched (cf, peer) pairs simply land at keys nothing ever queries.
-- A pre-filter would have to mirror 'normalizeCompartment' to be
-- correct (e.g. ILCD's @land occupation@ medium → BAFU's
-- @resources/land@ via the compartment map), so it's simpler to let
-- the table keys do the filtering.

{- | Apply @ProxyFor@ edges at method-table build – the directional counterpart of
'expandSynonymMappings'. For each edge @from -(f)-> to@, every method CF identified
by @from@ contributes a CF scaled by @f@ to every database flow identified by @to@,
tagged 'ByProxy' so it keys under that flow's name and loses to any direct match.

Only 'SR.ProxyFor' edges act here. An empty edge list is the identity, so the
method tables are unchanged when no @substance_edges.csv@ is loaded.
-}
expandProxyEdges ::
    FlowClosure ->
    [SR.SubstanceEdge] ->
    [(MethodCF, Maybe Resolution)] ->
    [(MethodCF, Maybe Resolution)]
expandProxyEdges targets edges mappings =
    mappings
        ++ [ (cf{mcfValue = mcfValue cf * f}, Just (Resolution toFlow ByProxy))
           | (from, to, f) <- proxies
           , cf <- cfsMatching from
           , toFlow <- flowsMatching to
           ]
  where
    proxies =
        [ (SR.seFrom e, SR.seTo e, f)
        | e <- edges
        , SR.ProxyFor (SR.ConversionFactor f) <- [SR.seRelation e]
        ]

    cfs = map fst mappings
    cfsByName = M.fromListWith (++) [(normalizeName (mcfFlowName cf), [cf]) | cf <- cfs]
    cfsByCAS = M.fromListWith (++) [(cas, [cf]) | cf <- cfs, Just cas <- [SR.validCas (mcfCAS cf)]]
    cfsByUUID = M.fromListWith (++) [(mcfFlowRef cf, [cf]) | cf <- cfs]

    cfsMatching (SR.ByName _ (SR.NormName n)) = M.findWithDefault [] n cfsByName
    cfsMatching (SR.ByCAS c) = M.findWithDefault [] c cfsByCAS
    cfsMatching (SR.ByUUID (SR.FlowUUID u)) = M.findWithDefault [] u cfsByUUID

    flowsMatching (SR.ByName _ (SR.NormName n)) = M.findWithDefault [] n (unFlowsByName (clByName targets))
    flowsMatching (SR.ByCAS c) = M.findWithDefault [] c (unFlowsByCAS (clByCAS targets))
    flowsMatching (SR.ByUUID (SR.FlowUUID u)) = maybe [] pure (M.lookup u (clByUUID targets))

{- | Cascade-order rank of a match strategy (UUID → name → pattern → synonym → CAS →
heuristic/expanded): when two CFs collide on one flow or table key, the lower
rank – the more discriminating match – wins. What the score tables actually
compare is 'entryPriority', which also ranks an entry no resolution reached.
-}
strategyPriority :: MatchStrategy -> Int
strategyPriority ByUUID = 0
strategyPriority ByName = 1
-- A line naming the flow outranks the family that takes it in.
strategyPriority ByPattern = 2
strategyPriority BySynonym = 3
strategyPriority ByCAS = 4
strategyPriority ByProxy = 5

{- | Cascade rank of a table entry. One no build-side resolution reached ranks
with 'ByProxy', the least discriminating match, so the two tie here and the
entry is chosen on the rungs below: the raw-name rank first, then the factor.

Exported so a consumer ranking entries outside this module reaches the same
verdict as the score tables do.
-}
entryPriority :: BuildProvenance -> Int
entryPriority = maybe (strategyPriority ByProxy) strategyPriority . bpStrategy

{- | The medium and subcompartment a characterization factor keys on, or
'Nothing' when it states no compartment, and 'Nothing' too when it states a
medium 'parseMedium' cannot place: such a factor is left out of the tables
rather than filed under a word no flow is ever looked up by.

The compartment-keyed tables 'buildMethodTables' fills are spelled in terms of
this – one derivation rather than one per table. (It still runs per table; what
is shared is the derivation, not its result. 'mtUuidCF' and 'mtRegionalizedCF'
key on the flow, not on this pair.)

The subcompartment is the half still spelled as its source wrote it, and this
and its read-path twin 'flowMediumSub' do not fold it. On a compartment map
whose target subcompartment column carries a capital – nothing forbids one, and
the shipped file simply has none – the two sides key differently and every
factor for that subcompartment goes silently unmatched. Closing that changes
which factors resolve, so it wants its own change and its own test rather than
a quiet edit here. The medium half is no longer exposed to it: both sides read
their word with 'parseMedium', which folds.
-}

{- | A subcompartment as the matchers compare them: case-folded and trimmed.

The lookup tables key on the subcompartment as its source spelled it, while
every predicate that classifies one ('subReadings') folds
first. That difference is older than this function and is not resolved
here – folding the table keys too would change which factors resolve, which
wants its own change and its own test.
-}
foldSub :: Subcompartment -> Subcompartment
foldSub (Subcompartment s) = Subcompartment (T.toLower (T.strip s))

cfMediumSub :: CompartmentMap -> MethodCF -> Maybe (Medium, Subcompartment)
cfMediumSub cmap cf = do
    comp <- mcfCompartment cf
    let Compartment normMedRaw normSub _ = normalizeCompartment cmap comp
    medium <- mediumKey normMedRaw
    pure (medium, Subcompartment normSub)

-- | What a line of a method may know a substance by.
data Substance = Substance
    { suName :: !Text
    , suNumbers :: ![SR.CASNumber]
    }

{- | The compartments, in every medium, where these lines name a substance: by
its name or a synonym, or by one of its CAS numbers. Which flow a line goes to
is not looked at.
-}
writtenIn :: CompartmentMap -> SynonymDB -> Substance -> [MethodCF] -> [VT.Compartment]
writtenIn cmap synonyms Substance{suName = name, suNumbers = numbers} factors =
    [ VT.Compartment medium (if T.null sub then Nothing else Just sub)
    | cf <- factors
    , maybe False (`elem` numbers) (SR.validCas (mcfCAS cf)) || S.member (normalizeName (mcfFlowName cf)) (namesIn (mcfDirection cf))
    , Just (medium, Subcompartment sub) <- [cfMediumSub cmap cf]
    ]
  where
    namesIn :: FlowDirection -> S.Set Text
    namesIn Input = drawn
    namesIn Output = released
    drawn, released :: S.Set Text
    drawn = namesFrom Input
    released = namesFrom Output
    namesFrom :: FlowDirection -> S.Set Text
    namesFrom direction = S.fromList (normalizeName name : synonymNames (viewFor direction synonyms) name)

{- | Whether a method says what one unit of energy costs, and what it costs.

The three cases are kept apart because they are three different answers to a
flow that asks: a method that prices no energy at all is silent, one whose
energy lines disagree has been asked and could not answer, and only the third
lends anything. Collapsing the first two would report a disagreement as an
absence.
-}
data EnergyPrice
    = -- | No line of this method is written per unit of energy.
      NoEnergyLines
    | -- | Several are, and they do not agree – so the method has not said.
      EnergyLinesDisagree
    | -- | The price every such line agrees on.
      EnergyPriced !TableEntry
    deriving (Eq, Show)

-- | The factor a method line states, with the unit it states it in.
cfOf :: MethodCF -> CF
cfOf cf = CF (mcfValue cf) (CFUnit (mcfUnit cf))

{- | Rank two CFs competing for one (flow, location) key. The located tables are
the only ones where CFs at several subcompartments land on one key; the
broadcast tables keep them apart and the read cascade orders them. The place
the flow reads first wins, then the closer match ('strategyPriority'), then the
line written under the flow's very name, as in the broadcast tables: a synonym's
line does not replace it. Between two of the same rank, the larger factor, as
everywhere else in this module.
-}
preferRegional :: (Ord rank) => (rank, CF) -> (rank, CF) -> (rank, CF)
preferRegional a@(mA, CF va _) b@(mB, CF vb _)
    | mA /= mB = if mA < mB then a else b
    | abs va >= abs vb = a
    | otherwise = b

{- | The factors a method writes under a name ending in a place (@Ammonia,
FR@, as a SimaPro method writes them), at that place, for the flows of the
name before it: what a row whose line states that place reads
('mtStatedPlaceCF'). Only for the flows the database has such a row of, so a
database whose lines state no place gets none.

A literal line only: a pattern or an exception selects flows by the start of
their name. Not at @GLO@ or @RoW@, which every place reaches up to. The flows of
the name itself in the line's medium, and those of its synonyms, as every other
line reaches them; a flow both reach reads the line of its own name. By name,
never by CAS, which reaches the first flow of a number, maybe one the method
leaves out. The method's exceptions take a flow back as everywhere else.
-}
statedPlaceFactors ::
    SynonymSearch ->
    -- | The flows some row of the database is at a place its line states.
    S.Set UUID ->
    -- | The category's lines.
    [MethodCF] ->
    M.Map (UUID, Location) CF
statedPlaceFactors (SynonymSearch synDB flowsByName placing) stated cfs
    | S.null stated = M.empty
    | otherwise = M.union (tableOf (named . base)) (tableOf synonyms)
  where
    tableOf :: (MethodCF -> [BiosphereFlow]) -> M.Map (UUID, Location) CF
    tableOf flowsOf =
        M.map snd $
            M.fromListWith
                preferRegional
                [ ((bfId flow, Location place), (m, cfOf cf))
                | (cf, Just (Resolution flow strategy)) <- dropExcludedMappings (filter isExclusionCF cfs) (pairs flowsOf)
                , Just place <- [placeInName (mcfFlowName cf)]
                , Just m <- [readsLine placing strategy cf flow]
                ]
    pairs :: (MethodCF -> [BiosphereFlow]) -> [(MethodCF, Maybe Resolution)]
    pairs flowsOf =
        [ (cf, Just (Resolution flow ByName))
        | cf <- cfs
        , isNothing (mcfConsumerLocation cf)
        , isLiteralCF cf
        , Just place <- [placeInName (mcfFlowName cf)]
        , place `notElem` ["GLO", "RoW"]
        , flow <- flowsOf cf
        , fmap VT.compartmentName (bfCompartment flow) == cfMedium cf
        ]
    base :: MethodCF -> Text
    base = fst . extractLocationSuffix . mcfFlowName
    synonyms :: MethodCF -> [BiosphereFlow]
    synonyms cf = concatMap named (synonymClass (viewFor (mcfDirection cf) synDB) (base cf))
    named :: Text -> [BiosphereFlow]
    named name =
        [ flow
        | flow <- M.findWithDefault [] (normalizeName name) (unFlowsByName flowsByName)
        , S.member (bfId flow) stated
        ]

{- | The places lines state for a substance the method names places for, none
of which, nor up their chain, the method names: those lines do not read a
factor named with a place. Said at build time, since a withdrawal and a release
of one water read at two different places net to a sign nobody wrote. @RoW@ is
not a place a name carries, so a line stating it is not one of these.
-}
statedPlacesUnnamed :: M.Map Location [Location] -> Database -> MethodTables -> [(UUID, Location)]
statedPlacesUnnamed hier db tables =
    S.toAscList $
        S.fromList
            [ (flow, Location place)
            | (BioRow flow _, Just place) <- V.toList (V.zip (dbBiosphereOrder db) (statedRowPlaces db))
            , S.member flow namedFlows
            , place /= "RoW"
            , not (any (\at -> M.member (flow, at) (mtStatedPlaceCF tables)) (placeChain hier (Location place)))
            ]
  where
    namedFlows :: S.Set UUID
    namedFlows = S.map fst (M.keysSet (mtStatedPlaceCF tables))

-- | Whether some factor of the method depends on where a flow occurs.
placedFactors :: MethodTables -> Bool
placedFactors tables = not (M.null (mtRegionalizedCF tables) && M.null (mtStatedPlaceCF tables))

-- | What a table of factors by place holds for one flow.
factorsOf :: UUID -> M.Map (UUID, Location) CF -> Maybe (M.Map Location CF)
factorsOf fid =
    mfilter (not . M.null)
        . Just
        . M.mapKeysMonotonic snd
        . M.takeWhileAntitone ((== fid) . fst)
        . M.dropWhileAntitone ((< fid) . fst)

{- | Whether an entry read by CAS number was written for the flow's substance. The
build keeps a line from going to a flow of another substance ('oneSubstance'),
but one flow the registry does not know is enough to open the number to them all.
-}
ofItsSubstance :: MethodTables -> BiosphereFlow -> TableEntry -> Bool
ofItsSubstance tables flow entry = oneSubstance (mtSynonyms tables) (bpSource (teProvenance entry)) flow

{- | The factors a score reads for a flow wherever it occurs, by place: those
located for the flow itself or, when it has none, those its CAS number leads
to, so that every flow sharing the number is charged by place and not only the
one a line resolved to.
-}
locatedFactors :: MethodTables -> BiosphereFlow -> Maybe (M.Map Location CF)
locatedFactors tables flow = factorsOf (bfId flow) (mtRegionalizedCF tables) <|> byCas
  where
    byCas :: Maybe (M.Map Location CF)
    byCas = mfilter (not . M.null) (M.map teCF . M.filter (ofItsSubstance tables flow) <$> locatedUnderNumber tables flow)

-- | The lines written by place that bear the flow's CAS number, whichever substance they were written for.
locatedUnderNumber :: MethodTables -> BiosphereFlow -> Maybe (M.Map Location TableEntry)
locatedUnderNumber tables flow = do
    -- A category scored without its places keeps this table, unread.
    guard (placedFactors tables)
    -- Another flow's located lines, read by CAS: never for a flow its package defines.
    guard (not (definedByPackage (mtVocabulary tables) (bfId flow)))
    casNo <- SR.validCas (bfCAS flow)
    let (flowMed, sub) = flowMediumSub (mtCompartmentMap tables) flow
    medium <- flowMed
    asum [M.lookup (casNo, medium, at) (mtRegionalCasCF tables) | (_, at) <- writtenReadings (mtIfAbsent tables) flowMed sub]

-- | Which place a score reads a factor written by place at.
data PlaceRead
    = -- | The one the flow occurs at: its line's when it states one, its process's otherwise.
      WhereItOccurs
    | -- | The one the flow's line states, never its process's ('mtStatedPlaceCF').
      WhereItsLineSays
    deriving (Eq, Ord, Show)

-- | Every factor written by place that a score may read for a flow.
factorsByPlace :: MethodTables -> BiosphereFlow -> [(PlaceRead, CF)]
factorsByPlace tables flow =
    readAt WhereItOccurs (locatedFactors tables flow)
        ++ readAt WhereItsLineSays (factorsOf (bfId flow) (mtStatedPlaceCF tables))
  where
    readAt :: PlaceRead -> Maybe (M.Map Location CF) -> [(PlaceRead, CF)]
    readAt place = map (place,) . foldMap M.elems

{- | A method line as a table holds it: its factor, and which database flow the
build resolved it to.
-}
entryOf :: MethodCF -> Maybe Resolution -> TableEntry
entryOf cf mflow = TableEntry (cfOf cf) (BuildProvenance (resStrategy <$> mflow) cf)

{- | The one value a group of entries agrees on, or nothing where they disagree.

The never-guess rule, in the one place every table that needs it reads it: a
key several rows answer is only answered when they answer alike. Agreement is
judged on the CF alone, and the surviving entry's provenance is the first row's.
The values being equal, that choice only settles which substance reads an entry
found by CAS number ('ofItsSubstance').
-}
agreedValue :: [TableEntry] -> Maybe TableEntry
agreedValue entries = case entries of
    v : rest | all ((== teCF v) . teCF) rest -> Just v
    _ -> Nothing

{- | What the method charges for one unit of energy taken out of the ground: the
value its extraction lines written in a joule unit agree on ('mtEnergyPrice').

Extraction is half the question and the unit is the other half. A method may
count joules on both sides of a system - an indicator of waste heat emitted is
written in MJ as surely as one of primary energy extracted - and only the lines
about extraction say what taking a joule out of the ground costs. The rung this
serves fires for an extracted flow, so the lines it reads are held to the same
medium; otherwise an indicator counting heat released would charge a seam of
coal for the energy it contains.

Agreement decides the rest, as everywhere else a value is taken from more than
one line: picking one of two disagreeing lines would be a guess. The unit is
read literally ('isEnergyUnit'), so a table carrying the expression its results
are written in rather than the quantity its factors are written per (@"MJ, net
calorific value"@) states no price and gets none.
-}
energyPriceOf :: CompartmentMap -> [(MethodCF, Maybe Resolution)] -> EnergyPrice
energyPriceOf cmap mappings = case priced of
    [] -> NoEnergyLines
    entries -> maybe EnergyLinesDisagree EnergyPriced (agreedValue entries)
  where
    priced :: [TableEntry]
    priced =
        [ entryOf cf mflow
        | (cf, mflow) <- mappings
        , isEnergyUnit (mcfUnit cf)
        , Just (NaturalResource, _) <- [cfMediumSub cmap cf]
        ]

{- | The rank at which a flow reads a line ('readsPlace'); Nothing when it may
not read it. A line that states no compartment constrains nothing.
-}
readsLine :: Placing -> MatchStrategy -> MethodCF -> BiosphereFlow -> Maybe SubReading
readsLine placing@(Placing _ vocabulary) strategy cf flow
    | lendsToPackageFlow vocabulary strategy cf flow = Nothing
    | otherwise = readsPlace placing strategy (fromMaybe (Compartment "" "" "") (mcfCompartment cf)) flow

{- | The mappings with every line a flow would not read taken out of them.

The expansions by name ('expandSynonymMappings', 'spreadLocatedRows',
'projectRegionalFlows') attach a line to every flow bearing its name, in any
medium and at any subcompartment, and the tables keep only the pairs where the
flow reads the line. What lists the factors a flow reads must keep the same
pairs, or it shows a factor the score never applies: a "river water" line
written "in water" attached to a `Water, river` that states no subcompartment.
An unmatched line stays as it is.
-}
readMappings :: Placing -> [(MethodCF, Maybe Resolution)] -> [(MethodCF, Maybe Resolution)]
readMappings placing = filter read'
  where
    read' :: (MethodCF, Maybe Resolution) -> Bool
    read' (_, Nothing) = True
    read' (cf, Just (Resolution flow strategy)) = isJust (readsLine placing strategy cf flow)

buildMethodTables :: Placing -> UnitConfig -> EnergyDensityMap -> [(MethodCF, Maybe Resolution)] -> MethodTables
buildMethodTables placing@(Placing cmap vocabulary) unitConfig energyDensities mappings =
    MethodTables
        { mtUuidCF =
            -- Non-regionalized rows only, like the name tables below: a
            -- location-specific row landing here would let one arbitrary
            -- location's value stand for the flow everywhere. Regionalized
            -- UUID-matched rows reach 'mtRegionalizedCF' keyed by flow UUID +
            -- location. Two lines of one flow at one place (a format that
            -- derives the UUID from name and compartment cannot tell apart two
            -- flows sharing them) settle as in 'mtExactCF', never by file order.
            dropRank $
                M.fromListWith
                    preferBetter
                    [ (bfId flow, (entryOf cf mflow, rawNameMatches cf mflow))
                    | (cf, mflow@(Just (Resolution flow ByUUID))) <- mappings
                    , Nothing <- [mcfConsumerLocation cf]
                    ]
        , mtUnitVariantCF =
            -- Keyed by the CF's OWN name with the unit suffix kept, so each
            -- per-unit row serves the flow declared in its unit – including a
            -- row whose build-time resolution went to a sibling variant (the
            -- collapsed-name pick is exactly what this table corrects). Only
            -- names that actually carry a suffix enter ('normalizeNameKeepUnit'
            -- differs from 'normalizeName'), keeping the table tiny.
            -- Keyed by subcompartment like 'mtExactCF', with the
            -- 'agreedValue' veto: a variant name whose rows disagree at one
            -- subcompartment resolves nothing rather than guessing.
            M.mapMaybe agreedValue $
                M.fromListWith
                    (++)
                    [ ((SR.NormName rawName, medium, sub), [entryOf cf mflow])
                    | (cf, mflow) <- mappings
                    , let rawName = normalizeNameKeepUnit (mcfFlowName cf)
                    , rawName /= normalizeName (mcfFlowName cf)
                    , Nothing <- [mcfConsumerLocation cf]
                    , Just (medium, sub) <- [cfMediumSub cmap cf]
                    ]
        , -- The broadcast name tables (exact + fallback) hold only
          -- non-regionalized CFs. Location-specific rows belong to
          -- 'mtRegionalizedCF' / 'mtRegionalCasCF'; letting them in here makes
          -- every location compete for one name key and 'preferBetter' crowns
          -- an arbitrary location's value (e.g. a region whose factor is 0
          -- silently erases the global credit).
          mtExactCF =
            dropRank $
                M.fromListWith
                    preferBetter
                    [ ((SR.NormName (nameKey cf mflow), medium, sub), (entryOf cf mflow, rawNameMatches cf mflow))
                    | (cf, mflow) <- mappings
                    , Nothing <- [mcfConsumerLocation cf]
                    , Just (medium, sub) <- [cfMediumSub cmap cf]
                    ]
        , mtCasCF =
            -- Keyed by the CF's own CAS, medium and subcompartment (not by a
            -- matched flow), so the read path reaches every database flow
            -- sharing them – the fix for many flows collapsing onto one CAS
            -- (e.g. water). Regionalized CFs stay out, whichever way they carry their
            -- region: consumer-located rows go to 'mtRegionalCasCF', and
            -- name-regionalized rows ("Water, CH" – the SimaPro convention)
            -- are dropped via 'extractLocationSuffix'. The bridge is
            -- name-blind, so a region-specific row would collide with the
            -- region-less default on the one (CAS, medium) key and the
            -- magnitude tie-break would broadcast an arbitrary region's
            -- value (an arid ~100 over AWARE's region-less 42.95) to every
            -- uncovered same-CAS flow.
            --
            -- Only CFs that matched by CAS are served by this table. A CF whose
            -- name or synonym pinned a specific flow (e.g. "methane (biogenic)"
            -- → "Methane, non-fossil") is name-discriminated: broadcasting it to
            -- every same-CAS flow would leak it onto a sibling the method
            -- distinguishes (fossil methane), so it stays out of the CAS bridge.
            -- It still takes its place: a substance that writes 0 for
            -- long-term groundwater on a line matched by name has said what a
            -- long-term groundwater emission of it is worth, and the bridge
            -- must not read its line for the whole medium instead.
            --
            -- And no bridge at all for a CAS class the method discriminates
            -- within ('casDiscriminated'): when rows at one (CAS, medium,
            -- subcompartment) carry different factor values – water is the
            -- canonical case, one CAS across regional name variants and
            -- deliberate exclusions like rain, ocean and turbined water – no
            -- single value is "the" factor for that CAS, and a name-blind
            -- bridge would stamp an arbitrary one (AWARE's region-less 42.95)
            -- onto exactly the flows the method chose to distinguish or leave
            -- out. Same never-guess rule as 'agreedValue'.
            M.filterWithKey (\(casNo, medium, _) _ -> not (S.member (casNo, medium) casDiscriminated)) $
                M.fromListWith
                    (servedOver (preferLargerBy teCF))
                    [ ((casNo, medium, sub), bridged)
                    | (cf, mflow) <- mappings
                    , let bridged = entryOf cf mflow <$ mfilter (servedByCasBridge . resStrategy) mflow
                    , Just casNo <- [SR.validCas (mcfCAS cf)]
                    , Nothing <- [mcfConsumerLocation cf]
                    , (_, Nothing) <- [extractLocationSuffix (mcfFlowName cf)]
                    , Just (medium, sub) <- [cfMediumSub cmap cf]
                    ]
        , mtRegionalCasCF =
            -- Keyed like 'mtCasCF', one map of locations per key (empty where
            -- the substance's line is one the bridge may not serve), and with
            -- the same 'casDiscriminated' veto: this table feeds the
            -- name-blind CAS fallback of the regionalized read path
            -- ('fillRegionalActivityWeights'), so serving a discriminated
            -- class here would hand an excluded flow (turbine water) the
            -- consuming activity's regional factor – and would regionalize
            -- a name-suffixed flow ("Water, lake, CH") by the consuming
            -- activity's location instead of the flow's own projected value.
            M.filterWithKey (\(casNo, medium, _) _ -> not (S.member (casNo, medium) casDiscriminated)) $
                M.fromListWith
                    (M.unionWith (preferLargerBy teCF))
                    [ ((casNo, medium, sub), bridged)
                    | (cf, mflow) <- mappings
                    , Just loc <- [mcfConsumerLocation cf]
                    , let bridged = maybe M.empty (const (M.singleton (Location loc) (entryOf cf mflow))) (mfilter (servedByCasBridge . resStrategy) mflow)
                    , Just casNo <- [SR.validCas (mcfCAS cf)]
                    , Just (medium, sub) <- [cfMediumSub cmap cf]
                    ]
        , mtRegionalizedCF =
            -- A CF reaches a flow only in a medium and at a subcompartment
            -- 'readsPlace' lets the flow read – otherwise a CF=0 set explicitly for a
            -- niche subcomp leaks onto flows in other subcomps via
            -- ByName/synonym fan-out and clobbers the factor the flow should
            -- read.
            M.map snd $
                M.fromListWith
                    preferRegional
                    [ ((bfId flow, Location loc), ((m, strategyPriority strategy, not (rawNameMatches cf mflow)), cfOf cf))
                    | (cf, mflow@(Just (Resolution flow strategy))) <- mappings
                    , Just m <- [readsLine placing strategy cf flow]
                    , Just loc <- [mcfConsumerLocation cf]
                    ]
        , mtStatedPlaceCF = M.empty
        , mtIfAbsent = ifAbsent
        , mtVocabulary = vocabulary
        , mtCompartmentMap = cmap
        , mtEnergyPrice = energyPriceOf cmap mappings
        , mtEnergyDensities = energyDensities
        , mtUnitConfig = unitConfig
        , mtResolution = M.empty -- filled alongside 'mtBroadcast'
        , mtJudged = S.empty -- filled alongside 'mtBroadcast'
        , mtSiblingLines = M.empty -- filled alongside 'mtBroadcast'
        , mtSynonyms = emptySynonymDB -- set per database, before 'fillBroadcastVector'
        , mtBroadcast = M.empty -- fill via 'fillBroadcastVector' to enable the fast path
        , mtRegionalActivityWeights = Nothing -- fill via 'fillRegionalActivityWeights' for regional fast path
        }
  where
    -- The Bool rode along only for 'preferBetter''s raw-name rank.
    dropRank = M.map fst

    -- (CAS, medium) keys the CAS bridge must not serve: two rows agreeing on
    -- (CAS, medium, subcompartment) but not on the factor value prove the
    -- method distinguishes flows by something the name-blind bridge cannot
    -- see – a name-suffixed region ("Water, lake, CH" against the region-less
    -- "Water" default) or a plain name distinction (fossil against non-fossil
    -- methane). Every such row votes whatever it resolved to: an unmatched
    -- "Water, lake, AT" row still proves the method regionalizes water.
    -- Two deliberate non-voters: consumer-located rows, whose variance the
    -- regional tables dispatch by the flow's own location, and rows at
    -- \*different* subcompartments, which the bridge keys apart and reads
    -- through 'writtenReadings'. The rule behind both:
    -- a value votes exactly when the method can serve it with no location
    -- attached. So located rows abstain only as such – against a database
    -- that writes its regions into flow names,
    -- 'projectRegionalFlows' has already materialized them into
    -- region-less copies upstream, and in water and resources those copies
    -- do vote: the flows the bridges would serve may name no place at all
    -- (turbine water), so both CAS bridges must refuse instead. An emission's copy does not: an
    -- unsuffixed air flow is already read at its activity's place, so its
    -- copy proves no distinction by name, and its vote would take the
    -- bridged factor away from every flow that names no region. Values compare without
    -- their unit: the read path unit-converts the bridged CF anyway, and
    -- pattern-expanded rows carry each flow's own unit, which is flow
    -- diversity, not authored discrimination.
    casDiscriminated =
        S.fromList
            [ (casNo, med)
            | ((casNo, med, _), vals) <- M.toList casValuesBySub
            , S.size vals > 1
            ]
    casValuesBySub =
        M.fromListWith
            S.union
            [ ((casNo, medium, Subcompartment subClass), S.singleton (mcfValue cf))
            | (cf, mflow) <- mappings
            , Just casNo <- [SR.validCas (mcfCAS cf)]
            , Nothing <- [mcfConsumerLocation cf]
            , Just (medium, Subcompartment normSub) <- [cfMediumSub cmap cf]
            , not (isEmissionCopy medium cf mflow)
            , let subClass = normSub
            ]
    -- A copy 'projectRegionalFlows' made for an emission: the line names no
    -- region, the flow it serves does.
    isEmissionCopy medium cf (Just (Resolution flow BySynonym)) =
        medium `notElem` [NaturalResource, Water]
            && isNothing (snd (extractLocationSuffix (mcfFlowName cf)))
            && isJust (snd (extractLocationSuffix (bfName flow)))
    isEmissionCopy _ _ _ = False

    -- Two rows colliding on one CAS key agree on their value unless
    -- 'casDiscriminated' has already dropped the key; what is left to choose
    -- between is a unit, and the larger magnitude is kept so an overstated
    -- factor surfaces in validation where an understated one would not.
    preferLargerBy :: (a -> CF) -> a -> a -> a
    preferLargerBy val a b
        | abs (cfValue (val a)) >= abs (cfValue (val b)) = a
        | otherwise = b

    -- Only a line matched by CAS names no particular flow, so only it may be
    -- lent to every flow sharing the CAS.
    servedByCasBridge :: MatchStrategy -> Bool
    servedByCasBridge ByCAS = True
    servedByCasBridge ByUUID = False
    servedByCasBridge ByName = False
    servedByCasBridge ByPattern = False
    servedByCasBridge BySynonym = False
    servedByCasBridge ByProxy = False

    -- A line the bridge may serve outranks one it may not, at one place.
    servedOver :: (a -> a -> a) -> Maybe a -> Maybe a -> Maybe a
    servedOver pick (Just a) (Just b) = Just (pick a b)
    servedOver _ a b = a <|> b

    ifAbsent :: M.Map (Medium, Subcompartment) Subcompartment
    ifAbsent = ifAbsentInForce cmap vocabulary

    -- Rank colliding CFs for one name key: better match strategy first, then a
    -- CF whose own (raw) flow name equals the matched DB flow's name – when
    -- normalization collapses unit-suffixed homonyms ("Gas, natural/kg" and
    -- "Gas, natural/m3" both normalize to "gas, natural"), the row that matched
    -- verbatim carries the unit the flow is actually declared in; the other
    -- variant is dimensionally incompatible and would silently convert to 0.
    -- Only then the historical higher-value tie-break.
    preferBetter a@(ea, r1) b@(eb, r2)
        | p1 < p2 = a
        | p1 > p2 = b
        | r1 /= r2 = if r1 then a else b
        | cfValue (teCF ea) >= cfValue (teCF eb) = a
        | otherwise = b
      where
        p1 = entryPriority (teProvenance ea)
        p2 = entryPriority (teProvenance eb)

    rawNameMatches cf mflow = case mflow of
        Just (Resolution flow _) -> T.toLower (T.strip (mcfFlowName cf)) == T.toLower (T.strip (bfName flow))
        Nothing -> False

    -- Use matched flow's name only for name/synonym/proxy matches: those key
    -- the CF under the database flow it resolved to, not the method CF's own name.
    nameKey cf mflow = normalizeName $ case mflow of
        Just (Resolution flow ByName) -> bfName flow
        Just (Resolution flow ByPattern) -> bfName flow
        Just (Resolution flow BySynonym) -> bfName flow
        Just (Resolution flow ByProxy) -> bfName flow
        Just (Resolution _ ByUUID) -> mcfFlowName cf
        Just (Resolution _ ByCAS) -> mcfFlowName cf
        Nothing -> mcfFlowName cf

-- | A place the method states two values for, and the one scoring reads.
data ContestedFactor = ContestedFactor
    { cfoFlow :: !BiosphereFlow
    -- ^ The database flow the lines were matched to.
    , cfoLine :: !MethodCF
    -- ^ One of the lines, for its compartment.
    , cfoValues :: ![Double]
    -- ^ Every value stated there, ascending.
    , cfoKept :: !Double
    }

{- | The database flows that meet different values at one place of the method.

Two ways lead there: a method package that files two flows under one name and
one compartment (two identifiers in the source, one name once written out),
and two names of the method that synonyms lead to one database flow. Scoring
reads one value per flow, so the others are never read: said rather than
chosen in silence. The value given is the one 'lookupEntryForFlow' reads, the
path the score takes, and a place counts only when that value is one of its
own: a contest the flow reads past is not a choice this score made. Equal
values are not a contest.
-}
contestedFactors :: CompartmentMap -> UnitDB -> MethodTables -> [(MethodCF, Maybe Resolution)] -> [ContestedFactor]
contestedFactors cmap unitDB tables mappings =
    [ ContestedFactor flow cf (S.toAscList values) kept
    | ((fid, _), (flow, cf, values)) <- M.toList byPlace
    , S.size values > 1
    , Just (_, entry) <- [lookupEntryForFlow unitDB tables fid (Just flow)]
    , let kept = cfValue (teCF entry)
    , S.member kept values
    ]
  where
    byPlace :: M.Map (UUID, Maybe (Medium, Subcompartment)) (BiosphereFlow, MethodCF, S.Set Double)
    byPlace =
        M.fromListWith
            (\(flow, cf, new) (_, _, old) -> (flow, cf, S.union new old))
            [ ((bfId flow, cfMediumSub cmap cf), (flow, cf, S.singleton (mcfValue cf)))
            | (cf, Just (Resolution flow _)) <- mappings
            , Nothing <- [mcfConsumerLocation cf]
            ]

{- | How a flow quantity reached the basis its CF value is denominated in.
The score only needs the converted number; this says which route produced it,
so a surface can explain a factor instead of restating it.
-}
data UnitBridge
    = -- | Flow and CF share a unit, or one of the two declares none.
      UnitsIdentical
    | {- | The flow's unit is not in the unit configuration, so the quantity
      passes through unconverted – there is no base to normalize it to.
      -}
      UnitUnknown !Text
    | -- | Ordinary same-dimension conversion, flow unit → CF unit.
      UnitConverted !Text !Text
    | {- | The CF unit is a result expression (@"kg CO2 eq"@), so the factor is
      defined per the flow's canonical base unit and the quantity is scaled
      to that base.
      -}
      NormalizedToBase !Text
    | {- | Flow and CF sit on either side of a physical density, which bridges
      the two dimensions (see 'energyAwareConversion').
      -}
      EnergyBridged !EnergyDensity !DensityDirection
    deriving (Eq, Show)

-- | Which way a density was read: @qNative × E@ or @qTarget ÷ E@.
data DensityDirection = DensityForward | DensityInverse
    deriving (Eq, Show)

{- | Why a flow quantity could not be brought to its CF's basis. Refusing is
right – wrong-dimension data must not score – but the refusal is a fact worth
reporting, not a bare zero.
-}
data RefusalReason
    = {- | Flow unit and CF unit measure different dimensions, and no density
      bridges them.
      -}
      DimensionalMismatch !Text !Text
    | {- | The flow's dimension declares no canonical base unit, so a CF in a
      result expression has no basis to normalize to (a unit-config defect).
      -}
      NoCanonicalBase !Text
    | -- | A density applies but one leg of the bridge would not convert.
      EnergyBridgeRefused !EnergyDensity
    deriving (Eq, Show)

{- | What the read cascade decided for one flow, recorded when the broadcast
vector is filled so no surface has to re-derive it in bulk.
-}
data FlowCFTag = FlowCFTag
    { ftRung :: !RungId
    -- ^ The cascade rung that served this flow's factor.
    , ftRefusal :: !(Maybe RefusalReason)
    {- ^ Set when the factor exists but could not be converted onto the flow's
    basis, so the flow scores 0 while looking characterized.
    -}
    }
    deriving (Eq, Show)

-- | A flow quantity on its CF's basis, or the reason it could not get there.
data ConversionOutcome
    = Converted !Double !UnitBridge
    | Unconvertible !RefusalReason
    deriving (Eq, Show)

{- | The number scoring uses. A refusal contributes @0@ – the deliberate
"never score wrong-dimension data" rule – and the reason it was refused stays
in the 'ConversionOutcome' for the surfaces that report it.
-}
convertedQuantity :: ConversionOutcome -> Double
convertedQuantity (Converted q _) = q
convertedQuantity (Unconvertible _) = 0
{-# INLINE convertedQuantity #-}

{- | Convert the inventory @qty@ (in @flowUnit@) to the basis the CF value
expects, for characterization.

  * Units match, or the flow carries no unit → @qty@ unchanged.
  * Both units known to the 'UnitConfig' → ordinary same-dimension conversion,
    read onto the basis the CF is written per, so a factor in
    @"m3-world equivalents"@ is reached by a flow in litres
    ('convertOntoFactorBasis'); a dimensional mismatch (flow @m@, CF @kg@)
    hard-fails to @0@ rather than injecting wrong-dimension data into the score.
  * The CF unit is a result expression unknown to the 'UnitConfig' (e.g.
    @"kg CO2 eq"@ – the common ILCD/EF case, where 'mcfUnit' carries the impact
    unit, not the flow's reference unit) → the CF value is defined per the
    flow's canonical base unit, so we normalize @qty@ to that base unit
    ('normalizeToCanonical'). A flow already in its base unit (kg) is left as
    is; a flow in @g@/@mg@ is scaled to kg. Without this, grams would be
    characterized as if they were kilograms (a ×1000 / ×1e6 over-count). If the
    flow's dimension defines no canonical base (a 'UnitConfig' defect),
    'normalizeToCanonical' returns 'Nothing' and we hard-fail to @0@ – as in the
    dimensional-mismatch case – rather than silently scoring the un-normalized
    amount.
  * The flow unit itself is unknown → @qty@ unchanged (no base to normalize to).
-}
convertForCharacterization :: UnitConfig -> Text -> CFUnit -> Double -> Double
convertForCharacterization cfg flowUnit cfu = convertedQuantity . characterizationOutcome cfg flowUnit cfu
{-# INLINE convertForCharacterization #-}

-- | 'convertForCharacterization', saying how it converted or why it refused.
characterizationOutcome :: UnitConfig -> Text -> CFUnit -> Double -> ConversionOutcome
characterizationOutcome cfg flowUnit (CFUnit cfu) qty
    | flowUnit == cfu || T.null cfu || T.null flowUnit = Converted qty UnitsIdentical
    | not (isKnownUnit cfg flowUnit) = Converted qty (UnitUnknown flowUnit)
    | isKnownUnit cfg cfu =
        maybe
            (Unconvertible (DimensionalMismatch flowUnit cfu))
            (`Converted` UnitConverted flowUnit cfu)
            (convertOntoFactorBasis cfg flowUnit cfu qty)
    | otherwise =
        maybe
            (Unconvertible (NoCanonicalBase flowUnit))
            (\(base, q) -> Converted q (NormalizedToBase base))
            (normalizeToCanonical cfg flowUnit qty)

{- | Pre-compute the broadcast CF Map: each flow UUID covered by the method maps
to its effective CF (CF value × flow-unit→CF-unit conversion). Collapses the
UUID/exact/fallback cascade into a single Map and absorbs the unit conversion
so the scoring hot path becomes pure multiply-accumulate.

Walks every flow in @flowDB@ once. Flows with no CF match are not inserted
(sparse Map). Conversions route through 'flowToCFOutcome', so
dimensionally-incompatible flow/CF unit pairs land an effective CF of @0@
(matching the per-flow scoring path) rather than silently keeping the
unconverted quantity and contaminating the score.

The same walk fills 'mtResolution', so the rung that served each flow and any
conversion refusal survive the collapse into one 'Double' – at no extra pass,
because both answers come from the one cascade lookup this already does.
-}
fillBroadcastVector :: UnitConfig -> UnitDB -> BioFlowDB -> MethodTables -> MethodTables
fillBroadcastVector unitConfig unitDB flowDB tables =
    tables
        { mtBroadcast = M.map fst resolved
        , mtResolution = M.map snd resolved
        , mtJudged = M.keysSet flowDB
        , mtSiblingLines = M.mapMaybe (siblingLines unitConfig unitDB tables) (M.difference flowDB resolved)
        }
  where
    resolved = M.mapMaybeWithKey buildEntry flowDB
    buildEntry fid flow = do
        (rung, entry) <- lookupCascadeEntry unitDB tables flowDB fid
        let CF cfVal cfu = teCF entry
            outcome = flowToCFOutcome unitConfig unitDB (mtEnergyDensities tables) (Just flow) cfu 1.0
        pure (convertedQuantity outcome * cfVal, FlowCFTag rung (refusalOf outcome))
    refusalOf (Converted _ _) = Nothing
    refusalOf (Unconvertible reason) = Just reason

{- | Matched CFs the flow's own unit cannot be converted to, although the
factor itself is nonzero: a dimensional mismatch, a missing canonical base, or
a failed energy bridge. The refusal itself is right – wrong-dimension data
must not score – but left unreported it is indistinguishable from an
uncharacterized flow, and the method silently undercounts. Callers surface
these once per (db, method) at build time, with the reason.

Covers both read paths: the broadcast vector (read straight off
'mtResolution', which recorded each refusal as it happened) and the
regionalized CF table (one representative CF per flow – whether a conversion
is refused depends on the units, not on the per-location value). The
name-blind regional CAS bridge is not scanned: it has no fixed flow to
convert against until scoring. One entry per flow.
-}
zeroedMatchedCFs :: UnitConfig -> UnitDB -> BioFlowDB -> MethodTables -> [(BiosphereFlow, CF, RefusalReason)]
zeroedMatchedCFs unitConfig unitDB flowDB tables =
    M.elems (M.union broadcastZeroed regionalZeroed)
  where
    broadcastZeroed =
        M.fromList
            [ (fid, (flow, teCF entry, reason))
            | (fid, tag) <- M.toList (mtResolution tables)
            , Just reason <- [ftRefusal tag]
            , Just flow <- [M.lookup fid flowDB]
            , Just (_, entry) <- [lookupCascadeEntry unitDB tables flowDB fid]
            , cfValue (teCF entry) /= 0
            ]
    regionalZeroed =
        M.fromList
            [ (fid, (flow, cf, reason))
            | (fid, cf) <- M.toList regionalRep
            , Just flow <- [M.lookup fid flowDB]
            , Unconvertible reason <-
                [flowToCFOutcome unitConfig unitDB (mtEnergyDensities tables) (Just flow) (cfUnit cf) 1.0]
            ]
    regionalRep =
        M.fromList
            [ (fid, cf)
            | ((fid, _), cf) <- M.toList (mtRegionalizedCF tables) <> M.toList (mtStatedPlaceCF tables)
            , cfValue cf /= 0
            ]

{- | A place, then the wider places its factor may be read at, nearest first:
the hierarchy's parents of the place, or, for a code the hierarchy does not
hold, its part before the hyphen and that part's parents (@"ES-CN"@ reads
@"ES"@). The regionalized grid and the projection of a place written in a
flow's name walk this one chain, so a flow is read at the same factor whether
its place comes from its line or from its name.
-}
placeChain :: M.Map Location [Location] -> Location -> [Location]
placeChain hier place@(Location code) = place : M.findWithDefault viaHyphen place hier
  where
    viaHyphen :: [Location]
    viaHyphen = foldMap (\parent -> Location parent : M.findWithDefault [] (Location parent) hier) (dashParent code)

{- | The factor written at the first place of a chain that has one. Allocates
no list cells, unlike @firstJust [.. | p <- chain]@.
-}
nearestPlaced :: (Location -> Maybe CF) -> [Location] -> Maybe CF
nearestPlaced _ [] = Nothing
nearestPlaced factorAt (p : ps) = case factorAt p of
    Just cf -> Just cf
    Nothing -> nearestPlaced factorAt ps

{- | Precompute per-activity-column contributions for a regionalized method.

This is the regionalized analogue of 'fillBroadcastVector': it walks the
'Database' biosphere triples ONCE and stores, per matrix column @a@,

  @w[a] = Σ_f B[f,a] · CF(f, loc(a)) · unit-conversion(f)@

So any later regionalized score reduces to @w · s_k@ – one dot product per
pid instead of one biosphere-triple walk per pid. For agribalyse this
trades 632 walks of ~50K triples for 632 dot products over 21K activities.

CF lookups follow the same hierarchical fallback as 'resolveRegionalCF'
(exact → parents → universal broadcast). When a regionalized flow has no CF
for that activity's location even after walking parents, the activity is
marked tainted ('rawTainted[a] = 1') and the missing @(flow, location)@
pair is accumulated in 'rawMissingPairs' for deduplicated warning emission
by the caller – instead of one warning per pid × per method × per missing CF
under the old per-call path.

Score-time semantics: 'computeRegionalizedLCIAScore' returns a partial
score that under-counts tainted activities (matching the broadcast path's
silent-omission behaviour for non-regio flows, and SimaPro). The coverage
gap is surfaced once via 'rawMissingPairs' + the build-time WARN, not by
'Left'-ing the whole method – that contract used to be strict but masked
every other column's valid contribution as soon as one (flow, location)
pair was uncovered.

No-op when no factor depends on where a flow occurs ('placedFactors') – non-regionalized methods
keep 'mtRegionalActivityWeights = Nothing' so the broadcast fast path stays
the right answer.
-}
fillRegionalActivityWeights ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    Database ->
    M.Map Location [Location] ->
    MethodTables ->
    MethodTables
fillRegionalActivityWeights unitCfg unitDB flowDB db hier tables
    | not (placedFactors tables) = tables
    | otherwise = tables{mtRegionalActivityWeights = Just (weigh db factors)}
  where
    nCols = fromIntegral (dbActivityCount db) :: Int
    bioFlows = V.map brFlow (dbBiosphereOrder db)

    -- Flow-row-indexed view of the located factors. For each biosphere flow row index
    -- @r@, @regionalByRow V.! r@ is @Just locMap@ when that flow has any
    -- regionalized CF, @Nothing@ otherwise. Most biosphere flows in a
    -- typical inventory are not regionalized, so the hot loop's outer test
    -- becomes a single 'V.!' + Nothing match instead of two
    -- @M.lookup (UUID, Text)@ walks (exact + parents) against the big shared
    -- @(UUID, Text)@-keyed map. Subsumes the old
    -- @regionalizedFlows :: Set UUID@ check – @Just _@ here is the
    -- "this flow is regionalized" signal needed at the taint branch.
    regionalByRow :: V.Vector (Maybe (M.Map Location CF))
    regionalByRow = V.map (\fid -> maybe (factorsOf fid (mtRegionalizedCF tables)) (locatedFactors tables) (M.lookup fid flowDB)) bioFlows

    colLoc :: V.Vector Location
    colLoc = columnLocations db

    -- The locations the columns actually name, numbered. A database names a
    -- few hundred at most, which is what keeps the grid below small.
    locationSlot :: M.Map Location Int
    locationSlot = M.fromList (zip (Set.toAscList (Set.fromList (V.toList colLoc))) [0 ..])

    nLocs :: Int
    nLocs = M.size locationSlot

    -- Total: every location in 'colLoc' was numbered just above.
    columnLocation :: U.Vector Int
    columnLocation = U.generate nCols (\c -> M.findWithDefault 0 (colLoc V.! c) locationSlot)

    -- Cached locally so the hot loop reads from one stable pointer per field.
    broadcast = mtBroadcast tables

    nRows :: Int
    nRows = V.length bioFlows

    -- The universal factor per unit of flow, as 'mtBroadcast' already holds it
    -- (unit conversion pre-multiplied at 'fillBroadcastVector' time). Zero
    -- where the method says nothing about a flow, which is what adding nothing
    -- came to.
    universal :: U.Vector Double
    universal = U.generate nRows (\r -> M.findWithDefault 0 (bioFlows V.! r) broadcast)

    -- A delayed long-term emission, which 'ExcludeLongTerm' drops. Read per
    -- biosphere row once rather than per triple, like everything else here.
    longTermRow :: U.Vector Bool
    longTermRow = U.generate nRows (\r -> isLongTermFlow flowDB (bioFlows V.! r))

    -- For each row whose line states its place, the factors its flow's name
    -- carries at places ('mtStatedPlaceCF'); for any other row, none.
    statedByRow :: V.Vector (Maybe (M.Map Location CF))
    statedByRow = V.zipWith (\row place -> place >> factorsOf (brFlow row) (mtStatedPlaceCF tables)) (dbBiosphereOrder db) (statedRowPlaces db)

    regionalRows :: [Int]
    regionalRows = [r | r <- [0 .. nRows - 1], isJust (regionalByRow V.! r) || isJust (statedByRow V.! r)]

    regionalRowSlot :: U.Vector Int
    regionalRowSlot = U.replicate nRows (-1) U.// zip regionalRows [0 ..]

    -- One grid row per regionalized flow, one cell per location: the factor
    -- that flow meets there, per unit of it, or a gap.
    grid :: U.Vector (Double, Bool)
    grid = U.fromList [cellAt r loc | r <- regionalRows, loc <- M.keys locationSlot]

    -- A row with a place of its own (the one its line states, or the one its
    -- flow's name ends in) meets the factor of that place, whichever column
    -- it sits in; any other row, its column's.
    --
    -- Place by place up the chain, a factor written at a place before one named
    -- with it. A row with nothing found reads the universal factor; it is a gap
    -- only when its flow has located factors, since a factor named with a place
    -- never covered the places a line does not state.
    cellAt :: Int -> Location -> (Double, Bool)
    cellAt r column = case nearestPlaced (\p -> (located >>= M.lookup p) <|> (stated >>= M.lookup p)) (placeChain hier loc) of
        Just cf -> (perUnitOf r cf, False)
        Nothing -> case M.lookup (bioFlows V.! r) broadcast of
            Just preMultipliedCF -> (preMultipliedCF, False)
            -- The flow is regionalized but nothing covers this location,
            -- its parents and the universal factor included.
            Nothing -> (0, isJust located)
      where
        loc = maybe column Location (brPlace (dbBiosphereOrder db V.! r))
        located = regionalByRow V.! r
        stated = statedByRow V.! r

    perUnitOf :: Int -> CF -> Double
    perUnitOf r cf =
        convertAndMultiply
            unitCfg
            unitDB
            (mtEnergyDensities tables)
            (M.lookup (bioFlows V.! r) flowDB)
            cf
            1.0

    factors :: RegionalFactorTable
    factors =
        let (vals, gaps) = U.unzip grid
         in RegionalFactorTable
                { rftUniversal = universal
                , rftRegionalRow = regionalRowSlot
                , rftRegional = vals
                , rftGap = gaps
                , rftLocationCount = nLocs
                , rftColumnLocation = columnLocation
                , rftLongTerm = longTermRow
                }

{- | A database's matrix columns weighed with factors resolved for its flows and
locations: the biosphere triples walked once, the factors summed by column and
the deduplicated (flow, location) gaps collected as they are met. A gap is
recorded where a triple runs into one, not for every hole in the grid: a flow
nothing emits at that location is nobody's gap.
-}
weigh :: Database -> RegionalFactorTable -> RegionalActivityWeights
weigh db factors = runST $ do
    ws <- MU.replicate nCols (0 :: Double)
    wsShort <- MU.replicate nCols (0 :: Double)
    ts <- MU.replicate nCols (0 :: Word8)
    missRef <- newSTRef (Set.empty :: Set.Set (UUID, Location))
    U.forM_ bioTriples $ \(SparseTriple flowRow colIdx bioVal) -> do
        let !col = fromIntegral colIdx :: Int
            !row = fromIntegral flowRow :: Int
            !slot = U.unsafeIndex regionalRowSlot row
            !delayed = U.unsafeIndex longTermRow row
            add !v = do
                MU.unsafeModify ws (+ v) col
                unless delayed $ MU.unsafeModify wsShort (+ v) col
        if slot < 0
            then add (bioVal * U.unsafeIndex universal row)
            else do
                let !cell = slot * nLocs + U.unsafeIndex columnLocation col
                    !factor = U.unsafeIndex regionalFactor cell
                    !isGap = U.unsafeIndex gap cell
                if isGap
                    then do
                        MU.unsafeWrite ts col 1
                        let BioRow flow place = bioRows V.! row
                        modifySTRef' missRef (Set.insert (flow, maybe (colLoc V.! col) Location place))
                    else add (bioVal * factor)
    wsF <- U.unsafeFreeze ws
    wsShortF <- U.unsafeFreeze wsShort
    tsF <- U.unsafeFreeze ts
    miss <- readSTRef missRef
    pure
        RegionalActivityWeights
            { rawWeights = wsF
            , rawWeightsWithoutLongTerm = wsShortF
            , rawTainted = tsF
            , rawMissingPairs = Set.toAscList miss
            , rawFactors = factors
            , rawSummedOver = bioTriples
            }
  where
    nCols = fromIntegral (dbActivityCount db) :: Int
    bioRows = dbBiosphereOrder db
    bioTriples = dbBiosphereTriples db
    colLoc = columnLocations db
    -- Cached locally so the hot loop reads from one stable pointer per field.
    RegionalFactorTable
        { rftUniversal = universal
        , rftRegionalRow = regionalRowSlot
        , rftRegional = regionalFactor
        , rftGap = gap
        , rftLocationCount = nLocs
        , rftColumnLocation = columnLocation
        , rftLongTerm = longTermRow
        } = factors

{- | The weights summed again over this database's biosphere. The same database
at other parameter values has the same flows and columns, so the factors hold
and only the walk is redone.
-}
reweigh :: Database -> RegionalActivityWeights -> RegionalActivityWeights
reweigh db = weigh db . rawFactors

-- | Each matrix column's reference location, read once and indexed by column in the walk.
columnLocations :: Database -> V.Vector Location
columnLocations db =
    V.replicate nCols (Location T.empty)
        V.// [ (fromIntegral (actIdx V.! pid), Location (activityLocation (activities V.! pid)))
             | pid <- [0 .. V.length actIdx - 1]
             , let !col = fromIntegral (actIdx V.! pid) :: Int
             , col >= 0
             , col < nCols
             ]
  where
    nCols = fromIntegral (dbActivityCount db) :: Int
    actIdx = dbActivityIndex db
    activities = dbActivities db

{- | Score an inventory against precomputed 'MethodTables'.
Hot path: O(|inventory|) per call, no map construction.

Uses 'mtBroadcast' (single Map lookup, conversion pre-multiplied) when filled,
falling back to the legacy UUID→exact→fallback cascade with on-the-fly unit
conversion when 'mtBroadcast' is empty. Tests and back-compat callers that use
'buildMethodTables' directly hit the legacy path; the cached
'mapMethodToTablesCached' fills the broadcast and gets the fast path.
-}
computeLCIAScoreFromTables :: UnitConfig -> UnitDB -> BioFlowDB -> Inventory -> MethodTables -> LCIAOutcome
computeLCIAScoreFromTables unitConfig unitDB flowDB inventory tables =
    let !score = M.foldlWithKey' step 0 inventory
     in LCIAOutcome
            { loScore = score
            , loUncharacterized = []
            , loUnknownUuids = []
            }
  where
    useFast = not (M.null (mtBroadcast tables))

    step !s fid qty
        | qty == 0 = s
        | otherwise = maybe s (s +) (scoreFlow fid qty)

    scoreFlow fid qty
        | useFast = case M.lookup fid (mtBroadcast tables) of
            Just cf -> Just (qty * cf)
            -- Inventory may reference flows not in the broadcast (e.g. cross-DB
            -- merged flows beyond the original flowDB at build time): fall back
            -- to the cascade so we don't silently drop them.
            Nothing -> legacyScoreFlow fid qty
        | otherwise = legacyScoreFlow fid qty

    legacyScoreFlow fid qty = case lookupCascadeCF unitDB tables flowDB fid of
        Nothing -> Nothing
        Just cf -> Just (convertAndMultiply unitConfig unitDB (mtEnergyDensities tables) (M.lookup fid flowDB) cf qty)

{- | Back-compat wrapper: build tables on the fly, with no compartment map and
no energy densities. Prefer the cached path ('mapMethodToTablesCached' +
'computeLCIAScoreFromTables') in hot loops.
-}
computeLCIAScore :: UnitConfig -> UnitDB -> BioFlowDB -> Inventory -> [(MethodCF, Maybe Resolution)] -> LCIAOutcome
computeLCIAScore unitConfig unitDB flowDB inventory mappings =
    computeLCIAScoreFromTables unitConfig unitDB flowDB inventory (buildMethodTables mempty unitConfig M.empty mappings)

{- | Which of the two ways a database contributes to a regionalized score: its
precomputed per-column weights, or a flat walk over its own slice.

Cross-DB scoring passes per-DB tables in; a dependency whose flow mappings
caught none of this method's regional factors has an empty 'mtRegionalizedCF',
so 'fillRegionalActivityWeights' left 'mtRegionalActivityWeights' unfilled. Its
emissions are still this method's business, they just all go through the
broadcast tables, so it is read flat over its own slice rather than
contributing a zero that reads exactly like a database with nothing to say.

A 'Left' is the one genuine integrity error: a method regionalized here whose
weights were never precomputed. The score and the per-flow rows both come
through this, so neither can answer where the other refuses.
-}
regionalPathOf :: MethodTables -> Either Text (Maybe RegionalActivityWeights)
regionalPathOf tables = case mtRegionalActivityWeights tables of
    Just raw -> Right (Just raw)
    Nothing
        | not (placedFactors tables) -> Right Nothing
        | otherwise ->
            Left
                "Regionalized scoring requested but precomputed activity weights\
                \ are absent. Call 'fillRegionalActivityWeights' on the\
                \ MethodTables first (mapMethodToTablesCached does this\
                \ automatically)."

{- | The per-column sum a long-term policy asks for. 'ExcludeLongTerm' drops
the delayed emissions from an inventory, and the regionalized path reads
columns rather than an inventory, so it reads the sum they were left out of.
-}
weightsUnder :: LongTermMode -> RegionalActivityWeights -> U.Vector Double
weightsUnder IncludeLongTerm = rawWeights
weightsUnder ExcludeLongTerm = rawWeightsWithoutLongTerm

{- | The scaling vector and the weights it multiplies are built from the same
database, so a length mismatch is a stale cache or the wrong tables paired,
never a coverage gap. Refused rather than truncated: a shorter vector would
leave the last activities out of the score, and out of the rows, in silence.
-}
checkScalingLength :: RegionalActivityWeights -> Vector -> Either Text ()
checkScalingLength raw s
    | U.length s == U.length (rawWeights raw) = Right ()
    | otherwise =
        Left $
            "Regionalized scoring: scaling/weights length mismatch ("
                <> T.pack (show (U.length s))
                <> " vs "
                <> T.pack (show (U.length (rawWeights raw)))
                <> "). Activity index and precomputed weights are built from the same database – this means the cache is stale or the wrong tables were paired."

{- | Streaming regionalized LCIA score over the biosphere matrix.

@score = Σ_{(f, a)} B[f, a] · s[a] · C[f, loc(a)]@

Where @C[f, l]@ is resolved by hierarchical fallback:

  1. Exact regional cell @(f, l)@ in 'mtRegionalizedCF'.
  2. Cell at any parent region of @l@ (walked via the location hierarchy).
  3. Universal broadcast: the same lookup that 'computeLCIAScoreFromTables' uses
     ('mtUuidCF' / 'mtExactCF').
  4. If none of the above and @f@ is regionalized in this method (i.e. the
     regional table mentions @f@ for some other location), fail with a 'Left'
     surfacing the gap – silent zero would under-count.
  5. If @f@ is not covered at all by the method, contribute 0.

The hierarchy is the same one used by 'Database.CrossLinking.isSubregionOf':
@Map ChildLocation [ParentLocation]@ from broader to broadest.

This path is selected by 'Service' when 'placedFactors' holds;
non-regionalized methods continue to use 'computeLCIAScoreFromTables'.
-}
computeRegionalizedLCIAScore ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    -- | What to do with the delayed long-term emissions
    LongTermMode ->
    Database ->
    -- | Scaling vector @s@ from 'Matrix.computeScalingVector'
    Vector ->
    -- | Location hierarchy: child → ordered list of parents
    M.Map Location [Location] ->
    MethodTables ->
    Either Text Double
computeRegionalizedLCIAScore unitConfig unitDB flowDB ltMode db scalingVec _hier tables =
    case regionalPathOf tables of
        Left err -> Left err
        Right (Just raw) -> scoreFromPrecomputed raw scalingVec
        -- Unlike the fast path this walks the DB's biosphere triples once per
        -- score call; precompute it the way 'fillRegionalActivityWeights' does
        -- if a batch ever makes it hot.
        Right Nothing ->
            Right
                ( loScore
                    ( computeLCIAScoreFromTables
                        unitConfig
                        unitDB
                        flowDB
                        (applyLongTermMode flowDB ltMode (applyBiosphereMatrix db scalingVec))
                        tables
                    )
                )
  where
    -- Fast path: one dot product over precomputed per-column weights.
    -- A tainted column is not a zero one: 'fillRegionalActivityWeights'
    -- leaves out the triples it found no factor for and keeps the others, so
    -- the column still carries what could be characterized, and the score
    -- under-counts it the way the broadcast path under-counts a flow no CF
    -- reaches. Summing them yields that partial score. The coverage gap is
    -- surfaced once at table-build time via 'rawMissingPairs' + the WARN
    -- in 'Database.Manager' – not by collapsing the whole method to a
    -- 'Left', which forced every category with even one uncovered
    -- (flow, location) pair to 0 µPt and masked the partial score.
    -- Matches SimaPro behaviour.
    --
    -- 'Left' is reserved here for genuine integrity errors (length mismatch
    -- below; "weights absent" in the outer 'case'), not coverage gaps.
    scoreFromPrecomputed :: RegionalActivityWeights -> Vector -> Either Text Double
    scoreFromPrecomputed raw s = do
        checkScalingLength raw s
        let !weights = weightsUnder ltMode raw
            !n = U.length weights
            go !i !acc
                | i >= n = acc
                | otherwise =
                    let !sv = U.unsafeIndex s i
                     in if sv == 0
                            then go (i + 1) acc
                            else go (i + 1) (acc + sv * U.unsafeIndex weights i)
        Right (go 0 0)

{- | One database a cross-database solve reached, at the scaling the solve found
for it, with the tables a method or a set of methods was read into against it.
-}
data Participant t = Participant
    { partName :: !Text
    -- ^ the name the database is loaded under
    , partDatabase :: Database
    -- ^ left lazy: a method scored flat from the merged inventory never opens it
    , partScaling :: !Vector
    -- ^ indexed by the activities of 'partDatabase'
    , partTables :: !t
    }

{- | Cross-DB regionalized LCIA score.

For each participating database @d@ (root + each dep DB reached at request
time), call 'computeRegionalizedLCIAScore' against THAT DB's scaling
vector and MethodTables, then sum the per-DB scores. Equivalent to one
dot product over the concatenated activity space
@[s_root, s_dep1, …] · [w_root, w_dep1, …]@ – just computed per-DB so
each side keeps its own activity index, hierarchy walks and tainted-column
diagnostics local.

Closes the gap where dep-DB biosphere emissions are present in the merged
inventory but invisible to the regional dot product (which was previously
keyed on the root DB's activity columns alone).

Coverage gaps no longer show up here: 'computeRegionalizedLCIAScore'
returns 'Right' with tainted columns contributing 0, so an incomplete-
coverage DB just contributes its partial score to the sum. The build-time
WARN + 'rawMissingPairs' per @(db, method)@ is the single source of truth
for what's missing – score time stays quiet.

A per-DB 'Left' is a genuine integrity error (scaling/weights length
mismatch, weights absent on a regionalized method – never a coverage gap)
and fails the whole sum: dropping that DB to a 0 contribution would return
a silently undercounted total the consumer cannot tell from a real score.
The concatenated per-DB error messages are surfaced so the caller can act
on them.
-}
sumRegionalizedLCIAScoreCrossDB ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    -- | What to do with the delayed long-term emissions
    LongTermMode ->
    M.Map Location [Location] ->
    {- | One per database participating in the cross-DB solve (root + dep DBs
    in the same order returned by 'SharedSolver.csScalings').
    -}
    [Participant MethodTables] ->
    Either Text Double
sumRegionalizedLCIAScoreCrossDB unitCfg unitDB flowDB ltMode hier participants =
    let results = [computeRegionalizedLCIAScore unitCfg unitDB flowDB ltMode db sv hier t | Participant _ db sv t <- participants]
     in case lefts results of
            [] -> Right (sum (rights results))
            es -> Left (T.intercalate "; " es)

{- | What one flow brought to a regionalized score, and how much of that flow
the inventory holds.

Kept together because the factor a surface shows for the row is the ratio of
the two: a flow emitted in thirty countries has thirty factors, and the one
number that stays true of the row is the one the score actually applied.
-}
data FlowShare = FlowShare
    { fsContribution :: !Double
    , fsQuantity :: !Double
    }

-- | Two databases can emit the same flow; their shares add.
addShares :: FlowShare -> FlowShare -> FlowShare
addShares a b = FlowShare (fsContribution a + fsContribution b) (fsQuantity a + fsQuantity b)

{- | Per-flow contributions to a regionalized score, cross-database.

The score is @Σ_a s[a] · w[a]@ over activity columns; these are the same
per-triple products @s[a] · B[f,a] · CF(f, loc(a))@ summed by flow instead,
so the rows add up to the score rather than to some other number computed
another way. 'Method.Mapping.inventoryContributions' cannot do this: it reads
a total inventory that has forgotten where each kilogram was emitted, and
resolves one factor per flow UUID.

Takes the same participants as 'sumRegionalizedLCIAScoreCrossDB',
including its flat fallback for a dependency whose flow mappings caught none
of this method's regional factors, and returns what
'Method.Mapping.inventoryContributions' returns: the rows, and the non-zero
flow UUIDs with no record in the merged flow metadata, which the caller
surfaces.

The factor carried by a row is the effective one, the contribution over the
quantity, on the inventory's unit basis. A row whose quantity nets to zero,
which takes one flow emitted and avoided in two places with different factors,
carries a factor of zero: its contribution and its share stay exact, and there
is no number that could be multiplied by nothing to give them.
-}
regionalizedContributionsCrossDB ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    -- | What to do with the delayed long-term emissions
    LongTermMode ->
    -- | The databases of the solve, in the order 'SharedSolver.csScalings' returns them
    [Participant MethodTables] ->
    Either Text ([FlowContribution], [UUID])
regionalizedContributionsCrossDB unitCfg unitDB flowDB ltMode participants =
    case lefts perDb of
        [] ->
            let (shares, unknowns) = unzip (rights perDb)
                (rows, unknownRows) = sharesToContributions flowDB (M.unionsWith addShares shares)
             in Right (rows, concat unknowns <> unknownRows)
        es -> Left (T.intercalate "; " es)
  where
    perDb :: [Either Text (M.Map UUID FlowShare, [UUID])]
    perDb = [sharesOf db sv t | Participant _ db sv t <- participants]

    sharesOf :: Database -> Vector -> MethodTables -> Either Text (M.Map UUID FlowShare, [UUID])
    sharesOf db sv tables = case regionalPathOf tables of
        Left err -> Left err
        Right (Just raw) -> do
            checkScalingLength raw sv
            Right (regionalFlowShares ltMode db sv raw, [])
        -- A dependency the score reads flat is read flat here too, over that
        -- same slice: taken from the merged inventory its flows would be
        -- counted twice.
        Right Nothing -> Right (flatFlowShares db sv tables)

    flatFlowShares :: Database -> Vector -> MethodTables -> (M.Map UUID FlowShare, [UUID])
    flatFlowShares db sv tables =
        let inventory = applyLongTermMode flowDB ltMode (applyBiosphereMatrix db sv)
            (rows, unknowns) = inventoryContributions unitCfg unitDB flowDB inventory tables
         in ( M.fromListWith
                addShares
                [ (bfId f, FlowShare c (M.findWithDefault 0 (bfId f) inventory))
                | FlowContribution{fcFlow = f, fcContribution = c} <- rows
                ]
            , unknowns
            )

{- | Sum one database's biosphere triples by flow, weighted by its scaling
vector, reading the factors the per-column weights were built from.

Gap triples are left out here exactly as they are there, so the two sums stay
the same numbers in a different order. The quantity counts every triple of the
row, gaps included: it is how much of the flow the inventory holds, not how
much of it the method could characterize.
-}
regionalFlowShares :: LongTermMode -> Database -> Vector -> RegionalActivityWeights -> M.Map UUID FlowShare
regionalFlowShares ltMode db scalingVec raw =
    M.fromListWith
        addShares
        [ (bioFlows V.! r, FlowShare c q)
        | r <- [0 .. V.length bioFlows - 1]
        , let !c = U.unsafeIndex contributions r
        , let !q = U.unsafeIndex quantities r
        , c /= 0
        ]
  where
    factors :: RegionalFactorTable
    factors = rawFactors raw

    -- The rows 'weightsUnder' left out of the column sum, left out here too:
    -- the two have to be the same products in a different order.
    dropped :: Int -> Bool
    dropped = case ltMode of
        IncludeLongTerm -> const False
        ExcludeLongTerm -> U.unsafeIndex (rftLongTerm factors)

    bioFlows :: V.Vector UUID
    bioFlows = V.map brFlow (dbBiosphereOrder db)

    nLocs :: Int
    nLocs = rftLocationCount factors

    nRows :: Int
    nRows = V.length bioFlows

    walk :: (U.Vector Double, U.Vector Double)
    walk = runST $ do
        cs <- MU.replicate nRows (0 :: Double)
        qs <- MU.replicate nRows (0 :: Double)
        U.forM_ (dbBiosphereTriples db) $ \(SparseTriple flowRow colIdx bioVal) -> do
            let !col = fromIntegral colIdx :: Int
                !row = fromIntegral flowRow :: Int
            when (col < U.length scalingVec && row < nRows && not (dropped row)) $ do
                let !sv = U.unsafeIndex scalingVec col
                when (sv /= 0) $ do
                    let !qty = bioVal * sv
                        !slot = U.unsafeIndex (rftRegionalRow factors) row
                    MU.unsafeModify qs (+ qty) row
                    if slot < 0
                        then MU.unsafeModify cs (+ qty * U.unsafeIndex (rftUniversal factors) row) row
                        else do
                            let !cell = slot * nLocs + U.unsafeIndex (rftColumnLocation factors) col
                            unless (U.unsafeIndex (rftGap factors) cell) $
                                MU.unsafeModify cs (+ qty * U.unsafeIndex (rftRegional factors) cell) row
        (,) <$> U.unsafeFreeze cs <*> U.unsafeFreeze qs

    contributions :: U.Vector Double
    contributions = fst walk

    quantities :: U.Vector Double
    quantities = snd walk

{- | One database's contribution to a score, by the process that made it.

The score is @Σ_a s[a] · w[a]@ over this database's activity columns, and a
column is one process: the term of that sum /is/ what the process contributed,
so there is nothing to walk. A database whose mappings caught none of this
method's located factors is read flat over its own slice instead, the way the
score reads it, by the walk that resolves one factor per flow.

Returns the local process ids of this database; a caller reaching several has to
keep them apart, because the same id in two databases is two processes.
-}
regionalizedProcessContributions ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    -- | What to do with the delayed long-term emissions
    LongTermMode ->
    Database ->
    -- | Scaling vector @s@ for this database
    Vector ->
    MethodTables ->
    Either Text (M.Map ProcessId Double)
regionalizedProcessContributions unitCfg unitDB flowDB ltMode db scalingVec tables =
    case regionalPathOf tables of
        Left err -> Left err
        Right (Just raw) -> do
            checkScalingLength raw scalingVec
            Right (columnTerms raw)
        Right Nothing ->
            Right (processContributionsFromTables unitCfg unitDB flowDB ltMode db scalingVec tables)
  where
    -- One term of the dot product per process, the zero ones left out: a
    -- process that contributed nothing is not a row anybody wants. The flat
    -- branch above keeps them, which no caller can tell apart: a zero sorts
    -- last under |contribution| and no limit reaches it.
    columnTerms :: RegionalActivityWeights -> M.Map ProcessId Double
    columnTerms raw =
        let weights = weightsUnder ltMode raw
            actIdx = dbActivityIndex db
         in M.fromList
                [ (fromIntegral pid, term)
                | pid <- [0 .. V.length actIdx - 1]
                , let !col = fromIntegral (actIdx V.! pid) :: Int
                , col >= 0
                , col < U.length weights
                , let !term = U.unsafeIndex scalingVec col * U.unsafeIndex weights col
                , term /= 0
                ]

{- | Turn per-flow shares into the rows a surface publishes, and the flow UUIDs
the merged metadata has no record of. Same contract as
'Method.Mapping.inventoryContributions', which is what the flat path returns.
-}
sharesToContributions :: BioFlowDB -> M.Map UUID FlowShare -> ([FlowContribution], [UUID])
sharesToContributions flowDB = M.foldlWithKey' step ([], [])
  where
    step :: ([FlowContribution], [UUID]) -> UUID -> FlowShare -> ([FlowContribution], [UUID])
    step (rows, unknowns) fid share = case M.lookup fid flowDB of
        Nothing -> (rows, fid : unknowns)
        Just flow -> (FlowContribution flow (effectiveFactor share) (fsContribution share) : rows, unknowns)

    effectiveFactor :: FlowShare -> Double
    effectiveFactor share
        | fsQuantity share == 0 = 0
        | otherwise = fsContribution share / fsQuantity share

{- | Cascade CF lookup: UUID → exact (name, medium, subcomp) → fallback (name, medium).
The same logic is baked into 'mtBroadcast' once unit conversion is available;
this helper is the source of truth for the legacy / cross-DB / regionalized
fallback paths that don't go through the broadcast.

Both the CF table keys (built by 'buildMethodTables') and the inventory flow
compartments are normalized through @tables.'mtCompartmentMap'@ so each side
converges on the same canonical form – a compartments.csv rule like
@"Emissions to air,,,air,,"@ then bridges BAFU-style prefixed compartments
against ILCD-style bare media without requiring an explicit (medium, sub)
pair for every combination.
-}

-- | One rung of the read-time cascade, in the order 'cascadeTrail' tries them.
data RungId
    = RungUuid
    | RungUnitVariant
    | RungExactName
    | RungMediumDefault
    | RungIfAbsent
    | RungResourceUnspecified
    | RungCasBridge
    | RungRegionBase
    | RungEnergyResource
    | RungOreGradeBase
    deriving (Eq, Show, Enum, Bounded)

-- | One rung's verdict about one flow.
data RungOutcome
    = RungHit !TableEntry
    | -- | The rung's table holds nothing for this flow.
      RungMiss
    | {- | The rung's precondition on the flow itself fails (not a long-term
      emission, no CAS, no region or density suffix, not an ore-grade
      resource, no unit-suffixed rows in the method): nothing is looked up.
      -}
      RungNotApplicable
    | {- | Several candidates disagree and the rung refuses to pick one by Map
      order (the method's energy lines naming no single price) – the "never
      guess" rule.
      -}
      RungAmbiguous
    | -- | The rung would lend the flow another flow's factor, and may not ('LoanDeclined').
      RungDeclined !LoanDeclined
    deriving (Eq, Show)

-- | Why a rung that found another flow's factor did not lend it.
data LoanDeclined
    = {- | The flow is region-suffixed and the method's collection writes its
      own name, region included, in some category: where a category writes
      nothing for it, it counts nothing.
      -}
      WrittenByCollection
    | -- | The flow is one its category's package defines ('definedByPackage', 'lendsToPackageFlow').
      DefinedByPackage
    | -- | The line bears the flow's CAS number for another substance ('oneSubstance').
      AnotherSubstance
    deriving (Eq, Ord, Show)

{- | Every rung's verdict for one flow, in cascade order. Lazy in each
outcome: 'lookupCascadeEntry' forces outcomes only until the first hit – the
same work as the previous '<|>' chain – while an explanation may force the
whole trail.

Rung order, and why: a unit-suffixed flow first tries the method row declared
in its own unit ('mtUnitVariantCF') – the collapsed-name tables below crown
one winner per base name, which for a sibling unit variant is dimensionally
wrong and zeroes on conversion; a right-unit factor beats a wrong-unit one. A
flow named without a unit tries the row of its unit's dimension there only
when that crowned row is in a unit it cannot convert from.
Then the flow's name at each place 'subReadings' lets it read, one rung per
place: its own subcompartment, the line written for the whole medium, the one
an @if_absent@ row sends it to, a resource's @unspecified@ line. UUID/name
misses then fall back to the flow's own CAS, read at the three places an author
wrote ('writtenReadings'), so every flow sharing a CAS in a compartment is
characterized, not just the one a CF resolved to at build time. The parametric
rungs (region-stripped base name, energy content, ore grade) come last: they
only fire when every direct lookup misses.
-}
cascadeTrail :: UnitDB -> MethodTables -> BioFlowDB -> UUID -> [(RungId, RungOutcome)]
cascadeTrail unitDB tables flowDB fid =
    (RungUuid, plain (M.lookup fid (mtUuidCF tables)))
        : maybe [] (map (fmap ownLinesOnly) . namedRungs) (M.lookup fid flowDB)
  where
    plain = maybe RungMiss RungHit

    -- 'mtUuidCF' holds a flow's own lines only; a later rung reaches a flow
    -- its package defines with another flow's line, unless an author wrote
    -- that line for it (a proxy edge, a wildcard).
    ownLinesOnly :: RungOutcome -> RungOutcome
    ownLinesOnly (RungHit entry)
        | definedByPackage (mtVocabulary tables) fid && not (any writtenForTheFlow (bpStrategy (teProvenance entry))) = RungDeclined DefinedByPackage
        | otherwise = RungHit entry
    ownLinesOnly RungMiss = RungMiss
    ownLinesOnly RungNotApplicable = RungNotApplicable
    ownLinesOnly RungAmbiguous = RungAmbiguous
    ownLinesOnly (RungDeclined why) = RungDeclined why

    namedRungs flow =
        [ (RungUnitVariant, unitVariantOutcome)
        , (RungExactName, plain (nameAt ownSub))
        , (RungMediumDefault, plain (nameAt mediumWide))
        , (RungIfAbsent, maybe RungNotApplicable (plain . nameAt) redirected)
        , (RungResourceUnspecified, maybe RungNotApplicable (plain . ownLineAt) resourceUnspecified)
        , (RungCasBridge, casOutcome)
        , (RungRegionBase, regionOutcome)
        , (RungEnergyResource, energyOutcome)
        , (RungOreGradeBase, oreGradeOutcome)
        ]
      where
        name = SR.NormName (normalizeName (bfName flow))
        (baseMed, ownSub) = flowMediumSub (mtCompartmentMap tables) flow
        readings = subReadings (mtIfAbsent tables) baseMed ownSub
        redirected = listToMaybe [sub | (SubIfAbsent, sub) <- readings]
        resourceUnspecified = listToMaybe [sub | (SubResourceUnspecified, sub) <- readings]

        -- No factor is filed without a medium, so a flow no medium places reads none.
        at :: (Ord k) => k -> Subcompartment -> M.Map (k, Medium, Subcompartment) v -> Maybe v
        at key sub table = baseMed >>= \medium -> M.lookup (key, medium, sub) table

        nameAt sub = at name sub (mtExactCF tables)

        -- A proxy line keys under the flow's name but lends another's factor.
        ownLineAt sub = mfilter (not . lendsAnotherName . bpStrategy . teProvenance) (nameAt sub)

        -- The first of these places that the table answers.
        firstAt :: [(SubReading, Subcompartment)] -> (Subcompartment -> Maybe a) -> Maybe a
        firstAt places look = asum [look sub | (_, sub) <- places]

        -- Another name's factor is read only where an author wrote it.
        firstWritten :: (Subcompartment -> Maybe a) -> Maybe a
        firstWritten = firstAt (writtenReadings (mtIfAbsent tables) baseMed ownSub)

        -- 'mtUnitVariantCF' is empty for every method whose factor lines
        -- carry no unit suffix – the common case – and 'M.lookup' is strict
        -- in its key, so an unguarded lookup would make every flow pay a
        -- second full name normalization on the warmup-hot path for a table
        -- that cannot answer.
        unitVariantOutcome
            | M.null (mtUnitVariantCF tables) = RungNotApplicable
            | kname /= name = plain (variantAt kname)
            | otherwise = inOwnUnit
          where
            kname = SR.NormName (normalizeNameKeepUnit (bfName flow))

        variantAt :: SR.NormName -> Maybe TableEntry
        variantAt key = firstAt readings (\sub -> at key sub (mtUnitVariantCF tables))

        -- A flow whose name carries no unit ("Gas, natural, in ground", in m3)
        -- reads the per-unit line its own unit converts to ("Gas, natural/m3")
        -- – but only when the line its name collapses to is one scoring
        -- cannot convert it to ("Gas, natural/kg"), so a line that serves it
        -- today keeps serving it. Two such lines giving the flow different
        -- factors resolve nothing.
        inOwnUnit :: RungOutcome
        inOwnUnit
            | maybe False (isJust . perFlowUnit) (firstAt readings nameAt) = RungMiss
            | otherwise = case [(e, f) | suffix <- unitSuffixes, Just e <- [variantAt (SR.NormName (base <> suffix))], Just f <- [perFlowUnit e]] of
                [] -> RungMiss
                (e, f) : rest
                    | all ((== f) . snd) rest -> RungHit e
                    | otherwise -> RungAmbiguous
          where
            SR.NormName base = name
            -- The line's factor per unit of the flow, the conversion scoring makes.
            perFlowUnit :: TableEntry -> Maybe Double
            perFlowUnit e = case flowToCFOutcome (mtUnitConfig tables) unitDB (mtEnergyDensities tables) (Just flow) (cfUnit (teCF e)) 1 of
                Converted q _ -> Just (q * cfValue (teCF e))
                Unconvertible _ -> Nothing

        casOutcome = case SR.validCas (bfCAS flow) of
            Nothing -> RungNotApplicable
            Just casNo -> case join (firstWritten (\sub -> at casNo sub (mtCasCF tables))) of
                Just entry | not (ofItsSubstance tables flow entry) -> RungDeclined AnotherSubstance
                Nothing | isJust (locatedUnderNumber tables flow), isNothing (locatedFactors tables flow) -> RungDeclined AnotherSubstance
                found -> lend found

        -- A method collection that writes "Water, river, RER" in one category
        -- and only "Water, river" in another has said the regional flow counts
        -- in the first and not in the second. Lending it the base substance's
        -- line, or a line sharing its CAS number, would count it where its
        -- author chose not to.
        namedByCollection = any (\medium -> writesRegionalName (mtVocabulary tables) medium (bfName flow)) baseMed

        ownRegion = extractLocationSuffix (bfName flow)

        lend = lendOutcome . maybe RungMiss RungHit

        lendOutcome :: RungOutcome -> RungOutcome
        lendOutcome (RungHit entry)
            | namedByCollection = RungDeclined WrittenByCollection
            | otherwise = RungHit entry
        lendOutcome RungMiss = RungMiss
        lendOutcome RungNotApplicable = RungNotApplicable
        lendOutcome RungAmbiguous = RungAmbiguous
        lendOutcome (RungDeclined why) = RungDeclined why

        -- A SimaPro region-suffixed flow ("Ammonia, FR") whose region the method
        -- doesn't tag falls back to the base substance's CF: an unregionalized CF
        -- for "Ammonia" applies to the emission wherever it occurs. Only fires
        -- after every direct lookup misses, and only when the suffix is a real
        -- region code (extractLocationSuffix leaves "Methane, fossil" untouched),
        -- and never to a regional name its collection writes ('namedByCollection').
        -- The base substance is reached by its name, else by a synonym of it: a
        -- withdrawal left without a factor for want of one, beside a release
        -- that has its own, turns a water balance negative.
        --
        -- The borrowed CF keeps the base substance's *unit*, which may differ in
        -- dimension from the flow's. 'lookupEnergyDensity' therefore strips the
        -- suffix with this same 'extractLocationSuffix' before looking a density
        -- up: whatever name lends the factor must also lend the density, or the
        -- flow holds a factor it cannot be converted to and scores 0.
        regionOutcome = case ownRegion of
            (base, Just _) -> lendOutcome (maybe (synonymCF base) RungHit (resourceCF (SR.NormName (normalizeName base))))
            (_, Nothing) -> RungNotApplicable

        -- The factor the synonyms of a name agree on. A wildcard or proxy line
        -- was written for the flow it reached, not for that flow's synonyms.
        synonymCF :: Text -> RungOutcome
        synonymCF base = case entries of
            [] -> RungMiss
            _ -> maybe RungAmbiguous RungHit (agreedValue entries)
          where
            entries :: [TableEntry]
            entries =
                [ entry
                | synonym <- synonymClass (viewFor side (mtSynonyms tables)) base
                , Just entry <- [resourceCF (SR.NormName (normalizeName synonym))]
                , not (any writtenForTheFlow (bpStrategy (teProvenance entry)))
                ]
            side :: FlowDirection
            side = if baseMed == Just NaturalResource then Input else Output

        -- An extracted energy carrier whose name states its content ("Coal, 18 MJ
        -- per kg", "Uranium ore, 1.11 GJ per kg") is characterized by what the
        -- method charges for a unit of energy ('mtEnergyPrice'), and the content
        -- its own name states carries it there: 'convertAndMultiply' name-parses
        -- the same suffix downstream, so only the price is returned here.
        --
        -- Nothing is matched by name. An earlier rule read the family off the
        -- first word and handed over that family's factor whatever it was written
        -- per, which served "Uranium ore" the factor of uranium metal – 560 000 MJ
        -- per kg against the 1 110 its name states, a flow scored five hundred
        -- times over. A price is the only thing a method can lend a substance it
        -- never names, because it is the one number that does not depend on which
        -- substance is being priced.
        energyOutcome
            | baseMed /= Just NaturalResource = RungNotApplicable
            | Just (base, _) <- parseEnergyDensitySuffix (bfName flow) =
                case mtEnergyPrice tables of
                    EnergyPriced e -> RungHit e
                    EnergyLinesDisagree -> RungAmbiguous
                    NoEnergyLines -> maybe RungMiss RungHit (familyPrice base)
            | otherwise = RungNotApplicable

        -- A method that prices no unit of energy may still price the carrier's
        -- family by the mass ("Coal, brown" at 80 per kg), and the family's own
        -- calorific value turns that into what the method charges for one of its
        -- joules: 80 / 9.41 per MJ. "Coal, brown, 8 MJ per kg" then pays for the
        -- 8 MJ its name states, not for a kilo of the family's average coal. A
        -- variant naming no family ("Coal, 29.3 MJ per kg") gets nothing: which
        -- coal it is would be a guess. A factor written per another unit of the
        -- same measure is converted first: 80 000 per tonne is 80 per kg, and a
        -- gas priced per m3 is priced per the Sm3 its content is given per.
        familyPrice base = do
            entry <- resourceCF (SR.NormName (normalizeName base))
            content <- M.lookup (normalizeName base) (mtEnergyDensities tables)
            let CF value (CFUnit unit) = teCF entry
            nativePerUnit <- convertUnit (mtUnitConfig tables) unit (edNativeUnit content) 1
            pure entry{teCF = CF (value / nativePerUnit / edValue content) (CFUnit (edTargetUnit content))}

        -- Another name's factor, read at the places an author wrote.
        resourceCF rname = firstWritten (\sub -> at rname sub (mtExactCF tables))

        -- An ecoinvent metal-ore resource flow ("Copper, 0.99% in sulfide, Cu 0.36%
        -- …, in ground", "Gold, Au 7.1E-4%, in ore") carries no CAS and matches no CF
        -- of its own, but its reference amount is the mass of the base element, so it
        -- takes that element's resource CF. Without this the whole ore-grade family
        -- scores zero and mineral/metal depletion silently under-counts (copper- and
        -- gold-intensive products by 100×+). Resource medium only; base = the element
        -- before the first comma; the "%" requirement pins the fallback to
        -- grade-bearing variants – every ore-grade name encodes its grade as a
        -- percentage – so an ordinary comma-qualified resource ("Water, salt,
        -- ocean", "Coal, 18 MJ per kg") never borrows the base CF, and in
        -- particular a carrier the energy rung refused for want of a price
        -- stays unresolved. Self-scoping and last in the cascade: 'resourceCF'
        -- returns Nothing when the base element has no CF in the method.
        oreGradeOutcome
            | baseMed == Just NaturalResource
            , "%" `T.isInfixOf` bfName flow
            , (base, rest) <- T.breakOn "," (bfName flow)
            , not (T.null rest) =
                plain (resourceCF (SR.NormName (normalizeName base)))
            | otherwise = RungNotApplicable

{- | The first rung that answers, and with what – the score path's view of
'cascadeTrail'.
-}
lookupCascadeEntry :: UnitDB -> MethodTables -> BioFlowDB -> UUID -> Maybe (RungId, TableEntry)
lookupCascadeEntry unitDB tables flowDB fid =
    listToMaybe [(rid, e) | (rid, RungHit e) <- cascadeTrail unitDB tables flowDB fid]

lookupCascadeCF :: UnitDB -> MethodTables -> BioFlowDB -> UUID -> Maybe CF
lookupCascadeCF unitDB tables flowDB fid = teCF . snd <$> lookupCascadeEntry unitDB tables flowDB fid

{- | True when a subcompartment marks a long-term (delayed) emission, e.g.
@"groundwater, long-term"@ or @"unspecified (long-term)"@ – the emissions
'ExcludeLongTerm' drops.
-}
isLongTermSub :: Subcompartment -> Bool
isLongTermSub (Subcompartment s) = "long-term" `T.isInfixOf` s || "long term" `T.isInfixOf` s

-- | The subcompartment a factor line written for its whole medium is keyed at.
mediumWide :: Subcompartment
mediumWide = Subcompartment T.empty

{- | Which written rule lets a flow read the factor at a place. Ordered as the
flow tries them.
-}
data SubReading
    = -- | The flow's own subcompartment.
      SubOwn
    | -- | The line the substance writes for its whole medium.
      SubMediumWide
    | -- | Another one, by an @if_absent@ row of the compartment table.
      SubIfAbsent
    | {- | A natural resource's @unspecified@ line, read by the flow's own name
      only ('subReadings').
      -}
      SubResourceUnspecified
    deriving (Eq, Ord, Show)

{- | The places a flow at @(medium, sub)@ may read a factor that an author
wrote for it, in the order it tries them. There are three, and each is written
somewhere a method or database author can read:

  * its own subcompartment;
  * the substance's line for the whole medium, a line written with no
    subcompartment. That is how the SimaPro CSV format writes
    @(unspecified)@, which its reader keys there, while @unspecified@ in an
    ILCD package, a JSON-LD package or this engine's CSV names one
    subcompartment like any other;
  * the one an @if_absent@ row of the compartment table sends it to, when the
    method's collection never writes its own ('ifAbsentInForce').

The method's own line for the medium comes before the compartment table's
row: it is what the method says about every subcompartment it leaves
unwritten, where the row is a correspondence between two vocabularies written
outside it. The SimaPro export of EF 3.1 and its ILCD package both leave
groundwater unwritten; only the second has no line for the whole medium, so
only there does a groundwater flow reach the row that sends it to fresh water.

The rungs that lend a flow another name's factor (CAS, region base name)
read these three only: their lookup is already a guess about the substance,
and it is never made at a place the engine guessed as well.
-}
writtenReadings :: M.Map (Medium, Subcompartment) Subcompartment -> MediumKey -> Subcompartment -> [(SubReading, Subcompartment)]
writtenReadings inForce medium sub =
    (SubOwn, sub)
        : [(SubMediumWide, mediumWide) | sub /= mediumWide]
        ++ [(SubIfAbsent, target) | Just placed <- [medium], Just target <- [M.lookup (placed, foldSub sub) inForce]]

{- | Every place a flow may read a factor by its own name: the three
'writtenReadings', then, for a natural resource, its substance's line at
@unspecified@ in the same medium.

An emission's subcompartment changes what the emission does (air at altitude,
groundwater against a river), so a method that writes nothing there has said
so. A resource's subcompartment says where a flow list files it (in water,
land), not a different damage: Ecological Scarcity 2021 for openLCA writes
@Water, unspecified natural origin@ and @Occupation, tropical rain forest@ at
@unspecified@ only, and counts them for a database that files them in water
and on land. A line the method writes at the resource's own place, zero
included, still comes first.

Nothing else: no emission reads another subcompartment, and no factor is
borrowed across subcompartments because a substance happens to have one.
-}
subReadings :: M.Map (Medium, Subcompartment) Subcompartment -> MediumKey -> Subcompartment -> [(SubReading, Subcompartment)]
subReadings inForce medium sub =
    writtenReadings inForce medium sub
        ++ [(SubResourceUnspecified, unspec) | medium == Just NaturalResource, foldSub sub /= unspec]
  where
    unspec = Subcompartment (T.pack "unspecified")

{- | Whether a line attached this way lends a flow another name's factor: a CAS
number shared with another substance's line, or a proxy edge. A line that
names the flow itself, by identifier, name or synonym, does not.
-}
lendsAnotherName :: Maybe MatchStrategy -> Bool
lendsAnotherName Nothing = False
lendsAnotherName (Just ByUUID) = False
lendsAnotherName (Just ByName) = False
lendsAnotherName (Just ByPattern) = False
lendsAnotherName (Just BySynonym) = False
lendsAnotherName (Just ByCAS) = True
lendsAnotherName (Just ByProxy) = True

{- | The places a line attached this way may reach a flow at: every place
'subReadings' lists when it names the flow itself, only those
'writtenReadings' lists when it lends another name's factor.
-}
placesFor :: Maybe MatchStrategy -> M.Map (Medium, Subcompartment) Subcompartment -> MediumKey -> Subcompartment -> [(SubReading, Subcompartment)]
placesFor strategy
    | lendsAnotherName strategy = writtenReadings
    | otherwise = subReadings

{- | The places a method's collection writes factors at: every
(medium, subcompartment) its lines name, case-folded. An @if_absent@ row holds
for the method only where this says nothing, which is what lets a method that
has its own forestry factors keep them while one whose flow list has no forest
reads its non-agricultural soil. Read from the whole collection, not the one
impact category: a category that happens to write no forestry line belongs to
a method that does distinguish forests.

It also holds the region-suffixed names the collection writes, which no other
name may lend a factor to ('cascadeTrail'): a collection that writes
"Water, river, RER" in one category and "Water, river" in another has said the
regional flow counts in the first only.
-}
data MethodVocabulary = MethodVocabulary
    { mvPlaces :: !(S.Set (Medium, Subcompartment))
    , mvRegionalNames :: !(S.Set (SR.NormName, Text, Medium))
    {- ^ Normalized base name, case-folded region, medium: the key the
    cascade splits a flow's own name into.
    -}
    , mvPackageFlows :: !(S.Set UUID)
    {- ^ The flows the package this category was read from defines
    ('Method.Types.PackageFlows'): each reads its own lines alone
    ('definedByPackage', 'lendsToPackageFlow'). Empty for a category no package wrote.
    -}
    }
    deriving (Eq, Show)

instance Semigroup MethodVocabulary where
    MethodVocabulary a b e <> MethodVocabulary c d f = MethodVocabulary (S.union a c) (S.union b d) (S.union e f)

instance Monoid MethodVocabulary where
    mempty = MethodVocabulary S.empty S.empty S.empty

-- | Whether the package this category was read from defines the flow.
definedByPackage :: MethodVocabulary -> UUID -> Bool
definedByPackage vocabulary fid = S.member fid (mvPackageFlows vocabulary)

-- | Whether the method's collection writes this name, region included, in some category.
writesRegionalName :: MethodVocabulary -> Medium -> Text -> Bool
writesRegionalName vocabulary medium name = case extractLocationSuffix name of
    (base, Just region) -> S.member (SR.NormName (normalizeName base), T.toCaseFold region, medium) (mvRegionalNames vocabulary)
    (_, Nothing) -> False

{- | Whether a line would lend its factor to a flow its package defines under
another identifier. The package's author placed that flow in the method's own
flow list; where a category writes no line for it, it counts nothing there,
however its name or CAS number reads ("butene", whose synonyms say
"1-butene", is not charged as 1-butene). A line written for the flow on
purpose still reaches it ('writtenForTheFlow').
-}
lendsToPackageFlow :: MethodVocabulary -> MatchStrategy -> MethodCF -> BiosphereFlow -> Bool
lendsToPackageFlow vocabulary strategy cf flow =
    definedByPackage vocabulary (bfId flow) && mcfFlowRef cf /= bfId flow && not (writtenForTheFlow strategy)

{- | Whether a line attached this way was written for the flow it reaches,
rather than found by a likeness: a proxy edge an operator wrote from one
substance to the other, or a wildcard line naming the flow's family. Its
identifier is not one of them: a copy of a line onto a namesake keeps the
strategy of the line it was copied from ('spreadLocatedRows').
-}
writtenForTheFlow :: MatchStrategy -> Bool
writtenForTheFlow ByProxy = True
writtenForTheFlow ByPattern = True
writtenForTheFlow ByUUID = False
writtenForTheFlow ByName = False
writtenForTheFlow BySynonym = False
writtenForTheFlow ByCAS = False

methodVocabulary :: CompartmentMap -> [MethodCF] -> MethodVocabulary
methodVocabulary cmap cfs =
    MethodVocabulary
        { mvPlaces =
            S.fromList
                [ (medium, foldSub sub)
                | cf <- cfs
                , -- An exclusion line takes a factor away and writes none.
                not (isExclusionCF cf)
                , Just (medium, sub) <- [cfMediumSub cmap cf]
                ]
        , mvRegionalNames =
            -- An exclusion line names its flow as surely as a factor does; a
            -- pattern names a family, not one flow.
            S.fromList
                [ (SR.NormName (normalizeName base), T.toCaseFold region, medium)
                | cf <- cfs
                , Named written <- [selectorOf (lineSubject cf)]
                , (base, Just region) <- [extractLocationSuffix written]
                , Just (medium, _) <- [cfMediumSub cmap cf]
                ]
        , mvPackageFlows = S.empty
        }

{- | The regional names a database's synonyms give the same substances: a
collection writing "Water, river, RER" names "Water, fresh, RER" too when the
registry holds the two base names as one, so the two flows score alike.
-}
withSynonymNames :: SynonymDB -> MethodVocabulary -> MethodVocabulary
withSynonymNames synDB vocabulary =
    vocabulary
        { mvRegionalNames =
            S.union
                (mvRegionalNames vocabulary)
                ( S.fromList
                    [ (SR.NormName (normalizeName synonym), region, medium)
                    | (SR.NormName base, region, medium) <- S.toList (mvRegionalNames vocabulary)
                    , synonym <- synonymClass synDB base
                    ]
                )
        }

-- | The @if_absent@ rows that hold for a method whose collection writes the given places.
ifAbsentInForce :: CompartmentMap -> MethodVocabulary -> M.Map (Medium, Subcompartment) Subcompartment
ifAbsentInForce cmap vocabulary =
    M.filterWithKey (\key _ -> not (S.member key (mvPlaces vocabulary))) (redirectTarget <$> cmRedirects cmap)

{- | Whether delayed long-term (> 100 yr) biosphere emissions count toward the
impact score. 'IncludeLongTerm' is the default and preserves the standard
ecoinvent/EF convention; 'ExcludeLongTerm' characterizes the process as if the
delayed emissions were out of scope.
-}
data LongTermMode = IncludeLongTerm | ExcludeLongTerm
    deriving (Eq, Show)

{- | Read a request/tool @exclude@ flag into a 'LongTermMode'. Absent or false
means keep the delayed emissions (the convention default).
-}
longTermModeFromExclude :: Bool -> LongTermMode
longTermModeFromExclude excl = if excl then ExcludeLongTerm else IncludeLongTerm

{- | Whether a biosphere flow is a delayed long-term emission: it is known to the
FlowDB and its sub-compartment carries the "long-term" marker ('isLongTermSub').
An unknown UUID is never treated as long-term (absence of evidence is not
evidence). Shared by every exclusion path so they all agree on what "long-term"
means.
-}
isLongTermFlow :: BioFlowDB -> UUID -> Bool
isLongTermFlow flowDB = maybe False subIsLongTerm . (`M.lookup` flowDB)
  where
    subIsLongTerm = maybe False (isLongTermSub . Subcompartment . T.toLower) . VT.bfCompartmentSub

{- | Drop delayed long-term biosphere emissions from an inventory before
characterization. These flows are always emissions, never resources, so this
never removes a regionalized resource flow (water use / land use) – those
categories are computed from a separate path and stay untouched.
-}
excludeLongTermFlows :: BioFlowDB -> Inventory -> Inventory
excludeLongTermFlows flowDB = M.filterWithKey (\fid _ -> not (isLongTermFlow flowDB fid))

{- | Apply a 'LongTermMode' to an inventory. 'IncludeLongTerm' is the identity
(no extra work); 'ExcludeLongTerm' drops the delayed long-term emissions. This
is the single entry point every score path uses so include/exclude stays
consistent across the batch, single-method, and contribution surfaces.
-}
applyLongTermMode :: BioFlowDB -> LongTermMode -> Inventory -> Inventory
applyLongTermMode _ IncludeLongTerm = id
applyLongTermMode flowDB ExcludeLongTerm = excludeLongTermFlows flowDB

{- | The @(normalized medium, subcompartment)@ a database flow resolves to after
compartment normalization. Shared by the name/CAS read path
('lookupCascadeCF') and the regionalized CAS fallback so both key a flow the
same way. Subcomp resolution prefers the explicit 'compartmentSub' field,
falling back to the tail of a @"medium/sub"@ category name. A flow that states
no subcompartment is an unspecified emission, which is the one thing its
silence can mean; a factor line that states none is another matter
('mediumWide').
-}
flowMediumSub :: CompartmentMap -> BiosphereFlow -> (MediumKey, Subcompartment)
flowMediumSub cmap flow =
    let rawMed = VT.bfCompartmentName flow
        rawSub = T.toLower (fromMaybe T.empty (VT.bfCompartmentSub flow))
        Compartment normMedRaw normSub _ =
            normalizeCompartment cmap (Compartment rawMed rawSub T.empty)
     in (mediumKey normMedRaw, Subcompartment (if T.null normSub then "unspecified" else normSub))

{- | Flow→CF conversion factor for @qty@ units of flow, applying the
energy-density bridge when it is needed and available.

A density relates two dimensions – @target@ per @native@, MJ per kg for a
calorific value, m³ per kg for a mass density – and a flow can meet a CF from
either side of it, so the bridge reads the ratio both ways:

  * __forward__, the CF is in the target unit and the flow in the native one
    (a mass flow against a per-MJ or per-m³ factor): @qNative × E@;
  * __inverse__, the mirror image, the flow is in the target unit and the CF in
    the native one (a volume flow against a per-kg factor): @qTarget ÷ E@.

Both require the flow's own unit to be dimensionally unreachable from the CF's
– a pair the ordinary conversion can already handle is its business, not the
bridge's – and both require a positive density: a zero would divide, and a
negative one would silently flip the sign of a score.

Any leg failing to convert is an 'EnergyBridgeRefused', and so is a
non-positive density: we refuse a wrong-basis or wrong-dimension factor rather
than silently using the raw value, and the refusal travels in the outcome
instead of collapsing to a bare zero. Every other case (matching dimensions,
no density) defers to 'characterizationOutcome', so flows without a density
are unchanged.
-}
energyAwareOutcome :: UnitConfig -> Text -> CFUnit -> Maybe EnergyDensity -> Double -> ConversionOutcome
energyAwareOutcome cfg flowUnit cfu@(CFUnit rawCfUnit) mDensity qty =
    case mDensity of
        -- Generalizing the guard from "energy" to "same dimension as one leg of
        -- the density" lets one mechanism serve the fossil energy CF (kg → MJ
        -- via calorific value), the water-scarcity CF (kg → m³ via density) and
        -- their mirrors, which is every case where a per-physical-quantity CF
        -- meets an inventory flow of another dimension.
        Just density@(EnergyDensity ev targetUnit nativeUnit)
            | crossDimension
            , ev > 0
            , cfIsWrittenPer targetUnit ->
                bridged density DensityForward $ do
                    qtyNative <- toUnit nativeUnit
                    factor <- convertOntoFactorBasis cfg targetUnit rawCfUnit ev
                    pure (qtyNative * factor)
            | crossDimension
            , ev > 0
            , cfIsWrittenPer nativeUnit ->
                bridged density DensityInverse $ do
                    qtyTarget <- toUnit targetUnit
                    convertOntoFactorBasis cfg nativeUnit rawCfUnit (qtyTarget / ev)
        _ -> characterizationOutcome cfg flowUnit cfu qty
  where
    bridged density dir =
        maybe (Unconvertible (EnergyBridgeRefused density)) (`Converted` EnergyBridged density dir)
    -- What the CF is written per, which for a result expression the table holds
    -- ("m3-world equivalents") is the quantity the result is expressed per, and
    -- for one it does not know ("kg CO2 eq") is nothing, so that one is never
    -- bridged.
    cfIsWrittenPer :: Text -> Bool
    cfIsWrittenPer u = isJust (convertOntoFactorBasis cfg rawCfUnit u 1)
    -- Both arms need the flow's unit to be unreachable from the CF's: a
    -- same-dimension pair belongs to the ordinary conversion.
    crossDimension :: Bool
    crossDimension = not (cfIsWrittenPer flowUnit)
    -- Bring the inventory quantity into the leg the arm applies the density
    -- against: identical units need no table entry, otherwise a same-dimension
    -- conversion. An incompatible or unknown unit yields 'Nothing' → 0.
    toUnit u
        | unitKey cfg flowUnit == unitKey cfg u = Just qty
        | otherwise = convertUnit cfg flowUnit u qty

{- | Apply the flow→CF unit conversion factor and multiply by the CF value.

Delegates to 'energyAwareConversion', which falls back to
'convertForCharacterization' unless the energy-density bridge applies – so a
dimensional mismatch between flow and CF units lands an effective @0@ (refuse
to score wrong-dimension data) rather than silently passing the unconverted
quantity through. Pass @qty = 1.0@ to obtain the effective-CF factor used at
build time; pass an actual quantity for inline scoring.
-}
convertAndMultiply ::
    UnitConfig ->
    UnitDB ->
    -- | Normalized-flow-name → energy density, for the energy-CF bridge.
    EnergyDensityMap ->
    {- | Pre-resolved flow if the caller already has it; @Nothing@ defaults to
    the identity factor (no flow record means no flow unit known).
    -}
    Maybe BiosphereFlow ->
    CF ->
    Double ->
    Double
convertAndMultiply unitConfig unitDB energyDensities mflow (CF cfVal cfu) qty =
    convertedQuantity (flowToCFOutcome unitConfig unitDB energyDensities mflow cfu qty) * cfVal
{-# INLINE convertAndMultiply #-}

{- | The conversion 'convertAndMultiply' applies before the CF multiply, kept
whole: which bridge carried the flow quantity onto the CF's basis, or why none
could. Same inputs, same decision – the multiply is all 'convertAndMultiply'
adds.
-}
flowToCFOutcome ::
    UnitConfig ->
    UnitDB ->
    EnergyDensityMap ->
    Maybe BiosphereFlow ->
    CFUnit ->
    Double ->
    ConversionOutcome
flowToCFOutcome unitConfig unitDB energyDensities mflow cfu qty =
    let flowUnit = maybe "" unitName (mflow >>= \f -> M.lookup (bfUnitId f) unitDB)
        -- 'lookupEnergyDensity' walks the same names the CF lookup walks –
        -- including the region-stripped one, so a flow lent the base substance's
        -- factor is lent its density too.
        mDensity = mflow >>= \f -> lookupEnergyDensity energyDensities (bfName f)
     in energyAwareOutcome unitConfig flowUnit cfu mDensity qty

{- | What one characterised flow brings to a score. The factor and the
contribution are both 'Double', and every answer listing contributing flows
publishes the two side by side: named, neither can be read in the other's
place.
-}
data FlowContribution = FlowContribution
    { fcFlow :: !BiosphereFlow
    , fcFactor :: !Double
    {- ^ The factor applied to this flow. The method states one per flow, except
    where its factors depend on where the flow occurs: there the row carries
    the effective one, its contribution over its quantity.
    -}
    , fcContribution :: !Double
    -- ^ Factor times inventory amount, in the method's unit.
    }

{- | Per-flow contributions over an 'Inventory', keyed by flow UUID (possibly
cross-DB-merged). Walks the inventory directly (not the mappings) so any
flow with a matchable CF contributes – including flows from dep DBs that
don't appear in the root-DB method mapping.

Returns @(contributions, unknownUuids)@:
  * @contributions@ – one 'FlowContribution' for every non-zero inventory
    entry whose UUID resolves in 'flowDB' AND whose (name, medium,
    subcompartment) matches a CF.
  * @unknownUuids@ – non-zero inventory UUIDs with no record in 'flowDB'.
    Callers should surface these (per the "no silent errors" rule): a
    missing record means the merged metadata is incomplete for this
    inventory and some flows are invisible to characterization.

Flows that resolve in 'flowDB' but have no matching CF are legitimately
uncharacterized and silently omitted – that matches the behaviour of
'computeLCIAScoreFromTables' and is not a data-integrity concern.
-}
inventoryContributions ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    Inventory ->
    MethodTables ->
    ([FlowContribution], [UUID])
inventoryContributions unitConfig unitDB flowDB inventory tables =
    M.foldlWithKey' step ([], []) inventory
  where
    -- Strict fold over the inventory Map: the old 'foldr' over 'M.toList'
    -- built a thunk chain the size of the inventory on every call, and
    -- characterization runs this 27-wide over K-activity batches – the
    -- dominant garbage source. Strict pair + accumulator prevents the leak.
    -- Result list order is reversed vs. the old version, but every caller
    -- already 'sortOn's by |contribution|.
    step (!contribs, !unknowns) fid qty
        | qty == 0 = (contribs, unknowns)
        | otherwise = case M.lookup fid flowDB of
            Nothing -> (contribs, fid : unknowns) -- metadata missing – surface it
            Just flow -> case lookupCascadeCF unitDB tables flowDB fid of
                Nothing -> (contribs, unknowns) -- no CF match – legitimately uncharacterized
                Just found@(CF cfVal _) ->
                    let !contribution = convertAndMultiply unitConfig unitDB (mtEnergyDensities tables) (Just flow) found qty
                        !row = FlowContribution flow cfVal contribution
                     in (row : contribs, unknowns)

{- | Per-process LCIA contributions for one DB + one method, driven by
'MethodTables' + a merged 'BioFlowDB'. Dep-DB flows land a CF
via (name, medium, subcompartment) fallback – same lookup path as
'inventoryContributions' – so this helper can be called per-DB while
walking a cross-DB dependency graph and still characterize every flow.

Iterates @dbBiosphereTriples db@; for each @(flowRow, colIdx, bioVal)@ it
attributes @bioVal * scaling[col] * CF@ (in the method's unit, after
flow-unit → CF-unit conversion) to the process owning @colIdx@.
-}
processContributionsFromTables ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    {- | long-term emission policy: 'ExcludeLongTerm' zeroes the delayed flows so
    per-activity contributions match a score computed the same way
    -}
    LongTermMode ->
    Database ->
    Vector ->
    MethodTables ->
    M.Map ProcessId Double
processContributionsFromTables unitConfig unitDB flowDB ltMode db scalingVec tables =
    U.foldl' step M.empty (dbBiosphereTriples db)
  where
    actIdx = dbActivityIndex db
    bioFlows = V.map brFlow (dbBiosphereOrder db)
    nFlows = V.length bioFlows
    nActs = V.length actIdx

    excluded = case ltMode of
        IncludeLongTerm -> const False
        ExcludeLongTerm -> isLongTermFlow flowDB

    -- Precompute the effective CF (CF value × flow→CF unit conversion factor)
    -- per biosphere-matrix row so the triple loop becomes pure arithmetic.
    -- O(|bioFlows|) once, vs O(|triples| × map-lookups) before. A long-term
    -- flow gets 0 under 'ExcludeLongTerm', dropping it exactly as the inventory
    -- pre-filter would.
    effectiveCF :: U.Vector Double
    effectiveCF = U.generate nFlows $ \i ->
        let flowUUID = bioFlows V.! i
            mflow = M.lookup flowUUID flowDB
         in if excluded flowUUID
                then 0
                else case mflow of
                    Nothing -> 0
                    Just _ -> case lookupCascadeCF unitDB tables flowDB flowUUID of
                        Nothing -> 0
                        Just cf -> convertAndMultiply unitConfig unitDB (mtEnergyDensities tables) mflow cf 1.0

    -- Invert dbActivityIndex (pid -> col) into (col -> pid) as an unboxed
    -- vector for O(1) per-triple lookup. Assumes matrix cols are dense in
    -- [0..nActs-1], which matches the existing index construction.
    colToProc :: U.Vector Int
    colToProc = U.create $ do
        mv <- MU.replicate nActs (-1 :: Int)
        V.imapM_ (\pid col -> MU.write mv (fromIntegral col) pid) actIdx
        pure mv

    step acc (SparseTriple flowRow colIdx bioVal) =
        let cf = effectiveCF U.! fromIntegral flowRow
         in if cf == 0
                then acc
                else
                    let colI = fromIntegral colIdx :: Int
                        pid = colToProc U.! colI
                     in if pid < 0
                            then acc
                            else
                                let scale = scalingVec U.! colI
                                    pid' = fromIntegral pid :: ProcessId
                                 in M.insertWith (+) pid' (bioVal * scale * cf) acc

-- ────────────────────────────────────────────────────────────────────────────
-- Multi-method scoring (set-level)
-- ────────────────────────────────────────────────────────────────────────────

{- | One method's worth of data inside a 'MethodSetTables'. Carries the full
'MethodTables' plus the original 'Method' so the scoring path can fall back
to the per-method regional scoring ('scoreRegionalCrossDB') for regionalized
methods without having to re-look up anything.
-}
data MethodSetEntry = MethodSetEntry
    { mseMethodId :: !UUID
    , mseMethod :: !Method
    , mseTables :: !MethodTables
    }

{- | Stacked CF tables for scoring the same inventory against many methods at
once. Built once per (db, sortedMethodIds) and cached.

The set is partitioned at build time: non-regional methods land in
'msBatched' (one shared dense broadcast matrix, scored via a single
matvec); regional methods land in 'msRegional' (per-method dispatch through
'scoreRegionalCrossDB', which after the PR #39 precompute is itself a tight
dot product). Mixing the two regimes was previously a hard either/or – a
single regional method in a set of 17 would force all 17 down the slow
per-method walk. The partition recovers the batched matvec for the
non-regional half of mixed sets like EF 3.1 (4 regional + 13 non-regional).
-}
data MethodSetTables = MethodSetTables
    { msAllMethods :: !(V.Vector MethodSetEntry)
    {- ^ Every method in the set, in canonical (sorted) order. Used to
    emit results in the caller's order regardless of partition.
    -}
    , msBatched :: !BatchedTables
    -- ^ Non-regional half. May be empty (@btNMethods == 0@) for all-regional sets.
    , msRegional :: !(V.Vector MethodSetEntry)
    -- ^ Regional half. May be empty for all-non-regional sets (the PR #29 case).
    }

{- | Matvec data for the non-regional subset of a 'MethodSetTables'.

Cell @(method i, flow j)@ lives at @btMat[j * btNMethods + i]@: all CFs for
a single flow row are contiguous so the sparse-inventory scoring loop reads
one cache line per non-zero inventory entry.
-}
data BatchedTables = BatchedTables
    { btMethods :: !(V.Vector MethodSetEntry)
    -- ^ Non-regional methods, in caller-given order.
    , btUuidIndex :: !(M.Map UUID Int)
    -- ^ Flow UUID → row in 'btMat'.
    , btNFlows :: !Int
    -- ^ @M.size btUuidIndex@. Cached for the matvec inner loop.
    , btNMethods :: !Int
    -- ^ @V.length btMethods@. Cached for the matvec inner loop.
    , btMat :: !(U.Vector Double)
    {- ^ Column-major dense broadcast, length @btNFlows * btNMethods@. Empty
    when @btNMethods == 0@.
    -}
    , btJudged :: !(Set.Set UUID)
    {- ^ Flows every method's fill walked and none characterizes: the
    intersection of the methods' 'mtJudged', minus 'btUuidIndex'. Such a
    flow contributes nothing, and the scoring loop knows it in one lookup
    instead of one cascade per method.
    -}
    }

{- | Build 'MethodSetTables' from per-method 'MethodTables'. The list order
is preserved in 'msAllMethods' and drives the order results come back in;
the same order, restricted to non-regional methods, is also the column
order in 'btMat'. Callers should sort by 'methodId' for cache-key
canonicality.
-}
buildMethodSetTables :: [(Method, MethodTables)] -> MethodSetTables
buildMethodSetTables pairs =
    let entries = V.fromList [MethodSetEntry (methodId m) m t | (m, t) <- pairs]
        isRegional = placedFactors . mseTables
        (regional, batched) = V.partition isRegional entries
     in MethodSetTables
            { msAllMethods = entries
            , msBatched = buildBatchedTables batched
            , msRegional = regional
            }

{- | Build the broadcast-matrix payload for the non-regional subset of a
method set. Returns an empty 'BatchedTables' (zero-length matrix, zero
methods) when the subset is empty, so the scoring path can skip it
without a special case.

Column-major layout: @btMat[j * nMethods + i]@ holds method @i@'s effective
CF for flow row @j@. All @nMethods@ CFs for a single flow are contiguous so
the sparse-inventory scoring loop walks one cache line per non-zero entry.
-}
buildBatchedTables :: V.Vector MethodSetEntry -> BatchedTables
buildBatchedTables entries =
    let nMethods = V.length entries
        uuidSet =
            Set.unions
                [Set.fromList (M.keys (mtBroadcast (mseTables e))) | e <- V.toList entries]
        uuidList = Set.toAscList uuidSet
        uuidIndex = M.fromList (zip uuidList [0 ..])
        nFlows = length uuidList
        judged = intersections (map (mtJudged . mseTables) (V.toList entries)) `Set.difference` uuidSet
        mat = U.create $ do
            mv <- MU.replicate (nFlows * nMethods) (0.0 :: Double)
            V.iforM_ entries $ \i e ->
                mapM_
                    ( \(uuid, cf) -> case M.lookup uuid uuidIndex of
                        Just j -> MU.unsafeWrite mv (j * nMethods + i) cf
                        Nothing -> pure ()
                    )
                    (M.toList (mtBroadcast (mseTables e)))
            pure mv
     in BatchedTables
            { btMethods = entries
            , btUuidIndex = uuidIndex
            , btNFlows = nFlows
            , btNMethods = nMethods
            , btMat = mat
            , btJudged = judged
            }
  where
    intersections :: [Set.Set UUID] -> Set.Set UUID
    intersections [] = Set.empty
    intersections (x : xs) = foldr Set.intersection x xs

{- | Score an inventory against every method in a 'MethodSetTables', emitting
@(methodId, Right score)@ on success and @(methodId, Left err)@ for an
integrity error of a regional method, such as weights never precomputed. A
coverage gap gives a partial 'Right', as in 'computeRegionalizedLCIAScore'.

The two halves of the set are scored by separate code paths and merged by
methodId so the result list follows the input order ('msAllMethods'):

  * non-regional half: one matvec over the shared dense broadcast – the
    PR #29 fast path, restored for mixed sets like EF 3.1. Reads the merged
    cross-DB inventory, so dep-DB flows are characterized without any per-DB
    bookkeeping.
  * regional half: per-method cross-DB sum
    ('sumRegionalizedLCIAScoreCrossDB'). For each regional method, the
    score is @Σ_d rawWeights_d · scaling_d@ across every participating
    database – root + each dep DB reached at request time. Closes the
    gap where dep-DB regional CFs were previously invisible.

@inventory@ arrives filtered under @ltMode@, the way a flat score reads it
everywhere else; the policy is passed for the regional half, which reads
columns and cannot take a flow out of one.

Which half a method falls in is decided by every database of the set, not by
the root's: a database whose own mappings caught none of a method's located
factors puts it in its 'msBatched', and that is a fact about that database's
flows. Read from the root alone it would send a dependency's located emissions
through the flat matvec, with the world factor the method does not state for
them.

Callers pass the participants as a 'NonEmpty' with the ROOT one at
'NE.head'. The non-regional matvec is keyed off the root entry's
'msBatched'; the regional cross-DB sum walks every entry. The 'NonEmpty'
constraint makes the impossible state (no DBs participated) unrepresentable.
-}
computeLCIAScoreSetFromTables ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    -- | What to do with the delayed long-term emissions
    LongTermMode ->
    Inventory ->
    M.Map Location [Location] ->
    {- | 'NE.head' is root, tail is each participating dep DB. Building order
    matches 'SharedSolver.csScalings'.
    -}
    NonEmpty (Participant MethodSetTables) ->
    [(UUID, Either Text Double)]
computeLCIAScoreSetFromTables unitCfg unitDB flowDB ltMode inventory hier perDb =
    let mstRoot = partTables (NE.head perDb)
        regionalIds =
            Set.fromList
                [ mseMethodId e
                | mst <- map partTables (NE.toList perDb)
                , e <- V.toList (msRegional mst)
                ]
        regionalEntries =
            V.filter ((`Set.member` regionalIds) . mseMethodId) (msAllMethods mstRoot)
        -- The matvec scores the root's whole non-regional half; a method some
        -- other database calls regional is dropped from it here rather than
        -- left to be overwritten, so the two halves carry no key in common.
        batched =
            [ r
            | r@(mid, _) <- scoreBatched unitCfg unitDB flowDB (msBatched mstRoot) inventory
            , not (Set.member mid regionalIds)
            ]
        regional = scoreRegionalCrossDB unitCfg unitDB flowDB ltMode hier regionalEntries perDb
        byId = M.fromList (batched ++ regional)
     in [ (mseMethodId e, M.findWithDefault (missing e) (mseMethodId e) byId)
        | e <- V.toList (msAllMethods mstRoot)
        ]
  where
    -- Unreachable: every entry of 'msAllMethods' is in one half or the other.
    missing :: MethodSetEntry -> Either Text Double
    missing e = Left ("scored by neither half of the impact category set: " <> methodName (mseMethod e))

{- | What each method named charges one unit of a biosphere row in a column of
a database of the solution, in the order they are named, on the path
'computeLCIAScoreSetFromTables' scores the solution by. A method some database
of the solution regionalizes reads that database's located factors, or its flat
ones where it caught none, or nothing where its set lacks the method; any other
method reads the flat half of the root's set. A score is these factors times the
amounts, summed, so the factor of a row is what one more unit of it adds. Zero
where a score counts nothing: a located gap, a flow without factor, a delayed
emission the long-term policy leaves out.

Takes the set tables of the column's database, then those of the same
databases, root first, that the score takes.
-}
rowFactorsOf ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    LongTermMode ->
    Database ->
    MethodSetTables ->
    NonEmpty MethodSetTables ->
    [UUID] ->
    Either Text (Int32 -> Int32 -> [Double])
rowFactorsOf unitCfg unitDB flowDB ltMode db own sets wanted = do
    perMethod <- traverse (\mid -> maybe (Left ("not an impact category of the set: " <> UUID.toText mid)) factorOf (M.lookup mid entries)) wanted
    pure (\row col -> [f row col | f <- perMethod])
  where
    -- The set keeps its methods sorted by identifier, not in the order a collection names them.
    entries :: M.Map UUID MethodSetEntry
    entries = M.fromList [(mseMethodId e, e) | e <- V.toList (msAllMethods root)]

    root :: MethodSetTables
    root :| _ = sets

    regionalIds :: Set.Set UUID
    regionalIds = Set.fromList [mseMethodId e | mst <- NE.toList sets, e <- V.toList (msRegional mst)]

    bt :: BatchedTables
    bt = msBatched root

    batchedIndex :: M.Map UUID Int
    batchedIndex = M.fromList (zip (map mseMethodId (V.toList (btMethods bt))) [0 ..])

    flowOf :: Int32 -> UUID
    flowOf row = brFlow (dbBiosphereOrder db V.! fromIntegral row)

    kept :: UUID -> Double -> Double
    kept fid factor = case ltMode of
        ExcludeLongTerm | isLongTermFlow flowDB fid -> 0
        _ -> factor

    cascade :: MethodTables -> UUID -> Double
    cascade tables fid = maybe 0 (\cf -> convertAndMultiply unitCfg unitDB (mtEnergyDensities tables) (M.lookup fid flowDB) cf 1) (lookupCascadeCF unitDB tables flowDB fid)

    factorOf :: MethodSetEntry -> Either Text (Int32 -> Int32 -> Double)
    factorOf e
        | Set.member (mseMethodId e) regionalIds = case mseTables <$> V.find ((== mseMethodId e) . mseMethodId) (msAllMethods own) of
            -- As 'scoreRegionalCrossDB' skips a database whose set lacks the method.
            Nothing -> Right (\_ _ -> 0)
            Just tables -> case regionalPathOf tables of
                Left err -> Left err
                Right (Just raw) -> Right (located (rawFactors raw))
                Right Nothing -> Right (\row _ -> let fid = flowOf row in kept fid (flat tables fid))
        | Just i <- M.lookup (mseMethodId e) batchedIndex = Right (\row _ -> let fid = flowOf row in kept fid (batched i fid))
        | otherwise = Left ("scored by neither half of the impact category set: " <> methodName (mseMethod e))

    -- As 'weigh' reads the table.
    located :: RegionalFactorTable -> Int32 -> Int32 -> Double
    located factors row col
        | ExcludeLongTerm <- ltMode, rftLongTerm factors U.! r = 0
        | slot < 0 = rftUniversal factors U.! r
        | rftGap factors U.! cell = 0
        | otherwise = rftRegional factors U.! cell
      where
        r = fromIntegral row
        slot = rftRegionalRow factors U.! r
        cell = slot * rftLocationCount factors + rftColumnLocation factors U.! fromIntegral col

    -- As 'computeLCIAScoreFromTables' reads one method's tables.
    flat :: MethodTables -> UUID -> Double
    flat tables fid
        | M.null (mtBroadcast tables) = cascade tables fid
        | otherwise = fromMaybe (cascade tables fid) (M.lookup fid (mtBroadcast tables))

    -- As 'scoreBatched' reads the set's matrix.
    batched :: Int -> UUID -> Double
    batched i fid = case M.lookup fid (btUuidIndex bt) of
        Just j -> btMat bt U.! (j * btNMethods bt + i)
        Nothing
            | Set.member fid (btJudged bt) -> 0
            | otherwise -> cascade (mseTables (btMethods bt V.! i)) fid

{- | Per-method cross-DB regional sum. For each regional method, scores
@Σ_d rawWeights_d · scaling_d@ across all participating DBs by looking
up that method's tables in each DB's 'MethodSetTables' and summing the
per-DB dot products via 'sumRegionalizedLCIAScoreCrossDB'.

A DB whose 'MethodSetTables' has no entry for a given methodId (mismatched
sets) is skipped, and its emissions are dropped from that method's sum. This
is not the same as a DB whose mappings caught none of the method's regional
CFs: that one is scored flat by 'computeRegionalizedLCIAScore'. Method sets
are built from one collection and are expected to agree, so the skip is a
defensive case rather than a live one.
-}
scoreRegionalCrossDB ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    LongTermMode ->
    M.Map Location [Location] ->
    V.Vector MethodSetEntry ->
    NonEmpty (Participant MethodSetTables) ->
    [(UUID, Either Text Double)]
scoreRegionalCrossDB unitCfg unitDB flowDB ltMode hier ms perDb =
    [ ( mseMethodId e
      , sumRegionalizedLCIAScoreCrossDB unitCfg unitDB flowDB ltMode hier (carrying (mseMethodId e))
      )
    | e <- V.toList ms
    ]
  where
    -- Each database with this method's tables; skip DBs that don't carry this method.
    carrying mid =
        [ p{partTables = t}
        | p <- NE.toList perDb
        , Just t <- [lookupMethodTables mid (partTables p)]
        ]
    lookupMethodTables mid mst =
        mseTables
            <$> V.find ((== mid) . mseMethodId) (msAllMethods mst)

{- | One sparse-inventory matvec over the non-regional half of a method set.
For each non-zero @(uuid, qty)@ in the inventory, accumulates
@qty * btMat[j*nMethods + i]@ into score @i@ for every method @i@, where
@j@ is the flow's row. The inner loop walks contiguous CF cells (column-
major layout) so the cost is @nnz × nMethods@ FMAs with cache-friendly
reads. A UUID outside the broadcast that every method's fill walked
('btJudged') carries no factor and is skipped; any other falls back to each
non-regional method's 'lookupCascadeCF', so an inventory reaching flows the
fill never saw does not silently lose them.
-}
scoreBatched ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    BatchedTables ->
    Inventory ->
    [(UUID, Either Text Double)]
scoreBatched unitCfg unitDB flowDB bt inventory
    | btNMethods bt == 0 = []
    | otherwise =
        let nMethods = btNMethods bt
            mat = btMat bt
            uuidIdx = btUuidIndex bt
            entriesV = btMethods bt
            cascadeContrib !tables !uuid !qty =
                case lookupCascadeCF unitDB tables flowDB uuid of
                    Nothing -> 0
                    Just cf ->
                        convertAndMultiply unitCfg unitDB (mtEnergyDensities tables) (M.lookup uuid flowDB) cf qty
            scores = U.create $ do
                mv <- MU.replicate nMethods (0.0 :: Double)
                mapM_
                    ( \(uuid, qty) ->
                        if qty == 0
                            then pure ()
                            else case M.lookup uuid uuidIdx of
                                Just j -> do
                                    let rowStart = j * nMethods
                                        loop !i
                                            | i >= nMethods = pure ()
                                            | otherwise = do
                                                let !cf = U.unsafeIndex mat (rowStart + i)
                                                MU.unsafeModify mv (+ qty * cf) i
                                                loop (i + 1)
                                    loop 0
                                Nothing
                                    | Set.member uuid (btJudged bt) -> pure ()
                                    | otherwise ->
                                        V.imapM_
                                            ( \i e -> do
                                                let !c = cascadeContrib (mseTables e) uuid qty
                                                MU.unsafeModify mv (+ c) i
                                            )
                                            entriesV
                    )
                    (M.toList inventory)
                pure mv
         in [ (mseMethodId e, Right (scores U.! i))
            | (i, e) <- zip [0 ..] (V.toList entriesV)
            ]

-- ──────────────────────────────────────────────
-- Post-scoring suggester
-- ──────────────────────────────────────────────

{- | Top-level CF lookup helper used by the suggester. Delegates to
'lookupCascadeCF' (with the caller's already-resolved flow as a singleton
DB) so the suggester sees exactly what scoring sees – including the CAS
bridge – and 'findUncharacterized' never flags a flow the score path
characterizes. Cold path; the singleton allocation is irrelevant here.
-}
lookupCFForFlow :: UnitDB -> MethodTables -> UUID -> Maybe BiosphereFlow -> Maybe CF
lookupCFForFlow unitDB tables fid mFlow = teCF . snd <$> lookupEntryForFlow unitDB tables fid mFlow

{- | 'lookupCFForFlow' with the served entry and the rung that answered –
for surfaces that report how a flow is covered, not just by how much.
-}
lookupEntryForFlow :: UnitDB -> MethodTables -> UUID -> Maybe BiosphereFlow -> Maybe (RungId, TableEntry)
lookupEntryForFlow unitDB tables fid mFlow =
    lookupCascadeEntry unitDB tables (maybe M.empty (M.singleton fid) mFlow) fid

{- | The database flows a method's tables characterize, each probed with
'lookupCFForFlow' – the read-side lookup scoring uses – so a flow reached
through a name-level, subcompartment or CAS-bridge fallback counts as covered.

This is the honest way to count a method's reach into a database. The
build-side mappings undercount it: there each factor resolves to at most one
flow, so a factor that covers a substance across many compartments or
locations surfaces as a single flow. And because the answer is a set, a whole
collection's reach is the union of its methods' sets – summing per-method
counts would count a flow once per method that characterizes it.
-}
characterizedFlowIds :: UnitDB -> MethodTables -> BioFlowDB -> S.Set UUID
characterizedFlowIds unitDB tables bioFlows =
    S.fromList
        [ fid
        | (fid, flow) <- M.toList bioFlows
        , isJust (lookupCFForFlow unitDB tables fid (Just flow))
        ]

{- | Where a method writes the substance of a flow it gives no factor, in the
flow's medium at other subcompartments: the flow reads its own subcompartment,
its medium's line and an @if_absent@ row, never a sibling's, so ammonia emitted
indoors scores nothing under a method that writes ammonia only for urban and
non-urban air.

Only where the method's collection writes nothing at the flow's own place, which
is where an @if_absent@ row would send the flow to a line. A collection writing
that place for other substances has heard of it, and leaving this one out there
is its choice: water returned to the sea, which gives back no fresh water.
-}
data SiblingLines = SiblingLines
    { slWrittenAs :: ![Text]
    -- ^ The names the method gives the substance on those lines.
    , slWrittenAt :: ![Subcompartment]
    , slFactor :: !Double
    -- ^ The largest of those factors, per unit of the flow, in the score's unit.
    }
    deriving (Eq, Show)

-- | The lines a flow does not read, each with its place and its factor per unit of the flow.
linesUnread :: UnitConfig -> UnitDB -> MethodTables -> BiosphereFlow -> [(Subcompartment, TableEntry)] -> Maybe SiblingLines
linesUnread unitConfig unitDB tables flow entries = case counted of
    [] -> Nothing
    (_, _, f) : rest ->
        Just
            SiblingLines
                { slWrittenAs = S.toAscList (S.fromList [mcfFlowName (bpSource (teProvenance e)) | (_, e, _) <- counted])
                , slWrittenAt = S.toAscList (S.fromList [sub | (sub, _, _) <- counted])
                , slFactor = foldl' (\a (_, _, b) -> if abs b > abs a then b else a) f rest
                }
  where
    counted :: [(Subcompartment, TableEntry, Double)]
    counted =
        [ (sub, e, f)
        | (sub, e) <- entries
        , let f = convertAndMultiply unitConfig unitDB (mtEnergyDensities tables) (Just flow) (teCF e) 1
        , f /= 0
        ]

{- | The flows the cascade found no factor for although the method writes their
substance where they read it, under a name the synonyms hold as theirs once the
region is taken off: a method line the synonyms were meant to carry to the flow
and did not. Read from the method's own names, not from the matches made when it
loaded, which may be what failed. A flow the method means to leave out is none
of them: one its package defines, or one whose name its collection writes
('LoanDeclined').
-}
synonymLines :: SynonymDB -> UnitConfig -> UnitDB -> MethodTables -> BioFlowDB -> M.Map UUID SiblingLines
synonymLines synDB unitConfig unitDB tables flowDB =
    M.mapMaybe linesOf (M.difference flowDB (mtBroadcast tables))
  where
    vocabulary = mtVocabulary tables
    linesOf :: BiosphereFlow -> Maybe SiblingLines
    linesOf flow = do
        let (med, own) = flowMediumSub (mtCompartmentMap tables) flow
        medium <- med
        guard (not (definedByPackage vocabulary (bfId flow) || writesRegionalName vocabulary medium (bfName flow) || readsLocated tables flow))
        let direction = if medium == NaturalResource then Input else Output
            (base, _) = extractLocationSuffix (bfName flow)
            readsAt strategy = map snd (placesFor strategy (mtIfAbsent tables) med own)
        linesUnread
            unitConfig
            unitDB
            tables
            flow
            [ (sub, e)
            | name <- synonymClass (viewFor direction synDB) base
            , (_, sub) <- subReadings (mtIfAbsent tables) med own
            , Just e <- [M.lookup (SR.NormName (normalizeName name), medium, sub) (mtExactCF tables)]
            , sub `elem` readsAt (bpStrategy (teProvenance e))
            ]

-- | Whether a table of located factors holds the flow, by its identifier or by its CAS.
readsLocated :: MethodTables -> BiosphereFlow -> Bool
readsLocated tables flow =
    any (maybe False ((== bfId flow) . fst . fst) . M.lookupGE (bfId flow, Location T.empty)) [mtRegionalizedCF tables, mtStatedPlaceCF tables]
        || or
            [ M.null located || any (ofItsSubstance tables flow) located
            | med <- maybeToList flowMed
            , c <- maybeToList (SR.validCas (bfCAS flow))
            , (_, sub) <- placesFor (Just ByCAS) (mtIfAbsent tables) flowMed own
            , Just located <- [M.lookup (c, med, sub) (mtRegionalCasCF tables)]
            ]
  where
    (flowMed, own) = flowMediumSub (mtCompartmentMap tables) flow

-- | An inventory flow a score probably missed, by the lines of its substance it does not read.
data ProbableMiss = ProbableMiss
    { pmFlow :: !BiosphereFlow
    , pmQuantity :: !Double
    , pmLines :: !SiblingLines
    }

-- | What the flow would add to the score at the largest factor its substance is written with.
pmUpTo :: ProbableMiss -> Double
pmUpTo m = pmQuantity m * slFactor (pmLines m)

{- | The flows of an inventory its score probably missed, the biggest first. A
flow the tables were filled without (a what-if substitution into a database
loaded since) is not looked at.
-}
probableMisses :: BioFlowDB -> MethodTables -> Inventory -> [ProbableMiss]
probableMisses flowDB tables inventory =
    sortOn
        (Down . abs . pmUpTo)
        [ ProbableMiss{pmFlow = flow, pmQuantity = qty, pmLines = sl}
        | (fid, (qty, sl)) <- M.toList (M.intersectionWith (,) inventory (mtSiblingLines tables))
        , qty /= 0
        , Just flow <- [M.lookup fid flowDB]
        ]

{- | The lines of a flow's substance it does not read, for a flow the cascade
found no factor for. A line is the substance's when it bears the flow's name,
or its CAS where the method lets a CAS stand for one substance ('mtCasCF'):
water, whose one CAS covers flows a method tells apart, is never a candidate.
A flow a regionalized table holds is characterized, and has none.
-}
siblingLines :: UnitConfig -> UnitDB -> MethodTables -> BiosphereFlow -> Maybe SiblingLines
siblingLines unitConfig unitDB tables flow =
    -- No factor is filed without a medium, so a flow no medium places has none.
    flowMed >>= linesAt
  where
    linesAt med
        | placeKnown || readsLocated tables flow = Nothing
        | otherwise = linesUnread unitConfig unitDB tables flow written
      where
        placeKnown = S.member (med, foldSub own) (mvPlaces (mtVocabulary tables))

        written =
            [(sub, e) | ((_, _, sub), e) <- atMedium (name, med) (mtExactCF tables), sub `notElem` readsAt (bpStrategy (teProvenance e))]
                ++ [(sub, e) | c <- cas, ((_, _, sub), Just e) <- atMedium (c, med) (mtCasCF tables), sub `notElem` readsAt (Just ByCAS), ofItsSubstance tables flow e]

    (flowMed, own) = flowMediumSub (mtCompartmentMap tables) flow
    -- The places the flow reads a line at, by how the line was attached: the
    -- same split as the cascade's ('placesFor').
    readsAt strategy = map snd (placesFor strategy (mtIfAbsent tables) flowMed own)
    cas = maybeToList (SR.validCas (bfCAS flow))
    name = SR.NormName (normalizeName (bfName flow))

    -- Every key of a table naming one substance in one medium.
    atMedium :: (Ord k) => (k, Medium) -> M.Map (k, Medium, Subcompartment) v -> [((k, Medium, Subcompartment), v)]
    atMedium at = M.toList . M.takeWhileAntitone (\(k, m, _) -> (k, m) == at) . M.dropWhileAntitone (\(k, m, _) -> (k, m) < at)

{- | The probable misses worth saying beside a score: those that could move it
by a thousandth or more. A zero score keeps them all, since any of them could
be what it lacks.
-}
missesWorthSaying :: Double -> [ProbableMiss] -> [ProbableMiss]
missesWorthSaying score
    | score == 0 = id
    | otherwise = filter (\m -> abs (pmUpTo m) >= abs score / 1000)

{- | Find the top-N method CFs that most resemble a database flow.

Three signals are stacked, the highest-scoring reason wins:

1. Plain Jaccard on normalized-name tokens (cheap baseline; catches
   word-order and punctuation variants).
2. Jaccard after expanding tokens via the PubChem snapshot
   ('expandedTokens'). This is what bridges \"CO2\" and
   \"Carbon dioxide\" – pure tokenization can never see they relate.
3. CAS bridge: when the flow's CAS matches a CF's CAS, the candidate is
   surfaced at score 0.95 regardless of name overlap. Highest-confidence
   reason; catches cases where one side has CAS and the other doesn't,
   so the existing CAS-cascade match already failed.

Candidate space is pre-filtered to the same compartment medium when the
flow has one (via 'miByMedium'), plus any CAS-bridge hits. This keeps the
scan cheap even on methods with thousands of CFs.

Empty result list = no signal above zero. Caller should treat that as
\"this flow is genuinely uncharacterized by the method\", not a bug.
-}
findSimilarCFs :: ChemSynonyms -> MethodIndex -> BiosphereFlow -> Int -> [SimilarCF]
findSimilarCFs syns idx flow maxN
    | maxN <= 0 = []
    | otherwise =
        let flowName' = bfName flow
            flowCAS' = flowCas flow
            flowMedium = VT.compartmentName <$> VT.bfCompartment flow

            flowRawTokens = S.fromList (T.words (normalizeName flowName'))
            flowExpTokens = expandedTokens syns flowName'

            -- Same-medium candidates (cheap scan); fall back to whole index
            -- only when we have no medium info to filter by.
            mediumIdxs = fromMaybe [0 .. V.length (miCFs idx) - 1] (M.lookup flowMedium (miByMedium idx))

            casBridgeIdxs = case flowCAS' of
                Nothing -> []
                Just cas -> M.findWithDefault [] cas (miByCAS idx)

            -- Score one CF index. Two Jaccards: raw (plain tokens) vs
            -- expanded (synonyms folded in). The reason follows whichever
            -- signal won, so the audit JSON tells the reviewer what to
            -- verify.
            scoreCandidate i =
                let cfRawTokens = miCFTokens idx V.! i
                    cf = miCFs idx V.! i
                    cfExpTokens = expandedTokens syns (mcfFlowName cf)
                    rawJ = jaccard flowRawTokens cfRawTokens
                    expJ = jaccard flowExpTokens cfExpTokens
                 in if expJ > rawJ
                        then (i, expJ, SimBySynonymExpansion)
                        else (i, rawJ, SimByJaccard)

            mediumScored = map scoreCandidate mediumIdxs
            casScored = [(i, 0.95, SimByCASBridge) | i <- casBridgeIdxs]

            -- Merge: same CF can be in both lists (medium hit AND CAS hit);
            -- keep the higher-scoring entry so we don't show duplicates.
            mergedMap =
                M.fromListWith
                    pickHigher
                    [(i, (s, r)) | (i, s, r) <- mediumScored ++ casScored]

            ranked =
                take maxN $
                    sortOn (\(_, (s, _)) -> Down s) $
                        filter (\(_, (s, _)) -> s > 0) $
                            M.toList mergedMap
         in [ SimilarCF
                { scfMethodFlowName = mcfFlowName cf
                , scfCAS = mcfCAS cf
                , scfCompartment = mcfCompartment cf
                , scfScore = s
                , scfReason = r
                , scfCfValue = mcfValue cf
                , scfCfUnit = mcfUnit cf
                }
            | (i, (s, r)) <- ranked
            , let cf = miCFs idx V.! i
            ]
  where
    pickHigher (s1, r1) (s2, r2) = if s1 >= s2 then (s1, r1) else (s2, r2)

    jaccard :: S.Set Text -> S.Set Text -> Double
    jaccard a b
        | S.null a || S.null b = 0
        | otherwise =
            let inter = S.size (S.intersection a b)
                uni = S.size (S.union a b)
             in fromIntegral inter / fromIntegral uni

{- | Collect uncharacterized flows from an inventory, ranked by their share of
total inventory mass. For each, surface the top-N similar CFs from the
method (so the caller can tell genuine method gaps from mapping bugs).

This walks the inventory once for the totals and once for the unmatched
collection – two cheap O(|inventory|) passes. The expensive part (the
suggester) only runs on the surviving flows after weight filtering and
'uoMaxFlows' truncation.

Returns @[]@ when no flow exceeds 'uoMinAbsWeight' or when the method's
diagnostics are disabled (@uoMaxFlows == 0@ / @uoMaxSimilar == 0@).
-}
findUncharacterized ::
    UnitConfig ->
    UnitDB ->
    BioFlowDB ->
    Inventory ->
    MethodTables ->
    ChemSynonyms ->
    MethodIndex ->
    UncharacterizedOpts ->
    [UncharacterizedFlow]
findUncharacterized _ unitDB flowDB inventory tables syns idx opts
    | uoMaxFlows opts <= 0 = []
    | totalAbs == 0 = []
    | otherwise =
        let unmatched =
                [ (flow, qty, w)
                | (fid, qty) <- M.toList inventory
                , qty /= 0
                , Just flow <- [M.lookup fid flowDB]
                , isNothing (lookupCFForFlow unitDB tables fid (Just flow))
                , let w = abs qty / totalAbs
                , w >= uoMinAbsWeight opts
                ]
            ranked =
                take (uoMaxFlows opts) $
                    sortOn (\(_, _, w) -> Down w) unmatched
         in [ UncharacterizedFlow
                { ucfFlowId = bfId flow
                , ucfFlowName = bfName flow
                , ucfCategory = VT.bfCompartmentName flow
                , ucfSubcomp = VT.bfCompartmentSub flow
                , ucfFlowUnit = flowUnitText flow
                , ucfQuantity = qty
                , ucfAbsWeight = w
                , ucfSimilarCFs = findSimilarCFs syns idx flow (uoMaxSimilar opts)
                }
            | (flow, qty, w) <- ranked
            ]
  where
    !totalAbs = M.foldr (\q s -> s + abs q) 0 inventory
    flowUnitText flow = maybe "" unitName (M.lookup (bfUnitId flow) unitDB)
