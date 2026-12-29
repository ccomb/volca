{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE StrictData #-}

{- | Types for LCIA characterization methods.

LCIA methods define how to convert inventory results (LCI) into
impact assessment scores by applying characterization factors (CFs)
to biosphere flows.
-}
module Method.Types (
    -- * Method
    Method (..),
    MethodCF (..),
    FlowDirection (..),
    Compartment (..),
    Location (..),
    Subcompartment (..),

    -- * Method Collection
    MethodCollection (..),
    FlowUnits (..),
    noFlowUnits,
    flowUnitIn,
    perFlowUnits,
    PackageFlows,
    pfFlows,
    pfElementary,
    pfMethods,
    PackageFlow (..),
    packageFlows,
    noPackageFlows,

    -- * Scoring sets (formula-based N/W)
    ScoringSet (..),
    ScoringSetOrigin (..),
    ScoringEvaluation (..),
    computeFormulaScores,
    scoreWeights,

    -- * Compartment Mapping
    CompartmentMap (..),
    Redirect (..),
    redirectTarget,
    buildCompartmentMapFromCSV,
    normalizeCompartment,
    compartmentMapSize,

    -- * Energy density (mass/volume → energy for energy-denominated CFs)
    EnergyDensity (..),
    EnergyDensityMap,
    buildEnergyDensityMapFromCSV,
    energyDensityMapSize,
    parseEnergyDensitySuffix,
    isEnergyUnit,
    lookupEnergyDensity,

    -- * Region-suffixed flow names
    extractLocationSuffix,
) where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData)
import Control.Monad (unless)
import Data.Aeson (FromJSON, ToJSON)
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.Csv (HasHeader (..), decode)
import Data.Indexing (collisions, uniqueIndex)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Maybe
import qualified Data.Set as S
import Data.Store (Store)
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.Vector as V
import qualified Expr
import GHC.Generics (Generic)
import Geographies (extractLocationSuffix)
import SubstanceRegistry (Cas)
import SynonymDB (normalizeName)
import Text.Read (readMaybe)
import Types (Medium, mediumText, parseMedium)
import UnitConversion (UnitConfig, isKnownUnit)

-- | Direction of a biosphere flow (input from or output to environment)
data FlowDirection
    = -- | Resource from environment (e.g., water, minerals)
      Input
    | -- | Emission to environment (e.g., CO2, pollutants)
      Output
    deriving (Eq, Ord, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | Compartment triple: (medium, subcompartment, qualifier)
medium: "air", "water", "soil", "natural resource"
subcompartment: "non-urban air or from high stacks", "surface water", etc.
qualifier: "long-term" or ""
-}
data Compartment = Compartment !Text !Text !Text
    deriving (Eq, Ord, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | A normalized compartment subcompartment (e.g. @"surface water"@,
@"(unspecified)"@). A lookup-key axis alongside the medium and a normalized
name; a newtype so it can't be swapped with either in a key tuple.
-}
newtype Subcompartment = Subcompartment Text
    deriving (Eq, Ord, Show, Generic, NFData)

{- | A location / geography code (@"FR"@, @"CN-SC"@, @"RER"@, @"GLO"@) as used
by regionalized CFs and the location hierarchy. A newtype so a location can't
be swapped with any other Text axis in a regionalized lookup key.
-}
newtype Location = Location Text
    deriving (Eq, Ord, Show)

{- | A characterization factor from a method file

Each CF defines how much impact a unit of a specific flow contributes
to the impact category.
-}
data MethodCF = MethodCF
    { mcfFlowRef :: !UUID
    -- ^ ILCD flow UUID from method file
    , mcfFlowName :: !Text
    -- ^ Flow name (for matching & display)
    , mcfDirection :: !FlowDirection
    -- ^ Input (resource) or Output (emission)
    , mcfValue :: !Double
    -- ^ Characterization factor value
    , mcfCompartment :: !(Maybe Compartment)
    -- ^ Compartment from ILCD flow XML
    , mcfCAS :: !Cas
    -- ^ What the method's source says of the flow's CAS number
    , mcfUnit :: !Text
    -- ^ CF reference unit (e.g., "kg", "kBq")
    , mcfConsumerLocation :: !(Maybe Text)
    {- ^ Consumer location for regionalized CFs (ISO 2-3 letter code).
    'Nothing' = universal CF (broadcast on all locations).
    'Just loc' = single cell of the C matrix at (flow, loc).
    -}
    }
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | An LCIA characterization method (loaded from ILCD XML)

Methods contain a list of characterization factors that convert
inventory flows into impact scores.
-}
data Method = Method
    { methodId :: !UUID
    -- ^ Method UUID
    , methodName :: !Text
    -- ^ Human-readable name
    , methodDescription :: !(Maybe Text)
    -- ^ Optional description
    , methodUnit :: !Text
    -- ^ Reference unit (e.g., "kg CO2 eq")
    , methodCategory :: !Text
    -- ^ Impact category (e.g., "Climate change")
    , methodMethodology :: !(Maybe Text)
    -- ^ Methodology (e.g., "Environmental Footprint")
    , methodFactors :: ![MethodCF]
    -- ^ List of characterization factors
    }
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | A method collection: its impact categories, the scoring sets that weigh
them into single scores, and the categories scored without regionalization.
-}
data MethodCollection = MethodCollection
    { mcMethods :: ![Method]
    , mcScoringSets :: ![ScoringSet]
    , mcUnregionalized :: ![Text]
    {- ^ The categories scored without regionalization: their located factors
    are dropped, so each flow falls back to the category's unlocated one,
    except a flow that names its region, which keeps that region's. Set
    from the configuration's @global-methods@ for a collection it declares,
    and by its journal for one that keeps a journal.
    -}
    , mcFlowUnits :: !FlowUnits
    , mcPackageFlows :: !PackageFlows
    }
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | The flows an ILCD package defines (its @flows/@ directory), charged in some
category or not, and the categories read from that package. A flow the package
defines is one its author placed in the method's own flow list: where a
category of the package writes no factor for it, the author chose it counts
nothing there, so no other flow lends it one. Only those categories carry the
rule: a category imported into a copy, or read from a CSV beside the package,
names flows by other means and was never written against this list.

Empty for a collection read from SimaPro, a CSV, a factor table, a journal, or
an openLCA package (whose flows keep lending, as they did).
-}
data PackageFlows = PackageFlows
    { pfFlows :: !(S.Set UUID)
    , pfElementary :: !(M.Map UUID PackageFlow)
    {- ^ Each elementary flow of the package as its own file describes it,
    charged or not: the flows an export renamed after the collection can be
    ('Database.FlowTarget.flowTargetsFromCollection'). A product or waste flow
    is in 'pfFlows' only.
    -}
    , pfMethods :: !(S.Set UUID)
    -- ^ The 'methodId's of the categories read from the package's own files.
    }
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

-- | An elementary flow as its package's flow file states it.
data PackageFlow = PackageFlow
    { pkName :: !Text
    , pkCompartment :: !(Maybe Compartment)
    , pkCas :: !Cas
    , pkUnit :: !(Maybe Text)
    -- ^ The reference unit of its reference flow property, when the package states one.
    }
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | The flows of a package, each described when it is elementary, and the
categories read from it. The only way to build 'PackageFlows', so a described
flow is always one of the package's.
-}
packageFlows :: M.Map UUID (Maybe PackageFlow) -> S.Set UUID -> PackageFlows
packageFlows flows = PackageFlows (M.keysSet flows) (M.mapMaybe id flows)

-- | A collection no package defines the flows of.
noPackageFlows :: PackageFlows
noPackageFlows = packageFlows M.empty S.empty

{- | The flows a collection's ILCD methods charge, each with the reference unit
of its reference property when the package states it. A factor read from ILCD
is stated in its indicator's unit (@CTUe@, @kg CO2 eq@); one read from
SimaPro, a CSV or openLCA, or added to the collection by hand, is stated per a
unit of its flow, and its flow is not here.
-}
newtype FlowUnits = FlowUnits (M.Map UUID (Maybe Text))
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

-- | A collection none of whose flows an ILCD method charges.
noFlowUnits :: FlowUnits
noFlowUnits = FlowUnits M.empty

{- | The unit of the flow a factor of the collection applies to, if known. A
flow an ILCD method charges never falls back on the factor's unit: an
indicator in @MJ@, a unit the engine knows, would pass for the unit of a flow
measured in kilograms.
-}
flowUnitIn :: MethodCollection -> MethodCF -> Maybe Text
flowUnitIn collection cf =
    let FlowUnits units = mcFlowUnits collection
     in Data.Maybe.fromMaybe (Just (mcfUnit cf)) (M.lookup (mcfFlowRef cf) units)

{- | The method with each factor stated per a unit of its flow, as far as the
collection knows it. One read from ILCD bears the unit of its indicator
(@kBq U235 eq@), or none. A unit the table does not know says nothing of the
amount the factor applies to, and a factor written per kilobecquerel would be
charged on a kilogram. One it knows stays, since a line added by hand is written
in it; a line read from an indicator in @MJ@ is thus per megajoule, whatever unit
its package measures the flow in.
-}
perFlowUnits :: UnitConfig -> MethodCollection -> Method -> Method
perFlowUnits units collection method = method{methodFactors = map perFlowUnit (methodFactors method)}
  where
    perFlowUnit :: MethodCF -> MethodCF
    perFlowUnit cf
        | not (isKnownUnit units (mcfUnit cf)), Just unit <- flowUnitIn collection cf = cf{mcfUnit = unit}
        | otherwise = cf

{- | Formula-based scoring set.
Variables map short names to impact category names.
Computed variables are formulas over other variables (evaluated via Expr).
Normalization divides, weighting multiplies.
Scores are named output formulas over the normalized/weighted environment.
-}
data ScoringSet = ScoringSet
    { ssName :: !Text
    -- ^ Display name
    , ssUnit :: !Text
    -- ^ Display unit (e.g., "Pts")
    , ssVariables :: !(M.Map Text Text)
    -- ^ var → impact category name
    , ssComputed :: !(M.Map Text Text)
    -- ^ var → formula (e.g., "2 * etfo + etfi")
    , ssLabels :: !(M.Map Text Text)
    {- ^ var → display label, overriding the breakdown name. Needed for
    computed variables, whose raw key would otherwise leak; on a primitive
    variable it deliberately overrides the 'ssVariables' category name.
    Keys are validated against declared variables when the config decodes.
    -}
    , ssNormalization :: !(M.Map Text Double)
    -- ^ var → normalization factor (divisor)
    , ssWeighting :: !(M.Map Text Double)
    -- ^ var → weight (multiplier)
    , ssScores :: !(M.Map Text Text)
    -- ^ score name → formula
    , ssDisplayMultiplier :: !(Maybe Double)
    {- ^ Multiplier applied to nwEnv values and final scores for display
    (e.g., 1e6 to convert "Pts" into "µPts"). Nothing ≡ 1.0.
    -}
    , ssUnits :: !(M.Map Text Text)
    {- ^ var → unit of a computed variable, which no impact category carries.
    A damage category read from a SimaPro file keeps its unit here, so an
    export can write it back.
    -}
    , ssOrigin :: !ScoringSetOrigin
    -- ^ Where the set comes from; the response fields kept until 0.16.0 read only a set read from the file.
    }
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | Where a scoring set comes from. A set read from a SimaPro method file
stands for its damage categories and normalization-weighting set; the
response fields that described them until 0.16.0 are read from it alone. A set
the configuration declares, or one a collection's journal created, stands for
nothing else.
-}
data ScoringSetOrigin = ReadFromSimaProFile | DeclaredInConfig | CreatedInJournal
    deriving (Eq, Show, Generic, NFData, Store, ToJSON, FromJSON)

{- | Result of evaluating a ScoringSet against raw LCIA results.
Both maps carry the same numeric scale – the display multiplier has been applied.
-}
data ScoringEvaluation = ScoringEvaluation
    { seNwEnv :: !(M.Map Text Double)
    -- ^ var → normalized-weighted value (× displayMultiplier)
    , seScores :: !(M.Map Text Double)
    -- ^ score name → formula output (× displayMultiplier)
    }
    deriving (Eq, Show, Generic, NFData, ToJSON, FromJSON)

{- | Evaluate all scores in a ScoringSet given raw LCIA results.
Input: map from impact category name → raw score.
Output: normalized-weighted per-variable map plus per-score-formula output, or an error.
Both output maps are pre-multiplied by `ssDisplayMultiplier` (default 1.0).
-}
computeFormulaScores :: ScoringSet -> M.Map Text Double -> Either String ScoringEvaluation
computeFormulaScores ss rawScores = do
    -- 1. Resolve primitive variables: lookup raw score by category name
    let primitiveEnv = M.mapMaybe (`M.lookup` rawScores) (ssVariables ss)
    -- 2. Resolve computed variables in topological order
    computedEnv <- resolveComputed primitiveEnv (ssComputed ss)
    let rawEnv = M.union computedEnv primitiveEnv
        -- 3. Apply normalization and weighting: nw(v) = raw(v) / norm(v) * weight(v)
        nwEnv =
            M.mapWithKey
                ( \v raw ->
                    let n = M.findWithDefault 1.0 v (ssNormalization ss)
                        w = M.findWithDefault 0.0 v (ssWeighting ss)
                     in raw / n * w
                )
                rawEnv
        mul = Data.Maybe.fromMaybe 1.0 (ssDisplayMultiplier ss)
    -- 4. Evaluate each score formula in the nw environment
    scores <-
        M.traverseWithKey
            ( \scoreName formula ->
                case Expr.evaluate Expr.Volca nwEnv formula of
                    Left err ->
                        Left $
                            "Score '"
                                <> T.unpack scoreName
                                <> "': "
                                <> T.unpack (Expr.describeRefusal err)
                    Right val -> Right val
            )
            (ssScores ss)
    pure
        ScoringEvaluation
            { seNwEnv = M.map (* mul) nwEnv
            , seScores = M.map (* mul) scores
            }

{- | How much one unit of each indicator adds to one score of a set, when that
score is a weighted sum of its indicators. Whatever splits every indicator the
same way, by flow or by activity, then splits the score: a part of it is that
part of each indicator times the indicator's weight.

The weights are read from the set's own formulas, by scoring each indicator
alone at one unit. The formula language can also write a score that is no
weighted sum (a product of two indicators, a constant, a threshold), and such a
score has no parts to show. It is refused on the evidence that matters here:
the weights must give back the score of the raw scores at hand, and nothing
when every indicator is at zero.

Keyed by indicator name like the raw scores, in the score's display scale.
-}
scoreWeights :: ScoringSet -> Text -> M.Map Text Double -> Either Text (M.Map Text Double)
scoreWeights ss scoreName rawScores = do
    unless (M.member scoreName (ssScores ss)) (Left noSuchScore)
    atZero <- scoreAt zeros
    weights <- traverse scoreAt (M.mapWithKey (\name _ -> M.insert name 1 zeros) zeros)
    actual <- scoreAt rawScores
    let terms = M.intersectionWith (*) weights rawScores
        tolerance = 1e-9 * (abs actual + sum (M.map abs terms))
    if atZero == 0 && abs (actual - sum terms) <= tolerance
        then Right weights
        else Left notWeightedSum
  where
    -- Two variables may read the same indicator; it is at zero for both.
    zeros :: M.Map Text Double
    zeros = M.fromListWith const [(name, 0) | name <- M.elems (ssVariables ss)]

    scoreAt :: M.Map Text Double -> Either Text Double
    scoreAt raw =
        first T.pack (computeFormulaScores ss raw)
            >>= maybe (Left noSuchScore) Right . M.lookup scoreName . seScores

    noSuchScore :: Text
    noSuchScore =
        T.concat
            [ T.pack "Scoring set '"
            , ssName ss
            , T.pack "' has no score named '"
            , scoreName
            , T.pack "'. Its scores: "
            , T.intercalate (T.pack ", ") (M.keys (ssScores ss))
            ]

    notWeightedSum :: Text
    notWeightedSum =
        T.concat
            [ T.pack "Score '"
            , scoreName
            , T.pack "' of scoring set '"
            , ssName ss
            , T.pack "' is not a weighted sum of its impact categories, so it cannot be split by flow or by process."
            ]

{- | Resolve computed variables by evaluating formulas, each after the computed
variables it reads. Names are read without regard to case, as formulas read
them; two computed variables that read each other, directly or not, or that
differ only by case, are refused by name.
-}
resolveComputed :: M.Map Text Double -> M.Map Text Text -> Either String (M.Map Text Double)
resolveComputed env formulas = do
    mapM_ (Left . clash) clashes
    case Expr.settle Expr.Volca env (M.toList formulas) of
        (values, []) -> Right values
        (_, (name, why) : _) -> Left (refusal name why)
  where
    byKey :: M.Map Text [Text]
    byKey = M.fromListWith (<>) [(T.toLower v, [v]) | v <- M.keys formulas]

    clashes :: [[Text]]
    clashes = [vs | vs@(_ : _ : _) <- M.elems byKey]

    clash :: [Text] -> String
    clash vs = "Computed variables " <> quoted vs <> " differ only by case, which a formula cannot tell apart."

    quoted :: [Text] -> String
    quoted vs = intercalate ", " ["'" <> T.unpack v <> "'" | v <- vs]

    refusal :: Text -> Expr.Unsettled -> String
    refusal name why = case why of
        Expr.Circular names -> "Computed variables " <> quoted (NE.toList names) <> " read each other, so none of them can be computed."
        Expr.NoValue err -> "Computed variable '" <> T.unpack name <> "': " <> T.unpack (Expr.describeRefusal err)
        Expr.Ambiguous _ -> "Computed variable '" <> T.unpack name <> "': " <> T.unpack (Expr.describeUnsettled why)

{- | What @compartments.csv@ says about compartments, in its three kinds of row.

A @same@ row names one place written another way – SimaPro's @low. pop.@ is
ecoinvent's @non-urban air or from high stacks@ – and rewrites both a flow and
a method line to the one spelling, so the two meet. It changes no meaning, so a
@same@ row never joins two places one vocabulary keeps apart.

An @if_absent@ row names two different places, written canonically: a flow at
the first reads the factor written at the second, but only for a method that
never writes the first. The EF 3.1 flow list has no forestry soil, so a flow
emitted to it reads the method's non-agricultural soil, while a method with its
own forestry factors keeps them. It rewrites no method line.

A @within@ row says more: the first place is part of the second. A lake is
surface water, a forest soil a non-agricultural soil. Scoring reads it as an
@if_absent@ row, so no score depends on which of the two a row is. The
difference is for a rename: writing a lake emission « surface water » loses
precision and says nothing false, while the groundwater emission an @if_absent@
row lends surface water's factor to would, written « surface water », tell the
tool that reads it the emission went to a river.
-}
data CompartmentMap = CompartmentMap
    { cmSpellings :: !(M.Map (Text, Text, Text) Compartment)
    -- ^ @same@ rows: (lowercase source medium, sub, qualifier) → target.
    , cmRedirects :: !(M.Map (Medium, Subcompartment) Redirect)
    -- ^ @if_absent@ and @within@ rows: (medium, lowercase sub) → the sub read instead, and which row said so.
    }
    deriving (Eq, Show, Generic, NFData)

-- | Where an @if_absent@ or a @within@ row sends a subcompartment.
data Redirect
    = IfAbsent !Subcompartment
    | Within !Subcompartment
    deriving (Eq, Show, Generic, NFData)

-- | The subcompartment a row sends a flow's factor to, whichever its kind.
redirectTarget :: Redirect -> Subcompartment
redirectTarget (IfAbsent to) = to
redirectTarget (Within to) = to

-- | First wins on either kind, as the merged tables have always been read.
instance Semigroup CompartmentMap where
    CompartmentMap a b <> CompartmentMap c d = CompartmentMap (M.union a c) (M.union b d)

instance Monoid CompartmentMap where
    mempty = CompartmentMap M.empty M.empty

-- | The three kinds of row a compartment table holds; see 'CompartmentMap'.
data RowKind = SameRow | IfAbsentRow | WithinRow
    deriving (Eq)

{- | Build a CompartmentMap from CSV content.
CSV columns: source_medium, source_sub, source_qualifier, target_medium,
target_sub, target_qualifier, and an optional seventh, kind (@same@, the
default, @if_absent@ or @within@).
-}
buildCompartmentMapFromCSV :: BL.ByteString -> Either String CompartmentMap
buildCompartmentMapFromCSV csvData = do
    rows <- first ("CSV parse error: " <>) (decode HasHeader csvData)
    parsed <- traverse parseRow (V.toList (rows :: V.Vector [Text]))
    spellings <- first repeatedCompartments (uniqueIndex [(k, c) | Left (k, c) <- parsed])
    redirects <- first repeatedIfAbsent (uniqueIndex [(k, r) | Right (k, r) <- parsed])
    pure (CompartmentMap spellings redirects)
  where
    parseRow :: [Text] -> Either String (Either ((Text, Text, Text), Compartment) ((Medium, Subcompartment), Redirect))
    parseRow cells = case map T.strip cells of
        [sm, ss, sq, tm, ts, tq] -> row SameRow sm ss sq tm ts tq
        [sm, ss, sq, tm, ts, tq, kind] -> kindOf kind >>= \k -> row k sm ss sq tm ts tq
        _ -> Left ("a row needs six or seven columns: " <> T.unpack (T.intercalate (T.pack ",") cells))

    kindOf :: Text -> Either String RowKind
    kindOf k = case T.unpack (T.toLower k) of
        "" -> Right SameRow
        "same" -> Right SameRow
        "if_absent" -> Right IfAbsentRow
        "within" -> Right WithinRow
        other -> Left ("unknown kind \"" <> other <> "\", expected same, if_absent or within")

    row :: RowKind -> Text -> Text -> Text -> Text -> Text -> Text -> Either String (Either ((Text, Text, Text), Compartment) ((Medium, Subcompartment), Redirect))
    row kind sm ss sq tm ts tq = case kind of
        SameRow -> Right (Left ((T.toLower sm, T.toLower ss, T.toLower sq), Compartment tm ts tq))
        IfAbsentRow -> redirect IfAbsent "an if_absent row "
        WithinRow -> redirect Within "a within row "
      where
        redirect :: (Subcompartment -> Redirect) -> String -> Either String (Either a ((Medium, Subcompartment), Redirect))
        redirect kindOf' named
            | not (T.null sq && T.null tq) = refuse "takes no qualifier"
            | T.null ss || T.null ts = refuse "names a subcompartment on both sides"
            | T.toLower sm /= T.toLower tm = refuse "stays in one medium"
            | T.toLower ss == T.toLower ts = refuse "names two different subcompartments"
            | otherwise = case parseMedium sm of
                Left _ -> refuse "names a medium this reader knows"
                Right medium -> Right (Right ((medium, Subcompartment (T.toLower ss)), kindOf' (Subcompartment (T.toLower ts))))
          where
            refuse :: String -> Either String b
            refuse why = Left (named <> why <> ": " <> T.unpack (T.intercalate (T.pack ",") [sm, ss, sq, tm, ts, tq]))

    -- Two rows for one source compartment give two targets, and the file says
    -- nothing about which was meant.
    repeatedCompartments :: NonEmpty (Text, Text, Text) -> String
    repeatedCompartments keys =
        "two rows normalize the same compartment: "
            <> T.unpack (T.intercalate (T.pack "; ") (map spelt (NE.toList keys)))

    repeatedIfAbsent :: NonEmpty (Medium, Subcompartment) -> String
    repeatedIfAbsent keys =
        "two if_absent or within rows redirect the same compartment: "
            <> T.unpack (T.intercalate (T.pack "; ") [mediumText m <> T.pack "," <> s | (m, Subcompartment s) <- NE.toList keys])

    spelt :: (Text, Text, Text) -> Text
    spelt (sm, ss, sq) = T.intercalate (T.pack ",") [sm, ss, sq]

{- | Normalize a compartment using the mapping.

Tries the full @(medium, sub, qualifier)@ key first. On miss, falls back to a
medium-only key – so a single CSV entry like @"Emissions to air,,,air,,"@
covers every @(emissions to air, *, *)@ variant by remapping just the medium
and preserving the original sub/qualifier. Returns the input unchanged if
neither key resolves; callers can use that as a "no rule for this
compartment" signal.

A full key spelled with another word for the same medium (@Emission to air@
where the row says @air@) still reaches the row, so one row per
subcompartment serves every spelling of its medium.
-}
normalizeCompartment :: CompartmentMap -> Compartment -> Compartment
normalizeCompartment cmap (Compartment med sub qual) =
    let lmed = T.toLower med
        lsub = T.toLower sub
        lqual = T.toLower qual
        rowFor m = M.lookup (m, lsub, lqual) (cmSpellings cmap)
        canonical = either (const Nothing) (Just . mediumText) (parseMedium med)
     in case rowFor lmed <|> (rowFor =<< canonical) of
            Just c -> c
            Nothing -> case M.lookup (lmed, T.empty, T.empty) (cmSpellings cmap) of
                Just (Compartment med' _ _) -> Compartment med' sub qual
                Nothing -> Compartment med sub qual

-- | Number of entries in the compartment map.
compartmentMapSize :: CompartmentMap -> Int
compartmentMapSize cmap = M.size (cmSpellings cmap) + M.size (cmRedirects cmap)

{- | Physical content of a flow per native unit – a calorific value (MJ per kg
of coal) or a mass density (m³ per kg of water) – used to characterize a CF
denominated in that target unit against an inventory flow given in another
dimension (kg, Sm3, …).

A row @Coal, hard,18.01,MJ,kg@ reads: 1 kg of @Coal, hard@ carries 18.01 MJ;
@Water,0.001,m3,kg@ reads: 1 kg of water occupies 0.001 m³. 'edTargetUnit' is
the unit of the content amount (converted to the CF's unit at score time);
'edNativeUnit' is the unit the content is denominated against, so the inventory
quantity is brought into that unit before the density is applied. Naming the
native unit keeps the bridge dimensionally honest: a flow reported in a
different but compatible unit (g, t) still scores correctly, and one whose unit
can't be converted to the native unit scores 0 instead of by a wrong basis.
-}
data EnergyDensity = EnergyDensity
    { edValue :: !Double
    , edTargetUnit :: !Text
    , edNativeUnit :: !Text
    }
    deriving (Eq, Show, Generic)

instance NFData EnergyDensity

{- | Normalized flow name → energy density. Keyed by 'SynonymDB.normalizeName'
so the scoring read paths can look a flow up by the same canonical name they
already use for CF matching.
-}
type EnergyDensityMap = M.Map Text EnergyDensity

{- | Build an 'EnergyDensityMap' from CSV content.
CSV columns (with header): @flow_name, value, target_unit, native_unit@ – e.g.
@Coal, hard,18.01,MJ,kg@. Keys are normalized at parse time so the union of
active CSVs and the read-path lookups agree. Each row is validated: a
non-positive value or a missing unit is a load error, never a silently inert or
wrong-dimension entry.
-}
buildEnergyDensityMapFromCSV :: BL.ByteString -> Either String EnergyDensityMap
buildEnergyDensityMapFromCSV csvData =
    case decode HasHeader csvData of
        Left err -> Left $ "CSV parse error: " <> err
        Right rows -> do
            let entries = V.toList (rows :: V.Vector (Text, Double, Text, Text))
            table <- traverse toEntry entries
            case collisions [(normalizeName name, name) | (name, _, _, _) <- entries] of
                [] -> Right (M.fromList table)
                clashes -> Left (repeatedFlows clashes)
  where
    -- Two densities for one flow are two answers at score time, and the file
    -- has to give one row instead. The spellings are what the message names:
    -- the key is the normalized name, which lowercases and drops a unit
    -- suffix, so two rows can collide without looking alike.
    repeatedFlows :: [(Text, NonEmpty Text)] -> String
    repeatedFlows clashes =
        "two rows give a density for the same flow, where the table needs one: "
            <> T.unpack (T.intercalate (T.pack "; ") (map spelt clashes))

    spelt :: (Text, NonEmpty Text) -> Text
    spelt (key, names) = key <> T.pack " (" <> T.intercalate (T.pack ", ") (map quoted (NE.toList names)) <> T.pack ")"

    quoted :: Text -> Text
    quoted t = T.pack "\"" <> t <> T.pack "\""

    toEntry :: (Text, Double, Text, Text) -> Either String (Text, EnergyDensity)
    toEntry (name, value, targetUnit, nativeUnit)
        | value <= 0 =
            Left $ "density must be positive (flow: " <> T.unpack name <> ")"
        | T.null (T.strip targetUnit) || T.null (T.strip nativeUnit) =
            Left $ "density needs a target unit and a native unit (flow: " <> T.unpack name <> ")"
        | otherwise =
            Right (normalizeName name, EnergyDensity value (T.strip targetUnit) (T.strip nativeUnit))

-- | Number of entries in the energy-density map.
energyDensityMapSize :: EnergyDensityMap -> Int
energyDensityMapSize = M.size

{- | Parse a flow name that encodes an energy density as a suffix –
@"Coal, 18 MJ per kg"@, @"Gas, natural, 35 MJ per m3"@, @"Uranium, 2291 GJ per
kg"@ – into @(base substance name, density)@. The value and energy unit are
taken verbatim (@332 GJ@), leaving the GJ→MJ conversion to the unit machinery
downstream. The @per {unit}@ denominator becomes the density's native unit, so
the conversion can bring the flow's quantity into the unit the density is
denominated against (a flow in @g@ against a @per kg@ density still converts).

Only the joule family (kJ/MJ/GJ/TJ) counts as the energy token, so a name that
merely contains @" per "@ (e.g. @"Water, per capita"@) is not mistaken for a
density. The base keeps internal qualifiers ("Gas, natural") and drops only the
trailing separator.
-}
parseEnergyDensitySuffix :: Text -> Maybe (Text, EnergyDensity)
parseEnergyDensitySuffix name =
    case T.breakOn (T.pack " per ") name of
        (left, rest)
            | Just after <- T.stripPrefix (T.pack " per ") rest
            , (eunit : nTok : baseRev) <- reverse (T.words left)
            , isEnergyUnit eunit
            , Just n <- readMaybe (T.unpack nTok)
            , (nativeUnit : _) <- T.words after ->
                Just (cleanBase (reverse baseRev), EnergyDensity n eunit nativeUnit)
        _ -> Nothing
  where
    cleanBase ws = T.dropWhileEnd (\c -> c == ',' || c == ' ') (T.unwords ws)

{- | A unit of the joule family, spelled as a method line or a flow name spells
it. Deliberately literal: an expression a result is written in
(@"MJ, net calorific value"@, @"kg CO2 eq"@) is not one, which is what keeps a
column header from being read as the quantity its factors are written per.
-}
isEnergyUnit :: Text -> Bool
isEnergyUnit u = T.toUpper u `elem` map T.pack ["KJ", "MJ", "GJ", "TJ"]

{- | The density for a flow name, following the same cascade of names the CF
lookup follows: the curated map under the flow's own name, then under its
region-stripped base name (@"Water, SERC"@ → @"Water"@), then the density the
name itself encodes (@"Coal, 18 MJ per kg"@).

The region rung is what keeps the two lookups on the same key. A
region-suffixed flow is lent the base substance's CF (see
'extractLocationSuffix'), and that CF carries the base substance's unit – so if
the density is only ever looked up under the full name, the flow ends up
holding a factor of a dimension it cannot be converted to and nothing to bridge
with, and scores 0. Stripping here exactly as the CF lookup strips there is the
invariant: whatever name lent the factor must also lend the density.

Curated rows outrank the name-encoded density, so a database that spells a
density into its flow names cannot override a curated correction.
-}
lookupEnergyDensity :: EnergyDensityMap -> Text -> Maybe EnergyDensity
lookupEnergyDensity densities name =
    M.lookup (normalizeName name) densities
        <|> regionBase
        <|> fmap snd (parseEnergyDensitySuffix name)
  where
    regionBase = case extractLocationSuffix name of
        (base, Just _) -> M.lookup (normalizeName base) densities
        (_, Nothing) -> Nothing
