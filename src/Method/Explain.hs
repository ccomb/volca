{-# LANGUAGE OverloadedStrings #-}

{- | Why one flow scores with the factor it does.

A score collapses a whole cascade of decisions into one number: which rung of
the read-time lookup answered, which method line that rung's table entry came
from, how that line got attached to the key in the first place, and how the
flow's amount was carried onto the factor's basis. 'Method.Mapping' makes all
of that available; this module turns it into an answer.

Two design rules hold the module together.

  * __The engine writes the sentences.__ 'renderResolution' matches
    exhaustively on every constructor of every type it reads, so a new cascade
    rung, unit bridge or refusal cannot ship without its wording: the compiler
    refuses. A consumer that renders the enum itself would drift the moment
    the cascade grew, and an agent asked to interpret a bare code would guess.
  * __Replay, do not record.__ The cascade is pure, so an explanation is
    recomputed for the one flow somebody asked about rather than carried
    through scoring for the tens of thousands nobody will. Scoring keeps its
    pre-multiplied broadcast vector untouched.

Scope: this explains the broadcast cascade, the path 'Method.Mapping.mtBroadcast'
bakes in. Factors written by place need a place to be read at, which a per-flow
question does not carry; 'cePlaced' lists them, read from the tables a score
reads, rather than passing over them in silence.
-}
module Method.Explain (
    -- * The answer
    CFExplanation (..),
    CFResolution (..),
    CFMatch (..),
    PlacedFactor (..),
    explainFlowCF,

    -- * The rungs that were tried
    StepTried (..),
    StepResult (..),

    -- * At one place
    CategoryReach (..),
    PlaceReading (..),
    reachAt,
    writtenIn,

    -- * Batch annotation
    flowMatchKind,

    -- * Rendering
    renderExplanation,
    renderResolution,
    rungName,
    regionalName,
    outcomeName,
    reachesFlow,
    stepName,
    bridgeName,
    refusalName,
) where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID

import EcoSpold.Common (formatDouble)
import Geographies (placeInName)
import Method.Mapping (
    BuildProvenance (..),
    CF (..),
    CFUnit (..),
    CasLine (..),
    ConversionOutcome (..),
    DensityDirection (..),
    FlowCFTag (..),
    LoanDeclined (..),
    MatchStrategy (..),
    MethodTables (..),
    PlaceRead (..),
    RefusalReason (..),
    RungId (..),
    RungOutcome (..),
    TableEntry (..),
    UnitBridge (..),
    cascadeTrail,
    factorsByPlace,
    flowToCFOutcome,
    locatedFactors,
    lookupEntryForFlow,
    nearestPlaced,
    placeChain,
 )
import Method.Types (Compartment (..), EnergyDensity (..), Location (..), MethodCF (..), Subcompartment (..), isEnergyUnit)
import SubstanceRegistry (NormName (..), casText, validCas)
import SynonymDB (normalizeName)
import Types (BiosphereFlow (..), Medium, UUID, UnitDB)
import qualified Types as VT
import UnitConversion (UnitConfig)

-- | The factor a flow resolved to, and how it got there.
data CFMatch = CFMatch
    { cmRung :: !RungId
    -- ^ The cascade rung that answered.
    , cmCF :: !CF
    -- ^ The factor as served, before the flow amount is applied.
    , cmProvenance :: !BuildProvenance
    -- ^ The method line behind the entry, and how it was attached to the key.
    }
    deriving (Eq, Show)

{- | What became of one flow under one method. The three cases are exactly the
three a bare effective factor of @0@ cannot tell apart.
-}
data CFResolution
    = -- | A factor was found and the amount reaches its basis.
      Characterized !CFMatch !UnitBridge
    | {- | A factor was found but the amount cannot be carried onto its basis,
      so the flow contributes nothing despite looking characterized.
      -}
      ConversionRefused !CFMatch !RefusalReason
    | -- | No rung of the cascade reaches this flow.
      Uncharacterized
    deriving (Eq, Show)

-- | What one rung made of the flow.
data StepResult
    = StepHit
    | StepMiss
    | {- | The rung does not apply to this flow at all (no CAS, no region or
      density suffix, not a long-term emission, not a graded ore).
      -}
      StepNotApplicable
    | -- | Candidates disagreed and the rung refused to pick one.
      StepAmbiguous
    | -- | The rung would have lent another flow's factor, and the rule named may not.
      StepDeclined !LoanDeclined
    deriving (Eq, Show)

data StepTried = StepTried
    { stRung :: !RungId
    , stResult :: !StepResult
    }
    deriving (Eq, Show)

-- | A factor the category writes by place, as the flow meets it.
data PlacedFactor = PlacedFactor
    { pfRead :: !PlaceRead
    , pfRefusal :: !(Maybe RefusalReason)
    -- ^ Why the flow's amount cannot reach its basis; 'Nothing' when it does.
    }
    deriving (Eq, Show)

-- | A flow's factor, the sentences that explain it, and the rungs it took.
data CFExplanation = CFExplanation
    { ceResolution :: !CFResolution
    , ceTrail :: ![StepTried]
    -- ^ Every rung tried, up to and including the one that answered.
    , cePlaced :: ![PlacedFactor]
    {- ^ The factors this flow also carries that vary by where it occurs, and
    which therefore no per-flow question can resolve.
    -}
    }
    deriving (Eq, Show)

{- | Replay the read-time cascade for one flow and report what it decided.

Pure and cheap: the same lookups scoring does, for one flow.
-}
explainFlowCF :: UnitConfig -> UnitDB -> MethodTables -> UUID -> BiosphereFlow -> CFExplanation
explainFlowCF unitCfg unitDB tables fid flow =
    CFExplanation
        { ceResolution = resolution
        , ceTrail = [StepTried rung (stepResult outcome) | (rung, outcome) <- walked]
        , cePlaced = [PlacedFactor placeRead (refusalOf (convert cf)) | (placeRead, cf) <- factorsByPlace tables flow]
        }
  where
    convert :: CF -> ConversionOutcome
    convert cf = flowToCFOutcome unitCfg unitDB (mtEnergyDensities tables) (Just flow) (cfUnit cf) 1.0

    refusalOf :: ConversionOutcome -> Maybe RefusalReason
    refusalOf (Converted _ _) = Nothing
    refusalOf (Unconvertible reason) = Just reason

    -- A singleton flow DB is what the cascade needs to reach the name, CAS and
    -- compartment rungs, and it is exactly what 'lookupCFForFlow' passes on
    -- the scoring side, so the replay sees what scoring sees.
    trail = cascadeTrail unitDB tables (M.singleton fid flow) fid

    walked = case break (isHit . snd) trail of
        (before, hit : _) -> before ++ [hit]
        (before, []) -> before

    isHit (RungHit _) = True
    isHit RungMiss = False
    isHit RungNotApplicable = False
    isHit RungAmbiguous = False
    isHit (RungDeclined _) = False

    stepResult (RungHit _) = StepHit
    stepResult RungMiss = StepMiss
    stepResult RungNotApplicable = StepNotApplicable
    stepResult RungAmbiguous = StepAmbiguous
    stepResult (RungDeclined why) = StepDeclined why

    resolution = case [(rung, entry) | (rung, RungHit entry) <- walked] of
        [] -> Uncharacterized
        (rung, entry) : _ ->
            let cf = teCF entry
                match = CFMatch rung cf (teProvenance entry)
             in case convert cf of
                    Converted _ bridge -> Characterized match bridge
                    Unconvertible reason -> ConversionRefused match reason

-- | What one impact category makes of a flow at one place.
data CategoryReach
    = -- | What one unit of the flow adds to the score, in the category's unit.
      Counts !Double
    | -- | The method states a factor of zero.
      CountsAsZero
    | -- | A factor in a unit the flow's does not reach, with the reason.
      CannotConvert !Text
    | {- | Factors by place, none for the place read (empty when none is
      stated), its parents or the world.
      -}
      NoFactorAtPlace !Location
    | NoFactor
    deriving (Eq, Show)

-- | Where a flow is read, and the units its amount is converted with.
data PlaceReading = PlaceReading
    { prUnits :: !UnitConfig
    , prUnitDB :: !UnitDB
    , prHierarchy :: !(M.Map Location [Location])
    , prPlace :: !Location
    -- ^ The process's place, read unless the flow's own name ends in one.
    }

{- | What a line of this flow, stating no place of its own, adds to the score of
a process: the reading 'Method.Mapping.fillRegionalActivityWeights' makes of a
row, so the two agree. The tables must have been filled with the flow.
-}
reachAt :: PlaceReading -> MethodTables -> BiosphereFlow -> CategoryReach
reachAt reading tables flow
    | Just cf <- (\factors -> nearestPlaced (`M.lookup` factors) (placeChain (prHierarchy reading) place)) =<< located = convertedReach reading tables flow cf
    -- Read before the factor, which a refused conversion leaves at 0.
    | Just reason <- ftRefusal =<< M.lookup (bfId flow) (mtResolution tables) = cannotConvert reason
    | Just factor <- M.lookup (bfId flow) (mtBroadcast tables) = counted factor
    | isJust located = NoFactorAtPlace place
    | otherwise = NoFactor
  where
    located :: Maybe (M.Map Location CF)
    located = locatedFactors tables flow

    place :: Location
    place = maybe (prPlace reading) Location (placeInName (bfName flow))

-- | What one unit of the flow adds to the score at this factor.
convertedReach :: PlaceReading -> MethodTables -> BiosphereFlow -> CF -> CategoryReach
convertedReach reading tables flow cf = case flowToCFOutcome (prUnits reading) (prUnitDB reading) (mtEnergyDensities tables) (Just flow) (cfUnit cf) 1.0 of
    Converted quantity _ -> counted (quantity * cfValue cf)
    Unconvertible reason -> cannotConvert reason

cannotConvert :: RefusalReason -> CategoryReach
cannotConvert = CannotConvert . refusalSentence Everywhere

counted :: Double -> CategoryReach
counted 0 = CountsAsZero
counted factor = Counts factor

{- | The compartments, in every medium, where the substance would count for
something by the lines the method writes for its name or its CAS number: a
factor of zero, or one in a unit the flow's does not reach, is left out. A line
a synonym gave to another flow is found too: the expansion files it under each
name of its class that names a flow. Lines located by place are not looked at.
-}
writtenIn :: PlaceReading -> MethodTables -> BiosphereFlow -> [VT.Compartment]
writtenIn reading tables flow =
    nubOrd $
        [at medium sub | (filed, medium, sub) <- M.keys (mtExactCF tables), filed == name, countsAt Nothing (at medium sub)]
            ++ [ at medium sub
               | Just cas <- [validCas (bfCAS flow)]
               , ((number, medium, sub), line) <- M.toList (mtCasCF tables)
               , number == cas
               , countsAt (unclaimed line) (at medium sub)
               ]
  where
    name :: NormName
    name = NormName (normalizeName (bfName flow))

    -- What scoring would read for a flow of these words in that compartment
    -- (another flow than this one, hence without its identifier), else the
    -- line it would be the first to take.
    countsAt :: Maybe TableEntry -> VT.Compartment -> Bool
    countsAt untaken there =
        case (snd <$> lookupEntryForFlow (prUnitDB reading) tables UUID.nil (Just flow{bfId = UUID.nil, bfCompartment = Just there})) <|> untaken of
            Nothing -> False
            Just entry -> case convertedReach reading tables flow (teCF entry) of
                Counts _ -> True
                CountsAsZero -> False
                CannotConvert _ -> False
                NoFactorAtPlace _ -> False
                NoFactor -> False

    unclaimed :: CasLine -> Maybe TableEntry
    unclaimed (Unclaimed entry) = Just entry
    unclaimed (LentByNumber _) = Nothing
    unclaimed TakenByName = Nothing

    at :: Medium -> Subcompartment -> VT.Compartment
    at medium (Subcompartment sub) = VT.Compartment medium (if T.null sub then Nothing else Just sub)

{- | How a flow's factor was found, read from the resolution recorded when the
broadcast vector was filled rather than replayed. This is the cheap answer, for
annotating a whole table of contributing flows at once; 'explainFlowCF' is the
full one, for the flow somebody clicked.

A flow the method only characterizes where it occurs has no recorded rung: the
cascade is built from the factors that state no location, and those are the
only ones it can replay. Such a flow answers 'regionalName', because saying
nothing would claim no factor reached a flow whose contribution a score used.

'Nothing' means neither: no rung of the cascade reached it and it holds no
regional factor either. The tables are built over the flows the database
reaches, its dependencies' included, so a flow arriving from a dependency is
walked like any other and this answer is about the method's coverage, not
about where the flow came from.
-}
flowMatchKind :: MethodTables -> BiosphereFlow -> Maybe Text
flowMatchKind tables flow = case M.lookup (bfId flow) (mtResolution tables) of
    Just tag -> Just (rungName (ftRung tag))
    Nothing
        | null (factorsByPlace tables flow) -> Nothing
        | otherwise -> Just regionalName

--------------------------------------------------------------------------------
-- Wire names
--------------------------------------------------------------------------------

{- | Stable name for a cascade rung. These reach clients, so they are spelled
for a reader rather than after the field they index.
-}
rungName :: RungId -> Text
rungName RungUuid = "flow_id"
rungName RungUnitVariant = "same_unit_name"
rungName RungExactName = "exact_name"
rungName RungIfAbsent = "if_absent"
rungName RungResourceUnspecified = "resource_unspecified"
rungName RungMediumDefault = "compartment_default"
rungName RungCasBridge = "cas_number"
rungName RungRegionBase = "region_base_name"
rungName RungEnergyResource = "energy_content"
rungName RungOreGradeBase = "ore_base_element"

{- | Stable name for a factor that came from the method's regional table. Not a
rung: the cascade never reaches it, an activity's location does.
-}
regionalName :: Text
regionalName = "regional"

-- | Stable name for the three outcomes.
outcomeName :: CFResolution -> Text
outcomeName (Characterized _ _) = "characterized"
outcomeName (ConversionRefused _ _) = "conversion_refused"
outcomeName Uncharacterized = "no_factor"

{- | Whether the method has anything to say about the flow: a factor the cascade
reaches, applied or refused (a refused one is worth reading, since the flow
looks characterized and is not), or factors written by place, which a score
uses although no question about the flow alone resolves them. Saying nothing of
the last would claim, as 'flowMatchKind' puts it, that no factor reached a flow
a score counted.
-}
reachesFlow :: CFExplanation -> Bool
reachesFlow explanation = not (null (cePlaced explanation)) || cascadeReaches (ceResolution explanation)
  where
    cascadeReaches :: CFResolution -> Bool
    cascadeReaches (Characterized _ _) = True
    cascadeReaches (ConversionRefused _ _) = True
    cascadeReaches Uncharacterized = False

-- | Stable name for what one rung made of the flow.
stepName :: StepResult -> Text
stepName StepHit = "hit"
stepName StepMiss = "miss"
stepName StepNotApplicable = "not_applicable"
stepName StepAmbiguous = "ambiguous"
stepName (StepDeclined _) = "declined"

{- | Stable name for how the amount reached the factor's basis. The numbers
behind it live in the sentences; this is what a client groups or filters on.
-}
bridgeName :: UnitBridge -> Text
bridgeName UnitsIdentical = "same_unit"
bridgeName (UnitUnknown _) = "unknown_unit"
bridgeName (UnitConverted _ _) = "unit_converted"
bridgeName (NormalizedToBase _) = "normalized_to_base_unit"
bridgeName (EnergyBridged _ _) = "energy_content"

-- | Stable name for why the amount could not reach the factor's basis.
refusalName :: RefusalReason -> Text
refusalName (DimensionalMismatch _ _) = "different_dimensions"
refusalName (NoCanonicalBase _) = "no_base_unit"
refusalName (EnergyBridgeRefused _) = "energy_bridge_failed"

--------------------------------------------------------------------------------
-- Sentences
--------------------------------------------------------------------------------

{- | The sentences of an explanation: its resolution, with the factors written by
place, then any loan a rung declined.
-}
renderExplanation :: CFExplanation -> [Text]
renderExplanation explanation =
    renderWithPlaces (cePlaced explanation) (ceResolution explanation)
        ++ map declinedSentence (nubOrd [why | StepDeclined why <- map stResult (ceTrail explanation)])
  where
    declinedSentence :: LoanDeclined -> Text
    declinedSentence WrittenByCollection =
        "The method collection writes this flow's own name, region included, in another impact category, so no other name lends it a factor here."
    declinedSentence DefinedByPackage =
        "The package this impact category was read from defines this flow, so it reads only the factors written for it, and no other flow lends it one."

{- | The resolution, unless factors written by place make it wrong: a flow no
rung reaches still counts where one of them applies, and the factor found, or
its refusal, is not what a score reads there.
-}
renderWithPlaces :: [PlacedFactor] -> CFResolution -> [Text]
renderWithPlaces placed resolution = nubOrd $ case resolution of
    Uncharacterized
        | null placed -> renderResolution resolution
        | noneApplies -> "The impact category writes this flow's factors by place." : refusals Everywhere
        | otherwise -> map dependsSentence placeReads ++ refusals WhereItApplies
    Characterized _ _ -> renderResolution resolution ++ insteads
    ConversionRefused match reason
        | noneApplies -> renderResolution resolution
        | otherwise -> renderRefused WhereItApplies match reason ++ insteads
  where
    noneApplies :: Bool
    noneApplies = all (isJust . pfRefusal) placed

    placeReads :: [PlaceRead]
    placeReads = nubOrd (map pfRead placed)

    insteads :: [Text]
    insteads = map insteadSentence placeReads ++ refusals WhereItApplies

    refusals :: Refused -> [Text]
    refusals refused = map (refusalSentence refused) (mapMaybe pfRefusal placed)

-- | What the score takes from a flow that only factors written by place reach.
dependsSentence :: PlaceRead -> Text
dependsSentence WhereItOccurs =
    "The impact category writes this flow's factors by place, so what it adds to the score depends on where it occurs."
dependsSentence WhereItsLineSays =
    "The impact category writes factors for this flow that apply only when a process states the place on its line for it, so what it adds to the score depends on the place stated."

-- | When a factor written by place takes over from the one found for the flow.
insteadSentence :: PlaceRead -> Text
insteadSentence WhereItOccurs =
    "Where the impact category writes a factor for the place the flow occurs at, that factor applies instead."
insteadSentence WhereItsLineSays =
    "When a process states a place on its line for this flow, and the impact category writes a factor for that place, that factor applies instead."

{- | The explanation in plain sentences, written here so no consumer has to
invent a meaning for a code. Every branch below is exhaustive on purpose: a
new rung, bridge or refusal will not compile until it says what it means.
-}
renderResolution :: CFResolution -> [Text]
renderResolution Uncharacterized =
    ["No factor in this impact category reaches this flow, so it adds nothing to the score."]
renderResolution (Characterized match bridge) =
    filter (not . T.null) $
        [rungSentence match, provenanceSentence (cmProvenance match), bridgeSentence bridge]
            ++ [factorSentence bridge match]
renderResolution (ConversionRefused match reason) = renderRefused Everywhere match reason

-- | A factor found, and why it charges nothing.
renderRefused :: Refused -> CFMatch -> RefusalReason -> [Text]
renderRefused refused match reason =
    filter
        (not . T.null)
        [rungSentence match, provenanceSentence (cmProvenance match), refusalSentence refused reason]

-- | Which rung answered, and what that means for this flow.
rungSentence :: CFMatch -> Text
rungSentence (CFMatch rung _ provenance) = case rung of
    RungUuid ->
        "The impact category declares a factor for this exact flow."
    RungUnitVariant ->
        "The factor line " <> lineName <> " is declared in this flow's unit, so it applies rather than a line of the same substance in a unit this flow cannot be converted to."
    RungExactName ->
        "The factor line " <> lineName <> " matches this flow's name and compartment."
    RungIfAbsent ->
        "The impact category writes no factor anywhere for this flow's subcompartment, and the compartment table says such a flow reads the factor written at " <> quoted sourceSub <> ", so " <> lineName <> " applies."
    RungMediumDefault ->
        "The impact category sets no factor for this flow's subcompartment, and " <> lineName <> " is written for the whole compartment, so it applies."
    RungResourceUnspecified ->
        "The impact category sets no factor for this resource at its subcompartment, and " <> lineName <> " is written for it at " <> quoted sourceSub <> ". A resource's subcompartment says where it is filed, not what it is, so that factor applies."
    RungCasBridge ->
        "No factor carries this flow's name. " <> lineName <> " describes the same substance" <> casClause <> " in the same compartment, so its factor applies."
    RungRegionBase ->
        "This flow's name ends in a region the impact category does not distinguish, so the factor written without a region for the same substance, under this name or a synonym of it, " <> lineName <> ", applies."
    RungEnergyResource
        | isEnergyUnit (mcfUnit source) ->
            "No factor carries this flow's name. The flow is an extracted energy carrier and its name states its energy content, so what the impact category charges for one unit of energy, from " <> lineName <> ", applies to that content."
        | otherwise ->
            "No factor carries this flow's name, and the impact category charges nothing per unit of energy. The flow is an extracted energy carrier and its name states its energy content, so the factor of its family, " <> lineName <> " at " <> formatDouble (mcfValue source) <> " per " <> mcfUnit source <> ", divided by the energy a " <> mcfUnit source <> " of that family holds, gives what one unit of energy costs, and that applies to the content."
    RungOreGradeBase ->
        "This is a graded ore, and its amount is the mass of the base element, so that element's factor, from " <> lineName <> ", applies."
  where
    source = bpSource provenance
    lineName = quoted (mcfFlowName source)
    sourceSub = maybe T.empty (\(Compartment _ sub _) -> sub) (mcfCompartment source)
    casClause = maybe "" (\cas -> " (CAS " <> casText cas <> ")") (validCas (mcfCAS source))

{- | How the method line reached the key the rung looked under. Silent for a
direct match, where the rung sentence already says it.
-}
provenanceSentence :: BuildProvenance -> Text
provenanceSentence provenance = case bpStrategy provenance of
    Just ByUUID -> ""
    Just ByName -> ""
    Just ByPattern ->
        "That line is a family of flows, and this flow entered it because its name starts with the line's prefix."
    Just BySynonym ->
        "That line was tied to this flow's name through a known synonym when the method collection was loaded."
    Just ByCAS ->
        "That line was tied to this flow by CAS number when the method collection was loaded."
    Just ByProxy ->
        "That line stands in for a related substance, and its factor was scaled by a curated conversion factor."
    Nothing ->
        "No database flow claimed that line when the method collection was loaded; it is filed under the name the impact category itself uses."

{- | The factor as applied, so the sentence stands on its own. The bridge says
which side of the factor its unit sits on: usually the unit is the basis the
factor is per ("per kg"), but under 'NormalizedToBase' it is a result
expression ("kg CO2 eq") – what the factor yields per base unit – and
"per kg CO2 eq" would read the factor backwards.
-}
factorSentence :: UnitBridge -> CFMatch -> Text
factorSentence bridge (CFMatch _ (CF value (CFUnit unit)) _) =
    "The factor applied is " <> formatDouble value <> basis <> "."
  where
    basis = case bridge of
        NormalizedToBase base -> " " <> unit <> " per " <> base
        UnitsIdentical -> perUnit
        UnitUnknown _ -> perUnit
        UnitConverted _ _ -> perUnit
        EnergyBridged _ _ -> perUnit
    perUnit
        | T.null unit = ""
        | otherwise = " per " <> unit

-- | How the flow's amount was carried onto the factor's basis.
bridgeSentence :: UnitBridge -> Text
bridgeSentence UnitsIdentical = ""
bridgeSentence (UnitUnknown flowUnit) =
    "The unit " <> quoted flowUnit <> " is not in the engine's unit table, so the amount was taken as declared."
bridgeSentence (UnitConverted from to) =
    "The amount was converted from " <> from <> " to " <> to <> "."
bridgeSentence (NormalizedToBase base) =
    "The factor is written per " <> base <> ", so the amount was brought to " <> base <> " first."
bridgeSentence (EnergyBridged density direction) =
    densityClause density <> ", which carries the amount " <> way direction <> "."
  where
    way DensityForward = "from " <> edNativeUnit density <> " to " <> edTargetUnit density
    way DensityInverse = "from " <> edTargetUnit density <> " back to " <> edNativeUnit density

-- | How much of the flow a refused factor leaves out of the score.
data Refused
    = -- | All of it: no other factor charges the flow.
      Everywhere
    | -- | What that factor would have charged; another one may charge the rest.
      WhereItApplies

-- | Why the amount could not be carried onto the factor's basis.
refusalSentence :: Refused -> RefusalReason -> Text
refusalSentence refused (DimensionalMismatch flowUnit cfUnitText) =
    "The factor is written per "
        <> cfUnitText
        <> ", which does not measure the same thing as this flow's "
        <> flowUnit
        <> ". The engine refuses to convert between them, so "
        <> addsNothing refused
refusalSentence refused (NoCanonicalBase flowUnit) =
    "The unit "
        <> quoted flowUnit
        <> " declares no base unit to normalise to, so the amount cannot be put on the factor's basis and "
        <> addsNothing refused
refusalSentence refused (EnergyBridgeRefused density) =
    densityClause density
        <> ", but that conversion did not resolve, so "
        <> addsNothing refused

addsNothing :: Refused -> Text
addsNothing Everywhere = "the flow adds nothing to the score."
addsNothing WhereItApplies = "the flow adds nothing to the score where that factor applies."

-- | The density a flow name (or the curated table) supplies, spelled out.
densityClause :: EnergyDensity -> Text
densityClause (EnergyDensity value target native) =
    "This flow holds " <> formatDouble value <> " " <> target <> " per " <> native

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""
