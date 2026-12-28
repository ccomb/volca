{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Which flow of a target list a source elementary flow is the same as.

A flow is renamed only on proof of identity, and only when the proof points at
exactly one target: the same identifier, the same name, the same CAS number for
the same substance, or one row of the built-in synonym table joining the two
names. When several targets at the source's own place qualify, the one bearing
the source's name is taken, if only one does; then the one spelling the place
as the source does, if only one does. A target whose list holds the factors
of a method then tells the rest apart by them, among those bearing the source's
name, else those a synonym pair reached, never by a CAS number alone: the one
its methods characterise, if only one is; else, when all those it characterises
carry the same factors, so that the choice changes no score, the source's own
identifier, else its own spelling, else the smallest identifier. The target must sit at the source's place, spelt through the @same@ rows
of the compartment table; when the target list has no flow at all at that
place, at the place a @within@ row says contains it. A SimaPro substance list,
which files a substance under its medium alone, is matched in the medium, and
the renamed flow keeps the source's place. An @if_absent@ row lends a
factor between two places neither of which contains the other, so it never
moves a flow: a groundwater emission written « surface water » would tell the
reading tool it went to a river.

A name may end in a place (@"Ammonia, FR"@, 'placeInName'), which scoring
reads as the place of each of its lines that states none. A target named after
another place is never one, nor is a target named after a place the source's
name does not end in. When nothing but a CAS number reaches a target under the
source's whole name, the name without its place is looked for instead. A flow
renamed into a target whose name lacks the place carries it onto its lines that
state none, or the globe, so that scoring reads them where it read them before;
the flow keeps its name instead when the format written leaves that place out,
when the place is the globe, which a line cannot state apart from its process's,
or when a line of it states a place of its own, which the target would read
where the source read the name's.
-}
module Database.FlowRenaming (
    RenameContext,
    RenamingTables (..),
    renameContext,
    decideRename,
    Rule (..),
    Place (..),
    Kept (..),
    Match (..),
    Settled (..),
    Decision (..),
    Passed (..),
    ReportRow (..),
    renameElementaryFlows,
    RenamingOutcome (..),
    Renaming,
    renamed,
    inventoryRenamed,
    renamingReportCSV,
    renamingFile,
) where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Csv as Csv
import Data.Either (isRight, lefts, rights)
import Data.Foldable (asum)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID

import Data.Indexing (groupInOrder)
import Database.FlowTarget (FactorRow, FlowTarget (..), Subcompartments (..), simaProFlowId)
import EcoSpold.Common (showFFloatTrim)
import Geographies (extractLocationSuffix, placeInName)
import Method.Mapping (flowMediumSub, viewFor)
import Method.Types (CompartmentMap (..), EnergyDensity (..), EnergyDensityMap, FlowDirection (..), Redirect (..), Subcompartment (..), lookupEnergyDensity)
import SimaPro.Substances (simaProPlace)
import SubstanceRegistry (CASNumber, validCas)
import SynonymDB (BridgeDirection (..), SynEdge (..), SynonymDB, lookupSynonymGroup, normalizeName, synEdges)
import Types (
    Activity (..),
    BioRow (..),
    BiosphereFlow (..),
    Compartment (..),
    Exchange (..),
    ExchangeLocation (..),
    Medium (..),
    SimpleDatabase (..),
    Unit (..),
    UnitDB,
    exchangeFlowIds,
    exchanges,
    mediumText,
    packExchanges,
    readExchangeLocation,
    scaleExchange,
 )
import UnitConversion (UnitConfig, convertUnit, unitKey)

-- | What proved a source flow and a target flow the same.
data Rule = SameId | SameName | SameCAS | SynonymPair
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | Where the target sits, against the source.
data Place
    = SamePlace
    | -- | The same place spelt another way, through a @same@ row.
      Respelt
    | -- | A place that contains the source's, through a @within@ row.
      Widened
    deriving (Eq, Show)

-- | Why a source flow keeps its own name.
data Kept
    = NoCandidate
    | -- | Two or more targets qualify; the type holds at least two.
      Several BiosphereFlow BiosphereFlow [BiosphereFlow]
    | -- | A line's unit, and the target's unit it does not convert into.
      UnknownConversion Text Text
    | -- | The one target states a unit no flow is measured in.
      TargetUnitUnknown
    | {- | The one target's identifier is held by another flow of the export,
      which the target would overwrite: one that keeps its name, or the flow
      an earlier target gave that identifier to.
      -}
      TargetIdHeld BiosphereFlow
    | {- | The one target sits in the source's medium at no stated place, and
      the software of its list has no word for the source's place.
      -}
      NoSimaProSpelling Subcompartment
    | {- | The place the source's name ends in, which the target's name lacks
      and the format written leaves off a line, or the globe, which no line
      states apart from its process's.
      -}
      PlaceNotWritten Text
    | {- | The place the source's name ends in, which the target's lacks, and
      the other places lines of the source state.
      -}
      LinePlaceApart Text (NonEmpty Text)
    deriving (Show)

-- | The identity and place of a source flow's one target, or why there is none.
data Match
    = Matched {mTarget :: BiosphereFlow, mRules :: NonEmpty Rule, mPlace :: Place, mSettled :: Settled}
    | Unmatched Kept
    deriving (Show)

-- | How the one target was told from the others that qualified, if any did.
data Settled
    = -- | No other target qualified, or one bore the source's name or place alone.
      Alone
    | -- | The only one the target's methods characterise, with the others that qualified.
      Characterised (NonEmpty BiosphereFlow)
    | -- | One of several carrying the same factors, with the others that qualified.
      SameFactors (NonEmpty BiosphereFlow)
    deriving (Show)

-- | A target list indexed for the decision.
data RenameContext = RenameContext
    { rcName :: !Text
    , rcUnitConfig :: !UnitConfig
    , rcDensities :: !EnergyDensityMap
    , rcTargetUnits :: !UnitDB
    , rcCompartments :: !CompartmentMap
    , rcSynonyms :: !SynonymDB
    , rcById :: !(M.Map UUID BiosphereFlow)
    , rcByName :: !(M.Map Text (NonEmpty BiosphereFlow))
    , rcByCAS :: !(M.Map CASNumber (NonEmpty BiosphereFlow))
    , rcPairs :: !(M.Map Text [(Text, BridgeDirection)])
    , rcPlaces :: !(S.Set (Maybe Medium, Subcompartment))
    , rcSubcompartments :: !Subcompartments
    , rcFactors :: !(M.Map UUID FactorRow)
    }

-- | The engine's tables a renaming reads, whatever the target.
data RenamingTables = RenamingTables
    { rtUnits :: !UnitConfig
    , rtDensities :: !EnergyDensityMap
    , rtCompartments :: !CompartmentMap
    , rtSynonyms :: !SynonymDB
    }

{- | Index a target list. The synonym table is the built-in one: an uploaded or
auto-extracted set may join names a method can share a factor across, which
proves no identity.
-}
renameContext :: RenamingTables -> FlowTarget -> RenameContext
renameContext (RenamingTables cfg densities cmap syn) target =
    RenameContext
        { rcName = ftName target
        , rcUnitConfig = cfg
        , rcDensities = densities
        , rcTargetUnits = ftUnits target
        , rcCompartments = cmap
        , rcSynonyms = syn
        , rcById = M.fromList [(bfId f, f) | f <- flows]
        , rcByName = groupInOrder [(normalizeName (bfName f), f) | f <- flows]
        , rcByCAS = groupInOrder [(cas, f) | f <- flows, cas <- maybeToList (validCas (bfCAS f))]
        , rcPairs = M.fromListWith (<>) (concat [[(seA e, [(seB e, seDir e)]), (seB e, [(seA e, seDir e)])] | e <- synEdges syn])
        , rcPlaces = S.fromList (map (flowMediumSub cmap) flows)
        , rcSubcompartments = ftSubcompartments target
        , rcFactors = ftFactors target
        }
  where
    flows = ftFlows target

-- | The one target a source flow is the same as, or why it keeps its name.
decideRename :: RenameContext -> BiosphereFlow -> Match
decideRename ctx source = case (bfCompartment source, rcSubcompartments ctx) of
    (Nothing, _) -> Unmatched NoCandidate
    (Just _, AnyOfTheirMedium spelling) -> inTheirMedium spelling
    (Just _, AtTheirPlace)
        | not (null (exactIn candidates)) -> settle (placeOf source) (ownPlaceWins (ownNameWins (exactIn candidates)))
        | otherwise -> settle (const Widened) (widenedIn candidates)
  where
    -- A list placing its substances at no subcompartment is matched on the
    -- medium alone, and the renamed flow keeps the source's place, spelt as
    -- SimaPro spells it: never a place SimaPro has no word for.
    inTheirMedium :: M.Map (Medium, Subcompartment) Text -> Match
    inTheirMedium spelling = case settle (const SamePlace) (ownNameWins [c | c@(f, _) <- candidates, fst (flowMediumSub cmap f) == fst place]) of
        Matched t rules _ settled -> case simaProPlace spelling cmap source of
            Just spelt@(Compartment medium sub) ->
                let placed = t{bfId = simaProFlowId (bfName t) medium sub, bfCompartment = Just spelt}
                 in Matched placed rules (placeOf source placed) settled
            Nothing -> Unmatched (NoSimaProSpelling (snd place))
        unmatched -> unmatched
    cmap :: CompartmentMap
    cmap = rcCompartments ctx
    place :: (Maybe Medium, Subcompartment)
    place = flowMediumSub cmap source
    exactIn :: [(BiosphereFlow, NonEmpty Rule)] -> [(BiosphereFlow, NonEmpty Rule)]
    exactIn cs = [c | c@(f, _) <- cs, flowMediumSub cmap f == place]
    -- The targets at the place containing the source's, when the target list
    -- has none at the source's own.
    widenedIn :: [(BiosphereFlow, NonEmpty Rule)] -> [(BiosphereFlow, NonEmpty Rule)]
    widenedIn cs = case widened of
        Just wider | S.notMember place (rcPlaces ctx) -> [c | c@(f, _) <- cs, flowMediumSub cmap f == wider]
        _ -> []
    -- A name the target spells as the source does outweighs a CAS number or
    -- a table row, which a family of substances can share ("Carbon dioxide,
    -- fossil" and "Carbon dioxide"); only among the targets at the source's
    -- own place (in its medium, for a SimaPro list), and only when one bears it.
    ownNameWins :: [(BiosphereFlow, NonEmpty Rule)] -> [(BiosphereFlow, NonEmpty Rule)]
    ownNameWins = onlyOne (elem SameName . snd)
    -- Likewise the place spelt as the source spells it, among the spellings a
    -- list writes one place in ("river", "surface water", "fresh water").
    ownPlaceWins :: [(BiosphereFlow, NonEmpty Rule)] -> [(BiosphereFlow, NonEmpty Rule)]
    ownPlaceWins = onlyOne ((== SamePlace) . placeOf source . fst)
    onlyOne :: (a -> Bool) -> [a] -> [a]
    onlyOne keep cs = case filter keep cs of
        [one] -> [one]
        _ -> cs
    -- Only a within row widens: an if_absent row's two places are apart.
    widened :: Maybe (Maybe Medium, Subcompartment)
    widened = case place of
        (Just medium, sub) -> case M.lookup (medium, sub) (cmRedirects cmap) of
            Just (Within wider) -> Just (Just medium, wider)
            Just (IfAbsent _) -> Nothing
            Nothing -> Nothing
        (Nothing, _) -> Nothing
    candidates :: [(BiosphereFlow, NonEmpty Rule)]
    candidates = candidatesFor searched
    -- The source's name, or the name without the place it ends in when
    -- nothing but a CAS number reaches a target under the whole name there:
    -- "Ammonia, FR" is then looked for as "Ammonia".
    searched :: Text
    searched = case (rcSubcompartments ctx, extractLocationSuffix (bfName source)) of
        (AtTheirPlace, (base, Just _))
            | isJust namePlace
            , all (all (== SameCAS) . snd) (exactIn whole <> widenedIn whole) ->
                base
        _ -> bfName source
      where
        whole :: [(BiosphereFlow, NonEmpty Rule)]
        whole = candidatesFor (bfName source)
    namePlace :: Maybe Text
    namePlace = placeInName (bfName source)
    candidatesFor :: Text -> [(BiosphereFlow, NonEmpty Rule)]
    candidatesFor name = M.elems (M.fromListWith merge [(bfId f, (f, rule :| [])) | (rule, f) <- reached name, samePlaceNamed f])
    -- A target whose name ends in a place is the source only if the source's
    -- name ends in the same: "Ammonia, DE" is never "Ammonia, FR", nor "Ammonia".
    samePlaceNamed :: BiosphereFlow -> Bool
    samePlaceNamed f = maybe True ((== namePlace) . Just) (placeInName (bfName f))
    merge :: (BiosphereFlow, NonEmpty Rule) -> (BiosphereFlow, NonEmpty Rule) -> (BiosphereFlow, NonEmpty Rule)
    merge (f, a) (_, b) = (f, NE.sort (NE.nub (a <> b)))
    reached :: Text -> [(Rule, BiosphereFlow)]
    reached name =
        [(SameId, f) | f <- maybeToList (M.lookup (bfId source) (rcById ctx))]
            <> [(SameName, f) | f <- byName (normalizeName name)]
            <> [(SameCAS, f) | cas <- maybeToList (validCas (bfCAS source)), f <- foldMap NE.toList (M.lookup cas (rcByCAS ctx)), sameSubstance name f]
            <> [(SynonymPair, f) | (other, dir) <- fromMaybe [] (M.lookup (normalizeName name) (rcPairs ctx)), allows dir, f <- byName other]
    byName :: Text -> [BiosphereFlow]
    byName n = foldMap NE.toList (M.lookup n (rcByName ctx))
    direction :: FlowDirection
    direction = if fmap compartmentName (bfCompartment source) == Just NaturalResource then Input else Output
    allows :: BridgeDirection -> Bool
    allows = \case
        BridgeBoth -> True
        BridgeInput -> direction == Input
        BridgeOutput -> direction == Output
    -- The guard the method mapping keeps for CAS numbers several substances
    -- share (fossil and biogenic methane): two names the table files apart
    -- are two substances.
    sameSubstance :: Text -> BiosphereFlow -> Bool
    sameSubstance name f = case (substanceOf name, substanceOf (bfName f)) of
        (Just a, Just b) -> a == b
        _ -> True
    substanceOf :: Text -> Maybe Int
    substanceOf = lookupSynonymGroup (viewFor direction (rcSynonyms ctx))
    settle :: (BiosphereFlow -> Place) -> [(BiosphereFlow, NonEmpty Rule)] -> Match
    settle placed found = case sortOn (bfName . fst) found of
        [] -> Unmatched NoCandidate
        [(f, rules)] -> Matched f rules (placed f) Alone
        (a, _) : (b, _) : more -> fromMaybe (Unmatched (Several a b (map fst more))) (byFactors placed found)
    -- Several targets qualify. Only those the source's name reached are looked
    -- at, else those a synonym pair reached: a name outweighs the rest, and a
    -- CAS number alone may join a family (fossil and biogenic carbon dioxide)
    -- whose factors tell the members apart, not which one the source is.
    -- Among them, the one the target's methods characterise, if only one is;
    -- when several are and their factors agree, any of them gives every score
    -- the same, and the source's own identifier is taken, else its own
    -- spelling, else the smallest identifier.
    byFactors :: (BiosphereFlow -> Place) -> [(BiosphereFlow, NonEmpty Rule)] -> Maybe Match
    byFactors placed found
        | M.null (rcFactors ctx) = Nothing
        | otherwise = case sortOn pickOrder characterised of
            [] -> Nothing
            [(f, rules, _)] -> taken f rules Characterised
            (f, rules, row) : rest
                | all (\(_, _, other) -> sameFactors row other) rest -> taken f rules SameFactors
                | otherwise -> Nothing
      where
        proven :: [(BiosphereFlow, NonEmpty Rule)]
        proven = case filter (elem SameName . snd) found of
            [] -> filter (elem SynonymPair . snd) found
            bearers -> bearers
        characterised :: [(BiosphereFlow, NonEmpty Rule, FactorRow)]
        characterised = [(f, rules, row) | (f, rules) <- proven, Just row <- [M.lookup (bfId f) (rcFactors ctx)]]
        pickOrder :: (BiosphereFlow, NonEmpty Rule, FactorRow) -> (Bool, Bool, UUID)
        pickOrder (f, rules, _) = (SameId `notElem` rules, bfName f /= searched, bfId f)
        taken :: BiosphereFlow -> NonEmpty Rule -> (NonEmpty BiosphereFlow -> Settled) -> Maybe Match
        taken f rules how = Matched f rules (placed f) . how <$> NE.nonEmpty [o | (o, _) <- sortOn (bfName . fst) found, bfId o /= bfId f]
    sameFactors :: FactorRow -> FactorRow -> Bool
    sameFactors a b = M.keysSet a == M.keysSet b && and (M.intersectionWith close a b)
    close :: Double -> Double -> Bool
    close x y = abs (x - y) <= 1.0e-6 * max (abs x) (abs y)
    placeOf :: BiosphereFlow -> BiosphereFlow -> Place
    placeOf a b = if rawPlace a == rawPlace b then SamePlace else Respelt
    rawPlace :: BiosphereFlow -> (Maybe Medium, Maybe Text)
    rawPlace f = (compartmentName <$> bfCompartment f, T.toLower . T.strip <$> (compartmentSub =<< bfCompartment f))

-- | What the report says of a source flow, once every line's unit is converted.
data Decision
    = Renamed
        { rnTarget :: BiosphereFlow
        -- ^ Stated in the unit its renamed lines are written in.
        , rnTargetUnit :: Text
        , rnUnitFactors :: M.Map Text Double
        -- ^ Each unit a line of the source flow is written in, and its factor into the target's unit.
        , rnRules :: NonEmpty Rule
        , rnPlace :: Place
        , rnSettled :: Settled
        , rnTargetList :: Text
        -- ^ The target the flow was renamed after.
        , rnNamePlace :: Maybe Text
        -- ^ The place the source's name ends in, which its lines now state ('namePlaceCarried').
        }
    | Kept Kept
    deriving (Show)

-- | A target that could not hold a flow, which was then asked of the next one.
data Passed = Passed
    { psTarget :: !Text
    , psWhy :: !Kept
    }
    deriving (Show)

-- | One elementary flow some line of the database uses, and what became of it.
data ReportRow = ReportRow
    { rrSource :: BiosphereFlow
    , rrSourceUnit :: Text
    -- ^ The flow's own unit.
    , rrDecision :: Decision
    , rrPassed :: [Passed]
    -- ^ The targets passed over before the decision, in target order.
    }
    deriving (Show)

{- | What the targets, asked in order, answer for one flow. Only ambiguity
stops the search: a target that cannot hold the flow passes it on, and an
offer keeps the rest of the targets for when its identifier proves held.
-}
data Route
    = -- | Why the flow keeps its name: ambiguity, or the last target's reason.
      Stopped Kept
    | PassedOn Passed Route
    | -- | The target's name, the renaming it offers, and the targets after it.
      Offered Text Decision Move (Maybe Route)

-- | The offer a route takes, or why the flow keeps its name, with the targets passed over before.
outcome :: Route -> (Either Kept (Decision, Move), [Passed])
outcome = \case
    Stopped why -> (Left why, [])
    PassedOn p rest -> (p :) <$> outcome rest
    Offered _ d mv _ -> (Right (d, mv), [])

{- | Pass a route's offer on to the next target when another flow holds the
offered identifier, as @holder@ says from the offer's target and how many
targets came before it; with no target after it, the flow keeps its name.
-}
turnBack :: (Int -> BiosphereFlow -> Maybe BiosphereFlow) -> Route -> Route
turnBack holder = go 0
  where
    go :: Int -> Route -> Route
    go depth = \case
        Stopped why -> Stopped why
        PassedOn p rest -> PassedOn p (go (depth + 1) rest)
        offer@(Offered name _ mv later) -> case holder depth (mvTarget mv) of
            Just held -> let why = TargetIdHeld held in maybe (Stopped why) (PassedOn (Passed name why)) later
            Nothing -> offer

{- | Whether a target's reason for not renaming a flow sends it on to the next
target. Doubt about which flow it is never does: a later target cannot settle
which of two flows the earlier one meant.
-}
passesOn :: Kept -> Bool
passesOn = \case
    Several{} -> False
    NoCandidate -> True
    UnknownConversion{} -> True
    TargetUnitUnknown -> True
    TargetIdHeld _ -> True
    NoSimaProSpelling _ -> True
    PlaceNotWritten _ -> True
    LinePlaceApart _ _ -> True

{- | The place a source's name ends in that its target's name lacks, which
the renamed lines must then state for scoring to read them where it did.
-}
namePlaceCarried :: BiosphereFlow -> BiosphereFlow -> Maybe Text
namePlaceCarried source t = case placeInName (bfName source) of
    Just p | placeInName (bfName t) /= Just p -> Just p
    _ -> Nothing

-- | What 'renameElementaryFlows' gives.
data RenamingOutcome = RenamingOutcome
    { roWritten :: !SimpleDatabase
    -- ^ The database, its renamed flows' lines pointing at their targets.
    , roReport :: ![ReportRow]
    -- ^ One row per flow, in source name order.
    , roDecisions :: !Renaming
    -- ^ The decisions, to write another view of the same lines alike.
    }

{- | What 'renameElementaryFlows' decides, apart from the database it decides
on: which flow goes to which target, in which unit, and each line unit's
factor, so that the same decisions write another view of the same lines (an
aggregated inventory, the database at a scenario's values).
-}
newtype Renaming = Renaming (M.Map UUID Move)

{- | Where a renamed flow's lines go: the target, its unit, each line unit's
factor into it, and the place its lines that state none take.
-}
data Move = Move
    { mvTarget :: !BiosphereFlow
    , mvUnit :: !Unit
    , mvFactors :: !(M.Map UUID Double)
    , mvNamePlace :: !(Maybe Text)
    }

-- | The report's name beside the export.
renamingFile :: FilePath
renamingFile = "FLOW-RENAMING.csv"

{- | Every elementary flow some line uses, renamed into its one target or kept,
with one report row per flow in source name order. The targets are asked in
order: the flow takes the first that gives it exactly one candidate it can be
written in, or tells one from the others by its factors; two candidates in one
target it cannot tell apart keep it, whatever the next would say.

A renamed flow's lines point at the target and are written in its unit, each
converted by its own unit's factor: a flow's lines may be stated in several
units. When one line's unit does not convert, the whole flow keeps its name,
since half its lines under another flow would split one substance in two. A
target never overwrites a flow that keeps its name and holds the target's
identifier, nor the flow an earlier target gave that identifier to: the flows
heading there go on to the next target, or keep theirs.

The format written says which places a line can state ('PlaceNotWritten').
-}
renameElementaryFlows :: (Text -> Bool) -> NonEmpty RenameContext -> SimpleDatabase -> RenamingOutcome
renameElementaryFlows writesPlace contexts sdb =
    RenamingOutcome
        { roWritten = movedBy moves sdb
        , roReport = sortOn (bfName . rrSource) [ReportRow f (unitNameOf (bfUnitId f)) (either Kept fst d) passed | (f, (d, passed)) <- M.elems settled]
        , roDecisions = Renaming moves
        }
  where
    settled :: M.Map UUID (BiosphereFlow, (Either Kept (Decision, Move), [Passed]))
    settled = M.map (fmap outcome) (withoutClashes (M.mapMaybeWithKey (\fid us -> (\f -> (f, route contexts f us)) <$> M.lookup fid (sdbBioFlows sdb)) lineUnits))
    moves :: M.Map UUID Move
    moves = M.mapMaybe (either (const Nothing) (Just . snd) . fst . snd) settled

    -- Every unit the lines of each flow are written in.
    lineUnits :: M.Map UUID (S.Set UUID)
    lineUnits = M.fromListWith S.union [(flow, S.singleton unit) | act <- M.elems (sdbActivities sdb), BiosphereExchange{bioFlowId = flow, bioUnitId = unit} <- exchanges act]

    -- The places the lines of each flow state of their own, for the flows that state any.
    statedPlaces :: M.Map UUID (S.Set Text)
    statedPlaces = M.fromListWith S.union [(flow, S.singleton code) | act <- M.elems (sdbActivities sdb), BiosphereExchange{bioFlowId = flow, bioLocation = LocationCode code} <- exchanges act]

    -- Later targets are asked only when an earlier one passes the flow on.
    route :: NonEmpty RenameContext -> BiosphereFlow -> S.Set UUID -> Route
    route (ctx :| rest) f us = case decide ctx f us of
        Left why
            | passesOn why, Just more <- NE.nonEmpty rest -> PassedOn (Passed (rcName ctx) why) (next more)
            | otherwise -> Stopped why
        Right (d, mv) -> Offered (rcName ctx) d mv (next <$> NE.nonEmpty rest)
      where
        next :: NonEmpty RenameContext -> Route
        next more = route more f us

    decide :: RenameContext -> BiosphereFlow -> S.Set UUID -> Either Kept (Decision, Move)
    decide ctx f us = case decideRename ctx f of
        Unmatched why -> Left why
        Matched t rules place how -> do
            let carried = namePlaceCarried f t
            case carried of
                Just p
                    | not (writesPlace p) || readExchangeLocation p /= LocationCode p -> Left (PlaceNotWritten p)
                    -- A line stating the name's place is read there either way.
                    | Just others <- NE.nonEmpty (S.toAscList (S.delete p (M.findWithDefault S.empty (bfId f) statedPlaces))) -> Left (LinePlaceApart p others)
                _ -> Right ()
            stated <- maybe (Left TargetUnitUnknown) Right (M.lookup (bfUnitId t) (rcTargetUnits ctx))
            factors <- traverse (\uid -> (,) uid <$> factorInto ctx [f, t] (unitName stated) uid) (S.toAscList us)
            -- The database's own unit of that name, else the first target's, so no unit is written twice.
            let written = M.findWithDefault stated (unitName stated) unitsByName
                target' = t{bfUnitId = unitId written}
            pure
                ( Renamed target' (unitName written) (M.fromListWith (\_ kept -> kept) [(unitNameOf uid, k) | (uid, k) <- factors]) rules place how (rcName ctx) carried
                , Move target' written (M.fromDistinctAscList factors) carried
                )

    -- A line of another dimension than the target (water in kg against m3)
    -- crosses through the density scoring reads for the source's name, or
    -- else the target's.
    factorInto :: RenameContext -> [BiosphereFlow] -> Text -> UUID -> Either Kept Double
    factorInto ctx named targetUnit uid =
        maybe (Left (UnknownConversion lineUnit targetUnit)) Right $
            sameDimension lineUnit targetUnit
                <|> asum [densityFactor d | d <- mapMaybe (lookupEnergyDensity (rcDensities ctx) . bfName) named]
      where
        lineUnit = unitNameOf uid
        sameDimension :: Text -> Text -> Maybe Double
        sameDimension from to
            | unitKey cfg from == unitKey cfg to = Just 1
            | otherwise = convertUnit cfg from to 1
        cfg :: UnitConfig
        cfg = rcUnitConfig ctx
        -- A zero density would divide, and a negative one silently flip the sign.
        densityFactor :: EnergyDensity -> Maybe Double
        densityFactor (EnergyDensity value perUnit ofUnit)
            | value > 0 =
                ((\a b -> a * value * b) <$> sameDimension lineUnit ofUnit <*> sameDimension perUnit targetUnit)
                    <|> ((\a b -> a / value * b) <$> sameDimension lineUnit perUnit <*> sameDimension ofUnit targetUnit)
            | otherwise = Nothing

    -- Turning back the flows heading to a held identifier spends one offer of
    -- each, and offers only ever end, so the rounds end.
    withoutClashes :: M.Map UUID (BiosphereFlow, Route) -> M.Map UUID (BiosphereFlow, Route)
    withoutClashes routes
        | any (heading . snd) routes = withoutClashes (M.map (fmap (turnBack holder)) routes)
        | otherwise = routes
      where
        held :: S.Set UUID
        held = M.keysSet (sdbBioFlows sdb) `S.difference` M.keysSet (M.filter (isRight . fst . outcome . snd) routes)

        -- Each identifier offered, with the earliest target offering it and its flow there.
        claims :: M.Map UUID (Int, BiosphereFlow)
        claims = M.fromListWith (\a b -> if fst a <= fst b then a else b) [(bfId (mvTarget mv), (length passed, mvTarget mv)) | (_, r) <- M.elems routes, (Right (_, mv), passed) <- [outcome r]]

        -- A kept flow holds its identifier; an earlier target's other flow holds the one it was offered under.
        holder :: Int -> BiosphereFlow -> Maybe BiosphereFlow
        holder depth t
            | S.member (bfId t) held = Just t
            | Just (earlier, other) <- M.lookup (bfId t) claims, earlier < depth, writtenAs other /= writtenAs t = Just other
            | otherwise = Nothing

        -- What a format writes of a flow under its identifier.
        writtenAs :: BiosphereFlow -> (Text, Maybe Compartment, UUID)
        writtenAs t = (bfName t, bfCompartment t, bfUnitId t)

        heading :: Route -> Bool
        heading r = case outcome r of
            (Right (_, mv), passed) -> isJust (holder (length passed) (mvTarget mv))
            (Left _, _) -> False

    unitNameOf uid = maybe (UUID.toText uid) unitName (M.lookup uid (sdbUnits sdb))
    unitsByName = M.fromListWith (\_ kept -> kept) [(unitName u, u) | u <- M.elems (sdbUnits sdb) <> concatMap (M.elems . rcTargetUnits) (NE.toList contexts)]

{- | The lines of the flows moved pointing at their targets, each converted by
its unit's factor, and the targets and their units in the tables. The factors
are those of every unit the lines are written in, as 'renamed' checks for a
database the moves were not decided on.
-}
movedBy :: M.Map UUID Move -> SimpleDatabase -> SimpleDatabase
movedBy moves sdb =
    sdb
        { sdbActivities = M.map rewritten (sdbActivities sdb)
        , sdbBioFlows = foldr (\mv -> M.insert (bfId (mvTarget mv)) (mvTarget mv)) (M.withoutKeys (sdbBioFlows sdb) (M.keysSet moves)) moves
        , sdbUnits = foldr (\mv -> M.insertWith (\_ kept -> kept) (unitId (mvUnit mv)) (mvUnit mv)) (sdbUnits sdb) moves
        }
  where
    rewritten :: Activity -> Activity
    rewritten act
        | any (`M.member` moves) (exchangeFlowIds act) = act{activityLines = packExchanges (map moved (exchanges act))}
        | otherwise = act
    moved :: Exchange -> Exchange
    moved ex@BiosphereExchange{bioFlowId = fid, bioUnitId = uid}
        | Just mv <- M.lookup fid moves =
            let pointed = ex{bioFlowId = bfId (mvTarget mv), bioUnitId = unitId (mvUnit mv), bioLocation = placed (mvNamePlace mv) (bioLocation ex)}
             in case M.lookup uid (mvFactors mv) of
                    Just k | k /= 1 -> scaleExchange k pointed
                    _ -> pointed
    moved ex = ex
    -- Scoring read a line that states none, or the globe, at the name's place.
    placed :: Maybe Text -> ExchangeLocation -> ExchangeLocation
    placed (Just p) = \case
        LocationNone -> readExchangeLocation p
        LocationGlobal -> readExchangeLocation p
        own@(LocationCode _) -> own
    placed Nothing = id

{- | Another view of the lines the renaming was decided on (the database at a
scenario's values) written under the same decisions, never decided again on a
part of its flows. Refused, naming the flow, when one of its lines is in a unit
the decisions give no factor for.
-}
renamed :: Renaming -> SimpleDatabase -> Either Text SimpleDatabase
renamed (Renaming moves) sdb = case unconverted of
    [] -> Right (movedBy moves sdb)
    fid : _ -> Left ("The flow " <> maybe (UUID.toText fid) bfName (M.lookup fid (sdbBioFlows sdb)) <> " has a line in a unit its renaming gives no factor for.")
  where
    unconverted :: [UUID]
    unconverted = [fid | act <- M.elems (sdbActivities sdb), BiosphereExchange{bioFlowId = fid, bioUnitId = uid} <- exchanges act, Just mv <- [M.lookup fid moves], not (M.member uid (mvFactors mv))]

{- | An inventory by row, summed over lines whatever their unit, under the
same decisions: each renamed flow under its target, at the same place, times
the factor its lines share, and two flows going to one target summed. Refused, with the flows, when
a flow it holds an amount of has lines in units of different factors, since
their sum is then in no one unit. The decisions know the units of the flow's
lines in the whole database, not in the chain the inventory sums, so a chain
whose own lines share one unit is refused too: the inventory cannot tell. A
zero amount holds none of the flow, and is never refused.
-}
inventoryRenamed :: Renaming -> M.Map BioRow Double -> Either (NonEmpty UUID) (M.Map BioRow Double)
inventoryRenamed (Renaming moves) inventory = case NE.nonEmpty (lefts moved) of
    Just mixed -> Left mixed
    Nothing -> Right (M.fromListWith (+) (rights moved))
  where
    moved :: [Either UUID (BioRow, Double)]
    moved = [maybe (Right (row, amount)) (into row amount) (M.lookup (brFlow row) moves) | (row, amount) <- M.toList inventory, amount /= 0]
    into :: BioRow -> Double -> Move -> Either UUID (BioRow, Double)
    into row amount mv = case S.toList (S.fromList (M.elems (mvFactors mv))) of
        [k] -> Right (row{brFlow = bfId (mvTarget mv)}, amount * k)
        _ -> Left (brFlow row)

-- | The report, one row per flow: what it was renamed into and why, or why it kept its name.
renamingReportCSV :: [ReportRow] -> BL.ByteString
renamingReportCSV rows = Csv.encode (header : map row rows)
  where
    header :: [Text]
    header =
        [ "source_name"
        , "source_compartment"
        , "source_subcompartment"
        , "source_unit"
        , "target_name"
        , "target_compartment"
        , "target_subcompartment"
        , "target_unit"
        , "target_id"
        , "target_list"
        , "unit_factors"
        , "rules"
        , "place"
        , "kept_because"
        , "passed_over"
        , "candidates"
        , "name_place"
        ]
    row (ReportRow source sourceUnit decision passed) =
        [bfName source, medium source, sub source, sourceUnit] <> case decision of
            Renamed t unit factors rules place settled list namePlace ->
                [ bfName t
                , medium t
                , sub t
                , unit
                , UUID.toText (bfId t)
                , list
                , T.intercalate ";" [u <> "=" <> number k | (u, k) <- M.toList factors]
                , T.intercalate ";" (map ruleText (NE.toList rules) <> settledText settled)
                , placeText place
                , ""
                , passedOver
                , case settled of
                    Alone -> ""
                    Characterised others -> named (NE.toList others)
                    SameFactors others -> named (NE.toList others)
                , fromMaybe "" namePlace
                ]
            -- A line unit that does not convert is written with no factor.
            Kept (UnknownConversion from to) -> ["", "", "", to, "", "", from <> "=", "", "", keptText (UnknownConversion from to), passedOver, "", ""]
            Kept why -> replicate 9 "" <> [keptText why, passedOver, candidatesOf why, placeKept why]
      where
        passedOver :: Text
        passedOver = T.intercalate ";" [psTarget p <> ": " <> keptText (psWhy p) | p <- passed]
    medium f = maybe "" (mediumText . compartmentName) (bfCompartment f)
    sub f = fromMaybe "" (compartmentSub =<< bfCompartment f)
    placeOf f = T.intercalate ", " (filter (not . T.null) [medium f, sub f])
    ruleText = \case
        SameId -> "id"
        SameName -> "name"
        SameCAS -> "cas"
        SynonymPair -> "synonym table"
    settledText = \case
        Alone -> []
        Characterised _ -> ["characterised"]
        SameFactors _ -> ["same factors"]
    placeText = \case
        SamePlace -> "same"
        Respelt -> "respelt"
        Widened -> "widened"
    keptText = \case
        NoCandidate -> "no candidate"
        Several{} -> "several candidates"
        UnknownConversion{} -> "unknown unit conversion"
        TargetUnitUnknown -> "target unit unknown"
        TargetIdHeld _ -> "target identifier held"
        NoSimaProSpelling _ -> "no SimaPro subcompartment"
        PlaceNotWritten _ -> "place not written"
        LinePlaceApart _ others -> "a line states another place: " <> T.intercalate ";" (NE.toList others)
    placeKept :: Kept -> Text
    placeKept = \case
        PlaceNotWritten p -> p
        LinePlaceApart p _ -> p
        NoCandidate -> ""
        Several{} -> ""
        UnknownConversion{} -> ""
        TargetUnitUnknown -> ""
        TargetIdHeld _ -> ""
        NoSimaProSpelling _ -> ""
    candidatesOf = \case
        Several a b more -> named (a : b : more)
        TargetIdHeld t -> named [t]
        NoCandidate -> ""
        UnknownConversion{} -> ""
        TargetUnitUnknown -> ""
        NoSimaProSpelling _ -> ""
        PlaceNotWritten _ -> ""
        LinePlaceApart _ _ -> ""
    named fs = T.intercalate ";" [bfName f <> " (" <> placeOf f <> ")" | f <- fs]
    number k = let written = T.pack (showFFloatTrim k) in fromMaybe written (T.stripSuffix ".0" written)
