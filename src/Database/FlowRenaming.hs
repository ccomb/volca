{-# LANGUAGE LambdaCase #-}

{- | Which flow of a target list a source elementary flow is the same as.

A flow is renamed only on proof of identity, and only when the proof points at
exactly one target: the same identifier, the same name, the same CAS number for
the same substance, or one row of the built-in synonym table joining the two
names. The target must sit at the source's place, spelt through the @same@ rows
of the compartment table; when the target list has no flow at all at that
place, at the place a @within@ row says contains it. An @if_absent@ row lends a
factor between two places neither of which contains the other, so it never
moves a flow: a groundwater emission written « surface water » would tell the
reading tool it went to a river.
-}
module Database.FlowRenaming (
    RenameContext,
    renameContext,
    decideRename,
    Rule (..),
    Place (..),
    Kept (..),
    Match (..),
) where

import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)

import Data.Indexing (groupInOrder)
import Database.FlowTarget (FlowTarget (..))
import Method.Mapping (flowMediumSub, viewFor)
import Method.Types (CompartmentMap (..), FlowDirection (..), Subcompartment (..))
import SubstanceRegistry (nonEmptyCAS)
import SynonymDB (BridgeDirection (..), SynEdge (..), SynonymDB, lookupSynonymGroup, normalizeName, synEdges)
import Types (BiosphereFlow (..), Compartment (..), Medium (..))
import UnitConversion (UnitConfig)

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

-- | The identity and place of a source flow's one target, or why there is none.
data Match
    = Matched {mTarget :: BiosphereFlow, mRules :: NonEmpty Rule, mPlace :: Place}
    | Unmatched Kept

-- | A target list indexed for the decision.
data RenameContext = RenameContext
    { rcCompartments :: !CompartmentMap
    , rcSynonyms :: !SynonymDB
    , rcUnknownUnits :: !(S.Set UUID)
    , rcById :: !(M.Map UUID BiosphereFlow)
    , rcByName :: !(M.Map Text (NonEmpty BiosphereFlow))
    , rcByCAS :: !(M.Map Text (NonEmpty BiosphereFlow))
    , rcPairs :: !(M.Map Text [(Text, BridgeDirection)])
    , rcPlaces :: !(S.Set (Maybe Medium, Subcompartment))
    }

{- | Index a target list. The synonym table is the built-in one: an uploaded or
auto-extracted set may join names a method can share a factor across, which
proves no identity.
-}
renameContext :: UnitConfig -> CompartmentMap -> SynonymDB -> FlowTarget -> RenameContext
renameContext _ cmap syn target =
    RenameContext
        { rcCompartments = cmap
        , rcSynonyms = syn
        , rcUnknownUnits = ftUnknownUnits target
        , rcById = M.fromList [(bfId f, f) | f <- flows]
        , rcByName = groupInOrder [(normalizeName (bfName f), f) | f <- flows]
        , rcByCAS = groupInOrder [(cas, f) | f <- flows, cas <- maybeToList (bfCAS f >>= nonEmptyCAS)]
        , rcPairs = M.fromListWith (<>) (concat [[(seA e, [(seB e, seDir e)]), (seB e, [(seA e, seDir e)])] | e <- synEdges syn])
        , rcPlaces = S.fromList (map (flowMediumSub cmap) flows)
        }
  where
    flows = ftFlows target

-- | The one target a source flow is the same as, or why it keeps its name.
decideRename :: RenameContext -> BiosphereFlow -> Match
decideRename ctx source = case bfCompartment source of
    Nothing -> Unmatched NoCandidate
    Just _
        | not (null exact) -> settle (placeOf source) exact
        | S.notMember place (rcPlaces ctx)
        , Just wider <- widened ->
            settle (const Widened) [c | c@(f, _) <- candidates, flowMediumSub cmap f == wider]
        | otherwise -> Unmatched NoCandidate
  where
    cmap = rcCompartments ctx
    place = flowMediumSub cmap source
    exact = [c | c@(f, _) <- candidates, flowMediumSub cmap f == place]
    widened = case place of
        (Just medium, sub) -> (,) (Just medium) <$> M.lookup (medium, sub) (cmWithin cmap)
        _ -> Nothing
    candidates = M.elems (M.fromListWith merge [(bfId f, (f, rule :| [])) | (rule, f) <- reached])
    merge (f, a) (_, b) = (f, NE.sort (NE.nub (a <> b)))
    reached =
        [(SameId, f) | f <- maybeToList (M.lookup (bfId source) (rcById ctx))]
            <> [(SameName, f) | f <- byName (normalizeName (bfName source))]
            <> [(SameCAS, f) | cas <- maybeToList (bfCAS source >>= nonEmptyCAS), f <- foldMap NE.toList (M.lookup cas (rcByCAS ctx)), sameSubstance f]
            <> [(SynonymPair, f) | (other, dir) <- fromMaybe [] (M.lookup (normalizeName (bfName source)) (rcPairs ctx)), allows dir, f <- byName other]
    byName n = foldMap NE.toList (M.lookup n (rcByName ctx))
    direction = if fmap compartmentName (bfCompartment source) == Just NaturalResource then Input else Output
    allows = \case
        BridgeBoth -> True
        BridgeInput -> direction == Input
        BridgeOutput -> direction == Output
    -- The guard the method mapping keeps for CAS numbers several substances
    -- share (fossil and biogenic methane): two names the table files apart
    -- are two substances.
    sameSubstance f = case (substanceOf (bfName source), substanceOf (bfName f)) of
        (Just a, Just b) -> a == b
        _ -> True
    substanceOf = lookupSynonymGroup (viewFor direction (rcSynonyms ctx))
    settle placed found = case sortOn (bfName . fst) found of
        [] -> Unmatched NoCandidate
        [(f, rules)]
            | S.member (bfId f) (rcUnknownUnits ctx) -> Unmatched TargetUnitUnknown
            | otherwise -> Matched f rules (placed f)
        (a, _) : (b, _) : more -> Unmatched (Several a b (map fst more))
    placeOf a b = if rawPlace a == rawPlace b then SamePlace else Respelt
    rawPlace f = (compartmentName <$> bfCompartment f, T.toLower . T.strip <$> (compartmentSub =<< bfCompartment f))
