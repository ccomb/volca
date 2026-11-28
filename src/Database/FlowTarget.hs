{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The elementary flows an export renames its own into: the flows of the tool
that will read the export, taken from a list of flows, from a loaded database,
an openLCA package of reference flows, or from what a loaded method collection
characterises. Whatever the source, the
renaming sees one set of flows with their identifier, name, place, unit and CAS
number.
-}
module Database.FlowTarget (
    FlowTarget (..),
    flowTargetFromMaster,
    flowTargetFromPackage,
    flowTargetFromDatabase,
    flowTargetFromCollection,
) where

import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID

import Data.Indexing (groupInOrder)
import EcoSpold.Parser1 (generateUnitUUID)
import EcoSpold.Parser2 (MasterFlow (..))
import Method.Mapping (isExclusionCF, isPatternCF)
import Method.Types (Method (..), MethodCF (..), MethodCollection (..))
import qualified Method.Types as MT
import qualified OlcaSchema.Package as P
import OlcaSchema.Parser (compartmentOf, flowUnit, referenceUnits)
import Types (BiosphereFlow (..), Compartment (..), Database (..), Unit (..), UnitDB, parseMedium)
import UnitConversion (UnitConfig, isKnownUnit)

data FlowTarget = FlowTarget
    { ftName :: !Text
    -- ^ The configured name the export request used.
    , ftFlows :: ![BiosphereFlow]
    , ftUnits :: !UnitDB
    -- ^ Every unit a flow of 'ftFlows' is stated in.
    , ftUnknownUnits :: !(S.Set UUID)
    {- ^ Flows whose stated unit is not one a flow is measured in: a method
    collection read from ILCD states the unit of its result there.
    -}
    }

-- | Why a flow of a list cannot be a target.
data LeftOut = NoMedium | NotAUUID | NoUnit
    deriving (Eq, Ord)

{- | The flows of a master data file, with one sentence per reason some were
left out: a compartment that names no medium, or an identifier that is not a
UUID, either of which would make a renamed flow say something the list never
said.
-}
flowTargetFromMaster :: Text -> [MasterFlow] -> (FlowTarget, [Text])
flowTargetFromMaster name masters =
    ( FlowTarget name flows (unitsOf (map mfUnit masters)) S.empty
    , leftOutSentences name leftOut
    )
  where
    (leftOut, flows) = partitionEithers (map fromMaster masters)
    fromMaster mf = case (UUID.fromText (mfId mf), parseMedium (mfCompartment mf)) of
        (Nothing, _) -> Left (NotAUUID, "\"" <> mfName mf <> "\", id \"" <> mfId mf <> "\"")
        (_, Left _) -> Left (NoMedium, "\"" <> mfName mf <> "\" at \"" <> mfCompartment mf <> "\"")
        (Just uuid, Right medium) ->
            Right
                BiosphereFlow
                    { bfId = uuid
                    , bfName = mfName mf
                    , bfUnitId = generateUnitUUID (mfUnit mf)
                    , bfSynonyms = M.empty
                    , bfCAS = mfCAS mf
                    , bfSubstanceId = Nothing
                    , bfCompartment = Just (Compartment medium (nonEmpty (mfSubcompartment mf)))
                    }

{- | The elementary flows of an openLCA package, as openLCA's own reference
flows are written: each placed by its category and stated in the reference unit
of its reference property. A flow with neither place nor unit is left out, and
said.
-}
flowTargetFromPackage :: Text -> P.Package -> (FlowTarget, [Text])
flowTargetFromPackage name pkg =
    (FlowTarget name flows (referenceUnits pkg) S.empty, leftOutSentences name leftOut)
  where
    (leftOut, flows) = partitionEithers [fromFlow f | f <- M.elems (P.pkFlows pkg), P.flType f == P.ElementaryFlow]
    fromFlow f = case (compartmentOf (P.flCategory f), flowUnit pkg f) of
        (Nothing, _) -> Left (NoMedium, "\"" <> P.flName f <> "\" at \"" <> P.flCategory f <> "\"")
        (_, Nothing) -> Left (NoUnit, "\"" <> P.flName f <> "\"")
        (Just place, Just unit) -> Right (BiosphereFlow (P.flId f) (P.flName f) unit M.empty (P.flCas f) Nothing (Just place))

-- | One sentence per reason flows of a list were left out, with one of them for example.
leftOutSentences :: Text -> [(LeftOut, Text)] -> [Text]
leftOutSentences name leftOut =
    [ T.pack (show (length examples)) <> " flows of " <> name <> " are left out: " <> reason why <> " (for example " <> example <> ")."
    | (why, examples@(example :| _)) <- M.toList (groupInOrder leftOut)
    ]
  where
    reason = \case
        NoMedium -> "their compartment names no medium"
        NotAUUID -> "their identifier is not a UUID"
        NoUnit -> "their reference property has no unit"

-- | A loaded database's flows and units as they are.
flowTargetFromDatabase :: Text -> Database -> FlowTarget
flowTargetFromDatabase name db = FlowTarget name (M.elems (dbBioFlows db)) (dbUnits db) S.empty

{- | One flow per identifier a method collection characterises, named, placed
and stated as the first of its factors writes it. Pattern and exclusion rows
characterise families of flows, not a flow, and give none.
-}
flowTargetFromCollection :: UnitConfig -> Text -> MethodCollection -> FlowTarget
flowTargetFromCollection cfg name collection =
    FlowTarget
        { ftName = name
        , ftFlows = map toFlow (M.elems firstById)
        , ftUnits = unitsOf (map mcfUnit (M.elems firstById))
        , ftUnknownUnits = M.keysSet (M.filter (not . isKnownUnit cfg . mcfUnit) firstById)
        }
  where
    firstById =
        M.fromListWith
            (\_ first' -> first')
            [ (mcfFlowRef cf, cf)
            | m <- mcMethods collection
            , cf <- methodFactors m
            , not (isExclusionCF cf || isPatternCF cf)
            ]
    toFlow cf =
        BiosphereFlow
            { bfId = mcfFlowRef cf
            , bfName = mcfFlowName cf
            , bfUnitId = generateUnitUUID (mcfUnit cf)
            , bfSynonyms = M.empty
            , bfCAS = mcfCAS cf
            , bfSubstanceId = Nothing
            , bfCompartment = mcfCompartment cf >>= placed
            }
    -- A qualifier stays in the subcompartment, as databases write it
    -- (@groundwater, long-term@), so a long-term target is never taken for
    -- the place without it.
    placed (MT.Compartment medium sub qualifier) =
        either (const Nothing) (\m -> Just (Compartment m (nonEmpty (T.intercalate ", " (filter (not . T.null) [sub, qualifier]))))) (parseMedium medium)

unitsOf :: [Text] -> UnitDB
unitsOf names = M.fromList [(generateUnitUUID u, Unit (generateUnitUUID u) u u "") | u <- names]

nonEmpty :: Text -> Maybe Text
nonEmpty t = if T.null (T.strip t) then Nothing else Just t
