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
    Subcompartments (..),
    FactorKey (..),
    FactorRow,
    factorRows,
    readPackageFactors,
    flowTargetFromMaster,
    flowTargetFromPackage,
    flowTargetFromDatabase,
    flowTargetsFromCollection,
    inAskingOrder,
    flowTargetFromSimaPro,
    simaProFlowId,
) where

import Control.Monad (foldM)
import qualified Data.ByteString as BS
import Data.Either (partitionEithers)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)

import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID

import Data.Indexing (groupInOrder)
import EcoSpold.Parser1 (generateUnitUUID)
import EcoSpold.Parser2 (MasterFlow (..))
import Method.Mapping (isExclusionCF, isPatternCF)
import Method.Parser.OlcaSchema (parseOlcaImpactCategoryBytes)
import Method.Types (CompartmentMap, Method (..), MethodCF (..), MethodCollection (..), PackageFlow (..), flowUnitIn, pfElementary)
import qualified Method.Types as MT
import qualified OlcaSchema.Package as P
import OlcaSchema.Parser (compartmentOf, flowUnit, referenceUnits)
import SimaPro.Parser (generateFlowUUID, normalizeSimaProCompartment)
import SimaPro.Substances (SimaProSubstance (..), SubstanceList (..), UnreadSection (..))
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Types (BiosphereFlow (..), Compartment (..), Database (..), Medium, Unit (..), UnitDB, mediumText, parseMedium)
import UnitConversion (UnitConfig, isKnownUnit)

data FlowTarget = FlowTarget
    { ftName :: !Text
    -- ^ How the export's report and warnings name the target.
    , ftFlows :: ![BiosphereFlow]
    , ftUnits :: !UnitDB
    {- ^ Every unit a flow of 'ftFlows' is measured in, and only those the
    engine knows: a flow renamed into another would be written in no unit a
    reader knows.
    -}
    , ftLeftOut :: ![Text]
    -- ^ One sentence per reason flows of the source were left out.
    , ftSubcompartments :: !Subcompartments
    , ftFactors :: !(M.Map UUID FactorRow)
    {- ^ The factors the target's methods give each of its flows; empty for a
    target that holds no method. Two flows that qualify alike are told apart by
    them, when the choice changes no score the target's methods give.
    -}
    }

{- | Which factor of a flow: its method, the place it applies to (none for the
factor that applies everywhere), and the unit of the flow it is stated per. A
factor for France alone is not the factor for everywhere, whatever its value.
-}
data FactorKey = FactorKey
    { fkMethod :: !UUID
    , fkPlace :: !(Maybe Text)
    , fkUnit :: !Text
    }
    deriving (Eq, Ord, Show)

{- | A flow's factors. A zero written for everywhere counts in no score, as one
not written, and is left out; a zero written for a place is kept, since there
it stands in for the factor for everywhere.
-}
type FactorRow = M.Map FactorKey Double

{- | Each flow's factors in some methods, patterns and exclusions aside, which
characterise families of flows, not a flow, given the unit of the flow a factor
applies to. A factor whose flow's unit is unknown is stated per nothing two
flows could share, and is left out.
-}
factorRows :: (MethodCF -> Maybe Text) -> [Method] -> M.Map UUID FactorRow
factorRows unitOf methods =
    M.fromListWith
        M.union
        [ (mcfFlowRef cf, M.singleton (FactorKey (methodId m) (mcfConsumerLocation cf) unit) (mcfValue cf))
        | m <- methods
        , cf <- methodFactors m
        , mcfValue cf /= 0 || isJust (mcfConsumerLocation cf)
        , not (isExclusionCF cf || isPatternCF cf)
        , Just unit <- [unitOf cf]
        ]

{- | The factors of the impact categories an extracted openLCA package holds,
none if it holds none. Each file is folded into the table as soon as it is
read, so the categories are never all held at once. A file that cannot be read
is said, by name.
-}
readPackageFactors :: FilePath -> IO (Either Text (M.Map UUID FactorRow))
readPackageFactors dir = do
    let folder = dir </> "lcia_categories"
    present <- doesDirectoryExist folder
    files <- if present then sort . filter ((== ".json") . takeExtension) <$> listDirectory folder else pure []
    foldM (add folder) (Right M.empty) files
  where
    add :: FilePath -> Either Text (M.Map UUID FactorRow) -> FilePath -> IO (Either Text (M.Map UUID FactorRow))
    add _ failed@(Left _) _ = pure failed
    add folder (Right table) file = do
        bytes <- BS.readFile (folder </> file)
        pure $ case parseOlcaImpactCategoryBytes bytes of
            Left e -> Left ("the impact category " <> T.pack file <> " cannot be read: " <> T.pack e)
            Right category -> let table' = M.unionWith M.union table (factorRows (Just . mcfUnit) [category]) in table' `seq` Right table'

-- | Where a flow of the target sits, against the place of a source flow it can be.
data Subcompartments
    = -- | At one place: the source's, spelt another way, or one containing it.
      AtTheirPlace
    | {- | Anywhere in its medium, as SimaPro lets a substance be written at
      any subcompartment of its compartment: the renamed flow keeps the
      source's place, in SimaPro's word for it, keyed by the place as the
      compartment table makes it canonical. A place with no word keeps the
      flow's source name.
      -}
      AnyOfTheirMedium (M.Map (Medium, MT.Subcompartment) Text)
    deriving (Eq, Show)

-- | Why a flow of a list cannot be a target.
data LeftOut = NoMedium | NotAUUID | NoUnit
    deriving (Eq, Ord)

{- | The flows of a master data file, with one sentence per reason some were
left out: a compartment that names no medium, or an identifier that is not a
UUID, either of which would make a renamed flow say something the list never
said.
-}
flowTargetFromMaster :: Text -> [MasterFlow] -> FlowTarget
flowTargetFromMaster name masters =
    FlowTarget{ftName = name, ftFlows = flows, ftUnits = unitsOf (map mfUnit masters), ftLeftOut = leftOutSentences name leftOut, ftSubcompartments = AtTheirPlace, ftFactors = M.empty}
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
said. The factors are those of the impact categories the package holds, if any.
-}
flowTargetFromPackage :: Text -> M.Map UUID FactorRow -> P.Package -> FlowTarget
flowTargetFromPackage name factors pkg =
    FlowTarget{ftName = name, ftFlows = flows, ftUnits = referenceUnits pkg, ftLeftOut = leftOutSentences name leftOut, ftSubcompartments = AtTheirPlace, ftFactors = factors}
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
flowTargetFromDatabase name db = FlowTarget{ftName = name, ftFlows = M.elems (dbBioFlows db), ftUnits = dbUnits db, ftLeftOut = [], ftSubcompartments = AtTheirPlace, ftFactors = M.empty}

{- | The flows of a method collection, in two lists an export asks in turn.

First, one flow per identifier the collection characterises, named, placed
and stated as the first of its factors writes it, in the unit the collection
gives its flow ('flowUnitIn'), with its factors. Then, for a collection read
from an ILCD package, the package's other elementary flows, as their files
state them: the package is the flow list its tools read, charged or not. They
come second, so they only take a flow the charged ones leave with no
candidate: a flow renamed after a charged one keeps it, and a flow sharing
only a CAS number with one is never made doubtful by a namesake no category
charges.

A flow given no unit is left out, and said, as is one of an openLCA package.
Pattern and exclusion rows characterise families of flows, not a flow, and
give none. A flow is placed as scoring places it, through the compartment
table; one whose compartment still names no medium is left out, and said.
-}

{- | The lists of the targets an export names, in the order it asks them:
each target's first list in the order named, then the lists that come after
them. A package's other emissions and resources are thus asked only once every
target named passes a flow on: the flow list named after a method collection
still renames what it renamed before.
-}
inAskingOrder :: NonEmpty (NonEmpty FlowTarget) -> NonEmpty FlowTarget
inAskingOrder lists = fmap NE.head lists `NE.appendList` concatMap NE.tail (NE.toList lists)

flowTargetsFromCollection :: UnitConfig -> CompartmentMap -> Text -> MethodCollection -> NonEmpty FlowTarget
flowTargetsFromCollection cfg cmap name collection =
    targetOf name charged (factorRows (flowUnitIn collection) (mcMethods collection))
        :| [targetOf (name <> ", its other emissions and resources") uncharged M.empty | not (M.null uncharged)]
  where
    charged :: M.Map UUID PackageFlow
    charged = M.map fromFactor firstById
    uncharged :: M.Map UUID PackageFlow
    uncharged = pfElementary (mcPackageFlows collection) `M.difference` firstById
    targetOf :: Text -> M.Map UUID PackageFlow -> M.Map UUID FactorRow -> FlowTarget
    targetOf label described factors =
        let (leftOut, flows) = partitionEithers (map toFlow (M.toList described))
         in FlowTarget
                { ftName = label
                , ftFlows = flows
                , ftUnits = unitsOf (filter (isKnownUnit cfg) (mapMaybe pkUnit (M.elems described)))
                , ftLeftOut = leftOutSentences label leftOut
                , ftSubcompartments = AtTheirPlace
                , ftFactors = factors
                }
    fromFactor :: MethodCF -> PackageFlow
    fromFactor cf = PackageFlow (mcfFlowName cf) (mcfCompartment cf) (mcfCAS cf) (flowUnitIn collection cf)
    firstById :: M.Map UUID MethodCF
    firstById =
        M.fromListWith
            (\_ first' -> first')
            [ (mcfFlowRef cf, cf)
            | m <- mcMethods collection
            , cf <- methodFactors m
            , not (isExclusionCF cf || isPatternCF cf)
            ]
    toFlow :: (UUID, PackageFlow) -> Either (LeftOut, Text) BiosphereFlow
    toFlow (fid, f) = case pkCompartment f of
        Nothing -> Left (NoMedium, "\"" <> pkName f <> "\", with no compartment")
        Just stated@(MT.Compartment medium _ _) -> case placed (MT.normalizeCompartment cmap stated) of
            Nothing -> Left (NoMedium, "\"" <> pkName f <> "\" at \"" <> medium <> "\"")
            Just place -> case pkUnit f of
                Nothing -> Left (NoUnit, "\"" <> pkName f <> "\"")
                Just unit ->
                    Right
                        BiosphereFlow
                            { bfId = fid
                            , bfName = pkName f
                            , bfUnitId = generateUnitUUID unit
                            , bfSynonyms = M.empty
                            , bfCAS = pkCas f
                            , bfSubstanceId = Nothing
                            , bfCompartment = Just place
                            }
    -- A qualifier stays in the subcompartment, as databases write it
    -- (@groundwater, long-term@), so a long-term target is never taken for
    -- the place without it.
    placed :: MT.Compartment -> Maybe Compartment
    placed (MT.Compartment medium sub qualifier) =
        either (const Nothing) (\m -> Just (Compartment m (nonEmpty (T.intercalate ", " (filter (not . T.null) [sub, qualifier]))))) (parseMedium medium)

{- | The substances of a SimaPro substance list, each in its medium with no
subcompartment, under the identifier the engine gives the flow when it reads a
SimaPro file, renamed flows keeping their place in the words given. A section
filing its rows under no medium is left out, and said.
-}
flowTargetFromSimaPro :: M.Map (Medium, MT.Subcompartment) Text -> Text -> SubstanceList -> FlowTarget
flowTargetFromSimaPro spelling name list =
    FlowTarget
        { ftName = name
        , ftFlows = map toFlow (slSubstances list)
        , ftUnits = unitsOf (map ssUnit (slSubstances list))
        , ftLeftOut =
            [ T.pack (show (usRows u)) <> " rows of " <> name <> " are left out: their section \"" <> usHeader u <> "\" files no substance under a medium."
            | u <- slUnread list
            ]
        , ftSubcompartments = AnyOfTheirMedium spelling
        , ftFactors = M.empty
        }
  where
    toFlow :: SimaProSubstance -> BiosphereFlow
    toFlow s =
        BiosphereFlow
            { bfId = simaProFlowId (ssName s) (ssMedium s) Nothing
            , bfName = ssName s
            , bfUnitId = generateUnitUUID (ssUnit s)
            , bfSynonyms = M.empty
            , bfCAS = ssCAS s
            , bfSubstanceId = Nothing
            , bfCompartment = Just (Compartment (ssMedium s) Nothing)
            }

{- | The identifier the engine gives a flow it reads from a SimaPro file, so a
flow renamed into SimaPro's names is the one SimaPro's file, read back, holds:
one per name and place.
-}
simaProFlowId :: Text -> Medium -> Maybe Text -> UUID
simaProFlowId name medium sub = generateFlowUUID name (normalizeSimaProCompartment (mediumText medium) (fromMaybe "" sub))

unitsOf :: [Text] -> UnitDB
unitsOf names = M.fromList [(generateUnitUUID u, Unit (generateUnitUUID u) u u "") | u <- names]

nonEmpty :: Text -> Maybe Text
nonEmpty t = if T.null (T.strip t) then Nothing else Just t
