{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- | The short form of the answers an assistant reads most, which a call over MCP
gets unless it asks for the whole record with @verbose@. A whole process, or a whole panel, is written to be edited or
computed with; an assistant that only explains one pays for every field it
does not read, and is cut off before the end of a long answer.

What is left out is either said once elsewhere in the same answer or counted.
-}
module API.MCP.Brief (
    -- * Lists of processes
    briefProcesses,

    -- * One process
    Comments (..),
    briefActivity,
    briefLineLimit,

    -- * Scores
    briefPanel,

    -- * Impact categories
    briefCategories,

    -- * A change of a process model, tried
    briefTrial,

    -- * Processes side by side
    briefVariants,
) where

import API.MCP.CategoryName (categoryKeys)
import API.MCP.Enrich (overArray, overItems, overObject)
import API.Types (ActivityForAPI (..), ActivityInfo (..), ExchangeWithUnit (..), LineOfVariants (..), LineOff (..), LineProportion (..), MeasuredAgainst (..), QuestionsAsked (..), RecipesTrialAPI (..), TrialMethodAPI (..), TriedProcessAPI (..), TriedScoreAPI (..), TriedStateAPI (..), VariantsComparison (..), VariantsFinding (..), VariantsQuestion (..), VariantsTable (..))
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.Key as Key
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KM
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Indexing (groupInOrder)
import Data.List (find, sortOn, (\\))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Method.Types (Method (..), MethodCollection (..))
import Types (BioDirection (..), Exchange (..), TechRole (..), exchangeAmount)

{- | Without the fields that state nothing: null, an empty text, list or object,
at any depth.
-}
withoutEmpties :: Value -> Value
withoutEmpties = overObject (KM.filter (not . statesNothing) . KM.map withoutEmpties) . overItems (V.filter (not . statesNothing) . V.map withoutEmpties)

statesNothing :: Value -> Bool
statesNothing = \case
    Null -> True
    String t -> T.null t
    Array v -> V.null v
    Object o -> KM.null o
    Number _ -> False
    Bool _ -> False

without :: [Text] -> KeyMap Value -> KeyMap Value
without keys o = foldr (KM.delete . fromText) o keys

{- | A process as a list names it. The dataset block and the source's own type
serve an edit; one product in the block, all of it allocated to this one, or a
process that makes a product where others treat a waste, is what a reader
expects unless told otherwise.
-}
briefProcess :: Value -> Value
briefProcess = withoutEmpties . overObject (dropWhen "blockProducts" (Number 1) . dropWhen "allocationPercent" (Number 100) . dropWhen "treatsWaste" (Bool False) . without ["block", "nativeType"])
  where
    dropWhen :: Text -> Value -> KeyMap Value -> KeyMap Value
    dropWhen key usual = KM.filterWithKey (\k v -> Key.toText k /= key || v /= usual)

-- | An answer listing processes under this key, each in its short form.
briefProcesses :: Text -> Value -> Value
briefProcesses key = overObject (KM.mapWithKey (\k -> if Key.toText k == key then overArray briefProcess else id))

-- | Whether the lines of a short process carry the comment their dataset wrote on them.
data Comments = WithComments | WithoutComments
    deriving (Eq, Show)

{- | What a line is to its process, in the order a short answer lists them: what
it makes and uses before what it emits, since the emissions are the many.
-}
data LineGroup = Products | Inputs | AvoidedProducts | Waste | Resources | Emissions
    deriving (Eq, Ord, Enum, Bounded, Show)

groupKey :: LineGroup -> Text
groupKey = \case
    Products -> "products"
    Inputs -> "inputs"
    AvoidedProducts -> "avoidedProducts"
    Waste -> "waste"
    Resources -> "resources"
    Emissions -> "emissions"

-- | A treatment's reference is what it takes in, and stands with the products: it is what the amounts are for.
groupOf :: Exchange -> LineGroup
groupOf = \case
    TechnosphereExchange{techRole = role} -> case role of
        ReferenceProduct -> Products
        Coproduct -> Products
        ReferenceInput -> Products
        AvoidedProduct -> AvoidedProducts
        Input -> Inputs
    WasteExchange{} -> Waste
    BiosphereExchange{bioDirection = direction} -> case direction of
        Resource -> Resources
        Emission -> Emissions

-- | The lines a short process lists at most; the others are counted by group.
briefLineLimit :: Int
briefLineLimit = 75

{- | One process: what describes it, then its lines by group. Each line has its
position, which names it in what each line adds to a score. A client that cuts a
long answer still has what comes first: the groups are a list because an object's
keys are written in alphabetical order, emissions ahead of products, and the
counts of what is left out sort before it.
-}
briefActivity :: Comments -> ActivityInfo -> Value
briefActivity comments info =
    object $
        [ "activity" .= withoutEmpties (overObject (onlySharedBlock . without ["exchanges", "nativeType", "synonyms", "qualityRating"]) (toJSON activity))
        , "exchanges" .= [object ["group" .= groupKey group, "lines" .= map (briefLine comments) rows] | (group, rows) <- grouped listed]
        ]
            ++ ["countsNotListed" .= object [fromText (groupKey group) .= length rows | (group, rows) <- grouped left] | not (null left)]
  where
    activity :: ActivityForAPI
    activity = piActivity info

    listed, left :: [ExchangeWithUnit]
    (listed, left) = splitAt briefLineLimit (sortOn (groupOf . ewuExchange) (pfaExchanges activity))

    grouped :: [ExchangeWithUnit] -> [(LineGroup, [ExchangeWithUnit])]
    grouped rows = [(group, toList held) | (group, held) <- M.toList (groupInOrder [(groupOf (ewuExchange row), row) | row <- rows])]

    -- One product is the process itself, already named.
    onlySharedBlock :: KeyMap Value -> KeyMap Value
    onlySharedBlock = case pfaAllProducts activity of
        _ : _ : _ -> KM.mapWithKey (\k -> if Key.toText k == "allProducts" then overArray briefProcess else id)
        _ -> without ["allProducts"]

briefLine :: Comments -> ExchangeWithUnit -> Value
briefLine comments row =
    withoutEmpties . object $
        [ "position" .= ewuPosition row
        , "flow" .= ewuFlowName row
        , "amount" .= exchangeAmount (ewuExchange row)
        , "unit" .= ewuUnitName row
        , "compartment" .= ewuCompartment row
        , "supplierId" .= ewuTargetProcessId row
        , "location" .= ewuTargetLocation row
        , "wasteRole" .= ewuWasteRole row
        ]
            ++ ["supplier" .= supplier | Just supplier <- [ewuTargetActivityName row], not (saidByFlow row supplier)]
            ++ ["comment" .= ewuExComment row | comments == WithComments]

{- | Whether the flow's name already holds the supplier's, its location aside: a
product is often named after the process that makes it.
-}
saidByFlow :: ExchangeWithUnit -> Text -> Bool
saidByFlow row supplier = T.toCaseFold bare `T.isInfixOf` T.toCaseFold (ewuFlowName row)
  where
    bare :: Text
    bare = fromMaybe supplier (ewuTargetLocation row >>= \place -> T.stripSuffix (" " <> place) supplier)

{- | A panel as 'API.MCP.Enrich.allScores' sums it up: the scores, what they are
for and rest on, and every warning. The maps by scoring set repeat those
scores. A category keeps an entry
only for what it details: its flows, its lines, what it may have missed.
-}
briefPanel :: Value -> Value
briefPanel = withoutEmpties . overObject (KM.mapWithKey detailed . without ["scoringIndicators", "scoringResults", "scoringRows", "scoringUnits", "availableNWsets"])
  where
    detailed :: Key.Key -> Value -> Value
    detailed key
        | Key.toText key == "results" = overArray (withoutEmpties . onlyDetailed . withoutEmpties . overObject (KM.mapWithKey detail . without repeated))
        | otherwise = id

    -- Emptied, it goes with the other fields that state nothing.
    onlyDetailed :: Value -> Value
    onlyDetailed = overObject (\entry -> if KM.keys entry == ["methodName"] then KM.empty else entry)

    repeated :: [Text]
    repeated = ["category", "damageCategory", "mappedFlows", "methodId", "normalizedScore", "weightedScore", "score", "unit"]

    -- What get_contributing_flows gives of a flow in full; and "more: 0" alone says that nothing was missed.
    detail :: Key.Key -> Value -> Value
    detail key
        | Key.toText key == "topContributors" = overArray (overObject (without ["flowId", "matchKind", "cfValue", "absoluteSharePct", "cumulativeSharePct"]))
        | Key.toText key == "probableMisses" = overObject (KM.filterWithKey (\k v -> Key.toText k /= "more" || v /= toJSON (0 :: Int)))
        | otherwise = id

{- | A trial of a process model: for each process its scores by category, before
beside after, and of its lines those that differ, without their position, which
moves when a line comes in above. A process that appears or leaves has all its
lines on one side: they are counted.
-}
briefTrial :: RecipesTrialAPI -> Value
briefTrial trial =
    object
        [ "write" .= withoutEmpties (overObject (without ["files"]) (toJSON (rtaWrite trial)))
        , "refusals" .= rtaRefusals trial
        , "units" .= M.fromList [(tmaName method, tmaUnit method) | method <- rtaMethods trial]
        , "processes" .= map process (rtaProcesses trial)
        , "unchanged" .= rtaUnchanged trial
        , "consumers" .= rtaConsumers trial
        ]
  where
    process :: TriedProcessAPI -> Value
    process one =
        withoutEmpties $
            overObject (<> KM.fromList (("scores" .= scoresOf one) : linesOf (tpaBefore one) (tpaAfter one))) $
                overObject (without ["before", "after"]) (toJSON one)

    scoresOf :: TriedProcessAPI -> Value
    scoresOf one = object [fromText (tmaName method) .= object (moment "before" method (tpaBefore one) <> moment "after" method (tpaAfter one)) | method <- rtaMethods trial]

    moment :: Key.Key -> TrialMethodAPI -> Maybe TriedStateAPI -> [(Key.Key, Value)]
    moment key method = maybe [] $ \state -> case (tsaNotScored state, find ((== tmaId method) . toaMethodId) (tsaScores state)) of
        (Just why, _) -> [notScored key .= why]
        (Nothing, Just score) -> [key .= value | Just value <- [toaScore score]] <> [notScored key .= why | Just why <- [toaNotScored score]]
        (Nothing, Nothing) -> []

    notScored :: Key.Key -> Key.Key
    notScored key = key <> "NotScored"

    linesOf :: Maybe TriedStateAPI -> Maybe TriedStateAPI -> [(Key.Key, Value)]
    linesOf before after = case (map line . tsaExchanges <$> before, map line . tsaExchanges <$> after) of
        (Just was, Just is) -> ["lines" .= object ["before" .= (was \\ is), "after" .= (is \\ was)]]
        (Just was, Nothing) -> ["linesNotListed" .= length was]
        (Nothing, Just is) -> ["linesNotListed" .= length is]
        (Nothing, Nothing) -> []

    line :: ExchangeWithUnit -> Value
    line = overObject (without ["position"]) . briefLine WithoutComments

{- | The processes and the questions, with the amounts of the lines that a question
names. The others are counted: a table of ten furnaces has some two hundred.
-}
briefVariants :: VariantsComparison -> Value
briefVariants variants = overObject (KM.filter (not . statesNothing) . KM.insert "table" (maybe Null table (vcmTable variants))) (toJSON variants)
  where
    table :: VariantsTable -> Value
    table held = overObject (KM.union (KM.fromList ["lines" .= listed, "linesNotListed" .= (length (vtbLines held) - length listed)])) (toJSON held)
      where
        listed :: [Value]
        listed = [overObject (KM.insert "line" (toJSON rank)) (toJSON line) | (rank, line) <- zip [0 ..] (vtbLines held), rank `elem` named]

        named :: [Int]
        named = case vtbAsked held of
            TooFewToAsk _ -> []
            Asked questions -> map lovLine (concatMap linesIn questions)

    linesIn :: VariantsQuestion -> [LineOfVariants]
    linesIn VariantsQuestion{..} =
        vqnOnlyHere <> case vqnFinding of
            LinesOff TheProduct off -> lffLine <$> toList off
            LinesOff (AnotherLine line) off -> line : (lffLine <$> toList off)
            CannotTell line off -> line : (lprLine <$> toList off)

{- | The impact categories by collection, each with the names that ask for it: a
tool takes either in place of the identifier.
-}
briefCategories :: M.Map Text MethodCollection -> Value
briefCategories collections =
    object ["collections" .= [object ["collection" .= name, "categories" .= nubOrd (map (category (keysByName held)) (mcMethods held))] | (name, held) <- M.toList collections]]
  where
    keysByName :: MethodCollection -> M.Map Text (NonEmpty Text)
    keysByName held = groupInOrder [(name, key) | (key, name) <- M.toList (categoryKeys held)]

    category :: M.Map Text (NonEmpty Text) -> Method -> M.Map Text Text
    category keys method =
        M.fromList $
            [("name", methodName method), ("unit", methodUnit method)]
                ++ [("key", key) | Just (key :| _) <- [M.lookup (methodName method) keys]]
