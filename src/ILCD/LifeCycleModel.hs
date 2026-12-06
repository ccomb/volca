{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : ILCD.LifeCycleModel
Description : What the life cycle models of an ILCD package say: links and parameter values

An ILCD process never names its supplier: it names a flow, and the reader picks
a maker of it. A life cycle model is the one place the format says "this output
of U feeds that input of D", and which parameter values the chain assumes. This
module reads a model, turns its connections into a first choice of supplier for
the lines they name, and each model into a product system whose parameter set
the engine lists as a scenario.

What is left out, and why, is handed back as lines to report: a connection
never fails a load.
-}
module ILCD.LifeCycleModel (
    ModelRaw (..),
    InstanceRaw (..),
    Downstream (..),
    parseModelXML,
    LineKey (..),
    lineKeyOf,
    Connected (..),
    firstChoices,
    productSystems,
) where

import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Indexing (groupInOrder, uniqueIndex)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Xeno.SAX as X

import Amount (readAmount)
import EcoSpold.Common (bsToText, isElement)
import Parametric (lineAt)
import Types

-- | A model as its file states it, each optional field left unset when absent.
data ModelRaw = ModelRaw
    { mrName :: !Text
    , mrReference :: !(Maybe Int)
    -- ^ The internal id of the instance whose process is the model's reference
    , mrInstances :: !(M.Map Int InstanceRaw)
    -- ^ By internal id
    , mrUnread :: ![Text]
    -- ^ What the file states that could not be read, each said once
    }
    deriving (Eq, Show)

-- | One process instance of a model.
data InstanceRaw = InstanceRaw
    { irProcess :: !(Maybe UUID)
    , irFactor :: !(Maybe Double)
    -- ^ How many times the process as written the model takes; never assumed
    , irParameters :: ![(Text, Double)]
    , irOutputs :: ![(UUID, [Downstream])]
    -- ^ Each output flow connected, and the instances it feeds
    }
    deriving (Eq, Show)

-- | Where an output goes: the instance fed, the flow of its input, and the input's location when the file says it.
data Downstream = Downstream
    { dsInstance :: !Int
    , dsFlow :: !UUID
    , dsLocation :: !(Maybe Text)
    }
    deriving (Eq, Show)

-- | What reading a model file found so far.
data ModelReading = ModelReading
    { rdUUID :: !(Maybe Text)
    , rdName :: !(Maybe Text)
    , rdReference :: !(Maybe Text)
    , rdInstances :: ![(Maybe Int, InstanceRaw)]
    , rdInstance :: !(Maybe (Maybe Int, InstanceRaw))
    -- ^ The instance open, its outputs and parameters newest first
    , rdOutput :: !(Maybe (Maybe UUID, [Downstream]))
    , rdDownstream :: !(Maybe Text, Maybe Text, Maybe Text)
    -- ^ The instance, flow and location of the downstream process open
    , rdParameter :: !(Maybe Text)
    , rdUnread :: ![Text]
    , rdOpen :: !BS.ByteString
    , rdText :: ![BS.ByteString]
    }

{- | A model file, by the UUID it declares, or why its content cannot be read.
A file declaring no UUID is no model.
-}
parseModelXML :: BS.ByteString -> Maybe (UUID, Either Text ModelRaw)
parseModelXML bytes = case X.fold openTag attr endOpen txt closeTag txt start bytes of
    Left _ -> Nothing
    Right r -> do
        uuid <- UUID.fromText =<< rdUUID r
        pure (uuid, model r)
  where
    start :: ModelReading
    start = ModelReading Nothing Nothing Nothing [] Nothing Nothing (Nothing, Nothing, Nothing) Nothing [] "" []

    model :: ModelReading -> Either Text ModelRaw
    model r = do
        ids <- traverse (\(i, inst) -> maybe (Left "a process instance states no internal id") (\n -> Right (n, inst)) i) (reverse (rdInstances r))
        byId <- first (\repeated -> "internal id(s) given to two process instances: " <> T.intercalate ", " (map (T.pack . show) (NE.toList repeated))) (uniqueIndex ids)
        reference <- traverse (\t -> maybe (Left ("its reference process is not an internal id: " <> t)) Right (readInt t)) (rdReference r)
        pure ModelRaw{mrName = fromMaybe "" (rdName r), mrReference = reference, mrInstances = byId, mrUnread = nubOrd (reverse (rdUnread r))}

    openTag :: ModelReading -> BS.ByteString -> ModelReading
    openTag r tag
        | isElement tag "processInstance" = r'{rdInstance = Just (Nothing, InstanceRaw Nothing Nothing [] [])}
        | isElement tag "outputExchange" = r'{rdOutput = Just (Nothing, [])}
        | isElement tag "downstreamProcess" = r'{rdDownstream = (Nothing, Nothing, Nothing)}
        | isElement tag "parameter" = r'{rdParameter = Nothing}
        | otherwise = r'
      where
        r' = r{rdOpen = tag, rdText = []}

    attr :: ModelReading -> BS.ByteString -> BS.ByteString -> ModelReading
    attr r name value
        | isElement open "processInstance"
        , Just (i, inst) <- rdInstance r =
            case name of
                "dataSetInternalID" -> r{rdInstance = Just (readInt v, inst)}
                "multiplicationFactor" -> r{rdInstance = Just (i, inst{irFactor = readAmount v})}
                _ -> r
        | isElement open "referenceToProcess"
        , name == "refObjectId"
        , Just (i, inst) <- rdInstance r =
            r{rdInstance = Just (i, inst{irProcess = UUID.fromText v})}
        | isElement open "outputExchange"
        , name == "flowUUID"
        , Just (_, downs) <- rdOutput r =
            r{rdOutput = Just (UUID.fromText v, downs)}
        | isElement open "downstreamProcess" =
            let (i, f, l) = rdDownstream r
             in case name of
                    "id" -> r{rdDownstream = (Just v, f, l)}
                    "flowUUID" -> r{rdDownstream = (i, Just v, l)}
                    "location" -> r{rdDownstream = (i, f, Just v)}
                    _ -> r
        | isElement open "parameter", name == "name" = r{rdParameter = Just v}
        | otherwise = r
      where
        open = rdOpen r
        v = T.strip (bsToText value)

    -- A downstream process is complete once its attributes are read, whether its tag closes itself or not.
    endOpen :: ModelReading -> BS.ByteString -> ModelReading
    endOpen r tag
        | isElement tag "downstreamProcess"
        , Just (flow, downs) <- rdOutput r =
            case rdDownstream r of
                (Just i, Just f, l)
                    | Just n <- readInt i
                    , Just fid <- UUID.fromText f ->
                        r{rdOutput = Just (flow, Downstream n fid (nonBlank l) : downs)}
                _ -> unread r "a downstream process with no readable internal id or flow"
        | otherwise = r

    txt :: ModelReading -> BS.ByteString -> ModelReading
    txt r content = r{rdText = content : rdText r}

    closeTag :: ModelReading -> BS.ByteString -> ModelReading
    closeTag r tag
        | isElement tag "UUID", isNothing (rdUUID r), isNothing (rdInstance r) = done r{rdUUID = Just said}
        | isElement tag "baseName", isNothing (rdName r), isNothing (rdInstance r) = done r{rdName = Just said}
        | isElement tag "referenceToReferenceProcess" = done r{rdReference = Just said}
        | isElement tag "parameter"
        , Just (i, inst) <- rdInstance r =
            case (rdParameter r, readAmount said) of
                (Just name, Just value) -> done r{rdInstance = Just (i, inst{irParameters = (name, value) : irParameters inst})}
                (name, _) -> done (unread r ("parameter " <> fromMaybe "with no name" name <> ": " <> said <> " is not a number"))
        | isElement tag "outputExchange"
        , Just (i, inst) <- rdInstance r =
            case rdOutput r of
                Just (Just flow, downs) -> done r{rdInstance = Just (i, inst{irOutputs = (flow, reverse downs) : irOutputs inst}), rdOutput = Nothing}
                _ -> done (unread r{rdOutput = Nothing} "an output exchange with no readable flow")
        | isElement tag "processInstance"
        , Just (i, inst) <- rdInstance r =
            done r{rdInstances = (i, inst{irParameters = reverse (irParameters inst), irOutputs = reverse (irOutputs inst)}) : rdInstances r, rdInstance = Nothing}
        | otherwise = done r
      where
        said = T.strip (T.concat (reverse (map bsToText (rdText r))))
        done r' = r'{rdText = []}

    unread :: ModelReading -> Text -> ModelReading
    unread r what = r{rdUnread = what : rdUnread r}

    nonBlank :: Maybe Text -> Maybe Text
    nonBlank = \case
        Just l | not (T.null l) -> Just l
        _ -> Nothing

readInt :: Text -> Maybe Int
readInt t = case reads (T.unpack t) of
    [(n, "")] -> Just n
    _ -> Nothing

-- | The line a choice is for: the consuming process, the flow of its line, and the line's own location.
data LineKey = LineKey
    { lkConsumer :: !UUID
    , lkFlow :: !UUID
    , lkLocation :: !Text
    }
    deriving (Eq, Ord, Show)

-- | The key of a line of a process, under which the choice made for it is found.
lineKeyOf :: UUID -> Exchange -> LineKey
lineKeyOf consumer ex = LineKey consumer (exchangeFlowId ex) (exchangeLocation ex)

-- | Why a connection was not turned into a choice.
data LeftOut
    = NoInstance
    | NoProcess
    | NotItsProduct
    | NoSuchInput
    | SeveralInputs
    | UnitsDiffer
    deriving (Eq, Ord, Show)

leftOutWhy :: LeftOut -> Text
leftOutWhy = \case
    NoInstance -> "they name a process instance the model does not hold"
    NoProcess -> "an instance they join names no process of the package"
    NotItsProduct -> "they leave a process by an output that is not its reference product, such as a waste sent to treatment, which is not linked from a model yet"
    NoSuchInput -> "the downstream process has no input of the flow they name"
    SeveralInputs -> "the downstream process has inputs of the flow at several locations, and they state none of them"
    UnitsDiffer -> "the flow they leave by and the flow of the input are in different units"

{- | The supplier the models agree on for each line, as the product row it
names, and what reading them says.
-}
data Connected = Connected
    { cnChoices :: !(M.Map LineKey ProcessRef)
    , cnDisputed :: !Int
    -- ^ How many lines the models name different suppliers for
    , cnNotes :: ![Text]
    }

{- | The supplier each model names for the lines of its processes. A choice is
made only where the upstream process makes the flow its connection leaves by,
and the input is of the same unit. The input is the line of the flow named
at the location stated; with no location stated, or one no line has, the one
line of the flow, and none when the process has lines of it at several
locations, which only a location tells apart. Models that name different
suppliers for one line leave it to the reader's ranking.
-}
firstChoices ::
    -- | Whether a process makes a flow as its reference product
    (ProcessRef -> Bool) ->
    -- | The unit of a product flow, for a line of each kind: technosphere or waste
    (Bool -> UUID -> Maybe UUID) ->
    ActivityMap ->
    M.Map UUID ModelRaw ->
    Connected
firstChoices makes unitOf activities models =
    Connected
        { cnChoices = M.mapMaybe agreed claimed
        , cnDisputed = M.size disputed
        , cnNotes = leftOutNotes <> disputedNotes
        }
  where
    byActivity :: M.Map UUID [Activity]
    byActivity = map snd <$> rowsByActivity activities

    attempts :: [Either LeftOut (LineKey, (ProcessRef, Text))]
    attempts =
        [ attempt
        | m <- M.elems models
        , inst <- M.elems (mrInstances m)
        , (flow, downs) <- irOutputs inst
        , d <- downs
        , attempt <- connect m inst flow d
        ]

    connect :: ModelRaw -> InstanceRaw -> UUID -> Downstream -> [Either LeftOut (LineKey, (ProcessRef, Text))]
    connect m inst flow d = case M.lookup (dsInstance d) (mrInstances m) of
        Nothing -> [Left NoInstance]
        Just target -> case (irProcess inst, irProcess target) of
            (Just upstream, Just consumer)
                | not (M.member upstream byActivity) || not (M.member consumer byActivity) -> [Left NoProcess]
                | not (makes supplier) -> [Left NotItsProduct]
                | otherwise -> case located of
                    Left why -> [Left why]
                    Right (isTech, location, unit)
                        | unitOf isTech flow == Just unit -> [Right (LineKey consumer (dsFlow d) location, (supplier, mrName m))]
                        | otherwise -> [Left UnitsDiffer]
              where
                supplier = ProcessRef upstream flow
                inputs = nubOrd [(isTechInput ex, exchangeLocation ex, exchangeUnitId ex) | act <- M.findWithDefault [] consumer byActivity, ex <- exchanges act, consumable ex, exchangeFlowId ex == dsFlow d]
                located = case ([l | l@(_, location, _) <- inputs, Just location == dsLocation d], inputs) of
                    (l : _, _) -> Right l
                    ([], [l]) -> Right l
                    ([], []) -> Left NoSuchInput
                    ([], _ : _ : _) -> Left SeveralInputs
            _ -> [Left NoProcess]

    claimed :: M.Map LineKey (NE.NonEmpty ProcessRef, S.Set Text)
    claimed = M.map (\(suppliers, names) -> (NE.nub (NE.sort suppliers), names)) (M.fromListWith (<>) [(key, (s NE.:| [], S.singleton name)) | Right (key, (s, name)) <- attempts])

    agreed :: (NE.NonEmpty ProcessRef, S.Set Text) -> Maybe ProcessRef
    agreed (suppliers, _) = case suppliers of
        s NE.:| [] -> Just s
        _ NE.:| (_ : _) -> Nothing

    disputed :: M.Map LineKey (NE.NonEmpty ProcessRef, S.Set Text)
    disputed = M.filter (\(suppliers, _) -> NE.length suppliers > 1) claimed

    leftOutNotes :: [Text]
    leftOutNotes =
        [ T.pack (show n) <> " connection(s) of the life cycle models are not linked: " <> leftOutWhy why
        | (why, n) <- M.toList (M.fromListWith (+) [(why, 1 :: Int) | Left why <- attempts])
        ]

    -- One line however many: the first line disputed, its models and suppliers, tells what the count is of.
    disputedNotes :: [Text]
    disputedNotes =
        [ T.pack (show (M.size disputed))
            <> " input(s) are fed by different suppliers in different life cycle models, and keep the reader's own choice, so the chain read is not the one each model describes; the first, flow "
            <> UUID.toText (lkFlow key)
            <> " of process "
            <> UUID.toText (lkConsumer key)
            <> ", is fed by "
            <> T.intercalate ", " [UUID.toText (prActivity s) | s <- NE.toList suppliers]
            <> " in "
            <> T.intercalate ", " (S.toList names)
        | Just ((key, (suppliers, names)), _) <- [M.minViewWithKey disputed]
        ]

-- | Whether a line is one a supplier can feed: an ordinary input or a waste taken in, never a treatment's own reference.
consumable :: Exchange -> Bool
consumable = \case
    TechnosphereExchange{techRole = role} -> role == Input
    BiosphereExchange{} -> False
    WasteExchange{waIsInput = taken} -> taken

isTechInput :: Exchange -> Bool
isTechInput = \case
    TechnosphereExchange{} -> True
    BiosphereExchange{} -> False
    WasteExchange{} -> False

-- | The rows of each activity, with their keys.
rowsByActivity :: ActivityMap -> M.Map UUID [((UUID, UUID), Activity)]
rowsByActivity activities = NE.toList <$> groupInOrder [(a, (key, act)) | (key@(a, _), act) <- M.toList activities]

{- | Each model as a product system: its reference row, how much of it the
model makes, and one parameter set of the values its instances give. A system
whose reference cannot be told is kept without one, as openLCA's are, and
named apart from another model of the same name, whose set would otherwise
take the same name and both be dropped.
-}
productSystems ::
    ActivityMap ->
    -- | For each process, the names its parameters were read under in place of those a formula cannot hold
    M.Map UUID (M.Map Text Text) ->
    M.Map UUID ModelRaw ->
    ([ProductSystem], [Text])
productSystems activities renamed models = (map fst built, concatMap snd built)
  where
    byActivity :: M.Map UUID [((UUID, UUID), Activity)]
    byActivity = rowsByActivity activities

    built :: [(ProductSystem, [Text])]
    built = [productSystem byActivity renamed uuid (nameOf uuid m) m | (uuid, m) <- M.toList models]

    shared :: S.Set Text
    shared = M.keysSet (M.filter (> (1 :: Int)) (M.fromListWith (+) [(mrName m, 1) | m <- M.elems models]))

    nameOf :: UUID -> ModelRaw -> Text
    nameOf uuid m
        | S.member (mrName m) shared = mrName m <> " (" <> UUID.toText uuid <> ")"
        | otherwise = mrName m

-- | One model as a product system of the name given, and what building it says.
productSystem :: M.Map UUID [((UUID, UUID), Activity)] -> M.Map UUID (M.Map Text Text) -> UUID -> Text -> ModelRaw -> (ProductSystem, [Text])
productSystem byActivity renamed uuid name m =
    ( ProductSystem{systemId = uuid, systemName = name, systemReference = fst <$> reference, systemTarget = maybe 0 snd reference, systemSets = sets}
    , referenceNotes <> setNotes
    )
  where
    named :: Text -> Text
    named why = "life cycle model " <> name <> ": " <> why

    -- What an instance of a process states, under the names the process's parameters were read as, lowered.
    statedBy :: UUID -> InstanceRaw -> M.Map Text (NE.NonEmpty (Text, Double))
    statedBy p inst = groupInOrder [(T.toLower (M.findWithDefault n n (M.findWithDefault M.empty p renamed)), (n, v)) | (n, v) <- irParameters inst]

    -- The target is the reference line as written, at the reference instance's values, times its factor: not the net amount.
    reference :: Maybe (ProcessRef, Double)
    referenceNotes :: [Text]
    (reference, referenceNotes) = either (\why -> (Nothing, [named why])) (\r -> (Just r, [])) $ do
        i <- maybe (Left "it names no reference process") Right (mrReference m)
        inst <- maybe (Left ("its reference process is instance " <> T.pack (show i) <> ", which it does not hold")) Right (M.lookup i (mrInstances m))
        process <- maybe (Left "its reference instance names no process") Right (irProcess inst)
        ((a, product'), act) <- case M.findWithDefault [] process byActivity of
            [row] -> Right row
            [] -> Left ("its reference process " <> UUID.toText process <> " is not in the package")
            _ -> Left ("its reference process " <> UUID.toText process <> " is written as several rows by allocation, so the system names none")
        factor <- maybe (Left "its reference instance states no multiplication factor") Right (irFactor inst)
        line <- maybe (Left "its reference process has no reference line") Right (listToMaybe [ex | ex <- exchanges act, exchangeIsReference ex])
        values <- traverse (oneValue . NE.toList) (statedBy process inst)
        amount <- first ("its reference amount at the model's values: " <>) (lineAt values act line)
        pure (ProcessRef a product', factor * amount)

    oneValue :: [(Text, Double)] -> Either Text Double
    oneValue said = case nubOrd (map snd said) of
        [v] -> Right v
        _ -> Left ("its reference instance gives " <> T.intercalate ", " (nubOrd (map fst said)) <> " two values, so it makes no amount the system can name")

    -- Each process the instances name, with what each of its instances states.
    stated :: M.Map UUID [M.Map Text (NE.NonEmpty (Text, Double))]
    stated = NE.toList <$> groupInOrder [(p, statedBy p inst) | inst <- M.elems (mrInstances m), Just p <- [irProcess inst]]

    outcomes :: [Either Text (UUID, Text, NE.NonEmpty Double)]
    outcomes = [effective p lname byInstance | (p, byInstance) <- M.toList stated, lname <- S.toList (S.unions (map M.keysSet byInstance))]

    sets :: [ParameterSet]
    setNotes :: [Text]
    (sets, setNotes) = case conflicts of
        [] -> ([ParameterSet "values of the model" values | not (null values)], dropped)
        _ -> ([], dropped <> [named ("its instances of one process give different values to " <> T.intercalate ", " conflicts <> ", which one scenario cannot hold: no scenario is kept")])
      where
        values = [Redefinition own v (OfProcess p) | Right (p, own, v NE.:| []) <- outcomes]
        conflicts = [own | Right (_, own, _ NE.:| (_ : _)) <- outcomes]
        dropped = [named why | Left why <- outcomes] <> map named (mrUnread m)

    {- The values the instances of a process give one parameter: each its own,
    else the process's, so an instance stating nothing is not overruled by
    another, and one stating two keeps both. Under the process's own spelling
    of the name. -}
    effective :: UUID -> Text -> [M.Map Text (NE.NonEmpty (Text, Double))] -> Either Text (UUID, Text, NE.NonEmpty Double)
    effective p lname byInstance = case M.findWithDefault [] p byActivity of
        [] -> Left ("process " <> UUID.toText p <> " is not in the package, so the values of its instances are left out")
        (_, act) : _ -> case [(own, parameterDefinition q) | (own, q) <- M.toList (activityParameters act), T.toLower own == lname] of
            [(own, InputParameter def _)] -> case NE.nonEmpty (nubOrd [v | given <- byInstance, v <- maybe [def] (map snd . NE.toList) (M.lookup lname given)]) of
                Just vs -> Right (p, own, vs)
                Nothing -> Left (own <> " of " <> activityName act <> " is set by no instance")
            [(own, CalculatedParameter{})] -> Left (own <> " of " <> activityName act <> " is computed by a formula, so its value is left out")
            _ -> Left (spelt <> " is not a parameter of " <> activityName act <> ", so its value is left out")
      where
        spelt = fromMaybe lname (listToMaybe [n | given <- byInstance, Just ((n, _) NE.:| _) <- [M.lookup lname given]])
