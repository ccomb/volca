{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | An openLCA package computed into a database: units converted to each
flow's reference unit, amounts evaluated from their formulas, multi-product
processes allocated by their own method, and inputs linked to a provider in
openLCA's order. What the reader cannot do or chose for the user is said, as
'Notice's, never hidden.

openLCA calls a process's products its product outputs and its waste
inputs; the engine, like EcoSpold 2, knows only product outputs, a waste
treatment's reference being a negative output of the waste. So a waste input
becomes a product output of the opposite amount.
-}
module OlcaSchema.Parser (
    parseOlcaDirectory,
    buildDatabase,
    Built (..),
    Notice (..),
    describeNotices,
    shippedScenarios,
    compartmentOf,
    flowUnit,
    referenceUnits,
) where

import Control.DeepSeq (NFData, force)
import Control.Monad (guard, mfilter)
import Data.Bifunctor (first)
import Data.Either (fromRight, lefts, partitionEithers, rights)
import qualified Data.IntSet as IS
import Data.List (find)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import qualified Data.UUID as UUID
import GHC.Generics (Generic)
import Text.Printf (printf)

import Data.Indexing (groupInOrder, uniqueIndex)
import Database.Allocation (Allocating (..), SharedExchange (..), allocateWith, exchangeShares)
import Database.Upload (DatabaseFormat (..), referenceConventionOf)
import EcoSpold.Common (docSection, joinParts)
import qualified Expr
import qualified OlcaSchema.Package as P
import Progress (ProgressLevel (..), reportProgress)
import SubstanceRegistry (readCas)
import Types
import UnitConversion (UnitConfig)

-- | What the load says about a package, one value per thing worth saying.
data Notice
    = -- | A formula computing another amount than the file stores; the computed one is kept.
      Divergent !Text
    | -- | A formula with no value; the stored amount is kept.
      Unevaluable !Text
    | -- | A calculated parameter with no value.
      Unsettled !Text
    | -- | A multi-product process carrying a product whole, for want of a factor or a method.
      WithoutFactor !Text
    | -- | A causal factor naming a product or a line the process does not have.
      StrayFactor !Text
    | -- | An input several processes produce, linked to the first by identifier.
      Tied !Text
    | -- | An input no process of the package produces.
      CutOff !Text
    | -- | An elementary flow whose category names no medium the engine knows.
      Unplaced !Text
    | -- | Something the package states that this reader does not read yet.
      NotRead !P.Unread
    | -- | A date, a year or a version of a process that does not read, left out.
      EditionUnread !Text
    | -- | A line whose distribution does not read, which keeps a fixed amount, and why.
      SpreadUnread !Text
    | -- | A parameter set a product system ships, not kept as a scenario, and why.
      ScenarioLeftOut !Text
    | -- | A parameter set's value for a parameter the engine does not read, such as an impact category's.
      ValueLeftOut !Text
    | -- | A product system whose reference the reader cannot tell, and why.
      Unreferenced !Text
    deriving (Eq, Show, Generic, NFData)

data Built = Built
    { builtDatabase :: !SimpleDatabase
    , builtNotices :: ![Notice]
    }

-- | Read and compute a package, saying what the load noticed.
parseOlcaDirectory :: UnitConfig -> FileReading -> FilePath -> IO (Either Text SimpleDatabase)
parseOlcaDirectory cfg key dir = do
    reportProgress Info ("Loading openLCA package from: " <> dir)
    package <- P.readPackage dir
    case package >>= buildDatabase cfg key of
        Left why -> pure (Left why)
        Right b -> do
            mapM_ (reportProgress Warning . T.unpack) (describeNotices (builtNotices b))
            let sdb = builtDatabase b
            reportProgress Info $
                printf
                    "openLCA package loaded: %d processes, %d product flows, %d elementary flows"
                    (M.size (sdbActivities sdb))
                    (M.size (sdbTechFlows sdb))
                    (M.size (sdbBioFlows sdb))
            pure (Right sdb)

-- | What every process is read against.
data Context = Context
    { cxPackage :: !P.Package
    , cxFlowUnits :: !(M.Map UUID UUID)
    -- ^ Each flow's reference unit, for the flows that have one
    , cxProducers :: !(M.Map UUID (M.Map UUID P.ProcessType))
    -- ^ For each flow, the processes offering it, by identifier
    , cxAllocating :: !Allocating
    , cxGlobals :: !(M.Map Text Double, [(Text, Expr.Unsettled)])
    -- ^ The package's global parameters settled among themselves, and those left with no value
    , cxReferenceLines :: !(M.Map UUID IS.IntSet)
    -- ^ For each process, the lines a product system names as its reference
    }

buildDatabase :: UnitConfig -> FileReading -> P.Package -> Either Text Built
buildDatabase cfg key pkg =
    -- Each process is read through and its package lines let go: what reads a
    -- process sees every table but no process, and the index over all processes
    -- is built first, so the lines and the database built from them never sit in
    -- memory together. What is read after the processes is taken out of the
    -- package before them, so that nothing holds the package meanwhile.
    producers `seq` globals `seq` systemDocs `seq` case partitionEithers (map (force . readProcess cx) (P.pkProcesses pkg)) of
        ([], processes) -> do
            activities <- first describeRepeated (uniqueIndex (concatMap rpActivities processes))
            let referenceFlows = M.fromList [((rlProcess r, rlLine r), rlFlow r) | p <- processes, r <- rpReferenceLines p]
                (systems, systemNotices) = unzip (map (productSystem shared activities referenceFlows) systemDocs)
                scenarioNotices = snd (shippedScenarios systems)
            Right
                Built
                    { builtDatabase =
                        SimpleDatabase
                            { sdbActivities = activities
                            , sdbTechFlows = ftTech tables
                            , sdbBioFlows = ftBio tables
                            , sdbWasteFlows = ftWaste tables
                            , sdbUnits = unitDB
                            , sdbDocumentation = noDocumentation
                            , sdbParameters = M.fromList [(P.paName q, parameter globalValues q) | q <- globals]
                            , sdbProductSystems = systems
                            , sdbReferenceConvention = referenceConventionOf OpenLcaPackage
                            }
                    , builtNotices = ftNotices tables <> concatMap rpNotices processes <> concat systemNotices <> scenarioNotices
                    }
        (failures, _) -> Left (describeUnreadable (concat failures))
  where
    shared :: P.Package
    shared = pkg{P.pkProcesses = [], P.pkProductSystems = []}

    globals :: [P.Parameter]
    globals = M.elems (byName (P.pkGlobals pkg))

    systemDocs :: [P.SystemDoc]
    systemDocs = P.pkProductSystems pkg

    globalValues :: M.Map Text Double
    globalUnsettled :: [(Text, Expr.Unsettled)]
    (globalValues, globalUnsettled) = settleOver M.empty globals

    producers :: M.Map UUID (M.Map UUID P.ProcessType)
    producers = producerIndex pkg

    unitDB :: UnitDB
    unitDB = referenceUnits shared

    flowUnits :: M.Map UUID UUID
    flowUnits = M.mapMaybe (flowUnit shared) (P.pkFlows shared)

    tables :: FlowTables
    tables = flowTables shared flowUnits producers

    cx :: Context
    cx =
        Context
            { cxPackage = shared
            , cxFlowUnits = flowUnits
            , cxProducers = producers
            , cxAllocating = Allocating{alKey = fileReadingKey key, alUnitConfig = cfg, alUnitDB = unitDB}
            , cxGlobals = (globalValues, globalUnsettled)
            , cxReferenceLines = M.fromListWith IS.union [(process, IS.singleton line) | P.SystemDoc{P.sdProcess = Just process, P.sdLine = Just line} <- systemDocs]
            }

-- | Two activities of one (process, product). Once a process's lines of one product are merged this cannot happen, so it is reported rather than one silently dropped.
describeRepeated :: NE.NonEmpty (UUID, UUID) -> Text
describeRepeated repeated =
    "processes make the same product twice: " <> T.intercalate ", " [UUID.toText p <> " · " <> UUID.toText f | (p, f) <- NE.toList repeated]

-- | Why a line cannot be read, each naming the line.
data Unreadable
    = -- | Its flow is not among the package's flows.
      MissingFlow !Text
    | -- | Its flow's reference property leads to no unit group.
      NoReferenceUnit !Text
    | -- | Its unit or property has no factor to the flow's reference unit.
      NoConversion !Text
    deriving (Generic, NFData)

-- | Every unreadable line, grouped by why, so the whole package can be fixed in one pass.
describeUnreadable :: [Unreadable] -> Text
describeUnreadable failures =
    T.intercalate "\n" $
        (T.pack (show (length failures)) <> " lines cannot be read:")
            : concat
                [ ("  " <> T.pack (show (length named)) <> " " <> heading) : map ("    " <>) named
                | (heading, named) <- groups
                , not (null named)
                ]
  where
    groups :: [(Text, [Text])]
    groups =
        [ ("name a flow the package does not carry:", [n | MissingFlow n <- failures])
        , ("have a flow with no reference unit:", [n | NoReferenceUnit n <- failures])
        , ("are in a unit with no conversion to their flow's reference unit:", [n | NoConversion n <- failures])
        ]

-- | One engine unit per unit group: its reference unit, which every amount is converted to.
referenceUnits :: P.Package -> UnitDB
referenceUnits pkg =
    M.fromList
        [ (P.ugReference g, Unit (P.ugReference g) (P.ueName entry) (P.ueName entry) "")
        | g <- M.elems (P.pkUnitGroups pkg)
        , Just entry <- [M.lookup (P.ugReference g) (P.ugUnits g)]
        ]

-- | The reference unit of a flow's reference property.
flowUnit :: P.Package -> P.Flow -> Maybe UUID
flowUnit pkg flow = do
    groupId <- M.lookup (P.flReference flow) (P.pkPropertyGroups pkg)
    P.ugReference <$> M.lookup groupId (P.pkUnitGroups pkg)

data FlowTables = FlowTables
    { ftTech :: !TechFlowDB
    , ftBio :: !BioFlowDB
    , ftWaste :: !WasteFlowDB
    , ftNotices :: ![Notice]
    }

{- | The engine's three flow tables. A waste flow some process treats is also
a product flow, as an EcoSpold 2 treatment's reference is: the treatment's
column is keyed on it.
-}
flowTables :: P.Package -> M.Map UUID UUID -> M.Map UUID (M.Map UUID P.ProcessType) -> FlowTables
flowTables pkg flowUnits producers =
    FlowTables
        { ftTech = M.fromList [(P.flId f, TechnosphereFlow (P.flId f) (P.flName f) u M.empty (foldMap readCas (P.flCas f)) Nothing) | (f, u) <- withUnits, isTech f]
        , ftBio = M.fromList [(P.flId f, BiosphereFlow (P.flId f) (P.flName f) u M.empty (foldMap readCas (P.flCas f)) Nothing (compartmentOf (P.flCategory f))) | (f, u) <- elementary]
        , ftWaste = M.fromList [(P.flId f, WasteFlow (P.flId f) (P.flName f) u M.empty (foldMap readCas (P.flCas f)) Nothing) | (f, u) <- withUnits, P.flType f == P.WasteFlow]
        , ftNotices = [Unplaced (P.flName f) | (f, _) <- elementary, Nothing <- [compartmentOf (P.flCategory f)]]
        }
  where
    withUnits :: [(P.Flow, UUID)]
    withUnits = [(f, u) | f <- M.elems (P.pkFlows pkg), Just u <- [M.lookup (P.flId f) flowUnits]]

    elementary :: [(P.Flow, UUID)]
    elementary = filter ((== P.ElementaryFlow) . P.flType . fst) withUnits

    isTech :: P.Flow -> Bool
    isTech f = case P.flType f of
        P.ProductFlow -> True
        P.WasteFlow -> M.member (P.flId f) producers
        P.ElementaryFlow -> False

{- | The compartment a category path names. Three spellings exist: one level
(@Elementary flows/Emission to air/…@), two levels
(@Elementary flows/emission/air@), and the plural two levels a flow list
imported from ILCD carries (@Elementary flows/Emissions/Emissions to air/…@,
@Elementary flows/Resources/…@). Ground under emission
is the soil; every resource is a natural resource, its medium kept as the
sub-compartment.
-}
compartmentOf :: Text -> Maybe Compartment
compartmentOf category = case T.splitOn "/" category of
    top : kind : rest | T.toLower top == "elementary flows" -> placed (T.toLower kind) rest
    _ -> Nothing
  where
    placed :: Text -> [Text] -> Maybe Compartment
    placed kind rest = case (kind, rest) of
        ("emission", medium : sub) -> (\m -> Compartment m (listToMaybe sub)) <$> emittedTo (T.toLower medium)
        ("resource", medium : _) -> Just (Compartment NaturalResource (Just medium))
        ("resource", []) -> Just (Compartment NaturalResource Nothing)
        ("emission to air", sub) -> Just (Compartment Air (listToMaybe sub))
        ("emission to water", sub) -> Just (Compartment Water (listToMaybe sub))
        ("emission to soil", sub) -> Just (Compartment Soil (listToMaybe sub))
        ("immaterial emission", sub) -> Just (Compartment Immaterial (listToMaybe sub))
        ("emissions", medium : sub) -> (\m -> Compartment m (listToMaybe sub)) <$> emittedTo (T.toLower medium)
        ("resources", medium : _) -> Just (Compartment NaturalResource (Just medium))
        ("resources", []) -> Just (Compartment NaturalResource Nothing)
        _ -> Nothing

    -- Any medium but a resource, and the ground as openLCA names the soil.
    emittedTo :: Text -> Maybe Medium
    emittedTo medium = case (medium, parseMedium medium) of
        ("ground", _) -> Just Soil
        (_, Right NaturalResource) -> Nothing
        (_, Right m) -> Just m
        (_, Left _) -> Nothing

-- | Whether a line offers its flow to others: a product made, or a waste taken in.
offers :: P.FlowType -> P.Side -> Bool
offers flowType side = case (flowType, side) of
    (P.ProductFlow, P.Produced) -> True
    (P.WasteFlow, P.Consumed) -> True
    (P.ProductFlow, P.Consumed) -> False
    (P.ProductFlow, P.Avoided) -> False
    (P.WasteFlow, P.Produced) -> False
    (P.WasteFlow, P.Avoided) -> False
    (P.ElementaryFlow, P.Produced) -> False
    (P.ElementaryFlow, P.Consumed) -> False
    (P.ElementaryFlow, P.Avoided) -> False

producerIndex :: P.Package -> M.Map UUID (M.Map UUID P.ProcessType)
producerIndex pkg =
    M.fromListWith
        M.union
        [ (P.rxFlow x, M.singleton (P.prId p) (P.prType p))
        | p <- P.pkProcesses pkg
        , x <- P.prExchanges p
        , Just flow <- [M.lookup (P.rxFlow x) (P.pkFlows pkg)]
        , offers (P.flType flow) (P.rxSide x)
        ]

-- | Which producer an input with no default provider is linked to.
data Choice = Sole !UUID | Tie !UUID

{- | openLCA's order: the only producer; else the only aggregated one; else
the first aggregated one, else the first, by identifier, which is stable
where openLCA's order is not, and reported.
-}
choose :: M.Map UUID P.ProcessType -> Maybe Choice
choose producers = case M.keys producers of
    [] -> Nothing
    [only] -> Just (Sole only)
    earliest : _ -> Just $ case M.keys (M.filter (== P.LciResult) producers) of
        [aggregated] -> Sole aggregated
        aggregated : _ -> Tie aggregated
        [] -> Tie earliest

data ReadProcess = ReadProcess
    { rpActivities :: ![((UUID, UUID), Activity)]
    , rpNotices :: ![Notice]
    , rpReferenceLines :: ![ReferenceLine]
    -- ^ The lines of the process a product system names as its reference
    }
    deriving (Generic, NFData)

-- | A line a product system names as its reference, kept for its flow once the process's lines are let go.
data ReferenceLine = ReferenceLine
    { rlProcess :: !UUID
    , rlLine :: !Int
    , rlFlow :: !UUID
    }
    deriving (Generic, NFData)

-- | One line of a process, its amount computed and converted.
data Line = Line
    { lnAt :: !Int
    , lnRaw :: !P.RawExchange
    , lnFlow :: !P.Flow
    , lnUnit :: !UUID
    , lnAmount :: !Double
    , lnFormula :: !(Maybe Text)
    -- ^ The formula of 'lnAmount', in VoLCA's language, when the line has one that gives it
    , lnOutcome :: !Outcome
    }

data Outcome = NoFormula | Agrees | Diverges !Double | Refused !Text

readProcess :: Context -> P.Process -> Either [Unreadable] ReadProcess
readProcess cx p = case partitionEithers (zipWith (readLine cx p env) [0 ..] (P.prExchanges p)) of
    ([], lines') -> Right (assemble cx p env (envNotices <> formulaNotices p lines' <> mergeNotices p lines') (oneLinePerProduct lines'))
    (failures, _) -> Left failures
  where
    env :: M.Map Text Double
    envNotices :: [Notice]
    (env, envNotices) = environment (cxGlobals cx) p

{- | The parameters a process's formulas see: the globals, settled among
themselves (a global formula reads global values, whatever a process
redefines), then the process's own parameters over them (a process parameter
shadows a global one of the same name, case aside, as in openLCA), its
calculated ones settled last. Names are lowercased, as the openLCA dialect
reads every formula.
-}
environment :: (M.Map Text Double, [(Text, Expr.Unsettled)]) -> P.Process -> (M.Map Text Double, [Notice])
environment (globalValues, globalUnsettled) p = (settled, [Unsettled (P.prName p <> " · " <> name <> ": " <> Expr.describeUnsettled why) | (name, why) <- globalUnsettled <> ownUnsettled, M.notMember name settled])
  where
    own :: [P.Parameter]
    own = M.elems (byName (P.prParameters p))

    -- A name the process redefines must not lend its global value to the process's formulas.
    global :: M.Map Text Double
    global = M.withoutKeys globalValues (M.keysSet (byName own))

    settled :: M.Map Text Double
    ownUnsettled :: [(Text, Expr.Unsettled)]
    (settled, ownUnsettled) = settleOver global own

-- | Parameters' values over values already known, lowercased as the openLCA dialect reads names.
settleOver :: M.Map Text Double -> [P.Parameter] -> (M.Map Text Double, [(Text, Expr.Unsettled)])
settleOver known qs = Expr.settle Expr.OpenLca (M.union given known) calculated
  where
    given :: M.Map Text Double
    given = M.fromList [(T.toLower (P.paName q), v) | q <- qs, P.InputValue v <- [P.paValue q]]

    calculated :: [(Text, Text)]
    calculated = [(T.toLower (P.paName q), f) | q <- qs, P.Calculated f _ <- [P.paValue q]]

{- | A parameter as the engine keeps it, valued as settled; a formula VoLCA's
language cannot write leaves its value alone.
-}
parameter :: M.Map Text Double -> P.Parameter -> Parameter
parameter values q = Parameter{parameterDefinition = definition, parameterUnit = Nothing, parameterDescription = P.paDescription q}
  where
    definition = case P.paValue q of
        P.InputValue value -> InputParameter value (P.paUncertainty q)
        P.Calculated formula stored ->
            let value = M.findWithDefault stored (T.toLower (P.paName q)) values
             in either (const (InputParameter value Nothing)) (\text -> CalculatedParameter text (Just value)) (Expr.translate Expr.OpenLca formula)

-- | Parameters by name, case aside: a process's own shadows a global one so.
byName :: [P.Parameter] -> M.Map Text P.Parameter
byName qs = M.fromList [(T.toLower (P.paName q), q) | q <- qs]

{- | A product a process lists on several lines is one output of their sum,
on the first of them, as openLCA adds them up; it is the reference if any
of them is. It keeps the distribution its lines share, and none when they
differ ('mergeNotices'). ponytail: a causal factor naming a dropped line's internal id
becomes a stray factor; redirect it to the kept line if a package shows one.
-}
oneLinePerProduct :: [Line] -> [Line]
oneLinePerProduct lines' = zipWith renumbered [0 ..] [merged ln | ln <- lines', not (isProduct ln) || isFirst ln]
  where
    byFlow :: M.Map UUID (NE.NonEmpty Line)
    byFlow = productLines lines'

    isFirst :: Line -> Bool
    isFirst ln = (lnAt . NE.head <$> M.lookup (P.flId (lnFlow ln)) byFlow) == Just (lnAt ln)

    -- Shares and causal pairs are keyed by position in the activity, which counts the merged lines.
    renumbered :: Int -> Line -> Line
    renumbered i ln = ln{lnAt = i}

    merged :: Line -> Line
    merged ln = case M.lookup (P.flId (lnFlow ln)) byFlow of
        Just same | isProduct ln, length same > 1 -> ln{lnAmount = sum (lnAmount <$> same), lnFormula = Nothing, lnRaw = (lnRaw ln){P.rxReference = any (P.rxReference . lnRaw) same, P.rxSpread = if spreadsDiffer same then Right Nothing else P.rxSpread (lnRaw ln)}}
        _ -> ln

isProduct :: Line -> Bool
isProduct ln = offers (P.flType (lnFlow ln)) (P.rxSide (lnRaw ln))

-- | The lines of each product a process lists, in their order.
productLines :: [Line] -> M.Map UUID (NE.NonEmpty Line)
productLines lines' = groupInOrder [(P.flId (lnFlow ln), ln) | ln <- lines', isProduct ln]

-- | Whether lines added into one state different distributions, in factors of their amounts.
spreadsDiffer :: NE.NonEmpty Line -> Bool
spreadsDiffer (first' NE.:| others) = any ((/= spreadOfLine first') . spreadOfLine) others
  where
    spreadOfLine = fromRight Nothing . lineSpread . lnRaw

-- | Each product whose lines, added into one, state different distributions: the sum is read at a fixed amount.
mergeNotices :: P.Process -> [Line] -> [Notice]
mergeNotices p lines' =
    [ SpreadUnread (P.prName p <> " · " <> P.flName (lnFlow (NE.head same)) <> ": lines of different distributions, added into one")
    | same <- M.elems (productLines lines')
    , spreadsDiffer same
    ]

readLine :: Context -> P.Process -> M.Map Text Double -> Int -> P.RawExchange -> Either Unreadable Line
readLine cx p env at raw = do
    flow <- maybe (Left (MissingFlow (P.prName p <> " · " <> UUID.toText (P.rxFlow raw)))) Right (M.lookup (P.rxFlow raw) (P.pkFlows pkg))
    let named = P.prName p <> " · " <> P.flName flow
        (amount, outcome) = computed env (P.rxAmount raw) (P.rxFormula raw)
    unit <- maybe (Left (NoReferenceUnit named)) Right (M.lookup (P.flId flow) (cxFlowUnits cx))
    factor <- maybe (Left (NoConversion named)) Right (toReference pkg flow (P.rxUnit raw) (P.rxProperty raw))
    let converted = amount * factor
    pure Line{lnAt = at, lnRaw = raw, lnFlow = flow, lnUnit = unit, lnAmount = converted, lnFormula = (\formula -> lineFormula env factor formula converted) =<< P.rxFormula raw, lnOutcome = outcome}
  where
    pkg :: P.Package
    pkg = cxPackage cx

{- | A line's formula in VoLCA's language and in the flow's reference unit,
when it gives the line's amount there.
-}
lineFormula :: M.Map Text Double -> Double -> Text -> Double -> Maybe Text
lineFormula env factor formula amount = do
    text <- Expr.times factor <$> either (const Nothing) Just (Expr.translate Expr.OpenLca formula)
    value <- either (const Nothing) Just (Expr.evaluate Expr.Volca env text)
    if Expr.agrees value amount then Just text else Nothing

{- | A value the file stores, computed from its formula where it has one that
evaluates, as openLCA recomputes it: a line's amount, an allocation factor.
-}
computed :: M.Map Text Double -> Double -> Maybe Text -> (Double, Outcome)
computed env stored formula' = case formula' of
    Nothing -> (stored, NoFormula)
    Just formula -> case Expr.evaluate Expr.OpenLca env formula of
        Left refusal -> (stored, Refused (formula <> ": " <> Expr.describeRefusal refusal))
        Right value
            | abs (value - stored) <= 1e-9 * max 1 (max (abs value) (abs stored)) -> (value, Agrees)
            | otherwise -> (value, Diverges stored)

{- | What one of a unit is in the flow's reference unit: the unit's factor in
its group, then, for a unit of another property than the flow's own (a gas in
megajoules), the flow's factor for that property.
-}
toReference :: P.Package -> P.Flow -> UUID -> Maybe UUID -> Maybe Double
toReference pkg flow unit stated = do
    let property = fromMaybe (P.flReference flow) stated
    groupId <- M.lookup property (P.pkPropertyGroups pkg)
    entry <- M.lookup unit . P.ugUnits =<< M.lookup groupId (P.pkUnitGroups pkg)
    factor <- M.lookup property (P.flFactors flow)
    guard (factor /= 0)
    pure (P.ueFactor entry / factor)

{- | A line's distribution, in factors of the amount the file stores, which
then spread the amount its formula computes; or why it does not read.
-}
lineSpread :: P.RawExchange -> Either Text (Maybe Spread)
lineSpread raw = P.rxSpread raw >>= maybe (Right Nothing) (statedAround (P.rxAmount raw))

-- | What the lines of a process say the load must know: a formula that does not give the stored amount, a distribution that does not read.
formulaNotices :: P.Process -> [Line] -> [Notice]
formulaNotices p = concatMap notice
  where
    notice :: Line -> [Notice]
    notice ln =
        case lnOutcome ln of
            NoFormula -> []
            Agrees -> []
            -- The computed amount is shown converted, the stored one as the file states it.
            Diverges stored -> [Divergent (named ln <> ": computes " <> tshow (lnAmount ln) <> " in the flow's reference unit, the file stores " <> tshow stored)]
            Refused why -> [Unevaluable (named ln <> ": " <> why)]
            <> either (\why -> [SpreadUnread (named ln <> ": " <> why)]) (const []) (lineSpread (lnRaw ln))

    named :: Line -> Text
    named ln = P.prName p <> " · " <> P.flName (lnFlow ln)

    tshow :: Double -> Text
    tshow = T.pack . show

-- | The shares a process's products carry, and the pairs causal allocation adds.
data Split = Split
    { spShares :: !(M.Map Int ProductShare)
    , spPairs :: !(M.Map SharedExchange Double)
    , spNotices :: ![Notice]
    }

{- | How a process with several products is divided, by its own method. A
product with no factor for that method carries the whole inventory, as in
openLCA, and so does every product of a process naming no method; both are
said. Causal factors are per (product, line); a line with none stays whole. A
factor's formula is used over its stored value, as openLCA does; a formula
that disagrees with the file, or has no value (the stored one then kept), is
said too.
-}
split :: M.Map Text Double -> P.Process -> [Line] -> [Line] -> Split
split env p lines' products
    | length products < 2 = Split M.empty M.empty []
    | otherwise = case P.prAllocation p of
        Just P.Physical -> perProduct P.Physical
        Just P.Economic -> perProduct P.Economic
        Just P.Causal -> causal
        Just P.NoAllocation -> whole
        Nothing -> whole
  where
    whole :: Split
    whole = Split (M.fromList [(lnAt ln, declared 100) | ln <- products]) M.empty [WithoutFactor (P.prName p)]

    declared :: Double -> ProductShare
    declared pct = ShareDeclared DeclaredShare{dsPercent = pct, dsFormula = Nothing, dsBy = Nothing}

    perProduct :: P.AllocationMethod -> Split
    perProduct method =
        Split
            { spShares = M.fromList [(lnAt ln, declared (maybe 100 (* 100) (factorFor method ln))) | ln <- products]
            , spPairs = M.empty
            , spNotices = [WithoutFactor (P.prName p <> " · " <> P.flName (lnFlow ln)) | ln <- products, Nothing <- [factorFor method ln]] <> factorNotices method
            }

    factorFor :: P.AllocationMethod -> Line -> Maybe Double
    factorFor method ln =
        listToMaybe
            [ value f
            | f <- P.prFactors p
            , P.afMethod f == method
            , P.afProduct f == Just (P.flId (lnFlow ln))
            , Nothing <- [P.afExchange f]
            ]

    causal :: Split
    causal = case partitionEithers ([pair f | f <- P.prFactors p, P.afMethod f == P.Causal]) of
        (strays, []) -> whole{spNotices = WithoutFactor (P.prName p) : strays <> factorNotices P.Causal}
        (strays, pairs) -> Split (M.fromList [(lnAt ln, ShareByLine) | ln <- products]) (M.fromList pairs) (strays <> factorNotices P.Causal)

    pair :: P.AllocationFactor -> Either Notice (SharedExchange, Double)
    pair f = maybe (Left (StrayFactor (P.prName p))) Right $ do
        productAt <- listToMaybe [lnAt ln | ln <- products, Just (P.flId (lnFlow ln)) == P.afProduct f]
        internalId <- P.afExchange f
        lineAt <- listToMaybe [lnAt ln | ln <- lines', P.rxInternalId (lnRaw ln) == internalId]
        pure (SharedExchange{seProduct = productAt, seExchange = lineAt}, value f * 100)

    value :: P.AllocationFactor -> Double
    value = fst . factorOutcome

    factorOutcome :: P.AllocationFactor -> (Double, Outcome)
    factorOutcome f = computed env (P.afValue f) (P.afFormula f)

    -- The factors of the method in use whose formula disagrees with the file or has no value.
    factorNotices :: P.AllocationMethod -> [Notice]
    factorNotices method = concatMap factorNotice [f | f <- P.prFactors p, P.afMethod f == method]

    factorNotice :: P.AllocationFactor -> [Notice]
    factorNotice f = case factorOutcome f of
        (_, NoFormula) -> []
        (_, Agrees) -> []
        (value', Diverges stored) -> [Divergent (named <> foldMap (" " <>) (P.afFormula f) <> ": computes " <> tshow value' <> ", the file stores " <> tshow stored)]
        (_, Refused why) -> [Unevaluable (named <> " " <> why)]
      where
        named :: Text
        named = P.prName p <> " · " <> productName f <> " · allocation factor"

    tshow :: Double -> Text
    tshow = T.pack . show

    productName :: P.AllocationFactor -> Text
    productName f = case P.afProduct f of
        Nothing -> "no product"
        Just sold -> maybe (UUID.toText sold) (P.flName . lnFlow) (find ((== sold) . P.flId . lnFlow) products)

assemble :: Context -> P.Process -> M.Map Text Double -> [Notice] -> [Line] -> ReadProcess
assemble cx p env notices lines' =
    ReadProcess
        { rpActivities =
            [ ((P.prId p, referenceFlow a), a)
            | a <- NE.toList (allocateWith (cxAllocating cx) (exchangeShares (spPairs division)) activity)
            ]
        , rpNotices = notices <> spNotices division <> concatMap snd built <> map NotRead (P.prUnread p) <> map (\value -> EditionUnread (P.prName p <> ": " <> value)) (smUnread about)
        , rpReferenceLines =
            [ ReferenceLine{rlProcess = P.prId p, rlLine = P.rxInternalId raw, rlFlow = P.rxFlow raw}
            | let named = M.findWithDefault IS.empty (P.prId p) (cxReferenceLines cx)
            , not (IS.null named)
            , raw <- P.prExchanges p
            , IS.member (P.rxInternalId raw) named
            ]
        }
  where
    products :: [Line]
    products = filter (\ln -> offers (P.flType (lnFlow ln)) (P.rxSide (lnRaw ln))) lines'

    division :: Split
    division = split env p lines' products

    built :: [(Exchange, [Notice])]
    built = map (engineExchange cx p (spShares division)) lines'

    location :: Text
    location = maybe "" (\l -> M.findWithDefault "" l (P.pkLocations (cxPackage cx))) (P.prLocation p)

    activity :: Activity
    activity =
        Activity
            { activityName = P.prName p
            , activityDescription = maybeToList (P.prDescription p)
            , activityDocumentation = smSections about
            , activitySynonyms = M.empty
            , activityClassification = if T.null (P.prCategory p) then M.empty else M.singleton "Category" (P.prCategory p)
            , activityLocation = location
            , activityLocationSource = declaredLocationSource location
            , activityUnit = fromMaybe "" $ do
                ref <- find (P.rxReference . lnRaw) lines'
                unitName <$> M.lookup (lnUnit ref) (alUnitDB (cxAllocating cx))
            , activityLines = packExchanges (map fst built)
            , activityParameters = M.fromList [(P.paName q, parameter env q) | q <- M.elems (byName (P.prParameters p))]
            , activityNativeType = Nothing
            , activityNativeId = Nothing
            , activityFormulaCheck = formulaCheck lines'
            , activityDates = smDates about
            , activityEdition = smEdition about
            }

    about :: Summary
    about = summary (P.prDocumentation p)

    -- A process the gate will refuse for having no reference keeps its own id as its product.
    referenceFlow :: Activity -> UUID
    referenceFlow a = fromMaybe (P.prId p) (listToMaybe [exchangeFlowId ex | ex <- nonPlainExchanges a, exchangeIsReference ex])

-- | What a process says about itself, as the engine keeps it, and the values that do not read.
data Summary = Summary
    { smSections :: ![DocSection]
    , smDates :: !DatasetDates
    , smEdition :: !Edition
    , smUnread :: ![Text]
    }

{- | A process's documentation, its time period opening on the days it holds
for, as the EcoSpold readers open theirs. The version openLCA gives a process
nobody numbered, all zeros, is none.
-}
summary :: P.ProcessDocumentation -> Summary
summary doc =
    Summary
        { smSections = concatMap section P.documentationFields
        , smDates = noDates{datesCreated = fromRight Nothing created, datesLastRevised = fromRight Nothing lastChange}
        , smEdition = erEdition edition
        , smUnread = lefts [created, lastChange] <> erLeftOut edition
        }
  where
    section :: P.DocField -> [DocSection]
    section P.DocField{P.dfLabel = label}
        | label == timePeriodLabel = docSection label (joinParts " " [joinParts " - " (map (T.take 10) [P.pdValidFrom doc, P.pdValidUntil doc]), text])
        | otherwise = docSection label text
      where
        text :: Text
        text = T.intercalate "\n" [docText s | s <- P.pdTexts doc, docLabel s == label]

    created, lastChange :: Either Text (Maybe Day)
    created = first ("creationDate: " <>) (readIsoDate (P.pdCreated doc))
    lastChange = first ("lastChange: " <>) (readIsoDate (P.pdLastChange doc))

    edition :: EditionReading
    edition =
        editionReading
            StatedEdition
                { seReferenceYear = leadingYear (P.pdValidFrom doc)
                , seValidUntil = leadingYear (P.pdValidUntil doc)
                , seVersion = mfilter ((/= unnumbered) . Just) <$> statedAs dottedVersion (P.pdVersion doc)
                }

    unnumbered :: Maybe DatasetVersion
    unnumbered = mkDatasetVersion 0 0 0

{- | A product system as the engine keeps it: its reference row and target in
the reference flow's unit when the reader can tell them, and why not
otherwise. A target in a unit with no factor to the flow's is no target: no
factor of 1 is assumed.
-}
productSystem :: P.Package -> M.Map (UUID, UUID) Activity -> M.Map (UUID, Int) UUID -> P.SystemDoc -> (ProductSystem, [Notice])
productSystem pkg activities referenceFlows doc = case reference of
    Right (row, target) -> (system (Just row) target, [])
    Left why -> (system Nothing (P.sdTarget doc), [Unreferenced (P.sdName doc <> ": " <> why)])
  where
    system :: Maybe ProcessRef -> Double -> ProductSystem
    system row target = ProductSystem{systemId = P.sdId doc, systemName = P.sdName doc, systemReference = row, systemTarget = target, systemSets = P.sdSets doc}

    reference :: Either Text (ProcessRef, Double)
    reference = do
        process <- maybe (Left "it names no reference process") Right (P.sdProcess doc)
        line <- maybe (Left "it names no reference line") Right (P.sdLine doc)
        unlessRow (maybe False ((== process) . fst . fst) (M.lookupGE (process, UUID.nil) activities)) ("it names a process the package does not hold: " <> UUID.toText process)
        flowId <- maybe (Left ("its reference line " <> T.pack (show line) <> " is not a line of process " <> UUID.toText process)) Right (M.lookup (process, line) referenceFlows)
        let row = ProcessRef process flowId
        unlessRow (M.member (process, flowId) activities) ("its reference line is no product of its own in process " <> UUID.toText process)
        flow <- maybe (Left ("its reference flow " <> UUID.toText flowId <> " is not in the package")) Right (M.lookup flowId (P.pkFlows pkg))
        factor <- case P.sdUnit doc of
            Nothing -> Right 1
            Just unit -> maybe (Left "its target unit has no factor to the reference flow's unit") Right (toReference pkg flow unit (P.sdProperty doc))
        pure (row, P.sdTarget doc * factor)

    unlessRow :: Bool -> Text -> Either Text ()
    unlessRow held why = if held then Right () else Left why

{- | The scenarios the product systems ship, each named by its system and its
set, so two systems' sets of one name stay apart. Two sets that still share a
name are both left out: which one openLCA meant is not ours to guess. A set
with no value, as openLCA may write a product system's baseline, is no
scenario.
-}
shippedScenarios :: [ProductSystem] -> (M.Map Text [ScenarioValue], [Notice])
shippedScenarios systems =
    ( M.mapMaybe (either (const Nothing) Just) scenarios
    , [ScenarioLeftOut why | Left why <- M.elems scenarios]
        <> [ValueLeftOut (name <> " · " <> redefinedName r <> ", " <> why) | (name, set) <- sets, r <- parameterSetValues set, Left why <- [scenarioValue r]]
    )
  where
    sets :: [(Text, ParameterSet)]
    sets = [(systemName system <> ": " <> parameterSetName set, set) | system <- systems, set <- systemSets system, not (null (parameterSetValues set))]

    scenarios :: M.Map Text (Either Text [ScenarioValue])
    scenarios = M.mapWithKey scenario (NE.toList <$> groupInOrder sets)

    scenario :: Text -> [ParameterSet] -> Either Text [ScenarioValue]
    scenario name = \case
        [set] -> case rights (map scenarioValue (parameterSetValues set)) of
            [] -> Left (name <> ": sets no parameter the engine reads")
            values -> Right values
        repeated -> Left (name <> ": " <> T.pack (show (length repeated)) <> " parameter sets of this name")

    -- The value a scenario keeps, or whose parameter it sets when the engine reads none of that kind.
    scenarioValue :: Redefinition -> Either Text ScenarioValue
    scenarioValue r = case redefinedContext r of
        OfDatabase -> Right ScenarioValue{svProcess = Nothing, svName = redefinedName r, svValue = redefinedValue r}
        OfProcess process -> Right ScenarioValue{svProcess = Just process, svName = redefinedName r, svValue = redefinedValue r}
        OfImpactCategory _ -> Left "an impact category's parameter"
        OfOtherContext kind _ -> Left ("a parameter of a " <> kind)

formulaCheck :: [Line] -> Maybe FormulaCheck
formulaCheck lines'
    | null outcomes = Nothing
    | otherwise =
        Just
            FormulaCheck
                { fcEvaluated = length [() | (_, Agrees) <- outcomes] + length divergent
                , fcDivergent = length divergent
                , fcUnevaluable = length refused
                , fcDivergentExample = listToMaybe divergent
                , fcUnevaluableExample = listToMaybe refused
                }
  where
    outcomes :: [(Text, Outcome)]
    outcomes = [(P.flName (lnFlow ln), lnOutcome ln) | ln <- lines', hasFormula (lnOutcome ln)]

    divergent, refused :: [Text]
    divergent = [name <> ": the file stores " <> T.pack (show stored) | (name, Diverges stored) <- outcomes]
    refused = [name <> ": " <> why | (name, Refused why) <- outcomes]

    hasFormula :: Outcome -> Bool
    hasFormula outcome = case outcome of
        NoFormula -> False
        Agrees -> True
        Diverges _ -> True
        Refused _ -> True

-- | The engine exchange a line becomes, and what linking it noticed.
engineExchange :: Context -> P.Process -> M.Map Int ProductShare -> Line -> (Exchange, [Notice])
engineExchange cx p shares ln = case (P.flType flow, P.rxSide raw) of
    -- openLCA offers "avoided" on product and waste lines; an elementary one is read as the input it is stored as.
    (P.ElementaryFlow, side) -> (biosphere side, [])
    (P.ProductFlow, P.Produced) -> (made 1, [])
    (P.ProductFlow, P.Consumed) -> linked Input
    (P.ProductFlow, P.Avoided) -> linked AvoidedProduct
    (P.WasteFlow, P.Consumed) -> (made (-1), [])
    (P.WasteFlow, P.Produced) -> waste 1
    (P.WasteFlow, P.Avoided) -> waste (-1)
  where
    raw :: P.RawExchange
    raw = lnRaw ln

    flow :: P.Flow
    flow = lnFlow ln

    amount :: Double
    amount = lnAmount ln

    spread :: Maybe Spread
    spread = fromRight Nothing (lineSpread raw)

    -- The line's amount and formula, times the sign the engine gives the line.
    signed :: Double -> Double
    signed sign = sign * amount

    formula :: Double -> Maybe ExchangeFormula
    formula sign = ExchangeFormula Nothing . Expr.times sign <$> lnFormula ln

    direction :: BioDirection
    direction = directionOf (compartmentOf (P.flCategory flow))

    location :: ExchangeLocation
    location = readExchangeLocation (maybe "" (\l -> M.findWithDefault "" l (P.pkLocations (cxPackage cx))) (P.rxLocation raw))

    {- The engine signs an elementary amount by its flow's kind: a resource
    taken, an emission made. openLCA signs it by the line's side and nets the
    two, so a resource on an output (ore returned) or an emission on an input
    (gas captured) is a negative amount of its kind. A flow with no known
    compartment counts as an emission, as the engine reads it.
    -}
    biosphere :: P.Side -> Exchange
    biosphere side =
        BiosphereExchange
            { bioFlowId = P.flId flow
            , bioAmount = signed sign
            , bioUnitId = lnUnit ln
            , bioDirection = direction
            , bioLocation = location
            , bioComment = P.rxDescription raw
            , bioPedigree = Nothing
            , bioFormula = formula sign
            , bioSpread = spread
            }
      where
        sign :: Double
        sign = case (side, direction) of
            (P.Produced, Emission) -> 1
            (P.Produced, Resource) -> -1
            (P.Consumed, Resource) -> 1
            (P.Consumed, Emission) -> -1
            (P.Avoided, Resource) -> 1
            (P.Avoided, Emission) -> -1

    technosphere :: TechRole -> Double -> Supplier -> Maybe ProductShare -> Exchange
    technosphere role sign link share =
        TechnosphereExchange
            { techFlowId = P.flId flow
            , techAmount = signed sign
            , techUnitId = lnUnit ln
            , techRole = role
            , techActivityLinkId = suTarget link
            , techSupplierClaim = suClaim link
            , techLocation = location
            , techComment = P.rxDescription raw
            , techPedigree = Nothing
            , techFormula = formula sign
            , techShare = share
            , techClassification = M.empty
            , techProperties = noProperties
            , techSpread = spread
            }

    made :: Double -> Exchange
    made sign =
        technosphere
            (if P.rxReference raw then ReferenceProduct else Coproduct)
            sign
            (Supplier Nothing ClaimByProduct [])
            (M.lookup (lnAt ln) shares)

    linked :: TechRole -> (Exchange, [Notice])
    linked role =
        ( technosphere role 1 supplier Nothing
        , suNotices supplier
        )

    waste :: Double -> (Exchange, [Notice])
    waste sign =
        ( WasteExchange
            { waFlowId = P.flId flow
            , waAmount = signed sign
            , waUnitId = lnUnit ln
            , waIsInput = False
            , waActivityLinkId = suTarget supplier
            , waSupplierClaim = suClaim supplier
            , waLocation = location
            , waComment = P.rxDescription raw
            , waPedigree = Nothing
            , waFormula = formula sign
            , waSpread = spread
            }
        , suNotices supplier
        )

    named :: Text
    named = P.prName p <> " · " <> P.flName flow

    -- The default provider when there is one, else openLCA's choice among the producers.
    supplier :: Supplier
    supplier = case P.rxProvider raw of
        Just provider -> Supplier (Just provider) (ClaimById provider) []
        Nothing -> case choose (M.findWithDefault M.empty (P.flId flow) (cxProducers cx)) of
            Nothing -> Supplier Nothing ClaimByProduct [CutOff named]
            Just (Sole pid) -> Supplier (Just pid) ClaimByProduct []
            Just (Tie pid) -> Supplier (Just pid) ClaimByProduct [Tied named]

-- | Where a line is linked, how the source named its supplier, and what choosing it noticed.
data Supplier = Supplier
    { suTarget :: !(Maybe UUID)
    , suClaim :: !SupplierClaim
    , suNotices :: ![Notice]
    }

{- | What the load says, one paragraph per kind of notice: how many, and the
first ten named.
-}
describeNotices :: [Notice] -> [Text]
describeNotices notices =
    [ T.pack (show (length details)) <> " " <> title <> foldMap ("\n  " <>) (take 10 (concat details))
    | (title, details) <- M.toList (groupInOrder [(t, maybeToList d) | (t, d) <- map headline notices])
    ]
  where
    headline :: Notice -> (Text, Maybe Text)
    headline n = case n of
        Divergent what -> ("formulas compute another amount than the file stores; the computed one is kept:", Just what)
        Unevaluable what -> ("formulas could not be evaluated; the stored amount is kept:", Just what)
        Unsettled what -> ("calculated parameters have no value:", Just what)
        WithoutFactor what -> ("products carry their process's whole inventory, for want of an allocation factor or method:", Just what)
        StrayFactor what -> ("processes have causal factors naming a product or line they do not have, or no product:", Just what)
        Tied what -> ("inputs had several producers; the first by identifier was linked:", Just what)
        CutOff what -> ("inputs have no producer in the package and stay cut off:", Just what)
        Unplaced what -> ("elementary flows have no compartment the engine knows:", Just what)
        SpreadUnread what -> ("lines state a distribution that does not read, and keep a fixed amount:", Just what)
        NotRead P.DataQuality -> ("data quality entries are not read yet", Nothing)
        NotRead P.SocialAspects -> ("processes with social aspects: those are not read yet", Nothing)
        EditionUnread what -> ("dates, years or versions of processes do not read, and are left out:", Just what)
        NotRead P.Citations -> ("processes with sources, reviews or a completeness of their flows: those are not read yet", Nothing)
        NotRead P.Costs -> ("lines with a cost: costs are not read yet", Nothing)
        ScenarioLeftOut what -> ("parameter sets of the product systems are not kept as scenarios:", Just what)
        ValueLeftOut what -> ("parameter set values the engine does not read are left out:", Just what)
        Unreferenced what -> ("product systems have a reference the reader cannot tell, and an openLCA export leaves them out:", Just what)
