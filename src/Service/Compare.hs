{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

{- | What changed between two activities, or between two versions of a
database, down to the exchanges.

Both sides are values in memory, so a comparison is a pure function of them.
The rules below are the ones a client comparing two versions would otherwise
write for itself, and each client wrote them a little differently.

* Activities pair in a cascade, each rung seeing only what the rungs before it
  left unpaired: the same process id; then the same activity identifier, for
  an activity that makes one product; then the same activity and product
  names, case and a trailing @ {GEO}@ aside (with the @ U@ or @ S@ SimaPro
  writes after it), at the same location; then the
  same reference product at the same location, from the same kind of activity;
  last, the same names cut where SimaPro cuts them, 80 characters with the
  geography, for a name longer than that.
  The second rung catches a process renamed with its product, where a format
  mints the product's identifier from its name. The third catches a release
  that regenerates its identifiers, the fourth an activity renamed around a product that kept its identifier, and the
  kind is what keeps the market for a product apart from its production. The
  fifth catches a database against its SimaPro export; it comes last because
  two long names alike over their first 80 characters are one key, and a rung
  before the others would leave them ambiguous where a stricter rung pairs them.
* A key several activities answer to, on either side, pairs none of them. They
  are reported as ambiguous and leave the cascade: a looser rung cannot settle
  what a stricter one found undecidable. A key present on one side only decides
  nothing, and its activities go on to the next rung.
* Lines pair the same way: on the flow identifier and the role, then on the
  flow name, case and geography aside, the compartment and the role, then on
  the activity that makes the flow and the role, so a product renamed with its
  process is the same line where it is bought. The role is part of a line, so a
  flow moving from input to coproduct is one line removed and one added.
* The lines of one flow in one unit are summed. When each side holds a single
  line of the flow, its supplier is compared too: a different process with
  another activity name or location (a supplier renamed in place is the same
  supplier); a flow drawn from several suppliers (two electricity mixes)
  compares its total only, so a supplier swapped among them does not show.
  A flow written in several units
  compares unit by unit when both sides write it in the same ones; otherwise it
  is named and not compared, since no sum of kilograms and grams reads as
  either.
* Amounts are equal within a relative 1e-9, the noise a re-export leaves in
  the last bits. Units compare by name, since one format reads a unit's
  identifier from the file and another mints it from the name.
-}
module Service.Compare (
    Sides (..),
    ProcessIn (..),
    resolveProcess,
    compareActivities,
    compareDatabases,
    limitComparison,
    scorePairs,
    scoreUnits,
    changesPresent,
    applicableChanges,
    pairRefusalSentence,

    -- * Lines, for the split of a score
    LineGroup (..),
    linesOf,
    pairLines,
    perBaseUnit,

    -- * Lines and units, for several processes at once
    LineKey,
    sameNameKey,
    stripGeoSuffix,
    referenceProduct,
    namesNothing,
    unitDefinition,
    onto,

    -- * The cascade, for other comparisons
    Cascade (..),
    Rung (..),
    cascadeWith,
    pairOn,
    refusing,
    close,
) where

import Control.Monad (guard, mfilter)
import Data.Foldable (asum)
import Data.Indexing (groupInOrder)
import Data.List (mapAccumL)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V

import API.Types (
    ActivityComparison (..),
    ActivityMatch (..),
    ActivitySummary (..),
    AmbiguousActivities (..),
    ChangeOutcome (..),
    ChangePresence (..),
    ChangedActivity (..),
    ChangesApplied (..),
    ChangesPresence (..),
    ChangesQuery (..),
    ChosenUnit (..),
    DatabaseComparison (..),
    ExchangeChange (..),
    LineChange (..),
    LineMatch (..),
    LineRole (..),
    PairRefusal (..),
    PairedActivities (..),
    Quantity (..),
    ScorePair (..),
    ScorePairs (..),
    ScoreUnit (..),
    ScoreUnits (..),
    SetApartPair (..),
    SummaryChange (..),
    Supplier (..),
    UncomparedLine (..),
    UncomparedReason (..),
    UnitScale (..),
    WasteSide (..),
    unresolvedFlowName,
 )
import Database.ActivityEntry (dateEntries)
import Database.Author (
    ActivityText (..),
    AmountFrom (..),
    AuthorContext (..),
    AuthoredExchange (..),
    EditedActivity (..),
    ExchangeEdit (..),
    ExchangeSelector (..),
    FlowRef (..),
    SpreadEdit (..),
    applyExchangeEdits,
    lineSelector,
    retextsAuthoredIdentity,
    unitsAdded,
    withStatedUnits,
 )
import Service (LinksByFlow, ReferenceProductInfo (..), ServiceError (..), TargetRef (..), buildCrossDBLinkMap, crossDBLinkIndex, crossDBLinksOf, mkActivitySummary, referenceProductOf, resolveActivityAndProcessId, resolveTarget)
import Types (
    Activity (..),
    BioDirection,
    Compartment,
    Database (..),
    DatasetDates,
    Exchange (..),
    FlowKind,
    NativeActivityType (..),
    ProcessId,
    ProcessRef (..),
    ProductIndex (..),
    TechRole (..),
    UUID,
    Unit (..),
    UnitDB,
    exchangeAmount,
    exchangeFlowId,
    exchangeIsProductOutput,
    exchangeIsReference,
    exchangeUnitId,
    exchanges,
    findProcessIdByActivityUUID,
    flowKindCompartment,
    flowKindName,
    getActivity,
    getUnitForExchange,
    lookupExchangeFlow,
    nonPlainExchanges,
    processIdToRef,
    processIdToText,
    refActivityUUID,
 )
import UnitConversion (UnitConfig (ucUnits), UnitDef (..), UnitReading (..), canonicalUnitFor, readUnit, unitKey)

-- | The two things compared, named so that swapping them shows at the call.
data Sides a = Sides
    { baseSide :: a
    , otherSide :: a
    }
    deriving (Eq, Show, Functor, Foldable, Traversable)

-- | One process of one database, resolved, with the links it draws from other databases.
data ProcessIn = ProcessIn
    { inDatabase :: Database
    , inProcessId :: ProcessId
    , inActivity :: Activity
    , inLinks :: LinksByFlow
    }

{- | Read a process to compare. Comparing computes nothing, so an activity the
allocation gate refuses to score still compares as it reads.
-}
resolveProcess :: Database -> Text -> Either ServiceError ProcessIn
resolveProcess db = fmap (\(pid, act) -> ProcessIn db pid act (buildCrossDBLinkMap db pid)) . resolveActivityAndProcessId db

-- ---------------------------------------------------------------------------
-- Two activities
-- ---------------------------------------------------------------------------

compareActivities :: Sides ProcessIn -> ActivityComparison
compareActivities sides =
    ActivityComparison
        { acmpBase = baseSide summaries
        , acmpOther = otherSide summaries
        , acmpSummary =
            summaryChanges summaries
                ++ datesChange (fmap (activityDates . inActivity) sides)
                ++ descriptionChange (fmap (activityDescription . inActivity) sides)
        , acmpExchanges = [change | Differs change <- verdicts]
        , acmpUncompared = [line | Uncompared line <- verdicts]
        }
  where
    summaries :: Sides ActivitySummary
    summaries = fmap summaryOf sides
    verdicts :: [LineVerdict]
    verdicts = compareLines (fmap linesOf sides)

summaryOf :: ProcessIn -> ActivitySummary
summaryOf p = mkActivitySummary (inDatabase p) (inProcessId p) (inActivity p)

summaryChanges :: Sides ActivitySummary -> [SummaryChange]
summaryChanges (Sides b o) =
    concat
        [ differing ActivityNameChanged prsActivityName
        , differing LocationChanged prsLocation
        , differing ProductNameChanged prsProductName
        , [ AllocationChanged (prsAllocationPercent b) (prsAllocationPercent o)
          | not (sameShare (prsAllocationPercent b) (prsAllocationPercent o))
          ]
        ]
  where
    differing :: (Text -> Text -> SummaryChange) -> (ActivitySummary -> Text) -> [SummaryChange]
    differing change field = [change (field b) (field o) | field b /= field o]

{- | The dates the two datasets state, when they differ: the plainest answer to
whether one side is a later version of the other.
-}
datesChange :: Sides DatasetDates -> [SummaryChange]
datesChange (Sides b o) = [DatesChanged b o | b /= o]

descriptionChange :: Sides [Text] -> [SummaryChange]
descriptionChange (Sides b o) = [DescriptionChanged b o | b /= o]

sameShare :: Maybe Double -> Maybe Double -> Bool
sameShare (Just x) (Just y) = close x y
sameShare Nothing Nothing = True
sameShare (Just _) Nothing = False
sameShare Nothing (Just _) = False

-- | Equal within the noise a re-export leaves in the last bits of a float.
close :: Double -> Double -> Bool
close x y = x == y || abs (x - y) <= 1e-9 * max (abs x) (abs y)

-- ---------------------------------------------------------------------------
-- Lines
-- ---------------------------------------------------------------------------

-- | Every line of one flow in one role on one side, its amounts summed per unit.
data LineGroup = LineGroup
    { lgFlowId :: UUID
    , lgFlowName :: Text
    , lgNameKey :: Maybe Text -- Nothing when the flow resolves nowhere: there is no name to find it by
    , lgCompartment :: Maybe Compartment
    , lgRole :: LineRole
    , lgAmounts :: M.Map Text Double -- unit name to summed amount, never empty
    , lgSuppliers :: [Maybe TargetRef] -- one per line; Nothing for a line with no supplier, or one that resolves nowhere
    , lgMakers :: [Maybe UUID] -- one per line, as 'makerOf' reads it
    , lgPositions :: [Int] -- one per line, its position among the activity's exchanges
    }

data LineKey
    = ByFlow UUID LineRole
    | ByFlowName Text (Maybe Compartment) LineRole
    | ByMaker UUID LineRole
    deriving (Eq, Ord)

data LineVerdict
    = Same
    | Differs ExchangeChange
    | Uncompared UncomparedLine

linesOf :: ProcessIn -> [LineGroup]
linesOf p =
    M.elems $
        M.fromListWith
            merge
            [((lgFlowId line, lgRole line), line) | line <- zipWith (lineOf p) [0 ..] (exchanges (inActivity p))]
  where
    merge :: LineGroup -> LineGroup -> LineGroup
    merge later earlier =
        earlier
            { lgAmounts = M.unionWith (+) (lgAmounts earlier) (lgAmounts later)
            , lgSuppliers = lgSuppliers earlier ++ lgSuppliers later
            , lgMakers = lgMakers earlier ++ lgMakers later
            , lgPositions = lgPositions earlier ++ lgPositions later
            }

lineOf :: ProcessIn -> Int -> Exchange -> LineGroup
lineOf p position ex =
    LineGroup
        { lgFlowId = exchangeFlowId ex
        , lgFlowName = maybe (unresolvedFlowName (exchangeFlowId ex)) flowKindName flow
        , lgNameKey = normalName . flowKindName <$> flow
        , lgCompartment = flowKindCompartment =<< flow
        , lgRole = roleOf ex
        , lgAmounts = M.singleton (unitNameOf (dbUnits db) ex) (exchangeAmount ex)
        , lgSuppliers = [supplier]
        , lgMakers = [makerOf p ex supplier]
        , lgPositions = [position]
        }
  where
    db :: Database
    db = inDatabase p
    supplier :: Maybe TargetRef
    supplier = resolveTarget db (inLinks p) ex
    flow :: Maybe FlowKind
    flow = lookupExchangeFlow db ex

{- | The activity that makes the flow of a line, when it makes nothing else:
the process itself for its own reference, its supplier for what it buys. A
supplier in another database has no identifier to read here.
-}
makerOf :: ProcessIn -> Exchange -> Maybe TargetRef -> Maybe UUID
makerOf p ex supplier
    | exchangeIsReference ex = soleActivityOf p
    | otherwise = supplier >>= refActivityUUID . trProcessId >>= soleProductActivity (inDatabase p)

-- | The identifier of the activity of a process, when it makes one product.
soleActivityOf :: ProcessIn -> Maybe UUID
soleActivityOf p = processIdToRef (inDatabase p) (inProcessId p) >>= soleProductActivity (inDatabase p) . prActivity

{- | An activity identifier, when the activity makes one product: that of an
activity that makes several names none of them, be they a process each or the
coproducts of a block kept whole.
-}
soleProductActivity :: Database -> UUID -> Maybe UUID
soleProductActivity db activity = do
    sole <- findProcessIdByActivityUUID db activity >>= getActivity db
    guard (length (filter makes (nonPlainExchanges sole)) == 1)
    pure activity
  where
    makes :: Exchange -> Bool
    makes line = exchangeIsReference line || exchangeIsProductOutput line

{- | A unit by its name, since one format reads a unit's identifier from the
file and another mints it from the name. A unit the registry lacks has no name
to compare by: its identifier stands in, visibly, so it neither passes for a
real unit nor matches an unresolved unit of another identifier.
-}
unitNameOf :: UnitDB -> Exchange -> Text
unitNameOf units ex =
    maybe ("<unresolved unit " <> UUID.toText (exchangeUnitId ex) <> ">") unitName (getUnitForExchange units ex)

roleOf :: Exchange -> LineRole
roleOf TechnosphereExchange{techRole = role} = TechLine role
roleOf BiosphereExchange{bioDirection = direction} = BioLine direction
roleOf WasteExchange{waIsInput = consumed} = WasteLine (if consumed then WasteInput else WasteOutput)

lineKey :: LineMatch -> LineGroup -> Maybe LineKey
lineKey SameFlow line = Just (ByFlow (lgFlowId line) (lgRole line))
lineKey SameFlowName line = (\name -> ByFlowName name (lgCompartment line) (lgRole line)) <$> lgNameKey line
lineKey SameSupplier line = (\maker -> ByMaker maker (lgRole line)) <$> soleMaker line

-- | What makes the lines of several processes one: the name of their flow, or the flow itself when it has none.
sameNameKey :: LineGroup -> LineKey
sameNameKey line = fromMaybe (ByFlow (lgFlowId line) (lgRole line)) (lineKey SameFlowName line)

compareLines :: Sides [LineGroup] -> [LineVerdict]
compareLines sides =
    map (severalFlows . snd) (cAmbiguous paired)
        ++ L.sortOn
            verdictOrder
            ( concat [judgePair match pair | (match, pair) <- cPairs paired]
                ++ map judgeRemoved (baseSide (cUnpaired paired))
                ++ map judgeAdded (otherSide (cUnpaired paired))
            )
  where
    paired :: Cascade LineMatch LineGroup
    paired = pairLines sides

-- | The lines of two processes paired: by flow, then by flow name, then by the process that makes them.
pairLines :: Sides [LineGroup] -> Cascade LineMatch LineGroup
pairLines = cascade lineKey [SameFlow, SameFlowName, SameSupplier]

{- | Two sides that write a flow in the same units, each amount close, say the
same thing however many units that is. Otherwise the change is stated when each
side holds one unit, and named as not compared when a side holds several. The
supplier is judged apart, so a line can change both.
-}
judgePair :: LineMatch -> Sides LineGroup -> [LineVerdict]
judgePair match pair = amountVerdict : supplierVerdict
  where
    amountVerdict
        | sameAmounts (lgAmounts (baseSide pair)) (lgAmounts (otherSide pair)) = Same
        | otherwise =
            maybe
                (Uncompared (uncomparedOn (baseSide pair) (mixedUnits (fmap unitsOf pair))))
                (Differs . changeOn (baseSide pair) . uncurry (LineChanged match))
                ((,) <$> singleUnit (baseSide pair) <*> singleUnit (otherSide pair))
    -- The same process, renamed, is the same supplier: a copy keeps the
    -- process ids of its source, so renaming a supplier there changes none of
    -- the activities that buy from it. Nor does a release that mints a
    -- product's identifier from its name and renames both. Two releases that
    -- re-number their processes are told apart by name and location alone.
    supplierVerdict = case fmap soleTarget pair of
        Sides (Just before) (Just after)
            | trProcessId before /= trProcessId after
            , not sameMaker
            , supplierOf before /= supplierOf after ->
                [Differs (changeOn (baseSide pair) (SupplierChanged (supplierOf before) (supplierOf after)))]
        _ -> []
    sameMaker :: Bool
    sameMaker = case fmap soleMaker pair of
        Sides (Just before) (Just after) -> before == after
        _ -> False

{- | The supplier of a flow drawn from one line. A line whose supplier resolves
nowhere has none to compare: a broken link is not a new supplier.
-}
soleTarget :: LineGroup -> Maybe TargetRef
soleTarget line = case lgSuppliers line of
    [target] -> target
    _ -> Nothing

-- | The activity that makes the flow on every line it is drawn from.
soleMaker :: LineGroup -> Maybe UUID
soleMaker line = case L.nub (lgMakers line) of
    [maker] -> maker
    _ -> Nothing

-- | A supplier as a change names it.
supplierOf :: TargetRef -> Supplier
supplierOf target = Supplier (trName target) (trLocation target)

sameAmounts :: M.Map Text Double -> M.Map Text Double -> Bool
sameAmounts base other = M.keys base == M.keys other && and (M.intersectionWith close base other)

judgeRemoved :: LineGroup -> LineVerdict
judgeRemoved line =
    maybe
        (Uncompared (uncomparedOn line (mixedUnits (Sides (unitsOf line) []))))
        (Differs . changeOn line . LineRemoved)
        (singleUnit line)

judgeAdded :: LineGroup -> LineVerdict
judgeAdded line =
    maybe
        (Uncompared (uncomparedOn line (mixedUnits (Sides [] (unitsOf line)))))
        (Differs . changeOn line . LineAdded)
        (singleUnit line)

severalFlows :: Sides (NonEmpty LineGroup) -> LineVerdict
severalFlows groups =
    Uncompared $
        uncomparedOn
            (NE.head (baseSide groups))
            (SeveralFlows (flowIds (baseSide groups)) (flowIds (otherSide groups)))
  where
    flowIds :: NonEmpty LineGroup -> [UUID]
    flowIds = map lgFlowId . NE.toList

mixedUnits :: Sides [Text] -> UncomparedReason
mixedUnits units = MixedUnits (baseSide units) (otherSide units)

unitsOf :: LineGroup -> [Text]
unitsOf = M.keys . lgAmounts

singleUnit :: LineGroup -> Maybe Quantity
singleUnit line = case M.toList (lgAmounts line) of
    [(unit, amount)] -> Just Quantity{qtyAmount = amount, qtyUnit = unit}
    [] -> Nothing
    (_ : _ : _) -> Nothing

changeOn :: LineGroup -> LineChange -> ExchangeChange
changeOn line change =
    ExchangeChange
        { ecFlowId = lgFlowId line
        , ecFlowName = lgFlowName line
        , ecCompartment = lgCompartment line
        , ecRole = lgRole line
        , ecChange = change
        }

uncomparedOn :: LineGroup -> UncomparedReason -> UncomparedLine
uncomparedOn line reason =
    UncomparedLine
        { ulFlowName = lgFlowName line
        , ulCompartment = lgCompartment line
        , ulRole = lgRole line
        , ulReason = reason
        }

-- | Changed lines read in flow order; the verdicts that are no change sort anywhere, being dropped.
verdictOrder :: LineVerdict -> Maybe (Text, LineRole)
verdictOrder Same = Nothing
verdictOrder (Differs change) = Just (ecFlowName change, ecRole change)
verdictOrder (Uncompared line) = Just (ulFlowName line, ulRole line)

-- ---------------------------------------------------------------------------
-- Changes looked for in one activity
-- ---------------------------------------------------------------------------

{- | Whether an activity already says what each change says: what a reader
proposed against one version, asked of a later one. A text is judged by
equality, an amount within the same noise a comparison allows.
-}
changesPresent :: ProcessIn -> ChangesQuery -> ChangesPresence
changesPresent p query =
    ChangesPresence
        { cpSummary = map (summaryPresence p) (cqSummary query)
        , cpExchanges = map (exchangePresence (linesOf p)) (cqExchanges query)
        }

summaryPresence :: ProcessIn -> SummaryChange -> ChangePresence
summaryPresence p = \case
    ActivityNameChanged before after -> judged (==) (prsActivityName summary) before after
    LocationChanged before after -> judged (==) (prsLocation summary) before after
    ProductNameChanged before after -> judged (==) (prsProductName summary) before after
    AllocationChanged before after -> judged sameShare (prsAllocationPercent summary) before after
    DatesChanged before after -> judged (==) (activityDates (inActivity p)) before after
    DescriptionChanged before after -> judged (==) (activityDescription (inActivity p)) before after
  where
    summary :: ActivitySummary
    summary = summaryOf p

-- | What the activity says now, against what the change replaced and what it made it say.
judged :: (a -> a -> Bool) -> a -> a -> a -> ChangePresence
judged same now before after
    | same now after = ChangePresent
    | same now before = ChangeAbsent
    | otherwise = ChangeDifferent

exchangePresence :: [LineGroup] -> ExchangeChange -> ChangePresence
exchangePresence groups change = case lineLook groups change of
    LookPresent -> ChangePresent
    LookDifferent -> ChangeDifferent
    LookGone -> ChangeLineGone
    Lacks _ -> ChangeAbsent

-- | What an activity says of a change to one of its lines.
data LineLook = LookPresent | LookDifferent | LookGone | Lacks Absence

-- | What a line change asks of an activity that does not say it yet.
data Absence
    = AddLine Quantity
    | RemoveLine LineGroup
    | SetLine LineGroup Quantity
    | MoveLine LineGroup Supplier

lineLook :: [LineGroup] -> ExchangeChange -> LineLook
lineLook groups change = case (ecChange change, lineFor groups change) of
    (_, Several) -> LookGone
    (LineAdded after, Missing) -> Lacks (AddLine after)
    (LineAdded after, Found line) -> if holds after line then LookPresent else LookDifferent
    (LineRemoved _, Missing) -> LookPresent
    (LineRemoved before, Found line) -> if holds before line then Lacks (RemoveLine line) else LookDifferent
    (LineChanged{}, Missing) -> LookGone
    (LineChanged _ before after, Found line) -> looked (judged sameAmount (singleUnit line) (Just before) (Just after)) (SetLine line after)
    (SupplierChanged _ _, Missing) -> LookGone
    (SupplierChanged before after, Found line) -> looked (judged (==) (supplierOf <$> soleTarget line) (Just before) (Just after)) (MoveLine line after)
  where
    holds :: Quantity -> LineGroup -> Bool
    holds q line = sameAmount (Just q) (singleUnit line)
    looked :: ChangePresence -> Absence -> LineLook
    looked presence absence = case presence of
        ChangePresent -> LookPresent
        ChangeAbsent -> Lacks absence
        ChangeDifferent -> LookDifferent
        ChangeLineGone -> LookGone

-- | One unit on both sides, and amounts close in it; a line in several units holds no one quantity.
sameAmount :: Maybe Quantity -> Maybe Quantity -> Bool
sameAmount (Just a) (Just b) = qtyUnit a == qtyUnit b && close (qtyAmount a) (qtyAmount b)
sameAmount _ _ = False

data Found a = Found a | Missing | Several

{- | The line a change is about, found by flow and role, else by the flow's
name, compartment and role. A change names no supplier, so a line buying a
product since renamed is not found.
-}
lineFor :: [LineGroup] -> ExchangeChange -> Found LineGroup
lineFor groups change = case [line | line <- groups, lgFlowId line == ecFlowId change, lgRole line == ecRole change] of
    [line] -> Found line
    _ -> case [line | line <- groups, lgNameKey line == Just nameKey, lgCompartment line == ecCompartment change, lgRole line == ecRole change] of
        [] -> Missing
        [line] -> Found line
        _ -> Several
  where
    nameKey :: Text
    nameKey = normalName (ecFlowName change)

-- ---------------------------------------------------------------------------
-- Changes applied to one activity
-- ---------------------------------------------------------------------------

{- | What a change asks of an activity that does not say it yet: the edits
that would make it say it, or why no edit can.
-}
data Landing = Lands [ExchangeEdit] | Stays ChangeOutcome

-- | A change of the request, as asked: what is checked again once edits land.
data Asked = AskedSummary SummaryChange | AskedLine ExchangeChange

-- | Where a request stands: the edits accepted, the changes they carry, and the activity they make.
data Accepted = Accepted [ExchangeEdit] [Asked] ProcessIn

{- | The edits that make an activity say each change it does not say yet, and
what came of every change. A change only lands where the activity still says
what it replaced: a value the database changed otherwise is never overwritten.

Each change is tried against the ones accepted before it, so one an edit
refuses is reported with the engine's reason and does not hold back the
others. A change the accepted edits already make is applied without an edit of
its own, and one whose edits would undo an accepted change is refused. The
edits returned are the ones tried together last: committing them changes the
activity exactly as the outcomes say.
-}
applicableChanges :: AuthorContext -> ProcessIn -> ChangesQuery -> (ChangesApplied, [ExchangeEdit])
applicableChanges ctx p query =
    ( ChangesApplied{capSummary = summaryOutcomes, capExchanges = exchangeOutcomes}
    , inEditOrder accepted
    )
  where
    groups :: [LineGroup]
    groups = linesOf p
    asked :: [(Asked, Landing)]
    asked =
        [(AskedSummary change, summaryLanding change (summaryPresence p change)) | change <- cqSummary query]
            <> [(AskedLine change, exchangeLanding p groups (cqExchanges query) change) | change <- cqExchanges query]
    accepted :: [ExchangeEdit]
    outcomes :: [ChangeOutcome]
    (Accepted accepted _ _, outcomes) = mapAccumL try (Accepted [] [] p) asked
    try :: Accepted -> (Asked, Landing) -> (Accepted, ChangeOutcome)
    try sofar@(Accepted edits held now) (change, landing) = case landing of
        Stays outcome -> (sofar, outcome)
        Lands more
            | presentIn now change -> (Accepted edits (change : held) now, OutcomeApplied)
            | Just why <- retextsIdentity (edits <> more) -> refused why
            | otherwise -> case applyExchangeEdits ctx (inEditOrder (edits <> more)) (inActivity p) of
                Left errs -> refused (T.intercalate "; " errs)
                Right edited
                    | any (/= 1) (eaMatched edited) -> refused "Several lines answer to it: an edit would change each of them."
                    | not (all (presentIn after) (change : held)) -> refused "Another change of this request says otherwise."
                    | otherwise -> (Accepted (edits <> more) (change : held) after, OutcomeApplied)
                  where
                    -- Read in the unit rows the edits were applied with: a
                    -- row a stated unit brings in names its new lines.
                    after :: ProcessIn
                    after = p{inActivity = eaActivity edited, inDatabase = (inDatabase p){dbUnits = dbUnits (acDb (withStatedUnits (unitsAdded (edits <> more)) ctx))}}
      where
        refused :: Text -> (Accepted, ChangeOutcome)
        refused why = (sofar, OutcomeNotApplicable why)
    -- An activity written here is keyed by its name and location, which an edit must leave alone.
    retextsIdentity :: [ExchangeEdit] -> Maybe Text
    retextsIdentity edits = do
        ref <- processIdToRef (inDatabase p) (inProcessId p)
        retextsAuthoredIdentity ref (inActivity p) edits
    summaryOutcomes :: [ChangeOutcome]
    exchangeOutcomes :: [ChangeOutcome]
    (summaryOutcomes, exchangeOutcomes) = splitAt (length (cqSummary query)) outcomes

-- | Whether an activity says a change of the request.
presentIn :: ProcessIn -> Asked -> Bool
presentIn p = \case
    AskedSummary change -> summaryPresence p change == ChangePresent
    AskedLine change -> exchangePresence (linesOf p) change == ChangePresent

{- | Texts first, then amounts and comments on the lines as they are, then supplier
changes and removals, then additions: an amount set on a line before it moves to
another supplier stays with it, a line removed before its amount is set is a
refusal.
-}
inEditOrder :: [ExchangeEdit] -> [ExchangeEdit]
inEditOrder = L.sortOn rank
  where
    rank :: ExchangeEdit -> Int
    rank = \case
        SetText _ -> 0
        SetParameter _ _ -> 0
        SetAmount{} -> 1
        SetFormula _ _ -> 1
        SetProperty{} -> 1
        SetComment _ _ -> 1
        SetSupplier _ _ -> 2
        RemoveExchange _ -> 2
        RemoveParameter _ -> 2
        AddExchange _ _ -> 3

summaryLanding :: SummaryChange -> ChangePresence -> Landing
summaryLanding change = \case
    ChangePresent -> Stays OutcomePresent
    ChangeDifferent -> Stays OutcomeDifferent
    ChangeLineGone -> Stays OutcomeLineGone
    ChangeAbsent -> case change of
        ActivityNameChanged _ after -> Lands [SetText (ActivityName after)]
        LocationChanged _ after -> Lands [SetText (ActivityLocation after)]
        DescriptionChanged _ after -> Lands [SetText (ActivityDescription after)]
        ProductNameChanged _ _ -> notApplicable "An edit does not rename a product."
        AllocationChanged _ _ -> notApplicable "An edit does not change an allocation."
        DatesChanged before after -> Lands (map (SetText . ActivityStates) (dateEntries before after))

notApplicable :: Text -> Landing
notApplicable = Stays . OutcomeNotApplicable

exchangeLanding :: ProcessIn -> [LineGroup] -> [ExchangeChange] -> ExchangeChange -> Landing
exchangeLanding p groups query change = case lineLook groups change of
    LookPresent -> Stays OutcomePresent
    LookDifferent -> Stays OutcomeDifferent
    LookGone -> Stays OutcomeLineGone
    Lacks absence -> either notApplicable Lands $ case absence of
        AddLine after -> pure . (`AddExchange` FromCall) <$> addedLine (inDatabase p) change after
        RemoveLine line -> pure . RemoveExchange <$> selectorOf (inActivity p) line
        SetLine line after -> sameUnit line after *> (pure . (\selector -> SetAmount selector (qtyAmount after) FromCall KeepSpread) <$> selectorOf (inActivity p) line)
        MoveLine line after -> do
            sel <- selectorOf (inActivity p) line
            provider <- producerNamed (inDatabase p) (lgFlowId line) after
            case ecRole change of
                TechLine Input -> pure [SetSupplier sel provider]
                _ -> do
                    quantity <- amountAfter line
                    added <- linkedLine (ecRole change) provider quantity
                    pure [RemoveExchange sel, AddExchange added FromCall]
  where
    -- An input keeps its line when its supplier changes, so an amount changed
    -- too lands on its own. A waste output is written again: it takes the new
    -- amount, as long as the activity still holds the old one.
    amountAfter :: LineGroup -> Either Text Quantity
    amountAfter line = case [after | other <- query, sameLine other, Lacks (SetLine _ after) <- [lineLook groups other]] of
        (after : _) -> after <$ sameUnit line after
        [] -> maybe (Left "The line is in several units.") Right (singleUnit line)
    sameLine :: ExchangeChange -> Bool
    sameLine other = ecFlowId other == ecFlowId change && ecRole other == ecRole change

-- | A change stated in the unit the line has: an edit writes a number, never a unit.
sameUnit :: LineGroup -> Quantity -> Either Text ()
sameUnit line after = case singleUnit line of
    Just now
        | qtyUnit now == qtyUnit after -> Right ()
        | otherwise -> Left ("The change is in " <> qtyUnit after <> " and the line in " <> qtyUnit now <> ".")
    Nothing -> Left "The line is in several units."

{- | How an edit names the one line a group holds: by what the line stores,
as every edit does, so a line supplied from another database is named as
well as one linked in this one.
-}
selectorOf :: Activity -> LineGroup -> Either Text ExchangeSelector
selectorOf act line = case [ex | ex <- exchanges act, exchangeFlowId ex == lgFlowId line, roleOf ex == lgRole line] of
    [ex] -> maybe (Left (unreachable (lgRole line))) Right (lineSelector ex)
    _ : _ : _ -> Left "Several lines answer to this flow: an edit would change each of them."
    [] -> Left "The process holds no such line."

unreachable :: LineRole -> Text
unreachable = \case
    TechLine ReferenceProduct -> "An edit does not reach the reference product."
    TechLine Coproduct -> "An edit does not reach a coproduct."
    TechLine AvoidedProduct -> "An edit does not reach an avoided product."
    TechLine ReferenceInput -> "An edit does not reach the waste a treatment takes in."
    TechLine Input -> "An edit reaches an input by its supplier."
    BioLine _ -> "An edit reaches an emission or resource line by its flow."
    WasteLine WasteInput -> "An edit does not reach the waste a treatment takes in."
    WasteLine WasteOutput -> "An edit reaches a waste output by its treatment."

{- | The line a change adds. A change keeps the flow of an added line, not its
supplier: the one activity of this database that makes the flow supplies it.
-}
addedLine :: Database -> ExchangeChange -> Quantity -> Either Text AuthoredExchange
addedLine db change quantity = case ecRole change of
    BioLine direction -> Right (bioLine (ecFlowId change) direction quantity)
    _ -> case makersOf db (ecFlowId change) of
        [pid] -> linkedLine (ecRole change) (processIdToText db pid) quantity
        [] -> Left "No process of this database makes this product, so none can supply the added line."
        _ -> Left "Several processes of this database make this product: the change does not say which one supplies the added line."

bioLine :: UUID -> BioDirection -> Quantity -> AuthoredExchange
bioLine flowId direction quantity =
    AuthoredBio{abFlow = FlowById flowId, abDirection = direction, abAmount = qtyAmount quantity, abUnit = Just (qtyUnit quantity), abComment = Nothing, abSpread = Nothing}

-- | A line drawn from a supplier, or sent to a treatment, of this database.
linkedLine :: LineRole -> Text -> Quantity -> Either Text AuthoredExchange
linkedLine role provider quantity = case role of
    TechLine Input -> Right AuthoredTechInput{atiProvider = provider, atiAmount = qtyAmount quantity, atiUnit = Just (qtyUnit quantity), atiComment = Nothing, atiSpread = Nothing}
    WasteLine WasteOutput -> Right AuthoredWasteOutput{awProvider = provider, awAmount = qtyAmount quantity, awUnit = Just (qtyUnit quantity), awComment = Nothing, awSpread = Nothing}
    other -> Left (unreachable other)

-- | The activities of this database that make a flow.
makersOf :: Database -> UUID -> [ProcessId]
makersOf db flowId = maybe [] NE.toList (M.lookup flowId (piByUUID (dbProductIndex db)))

-- | The one activity of this database that makes a flow and is named as the supplier.
producerNamed :: Database -> UUID -> Supplier -> Either Text Text
producerNamed db flowId supplier =
    case filter named (makersOf db flowId) of
        [pid] -> Right (processIdToText db pid)
        [] -> Left ("No process of this database named " <> described <> " makes this product.")
        _ -> Left ("Several processes of this database named " <> described <> " make this product.")
  where
    named :: ProcessId -> Bool
    named pid = maybe False (\act -> Supplier (activityName act) (activityLocation act) == supplier) (getActivity db pid)
    described :: Text
    described = supActivityName supplier <> " {" <> supLocation supplier <> "}"

-- ---------------------------------------------------------------------------
-- Two databases
-- ---------------------------------------------------------------------------

-- | The kind of activity a source says a dataset is.
data ActivityGenre
    = EcoSpoldGenre Int
    | SimaProGenre Text
    | ILCDGenre Text
    deriving (Eq, Ord)

data NamesKey = NamesKey
    { nkActivity :: Text
    , nkLocation :: Text
    , nkProduct :: Text
    }
    deriving (Eq, Ord)

data ProductKey = ProductKey
    { pkFlow :: UUID
    , pkLocation :: Text
    , pkGenre :: Maybe ActivityGenre
    }
    deriving (Eq, Ord)

data ActivityKey
    = ByProcess ProcessRef
    | ByActivity UUID
    | ByNames NamesKey
    | ByProduct ProductKey
    deriving (Eq, Ord)

compareDatabases :: Sides Database -> DatabaseComparison
compareDatabases dbs =
    DatabaseComparison
        { dbcAddedCount = length added
        , dbcRemovedCount = length removed
        , dbcChangedCount = length changed
        , dbcRedatedCount = length redated
        , dbcAmbiguousCount = length ambiguous
        , dbcUnchangedCount = length unchanged
        , dbcAdded = added
        , dbcRemoved = removed
        , dbcChanged = changed
        , dbcRedated = redated
        , dbcAmbiguous = ambiguous
        , dbcUnchanged = unchanged
        }
  where
    paired :: Cascade ActivityMatch ProcessIn
    paired = pairProcesses dbs
    redated, changed :: [ChangedActivity]
    (redated, changed) =
        L.partition
            (onlyRedated . chaComparison)
            [ChangedActivity{chaMatch = match, chaComparison = c} | (match, c) <- differing]
    sameOnBoth, differing :: [(ActivityMatch, ActivityComparison)]
    (sameOnBoth, differing) =
        L.partition (identical . snd) $
            L.sortOn
                (summaryOrder . acmpOther . snd)
                [(match, compareActivities pair) | (match, pair) <- cPairs paired]
    unchanged :: [PairedActivities]
    unchanged =
        [ PairedActivities{pamMatch = match, pamBase = acmpBase c, pamOther = acmpOther c}
        | (match, c) <- sameOnBoth
        ]
    added :: [ActivitySummary]
    added = summariesOf (otherSide (cUnpaired paired))
    removed :: [ActivitySummary]
    removed = summariesOf (baseSide (cUnpaired paired))
    ambiguous :: [AmbiguousActivities]
    ambiguous =
        L.sortOn
            (fmap summaryOrder . listToMaybe . ambBase)
            [ AmbiguousActivities
                { ambMatch = match
                , ambBase = summariesOf (NE.toList (baseSide candidates))
                , ambOther = summariesOf (NE.toList (otherSide candidates))
                }
            | (match, candidates) <- cAmbiguous paired
            ]

-- | The activities of two databases as the cascade pairs them, before any line is compared.
pairProcesses :: Sides Database -> Cascade ActivityMatch ProcessIn
pairProcesses dbs = cascadeWith activityRung [minBound .. maxBound] (fmap processesOf dbs)

{- | Every pair of two databases with what turns a score of the other activity
into one per unit of the base activity's reference product, or why nothing
can. A score is per one unit of the reference product whatever amount the
source writes, so only the two units count: a score per MJ times 3.6 is a
score per kWh.
-}
scorePairs :: UnitConfig -> Sides Database -> ScorePairs
scorePairs units dbs =
    ScorePairs
        { spsPairs = [ScorePair match (idOf base) (idOf other) (nameOf base) (locationOf base) scale | (match, Sides base other, Right scale) <- scaled]
        , spsSetApart = [SetApartPair (idOf base) (idOf other) (nameOf base) (locationOf base) why | (_, Sides base other, Left why) <- scaled]
        , spsUnpairedBaseCount = length (baseSide (cUnpaired paired))
        , spsUnpairedOtherCount = length (otherSide (cUnpaired paired))
        , spsAmbiguousCount = length (cAmbiguous paired)
        }
  where
    paired :: Cascade ActivityMatch ProcessIn
    paired = pairProcesses dbs
    scaled :: [(ActivityMatch, Sides ProcessIn, Either PairRefusal Double)]
    scaled = [(match, sides, perBaseUnit units sides) | (match, sides) <- cPairs paired]
    idOf, nameOf, locationOf :: ProcessIn -> Text
    idOf p = processIdToText (inDatabase p) (inProcessId p)
    nameOf = activityName . inActivity
    locationOf = activityLocation . inActivity

-- | What a score of the other activity is multiplied by to be per one unit of the base one's reference product.
perBaseUnit :: UnitConfig -> Sides ProcessIn -> Either PairRefusal Double
perBaseUnit units sides = traverse referenceUnit sides >>= onto units

{- | What a score per one other unit is multiplied by to be per one base unit:
a score per tonne times 0.001 is a score per kilogram, one per megajoule times
3.6 is one per kilowatt hour.
-}
onto :: UnitConfig -> Sides Text -> Either PairRefusal Double
onto units (Sides baseUnit otherUnit) = do
    baseDef <- unitDefinition units baseUnit
    otherDef <- unitDefinition units otherUnit
    if
        | udDimension baseDef /= udDimension otherDef -> Left (DifferentMeasures baseUnit otherUnit)
        | udFactor baseDef == 0 -> Left (ZeroFactor baseUnit)
        | udFactor otherDef == 0 -> Left (ZeroFactor otherUnit)
        | otherwise -> Right (udFactor baseDef / udFactor otherDef)

-- | Why a pair is refused, as a phrase that follows a process's name.
pairRefusalSentence :: PairRefusal -> Text
pairRefusalSentence NoReferenceProduct = "no reference product"
pairRefusalSentence UnregisteredUnit = "a reference product in a unit its own database does not register"
pairRefusalSentence (UnknownUnit unit) = "no unit table knows " <> unit
pairRefusalSentence (AmbiguousUnit unit) = unit <> " reads as more than one unit"
pairRefusalSentence (DifferentMeasures base other) = base <> " and " <> other <> " measure different things"
pairRefusalSentence (ZeroFactor unit) = unit <> " is worth zero in the unit table"

-- | The unit a process's score is per: the one its database registers for its reference product.
referenceUnit :: ProcessIn -> Either PairRefusal Text
referenceUnit = fmap qtyUnit . referenceProduct

-- | The reference product of a process, as its source writes its amount.
referenceProduct :: ProcessIn -> Either PairRefusal Quantity
referenceProduct p = do
    reference <- maybe (Left NoReferenceProduct) Right (L.find exchangeIsReference (nonPlainExchanges (inActivity p)))
    maybe (Left UnregisteredUnit) (Right . Quantity (exchangeAmount reference) . unitName) (getUnitForExchange (dbUnits (inDatabase p)) reference)

unitDefinition :: UnitConfig -> Text -> Either PairRefusal UnitDef
unitDefinition units unit = case readUnit units unit of
    ReadExact def -> Right def
    ReadRespelt _ def -> Right def
    ReadAmbiguous{} -> Left (AmbiguousUnit unit)
    ReadUnknown -> Left (UnknownUnit unit)

{- | Whether an id failed because nothing goes by it. As the batch scores sort
ids: any other failure is an id unusable as sent.
-}
namesNothing :: ServiceError -> Bool
namesNothing = \case
    ActivityNotFound _ -> True
    InvalidUUID _ -> False
    InvalidProcessId _ -> False
    AmbiguousActivity _ -> False
    FlowNotFound _ -> False
    NotScorable _ -> False
    MatrixError _ -> False
    Withheld _ -> False
    ParameterRefused _ -> False
    NoSuchLine _ -> False
    ChainRefused _ -> False

{- | The score of each asked process of the database put per one @target@, or
set apart with why it cannot be. Each process is named by the id it was asked
by. A target the table cannot read is said once, and sets every process apart
under that reason rather than refusing the question, so a reader still has the
units of the processes to choose from.
-}
scoreUnits :: UnitConfig -> Text -> Database -> [Text] -> ScoreUnits
scoreUnits units target db asked =
    ScoreUnits
        { susUnit = unitKey units target
        , susReading = either NotUnderstood (Understood . sameMeasure units target) chosen
        , susProcesses = [scale processId p | (processId, Right p) <- attempts]
        , susNotFound = [processId | (processId, Left err) <- attempts, namesNothing err]
        , susInvalid = [processId | (processId, Left err) <- attempts, not (namesNothing err)]
        }
  where
    -- A unit of factor zero reads, but nothing can be put per it.
    chosen :: Either PairRefusal UnitDef
    chosen = unitDefinition units target >>= \def -> if udFactor def == 0 then Left (ZeroFactor target) else Right def
    attempts :: [(Text, Either ServiceError ProcessIn)]
    attempts = [(processId, resolveProcess db processId) | processId <- asked]
    scale :: Text -> ProcessIn -> ScoreUnit
    scale processId p =
        ScoreUnit
            { suProcessId = processId
            , suActivityName = activityName (inActivity p)
            , suLocation = activityLocation (inActivity p)
            , suProductUnit = either (const Nothing) Just productUnit
            , suScale = either SetApart Scaled (chosen *> (productUnit >>= onto units . Sides target))
            }
      where
        productUnit :: Either PairRefusal Text
        productUnit = referenceUnit p

{- | The units the table measures what @target@ measures in, one spelling per
factor, smallest first. Of the spellings sharing a factor, the target's own
comes first, then the quantity's reference unit, then the shortest: a reader
picking a unit wants @t@, not every alias of a tonne.
-}
sameMeasure :: UnitConfig -> Text -> UnitDef -> [Text]
sameMeasure units target targetDef = map (L.minimumBy (comparing preference) . fmap snd) (NE.groupAllWith fst candidates)
  where
    candidates :: [(Double, Text)]
    candidates = [(udFactor def, spelling) | (spelling, def) <- M.toList (ucUnits units), udDimension def == udDimension targetDef, udFactor def /= 0]
    own :: Text
    own = unitKey units target
    reference :: Maybe Text
    reference = canonicalUnitFor units target
    preference :: Text -> (Bool, Bool, Int, Text)
    preference spelling = (spelling /= own, Just spelling /= reference, T.length spelling, spelling)

-- | Keep the first @n@ entries of each list. The counts still cover them all.
limitComparison :: Int -> DatabaseComparison -> DatabaseComparison
limitComparison n c =
    c
        { dbcAdded = take n (dbcAdded c)
        , dbcRemoved = take n (dbcRemoved c)
        , dbcChanged = take n (dbcChanged c)
        , dbcRedated = take n (dbcRedated c)
        , dbcAmbiguous = take n (dbcAmbiguous c)
        , dbcUnchanged = take n (dbcUnchanged c)
        }

processesOf :: Database -> [ProcessIn]
processesOf db = zipWith (\pid act -> ProcessIn db pid act (crossDBLinksOf db index pid)) [0 ..] (V.toList (dbActivities db))
  where
    index :: M.Map UUID LinksByFlow
    index = crossDBLinkIndex db

{- | SimaPro writes no name longer than its cut, so of two names cut alike one at
least is 80 characters or fewer; two longer ones were never cut, and differ.
-}
activityRung :: ActivityMatch -> Sides [ProcessIn] -> Rung ProcessIn
activityRung SameCutNames = refusing (all ((> 80) . T.length . activityName . inActivity)) . pairOn (activityKey SameCutNames)
activityRung match = pairOn (activityKey match)

activityKey :: ActivityMatch -> ProcessIn -> Maybe ActivityKey
activityKey match p = case match of
    SameProcessId -> ByProcess <$> processIdToRef db (inProcessId p)
    SameActivityId -> ByActivity <$> soleActivityOf p
    SameNames -> byNames normalName <$> productName
    SameCutNames -> byNames cutName <$> productName
    SameProduct ->
        byProduct . exchangeFlowId <$> L.find exchangeIsReference (nonPlainExchanges act)
  where
    db :: Database
    db = inDatabase p
    act :: Activity
    act = inActivity p
    -- A reference whose flow is unknown has no name to pair on.
    productName :: Maybe Text
    productName = mfilter (not . T.null) (rpName <$> referenceProductOf (dbTechFlows db) (dbUnits db) act)
    byNames :: (Text -> Text) -> Text -> ActivityKey
    byNames normal name =
        ByNames
            NamesKey
                { nkActivity = normal (activityName act)
                , nkLocation = activityLocation act
                , nkProduct = normal name
                }
    -- A name already cut has no closing brace, so it keeps its tag and the cut
    -- gives it back. A name shorter than the cut is its whole name, which the
    -- names rung has already tried.
    cutName :: Text -> Text
    cutName name = T.toCaseFold (T.stripEnd (T.take 80 (stripGeoSuffix name <> " {" <> activityLocation act <> "}")))
    byProduct :: UUID -> ActivityKey
    byProduct flow =
        ByProduct
            ProductKey
                { pkFlow = flow
                , pkLocation = activityLocation act
                , pkGenre = genreOf <$> activityNativeType act
                }

{- | EcoSpold 2 keeps the activity type without its special type, so a dataset
that became a combined production stays pairable.
-}
genreOf :: NativeActivityType -> ActivityGenre
genreOf EcoSpoldActivityType{eatCode = code} = EcoSpoldGenre code
genreOf SimaProProcessType{sptLabel = label} = SimaProGenre label
genreOf ILCDProcessType{iptLabel = label} = ILCDGenre label

identical :: ActivityComparison -> Bool
identical c = null (acmpSummary c) && null (acmpExchanges c) && null (acmpUncompared c)

-- | Of two activities that differ, whether the dates are all they differ by.
onlyRedated :: ActivityComparison -> Bool
onlyRedated c = all isDates (acmpSummary c) && null (acmpExchanges c) && null (acmpUncompared c)
  where
    isDates :: SummaryChange -> Bool
    isDates DatesChanged{} = True
    isDates ActivityNameChanged{} = False
    isDates LocationChanged{} = False
    isDates ProductNameChanged{} = False
    isDates AllocationChanged{} = False
    isDates DescriptionChanged{} = False

summariesOf :: [ProcessIn] -> [ActivitySummary]
summariesOf = L.sortOn summaryOrder . map summaryOf

summaryOrder :: ActivitySummary -> [Text]
summaryOrder s = [prsActivityName s, prsLocation s, prsProductName s, prsProcessId s]

-- ---------------------------------------------------------------------------
-- The cascade
-- ---------------------------------------------------------------------------

-- | What the rungs of a cascade made of the candidates on each side.
data Cascade m a = Cascade
    { cPairs :: [(m, Sides a)]
    , cAmbiguous :: [(m, Sides (NonEmpty a))]
    , cUnpaired :: Sides [a]
    }

-- | What one rung made of the candidates it was given.
data Rung a = Rung
    { rPairs :: [Sides a]
    , rAmbiguous :: [Sides (NonEmpty a)]
    , rLeft :: Sides [a]
    }

cascade :: (Ord k) => (m -> a -> Maybe k) -> [m] -> Sides [a] -> Cascade m a
cascade keyOf = cascadeWith (pairOn . keyOf)

{- | A cascade whose rungs are any way of pairing what is left, not only a key:
a rung may refuse a pair its key made, and the refused go on to the next rung.
-}
cascadeWith :: (m -> Sides [a] -> Rung a) -> [m] -> Sides [a] -> Cascade m a
cascadeWith rungOf rungs start = L.foldl' (climb rungOf) (Cascade [] [] start) rungs

climb :: forall m a. (m -> Sides [a] -> Rung a) -> Cascade m a -> m -> Cascade m a
climb rungOf acc rung =
    Cascade
        { cPairs = cPairs acc ++ map (rung,) (rPairs step)
        , cAmbiguous = cAmbiguous acc ++ map (rung,) (rAmbiguous step)
        , cUnpaired = rLeft step
        }
  where
    step :: Rung a
    step = rungOf rung (cUnpaired acc)

{- | A rung whose pairs a test may still refuse; the refused go on unpaired.
So does a group the rung found ambiguous when the test refuses every pair it
could make: there was never a choice between its candidates.
-}
refusing :: forall a. (Sides a -> Bool) -> Rung a -> Rung a
refusing refused rung =
    rung
        { rPairs = kept
        , rAmbiguous = undecided
        , rLeft =
            Sides
                { baseSide = map baseSide dropped ++ concatMap (NE.toList . baseSide) settled ++ baseSide (rLeft rung)
                , otherSide = map otherSide dropped ++ concatMap (NE.toList . otherSide) settled ++ otherSide (rLeft rung)
                }
        }
  where
    dropped :: [Sides a]
    kept :: [Sides a]
    (dropped, kept) = L.partition refused (rPairs rung)
    settled :: [Sides (NonEmpty a)]
    undecided :: [Sides (NonEmpty a)]
    (settled, undecided) = L.partition everyPairRefused (rAmbiguous rung)
    everyPairRefused :: Sides (NonEmpty a) -> Bool
    everyPairRefused (Sides bs os) = and [refused (Sides b o) | b <- NE.toList bs, o <- NE.toList os]

pairOn :: forall k a. (Ord k) => (a -> Maybe k) -> Sides [a] -> Rung a
pairOn keyOf sides =
    Rung
        { rPairs = [Sides b o | Sides (b :| []) (o :| []) <- M.elems both]
        , rAmbiguous = filter several (M.elems both)
        , rLeft = fmap (filter (maybe True (`M.notMember` both) . keyOf)) sides
        }
  where
    both :: M.Map k (Sides (NonEmpty a))
    both = M.intersectionWith Sides (indexBy keyOf (baseSide sides)) (indexBy keyOf (otherSide sides))

several :: Sides (NonEmpty a) -> Bool
several (Sides b o) = NE.length b > 1 || NE.length o > 1

indexBy :: (Ord k) => (a -> Maybe k) -> [a] -> M.Map k (NonEmpty a)
indexBy keyOf xs = groupInOrder [(k, x) | x <- xs, Just k <- [keyOf x]]

{- | A name without case and without its trailing @ {GEO}@, which some releases write and some do not.
SimaPro follows a product's geography with @ U@ or @ S@, the kind of process it comes
from, which the same data in another format does not write. The mark goes even
between two SimaPro databases: a library holding both the unit and the system
process of one product at one place then has them ambiguous on the names rung.
-}
normalName :: Text -> Text
normalName = T.toCaseFold . stripGeoSuffix

stripGeoSuffix :: Text -> Text
stripGeoSuffix name
    | not (T.null upToBrace)
    , Just code <- asum [T.stripSuffix end geography | end <- ["}", "} U", "} S"]]
    , not (T.any (== '}') code) =
        T.dropEnd 2 upToBrace
    | otherwise = name
  where
    upToBrace :: Text
    geography :: Text
    (upToBrace, geography) = T.breakOnEnd " {" name
