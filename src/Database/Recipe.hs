{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- |
Module      : Database.Recipe
Description : The processes a model makes

A recipe and one row of the table that gives its variants make one process. This
module computes them from a model already read ("Database.RecipeFile"), and says
of each variant that cannot be one what is missing. It looks nothing up in a
database: a supplier or a flow is known by the identifier its row records.
-}
module Database.Recipe (
    -- * What is known of the database
    Vocabulary (..),

    -- * What keeps a variant from being a process
    Blocking (..),
    notFound,
    notHeld,
    saidAt,
    failedChecks,

    -- * What a variant is called
    Described (..),
    described,

    -- * The processes
    VariantAsked (..),
    generate,
    Generated (..),
    GeneratedProcess (..),
    Twice (..),
    Uncounted (..),
    NotCounted (..),

    -- * Where its lines come from
    originsOf,
    linesGiven,
    Given (..),
    CellRead (..),
    Counted (..),
    Reached (..),
    Way (..),
    Supplier (..),

    -- * Words
    notCountedText,
) where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.Graph (flattenSCC, stronglyConnComp)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Lazy as ML
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)

import Amount (readAmount)
import Data.Indexing (groupInOrder)
import Data.Validation (Validation (..), andThen, failure, refusing, toEither)
import Database.ActivityEntry (ActivityEntry, EntryText (..), readEntry)
import Database.EntryKind (kindName)
import Database.Line (Bought, ProcessTexts (..), Quantity (..), UnitTable, buildActivity, flowLine, lookupUnit, productLine, recorded, supplierLine, treatmentLine, unitConfigOf, unitRefusal, unitRowsOf)
import Database.RecipeFile
import EcoSpold.Common (formatPlain)
import Expr (CellRef (OwnColumn), Dialect (Volca), FormulaOf (..), RecipeLeaf (..), describeRefusal, evaluateFormula, fillFormula)
import Types (Activity, BioDirection (..), BioFlowDB, BiosphereFlow (..), Exchange, ProcessRef (..), TechFlowDB, TechRole (ReferenceProduct), TechnosphereFlow (..), Unit (..), WasteFlow (..), WasteFlowDB)
import UnitConversion (convertUnit, isKnownUnit, unitKey)

-- | The units and the flows of the database that holds the model.
data Vocabulary = Vocabulary
    { vcUnits :: !UnitTable
    , vcTech :: !TechFlowDB
    , vcBio :: !BioFlowDB
    , vcWaste :: !WasteFlowDB
    }

-- | Why a variant is not a process, in words. Two variants blocked by one cell are blocked by one reason.
newtype Blocking = Blocking {blockingText :: Text}
    deriving newtype (Eq, Ord, Show)

-- | What was computed, or everything that kept it from being.
type Known = Validation (NonEmpty Blocking)

blocked :: Text -> Known a
blocked = failure . Blocking

-- | A reason is said once, however many cells of one variant meet it.
settled :: Known a -> Either (NonEmpty Blocking) a
settled = first NE.nub . toEither

-- | A supplier or a flow the model names in words only.
notFound :: Either SupplierKey FlowKey -> Blocking
notFound = \case
    Left (SupplierKey key) -> Blocking ("suppliers.csv, " <> key <> ": no process is recorded")
    Right (FlowKey key) -> Blocking ("flows.csv, " <> key <> ": no flow is recorded")

-- | A supplier or a flow whose identifier leads to no flow of the database.
notHeld :: Either SupplierKey FlowKey -> Blocking
notHeld = \case
    Left (SupplierKey key) -> Blocking ("suppliers.csv, " <> key <> ": its product is not a flow of this database")
    Right (FlowKey key) -> Blocking ("flows.csv, " <> key <> ": it is not a flow of this database")

-- ---------------------------------------------------------------------------
-- The cells
-- ---------------------------------------------------------------------------

-- | A row, with the table it is in.
data At = At
    { atTable :: !TableName
    , atRow :: !TableRow
    }

-- | A model whose rows are found by their name, and those of a list by the variant they are for.
data Indexed = Indexed
    { ixSheets :: !Sheets
    , ixRows :: !(Map TableName (Map RowKey TableRow))
    , ixVariants :: !(Map Variant (Recipe, At))
    , ixOwned :: Map (TableName, TableName) (Map RowKey (NonEmpty At))
    -- ^ By list and by table that gives variants. Left lazy: most pairs are never read.
    }

indexed :: RecipeBook -> Indexed
indexed book =
    Indexed
        { ixSheets = sheets
        , ixRows = rows
        , ixVariants =
            M.fromDistinctAscList
                [ (Variant name key, (recipe, At (rcVariants recipe) row))
                | (name, recipe) <- M.toAscList (shRecipes sheets)
                , (key, row) <- foldMap M.toAscList (M.lookup (rcVariants recipe) rows)
                ]
        , ixOwned =
            ML.fromList
                [ ((list, owner), groupInOrder [(RowKey (cellText column (trCells row)), At list row) | row <- tbRows table])
                | (list, table) <- M.toList (shTables sheets)
                , tbShape table /= Keyed
                , owner@(TableName own) <- nubOrd (map rcVariants (M.elems (shRecipes sheets)))
                , let column = ColumnName own
                , column `elem` tbColumns table
                ]
        }
  where
    sheets :: Sheets
    sheets = bookSheets book

    rows :: Map TableName (Map RowKey TableRow)
    rows = M.map (\table -> M.fromList [(trName row, row) | row <- tbRows table]) (shTables sheets)

-- | A cell that was read, and the sources a person gave for it.
data CellRead = CellRead
    { crTable :: !TableName
    , crRow :: !(Maybe RowKey)
    -- ^ 'Nothing' in a table of one row, which nothing names.
    , crColumn :: !ColumnName
    , crValue :: !Text
    , crSources :: ![Text]
    }
    deriving (Eq, Ord, Show)

-- | What was read, with the cells it was read from, in the order they were met.
newtype Sourced a = Sourced {sourced :: Known ([CellRead], a)}
    deriving stock (Functor)

instance Applicative Sourced where
    pure = Sourced . pure . pure
    Sourced f <*> Sourced a = Sourced ((<*>) <$> f <*> a)

unsourced :: Known a -> Sourced a
unsourced = Sourced . fmap pure

infixl 1 `thenRead`

-- | A reading that needs what another one found, with the cells of both.
thenRead :: Sourced a -> (a -> Sourced b) -> Sourced b
thenRead (Sourced a) next = Sourced (a `andThen` \(met, found) -> first (met <>) <$> sourced (next found))

{- | Each reason and each cell said once. A computed value may be read many
times by another one, and that one by a third.
-}
once :: Sourced a -> Sourced a
once (Sourced a) = Sourced $ case a of
    Failure reasons -> Failure (NE.nub reasons)
    Success (met, found) -> Success (nubOrd met, found)

placeOf :: Indexed -> At -> Text
placeOf model at = rowPlace (atTable at) (shapeOf model at) (trName (atRow at))

shapeOf :: Indexed -> At -> Shape
shapeOf model at = maybe Keyed tbShape (M.lookup (atTable at) (shTables (ixSheets model)))

{- | What a cell holds, once something is written in it. A source given for the cell
stands in place of the one given for its whole column.
-}
filledIn :: Indexed -> ColumnName -> At -> Sourced Text
filledIn model column@(ColumnName name) at = case cellText column (trCells (atRow at)) of
    "" -> unsourced (blocked (placeOf model at <> ": " <> name <> " is empty"))
    text -> Sourced (pure ([CellRead{crTable = atTable at, crRow = named, crColumn = column, crValue = text, crSources = foldMap NE.toList (sourceOf (Just (trName (atRow at))) <|> sourceOf Nothing)}], text))
  where
    named :: Maybe RowKey
    named = case shapeOf model at of
        Everywhere -> Nothing
        Keyed -> Just (trName (atRow at))
        Listed -> Just (trName (atRow at))

    sourceOf :: Maybe RowKey -> Maybe (NonEmpty Text)
    sourceOf row = M.lookup (SourcedCell (atTable at) row column) (shSources (ixSheets model))

-- | The rows a name is looked for in, and the values the recipe computes for the variant.
data Scope = Scope
    { scNearest :: ![At]
    -- ^ The rows of the lists being read, the innermost first.
    , scVariant :: !At
    , scComputed :: Map Text (Sourced Double)
    -- ^ Left lazy: these values read each other, and only those a line reads are computed.
    }

scopeOf :: Indexed -> RecipeName -> Recipe -> At -> Scope
scopeOf model name recipe variant = scope
  where
    scope :: Scope
    scope = Scope{scNearest = [], scVariant = variant, scComputed = ML.mapWithKey (\value -> once . finite (saidAt name value "the value is not a finite number") . valueOf model scope) (rcComputed recipe)}

atHand :: Scope -> [At]
atHand scope = scNearest scope <> [scVariant scope]

-- | The scope of each row that a list holds for the variant.
within :: Indexed -> Scope -> TableName -> [Scope]
within model scope list =
    [ scope{scNearest = row : scNearest scope}
    | rows <- foldMap pure (M.lookup (list, atTable variant) (ixOwned model))
    , row <- foldMap NE.toList (M.lookup (trName (atRow variant)) rows)
    ]
  where
    variant :: At
    variant = scVariant scope

-- | The text a name leads to. A row that is not there was refused when the model was read.
textAt :: Indexed -> Scope -> Found -> Sourced Text
textAt model scope = \case
    FoundHere table column -> here table `thenRead` filledIn model column
    FoundThrough table there@(TableName key) column -> here table `thenRead` filledIn model (ColumnName key) `thenRead` rowNamed there `thenRead` filledIn model column
    FoundEverywhere table column -> present table (snd <$> (M.lookupMin =<< M.lookup table (ixRows model))) `thenRead` filledIn model column
  where
    here :: TableName -> Sourced At
    here table = present table (atRow <$> find ((== table) . atTable) (atHand scope))

    rowNamed :: TableName -> Text -> Sourced At
    rowNamed table key = present table (M.lookup (RowKey key) =<< M.lookup table (ixRows model))

    present :: TableName -> Maybe TableRow -> Sourced At
    present table@(TableName name) = unsourced . maybe (blocked (name <> ".csv does not hold the row that is read")) (pure . At table)

-- | A value that is a number, or this refusal: a formula that reads it could make it one again, as @min@ does of an infinite one.
finite :: Text -> Sourced Double -> Sourced Double
finite refusal value = value `thenRead` \x -> unsourced (if isNaN x || isInfinite x then blocked refusal else pure x)

-- | The value of a formula, or every empty cell it names, in the branch it does not take too.
valueOf :: Indexed -> Scope -> FormulaOf RecipeLeaf -> Sourced Double
valueOf model scope formula = traverse leaf formula `thenRead` solved
  where
    leaf :: RecipeLeaf -> Sourced Double
    leaf = \case
        Cell ref -> number scope ref
        Total list summed -> sum <$> traverse (\row -> traverse (number row) summed `thenRead` solved) (within model scope (TableName list))

    number :: Scope -> CellRef -> Sourced Double
    number at ref = case valuedBy (shTables (ixSheets model)) (scComputed at) (map atTable (atHand at)) ref of
        Left why -> unsourced (blocked why)
        Right (Computed value) -> value
        Right (FromTable found) -> textAt model at found `thenRead` \text -> unsourced (maybe (blocked (text <> " is not a number")) pure (readAmount text))

    solved :: FormulaOf Double -> Sourced Double
    solved = unsourced . either (blocked . describeRefusal) pure . evaluateFormula Volca M.empty . fillFormula Literal

-- ---------------------------------------------------------------------------
-- What a variant is called
-- ---------------------------------------------------------------------------

-- | What a process says of itself, and what it makes. Its identifier comes from these texts.
data Described = Described
    { dsTexts :: !ProcessTexts
    , dsProduct, dsUnit :: !Text
    }

-- | Every variant of the model, or what keeps its texts from being written.
described :: RecipeBook -> Map Variant (Either (NonEmpty Blocking) Described)
described book = M.mapWithKey (\variant -> settled . uncurry (describedAs model (vrRecipe variant))) (ixVariants model)
  where
    model :: Indexed
    model = indexed book

describedAs :: Indexed -> RecipeName -> Recipe -> At -> Known Described
describedAs model name recipe variant =
    (\texts made -> Described{dsTexts = texts, dsProduct = made, dsUnit = rpUnit (rcProduct recipe)})
        <$> (ProcessTexts <$> text (rcProcess recipe) <*> text (rcPlace recipe) <*> traverse text (rcDescription recipe) <*> traverse entry (rcEntries recipe))
        <*> text (rpName (rcProduct recipe))
  where
    text :: Template -> Known Text
    text = fmap snd . sourced . fillTemplate (\column -> filledIn model column variant)

    entry :: EntryTemplate -> Known ActivityEntry
    entry stated =
        text (enValue stated) `andThen` \value ->
            either (blocked . saidAt name (kindName (enKind stated))) pure (readEntry (EntryText (enKind stated) (enName stated) (Just value)))

-- | What is said at one place of a recipe.
saidAt :: RecipeName -> Text -> Text -> Text
saidAt (RecipeName name) place said = name <> ".toml, " <> place <> ": " <> said

{- | The variants that do not pass every check of their recipe, a check whose
values cannot be computed included. It protects the person, so only a write asks
for it, never a rebuild nor a replay: a check cannot stop a database that exists.
-}
failedChecks :: RecipeBook -> Map Variant (NonEmpty Blocking)
failedChecks book = M.mapMaybeWithKey (\variant (recipe, row) -> refused (traverse (\check -> passes (vrRecipe variant) (scopeOf model (vrRecipe variant) recipe row) (acceptedFor recipe (vrKey variant) (ckKey check)) check) (rcChecks recipe))) (ixVariants model)
  where
    model :: Indexed
    model = indexed book

    refused :: Known a -> Maybe (NonEmpty Blocking)
    refused = either Just (const Nothing) . settled

    -- A value that an exception accepts stands in place of the right side, which is then not read.
    passes :: RecipeName -> Scope -> Maybe Double -> Check -> Known ()
    passes name scope accepted check =
        ((,) <$> value (ckLeft check) <*> against) `andThen` \(left, (right, standing)) ->
            if abs (left - right) <= ckWithin check
                then pure ()
                else blocked (saidAt name ("check " <> ckKey check) (formatPlain left <> " where " <> formatPlain right <> " is " <> standing <> ", within " <> formatPlain (ckWithin check)))
      where
        against :: Known (Double, Text)
        against = maybe ((,"expected") <$> value (ckRight check)) (pure . (,"accepted")) accepted

        value :: FormulaOf RecipeLeaf -> Known Double
        value = fmap snd . sourced . valueOf model scope

-- ---------------------------------------------------------------------------
-- What a line reaches
-- ---------------------------------------------------------------------------

-- | A variant to compute, and what the caller already knows of it.
data VariantAsked = VariantAsked
    { vaProcess :: !(Either (NonEmpty Blocking) ProcessRef)
    -- ^ Its identifier, or what keeps it from having one: a name that cannot be written, a check that fails.
    , vaWithheld :: !(Map SupplierKey Blocking)
    -- ^ The suppliers it may not use for an amount other than zero.
    }

data Context = Context
    { cxVocabulary :: !Vocabulary
    , cxModel :: !Indexed
    , cxAsked :: !(Map Variant VariantAsked)
    }

-- | Why a line counts for nothing though its amount is not zero. Each one is told.
data NotCounted
    = WrittenNone !CellReason
    | CountedElsewhere !CellReason
    | -- | The other lines of the same supplier, or of the same flow, take it back.
      Cancelled
    deriving (Eq, Show)

-- | As its cell says it, and in words for what no cell says.
notCountedText :: NotCounted -> Text
notCountedText = \case
    WrittenNone why -> "none: " <> cellReasonText why
    CountedElsewhere why -> "elsewhere: " <> cellReasonText why
    Cancelled -> "the other lines of the same supplier or flow take it back"

data Supplier = Recorded !SupplierId | OfModel !Variant
    deriving (Eq, Ord)

data Way
    = Supplied !Taken !Supplier
    | Exchanged !BioDirection !BiosphereFlow

-- | What a line reaches, and the unit it is counted in there.
data Reached = Reached
    { reWay :: !Way
    , reNamedBy :: !(Maybe SupplierKey)
    , reCalled :: !Text
    , reUnit :: !(UUID, Text)
    }

-- | Two lines that reach the same are one line of the process.
data Meeting = MeetSupplier !Taken !Supplier | MeetFlow !BioDirection !UUID
    deriving (Eq, Ord)

meeting :: Reached -> Meeting
meeting reached = case reWay reached of
    Supplied taken supplier -> MeetSupplier taken supplier
    Exchanged direction flow -> MeetFlow direction (bfId flow)

reach :: Context -> Scope -> LineTarget -> Sourced (Either NotCounted Reached)
reach context scope = \case
    Emits named -> reached FlowKey (flow Emission) named
    Draws named -> reached FlowKey (flow Resource) named
    Buys taken (FromSupplier named) -> reached SupplierKey (supplier taken) named
    Buys taken (FromRecipe recipe column) -> case column of
        Nothing -> Right <$> unsourced (making taken (Variant recipe (trName (atRow (scVariant scope)))))
        Just (ColumnName which) -> pointed RowKey (making taken . Variant recipe) (OwnColumn which)
  where
    Vocabulary{vcUnits = units, vcTech = techFlows, vcBio = bioFlows, vcWaste = wasteFlows} = cxVocabulary context
    model = cxModel context
    sheets = ixSheets model

    reached :: (Text -> key) -> (key -> Known Reached) -> NamedRow key -> Sourced (Either NotCounted Reached)
    reached key found = \case
        InCell ref -> pointed key found ref
        ByKey named -> Right <$> unsourced (found named)

    pointed :: (Text -> key) -> (key -> Known Reached) -> CellRef -> Sourced (Either NotCounted Reached)
    pointed key found ref =
        either (unsourced . blocked) (textAt model scope) (whereIs (shTables sheets) (map atTable (atHand scope)) ref) `thenRead` \text -> unsourced $ case readCell key text of
            Left word -> blocked (word <> " is written without its reason")
            Right (None why) -> pure (Left (WrittenNone why))
            Right (Elsewhere why) -> pure (Left (CountedElsewhere why))
            Right (Points named) -> Right <$> found named

    flow :: BioDirection -> FlowKey -> Known Reached
    flow direction key@(FlowKey called) = case flId =<< M.lookup key (shFlows sheets) of
        Nothing -> failure (notFound (Right key))
        Just found -> case M.lookup found bioFlows of
            Nothing -> failure (notHeld (Right key))
            Just held -> Reached (Exchanged direction held) Nothing called <$> unitRow ("flows.csv, " <> called) (bfUnitId held)

    supplier :: Taken -> SupplierKey -> Known Reached
    supplier taken key@(SupplierKey called) = case M.lookup key (shSuppliers sheets) of
        Just (Made variant) -> (\made -> made{reNamedBy = Just key}) <$> making taken variant
        Just (Ordinary _ (Just found)) -> case productUnit taken (siProduct found) of
            Nothing -> failure (notHeld (Left key))
            Just unit -> Reached (Supplied taken (Recorded found)) (Just key) called <$> unitRow ("suppliers.csv, " <> called) unit
        Just (Ordinary _ Nothing) -> failure (notFound (Left key))
        Nothing -> failure (notFound (Left key))

    -- A waste line carries a flow of the waste table, whatever its treatment declares.
    productUnit :: Taken -> UUID -> Maybe UUID
    productUnit taken made = case taken of
        AsInput -> tfUnitId <$> M.lookup made techFlows
        AsWaste -> wfUnitId <$> M.lookup made wasteFlows

    making :: Taken -> Variant -> Known Reached
    making taken variant@Variant{vrRecipe = recipe@(RecipeName called)} = case M.lookup variant (ixVariants model) of
        Nothing -> failure (noVariant variant)
        Just (bought, _) -> Reached (Supplied taken (OfModel variant)) Nothing called <$> unitNamed units (saidAt recipe "product") (rpUnit (rcProduct bought))

    unitRow :: Text -> UUID -> Known (UUID, Text)
    unitRow place unit = maybe (blocked (place <> ": its unit is not one of this database")) (\row -> pure (unit, unitName row)) (M.lookup unit (unitRowsOf units))

unitNamed :: UnitTable -> (Text -> Text) -> Text -> Known (UUID, Text)
unitNamed units said stated = maybe (blocked (said (unitRefusal units stated))) pure (lookupUnit units stated)

noVariant :: Variant -> Blocking
noVariant (Variant (RecipeName recipe) (RowKey key)) = Blocking ("the model has no variant " <> key <> " of " <> recipe)

-- | One line of a recipe for one variant, or for one row of the list it repeats over.
data Given = Given
    { gvLine :: !VariantLine
    , gvStated :: !Double
    -- ^ In the unit of its line.
    , gvCells :: ![CellRead]
    -- ^ What its amount and what it reaches were read from, each cell once.
    , gvCounts :: !(Either NotCounted Counted)
    }

-- | What is reached, the amount in the unit it is counted in there, and the sources of the cells read.
data Counted = Counted
    { coReached :: !Reached
    , coAmount :: !Double
    , coSources :: ![Text]
    }

given :: Context -> RecipeName -> VariantLine -> Scope -> Known Given
given context recipe written scope =
    ((,) <$> sourced ((,) <$> reach context scope (rlTarget line) <*> amount) <*> convertible) `andThen` \((read', (reached, stated)), unit) ->
        let cells = nubOrd read'
         in Given written stated cells <$> traverse (counted (concatMap crSources cells) stated unit) reached
  where
    line :: RecipeLine
    line = vlLine written

    units :: UnitTable
    units = vcUnits (cxVocabulary context)

    said :: (Eq part) => (RecipeLine -> part) -> Text -> Text
    said part = saidAt recipe (writtenAt part written)

    amount :: Sourced Double
    amount = finite (said rlAmount "the amount is not a finite number") (valueOf (cxModel context) scope (stFormula (rlAmount line)))

    -- The line is written in the unit of what it reaches, so the database need not record its own.
    convertible :: Known Text
    convertible
        | isKnownUnit (unitConfigOf units) (rlUnit line) = pure (rlUnit line)
        | otherwise = snd <$> unitNamed units (said rlUnit) (rlUnit line)

    counted :: [Text] -> Double -> Text -> Reached -> Known Counted
    counted sources stated unit reached = case inUnit unit (snd (reUnit reached)) stated of
        Nothing -> blocked (said (\one -> (rlUnit one, rlTarget one)) (rlUnit line <> " does not convert to " <> snd (reUnit reached) <> ", the unit of " <> reCalled reached))
        Just amount' -> pure Counted{coReached = reached, coAmount = amount', coSources = sources}

    inUnit :: Text -> Text -> Double -> Maybe Double
    inUnit from to x
        | unitKey (unitConfigOf units) from == unitKey (unitConfigOf units) to = Just x
        | otherwise = convertUnit (unitConfigOf units) from to x

-- ---------------------------------------------------------------------------
-- The processes
-- ---------------------------------------------------------------------------

data Generated = Generated
    { gnReady :: !(Map Variant GeneratedProcess)
    , gnBlocked :: !(Map Variant (NonEmpty Blocking))
    , gnUncounted :: ![Uncounted]
    -- ^ What the lines of the processes leave out.
    , gnTwice :: ![Twice]
    }

-- | A line that an exception adds for what another line of its variant takes already: that one is the line to correct.
data Twice = Twice
    { twVariant :: !Variant
    , twAdded, twLine :: !LineName
    }
    deriving (Eq, Show)

data GeneratedProcess = GeneratedProcess
    { gpProcess :: !ProcessRef
    , gpActivity :: !Activity
    }

-- | A line that gives nothing to its process, with the amount and the unit its recipe states.
data Uncounted = Uncounted
    { ucVariant :: !Variant
    , ucLine :: !LineName
    , ucWhy :: !NotCounted
    , ucAmount :: !Double
    , ucUnit :: !Text
    }
    deriving (Eq, Show)

-- | A variant taken by itself: whether the ones it buys from are ready is not known yet.
data Worked = Worked
    { wkProcess :: !(Known GeneratedProcess)
    , wkBuysFrom :: ![Variant]
    , wkUncounted :: ![Uncounted]
    , wkTwice :: ![Twice]
    }

{- | The variants asked for, and no other. One that buys, for an amount other than
zero, from one that is blocked is blocked too, by the same reasons. Two that buy
from each other do not block each other.
-}
generate :: Vocabulary -> RecipeBook -> Map Variant VariantAsked -> Generated
generate vocabulary book asked =
    Generated
        { gnReady = ready
        , gnBlocked = stopped
        , gnUncounted = concatMap wkUncounted (M.elems (M.intersection worked ready))
        , gnTwice = concatMap wkTwice (M.elems worked)
        }
  where
    worked :: Map Variant Worked
    worked = M.mapWithKey (work Context{cxVocabulary = vocabulary, cxModel = indexed book, cxAsked = asked}) asked

    reasons :: Map Variant [Blocking]
    reasons = spread worked

    (stopped, ready) = M.mapEitherWithKey (\variant one -> maybe (settled (wkProcess one)) Left (NE.nonEmpty (M.findWithDefault [] variant reasons))) worked

-- | The reasons of each, with those of all it buys from, however far.
spread :: Map Variant Worked -> Map Variant [Blocking]
spread worked = foldl' settle M.empty (map flattenSCC (stronglyConnComp [(variant, variant, wkBuysFrom one) | (variant, one) <- M.toList worked]))
  where
    -- Those that buy from each other, once all the others they buy from are known.
    settle :: Map Variant [Blocking] -> [Variant] -> Map Variant [Blocking]
    settle known members = M.union known (M.fromList [(variant, shared) | variant <- members])
      where
        shared :: [Blocking]
        shared = nubOrd (concatMap ownReasons stuck <> [why | one <- stuck, bought <- wkBuysFrom one, why <- M.findWithDefault [] bought known])

        stuck :: [Worked]
        stuck = [one | variant <- members, Just one <- [M.lookup variant worked]]

    ownReasons :: Worked -> [Blocking]
    ownReasons = either NE.toList (const []) . settled . wkProcess

{- | Where each line of a process comes from, as its recipe states it, or what
keeps the process from being computed. Read from the calculation of the process.
-}
originsOf :: Vocabulary -> RecipeBook -> Variant -> Either (NonEmpty Blocking) [Given]
originsOf vocabulary book variant = case M.lookup variant (ixVariants (cxModel context)) of
    Nothing -> Left (NE.singleton (noVariant variant))
    Just (recipe, row) -> (\gives -> map (takenBack gives) gives) <$> settled (traverse snd (givenBy context variant recipe row))
  where
    context :: Context
    context = readingOnly vocabulary book

{- | Each line of every variant, with what it gives or what it waits for: one that
waits does not keep the others from being computed.
-}
linesGiven :: Vocabulary -> RecipeBook -> Map Variant [(VariantLine, Either (NonEmpty Blocking) Given)]
linesGiven vocabulary book = M.mapWithKey (\variant -> settledLines . uncurry (givenBy context variant)) (ixVariants (cxModel context))
  where
    context :: Context
    context = readingOnly vocabulary book

    settledLines :: [(VariantLine, Known Given)] -> [(VariantLine, Either (NonEmpty Blocking) Given)]
    settledLines known = [(line, takenBack gives <$> one) | (line, one) <- each]
      where
        each :: [(VariantLine, Either (NonEmpty Blocking) Given)]
        each = map (fmap settled) known

        gives :: [Given]
        gives = [one | (_, Right one) <- each]

-- | What the lines of a model are read in when no process is made of them.
readingOnly :: Vocabulary -> RecipeBook -> Context
readingOnly vocabulary book = Context{cxVocabulary = vocabulary, cxModel = indexed book, cxAsked = M.empty}

-- | Every line of a recipe for one variant, a repeated one once per row of its list.
givenBy :: Context -> Variant -> Recipe -> At -> [(VariantLine, Known Given)]
givenBy context variant recipe row = [(line, given context (vrRecipe variant) line at) | line <- linesFor recipe (vrKey variant), at <- maybe [scope] (within (cxModel context) scope) (rlForEach (vlLine line))]
  where
    scope :: Scope
    scope = scopeOf (cxModel context) (vrRecipe variant) recipe row

-- | The lines that add up to one line of the process.
meetingsOf :: [Given] -> Map Meeting (NonEmpty Counted)
meetingsOf gives = groupInOrder [(meeting (coReached one), one) | Given{gvCounts = Right one} <- gives, coAmount one /= 0]

-- | A line among these, which gives nothing when they take each other back.
takenBack :: [Given] -> Given -> Given
takenBack gives = \one -> one{gvCounts = gvCounts one >>= counts}
  where
    counts :: Counted -> Either NotCounted Counted
    counts one
        | coAmount one /= 0 && meeting (coReached one) `M.member` cancelled = Left Cancelled
        | otherwise = Right one

    cancelled :: Map Meeting (NonEmpty Counted)
    cancelled = M.filter cancels (meetingsOf gives)

    -- The sum of 0.1, 0.2 and -0.3 is not zero for a computer.
    cancels :: NonEmpty Counted -> Bool
    cancels met = abs (sum (coAmount <$> met)) <= 1e-12 * sum (abs . coAmount <$> met)

work :: Context -> Variant -> VariantAsked -> Worked
work context variant asked = case M.lookup variant (ixVariants model) of
    Nothing -> Worked{wkProcess = failure (noVariant variant), wkBuysFrom = [], wkUncounted = [], wkTwice = []}
    Just (recipe, row) -> workedOut recipe row
  where
    model :: Indexed
    model = cxModel context

    name :: RecipeName
    name = vrRecipe variant

    workedOut :: Recipe -> At -> Worked
    workedOut recipe row =
        Worked
            { wkProcess =
                (\ref called unit inventory -> GeneratedProcess ref (buildActivity (dsTexts called) (snd unit) (productLine ReferenceProduct ref (Quantity (rpAmount made) (fst unit) Nothing) : inventory)))
                    <$> named asked
                    <*> describedAs model name recipe row
                    <*> unitNamed (vcUnits (cxVocabulary context)) (saidAt name "product") (rpUnit made)
                    <* refusing (concatMap NE.toList problems) ()
                    <*> traverse exchange [joined | one <- nubOrd (map (meeting . coReached) counted), Just joined <- [M.lookup one kept]]
            , wkBuysFrom = [bought | MeetSupplier _ (OfModel bought) <- M.keys kept]
            , wkUncounted = [Uncounted{ucVariant = variant, ucLine = rlName line, ucWhy = why, ucAmount = amount, ucUnit = rlUnit line} | Given{gvLine = VariantLine{vlLine = line}, gvStated = amount, gvCounts = Left why} <- gives]
            , wkTwice =
                [ Twice{twVariant = variant, twAdded = one, twLine = other}
                | (one, reached) <- takenBy
                , one `elem` addedLines
                , other <- take 1 [name' | (name', same) <- takenBy, name' /= one, same == reached]
                ]
            }
      where
        made :: RecipeProduct
        made = rcProduct recipe

        problems :: [NonEmpty Blocking]
        stated :: [Given]
        (problems, stated) = partitionEithers (map (toEither . snd) (givenBy context variant recipe row))

        gives :: [Given]
        gives = map (takenBack stated) stated

        addedLines :: [LineName]
        addedLines = [rlName line | Given{gvLine = VariantLine line (AddedBy _)} <- stated]

        takenBy :: [(LineName, Meeting)]
        takenBy = [(rlName (vlLine (gvLine one)), meeting (coReached reached)) | one@Given{gvCounts = Right reached} <- stated]

        counted :: [Counted]
        counted = [one | Given{gvCounts = Right one} <- gives]

        kept :: Map Meeting (NonEmpty Counted)
        kept = meetingsOf gives

    named :: VariantAsked -> Known ProcessRef
    named = either Failure Success . vaProcess

    -- The lines that meet, as one.
    exchange :: NonEmpty Counted -> Known Exchange
    exchange met =
        refusing [why | Just key <- reNamedBy . coReached <$> NE.toList met, Just why <- [M.lookup key (vaWithheld asked)]] ()
            *> case reWay reached of
                Exchanged direction flow -> pure (flowLine flow direction amount comment)
                Supplied taken supplier -> (\bought -> lineOf taken bought (Quantity amount (fst (reUnit reached)) comment)) <$> boughtOf supplier
      where
        reached :: Reached
        reached = coReached (NE.head met)

        amount :: Double
        amount = sum (coAmount <$> met)

        comment :: Maybe Text
        comment = T.intercalate "; " . NE.toList <$> NE.nonEmpty (nubOrd (concatMap coSources met))

    lineOf :: Taken -> Bought -> Quantity -> Exchange
    lineOf = \case
        AsInput -> supplierLine
        AsWaste -> treatmentLine

    boughtOf :: Supplier -> Known Bought
    boughtOf = \case
        Recorded found -> pure (recorded (siHome found) (ProcessRef (siActivity found) (siProduct found)))
        OfModel bought@(Variant (RecipeName recipe) (RowKey key)) -> maybe (blocked (recipe <> ", " <> key <> ": no process is made of it")) (fmap (recorded Here) . named) (M.lookup bought (cxAsked context))
