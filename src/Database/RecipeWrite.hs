{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.RecipeWrite
Description : What writing a process model into a database would do (pure)

A person names the suppliers and the flows of a model in words, or by an
identifier read somewhere. This module finds each one in the database that holds
the model and in those it buys from, writes in the files what it found, and says
what it did not find with what comes nearest. Nothing is guessed: two answers are
no answer.
-}
module Database.RecipeWrite (
    WriteContext (..),
    Background (..),
    Filled (..),
    Missing (..),
    Changed (..),
    fillBook,
    nothingMoves,
    ByHand (..),
    writtenByHand,
    lostBetween,
    RecipesAsked (..),
    filesAlone,
    RecipePlan (..),
    RecipesReport (..),
    planRecipes,
    Tried (..),
    Stopped (..),
    tryRecipes,
    Sheet (..),
    SheetVariant (..),
    Named (..),
    Choice (..),
    Offer (..),
    sheetOf,
    boughtByHand,
    notMade,
    readRecipes,
) where

import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList, traverse_)
import Data.List (find, transpose)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V

import Data.Indexing (groupInOrder)
import Data.Validation (Validation (..), andThen, failure, refusing, toEither)
import Database.Author
import Database.Block (MadeBy (..), ResolvedRow (..), Row (..), askedFor, heldRows, listed, listedWith, processName, productKey, productName, resolveRow, rowActivity, rowProducts, rowsOf, vocabularyOf, writtenOf)
import Database.CrossLinking (IndexedDatabase (..), RowStanding (..), holdersOf, standings)
import Database.KeptProcess (KeptProcess, keptProcess)
import Database.Line (UnitTable, lookupUnit, productFlowOf, sameUnit, unitRefusal, unitTable)
import Database.Rebuild (AdoptedFlows (..), Moved (..), RecipesWritten (..), Transfer (..), changesFrom, identityWords, withAdopted, withChanges)
import Database.Recipe (Blocking (..), Described (..), Generated (..), GeneratedProcess (..), Given, Twice (..), Uncounted, VariantAsked (..), Vocabulary, described, failedChecks, generate, linesGiven, notFound, notHeld, saidAt)
import Database.RecipeFile
import Database.RecipeSaid (FileSent (..), textSent)
import qualified Search.BM25 as BM25
import Search.Fuzzy (expandTokensGrouped)
import Search.Normalize (tokenize)
import SubstanceRegistry (CASNumber, Cas (..), casDefectText, casText, readCas, validCas)
import Types
import UnitConversion (UnitConfig)

-- | What a model can be written against: the database that holds it, those it buys from, and the units.
data WriteContext = WriteContext
    { wcDatabase :: !Database
    , wcBackgrounds :: ![Background]
    , wcUnits :: !UnitConfig
    }

-- | A loaded database that the one holding the model buys from, with the index that links its lines.
data Background = Background
    { bgIndex :: !IndexedDatabase
    , bgDatabase :: !Database
    }

-- | A model whose suppliers and flows were looked for, what was found written in its files.
data Filled = Filled
    { fiBook :: !RecipeBook
    , fiFlows :: !AdoptedFlows
    -- ^ What its suppliers and its flows bring, and the units its recipes count what they make in, of what the database does not hold yet.
    , fiMissingSuppliers :: !(Map SupplierKey Missing)
    , fiMissingFlows :: !(Map FlowKey Blocking)
    , fiLost :: ![SupplierKey]
    , fiElsewhere :: !(Map SupplierKey DatabaseName)
    , fiSeveral :: !(Map SupplierKey (NonEmpty DatabaseName))
    , fiChanged :: ![Changed]
    , fiContrary :: !(Map SupplierKey (NonEmpty Blocking))
    -- ^ The rows kept whose identifier names a process of other words.
    , fiWarnings :: ![Text]
    }

-- | A row that does not name what it named in the model kept, whether a person or the engine changed it.
data Changed = Changed
    { chKey :: !(Either SupplierKey FlowKey)
    , chBefore, chAfter :: !(Maybe Text)
    , chDatabase :: !(Maybe DatabaseName)
    -- ^ The one its supplier is now bought from, unless it is the one that holds the model.
    }
    deriving (Eq, Show)

-- | What a row becomes, or everything that refuses the write.
type Checked = Validation (NonEmpty Text)

-- | Why a supplier answers to nothing, and what a person can choose in its place.
data Missing = Missing
    { miWhy :: !Blocking
    , miAmong :: Maybe Choice
    -- ^ Left lazy, as a write only says why. 'Nothing' when another choice would change nothing: a database that is not loaded, a unit that cannot be converted.
    }

-- | A row once looked for: what the file says from now on, how it stands or why it leads nowhere, and what it brings.
data Settled row missing standing = Settled
    { seRow :: !row
    , seStanding :: !(Either missing standing)
    , seFlows :: !AdoptedFlows
    , seContrary :: ![Text]
    -- ^ Where a row that is kept and what its identifier names say otherwise.
    , seWarnings :: ![Text]
    }

{- | The model sent, each supplier and each flow looked for. A row the kept model
already has is not refused for what happened to its supplier since: that is only
said.
-}
fillBook ::
    WriteContext ->
    Moving ->
    -- | The model the database holds
    Recipes ->
    -- | The model sent
    RecipeBook ->
    Either (NonEmpty Text) Filled
fillBook given moving kept sent = do
    (suppliers, flows) <- toEither ((,) <$> M.traverseWithKey supplier (shSuppliers sheets) <*> M.traverseWithKey flow (shFlows sheets))
    book <- withRows (M.map seRow suppliers) (M.map seRow flows) sent
    let standing = M.mapMaybe (either (const Nothing) Just . seStanding) suppliers
    pure
        Filled
            { fiBook = book
            , fiFlows = withTheirUnits market (M.elems (shRecipes sheets)) (foldMap seFlows suppliers <> foldMap seFlows flows)
            , fiMissingSuppliers = M.mapMaybe missing suppliers
            , fiMissingFlows = M.mapMaybe missing flows
            , fiLost = [key | (key, Lost) <- M.toAscList standing]
            , fiElsewhere = M.fromDistinctAscList [(key, name) | (key, StandsElsewhere name) <- M.toAscList standing]
            , fiSeveral = M.fromDistinctAscList [(key, names) | (key, InSeveral names) <- M.toAscList standing]
            , fiChanged = changedRows (bookSheets (rsBook kept)) (bookSheets book)
            , fiContrary = M.map (NE.map Blocking) (M.mapMaybe (NE.nonEmpty . seContrary) suppliers)
            , fiWarnings = foldMap seWarnings suppliers <> foldMap seContrary flows <> foldMap seWarnings flows
            }
  where
    sheets, before :: Sheets
    sheets = bookSheets sent
    before = bookSheets (rsBook kept)

    market :: Market
    market = marketOf given moving kept sent

    supplier :: SupplierKey -> SupplierRow -> Checked (Settled SupplierRow Missing RowStanding)
    supplier key row = settleSupplier market (Asking key (sinceKept identifierOf (M.lookup key (shSuppliers before)) row) (M.findWithDefault mempty key taken)) row

    taken :: Map SupplierKey (Set Taken)
    taken = suppliersTaken sheets

    flow :: FlowKey -> FlowRow -> Checked (Settled FlowRow Blocking ())
    flow key row = settleFlow (mkContext market) (sinceKept flId (M.lookup key (shFlows before)) row) key row

    missing :: Settled row missing standing -> Maybe missing
    missing = either Just (const Nothing) . seStanding

-- | Whether the person who writes says something of a row, or only sends back one whose identifier the engine recorded.
data Said = Afresh | AsKept
    deriving (Eq)

sinceKept :: (Eq row) => (row -> Maybe found) -> Maybe row -> row -> Said
sinceKept recorded kept row = if isJust (recorded row) && kept == Just row then AsKept else Afresh

identifierOf :: SupplierRow -> Maybe SupplierId
identifierOf (Ordinary _ found) = found
identifierOf (Made _) = Nothing

changedRows :: Sheets -> Sheets -> [Changed]
changedRows before after =
    [ Changed{chKey = Left key, chBefore = refText <$> old, chAfter = refText <$> new, chDatabase = homeName . siHome =<< new}
    | (key, row) <- M.toAscList (shSuppliers after)
    , let new = identifierOf row
          old = identifierOf =<< M.lookup key (shSuppliers before)
    , new /= old
    ]
        <> [ Changed{chKey = Right key, chBefore = UUID.toText <$> old, chAfter = UUID.toText <$> flId row, chDatabase = Nothing}
           | (key, row) <- M.toAscList (shFlows after)
           , let old = flId =<< M.lookup key (shFlows before)
           , flId row /= old
           ]
  where
    refText :: SupplierId -> Text
    refText = processRefText . refOf

    homeName :: SupplierHome -> Maybe DatabaseName
    homeName Here = Nothing
    homeName (In name) = Just name

refOf :: SupplierId -> ProcessRef
refOf found = ProcessRef (siActivity found) (siProduct found)

-- ---------------------------------------------------------------------------
-- What a write would do
-- ---------------------------------------------------------------------------

{- | The files a person sends, 'Nothing' for one to remove, and the identifiers of
the processes to move between the hand and the model.
-}
data RecipesAsked = RecipesAsked
    { raFiles :: !(Map FileName (Maybe FileSent))
    , raTakeOver :: ![Text]
    -- ^ Written here by hand, for a variant to make from now on.
    , raKeep :: ![Text]
    -- ^ Made by a variant that leaves with this write, to stay as processes written by hand.
    }

-- | Texts to write, and no process that changes sides.
filesAlone :: Map FileName (Maybe Text) -> RecipesAsked
filesAlone files = RecipesAsked{raFiles = M.map (fmap AsText) files, raTakeOver = [], raKeep = []}

-- | The processes asked to change sides, each found on the side it is to leave.
data Moving = Moving
    { mvTaken :: !(Map ProcessRef Activity)
    , mvKept :: !(Map ProcessRef Keeping)
    }

data Keeping = Keeping
    { kgActivity :: !Activity
    , kgProcess :: !KeptProcess
    }

nothingMoves :: Moving
nothingMoves = Moving{mvTaken = M.empty, mvKept = M.empty}

-- | Every identifier that names no process of the side it is said to be on is refused at once.
movingIn :: Database -> RecipesAsked -> Checked Moving
movingIn db asked = Moving <$> (M.fromList . map (\one -> (bhProcess one, bhActivity one)) <$> traverse (writtenByHand db) (nubOrd (raTakeOver asked))) <*> (M.fromList <$> traverse kept (nubOrd (raKeep asked)))
  where
    kept :: Text -> Checked (ProcessRef, Keeping)
    kept named = case resolveRow db named of
        Nothing -> refusedTo "keep" named "this database holds no such process"
        Just (WrittenRow _) -> refusedTo "keep" named "no variant of the model makes it: it is there already as it was written"
        Just (MadeRow made) -> case M.lookup (mbVariant made) (described (rsBook (dbRecipes db))) of
            Just (Right texts) -> either (refusedTo "keep" named) (\process -> pure (mbProcess made, Keeping (mbActivity made) process)) (keptProcess (dsTexts texts) (mbActivity made))
            Just (Left (why :| _)) -> refusedTo "keep" named (blockingText why)
            Nothing -> refusedTo "keep" named "the model does not describe it any more"

-- | A process with its lines, for a variant to make: one that a person wrote in this database, or any of another one.
data ByHand = ByHand
    { bhProcess :: !ProcessRef
    , bhActivity :: !Activity
    }

-- | A process that a variant can make from now on, in place of its author.
writtenByHand :: Database -> Text -> Checked ByHand
writtenByHand db named =
    notMade "take over" db named `andThen` \one ->
        if writtenHere (bhProcess one) (bhActivity one)
            then pure one
            else refusedTo "take over" named "it was read from the files of this database, and only a process written here can be taken over"

-- | A process of one product that no variant makes, whoever wrote it. What is asked of it starts the refusal.
notMade :: Text -> Database -> Text -> Checked ByHand
notMade what db named = case resolveRow db named of
    Nothing -> refused "this database holds no such process"
    Just (MadeRow made) -> refused (askedFor (mbVariant made) <> " makes it already")
    Just (WrittenRow (WholeRow _ _)) -> refused "a process of several products is not made by a model"
    Just (WrittenRow (ProcessRow ref act))
        | prActivity ref `M.member` dbBlocks db -> refused "a process of several products is not made by a model"
        | otherwise -> pure (ByHand ref act)
  where
    refused :: Text -> Checked a
    refused = refusedTo what named

refusedTo :: Text -> Text -> Text -> Checked a
refusedTo what named why = failure (what <> " " <> named <> ": " <> why)

-- | What a write puts in the database, 'Nothing' when it changes nothing, and what the person is told.
data RecipePlan = RecipePlan
    { plWritten :: !(Maybe Transfer)
    , plReport :: !RecipesReport
    }

-- | The model once written, or as it is when it is only read.
data RecipesReport = RecipesReport
    { rtFiles :: !(Map FileName Text)
    , rtMade :: !(Map Variant ProcessRef)
    -- ^ The processes that a write adds.
    , rtRemoved :: !(Map Variant ProcessRef)
    , rtTaken :: !(Map Variant ProcessRef)
    -- ^ The processes written by hand that the model makes from now on.
    , rtKept :: !(Map Variant ProcessRef)
    -- ^ The processes the model made that stay as if written by hand, under the variant that made them.
    , rtReady :: ![Variant]
    -- ^ In a reading, those that a write would add.
    , rtBlocked :: !(Map Blocking (NonEmpty Variant))
    , rtUncounted :: ![Uncounted]
    , rtLost :: ![SupplierKey]
    , rtElsewhere :: !(Map SupplierKey DatabaseName)
    , rtSeveral :: !(Map SupplierKey (NonEmpty DatabaseName))
    , rtChanged :: ![Changed]
    , rtWarnings :: ![Text]
    }
    deriving (Eq, Show)

{- | What writing these files would do, 'Nothing' for one to remove. Refused as a
whole, every reason at once, when the files mean nothing, or when a process that
is already made could not be made any more: what buys it would lose it. What only
keeps a new one from being made is said, and the rest is written.
-}
planRecipes :: WriteContext -> RecipesAsked -> Either (NonEmpty Text) RecipePlan
planRecipes given sent = toEither (sentTo given sent (\moving -> accepted . asChecked given moving))
  where
    accepted :: Weighed -> Checked RecipePlan
    accepted weighed = refusing (weRefusals weighed) (wePlan weighed)

-- | What a write of these files would give, its refusals and its failed checks set apart from what can be computed all the same.
data Tried = Tried
    { trRefusals :: ![Text]
    , trReport :: !RecipesReport
    -- ^ What the write would answer.
    , trWritten :: !(Maybe Transfer)
    -- ^ The change, with the processes that a check alone holds back.
    , trHeldBack :: !(Map Variant (NonEmpty Blocking))
    -- ^ Those processes, and those that wait for them.
    , trStopped :: !(Map ProcessRef Stopped)
    -- ^ The processes made today that could not be made any more.
    }

-- | The variant that makes a process today, as the files sent name it, and what stops it.
data Stopped = Stopped
    { soVariant :: !Variant
    , soWhy :: !(NonEmpty Blocking)
    }

{- | What a write of these files would do, computed as far as it can be. Refused
only when there is nothing to compute, in the words of the write.
-}
tryRecipes :: WriteContext -> RecipesAsked -> Either (NonEmpty Text) Tried
tryRecipes given sent = toEither (sentTo given sent tried)
  where
    tried :: Moving -> Filled -> Checked Tried
    tried moving filled =
        refusing
            (if null (weConfused strict) then [] else weRefusals strict)
            Tried
                { trRefusals = weRefusals strict
                , trReport = plReport (wePlan strict)
                , trWritten = plWritten (wePlan lifted)
                , trHeldBack = M.difference (weBlocked strict) (weBlocked lifted)
                , trStopped = M.fromList [(ref, Stopped variant why) | (variant, (ref, why)) <- M.toAscList (M.intersectionWith (,) (weUndone lifted) (weBlocked lifted))]
                }
      where
        strict, lifted :: Weighed
        strict = asChecked given moving filled
        lifted = weighing given moving filled M.empty

-- | A model as files that are not written would make it, line by line.
data Sheet = Sheet
    { shFiles :: !(Map FileName Text)
    -- ^ With what the engine found of their suppliers and their flows.
    , shVariants :: !(Map Variant SheetVariant)
    , shChoices :: !(Map SupplierKey Choice)
    -- ^ The suppliers that no row names for certain.
    , shRefusals :: ![Text]
    -- ^ What a write of the same files would answer.
    }

data SheetVariant = SheetVariant
    { svNamed :: !(Either (NonEmpty Blocking) Named)
    , svMade :: !Bool
    -- ^ Whether the database has its process today.
    , svWaits :: ![Blocking]
    , svLines :: ![(VariantLine, Either (NonEmpty Blocking) Given)]
    }

-- | What a person can choose a supplier from.
data Choice
    = -- | None has the words of the row: those that come nearest.
      Nearest ![Offer]
    | -- | Each answers the row: they have its words, or the identifier it gives.
      Matching !(NonEmpty Offer)

{- | Every line of the files sent, computed or with what it waits for. Refused when
a file cannot be read, or a row contradicts what it names: no line would be sure.
-}
sheetOf :: WriteContext -> RecipesAsked -> Either (NonEmpty Text) Sheet
sheetOf given asked = toEither (sentTo given asked (\moving -> pure . sheet moving))
  where
    sheet :: Moving -> Filled -> Sheet
    sheet moving filled =
        Sheet
            { shFiles = bookTexts (fiBook filled)
            , shVariants = M.mapWithKey variantOf (weNamed weighed)
            , shChoices = M.mapMaybe miAmong (fiMissingSuppliers filled)
            , shRefusals = weRefusals weighed
            }
      where
        weighed :: Weighed
        weighed = asChecked given moving filled

        variantOf :: Variant -> Either (NonEmpty Blocking) Named -> SheetVariant
        variantOf variant named =
            SheetVariant
                { svNamed = named
                , svMade = variant `S.member` weMade weighed
                , svWaits = foldMap toList (M.lookup variant (weBlocked weighed))
                , svLines = map (fmap (first (NE.map (inDetail filled)))) (M.findWithDefault [] variant given')
                }

        given' :: Map Variant [(VariantLine, Either (NonEmpty Blocking) Given)]
        given' = linesGiven (filledVocabulary given filled) (fiBook filled)

-- | The model a database holds, and what a write of the same files would do now.
readRecipes :: WriteContext -> RecipesReport
readRecipes given = case asChecked given nothingMoves <$> understood given nothingMoves files of
    Left refusals -> unanswered{rtWarnings = map refusal (toList refusals)}
    Right Weighed{weRefusals = refusals, wePlan = RecipePlan{plReport = told}} ->
        told{rtFiles = files, rtMade = M.empty, rtReady = M.keys (rtMade told), rtWarnings = rtWarnings told <> map refusal refusals}
  where
    files :: Map FileName Text
    files = bookTexts (rsBook (dbRecipes (wcDatabase given)))

    refusal :: Text -> Text
    refusal = ("A write of these files would be refused: " <>)

    unanswered :: RecipesReport
    unanswered = RecipesReport{rtFiles = files, rtMade = M.empty, rtRemoved = M.empty, rtTaken = M.empty, rtKept = M.empty, rtReady = [], rtBlocked = M.empty, rtUncounted = [], rtLost = [], rtElsewhere = M.empty, rtSeveral = M.empty, rtChanged = [], rtWarnings = []}

-- | What a write would do, with what forbids it.
data Weighed = Weighed
    { weRefusals :: ![Text]
    , weConfused :: ![Text]
    -- ^ Those of them that leave nothing to compute: several processes under one identifier, or one that does not change sides.
    , weBlocked :: !(Map Variant (NonEmpty Blocking))
    , weUndone :: !(Map Variant ProcessRef)
    -- ^ The blocked ones that are made today, with what each makes.
    , weNamed :: !(Map Variant (Either (NonEmpty Blocking) Named))
    , weMade :: !(Set Variant)
    -- ^ Those the database has the process of today.
    , wePlan :: !RecipePlan
    }

-- | The flows and the units of the database, with those the files bring.
filledVocabulary :: WriteContext -> Filled -> Vocabulary
filledVocabulary given filled = vocabularyOf (wcUnits given) (withAdopted (fiFlows filled) (wcDatabase given))

-- | Why nothing was found for a row, which the calculation does not know.
notFoundWhy :: Filled -> Map (Either SupplierKey FlowKey) Blocking
notFoundWhy filled = M.union (M.mapKeysMonotonic Left (M.map miWhy (fiMissingSuppliers filled))) (M.mapKeysMonotonic Right (fiMissingFlows filled))

-- | The calculation only knows that a row names nothing: why is what the search found.
inDetail :: Filled -> Blocking -> Blocking
inDetail filled = \why -> M.findWithDefault why why detailed
  where
    detailed :: Map Blocking Blocking
    detailed = M.fromList [(short key, detail) | (key, detail) <- M.toAscList (notFoundWhy filled), short <- [notFound, notHeld]]

-- | The model once these files are sent. Files that cannot be told are refused first, all of them at once, then all that is wrong in what they say.
sentTo :: WriteContext -> RecipesAsked -> (Moving -> Filled -> Checked a) -> Checked a
sentTo given asked next = (refusing absent () *> ((,) <$> texts <*> movingIn (wcDatabase given) asked)) `andThen` \(changes, moving) -> either Failure (next moving) (understood given moving (withChanges changes files))
  where
    sent :: Map FileName (Maybe FileSent)
    sent = raFiles asked

    texts :: Checked (Map FileName (Maybe Text))
    texts = M.traverseWithKey (traverse . textOf) sent

    textOf :: FileName -> FileSent -> Checked Text
    textOf file@(FileName name) = either (failure . ((name <> ": ") <>)) Success . textSent file (M.lookup file files)

    files :: Map FileName Text
    files = bookTexts (rsBook (dbRecipes (wcDatabase given)))

    absent :: [Text]
    absent = [name <> ": this database holds no such file" | (FileName name, Nothing) <- M.toAscList (M.withoutKeys sent (M.keysSet files))]

understood :: WriteContext -> Moving -> Map FileName Text -> Either (NonEmpty Text) Filled
understood given moving files = do
    sent <- readBook files
    first (`NE.appendList` judge sent) (fillBook given moving (dbRecipes (wcDatabase given)) sent)

-- | As a write weighs it: a check that fails holds back its process.
asChecked :: WriteContext -> Moving -> Filled -> Weighed
asChecked given moving filled = weighing given moving filled (failedChecks (fiBook filled))

weighing ::
    WriteContext ->
    Moving ->
    Filled ->
    -- | The checks that hold back a process
    Map Variant (NonEmpty Blocking) ->
    Weighed
weighing given moving filled failed =
    Weighed
        { weRefusals = judge book <> map takenTwice (gnTwice generated) <> unmoved <> confused <> undone <> stillBought
        , weConfused = unmoved <> confused
        , weBlocked = unmade
        , weUndone = M.mapMaybeWithKey (\variant _ -> madeToday variant) unmade
        , weNamed = named
        , weMade = S.filter already (M.keysSet named)
        , wePlan =
            RecipePlan
                { plWritten = if M.null filesChanged && M.null madeChanged then Nothing else Just Transfer{tnWritten = RecipesWritten{rwFiles = filesChanged, rwFlows = fiFlows filled <> mempty{afTech = productsMade}, rwMade = madeChanged}, tnMoved = M.map (KeptOut . kgProcess) keptOut <> M.fromList [(ref, TakenOver) | ref <- M.elems takenOver]}
                , plReport =
                    RecipesReport
                        { rtFiles = bookTexts book
                        , rtMade = M.filter (`S.notMember` (madeBefore <> M.keysSet (mvTaken moving))) ready
                        , rtRemoved = removed
                        , rtTaken = takenOver
                        , rtKept = M.filter (`M.member` keptOut) leaving
                        , rtReady = []
                        , rtBlocked = M.mapMaybe (NE.nonEmpty . NE.filter (not . relied)) blocked
                        , rtUncounted = gnUncounted generated
                        , rtLost = fiLost filled
                        , rtElsewhere = fiElsewhere filled
                        , rtSeveral = fiSeveral filled
                        , rtChanged = fiChanged filled
                        , rtWarnings = fiWarnings filled <> uncheckedExceptions book <> unsaid <> [blockingText why | why <- foldMap toList (fiContrary filled) <> M.elems (notFoundWhy filled), why `M.notMember` blocked]
                        }
                }
        }
  where
    db :: Database
    db = wcDatabase given

    kept :: Recipes
    kept = dbRecipes db

    book :: RecipeBook
    book = fiBook filled

    filesChanged :: Map FileName (Maybe Text)
    filesChanged = changesFrom (bookTexts (rsBook kept)) (bookTexts book)

    named :: Map Variant (Either (NonEmpty Blocking) Named)
    named = namesOf (contextOf given book) (madeBefore <> M.keysSet (mvTaken moving)) book

    keptVariants :: Map Variant ProcessRef
    keptVariants = M.fromList (madeVariants kept)

    madeBefore, called :: Set ProcessRef
    madeBefore = S.fromList (M.elems keptVariants)
    called = S.fromList [naRef one | Right one <- M.elems named]

    -- A recipe may have changed its file: a process is the same by its identifier. A variant whose name cannot be written any more has none.
    madeToday :: Variant -> Maybe ProcessRef
    madeToday variant = case M.lookup variant named of
        Just (Right one) -> mfilter (`S.member` madeBefore) (Just (naRef one))
        Just (Left _) -> M.lookup variant keptVariants
        Nothing -> Nothing

    already :: Variant -> Bool
    already = isJust . madeToday

    -- What a write may not undo: what the model makes today, and what is written by hand and would be made by it.
    relied :: Variant -> Bool
    relied variant = already variant || or [naRef one `M.member` mvTaken moving | Just (Right one) <- [M.lookup variant named]]

    leaving, removed :: Map Variant ProcessRef
    leaving = M.filterWithKey (\variant ref -> ref `S.notMember` called && not (already variant)) keptVariants
    removed = M.filter (`M.notMember` mvKept moving) leaving

    keptOut :: Map ProcessRef Keeping
    keptOut = M.restrictKeys (mvKept moving) (S.fromList (M.elems leaving))

    takenOver :: Map Variant ProcessRef
    takenOver = M.filter (`M.member` mvTaken moving) ready

    unmoved :: [Text]
    unmoved =
        ["take over " <> processRefText ref <> ": no variant of the model makes a process of this name, this place, this product and this unit: " <> processName act | (ref, act) <- M.toAscList (M.withoutKeys (mvTaken moving) called)]
            <> ["keep " <> processRefText ref <> ": the model still makes this process after the write, so it stays the model's: " <> processName (kgActivity one) | (ref, one) <- M.toAscList (M.difference (mvKept moving) keptOut)]

    -- What the person wrote on a process that the model does not state.
    unsaid :: [Text]
    unsaid =
        [ processName act <> " is made by the model from now on, which does not state " <> listed (NE.toList what) <> " it had"
        | ref <- M.elems takenOver
        , Just act <- [M.lookup ref (mvTaken moving)]
        , Just one <- [M.lookup ref madeAs]
        , Just what <- [NE.nonEmpty (lostBetween act one)]
        ]

    madeAs :: Map ProcessRef Activity
    madeAs = M.fromList [(gpProcess one, gpActivity one) | one <- M.elems (gnReady generated)]

    -- A process already made keeps a supplier that is lost, or that has changed its words: a new one would never have had it.
    lost :: Map SupplierKey Blocking
    lost =
        M.fromList [(key, Blocking (supplierPlace key "no loaded database holds this process")) | key <- fiLost filled]
            <> M.mapWithKey (\key names -> Blocking (supplierPlace key (listed (map databaseText (toList names)) <> " hold this process, and the database it was found in does not any more"))) (fiSeveral filled)
            <> M.map NE.head (fiContrary filled)

    -- A person could not tell the second process of one name, one place and one product from the first.
    besideFiles :: Map Variant (NonEmpty Blocking)
    besideFiles =
        M.fromList
            [ (variant, NE.singleton (Blocking (askedFor variant <> ": this database already holds " <> processName act <> ", read from its files: give the variant another name or place")))
            | (variant, words') <- M.toAscList toAdd
            , Just act <- [M.lookup words' fromFiles]
            ]

    toAdd :: Map Variant ReadAs
    toAdd = M.fromList [(variant, ReadAs{rdName = iwProcess said, rdPlace = iwPlace said, rdProduct = iwProduct said}) | (variant, Right Named{naWords = said}) <- M.toAscList named, not (relied variant)]

    fromFiles :: Map ReadAs Activity
    fromFiles =
        M.fromList
            [ (words', act)
            | not (M.null toAdd)
            , ((activity, product'), act) <- M.toAscList byHand
            , not (writtenHere (ProcessRef activity product') act)
            , let words' = ReadAs{rdName = activityName act, rdPlace = activityLocation act, rdProduct = productName (dbTechFlows db) product'}
            , words' `S.member` wanted
            ]
      where
        wanted :: Set ReadAs
        wanted = S.fromList (M.elems toAdd)

    asked :: Variant -> Either (NonEmpty Blocking) Named -> VariantAsked
    asked variant one =
        VariantAsked
            { vaProcess = toEither (either Failure (pure . naRef) one <* traverse_ Failure (M.lookup variant failed) <* traverse_ Failure (M.lookup variant besideFiles))
            , vaWithheld = M.map miWhy (fiMissingSuppliers filled) <> (if already variant then M.empty else lost)
            }

    generated :: Generated
    generated = generate (filledVocabulary given filled) book (M.mapWithKey asked named)

    ready :: Map Variant ProcessRef
    ready = M.map gpProcess (gnReady generated)

    madeChanged :: Map Variant (Maybe ProcessRef)
    madeChanged = changesFrom keptVariants ready

    productsMade :: [TechnosphereFlow]
    productsMade = [naProduct one | Right one <- M.elems (M.intersection named ready), tfId (naProduct one) `M.notMember` dbTechFlows db]

    unmade :: Map Variant (NonEmpty Blocking)
    unmade = M.map (NE.nub . NE.map (inDetail filled)) (gnBlocked generated)

    blocked :: Map Blocking (NonEmpty Variant)
    blocked = groupInOrder [(why, variant) | (variant, whys) <- M.toAscList unmade, why <- toList whys]

    undone :: [Text]
    undone =
        [ blockingText why <> ". What is already made would be lost: " <> listed (map askedFor (toList made))
        | (why, variants) <- M.toAscList blocked
        , Just made <- [NE.nonEmpty (NE.filter relied variants)]
        ]

    confused :: [Text]
    confused =
        [ listed names <> " have one identifier" <> (if M.member key byHand && length variants == 1 then takeable (uncurry ProcessRef key) else "")
        | (key, variants) <- M.toAscList (groupInOrder [(productKey (naRef one), variant) | (variant, Right one) <- M.toAscList named])
        , let names = [processName act | Just act <- [M.lookup key byHand]] <> map askedFor (toList variants)
        , length names > 1
        ]

    byHand :: ActivityMap
    byHand = M.withoutKeys (heldRows db) (S.map productKey ((madeBefore S.\\ M.keysSet keptOut) <> M.keysSet (mvTaken moving)))

    takeable :: ProcessRef -> Text
    takeable ref = case movingIn db (filesAlone M.empty){raTakeOver = [processRefText ref]} of
        Success _ -> ": for the model to make this process from now on, take over " <> processRefText ref
        Failure _ -> ""

    stillBought :: [Text]
    stillBought =
        [ askedFor variant <> " cannot be removed or renamed: what it makes is bought by " <> listed (nubOrd (map (processName . rowActivity) (toList buyers))) <> "; to leave it there as a process written by hand, keep " <> processRefText ref
        | (variant, ref) <- M.toAscList removed
        , Just buyers <- [M.lookup ref (buyersAmong writtenAfter (S.fromList (M.elems removed)))]
        ]

    -- The lines of a process taken over leave with it, and those of a process kept stay.
    writtenAfter :: [Row]
    writtenAfter = filter (not . any (`M.member` mvTaken moving) . rowProducts) (rowsOf (writtenOf db)) <> [ProcessRow ref (kgActivity one) | (ref, one) <- M.toAscList keptOut]

-- | What a person tells a process of a database by.
data ReadAs = ReadAs
    { rdName :: !Text
    , rdPlace :: !Text
    , rdProduct :: !Text
    }
    deriving (Eq, Ord)

-- | What a process states that another version of it does not.
lostBetween :: Activity -> Activity -> [Text]
lostBetween before after =
    ["the " <> what | (what, True) <- ofItself <> ofLines]
  where
    ofItself, ofLines :: [(Text, Bool)]
    ofItself =
        [ ("description", stated activityDescription)
        , ("documentation", stated activityDocumentation)
        , ("synonyms", stated activitySynonyms)
        , ("classifications", stated activityClassification)
        , ("dates", activityDates before /= noDates && activityDates before /= activityDates after)
        , ("version", activityEdition before /= noEdition && activityEdition before /= activityEdition after)
        , ("quality ratings", activityQuality before /= noQualityRating && activityQuality before /= activityQuality after)
        , ("parameters", not (M.null (activityParameters before)))
        ]
    ofLines =
        [ ("price and the masses of its product", any ((/= noProperties) . exchangeProperties) (exchanges before))
        , ("comments of its lines", not (all (`elem` mapMaybe exchangeComment (exchanges after)) (mapMaybe exchangeComment (exchanges before))))
        , ("formulas of its lines", any (isJust . exchangeFormula) (exchanges before))
        , ("uncertainty of its lines", any uncertain (exchanges before))
        ]

    stated :: (Eq a, Monoid a) => (Activity -> a) -> Bool
    stated part = part before /= mempty && part before /= part after

    uncertain :: Exchange -> Bool
    uncertain line = isJust (exchangeSpread line) || isJust (exchangePedigree line)

-- | The processes written by hand that buy directly from these.
boughtByHand :: Database -> Set ProcessRef -> Map ProcessRef (NonEmpty Row)
boughtByHand db = buyersAmong (rowsOf (writtenOf db))

buyersAmong :: [Row] -> Set ProcessRef -> Map ProcessRef (NonEmpty Row)
buyersAmong rows sellers =
    groupInOrder
        [ (ref, row)
        | not (S.null sellers)
        , row <- rows
        , line <- nonPlainExchanges (rowActivity row)
        , Just supplier <- [exchangeActivityLinkId line]
        , let ref = ProcessRef supplier (exchangeFlowId line)
        , ref `S.member` sellers
        ]

takenTwice :: Twice -> Text
takenTwice one = saidAt recipe ("exception " <> row <> ", " <> new) ("the line " <> held <> " already takes what it adds: correct that line")
  where
    Variant recipe (RowKey row) = twVariant one
    LineName new = twAdded one
    LineName held = twLine one

-- | The recipes whose checks do not see what an exception does to a line.
uncheckedExceptions :: RecipeBook -> [Text]
uncheckedExceptions book =
    [ saidAt name "checks" ("they read the tables, and do not see the exceptions made to the lines of " <> listed (nubOrd (toList variants)))
    | (name, recipe) <- M.toAscList (shRecipes (bookSheets book))
    , not (null (rcChecks recipe))
    , Just variants <- [NE.nonEmpty [row | Exception{exVariant = RowKey row, exForm = form} <- rcExceptions recipe, not (isAccepted form)]]
    ]

-- | What the texts of a variant name: its process, and the flow of what it makes.
data Named = Named
    { naWords :: !IdentityWords
    , naRef :: !ProcessRef
    , naProduct :: !TechnosphereFlow
    }

-- | Every variant of a model, under the identifier it was made under or the one its texts give.
namesOf ::
    AuthorContext ->
    -- | The processes it makes already, or takes over
    Set ProcessRef ->
    RecipeBook ->
    Map Variant (Either (NonEmpty Blocking) Named)
namesOf context known book = M.mapWithKey (\variant -> (>>= name (vrRecipe variant))) (described book)
  where
    name :: RecipeName -> Described -> Either (NonEmpty Blocking) Named
    name recipe texts = case lookupUnit units (dsUnit texts) of
        Nothing -> Left (NE.singleton (Blocking (saidAt recipe "product" (unitRefusal units (dsUnit texts)))))
        Just (unit, label) ->
            let said = identityWords texts label
                ref = identityOf context said recorded
             in Right Named{naWords = said, naRef = ref, naProduct = productFlowOf ref (dsProduct texts) unit}

    units :: UnitTable
    units = unitsOf context

    recorded :: Maybe (NonEmpty ProcessRef)
    recorded = NE.nonEmpty (S.toAscList known)

-- ---------------------------------------------------------------------------
-- Where the suppliers are looked for
-- ---------------------------------------------------------------------------

-- | Everything a row of @suppliers.csv@ can name, gathered once for all the rows of a write.
data Market = Market
    { mkContext :: !AuthorContext
    , mkUnitsHeld :: !UnitDB
    -- ^ The units the database has before the write.
    , mkOwn :: !Seller
    , mkBackgrounds :: !(Map DatabaseName Seller)
    , mkIndexes :: ![IndexedDatabase]
    , mkBought :: ![DatabaseName]
    -- ^ The databases it buys from, loaded or not.
    , mkVariants :: ![Offer]
    -- ^ What the model sent makes, by the identifiers its texts give.
    , mkStandings :: !(Map SupplierKey RowStanding)
    }

{- | A database whose processes a row can name. What finds them in words is left
lazy: most writes ask neither index of a large database.
-}
data Seller = Seller
    { slHome :: !SupplierHome
    , slDatabase :: !Database
    , slSells :: !(ProcessRef -> Bool)
    , slByWords :: Map Sought (NonEmpty ProcessRef)
    , slSearch :: BM25.BM25Index
    }

-- | What finds a process in words. Each text is compared as it is written.
data Sought = Sought
    { soProcess, soPlace, soProduct :: !Text
    }
    deriving (Eq, Ord)

-- | A process a row can name, in the words of the database that holds it.
data Offer = Offer
    { ofRef :: !ProcessRef
    , ofWords :: !SupplierWords
    , ofFrom :: !(Either Variant Supplier)
    -- ^ The variant of this model that makes it, or the process already there.
    }

marketOf :: WriteContext -> Moving -> Recipes -> RecipeBook -> Market
marketOf given moving kept sent =
    Market
        { mkContext = context
        , mkUnitsHeld = dbUnits db
        , mkOwn = sellerOf Here (\ref -> productKey ref `M.member` written) db
        , mkBackgrounds = M.fromList [(nameOf one, sellerOf (In (nameOf one)) (const True) (bgDatabase one)) | one <- wcBackgrounds given]
        , mkIndexes = indexes
        , mkBought = map DatabaseName (dbDependsOn db) <> map nameOf (wcBackgrounds given)
        , mkVariants = variantsOffered context (madeRefs <> M.keysSet (mvTaken moving)) sent
        , mkStandings = standings indexes written kept{rsBook = sent}
        }
  where
    db :: Database
    db = wcDatabase given

    context :: AuthorContext
    context = contextOf given sent

    indexes :: [IndexedDatabase]
    indexes = map bgIndex (wcBackgrounds given)

    nameOf :: Background -> DatabaseName
    nameOf = DatabaseName . idbName . bgIndex

    madeRefs :: Set ProcessRef
    madeRefs = S.fromList (map snd (madeVariants kept))

    -- What the kept model makes goes with it: only what the sent one makes can be bought, and what this write leaves written by hand.
    written :: ActivityMap
    written = M.withoutKeys (heldRows db) (S.map productKey ((madeRefs S.\\ M.keysSet (mvKept moving)) <> M.keysSet (mvTaken moving)))

{- | What the model is written in: the units of the database, those of the ones it
buys from, and those its recipes and its flows state.
-}
contextOf :: WriteContext -> RecipeBook -> AuthorContext
contextOf given sent = withStatedUnits stated (editingContext (wcUnits given) (wcDatabase given) (map bgDatabase (wcBackgrounds given)))
  where
    stated :: [Text]
    stated = map (rpUnit . rcProduct) (M.elems (shRecipes (bookSheets sent))) <> map flUnit (M.elems (shFlows (bookSheets sent)))

unitsOf :: AuthorContext -> UnitTable
unitsOf context = unitTable (acUnitConfig context) (dbUnits (acDb context))

variantsOffered :: AuthorContext -> Set ProcessRef -> RecipeBook -> [Offer]
variantsOffered context known sent =
    [ Offer{ofRef = naRef one, ofWords = SupplierWords{swProcess = iwProcess said, swPlace = iwPlace said, swProduct = iwProduct said, swUnit = iwUnit said, swDatabase = Here}, ofFrom = Left variant}
    | (variant, Right one) <- M.toAscList (namesOf context known sent)
    , let said = naWords one
    ]

sellerOf :: SupplierHome -> (ProcessRef -> Bool) -> Database -> Seller
sellerOf home sells db =
    Seller
        { slHome = home
        , slDatabase = db
        , slSells = sells
        , slByWords = groupInOrder [(soughtIn (ofWords offer), ref) | key <- V.toList (dbProcessIdTable db), let ref = uncurry ProcessRef key, sells ref, Just offer <- [offerAt home db ref]]
        , slSearch = fromMaybe (BM25.indexActivities (dbActivities db) (dbTechFlows db)) (dbBM25Index db)
        }

soughtIn :: SupplierWords -> Sought
soughtIn said = Sought{soProcess = swProcess said, soPlace = swPlace said, soProduct = swProduct said}

-- | A process of a database under this identifier, its unit the one its product is counted in.
offerAt :: SupplierHome -> Database -> ProcessRef -> Maybe Offer
offerAt home db ref = do
    pid <- M.lookup (productKey ref) (dbProcessIdLookup db)
    activity <- dbActivities db V.!? fromIntegral pid
    supplier <- supplying pid
    (name, unit) <- productOf
    pure Offer{ofRef = ref, ofWords = SupplierWords{swProcess = T.strip (activityName activity), swPlace = T.strip (activityLocation activity), swProduct = T.strip name, swUnit = unit, swDatabase = home}, ofFrom = Right supplier}
  where
    supplying :: ProcessId -> Maybe Supplier
    supplying = case home of
        Here -> supplierHere db
        In _ -> supplierElsewhere db

    productOf :: Maybe (Text, Text)
    productOf = asProduct <|> asWaste

    asProduct, asWaste :: Maybe (Text, Text)
    asProduct = (\flow -> (tfName flow, unitOf (tfUnitId flow))) <$> M.lookup (prProduct ref) (dbTechFlows db)
    asWaste = (\flow -> (wfName flow, unitOf (wfUnitId flow))) <$> M.lookup (prProduct ref) (dbWasteFlows db)

    unitOf :: UUID -> Text
    unitOf unit = foldMap unitName (M.lookup unit (dbUnits db))

-- | The offers a database makes under these words.
offersIn :: Seller -> Sought -> [Offer]
offersIn seller sought = mapMaybe (offerAt (slHome seller) (slDatabase seller)) (foldMap toList (M.lookup sought (slByWords seller)))

-- ---------------------------------------------------------------------------
-- A supplier
-- ---------------------------------------------------------------------------

-- | The row that asks, whether it says something new, and what the lines do with its supplier.
data Asking = Asking
    { asKey :: !SupplierKey
    , asSaid :: !Said
    , asTaken :: !(Set Taken)
    }

settleSupplier :: Market -> Asking -> SupplierRow -> Checked (Settled SupplierRow Missing RowStanding)
settleSupplier market asking row = case row of
    Made _ -> pure (untouched row (Right Stands))
    Ordinary said found
        | In name <- swDatabase said, name `notElem` mkBought market, asSaid asking == Afresh -> refuse ("this database does not buy from " <> databaseText name)
        | otherwise -> case answered market asking said found of
            Nowhere standing -> pure (untouched row standing)
            Offered offered -> suppliedBy market asking said offered
  where
    refuse :: Text -> Checked a
    refuse = failure . supplierPlace (asKey asking)

untouched :: row -> Either missing standing -> Settled row missing standing
untouched row standing = Settled{seRow = row, seStanding = standing, seFlows = mempty, seContrary = [], seWarnings = []}

supplierPlace :: SupplierKey -> Text -> Text
supplierPlace (SupplierKey key) = (("suppliers.csv, " <> key <> ": ") <>)

databaseText :: DatabaseName -> Text
databaseText (DatabaseName name) = name

-- | What the databases answer to a row.
data Answered
    = Nowhere !(Either Missing RowStanding)
    | Offered !Answering

-- | The process that answers, and whether it is where the row says.
data Answering = Answering
    { anStanding :: !RowStanding
    , anOffer :: !Offer
    }

answered :: Market -> Asking -> SupplierWords -> Maybe SupplierId -> Answered
answered market asking said found = case refOf <$> found of
    Nothing -> byWords
    Just ref -> case swDatabase said of
        Here -> here ref
        In name -> there name ref
  where
    lacking :: Text -> Answered
    lacking = lackingAmong Nothing

    lackingAmong :: Maybe Choice -> Text -> Answered
    lackingAmong among why = Nowhere (Left (Missing (Blocking (supplierPlace (asKey asking) why)) among))

    -- A row the engine kept says what it named, though nothing answers it any more.
    unlessKept :: RowStanding -> Answered -> Answered
    unlessKept standing fresh = if asSaid asking == AsKept then Nowhere (Right standing) else fresh

    sellers :: [Seller]
    sellers = sellersFor market said

    byWords :: Answered
    byWords = case (swDatabase said, sellers) of
        (In name, []) -> lacking (databaseText name <> " is not loaded")
        (home, _) -> case matching market said of
            [] -> lackingAmong (Just (Nearest near)) ("no process" <> ofHome home <> " has this name, this place and this product" <> nearest sellers near)
            [only] -> Offered (Answering Stands only)
            several -> lackingAmong (Matching <$> NE.nonEmpty several) ("several processes have this name, this place and this product: write in id the one that is meant, " <> listedWith "or" [processRefText (ofRef one) <> " (" <> whereabouts one <> ")" | one <- several])

    ofHome :: SupplierHome -> Text
    ofHome = \case
        Here -> ""
        In name -> " of " <> databaseText name

    here :: ProcessRef -> Answered
    here ref
        | Just made <- find ((== ref) . ofRef) (mkVariants market) = Offered (Answering Stands made)
        | slSells (mkOwn market) ref, Just own <- offerAt Here (slDatabase (mkOwn market)) ref = Offered (Answering Stands own)
        | otherwise = unlessKept Lost $ case M.keys (holdersOf (mkIndexes market) ref) of
            [] -> unknown ref
            [name] -> at (DatabaseName name) Stands ref
            several -> lackingAmong (heldBy (map DatabaseName several) ref) (listed several <> " hold this process: write in database the one that is meant")

    there :: DatabaseName -> ProcessRef -> Answered
    there name ref = case M.lookup (asKey asking) (mkStandings market) of
        Just Stands -> at name Stands ref
        Just (StandsElsewhere other) -> at other (StandsElsewhere other) ref
        Just (InSeveral names) -> unlessKept (InSeveral names) (lackingAmong (heldBy (toList names) ref) (listed (map databaseText (toList names)) <> " hold this process, and " <> databaseText name <> " does not: write in database the one that is meant"))
        Just Lost -> unlessKept Lost (absent name ref)
        Nothing -> unlessKept Lost (absent name ref)

    at :: DatabaseName -> RowStanding -> ProcessRef -> Answered
    at name standing ref = maybe (unlessKept Lost (unknown ref)) (Offered . Answering standing) (offeredBy name ref)

    offeredBy :: DatabaseName -> ProcessRef -> Maybe Offer
    offeredBy name ref = M.lookup name (mkBackgrounds market) >>= \seller -> offerAt (slHome seller) (slDatabase seller) ref

    heldBy :: [DatabaseName] -> ProcessRef -> Maybe Choice
    heldBy names ref = Matching <$> NE.nonEmpty (mapMaybe (`offeredBy` ref) names)

    absent :: DatabaseName -> ProcessRef -> Answered
    absent name ref
        | name `M.member` mkBackgrounds market = unknown ref
        | otherwise = lacking (databaseText name <> " is not loaded")

    unknown :: ProcessRef -> Answered
    unknown ref = lackingAmong (Just (maybe (Nearest near) Matching (NE.nonEmpty (matching market said)))) ("no process has the identifier " <> processRefText ref <> nearest sellers near)

    near :: [Offer]
    near = nearestOffers sellers said

-- | Where a row can take its supplier from.
sellersFor :: Market -> SupplierWords -> [Seller]
sellersFor market said = case swDatabase said of
    Here -> mkOwn market : M.elems (mkBackgrounds market)
    In name -> toList (M.lookup name (mkBackgrounds market))

-- | The processes that have the words of a row.
matching :: Market -> SupplierWords -> [Offer]
matching market said = [one | swDatabase said == Here, one <- mkVariants market, soughtIn (ofWords one) == sought] <> concatMap (`offersIn` sought) (sellersFor market said)
  where
    sought :: Sought
    sought = soughtIn said

whereabouts :: Offer -> Text
whereabouts offer = case (ofFrom offer, swDatabase (ofWords offer)) of
    (Left variant, _) -> "made by " <> askedFor variant
    (Right _, Here) -> "in this database"
    (Right _, In name) -> "in " <> databaseText name

{- | The first processes the search gives for a name and a product, each database
in turn when there are several.
-}
nearestOffers :: [Seller] -> SupplierWords -> [Offer]
nearestOffers sellers said = take 5 (concat (transpose (map (take 5 . searched) sellers)))
  where
    searched :: Seller -> [Offer]
    searched seller =
        [ one
        | (document, _) <- BM25.ranked index (zip typed (expandTokensGrouped index typed))
        , Just ref <- [uncurry ProcessRef <$> dbProcessIdTable (slDatabase seller) V.!? document]
        , slSells seller ref
        , Just one <- [offerAt (slHome seller) (slDatabase seller) ref]
        ]
      where
        index :: BM25.BM25Index
        index = slSearch seller

    typed :: [Text]
    typed = nubOrd (tokenize (swProcess said <> " " <> swProduct said))

-- | The nearest offers of these databases, each with its database when there are several.
nearest :: [Seller] -> [Offer] -> Text
nearest sellers = \case
    [] -> ""
    found -> "; nearest: " <> T.intercalate "; " [swProcess said <> " (" <> swPlace said <> ")" <> from (swDatabase said) <> ", which makes " <> swProduct said | Offer{ofWords = said} <- found]
  where
    from :: SupplierHome -> Text
    from home = case (sellers, home) of
        ([_], _) -> ""
        (_, Here) -> " of this database"
        (_, In name) -> " of " <> databaseText name

-- | A row whose supplier was found: the words it lacks filled in, those it has compared.
suppliedBy :: Market -> Asking -> SupplierWords -> Answering -> Checked (Settled SupplierRow Missing RowStanding)
suppliedBy market asking said Answering{anStanding = standing, anOffer = offer} = case asSaid asking of
    Afresh -> refusing contrary (settled [])
    AsKept -> pure (settled contrary)
  where
    settled :: [Text] -> Settled SupplierRow Missing RowStanding
    settled told = case ofFrom offer of
        Left variant ->
            (untouched (Made variant) (Right standing)){seWarnings = [place ("this model makes this process, so the row now names " <> askedFor variant)]}
        Right supplier ->
            let row = Ordinary words' (Just SupplierId{siHome = swDatabase words', siActivity = prActivity (ofRef offer), siProduct = prProduct (ofRef offer)})
             in case brought supplier of
                    Left why -> (untouched row (Left (Missing (Blocking (place why)) Nothing))){seContrary = told}
                    Right flows -> (untouched row (Right standing)){seFlows = flows, seContrary = told}

    place :: Text -> Text
    place = supplierPlace (asKey asking)

    offered :: SupplierWords
    offered = ofWords offer

    -- A row that stands elsewhere keeps naming the database it was recorded in: it is for a person to move it.
    words' :: SupplierWords
    words' =
        SupplierWords
            { swProcess = orElse swProcess
            , swPlace = orElse swPlace
            , swProduct = orElse swProduct
            , swUnit = orElse swUnit
            , swDatabase = if swDatabase said == Here then swDatabase offered else swDatabase said
            }

    orElse :: (SupplierWords -> Text) -> Text
    orElse word = if T.null (word said) then word offered else word said

    contrary :: [Text]
    contrary =
        map place $
            [ "process is " <> swProcess said <> ", and this process is " <> swProcess offered | differs swProcess (==)
            ]
                <> ["place is " <> swPlace said <> ", and this process is in " <> swPlace offered | differs swPlace (==)]
                <> ["product is " <> swProduct said <> ", and this process makes " <> swProduct offered | differs swProduct (==)]
                <> ["unit is " <> swUnit said <> ", and this process is counted in " <> swUnit offered | differs swUnit (sameUnit (acUnitConfig (mkContext market)))]

    differs :: (SupplierWords -> Text) -> (Text -> Text -> Bool) -> Bool
    differs word same = not (T.null (word said)) && not (word said `same` word offered)

    -- A treatment converts nothing: an amount in another unit than its own would count as if it were in it.
    brought :: Supplier -> Either Text AdoptedFlows
    brought supplier = case supUnit supplier of
        TreatedIn unit
            | not (sameUnit (acUnitConfig (mkContext market)) unit (swUnit offered)) ->
                Left ("this supplier is counted in \"" <> unit <> "\", and what it treats in \"" <> swUnit offered <> "\": an amount handed to it cannot be converted")
            | otherwise -> adopted
        ProducedIn _ -> adopted
        NoReferenceUnit -> adopted
      where
        adopted :: Either Text AdoptedFlows
        adopted = do
            products <- if AsInput `S.member` asTaken asking then adoptTechFlow (mkContext market) supplier else Right Nothing
            wastes <- if AsWaste `S.member` asTaken asking then adoptWasteFlow (mkContext market) supplier else Right Nothing
            pure mempty{afTech = toList products, afWaste = toList wastes}

-- | Each flow once, with the units that these flows and these recipes need and the database has no row for.
withTheirUnits :: Market -> [Recipe] -> AdoptedFlows -> AdoptedFlows
withTheirUnits market recipes flows = AdoptedFlows{afTech = tech, afWaste = waste, afBio = bio, afUnits = M.elems (M.restrictKeys (M.withoutKeys units (M.keysSet (mkUnitsHeld market))) needed)}
  where
    tech :: [TechnosphereFlow]
    tech = once tfId (afTech flows)

    waste :: [WasteFlow]
    waste = once wfId (afWaste flows)

    bio :: [BiosphereFlow]
    bio = once bfId (afBio flows)

    units :: UnitDB
    units = dbUnits (acDb (mkContext market))

    needed :: Set UUID
    needed = S.fromList (map tfUnitId tech <> map wfUnitId waste <> map bfUnitId bio <> [unit | recipe <- recipes, Just (unit, _) <- [lookupUnit (unitsOf (mkContext market)) (rpUnit (rcProduct recipe))]])

    once :: (flow -> UUID) -> [flow] -> [flow]
    once key = M.elems . M.map NE.head . groupInOrder . map (\flow -> (key flow, flow))

-- ---------------------------------------------------------------------------
-- A flow
-- ---------------------------------------------------------------------------

settleFlow :: AuthorContext -> Said -> FlowKey -> FlowRow -> Checked (Settled FlowRow Blocking ())
settleFlow context since (FlowKey key) row = ((,) <$> medium <*> number) `andThen` uncurry looked
  where
    place :: Text -> Text
    place = (("flows.csv, " <> key <> ": ") <>)

    lacking :: Text -> Checked (Settled FlowRow Blocking ())
    lacking = pure . untouched row . Left . Blocking . place

    medium :: Checked (Maybe Medium)
    medium
        | T.null (flCompartment row) = pure Nothing
        | otherwise = either (failure . place . T.pack . unknownMedium) (pure . Just) (parseMedium (flCompartment row))

    number :: Checked (Maybe CASNumber)
    number = case readCas (flCas row) of
        CasAbsent -> pure Nothing
        CasValid cas -> pure (Just cas)
        CasInvalid raw defect -> failure (place (casDefectText raw defect))

    looked :: Maybe Medium -> Maybe CASNumber -> Checked (Settled FlowRow Blocking ())
    looked stated cas = case (flId row, stated) of
        (Just flow, _) -> maybe (lacking ("no flow has the identifier " <> UUID.toText flow)) (held stated cas) (findBioFlow context flow)
        (Nothing, _) | T.null (flName row) -> lacking "name is empty"
        (Nothing, Nothing) -> lacking "compartment is empty"
        (Nothing, Just within) ->
            let compartment = Compartment{compartmentName = within, compartmentSub = if T.null (flSubcompartment row) then Nothing else Just (flSubcompartment row)}
             in case findBioFlowsByName context (flName row) compartment of
                    [] -> created compartment cas
                    [only] -> held stated cas only
                    several -> case filter inItsUnit several of
                        [only] -> held stated cas only
                        [] -> lacking (severalFound several)
                        alike -> lacking (severalFound alike)

    inItsUnit :: FoundBioFlow -> Bool
    inItsUnit found = T.null (flUnit row) || sameUnit (acUnitConfig context) (flUnit row) (fbUnit found)

    severalFound :: [FoundBioFlow] -> Text
    severalFound several = "several flows have this name and this compartment: write in id the one that is meant, " <> listedWith "or" [UUID.toText (bfId (fbFlow one)) <> " (" <> fbUnit one <> ")" | one <- several]

    created :: Compartment -> Maybe CASNumber -> Checked (Settled FlowRow Blocking ())
    created compartment cas = case flNew row of
        Nothing -> lacking "no such flow is known: give in new the reason to create it"
        Just why
            | T.null (flUnit row) -> lacking "unit is empty"
            | otherwise -> case flowNamed context NewFlow{nfName = flName row, nfCompartment = compartment, nfUnit = flUnit row, nfCas = cas} of
                Left refusal -> failure (place refusal)
                Right (Held found) -> held (Just (compartmentName compartment)) cas found
                Right (Introduced flow) ->
                    pure
                        Settled
                            { seRow = row{flId = Just (bfId flow)}
                            , seStanding = Right ()
                            , seFlows = mempty{afBio = [flow]}
                            , seContrary = []
                            , seWarnings = [place ("this flow is created, and may count in no score: " <> cellReasonText why)]
                            }

    held :: Maybe Medium -> Maybe CASNumber -> FoundBioFlow -> Checked (Settled FlowRow Blocking ())
    held stated cas found = case since of
        Afresh -> refusing contrary () *> inUnit []
        AsKept -> case (fbHome found, contrary) of
            -- A flow that a write found is held here since: this one was never found.
            (InDependency, why : _) -> pure (untouched row (Left (Blocking why)))
            _ -> inUnit contrary
      where
        inUnit :: [Text] -> Checked (Settled FlowRow Blocking ())
        inUnit told = either lacking (pure . (`settled` told)) (unitOfHeld context found)

        flow :: BiosphereFlow
        flow = fbFlow found

        settled :: UUID -> [Text] -> Settled FlowRow Blocking ()
        settled unit told =
            Settled
                { seRow = filledRow
                , seStanding = Right ()
                , seFlows = case fbHome found of
                    InEditedDatabase -> mempty
                    InDependency -> mempty{afBio = [flow{bfUnitId = unit}]}
                , seContrary = told
                , seWarnings = [place "this flow exists, and is not created" | since == Afresh, not (isAuthoredBioFlow (dbUnits (acDb context)) flow), Just _ <- [flNew row]]
                }

        filledRow :: FlowRow
        filledRow =
            row
                { flName = orElse (flName row) (bfName flow)
                , flCompartment = orElse (flCompartment row) (foldMap (mediumText . compartmentName) (bfCompartment flow))
                , flSubcompartment = orElse (flSubcompartment row) subcompartment
                , flUnit = orElse (flUnit row) (fbUnit found)
                , flId = Just (bfId flow)
                }

        orElse :: Text -> Text -> Text
        orElse said known = if T.null said then known else said

        subcompartment :: Text
        subcompartment = fromMaybe "" (compartmentSub =<< bfCompartment flow)

        contrary :: [Text]
        contrary =
            map place $
                ["name is " <> flName row <> ", and this flow is " <> bfName flow | differs (flName row) (bfName flow)]
                    <> ["compartment is " <> flCompartment row <> ", and this flow is in " <> mediumText within | Just asked <- [stated], Just within <- [compartmentName <$> bfCompartment flow], asked /= within]
                    <> ["subcompartment is " <> flSubcompartment row <> ", and this flow is in " <> subcompartment | differs (flSubcompartment row) subcompartment]
                    <> ["unit is " <> flUnit row <> ", and this flow is counted in " <> fbUnit found | not (inItsUnit found)]
                    <> ["cas is " <> casText asked <> ", and this flow has " <> casText known | Just asked <- [cas], Just known <- [validCas (bfCAS flow)], asked /= known]

        differs :: Text -> Text -> Bool
        differs said known = not (T.null said) && foldName said /= foldName known
