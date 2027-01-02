{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Database.Journal
Description : The record of what was edited, and how to apply it again

An uploaded database is what its author uploaded. Editing it never rewrites
those files: the edits are appended to a journal beside them, and loading the
database means reading the sources (or the matrix cache) and then replaying
that journal over them.

The alternative – rewriting the sources in their own format after every edit –
only works for a format that records process identity in the files themselves.
EcoSpold 1 does not: its flow identifiers are derived from the position of a
dataset in the file, and any writer that renumbers them moves every identity
the next time the file is read. Leaving the sources alone sidesteps the whole
question, because a file that is never rewritten parses to the same
identifiers forever.

What a line records is a verb, not a result: the activities as their author
described them, or the process ids removed. Replaying them re-derives
everything else, so the journal stays small and readable, and the difference
between a published database and the one in use is exactly its journal.

The file is @journal.jsonl@ in the database's upload directory, one JSON
object per line:

> {"v":1,"at":"2026-08-03T09:12:41Z","op":"create","activities":[…],"written":["8f3c…_a1b2…"]}
> {"v":1,"at":"2026-08-03T09:13:20Z","op":"create","activities":[{…,"products":[…],"sharedBy":"price"}],"written":[["8f3c…_a1b2…","8f3c…_d3e4…"]]}
> {"v":1,"at":"2026-08-03T09:14:02Z","op":"replace","target":"8f3c…_a1b2…","activity":{…}}
> {"v":1,"at":"2026-08-03T09:15:30Z","op":"delete","targets":["3e7a…_c4d5…"]}
> {"v":1,"at":"2026-08-03T09:16:08Z","op":"flows","edits":[{"flow":"5b0e…","cas":"7446-09-5","before":"0"}]}
> {"v":1,"at":"2026-08-03T09:17:45Z","op":"setProducts","target":"8f3c…","products":[…],"sharedBy":"price","written":["8f3c…_a1b2…","8f3c…_d3e4…"],"before":{"product":{…}}}

A process of one product with neither price nor mass is written with its
@product@ and one identifier. Any other states its @products@, what shares it
between them, and one identifier for each: an engine too old to know them finds
no @product@ there and refuses the line.

Two things guard the replay.

The first is @written@ (and @target@, which serves the same purpose for a
replace): the process ids the edit produced when it was made. Identity is
minted from what the author wrote, so replaying re-mints it; if the two ever
disagree, the engine's minting has changed under a journal written by an older
one, and the replay stops there instead of silently landing the activity under
a different identity.

The second is the version on every line, and the rule for a torn last
line, which the file shares with every journal ('Data.JournalFile').
-}
module Database.Journal (
    -- * What a journal records
    Entry (..),
    JournalEvent,
    Change (..),
    JournalOp (..),
    recipesOp,
    CreatedProcess (..),
    ProductsChange (..),
    productsSet,
    EditLine (..),
    ParameterLine (..),
    FlowLine (..),
    Refiling (..),
    flowLineFlow,
    filings,
    recipeFilesWritten,
    filingTarget,
    HandedOver (..),
    handedOver,
    Prior (..),
    Note,
    noteFrom,
    noteText,
    Stated (..),
    nothingStated,
    statedFrom,

    -- * The file
    journalPath,
    appliedPath,
    journalHasEntries,
    appendEvent,
    appendEvents,
    readJournal,

    -- * Keeping a cache honest about it
    journalStamp,
    readAppliedStamp,
    writeAppliedStamp,

    -- * Applying it
    applyOp,
    applyOps,
    replayJournal,
) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, try)
import Control.Monad (foldM)
import Data.Aeson (
    Key,
    Object,
    Value (Null),
    object,
    parseJSON,
    toJSON,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
 )
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, Parser)
import Data.Bifunctor (bimap, first, second)
import Data.Bits (xor)
import qualified Data.ByteString.Char8 as BS
import Data.Foldable (fold)
import Data.Indexing (repeated)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, mapMaybe)
import Data.Semigroup (sconcat)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Data.Word (Word64)
import System.Directory (doesFileExist, getFileSize)
import System.FilePath ((</>))

import Data.JournalFile (Entry (..), JournalVocabulary (..), Origin, Source, appendEntries, appendEntry, journalPath, parseKeptSource, readEntries)

import Database.ActivityEntry (ActivityEntry, EntryKind, EntryText (..), applyEntries, entryText, keepEntries, kindName, parseKind, readEntry)
import Database.Author (
    ActivityText (..),
    AmountFrom (..),
    AuthorContext (..),
    AuthoredActivity (..),
    AuthoredExchange (..),
    AuthoredLine (..),
    AuthoredPrice (..),
    AuthoredProduct (..),
    AuthoredProducts (..),
    EditedActivity (..),
    ExchangeEdit (..),
    ExchangeSelector (..),
    FlowRef (..),
    Minted (..),
    NewProducts (..),
    ResolvedInsert (..),
    SpreadEdit (..),
    StatedProduct (..),
    WithIdentity (..),
    applyExchangeEdits,
    authoredProducts,
    editTarget,
    productsOf,
    sharedBy,
    statedProducts,
    unitsAdded,
    unitsStated,
    validateRecorded,
    withProducts,
    withStatedUnits,
    writtenHere,
 )
import Database.Block (Row (..), mapRow, productKey, resolveRow, rowActivity, rowActivityId, rowsOf, writtenOf, writtenRow)
import Database.KeptProcess (KeptLine (..), KeptProcess (..))
import Database.Line (ProcessTexts (..), Quantity (..))
import Database.Rebuild (
    AdoptedFlows (..),
    Moved (..),
    RecipesWritten (..),
    Transfer (..),
    applyRecipes,
    applyTransfer,
    changeProducts,
    deleteActivitiesWith,
    insertActivities,
    keptIn,
    processKey,
    rebuildFromActivities,
    replaceActivities,
    resolveProcess,
    takenIn,
 )
import Database.RecipeFile (FileName, FlowRow (..), SupplierHome (..), Taken (..), byRecipe, byVariant, refiledBook)
import Parametric (editedParameters)
import Progress (ProgressLevel (..), reportProgress)
import SubstanceRegistry (CASNumber, Cas (..), casText, readCas, statedCas, validCas)
import Types (Activity (..), AllocationProperty (..), BioDirection (..), BiosphereFlow (..), Compartment (..), Database (..), Exchange (..), ExchangeLocation, FlowKind (..), Medium (..), NamedSubcompartment (..), Parameter (..), ParameterDefinition (..), ProcessId, ProcessRef (..), Recipes (..), TechnosphereFlow (..), Unit (..), WasteFlow (..), blockKeyText, dbActivityCount, exchangeFlowIds, flowCasIn, flowKindCAS, flowKindCompartment, flowKindId, flowKindName, flowKindSynonyms, flowKindUnitId, flowSubcompartment, getActivity, locationCode, mediumText, packExchanges, parseBlockKey, parseProcessRef, processRefText, propertyName, readExchangeLocation, readSubcompartment, sameSubcompartment, setFlowCas)
import qualified Types
import UnitConversion (UnitConfig)

-- ---------------------------------------------------------------------------
-- What a journal records
-- ---------------------------------------------------------------------------

-- | One line of a database's journal.
type JournalEvent = Entry Change

{- | A change as its author made it: what it did, and what they said of it. What
they said is for whoever reads the database's history; a replay never looks at
it.
-}
data Change = Change
    { changeStated :: Stated
    , changeOp :: JournalOp
    }
    deriving (Eq, Show)

-- | What the author of a change says of it: why, and where its figures come from.
data Stated = Stated
    { statedNote :: Maybe Note
    , statedSource :: Maybe Source
    }
    deriving (Eq, Show)

nothingStated :: Stated
nothingStated = Stated Nothing Nothing

-- | What a request says of a change, as it arrives.
statedFrom :: Maybe Text -> Maybe Source -> Stated
statedFrom note = Stated (note >>= noteFrom)

{- | Why a change was made, in its author's words. Never empty: a reason made
of blanks says nothing, and is no reason at all.
-}
newtype Note = Note Text
    deriving (Eq, Show)

noteFrom :: Text -> Maybe Note
noteFrom raw = case T.strip raw of
    "" -> Nothing
    note -> Just (Note note)

noteText :: Note -> Text
noteText (Note note) = note

{- | What a line held before a change, for the history: unknown on a line an
older engine wrote, which did not keep it.
-}
data Prior a = PriorUnknown | Prior a
    deriving (Eq, Show)

{- | One edit of an inventory, with the number of exchanges it matched at the
time, and their amounts before it.
-}
data EditLine = EditLine
    { elEdit :: ExchangeEdit
    , elMatched :: Int
    , elBefore :: Prior [Double]
    }
    deriving (Eq, Show)

-- | A database parameter set ('Just') or removed, and what it was before.
data ParameterLine = ParameterLine
    { plName :: Text
    , plParameter :: Maybe Parameter
    , plBefore :: Prior (Maybe Parameter)
    }
    deriving (Eq, Show)

-- | One flow of the database corrected.
data FlowLine
    = {- | The CAS number the flow was given, and what the database said of it
      before.
      -}
      CasLine !UUID.UUID !CASNumber !Cas
    | {- | The flow's exchanges handed to the flow the database files at that
      subcompartment, the one named second, and how many exchanges there were.
      The flow is not edited in place: a SimaPro flow's identity is its name and
      its compartment, so one moved in place would keep the identity of the
      subcompartment it left, and two flows would then describe the same
      substance at the same subcompartment.
      -}
      SubcompartmentLine !Refiling
    deriving (Eq, Show)

-- | A flow's exchanges handed to the flow the database files at a subcompartment.
data Refiling = Refiling
    { rfFlow :: !UUID.UUID
    , rfSubcompartment :: !NamedSubcompartment
    , rfInto :: !UUID.UUID
    -- ^ The flow filed there, which takes the exchanges
    , rfMoved :: !Int
    -- ^ How many exchanges were handed over
    }
    deriving (Eq, Show)

-- | The flow a line corrects.
flowLineFlow :: FlowLine -> UUID.UUID
flowLineFlow = \case
    CasLine flow _ _ -> flow
    SubcompartmentLine refiling -> rfFlow refiling

-- | A process whose exchanges were handed over: its row rewritten, and the flow of each exchange handed over.
data HandedOver = HandedOver
    { hoRow :: !Row
    , hoFlows :: ![UUID.UUID]
    }

{- | Every biosphere exchange of the given flows handed to the flow each is
mapped to, in each process that has one: the process rewritten, and the flow of
every exchange handed over. One row per process, whatever number of flows it
exchanges, because a rewrite of the same process written twice keeps only the
last ('replaceActivities'). An exchange of a whole process counts once, not once
per product.
-}
handedOver :: Database -> M.Map UUID.UUID UUID.UUID -> [HandedOver]
handedOver db targets =
    [ HandedOver (mapRow (const act{activityLines = packExchanges (map fst lines')}) row) [flow | (_, Just flow) <- lines']
    | row <- rowsOf (writtenOf db)
    , let act = rowActivity row
    , -- the packed flow ids first: unpacking every line of every process is the costly part
    any (`M.member` targets) (exchangeFlowIds act)
    , let lines' = map handOver (Types.exchanges act)
    , any (isJust . snd) lines'
    ]
  where
    handOver :: Exchange -> (Exchange, Maybe UUID.UUID)
    handOver = \case
        ex@BiosphereExchange{bioFlowId = flow}
            | Just target <- M.lookup flow targets -> (ex{bioFlowId = target}, Just flow)
            | otherwise -> (ex, Nothing)
        ex@TechnosphereExchange{} -> (ex, Nothing)
        ex@WasteExchange{} -> (ex, Nothing)

-- | The resources a journal filed, each with the subcompartment it was filed at, oldest first.
filings :: [JournalEvent] -> [Refiling]
filings events = [refiling | Entry{jeOp = Change{changeOp = FlowsEdited flowLines}} <- events, SubcompartmentLine refiling <- flowLines]

-- | The files of recipes that each write of a history left, in order.
recipeFilesWritten :: [JournalEvent] -> [M.Map FileName Text]
recipeFilesWritten = mapMaybe (fmap (M.mapMaybe id . rwFiles) . written . changeOp . jeOp)
  where
    written :: JournalOp -> Maybe RecipesWritten
    written = \case
        RecipesChanged said -> Just said
        RecipesTransferred transfer -> Just (tnWritten transfer)
        Created _ -> Nothing
        Replaced _ _ -> Nothing
        Deleted _ -> Nothing
        Edited _ _ -> Nothing
        ParametersEdited _ -> Nothing
        FlowsEdited _ -> Nothing
        ProductsSet _ -> Nothing

{- | The flow that takes the exchanges of a resource filed at a subcompartment:
the one its database files there under the same name, whatever its case, in
the same medium and unit. Only a resource that states no subcompartment is
filed. The live edit and its replay both ask this, so they cannot disagree on
where the exchanges go.
-}
filingTarget :: Database -> BiosphereFlow -> NamedSubcompartment -> Either Text BiosphereFlow
filingTarget db flow place
    | Just filed <- flowSubcompartment flow = Left (quoted (bfName flow) <> " is filed " <> quoted (subcompartmentText filed) <> ": " <> onlyUnfiled)
    | not (isResource flow) = Left (quoted (bfName flow) <> " is not a resource: " <> onlyUnfiled)
    | otherwise = case filter (filedAt place) kin of
        [target] -> Right target
        [] -> Left ("This database files no " <> quoted (bfName flow) <> " " <> quoted (subcompartmentText place) <> " in this medium and unit" <> elsewhere)
        several ->
            Left
                ( "This database files "
                    <> T.pack (show (length several))
                    <> " flows "
                    <> quoted (bfName flow)
                    <> " "
                    <> quoted (subcompartmentText place)
                    <> " in this medium and unit ("
                    <> T.intercalate ", " (map (UUID.toText . bfId) several)
                    <> "), so which one takes the exchanges is not said."
                )
  where
    -- the resources of the same name, whatever their unit
    namesakes :: [BiosphereFlow]
    namesakes = [other | other <- M.elems (dbBioFlows db), bfId other /= bfId flow, T.toCaseFold (bfName other) == T.toCaseFold (bfName flow), isResource other]
    kin :: [BiosphereFlow]
    kin = filter ((== bfUnitId flow) . bfUnitId) namesakes
    elsewhere :: Text
    elsewhere = case (placesOf kin, placesOf namesakes) of
        (places@(_ : _), _) -> "; it files it " <> T.intercalate ", " (map quoted places) <> "."
        ([], places@(_ : _)) -> "; it files it " <> T.intercalate ", " (map quoted places) <> " only in another unit, whose flow cannot take these exchanges."
        ([], []) -> ", nor anywhere else: there is no flow to hand its exchanges to."
    placesOf :: [BiosphereFlow] -> [Text]
    placesOf flows = S.toAscList (S.fromList [subcompartmentText sub | Just sub <- map flowSubcompartment flows])
    filedAt :: NamedSubcompartment -> BiosphereFlow -> Bool
    filedAt sub = maybe False (sameSubcompartment sub) . flowSubcompartment
    isResource :: BiosphereFlow -> Bool
    isResource f = (compartmentName <$> bfCompartment f) == Just NaturalResource
    onlyUnfiled :: Text
    onlyUnfiled = "only a resource that states no subcompartment is filed at one."
    quoted :: Text -> Text
    quoted t = "\"" <> t <> "\""

-- | An activity added, and the process ids it minted, one for each of its products in the order stated.
data CreatedProcess = CreatedProcess
    { cdActivity :: !AuthoredActivity
    , cdWritten :: !(NonEmpty Text)
    }
    deriving (Eq, Show)

-- | A process given other products, or another way to share it.
data ProductsChange = ProductsChange
    { pcProcess :: !Text
    -- ^ The identifier of its activity alone, which it keeps whatever it makes.
    , pcProducts :: !AuthoredProducts
    , pcWritten :: !(NonEmpty Text)
    -- ^ The process id of each product, in the order stated.
    , pcBefore :: !AuthoredProducts
    -- ^ What it made before, for the history.
    }
    deriving (Eq, Show)

-- | The line recording that a process was given these products.
productsSet :: Row -> NewProducts -> JournalOp
productsSet row new =
    ProductsSet
        ProductsChange
            { pcProcess = UUID.toText (rowActivityId row)
            , pcProducts = npStated new
            , pcWritten = processRefText <$> npWritten new
            , pcBefore = npBefore new
            }

{- | The ways a database changes. Each carries what the edit produced, so a
replay can check that it still produces it: an identity for the operations
that mint one, and the number of lines each selector matched for the one that
edits an inventory in place.
-}
data JournalOp
    = -- | Activities added.
      Created [CreatedProcess]
    | {- | The process rewritten, and the description written over it. The
      target is the identity the new description has to keep.
      -}
      Replaced Text AuthoredActivity
    | -- | The process ids removed.
      Deleted [Text]
    | -- | The process whose inventory was edited, and the edits made to it.
      Edited Text [EditLine]
    | -- | The database's parameters set or removed.
      ParametersEdited [ParameterLine]
    | -- | Flows corrected, whatever process exchanges them.
      FlowsEdited [FlowLine]
    | -- | The products of a process given anew.
      ProductsSet !ProductsChange
    | -- | The files of the process model written, with the processes that this makes or removes.
      RecipesChanged !RecipesWritten
    | {- | The same, when processes change sides with the write. It is never
      merged with another write: a process taken out of the model holds what the
      model gave at that moment.
      -}
      RecipesTransferred !Transfer
    deriving (Eq, Show)

-- | A write of the model as the journal records it: it has one spelling when no process changes sides.
recipesOp :: Transfer -> JournalOp
recipesOp transfer
    | M.null (tnMoved transfer) = RecipesChanged (tnWritten transfer)
    | otherwise = RecipesTransferred transfer

-- ---------------------------------------------------------------------------
-- The file
-- ---------------------------------------------------------------------------

{- | Record an edit. Appends one line and closes the file before returning, so
an edit is on disk by the time its caller answers.
-}
appendEvent :: FilePath -> Origin -> Change -> IO (Either Text ())
appendEvent = appendEntry

-- | Record changes made as one, one line each, in a single write.
appendEvents :: FilePath -> Origin -> NonEmpty Change -> IO (Either Text ())
appendEvents = appendEntries

-- | Read a database's journal. A database with no journal has made no edits.
readJournal :: FilePath -> IO (Either Text [JournalEvent])
readJournal = readEntries

-- ---------------------------------------------------------------------------
-- Keeping a cache honest about the journal
-- ---------------------------------------------------------------------------

{- | What the journal currently says, in one line: its length and a hash of
its bytes. Empty when it records no change, whether the file is there or not:
a database imported never edited has an empty one.

The matrix cache holds the database /after/ its edits, which is what keeps a
load from replaying them every time. That is only safe if the cache can say
which journal it was built from: a crash between appending a line and saving
the cache would otherwise leave a cache that silently predates an edit its
author was told had happened. The stamp is written last, so a cache without a
matching one is treated as stale and the sources are read again.
-}
journalStamp :: FilePath -> IO Text
journalStamp home = do
    edited <- journalHasEntries home
    if not edited
        then pure ""
        else do
            bytes <- BS.readFile (journalPath home)
            pure $ T.pack (show (BS.length bytes)) <> ":" <> T.pack (show (fnv1a bytes))

{- | Whether a database's journal records any change. An empty file is none:
it is what dropping a torn last line leaves of a journal that had one line.
-}
journalHasEntries :: FilePath -> IO Bool
journalHasEntries home = do
    let path = journalPath home
    exists <- doesFileExist path
    if exists then (> 0) <$> getFileSize path else pure False

-- | The stamp the cache was last saved with, empty when there is none or when it cannot be read, which is said.
readAppliedStamp :: FilePath -> IO Text
readAppliedStamp home = do
    let path = appliedPath home
    exists <- doesFileExist path
    if not exists
        then pure ""
        else try (TIO.readFile path) >>= either unread (pure . T.strip)
  where
    unread :: SomeException -> IO Text
    unread err =
        "" <$ reportProgress Warning ("Could not read which edits the cache of " <> home <> " holds (" <> show err <> "); the sources are read again.")

-- | Record that the cache now holds everything this journal describes.
writeAppliedStamp :: FilePath -> Text -> IO ()
writeAppliedStamp home stamp = do
    written <- try (TIO.writeFile (appliedPath home) stamp)
    case written of
        Right () -> pure ()
        Left (err :: SomeException) ->
            -- Losing the stamp costs a re-read of the sources at the next
            -- load, never an edit, so it is a warning and not a failure.
            reportProgress Warning $
                "Could not record which edits the cache of "
                    <> home
                    <> " holds ("
                    <> show err
                    <> "); the next load will read the sources again."

appliedPath :: FilePath -> FilePath
appliedPath home = home </> "journal.applied"

{- | FNV-1a, for telling one journal from another. Not a security property:
what it has to catch is a file that grew, shrank or was edited by hand since
the cache was written.
-}
fnv1a :: BS.ByteString -> Word64
fnv1a = BS.foldl' step 14695981039346656037
  where
    step hash byte = (hash `xor` fromIntegral (fromEnum byte)) * 1099511628211

-- ---------------------------------------------------------------------------
-- Applying it
-- ---------------------------------------------------------------------------

{- | Replay a journal over the database it belongs to, each line seeing the
result of the ones before it ('applyOps').

The context carries the database to start from ('acDb'), the dependencies
suppliers are resolved against, and the units amounts are judged in – the same
context authoring uses, because a replay validates exactly what authoring
validated. That is deliberate: a supplier that has since vanished from a
dependency fails here rather than landing as a dangling link.

Any failure refuses the whole database, naming the line (or the run of
edits applied together) and the reason. A
half-applied journal would be a database that silently disagrees with its own
record.

Warnings raised during validation are dropped: they were reported to the
author when the edit was made, and repeating them at every load says nothing
new.
-}
replayJournal :: AuthorContext -> [JournalEvent] -> Either Text Database
replayJournal ctx events = case NE.nonEmpty (zip [1 :: Int ..] (map (changeOp . jeOp) events)) of
    Nothing -> Right (acDb ctx)
    Just numbered -> first situate (applyNumbered ctx numbered)
  where
    situate :: Failure -> Text
    situate (Failure ops msg) =
        "journal " <> numbers (fst <$> ops) <> " (" <> opName (snd (NE.head ops)) <> "): " <> msg
    numbers :: NonEmpty Int -> Text
    numbers (i :| []) = "event " <> T.pack (show i)
    numbers is = "events " <> T.pack (show (NE.head is)) <> " to " <> T.pack (show (NE.last is))

-- | Apply one change to the database in the context.
applyOp :: AuthorContext -> JournalOp -> Either Text Database
applyOp ctx = applyOps ctx . pure

{- | Apply changes in order, each seeing the result of the ones before it.

A run of edits of distinct activities is written by one rebuild rather than
one each: a rebuild costs the same for one activity as for all of them, and
is most of what an edit costs on a large database. That is exact because an
edit adds and removes no activity, so every edit of the run resolves its
target, its siblings and its suppliers against the same database whether the
others have been applied yet or not, and they write disjoint rows.
-}
applyOps :: AuthorContext -> NonEmpty JournalOp -> Either Text Database
applyOps ctx = first failureReason . applyNumbered ctx . NE.zip (1 :| [2 ..])

-- | The changes a failure came from, with their position, and why.
data Failure = Failure (NonEmpty (Int, JournalOp)) Text

failureReason :: Failure -> Text
failureReason (Failure _ msg) = msg

applyNumbered :: AuthorContext -> NonEmpty (Int, JournalOp) -> Either Failure Database
applyNumbered ctx = foldM applyRun (acDb ctx) . runs . NE.toList
  where
    {- The unit rows a run states land before it is resolved, so the database
    it writes holds every row its lines name, whatever resolution mints. -}
    applyRun :: Database -> Run -> Either Failure Database
    applyRun db = \case
        Alone numbered -> first (Failure (pure numbered)) (applyOne (withStatedUnits (unitsOf (snd numbered)) ctx{acDb = db}) (snd numbered))
        Edits edits -> do
            let withUnits = acDb (withStatedUnits (concatMap (unitsAdded . map elEdit . eLines) edits) ctx{acDb = db})
            inserts <- traverse (insertsOf withUnits) edits
            first (Failure (fmap eNumbered edits)) (replaceActivities (acUnitConfig ctx) (concat inserts) withUnits)
        Writes writes ->
            first (Failure (fmap (second RecipesChanged) writes)) (applyRecipes ctx{acDb = db} (sconcat (fmap snd writes)))
    unitsOf :: JournalOp -> [Text]
    unitsOf = \case
        Created created -> concatMap (unitsStated . cdActivity) created
        Replaced _ activity -> unitsStated activity
        Edited _ editLines -> unitsAdded (map elEdit editLines)
        Deleted _ -> []
        ParametersEdited _ -> []
        FlowsEdited _ -> []
        ProductsSet change -> map apUnit (NE.toList (productsOf (pcProducts change)))
        RecipesChanged _ -> []
        RecipesTransferred _ -> []
    insertsOf :: Database -> NumberedEdit -> Either Failure [ResolvedInsert]
    insertsOf db edit =
        first (Failure (pure (eNumbered edit))) (editedInserts ctx{acDb = db} (eTarget edit) (eLines edit))

-- | An edit as a run holds it: the change it came from, and what it edits.
data NumberedEdit = NumberedEdit
    { eNumbered :: (Int, JournalOp)
    , eTarget :: Text
    , eLines :: [EditLine]
    }

{- | How a sequence of changes is applied: a run of edits, or of writes of the
process model, that share one rebuild, or any other change on its own.
-}
data Run
    = Alone (Int, JournalOp)
    | Edits (NonEmpty NumberedEdit)
    | Writes (NonEmpty (Int, RecipesWritten))

{- | Cut changes into runs. A run of edits stops before an edit of an activity
it already holds, siblings included: that edit has to see the run's result.
A target that is neither a process pair nor a bare activity identifier is a run
of its own, since its activity cannot be told from the text alone.

Consecutive writes of the process model are one whatever they hold. A database
made in Volca is replayed whole at every load, and a model is written many
times over while it is being worked on: only its last state is computed.
-}
runs :: [(Int, JournalOp)] -> [Run]
runs = \case
    [] -> []
    (position, RecipesChanged written) : rest ->
        let (more, rest') = spanWrites rest
         in Writes ((position, written) :| more) : runs rest'
    numbered : rest -> case asEdit numbered of
        Nothing -> Alone numbered : runs rest
        Just edit -> case editedActivity edit of
            Nothing -> Edits (pure edit) : runs rest
            Just activity ->
                let (run, rest') = spanDistinct (S.singleton activity) rest
                 in Edits (edit :| run) : runs rest'
  where
    spanDistinct :: S.Set UUID.UUID -> [(Int, JournalOp)] -> ([NumberedEdit], [(Int, JournalOp)])
    spanDistinct seen = \case
        numbered : rest
            | Just edit <- asEdit numbered
            , Just activity <- editedActivity edit
            , not (S.member activity seen) ->
                first (edit :) (spanDistinct (S.insert activity seen) rest)
        rest -> ([], rest)
    spanWrites :: [(Int, JournalOp)] -> ([(Int, RecipesWritten)], [(Int, JournalOp)])
    spanWrites = \case
        (position, RecipesChanged written) : rest -> first ((position, written) :) (spanWrites rest)
        rest -> ([], rest)
    asEdit :: (Int, JournalOp) -> Maybe NumberedEdit
    asEdit numbered = case snd numbered of
        Edited target editLines -> Just (NumberedEdit numbered target editLines)
        Created _ -> Nothing
        Replaced _ _ -> Nothing
        Deleted _ -> Nothing
        ParametersEdited _ -> Nothing
        FlowsEdited _ -> Nothing
        ProductsSet _ -> Nothing
        RecipesChanged _ -> Nothing
        RecipesTransferred _ -> Nothing
    editedActivity :: NumberedEdit -> Maybe UUID.UUID
    editedActivity edit = (prActivity <$> parseProcessRef (eTarget edit)) <|> UUID.fromText (eTarget edit)

applyOne :: AuthorContext -> JournalOp -> Either Text Database
applyOne ctx = \case
    Created created -> do
        minted <- resolve [WithIdentity (cdActivity process) (traverse parseProcessRef (cdWritten process)) | process <- created]
        let written = map cdWritten created
            mints = map keysOf minted
        if mints == written
            then insertActivities (acUnitConfig ctx) (map miInsert minted) (acDb ctx)
            else Left (drift (concatMap NE.toList written) (concatMap NE.toList mints))
    Replaced target activity -> do
        minted <- resolve [WithIdentity activity (pure <$> parseProcessRef target)]
        case concatMap (NE.toList . keysOf) minted of
            [key]
                | key == target -> do
                    pid <- resolveProcess (acDb ctx) target
                    let restate = applyEntries (aaEntries activity) . maybe id keepEntries (getActivity (acDb ctx) pid)
                    replaceActivities (acUnitConfig ctx) [insert{riRow = mapRow restate (riRow insert)} | insert <- map miInsert minted] (acDb ctx)
            others -> Left (drift [target] others)
    Deleted targets -> do
        pids <- traverse (resolveProcess (acDb ctx)) targets
        remaining <- deleteActivitiesWith (acUnitConfig ctx) pids (acDb ctx)
        -- A selection matching every process read from files or divided from
        -- a parent is far more often a filter too wide, or a parent that
        -- shrank, than a wish to empty the database. A database made only of
        -- processes written here, as one created empty is, started with none,
        -- and deleting its last one brings it back there.
        if dbActivityCount remaining == 0 && not (all (uncurry writtenHere) (processes (acDb ctx)))
            then Left "Refusing to delete: the result would have no processes"
            else Right remaining
    Edited target editLines -> do
        inserts <- editedInserts ctx target editLines
        replaceActivities (acUnitConfig ctx) inserts (acDb ctx)
    ParametersEdited parameterLines -> do
        (parameters, moved) <- first (T.intercalate "; ") (editedParameters (acDb ctx) [(plName line, plParameter line) | line <- parameterLines])
        let withParameters = (acDb ctx){dbParameters = parameters}
        restatedRows <- traverse (restatedRow withParameters) (M.toList moved)
        replaceActivities (acUnitConfig ctx) restatedRows withParameters
    FlowsEdited flowLines -> case filter (null . flowCasIn (acDb ctx)) (map flowLineFlow flowLines) of
        [] -> do
            numbered <- foldM (\db (flow, cas) -> withFlowRows flow (\row -> row{flCas = casText cas}) (setFlowCas flow (CasValid cas) db)) (acDb ctx) [(flow, cas) | CasLine flow cas _ <- flowLines]
            refiled (acUnitConfig ctx) numbered [refiling | SubcompartmentLine refiling <- flowLines]
        gone -> Left ("no flow of this database is " <> T.intercalate ", " (map UUID.toText gone) <> " any more")
    ProductsSet change -> do
        named <- rowNamed (acDb ctx) (pcProcess change)
        new <- first (T.intercalate "; ") (withProducts ctx (traverse parseProcessRef (pcWritten change)) named (pcProducts change))
        let minted = processRefText <$> npWritten new
        if minted == pcWritten change
            then changeProducts (acUnitConfig ctx) (npInsert new) (acDb ctx)
            else Left (drift (NE.toList (pcWritten change)) (NE.toList minted))
    RecipesChanged written -> applyRecipes ctx written
    RecipesTransferred transfer -> applyTransfer ctx transfer
  where
    keysOf :: Minted -> NonEmpty Text
    keysOf = fmap processRefText . miProducts
    processes :: Database -> [(ProcessRef, Activity)]
    processes db = zip (map (uncurry ProcessRef) (V.toList (dbProcessIdTable db))) (V.toList (dbActivities db))
    restatedRow db (pid, act) = do
        key <- processKey db pid
        pure ResolvedInsert{riRow = ProcessRow key act, riNewTechFlows = [], riNewWasteFlows = [], riNewBioFlows = []}
    resolve = bimap (T.intercalate "; ") fst . validateRecorded ctx

{- | The database with the exchanges of each flow handed to the flow its line
names, every line checked first: each flow named once, the receiving one still
the one 'filingTarget' gives, and as many exchanges handed over as when the
change was made. The files of a model name the receiving flow from then on, so
the processes it computes draw that one, whether a written one does or not.
-}
refiled :: UnitConfig -> Database -> [Refiling] -> Either Text Database
refiled _ db [] = Right db
refiled unitConfig db moves = do
    case repeated (map rfFlow moves) of
        [] -> pure ()
        twice -> Left ("the flows " <> T.intercalate ", " (map UUID.toText twice) <> " are filed more than once in one change")
    received <- traverse stillHolds moves
    let rows = handedOver db (M.fromList [(rfFlow move, rfInto move) | move <- moves])
        counted = M.fromListWith (+) [(flow, 1 :: Int) | row <- rows, flow <- hoFlows row]
    case [rfFlow move | move <- moves, M.findWithDefault 0 (rfFlow move) counted /= rfMoved move] of
        [] -> pure ()
        drifted -> Left ("the processes exchanging " <> T.intercalate ", " (map UUID.toText drifted) <> " are not the ones they were")
    corrected <- foldM (\held (move, into) -> withFlowRows (rfFlow move) (describedAs into) held) db (zip moves received)
    if null rows
        then rebuildFromActivities unitConfig corrected (writtenOf corrected)
        else replaceActivities unitConfig (map insertOf rows) corrected
  where
    stillHolds :: Refiling -> Either Text BiosphereFlow
    stillHolds (Refiling flow place target _) = first (("the filing of " <> UUID.toText flow <> " " <> subcompartmentText place <> " no longer holds: ") <>) $ do
        from <- maybe (Left "the database has no such resource any more") Right (M.lookup flow (dbBioFlows db))
        to <- filingTarget db from place
        if bfId to == target then Right to else Left ("its exchanges would go to " <> UUID.toText (bfId to) <> ", not to " <> UUID.toText target)
    insertOf :: HandedOver -> ResolvedInsert
    insertOf handed = ResolvedInsert{riRow = hoRow handed, riNewTechFlows = [], riNewWasteFlows = [], riNewBioFlows = []}

-- | The database whose model says this of the flow, in each row of its files that names it.
withFlowRows :: UUID.UUID -> (FlowRow -> FlowRow) -> Database -> Either Text Database
withFlowRows flow said db = (\book -> db{dbRecipes = (dbRecipes db){rsBook = book}}) <$> refiledBook flow said (rsBook (dbRecipes db))

-- | A row of @flows.csv@ once it names this flow, counted in the same unit and held by the database already.
describedAs :: BiosphereFlow -> FlowRow -> FlowRow
describedAs flow row =
    row
        { flName = bfName flow
        , flCompartment = foldMap (mediumText . compartmentName) (bfCompartment flow)
        , flSubcompartment = fold (compartmentSub =<< bfCompartment flow)
        , flCas = foldMap casText (validCas (bfCAS flow))
        , flId = Just (bfId flow)
        , flNew = Nothing
        }

-- | The process a change names, as it was written.
rowNamed :: Database -> Text -> Either Text Row
rowNamed db target = maybe (Left ("Unknown process id: " <> target)) writtenRow (resolveRow db target)

{- | The rows an edit writes: the edited activity, and its siblings when the
edit changes what belongs to the activity rather than to one product.

An edit is replayed through the very function that made it, so there is one
implementation of what an edit means, not a live one and a reconstructed one
that could disagree.
-}
editedInserts :: AuthorContext -> Text -> [EditLine] -> Either Text [ResolvedInsert]
editedInserts ctx target editLines = do
    let edits = [(elEdit line, elMatched line) | line <- editLines]
    named <- rowNamed (acDb ctx) target
    row <- editTarget (acDb ctx) named (map fst edits)
    edited <- first (T.intercalate "; ") (applyExchangeEdits ctx (map fst edits) (rowActivity row))
    let shared = filter ofTheActivity (map fst edits)
    siblings <- if null shared then pure [] else traverse (alongside shared) (siblingsOf row)
    if eaMatched edited == map snd edits
        then
            Right
                ( ResolvedInsert
                    { riRow = mapRow (const (eaActivity edited)) row
                    , riNewTechFlows = eaNewTechFlows edited
                    , riNewWasteFlows = eaNewWasteFlows edited
                    , riNewBioFlows = eaNewBioFlows edited
                    }
                    : siblings
                )
        else Left (matchDrift (map snd edits) (eaMatched edited))
  where
    -- The texts and parameters belong to the activity, not to one of its
    -- products: a block read with two products is two rows under one activity
    -- UUID, and renaming one alone would leave the same activity under two names.
    ofTheActivity = \case
        SetText _ -> True
        SetParameter _ _ -> True
        RemoveParameter _ -> True
        RemoveExchange _ -> False
        SetAmount{} -> False
        AddExchange _ _ -> False
        SetFormula _ _ -> False
        SetSupplier _ _ -> False
        SetComment _ _ -> False
        SetProperty{} -> False
    -- The products of a whole process follow it by the rebuild alone.
    siblingsOf :: Row -> [ProcessId]
    siblingsOf = \case
        WholeRow _ _ -> []
        ProcessRow key _ ->
            [ other
            | other <- maybe [] NE.toList (M.lookup (prActivity key) (dbActivityUUIDIndex (acDb ctx)))
            , Just other /= M.lookup (productKey key) (dbProcessIdLookup (acDb ctx))
            ]
    alongside shared other = do
        key <- processKey (acDb ctx) other
        act <- maybe (Left ("ProcessId out of range: " <> T.pack (show other))) Right (getActivity (acDb ctx) other)
        edited <- first (T.intercalate "; ") (applyExchangeEdits ctx shared act)
        pure ResolvedInsert{riRow = ProcessRow key (eaActivity edited), riNewTechFlows = [], riNewWasteFlows = [], riNewBioFlows = []}

{- | The one failure a journal exists to make impossible to miss: the same
description no longer minting the identity it was recorded under. Everything
that points at a process id – a script, a saved score, another database's
links – would follow the old one.
-}
drift :: [Text] -> [Text] -> Text
drift recorded minted =
    "recorded as "
        <> render recorded
        <> " but the same description now mints "
        <> render minted
        <> ". Identity comes from the name, location, product and unit, so this\
           \ journal cannot be replayed by an engine that mints differently."
  where
    render [] = "nothing"
    render keys = T.intercalate ", " keys

{- | The other way a database can move underneath its journal: an edit whose
selectors no longer name the same lines. Applying it anyway would change a
different number of exchanges than the author saw, quietly, so it stops.
-}
matchDrift :: [Int] -> [Int] -> Text
matchDrift recorded matched =
    "recorded as matching "
        <> render recorded
        <> " exchanges but the same selectors now match "
        <> render matched
        <> ". The inventory has changed since the edit was made, so replaying it\
           \ would not be the edit that was made."
  where
    render [] = "nothing"
    render counts = T.intercalate ", " (map (T.pack . show) counts)

opName :: JournalOp -> Text
opName = \case
    Created _ -> "create"
    Replaced _ _ -> "replace"
    Deleted _ -> "delete"
    Edited _ _ -> "edit"
    ParametersEdited _ -> "parameters"
    FlowsEdited _ -> "flows"
    ProductsSet _ -> "setProducts"
    RecipesChanged _ -> "recipes"
    RecipesTransferred _ -> "transfer"

-- ---------------------------------------------------------------------------
-- Codec
--
-- Hand-written, and the journal's own: the wire types describing the same
-- edits ("API.Types") are free to change shape with the API, while what is
-- already on disk has to keep reading. The version on each line is what makes
-- that separation enforceable.
-- ---------------------------------------------------------------------------

{- | The version this engine writes for a database's journal, and the only one
it reads. The reason, the source and the earlier values came later as keys a
line may lack, so a line written before them still reads, as one that kept none.
-}
instance JournalVocabulary Change where
    vocabularyVersion _ = 1
    opFields (Change (Stated note source) op) =
        maybe [] (\said -> ["note" .= noteText said]) note
            <> maybe [] (\cited -> ["source" .= cited]) source
            <> databaseOpFields op
    parseOp o = do
        note <- (>>= noteFrom) <$> o .:? "note"
        source <- o .:? "source" >>= traverse parseKeptSource
        Change (Stated note source) <$> databaseParseOp o

databaseOpFields :: JournalOp -> [Pair]
databaseOpFields = \case
    Created created ->
        [ "op" .= writeVerb "create" (map cdActivity created)
        , "activities" .= map (activityJSON . cdActivity) created
        , "written" .= map writtenJSON created
        ]
    Replaced target activity ->
        ["op" .= writeVerb "replace" [activity], "target" .= target, "activity" .= activityJSON activity]
    Deleted targets ->
        ["op" .= ("delete" :: Text), "targets" .= targets]
    Edited target editLines ->
        ["op" .= ("edit" :: Text), "target" .= target, "edits" .= map editJSON editLines]
    ParametersEdited parameterLines ->
        ["op" .= ("parameters" :: Text), "edits" .= map parameterLineJSON parameterLines]
    FlowsEdited flowLines ->
        ["op" .= ("flows" :: Text), "edits" .= map flowLineJSON flowLines]
    ProductsSet change ->
        ["op" .= ("setProducts" :: Text), "target" .= pcProcess change, "written" .= pcWritten change, "before" .= object (productsJSON (pcBefore change))]
            <> productsJSON (pcProducts change)
    RecipesChanged written ->
        ("op" .= ("recipes" :: Text)) : writtenPairs written
    RecipesTransferred transfer ->
        ["op" .= ("transfer" :: Text), "taken" .= map processRefText (S.toAscList (takenIn transfer)), "kept" .= [keptJSON ref kept | (ref, kept) <- M.toAscList (keptIn transfer)]]
            <> writtenPairs (tnWritten transfer)
  where
    writtenPairs :: RecipesWritten -> [Pair]
    writtenPairs written =
        ["files" .= rwFiles written, "made" .= byRecipe (M.map (fmap processRefText) (rwMade written))]
            <> adoptedPairs (rwFlows written)

{- | The verb of a write, another one when a process states something about
itself: an engine too old to keep that would drop the unknown field without a
word, and refuses the unknown verb.
-}
writeVerb :: Text -> [AuthoredActivity] -> Text
writeVerb verb activities
    | all (null . aaEntries) activities = verb
    | otherwise = verb <> "Documented"

databaseParseOp :: Object -> Parser JournalOp
databaseParseOp o =
    o .: "op" >>= \case
        verb
            | verb `elem` ["create" :: Text, "createDocumented"] ->
                parseCreated o
            | verb `elem` ["replace", "replaceDocumented"] ->
                Replaced <$> o .: "target" <*> (o .: "activity" >>= parseActivity)
        "delete" ->
            Deleted <$> o .: "targets"
        "edit" ->
            Edited <$> o .: "target" <*> (o .: "edits" >>= traverse parseEdit)
        "parameters" ->
            ParametersEdited <$> (o .: "edits" >>= traverse parseParameterLine)
        "flows" ->
            FlowsEdited <$> (o .: "edits" >>= traverse parseFlowLine)
        "setProducts" ->
            ProductsSet <$> (ProductsChange <$> o .: "target" <*> parseProducts o <*> o .: "written" <*> (o .: "before" >>= withObject "the products before" parseProducts))
        "recipes" ->
            RecipesChanged <$> parseRecipes
        "transfer" -> do
            taken <- o .: "taken" >>= traverse processIn
            kept <- o .: "kept" >>= traverse parseKept
            let moved = M.fromList ([(ref, TakenOver) | ref <- taken] <> map (second KeptOut) kept)
            if M.null moved || M.size moved < length taken + length kept
                then fail "the line moves processes in or out of the process model, and names none, or one twice"
                else RecipesTransferred . (`Transfer` moved) <$> parseRecipes
        other -> fail ("unknown journal operation: " <> T.unpack other)
  where
    parseRecipes :: Parser RecipesWritten
    parseRecipes = RecipesWritten <$> o .: "files" <*> parseAdopted o <*> (o .: "made" >>= fmap byVariant . traverse (traverse (traverse processIn)))

processIn :: Text -> Parser ProcessRef
processIn raw = maybe (fail ("not a process id: " <> T.unpack raw)) pure (parseProcessRef raw)

-- | A process taken out of the model: what it says of itself, and each line with what it was computed to.
keptJSON :: ProcessRef -> KeptProcess -> Value
keptJSON ref kept =
    object $
        ["process" .= processRefText ref, "name" .= ptName texts, "location" .= ptPlace texts, "amount" .= kpAmount kept, "unit" .= UUID.toText (kpUnit kept), "lines" .= map keptLine (kpLines kept)]
            <> ["description" .= ptDescription texts | not (null (ptDescription texts))]
            <> ["states" .= map (object . entryFields "kind") (ptEntries texts) | not (null (ptEntries texts))]
  where
    texts :: ProcessTexts
    texts = kpTexts kept

    keptLine :: KeptLine -> Value
    keptLine = \case
        KeptSupply taken home supplier quantity ->
            object $
                [takenKey taken .= processRefText supplier, "amount" .= quAmount quantity, "unit" .= UUID.toText (quUnit quantity)]
                    <> ["database" .= home | home /= Here]
                    <> commentPair (quComment quantity)
        KeptFlow direction flow amount comment ->
            object (["flow" .= UUID.toText flow, "direction" .= directionText direction, "amount" .= amount] <> commentPair comment)

    commentPair :: Maybe Text -> [Pair]
    commentPair comment = ["comment" .= said | Just said <- [comment]]

takenKey :: Taken -> Key
takenKey = \case
    AsInput -> "input"
    AsWaste -> "waste"

parseKept :: Value -> Parser (ProcessRef, KeptProcess)
parseKept = withObject "a process taken out of the process model" $ \o -> do
    ref <- o .: "process" >>= processIn
    texts <- ProcessTexts <$> o .: "name" <*> o .: "location" <*> o .:? "description" .!= [] <*> (o .:? "states" .!= [] >>= traverse parseStated)
    kept <- KeptProcess texts <$> o .: "amount" <*> (o .: "unit" >>= flowIn) <*> (o .: "lines" >>= traverse (withObject "a line" line))
    pure (ref, kept)
  where
    line :: Object -> Parser KeptLine
    line o
        | KM.member (takenKey AsInput) o = supply AsInput o
        | KM.member (takenKey AsWaste) o = supply AsWaste o
        | otherwise = flow o

    supply :: Taken -> Object -> Parser KeptLine
    supply taken o =
        KeptSupply taken
            <$> o .:? "database" .!= Here
            <*> (o .: takenKey taken >>= processIn)
            <*> (Quantity <$> o .: "amount" <*> (o .: "unit" >>= flowIn) <*> o .:? "comment")

    flow :: Object -> Parser KeptLine
    flow o = KeptFlow <$> (o .: "direction" >>= parseDirection) <*> (o .: "flow" >>= flowIn) <*> o .: "amount" <*> o .:? "comment"

{- | The flows and the units a write of the process model brought in. A list is
left out when it brought none, and so is what a flow does not state.
-}
adoptedPairs :: AdoptedFlows -> [Pair]
adoptedPairs flows =
    someOf "products" (map (object . flowPairs . TechKind) (afTech flows))
        <> someOf "wastes" (map (object . flowPairs . WasteKind) (afWaste flows))
        <> someOf "biosphere" (map (object . flowPairs . BioKind) (afBio flows))
        <> someOf "units" (map unitJSON (afUnits flows))
  where
    someOf :: Key -> [Value] -> [Pair]
    someOf key values = [key .= values | not (null values)]

    -- Not the number of its substance: the engine that reads the flow gives it one.
    flowPairs :: FlowKind -> [Pair]
    flowPairs flow =
        ["id" .= UUID.toText (flowKindId flow), "name" .= flowKindName flow, "unit" .= UUID.toText (flowKindUnitId flow)]
            <> ["synonyms" .= flowKindSynonyms flow | not (M.null (flowKindSynonyms flow))]
            <> ["cas" .= stated | Just stated <- [statedCas (flowKindCAS flow)]]
            <> foldMap compartmentPairs (flowKindCompartment flow)

    unitJSON :: Unit -> Value
    unitJSON unit = object ["id" .= UUID.toText (unitId unit), "name" .= unitName unit, "symbol" .= unitSymbol unit, "comment" .= unitComment unit]

parseAdopted :: Object -> Parser AdoptedFlows
parseAdopted o =
    AdoptedFlows
        <$> eachOf "products" (withObject "product" (flowOf TechnosphereFlow))
        <*> eachOf "wastes" (withObject "waste" (flowOf WasteFlow))
        <*> eachOf "biosphere" (withObject "emission or resource" (\flow -> flowOf BiosphereFlow flow <*> compartmentOf flow))
        <*> eachOf "units" (withObject "unit" unitOf)
  where
    eachOf :: Key -> (Value -> Parser a) -> Parser [a]
    eachOf key parse = o .:? key .!= [] >>= traverse parse

    -- What a flow of any kind says, in the order its record holds it.
    flowOf :: (UUID.UUID -> Text -> UUID.UUID -> M.Map Text (S.Set Text) -> Cas -> Maybe Int -> a) -> Object -> Parser a
    flowOf make flow =
        make
            <$> (flow .: "id" >>= flowIn)
            <*> flow .: "name"
            <*> (flow .: "unit" >>= flowIn)
            <*> flow .:? "synonyms" .!= M.empty
            <*> flow .:? "cas" .!= CasAbsent
            <*> pure Nothing

    compartmentOf :: Object -> Parser (Maybe Compartment)
    compartmentOf flow
        | KM.member "compartment" flow = Just <$> parseCompartment flow
        | otherwise = pure Nothing

    unitOf :: Object -> Parser Unit
    unitOf unit = Unit <$> (unit .: "id" >>= flowIn) <*> unit .: "name" <*> unit .: "symbol" <*> unit .: "comment"

compartmentPairs :: Compartment -> [Pair]
compartmentPairs compartment = ("compartment" .= compartmentName compartment) : ["sub_compartment" .= sub | Just sub <- [compartmentSub compartment]]

parseCompartment :: Object -> Parser Compartment
parseCompartment o = Compartment <$> o .: "compartment" <*> o .:? "sub_compartment"

parseCreated :: Object -> Parser JournalOp
parseCreated o = do
    activities <- o .: "activities" >>= traverse parseActivity
    written <- o .: "written" >>= traverse parseWritten
    if length activities == length written
        then pure (Created (zipWith CreatedProcess activities written))
        else fail ("the line adds processes and gives identifiers in different numbers: " <> show (length activities) <> " and " <> show (length written))

-- | The identifiers of a created process: one on its own when the process states no more than its product.
writtenJSON :: CreatedProcess -> Value
writtenJSON (CreatedProcess activity written) = case (productAlone (aaProducts activity), written) of
    (Just _, key :| []) -> toJSON key
    (Just _, _ :| _ : _) -> toJSON written
    (Nothing, _) -> toJSON written

parseWritten :: Value -> Parser (NonEmpty Text)
parseWritten v = (pure <$> parseJSON v) <|> parseJSON v

{- | One edit, with the number of exchanges it matched when it was made. That
count is what makes the edit checkable on replay: without it, a selector that
has come to name three lines instead of one would apply to all three in
silence.
-}
editJSON :: EditLine -> Value
editJSON (EditLine edit matched before) = object (("matched" .= matched) : priorPair before <> fields edit)
  where
    priorPair = \case
        PriorUnknown -> []
        Prior amounts -> ["before" .= amounts]
    fields = \case
        RemoveExchange selector ->
            ["edit" .= ("remove" :: Text), "select" .= selectorJSON selector]
        SetAmount selector amount from spreadEdit ->
            ["edit" .= ("set" :: Text), "select" .= selectorJSON selector, "amount" .= amount]
                <> ["typed" .= True | from == TypedByPerson]
                <> spreadEditPairs spreadEdit
        AddExchange authored from ->
            ["edit" .= ("add" :: Text), "exchange" .= exchangeJSON authored] <> ["typed" .= True | from == TypedByPerson]
        SetText (ActivityName name) ->
            ["edit" .= ("name" :: Text), "value" .= name]
        SetText (ActivityLocation location) ->
            ["edit" .= ("location" :: Text), "value" .= location]
        SetText (ActivityDescription paragraphs) ->
            ["edit" .= ("description" :: Text), "value" .= paragraphs]
        SetText (ActivityStates entry) ->
            entryFields "edit" entry
        SetFormula selector formula ->
            ["edit" .= ("formula" :: Text), "select" .= selectorJSON selector, "formula" .= formula]
        SetProperty prop flow value ->
            ["edit" .= propertyName prop, "product" .= UUID.toText flow, valueKey prop .= value]
        SetParameter name parameter ->
            ["edit" .= ("parameter" :: Text), "name" .= name, "parameter" .= parameterJSON parameter]
        RemoveParameter name ->
            ["edit" .= ("unparameter" :: Text), "name" .= name]
        SetSupplier selector provider ->
            ["edit" .= ("supplier" :: Text), "select" .= selectorJSON selector, "provider" .= provider]
        SetComment selector comment ->
            ["edit" .= ("comment" :: Text), "select" .= selectorJSON selector, "comment" .= comment]

-- | Absent, a set keeps the distribution: every set journaled before sets could say otherwise did.
spreadEditPairs :: SpreadEdit -> [Pair]
spreadEditPairs = \case
    KeepSpread -> []
    ReplaceSpread stated -> ["spread" .= stated]
    RemoveSpread -> ["spread" .= Null]

parseSpreadEdit :: Object -> Parser SpreadEdit
parseSpreadEdit o
    | KM.member "spread" o = maybe RemoveSpread ReplaceSpread <$> o .: "spread"
    | otherwise = pure KeepSpread

-- | The mark of an amount added or set, as a journal keeps it: absent on every line a person did not type.
typedFrom :: Maybe Bool -> AmountFrom
typedFrom = \case
    Just True -> TypedByPerson
    _ -> FromCall

parseEdit :: Value -> Parser EditLine
parseEdit = withObject "exchange edit" $ \o -> do
    matched <- o .: "matched"
    before <- maybe PriorUnknown Prior <$> o .:? "before"
    let property :: AllocationProperty -> Parser ExchangeEdit
        property prop = SetProperty prop <$> (o .: "product" >>= flowIn) <*> o .: valueKey prop
    edit <-
        o .: "edit" >>= \case
            ("remove" :: Text) -> RemoveExchange <$> (o .: "select" >>= parseSelector)
            "set" -> SetAmount <$> (o .: "select" >>= parseSelector) <*> o .: "amount" <*> (typedFrom <$> o .:? "typed") <*> parseSpreadEdit o
            "add" -> AddExchange <$> (o .: "exchange" >>= parseExchange) <*> (typedFrom <$> o .:? "typed")
            "name" -> SetText . ActivityName <$> o .: "value"
            "location" -> SetText . ActivityLocation <$> o .: "value"
            "description" -> SetText . ActivityDescription <$> o .: "value"
            "formula" -> SetFormula <$> (o .: "select" >>= parseSelector) <*> o .: "formula"
            "price" -> property Price
            "dry mass" -> property DryMass
            "wet mass" -> property WetMass
            "parameter" -> SetParameter <$> o .: "name" <*> (o .: "parameter" >>= parseParameter)
            "unparameter" -> RemoveParameter <$> o .: "name"
            "supplier" -> SetSupplier <$> (o .: "select" >>= parseSelector) <*> o .: "provider"
            "comment" -> SetComment <$> (o .: "select" >>= parseSelector) <*> o .: "comment"
            other -> case parseKind other of
                Just kind -> SetText . ActivityStates <$> parseEntry kind o
                Nothing -> fail ("unknown exchange edit: " <> T.unpack other)
    pure (EditLine edit matched before)

-- | A value a process states about itself, its kind under the key given.
entryFields :: Key -> ActivityEntry -> [Pair]
entryFields key entry = [key .= kindName kind, "name" .= name, "value" .= value]
  where
    EntryText kind name value = entryText entry

parseEntry :: EntryKind -> Object -> Parser ActivityEntry
parseEntry kind o = EntryText kind <$> o .: "name" <*> o .: "value" >>= either (fail . T.unpack) pure . readEntry

{- | A parameter line keeps what the parameter was before under @before@: null
when it did not exist, absent on a line written before it was kept.
-}
parameterLineJSON :: ParameterLine -> Value
parameterLineJSON (ParameterLine name parameter before) =
    object $
        ["name" .= name, "parameter" .= fmap parameterJSON parameter] <> case before of
            PriorUnknown -> []
            Prior earlier -> ["before" .= fmap parameterJSON earlier]

parseParameterLine :: Value -> Parser ParameterLine
parseParameterLine = withObject "parameter edit" $ \e ->
    ParameterLine
        <$> e .: "name"
        <*> (e .:? "parameter" >>= traverse parseParameter)
        <*> case KM.lookup "before" e of
            Nothing -> pure PriorUnknown
            Just Null -> pure (Prior Nothing)
            Just earlier -> Prior . Just <$> parseParameter earlier

flowLineJSON :: FlowLine -> Value
flowLineJSON = \case
    CasLine flow cas before -> object ["flow" .= UUID.toText flow, "cas" .= casText cas, "before" .= before]
    SubcompartmentLine (Refiling flow place target moved) -> object ["flow" .= UUID.toText flow, "subcompartment" .= subcompartmentText place, "into" .= UUID.toText target, "moved" .= moved]

-- | A line says one thing: a CAS number or a subcompartment, never both.
parseFlowLine :: Value -> Parser FlowLine
parseFlowLine = withObject "flow edit" $ \e -> do
    flow <- e .: "flow" >>= flowIn
    case (KM.member "cas" e, KM.member "subcompartment" e) of
        (True, False) -> do
            stated <- e .: "cas"
            cas <- maybe (fail ("not a CAS number: " <> T.unpack stated)) pure (validCas (readCas stated))
            CasLine flow cas <$> e .:? "before" .!= CasAbsent
        (False, True) -> do
            stated <- e .: "subcompartment"
            place <- maybe (fail ("not a subcompartment: " <> T.unpack stated)) pure (readSubcompartment stated)
            fmap SubcompartmentLine (Refiling flow place <$> (e .: "into" >>= flowIn) <*> e .: "moved")
        _ -> fail "a flow edit gives a CAS number or a subcompartment, and only one of them"

{- | A parameter as the journal keeps it: a value or a formula, never both. A
formula's value is not kept: it is computed again from the formula on replay.
-}
parameterJSON :: Parameter -> Value
parameterJSON parameter =
    object
        ( definition (parameterDefinition parameter)
            <> ["unit" .= parameterUnit parameter, "description" .= parameterDescription parameter]
        )
  where
    definition = \case
        InputParameter value uncertainty -> ["value" .= value, "uncertainty" .= uncertainty]
        CalculatedParameter formula _ -> ["formula" .= formula]

parseParameter :: Value -> Parser Parameter
parseParameter = withObject "parameter" $ \o -> do
    definition <-
        o .:? "formula" >>= \case
            Just formula -> pure (CalculatedParameter formula Nothing)
            Nothing -> InputParameter <$> o .: "value" <*> o .:? "uncertainty"
    Parameter definition <$> o .:? "unit" <*> o .: "description"

{- | A selector speaks the same vocabulary a written exchange does
('exchangeJSON'): the same three kinds, providers by process id, flows by
identity. It differs in one way, and only one: a selector's flow is a bare
identifier, because a selector names a line that exists and never introduces
a flow. An input or a waste output naming no provider is named by its flow,
and by its location when the selector states one.
-}
selectorJSON :: ExchangeSelector -> Value
selectorJSON = \case
    SelectInput provider -> object ["kind" .= ("input" :: Text), "provider" .= provider]
    SelectWaste provider -> object ["kind" .= ("waste" :: Text), "provider" .= provider]
    SelectBiosphere flowId -> object ["kind" .= ("biosphere" :: Text), "flow" .= UUID.toText flowId]
    SelectUnlinkedInput flowId location -> object (["kind" .= ("input" :: Text), "flow" .= UUID.toText flowId] <> locationPair location)
    SelectUnlinkedWaste flowId location -> object (["kind" .= ("waste" :: Text), "flow" .= UUID.toText flowId] <> locationPair location)
  where
    locationPair :: Maybe ExchangeLocation -> [Pair]
    locationPair = maybe [] (\stated -> ["location" .= locationCode stated])

-- | The field a property's value is written under, beside its name.
valueKey :: AllocationProperty -> KM.Key
valueKey = \case
    Price -> "price"
    DryMass -> "dryMass"
    WetMass -> "wetMass"

flowIn :: Text -> Parser UUID.UUID
flowIn raw = maybe (fail ("not a flow identifier: " <> T.unpack raw)) pure (UUID.fromText raw)

parseSelector :: Value -> Parser ExchangeSelector
parseSelector = withObject "exchange selector" $ \o ->
    o .: "kind" >>= \case
        ("input" :: Text) -> byProviderOrFlow o SelectInput SelectUnlinkedInput
        "waste" -> byProviderOrFlow o SelectWaste SelectUnlinkedWaste
        "biosphere" -> SelectBiosphere <$> (flowIn =<< o .: "flow")
        other -> fail ("unknown selector kind: " <> T.unpack other)
  where
    byProviderOrFlow :: Object -> (Text -> ExchangeSelector) -> (UUID.UUID -> Maybe ExchangeLocation -> ExchangeSelector) -> Parser ExchangeSelector
    byProviderOrFlow o linked unlinked =
        o .:? "provider" >>= \case
            Just provider -> pure (linked provider)
            Nothing -> unlinked <$> (flowIn =<< o .: "flow") <*> (fmap readExchangeLocation <$> o .:? "location")

activityJSON :: AuthoredActivity -> Value
activityJSON a =
    object $
        [ "name" .= aaName a
        , "location" .= aaLocation a
        , "description" .= aaDescription a
        , "exchanges" .= map lineJSON (aaExchanges a)
        ]
            <> productsJSON (aaProducts a)
            <> ["states" .= map (object . entryFields "kind") (aaEntries a) | not (null (aaEntries a))]

-- | The product of a process that states nothing more, written as it was before a process could state more.
productAlone :: AuthoredProducts -> Maybe AuthoredProduct
productAlone = \case
    OneProduct p@AuthoredProduct{apPrice = Nothing, apWetMass = Nothing, apDryMass = Nothing} -> Just p
    OneProduct _ -> Nothing
    SharedByShares _ -> Nothing
    SharedByProperty _ _ -> Nothing

productsJSON :: AuthoredProducts -> [Pair]
productsJSON products = case productAlone products of
    Just p -> ["product" .= object (measuredPairs p)]
    Nothing ->
        ("products" .= map productJSON (NE.toList (statedProducts products)))
            : ["sharedBy" .= blockKeyText key | Just key <- [sharedBy products]]
  where
    measuredPairs :: AuthoredProduct -> [Pair]
    measuredPairs p = ["name" .= apName p, "amount" .= apAmount p, "unit" .= apUnit p]

    productJSON :: StatedProduct -> Value
    productJSON (StatedProduct p share) =
        object $
            measuredPairs p
                <> [valueKey Price .= object (["amount" .= aqAmount price, "unit" .= aqCurrency price] <> ["per" .= per | Just per <- [aqPer price]]) | Just price <- [apPrice p]]
                <> [valueKey WetMass .= mass | Just mass <- [apWetMass p]]
                <> [valueKey DryMass .= mass | Just mass <- [apDryMass p]]
                <> ["share" .= percent | Just percent <- [share]]

parseProducts :: Object -> Parser AuthoredProducts
parseProducts o = do
    products <- stated >>= traverse parseProduct
    key <- o .:? "sharedBy" >>= traverse (readOr . parseBlockKey)
    readOr (authoredProducts key products)
  where
    stated :: Parser [Value]
    stated
        | not (KM.member "products" o) = pure <$> o .: "product"
        | KM.member "product" o = fail "a process states product or products, not both"
        | otherwise = o .: "products"

    readOr :: Either Text a -> Parser a
    readOr = either (fail . T.unpack) pure

    parseProduct :: Value -> Parser StatedProduct
    parseProduct = withObject "product" $ \p ->
        StatedProduct
            <$> (AuthoredProduct <$> p .: "name" <*> p .: "amount" <*> p .: "unit" <*> (p .:? valueKey Price >>= traverse parsePrice) <*> p .:? valueKey WetMass <*> p .:? valueKey DryMass)
            <*> p .:? "share"

    parsePrice :: Value -> Parser AuthoredPrice
    parsePrice = withObject "price" $ \p -> AuthoredPrice <$> p .: "amount" <*> p .: "unit" <*> p .:? "per"

parseActivity :: Value -> Parser AuthoredActivity
parseActivity = withObject "authored activity" $ \o -> do
    products <- parseProducts o
    name <- o .: "name"
    location <- o .: "location"
    description <- o .: "description"
    exchanges <- o .: "exchanges" >>= traverse parseLine
    entries <- o .:? "states" .!= [] >>= traverse parseStated
    pure
        AuthoredActivity
            { aaName = name
            , aaLocation = location
            , aaDescription = description
            , aaProducts = products
            , aaExchanges = exchanges
            , aaEntries = entries
            }

parseStated :: Value -> Parser ActivityEntry
parseStated = withObject "stated value" $ \o -> do
    word <- o .: "kind"
    kind <- maybe (fail ("unknown kind of stated value: " <> T.unpack word)) pure (parseKind word)
    parseEntry kind o

-- | A stated activity's line: its exchange, marked when the person typed its amount, as an added line is.
lineJSON :: AuthoredLine -> Value
lineJSON line = object (exchangePairs (alExchange line) <> ["typed" .= True | alFrom line == TypedByPerson])

-- | A line without the mark is the call's, so journals written before it read as they always did.
parseLine :: Value -> Parser AuthoredLine
parseLine v = AuthoredLine <$> parseExchange v <*> withObject "exchange" (\o -> typedFrom <$> o .:? "typed") v

exchangeJSON :: AuthoredExchange -> Value
exchangeJSON = object . exchangePairs

exchangePairs :: AuthoredExchange -> [Pair]
exchangePairs = \case
    AuthoredTechInput provider amount unit comment spread ->
        ["kind" .= ("input" :: Text), "provider" .= provider, "amount" .= amount] <> stated unit comment spread
    AuthoredWasteOutput provider amount unit comment spread ->
        ["kind" .= ("waste" :: Text), "provider" .= provider, "amount" .= amount] <> stated unit comment spread
    AuthoredBio flow direction amount unit comment spread ->
        [ "kind" .= ("biosphere" :: Text)
        , "flow" .= flowJSON flow
        , "direction" .= directionText direction
        , "amount" .= amount
        ]
            <> stated unit comment spread
  where
    stated unit comment spread = optional "unit" unit <> optional "comment" comment <> maybe [] (\u -> ["spread" .= u]) spread
    optional key = maybe [] (\value -> [key .= (value :: Text)])

parseExchange :: Value -> Parser AuthoredExchange
parseExchange = withObject "exchange" $ \o ->
    o .: "kind" >>= \case
        ("input" :: Text) ->
            AuthoredTechInput <$> o .: "provider" <*> o .: "amount" <*> o .:? "unit" <*> o .:? "comment" <*> o .:? "spread"
        "waste" ->
            AuthoredWasteOutput <$> o .: "provider" <*> o .: "amount" <*> o .:? "unit" <*> o .:? "comment" <*> o .:? "spread"
        "biosphere" ->
            AuthoredBio
                <$> (o .: "flow" >>= parseFlow)
                <*> (o .: "direction" >>= parseDirection)
                <*> o .: "amount"
                <*> o .:? "unit"
                <*> o .:? "comment"
                <*> o .:? "spread"
        other -> fail ("unknown exchange kind: " <> T.unpack other)

{- | A biosphere line names its flow by identifier, or in words. Words are
recorded as written rather than as resolved, so a replay reads them the way
'Database.Author.resolveBio' does: the flow the database declares under them,
or a new one when nothing answers. The unit is part of what the words address,
which is why it lives inside the flow rather than beside it: the amount's own
unit is a separate field, and the two are not required to be the same thing.
-}
flowJSON :: FlowRef -> Value
flowJSON = \case
    FlowById flowId -> object ["id" .= UUID.toText flowId]
    FlowByName name compartment unit ->
        object (["name" .= name, "unit" .= unit] <> compartmentPairs compartment)

parseFlow :: Value -> Parser FlowRef
parseFlow = withObject "emission or resource" $ \o -> do
    mIdentifier <- o .:? "id"
    mName <- o .:? "name"
    case (mIdentifier, mName) of
        (Just identifier, Nothing) ->
            maybe (fail ("not a flow identifier: " <> T.unpack identifier)) (pure . FlowById) $
                UUID.fromText identifier
        (Nothing, Just name) -> FlowByName name <$> parseCompartment o <*> o .: "unit"
        (Just _, Just _) ->
            fail "an emission or resource is named by identifier or in words, not both"
        (Nothing, Nothing) ->
            fail "an emission or resource needs either an identifier or a name, compartment and unit"

directionText :: BioDirection -> Text
directionText = \case
    Resource -> "resource"
    Emission -> "emission"

parseDirection :: Text -> Parser BioDirection
parseDirection raw = case T.toLower (T.strip raw) of
    "resource" -> pure Resource
    "emission" -> pure Emission
    other -> fail ("unknown direction: " <> T.unpack other <> " (expected resource|emission)")
