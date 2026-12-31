{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A database's journal as its reader reads it: what each change did, in
words, with the reason its author gave. The same words make the history a
reader browses and the report shipped beside a modified database's data, so
the two never tell different stories.
-}
module Database.History (
    HistoryLine (..),
    Namer (..),
    namerFor,
    describeJournal,
    unsignedBy,
    Carried (..),
    Journal (..),
    Provenance (..),
    Original (..),
    changesReport,
) where

import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Data.Foldable (asum)
import Data.List (find, mapAccumL)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID

import Data.JournalFile (Author (..), Channel (..), Entry (..), Source, accountsNamed, sourceCitation)
import Database.ActivityEntry (EntryKind (..), EntryText (..), entryText, kindName)
import Database.Author (
    ActivityText (..),
    AmountFrom (..),
    AuthoredActivity (..),
    AuthoredExchange (..),
    AuthoredLine (..),
    AuthoredPrice (..),
    AuthoredProduct (..),
    AuthoredProducts,
    ExchangeEdit (..),
    ExchangeSelector (..),
    FlowRef (..),
    SpreadEdit (..),
    StatedProduct (..),
    productsOf,
    sharedBy,
    statedProducts,
 )
import Database.Block (ResolvedRow, listed, resolveRow, resolvedActivity)
import Database.Journal (
    Change (..),
    CreatedProcess (..),
    EditLine (..),
    FlowLine (..),
    JournalEvent,
    JournalOp (..),
    Note,
    ParameterLine (..),
    Prior (..),
    ProductsChange (..),
    Refiling (..),
    Stated (..),
    noteText,
 )
import Database.KeptProcess (KeptProcess (..))
import Database.Line (ProcessTexts (..))
import Database.Rebuild (RecipesWritten (..), Transfer (..), keptIn, onlyWritten, takenIn, withChanges)
import Database.RecipeFile (FileName (..), Variant)
import SubstanceRegistry (casText, statedCas)
import Types (
    Activity (..),
    AllocationProperty (..),
    BiosphereFlow (..),
    Database (..),
    ExchangeLocation (..),
    FileReading (..),
    ModelParameter (..),
    NamedSubcompartment (..),
    Parameter (..),
    ParameterDefinition (..),
    ProcessRef (..),
    Reading (..),
    Release (..),
    StatedAmount (..),
    SystemModel (..),
    TechnosphereFlow (..),
    WasteFlow (..),
    blockKeyText,
    locationCode,
    parseProcessRef,
    processRefText,
    propertyName,
 )

-- | One change, said: when, by whom, through what, why, from which source, what in a sentence, and each line it touched.
data HistoryLine = HistoryLine
    { hlAt :: Text
    , hlBy :: Maybe Author
    , hlVia :: Maybe Channel
    , hlNote :: Maybe Note
    , hlSource :: Maybe Source
    , hlSummary :: Text
    , hlDetails :: [Text]
    }
    deriving (Eq, Show)

{- | What a database's data carry, in the order it applies: the parent it is
divided from, replayed before the division, then the database itself. A child
keeps no copy of its parent's journal, yet its data hold every line of it.
-}
data Carried a = Carried
    { carriedFromParent :: Maybe a
    , carriedOwn :: a
    }
    deriving (Eq, Show, Functor, Foldable, Traversable)

-- | The lines of one journal, said, and the database they were made on.
data Journal a = Journal
    { journalOf :: a
    , journalLines :: [HistoryLine]
    }
    deriving (Eq, Show, Functor)

{- | How the history names what a change points at: by name where the database
still holds it, by name and identifier where only another product of its
activity is left, by identifier alone where nothing is.
-}
data Namer = Namer
    { activityNamed :: Text -> Text
    , flowNamed :: UUID -> Text
    }

namerFor :: Maybe Database -> Namer
namerFor = \case
    Nothing -> Namer quoted UUID.toText
    Just db ->
        Namer
            { activityNamed = \pid ->
                fromMaybe (quoted pid) $
                    (rowTitled <$> resolveRow db pid)
                        -- The name is then of what is left of the activity: the identifier says which process was changed.
                        <|> ((\row -> rowTitled row <> ", " <> pid) <$> (resolveRow db . UUID.toText . prActivity =<< parseProcessRef pid))
            , flowNamed = \flowId ->
                maybe (UUID.toText flowId) quoted $
                    asum
                        [ bfName <$> M.lookup flowId (dbBioFlows db)
                        , tfName <$> M.lookup flowId (dbTechFlows db)
                        , wfName <$> M.lookup flowId (dbWasteFlows db)
                        ]
            }
  where
    rowTitled :: ResolvedRow -> Text
    rowTitled row = titled (activityName (resolvedActivity row)) (activityLocation (resolvedActivity row))

{- | Every line of a journal, said. All of it, before a reader keeps a part: what
a write of the process model made is told from what those before had made.
-}
describeJournal :: Namer -> [JournalEvent] -> [HistoryLine]
describeJournal namer = snd . mapAccumL line M.empty
  where
    line :: M.Map Variant ProcessRef -> JournalEvent -> (M.Map Variant ProcessRef, HistoryLine)
    line madeBefore event =
        let Change (Stated note source) op = jeOp event
            (summary, details) = describeOp namer madeBefore op
         in (madeSince op madeBefore, HistoryLine (jeAt event) (jeBy event) (jeVia event) note source summary details)

-- | What the process model makes once this change is done, given what it made before.
madeSince :: JournalOp -> M.Map Variant ProcessRef -> M.Map Variant ProcessRef
madeSince = \case
    RecipesChanged written -> withChanges (rwMade written)
    RecipesTransferred transfer -> withChanges (rwMade (tnWritten transfer))
    Created _ -> id
    Replaced _ _ -> id
    Deleted _ -> id
    Edited _ _ -> id
    ParametersEdited _ -> id
    FlowsEdited _ -> id
    ProductsSet _ -> id

-- | A history without who signed its changes, for these public names and any other their accounts signed with.
unsignedBy :: S.Set Text -> [HistoryLine] -> [HistoryLine]
unsignedBy names history = [line{hlBy = mfilter ((`S.notMember` accounts) . authorAccount) (hlBy line)} | line <- history]
  where
    accounts :: S.Set Text
    accounts = accountsNamed names (mapMaybe hlBy history)

-- | A change in a sentence, and each line it touched, given what the process model made before it.
describeOp :: Namer -> M.Map Variant ProcessRef -> JournalOp -> (Text, [Text])
describeOp namer madeBefore op = case op of
    Created processes ->
        ("Added " <> counted (length processes) "process" "processes", concatMap created processes)
    Replaced target act ->
        ("Rewrote " <> activityNamed namer target, ["Now " <> authoredTitle act <> ", with " <> counted (length (aaExchanges act)) "exchange" "exchanges"] <> map (describeEntry . entryText) (aaEntries act))
    Deleted pids ->
        ("Deleted " <> counted (length pids) "process" "processes", map (activityNamed namer) pids)
    Edited target editLines ->
        ("Edited " <> activityNamed namer target, map (describeEdit namer) editLines)
    ParametersEdited parameterLines ->
        ("Changed " <> counted (length parameterLines) "database parameter" "database parameters", map describeParameterLine parameterLines)
    FlowsEdited flowLines ->
        ("Corrected " <> counted (length flowLines) "flow" "flows", map (describeFlowLine namer) flowLines)
    ProductsSet change ->
        ("Changed the products of " <> activityNamed namer (pcProcess change), describeProducts (pcBefore change) (pcProducts change))
    RecipesChanged written ->
        wrote (onlyWritten written)
    RecipesTransferred transfer ->
        wrote transfer
  where
    wrote :: Transfer -> (Text, [Text])
    wrote transfer =
        ( "Changed a family of processes" <> naming ": " (M.keys (M.filter isJust (rwFiles written)))
        , ["Removed the " <> (if M.size gone == 1 then "file" else "files") <> naming " " (M.keys gone) | let gone = M.filter isNothing (rwFiles written), not (M.null gone)]
            <> tally "Made" ((now S.\\ earlier) S.\\ taken)
            <> tally "Removed" ((earlier S.\\ now) S.\\ M.keysSet kept)
            <> ["Took over " <> activityNamed namer (processRefText ref) <> ", written by hand before" | ref <- S.toAscList taken]
            <> ["Kept " <> titled (ptName texts) (ptPlace texts) <> " as a process written by hand" | KeptProcess{kpTexts = texts} <- M.elems kept]
        )
      where
        written :: RecipesWritten
        written = tnWritten transfer

        taken :: S.Set ProcessRef
        taken = takenIn transfer

        kept :: M.Map ProcessRef KeptProcess
        kept = keptIn transfer

    -- By process: a recipe under another file name makes the same ones.
    earlier, now :: S.Set ProcessRef
    earlier = S.fromList (M.elems madeBefore)
    now = S.fromList (M.elems (madeSince op madeBefore))

    naming :: Text -> [FileName] -> Text
    naming before = \case
        [] -> ""
        files -> before <> T.intercalate ", " [name | FileName name <- files]

    tally :: Text -> S.Set ProcessRef -> [Text]
    tally what refs = [what <> " " <> counted (S.size refs) "process" "processes" | not (S.null refs)]

    -- A created process, then each of its lines whose amount the person typed: the others are the call's, as an edit's are.
    created :: CreatedProcess -> [Text]
    created (CreatedProcess act pids) =
        whatItMakes act pids
            : [authoredTitle act <> ": " <> authoredExchange namer (alExchange line) <> typedBy (alFrom line) | line <- aaExchanges act, alFrom line == TypedByPerson]

{- | What of a process's products changed: what shares it, what it makes, then
the amount, the price, the masses and the share of what it still makes, and
the order when what it still makes changed places. A product is the same one
under the same name and unit.
-}
describeProducts :: AuthoredProducts -> AuthoredProducts -> [Text]
describeProducts before after =
    sharing
        <> ["now makes " <> named p | StatedProduct p _ <- now, not (p `among` earlier)]
        <> ["no longer makes " <> named p | StatedProduct p _ <- earlier, not (p `among` now)]
        <> [named p <> ": " <> number (apAmount p) <> " " <> apUnit p <> ", was " <> number (apAmount old) <> " " <> apUnit old | (StatedProduct old _, StatedProduct p _) <- kept, apAmount old /= apAmount p]
        <> concatMap (uncurry properties) kept
        <> ["products now in the order " <> T.intercalate ", " (map (named . spProduct) now) | map fst kept /= [p | p <- earlier, spProduct p `among` now]]
  where
    earlier, now :: [StatedProduct]
    earlier = NE.toList (statedProducts before)
    now = NE.toList (statedProducts after)

    kept :: [(StatedProduct, StatedProduct)]
    kept = [(old, new) | new <- now, Just old <- [find (sameProduct (spProduct new) . spProduct) earlier]]

    sharing :: [Text]
    sharing = case (sharedBy before, sharedBy after) of
        (Nothing, Nothing) -> []
        (Nothing, Just key) -> ["shared by " <> blockKeyText key]
        (Just key, Nothing) -> ["no longer shared by " <> blockKeyText key]
        (Just old, Just key)
            | old == key -> []
            | otherwise -> ["shared by " <> blockKeyText key <> ", was by " <> blockKeyText old]

    sameProduct :: AuthoredProduct -> AuthoredProduct -> Bool
    sameProduct a b = apName a == apName b && apUnit a == apUnit b

    among :: AuthoredProduct -> [StatedProduct] -> Bool
    among p = any (sameProduct p . spProduct)

    -- One name in two units is two products, told apart by their units.
    named :: AuthoredProduct -> Text
    named p
        | any ((\other -> apName other == apName p && apUnit other /= apUnit p) . spProduct) (earlier <> now) = apName p <> " (" <> apUnit p <> ")"
        | otherwise = apName p

    properties :: StatedProduct -> StatedProduct -> [Text]
    properties (StatedProduct old oldShare) (StatedProduct new share) =
        [ "Product " <> quoted (apName new) <> ": " <> what <> " set to " <> value
        | (what, was, Just value) <-
            [ (propertyName Price, price old, price new)
            , (propertyName WetMass, amount <$> apWetMass old, amount <$> apWetMass new)
            , (propertyName DryMass, amount <$> apDryMass old, amount <$> apDryMass new)
            , ("share", percent <$> oldShare, percent <$> share)
            ]
        , was /= Just value
        ]

    price :: AuthoredProduct -> Maybe Text
    price p = (\stated -> number (aqAmount stated) <> " " <> aqCurrency stated <> maybe "" (" per " <>) (aqPer stated)) <$> apPrice p

    amount :: StatedAmount -> Text
    amount stated = number (saAmount stated) <> " " <> saUnit stated

    percent :: Double -> Text
    percent share = number share <> " %"

describeEdit :: Namer -> EditLine -> Text
describeEdit namer (EditLine edit _ before) = case edit of
    SetAmount selector amount from spreadEdit -> selected selector <> ": amount " <> fromPrior before <> "set to " <> number amount <> typedBy from <> respread spreadEdit
    RemoveExchange selector -> selected selector <> ": removed" <> wasPrior before
    SetFormula selector (Just formula) -> selected selector <> ": formula set to " <> formula
    SetFormula selector Nothing -> selected selector <> ": formula removed"
    SetProperty prop flow (Just value) -> "Product " <> flowNamed namer flow <> ": " <> propertyName prop <> " set to " <> number (saAmount value) <> " " <> saUnit value
    SetProperty prop flow Nothing -> "Product " <> flowNamed namer flow <> ": " <> propertyName prop <> " removed"
    AddExchange exchange from -> "Added " <> authoredExchange namer exchange <> typedBy from
    SetText (ActivityName name) -> "Name set to " <> quoted name
    SetText (ActivityLocation location) -> "Location set to " <> location
    SetText (ActivityDescription _) -> "Description rewritten"
    SetText (ActivityStates entry) -> describeEntry (entryText entry)
    SetParameter name parameter -> "Parameter " <> name <> " set to " <> parameterValue parameter
    RemoveParameter name -> "Parameter " <> name <> " removed"
    SetSupplier selector provider -> selected selector <> ": supplier set to " <> activityNamed namer provider
    SetComment selector (Just comment) -> selected selector <> ": comment set to " <> quoted comment
    SetComment selector Nothing -> selected selector <> ": comment removed"
  where
    selected :: ExchangeSelector -> Text
    selected = \case
        SelectInput provider -> "Input from " <> activityNamed namer provider
        SelectWaste provider -> "Waste output to " <> activityNamed namer provider
        SelectBiosphere flowId -> "Flow " <> flowNamed namer flowId
        SelectUnlinkedInput flowId location -> "Input of " <> flowNamed namer flowId <> at location <> " naming no supplier"
        SelectUnlinkedWaste flowId location -> "Waste output of " <> flowNamed namer flowId <> at location <> " naming no treatment"
    at :: Maybe ExchangeLocation -> Text
    at = \case
        Nothing -> ""
        Just LocationNone -> " with no location"
        Just stated -> " in " <> locationCode stated

-- | A section's text is not repeated, as a description's is not: it can run to pages.
describeEntry :: EntryText -> Text
describeEntry (EntryText kind name value) =
    heading <> " " <> quoted name <> case (kind, value) of
        (_, Nothing) -> " removed"
        (Documentation, Just _) -> " rewritten"
        (Classification, Just now) -> " set to " <> now
        (Dates, Just now) -> " set to " <> now
        (Editions, Just now) -> " set to " <> now
        (QualityRatings, Just now) -> " set to " <> now
  where
    -- The kind's name is one word to a machine, two to a reader.
    heading :: Text
    heading = case kind of
        QualityRatings -> "Quality rating"
        Documentation -> T.toTitle (kindName kind)
        Classification -> T.toTitle (kindName kind)
        Dates -> T.toTitle (kindName kind)
        Editions -> T.toTitle (kindName kind)

authoredExchange :: Namer -> AuthoredExchange -> Text
authoredExchange namer = \case
    AuthoredTechInput{atiProvider = provider, atiAmount = amount} -> "input from " <> activityNamed namer provider <> ", " <> number amount
    AuthoredWasteOutput{awProvider = provider, awAmount = amount} -> "waste output to " <> activityNamed namer provider <> ", " <> number amount
    AuthoredBio{abFlow = FlowById flowId, abAmount = amount} -> "flow " <> flowNamed namer flowId <> ", " <> number amount
    AuthoredBio{abFlow = FlowByName name _ _, abAmount = amount} -> "flow " <> quoted name <> ", " <> number amount

respread :: SpreadEdit -> Text
respread = \case
    KeepSpread -> ""
    ReplaceSpread _ -> ", with a new distribution"
    RemoveSpread -> ", without its distribution"

typedBy :: AmountFrom -> Text
typedBy = \case
    FromCall -> ""
    TypedByPerson -> " (typed by the user)"

-- | "from 2.0 " before the new value, when the line kept what it replaced.
fromPrior :: Prior [Double] -> Text
fromPrior = \case
    PriorUnknown -> ""
    Prior [] -> ""
    Prior amounts -> "from " <> T.intercalate ", " (map number amounts) <> " "

wasPrior :: Prior [Double] -> Text
wasPrior = \case
    PriorUnknown -> ""
    Prior [] -> ""
    Prior amounts -> " (was " <> T.intercalate ", " (map number amounts) <> ")"

describeParameterLine :: ParameterLine -> Text
describeParameterLine (ParameterLine name parameter before) = case (before, parameter) of
    (PriorUnknown, Just now) -> name <> " set to " <> parameterValue now
    (PriorUnknown, Nothing) -> name <> " removed"
    (Prior Nothing, Just now) -> name <> " added: " <> parameterValue now
    (Prior Nothing, Nothing) -> name <> " removed"
    (Prior (Just earlier), Just now) -> name <> " changed from " <> parameterValue earlier <> " to " <> parameterValue now
    (Prior (Just earlier), Nothing) -> name <> " removed (was " <> parameterValue earlier <> ")"

describeFlowLine :: Namer -> FlowLine -> Text
describeFlowLine namer = \case
    CasLine flow cas before ->
        "CAS number of " <> flowNamed namer flow <> maybe " set" (" changed from " <>) (statedCas before) <> " to " <> casText cas
    SubcompartmentLine (Refiling flow place _ moved) ->
        flowNamed namer flow <> " filed " <> subcompartmentText place <> ", in " <> (if moved == 0 then "a family of processes" else counted moved "exchange" "exchanges")

parameterValue :: Parameter -> Text
parameterValue parameter = value (parameterDefinition parameter) <> maybe "" (" " <>) (parameterUnit parameter)
  where
    value = \case
        InputParameter amount _ -> number amount
        CalculatedParameter formula _ -> "= " <> formula

{- | Where a modified database's data came from, as its report cites it: the
original whose data it modifies, none for a database written from an empty
one, with the division of its multi-output processes when it is not the
original's.
-}
data Provenance = Provenance
    { pvDatabase :: Text
    , pvOriginal :: Maybe Original
    , pvReallocated :: Maybe Reading
    }

-- | The database a modified one's data came from, and the published release it is, when declared.
data Original = Original
    { originalName :: Text
    , originalRelease :: Maybe Release
    }

{- | The report shipped beside a modified database's data: which original it
was made from, that its publisher did not make these changes, and every change
with its reason, oldest first. A database written from an empty one has no
original, and its report says so.
-}
changesReport :: Provenance -> Carried (Journal Text) -> Text
changesReport provenance carried =
    T.unlines $
        ["# Changes to " <> pvDatabase provenance, ""]
            <> maybe ["Written in Volca from an empty database, change by change."] modifiedFrom (pvOriginal provenance)
            <> maybe [] (\key -> ["", reallocated key]) (pvReallocated provenance)
            <> foldMap fromParent (carriedFromParent carried)
            <> concatMap section (journalLines (carriedOwn carried))
  where
    modifiedFrom :: Original -> [Text]
    modifiedFrom original =
        [ "Modified from " <> originalName original <> maybe "" ((", " <>) . releaseTitle) (originalRelease original) <> "."
        , ""
        , "Modified data; not endorsed by the publisher of the original."
        ]
    fromParent (Journal _ []) = []
    fromParent (Journal parent lines') =
        ["", "Changes made on " <> parent <> ", the parent this database is divided from, which its data carry:"]
            <> concatMap section lines'
            <> (if null (journalLines (carriedOwn carried)) then [] else ["", "Changes made on this database:"])
    reallocated reading = case reading of
        FromFiles ReadWhole -> "Multi-output processes are kept whole, not divided as the original divides them."
        FromFiles ReadDeclared -> "Multi-output processes are divided by the shares the original declares."
        FromJournal -> "Every process is one this database's journal writes: it reads no file."
        ByModel model ->
            "Multi-output processes are divided by the system model "
                <> smName model
                <> " "
                <> smVersion model
                <> ", not as the original divides them."
                <> (if null (smParameters model) then "" else " The model also sets parameters of the processes: " <> T.intercalate ", " (map mpName (smParameters model)) <> ".")
    section line =
        ["", "## " <> hlAt line <> ": " <> hlSummary line, ""]
            <> maybe [] (\by -> ["By: @" <> authorHandle by]) (hlBy line)
            <> ["Through: the assistant tools (MCP)" | hlVia line == Just ThroughMcp]
            <> ["Reason: " <> maybe "No reason given" noteText (hlNote line)]
            <> maybe [] (\source -> ["Source: " <> sourceCitation source]) (hlSource line)
            <> (if null (hlDetails line) then [] else "" : map ("- " <>) (hlDetails line))
    releaseTitle release = T.unwords ([releaseName release, releaseVersion release] <> maybe [] pure (releaseSystemModel release))

-- | A created process with its identifier, or one of several products with what it makes and how it is shared.
whatItMakes :: AuthoredActivity -> NonEmpty Text -> Text
whatItMakes act pids = case sharedBy (aaProducts act) of
    Nothing -> T.intercalate ", " (authoredTitle act : NE.toList pids)
    Just key -> placed (aaName act) (aaLocation act) <> ", which makes " <> listed (map apName (NE.toList (productsOf (aaProducts act)))) <> ", shared by " <> blockKeyText key

authoredTitle :: AuthoredActivity -> Text
authoredTitle act = titled (aaName act) (aaLocation act)

titled :: Text -> Text -> Text
titled = placed . quoted

placed :: Text -> Text -> Text
placed what location = what <> if T.null location then "" else " (" <> location <> ")"

quoted :: Text -> Text
quoted text = "\"" <> text <> "\""

counted :: Int -> Text -> Text -> Text
counted 1 one _ = "1 " <> one
counted n _ many = T.pack (show n) <> " " <> many

number :: Double -> Text
number = T.pack . show
