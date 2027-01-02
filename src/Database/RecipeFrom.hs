{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- |
Module      : Database.RecipeFrom
Description : The files of a model that makes processes already written (pure)

What the processes have in common is written once, and the rest is given a
column. Once written with the processes taken over, the files change none of
them. What a model cannot state of them is listed.
-}
module Database.RecipeFrom (
    Places (..),
    Loaded (..),
    OtherDatabase (..),
    Proposal (..),
    proposed,
) where

import Control.Monad.State.Strict (State, evalState, state)
import Data.Aeson (Object, toJSON, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Bifunctor (first)
import Data.Char (isAlphaNum, isAscii)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Foldable (asum, toList)
import Data.Function (on)
import Data.List (find, mapAccumL, partition, transpose)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID

import Data.CsvText (Grid (..), gridOf, readCsv)
import Data.Indexing (groupInOrder)
import Data.Validation (Validation (..), failure, refusing, toEither)
import Database.ActivityEntry (EntryText (..), entryText, kindName, readEntry, statedEntries)
import Database.Author (writtenHere)
import Database.Block (ResolvedRow (..), Row (..), processName, resolveRow)
import qualified Database.Block as Block
import Database.EntryKind (EntryKind)
import Database.Line (ProcessTexts (..), buildActivity)
import Database.Recipe (Described (..), described)
import Database.RecipeFile
import Database.RecipeSaid (FileSent (..), textSent)
import Database.RecipeWrite (ByHand (..), lostBetween, notMade)
import Database.Takes (LineTaken (..), Takes (..), takenIn)
import EcoSpold.Common (formatPlain)
import Method.Scoring (freshName)
import Types
import UnitConversion (UnitConfig)

-- | Where the processes are, and where their model is to be written.
data Places = Places
    { plHolding :: !Loaded
    , plSource :: !(Maybe OtherDatabase)
    -- ^ The database the processes are in, when it is another one.
    , plUnits :: !UnitConfig
    }

-- | A database, under the name a model gives it.
data Loaded = Loaded
    { ldName :: !DatabaseName
    , ldHeld :: !Database
    }

-- | Another database that processes are taken from, with the terms their amounts are held to.
data OtherDatabase = OtherDatabase
    { odLoaded :: !Loaded
    , odAdded :: !(Maybe AddedAt)
    , odLicence :: !Licence
    }

data Proposal = Proposal
    { prFiles :: !(Map FileName FileSent)
    -- ^ The files to add, and those shared by every model of the database with their new rows.
    , prTakeOver :: ![ProcessRef]
    -- ^ The processes that the model is to make in place of their author. One read from the files of the database stays beside its copy.
    , prLost :: !(Map ProcessRef (NonEmpty Text))
    -- ^ What each process states that the files do not.
    }

type Checked = Validation (NonEmpty Text)

-- | The files that make these processes, or everything that keeps one from being made.
proposed :: Places -> NonEmpty Text -> Either (NonEmpty Text) Proposal
proposed places ids = do
    found <- toEither (traverse (asked places) (NE.nub ids))
    members <- toEither (traverse (memberOf places) (NE.nubBy ((==) `on` bhProcess) found))
    toEither (alikeIn members)
    let variants = variantsOf (heldBook places) members
    files <- first NE.singleton (filesOf places variants members)
    book <- readBook =<< first NE.singleton (written (heldBook places) files)
    carried <- toEither (traverse (uncurry (carriedBy book variants)) (NE.zip (vsKeys variants) members))
    pure
        Proposal
            { prFiles = files
            , prTakeOver = if isNothing (plSource places) then map memberRef (filter (not . staysBeside places . mbProcess) (toList members)) else []
            , prLost = M.fromList [(memberRef member, lost) | (member, after) <- zip (toList members) (toList carried), Just lost <- [NE.nonEmpty (lostBetween (bhActivity (mbProcess member)) after)]]
            }

heldBook :: Places -> RecipeBook
heldBook = rsBook . dbRecipes . ldHeld . plHolding

-- ---------------------------------------------------------------------------
-- The processes
-- ---------------------------------------------------------------------------

-- | The database the processes are in.
sourceOf :: Places -> Database
sourceOf places = ldHeld (maybe (plHolding places) odLoaded (plSource places))

-- | The database the processes are in, as the model names it.
sourceHome :: Places -> SupplierHome
sourceHome = maybe Here (In . ldName . odLoaded) . plSource

asked :: Places -> Text -> Checked ByHand
asked places wanted = case plSource places of
    Nothing -> notMade "start from" (ldHeld (plHolding places)) wanted
    Just OtherDatabase{odLoaded = Loaded (DatabaseName name) db} -> case resolveRow db wanted of
        Nothing -> failure (wanted <> ": " <> name <> " holds no such process")
        Just (MadeRow made) -> pure (ByHand (Block.mbProcess made) (Block.mbActivity made))
        Just (WrittenRow (WholeRow _ _)) -> several
        Just (WrittenRow (ProcessRow ref act))
            | prActivity ref `M.member` dbBlocks db -> several
            | otherwise -> pure (ByHand ref act)
  where
    several :: Checked ByHand
    several = failure (wanted <> ": a process of several products is not made by a model")

data Member = Member
    { mbProcess :: !ByHand
    , mbProduct :: !ProductMade
    , mbLines :: ![Line]
    -- ^ One for each thing it takes or emits, and none of amount zero.
    }

data ProductMade = ProductMade
    { pmName :: !Text
    , pmAmount :: !Double
    , pmUnit :: !Text
    }

-- | All that a process takes of one supplier, or exchanges of one flow.
data Line = Line
    { lnTarget :: !Target
    , lnCalled :: !Text
    -- ^ The product or the flow, as its database writes it.
    , lnFiled :: !(Maybe Compartment)
    , lnUnit :: !Text
    , lnAmount :: !Double
    , lnSaid :: ![Text]
    -- ^ The comments of its lines.
    , lnExchange :: !Exchange
    -- ^ The first of its lines.
    }

data Target
    = Buying !Taken !SupplierHome !ProcessRef
    | -- | What a process that stays beside its copy takes of itself: the copy takes it of the copy.
      BuyingItself !Taken !ProcessRef
    | Exchanging !BioDirection !UUID
    deriving (Eq, Ord)

memberRef :: Member -> ProcessRef
memberRef = bhProcess . mbProcess

-- | Whether it stays in the database that holds the model, beside its copy: the files of that database hold it.
staysBeside :: Places -> ByHand -> Bool
staysBeside places process = isNothing (plSource places) && not (writtenHere (bhProcess process) (bhActivity process))

memberName :: Member -> Text
memberName = processName . bhActivity . mbProcess

memberOf :: Places -> ByHand -> Checked Member
memberOf places process = Member process <$> product' <*> (summed <$> traverse line [one | one <- exchanges act, not (exchangeIsReference one), exchangeAmount one /= 0]) <* refusing [title <> " has no " <> what | (what, "") <- [("name", activityName act), ("place", activityLocation act)]] ()
  where
    ref :: ProcessRef
    ref = bhProcess process

    act :: Activity
    act = bhActivity process

    db :: Database
    db = sourceOf places

    title :: Text
    title = processName act

    refuse :: Text -> Checked a
    refuse why = failure (title <> " " <> why)

    unitCalled :: UUID -> Checked Text
    unitCalled unit = maybe (refuse "counts a line in a unit its database does not hold") (pure . unitName) (M.lookup unit (dbUnits db))

    product' :: Checked ProductMade
    product' = case filter exchangeIsReference (exchanges act) of
        [made]
            | exchangeIsInput made -> refuse "is a treatment that takes its waste in as an input, which no model writes"
            | otherwise -> (`ProductMade` exchangeAmount made) <$> techName (exchangeFlowId made) <*> unitCalled (exchangeUnitId made)
        _ -> refuse "does not make one product"

    techName, wasteName :: UUID -> Checked Text
    techName flow = maybe unnamed (pure . tfName) (M.lookup flow (dbTechFlows db))
    wasteName flow = maybe unnamed (pure . wfName) (M.lookup flow (dbWasteFlows db))

    unnamed :: Checked a
    unnamed = refuse "exchanges a flow its database does not hold"

    taken :: Exchange -> LineTaken
    taken = takenIn (plUnits places) db ref

    line :: Exchange -> Checked Line
    line one = case one of
        TechnosphereExchange{techRole = role} -> naming (techName (exchangeFlowId one)) $ \called -> case role of
            Input -> supplied AsInput called
            AvoidedProduct -> refuse ("displaces " <> called <> ", which no model writes")
            Coproduct -> refuse "does not make one product"
            ReferenceProduct -> refuse "does not make one product"
            ReferenceInput -> refuse "does not make one product"
        WasteExchange{waIsInput = received} -> naming (wasteName (exchangeFlowId one)) $ \called ->
            if received then refuse ("takes in " <> called <> ", a waste, which no model writes") else supplied AsWaste called
        BiosphereExchange{bioFlowId = flow, bioDirection = direction} -> case M.lookup flow (dbBioFlows db) of
            Nothing -> unnamed
            Just held
                | exchangeLocation one `notElem` ["", activityLocation act] -> refuse ("states where it exchanges " <> bfName held <> ": " <> exchangeLocation one <> ", which no model writes")
                | otherwise -> made (Exchanging direction flow) (bfName held) (bfCompartment held)
      where
        naming :: Checked Text -> (Text -> Checked Line) -> Checked Line
        naming called said = case called of
            Failure why -> Failure why
            Success name -> said name

        supplied :: Taken -> Text -> Checked Line
        supplied way called = case (tkSupplier (ltTakes (taken one)), tkHome (ltTakes (taken one))) of
            (Just supplier, Just home) -> made (buying way (seenFrom home) (ProcessRef supplier (exchangeFlowId one))) called Nothing
            _ -> refuse ("does not say which process supplies " <> called)

        buying :: Taken -> SupplierHome -> ProcessRef -> Target
        buying way home supplier
            | supplier == ref && home == Here && staysBeside places process = BuyingItself way ref
            | otherwise = Buying way home supplier

        made :: Target -> Text -> Maybe Compartment -> Checked Line
        made target called filed =
            (\unit -> Line{lnTarget = target, lnCalled = called, lnFiled = filed, lnUnit = unit, lnAmount = ltAmount (taken one), lnSaid = filter (not . T.null . T.strip) (toList (exchangeComment one)), lnExchange = one})
                <$> unitCalled (tkUnit (ltTakes (taken one)))

    -- A supplier as the database that holds the model names it.
    seenFrom :: SupplierHome -> SupplierHome
    seenFrom = \case
        Here -> sourceHome places
        In name | name == ldName (plHolding places) -> Here
        home -> home

    summed :: [Line] -> [Line]
    summed lines' = [total | key <- nubOrd (map keyOf lines'), Just met <- [M.lookup key together], let total = joined met, lnAmount total /= 0]
      where
        together :: Map (Target, Text) (NonEmpty Line)
        together = groupInOrder [(keyOf one, one) | one <- lines']

    keyOf :: Line -> (Target, Text)
    keyOf one = (lnTarget one, lnUnit one)

    joined :: NonEmpty Line -> Line
    joined met = (NE.head met){lnAmount = sum (lnAmount <$> met), lnSaid = nubOrd (concatMap lnSaid met)}

-- | One recipe states one amount of its product, in one unit.
alikeIn :: NonEmpty Member -> Checked ()
alikeIn (one :| others) = refusing ["variants make one same amount of product: " <> makes one <> ", and " <> makes other | other <- take 1 (filter ((/= amountOf one) . amountOf) others)] ()
  where
    amountOf :: Member -> (Double, Text)
    amountOf member = (pmAmount (mbProduct member), pmUnit (mbProduct member))

    makes :: Member -> Text
    makes member = memberName member <> " makes " <> formatPlain (pmAmount (mbProduct member)) <> " " <> pmUnit (mbProduct member)

-- ---------------------------------------------------------------------------
-- What the variants are called together, and each of them
-- ---------------------------------------------------------------------------

data Variants = Variants
    { vsTitle :: !Text
    , vsName :: !Text
    -- ^ The name of its recipe and of its table.
    , vsCommon :: !Text
    -- ^ The name of the table of what holds for all.
    , vsKeys :: !(NonEmpty RowKey)
    , vsProcess :: !(Maybe Text)
    -- ^ How a name is made of its key, when it is.
    }

variantsOf :: RecipeBook -> NonEmpty Member -> Variants
variantsOf book members = Variants{vsTitle = title, vsName = name, vsCommon = freshName (S.insert name takenNames) (name <> "_common"), vsKeys = RowKey <$> keys, vsProcess = process}
  where
    names, places, numbers :: NonEmpty Text
    names = activityName . bhActivity . mbProcess <$> members
    places = activityLocation . bhActivity . mbProcess <$> members
    numbers = NE.zipWith (\n _ -> T.pack (show n)) (1 :| [2 :: Int ..]) members

    start :: Text
    start = sharedStart names

    title, name :: Text
    title = case T.dropWhileEnd (not . isAlphaNum) start of
        "" -> "variants"
        said -> said
    name = freshName takenNames (if T.any (\c -> isAscii c && isAlphaNum c) title then title else "variants")

    -- Two files that only a capital tells apart are refused, and so is a table named as one the engine reads.
    -- The column that names a process has the name of its table, and no column is named as a function.
    takenNames :: Set Text
    takenNames = S.fromList (["suppliers", "flows", "sources", "total"] <> [T.toLower base | FileName file <- M.keys (bookTexts book), let (base, _) = T.breakOn "." file])

    keys :: NonEmpty Text
    process :: Maybe Text
    (keys, process) =
        fromMaybe (numbers, Nothing) . find (telling . fst) $
            [(places, Nothing) | all (== NE.head names) names]
                <> [(rests, Just (start <> hole name)) | not (braced start), let rests = T.drop (T.length start) <$> names]
                <> [(names, Just (hole name)), (places, Nothing), (NE.zipWith (\one place -> one <> ", " <> place) names places, Nothing)]

    -- A cell loses the blanks around what it holds.
    telling :: NonEmpty Text -> Bool
    telling said = all cellHolds said && length (nubOrd (toList said)) == length said

-- | The words that these names all start with, and what parts them from the next.
sharedStart :: NonEmpty Text -> Text
sharedStart (one :| others) = T.concat (foldl' shared (parts one) (map parts others))
  where
    parts :: Text -> [Text]
    parts = T.groupBy ((==) `on` isAlphaNum)

    shared :: [Text] -> [Text] -> [Text]
    shared before after = map fst (takeWhile (uncurry (==)) (zip before after))

hole :: Text -> Text
hole column = "{" <> column <> "}"

braced :: Text -> Bool
braced = T.any (`elem` ("{}" :: String))

-- | Whether a cell gives this text back, and does not read as empty.
cellHolds :: Text -> Bool
cellHolds text = not (T.null text) && T.strip text == text

-- ---------------------------------------------------------------------------
-- The files
-- ---------------------------------------------------------------------------

-- | A column to write, with its cell in each row.
data Column = Column
    { clName :: !Text
    , clCells :: !(NonEmpty Text)
    }

-- | A name for each column, unlike those given before by more than its case.
type Naming = State (Set Text)

named :: Text -> Naming Text
named wished = state (\taken -> let free = freshName taken wished in (free, S.insert free taken))

-- | What a recipe says at one place, with the column it reads there if it does.
data Saying = Saying
    { syText :: !Text
    , syColumn :: !(Maybe Column)
    }

inColumn :: Text -> NonEmpty Text -> Naming Saying
inColumn wished cells = (\name -> Saying (hole name) (Just (Column name cells))) <$> named wished

-- | A text of each process: as it is where they share it, or in a column. 'Nothing' when neither can hold it.
saying :: Text -> NonEmpty Text -> Maybe (Naming Saying)
saying wished texts
    | all (== NE.head texts) texts, not (T.null (T.strip (NE.head texts))), not (braced (NE.head texts)) = Just (pure (Saying (NE.head texts) Nothing))
    | all cellHolds texts = Just (inColumn wished texts)
    | otherwise = Nothing

-- | A line of the recipe, and what each process has of it.
data Lane = Lane
    { laFirst :: !Line
    , laEach :: !(NonEmpty (Maybe Line))
    }

{- | The lines of the recipe. Where each process has at most one supplier of a
product, that is one line, whose supplier may change with the process. Where one
of them has several, each supplier is a line.
-}
lanesOf :: NonEmpty Member -> [Lane]
lanesOf members = concatMap split (nubOrd (map groupOf everyLine))
  where
    everyLine :: [Line]
    everyLine = concatMap mbLines members

    split :: Group -> [Lane]
    split group
        | all ((<= 1) . length) inGroup = [Lane one (listToMaybe <$> inGroup) | one <- take 1 (concat inGroup)]
        | otherwise = [Lane one (find ((== lnTarget one) . lnTarget) <$> inGroup) | one <- nubOrdOn lnTarget (concat inGroup)]
      where
        inGroup :: NonEmpty [Line]
        inGroup = filter ((== group) . groupOf) . mbLines <$> members

data Group
    = OfProduct !Taken !Text !Text
    | OfFlow !BioDirection !UUID !Text
    deriving (Eq, Ord)

groupOf :: Line -> Group
groupOf line = case lnTarget line of
    Buying way _ _ -> OfProduct way (T.toCaseFold (lnCalled line)) (lnUnit line)
    BuyingItself way _ -> OfProduct way (T.toCaseFold (lnCalled line)) (lnUnit line)
    Exchanging direction flow -> OfFlow direction flow (lnUnit line)

-- | The name of each line in the recipe, a flow by where it is filed when another has its name.
laneNames :: [Lane] -> [Text]
laneNames lanes = snd (mapAccumL (\given wished -> let free = unlike given wished in (S.insert free given, free)) S.empty (map wish lanes))
  where
    called :: [Text]
    called = map (lnCalled . laFirst) lanes

    wish :: Lane -> Text
    wish Lane{laFirst = line} = case lnFiled line of
        Just filed | length (filter (== lnCalled line) called) > 1 -> lnCalled line <> " (" <> fromMaybe (mediumText (compartmentName filed)) (compartmentSub filed) <> ")"
        _ -> lnCalled line

    unlike :: Set Text -> Text -> Text
    unlike given wished = fromMaybe wished (find (`S.notMember` given) (wished : [wished <> " " <> T.pack (show n) | n <- [2 :: Int ..]]))

-- | What a line puts in the files.
data Written = Written
    { wrLine :: !Object
    , wrOwn :: ![Column]
    -- ^ In the table of the processes,
    , wrShared :: ![Column]
    -- ^ and in the one of what holds for all.
    , wrSources :: ![Source]
    }

-- | A row of @sources.csv@: the cell of a row, or a whole column.
data Source = Source
    { scOf :: !Text
    , scIn :: !(Maybe RowKey)
    , scUnder :: !Text
    , scSaid :: !Text
    }

written :: RecipeBook -> Map FileName FileSent -> Either Text (Map FileName Text)
written book files = (`M.union` held) <$> M.traverseWithKey (\file -> textSent file (M.lookup file held)) files
  where
    held :: Map FileName Text
    held = bookTexts book

-- | A thing that each process states of itself.
data Entry said = Entry
    { enOf :: !EntryKind
    , enUnder :: !Text
    , enSaid :: !said
    }

-- | What the recipe says, once its columns have their names.
data Drafted = Drafted
    { dfPlace, dfProcess, dfProduct :: !Saying
    , dfDescription :: ![Saying]
    , dfEntries :: ![Entry Saying]
    , dfLines :: ![Written]
    }

filesOf :: Places -> Variants -> NonEmpty Member -> Either Text (Map FileName FileSent)
filesOf places variants members = evalState (assembled <$> naming) (S.fromList [vsName variants, vsCommon variants, "row", "total"])
  where
    acts :: NonEmpty Activity
    acts = bhActivity . mbProcess <$> members

    lanes :: [Lane]
    lanes = lanesOf members

    shared :: Shared
    shared = sharedRows places variants members (nubOrdOn lnTarget (concatMap mbLines members))

    keyOf :: Target -> Text
    keyOf target = M.findWithDefault "" target (sdKeys shared)

    naming :: Naming Drafted
    naming = do
        place <- inColumn "place" (activityLocation <$> acts)
        process <- maybe (orColumn "process" (activityName <$> acts)) (\text -> pure (Saying text Nothing)) (if length (nubOrd (toList (activityName <$> acts))) == 1 then Nothing else vsProcess variants)
        made <- orColumn "product" (pmName . mbProduct <$> members)
        description <- fromMaybe (pure []) (paragraphs (activityDescription <$> acts))
        entries <- sequenceA [(\said -> entry{enSaid = said}) <$> one | entry <- sharedEntries acts, Just one <- [saying (enUnder entry) (enSaid entry)]]
        lines' <- traverse (uncurry laneWritten) (zip (laneNames lanes) lanes)
        pure Drafted{dfPlace = place, dfProcess = process, dfProduct = made, dfDescription = description, dfEntries = entries, dfLines = lines'}

    orColumn :: Text -> NonEmpty Text -> Naming Saying
    orColumn wished texts = fromMaybe (inColumn wished texts) (saying wished texts)

    laneWritten :: Text -> Lane -> Naming Written
    laneWritten name lane = laneIn variants name lane (fmap (keyOf . lnTarget) <$> laEach lane)

    assembled :: Drafted -> Either Text (Map FileName FileSent)
    assembled Drafted{dfPlace = place, dfProcess = process, dfProduct = made, dfDescription = description, dfEntries = entries, dfLines = lines'} = do
        sources <- withRowsIn "sources" [[scOf one, foldMap (\(RowKey row) -> row) (scIn one), scUnder one, "", scSaid one] | one <- concatMap wrSources lines']
        suppliers <- withRowsIn "suppliers" (sdSuppliers shared)
        flows <- withRowsIn "flows" (sdFlows shared)
        pure . M.fromList $
            [ (FileName (vsName variants <> ".toml"), AsSaid recipe)
            , (FileName (vsName variants <> ".csv"), table (Column (vsName variants) ((\(RowKey key) -> key) <$> vsKeys variants) : columns))
            ]
                <> [(FileName (vsCommon variants <> ".csv"), table common) | not (null common)]
                <> catMaybes [suppliers, flows, sources]
      where
        columns :: [Column]
        columns = mapMaybe syColumn (place : process : made : description <> map enSaid entries) <> concatMap wrOwn lines'

        common :: [Column]
        common = concatMap wrShared lines'

        recipe :: Object
        recipe =
            KM.fromList $
                [ "name" .= vsTitle variants
                , "variants" .= vsName variants
                , "process" .= syText process
                , "place" .= syText place
                , "product" .= KM.fromList ["name" .= syText made, "amount" .= pmAmount theProduct, "unit" .= pmUnit theProduct]
                ]
                    <> ["description" .= map syText description | not (null description)]
                    <> [K.fromText (kindName kind) .= M.fromList [(enUnder one, syText (enSaid one)) | one <- toList same] | (kind, same) <- M.toList (groupInOrder [(enOf one, one) | one <- entries])]
                    <> [K.fromText kind .= toList objects | (kind, objects) <- M.toList (groupInOrder [(listOf (lnTarget (laFirst lane)), wrLine one) | (lane, one) <- zip lanes lines'])]
                    <> ["taken_from" .= map takenSaid taken | let taken = takenFrom places members, not (null taken)]

        theProduct :: ProductMade
        theProduct = mbProduct (NE.head members)

    table :: [Column] -> FileSent
    table columns = asTable Grid{grColumns = map clName columns, grRows = transpose (map (toList . clCells) columns)}

    -- One of the tables shared by every model, with these rows more, unless there are none.
    withRowsIn :: Text -> [[Text]] -> Either Text (Maybe (FileName, FileSent))
    withRowsIn _ [] = Right Nothing
    withRowsIn name rows = Just . (,) file . asTable . extended <$> maybe (Right (Grid header [])) (fmap gridOf . readCsv) (M.lookup file (bookTexts (heldBook places)))
      where
        file :: FileName
        file = FileName (name <> ".csv")

        header :: [Text]
        header = T.splitOn "," (reservedHeader (TableName name))

        -- A person may have put the columns in another order.
        extended :: Grid -> Grid
        extended grid = grid{grRows = grRows grid <> [[M.findWithDefault "" column (M.fromList (zip header row)) | column <- grColumns grid] | row <- rows]}

{- | The databases that these processes come from: the one they are in, and for
those that are variants there, the ones that these were made from.
-}
takenFrom :: Places -> NonEmpty Member -> [TakenFrom]
takenFrom places members = case plSource places of
    Nothing -> []
    Just OtherDatabase{odLoaded = Loaded name db, odAdded = added, odLicence = licence} ->
        together (TakenFrom{taDatabase = name, taAdded = addedText <$> added, taProcesses = processRefText <$> refs, taLicence = licence} : concatMap rcTakenFrom (M.elems recipes))
      where
        recipes :: Map RecipeName Recipe
        recipes = M.restrictKeys (shRecipes (bookSheets (rsBook (dbRecipes db)))) (S.fromList [recipe | (Variant recipe _, ref) <- madeVariants (dbRecipes db), ref `elem` refs])
  where
    refs :: NonEmpty ProcessRef
    refs = memberRef <$> members

    -- Said once for a database and a licence, with the processes of each.
    together :: [TakenFrom] -> [TakenFrom]
    together = foldr joined []

    joined :: TakenFrom -> [TakenFrom] -> [TakenFrom]
    joined one others = case partition (sameSource one) others of
        (same, apart) -> one{taProcesses = NE.nub (foldl' (<>) (taProcesses one) (map taProcesses same))} : apart

    sameSource :: TakenFrom -> TakenFrom -> Bool
    sameSource = (==) `on` (\one -> one{taProcesses = NE.singleton ""})

takenSaid :: TakenFrom -> Object
takenSaid TakenFrom{taDatabase = database, taAdded = added, taProcesses = processes, taLicence = licence} =
    KM.fromList (["database" .= database, "processes" .= processes] <> catMaybes [("added" .=) <$> added, ("licence" .=) <$> lkId, ("licence_text" .=) <$> lkText, ("refuses" .=) <$> lkRefuses, ("attribution" .=) <$> lkAttribution, ("accept" .=) <$> lkAccept, ("usage" .=) <$> lkUsage])
  where
    LicenceKeys{..} = licenceKeys licence

asTable :: Grid -> FileSent
asTable grid = AsSaid (KM.fromList ["columns" .= grColumns grid, "rows" .= grRows grid])

-- | The array of a recipe that such a line is in.
listOf :: Target -> Text
listOf = \case
    Buying way _ _ -> bought way
    BuyingItself way _ -> bought way
    Exchanging Emission _ -> "emissions"
    Exchanging Resource _ -> "resources"
  where
    bought :: Taken -> Text
    bought = \case
        AsInput -> "inputs"
        AsWaste -> "wastes"

-- | The paragraphs of the descriptions, when each process has as many and each can be held.
paragraphs :: NonEmpty [Text] -> Maybe (Naming [Saying])
paragraphs texts
    | any ((/= length (NE.head texts)) . length) texts = Nothing
    | otherwise = sequenceA <$> traverse (saying "description") (transposed texts)
  where
    -- One list for each paragraph, in the order of the processes.
    transposed :: NonEmpty [Text] -> [NonEmpty Text]
    transposed (one :| others) = zipWith (:|) one (transpose others <> repeat [])

-- | What every one of these processes states of itself under one name.
sharedEntries :: NonEmpty Activity -> [Entry (NonEmpty Text)]
sharedEntries acts = [Entry kind name values | (kind, name) <- M.keys (NE.head stated), Just values <- [traverse (M.lookup (kind, name)) stated]]
  where
    stated :: NonEmpty (Map (EntryKind, Text) Text)
    stated = (\act -> M.fromList [((etKind said, etName said), value) | entry <- statedEntries act, let said = entryText entry, Right _ <- [readEntry said], Just value <- [etValue said]]) <$> acts

{- | One line, under this name, each process naming what it takes there by its key.
What is said of a line is the source of the cell that names what it takes, or of
its amount when it changes with the process.
-}
laneIn :: Variants -> Text -> Lane -> NonEmpty (Maybe Text) -> Naming Written
laneIn variants name lane keys = do
    target <- named (lnCalled line <> "_" <> role)
    amount <- if sameAmount && alike comments then pure Nothing else Just <$> named (lnCalled line)
    pure
        Written
            { wrLine = KM.fromList ["line" .= name, K.fromText role .= (if sameKey then vsCommon variants <> "." <> target else target), "amount" .= maybe (toJSON (lnAmount line)) toJSON amount, "unit" .= lnUnit line]
            , wrOwn = [Column target (fromMaybe absent <$> keys) | not sameKey] <> [Column column (formatPlain <$> amounts) | Just column <- [amount]]
            , wrShared = [Column target (NE.singleton key) | sameKey, Just key <- [asum keys]]
            , wrSources = case comments of
                Alike said -> [Source (if sameKey then vsCommon variants else vsName variants) Nothing target text | text <- said]
                Apart -> [Source (vsName variants) (Just key) column text | Just column <- [amount], (key, Just one) <- zip (toList (vsKeys variants)) (toList (laEach lane)), text <- lnSaid one]
            }
  where
    line :: Line
    line = laFirst lane

    role :: Text
    role = case lnTarget line of
        Buying{} -> "supplier"
        BuyingItself{} -> "supplier"
        Exchanging{} -> "flow"

    absent :: Text
    absent = "none: the process has no such line"

    amounts :: NonEmpty Double
    amounts = maybe 0 lnAmount <$> laEach lane

    sameAmount, sameKey :: Bool
    sameAmount = all (== NE.head amounts) amounts
    sameKey = length (nubOrd (catMaybes (toList keys))) == 1

    comments :: Comments
    comments = if all ((== lnSaid line) . lnSaid) (catMaybes (toList (laEach lane))) then Alike (lnSaid line) else Apart

    alike :: Comments -> Bool
    alike = \case
        Alike _ -> True
        Apart -> False

-- | What is said of a line: the same in every process that has it, or not.
data Comments = Alike ![Text] | Apart

-- ---------------------------------------------------------------------------
-- The tables that every model of the database shares
-- ---------------------------------------------------------------------------

-- | The key of each supplier and of each flow, and the rows to add for those that have none.
data Shared = Shared
    { sdKeys :: !(Map Target Text)
    , sdSuppliers, sdFlows :: ![[Text]]
    }

sharedRows :: Places -> Variants -> NonEmpty Member -> [Line] -> Shared
sharedRows places variants members lines' =
    Shared
        { sdKeys = M.fromList [(lnTarget line, either id fst given) | (line, given) <- keyed]
        , sdSuppliers = [new : row | (_, Right (new, Selling row)) <- keyed]
        , sdFlows = [new : row | (_, Right (new, Flowing row)) <- keyed]
        }
  where
    sheets :: Sheets
    sheets = bookSheets (heldBook places)

    keyed :: [(Line, Either Text (Text, NewRow))]
    keyed = zip lines' (snd (mapAccumL keyFor (S.fromList (map T.toLower ([one | SupplierKey one <- M.keys (shSuppliers sheets)] <> [one | FlowKey one <- M.keys (shFlows sheets)]))) lines'))

    keyFor :: Set Text -> Line -> (Set Text, Either Text (Text, NewRow))
    keyFor taken line = case rowThere (lnTarget line) of
        Just there -> (taken, Left there)
        Nothing -> let free = freshName taken (vsName variants <> "_" <> lnCalled line) in (S.insert free taken, Right (free, newRow (lnTarget line)))

    rowThere :: Target -> Maybe Text
    rowThere = \case
        Buying _ home ref -> listToMaybe [one | (SupplierKey one, row) <- M.toList (shSuppliers sheets), names home ref row]
        BuyingItself _ _ -> Nothing
        Exchanging _ flow -> listToMaybe [one | (FlowKey one, row) <- M.toList (shFlows sheets), flId row == Just flow]

    names :: SupplierHome -> ProcessRef -> SupplierRow -> Bool
    names home ref = \case
        Made variant -> variantAt home ref == Just variant
        Ordinary _ (Just found) -> SupplierId{siHome = home, siActivity = prActivity ref, siProduct = prProduct ref} == found
        Ordinary _ Nothing -> False

    newRow :: Target -> NewRow
    newRow = \case
        Exchanging _ flow -> Flowing ["", "", "", "", "", UUID.toText flow, ""]
        Buying _ home ref -> Selling (sellingRow home ref (variantAt home ref))
        BuyingItself _ ref -> Selling (sellingRow Here ref (ofVariants <$> M.lookup ref keys))

    sellingRow :: SupplierHome -> ProcessRef -> Maybe Variant -> [Text]
    sellingRow home ref = \case
        Just (Variant (RecipeName recipe) (RowKey row)) -> ["", "", "", "", "", "", recipe, row]
        Nothing -> [case home of Here -> ""; In (DatabaseName name) -> name, "", "", "", "", processRefText ref, "", ""]

    -- The variant that makes a process, of these or of the model there is. One that stays beside its copy is still what the others buy.
    variantAt :: SupplierHome -> ProcessRef -> Maybe Variant
    variantAt home ref = asum [if home == sourceHome places then ofVariants <$> M.lookup ref (M.withoutKeys keys beside) else Nothing, if home == Here then M.lookup ref ofModel else Nothing]

    ofVariants :: RowKey -> Variant
    ofVariants = Variant (RecipeName (vsName variants))

    keys :: Map ProcessRef RowKey
    keys = M.fromList (zip (map memberRef (toList members)) (toList (vsKeys variants)))

    beside :: Set ProcessRef
    beside = S.fromList [memberRef member | member <- toList members, staysBeside places (mbProcess member)]

    ofModel :: Map ProcessRef Variant
    ofModel = M.fromList [(ref, variant) | (variant, ref) <- madeVariants (dbRecipes (ldHeld (plHolding places)))]

-- | A row to add, without its key.
data NewRow = Selling ![Text] | Flowing ![Text]

-- ---------------------------------------------------------------------------
-- What the files give back
-- ---------------------------------------------------------------------------

-- | A process as the files state it, refused when they would make it under other texts.
carriedBy :: RecipeBook -> Variants -> RowKey -> Member -> Checked Activity
carriedBy book variants key member = case M.lookup (Variant (RecipeName (vsName variants)) key) (described book) of
    Just (Right said)
        | (ptName (dsTexts said), ptPlace (dsTexts said), dsProduct said) == (activityName act, activityLocation act, pmName (mbProduct member)) ->
            pure (buildActivity (dsTexts said) (dsUnit said) [commented (NE.nonEmpty (lnSaid line)) (lnExchange line) | line <- mbLines member])
    _ -> failure (memberName member <> " has a name, a place or a product that a table cannot hold")
  where
    act :: Activity
    act = bhActivity (mbProcess member)

    commented :: Maybe (NonEmpty Text) -> Exchange -> Exchange
    commented said = \case
        line@TechnosphereExchange{} -> line{techComment = comment}
        line@WasteExchange{} -> line{waComment = comment}
        line@BiosphereExchange{} -> line{bioComment = comment}
      where
        comment :: Maybe Text
        comment = T.intercalate "; " . map T.strip . toList <$> said
