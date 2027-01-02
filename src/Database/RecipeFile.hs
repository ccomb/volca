{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- |
Module      : Database.RecipeFile
Description : What the files of a process model say

A database can keep recipes, which say how a process is made, and tables, which
hold the values that change from one process to the next. This module reads
their files, and refuses what cannot mean anything, naming the file, then the
row or the line. It computes nothing.

It does not import "Types", which holds the database and so the files read here.
-}
module Database.RecipeFile (
    -- * Names
    FileName (..),
    FileKind (..),
    fileKind,
    RecipeName (..),
    TableName (..),
    ColumnName (..),
    RowKey (..),
    LineName (..),
    SupplierKey (..),
    FlowKey (..),
    DatabaseName (..),
    Variant (..),
    byRecipe,
    byVariant,

    -- * Tables
    Tables (..),
    Shape (..),
    Table (..),
    TableRow (..),
    SourceRow (..),
    readTables,
    reservedHeader,
    rowPlace,
    cellText,

    -- * Recipes
    Recipe (..),
    RecipeProduct (..),
    RecipeLine (..),
    Stated (..),
    LineTarget (..),
    Taken (..),
    Provider (..),
    NamedRow (..),
    Check (..),
    Exception (..),
    ExceptionForm (..),
    VariantLine (..),
    LineMade (..),
    linesFor,
    writtenAt,
    acceptedFor,
    isAccepted,
    EntryTemplate (..),
    TakenFrom (..),
    Template,
    fillTemplate,

    -- * The model
    RecipeBook,
    readBook,
    recipeSources,
    withRows,
    refiledBook,
    suppliersTaken,
    judge,
    emptyBook,
    bookTexts,
    bookSheets,
    Sheets (..),
    SourcedCell (..),

    -- * What the names of a recipe reach
    Found (..),
    whereIs,
    Valued (..),
    valuedBy,
    Cell (..),
    readCell,

    -- * Suppliers and flows
    SupplierHome (..),
    SupplierId (..),
    SupplierWords (..),
    SupplierRow (..),
    FlowRow (..),

    -- * Reasons a person wrote
    CellReason,
    cellReason,
    cellReasonText,
    rowColumn,
) where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData (..))
import Control.Monad (unless, (>=>))
import Data.Aeson (FromJSON (..), FromJSONKey, ToJSON (..), ToJSONKey)
import Data.Bifunctor (first)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (fold, toList)
import Data.Functor.Contravariant (contramap)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (find, mapAccumL, sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.OpenApi (ToSchema (..))
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Store (Store (..))
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import GHC.Generics (Generic)
import TOML (Value, renderTOMLError)
import qualified TOML

import Amount (readAmount)
import Data.CsvText (AtLine (..), CsvText, csvHeader, csvRows, readCsv, setCells, showCsv, withColumn, withoutMark)
import Data.Indexing (collisions, groupInOrder, repeated)
import Data.Validation (Validation (..), andThen, failure, refusing, toEither)
import Database.EntryKind (EntryKind, kindName)
import Expr (CellRef (..), FormulaOf (..), RecipeLeaf (..), Unsettled (..), describeRefusal, describeUnsettled, functionNames, readRecipeFormula)
import Licence (Licence, LicenceKeys (..), licenceFromKeys)

-- | A file of the model, @chain.csv@ or @farm.toml@.
newtype FileName = FileName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store, ToJSONKey, FromJSONKey)

-- | A recipe is named by its file, so that its title can be corrected without breaking what buys from it.
newtype RecipeName = RecipeName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store, ToJSONKey, FromJSONKey)

newtype TableName = TableName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

newtype ColumnName = ColumnName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

-- | What names a row: its key, or its number in a list.
newtype RowKey = RowKey Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store, ToJSONKey, FromJSONKey)

-- | What names a line within its recipe. The process it makes does not carry it.
newtype LineName = LineName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

-- | What a cell writes to name a row of @suppliers.csv@.
newtype SupplierKey = SupplierKey Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

-- | What a cell writes to name a row of @flows.csv@.
newtype FlowKey = FlowKey Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

newtype DatabaseName = DatabaseName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store, ToJSON, FromJSON)

-- | One recipe computed for one row of the table that gives its variants: at most one process.
data Variant = Variant
    { vrRecipe :: !RecipeName
    , vrKey :: !RowKey
    }
    deriving (Eq, Ord, Show)

-- | What each variant has, under its recipe then its row.
byRecipe :: Map Variant a -> Map RecipeName (Map RowKey a)
byRecipe held = M.fromListWith M.union [(vrRecipe variant, M.singleton (vrKey variant) one) | (variant, one) <- M.toList held]

byVariant :: Map RecipeName (Map RowKey a) -> Map Variant a
byVariant held = M.fromList [(Variant recipe row, one) | (recipe, rows) <- M.toList held, (row, one) <- M.toList rows]

-- | Why something is left out, or added: a text its author wrote, and never a blank one.
newtype CellReason = CellReason Text
    deriving newtype (Eq, Ord, Show)

cellReason :: Text -> Maybe CellReason
cellReason text = case T.strip text of
    "" -> Nothing
    said -> Just (CellReason said)

cellReasonText :: CellReason -> Text
cellReasonText (CellReason said) = said

-- | How the rows of a table are named, which its columns and its rows tell.
data Shape
    = -- | One column bears the name of the table, and names each row.
      Keyed
    | -- | As many rows as needed, each with a number.
      Listed
    | -- | A single row, which holds for every variant. Read as a list, it is a list of one.
      Everywhere
    deriving (Eq, Show)

data Table = Table
    { tbShape :: !Shape
    , tbColumns :: ![ColumnName]
    , tbRows :: ![TableRow]
    }
    deriving (Eq, Show)

data TableRow = TableRow
    { trName :: !RowKey
    , trCells :: !(Map ColumnName Text)
    }
    deriving (Eq, Show)

-- | Where a supplier was found: in the database that holds the model, or in one it buys from.
data SupplierHome = Here | In !DatabaseName
    deriving (Eq, Ord, Show, Generic, NFData, Store)

-- | On the wire, the name of the database, and null for the one that holds the model.
instance ToJSON SupplierHome where
    toJSON = \case
        Here -> toJSON (Nothing :: Maybe DatabaseName)
        In name -> toJSON name

instance FromJSON SupplierHome where
    parseJSON = fmap (maybe Here In) . parseJSON

instance ToSchema SupplierHome where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Text)

data SupplierId = SupplierId
    { siHome :: !SupplierHome
    , siActivity :: !UUID
    , siProduct :: !UUID
    }
    deriving (Eq, Ord, Show)

-- | A supplier in words, kept beside its identifier: once that one is gone, they say what was lost.
data SupplierWords = SupplierWords
    { swProcess, swPlace, swProduct, swUnit :: !Text
    , swDatabase :: !SupplierHome
    }
    deriving (Eq, Show)

data SupplierRow
    = -- | A process, with its identifier once it has been found.
      Ordinary !SupplierWords !(Maybe SupplierId)
    | -- | A process this model makes.
      Made !Variant
    deriving (Eq, Show)

data FlowRow = FlowRow
    { flName, flCompartment, flSubcompartment, flUnit, flCas :: !Text
    , flId :: !(Maybe UUID)
    , flNew :: !(Maybe CellReason)
    -- ^ Why it has to be created. Writing it is how a person confirms a new flow.
    }
    deriving (Eq, Show)

-- | A row of @sources.csv@, whose other names are looked for once every table is read.
data SourceRow = SourceRow
    { srLine :: !Int
    , srTable, srRow, srColumn, srSource :: !Text
    }
    deriving (Eq, Show)

-- | The tables a model is free to name, and the three the engine reads by itself.
data Tables = Tables
    { tsTables :: !(Map TableName Table)
    , tsSuppliers :: !(Map SupplierKey SupplierRow)
    , tsFlows :: !(Map FlowKey FlowRow)
    , tsSources :: ![SourceRow]
    }
    deriving (Eq, Show)

-- | What is wrong, kept with its file so that what is wrong in one file is said together.
data Problem = Problem
    { pbFile :: !FileName
    , pbSaid :: !Text
    }

type Checked = Validation (NonEmpty Problem)

inFile :: FileName -> Text -> Problem
inFile file@(FileName name) said = Problem file (name <> ": " <> said)

-- | What is wrong at one place of a file: a row, or a line of a recipe.
inFileAt :: FileName -> Text -> Text -> Problem
inFileAt file@(FileName name) place said = Problem file (name <> ", " <> place <> ": " <> said)

described :: Checked a -> Either (NonEmpty Text) a
described = either (Left . NE.nub . fmap pbSaid . NE.sortWith pbFile) Right . toEither

{- | The databases that the recipes among these files were made from. They are
files the engine wrote, which it read first: one it no longer reads is of an
older form, from before a recipe named any.
-}
recipeSources :: Map FileName Text -> [TakenFrom]
recipeSources files = concat [rcTakenFrom recipe | (file, text) <- M.toList files, Just (TomlFile name) <- [fileKind file], Right recipe <- [described (checkedRecipe name text)]]

readTables :: Map FileName Text -> Either (NonEmpty Text) Tables
readTables = described . checkedTables

checkedTables :: Map FileName Text -> Checked Tables
checkedTables files = checkedNames (M.keys files) *> (Tables <$> free <*> suppliers <*> flows <*> sources)
  where
    texts :: Map TableName Text
    texts = M.fromList [(name, text) | (file, text) <- M.toList files, Just (CsvFile name) <- [fileKind file]]

    free :: Checked (Map TableName Table)
    free = M.traverseWithKey (\name text -> checkedSheet name text `andThen` tableOf name) (texts `M.withoutKeys` M.keysSet reservedColumns)

    suppliers :: Checked (Map SupplierKey SupplierRow)
    suppliers = reserved M.empty "suppliers" (\sheet -> tableOf "suppliers" sheet `andThen` byKey SupplierKey supplierRow)

    flows :: Checked (Map FlowKey FlowRow)
    flows = reserved M.empty "flows" (\sheet -> tableOf "flows" sheet `andThen` byKey FlowKey flowRow)

    sources :: Checked [SourceRow]
    sources = reserved [] "sources" (\(Sheet _ rows) -> pure (map sourceRow rows))

    -- What a table the engine reads says, or what its absence stands for.
    reserved :: a -> TableName -> (Sheet -> Checked a) -> Checked a
    reserved absent name reading = maybe (pure absent) (\text -> checkedSheet name text `andThen` reading) (M.lookup name texts)

    byKey :: (Ord key) => (Text -> key) -> (TableRow -> Checked row) -> Table -> Checked (Map key row)
    byKey key reading table = M.fromList <$> traverse (\row -> (,) (key (rowText (trName row))) <$> reading row) (tbRows table)

-- | The columns of the tables the engine reads by itself. All are written, and no other.
reservedColumns :: Map TableName [ColumnName]
reservedColumns =
    M.fromList
        [ ("suppliers", ["suppliers", "database", "process", "place", "product", "unit", "id", "recipe", "variant"])
        , ("flows", ["flows", "name", "compartment", "subcompartment", "unit", "cas", "id", "new"])
        , ("sources", ["table", "row", "column", "unit", "source"])
        ]

-- | The first line of a table the engine reads by itself, empty for any other table.
reservedHeader :: TableName -> Text
reservedHeader name = T.intercalate "," [column | ColumnName column <- fold (M.lookup name reservedColumns)]

data FileKind = CsvFile !TableName | TomlFile !RecipeName

fileKind :: FileName -> Maybe FileKind
fileKind (FileName name) = case (T.stripSuffix ".csv" name, T.stripSuffix ".toml" name) of
    (Just base, _) | isName base -> Just (CsvFile (TableName base))
    (_, Just base) | isName base -> Just (TomlFile (RecipeName base))
    _ -> Nothing

tableFile :: TableName -> FileName
tableFile (TableName name) = FileName (name <> ".csv")

-- | A name a formula can write.
isName :: Text -> Bool
isName name = case T.uncons name of
    Just (start, rest) -> (letter start || start == '_') && T.all (\c -> letter c || isDigit c || c == '_') rest
    Nothing -> False
  where
    letter :: Char -> Bool
    letter c = isAsciiLower c || isAsciiUpper c

checkedNames :: [FileName] -> Checked ()
checkedNames files = refusing (unreadable <> alike <> respelt) ()
  where
    unreadable, alike, respelt :: [Problem]
    unreadable = [inFile file "a file is named with letters, digits and _, then .csv or .toml" | file <- files, Nothing <- [fileKind file]]
    alike = [Problem (FileName one) (oneSpelling one other) | (one, other) <- sameButCase [name | FileName name <- files]]
    -- One of the tables the engine reads, which a capital would make a table like any other.
    respelt =
        [ inFile file ("name it " <> read')
        | file@(FileName name) <- files
        , FileName read' <- map tableFile (M.keys reservedColumns)
        , name /= read'
        , T.toCaseFold name == T.toCaseFold read'
        , FileName read' `notElem` files
        ]

-- | Names a reader would take for one another, by twos.
sameButCase :: [Text] -> [(Text, Text)]
sameButCase names = [(one, other) | (_, one :| other : _) <- collisions [(T.toCaseFold name, name) | name <- names]]

oneSpelling :: Text -> Text -> Text
oneSpelling one other = one <> " and " <> other <> " differ only by case"

-- | The columns of a table and its rows, not yet named.
data Sheet = Sheet ![ColumnName] ![AtLine (Map ColumnName Text)]

checkedSheet :: TableName -> Text -> Checked Sheet
checkedSheet name text = case readCsv text of
    Left why -> failure (inFile file why)
    Right csv ->
        let columns = map ColumnName (csvHeader csv)
         in refusing (map (inFile file) (headerProblems name (csvHeader csv))) (Sheet columns (map (fmap (M.fromList . zip columns)) (csvRows csv)))
  where
    file = tableFile name

headerProblems :: TableName -> [Text] -> [Text]
headerProblems name header = case M.lookup name reservedColumns of
    Nothing -> twice <> map (uncurry oneSpelling) (sameButCase (nubOrd header)) <> ["a column is named with letters, digits and _, not " <> column | column <- header, not (isName column)]
    Just columns ->
        twice
            <> ["the column " <> column <> " is missing" | ColumnName column <- columns, column `notElem` header]
            <> ["unknown column " <> column | column <- header, ColumnName column `notElem` columns]
  where
    twice :: [Text]
    twice = ["two columns are named " <> column | column <- repeated header]

tableOf :: TableName -> Sheet -> Checked Table
tableOf name@(TableName own) (Sheet columns rows)
    | ColumnName own `elem` columns = Table Keyed columns <$> keyed
    | [_] <- rows, rowColumn `notElem` columns = Table Everywhere columns <$> numbered file rows
    | otherwise = Table Listed columns <$> numbered file rows
  where
    file = tableFile name

    keyed :: Checked [TableRow]
    keyed = traverse key rows `andThen` \read' -> refusing [inFile file ("two rows are named " <> twice) | RowKey twice <- repeated (map trName read')] read'

    key :: AtLine (Map ColumnName Text) -> Checked TableRow
    key (AtLine line cells) = case cellText (ColumnName own) cells of
        "" -> failure (inFileAt file (onLine line) (own <> " is empty"))
        written -> pure (TableRow (RowKey written) cells)

-- | The column that numbers the rows of a list.
rowColumn :: ColumnName
rowColumn = "row"

-- | The rows of a list, each under its number. Those that have none take the numbers after the largest.
numbered :: FileName -> [AtLine (Map ColumnName Text)] -> Checked [TableRow]
numbered file rows = traverse given rows `andThen` \numbers -> refusing [inFile file ("two rows are numbered " <> shown twice) | twice <- repeated (catMaybes numbers)] (named numbers)
  where
    given :: AtLine (Map ColumnName Text) -> Checked (Maybe Integer)
    given (AtLine line cells) = case cellText rowColumn cells of
        "" -> pure Nothing
        written -> maybe (failure (inFileAt file (onLine line) ("row is " <> written <> ", which is not a whole number"))) (pure . Just) (wholeNumber written)

    named :: [Maybe Integer] -> [TableRow]
    named numbers = zipWith (\number row -> TableRow (RowKey (shown number)) (alHeld row)) (snd (mapAccumL next (foldl' max 0 (catMaybes numbers)) numbers)) rows

    next :: Integer -> Maybe Integer -> (Integer, Integer)
    next lastOne = maybe (lastOne + 1, lastOne + 1) (lastOne,)

    shown :: Integer -> Text
    shown = T.pack . show

wholeNumber :: Text -> Maybe Integer
wholeNumber written = case TR.decimal written of
    Right (number, "") -> Just number
    _ -> Nothing

onLine :: Int -> Text
onLine line = "line " <> T.pack (show line)

cellText :: ColumnName -> Map ColumnName Text -> Text
cellText = M.findWithDefault ""

rowText :: RowKey -> Text
rowText (RowKey name) = name

supplierRow :: TableRow -> Checked SupplierRow
supplierRow row = case (cell "recipe", cell "variant") of
    ("", "")
        | T.null (cell "id") && T.null (cell "process") -> refuse "names no process"
        | otherwise -> Ordinary supplier <$> identifier
    (recipe, variant)
        | not (all (T.null . cell) ["database", "process", "place", "product", "unit", "id"]) -> refuse "names both a process and a variant"
        | T.null variant -> refuse "names a recipe without its variant"
        | T.null recipe -> refuse "names a variant without its recipe"
        | otherwise -> pure (Made (Variant (RecipeName recipe) (RowKey variant)))
  where
    cell :: ColumnName -> Text
    cell column = cellText column (trCells row)

    refuse :: Text -> Checked a
    refuse = failure . inFileAt "suppliers.csv" (rowText (trName row))

    home :: SupplierHome
    home = if T.null (cell "database") then Here else In (DatabaseName (cell "database"))

    supplier :: SupplierWords
    supplier = SupplierWords{swProcess = cell "process", swPlace = cell "place", swProduct = cell "product", swUnit = cell "unit", swDatabase = home}

    identifier :: Checked (Maybe SupplierId)
    identifier = case T.splitOn "_" (cell "id") of
        [""] -> pure Nothing
        [activity, produced] | Just found <- SupplierId home <$> UUID.fromText activity <*> UUID.fromText produced -> pure (Just found)
        _ -> refuse "id is not the identifier of a process"

flowRow :: TableRow -> Checked FlowRow
flowRow row
    | T.null (cell "id") && T.null (cell "name") = refuse "names no flow"
    | otherwise = (\found -> FlowRow{flName = cell "name", flCompartment = cell "compartment", flSubcompartment = cell "subcompartment", flUnit = cell "unit", flCas = cell "cas", flId = found, flNew = cellReason (cell "new")}) <$> identifier
  where
    cell :: ColumnName -> Text
    cell column = cellText column (trCells row)

    refuse :: Text -> Checked a
    refuse = failure . inFileAt "flows.csv" (rowText (trName row))

    identifier :: Checked (Maybe UUID)
    identifier = case cell "id" of
        "" -> pure Nothing
        written -> maybe (refuse "id is not the identifier of a flow") (pure . Just) (UUID.fromText written)

sourceRow :: AtLine (Map ColumnName Text) -> SourceRow
sourceRow (AtLine line cells) = SourceRow{srLine = line, srTable = cell "table", srRow = cell "row", srColumn = cell "column", srSource = cell "source"}
  where
    cell :: ColumnName -> Text
    cell column = cellText column cells

{- | A text with holes, @seed cotton production, {chain}@. A hole shows a cell
of the variant as it is written, and never a computed value: the rounding would
have to be said too.
-}
newtype Template = Template [Piece]
    deriving (Eq, Show)

data Piece = Plain !Text | Hole !ColumnName
    deriving (Eq, Show)

fillTemplate :: (Applicative f) => (ColumnName -> f Text) -> Template -> f Text
fillTemplate shown (Template pieces) = T.concat <$> traverse (\case Plain text -> pure text; Hole column -> shown column) pieces

holes :: Template -> [ColumnName]
holes (Template pieces) = [column | Hole column <- pieces]

-- | How a process is written once for all the rows of a table.
data Recipe = Recipe
    { rcTitle :: !Text
    , rcVariants :: !TableName
    , rcProcess, rcPlace :: !Template
    , rcProduct :: !RecipeProduct
    , rcDescription :: ![Template]
    , rcEntries :: ![EntryTemplate]
    , rcComputed :: !(Map Text (FormulaOf RecipeLeaf))
    , rcLines :: ![RecipeLine]
    , rcChecks :: ![Check]
    , rcExceptions :: ![Exception]
    , rcTakenFrom :: ![TakenFrom]
    }
    deriving (Eq, Show)

{- | A database whose processes a recipe was made from. The recipe holds their
amounts, so sharing it is asked of the licence of that database, which is
recorded here for when it is gone.
-}
data TakenFrom = TakenFrom
    { taDatabase :: !DatabaseName
    , taAdded :: !(Maybe Text)
    -- ^ When its engine added it, which tells it from another that has its name.
    , taProcesses :: !(NonEmpty Text)
    , taLicence :: !Licence
    }
    deriving (Eq, Show)

-- | Something a process says of itself, read by @Database.ActivityEntry@.
data EntryTemplate = EntryTemplate
    { enKind :: !EntryKind
    , enName :: !Text
    , enValue :: !Template
    }
    deriving (Eq, Show)

data RecipeProduct = RecipeProduct
    { rpName :: !Template
    , rpAmount :: !Double
    -- ^ Never zero, and negative when the process treats what its consumers hand over.
    , rpUnit :: !Text
    }
    deriving (Eq, Show)

data RecipeLine = RecipeLine
    { rlName :: !LineName
    , rlForEach :: !(Maybe TableName)
    , rlTarget :: !LineTarget
    , rlAmount :: !Stated
    , rlUnit :: !Text
    }
    deriving (Eq, Show)

-- | An amount as a recipe states it.
data Stated = Stated
    { stText :: !(Maybe Text)
    -- ^ The formula as it is written; 'Nothing' where a number stands in its place.
    , stFormula :: !(FormulaOf RecipeLeaf)
    }
    deriving (Eq, Show)

data LineTarget
    = Buys !Taken !Provider
    | Emits !(NamedRow FlowKey)
    | Draws !(NamedRow FlowKey)
    deriving (Eq, Show)

-- | How a row of the suppliers or of the flows is named: by a cell in a recipe, by its key in an exception.
data NamedRow key = InCell !CellRef | ByKey !key
    deriving (Eq, Show)

-- | What is bought, or a waste handed to its treatment.
data Taken = AsInput | AsWaste
    deriving (Eq, Ord, Show)

data Provider
    = FromSupplier !(NamedRow SupplierKey)
    | -- | A process of this model: of the same variant, or of the one a column names.
      FromRecipe !RecipeName !(Maybe ColumnName)
    deriving (Eq, Show)

-- | Two values that must agree for a variant to be made.
data Check = Check
    { ckKey, ckTitle :: !Text
    , ckLeft, ckRight :: !(FormulaOf RecipeLeaf)
    , ckWithin :: !Double
    }
    deriving (Eq, Show)

-- | Where one variant departs from its recipe, and why.
data Exception = Exception
    { exVariant :: !RowKey
    , exForm :: !ExceptionForm
    , exReason :: !CellReason
    }
    deriving (Eq, Show)

data ExceptionForm
    = -- | The line of this name, as it is for the variant.
      Replaces !RecipeLine
    | Removes !LineName
    | Adds !RecipeLine
    | -- | The check of this key, and the value admitted for its left side.
      Accepts !Text !Double
    deriving (Eq, Show)

-- | A line as it is for one variant, and what made it so.
data VariantLine = VariantLine
    { vlLine :: !RecipeLine
    , vlMade :: !LineMade
    }
    deriving (Eq, Show)

data LineMade
    = AsWritten
    | -- | The line of the recipe, and the exception that changes some of its parts.
      ReplacedBy !RecipeLine !Exception
    | AddedBy !Exception
    deriving (Eq, Show)

{- | Where one part of a line is written, as its faults say it: in the exception
only when the exception changed that part.
-}
writtenAt :: (Eq part) => (RecipeLine -> part) -> VariantLine -> Text
writtenAt part one = case vlMade one of
    AsWritten -> linePlace (vlLine one)
    ReplacedBy before why
        | part before == part (vlLine one) -> linePlace before
        | otherwise -> exceptionPlace why
    AddedBy why -> exceptionPlace why

linePlace :: RecipeLine -> Text
linePlace line = "line " <> lineText (rlName line)

exceptionPlace :: Exception -> Text
exceptionPlace one = "exception " <> rowText (exVariant one) <> ", " <> exceptionSubject (exForm one)

linesFor :: Recipe -> RowKey -> [VariantLine]
linesFor recipe variant = concatMap kept (rcLines recipe) <> [VariantLine line (AddedBy one) | one@Exception{exForm = Adds line} <- own]
  where
    own :: [Exception]
    own = filter ((== variant) . exVariant) (rcExceptions recipe)

    kept :: RecipeLine -> [VariantLine]
    kept line = fromMaybe [VariantLine line AsWritten] (listToMaybe (mapMaybe (excepted line) own))

    excepted :: RecipeLine -> Exception -> Maybe [VariantLine]
    excepted before one = case exForm one of
        Replaces line | rlName line == rlName before -> Just [VariantLine line (ReplacedBy before one)]
        Removes line | line == rlName before -> Just []
        Replaces _ -> Nothing
        Removes _ -> Nothing
        Adds _ -> Nothing
        Accepts _ _ -> Nothing

-- | The value admitted for a check of this key, for one variant.
acceptedFor :: Recipe -> RowKey -> Text -> Maybe Double
acceptedFor recipe variant key = listToMaybe [value | Exception{exVariant = row, exForm = Accepts check value} <- rcExceptions recipe, row == variant, check == key]

-- | A part of a TOML file, with how what is wrong in it is said.
data Part = Part
    { ptSays :: Text -> Problem
    , ptValues :: !TOML.Table
    }

-- | A value of a part, or why it is not one: the words that follow its key.
type Reader a = Value -> Either Text a

needed :: Reader a -> Text -> Part -> Checked a
needed reader key part = optional reader key part `andThen` maybe (failure (ptSays part (key <> " is missing"))) pure

optional :: Reader a -> Text -> Part -> Checked (Maybe a)
optional reader key part = traverse (valueOf reader key part) (M.lookup key (ptValues part))

valueOf :: Reader a -> Text -> Part -> Value -> Checked a
valueOf reader key part = either (failure . ptSays part . (key <>)) pure . reader

onlyKeys :: [Text] -> Part -> Checked ()
onlyKeys keys part = refusing [ptSays part ("unknown key " <> key) | key <- M.keys (ptValues part), key `notElem` keys] ()

textValue :: Reader Text
textValue = \case
    TOML.String text
        | T.null (T.strip text) -> Left " is empty"
        | otherwise -> Right (T.strip text)
    _ -> Left " is not a text"

numberValue :: Reader Double
numberValue = \case
    TOML.Integer n -> Right (fromInteger n)
    TOML.Float x | not (isNaN x || isInfinite x) -> Right x
    _ -> Left " is not a number"

trueValue :: Reader ()
trueValue = \case
    TOML.Boolean True -> Right ()
    _ -> Left " is not true"

reasonValue :: Reader CellReason
reasonValue = textValue >=> maybe (Left " is empty") Right . cellReason

tableValue :: Reader TOML.Table
tableValue = \case
    TOML.Table table -> Right table
    _ -> Left " is not a table"

listValue :: Reader a -> Reader [a]
listValue reader = \case
    TOML.Array values -> traverse reader values
    _ -> Left " is not a list"

templateValue :: Reader Template
templateValue = textValue >=> fmap Template . pieces
  where
    pieces :: Text -> Either Text [Piece]
    pieces text = case T.breakOn "{" text of
        (before, "") -> (plain before <>) <$> closing before
        (before, opened) -> do
            _ <- closing before
            let (name, rest) = T.breakOn "}" (T.drop 1 opened)
            if T.null rest || T.any (== '{') name
                then Left " has a brace that is not closed"
                else (\after -> plain before <> [Hole (ColumnName (T.strip name))] <> after) <$> pieces (T.drop 1 rest)

    closing :: Text -> Either Text [Piece]
    closing text = if T.any (== '}') text then Left " closes a brace that is not open" else Right []

    plain :: Text -> [Piece]
    plain text = [Plain text | not (T.null text)]

-- | A formula, or a number written as one.
formulaValue :: Reader (FormulaOf RecipeLeaf)
formulaValue = \case
    TOML.String text -> first ((" does not read: " <>) . describeRefusal) (readRecipeFormula text)
    number -> either (const (Left " is not a formula")) (Right . Literal) (numberValue number)

statedValue :: Reader Stated
statedValue value = Stated (either (const Nothing) Just (textValue value)) <$> formulaValue value

cellValue :: Reader CellRef
cellValue =
    textValue >=> \text -> case T.splitOn "." text of
        [column] | isName column -> Right (OwnColumn column)
        [table, column] | isName table, isName column -> Right (TableColumn table column)
        _ -> Left " names no cell: write a column, or table.column"

checkedRecipe :: RecipeName -> Text -> Checked Recipe
checkedRecipe name text = case TOML.decode text of
    Left err -> failure (inFile (recipeFile name) (T.strip (renderTOMLError err)))
    Right values -> recipeOf name (Part (inFile (recipeFile name)) values)

recipeOf :: RecipeName -> Part -> Checked Recipe
recipeOf name part =
    onlyKeys (["name", "variants", "process", "place", "product", "description", "computed", "checks", "exceptions", "taken_from"] <> map kindName entryKinds <> map lkArray lineKinds) part
        *> (recipe `andThen` distinct `andThen` excepted)
  where
    file = recipeFile name

    recipe :: Checked Recipe
    recipe =
        Recipe
            <$> needed textValue "name" part
            <*> (TableName <$> needed textValue "variants" part)
            <*> needed templateValue "process" part
            <*> needed templateValue "place" part
            <*> (needed tableValue "product" part `andThen` productOf . Part (inFileAt file "product"))
            <*> (fold <$> optional (listValue templateValue) "description" part)
            <*> (concat <$> traverse entriesOf entryKinds)
            <*> computed
            <*> (concat <$> traverse (\kind -> partsOf (calledBy "line") (lkArray kind) (lineOf kind)) lineKinds)
            <*> partsOf (calledBy "check") "checks" checkOf
            <*> pure []
            <*> partsOf (calledBy "database") "taken_from" takenFrom

    distinct :: Recipe -> Checked Recipe
    distinct made = refusing (named "lines" [line | LineName line <- map rlName (rcLines made)] <> named "checks" (map ckKey (rcChecks made))) made

    named :: Text -> [Text] -> [Problem]
    named what names = [inFile file ("two " <> what <> " are named " <> twice) | twice <- repeated names]

    -- Read once the lines are, since an exception says only what it changes of one.
    excepted :: Recipe -> Checked Recipe
    excepted made =
        partsOf calledException "exceptions" (exceptionOf made) `andThen` \found ->
            refusing [inFile file ("two exceptions are made for " <> variant <> " to the " <> what) | (RowKey variant, what) <- repeated [(exVariant one, changes (exForm one)) | one <- found]] made{rcExceptions = found}

    changes :: ExceptionForm -> Text
    changes made = (if isAccepted made then "check " else "line ") <> exceptionSubject made

    productOf :: Part -> Checked RecipeProduct
    productOf made =
        onlyKeys ["name", "amount", "unit"] made
            *> (RecipeProduct <$> needed templateValue "name" made <*> (needed numberValue "amount" made `andThen` amount) <*> needed textValue "unit" made)

    amount :: Double -> Checked Double
    amount x = refusing [inFile file "the amount of the product is 0" | x == 0] x

    entriesOf :: EntryKind -> Checked [EntryTemplate]
    entriesOf kind =
        optional tableValue (kindName kind) part `andThen` \entries ->
            let values = fold entries
             in M.elems <$> M.traverseWithKey (\entry -> fmap (EntryTemplate kind entry) . valueOf templateValue entry (Part (inFileAt file (kindName kind)) values)) values

    computed :: Checked (Map Text (FormulaOf RecipeLeaf))
    computed =
        optional tableValue "computed" part `andThen` \values ->
            refusing [inFile file ("a computed value is named with letters, digits and _, not " <> value) | value <- M.keys (fold values), not (isName value)] ()
                *> refusing [inFile file (oneSpelling one other) | (one, other) <- sameButCase (M.keys (fold values))] ()
                *> M.traverseWithKey (\value -> valueOf formulaValue value part) (fold values)

    -- The tables of an array, each said by its name once it has one.
    partsOf :: (TOML.Table -> Maybe Text) -> Text -> (Part -> Checked a) -> Checked [a]
    partsOf called key reading =
        optional (listValue tableValue) key part `andThen` \values ->
            sequenceA
                [ reading (Part (inFileAt file (fromMaybe (key <> " " <> T.pack (show n)) (called table))) table)
                | (n, table) <- zip [1 :: Int ..] (fold values)
                ]

    calledBy :: Text -> TOML.Table -> Maybe Text
    calledBy naming = fmap ((naming <> " ") <>) . textIn naming

    calledException :: TOML.Table -> Maybe Text
    calledException table = (\variant -> "exception " <> variant <> foldMap (", " <>) (textIn "line" table <|> textIn "check" table)) <$> textIn "variant" table

    textIn :: Text -> TOML.Table -> Maybe Text
    textIn key = M.lookup key >=> either (const Nothing) Just . textValue

-- | The lists a process can state of itself.
entryKinds :: [EntryKind]
entryKinds = [minBound .. maxBound]

takenFrom :: Part -> Checked TakenFrom
takenFrom part =
    onlyKeys ["database", "added", "processes", "licence", "licence_text", "refuses", "attribution", "accept", "usage"] part
        *> ( TakenFrom . DatabaseName
                <$> needed textValue "database" part
                <*> optional textValue "added" part
                <*> (needed (listValue textValue) "processes" part `andThen` (maybe (failure (ptSays part "processes is empty")) pure . NE.nonEmpty))
                <*> (keys `andThen` (either (failure . ptSays part) pure . licenceFromKeys))
           )
  where
    keys :: Checked LicenceKeys
    keys =
        LicenceKeys
            <$> optional textValue "licence" part
            <*> optional verbatim "licence_text" part
            <*> optional (listValue textValue) "refuses" part
            <*> optional boolValue "attribution" part
            <*> optional boolValue "accept" part
            <*> optional textValue "usage" part

    -- A licence is shown as its author wrote it, blanks included.
    verbatim :: Reader Text
    verbatim = \case
        TOML.String text -> Right text
        _ -> Left " is not a text"

    boolValue :: Reader Bool
    boolValue = \case
        TOML.Boolean b -> Right b
        _ -> Left " is neither true nor false"

checkOf :: Part -> Checked Check
checkOf part =
    onlyKeys ["check", "name", "left", "right", "within"] part
        *> (Check <$> needed textValue "check" part <*> needed textValue "name" part <*> needed formulaValue "left" part <*> needed formulaValue "right" part <*> (needed numberValue "within" part `andThen` within))
  where
    within :: Double -> Checked Double
    within x = refusing [ptSays part "within is below 0" | x < 0] x

-- | One exception to a recipe whose lines and checks are read.
exceptionOf :: Recipe -> Part -> Checked Exception
exceptionOf recipe part =
    onlyKeys (["variant", "line", "check", "reason"] <> map fst forms) part
        *> (Exception <$> (RowKey <$> needed textValue "variant" part) <*> form <*> needed reasonValue "reason" part)
  where
    form :: Checked ExceptionForm
    form = case filter (has . fst) forms of
        _ | has "line" && has "check" -> refuse "names both a line and a check"
        [] -> refuse "says neither replace, remove, add nor accept"
        [(_, reading)] -> reading
        several -> refuse ("says " <> T.intercalate " and " (map fst several) <> ": an exception does one thing")

    forms :: [(Text, Checked ExceptionForm)]
    forms =
        [ ("replace", (,) <$> existing <*> needed tableValue "replace" part `andThen` \(line, said) -> Replaces <$> replaced line (inside said))
        , ("remove", Removes . rlName <$> existing <* needed trueValue "remove" part)
        , ("add", (,) <$> new <*> needed tableValue "add" part `andThen` \(name, said) -> Adds <$> added name (inside said))
        , ("accept", Accepts <$> check <*> needed numberValue "accept" part)
        ]

    inside :: TOML.Table -> Part
    inside values = part{ptValues = values}

    named :: Checked LineName
    named = LineName <$> needed textValue "line" part

    existing :: Checked RecipeLine
    existing =
        named `andThen` \name -> case find ((== name) . rlName) (rcLines recipe) of
            Nothing -> refuse ("no line is named " <> lineText name)
            Just line -> maybe (pure line) (\list -> refuse ("this line is repeated over " <> csvName list <> ": say the difference in its rows")) (rlForEach line)

    new :: Checked LineName
    new = named `andThen` \name -> refusing [ptSays part "the recipe has a line of this name" | name `elem` map rlName (rcLines recipe)] name

    check :: Checked Text
    check =
        needed textValue "check" part `andThen` \key -> case find ((== key) . ckKey) (rcChecks recipe) of
            Nothing -> refuse ("no check is named " <> key)
            Just one -> refusing [ptSays part "the left side of this check reads no column, so that an accepted value would always pass: turn its two sides round" | not (readsColumn (rcComputed recipe) (ckLeft one))] key

    has :: Text -> Bool
    has key = M.member key (ptValues part)

    refuse :: Text -> Checked a
    refuse = failure . ptSays part

-- | Whether a formula reads a table, through the values its recipe computes too, each followed once however often it is named.
readsColumn :: Map Text (FormulaOf RecipeLeaf) -> FormulaOf RecipeLeaf -> Bool
readsColumn computed formula = follow S.empty [formula]
  where
    follow :: Set Text -> [FormulaOf RecipeLeaf] -> Bool
    follow _ [] = False
    follow met (one : others) = any readsTable one || follow (met <> named) (mapMaybe (`M.lookup` computed) (S.toList named) <> others)
      where
        named :: Set Text
        named = S.fromList [name | Cell (OwnColumn name) <- toList one] `S.difference` met

    readsTable :: RecipeLeaf -> Bool
    readsTable = \case
        Cell (OwnColumn name) -> name `M.notMember` computed
        Cell (TableColumn _ _) -> True
        Total _ _ -> True

-- | A line once what an exception says of it stands in place of what the recipe says.
replaced :: RecipeLine -> Part -> Checked RecipeLine
replaced line part =
    onlyKeys ["supplier", "flow", "amount", "unit"] part
        *> refusing [ptSays part "replace says nothing: give supplier, flow, amount or unit" | M.null (ptValues part)] ()
        *> ((\target amount unit -> line{rlTarget = target, rlAmount = fromMaybe (rlAmount line) amount, rlUnit = fromMaybe (rlUnit line) unit}) <$> target' <*> optional statedValue "amount" part <*> optional textValue "unit" part)
  where
    target' :: Checked LineTarget
    target' = case rlTarget line of
        Buys taken provider -> refusing [ptSays part "this line takes a supplier, not a flow" | has "flow"] () *> (Buys taken . maybe provider (FromSupplier . ByKey . SupplierKey) <$> optional textValue "supplier" part)
        Emits flow -> Emits <$> anotherFlow flow
        Draws flow -> Draws <$> anotherFlow flow

    anotherFlow :: NamedRow FlowKey -> Checked (NamedRow FlowKey)
    anotherFlow flow = refusing [ptSays part "this line takes a flow, not a supplier" | has "supplier"] () *> (maybe flow (ByKey . FlowKey) <$> optional textValue "flow" part)

    has :: Text -> Bool
    has key = M.member key (ptValues part)

-- | A line that one variant has and its recipe does not.
added :: LineName -> Part -> Checked RecipeLine
added name part =
    needed textValue "kind" part `andThen` \kind -> case find ((== kind) . lkOne) lineKinds of
        Nothing -> failure (ptSays part ("kind is " <> kind <> ": write input, waste, emission or resource"))
        Just found ->
            onlyKeys ["kind", lkNamedBy found, "amount", "unit"] part
                *> ((\reached amount unit -> RecipeLine{rlName = name, rlForEach = Nothing, rlTarget = reached, rlAmount = amount, rlUnit = unit}) . lkNamed found <$> needed textValue (lkNamedBy found) part <*> needed statedValue "amount" part <*> needed textValue "unit" part)

-- | A kind of line: what one is called, the keys it alone has, and what they say it reaches.
data LineKind = LineKind
    { lkOne :: !Text
    , lkKeys :: ![Text]
    , lkTarget :: Part -> Checked LineTarget
    , lkNamedBy :: !Text
    -- ^ What an exception names by its key,
    , lkNamed :: Text -> LineTarget
    -- ^ and what the line then reaches.
    }

lineKinds :: [LineKind]
lineKinds =
    [ bought "input" AsInput
    , bought "waste" AsWaste
    , ofNature "emission" Emits
    , ofNature "resource" Draws
    ]
  where
    bought :: Text -> Taken -> LineKind
    bought one taken =
        LineKind
            { lkOne = one
            , lkKeys = ["supplier", "recipe", "variant"]
            , lkTarget = fmap (Buys taken) . providerOf
            , lkNamedBy = "supplier"
            , lkNamed = Buys taken . FromSupplier . ByKey . SupplierKey
            }

    ofNature :: Text -> (NamedRow FlowKey -> LineTarget) -> LineKind
    ofNature one way =
        LineKind
            { lkOne = one
            , lkKeys = ["flow"]
            , lkTarget = fmap (way . InCell) . needed cellValue "flow"
            , lkNamedBy = "flow"
            , lkNamed = way . ByKey . FlowKey
            }

-- | The array of a recipe that holds the lines of a kind.
lkArray :: LineKind -> Text
lkArray kind = lkOne kind <> "s"

lineOf :: LineKind -> Part -> Checked RecipeLine
lineOf kind part =
    onlyKeys (["line", "for_each", "amount", "unit"] <> lkKeys kind) part
        *> ( RecipeLine
                <$> (LineName <$> needed textValue "line" part)
                <*> (fmap TableName <$> optional textValue "for_each" part)
                <*> lkTarget kind part
                <*> needed statedValue "amount" part
                <*> needed textValue "unit" part
           )

providerOf :: Part -> Checked Provider
providerOf part = case (has "supplier", has "recipe") of
    (True, True) -> refuse "names both a supplier and a recipe"
    (False, False) -> refuse "names neither a supplier nor a recipe"
    (True, False)
        | has "variant" -> refuse "names a variant without its recipe"
        | otherwise -> FromSupplier . InCell <$> needed cellValue "supplier" part
    (False, True) -> FromRecipe . RecipeName <$> needed textValue "recipe" part <*> (fmap ColumnName <$> optional textValue "variant" part)
  where
    has :: Text -> Bool
    has key = M.member key (ptValues part)

    refuse :: Text -> Checked a
    refuse = failure . ptSays part

-- | A cell of a table, or its whole column, whose source a person wrote.
data SourcedCell = SourcedCell
    { scTable :: !TableName
    , scRow :: !(Maybe RowKey)
    , scColumn :: !ColumnName
    }
    deriving (Eq, Ord, Show)

-- | What the files of a model say, every name in them known to lead somewhere.
data Sheets = Sheets
    { shRecipes :: !(Map RecipeName Recipe)
    , shTables :: !(Map TableName Table)
    , shSuppliers :: !(Map SupplierKey SupplierRow)
    , shFlows :: !(Map FlowKey FlowRow)
    , shSources :: !(Map SourcedCell (NonEmpty Text))
    }
    deriving (Eq, Show)

{- | The recipes and tables of a database. The texts are the truth: they are
what is kept and what a person gets back, and the sheets are only ever read from
them, by 'readBook'.
-}
data RecipeBook = RecipeBook
    { bkTexts :: !(Map FileName Text)
    , bkSheets :: !Sheets
    }

instance Eq RecipeBook where
    one == other = bkTexts one == bkTexts other

instance Show RecipeBook where
    showsPrec d = showsPrec d . bkTexts

instance NFData RecipeBook where
    rnf = rnf . bkTexts

-- | A text that no longer reads makes what holds it unreadable, rather than a model with a file missing.
instance Store RecipeBook where
    size = contramap bkTexts size
    poke = poke . bkTexts
    peek = peek >>= either (fail . T.unpack . T.intercalate "; " . NE.toList) pure . readBook

emptyBook :: RecipeBook
emptyBook = RecipeBook M.empty (Sheets M.empty M.empty M.empty M.empty M.empty)

bookTexts :: RecipeBook -> Map FileName Text
bookTexts = bkTexts

bookSheets :: RecipeBook -> Sheets
bookSheets = bkSheets

{- | What the files mean together, or everything that keeps them from meaning
anything, by file. It refuses only that: a rebuild and a replay read the files
with it, and a rule that merely protects the person would stop a database that
exists the day it is added.
-}
readBook :: Map FileName Text -> Either (NonEmpty Text) RecipeBook
readBook files = described (RecipeBook texts <$> (((,) <$> checkedTables texts <*> recipes) `andThen` uncurry sheetsOf))
  where
    texts :: Map FileName Text
    texts = M.map withoutMark files

    recipes :: Checked (Map RecipeName Recipe)
    recipes = M.traverseWithKey checkedRecipe (M.fromList [(name, text) | (file, text) <- M.toList texts, Just (TomlFile name) <- [fileKind file]])

{- | The book once these rows of @suppliers.csv@ and of @flows.csv@ say this, and
each row of a list has its number. Only the cells that say something else are
written: every other one keeps the text a person gave it.
-}
withRows :: Map SupplierKey SupplierRow -> Map FlowKey FlowRow -> RecipeBook -> Either (NonEmpty Text) RecipeBook
withRows suppliers flows book = readBook (M.mapWithKey rewritten (bookTexts book))
  where
    sheets :: Sheets
    sheets = bookSheets book

    rewritten :: FileName -> Text -> Text
    rewritten file text = case (fileKind file, readCsv text) of
        (Just (CsvFile name), Right csv) -> showCsv (newCells name csv)
        _ -> text

    newCells :: TableName -> CsvText -> CsvText
    newCells name csv
        | name == "suppliers" = setCells (atTheirLines "suppliers" (M.mapKeysMonotonic (\(SupplierKey key) -> key) (M.intersectionWith (differing supplierCells) (shSuppliers sheets) suppliers)) csv) csv
        | name == "flows" = setCells (atTheirLines "flows" (M.mapKeysMonotonic (\(FlowKey key) -> key) (M.intersectionWith (differing flowCells) (shFlows sheets) flows)) csv) csv
        | otherwise = case M.lookup name (shTables sheets) of
            Just table | tbShape table == Listed -> withNumbers (map trName (tbRows table)) csv
            _ -> csv

-- | The book once every row of @flows.csv@ that names this flow says this instead. Without such a row, the book as it is.
refiledBook :: UUID -> (FlowRow -> FlowRow) -> RecipeBook -> Either Text RecipeBook
refiledBook flow said book
    | M.null named = Right book
    | otherwise = first (T.intercalate "; " . NE.toList) (withRows M.empty (M.map said named) book)
  where
    named :: Map FlowKey FlowRow
    named = M.filter ((== Just flow) . flId) (shFlows (bookSheets book))

-- | A list with these numbers, in the order of its lines, where it has none.
withNumbers :: [RowKey] -> CsvText -> CsvText
withNumbers names csv = setCells (M.mapKeysMonotonic (,column) (M.restrictKeys numbers unnumbered)) (withColumn column numbers csv)
  where
    ColumnName column = rowColumn

    numbers :: Map Int Text
    numbers = M.fromDistinctAscList (zip (map alLine (csvRows csv)) (map rowText names))

    unnumbered :: Set Int
    unnumbered = S.fromList [line | AtLine line written <- csvRows csv, lookup column (zip (csvHeader csv) written) == Just ""]

-- | The cells that a row now fills with something else.
differing :: (row -> Map Text Text) -> row -> row -> Map Text Text
differing cells before after = M.differenceWith (\new old -> if new == old then Nothing else Just new) (cells after) (cells before)

-- | The cells of rows given by their name, by line and column of the text whose first argument is the column of the names.
atTheirLines :: Text -> Map Text (Map Text Text) -> CsvText -> Map (Int, Text) Text
atTheirLines naming rows csv =
    M.fromList
        [ ((line, column), value)
        | AtLine line written <- csvRows csv
        , Just cells <- [lookup naming (zip (csvHeader csv) written) >>= (`M.lookup` rows)]
        , (column, value) <- M.toList cells
        ]

-- | What a row of @suppliers.csv@ writes in each of its columns, its name aside.
supplierCells :: SupplierRow -> Map Text Text
supplierCells row = M.union written (M.fromList [(column, "") | ColumnName column <- fold (M.lookup "suppliers" reservedColumns), column /= "suppliers"])
  where
    written :: Map Text Text
    written = M.fromList $ case row of
        Made (Variant (RecipeName recipe) (RowKey variant)) -> [("recipe", recipe), ("variant", variant)]
        Ordinary said found ->
            [ ("database", homeText (swDatabase said))
            , ("process", swProcess said)
            , ("place", swPlace said)
            , ("product", swProduct said)
            , ("unit", swUnit said)
            , ("id", foldMap (\one -> UUID.toText (siActivity one) <> "_" <> UUID.toText (siProduct one)) found)
            ]

    homeText :: SupplierHome -> Text
    homeText = \case
        Here -> ""
        In (DatabaseName name) -> name

-- | What a row of @flows.csv@ writes in each of its columns, its name aside.
flowCells :: FlowRow -> Map Text Text
flowCells row =
    M.fromList
        [ ("name", flName row)
        , ("compartment", flCompartment row)
        , ("subcompartment", flSubcompartment row)
        , ("unit", flUnit row)
        , ("cas", flCas row)
        , ("id", foldMap UUID.toText (flId row))
        , ("new", foldMap cellReasonText (flNew row))
        ]

{- | What does not serve in a model that reads: a column no recipe reads, a row no
cell names, a name that is also the one of a function. It protects the person, so
only a write asks for it, never a rebuild nor a replay: a rule added here cannot
stop a database that exists.
-}
judge :: RecipeBook -> [Text]
judge book = map pbSaid (sortOn pbFile (concatMap (uncurry unread) (M.toList (shTables sheets)) <> unused "suppliers.csv" (S.map supplierText (M.keysSet (suppliersTaken sheets))) suppliers <> unused "flows.csv" (S.fromList (concatMap (keysNamed sheets) (filter ((== AsFlow) . rdUse) (S.toList readings)) <> [key | target <- exceptionTargets sheets, FlowKey key <- foldMap pure (flowByKey target)])) flows <> likeFunctions))
  where
    sheets :: Sheets
    sheets = bkSheets book

    readings :: Set Reading
    readings = S.fromList (svReadings (survey sheets))

    readColumns :: Map TableName (Set ColumnName)
    readColumns = M.fromListWith S.union [(rdTable one, S.singleton (rdColumn one)) | one <- S.toList readings]

    -- What names a row is not a value of it: nothing has to read it.
    unread :: TableName -> Table -> [Problem]
    unread name@(TableName key) table = case (filter (`notElem` naming) (tbColumns table), M.lookup name readColumns) of
        ([], _) -> []
        (_, Nothing) -> [Problem (tableFile name) (csvName name <> " is read by no recipe")]
        (columns, Just found) -> [inFile (tableFile name) (column <> " is read by no recipe") | ColumnName column <- columns, ColumnName column `S.notMember` found]
      where
        naming :: [ColumnName]
        naming = case tbShape table of
            Keyed -> [ColumnName key]
            Listed -> rowColumn : [ColumnName owner | TableName owner <- map rcVariants (M.elems (shRecipes sheets))]
            Everywhere -> []

    suppliers, flows :: [Text]
    suppliers = [key | SupplierKey key <- M.keys (shSuppliers sheets)]
    flows = [key | FlowKey key <- M.keys (shFlows sheets)]

    unused :: FileName -> Set Text -> [Text] -> [Problem]
    unused file named keys = [inFile file (key <> " is used by no cell") | key <- keys, key `S.notMember` named]

    supplierText :: SupplierKey -> Text
    supplierText (SupplierKey key) = key

    likeFunctions :: [Problem]
    likeFunctions =
        [inFile (tableFile name) (likeFunction "a column" column) | (name, table) <- M.toList (shTables sheets), ColumnName column <- tbColumns table, column `elem` functions]
            <> [inFile (recipeFile name) (likeFunction "a computed value" value) | (name, recipe) <- M.toList (shRecipes sheets), value <- M.keys (rcComputed recipe), value `elem` functions]

    likeFunction :: Text -> Text -> Text
    likeFunction what name = what <> " cannot be named " <> name <> ", which is a function"

    functions :: [Text]
    functions = "total" : functionNames

-- | How the lines take each supplier that a cell or an exception names: one only handed wastes supplies nothing.
suppliersTaken :: Sheets -> Map SupplierKey (Set Taken)
suppliersTaken sheets =
    M.fromListWith S.union $
        [(SupplierKey key, S.singleton taken) | one@(Reading _ _ (AsSupplier taken)) <- nubOrd (svReadings (survey sheets)), key <- keysNamed sheets one]
            <> [(key, S.singleton taken) | Buys taken (FromSupplier (ByKey key)) <- exceptionTargets sheets]

-- | What the lines reach that an exception replaced or added.
exceptionTargets :: Sheets -> [LineTarget]
exceptionTargets sheets = [rlTarget line | recipe <- M.elems (shRecipes sheets), line <- mapMaybe (lineMade . exForm) (rcExceptions recipe)]

-- | The name of the line or of the check an exception is made to.
exceptionSubject :: ExceptionForm -> Text
exceptionSubject = \case
    Replaces line -> lineText (rlName line)
    Removes line -> lineText line
    Adds line -> lineText (rlName line)
    Accepts check _ -> check

-- | Whether an exception is made to a check, and not to a line.
isAccepted :: ExceptionForm -> Bool
isAccepted = \case
    Accepts _ _ -> True
    Replaces _ -> False
    Removes _ -> False
    Adds _ -> False

-- | The line an exception gives its variant, when it gives one.
lineMade :: ExceptionForm -> Maybe RecipeLine
lineMade = \case
    Replaces line -> Just line
    Adds line -> Just line
    Removes _ -> Nothing
    Accepts _ _ -> Nothing

flowByKey :: LineTarget -> Maybe FlowKey
flowByKey = \case
    Emits (ByKey key) -> Just key
    Draws (ByKey key) -> Just key
    Emits (InCell _) -> Nothing
    Draws (InCell _) -> Nothing
    Buys _ _ -> Nothing

-- | What the cells of a column name, those that say why they name nothing aside.
keysNamed :: Sheets -> Reading -> [Text]
keysNamed sheets (Reading table column _) = [key | row <- foldMap tbRows (M.lookup table (shTables sheets)), Right (Points key) <- [readCell id (cellText column (trCells row))]]

sheetsOf :: Tables -> Map RecipeName Recipe -> Checked Sheets
sheetsOf tables recipes = refusing (svProblems (survey sheets) <> concatMap (sourceProblems (M.map (\table -> (table, rowNames (Just table))) (tsTables tables))) (tsSources tables)) sheets
  where
    sheets :: Sheets
    sheets =
        Sheets
            { shRecipes = recipes
            , shTables = tsTables tables
            , shSuppliers = tsSuppliers tables
            , shFlows = tsFlows tables
            , shSources = groupInOrder [(SourcedCell (TableName (srTable row)) (RowKey <$> filled (srRow row)) (ColumnName (srColumn row)), srSource row) | row <- tsSources tables, Just _ <- [filled (srSource row)]]
            }

filled :: Text -> Maybe Text
filled text = if T.null text then Nothing else Just text

-- | What keeps a row of @sources.csv@ from naming a cell or a column.
sourceProblems :: Map TableName (Table, Set RowKey) -> SourceRow -> [Problem]
sourceProblems tables row = case M.lookup name tables of
    Nothing -> [here (noTable name)]
    Just (table, rows) ->
        [here (noColumn name column) | column `notElem` tbColumns table]
            <> case filled (srRow row) of
                Nothing -> []
                Just key
                    -- Numbered again by position, a row put in the middle would move every source to its neighbour.
                    | tbShape table == Listed, rowColumn `notElem` tbColumns table -> [inFile (tableFile name) "sources.csv points into it: send it with its column row"]
                    | RowKey key `S.member` rows -> []
                    | otherwise -> [here (csvName name <> " has no row " <> key)]
  where
    name = TableName (srTable row)
    column = ColumnName (srColumn row)

    here :: Text -> Problem
    here = inFileAt "sources.csv" (onLine (srLine row))

recipeFile :: RecipeName -> FileName
recipeFile (RecipeName name) = FileName (name <> ".toml")

csvName :: TableName -> Text
csvName name = let FileName file = tableFile name in file

noTable :: TableName -> Text
noTable (TableName name) = "no table is named " <> name

noColumn :: TableName -> ColumnName -> Text
noColumn table (ColumnName column) = csvName table <> " has no column " <> column

noRecipe :: RecipeName -> Text
noRecipe (RecipeName name) = "no recipe is named " <> name

-- | A row as a message names it: its file, then its key or its number when it is not alone.
rowPlace :: TableName -> Shape -> RowKey -> Text
rowPlace table shape (RowKey key) = case shape of
    Keyed -> csvName table <> ", " <> key
    Listed -> csvName table <> ", row " <> key
    Everywhere -> csvName table

-- | The cell a name written in a recipe leads to.
data Found
    = -- | A column of a row at hand: the one of the variant, or the one of a list.
      FoundHere !TableName !ColumnName
    | -- | A column of the row of the second table that a row at hand, of the first, names.
      FoundThrough !TableName !TableName !ColumnName
    | -- | A column of a table of one row.
      FoundEverywhere !TableName !ColumnName
    deriving (Eq, Show)

-- | What a name of a formula stands for.
data Valued computed = FromTable !Found | Computed !computed
    deriving (Eq, Show)

{- | Where a name leads from the tables whose rows are at hand, the nearest
first, or why it leads nowhere. Reading a recipe and computing it both ask this,
so that what was accepted is what is computed.
-}
whereIs :: Map TableName Table -> [TableName] -> CellRef -> Either Text Found
whereIs tables atHand = \case
    OwnColumn name -> case find (`hasColumn` ColumnName name) atHand of
        Just table -> Right (FoundHere table (ColumnName name))
        Nothing -> Left ("no column is named " <> name)
    TableColumn name column -> do
        let there = TableName name
        table <- maybe (Left (noTable there)) Right (M.lookup there tables)
        unless (ColumnName column `elem` tbColumns table) (Left (noColumn there (ColumnName column)))
        case tbShape table of
            Listed
                | null (tbRows table) -> Left (csvName there <> " has no row")
                | otherwise -> Left (isAList there)
            -- Its one row is for the row at hand that a column of it names, and for no other.
            Everywhere
                | any (\(TableName owner) -> ColumnName owner `elem` tbColumns table) atHand -> Left (isAList there)
                | otherwise -> Right (FoundEverywhere there (ColumnName column))
            Keyed -> case find (`hasColumn` ColumnName name) atHand of
                Just from -> Right (FoundThrough from there (ColumnName column))
                Nothing -> Left ("no column " <> name <> " says which row of " <> csvName there <> " is meant")
  where
    hasColumn :: TableName -> ColumnName -> Bool
    hasColumn table column = maybe False ((column `elem`) . tbColumns) (M.lookup table tables)

    isAList :: TableName -> Text
    isAList list = csvName list <> " is a list: read it with for_each or total"

-- | The same within a formula, which can also name a value its recipe computes.
valuedBy :: Map TableName Table -> Map Text computed -> [TableName] -> CellRef -> Either Text (Valued computed)
valuedBy tables computed atHand ref = case (whereIs tables atHand ref, ref) of
    (Right found, _) -> Right (FromTable found)
    (Left _, OwnColumn name) -> maybe (Left ("no column and no computed value is named " <> name)) (Right . Computed) (M.lookup name computed)
    (Left why, TableColumn _ _) -> Left why

-- | What a cell holds where a supplier or a flow is named.
data Cell key = Points !key | None !CellReason | Elsewhere !CellReason
    deriving (Eq, Show)

{- | A cell that names a row, or says why there is nothing to name: « none » when
nothing stands for it, « elsewhere » when another line counts it. The word alone
is given back when its reason is missing.
-}
readCell :: (Text -> key) -> Text -> Either Text (Cell key)
readCell key text = case T.toCaseFold (T.strip word) of
    "none" -> because None "none"
    "elsewhere" -> because Elsewhere "elsewhere"
    _ -> Right (Points (key text))
  where
    (word, rest) = T.breakOn ":" text

    because :: (CellReason -> Cell key) -> Text -> Either Text (Cell key)
    because made said = maybe (Left said) (Right . made) (cellReason (T.drop 1 rest))

-- | One column as one line of a recipe reads it.
data Reading = Reading
    { rdTable :: !TableName
    , rdColumn :: !ColumnName
    , rdUse :: !Use
    }
    deriving (Eq, Ord)

data Use
    = AsSupplier !Taken
    | AsFlow
    | AsNumber
    | -- | It names a row of this table.
      AsKeyOf !TableName
    | -- | It names the variant each row of a list is for.
      AsOwner !TableName
    | -- | It names the variant of this recipe that is bought.
      AsVariantOf !RecipeName
    | -- | It is shown in a text, whatever else reads it.
      Shown
    deriving (Eq, Ord)

-- | Every column the recipes read, and what stands against reading it.
data Survey = Survey
    { svProblems :: ![Problem]
    , svReadings :: ![Reading]
    }

instance Semigroup Survey where
    Survey problems readings <> Survey problems' readings' = Survey (problems <> problems') (readings <> readings')

instance Monoid Survey where
    mempty = Survey [] []

reads' :: TableName -> ColumnName -> Use -> Survey
reads' table column use = Survey [] [Reading table column use]

wrong :: Problem -> Survey
wrong problem = Survey [problem] []

survey :: Sheets -> Survey
survey sheets = recipes <> Survey (conflicts used <> concatMap (cellProblems sheets) used <> madeProblems sheets) []
  where
    recipes :: Survey
    recipes = M.foldMapWithKey (surveyRecipe sheets) (shRecipes sheets)

    used :: [Reading]
    used = nubOrd (svReadings recipes)

surveyRecipe :: Sheets -> RecipeName -> Recipe -> Survey
surveyRecipe sheets name recipe = case M.lookup variants (shTables sheets) of
    Nothing -> wrong (inFile file (noTable variants))
    Just table
        | tbShape table /= Keyed -> wrong (inFile file (noColumn variants own <> ", which names each variant"))
        | otherwise -> texts <> computed <> foldMap line (rcLines recipe) <> foldMap check (rcChecks recipe) <> foldMap (exception (rowNames (Just table))) (rcExceptions recipe)
  where
    file = recipeFile name
    tables = shTables sheets
    variants@(TableName ownName) = rcVariants recipe
    own = ColumnName ownName

    columnsOf :: TableName -> [ColumnName]
    columnsOf table = foldMap tbColumns (M.lookup table tables)

    texts, computed :: Survey
    texts =
        shown "process" (rcProcess recipe)
            <> shown "place" (rcPlace recipe)
            <> shown "product" (rpName (rcProduct recipe))
            <> foldMap (shown "description") (rcDescription recipe)
            <> foldMap (\entry -> shown (kindName (enKind entry)) (enValue entry)) (rcEntries recipe)
    computed =
        foldMap (wrong . inFile file) (sharedWith (M.keys (rcComputed recipe)) variants)
            <> foldMap circular (stronglyConnComp [(value, value, [read' | OwnColumn read' <- foldMap leafCells formula]) | (value, formula) <- M.toList (rcComputed recipe)])
            <> M.foldMapWithKey (\value -> formulaOver (inFileAt file value) [variants]) (rcComputed recipe)

    circular :: SCC Text -> Survey
    circular = \case
        AcyclicSCC _ -> mempty
        CyclicSCC values -> foldMap (wrong . inFile file . describeUnsettled . Circular) (NE.nonEmpty values)

    shown :: Text -> Template -> Survey
    shown place = foldMap (\column -> if column `elem` columnsOf variants then reads' variants column Shown else wrong (inFileAt file place (noColumn variants column))) . holes

    check :: Check -> Survey
    check one = foldMap (formulaOver (inFileAt file ("check " <> ckKey one)) [variants]) [ckLeft one, ckRight one]

    -- What is wrong in the line it changes is said of that line.
    exception :: Set RowKey -> Exception -> Survey
    exception rows one =
        foldMap wrong [says (csvName variants <> " has no row " <> rowText (exVariant one)) | exVariant one `S.notMember` rows]
            <> foldMap made (lineMade (exForm one))
      where
        says :: Text -> Problem
        says = inFileAt file (exceptionPlace one)

        made :: RecipeLine -> Survey
        made new = maybe (lineSaid says new) (changes new) (find ((== rlName new) . rlName) (rcLines recipe))

        -- A line repeated over a list cannot be replaced.
        changes :: RecipeLine -> RecipeLine -> Survey
        changes new before =
            (if rlAmount new == rlAmount before then mempty else formulaOver says [variants] (stFormula (rlAmount new)))
                <> (if rlTarget new == rlTarget before then mempty else target says [variants] (rlTarget new))

    line :: RecipeLine -> Survey
    line one = lineSaid (inFileAt file (linePlace one)) one

    lineSaid :: (Text -> Problem) -> RecipeLine -> Survey
    lineSaid says one = case rlForEach one of
        Nothing -> over [variants]
        Just list -> entering says [variants] list over
      where
        over :: [TableName] -> Survey
        over atHand = formulaOver says atHand (stFormula (rlAmount one)) <> target says atHand (rlTarget one)

    target :: (Text -> Problem) -> [TableName] -> LineTarget -> Survey
    target says atHand = \case
        Emits flow -> flowNamed flow
        Draws flow -> flowNamed flow
        Buys taken (FromSupplier (InCell ref)) -> named says atHand (AsSupplier taken) ref
        Buys _ (FromSupplier (ByKey key@(SupplierKey called))) -> held (M.member key (shSuppliers sheets)) ("supplier is " <> called <> ", which suppliers.csv does not hold")
        Buys _ (FromRecipe bought column) -> case (M.lookup bought (shRecipes sheets), column) of
            (Nothing, _) -> wrong (says (noRecipe bought))
            (Just _, Just (ColumnName which)) -> named says atHand (AsVariantOf bought) (OwnColumn which)
            (Just other, Nothing)
                | rcVariants other == variants -> mempty
                | RecipeName boughtName <- bought -> wrong (says ("the variants of " <> boughtName <> " are in " <> csvName (rcVariants other) <> ": name in variant the column that says which one"))
      where
        flowNamed :: NamedRow FlowKey -> Survey
        flowNamed = \case
            InCell ref -> named says atHand AsFlow ref
            ByKey key@(FlowKey called) -> held (M.member key (shFlows sheets)) ("flow is " <> called <> ", which flows.csv does not hold")

        held :: Bool -> Text -> Survey
        held there why = if there then mempty else wrong (says why)

    -- A cell that names something, which a computed value cannot do.
    named :: (Text -> Problem) -> [TableName] -> Use -> CellRef -> Survey
    named says atHand use = either (wrong . says) (reading use) . whereIs tables atHand

    formulaOver :: (Text -> Problem) -> [TableName] -> FormulaOf RecipeLeaf -> Survey
    formulaOver says atHand = foldMap leaf
      where
        leaf :: RecipeLeaf -> Survey
        leaf = \case
            Cell ref -> number atHand ref
            Total list summed -> entering says atHand (TableName list) (\within -> foldMap (number within) summed)

        number :: [TableName] -> CellRef -> Survey
        number within ref = case valuedBy tables (rcComputed recipe) within ref of
            Left why -> wrong (says why)
            Right (FromTable found) -> reading AsNumber found
            Right (Computed _) -> mempty

    reading :: Use -> Found -> Survey
    reading use = \case
        FoundHere table column -> reads' table column use
        FoundThrough from there column -> reads' from (let TableName key = there in ColumnName key) (AsKeyOf there) <> reads' there column use
        FoundEverywhere table column -> reads' table column use

    -- What is read once the rows of a list are at hand too, unless one of its columns could be taken for another.
    entering :: (Text -> Problem) -> [TableName] -> TableName -> ([TableName] -> Survey) -> Survey
    entering says atHand list within = case M.lookup list tables of
        Nothing -> wrong (says (noTable list))
        Just table
            | tbShape table == Keyed, TableName key <- list -> wrong (says (csvName list <> " is not a list: its column " <> key <> " names its rows"))
            | own `notElem` tbColumns table -> wrong (says (noColumn list own <> ", which says the variant of each row"))
            | list `elem` atHand -> wrong (says ("for_each already goes over " <> csvName list <> ", so no total can be taken over it there: put the total in [computed]"))
            | otherwise -> case concatMap (`bothIn` list) atHand <> sharedWith (M.keys (rcComputed recipe)) list of
                [] -> reads' list own (AsOwner variants) <> within (list : atHand)
                problems -> foldMap (wrong . says) problems

    -- The column that says the variant of a row is the key of that variant: the same value under the same name.
    bothIn :: TableName -> TableName -> [Text]
    bothIn outer list = [column <> " is in " <> csvName outer <> " and in " <> csvName list | ColumnName column <- columnsOf outer, ColumnName column `notElem` [own, rowColumn], T.toCaseFold column `elem` foldedColumns list]

    sharedWith :: [Text] -> TableName -> [Text]
    sharedWith values table = [value <> " is a computed value and a column of " <> csvName table | value <- values, T.toCaseFold value `elem` foldedColumns table]

    foldedColumns :: TableName -> [Text]
    foldedColumns table = [T.toCaseFold column | ColumnName column <- columnsOf table]

lineText :: LineName -> Text
lineText (LineName name) = name

leafCells :: RecipeLeaf -> [CellRef]
leafCells = \case
    Cell ref -> [ref]
    Total _ summed -> foldMap pure summed

-- | A column read as two different things.
conflicts :: [Reading] -> [Problem]
conflicts readings =
    [ inFile (tableFile table) (column <> " is read as " <> T.intercalate " and as " kinds)
    | ((table, ColumnName column), found) <- M.toList (groupInOrder [((rdTable r, rdColumn r), kind) | r <- sort readings, Just kind <- [kindOf (rdUse r)]])
    , let kinds = nubOrd (NE.toList found)
    , length kinds > 1
    ]
  where
    kindOf :: Use -> Maybe Text
    kindOf = \case
        AsSupplier _ -> Just "a supplier"
        AsFlow -> Just "a flow"
        AsNumber -> Just "a number"
        AsKeyOf _ -> Just "a key"
        AsOwner _ -> Just "a key"
        AsVariantOf _ -> Just "a key"
        Shown -> Nothing

-- | The cells of a column that cannot be read as it is. An empty one can: it blocks the variants that need it, and those alone.
cellProblems :: Sheets -> Reading -> [Problem]
cellProblems sheets (Reading name written use) = case M.lookup name (shTables sheets) of
    Nothing -> []
    Just table -> [Problem (tableFile name) (rowPlace name (tbShape table) (trName row) <> ": " <> why) | row <- tbRows table, Just why <- [against (cellText written (trCells row))]]
  where
    ColumnName column = written

    against :: Text -> Maybe Text
    against "" = case use of
        AsOwner _ -> Just (column <> " is empty")
        Shown -> Nothing
        AsNumber -> Nothing
        AsKeyOf _ -> Nothing
        AsSupplier _ -> Nothing
        AsFlow -> Nothing
        AsVariantOf _ -> Nothing
    against text = case use of
        Shown -> Nothing
        AsNumber
            | Just _ <- readAmount text -> Nothing
            | Just _ <- readAmount (T.replace "," "." text) -> says (text <> ": write " <> T.replace "," "." text)
            | otherwise -> says (text <> ", which is not a number")
        AsKeyOf table -> inTable table text
        AsOwner table -> inTable table text
        AsSupplier _ -> pointing text (\key -> if M.member (SupplierKey key) (shSuppliers sheets) then Nothing else Just "which suppliers.csv does not hold")
        AsFlow -> pointing text (\key -> if M.member (FlowKey key) (shFlows sheets) then Nothing else Just "which flows.csv does not hold")
        AsVariantOf recipe -> pointing text (\key -> if RowKey key `S.member` known then Nothing else Just (let RecipeName bought = recipe in "and " <> bought <> " has no such variant"))

    says :: Text -> Maybe Text
    says = Just . ((column <> " is ") <>)

    inTable :: TableName -> Text -> Maybe Text
    inTable table text
        | RowKey text `S.member` known = Nothing
        | otherwise = says (text <> ", which " <> csvName table <> " does not hold")

    -- The rows the column names one of, gathered once for all its cells.
    known :: Set RowKey
    known = case use of
        AsKeyOf table -> rowNames (M.lookup table (shTables sheets))
        AsOwner table -> rowNames (M.lookup table (shTables sheets))
        AsVariantOf recipe -> variantsOf sheets recipe
        AsSupplier _ -> S.empty
        AsFlow -> S.empty
        AsNumber -> S.empty
        Shown -> S.empty

    pointing :: Text -> (Text -> Maybe Text) -> Maybe Text
    pointing text missing = case readCell id text of
        Left word -> says (word <> " without its reason: write " <> word <> ": and why")
        Right (Points key) -> says . ((key <> ", ") <>) =<< missing key
        Right (None _) -> Nothing
        Right (Elsewhere _) -> Nothing

rowNames :: Maybe Table -> Set RowKey
rowNames = S.fromList . foldMap (map trName . tbRows)

variantsOf :: Sheets -> RecipeName -> Set RowKey
variantsOf sheets recipe = rowNames (M.lookup recipe (shRecipes sheets) >>= (`M.lookup` shTables sheets) . rcVariants)

-- | The rows of @suppliers.csv@ that name a variant this model does not have.
madeProblems :: Sheets -> [Problem]
madeProblems sheets = [inFileAt "suppliers.csv" key why | (SupplierKey key, Made variant) <- M.toList (shSuppliers sheets), Just why <- [missing variant]]
  where
    missing :: Variant -> Maybe Text
    missing (Variant recipe key)
        | M.notMember recipe (shRecipes sheets) = Just (noRecipe recipe)
        | key `S.member` variantsOf sheets recipe = Nothing
        | otherwise = Just (let RecipeName name = recipe in name <> " has no variant " <> rowText key)
