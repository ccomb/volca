{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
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
    RecipeName (..),
    TableName (..),
    ColumnName (..),
    RowKey (..),
    LineName (..),
    SupplierKey (..),
    FlowKey (..),
    DatabaseName (..),
    Variant (..),

    -- * Tables
    Tables (..),
    Shape (..),
    Table (..),
    TableRow (..),
    SourceRow (..),
    readTables,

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
) where

import Control.DeepSeq (NFData)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Store (Store)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import Data.UUID (UUID)
import qualified Data.UUID as UUID

import Data.CsvText (csvHeader, csvRows, readCsv)
import Data.Indexing (collisions, repeated)
import Data.Validation (Validation (..), andThen, failure, refusing, toEither)

-- | A file of the model, @chain.csv@ or @farm.toml@.
newtype FileName = FileName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

-- | A recipe is named by its file, so that its title can be corrected without breaking what buys from it.
newtype RecipeName = RecipeName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

newtype TableName = TableName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

newtype ColumnName = ColumnName Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

-- | What names a row: its key, or its number in a list.
newtype RowKey = RowKey Text
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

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
    deriving newtype (Eq, Ord, Show, IsString, NFData, Store)

-- | One recipe computed for one row of the table that gives its variants: at most one process.
data Variant = Variant
    { vrRecipe :: !RecipeName
    , vrKey :: !RowKey
    }
    deriving (Eq, Ord, Show)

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
    deriving (Eq, Ord, Show)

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
described = either (Left . fmap pbSaid . NE.sortWith pbFile) Right . toEither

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
checkedNames files = refusing (unreadable <> alike) ()
  where
    unreadable, alike :: [Problem]
    unreadable = [inFile file "a file is named with letters, digits and _, then .csv or .toml" | file <- files, Nothing <- [fileKind file]]
    alike = [Problem (FileName one) (oneSpelling one other) | (one, other) <- sameButCase [name | FileName name <- files]]

-- | Names a reader would take for one another, by twos.
sameButCase :: [Text] -> [(Text, Text)]
sameButCase names = [(one, other) | (_, one :| other : _) <- collisions [(T.toCaseFold name, name) | name <- names]]

oneSpelling :: Text -> Text -> Text
oneSpelling one other = one <> " and " <> other <> " differ only by case"

-- | The columns of a table and its rows, not yet named, each with the line it starts on.
data Sheet = Sheet ![ColumnName] ![(Int, Map ColumnName Text)]

checkedSheet :: TableName -> Text -> Checked Sheet
checkedSheet name text = case readCsv text of
    Left why -> failure (inFile file why)
    Right csv ->
        let columns = map ColumnName (csvHeader csv)
         in refusing (map (inFile file) (headerProblems name (csvHeader csv))) (Sheet columns [(line, M.fromList (zip columns cells)) | (line, cells) <- csvRows csv])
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

    key :: (Int, Map ColumnName Text) -> Checked TableRow
    key (line, cells) = case cellText (ColumnName own) cells of
        "" -> failure (inFileAt file (onLine line) (own <> " is empty"))
        written -> pure (TableRow (RowKey written) cells)

-- | The column that numbers the rows of a list.
rowColumn :: ColumnName
rowColumn = "row"

-- | The rows of a list, each under its number. Those that have none take the numbers after the largest.
numbered :: FileName -> [(Int, Map ColumnName Text)] -> Checked [TableRow]
numbered file rows = traverse given rows `andThen` \numbers -> refusing [inFile file ("two rows are numbered " <> shown twice) | twice <- repeated (catMaybes numbers)] (named numbers)
  where
    given :: (Int, Map ColumnName Text) -> Checked (Maybe Integer)
    given (line, cells) = case cellText rowColumn cells of
        "" -> pure Nothing
        written -> maybe (failure (inFileAt file (onLine line) ("row is " <> written <> ", which is not a whole number"))) (pure . Just) (wholeNumber written)

    named :: [Maybe Integer] -> [TableRow]
    named numbers = zipWith (\number (_, cells) -> TableRow (RowKey (shown number)) cells) (snd (mapAccumL next (maximum (0 : catMaybes numbers)) numbers)) rows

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
        | any (not . T.null . cell) ["database", "process", "place", "product", "unit", "id"] -> refuse "names both a process and a variant"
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

sourceRow :: (Int, Map ColumnName Text) -> SourceRow
sourceRow (line, cells) = SourceRow{srLine = line, srTable = cell "table", srRow = cell "row", srColumn = cell "column", srSource = cell "source"}
  where
    cell :: ColumnName -> Text
    cell column = cellText column cells
