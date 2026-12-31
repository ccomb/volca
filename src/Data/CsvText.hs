{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Data.CsvText
Description : A CSV text whose untouched cells are printed back as they were

A table a person sent comes back to them with a few cells filled. Decoding it
and encoding it again would also change what they did not ask about: their
quotes, their line ends, their blank rows. So each cell keeps the text it was
written with beside the value it reads as.
-}
module Data.CsvText (
    CsvText,
    AtLine (..),
    readCsv,
    showCsv,
    csvHeader,
    csvRows,
    setCells,
    withColumn,
    withoutMark,
    Grid (..),
    gridOf,
    gridSaying,
) where

import Control.Monad (void)
import Data.Bifunctor (first)
import Data.Functor ((<&>))
import Data.List (find)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char (char, string)

import Data.Indexing (paired)

type Parser = Parsec Void Text

-- | A header and rows as wide as it, but for the rows that hold nothing.
data CsvText = CsvText
    { ctHeader :: !Row
    , ctRows :: ![Row]
    }

data Row = Row
    { rwLine :: !Int
    -- ^ The line of the text the row starts on, the header being on line 1.
    , rwCells :: ![Cell]
    , rwEnd :: !Text
    }

data Cell = Cell
    { ceWritten :: !Text
    , ceValue :: !Text
    }

-- | What a text holds, with the line it starts on.
data AtLine a = AtLine
    { alLine :: !Int
    , alHeld :: !a
    }
    deriving (Eq, Show, Functor)

-- | A text as a table, or why it is not one, in words for who wrote it.
readCsv :: Text -> Either Text CsvText
readCsv text = do
    rows <- first refusal (parse (manyTill pRow eof) "" (withoutMark text))
    case rows of
        header : body
            | not (blank header) -> table header body
        _ -> Left "the file is empty"
  where
    refusal :: ParseErrorBundle Text Void -> Text
    refusal = T.strip . T.pack . parseErrorTextPretty . NE.head . bundleErrors

    table :: Row -> [Row] -> Either Text CsvText
    table header body
        | [only] <- rwCells header, T.any (== ';') (ceValue only) = Left "the cells are parted by semicolons: part them with commas"
        | Just row <- find (\r -> not (blank r) && width r /= width header) body =
            Left ("line " <> shown (rwLine row) <> " has " <> cells (width row) <> " where the header has " <> shown (width header))
        | otherwise = Right (CsvText header body)

    width :: Row -> Int
    width = length . rwCells

    cells :: Int -> Text
    cells 1 = "1 cell"
    cells n = shown n <> " cells"

-- | A text without the mark a spreadsheet puts first to say it is in UTF-8, which would read as part of the first column.
withoutMark :: Text -> Text
withoutMark text = fromMaybe text (T.stripPrefix "\xFEFF" text)

shown :: Int -> Text
shown = T.pack . show

blank :: Row -> Bool
blank = all (T.null . T.strip . ceValue) . rwCells

pRow :: Parser Row
pRow = Row <$> currentLine <*> sepBy1 pCell (char ',') <*> pLineEnd

pLineEnd :: Parser Text
pLineEnd = string "\r\n" <|> string "\n" <|> ("" <$ eof)

pCell :: Parser Cell
pCell = pQuoted <|> pBare

-- | A quote inside a quoted cell is written twice.
pQuoted :: Parser Cell
pQuoted = do
    line <- currentLine
    let refuse :: Text -> Parser a
        refuse why = fail (T.unpack ("line " <> shown line <> ": " <> why))
    (written, value) <- match (char '"' *> (T.intercalate "\"" <$> sepBy1 (takeWhileP Nothing (/= '"')) (string "\"\"")) <* (char '"' <|> refuse "a quote is not closed"))
    lookAhead (void (char ',') <|> void pLineEnd) <|> refuse "a quoted cell is followed by other text"
    pure (Cell written value)

pBare :: Parser Cell
pBare = (\written -> Cell written written) . T.concat <$> many (takeWhile1P Nothing (`notElem` [',', '\n', '\r']) <|> loneReturn)
  where
    loneReturn :: Parser Text
    loneReturn = try (T.singleton <$> char '\r' <* notFollowedBy (char '\n'))

currentLine :: Parser Int
currentLine = unPos . sourceLine <$> getSourcePos

showCsv :: CsvText -> Text
showCsv (CsvText header rows) = foldMap shownRow (header : rows)
  where
    shownRow :: Row -> Text
    shownRow row = T.intercalate "," (map ceWritten (rwCells row)) <> rwEnd row

-- | The names of the columns, the spaces around each aside.
csvHeader :: CsvText -> [Text]
csvHeader = values . ctHeader

-- | Each row that holds something.
csvRows :: CsvText -> [AtLine [Text]]
csvRows csv = [AtLine (rwLine row) (values row) | row <- ctRows csv, not (blank row)]

values :: Row -> [Text]
values = map (T.strip . ceValue) . rwCells

-- | The text with other values in the cells named by their line and their column.
setCells :: Map (Int, Text) Text -> CsvText -> CsvText
setCells changes csv = csv{ctRows = map changed (ctRows csv)}
  where
    changed :: Row -> Row
    changed row = row{rwCells = zipWith (\column cell -> maybe cell cellOf (M.lookup (rwLine row, column) changes)) (csvHeader csv <> repeat "") (rwCells row)}

-- | The text with a column put first, its values given by line, unless it has it already.
withColumn :: Text -> Map Int Text -> CsvText -> CsvText
withColumn name cells csv
    | name `elem` csvHeader csv = csv
    | otherwise = CsvText{ctHeader = starting name (ctHeader csv), ctRows = [if blank row then row else starting (M.findWithDefault "" (rwLine row) cells) row | row <- ctRows csv]}
  where
    starting :: Text -> Row -> Row
    starting value row = row{rwCells = cellOf value : rwCells row}

-- | A cell holding this value, quoted only when it would not read back without.
cellOf :: Text -> Cell
cellOf value
    | T.any (`elem` [',', '"', '\n', '\r']) value = Cell ("\"" <> T.replace "\"" "\"\"" value <> "\"") value
    | otherwise = Cell value value

-- | What a table says: its columns, and its rows as wide as them.
data Grid = Grid
    { grColumns :: ![Text]
    , grRows :: ![[Text]]
    }
    deriving (Eq, Show)

gridOf :: CsvText -> Grid
gridOf csv = Grid{grColumns = csvHeader csv, grRows = map alHeld (csvRows csv)}

{- | The text of a table made to say this, each cell that says it already as it
was written. A row is the one it was by what it says, else by its cell in this
column, else the next one left. An empty text gives a new one.
-}
gridSaying :: Text -> Grid -> Text -> Either Text Text
gridSaying key asked text = do
    before <- if T.null (T.strip bare) then Right (CsvText (Row 1 [] lineEnd) []) else readCsv bare
    let result = mark <> showCsv (parted (madeOf before))
    if gridOf before == wanted
        then Right text
        else case readCsv result of
            Right csv | gridOf csv == wanted -> Right result
            Right _ -> Left "a row holds nothing"
            Left why -> Left why
  where
    wanted :: Grid
    wanted = Grid{grColumns = map T.strip (grColumns asked), grRows = map (map T.strip) (grRows asked)}

    bare, mark, lineEnd :: Text
    bare = withoutMark text
    mark = T.take (T.length text - T.length bare) text
    lineEnd = if T.isInfixOf crlf bare then crlf else "\n"

    crlf :: Text
    crlf = "\r\n"

    -- Every row but the last one ends its line.
    parted :: CsvText -> CsvText
    parted csv = case reverse (ctRows csv) of
        [] -> csv
        final : others -> CsvText{ctHeader = ended (ctHeader csv), ctRows = reverse (final : map ended others)}

    ended :: Row -> Row
    ended row = if T.null (rwEnd row) then row{rwEnd = lineEnd} else row

    madeOf :: CsvText -> CsvText
    madeOf before = CsvText{ctHeader = (ctHeader before){rwCells = zipWith remade (grColumns wanted) (map (cellAt (ctHeader before)) places)}, ctRows = above <> concat (zipWith rowOf (grRows wanted) rows)}
      where
        (above, held) = withBlanks (ctRows before)

        places :: [Maybe Int]
        places = paired [\column (_, name) -> column == name] (grColumns wanted) (zip [0 ..] (csvHeader before)) <&> fmap fst

        rows :: [Maybe (Row, [Row])]
        rows = paired [\row one -> row == saidBy one, sameKey, \_ _ -> True] (grRows wanted) held

        -- What a row says under the columns asked for.
        saidBy :: (Row, [Row]) -> [Text]
        saidBy (row, _) = map (maybe "" (T.strip . ceValue) . cellAt row) places

        sameKey :: [Text] -> (Row, [Row]) -> Bool
        sameKey row one = isJust (keyIn row) && keyIn row == keyIn (saidBy one)

        rowOf :: [Text] -> Maybe (Row, [Row]) -> [Row]
        rowOf row = \case
            Nothing -> [Row 0 (map cellOf row) lineEnd]
            Just (one, blanks) -> one{rwCells = zipWith remade row (map (cellAt one) places <> repeat Nothing)} : blanks

    keyIn :: [Text] -> Maybe Text
    keyIn = lookup key . zip (grColumns wanted)

    cellAt :: Row -> Maybe Int -> Maybe Cell
    cellAt row place = place >>= \at -> listToMaybe (drop at (rwCells row))

    remade :: Text -> Maybe Cell -> Cell
    remade value = \case
        Just cell | T.strip (ceValue cell) == value -> cell
        _other -> cellOf value

    -- The blank rows above the first, then each row with the blank ones below it.
    withBlanks :: [Row] -> ([Row], [(Row, [Row])])
    withBlanks all' = (first', go rest)
      where
        (first', rest) = span blank all'

        go :: [Row] -> [(Row, [Row])]
        go = \case
            [] -> []
            row : after -> let (blanks, others) = span blank after in (row, blanks) : go others
