{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.RecipeSaid
Description : The files of a process model as what they say

A program that changes one amount of a model should not have to write TOML or
CSV. It can give a file as what it is to say: for a recipe, the keys and the
values of its text, and for a table, @columns@ and @rows@. The database keeps
texts all the same, and a text changes only where it says something else.
-}
module Database.RecipeSaid (
    FileSent (..),
    saidBy,
    textSent,
) where

import Control.Lens ((&), (?~))
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), withObject, (.:), (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.OpenApi (NamedSchema (..), ToSchema (..), declareSchemaRef, oneOf)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T

import Data.CsvText (Grid (..), gridOf, gridSaying, readCsv)
import Data.TomlText (Layout (..), saidByToml, tomlSaying)
import Database.EntryKind (kindName)
import Database.RecipeFile (ColumnName (..), FileKind (..), FileName (..), TableName (..), fileKind, rowColumn)

-- | A file of a process model to write.
data FileSent
    = AsText !Text
    | -- | What its text is to say, as 'saidBy' gives it.
      AsSaid !Object
    deriving (Eq, Show)

instance ToJSON FileSent where
    toJSON = \case
        AsText text -> String text
        AsSaid said -> Object said

instance FromJSON FileSent where
    parseJSON = \case
        String text -> pure (AsText text)
        Object said -> pure (AsSaid said)
        _other -> fail "a file is its whole text, or an object of what it says"

instance ToSchema FileSent where
    declareNamedSchema _ = do
        text <- declareSchemaRef (Proxy :: Proxy Text)
        said <- declareSchemaRef (Proxy :: Proxy Object)
        pure (NamedSchema (Just "FileSent") (mempty & oneOf ?~ [text, said]))

-- | What a file of this name says, or why its text does not read.
saidBy :: FileName -> Text -> Either Text Object
saidBy file text = case fileKind file of
    Just (CsvFile _) -> asObject . gridOf <$> readCsv text
    Just (TomlFile _) -> saidByToml text
    Nothing -> Left misnamed
  where
    asObject :: Grid -> Object
    asObject grid = KM.fromList ["columns" .= grColumns grid, "rows" .= grRows grid]

{- | The text of a file as it is sent: the very text, or the one the database
keeps made to say what is asked. A file it does not keep is written from nothing.
-}
textSent :: FileName -> Maybe Text -> FileSent -> Either Text Text
textSent file kept = \case
    AsText text -> Right text
    AsSaid said -> case fileKind file of
        Just (CsvFile (TableName name)) -> first T.pack (parseEither asGrid (Object said)) >>= \grid -> gridSaying (rowsToldBy name grid) grid before
        Just (TomlFile _) -> tomlSaying recipeLayout said before
        Nothing -> Left misnamed
  where
    before :: Text
    before = fromMaybe "" kept

    -- A table of its own rows has a column of its name, a list numbers them.
    rowsToldBy :: Text -> Grid -> Text
    rowsToldBy name grid = if name `elem` grColumns grid then name else numbered
      where
        ColumnName numbered = rowColumn

    asGrid :: Value -> Parser Grid
    asGrid = withObject "table" $ \fields -> case KM.keys (KM.filterWithKey (\key _ -> key `notElem` ["columns", "rows"]) fields) of
        [] -> Grid <$> fields .: "columns" <*> fields .: "rows"
        key : _ -> fail ("unknown key " <> K.toString key <> ": a table is said by its columns and its rows")

misnamed :: Text
misnamed = "a file is named with letters, digits and _, then .csv or .toml"

-- | A recipe as the guide writes one.
recipeLayout :: Layout
recipeLayout =
    Layout
        { loNamed = ["variant", "line", "check"]
        , loOrder = ["name", "variants", "process", "place", "product", "description"] <> map kindName [minBound .. maxBound] <> ["variant", "check", "line", "kind", "for_each", "recipe", "supplier", "flow", "amount", "unit", "left", "right", "within", "accept", "replace", "remove", "add", "reason", "computed", "inputs", "emissions", "resources", "wastes", "checks", "exceptions", "taken_from", "database", "added", "processes", "licence", "licence_text", "refuses", "attribution", "accept", "usage"]
        }
