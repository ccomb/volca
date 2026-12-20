{-# LANGUAGE OverloadedStrings #-}

{- | An impact category asked by its name, or by the short key a scoring set
gives it, where a tool otherwise takes its identifier: an assistant has the
name at hand, and reads a whole list for the identifier.
-}
module API.MCP.CategoryName (
    categoryKeys,
    categoryNamed,
) where

import API.Routes (CollectionAsk (..), collectionNotLoadedMessage)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import Method.Types (Method (..), MethodCollection (..), ScoringSet (..))
import Search.Normalize (queryWords)

{- | The keys of a collection's scoring sets, each with the category it stands
for. A key two sets give to different categories names neither.
-}
categoryKeys :: MethodCollection -> M.Map Text Text
categoryKeys held = M.mapMaybe agreed (M.unionsWith (<>) (map (M.map pure . ssVariables) (mcScoringSets held)))
  where
    agreed :: [Text] -> Maybe Text
    agreed names = case nubOrd names of
        [one] -> Just one
        _ -> Nothing

{- | The category these words name among the loaded collections: by its whole
name, else by its key, else by words only its name holds. Words several
categories answer to are refused with those names, and words none answers to
with every name there is.

A call naming no collection is read in the default one first, as the scores are.
-}
categoryNamed :: CollectionAsk -> Text -> M.Map Text MethodCollection -> Either Text UUID
categoryNamed ask asked loaded = case ask of
    Named c -> maybe (Left (collectionNotLoadedMessage c (M.keys loaded))) (namedIn . M.singleton c) (M.lookup c loaded)
    Unnamed preferred -> case preferred >>= \c -> M.singleton c <$> M.lookup c loaded of
        Just alone | not (null (readings alone)) -> namedIn alone
        _ -> namedIn loaded
  where
    namedIn :: M.Map Text MethodCollection -> Either Text UUID
    namedIn scope = case M.toList (M.fromList (readings scope)) of
        [(found, _)] -> Right found
        [] -> Left ("No impact category is named " <> asked <> ". " <> known scope)
        several -> Left (asked <> " names several impact categories: " <> T.intercalate "; " (nubOrd (map snd several)) <> ". Pass the whole name of one.")

    -- The first way of reading the words that finds a category is the one meant.
    readings :: M.Map Text MethodCollection -> [(UUID, Text)]
    readings scope = concat (find (not . null) (map (`matching` scope) [wholeName, key, someWords]))

    matching :: (MethodCollection -> Method -> Bool) -> M.Map Text MethodCollection -> [(UUID, Text)]
    matching holds scope = [(methodId m, methodName m) | held <- M.elems scope, m <- mcMethods held, holds held m]

    wholeName, key, someWords :: MethodCollection -> Method -> Bool
    wholeName _ m = same (methodName m) asked
    key held m = or [same k asked && name == methodName m | (k, name) <- M.toList (categoryKeys held)]
    someWords _ m = not (null (queryWords asked)) && all (`elem` queryWords (T.toLower (methodName m))) (queryWords (T.toLower asked))

    same :: Text -> Text -> Bool
    same a b = T.toCaseFold (T.strip a) == T.toCaseFold (T.strip b)

    known :: M.Map Text MethodCollection -> Text
    known scope = case M.toList scope of
        [] -> "No method collection is loaded."
        [(name, held)] -> "Those of " <> name <> ": " <> T.intercalate "; " (nubOrd (map methodName (mcMethods held))) <> "."
        many -> "Pass 'collection', one of " <> T.intercalate ", " (map fst many) <> ", or read their names with list_methods."
