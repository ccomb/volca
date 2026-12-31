{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.EntryKind
Description : The lists of what a process states about itself

Apart from @Database.ActivityEntry@, which reads the values and needs the whole
process, so that a recipe names a list by its type too.
-}
module Database.EntryKind (
    EntryKind (..),
    kindName,
    parseKind,
) where

import Data.List (find)
import Data.Text (Text)

-- | Which list of a process an entry belongs to.
data EntryKind = Documentation | Classification | Dates | Editions | QualityRatings
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | The word a journal and an answer name the kind by.
kindName :: EntryKind -> Text
kindName = \case
    Documentation -> "documentation"
    Classification -> "classification"
    Dates -> "date"
    Editions -> "edition"
    QualityRatings -> "qualityRating"

parseKind :: Text -> Maybe EntryKind
parseKind word = find ((== word) . kindName) [minBound .. maxBound]
