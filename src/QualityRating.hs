{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : QualityRating
Description : The rating an expert gives a dataset's quality

The Environmental Footprint rates a dataset on three components, inventory
values, included datasets and the modelling of data connections, each on its
precision and its representativeness (connections on representativeness
alone), from 1.0, the best, to 4.0 by halves; 5.0 says the quality is not
acceptable, and 4.5 does not exist. The rating is an expert's judgement, not a
computation, and there is no total.

Inventory values are always rated. Included datasets and data connections are
not applicable to a unit process that links to no other dataset, and then all
three of their criteria are.

Each criterion is set and erased alone: a rating half done is a real state of
the expert's work. 'completeRating' says what one lacks before a format that
writes the rating whole takes it.
-}
module QualityRating (
    Grade,
    gradeFromHalves,
    gradeHalves,
    gradeText,
    readGrade,
    notAcceptable,
    Applicable (..),
    applicableText,
    readApplicable,
    InventoryCriterion (..),
    LinkedCriterion (..),
    inventoryCriterionName,
    linkedCriterionName,
    QualityRating (..),
    noQualityRating,
    inventoryGrade,
    linkedGrade,
    rateInventory,
    rateLinked,
    GradePair (..),
    LinkedRating (..),
    CompleteRating (..),
    completeRating,
    completeGrades,
) where

import Control.DeepSeq (NFData)
import Data.Char (digitToInt, isDigit)
import Data.Maybe (isNothing)
import Data.Store (Store)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

{- | A rating of the grid: 1.0 to 4.0 by halves, or 5.0. Held as twice the
rating, so that no rounding ever makes two of them differ. Built by
'gradeFromHalves' and 'readGrade' only.
-}
newtype Grade = Grade Int
    deriving (Show, Eq, Ord, Generic, NFData, Store)

-- | The grade twice the number given makes, when the grid has it: 2 to 8, or 10.
gradeFromHalves :: Int -> Maybe Grade
gradeFromHalves n
    | (n >= 2 && n <= 8) || n == 10 = Just (Grade n)
    | otherwise = Nothing

-- | Twice the rating: 2 to 8, or 10.
gradeHalves :: Grade -> Int
gradeHalves (Grade n) = n

-- | The grade with one decimal, as the format writes it: @2.0@, @2.5@.
gradeText :: Grade -> Text
gradeText (Grade n) = T.pack (show (n `div` 2)) <> if even n then ".0" else ".5"

{- | A grade written @2@, @2.0@ or @2.5@: a spreadsheet may drop the decimal of
a whole number. Anything off the grid is none.
-}
readGrade :: Text -> Maybe Grade
readGrade stated = gradeFromHalves =<< halves (T.splitOn "." stated)
  where
    halves :: [Text] -> Maybe Int
    halves parts = case parts of
        [whole] -> (* 2) <$> digit whole
        [whole, "0"] -> (* 2) <$> digit whole
        [whole, "5"] -> (+ 1) . (* 2) <$> digit whole
        _ -> Nothing
    digit :: Text -> Maybe Int
    digit t = case T.unpack t of
        [c] | isDigit c -> Just (digitToInt c)
        _ -> Nothing

-- | 5.0: the quality the Environmental Footprint does not accept.
notAcceptable :: Grade -> Bool
notAcceptable (Grade n) = n == 10

-- | A criterion of included datasets or data connections: rated, or not applicable to the dataset.
data Applicable = NotApplicable | Graded !Grade
    deriving (Show, Eq, Generic, NFData, Store)

-- | The words a request and an answer say it in: @not applicable@, or the grade.
applicableText :: Applicable -> Text
applicableText a = case a of
    NotApplicable -> "not applicable"
    Graded g -> gradeText g

readApplicable :: Text -> Maybe Applicable
readApplicable stated
    | stated == applicableText NotApplicable = Just NotApplicable
    | otherwise = Graded <$> readGrade stated

-- | The criteria of inventory values, always rated.
data InventoryCriterion = InventoryPrecision | InventoryRepresentativeness
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | The criteria of included datasets and of data connections, which may not apply.
data LinkedCriterion = IncludedPrecision | IncludedRepresentativeness | ConnectionsRepresentativeness
    deriving (Eq, Ord, Show, Enum, Bounded)

inventoryCriterionName :: InventoryCriterion -> Text
inventoryCriterionName c = case c of
    InventoryPrecision -> "inventoryValues.precision"
    InventoryRepresentativeness -> "inventoryValues.representativeness"

linkedCriterionName :: LinkedCriterion -> Text
linkedCriterionName c = case c of
    IncludedPrecision -> "includedDatasets.precision"
    IncludedRepresentativeness -> "includedDatasets.representativeness"
    ConnectionsRepresentativeness -> "dataConnections.representativeness"

-- | The rating of a dataset, each criterion rated or not yet.
data QualityRating = QualityRating
    { qrInventoryPrecision :: !(Maybe Grade)
    , qrInventoryRepresentativeness :: !(Maybe Grade)
    , qrIncludedPrecision :: !(Maybe Applicable)
    , qrIncludedRepresentativeness :: !(Maybe Applicable)
    , qrConnectionsRepresentativeness :: !(Maybe Applicable)
    }
    deriving (Show, Eq, Generic, NFData, Store)

-- | A dataset no expert rated.
noQualityRating :: QualityRating
noQualityRating = QualityRating Nothing Nothing Nothing Nothing Nothing

inventoryGrade :: InventoryCriterion -> QualityRating -> Maybe Grade
inventoryGrade c = case c of
    InventoryPrecision -> qrInventoryPrecision
    InventoryRepresentativeness -> qrInventoryRepresentativeness

linkedGrade :: LinkedCriterion -> QualityRating -> Maybe Applicable
linkedGrade c = case c of
    IncludedPrecision -> qrIncludedPrecision
    IncludedRepresentativeness -> qrIncludedRepresentativeness
    ConnectionsRepresentativeness -> qrConnectionsRepresentativeness

-- | The rating with one criterion of inventory values set, or erased by none.
rateInventory :: InventoryCriterion -> Maybe Grade -> QualityRating -> QualityRating
rateInventory c g q = case c of
    InventoryPrecision -> q{qrInventoryPrecision = g}
    InventoryRepresentativeness -> q{qrInventoryRepresentativeness = g}

rateLinked :: LinkedCriterion -> Maybe Applicable -> QualityRating -> QualityRating
rateLinked c a q = case c of
    IncludedPrecision -> q{qrIncludedPrecision = a}
    IncludedRepresentativeness -> q{qrIncludedRepresentativeness = a}
    ConnectionsRepresentativeness -> q{qrConnectionsRepresentativeness = a}

-- | A precision and a representativeness.
data GradePair = GradePair
    { gpPrecision :: !Grade
    , gpRepresentativeness :: !Grade
    }
    deriving (Show, Eq)

-- | Included datasets and data connections, rated.
data LinkedRating = LinkedRating
    { lrIncluded :: !GradePair
    , lrConnections :: !Grade
    }
    deriving (Show, Eq)

{- | A rating every criterion of which is stated, as a format writes it whole.
No linked rating: included datasets and data connections are not applicable.
-}
data CompleteRating = CompleteRating
    { crInventory :: !GradePair
    , crLinked :: !(Maybe LinkedRating)
    }
    deriving (Show, Eq)

{- | The rating whole, or what keeps it from being: each criterion not rated,
or included datasets and data connections rated in part and not applicable in
part, which describes no dataset.
-}
completeRating :: QualityRating -> Either [Text] CompleteRating
completeRating q = case (qrInventoryPrecision q, qrInventoryRepresentativeness q, qrIncludedPrecision q, qrIncludedRepresentativeness q, qrConnectionsRepresentativeness q) of
    (Just p, Just r, Just ip, Just ir, Just cr) -> CompleteRating (GradePair p r) <$> linked ip ir cr
    _ -> Left (map (<> " is not rated") unrated)
  where
    unrated :: [Text]
    unrated =
        [inventoryCriterionName c | c <- [minBound .. maxBound], isNothing (inventoryGrade c q)]
            <> [linkedCriterionName c | c <- [minBound .. maxBound], isNothing (linkedGrade c q)]

    linked :: Applicable -> Applicable -> Applicable -> Either [Text] (Maybe LinkedRating)
    linked ip ir cr
        | Graded p <- ip, Graded r <- ir, Graded c <- cr = Right (Just (LinkedRating (GradePair p r) c))
        | all (== NotApplicable) [ip, ir, cr] = Right Nothing
        | otherwise = Left [T.intercalate ", " notApplicable <> " not applicable while the other criteria of included datasets and data connections are rated: they apply together or not at all"]

    notApplicable :: [Text]
    notApplicable = [linkedCriterionName c | c <- [minBound .. maxBound], linkedGrade c q == Just NotApplicable]

-- | Every grade of a complete rating.
completeGrades :: CompleteRating -> [Grade]
completeGrades r = pair (crInventory r) <> foldMap (\l -> pair (lrIncluded l) <> [lrConnections l]) (crLinked r)
  where
    pair :: GradePair -> [Grade]
    pair p = [gpPrecision p, gpRepresentativeness p]
