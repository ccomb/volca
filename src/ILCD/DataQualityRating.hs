{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A process's quality rating as ILCD carries it: the
@dataSetDataQualityRating@ element of the Environmental Footprint's extension,
in @validation/common:other@, one @dataQualityRatings@ per component, named by
its @type@, holding one @dataQualityRating@ per criterion, with the rating in
words (@value@) and in a number (@numericValue@).

The extension's schema is not published where a program can fetch it, so the
words follow the example of the rules that define the rating, and all of them
live in 'ratingWord': the one place to change when the schema says otherwise.
A criterion not applicable is written @value="Not applicable"@ with no number,
so that a reader tells it from one not rated, which is not written at all.
-}
module ILCD.DataQualityRating (
    ratingNamespace,
    Component (..),
    Facet (..),
    RatingWord (..),
    ratingWord,
    WrittenRating (..),
    writtenRatings,
    StatedRating (..),
    readRatings,
) where

import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import QualityRating

-- | The namespace of the extension, its prefix free.
ratingNamespace :: Text
ratingNamespace = "http://eplca.jrc.ec.europa.eu/ILCD/Extensions/DQR/2024"

-- | The components the extension rates, each a @dataQualityRatings@.
data Component = InventoryValues | DataConnections | IncludedDatasets
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | What a @dataQualityRating@ rates, its @name@.
data Facet = Precision | Representativeness
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every word the extension writes.
data RatingWord
    = ComponentWord Component
    | FacetWord Facet
    | ValueWord Applicable

{- | The words written: the component's @type@, the criterion's @name@, the
rating's @value@, by the whole rating above it (1.5 and 2.0 are Very Good).
-}
ratingWord :: RatingWord -> Text
ratingWord = \case
    ComponentWord InventoryValues -> "Inventory values"
    ComponentWord DataConnections -> "Modelling of data connections"
    ComponentWord IncludedDatasets -> "Included data sets"
    FacetWord Precision -> "Precision"
    FacetWord Representativeness -> "Representativeness"
    ValueWord NotApplicable -> "Not applicable"
    ValueWord (Graded g)
        | gradeHalves g <= 2 -> "Excellent"
        | gradeHalves g <= 4 -> "Very Good"
        | gradeHalves g <= 6 -> "Good"
        | gradeHalves g <= 8 -> "Fair"
        | otherwise -> "Not acceptable"

-- | The @type@ a reader takes for a component: the word written, and the one the rules' text spells.
componentSpellings :: Component -> [Text]
componentSpellings c = ratingWord (ComponentWord c) : ["Included datasets" | c == IncludedDatasets]

-- | One criterion as the file writes it: its component, what it rates, and its rating.
data WrittenRating = WrittenRating
    { wrComponent :: !Component
    , wrFacet :: !Facet
    , wrRating :: !Applicable
    }
    deriving (Eq, Show)

-- | Every criterion of a complete rating, those not applicable included, in the order the components are written.
writtenRatings :: CompleteRating -> [WrittenRating]
writtenRatings r =
    [ WrittenRating InventoryValues Precision (Graded (gpPrecision (crInventory r)))
    , WrittenRating InventoryValues Representativeness (Graded (gpRepresentativeness (crInventory r)))
    , WrittenRating DataConnections Representativeness (linked lrConnections)
    , WrittenRating IncludedDatasets Precision (linked (gpPrecision . lrIncluded))
    , WrittenRating IncludedDatasets Representativeness (linked (gpRepresentativeness . lrIncluded))
    ]
  where
    linked :: (LinkedRating -> Grade) -> Applicable
    linked grade = maybe NotApplicable (Graded . grade) (crLinked r)

-- | One @dataQualityRating@ as a file states it, its component's @type@ beside it; an attribute left out is empty.
data StatedRating = StatedRating
    { srType :: !Text
    , srName :: !Text
    , srValue :: !Text
    , srNumeric :: !Text
    }
    deriving (Eq, Show)

-- | The criterion of the rating a component and a facet name.
criterionOf :: Component -> Facet -> Maybe (Either InventoryCriterion LinkedCriterion)
criterionOf component facet = case (component, facet) of
    (InventoryValues, Precision) -> Just (Left InventoryPrecision)
    (InventoryValues, Representativeness) -> Just (Left InventoryRepresentativeness)
    (IncludedDatasets, Precision) -> Just (Right IncludedPrecision)
    (IncludedDatasets, Representativeness) -> Just (Right IncludedRepresentativeness)
    (DataConnections, Representativeness) -> Just (Right ConnectionsRepresentativeness)
    (DataConnections, Precision) -> Nothing

{- | The rating the stated criteria make, and why each one left out does not
read: an unknown component or criterion, a number off the grid, or inventory
values said not applicable. The number is the rating; the words beside it are
not read, but for saying a criterion is not applicable.
-}
readRatings :: [StatedRating] -> (QualityRating, [Text])
readRatings = foldl' step (noQualityRating, [])
  where
    step :: (QualityRating, [Text]) -> StatedRating -> (QualityRating, [Text])
    step (q, leftOut) stated = either (\why -> (q, leftOut <> [why])) (\rate -> rate q leftOut) (rated stated)

    -- A criterion stated twice with two ratings reads as neither: which one the file means is not ours to choose.
    rated :: StatedRating -> Either Text (QualityRating -> [Text] -> (QualityRating, [Text]))
    rated stated = do
        component <- maybe (Left ("a data quality rating of type \"" <> srType stated <> "\", which is none of the components")) Right (find ((T.strip (srType stated) `elem`) . componentSpellings) [minBound .. maxBound])
        facet <- maybe (Left (named component <> " rates \"" <> srName stated <> "\", neither precision nor representativeness")) Right (find ((== T.strip (srName stated)) . ratingWord . FacetWord) [minBound .. maxBound])
        criterion <- maybe (Left (named component <> " has no precision")) Right (criterionOf component facet)
        rating <- applicable component facet stated
        case (criterion, rating) of
            (Left c, Graded g) -> Right (once (inventoryGrade c) (rateInventory c) g)
            (Left _, NotApplicable) -> Left (named component <> ": inventory values are always rated, never not applicable")
            (Right c, linked) -> Right (once (linkedGrade c) (rateLinked c) linked)
      where
        once :: (Eq a) => (QualityRating -> Maybe a) -> (Maybe a -> QualityRating -> QualityRating) -> a -> QualityRating -> [Text] -> (QualityRating, [Text])
        once held rate new q leftOut = case held q of
            Just old | old /= new -> (rate Nothing q, leftOut <> ["the data quality rating states " <> T.strip (srType stated) <> ", " <> T.strip (srName stated) <> " twice, with two ratings: neither is read"])
            _ -> (rate (Just new) q, leftOut)

    applicable :: Component -> Facet -> StatedRating -> Either Text Applicable
    applicable component facet stated = case T.strip (srNumeric stated) of
        "" | T.strip (srValue stated) == ratingWord (ValueWord NotApplicable) -> Right NotApplicable
        number -> maybe (Left (named component <> ", " <> ratingWord (FacetWord facet) <> ": \"" <> number <> "\" is not a rating from 1.0 to 4.0 by halves, or 5.0")) (Right . Graded) (readGrade number)

    named :: Component -> Text
    named c = "the data quality rating of " <> ratingWord (ComponentWord c)
