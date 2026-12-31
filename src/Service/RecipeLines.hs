{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where the numbers of a process that a process model computes come from.
module Service.RecipeLines (recipeLinesOf) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T

import API.Types (LineExceptionAPI (..), LineReachesAPI (..), ReachedKind (..), RecipeCellAPI (..), RecipeLineAPI (..), RecipeLinesAPI (..))
import Database.Block (vocabularyOf)
import Database.Recipe (Blocking, CellRead (..), Counted (..), Given (..), Reached (..), Supplier (..), Way (..), blockingText, notCountedText, originsOf)
import Database.RecipeFile (ColumnName (..), DatabaseName (..), Exception (..), LineMade (..), LineName (..), RecipeLine (..), RecipeName (..), RowKey (..), Stated (..), SupplierHome (..), SupplierId (..), TableName (..), Taken (..), Variant (..), VariantLine (..), cellReasonText)
import Service (ServiceError (..), madeAs, resolveActivityAndProcessId)
import Types (Activity (..), BioDirection (..), BiosphereFlow (..), Database (..), ProcessRef (..), Recipes (..), madeVariants, processRefText)
import UnitConversion (UnitConfig)

{- | Where the numbers of a process come from: the lines of the recipe it is
computed from, with the cells they read. Only a process of the model has any.
-}
recipeLinesOf :: UnitConfig -> Database -> Text -> Either ServiceError RecipeLinesAPI
recipeLinesOf units db processText = do
    (pid, act) <- resolveActivityAndProcessId db processText
    variant@(Variant (RecipeName recipe) (RowKey row)) <-
        maybe (Left (NoSuchLine (activityName act <> " is computed by no process model: its lines hold the amounts its author gave."))) Right (madeAs db pid)
    given <- first (stopped act) (originsOf (vocabularyOf units db) (rsBook (dbRecipes db)) variant)
    pure RecipeLinesAPI{rlaRecipe = recipe, rlaVariant = row, rlaLines = map lineOf given}
  where
    stopped :: Activity -> NonEmpty Blocking -> ServiceError
    stopped act reasons = ChainRefused (activityName act <> " can no longer be computed: " <> T.intercalate "; " (map blockingText (NE.toList reasons)))

    lineOf :: Given -> RecipeLineAPI
    lineOf one =
        RecipeLineAPI
            { liaLine = name
            , liaFormula = stText (rlAmount line)
            , liaValue = gvStated one
            , liaUnit = rlUnit line
            , liaCells = map cellOf (gvCells one)
            , liaException = case vlMade (gvLine one) of
                AsWritten -> Nothing
                ReplacedBy _ why -> Just (LineExceptionAPI (cellReasonText (exReason why)) False)
                AddedBy why -> Just (LineExceptionAPI (cellReasonText (exReason why)) True)
            , liaReaches = either (const Nothing) (Just . reachesOf) (gvCounts one)
            , liaNotCounted = either (Just . notCountedText) (const Nothing) (gvCounts one)
            }
      where
        line :: RecipeLine
        line = vlLine (gvLine one)

        LineName name = rlName line

    cellOf :: CellRead -> RecipeCellAPI
    cellOf CellRead{crTable = TableName table, crRow = row, crColumn = ColumnName column, crValue = value, crSources = sources} =
        RecipeCellAPI{ceaTable = table, ceaRow = (\(RowKey key) -> key) <$> row, ceaColumn = column, ceaValue = value, ceaSources = sources}

    reachesOf :: Counted -> LineReachesAPI
    reachesOf counted = case reWay (coReached counted) of
        Supplied taken supplier ->
            let (database, process) = supplierOf supplier
             in (reaching counted (takenKind taken)){lraProcessId = processRefText <$> process, lraDatabase = database}
        Exchanged direction flow -> (reaching counted (directionKind direction)){lraFlowId = Just (bfId flow)}

    reaching :: Counted -> ReachedKind -> LineReachesAPI
    reaching counted kind =
        LineReachesAPI
            { lraKind = kind
            , lraName = reCalled (coReached counted)
            , lraProcessId = Nothing
            , lraDatabase = Nothing
            , lraFlowId = Nothing
            , lraAmount = coAmount counted
            , lraUnit = snd (reUnit (coReached counted))
            }

    supplierOf :: Supplier -> (Maybe Text, Maybe ProcessRef)
    supplierOf = \case
        Recorded found -> (homeName (siHome found), Just (ProcessRef (siActivity found) (siProduct found)))
        OfModel variant -> (Nothing, lookup variant (madeVariants (dbRecipes db)))

    homeName :: SupplierHome -> Maybe Text
    homeName = \case
        Here -> Nothing
        In (DatabaseName name) -> Just name

    takenKind :: Taken -> ReachedKind
    takenKind = \case
        AsInput -> ReachedInput
        AsWaste -> ReachedWaste

    directionKind :: BioDirection -> ReachedKind
    directionKind = \case
        Emission -> ReachedEmission
        Resource -> ReachedResource
