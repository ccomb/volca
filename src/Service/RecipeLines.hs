{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The lines of a process model: where the numbers of a process come from, and those of files that are not written.
module Service.RecipeLines (recipeLinesOf, sheetToAPI) where

import Data.Aeson (Object)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

import API.Types (LineExceptionAPI (..), LineReachesAPI (..), ReachedKind (..), RecipeCellAPI (..), RecipeLineAPI (..), RecipeLinesAPI (..), RecipesSheetAPI (..), SheetLineAPI (..), SheetProcessAPI (..), SheetVariantAPI (..), SupplierCandidateAPI (..), SupplierChoiceAPI (..))
import Data.Validation (Validation (..), failure, toEither)
import Database.Author (IdentityWords (..))
import Database.Block (vocabularyOf)
import Database.Recipe (Blocking, CellRead (..), Counted (..), Given (..), Reached (..), Supplier (..), Way (..), blockingText, notCountedText, originsOf)
import Database.RecipeFile (ColumnName (..), DatabaseName (..), Exception (..), FileName (..), LineMade (..), LineName (..), RecipeLine (..), RecipeName (..), RowKey (..), Stated (..), SupplierHome (..), SupplierId (..), SupplierKey (..), SupplierWords (..), TableName (..), Taken (..), Variant (..), VariantLine (..), cellReasonText)
import Database.RecipeSaid (saidBy)
import Database.RecipeWrite (Choice (..), Named (..), Offer (..), Sheet (..), SheetVariant (..))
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
    pure RecipeLinesAPI{rlaRecipe = recipe, rlaVariant = row, rlaLines = map (lineOf (M.fromList (madeVariants (dbRecipes db)))) given}
  where
    stopped :: Activity -> NonEmpty Blocking -> ServiceError
    stopped act reasons = ChainRefused (activityName act <> " can no longer be computed: " <> T.intercalate "; " (map blockingText (NE.toList reasons)))

{- | A model line by line, or why one of its files cannot be told as what it says.
The variants are those of one recipe when it is named.
-}
sheetToAPI :: Maybe Text -> Sheet -> Either (NonEmpty Text) RecipesSheetAPI
sheetToAPI only sheet = do
    said <- toEither (M.traverseWithKey saying (shFiles sheet))
    shown <- maybe (Right (shVariants sheet)) variantsOf only
    pure
        RecipesSheetAPI
            { rshSays = M.mapKeysMonotonic (\(FileName name) -> name) said
            , rshVariants = map variantToAPI (M.toAscList shown)
            , rshChoices = map choiceToAPI (M.toAscList (shChoices sheet))
            , rshRefusals = shRefusals sheet
            }
  where
    saying :: FileName -> Text -> Validation (NonEmpty Text) Object
    saying file@(FileName name) = either (failure . ((name <> ": ") <>)) Success . saidBy file

    variantsOf :: Text -> Either (NonEmpty Text) (Map Variant SheetVariant)
    variantsOf recipe
        | FileName (recipe <> ".toml") `M.member` shFiles sheet = Right (M.filterWithKey (\(Variant name _) _ -> name == RecipeName recipe) (shVariants sheet))
        | otherwise = Left (NE.singleton ("the model has no recipe " <> recipe))

    processes :: Map Variant ProcessRef
    processes = M.mapMaybe (either (const Nothing) (Just . naRef) . svNamed) (shVariants sheet)

    variantToAPI :: (Variant, SheetVariant) -> SheetVariantAPI
    variantToAPI (Variant (RecipeName recipe) (RowKey row), found) =
        SheetVariantAPI
            { shvRecipe = recipe
            , shvVariant = row
            , shvProcess = either (const Nothing) (Just . processOf) (svNamed found)
            , shvMade = svMade found
            , shvWaits = map blockingText (svWaits found)
            , shvLines = [SheetLineAPI{shlLine = name, shlWaits = either (map blockingText . NE.toList) (const []) one, shlGiven = either (const Nothing) (Just . lineOf processes) one} | (written, one) <- svLines found, let LineName name = rlName (vlLine written)]
            }

    processOf :: Named -> SheetProcessAPI
    processOf Named{naRef = ref, naWords = said} = SheetProcessAPI{shpProcessId = processRefText ref, shpName = iwProcess said, shpPlace = iwPlace said, shpProduct = iwProduct said, shpUnit = iwUnit said}

    choiceToAPI :: (SupplierKey, Choice) -> SupplierChoiceAPI
    choiceToAPI (SupplierKey key, choice) = case choice of
        Nearest offers -> SupplierChoiceAPI key False (map candidate offers)
        Matching offers -> SupplierChoiceAPI key True (map candidate (NE.toList offers))

    candidate :: Offer -> SupplierCandidateAPI
    candidate Offer{ofRef = ref, ofWords = said} = SupplierCandidateAPI{scdProcessId = processRefText ref, scdName = swProcess said, scdPlace = swPlace said, scdProduct = swProduct said, scdUnit = swUnit said, scdDatabase = homeName (swDatabase said)}

-- | What a line gives, the identifier of each variant being the one it is made under.
lineOf :: Map Variant ProcessRef -> Given -> RecipeLineAPI
lineOf processes one =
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
        , liaReaches = either (const Nothing) (Just . reachesOf processes) (gvCounts one)
        , liaNotCounted = either (Just . notCountedText) (const Nothing) (gvCounts one)
        }
  where
    line :: RecipeLine
    line = vlLine (gvLine one)

    LineName name = rlName line

cellOf :: CellRead -> RecipeCellAPI
cellOf CellRead{crTable = TableName table, crRow = row, crColumn = ColumnName column, crValue = value, crSources = sources} =
    RecipeCellAPI{ceaTable = table, ceaRow = (\(RowKey key) -> key) <$> row, ceaColumn = column, ceaValue = value, ceaSources = sources}

reachesOf :: Map Variant ProcessRef -> Counted -> LineReachesAPI
reachesOf processes counted = case reWay (coReached counted) of
    Supplied taken supplier ->
        let (database, process) = supplierOf processes supplier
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

supplierOf :: Map Variant ProcessRef -> Supplier -> (Maybe Text, Maybe ProcessRef)
supplierOf processes = \case
    Recorded found -> (homeName (siHome found), Just (ProcessRef (siActivity found) (siProduct found)))
    OfModel variant -> (Nothing, M.lookup variant processes)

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
