{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.KeptProcess
Description : A process taken out of its process model, with the lines it had

The lines are held as they were computed, not the files that gave them: a
process written by hand does not change with the engine nor with its unit
table, and one taken out of a model does not either.
-}
module Database.KeptProcess (
    KeptProcess (..),
    KeptLine (..),
    keptProcess,
    keptActivity,
) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.UUID as UUID

import Database.Line (ProcessTexts (..), Quantity (..), buildActivity, flowLine, productLine, recorded, supplierLine, treatmentLine)
import Database.RecipeFile (SupplierHome, Taken (..))
import Types

data KeptProcess = KeptProcess
    { kpTexts :: !ProcessTexts
    , kpAmount :: !Double
    -- ^ How much of its product it makes, in the unit row beside.
    , kpUnit :: !UUID
    , kpLines :: ![KeptLine]
    }
    deriving (Eq, Show)

data KeptLine
    = KeptSupply !Taken !SupplierHome !ProcessRef !Quantity
    | -- | An emission or a resource, in the unit its flow is recorded in.
      KeptFlow !BioDirection !UUID !Double !(Maybe Text)
    deriving (Eq, Show)

{- | What a process computed by its model holds, under the texts its files give.
Refused for a process that no model computed: its lines can say more than this
keeps.
-}
keptProcess :: ProcessTexts -> Activity -> Either Text KeptProcess
keptProcess texts act = case filter exchangeIsReference (exchanges act) of
    [made] -> KeptProcess texts (exchangeAmount made) (exchangeUnitId made) <$> traverse line (filter (not . exchangeIsReference) (exchanges act))
    _ -> Left (activityName act <> " does not make one product")
  where
    line :: Exchange -> Either Text KeptLine
    line one = case one of
        BiosphereExchange{} -> Right (KeptFlow (bioDirection one) (bioFlowId one) (bioAmount one) (bioComment one))
        TechnosphereExchange{} -> supply AsInput one (techSupplierClaim one)
        WasteExchange{} -> supply AsWaste one (waSupplierClaim one)

    supply :: Taken -> Exchange -> SupplierClaim -> Either Text KeptLine
    supply taken one claim = case claimedRecord claim of
        Just supplier -> Right (KeptSupply taken (rsDatabase supplier) (ProcessRef (rsActivity supplier) (exchangeFlowId one)) Quantity{quAmount = exchangeAmount one, quUnit = exchangeUnitId one, quComment = exchangeComment one})
        Nothing -> Left ("a line of " <> activityName act <> " does not say which supplier was found for it")

-- | The process again, in a database that holds its flows and its units.
keptActivity :: Database -> ProcessRef -> KeptProcess -> Either Text Activity
keptActivity db ref kept = do
    unit <- held "unit" (kpUnit kept) (dbUnits db)
    inventory <- traverse line (kpLines kept)
    pure (buildActivity (kpTexts kept) (unitName unit) (productLine ReferenceProduct ref Quantity{quAmount = kpAmount kept, quUnit = kpUnit kept, quComment = Nothing} : inventory))
  where
    line :: KeptLine -> Either Text Exchange
    line = \case
        KeptSupply AsInput home supplier quantity -> Right (supplierLine (recorded home supplier) quantity)
        KeptSupply AsWaste home supplier quantity -> Right (treatmentLine (recorded home supplier) quantity)
        KeptFlow direction flow amount comment -> (\found -> flowLine found direction amount comment) <$> held "flow" flow (dbBioFlows db)

    held :: Text -> UUID -> M.Map UUID a -> Either Text a
    held what key = maybe (Left ("this database has no " <> what <> " " <> UUID.toText key <> ", which " <> ptName (kpTexts kept) <> " uses")) Right . M.lookup key
