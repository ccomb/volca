{-# LANGUAGE TupleSections #-}

{- |
Module      : Database.Takes
Description : What a line of a process takes, whoever wrote it

A line written by hand is linked to its supplier, and one that a model computed
records where its supplier was found. Comparing the two, or writing the one as
the other, asks them the same thing.
-}
module Database.Takes (
    Takes (..),
    LineTaken (..),
    takenIn,
) where

import Data.Foldable (asum)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Database.RecipeFile (DatabaseName (..), SupplierHome (..))
import Types
import UnitConversion (UnitConfig, convertUnit)

data Takes = Takes
    { tkFlow, tkUnit :: !UUID
    , tkSupplier :: !(Maybe UUID)
    , tkHome :: !(Maybe SupplierHome)
    -- ^ Where that supplier is, for two releases can give a process one identifier. 'Nothing' for a line that finds it nowhere.
    , tkIn :: !Bool
    }
    deriving (Eq, Ord)

-- | What a line takes, and how much of it in the unit beside.
data LineTaken = LineTaken
    { ltTakes :: !Takes
    , ltAmount :: !Double
    }

{- | What a line of this process takes, in the unit its flow is counted in: a
person who writes 500 g states the 0.5 kg a model computes. To be given its
database once for many lines.
-}
takenIn :: UnitConfig -> Database -> ProcessRef -> Exchange -> LineTaken
takenIn units db = line
  where
    line :: ProcessRef -> Exchange -> LineTaken
    line ref one = LineTaken{ltTakes = Takes{tkFlow = exchangeFlowId one, tkUnit = unit, tkSupplier = statedSupplier one, tkHome = homeOf ref one =<< statedSupplier one, tkIn = exchangeIsInput one}, ltAmount = amount}
      where
        unit :: UUID
        amount :: Double
        (unit, amount) = fromMaybe (exchangeUnitId one, exchangeAmount one) $ do
            counted <- asum [tfUnitId <$> M.lookup (exchangeFlowId one) (dbTechFlows db), wfUnitId <$> M.lookup (exchangeFlowId one) (dbWasteFlows db), bfUnitId <$> M.lookup (exchangeFlowId one) (dbBioFlows db)]
            from <- M.lookup (exchangeUnitId one) (dbUnits db)
            to <- M.lookup counted (dbUnits db)
            (counted,) <$> convertUnit units (unitName from) (unitName to) (exchangeAmount one)

    -- A line of the model says where its supplier was found; one written by hand is linked to it.
    homeOf :: ProcessRef -> Exchange -> UUID -> Maybe SupplierHome
    homeOf ref one supplier =
        asum
            [ rsDatabase <$> claimedRecord (exchangeSupplierClaim one)
            , Here <$ findProcessId db supplier (exchangeFlowId one)
            , In . DatabaseName <$> M.lookup (ref, ProcessRef supplier (exchangeFlowId one)) linkedIn
            ]

    -- By who buys and what is bought: a line that names its supplier is linked to one database.
    linkedIn :: Map (ProcessRef, ProcessRef) Text
    linkedIn = M.fromList [((ProcessRef (cdlConsumerActUUID link) (cdlConsumerProdUUID link), ProcessRef (cdlSupplierActUUID link) (cdlConsumerFlowId link)), cdlSourceDatabase link) | link <- dbCrossDBLinks db]
