{-# LANGUAGE OverloadedStrings #-}

{- | A swap keeps the amount bought, whatever unit the new supplier sells in.

The root process buys 3.6 MJ of heat, in its own database or from a
dependency. Each database also sells power, in kWh: a swap of heat for power
buys 1 kWh of it, wherever the two suppliers live.
-}
module SwapUnitsSpec (spec) where

import Data.Bifunctor (first)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Test.Hspec

import API.Types (Substitution (..), SubstitutionScope (..))
import Matrix (Demand (..), accumulateDepDemandsWith, depDemandsToVector)
import Service (RootSolution (..), ServiceError, computeScalingVectorWithSubstitutionsCrossDB, serviceMessage)
import TestHelpers (mkDepLookupFromMap, mkSolverFromDb, unitDef)
import Types
import UnitConversion (UnitConfig, defaultDimensionOrder, mkUnitConfig)

import CrossDBRegionalLCIAFixture (kgUnit, linkAt, mkDB, mkUUID)
import DependencyLicenceSpec (referenceOf)

spec :: Spec
spec = describe "a swap between suppliers selling in two units" $ do
    let everywhere = AllConsumers
        atRoot = OneEdge (pidIn (root []) 0)
    it "converts the amount within one database" $ do
        boughtUnder (root []) (Substitution (own 1) (own 2) atRoot) `shouldReturn` Right ([1, 0, 1], [0, 0])
        boughtUnder (root []) (Substitution (own 1) (own 2) everywhere) `shouldReturn` Right ([1, 0, 1], [0, 0])
    it "converts the amount bought from another database instead" $ do
        boughtUnder (root []) (Substitution (own 1) (dependencys 1) atRoot) `shouldReturn` Right ([1, 0, 0], [0, 1])
        boughtUnder (root []) (Substitution (own 1) (dependencys 1) everywhere) `shouldReturn` Right ([1, 0, 0], [0, 1])
    it "converts the amount brought back from another database" $
        boughtUnder fromDep (Substitution (dependencys 0) (own 2) atRoot) `shouldReturn` Right ([1, 0, 1], [0, 0])
    it "converts the amount moved within another database" $
        boughtUnder fromDep (Substitution (dependencys 0) (dependencys 1) atRoot) `shouldReturn` Right ([1, 0, 0], [0, 1])
    it "adds it to what the new supplier already sold, in its own unit" $
        boughtUnder alsoPower (Substitution (own 1) (dependencys 1) atRoot) `shouldReturn` Right ([1, 0, 0], [0, 3])
    it "is refused where the two units measure different things" $
        boughtUnder (root []) (Substitution (own 1) (own 0) atRoot) `shouldReturn` Left "incompatible units"
    it "is refused where another database's supplier measures different things" $
        boughtUnder (secondIs (referenceOf 501){techUnitId = unitId kgUnit}) (Substitution (own 1) (dependencys 0) everywhere) `shouldReturn` Left "incompatible units"
    it "reads the unit of a treatment on the waste it takes" $ do
        boughtUnder heatTaken (Substitution (own 1) (own 2) atRoot) `shouldReturn` Right ([1, 0, 1], [0, 0])
        boughtUnder heatTaken (Substitution (own 1) (own 2) everywhere) `shouldReturn` Right ([1, 0, 1], [0, 0])
        boughtUnder heatTaken (Substitution (own 1) (own 0) atRoot) `shouldReturn` Left "incompatible units"
  where
    own, dependencys :: Int -> Text
    own = pidIn (root [])
    dependencys i = "dep::" <> pidIn dep i

pidIn :: Database -> Int -> Text
pidIn db = processIdToText db . fromIntegral

-- | The root's scalings under a swap, and what it asks of each process of the dependency.
boughtUnder :: Database -> Substitution -> IO (Either Text ([Double], [Double]))
boughtUnder db swap = do
    rootSolver <- mkSolverFromDb db "root"
    depSolver <- mkSolverFromDb dep "dep"
    let lookup_ = mkDepLookupFromMap (M.singleton "dep" (dep, depSolver))
    solved <- computeScalingVectorWithSubstitutionsCrossDB units lookup_ db "root" rootSolver 0 [swap]
    pure $ do
        RootSolution scaling _ links <- first refusal solved
        let demands = M.findWithDefault M.empty "dep" (accumulateDepDemandsWith db links scaling)
        Demand asked <- depDemandsToVector units "dep" dep demands
        pure (rounded scaling, rounded asked)
  where
    refusal :: ServiceError -> Text
    refusal why = if "units are incompatible" `T.isInfixOf` serviceMessage why then "incompatible units" else serviceMessage why
    rounded :: U.Vector Double -> [Double]
    rounded = map (\x -> fromIntegral (round (x * 1e9) :: Int) / 1e9) . U.toList

-- | A process sold by the kg that buys 3.6 of the second one, the seller of heat; the third sells power.
root :: [CrossDBLink] -> Database
root links =
    (selling 500 [kgUnit, megajoule, kilowattHour])
        { dbTechnosphereTriples = U.singleton (SparseTriple 1 0 3.6)
        , dbCrossDBLinks = links
        , dbDependsOn = ["dep"]
        }

-- | The same process buying its heat from the dependency.
fromDep :: Database
fromDep = (root (map inMegajoules (dbCrossDBLinks (linkAt (root []) dep "dep" 0 3.6)))){dbTechnosphereTriples = U.empty}
  where
    inMegajoules :: CrossDBLink -> CrossDBLink
    inMegajoules link = link{cdlExchangeUnit = "MJ"}

-- | The process with its own heat, which already buys 2 kWh of the dependency's power.
alsoPower :: Database
alsoPower = root (map inKilowattHours (dbCrossDBLinks (linkAt (root []) dep "dep" 1 2)))
  where
    inKilowattHours :: CrossDBLink -> CrossDBLink
    inKilowattHours link = link{cdlExchangeUnit = "kWh"}

-- | The process whose second one takes heat in, as a treatment takes its waste, instead of selling it.
heatTaken :: Database
heatTaken = secondIs (referenceOf 501){techUnitId = unitId megajoule, techRole = ReferenceInput}

-- | The process, its second one defined by another reference.
secondIs :: Exchange -> Database
secondIs reference = (root []){dbActivities = V.imap (\i act -> if i == 1 then act{activityLines = packExchanges [reference]} else act) (dbActivities (root []))}

-- | Heat, then power.
dep :: Database
dep = selling 600 [megajoule, kilowattHour]

selling :: Int -> [Unit] -> Database
selling offset sold =
    base
        { dbActivities = V.izipWith (\i unit act -> act{activityUnit = unitName unit, activityLines = packExchanges [(referenceOf (offset + i)){techUnitId = unitId unit}]}) (V.fromList sold) (dbActivities base)
        , dbUnits = M.fromList [(unitId unit, unit) | unit <- [kgUnit, megajoule, kilowattHour]]
        }
  where
    base :: Database
    base = mkDB offset (map (const "FR") sold) []

megajoule, kilowattHour :: Unit
megajoule = Unit{unitId = mkUUID 11, unitName = "MJ", unitSymbol = "MJ", unitComment = ""}
kilowattHour = Unit{unitId = mkUUID 12, unitName = "kWh", unitSymbol = "kWh", unitComment = ""}

units :: UnitConfig
units = mkUnitConfig defaultDimensionOrder (M.fromList [("kg", unitDef "mass" 1), ("MJ", unitDef "energy" 1), ("kWh", unitDef "energy" 3.6)])
