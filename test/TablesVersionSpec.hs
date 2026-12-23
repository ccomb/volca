{-# LANGUAGE OverloadedStrings #-}

{- | The factor tables cached under a database's name are read at that
database's matrix rows and columns. An edit replaces the database under the
name while requests still hold the version before it: each must read tables
built from the version it holds, and neither may leave its own to the other.
-}
module TablesVersionSpec (spec) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newEmptyTMVarIO, putTMVar)
import Control.Exception (evaluate)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import System.Mem.StableName (makeStableName)
import System.Timeout (timeout)
import Test.Hspec

import Config (defaultConfig)
import qualified Database.Manager as DM
import Database.Rebuild (deleteActivities)
import Method.Mapping (MethodSetEntry (..), MethodSetTables (..), MethodTables, mtRegionalActivityWeights, rawWeights)
import Method.Types (Method (..))
import Types

import CrossDBRegionalLCIAFixture (flowUUID, kgUnit, mkDB, mkUUID, prodUUID, regionalMappings)
import TestHelpers (install, reference)

collection :: DM.CollectionName
collection = DM.CollectionName "EF-3.1"

-- | One kilogram counts 1 in France and 5 in Germany.
regional :: Method
regional =
    Method
        { methodId = mkUUID 7001
        , methodName = "Climate change, by place"
        , methodDescription = Nothing
        , methodUnit = "kg"
        , methodCategory = "Climate change"
        , methodMethodology = Nothing
        , methodFactors = map fst (regionalMappings [("FR", 1), ("DE", 5)])
        }

{- | The same process before and after an edit moved it from France to Germany:
same rows, same columns, same amounts, so nothing but which version they are
tells the two apart.
-}
inFrance, inGermany :: Database
inFrance = located "FR"
inGermany = located "DE"

{- | A process emitting one kilogram at a place, put through the rebuild every
edit goes through: that rebuild is what tells one version from the next.
-}
located :: Text -> Database
located place = either (error . show) id (deleteActivities [] base{dbActivities = V.map emitting (dbActivities base)})
  where
    base = mkDB 1 [place] []
    emitting activity = activity{activityLines = packExchanges [(reference (prodUUID 1)){techUnitId = unitId kgUnit}, oneKilogram]}
    oneKilogram =
        BiosphereExchange
            { bioFlowId = flowUUID
            , bioAmount = 1
            , bioUnitId = unitId kgUnit
            , bioDirection = Emission
            , bioLocation = LocationNone
            , bioComment = Nothing
            , bioPedigree = Nothing
            , bioFormula = Nothing
            , bioSpread = Nothing
            }

weightsOf :: MethodTables -> Maybe [Double]
weightsOf = fmap (U.toList . rawWeights) . mtRegionalActivityWeights

setWeightsOf :: MethodSetTables -> [Maybe [Double]]
setWeightsOf = map (weightsOf . mseTables) . V.toList . msRegional

tablesOf :: DM.DatabaseManager -> Database -> IO MethodTables
tablesOf manager db = DM.mapMethodToTablesCached manager "db" collection db regional

setOf :: DM.DatabaseManager -> Database -> IO MethodSetTables
setOf manager db = DM.mapMethodSetToTablesCached manager "db" collection db [regional]

-- | An engine where the edit has just landed, its caches cleared.
edited :: IO DM.DatabaseManager
edited = do
    manager <- DM.initDatabaseManager defaultConfig DM.NoCache
    install manager "db" inFrance
    install manager "db" inGermany
    DM.clearMethodMappingCacheForDb manager "db"
    pure manager

spec :: Spec
spec = describe "factor tables of a database edited while a request holds the version before" $ do
    it "leaves the edited database its own factors when the request before it asks first" $ do
        manager <- edited
        weightsOf <$> tablesOf manager inFrance `shouldReturn` Just [1]
        weightsOf <$> tablesOf manager inGermany `shouldReturn` Just [5]

    it "gives the request the factors of the version it holds once the edited one has its own" $ do
        manager <- edited
        weightsOf <$> tablesOf manager inGermany `shouldReturn` Just [5]
        weightsOf <$> tablesOf manager inFrance `shouldReturn` Just [1]

    it "does both for a set of methods" $ do
        manager <- edited
        setWeightsOf <$> setOf manager inFrance `shouldReturn` [Just [1]]
        setWeightsOf <$> setOf manager inGermany `shouldReturn` [Just [5]]
        setWeightsOf <$> setOf manager inFrance `shouldReturn` [Just [1]]

    it "asks again when the build it waited for was started before the edit" $ do
        manager <- edited
        beforeEdit <- tablesOf manager inFrance
        version <- makeStableName =<< evaluate (dbBiosphereOrder inFrance)
        slot <- newEmptyTMVarIO
        let key = DM.TablesKey "db" collection DM.AsLoaded (methodId regional)
            inflight = DM.vcInflight (DM.dmMethodTablesCache manager)
        atomically $ modifyTVar' inflight (M.insert key slot)
        withAsync (tablesOf manager inGermany) $ \waiting -> do
            timeout 100000 (weightsOf <$> wait waiting) `shouldReturn` Nothing
            atomically $ do
                modifyTVar' inflight (M.delete key)
                putTMVar slot (Right (DM.BuiltFrom version beforeEdit))
            weightsOf <$> wait waiting `shouldReturn` Just [5]

    it "builds the tables of each version once, however often the two alternate" $ do
        manager <- edited
        let builtFor db = makeStableName =<< evaluate =<< tablesOf manager db
        firsts <- mapM builtFor [inFrance, inGermany]
        mapM builtFor [inFrance, inGermany] >>= (`shouldBe` True) . (== firsts)
