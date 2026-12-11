{-# LANGUAGE OverloadedStrings #-}

{- | A database has to characterize the flows it reaches, not only the ones it
owns.

An activity whose inventory comes from a dependency database carries that
dependency's biosphere flows: scoring reads the merged inventory of the whole
cross-database solve. The mapping cascade, though, used to be built on the root
database's own flows alone, so a dependency's flow reached only the rungs that
need no flow to point at: never the synonym bridge, the proxy edges or the
regional projection. The inventory was right, the factors were missing, and
nothing said so.
-}
module DependencyFlowClosureSpec (spec, install) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newEmptyTMVarIO, putTMVar, readTVarIO)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import SubstanceRegistry (Cas (..), readCas)
import System.Timeout (timeout)
import Test.Hspec

import Config (defaultConfig)
import qualified Database.Manager as DM
import Method.Mapping (
    LongTermMode (..),
    MatchStrategy (..),
    Resolution (..),
    computeRegionalizedLCIAScore,
    mtRegionalizedCF,
 )
import Method.Types (Method (..), MethodCF (..))
import qualified Method.Types as MT
import SynonymDB (buildFromPairs)
import Types

import CrossDBRegionalLCIAFixture (buildTables, kgUnit, kgUnitConfig, mkDB, mkUUID)
import TestHelpers (install)

collection :: DM.CollectionName
collection = DM.CollectionName "EF-3.1"

-- | The flow only the dependency database owns.
riverWater :: BiosphereFlow
riverWater =
    BiosphereFlow
        { bfId = mkUUID 501
        , bfName = "Water, river"
        , bfUnitId = unitId kgUnit
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (Compartment NaturalResource Nothing)
        }

-- | A flow the root database owns itself, unrelated to the dependency's.
methane :: BiosphereFlow
methane =
    BiosphereFlow
        { bfId = mkUUID 502
        , bfName = "Methane"
        , bfUnitId = unitId kgUnit
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (Compartment Air Nothing)
        }

{- | The root's own flow under the name the dependency also uses, with a lower
UUID so the merged map iterates it before the dependency's homonym.
-}
rootRiverWater :: BiosphereFlow
rootRiverWater = riverWater{bfId = mkUUID 500}

{- | A CF named for the method's own spelling of the substance. Only the synonym
bridge ties it to a flow, so it resolves nothing unless the flow is in reach.
-}
namedCF :: Text -> Double -> MethodCF
namedCF name value =
    MethodCF
        { mcfFlowRef = mkUUID 0
        , mcfFlowName = name
        , mcfDirection = MT.Input
        , mcfValue = value
        , mcfCompartment = Nothing
        , mcfCAS = CasAbsent
        , mcfUnit = "kg"
        , mcfConsumerLocation = Nothing
        }

mkMethod :: Text -> [MethodCF] -> Method
mkMethod name factors =
    Method
        { methodId = mkUUID 7001
        , methodName = name
        , methodDescription = Nothing
        , methodUnit = "kg"
        , methodCategory = name
        , methodMethodology = Nothing
        , methodFactors = factors
        }

-- | Replace a fixture database's own biosphere flows, rebuilding its indexes.
withOwnFlows :: [BiosphereFlow] -> Database -> Database
withOwnFlows flows db =
    addFlowNameIndexToDatabase db{dbBioFlows = M.fromList [(bfId f, f) | f <- flows]}

-- | The flows the effective mappings actually reach.
reachedFlows :: [(MethodCF, Maybe Resolution)] -> [UUID]
reachedFlows mappings = [bfId f | (_, Just (Resolution f _)) <- mappings]

{- | Root and dependency, both loaded. The root owns @rootFlows@ and declares
the dependency; the dependency owns 'riverWater'.
-}
setup :: [BiosphereFlow] -> IO (DM.DatabaseManager, Database)
setup rootFlows = do
    manager <- DM.initDatabaseManager defaultConfig DM.NoCache
    let dep = withOwnFlows [riverWater] (mkDB 1 ["FR"] [])
        root =
            (withOwnFlows rootFlows (mkDB 100 ["FR"] []))
                { dbDependsOn = ["dep"]
                , dbSynonymDB = Just (buildFromPairs [("river water", "Water, river")])
                }
    install manager "dep" dep
    install manager "root" root
    pure (manager, root)

spec :: Spec
spec = do
    describe "characterization over a database's flow closure" $ do
        it "reaches a dependency's flow through the synonym bridge" $ do
            (manager, root) <- setup []
            mappings <-
                DM.effectiveMethodMappings manager "root" collection root $
                    mkMethod "Water use" [namedCF "river water" 6.98]
            reachedFlows mappings `shouldContain` [bfId riverWater]

        it "leaves the root's own resolution alone when it also has dependencies" $ do
            (managerAlone, rootAlone) <- setup [methane]
            -- Same root, dependency removed: the baseline resolution to compare against.
            let solo = rootAlone{dbDependsOn = []}
            soloMappings <-
                DM.effectiveMethodMappings managerAlone "solo" collection solo $
                    mkMethod "Climate change" [namedCF "Methane" 29.8]
            (manager, root) <- setup [methane]
            mappings <-
                DM.effectiveMethodMappings manager "root" collection root $
                    mkMethod "Climate change" [namedCF "Methane" 29.8]
            reachedFlows mappings `shouldBe` reachedFlows soloMappings

        it "binds a name both databases declare to the root's own flow" $ do
            -- pickByCompartment reads its candidates in order, so a name index
            -- rebuilt over the merged map hands the homonym that sorts first (
            -- the dependency's), a factor the root used to resolve itself. The
            -- synonym fan-out downstream reaches both, which is its job; what
            -- the cascade picks here is the root's.
            (manager, root) <- setup [rootRiverWater]
            mappings <-
                DM.mapMethodToFlowsCached manager "root" collection root $
                    mkMethod "Water use" [namedCF "Water, river" 6.98]
            reachedFlows mappings `shouldBe` [bfId rootRiverWater]

        it "binds a CAS both databases declare to the root's own flow" $ do
            -- The dependency's flow sorts first, so only the root-first union
            -- of the two CAS indexes keeps the root's flow ahead of it.
            let water i name = riverWater{bfId = mkUUID i, bfName = name, bfCAS = readCas "7732-18-5"}
                rootWater = water 521 "Water, root spelling"
                depWater = water 520 "Water, dependency spelling"
            manager <- DM.initDatabaseManager defaultConfig DM.NoCache
            let root = (withOwnFlows [rootWater] (mkDB 100 ["FR"] [])){dbDependsOn = ["dep"]}
            install manager "dep" (withOwnFlows [depWater] (mkDB 1 ["FR"] []))
            install manager "root" root
            mappings <-
                DM.mapMethodToFlowsCached manager "root" collection root $
                    mkMethod "Water use" [(namedCF "water, unlisted" 1.0){mcfCAS = readCas "7732-18-5"}]
            reachedFlows mappings `shouldBe` [bfId rootWater]

        it "judges a flow synonym shared across the root and its dependencies" $ do
            -- Each database holds one of the two flows listing the synonym, so
            -- each alone would keep it; together it names two substances.
            let listingChromium i name =
                    methane{bfId = mkUUID i, bfName = name, bfSynonyms = M.singleton "en" (S.singleton "Chromium")}
                root = withOwnFlows [listingChromium 510 "Chromium III"] (mkDB 100 ["FR"] [])
                dep = withOwnFlows [listingChromium 511 "Chromium VI"] (mkDB 1 ["FR"] [])
            M.member "chromium" (unFlowsByName (clByName (flowClosure root [dep]))) `shouldBe` False

        it "awaits a match already under way instead of running it again" $ do
            -- The slot stands for the load-time warm-up matching this method.
            -- A score arriving meanwhile must take what that match hands over:
            -- a match gives one row per factor, found or not, so an empty
            -- answer for this one-factor method can only come from the slot.
            (manager, root) <- setup []
            let method = mkMethod "Water use" [namedCF "Water, river" 6.98]
            slot <- newEmptyTMVarIO
            atomically $
                modifyTVar' (DM.dmMethodMappingInflight manager) (M.insert ("root", collection, methodId method) slot)
            withAsync (DM.mapMethodToFlowsCached manager "root" collection root method) $ \waiting -> do
                timeout 100000 (length <$> wait waiting) >>= (`shouldBe` Nothing)
                atomically (putTMVar slot (Right []))
                wait waiting >>= (`shouldBe` 0) . length

        it "maps the flows an edit wrote, even matched from the version before it" $ do
            -- The load-time warm-up holds the version it was handed. An edit
            -- that writes a flow publishes a new version and clears the
            -- caches; a match the warm-up starts after that must not cache
            -- the closure of the version without the flow.
            (manager, before) <- setup []
            let edited = withOwnFlows [methane] before
                method = mkMethod "Climate change" [namedCF "Methane" 29.8]
            install manager "root" edited
            DM.clearMethodMappingCacheForDb manager "root"
            _ <- DM.mapMethodToFlowsCached manager "root" collection before method
            mappings <- DM.mapMethodToFlowsCached manager "root" collection edited method
            reachedFlows mappings `shouldBe` [bfId methane]

        it "drops a dependent's cached mapping when the dependency changes" $ do
            (manager, root) <- setup []
            _ <-
                DM.effectiveMethodMappings manager "root" collection root $
                    mkMethod "Water use" [namedCF "river water" 6.98]
            before <- readTVarIO (DM.dmMethodMappingCache manager)
            M.keys before `shouldSatisfy` any (\(dn, _, _) -> dn == "root")
            DM.clearMethodMappingCacheForDb manager "dep"
            after <- readTVarIO (DM.dmMethodMappingCache manager)
            M.keys after `shouldSatisfy` all (\(dn, _, _) -> dn /= "root")

    describe "cross-DB regionalized scoring" $
        it "scores a participating database that carries no regional factor, instead of zero" $ do
            -- One activity emitting 1 kg of the flow, and a method whose only
            -- factor is global: the regionalized dispatch still has to count it.
            let db = withOwnFlows [riverWater] (mkDB 1 ["FR"] [(0, 1.0)])
                emitting = db{dbBiosphereOrder = V.singleton (BioRow (bfId riverWater) Nothing)}
                mappings =
                    [
                        ( (namedCF "Water, river" 6.98){mcfFlowRef = bfId riverWater}
                        , Just (Resolution riverWater ByUUID)
                        )
                    ]
                tables = buildTables emitting mappings
            -- No regional factor, so 'fillRegionalActivityWeights' leaves the
            -- precomputed weights unfilled and the old code returned 0 here.
            mtRegionalizedCF tables `shouldBe` M.empty
            computeRegionalizedLCIAScore
                kgUnitConfig
                (dbUnits emitting)
                (dbBioFlows emitting)
                IncludeLongTerm
                emitting
                (U.fromList [1.0])
                M.empty
                tables
                `shouldBe` Right 6.98
