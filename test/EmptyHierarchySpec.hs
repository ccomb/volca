{-# LANGUAGE OverloadedStrings #-}

{- | An empty location hierarchy means no hierarchy, on every way a database is
linked.

When the geographies file a configuration names cannot be read, the engine
runs with no hierarchy rather than the built-in one. The load, the staged
relink and the relink of a loaded database each build their own linking
context, so each must take the hierarchy it is given, or the same database
picks one supplier at load and another at its next relink.
-}
module EmptyHierarchySpec (spec) where

import qualified Data.Map.Strict as M
import Test.Hspec

import Database.CrossLinking (IndexedDatabase, LinkingContext (..), buildIndexedDatabase, defaultLinkingThreshold, emptyAliasMap, locationHierarchy)
import Database.Loader (findAllCrossDBLinks, fixActivityLinksWithCrossDB, relinkSimpleDatabase)
import Method.Types (Location)
import SynonymDB (emptySynonymDB)
import TestHelpers (mkActivity, mkTechFlow, reference, techInput, units)
import Types
import UnitConversion (defaultUnitConfig)

spec :: Spec
spec = describe "a demand at FR that only a supplier at RER answers, under the parent policy" $ do
    it "links through RER when the built-in hierarchy is given" $
        length (cdlLinks (relinked locationHierarchy)) `shouldBe` 1

    it "links nothing at load when the hierarchy is empty" $ do
        (_, loaded) <- fixActivityLinksWithCrossDB [background] emptySynonymDB defaultUnitConfig M.empty GeoParent consumerDB
        cdlLinks loaded `shouldBe` []

    it "links nothing at a staged relink when the hierarchy is empty" $
        cdlLinks (relinked M.empty) `shouldBe` []

    it "links nothing at the relink of a loaded database when the hierarchy is empty" $
        cdlLinks (findAllCrossDBLinks (contextWith M.empty) consumerDB) `shouldBe` []
  where
    relinked :: M.Map Location [Location] -> CrossDBLinkingStats
    relinked hier = relinkSimpleDatabase [background] emptySynonymDB defaultUnitConfig hier GeoParent emptyAliasMap consumerDB

-- | The context a relink of a loaded database builds for itself.
contextWith :: M.Map Location [Location] -> LinkingContext
contextWith hier =
    LinkingContext
        { lcIndexedDatabases = [background]
        , lcSynonymDB = emptySynonymDB
        , lcUnitConfig = defaultUnitConfig
        , lcThreshold = defaultLinkingThreshold
        , lcLocationHierarchy = hier
        , lcGeographyPolicy = GeoParent
        , lcSupplierAliases = emptyAliasMap
        }

-- | Bread baking at FR, asking for wheat at FR.
consumerDB :: SimpleDatabase
consumerDB =
    simpleDb
        (M.singleton (actBread, breadFlow) (mkActivity "bread baking" [reference breadFlow, techInput wheatFlow 1.0]))
        (M.fromList [(breadFlow, mkTechFlow breadFlow "bread"), (wheatFlow, mkTechFlow wheatFlow "wheat")])

-- | Wheat grown at RER, and nowhere else.
background :: IndexedDatabase
background =
    buildIndexedDatabase "background" emptySynonymDB $
        simpleDb
            (M.singleton (actGrower, wheatFlow) (mkActivity "wheat growing" [(reference wheatFlow){techLocation = "RER"}]){activityLocation = "RER"})
            (M.singleton wheatFlow (mkTechFlow wheatFlow "wheat"))

simpleDb :: ActivityMap -> M.Map UUID TechnosphereFlow -> SimpleDatabase
simpleDb activities flows =
    SimpleDatabase
        { sdbActivities = activities
        , sdbTechFlows = flows
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = units
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

breadFlow, wheatFlow, actBread, actGrower :: UUID
breadFlow = read "00000000-0000-0000-0000-000000000003"
wheatFlow = read "00000000-0000-0000-0000-000000000004"
actBread = read "00000000-0000-0000-0000-00000000000a"
actGrower = read "00000000-0000-0000-0000-00000000000b"
