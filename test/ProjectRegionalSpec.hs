{-# LANGUAGE OverloadedStrings #-}

module ProjectRegionalSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..))
import Test.Hspec

import Method.Mapping (MatchStrategy (..), MethodTables (..), Resolution (..), buildMethodTables, cfValue, lookupCFForFlow, projectRegionalFlows)
import Method.Types (Compartment (..), FlowDirection (..), Location (..), MethodCF (..))
import SynonymDB (BridgeDirection (..), SynEdge (..), buildFromEdges, buildFromPairs, emptySynonymDB)
import Types (
    BiosphereFlow (..),
    Medium (..),
 )
import qualified Types as VT
import UnitConversion (defaultUnitConfig)

mkUUID :: Integer -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

-- | A withdrawal CF for a named resource flow at a consumer location.
mkLocatedCF :: Text -> Double -> Maybe Text -> MethodCF
mkLocatedCF name val loc =
    MethodCF
        { mcfFlowRef = mkUUID 1
        , mcfFlowName = name
        , mcfDirection = Input
        , mcfValue = val
        , mcfCompartment = Just (Compartment "natural resource" "" "")
        , mcfCAS = CasAbsent
        , mcfUnit = "m3"
        , mcfConsumerLocation = loc
        }

mkResourceFlow :: Integer -> Text -> BiosphereFlow
mkResourceFlow i name =
    BiosphereFlow
        { bfId = mkUUID i
        , bfName = name
        , bfUnitId = mkUUID 0
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (VT.Compartment NaturalResource Nothing)
        }

-- A projection nulls the CF's consumer location (it becomes a GLOBAL entry) and
-- re-targets it onto the region-tagged flow's own name. Since the result is
-- @mappings ++ projected@, a projected entry shows up as a @(flow name, Nothing,
-- value)@ triple carried by the region-tagged flow.
projected :: [(MethodCF, Maybe Resolution)] -> [(Text, Maybe Text, Double)]
projected xs = [(bfName f, mcfConsumerLocation cf, mcfValue cf) | (cf, Just (Resolution f BySynonym)) <- xs]

spec :: Spec
spec = describe "projectRegionalFlows" $ do
    let synDB = buildFromPairs [("river water", "Water, river")]
        baseFlow = mkResourceFlow 10 "Water, river"
        cfFR = mkLocatedCF "river water" 6.98 (Just "FR")
        baseMappings = [(cfFR, Just (Resolution baseFlow BySynonym))]
        runWith flows =
            projected (projectRegionalFlows M.empty synDB (M.fromList [(bfId f, f) | f <- flows]) baseMappings)
        frProjection = ("Water, river, FR", Nothing, 6.98)

    it "projects a region-tagged resource flow onto its region's located CF, globally" $
        runWith [baseFlow, mkResourceFlow 11 "Water, river, FR"]
            `shouldContain` [frProjection]

    it "does not borrow a sibling region's located CF" $
        runWith [baseFlow, mkResourceFlow 12 "Water, river, ZZ"]
            `shouldNotContain` [("Water, river, ZZ", Nothing, 6.98)]

    it "falls a sub-national region back to its parent country's located CF" $ do
        let cfCN = mkLocatedCF "river water" 42.4 (Just "CN")
            cnSC = mkResourceFlow 15 "Water, river, CN-SC"
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, cnSC]]
        projected (projectRegionalFlows M.empty synDB flows [(cfFR, Just (Resolution baseFlow BySynonym)), (cfCN, Just (Resolution baseFlow BySynonym))])
            `shouldContain` [("Water, river, CN-SC", Nothing, 42.4)]

    it "falls a region back to the wider places the geographies table gives it, nearest first" $ do
        let cfUS = mkLocatedCF "river water" 12.5 (Just "US")
            cfNA = mkLocatedCF "river water" 30 (Just "North America")
            serc = mkResourceFlow 17 "Water, river, SERC"
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, serc]]
            hier = M.fromList [(Location "SERC", map Location ["US", "North America", "GLO"])]
            via h = projected (projectRegionalFlows h synDB flows [(cf, Just (Resolution baseFlow BySynonym)) | cf <- [cfFR, cfNA, cfUS]])
        [v | ("Water, river, SERC", _, v) <- via hier] `shouldBe` [12.5]
        [v | ("Water, river, SERC", _, v) <- via M.empty] `shouldBe` []

    it "falls an untabulated region back to the method's location-less CF through the synonym bridge" $ do
        let cfGeneric = mkLocatedCF "river water" 42.95 Nothing
            rowFlow = mkResourceFlow 16 "Water, river, RoW"
            -- A code the geographies table does not hold still names a
            -- region here: the withdrawal keeps the world average, as its
            -- release does by its base name.
            eftaFlow = mkResourceFlow 18 "Water, river, EFTA"
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, rowFlow, eftaFlow]]
        projected (projectRegionalFlows M.empty synDB flows [(cfFR, Just (Resolution baseFlow BySynonym)), (cfGeneric, Just (Resolution baseFlow BySynonym))])
            `shouldContain` [("Water, river, RoW", Nothing, 42.95), ("Water, river, EFTA", Nothing, 42.95)]

    it "reaches the lines of a synonym when the database names the substance only with a region" $ do
        -- No flow bears the bare name, so the cascade left both lines unmatched:
        -- the registry alone ties them to the regional flows.
        let inSynDB = buildFromEdges [SynEdge "Water to turbine" "Water, turbine use" BridgeInput]
            located = mkLocatedCF "Water to turbine" 6.98 (Just "FR")
            generic = mkLocatedCF "Water to turbine" 42.95 Nothing
            release =
                (mkResourceFlow 29 "Water, turbine use, RER")
                    { bfCompartment = Just (VT.Compartment Water Nothing)
                    }
            flows = M.fromList [(bfId f, f) | f <- [mkResourceFlow 27 "Water, turbine use, FR", mkResourceFlow 28 "Water, turbine use, RER", release]]
            reached = projectRegionalFlows M.empty inSynDB flows [(located, Nothing), (generic, Nothing)]
        [(bfId f, mcfValue cf) | (cf, Just (Resolution f BySynonym)) <- reached]
            `shouldMatchList` [(mkUUID 27, 6.98), (mkUUID 28, 42.95)]

    it "prefers the exact located region over the parent and generic fallbacks" $ do
        let cfSC = mkLocatedCF "river water" 39.9 (Just "CN-SC")
            cfCN = mkLocatedCF "river water" 42.4 (Just "CN")
            cfGeneric = mkLocatedCF "river water" 42.95 Nothing
            cnSC = mkResourceFlow 17 "Water, river, CN-SC"
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, cnSC]]
            ms = [(cf, Just (Resolution baseFlow BySynonym)) | cf <- [cfSC, cfCN, cfGeneric]]
        projected (projectRegionalFlows M.empty synDB flows ms)
            `shouldContain` [("Water, river, CN-SC", Nothing, 39.9)]

    it "does not route the generic fallback through an input-only bridge for a release flow" $ do
        let inSynDB = buildFromEdges [SynEdge "river water" "Water, river" BridgeInput]
            cfGeneric = mkLocatedCF "river water" 42.95 Nothing
            rowRelease =
                (mkResourceFlow 18 "Water, river, RoW")
                    { bfCompartment = Just (VT.Compartment Water Nothing)
                    }
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, rowRelease]]
        projected (projectRegionalFlows M.empty inSynDB flows [(cfFR, Just (Resolution baseFlow BySynonym)), (cfGeneric, Just (Resolution baseFlow BySynonym))])
            `shouldNotContain` [("Water, river, RoW", Nothing, 42.95)]

    it "does not let a located CF in another medium open the water fallback" $ do
        let airCF =
                (mkLocatedCF "Sulfur dioxide" 1.5 (Just "FR"))
                    { mcfCompartment = Just (Compartment "air" "" "")
                    }
            cfGeneric = mkLocatedCF "river water" 42.95 Nothing
            rowFlow = mkResourceFlow 24 "Water, river, RoW"
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, rowFlow]]
        projected (projectRegionalFlows M.empty synDB flows [(airCF, Nothing), (cfGeneric, Just (Resolution baseFlow BySynonym))])
            `shouldNotContain` [("Water, river, RoW", Nothing, 42.95)]

    it "projects a resource flow that names a subcompartment as well as its medium" $ do
        let frFlowSubbed =
                (mkResourceFlow 13 "Water, river, FR")
                    { bfCompartment = Just (VT.Compartment VT.NaturalResource (Just "in water"))
                    }
        runWith [baseFlow, frFlowSubbed] `shouldContain` [frProjection]

    it "dedups colliding located CFs deterministically – higher value wins, order-independent" $ do
        let cfLo = mkLocatedCF "river water" 6.98 (Just "FR")
            cfHi = mkLocatedCF "river water" 9.99 (Just "FR")
            frFlow = mkResourceFlow 14 "Water, river, FR"
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, frFlow]]
            run ms = projected (projectRegionalFlows M.empty synDB flows ms)
            mLo = [(cfLo, Just (Resolution baseFlow BySynonym)), (cfHi, Just (Resolution baseFlow BySynonym))]
            mHi = [(cfHi, Just (Resolution baseFlow BySynonym)), (cfLo, Just (Resolution baseFlow BySynonym))]
        run mLo `shouldContain` [("Water, river, FR", Nothing, 9.99)]
        run mHi `shouldContain` [("Water, river, FR", Nothing, 9.99)]
        run mLo `shouldNotContain` [("Water, river, FR", Nothing, 6.98)]

    it "leaves an unlocated method untouched (the SimaPro name-regionalized convention)" $ do
        let cfGlobal = mkLocatedCF "river water" 6.98 Nothing
            frFlow = mkResourceFlow 11 "Water, river, FR"
        projected
            (projectRegionalFlows M.empty synDB (M.fromList [(bfId frFlow, frFlow)]) [(cfGlobal, Just (Resolution baseFlow BySynonym))])
            `shouldNotContain` [frProjection]

    it "projects a resource withdrawal through an INPUT-only bridge (resource medium picks the input view)" $ do
        let inSynDB = buildFromEdges [SynEdge "river water" "Water, river" BridgeInput]
            frFlow = mkResourceFlow 11 "Water, river, FR"
        projected (projectRegionalFlows M.empty inSynDB (M.fromList [(bfId frFlow, frFlow)]) baseMappings)
            `shouldContain` [frProjection]

    it "does not project a resource withdrawal through an OUTPUT-only bridge (view selection is real)" $ do
        let outSynDB = buildFromEdges [SynEdge "river water" "Water, river" BridgeOutput]
            frFlow = mkResourceFlow 11 "Water, river, FR"
        projected (projectRegionalFlows M.empty outSynDB (M.fromList [(bfId frFlow, frFlow)]) baseMappings)
            `shouldNotContain` [frProjection]

    it "projects a release CF onto a region-tagged water emission flow by its own name" $ do
        let releaseCF =
                (mkLocatedCF "Water" (-42.0) (Just "FR"))
                    { mcfCompartment = Just (Compartment "water" "" "")
                    }
            waterFR =
                (mkResourceFlow 20 "Water, FR")
                    { bfCompartment = Just (VT.Compartment Water Nothing)
                    }
            bareWater =
                (mkResourceFlow 21 "Water")
                    { bfCompartment = Just (VT.Compartment Water Nothing)
                    }
        projected
            ( projectRegionalFlows
                M.empty
                synDB
                (M.fromList [(bfId waterFR, waterFR), (bfId bareWater, bareWater)])
                [(releaseCF, Just (Resolution bareWater ByName))]
            )
            `shouldContain` [("Water, FR", Nothing, -42.0)]

    it "projects a region-tagged air emission onto its region's located CF" $
        projected (projectRegionalFlows M.empty synDB airFlows (ammoniaLines [Nothing, Just "FR", Just "CN"] airUnspec))
            `shouldContain` [("Ammonia, FR", Nothing, 0.857)]

    it "falls a sub-national air emission back to its parent country's located CF" $
        projected (projectRegionalFlows M.empty synDB airFlows (ammoniaLines [Nothing, Just "FR", Just "CN"] airUnspec))
            `shouldContain` [("Ammonia, CN-SC", Nothing, 1.7)]

    it "leaves an air emission of an untabulated region to the score-time fallback, without the world average" $
        [p | p@("Ammonia, RER", _, _) <- projected (projectRegionalFlows M.empty synDB airFlows (ammoniaLines [Nothing, Just "FR"] airUnspec))]
            `shouldBe` []

    it "projects nothing onto an air emission when the method locates no air CF" $ do
        let waterLocated = [(cfFR, Just (Resolution baseFlow BySynonym))]
        [p | p@("Ammonia, FR", _, _) <- projected (projectRegionalFlows M.empty synDB airFlows (waterLocated ++ ammoniaLines [Nothing] airUnspec))]
            `shouldBe` []

    it "projects each air subcompartment's line at its own place" $ do
        let indoor = Compartment "air" "indoor" ""
            ms = [(ammoniaCF v (Just "FR") comp, Just (Resolution bareAmmonia ByName)) | (v, comp) <- [(0.857, airUnspec), (0, indoor)]]
        [ (mcfValue cf, mcfCompartment cf)
          | (cf, Just (Resolution f BySynonym)) <- projectRegionalFlows M.empty synDB airFlows ms
          , bfName f == "Ammonia, FR"
          ]
            `shouldMatchList` [(0.857, Just airUnspec), (0, Just indoor)]

    it "projects an air emission through an OUTPUT-only bridge (an emission picks the output view)" $ do
        let outSynDB = buildFromEdges [SynEdge "ammonia (NH3)" "Ammonia" BridgeOutput]
            cfNH3 = (ammoniaCF 0.857 (Just "FR") airUnspec){mcfFlowName = "ammonia (NH3)"}
        projected (projectRegionalFlows M.empty outSynDB airFlows [(cfNH3, Just (Resolution bareAmmonia BySynonym))])
            `shouldContain` [("Ammonia, FR", Nothing, 0.857)]

    it "still gives a release flow the world average under a method located only on withdrawals" $ do
        let releaseRoW =
                (mkResourceFlow 25 "Water, RoW")
                    { bfCompartment = Just (VT.Compartment Water Nothing)
                    }
            releaseCF = (mkLocatedCF "Water" (-40.0) Nothing){mcfCompartment = Just (Compartment "water" "" "")}
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, releaseRoW]]
        [p | p@("Water, RoW", _, _) <- projected (projectRegionalFlows M.empty synDB flows ((releaseCF, Nothing) : baseMappings))]
            `shouldBe` [("Water, RoW", Nothing, -40.0)]

    it "projects each water subcompartment's line of one region at its own place" $ do
        let inWater = Compartment "natural resource" "in water" ""
            cfFRSub = (mkLocatedCF "river water" 7.5 (Just "FR")){mcfCompartment = Just inWater}
            frFlow = mkResourceFlow 26 "Water, river, FR"
            flows = M.fromList [(bfId f, f) | f <- [baseFlow, frFlow]]
            ms = [(cf, Just (Resolution baseFlow BySynonym)) | cf <- [cfFR, cfFRSub]]
        [ (mcfValue cf, mcfCompartment cf)
          | (cf, Just (Resolution f BySynonym)) <- projectRegionalFlows M.empty synDB flows ms
          , bfName f == "Water, river, FR"
          ]
            `shouldMatchList` [(6.98, mcfCompartment cfFR), (7.5, Just inWater)]

    describe "read through the method tables" $ do
        -- A flow at "low. pop." reads the line of its own subcompartment, so
        -- the method writes ammonia at two places: the region-less 3.02 and
        -- the FR 0.857 at each, and an indoor 0 that must not leak.
        let lowPop = Compartment "air" "low. pop." ""
            atPlaces =
                [ (ammoniaCF v loc comp, Just (Resolution bareAmmonia ByName))
                | comp <- [airUnspec, lowPop]
                , (loc, v) <- [(Nothing, 3.02), (Just "FR", 0.857)]
                ]
                    ++ [(ammoniaCF 0 (Just "FR") (Compartment "air" "indoor" ""), Just (Resolution bareAmmonia ByName))]
            atLowPop i name = (mkAirFlow i name){bfCompartment = Just (VT.Compartment Air (Just "low. pop."))}
            frLow = atLowPop 40 "Ammonia, FR"
            flows = M.insert (bfId frLow) frLow airFlows
            tables = buildMethodTables mempty defaultUnitConfig M.empty (projectRegionalFlows M.empty emptySynonymDB flows atPlaces)
            scoreOf t f = cfValue <$> lookupCFForFlow M.empty t (bfId f) (Just f)

        it "gives a flow named with its country that country's factor, at its own subcompartment" $
            scoreOf tables frLow `shouldBe` Just 0.857

        it "keeps the country's factor when the regional table is dropped (global-methods)" $
            scoreOf tables{mtRegionalizedCF = M.empty} frLow `shouldBe` Just 0.857

        it "leaves the unsuffixed flow on the region-less factor" $
            scoreOf tables bareAmmonia `shouldBe` Just 3.02
  where
    airUnspec = Compartment "air" "" ""
    mkAirFlow i name = (mkResourceFlow i name){bfCompartment = Just (VT.Compartment Air Nothing)}
    bareAmmonia = mkAirFlow 30 "Ammonia"
    airFlows =
        M.fromList
            [ (bfId f, f)
            | f <- [bareAmmonia, mkAirFlow 31 "Ammonia, FR", mkAirFlow 32 "Ammonia, CN-SC", mkAirFlow 33 "Ammonia, RER"]
            ]
    ammoniaCF v loc comp =
        (mkLocatedCF "Ammonia" v loc)
            { mcfDirection = Output
            , mcfCompartment = Just comp
            }
    -- The method's ammonia lines at the given regions: 3.02 without one,
    -- 0.857 in FR, 1.7 in CN.
    ammoniaLines locs comp =
        [ (ammoniaCF v loc comp, Just (Resolution bareAmmonia ByName))
        | (loc, v) <- [(Nothing, 3.02), (Just "FR", 0.857), (Just "CN", 1.7)]
        , loc `elem` locs
        ]
