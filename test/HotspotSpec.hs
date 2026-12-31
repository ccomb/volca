{-# LANGUAGE OverloadedStrings #-}

module HotspotSpec (spec) where

import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import GoldenData
import Matrix (computeScalingVector)
import Method.Mapping (LongTermMode (..), MatchStrategy (..), Resolution (..), buildMethodTables, contributionsAt, flatActivityWeights)
import Method.Types (FlowDirection (..), MethodCF (..))
import SubstanceRegistry (Cas (..))
import Test.Hspec
import TestHelpers
import Types
import UnitConversion (defaultUnitConfig)

-- | A method of one line, a factor of 1 on the flow, resolved by its UUID.
oneFactor :: BiosphereFlow -> [(MethodCF, Maybe Resolution)]
oneFactor flow =
    [
        ( MethodCF
            { mcfFlowRef = bfId flow
            , mcfFlowName = "carbon dioxide"
            , mcfDirection = Output
            , mcfValue = 1.0
            , mcfCompartment = Nothing
            , mcfCAS = CasAbsent
            , mcfUnit = "kg"
            , mcfConsumerLocation = Nothing
            }
        , Just (Resolution flow ByUUID)
        )
    ]

-- | Each process's contribution to SAMPLE.min3's score for that method.
contributionsOf :: Database -> BiosphereFlow -> IO (M.Map ProcessId Double)
contributionsOf db flow = do
    scalingVec <- either (fail . show) pure =<< computeScalingVector db 0
    let tables = buildMethodTables mempty defaultUnitConfig M.empty (oneFactor flow)
    pure (contributionsAt scalingVec db (flatActivityWeights defaultUnitConfig (dbUnits db) (dbBioFlows db) IncludeLongTerm db tables))

spec :: Spec
spec = do
    describe "flatActivityWeights - SAMPLE.min3" $ do
        it "only Z has a non-zero contribution for a CF=1 CO2 method" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            case findFlowByName db "carbon dioxide" of
                Nothing -> expectationFailure "CO2 flow not found in SAMPLE.min3"
                Just co2 -> do
                    contribs <- contributionsOf db co2
                    -- In SAMPLE.min3 only Z emits CO2 directly
                    M.size (M.filter (\v -> abs v > 1e-15) contribs) `shouldBe` 1

        it "total contribution equals sampleMin3ExpectedCO2 (0.96 kg)" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            case findFlowByName db "carbon dioxide" of
                Nothing -> expectationFailure "CO2 flow not found in SAMPLE.min3"
                Just co2 -> do
                    contribs <- contributionsOf db co2
                    withinTolerance defaultTolerance sampleMin3ExpectedCO2 (sum (M.elems contribs))
                        `shouldBe` True

        it "contributing processId maps to Z's activity UUID" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let zUUID = read sampleMin3ActivityZ :: UUID
            case findFlowByName db "carbon dioxide" of
                Nothing -> expectationFailure "CO2 flow not found in SAMPLE.min3"
                Just co2 -> do
                    contribs <- contributionsOf db co2
                    case M.keys (M.filter (\v -> abs v > 1e-15) contribs) of
                        [pid] ->
                            let (actUUID, _) = dbProcessIdTable db V.! fromIntegral pid
                             in actUUID `shouldBe` zUUID
                        _ -> expectationFailure "Expected exactly one contributing process"

        it "zero contribution for a flow not in the database" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            -- CO2 under a UUID the database does not have: the factor lands on that UUID alone
            let ghostUUID = read "00000000-0000-0000-0000-000000000001" :: UUID
            case findFlowByName db "carbon dioxide" of
                Nothing -> expectationFailure "CO2 flow not found in SAMPLE.min3"
                Just co2 -> do
                    contribs <- contributionsOf db co2{bfId = ghostUUID}
                    sum (M.elems contribs) `shouldBe` 0.0
