{-# LANGUAGE OverloadedStrings #-}

module HotspotSpec (spec) where

import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import GoldenData
import Matrix (computeScalingVector)
import Method.Mapping (LongTermMode (..), MatchStrategy (..), Resolution (..), buildMethodTables, processContributionsFromTables)
import Method.Types (FlowDirection (..), MethodCF (..))
import SubstanceRegistry (Cas (..))
import Test.Hspec
import TestHelpers
import Types
import UnitConversion (defaultUnitConfig)

-- | A method of one line, a factor of 1 on the flow, resolved by its UUID when the database has it.
oneFactor :: UUID -> Maybe BiosphereFlow -> [(MethodCF, Maybe Resolution)]
oneFactor ref flow =
    [
        ( MethodCF
            { mcfFlowRef = ref
            , mcfFlowName = "carbon dioxide"
            , mcfDirection = Output
            , mcfValue = 1.0
            , mcfCompartment = Nothing
            , mcfCAS = CasAbsent
            , mcfUnit = "kg"
            , mcfConsumerLocation = Nothing
            }
        , (`Resolution` ByUUID) <$> flow
        )
    ]

-- | Each process's contribution to SAMPLE.min3's score for that method.
contributionsOf :: Database -> UUID -> Maybe BiosphereFlow -> IO (M.Map ProcessId Double)
contributionsOf db ref flow = do
    scalingVec <- either (fail . show) pure =<< computeScalingVector db 0
    let tables = buildMethodTables mempty defaultUnitConfig M.empty (oneFactor ref flow)
    pure (processContributionsFromTables defaultUnitConfig (dbUnits db) (dbBioFlows db) IncludeLongTerm db scalingVec tables)

spec :: Spec
spec = do
    describe "processContributionsFromTables - SAMPLE.min3" $ do
        it "only Z has a non-zero contribution for a CF=1 CO2 method" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            case findFlowByName db "carbon dioxide" of
                Nothing -> expectationFailure "CO2 flow not found in SAMPLE.min3"
                Just co2 -> do
                    contribs <- contributionsOf db (bfId co2) (Just co2)
                    -- In SAMPLE.min3 only Z emits CO2 directly
                    M.size (M.filter (\v -> abs v > 1e-15) contribs) `shouldBe` 1

        it "total contribution equals sampleMin3ExpectedCO2 (0.96 kg)" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            case findFlowByName db "carbon dioxide" of
                Nothing -> expectationFailure "CO2 flow not found in SAMPLE.min3"
                Just co2 -> do
                    contribs <- contributionsOf db (bfId co2) (Just co2)
                    withinTolerance defaultTolerance sampleMin3ExpectedCO2 (sum (M.elems contribs))
                        `shouldBe` True

        it "contributing processId maps to Z's activity UUID" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let zUUID = read sampleMin3ActivityZ :: UUID
            case findFlowByName db "carbon dioxide" of
                Nothing -> expectationFailure "CO2 flow not found in SAMPLE.min3"
                Just co2 -> do
                    contribs <- contributionsOf db (bfId co2) (Just co2)
                    case M.keys (M.filter (\v -> abs v > 1e-15) contribs) of
                        [pid] ->
                            let (actUUID, _) = dbProcessIdTable db V.! fromIntegral pid
                             in actUUID `shouldBe` zUUID
                        _ -> expectationFailure "Expected exactly one contributing process"

        it "zero contribution for a flow not in the database" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            -- A random UUID that doesn't exist in the database
            let ghostUUID = read "00000000-0000-0000-0000-000000000001" :: UUID
            contribs <- contributionsOf db ghostUUID Nothing
            sum (M.elems contribs) `shouldBe` 0.0
