{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module MethodSpec (spec) where

import Control.Monad (forM_, void)
import Data.Bifunctor (first)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..), readCas)
import Test.Hspec

import API.Routes (cfToAPI)
import API.Types (FactorReading (..), MethodFactorAPI (..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Method.FlowResolver (ILCDFlowInfo (..), parseCompartment, parseFlowXML)
import Method.Mapping (LCIAOutcome (..), MatchStrategy (..), Resolution (..), computeLCIAScore)
import Method.Parser
import Method.ParserCSV (parseMethodCSVBytes)
import Method.ParserSimaPro (isSimaProMethodCSV, parseSimaProMethodCSVBytes)
import Method.SimaProScoring (DamageCategory (..), NormWeightSet (..), SimaProMethodFile (..))
import Method.Types
import SynonymDB
import Types (
    BiosphereFlow (..),
    Medium (..),
 )
import qualified Types as VT
import UnitConversion (defaultUnitConfig)

spec :: Spec
spec = do
    describe "SynonymDB" $ do
        describe "normalizeName" $ do
            it "lowercases names" $ do
                normalizeName "Carbon Dioxide" `shouldBe` "carbon dioxide"

            it "strips leading/trailing whitespace" $ do
                normalizeName "  carbon dioxide  " `shouldBe` "carbon dioxide"

            it "collapses multiple spaces" $ do
                normalizeName "carbon   dioxide" `shouldBe` "carbon dioxide"

            it "strips ', in ground' suffix" $ do
                normalizeName "iron, in ground" `shouldBe` "iron"

            it "strips ' in ground' suffix" $ do
                normalizeName "iron in ground" `shouldBe` "iron"

            it "strips '/kg' suffix" $ do
                normalizeName "carbon dioxide/kg" `shouldBe` "carbon dioxide"

            it "removes punctuation (commas, parens, quotes)" $ do
                normalizeName "carbon (IV) oxide, fossil" `shouldBe` "carbon iv oxide fossil"

            it "handles complex names" $ do
                normalizeName "  Carbon Dioxide (biogenic), in air  " `shouldBe` "carbon dioxide biogenic in air"

        describe "buildFromCSV" $ do
            it "returns Left for invalid CSV (wrong number of columns)" $ do
                let csv = "name1,name2\ncarbon dioxide,co2,extra\n"
                case buildFromCSV csv of
                    Left _ -> return ()
                    Right _ -> expectationFailure "Expected Left for malformed CSV"

            it "builds a synonym DB from CSV pairs" $ do
                let csv = "name1,name2\ncarbon dioxide,co2\nco2,carbon dioxide (fossil)\n"
                case buildFromCSV csv of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right db -> do
                        synNameToId db `shouldSatisfy` (not . M.null)
                        synIdToNames db `shouldSatisfy` (not . M.null)

            it "can look up 'carbon dioxide'" $ do
                let csv = "name1,name2\ncarbon dioxide,co2\n"
                case buildFromCSV csv of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right db -> do
                        let result = lookupSynonymGroup db "carbon dioxide"
                        result `shouldSatisfy` isJust

            it "maps 'co2' to same group as 'carbon dioxide' (transitive)" $ do
                let csv = "name1,name2\ncarbon dioxide,co2\n"
                case buildFromCSV csv of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right db -> do
                        let co2Group = lookupSynonymGroup db "co2"
                            carbonGroup = lookupSynonymGroup db "carbon dioxide"
                        co2Group `shouldBe` carbonGroup

            it "can retrieve synonyms for a group" $ do
                let csv = "name1,name2\ncarbon dioxide,co2\nco2,methane\n"
                case buildFromCSV csv of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right db ->
                        case lookupSynonymGroup db "carbon dioxide" of
                            Nothing -> expectationFailure "carbon dioxide not found in DB"
                            Just gid -> do
                                let synonyms = getSynonyms db gid
                                synonyms `shouldSatisfy` maybe False (not . null)

        describe "buildFromPairs" $ do
            it "returns empty DB for empty list" $
                synonymCount (buildFromPairs []) `shouldBe` 0

            it "makes both names in a pair findable" $ do
                let db = buildFromPairs [("CO2", "Carbon dioxide")]
                lookupSynonymGroup db "co2" `shouldNotBe` Nothing
                lookupSynonymGroup db "carbon dioxide" `shouldNotBe` Nothing

            it "ignores pairs where both names normalize identically" $
                synonymCount (buildFromPairs [("CO2", "co2")]) `shouldBe` 0

            it "handles multiple independent pairs" $ do
                let db = buildFromPairs [("CO2", "Carbon dioxide"), ("CH4", "Methane")]
                lookupSynonymGroup db "co2" `shouldNotBe` Nothing
                lookupSynonymGroup db "ch4" `shouldNotBe` Nothing

            it "does not pollute unrelated pairs – CO2 and CH4 are in separate groups" $ do
                let db = buildFromPairs [("CO2", "Carbon dioxide"), ("CH4", "Methane")]
                lookupSynonymGroup db "co2" `shouldNotBe` lookupSynonymGroup db "ch4"

            it "closes a high-degree hub into one class instead of silently dropping it" $ do
                -- A hub paired with 51 names closes into a single 52-member class.
                -- The old star topology silently dropped such hubs; the registry
                -- takes the honest closure – bad hub data surfaces as an oversized
                -- class in validation, and genuinely-broader relations belong in the
                -- typed-edge layer, not as SameAs.
                let pairs = map (("hub",) . T.pack . show) [1 .. 51 :: Int]
                    db = buildFromPairs pairs
                    g1 = lookupSynonymGroup db "1"
                g1 `shouldNotBe` Nothing
                lookupSynonymGroup db "51" `shouldBe` g1
                fmap length (g1 >>= getSynonyms db) `shouldBe` Just 52

        describe "mergeSynonymDBs" $ do
            it "returns empty DB for empty list" $
                synonymCount (mergeSynonymDBs []) `shouldBe` 0

            it "returns equivalent DB for singleton list" $ do
                let db = buildFromPairs [("CO2", "Carbon dioxide")]
                synonymCount (mergeSynonymDBs [db]) `shouldBe` synonymCount db

            it "merged DB contains entries from both sources" $ do
                let db1 = buildFromPairs [("CO2", "Carbon dioxide")]
                    db2 = buildFromPairs [("N2O", "Nitrous oxide")]
                    merged = mergeSynonymDBs [db1, db2]
                lookupSynonymGroup merged "co2" `shouldNotBe` Nothing
                lookupSynonymGroup merged "n2o" `shouldNotBe` Nothing

            it "entries from db1 and db2 are in different groups after merge" $ do
                let db1 = buildFromPairs [("CO2", "Carbon dioxide")]
                    db2 = buildFromPairs [("N2O", "Nitrous oxide")]
                    merged = mergeSynonymDBs [db1, db2]
                lookupSynonymGroup merged "co2" `shouldNotBe` lookupSynonymGroup merged "n2o"

        describe "synonymCount" $ do
            it "is 0 for emptySynonymDB" $
                synonymCount emptySynonymDB `shouldBe` 0

            it "is positive for a non-empty DB" $ do
                let db = buildFromPairs [("CO2", "Carbon dioxide")]
                synonymCount db `shouldSatisfy` (> 0)

    describe "extractFlowName" $ do
        it "strips the (Mass ...) marker and trailing content" $
            extractFlowName "methane (fossil) (Mass, kg, Emissions to air)"
                `shouldBe` "methane (fossil)"

        it "strips the (Volume ...) marker" $
            extractFlowName "CO2 (Volume, m3, Emissions to water)"
                `shouldBe` "CO2"

        it "strips the (Energy ...) marker" $
            extractFlowName "heat (Energy, MJ, Resources)"
                `shouldBe` "heat"

        it "returns full text when no marker is present" $
            extractFlowName "simple name"
                `shouldBe` "simple name"

        it "strips surrounding whitespace from result" $
            extractFlowName "  water  (Area, m2, Resources)"
                `shouldBe` "water"

    describe "extractCompartmentFromDesc" $ do
        it "extracts air compartment with subcompartment" $
            extractCompartmentFromDesc "methane (Mass, kg, Emissions to air, urban air close to ground)"
                `shouldBe` Just (Compartment "air" "urban air close to ground" "")

        it "extracts water compartment with subcompartment" $
            extractCompartmentFromDesc "nitrate (Mass, kg, Emissions to water, river)"
                `shouldBe` Just (Compartment "water" "river" "")

        it "extracts soil compartment with subcompartment" $
            extractCompartmentFromDesc "lead (Mass, kg, Emissions to soil, agricultural)"
                `shouldBe` Just (Compartment "soil" "agricultural" "")

        it "extracts air compartment without subcompartment" $
            extractCompartmentFromDesc "CO2 (Mass, kg, Emissions to air)"
                `shouldBe` Just (Compartment "air" "" "")

        it "extracts natural resource compartment" $
            extractCompartmentFromDesc "coal (Mass, kg, Resources from ground)"
                `shouldBe` Just (Compartment "natural resource" "" "")

        it "returns Nothing when no compartment keyword matches" $
            extractCompartmentFromDesc "methane production volume"
                `shouldBe` Nothing

    -- -----------------------------------------------------------------------
    -- Method.FlowResolver: parseCompartment
    -- -----------------------------------------------------------------------
    describe "parseCompartment" $ do
        let cases =
                -- (label, input categories, expected medium, expected subcompartment)
                [ ("empty list → Nothing", [], Nothing)
                , ("'Emissions to air' (level 1) → medium=air", ["Emissions", "Emissions to air"], Just ("air", ""))
                , ("'Emissions to water' (level 1) → medium=water", ["Emissions", "Emissions to water"], Just ("water", ""))
                , ("'Emissions to soil' → medium=soil", ["Emissions", "Emissions to soil"], Just ("soil", ""))
                , ("'Resources' → medium=natural resource", ["Resources", "Resources from ground"], Just ("natural resource", ""))
                , ("'Emissions to fresh water' → medium=water", ["Emissions", "Emissions to fresh water"], Just ("water", ""))
                , ("'Emissions to sea water' → medium=water", ["Emissions", "Emissions to sea water"], Just ("water", ""))
                , ("level 2 air subcompartment", ["Emissions", "Emissions to air", "Emissions to air, urban air close to ground"], Just ("air", "urban air close to ground"))
                , ("level 2 water subcompartment", ["Emissions", "Emissions to water", "Emissions to water, river"], Just ("water", "river"))
                , ("'Final waste flows' as openLCA files SimaPro's → medium=waste", ["Final waste flows", "unspecified"], Just ("waste", "unspecified"))
                , ("'Final waste flows' alone → medium=waste", ["Final waste flows"], Just ("waste", ""))
                , ("a final waste keeps its subcompartment as written", ["Final waste flows", "Landfill"], Just ("waste", "Landfill"))
                , ("a final waste under a subcompartment that starts like a medium stays a final waste", ["Final waste flows", "Resources recovered"], Just ("waste", "Resources recovered"))
                , ("SimaPro's air section as openLCA files it → medium=air", ["Emissions to air", "high. pop."], Just ("air", "high. pop."))
                , ("SimaPro's resources as openLCA files them → medium=natural resource", ["Resources", "in ground"], Just ("natural resource", "in ground"))
                , ("noise as openLCA files SimaPro's → medium=immaterial emission", ["Non material emissions", "unspecified"], Just ("immaterial emission", "unspecified"))
                , ("'Resources' then a level naming the medium again keeps the reference reading", ["Resources", "Resources from ground", "Resources in ground"], Just ("natural resource", "in ground"))
                ]
        mapM_
            ( \(label, input, expected) ->
                it ("parses " <> label) $
                    parseCompartment input
                        `shouldBe` fmap (\(m, s) -> Compartment m s "") expected
            )
            cases

        it "falls back to lowercased category when medium is unrecognized" $
            case parseCompartment ["Some unknown category"] of
                Just (Compartment med _ _) -> med `shouldBe` "some unknown category"
                Nothing -> expectationFailure "Expected Just with lowercased medium"

    -- -----------------------------------------------------------------------
    -- Method.FlowResolver: parseFlowXML
    -- -----------------------------------------------------------------------
    describe "parseFlowXML" $ do
        it "returns Nothing for invalid XML" $
            case parseFlowXML "<not-xml" of
                Nothing -> return ()
                Just _ -> expectationFailure "Expected Nothing for invalid XML"

        it "returns Nothing when baseName is missing" $ do
            let xml =
                    TE.encodeUtf8 $
                        T.unlines
                            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                            , "<flowDataSet>"
                            , "  <flowInformation>"
                            , "    <dataSetInformation>"
                            , "      <UUID>aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee</UUID>"
                            , "    </dataSetInformation>"
                            , "  </flowInformation>"
                            , "</flowDataSet>"
                            ]
            case parseFlowXML xml of
                Nothing -> return ()
                Just _ -> expectationFailure "Expected Nothing when baseName missing"

        it "returns Nothing when UUID is invalid" $ do
            let xml =
                    TE.encodeUtf8 $
                        T.unlines
                            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                            , "<flowDataSet>"
                            , "  <flowInformation>"
                            , "    <dataSetInformation>"
                            , "      <UUID>not-a-uuid</UUID>"
                            , "      <baseName>Carbon dioxide</baseName>"
                            , "    </dataSetInformation>"
                            , "  </flowInformation>"
                            , "</flowDataSet>"
                            ]
            case parseFlowXML xml of
                Nothing -> return ()
                Just _ -> expectationFailure "Expected Nothing for invalid UUID"

        it "parses baseName and UUID from ILCD flow XML" $ do
            let xml =
                    TE.encodeUtf8 $
                        T.unlines
                            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                            , "<flowDataSet>"
                            , "  <flowInformation>"
                            , "    <dataSetInformation>"
                            , "      <UUID>aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee</UUID>"
                            , "      <name>"
                            , "        <baseName>Carbon dioxide</baseName>"
                            , "      </name>"
                            , "      <CASNumber>124-38-9</CASNumber>"
                            , "    </dataSetInformation>"
                            , "  </flowInformation>"
                            , "</flowDataSet>"
                            ]
            case parseFlowXML xml of
                Nothing -> expectationFailure "Expected Just result"
                Just (uuid, info) -> do
                    show uuid `shouldBe` "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"
                    ilcdBaseName info `shouldBe` "Carbon dioxide"
                    ilcdCAS info `shouldBe` readCas "124-38-9"

    describe "Method Parser" $ do
        describe "parseMethodBytes" $ do
            it "parses a minimal valid method XML" $ do
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "      <name>Test Method</name>"
                                , "      <impactCategory>Climate change</impactCategory>"
                                , "    </dataSetInformation>"
                                , "    <quantitativeReference>"
                                , "      <referenceQuantity>"
                                , "        <shortDescription>kg CO2 eq</shortDescription>"
                                , "      </referenceQuantity>"
                                , "    </quantitativeReference>"
                                , "  </LCIAMethodInformation>"
                                , "  <characterisationFactors>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Carbon dioxide (Mass, kg)</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Output</exchangeDirection>"
                                , "      <meanValue>1.0</meanValue>"
                                , "    </factor>"
                                , "  </characterisationFactors>"
                                , "</LCIAMethodDataSet>"
                                ]
                case parseMethodBytes xml of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right method -> do
                        methodName method `shouldBe` "Test Method"
                        methodUnit method `shouldBe` "kg CO2 eq"
                        methodCategory method `shouldBe` "Climate change"
                        length (methodFactors method) `shouldBe` 1

            it "extracts characterization factor values correctly" $ do
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "      <name>Test</name>"
                                , "    </dataSetInformation>"
                                , "    <quantitativeReference>"
                                , "      <referenceQuantity>"
                                , "        <shortDescription>kg</shortDescription>"
                                , "      </referenceQuantity>"
                                , "    </quantitativeReference>"
                                , "  </LCIAMethodInformation>"
                                , "  <characterisationFactors>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Methane (Mass)</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Output</exchangeDirection>"
                                , "      <meanValue>28.5</meanValue>"
                                , "    </factor>"
                                , "  </characterisationFactors>"
                                , "</LCIAMethodDataSet>"
                                ]
                case parseMethodBytes xml of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right method -> do
                        let cf = head (methodFactors method)
                        mcfFlowName cf `shouldBe` "Methane"
                        mcfValue cf `shouldBe` 28.5
                        mcfDirection cf `shouldBe` Output

            it "reads a characterization factor to the correctly-rounded Double" $ do
                -- 0.0000010897906999999999 rounds to 1.0897906999999999e-6, one ULP
                -- below the 1.0897907e-6 that Data.Text.Read.double returns. The
                -- reader must land on the correct nearest Double, not the ULP-off one.
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "      <name>Test</name>"
                                , "    </dataSetInformation>"
                                , "  </LCIAMethodInformation>"
                                , "  <characterisationFactors>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Substance</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Output</exchangeDirection>"
                                , "      <meanValue>0.0000010897906999999999</meanValue>"
                                , "    </factor>"
                                , "  </characterisationFactors>"
                                , "</LCIAMethodDataSet>"
                                ]
                case parseMethodBytes xml of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right method -> do
                        let cf = head (methodFactors method)
                        mcfValue cf `shouldBe` 1.0897906999999999e-6
                        mcfValue cf `shouldNotBe` 1.0897907e-6

            it "parses Input direction correctly" $ do
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "      <name>Test</name>"
                                , "    </dataSetInformation>"
                                , "    <quantitativeReference>"
                                , "      <referenceQuantity>"
                                , "        <shortDescription>MJ</shortDescription>"
                                , "      </referenceQuantity>"
                                , "    </quantitativeReference>"
                                , "  </LCIAMethodInformation>"
                                , "  <characterisationFactors>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Crude oil (Mass)</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Input</exchangeDirection>"
                                , "      <meanValue>42.0</meanValue>"
                                , "    </factor>"
                                , "  </characterisationFactors>"
                                , "</LCIAMethodDataSet>"
                                ]
                case parseMethodBytes xml of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right method -> do
                        let cf = head (methodFactors method)
                        mcfDirection cf `shouldBe` Input

            it "fails on missing UUID" $ do
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <name>Test</name>"
                                , "    </dataSetInformation>"
                                , "  </LCIAMethodInformation>"
                                , "</LCIAMethodDataSet>"
                                ]
                parseMethodBytes xml `shouldSatisfy` isLeft

            it "fails on missing name" $ do
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "    </dataSetInformation>"
                                , "  </LCIAMethodInformation>"
                                , "</LCIAMethodDataSet>"
                                ]
                parseMethodBytes xml `shouldSatisfy` isLeft

            it "fails on invalid UUID string" $ do
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>not-a-uuid</UUID>"
                                , "      <name>Test</name>"
                                , "    </dataSetInformation>"
                                , "  </LCIAMethodInformation>"
                                , "</LCIAMethodDataSet>"
                                ]
                parseMethodBytes xml `shouldSatisfy` isLeft

            it "returns Nothing for description and methodology when absent" $ do
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "      <name>Minimal</name>"
                                , "    </dataSetInformation>"
                                , "  </LCIAMethodInformation>"
                                , "</LCIAMethodDataSet>"
                                ]
                case parseMethodBytes xml of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right method -> do
                        methodDescription method `shouldBe` Nothing
                        methodMethodology method `shouldBe` Nothing

            it "resolves flow UUID from uri attribute when refObjectId absent" $ do
                let uuid = "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"
                    xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "      <name>URI UUID Test</name>"
                                , "    </dataSetInformation>"
                                , "  </LCIAMethodInformation>"
                                , "  <characterisationFactors>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet uri=\"../flows/" <> uuid <> ".xml\">"
                                , "        <shortDescription>CO2</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Output</exchangeDirection>"
                                , "      <meanValue>1.0</meanValue>"
                                , "    </factor>"
                                , "  </characterisationFactors>"
                                , "</LCIAMethodDataSet>"
                                ]
                case parseMethodBytes xml of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right method -> case methodFactors method of
                        [cf] -> show (mcfFlowRef cf) `shouldBe` T.unpack uuid
                        _ -> expectationFailure "expected one factor"

            it "returns Left for invalid XML" $ do
                let xml = TE.encodeUtf8 "<not-valid-xml"
                parseMethodBytes xml `shouldSatisfy` isLeft

            it "captures <location> as mcfConsumerLocation and keeps factors distinct" $ do
                -- EF3.1 ILCD ships per-country CFs as separate <factor> entries each
                -- carrying <location>. Without parsing this, all country variants
                -- collapse onto the global default via preferBetter.
                let xml =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                , "<LCIAMethodDataSet>"
                                , "  <LCIAMethodInformation>"
                                , "    <dataSetInformation>"
                                , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "      <name>Regionalized Method</name>"
                                , "    </dataSetInformation>"
                                , "    <quantitativeReference>"
                                , "      <referenceQuantity>"
                                , "        <shortDescription>mol H+ eq</shortDescription>"
                                , "      </referenceQuantity>"
                                , "    </quantitativeReference>"
                                , "  </LCIAMethodInformation>"
                                , "  <characterisationFactors>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Ammonia (Mass)</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Output</exchangeDirection>"
                                , "      <location>CH</location>"
                                , "      <meanValue>0.747</meanValue>"
                                , "    </factor>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Ammonia (Mass)</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Output</exchangeDirection>"
                                , "      <location>DE</location>"
                                , "      <meanValue>4.0</meanValue>"
                                , "    </factor>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Ammonia (Mass)</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      <exchangeDirection>Output</exchangeDirection>"
                                , "      <meanValue>3.02</meanValue>"
                                , "    </factor>"
                                , "  </characterisationFactors>"
                                , "</LCIAMethodDataSet>"
                                ]
                case parseMethodBytes xml of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right method -> do
                        let factors = methodFactors method
                            locValuePairs = [(mcfConsumerLocation cf, mcfValue cf) | cf <- factors]
                        length factors `shouldBe` 3
                        locValuePairs
                            `shouldBe` [ (Just "CH", 0.747)
                                       , (Just "DE", 4.0)
                                       , (Nothing, 3.02)
                                       ]

            it "refuses a factor whose value is not a number, and names it" $ do
                let xml value =
                        TE.encodeUtf8 $
                            T.unlines
                                [ "<LCIAMethodDataSet>"
                                , "  <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                                , "  <name>Climate change</name>"
                                , "  <characterisationFactors>"
                                , "    <factor>"
                                , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                                , "        <shortDescription>Methane (Mass, kg)</shortDescription>"
                                , "      </referenceToFlowDataSet>"
                                , "      " <> value
                                , "    </factor>"
                                , "  </characterisationFactors>"
                                , "</LCIAMethodDataSet>"
                                ]
                    values = fmap (map mcfValue . methodFactors) . parseMethodBytes . xml
                values "<meanValue>29.8</meanValue>" `shouldBe` Right [29.8]
                values "<meanValue>29,8</meanValue>" `shouldBe` Left "1 value(s) do not read: '29,8' for 'Methane' (aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee)"
                values "<location>CH</location><meanValue>-</meanValue>" `shouldBe` Left "1 value(s) do not read: '-' for 'Methane' (aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee) in CH"
                values "" `shouldBe` Left "1 value(s) do not read: '' for 'Methane' (aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee)"

                let directions stated = fmap (map mcfDirection . methodFactors) (parseMethodBytes (xml ("<meanValue>1</meanValue>" <> stated)))
                directions "<exchangeDirection>Input</exchangeDirection>" `shouldBe` Right [Input]
                directions "<exchangeDirection>input</exchangeDirection>" `shouldBe` Right [Input]
                directions "" `shouldBe` Right [Output]
                directions "<exchangeDirection>Inputs</exchangeDirection>" `shouldBe` Left "1 value(s) do not read: exchangeDirection 'Inputs' for 'Methane' (aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee)"

    describe "parseMethodBytesWithFlows" $ do
        let minimalXML =
                TE.encodeUtf8 $
                    T.unlines
                        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                        , "<LCIAMethodDataSet>"
                        , "  <LCIAMethodInformation>"
                        , "    <dataSetInformation>"
                        , "      <UUID>12345678-1234-1234-1234-123456789012</UUID>"
                        , "      <name>Test Method</name>"
                        , "    </dataSetInformation>"
                        , "    <quantitativeReference>"
                        , "      <referenceQuantity><shortDescription>kg CO2 eq</shortDescription></referenceQuantity>"
                        , "    </quantitativeReference>"
                        , "  </LCIAMethodInformation>"
                        , "  <characterisationFactors>"
                        , "    <factor>"
                        , "      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\">"
                        , "        <shortDescription>carbon dioxide (Mass, kg, Emissions to air)</shortDescription>"
                        , "      </referenceToFlowDataSet>"
                        , "      <exchangeDirection>Output</exchangeDirection>"
                        , "      <meanValue>1.0</meanValue>"
                        , "    </factor>"
                        , "  </characterisationFactors>"
                        , "</LCIAMethodDataSet>"
                        ]
            flowUUID = read "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee" :: UUID.UUID
            flowInfo =
                ILCDFlowInfo
                    { ilcdBaseName = "Carbon dioxide"
                    , ilcdCompartment = Just (Compartment "air" "unspecified" "")
                    , ilcdCAS = readCas "124-38-9"
                    , ilcdSynonyms = []
                    , ilcdFlowType = "Elementary flow"
                    , ilcdFlowPropertyRef = Nothing
                    }

        it "enriches CF flow name from ILCDFlowInfo" $ do
            let result = parseMethodBytesWithFlows (M.singleton flowUUID flowInfo) minimalXML
            case result of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right method -> case methodFactors method of
                    [cf] -> mcfFlowName cf `shouldBe` "Carbon dioxide"
                    _ -> expectationFailure "expected one factor"

        it "enriches CF CAS number from ILCDFlowInfo" $ do
            let result = parseMethodBytesWithFlows (M.singleton flowUUID flowInfo) minimalXML
            case result of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right method -> case methodFactors method of
                    [cf] -> mcfCAS cf `shouldBe` readCas "124-38-9"
                    _ -> expectationFailure "expected one factor"

        it "prefers ILCDFlowInfo compartment over extracted fallback" $ do
            let result = parseMethodBytesWithFlows (M.singleton flowUUID flowInfo) minimalXML
            case result of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right method -> case methodFactors method of
                    [cf] -> mcfCompartment cf `shouldBe` Just (Compartment "air" "unspecified" "")
                    _ -> expectationFailure "expected one factor"

        it "falls back to shortDescription data when UUID not in flow map" $ do
            let result = parseMethodBytesWithFlows M.empty minimalXML
            case result of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right method -> case methodFactors method of
                    [cf] -> do
                        mcfFlowName cf `shouldBe` "carbon dioxide"
                        mcfCAS cf `shouldBe` CasAbsent
                    _ -> expectationFailure "expected one factor"

    describe "CSV Method Parser" $ do
        it "parses inline CSV with water/soil/empty compartments" $ do
            -- Exercises parseCSVCompartment water, soil, empty, and unrecognized paths
            let csv =
                    BC.unlines
                        [ ";;Method A;Method B;Method C;Method D"
                        , ";;kg eq;kg eq;kg eq;kg eq"
                        , "substance;compartment;;;;"
                        , "CO2;air;1.0;;;"
                        , "Nitrate;water;;2.0;;"
                        , "Lead;soil;;;3.0;"
                        , "Crude oil;resources;;;;4.0"
                        ]
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> length methods `shouldBe` 4

        it "reads raw-materials compartment spellings as Input direction" $ do
            -- A resource CF mis-read as Output resolves against the output
            -- synonym view and silently loses input-only bridges, so every
            -- resource compartment spelling must map to Input.
            let csv =
                    BC.unlines
                        [ ";;Method A"
                        , ";;kg eq"
                        , "substance;compartment;"
                        , "Crude oil;Raw materials;1.0"
                        , "freshwater;Resources from ground;2.0"
                        , "CO2;air;3.0"
                        ]
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> do
                    let dirs = [(mcfFlowName cf, mcfDirection cf) | m <- methods, cf <- methodFactors m]
                    lookup "Crude oil" dirs `shouldBe` Just Input
                    lookup "freshwater" dirs `shouldBe` Just Input
                    lookup "CO2" dirs `shouldBe` Just Output

        it "keeps the compartment of a legacy prose cell containing a slash" $ do
            -- The path form is tried first; an unknown top must fall back to
            -- the keyword match, not silently drop the compartment.
            let csv =
                    BC.unlines
                        [ ";;Method A"
                        , ";;kg eq"
                        , "substance;compartment;"
                        , "Nitrate;Emissions to water/groundwater;1.0"
                        ]
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods ->
                    [mcfCompartment cf | m <- methods, cf <- methodFactors m]
                        `shouldBe` [Just (Compartment "water" "" "")]

        it "refuses a factor whose value cell is not a clean number" $ do
            -- "NaN" would poison every score it touches; "1,23" once imported
            -- as 1.0 (the parser stopped at the comma) – a silently truncated
            -- value. Neither is imported as something else, nor left out unsaid.
            let csv =
                    BC.unlines
                        [ ";;Method A"
                        , ";;kg eq"
                        , "substance;compartment;"
                        , "CO2;air;NaN"
                        , "Methane;air;1,23"
                        , "N2O;air;265.0"
                        ]
            void (parseMethodCSVBytes csv)
                `shouldBe` Left "2 value(s) do not read: line 4: 'NaN' is not a number; line 5: '1,23' is not a number"

        it "returns Left when fewer than 3 header rows" $ do
            let csv =
                    BC.unlines
                        [ ";;Method A"
                        , "substance;compartment;"
                        ]
            parseMethodCSVBytes csv `shouldSatisfy` isLeft

        it "parses 2-row header: category defaults to name" $ do
            csv <- BS.readFile "test/data/method.csv"
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> do
                    length methods `shouldBe` 3
                    let gwp = head methods
                    methodName gwp `shouldBe` "global warming (GWP100)"
                    methodCategory gwp `shouldBe` "global warming (GWP100)"

        it "parses 3-row header: distinct category and name" $ do
            csv <- BS.readFile "test/data/method_with_categories.csv"
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> do
                    length methods `shouldBe` 3
                    let gwp = head methods
                    methodName gwp `shouldBe` "global warming (GWP100)"
                    methodCategory gwp `shouldBe` "Climate change"
                    methodUnit gwp `shouldBe` "kg CO2 eq."
                    methodMethodology gwp `shouldBe` Just "Test Method"

        it "parses 2-row header with Windows CRLF line endings" $ do
            let lf = BS.readFile "test/data/method.csv"
                crlf = fmap toCRLF lf
            csv <- crlf
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> do
                    length methods `shouldBe` 3
                    methodName (head methods) `shouldBe` "global warming (GWP100)"

        it "parses 3-row header with Windows CRLF line endings" $ do
            csv <- toCRLF <$> BS.readFile "test/data/method_with_categories.csv"
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> do
                    length methods `shouldBe` 3
                    methodCategory (head methods) `shouldBe` "Climate change"

        it "parses 2-row header with UTF-8 BOM" $ do
            csv <- withBOM <$> BS.readFile "test/data/method.csv"
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> length methods `shouldBe` 3

        it "parses 3-row header with UTF-8 BOM" $ do
            csv <- withBOM <$> BS.readFile "test/data/method_with_categories.csv"
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> do
                    length methods `shouldBe` 3
                    methodCategory (head methods) `shouldBe` "Climate change"

        it "parses with both BOM and CRLF" $ do
            csv <- withBOM . toCRLF <$> BS.readFile "test/data/method_with_categories.csv"
            case parseMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right methods -> length methods `shouldBe` 3

    describe "LCIA Score Computation" $ do
        describe "computeLCIAScore" $ do
            it "computes score as sum of inventory * CF for mapped flows" $ do
                let co2Uuid = UUID.fromWords 1 2 3 4
                    ch4Uuid = UUID.fromWords 5 6 7 8
                    -- Inventory: CO2 = 10 kg, CH4 = 2 kg
                    inventory = M.fromList [(co2Uuid, 10.0), (ch4Uuid, 2.0)]
                    -- Method: CO2 CF = 1.0, CH4 CF = 28.0
                    co2CF = MethodCF co2Uuid "Carbon dioxide" Output 1.0 Nothing CasAbsent "kg" Nothing
                    ch4CF = MethodCF ch4Uuid "Methane" Output 28.0 Nothing CasAbsent "kg" Nothing
                    co2Flow = mkTestFlow co2Uuid "Carbon dioxide"
                    ch4Flow = mkTestFlow ch4Uuid "Methane"
                    mappings =
                        [ (co2CF, Just (Resolution co2Flow ByUUID))
                        , (ch4CF, Just (Resolution ch4Flow ByUUID))
                        ]
                -- Score = 10*1 + 2*28 = 10 + 56 = 66
                loScore (computeLCIAScore defaultUnitConfig M.empty M.empty inventory mappings) `shouldBe` 66.0

            it "ignores unmapped flows" $ do
                let co2Uuid = UUID.fromWords 1 2 3 4
                    ch4Uuid = UUID.fromWords 5 6 7 8
                    inventory = M.fromList [(co2Uuid, 10.0), (ch4Uuid, 2.0)]
                    co2CF = MethodCF co2Uuid "Carbon dioxide" Output 1.0 Nothing CasAbsent "kg" Nothing
                    ch4CF = MethodCF ch4Uuid "Methane" Output 28.0 Nothing CasAbsent "kg" Nothing
                    co2Flow = mkTestFlow co2Uuid "Carbon dioxide"
                    mappings =
                        [ (co2CF, Just (Resolution co2Flow ByUUID))
                        , (ch4CF, Nothing) -- CH4 not mapped
                        ]
                -- Score = 10*1 = 10 (CH4 ignored because not mapped)
                loScore (computeLCIAScore defaultUnitConfig M.empty M.empty inventory mappings) `shouldBe` 10.0

            it "returns 0 for flows not in inventory" $ do
                let co2Uuid = UUID.fromWords 1 2 3 4
                    n2oUuid = UUID.fromWords 9 10 11 12
                    -- Inventory has only CO2
                    inventory = M.fromList [(co2Uuid, 10.0)]
                    -- Method has N2O that's not in inventory
                    n2oCF = MethodCF n2oUuid "Dinitrogen monoxide" Output 265.0 Nothing CasAbsent "kg" Nothing
                    n2oFlow = mkTestFlow n2oUuid "Dinitrogen monoxide"
                    mappings = [(n2oCF, Just (Resolution n2oFlow ByName))]
                -- Score = 0 (N2O not in inventory)
                loScore (computeLCIAScore defaultUnitConfig M.empty M.empty inventory mappings) `shouldBe` 0.0

            it "handles negative inventory values (resource extraction)" $ do
                let oilUuid = UUID.fromWords 11 12 13 14
                    -- Resource extraction has negative sign in inventory
                    inventory = M.fromList [(oilUuid, -5.0)]
                    oilCF = MethodCF oilUuid "Crude oil" Input 42.0 Nothing CasAbsent "MJ" Nothing
                    oilFlow = mkTestFlow oilUuid "Crude oil"
                    mappings = [(oilCF, Just (Resolution oilFlow ByUUID))]
                -- Score = -5 * 42 = -210 (negative = resource depletion)
                loScore (computeLCIAScore defaultUnitConfig M.empty M.empty inventory mappings) `shouldBe` (-210.0)

            it "returns 0 for empty mappings" $ do
                let inventory = M.fromList [(UUID.fromWords 1 2 3 4, 100.0)]
                loScore (computeLCIAScore defaultUnitConfig M.empty M.empty inventory []) `shouldBe` 0.0

    describe "cfToAPI" $ do
        it "keeps the axes that distinguish same-name factors: compartment, location, unit" $ do
            let uuid = UUID.fromWords 1 2 3 4
                cf comp = MethodCF uuid "Ammonia" Output 1.0 comp CasAbsent "kg"
                toAir = cfToAPI unread (cf (Just (Compartment "air" "urban air" "")) Nothing)
                toWaterLongTerm = cfToAPI unread (cf (Just (Compartment "water" "unspecified" "long-term")) Nothing)
                inFrance = cfToAPI unread (cf Nothing (Just "FR"))
            mfaCompartment toAir `shouldBe` Just "air/urban air"
            mfaCompartment toWaterLongTerm `shouldBe` Just "water/unspecified/long-term"
            mfaCompartment inFrance `shouldBe` Nothing
            mfaLocation inFrance `shouldBe` Just "FR"
            mfaUnit toAir `shouldBe` Just "kg"

        it "emits no unit rather than an empty one when the source method states none" $ do
            let unitless = MethodCF (UUID.fromWords 1 2 3 4) "Ammonia" Output 1.0 Nothing CasAbsent "" Nothing
            mfaUnit (cfToAPI unread unitless) `shouldBe` Nothing

    describe "SimaPro Method CSV Parser" $ do
        it "detects SimaPro method CSV format" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            isSimaProMethodCSV csv `shouldBe` True

        it "detects French locale SimaPro method CSV ({méthodes})" $ do
            let csv = "{SimaPro 9.4.0.2}\r\n{m\xe9thodes}\r\n{Date: 27/04/2023}\r\n"
            isSimaProMethodCSV csv `shouldBe` True

        it "detects German/Dutch locale SimaPro method CSV ({methoden})" $ do
            let csv = "{SimaPro 9.4.0.2}\r\n{methoden}\r\n{Date: 27/04/2023}\r\n"
            isSimaProMethodCSV csv `shouldBe` True

        it "does not detect SimaPro process database as method" $ do
            let csv = "{SimaPro 9.4.0.2}\r\n{processes}\r\n{Date: 27/04/2023}\r\n"
            isSimaProMethodCSV csv `shouldBe` False

        it "does not detect tabular CSV as SimaPro format" $ do
            csv <- BS.readFile "test/data/method.csv"
            isSimaProMethodCSV csv `shouldBe` False

        it "parses 3 impact categories from fixture" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> length (smfMethods coll) `shouldBe` 3

        it "parses Climate change category correctly" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    let cc = head (smfMethods coll)
                    methodName cc `shouldBe` "Climate change"
                    methodUnit cc `shouldBe` "kg CO2 eq"
                    methodCategory cc `shouldBe` "Climate change"
                    methodMethodology cc `shouldBe` Just "Test EF Method"
                    length (methodFactors cc) `shouldBe` 4

        it "parses CO2 characterization factor = 1.0" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    let co2 = head (methodFactors (head (smfMethods coll)))
                    mcfFlowName co2 `shouldBe` "Carbon dioxide, fossil"
                    mcfValue co2 `shouldBe` 1.0
                    mcfDirection co2 `shouldBe` Output
                    mcfCAS co2 `shouldBe` readCas "124-38-9"

        it "drops the compartment when the compartment column is empty" $ do
            let csv =
                    "{SimaPro 10.2.0.0}\r\n{methods}\r\n{CSV separator: Semicolon}\r\n{Decimal separator: .}\r\n\r\n\
                    \Method\r\n\r\nName\r\nTest\r\n\r\n\
                    \Impact category\r\nClimate change;kg CO2 eq\r\n\r\n\
                    \Substances\r\n;;Mystery substance;;1;kg\r\n\r\nEnd\r\n"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    let cfs = methodFactors (head (smfMethods coll))
                    map mcfCompartment cfs `shouldBe` [Nothing]

        it "parses Methane CF = 29.8" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    let ch4 = methodFactors (head (smfMethods coll)) !! 1
                    mcfFlowName ch4 `shouldBe` "Methane, fossil"
                    mcfValue ch4 `shouldBe` 29.8

        it "parses Water use with Input direction" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    let wu = smfMethods coll !! 2
                    methodName wu `shouldBe` "Water use"
                    methodUnit wu `shouldBe` "m3 depriv."
                    let waterCF = head (methodFactors wu)
                    mcfDirection waterCF `shouldBe` Input
                    mcfCompartment waterCF `shouldBe` Just (Compartment "natural resource" "" "")

        it "keeps region-suffixed water CFs name-regionalized (no consumer-location)" $ do
            -- A SimaPro AWARE water flow carries its region in the flow name
            -- ("…, CH"): each region is a distinct elementary flow with its own
            -- CF, matched by name/UUID – NOT consumer-location regionalized.
            -- Extracting the suffix into 'mcfConsumerLocation' routed the flow
            -- through the activity-location dispatch, which fell back to the
            -- region-less default (42.95) for every region instead of CH's 1.34
            -- – a ~54x water over-count on hydro-heavy supply chains.
            let csv =
                    BC.pack $
                        unlines
                            [ "{SimaPro 10.2.0.0}"
                            , "{methods}"
                            , "{CSV separator: Semicolon}"
                            , "{Decimal separator: .}"
                            , ""
                            , "Impact category"
                            , "Water use;m3 depriv."
                            , "Substances"
                            , "Raw;(unspecified);Water, turbine use, unspecified natural origin, CH;007732-18-5;1.34;m3"
                            , "Raw;(unspecified);Water, turbine use, unspecified natural origin;007732-18-5;42.95;m3"
                            , "End"
                            ]
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    let factors = methodFactors (head (smfMethods coll))
                        byName n = [cf | cf <- factors, mcfFlowName cf == n]
                    case byName "Water, turbine use, unspecified natural origin, CH" of
                        [chCF] -> do
                            mcfConsumerLocation chCF `shouldBe` Nothing
                            mcfValue chCF `shouldBe` 1.34
                        _ -> expectationFailure "expected exactly one CH-suffixed turbine CF"
                    -- the region-less default stays a distinct name-keyed factor
                    map mcfValue (byName "Water, turbine use, unspecified natural origin")
                        `shouldBe` [42.95]

        it "normalizes CAS numbers (strips leading zeros)" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    let factors = methodFactors (smfMethods coll !! 1)
                    mcfCAS (head factors) `shouldBe` readCas "7664-41-7"
                    -- Only the registry number is zero-padded. Stripping the
                    -- fixed-width group segment too would key this substance as
                    -- "7446-9-5", which no flow carries, and the CAS rung would
                    -- never bridge it.
                    [mcfCAS cf | cf <- factors, mcfFlowName cf == "Sulfur dioxide"]
                        `shouldBe` [readCas "7446-09-5"]

        it "produces deterministic UUIDs" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case traverse parseSimaProMethodCSVBytes [csv, csv] of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right [coll1, coll2] ->
                    map methodId (smfMethods coll1) `shouldBe` map methodId (smfMethods coll2)
                Right _ -> expectationFailure "unreachable"

        it "parses 3 damage categories" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    length (smfDamages coll) `shouldBe` 3
                    let dc = head (smfDamages coll)
                    dcName dc `shouldBe` "Climate change"
                    dcUnit dc `shouldBe` "kg CO2 eq"
                    dcImpacts dc `shouldBe` [("Climate change", 1.0)]

        it "parses normalization-weighting set" $ do
            csv <- BS.readFile "test/data/simapro_method.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    length (smfNWSets coll) `shouldBe` 1
                    let nw = head (smfNWSets coll)
                    nwName nw `shouldBe` "Test NW set"
                    case M.lookup "Climate change" (nwNormalization nw) of
                        Just v -> v `shouldBe` 1.32396265000545e-4
                        Nothing -> expectationFailure "Climate change not found"
                    M.lookup "Acidification" (nwWeighting nw) `shouldBe` Just 0.062

        it "reads a file whose every line is padded with separators" $ do
            csv <- BS.readFile "test/data/simapro_method_padded.csv"
            case parseSimaProMethodCSVBytes csv of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right coll -> do
                    map methodName (smfMethods coll)
                        `shouldBe` ["Climate change, short term", "Water scarcity"]
                    map methodMethodology (smfMethods coll)
                        `shouldBe` [Just "Padded Method 1.0", Just "Padded Method 1.0"]
                    map mcfValue (concatMap methodFactors (smfMethods coll))
                        `shouldBe` [1, 81.2, 42.95]
                    map dcImpacts (smfDamages coll)
                        `shouldBe` [[("Climate change, short term", 1.0)]]
                    map nwName (smfNWSets coll) `shouldBe` ["Padded set (test values)"]
                    map (M.lookup "Human health" . nwWeighting) (smfNWSets coll)
                        `shouldBe` [Just 5401.459854]

        forM_
            [ ("a factor", "Methane;000074-82-8;29.8;kg", "Methane;000074-82-8;n/a;kg", "'n/a' for 'Methane' (Air, (unspecified)) in the impact category 'Climate change'")
            , ("a blank factor", "Methane;000074-82-8;29.8;kg", "Methane;000074-82-8;;kg", "'' for 'Methane' (Air, (unspecified)) in the impact category 'Climate change'")
            , ("the share of a damage", "Climate change;1.00E+00", "Climate change;one", "'one' for 'Climate change' in the damage category 'Human health'")
            , ("a normalization", "Human health;2.0", "Human health;#REF!", "'#REF!' for 'Human health' in the normalization of 'Set'")
            , ("a weight", "Human health;3.0", "Human health;3.0.1", "'3.0.1' for 'Human health' in the weighting of 'Set'")
            ]
            $ \(what, written, broken, reason) ->
                it ("refuses a file where " <> what <> " is not a number, and names it") $ do
                    let file =
                            T.unlines
                                [ "{SimaPro 10.2.0.0}"
                                , "{methods}"
                                , "{CSV separator: Semicolon}"
                                , "{Decimal separator: .}"
                                , ""
                                , "Impact category"
                                , "Climate change;kg CO2 eq"
                                , "Substances"
                                , "Air;(unspecified);Methane;000074-82-8;29.8;kg"
                                , ""
                                , "Damage category"
                                , "Human health;DALY"
                                , "Impact categories"
                                , "Climate change;1.00E+00"
                                , ""
                                , "Normalization-Weighting set"
                                , "Set"
                                , "Normalization"
                                , "Human health;2.0"
                                , ""
                                , "Weighting"
                                , "Human health;3.0"
                                , ""
                                , "End"
                                ]
                        reading = first T.pack . void . parseSimaProMethodCSVBytes . TE.encodeUtf8
                    reading file `shouldBe` Right ()
                    reading (T.replace written broken file) `shouldBe` Left ("1 value(s) do not read: " <> reason)

        it "refuses a file that yields no impact category" $ do
            let csv = "{SimaPro 9.6}\r\n{methods}\r\n{CSV separator: Semicolon}\r\n\r\nMethod\r\n\r\nName\r\nEmpty\r\n"
            case parseSimaProMethodCSVBytes csv of
                Left err -> err `shouldContain` "no impact category"
                Right _ -> expectationFailure "Should have refused a file without categories"

-- Helper for testing Either values
isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- | Convert LF line endings to CRLF (simulates Windows-created files).
toCRLF :: BS.ByteString -> BS.ByteString
toCRLF = BL.toStrict . BL.intercalate "\r\n" . BL.split 0x0A . BL.fromStrict

-- | Prepend UTF-8 BOM (simulates files saved by Excel/Notepad on Windows).
withBOM :: BS.ByteString -> BS.ByteString
withBOM = BS.append "\xEF\xBB\xBF"

-- Helper to create a test biosphere flow
mkTestFlow :: UUID.UUID -> T.Text -> BiosphereFlow
mkTestFlow uuid name =
    BiosphereFlow
        { bfId = uuid
        , bfName = name
        , bfUnitId = UUID.nil
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfSynonyms = M.empty
        , bfCompartment = Just (VT.Compartment Air Nothing)
        }

-- | No medium and no location: what these tests read is the rest of the factor.
unread :: MethodCF -> FactorReading
unread _ = FactorReading{frMedium = Nothing, frLocation = Nothing}
