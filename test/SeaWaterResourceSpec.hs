{-# LANGUAGE OverloadedStrings #-}

{- | EF 3.1 names its generic water resource bare "water" and charges it the
AWARE scarcity of fresh water. Sea water and brine share its CAS number but
stay outside AWARE. With the shipped registry, that row must reach fresh water
by name: a row matched by CAS would arm the CAS bridge, which lends its factor
to every resource flow carrying the CAS, the ocean among them.
-}
module SeaWaterResourceSpec (spec) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Text (Text)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Test.Hspec
import TestHelpers (casNumber)
import UnitConversion (defaultUnitConfig)

import Method.Explain (CFExplanation (..), CFResolution (..), explainFlowCF)
import Method.Mapping (MapContext (..), MatchedLines (..), MethodTables, buildMethodTables, cfValue, expandSynonymMappings, lookupCFForFlow, matchMethodFlows, mtCasCF, mtRegionalCasCF, mtRegionalizedCF)
import Method.Types (Compartment (..), FlowDirection (..), Location (..), Method (..), MethodCF (..))
import SubstanceRegistry (CASNumber, readCas, validCas)
import SynonymDB (SynonymDB, buildFromCSV, normalizeName)
import Types (BiosphereFlow (..), FlowsByCAS (..), FlowsByName (..), Medium (..))
import qualified Types as VT

mkUUID :: Integer -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

water :: Maybe Text
water = Just "7732-18-5"

mkFlow :: Integer -> Text -> BiosphereFlow
mkFlow i name =
    BiosphereFlow
        { bfId = mkUUID i
        , bfName = name
        , bfUnitId = mkUUID 0
        , bfSynonyms = M.empty
        , bfCAS = foldMap readCas water
        , bfSubstanceId = Nothing
        , bfCompartment = Just (VT.Compartment NaturalResource Nothing)
        }

fresh, ocean, sole, river :: BiosphereFlow
fresh = mkFlow 1 "Water, unspecified natural origin"
ocean = mkFlow 2 "Water, salt, ocean"
sole = mkFlow 3 "Water, salt, sole"
river = mkFlow 4 "Water, river"

-- | The generic water resource row, once worldwide and once for a region.
waterRow :: Maybe Text -> Double -> MethodCF
waterRow loc val =
    MethodCF
        { mcfFlowRef = mkUUID 100
        , mcfFlowName = "water"
        , mcfDirection = Input
        , mcfValue = val
        , mcfCompartment = Just (Compartment "resource" "" "")
        , mcfCAS = foldMap readCas water
        , mcfUnit = "m3"
        , mcfConsumerLocation = loc
        }

{- | Flows named like EF's withdrawal row, released: the registry makes
"water" a name of the fresh water a process takes, and both are "Water".
-}
seaRelease, lakeRelease, vapour :: BiosphereFlow
seaRelease = releasedTo 5 Water "ocean"
lakeRelease = releasedTo 6 Water "lake"
vapour = releasedTo 7 Air "unspecified"

releasedTo :: Integer -> Medium -> Text -> BiosphereFlow
releasedTo i medium sub = (mkFlow i "Water"){bfCompartment = Just (VT.Compartment medium (Just sub))}

-- | The credit for fresh water given back, once worldwide and once for a region.
lakeCredit :: Maybe Text -> Double -> MethodCF
lakeCredit loc val =
    (waterRow loc val){mcfFlowRef = mkUUID 103, mcfDirection = Output, mcfCompartment = Just (Compartment "water" "lake" "")}

tablesFor :: SynonymDB -> [BiosphereFlow] -> IO MethodTables
tablesFor synDB = tablesWith synDB [waterRow Nothing 42.95, waterRow (Just "FR") 10.0]

tablesWith :: SynonymDB -> [MethodCF] -> [BiosphereFlow] -> IO MethodTables
tablesWith synDB factors flows =
    buildMethodTables mempty defaultUnitConfig M.empty . expandSynonymMappings synDB (mcBioFlowsByName context) . mlLines <$> matchMethodFlows context method
  where
    context =
        MapContext
            { mcBioFlowsByUUID = M.fromList [(bfId f, f) | f <- flows]
            , mcBioFlowsByName = FlowsByName $ M.fromListWith (++) [(normalizeName (bfName f), [f]) | f <- flows]
            , mcBioFlowsByCAS = FlowsByCAS $ M.fromListWith (++) [(cas, [f]) | f <- flows, Just cas <- [validCas (bfCAS f)]]
            , mcSynonymDB = synDB
            , mcActivities = M.empty
            , mcPlacing = mempty
            , mcSynGroupFlows = M.empty
            }
    method =
        Method
            { methodId = mkUUID 200
            , methodName = "Water use"
            , methodDescription = Nothing
            , methodUnit = "m3 world eq. deprived"
            , methodCategory = "Water use"
            , methodMethodology = Nothing
            , methodFactors = factors
            }

{- | Two region-suffixed water rows that disagree, their CAS zero-padded as
some method files write it.
-}
paddedRows :: [MethodCF]
paddedRows =
    [ (waterRow Nothing 42.95){mcfFlowRef = mkUUID 101, mcfFlowName = "Water, cooling, unspecified natural origin, IAI Area, Asia, without China and GCC", mcfCAS = readCas "007732-18-5"}
    , (waterRow Nothing 2.17){mcfFlowRef = mkUUID 102, mcfFlowName = "Water, cooling, unspecified natural origin, BR-Southern grid", mcfCAS = readCas "007732-18-5"}
    ]

factorOf :: MethodTables -> BiosphereFlow -> Maybe Double
factorOf tables f = cfValue <$> lookupCFForFlow M.empty tables (bfId f) (Just f)

-- | The water factors the CAS bridges would lend, worldwide and by region.
bridgedWater :: MethodTables -> [CASNumber]
bridgedWater tables =
    [cas | ((cas, _, _), Just _) <- M.toList (mtCasCF tables), cas == water']
        ++ [cas | ((cas, _, _), located) <- M.toList (mtRegionalCasCF tables), cas == water', not (M.null located)]
  where
    water' = casNumber "7732-18-5"

spec :: Spec
spec = describe "EF's generic water resource with the shipped registry" $ do
    parsed <- runIO (buildFromCSV <$> BL.readFile "data/flows.csv")
    case parsed of
        Left err -> it "parses data/flows.csv" $ expectationFailure err
        Right registry -> do
            it "charges fresh water and neither sea water nor brine" $ do
                tables <- tablesFor registry [fresh, ocean, sole]
                map (factorOf tables) [fresh, ocean, sole] `shouldBe` [Just 42.95, Nothing, Nothing]
                bridgedWater tables `shouldBe` []

            -- With no fresh water to name, the line finds no flow at all: a
            -- line matched on any of these by CAS would lend its factor to all.
            it "leaves the line unmatched where no flow carries the fresh-water name" $ do
                tables <- tablesFor registry [river, ocean, sole]
                map (factorOf tables) [river, ocean, sole] `shouldBe` [Nothing, Nothing, Nothing]
                bridgedWater tables `shouldBe` []

            -- The disagreement must be seen whichever way the CAS is padded:
            -- counted under "007732-18-5" while the bridge keys "7732-18-5",
            -- it vetoed nothing and the ocean took 42.95.
            it "refuses the bridge for disagreeing rows whose CAS is zero-padded" $ do
                tables <- tablesWith registry paddedRows [ocean, sole]
                map (factorOf tables) [ocean, sole] `shouldBe` [Nothing, Nothing]
                bridgedWater tables `shouldBe` []

            it "reads the credit of its own medium when a larger withdrawal factor is written as widely" $ do
                let forAllWater = (lakeCredit (Just "FR") (-5.0)){mcfCompartment = Just (Compartment "water" "" "")}
                tables <- tablesWith registry [waterRow (Just "FR") 10.0, forAllWater] [fresh, lakeRelease]
                [cfValue <$> M.lookup (bfId f, Location "FR") (mtRegionalizedCF tables) | f <- [fresh, lakeRelease]]
                    `shouldBe` [Just 10.0, Just (-5.0)]

            -- The row is written for a whole medium, the resources. Read as if
            -- it were written for every medium, its regional factor charged a
            -- release to the sea like a withdrawal, while the worldwide one
            -- and the explanation rightly said nothing.
            it "charges no release with the regional factor of a withdrawal" $ do
                let flows = [fresh, seaRelease, lakeRelease, vapour]
                    rows = [waterRow Nothing 42.95, waterRow (Just "FR") 10.0, lakeCredit Nothing (-42.95), lakeCredit (Just "FR") (-10.0)]
                tables <- tablesWith registry rows flows
                [cfValue <$> M.lookup (bfId f, Location "FR") (mtRegionalizedCF tables) | f <- flows]
                    `shouldBe` [Just 10.0, Nothing, Just (-10.0), Nothing]
                map (factorOf tables) flows `shouldBe` [Just 42.95, Nothing, Just (-42.95), Nothing]
                [(ceResolution e, cePlaced e) | f <- [seaRelease, vapour], let e = explainFlowCF defaultUnitConfig M.empty tables (bfId f) f]
                    `shouldBe` [(Uncharacterized, []), (Uncharacterized, [])]
