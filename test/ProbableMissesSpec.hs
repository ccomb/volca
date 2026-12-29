{-# LANGUAGE OverloadedStrings #-}

{- | The flows a score probably missed: those it read no factor for, although
the method writes the same substance in the flow's medium, at another
subcompartment, where a flow never reads, or where the flow reads but under
another of the substance's names.
-}
module ProbableMissesSpec (spec) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..), readCas)
import SynonymDB (BridgeDirection (..), SynEdge (..), SynonymDB, buildFromEdges)
import Test.Hspec
import UnitConversion (defaultUnitConfig)

import Method.Mapping (MatchStrategy (..), MethodTables, MethodVocabulary (..), Placing (..), ProbableMiss (..), Resolution (..), SiblingLines (..), buildMethodTables, fillBroadcastVector, methodVocabulary, missesWorthSaying, mtSynonyms, pmUpTo, probableMisses, synonymLines)
import Method.Types (Compartment (..), FlowDirection (..), MethodCF (..), Subcompartment (..))
import Types (BioFlowDB, BiosphereFlow (..), Medium (..), Unit (..), UnitDB)
import qualified Types as VT

mkUUID :: Integer -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

kgId :: UUID
kgId = mkUUID 0

units :: UnitDB
units = M.singleton kgId Unit{unitId = kgId, unitName = "kg", unitSymbol = "kg", unitComment = ""}

line :: Text -> Text -> Text -> Double -> MethodCF
line name medium sub val =
    MethodCF
        { mcfFlowRef = mkUUID 100
        , mcfFlowName = name
        , mcfDirection = Output
        , mcfValue = val
        , mcfCompartment = Just (Compartment medium sub "")
        , mcfCAS = CasAbsent
        , mcfUnit = "kg"
        , mcfConsumerLocation = Nothing
        }

flowAt :: Integer -> Text -> Medium -> Maybe Text -> BiosphereFlow
flowAt i name medium sub =
    BiosphereFlow
        { bfId = mkUUID i
        , bfName = name
        , bfUnitId = kgId
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (VT.Compartment medium sub)
        }

-- 0.02 kg of ammonia emitted indoors.
indoor :: BiosphereFlow
indoor = flowAt 1 "Ammonia" Air (Just "indoor")

tablesOf :: [MethodCF] -> MethodTables
tablesOf cfs = buildMethodTables mempty defaultUnitConfig M.empty [(cf, Nothing) | cf <- cfs]

missesOf :: MethodTables -> [(BiosphereFlow, Double)] -> [ProbableMiss]
missesOf tables inventory = probableMisses flows (fillBroadcastVector defaultUnitConfig units flows tables) (M.fromList [(bfId f, q) | (f, q) <- inventory])
  where
    flows :: BioFlowDB
    flows = M.fromList [(bfId f, f) | (f, _) <- inventory]

urbanAndRural :: [MethodCF]
urbanAndRural = [line "Ammonia" "air" "urban" 3.02, line "Ammonia" "air" "non-urban" 3.02]

-- Water a turbine withdraws, named only with its region.
turbined :: BiosphereFlow
turbined = flowAt 5 "Water, turbine use, unspecified natural origin, RER" NaturalResource (Just "unspecified")

waterToTurbine :: MethodCF
waterToTurbine = (line "Water to turbine" "natural resource" "unspecified" 42.95){mcfDirection = Input}

turbineTables :: MethodTables
turbineTables = tablesOf [waterToTurbine]

synonymOf :: MethodTables -> [BiosphereFlow] -> [(UUID, SiblingLines)]
synonymOf = linesThrough BridgeInput

-- The lines found when the registry holds the two names as one in this direction.
linesThrough :: BridgeDirection -> MethodTables -> [BiosphereFlow] -> [(UUID, SiblingLines)]
linesThrough direction tables flows = M.toList (synonymLines synonyms defaultUnitConfig units (fillBroadcastVector defaultUnitConfig units flowDB tables) flowDB)
  where
    synonyms :: SynonymDB
    synonyms = buildFromEdges [SynEdge "Water to turbine" "Water, turbine use, unspecified natural origin" direction]
    flowDB :: BioFlowDB
    flowDB = M.fromList [(bfId f, f) | f <- flows]

spec :: Spec
spec = describe "probableMisses" $ do
    it "names a flow whose substance the method writes at other subcompartments of its medium" $ do
        let found = missesOf (tablesOf urbanAndRural) [(indoor, 0.02)]
        map (slWrittenAt . pmLines) found `shouldBe` [[Subcompartment "non-urban", Subcompartment "urban"]]
        map (slWrittenAs . pmLines) found `shouldBe` [["Ammonia"]]
        map (slFactor . pmLines) found `shouldBe` [3.02]
        map pmUpTo found `shouldBe` [0.02 * 3.02]

    it "names nothing when the method writes the substance for the whole medium" $
        map pmUpTo (missesOf (tablesOf (line "Ammonia" "air" "" 3.02 : urbanAndRural)) [(indoor, 0.02)]) `shouldBe` []

    it "names nothing where the collection writes the flow's own place for another substance" $ do
        -- The method has heard of indoor air: leaving ammonia out there is its choice.
        let placing = Placing mempty (methodVocabulary mempty [line "Formaldehyde" "air" "indoor" 1.0])
            tables = buildMethodTables placing defaultUnitConfig M.empty [(cf, Nothing) | cf <- urbanAndRural]
        map pmUpTo (missesOf tables [(indoor, 0.02)]) `shouldBe` []

    it "names nothing when the method writes the substance only in another medium" $
        map pmUpTo (missesOf (tablesOf [line "Ammonia" "water" "surface water" 3.02]) [(indoor, 0.02)]) `shouldBe` []

    it "reads a CAS line the method lets stand for one substance" $ do
        let cfs = [(withCas (line "Ammonia" "air" "urban" 3.02), Just (Resolution urbanFlow ByCAS))]
            urbanFlow = (flowAt 2 "Ammonia" Air (Just "urban")){bfCAS = readCas "7664-41-7"}
            renamed = (flowAt 3 "Ammonia, as N" Air (Just "indoor")){bfCAS = readCas "7664-41-7"}
        map pmUpTo (missesOf (buildMethodTables mempty defaultUnitConfig M.empty cfs) [(renamed, 0.02)]) `shouldBe` [0.02 * 3.02]

    it "names a resource whose CAS line the method writes only at unspecified" $ do
        -- The resource reads a line of its own name there, not a CAS line:
        -- the score misses it, so the miss is named.
        let cas = Just "7553-56-2"
            named = (flowAt 2 "Iodine, in brine" NaturalResource (Just "unspecified")){bfCAS = foldMap readCas cas}
            asked = (flowAt 3 "Iodine" NaturalResource (Just "in water")){bfCAS = foldMap readCas cas}
            cfs = [((line "Iodine, in brine" "natural resource" "unspecified" 3.0){mcfCAS = foldMap readCas cas}, Just (Resolution named ByCAS))]
        map pmUpTo (missesOf (buildMethodTables mempty defaultUnitConfig M.empty cfs) [(asked, 1)]) `shouldBe` [3.0]

    it "names nothing through a CAS the method tells apart by name" $ do
        -- Two values for one CAS at one place: the CAS stands for no single substance.
        let cfs =
                [ (withWater (line "Water, lake" "natural resource" "in water" 1.0), Just (Resolution (waterAt 2 "Water, lake") ByCAS))
                , (withWater (line "Water, river" "natural resource" "in water" 2.0), Just (Resolution (waterAt 3 "Water, river") ByCAS))
                ]
            well = (flowAt 4 "Water, well" NaturalResource (Just "in ground")){bfCAS = readCas "7732-18-5"}
        map pmUpTo (missesOf (buildMethodTables mempty defaultUnitConfig M.empty cfs) [(well, 1)]) `shouldBe` []

    describe "for a flow whose CAS number the method writes for another substance" $ do
        let methane = readCas "74-82-8"
            peat = (flowAt 2 "Peat gas" Air Nothing){bfCAS = methane}
            fossil = (flowAt 3 "Methane, fossil" Air (Just "indoor")){bfCAS = methane}
            lent sub = ((line "Methane, land transformation" "air" sub 29.8){mcfCAS = methane}, Just (Resolution peat ByCAS))
            misses cfs = missesOf (buildMethodTables mempty defaultUnitConfig M.empty cfs){mtSynonyms = twoMethanes} [(fossil, 1)]
            twoMethanes = buildFromEdges [SynEdge "Methane, fossil" "Fossil methane" BridgeBoth, SynEdge "Methane, land transformation" "Methane, from soil" BridgeBoth]
        it "names no line of that substance" $
            map pmUpTo (misses [lent "urban"]) `shouldBe` []
        it "still names the lines of its own, wherever the other's are located" $ do
            let (located, reached) = lent ""
                own = (line "Methane, fossil" "air" "urban" 28, Nothing)
            map pmUpTo (misses [(located{mcfConsumerLocation = Just "FR"}, reached), own]) `shouldBe` [28]

    it "names nothing for a flow a regionalized table characterizes" $ do
        let located = (line "Ammonia" "air" "indoor" 5.0){mcfConsumerLocation = Just "FR"}
            cfs = [(cf, Nothing) | cf <- urbanAndRural] ++ [(located, Just (Resolution indoor ByUUID))]
        map pmUpTo (missesOf (buildMethodTables mempty defaultUnitConfig M.empty cfs) [(indoor, 0.02)]) `shouldBe` []

    describe "synonymLines" $ do
        it "names a regional flow whose substance the method writes under a synonym" $ do
            let found = synonymOf turbineTables [turbined]
            map (slWrittenAs . snd) found `shouldBe` [["Water to turbine"]]
            map (slWrittenAt . snd) found `shouldBe` [[Subcompartment "unspecified"]]
            map (slFactor . snd) found `shouldBe` [42.95]

        it "names nothing for a release, which an input-only synonym does not reach" $ do
            let released = turbined{bfCompartment = Just (VT.Compartment Water (Just "unspecified"))}
                releaseTables = tablesOf [line "Water to turbine" "water" "unspecified" 42.95]
            synonymOf releaseTables [released] `shouldBe` []
            map (slWrittenAs . snd) (linesThrough BridgeBoth releaseTables [released]) `shouldBe` [["Water to turbine"]]

        it "names nothing for a flow that reads a factor" $
            synonymOf (tablesOf [waterToTurbine, waterToTurbine{mcfFlowName = bfName turbined, mcfValue = 1}]) [turbined] `shouldBe` []

        it "names nothing for a flow a regionalized table characterizes" $ do
            let located = waterToTurbine{mcfConsumerLocation = Just "FR"}
            synonymOf (buildMethodTables mempty defaultUnitConfig M.empty [(waterToTurbine, Nothing), (located, Just (Resolution turbined BySynonym))]) [turbined] `shouldBe` []

        it "names nothing for a regional name the method's collection writes in another category" $ do
            let placing = Placing mempty (methodVocabulary mempty [waterToTurbine{mcfFlowName = bfName turbined}])
            synonymOf (buildMethodTables placing defaultUnitConfig M.empty [(waterToTurbine, Nothing)]) [turbined] `shouldBe` []

        it "names nothing for a flow the method's package defines" $ do
            let placing = Placing mempty mempty{mvPackageFlows = S.singleton (bfId turbined)}
            synonymOf (buildMethodTables placing defaultUnitConfig M.empty [(waterToTurbine, Nothing)]) [turbined] `shouldBe` []

    describe "missesWorthSaying" $ do
        let found = missesOf (tablesOf urbanAndRural) [(indoor, 0.02)]
        it "drops a miss below a thousandth of the score" $
            map pmUpTo (missesWorthSaying 1000 found) `shouldBe` []
        it "keeps one at a thousandth or more" $
            map pmUpTo (missesWorthSaying 0.5 found) `shouldBe` [0.02 * 3.02]
        it "keeps every miss beside a zero score" $
            map pmUpTo (missesWorthSaying 0 found) `shouldBe` [0.02 * 3.02]
  where
    withCas cf = cf{mcfCAS = readCas "7664-41-7"}
    withWater cf = cf{mcfCAS = readCas "7732-18-5", mcfDirection = Input}
    waterAt i name = (flowAt i name NaturalResource (Just "in water")){bfCAS = readCas "7732-18-5"}
