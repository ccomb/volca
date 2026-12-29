{-# LANGUAGE OverloadedStrings #-}

{- | The explanation a flow's factor comes with.

Two things are pinned here. First the sentences: 'renderResolution' matches
exhaustively, so a new rung will not compile without wording, but only a golden
test catches wording that quietly stops matching what the engine does. Second
the trail: which rungs were tried, which were vetoed, and which refused to
guess, for the cases the cascade exists to get right.
-}
module ExplainCFSpec (spec) where

import Data.Foldable (for_)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..), readCas)
import Test.Hspec

import qualified API.Resources as R
import Method.Explain
import Method.Mapping (
    BuildProvenance (..),
    CF (..),
    CFUnit (..),
    DensityDirection (..),
    LoanDeclined (..),
    MatchStrategy (..),
    MethodTables (..),
    Placing (..),
    RefusalReason (..),
    Resolution (..),
    RungId (..),
    UnitBridge (..),
    buildMethodTables,
    fillBroadcastVector,
    methodVocabulary,
 )
import Method.Types (Compartment (..), CompartmentMap (..), EnergyDensity (..), EnergyDensityMap, FlowDirection (..), Location (..), MethodCF (..), Redirect (..), Subcompartment (..))
import SynonymDB (buildFromPairs, normalizeName)
import TestHelpers (unitDef)
import Types (
    BiosphereFlow (..),
    Medium (..),
    Unit (..),
    UnitDB,
 )
import qualified Types as VT
import UnitConversion (UnitConfig (..), defaultDimensionOrder, defaultUnitConfig, mkUnitConfig)

mkUUID :: Integer -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

kgUnitId :: UUID
kgUnitId = mkUUID 900

unitDB :: UnitDB
unitDB = M.singleton kgUnitId (Unit kgUnitId "kg" "kg" "")

{- | kg and MJ both known, so a cross-dimension pair is a real mismatch rather
than an unknown unit.
-}
massEnergyConfig :: UnitConfig
massEnergyConfig =
    mkUnitConfig
        defaultDimensionOrder
        ( M.fromList
            [ ("kg", unitDef "mass" 1.0)
            , ("MJ", unitDef "energy" 1.0)
            ]
        )

cfLine :: Text -> Text -> Text -> Double -> MethodCF
cfLine name sub unit val =
    MethodCF
        { mcfFlowRef = mkUUID 1
        , mcfFlowName = name
        , mcfDirection = Output
        , mcfValue = val
        , mcfCompartment = Just (Compartment "air" sub "")
        , mcfCAS = CasAbsent
        , mcfUnit = unit
        , mcfConsumerLocation = Nothing
        }

resourceLine :: Text -> Text -> Double -> MethodCF
resourceLine name unit val =
    (cfLine name "" unit val){mcfCompartment = Just (Compartment "resource" "" "")}

waterLine :: Text -> Text -> Double -> MethodCF
waterLine name sub val =
    (cfLine name sub "kg" val){mcfCompartment = Just (Compartment "water" sub "")}

flowIn :: Integer -> Text -> VT.Medium -> Maybe Text -> BiosphereFlow
flowIn i name medium sub =
    BiosphereFlow
        { bfId = mkUUID i
        , bfName = name
        , bfUnitId = kgUnitId
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (VT.Compartment medium sub)
        }

explainOf :: UnitConfig -> MethodTables -> BiosphereFlow -> CFExplanation
explainOf cfg tables flow = explainFlowCF cfg unitDB tables (bfId flow) flow

-- | Tables plus the broadcast fill, the shape the read path actually serves.
tablesFor :: EnergyDensityMap -> [(MethodCF, Maybe Resolution)] -> [BiosphereFlow] -> MethodTables
tablesFor densities mappings flows =
    fillBroadcastVector defaultUnitConfig unitDB (flowDBOf flows) $
        buildMethodTables mempty defaultUnitConfig densities mappings

flowDBOf :: [BiosphereFlow] -> M.Map UUID BiosphereFlow
flowDBOf flows = M.fromList [(bfId f, f) | f <- flows]

-- | Any match will do where only the outcome's name is under test.
sampleMatch :: CFMatch
sampleMatch = CFMatch RungExactName (CF 1 (CFUnit "kg")) (BuildProvenance (Just ByName) (cfLine "Methane, fossil" "" "kg" 1))

resultsFor :: CFExplanation -> [(RungId, StepResult)]
resultsFor e = [(stRung s, stResult s) | s <- ceTrail e]

spec :: Spec
spec = do
    describe "renderExplanation" $ do
        it "says a flow its category's package defines reads no other flow's factor" $
            renderExplanation (CFExplanation Uncharacterized [StepTried RungExactName (StepDeclined DefinedByPackage), StepTried RungCasBridge (StepDeclined DefinedByPackage)] [])
                `shouldBe` [ "No factor in this impact category reaches this flow, so it adds nothing to the score."
                           , "The package this impact category was read from defines this flow, so it reads only the factors written for it, and no other flow lends it one."
                           ]
        it "says a factor found by its number was written for another substance" $
            renderExplanation (CFExplanation Uncharacterized [StepTried RungCasBridge (StepDeclined AnotherSubstance)] [])
                `shouldBe` [ "No factor in this impact category reaches this flow, so it adds nothing to the score."
                           , "The impact category has a factor for this flow's CAS number, but for another substance that bears it, so it is not lent to this flow."
                           ]
        it "says why a declined loan left the flow without a factor" $
            renderExplanation (CFExplanation Uncharacterized [StepTried RungRegionBase (StepDeclined WrittenByCollection)] [])
                `shouldBe` [ "No factor in this impact category reaches this flow, so it adds nothing to the score."
                           , "The method collection writes this flow's own name, region included, in another impact category, so no other name lends it a factor here."
                           ]

    describe "renderResolution (every outcome says what it means)" $ do
        let provenance strat = BuildProvenance strat (cfLine "Methane, fossil" "" "kg" 29.8)
            match rung strat = CFMatch rung (CF 29.8 (CFUnit "kg")) (provenance strat)
            matchIn unit rung strat = CFMatch rung (CF 29.8 (CFUnit unit)) (provenance strat)

        it "a direct name match reads as one" $
            renderResolution (Characterized (match RungExactName (Just ByName)) UnitsIdentical)
                `shouldBe` [ "The factor line \"Methane, fossil\" matches this flow's name and compartment."
                           , "The factor applied is 29.8 per kg."
                           ]

        it "names the synonym bridge that attached the line" $
            renderResolution (Characterized (match RungExactName (Just BySynonym)) UnitsIdentical)
                `shouldBe` [ "The factor line \"Methane, fossil\" matches this flow's name and compartment."
                           , "That line was tied to this flow's name through a known synonym when the method collection was loaded."
                           , "The factor applied is 29.8 per kg."
                           ]

        it "says a line no database flow claimed is filed under the method's own name" $
            renderResolution (Characterized (match RungExactName Nothing) UnitsIdentical)
                `shouldBe` [ "The factor line \"Methane, fossil\" matches this flow's name and compartment."
                           , "No database flow claimed that line when the method collection was loaded; it is filed under the name the impact category itself uses."
                           , "The factor applied is 29.8 per kg."
                           ]

        it "spells out the energy content that bridges the units" $
            renderResolution
                ( Characterized
                    -- The method's price is a line written per unit of energy.
                    (CFMatch RungEnergyResource (CF 29.8 (CFUnit "MJ")) (BuildProvenance (Just ByName) (cfLine "Methane, fossil" "" "MJ" 29.8)))
                    (EnergyBridged (EnergyDensity 18.0 "MJ" "kg") DensityForward)
                )
                `shouldBe` [ "No factor carries this flow's name. The flow is an extracted energy carrier and its name states its energy content, so what the impact category charges for one unit of energy, from \"Methane, fossil\", applies to that content."
                           , "This flow holds 18.0 MJ per kg, which carries the amount from kg to MJ."
                           , "The factor applied is 29.8 per MJ."
                           ]

        it "says a family's factor was turned into a price per unit of energy" $
            renderResolution
                ( Characterized
                    (CFMatch RungEnergyResource (CF 8.5 (CFUnit "MJ")) (BuildProvenance (Just ByName) ((cfLine "Coal, brown" "" "kg" 80.0){mcfCompartment = Just (Compartment "resource" "in ground" "")})))
                    (EnergyBridged (EnergyDensity 8.0 "MJ" "kg") DensityForward)
                )
                `shouldBe` [ "No factor carries this flow's name, and the impact category charges nothing per unit of energy. The flow is an extracted energy carrier and its name states its energy content, so the factor of its family, \"Coal, brown\" at 80.0 per kg, divided by the energy a kg of that family holds, gives what one unit of energy costs, and that applies to the content."
                           , "This flow holds 8.0 MJ per kg, which carries the amount from kg to MJ."
                           , "The factor applied is 8.5 per MJ."
                           ]

        -- A method loaded from ILCD writes its factor in the result expression
        -- ("kg CO2 eq"): the factor yields that much per base unit, so the
        -- sentence must not read "per kg CO2 eq" – that is the factor backwards.
        it "states a result-expression factor on the flow's base unit" $
            renderResolution (Characterized (matchIn "kg CO2 eq" RungExactName (Just ByName)) (NormalizedToBase "kg"))
                `shouldBe` [ "The factor line \"Methane, fossil\" matches this flow's name and compartment."
                           , "The factor is written per kg, so the amount was brought to kg first."
                           , "The factor applied is 29.8 kg CO2 eq per kg."
                           ]

        it "says why a refused conversion scores nothing" $
            renderResolution (ConversionRefused (match RungCasBridge (Just ByCAS)) (DimensionalMismatch "kg" "m3"))
                `shouldBe` [ "No factor carries this flow's name. \"Methane, fossil\" describes the same substance in the same compartment, so its factor applies."
                           , "That line was tied to this flow by CAS number when the method collection was loaded."
                           , "The factor is written per m3, which does not measure the same thing as this flow's kg. The engine refuses to convert between them, so the flow adds nothing to the score."
                           ]

        it "says plainly when nothing reaches the flow" $
            renderResolution Uncharacterized
                `shouldBe` ["No factor in this impact category reaches this flow, so it adds nothing to the score."]

        it "gives every rung a sentence of its own" $ do
            let sentences =
                    [ renderResolution (Characterized (match rung (Just ByName)) UnitsIdentical)
                    | rung <- [minBound .. maxBound]
                    ]
            length sentences `shouldBe` length [minBound .. maxBound :: RungId]
            any (any T.null) sentences `shouldBe` False

    describe "rung names (what a client reads)" $ do
        it "gives every rung a distinct name" $ do
            let names = map rungName [minBound .. maxBound]
            length names `shouldBe` length (foldr (\n acc -> if n `elem` acc then acc else n : acc) [] names)

        -- A client, human or agent, reads these names with only the tool
        -- description to go on. An exhaustive match forces a new rung to have a
        -- sentence; nothing forces it to be documented, so this does.
        it "documents every rung name in the tool description" $ do
            let told = R.description R.ExplainCF
                undocumented = [n | n <- map rungName [minBound .. maxBound], not (n `T.isInfixOf` told)]
            undocumented `shouldBe` []

        it "documents every outcome in the tool description" $ do
            let told = R.description R.ExplainCF
                outcomes =
                    map
                        outcomeName
                        [ Characterized sampleMatch UnitsIdentical
                        , ConversionRefused sampleMatch (NoCanonicalBase "kg")
                        , Uncharacterized
                        ]
                undocumented = [o | o <- outcomes, not (o `T.isInfixOf` told)]
            undocumented `shouldBe` []

        -- Bridges, refusals and vetoes reach clients the same way the rungs
        -- do, so they earn the same guarantee. The lists are spelled out
        -- because these constructors carry fields – a new one still cannot
        -- ship unnamed ('bridgeName' and friends match exhaustively), only
        -- undocumented, which is exactly what this pins.
        it "documents every bridge, refusal and veto name in the tool description" $ do
            let told = R.description R.ExplainCF
                bridges =
                    map
                        bridgeName
                        [ UnitsIdentical
                        , UnitUnknown "kg"
                        , UnitConverted "kg" "g"
                        , NormalizedToBase "kg"
                        , EnergyBridged (EnergyDensity 18.0 "MJ" "kg") DensityForward
                        ]
                refusals =
                    map
                        refusalName
                        [ DimensionalMismatch "kg" "m3"
                        , NoCanonicalBase "kg"
                        , EnergyBridgeRefused (EnergyDensity 18.0 "MJ" "kg")
                        ]
                undocumented = [n | n <- bridges ++ refusals, not (n `T.isInfixOf` told)]
            undocumented `shouldBe` []

    describe "explainFlowCF (replaying the cascade)" $ do
        it "reports the rung that answered and stops there" $ do
            let flow = flowIn 1 "Methane, fossil" Air Nothing
                tables = tablesFor M.empty [(cfLine "Methane, fossil" "" "kg" 29.8, Just (Resolution flow ByUUID))] [flow]
                explained = explainOf defaultUnitConfig tables flow
            case ceResolution explained of
                Characterized m _ -> cmRung m `shouldBe` RungUuid
                other -> expectationFailure ("expected a characterized flow, got " <> show other)
            -- The UUID rung answers first, so nothing below it was tried.
            resultsFor explained `shouldBe` [(RungUuid, StepHit)]

        it "walks past the rungs that missed before the one that answered" $ do
            -- A name-matched factor with no subcompartment lands in the
            -- compartment-level table, so the trail must show the rungs above
            -- it being tried and missing.
            let flow = flowIn 11 "Methane, fossil" Air Nothing
                tables = tablesFor M.empty [(cfLine "Methane, fossil" "" "kg" 29.8, Just (Resolution flow ByName))] [flow]
                explained = explainOf defaultUnitConfig tables flow
                results = resultsFor explained
            case ceResolution explained of
                Characterized m _ -> cmRung m `shouldBe` RungMediumDefault
                other -> expectationFailure ("expected a characterized flow, got " <> show other)
            lookup RungUuid results `shouldBe` Just StepMiss
            lookup RungExactName results `shouldBe` Just StepMiss
            lookup RungMediumDefault results `shouldBe` Just StepHit
            -- Nothing below the rung that answered was tried.
            lookup RungCasBridge results `shouldBe` Nothing

        it "names the subcompartment an if_absent row sent the flow to" $ do
            -- The method writes forestry nowhere, so the row holds: the flow
            -- at forestry reads the non-agricultural line, and says which.
            let forest = flowIn 4 "Zinc" Soil (Just "forestry")
                soilLine sub v = (cfLine "Zinc" "" "kg" v){mcfCompartment = Just (Compartment "soil" sub "")}
                lines' = [soilLine "non-agricultural" 3.0]
                cmap = mempty{cmRedirects = M.singleton (Soil, Subcompartment "forestry") (IfAbsent (Subcompartment "non-agricultural"))}
                tables =
                    fillBroadcastVector defaultUnitConfig unitDB (flowDBOf [forest]) $
                        buildMethodTables (Placing cmap (methodVocabulary cmap lines')) defaultUnitConfig M.empty [(l, Just (Resolution forest ByName)) | l <- lines']
                explained = explainOf defaultUnitConfig tables forest
            case ceResolution explained of
                Characterized m _ -> do
                    cmRung m `shouldBe` RungIfAbsent
                    cfValue (cmCF m) `shouldBe` 3.0
                other -> expectationFailure ("expected the non-agricultural factor, got " <> show other)
            lookup RungExactName (resultsFor explained) `shouldBe` Just StepMiss
            renderResolution (ceResolution explained) `shouldSatisfy` any ("\"non-agricultural\"" `T.isInfixOf`)

        it "lets the substance's line for the whole medium answer before an if_absent row" $ do
            -- The SimaPro export of a method leaves forestry unwritten too, but
            -- writes "(unspecified)", which covers it: the method's own word
            -- comes before a correspondence written outside it.
            let forest = flowIn 5 "Zinc" Soil (Just "forestry")
                soilLine sub v = (cfLine "Zinc" "" "kg" v){mcfCompartment = Just (Compartment "soil" sub "")}
                lines' = [soilLine "non-agricultural" 3.0, soilLine "" 1.0]
                cmap = mempty{cmRedirects = M.singleton (Soil, Subcompartment "forestry") (IfAbsent (Subcompartment "non-agricultural"))}
                tables =
                    fillBroadcastVector defaultUnitConfig unitDB (flowDBOf [forest]) $
                        buildMethodTables (Placing cmap (methodVocabulary cmap lines')) defaultUnitConfig M.empty [(l, Just (Resolution forest ByName)) | l <- lines']
            case ceResolution (explainOf defaultUnitConfig tables forest) of
                Characterized m _ -> cmRung m `shouldBe` RungMediumDefault
                other -> expectationFailure ("expected the line for the whole medium, got " <> show other)

        it "reads the line written for the whole medium at the sea, like at any subcompartment it has no line for" $ do
            let ocean = flowIn 12 "Water" Water (Just "ocean")
                fresh = flowIn 13 "Water" Water Nothing
                tables = tablesFor M.empty [(waterLine "Water" "" 1.0, Just (Resolution fresh ByName))] [ocean, fresh]
                explained = explainOf defaultUnitConfig tables ocean
            case ceResolution explained of
                Characterized m _ -> cmRung m `shouldBe` RungMediumDefault
                other -> expectationFailure ("expected the freshwater factor to apply, got " <> show other)

        describe "a resource with no line at its own subcompartment" $ do
            -- An ILCD or JSON-LD method writes "unspecified" as one
            -- subcompartment; a resource filed "in water" or "land" reads its
            -- name's line there, and says where it read it.
            let resourceLine name sub v = (cfLine name sub "kg" v){mcfCompartment = Just (Compartment "natural resource" sub "")}
                inWater = flowIn 30 "Water, unspecified natural origin" VT.NaturalResource (Just "in water")
                resolutionOf flow lines' = ceResolution (explainOf defaultUnitConfig (tablesFor M.empty [(l, Just (Resolution flow ByName)) | l <- lines'] [flow]) flow)

            it "reads the line its name has at unspecified" $ do
                let explained = explainOf defaultUnitConfig (tablesFor M.empty [(resourceLine "Water, unspecified natural origin" "unspecified" 99, Just (Resolution inWater ByName))] [inWater]) inWater
                case ceResolution explained of
                    Characterized m _ -> do
                        cmRung m `shouldBe` RungResourceUnspecified
                        cfValue (cmCF m) `shouldBe` 99
                    other -> expectationFailure ("expected the unspecified line, got " <> show other)
                renderResolution (ceResolution explained) `shouldSatisfy` any ("\"unspecified\"" `T.isInfixOf`)

            it "reads its own line first, a zero included" $
                case resolutionOf inWater [resourceLine "Water, unspecified natural origin" "in water" 0, resourceLine "Water, unspecified natural origin" "unspecified" 99] of
                    Characterized m _ -> do
                        cmRung m `shouldBe` RungExactName
                        cfValue (cmCF m) `shouldBe` 0
                    other -> expectationFailure ("expected its own zero, got " <> show other)

            it "reads the line for the whole medium before the one at unspecified" $
                case resolutionOf inWater [resourceLine "Water, unspecified natural origin" "" 1, resourceLine "Water, unspecified natural origin" "unspecified" 99] of
                    Characterized m _ -> cmRung m `shouldBe` RungMediumDefault
                    other -> expectationFailure ("expected the line for the whole medium, got " <> show other)

            it "leaves an emission without the line at unspecified" $ do
                let urban = flowIn 31 "Zinc" Air (Just "urban air close to ground")
                resolutionOf urban [cfLine "Zinc" "unspecified" "kg" 5] `shouldBe` Uncharacterized

            it "lends no base substance's line at unspecified to a region-suffixed name" $ do
                -- Two guesses stacked: the base name and the place.
                let river = flowIn 32 "Water, river, CH" VT.NaturalResource (Just "in water")
                    base = flowIn 33 "Water, river" VT.NaturalResource (Just "unspecified")
                    tables = tablesFor M.empty [(resourceLine "Water, river" "unspecified" 99, Just (Resolution base ByName))] [river, base]
                ceResolution (explainOf defaultUnitConfig tables river) `shouldBe` Uncharacterized

            it "lends no CAS line at unspecified to another name" $ do
                let cas = Just "7553-56-2"
                    asked = (flowIn 34 "Iodine" VT.NaturalResource (Just "in water")){bfCAS = foldMap readCas cas}
                    named = (flowIn 35 "Iodine, in brine" VT.NaturalResource (Just "unspecified")){bfCAS = foldMap readCas cas}
                    line = (resourceLine "Iodine, in brine" "unspecified" 3){mcfCAS = foldMap readCas cas}
                    tables = tablesFor M.empty [(line, Just (Resolution named ByCAS))] [asked, named]
                ceResolution (explainOf defaultUnitConfig tables asked) `shouldBe` Uncharacterized

        it "marks a rung the flow cannot use as not applicable" $ do
            -- No CAS on the flow, so the CAS bridge is not a miss: it never ran.
            let flow = flowIn 4 "Nitrous oxide" Air Nothing
                tables = tablesFor M.empty [(cfLine "Something else" "" "kg" 1.0, Nothing)] [flow]
                explained = explainOf defaultUnitConfig tables flow
            lookup RungCasBridge (resultsFor explained) `shouldBe` Just StepNotApplicable

        it "refuses to guess between disagreeing energy-family factors" $ do
            -- Two coal factors that disagree: the family factor is ambiguous,
            -- and the trail says so rather than reporting an ordinary miss.
            let coal = flowIn 5 "Coal, 18 MJ per kg" NaturalResource Nothing
                hard = flowIn 6 "Coal, hard" NaturalResource Nothing
                brown = flowIn 7 "Coal, brown" NaturalResource Nothing
                densities =
                    M.fromList
                        [ (normalizeName "Coal, hard", EnergyDensity 18.0 "MJ" "kg")
                        , (normalizeName "Coal, brown", EnergyDensity 9.0 "MJ" "kg")
                        ]
                tables =
                    tablesFor
                        densities
                        [ (resourceLine "Coal, hard" "MJ" 1.0, Just (Resolution hard ByName))
                        , (resourceLine "Coal, brown" "MJ" 2.0, Just (Resolution brown ByName))
                        ]
                        [coal, hard, brown]
                explained = explainOf defaultUnitConfig tables coal
            lookup RungEnergyResource (resultsFor explained) `shouldBe` Just StepAmbiguous
            ceResolution explained `shouldBe` Uncharacterized

        it "explains a factor borrowed through the flow's energy content" $ do
            let coal = flowIn 8 "Coal, 18 MJ per kg" NaturalResource Nothing
                hard = flowIn 9 "Coal, hard" NaturalResource Nothing
                densities = M.singleton (normalizeName "Coal, 18 MJ per kg") (EnergyDensity 18.0 "MJ" "kg")
                tables =
                    tablesFor
                        (M.insert (normalizeName "Coal, hard") (EnergyDensity 18.0 "MJ" "kg") densities)
                        [(resourceLine "Coal, hard" "MJ" 0.5, Just (Resolution hard ByName))]
                        [coal, hard]
                explained = explainOf massEnergyConfig tables coal
            case ceResolution explained of
                Characterized m (EnergyBridged density DensityForward) -> do
                    cmRung m `shouldBe` RungEnergyResource
                    edValue density `shouldBe` 18.0
                other -> expectationFailure ("expected an energy-bridged factor, got " <> show other)

        it "reports a factor whose unit the flow cannot reach as refused, not missing" $ do
            -- A per-m3 factor against a kg flow with no density to bridge them:
            -- the flow looks characterized and scores nothing, and the
            -- explanation is what says so.
            let flow = flowIn 10 "Water" NaturalResource Nothing
                tables = tablesFor M.empty [(resourceLine "Water" "m3" 42.95, Just (Resolution flow ByName))] [flow]
                explained = explainOf volumeMassConfig tables flow
            case ceResolution explained of
                ConversionRefused _ (DimensionalMismatch "kg" "m3") -> pure ()
                other -> expectationFailure ("expected a refused conversion, got " <> show other)

    describe "factors a category writes by place" $ do
        -- A score reads them where the flow occurs, so no sentence about the
        -- flow alone may say it adds nothing, or that one factor is the answer.
        let water = (flowIn 40 "Water" Air Nothing){bfCAS = readCas "7732-18-5"}
            at place unit v = (cfLine "Water" "" unit v){mcfConsumerLocation = Just place, mcfCAS = readCas "7732-18-5"}
            byPlace = "The impact category writes this flow's factors by place, so what it adds to the score depends on where it occurs."
            insteadThere = "Where the impact category writes a factor for the place the flow occurs at, that factor applies instead."
            namedFR = M.singleton (bfId water, Location "FR") (CF 10 (CFUnit "kg"))
            refusedThere = "The factor is written per m3, which does not measure the same thing as this flow's kg. The engine refuses to convert between them, so the flow adds nothing to the score where that factor applies."
            answerFor cfg tables flow = let e = explainOf cfg tables flow in (reachesFlow e, renderExplanation e)

        it "says the score depends on the place, never that the flow adds nothing" $ do
            let tables = tablesFor M.empty [(at "FR" "kg" 10, Just (Resolution water ByName)), (at "DE" "kg" 5, Just (Resolution water ByName))] [water]
            answerFor defaultUnitConfig tables water `shouldBe` (True, [byPlace])

        it "says so of a flow its CAS number leads to such a line" $ do
            let vapour = (flowIn 41 "Water vapour" Air Nothing){bfCAS = readCas "7732-18-5"}
                tables = tablesFor M.empty [(at "FR" "kg" 10, Just (Resolution water ByCAS))] [water, vapour]
            answerFor defaultUnitConfig tables vapour `shouldBe` (True, [byPlace])
            flowMatchKind tables vapour `shouldBe` Just regionalName

        it "says that such a line was written for another substance of the same number" $ do
            let numbered n name = (flowIn n name Air Nothing){bfCAS = readCas "74-82-8"}
                fossil = numbered 42 "Methane, fossil"
                peat = numbered 43 "Peat gas"
                line = (cfLine "Methane, land transformation" "" "kg" 29.8){mcfConsumerLocation = Just "CH", mcfCAS = readCas "74-82-8"}
                registry = buildFromPairs [("Methane, fossil", "Fossil methane"), ("Methane, land transformation", "Methane, from soil")]
                tables = (tablesFor M.empty [(line, Just (Resolution peat ByCAS))] [fossil, peat]){mtSynonyms = registry}
            answerFor defaultUnitConfig tables peat `shouldBe` (True, [byPlace])
            answerFor defaultUnitConfig tables fossil
                `shouldBe` ( False
                           ,
                               [ "No factor in this impact category reaches this flow, so it adds nothing to the score."
                               , "The impact category has a factor for this flow's CAS number, but for another substance that bears it, so it is not lent to this flow."
                               ]
                           )

        it "says so of a flow only a line stating its place gives a factor to" $ do
            -- A process in FR whose line states nothing reads no such factor, so
            -- "where it occurs" would promise it one.
            let tables = (tablesFor M.empty [] [water]){mtStatedPlaceCF = namedFR}
            answerFor defaultUnitConfig tables water
                `shouldBe` (True, ["The impact category writes factors for this flow that apply only when a process states the place on its line for it, so what it adds to the score depends on the place stated."])

        it "gives such a factor to a line stating its place only, the general one to any other" $ do
            let tables = (tablesFor M.empty [(cfLine "Water" "" "kg" 42.95, Just (Resolution water ByUUID))] [water]){mtStatedPlaceCF = namedFR}
            answerFor defaultUnitConfig tables water
                `shouldBe` ( True
                           ,
                               [ "The impact category declares a factor for this exact flow."
                               , "The factor applied is 42.95 per kg."
                               , "When a process states a place on its line for this flow, and the impact category writes a factor for that place, that factor applies instead."
                               ]
                           )

        it "adds it to the factor that applies everywhere else" $ do
            let tables = tablesFor M.empty [(cfLine "Water" "" "kg" 42.95, Just (Resolution water ByUUID)), (at "FR" "kg" 10, Just (Resolution water ByName))] [water]
            answerFor defaultUnitConfig tables water
                `shouldBe` (True, ["The impact category declares a factor for this exact flow.", "The factor applied is 42.95 per kg.", insteadThere])

        it "says why none of them counts when the flow's unit converts to none" $ do
            let tables = tablesFor M.empty [(at "FR" "m3" 10, Just (Resolution water ByName)), (at "DE" "m3" 5, Just (Resolution water ByName))] [water]
            answerFor volumeMassConfig tables water
                `shouldBe` ( True
                           ,
                               [ "The impact category writes this flow's factors by place."
                               , "The factor is written per m3, which does not measure the same thing as this flow's kg. The engine refuses to convert between them, so the flow adds nothing to the score."
                               ]
                           )

        it "says once that no factor counts when the one for everywhere else is refused too" $ do
            let tables = tablesFor M.empty [(cfLine "Water" "" "m3" 42.95, Just (Resolution water ByUUID)), (at "FR" "m3" 10, Just (Resolution water ByName))] [water]
            answerFor volumeMassConfig tables water
                `shouldBe` ( True
                           ,
                               [ "The impact category declares a factor for this exact flow."
                               , "The factor is written per m3, which does not measure the same thing as this flow's kg. The engine refuses to convert between them, so the flow adds nothing to the score."
                               ]
                           )

        it "keeps the general factor when only a place's own is refused" $ do
            let tables = tablesFor M.empty [(cfLine "Water" "" "kg" 42.95, Just (Resolution water ByUUID)), (at "FR" "m3" 10, Just (Resolution water ByName))] [water]
            answerFor volumeMassConfig tables water
                `shouldBe` (True, ["The impact category declares a factor for this exact flow.", "The factor applied is 42.95 per kg.", insteadThere, refusedThere])

        it "never says the flow adds nothing when only the general factor is refused" $ do
            let tables = tablesFor M.empty [(cfLine "Water" "" "m3" 42.95, Just (Resolution water ByUUID)), (at "FR" "kg" 10, Just (Resolution water ByName))] [water]
            answerFor volumeMassConfig tables water
                `shouldBe` (True, ["The impact category declares a factor for this exact flow.", refusedThere, insteadThere])

        it "ignores them in a category scored without its places" $ do
            -- What the build does for a category listed in global-methods.
            let tables = (tablesFor M.empty [(at "FR" "kg" 10, Just (Resolution water ByCAS))] [water]){mtRegionalizedCF = M.empty}
            answerFor defaultUnitConfig tables water
                `shouldBe` (False, ["No factor in this impact category reaches this flow, so it adds nothing to the score."])

    describe "flowMatchKind (the recorded answer agrees with the replay)" $ do
        -- 'mtResolution' is recorded when the broadcast vector is filled;
        -- 'explainFlowCF' replays the cascade on demand. Two paths to one
        -- answer: pin them together, or a recording bug would annotate a
        -- whole contributions table with a rung the full explanation then
        -- contradicts.
        let replayedKind cfg tables f = case ceResolution (explainOf cfg tables f) of
                Characterized m _ -> Just (rungName (cmRung m))
                ConversionRefused m _ -> Just (rungName (cmRung m))
                Uncharacterized -> Nothing
            agreesFor cfg densities mappings flows =
                let tables =
                        fillBroadcastVector cfg unitDB (flowDBOf flows) $
                            buildMethodTables mempty defaultUnitConfig densities mappings
                 in for_ flows $ \f ->
                        (bfName f, flowMatchKind tables f)
                            `shouldBe` (bfName f, replayedKind cfg tables f)

        it "agrees for a direct hit" $ do
            let flow = flowIn 20 "Methane, fossil" Air Nothing
            agreesFor defaultUnitConfig M.empty [(cfLine "Methane, fossil" "" "kg" 29.8, Just (Resolution flow ByUUID))] [flow]

        it "agrees under the sea-water veto, factor served and factor withheld" $ do
            let ocean = flowIn 21 "Water" Water (Just "ocean")
                fresh = flowIn 22 "Water" Water Nothing
            agreesFor
                defaultUnitConfig
                M.empty
                [ (waterLine "Water" "" 1.0, Just (Resolution fresh ByName))
                , (waterLine "Sea water" "ocean" 0.0, Nothing)
                ]
                [ocean, fresh]

        it "agrees when the energy family refuses to guess" $ do
            let coal = flowIn 23 "Coal, 18 MJ per kg" NaturalResource Nothing
                hard = flowIn 24 "Coal, hard" NaturalResource Nothing
                brown = flowIn 25 "Coal, brown" NaturalResource Nothing
                densities =
                    M.fromList
                        [ (normalizeName "Coal, hard", EnergyDensity 18.0 "MJ" "kg")
                        , (normalizeName "Coal, brown", EnergyDensity 9.0 "MJ" "kg")
                        ]
            agreesFor
                defaultUnitConfig
                densities
                [ (resourceLine "Coal, hard" "MJ" 1.0, Just (Resolution hard ByName))
                , (resourceLine "Coal, brown" "MJ" 2.0, Just (Resolution brown ByName))
                ]
                [coal, hard, brown]

        it "agrees for a factor found but refused on units" $ do
            -- The refused flow must still annotate: it scores 0, but its
            -- match kind is the rung that found the factor, not "none".
            let flow = flowIn 26 "Water" NaturalResource Nothing
            agreesFor volumeMassConfig M.empty [(resourceLine "Water" "m3" 42.95, Just (Resolution flow ByName))] [flow]
  where
    -- kg and m3 known but dimensionally apart, so the pair is a mismatch.
    volumeMassConfig =
        mkUnitConfig
            defaultDimensionOrder
            (M.fromList [("kg", unitDef "mass" 1.0), ("m3", unitDef "volume" 1.0)])
