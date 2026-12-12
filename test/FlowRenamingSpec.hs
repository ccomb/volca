{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Which target flow a source elementary flow is the same as, or why there is
none: identity proved by identifier, name, CAS number or a pair of the synonym
table, at the same place, and only when exactly one target qualifies.
-}
module FlowRenamingSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.List (isInfixOf, isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..), readCas)
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import Test.Hspec

import BioRows (bioRowAt, namePlaces)
import BrightwayExcel.Parser (Workbook (..), parseBrightwayExcel)
import qualified BrightwayExcel.Writer as BE
import Database.FlowRenaming
import Database.FlowTarget (FactorKey (..), FlowTarget (..), Subcompartments (..), flowTargetFromSimaPro)
import EcoSpold.Parser1 (generateUnitUUID)
import qualified EcoSpold.Writer1 as ES1
import Method.Types (CompartmentMap (..), EnergyDensityMap, Redirect (..), Subcompartment (..), buildCompartmentMapFromCSV, buildEnergyDensityMapFromCSV)
import SimaPro.Substances (SimaProSubstance (..), SubstanceList (..), UnreadSection (..))
import qualified SimaPro.Writer as SP
import SynonymDB (SynonymDB, buildFromCSV)
import TestHelpers (mkActivity, mkTechFlow, reference)
import qualified TestHelpers
import Types
import UnitConversion (UnitConfig, defaultUnitConfig)
import qualified UnitConversion

-- | A flow with a numbered identifier, at a medium and subcompartment, in kg.
flow :: Int -> Text -> Medium -> Maybe Text -> Maybe Text -> BiosphereFlow
flow n name medium sub cas =
    BiosphereFlow
        { bfId = UUID.fromWords 0 0 0 (fromIntegral n)
        , bfName = name
        , bfUnitId = generateUnitUUID "kg"
        , bfSynonyms = M.empty
        , bfCAS = foldMap readCas cas
        , bfSubstanceId = Nothing
        , bfCompartment = Just (Compartment medium sub)
        }

target :: [BiosphereFlow] -> FlowTarget
target = targetNamed "list"

-- | A target list of the flows given, under the name the report gives it.
targetNamed :: Text -> [BiosphereFlow] -> FlowTarget
targetNamed name fs = FlowTarget{ftName = name, ftFlows = fs, ftUnits = M.fromList [(unitId u, u) | u <- map unitNamed ["kg", "Bq", "m3"]], ftLeftOut = [], ftSubcompartments = AtTheirPlace, ftFactors = M.empty}

unitNamed :: Text -> Unit
unitNamed name = Unit (generateUnitUUID name) name name ""

compartments :: CompartmentMap
compartments =
    either error id . buildCompartmentMapFromCSV . BL8.pack . unlines $
        [ "source_medium,source_sub,source_qualifier,target_medium,target_sub,target_qualifier,kind"
        , "water,river,,water,surface water,"
        , "water,lake,,water,surface water,,within"
        , "water,groundwater,,water,surface water,,if_absent"
        ]

synonyms :: [String] -> SynonymDB
synonyms rows = either error id (buildFromCSV (BL8.pack (unlines ("name1,name2,direction,cas,note" : rows))))

decide :: [String] -> [BiosphereFlow] -> BiosphereFlow -> Match
decide rows targets = decideRename (renameContext (RenamingTables defaultUnitConfig mempty compartments (synonyms rows)) (target targets))

-- | What a match says, in a form a test can compare.
data Seen = SeenMatched Text (NonEmpty Rule) Place | SeenSeveral [Text] | SeenNone | SeenUnknownUnit
    deriving (Eq, Show)

seen :: Match -> Seen
seen = \case
    Matched t rules place _ -> SeenMatched (bfName t) rules place
    Unmatched (Several a b more) -> SeenSeveral (map bfName (a : b : more))
    Unmatched NoCandidate -> SeenNone
    Unmatched TargetUnitUnknown -> SeenUnknownUnit
    Unmatched (UnknownConversion _ _) -> error "decideRename converts no unit"
    Unmatched (TargetIdHeld _) -> error "decideRename sees no database"
    Unmatched (NoSimaProSpelling _) -> error "no SimaPro target here"
    Unmatched (PlaceNotWritten _) -> error "decideRename writes no format"
    Unmatched (LinePlaceApart _ _) -> error "decideRename sees no line"

air :: Maybe Text
air = Just "urban air close to ground"

co2 :: Maybe Text
co2 = Just "124-38-9"

spec :: Spec
spec = do
    describe "decideRename" decideSpec
    describe "decideRename, with a target holding a method's factors" factorSpec
    describe "renameElementaryFlows" renameSpec
    describe "a SimaPro substance list as target" simaProSpec
    describe "several targets, in order" orderedSpec
    describe "a name that ends in a place" namePlaceSpec
    describe "renamingReportCSV" $ do
        it "writes the header the report promises" $
            takeWhile (/= '\r') (BL8.unpack (renamingReportCSV []))
                `shouldBe` "source_name,source_compartment,source_subcompartment,source_unit,target_name,target_compartment,target_subcompartment,target_unit,target_id,target_list,unit_factors,rules,place,kept_because,passed_over,candidates,name_place"
        it "writes what each flow became, or why it kept its name" $ do
            let radon = inUnit "kBq" (flow 13 "Radon-222" Air air Nothing)
                radonT = inUnit "Bq" (flow 23 "Radon-222" Water (Just "surface water") Nothing)
                zinc = flow 14 "Zinc" Air air Nothing
                rows =
                    [ ReportRow radon "kBq" (Renamed radonT "Bq" (M.fromList [("kBq", 1000), ("Bq", 1)]) (SameName :| [SynonymPair]) Respelt Alone "list" Nothing) [Passed "method" NoCandidate]
                    , ReportRow zinc "kg" (Kept (Several (flow 1 "Zinc" Air air Nothing) (flow 2 "Zinc II" Air Nothing Nothing) [])) []
                    , ReportRow zinc "kg" (Kept (UnknownConversion "m3" "kg")) []
                    ]
            drop 1 (lines (filter (/= '\r') (BL8.unpack (renamingReportCSV rows))))
                `shouldBe` [ "Radon-222,air,urban air close to ground,kBq,Radon-222,water,surface water,Bq,00000000-0000-0000-0000-000000000017,list,Bq=1;kBq=1000,name;synonym table,respelt,,method: no candidate,,"
                           , "Zinc,air,urban air close to ground,kg,,,,,,,,,,several candidates,,\"Zinc (air, urban air close to ground);Zinc II (air)\","
                           , "Zinc,air,urban air close to ground,kg,,,,kg,,,m3=,,,unknown unit conversion,,,"
                           ]
        it "says a target was told from the others by its factors, and names the others" $ do
            let tin = flow 15 "Tin" Air air Nothing
                twin = flow 2 "Tin" Air air (Just "007440-31-5")
                rows =
                    [ ReportRow tin "kg" (Renamed (flow 1 "Tin" Air air Nothing) "kg" (M.fromList [("kg", 1)]) (SameName :| []) SamePlace (SameFactors (twin :| [])) "list" Nothing) []
                    , ReportRow tin "kg" (Renamed (flow 1 "Tin" Air air Nothing) "kg" (M.fromList [("kg", 1)]) (SameName :| []) SamePlace (Characterised (twin :| [])) "list" Nothing) []
                    ]
            drop 1 (lines (filter (/= '\r') (BL8.unpack (renamingReportCSV rows))))
                `shouldBe` [ "Tin,air,urban air close to ground,kg,Tin,air,urban air close to ground,kg,00000000-0000-0000-0000-000000000001,list,kg=1,name;same factors,same,,,\"Tin (air, urban air close to ground)\","
                           , "Tin,air,urban air close to ground,kg,Tin,air,urban air close to ground,kg,00000000-0000-0000-0000-000000000001,list,kg=1,name;characterised,same,,,\"Tin (air, urban air close to ground)\","
                           ]

decideSpec :: Spec
decideSpec = do
    it "renames to the one target of the same name" $
        seen (decide [] [flow 1 "Lead" Air air Nothing] (flow 9 "Lead" Air air Nothing))
            `shouldBe` SeenMatched "Lead" (SameName :| []) SamePlace
    it "names every rule that reached the target" $
        seen (decide [] [flow 1 "Lead" Air air Nothing] (flow 1 "Lead" Air air Nothing))
            `shouldBe` SeenMatched "Lead" (SameId :| [SameName]) SamePlace
    it "counts a target reached by name and by CAS once" $
        seen (decide [] [flow 1 "Lead" Air air (Just "007439-92-1")] (flow 9 "Lead" Air air (Just "7439-92-1")))
            `shouldBe` SeenMatched "Lead" (SameName :| [SameCAS]) SamePlace
    it "renames through a pair of the synonym table" $
        seen (decide ["Mercury,Mercury II"] [flow 1 "Mercury II" Air air Nothing] (flow 9 "Mercury" Air air Nothing))
            `shouldBe` SeenMatched "Mercury II" (SynonymPair :| []) SamePlace
    it "does not follow a chain of pairs" $
        seen (decide ["Acrylic acid,Acrylate", "Acrylate,\"Acrylate, ion\""] [flow 1 "Acrylate, ion" Water Nothing Nothing] (flow 9 "Acrylic acid" Water Nothing Nothing))
            `shouldBe` SeenNone
    it "takes, among several targets at its place, the one bearing its own name" $
        seen
            ( decide
                []
                [flow 1 "Carbon dioxide" Air air co2, flow 2 "Carbon dioxide, fossil" Air air co2, flow 3 "Carbon dioxide, peat oxidation" Air air co2]
                (flow 9 "Carbon dioxide, fossil" Air air co2)
            )
            `shouldBe` SeenMatched "Carbon dioxide, fossil" (SameName :| [SameCAS]) SamePlace
    it "keeps the source name when two targets qualify and none bears its name, naming both" $
        seen (decide ["Zinc,Zinc II", "Zinc,\"Zinc, ion\""] [flow 1 "Zinc II" Air air Nothing, flow 2 "Zinc, ion" Air air Nothing] (flow 9 "Zinc" Air air Nothing))
            `shouldBe` SeenSeveral ["Zinc II", "Zinc, ion"]
    it "keeps the source name when two targets at its place bear its name" $
        seen (decide [] [flow 1 "Lead" Air air Nothing, flow 2 "Lead" Air air Nothing] (flow 9 "Lead" Air air Nothing))
            `shouldBe` SeenSeveral ["Lead", "Lead"]
    it "takes, among targets of one name at its place, the one that spells the place as it does" $
        seen (decide [] [flow 1 "Butanol" Water (Just "surface water") Nothing, flow 2 "Butanol" Water (Just "river") Nothing] (flow 9 "Butanol" Water (Just "river") Nothing))
            `shouldBe` SeenMatched "Butanol" (SameName :| []) SamePlace
    it "keeps the source name when two targets spell its place as it does" $
        seen (decide [] [flow 1 "Lead" Water (Just "river") Nothing, flow 2 "Lead" Water (Just "river") Nothing, flow 3 "Lead" Water (Just "surface water") Nothing] (flow 9 "Lead" Water (Just "river") Nothing))
            `shouldBe` SeenSeveral ["Lead", "Lead", "Lead"]
    it "lets no name settle a tie in a wider place" $
        seen (decide ["Lead,Lead II"] [flow 1 "Lead" Water (Just "surface water") Nothing, flow 2 "Lead II" Water (Just "surface water") Nothing] (flow 9 "Lead" Water (Just "lake") Nothing))
            `shouldBe` SeenSeveral ["Lead", "Lead II"]
    it "does not reach, by CAS, a target the synonym table files as another substance" $
        seen
            ( decide
                ["\"Methane, fossil\",\"Methane, from fossil\"", "\"Methane, non-fossil\",\"Methane, biogenic\""]
                [flow 1 "Methane, fossil" Air air (Just "74-82-8"), flow 2 "Methane, non-fossil" Air air (Just "74-82-8")]
                (flow 9 "Methane, fossil" Air air (Just "74-82-8"))
            )
            `shouldBe` SeenMatched "Methane, fossil" (SameName :| [SameCAS]) SamePlace
    it "renames into the same place spelt another way" $
        seen (decide [] [flow 1 "Lead" Water (Just "surface water") Nothing] (flow 9 "Lead" Water (Just "river") Nothing))
            `shouldBe` SeenMatched "Lead" (SameName :| []) Respelt
    it "widens to the place that contains the source's, when the target has none of the source's place" $
        seen (decide [] [flow 1 "Lead" Water (Just "surface water") Nothing] (flow 9 "Lead" Water (Just "lake") Nothing))
            `shouldBe` SeenMatched "Lead" (SameName :| []) Widened
    it "does not widen when the target writes the source's place for any flow" $
        seen (decide [] [flow 1 "Lead" Water (Just "surface water") Nothing, flow 2 "Zinc" Water (Just "lake") Nothing] (flow 9 "Lead" Water (Just "lake") Nothing))
            `shouldBe` SeenNone
    it "never borrows a place through an if_absent row" $
        seen (decide [] [flow 1 "Lead" Water (Just "surface water") Nothing] (flow 9 "Lead" Water (Just "groundwater") Nothing))
            `shouldBe` SeenNone
    it "never renames into another medium" $
        seen (decide [] [flow 1 "Water" Air air Nothing] (flow 9 "Water" Water Nothing Nothing))
            `shouldBe` SeenNone
    it "widens nothing where a table read first makes the place an if_absent row" $ do
        let theirs = either error id (buildCompartmentMapFromCSV (BL8.pack "a,b,c,d,e,f,kind\nwater,lake,,water,fresh water,,if_absent\n"))
            ctx = renameContext (RenamingTables defaultUnitConfig mempty (theirs <> compartments) (synonyms [])) (target [flow 1 "Lead" Water (Just "surface water") Nothing])
        seen (decideRename ctx (flow 9 "Lead" Water (Just "lake") Nothing)) `shouldBe` SeenNone
    it "never renames a flow that states no compartment" $
        seen (decide [] [flow 1 "Lead" Air air Nothing] ((flow 9 "Lead" Air air Nothing){bfCompartment = Nothing}))
            `shouldBe` SeenNone
    it "follows a resource-only pair for a resource, never for an emission" $ do
        let pair = ["Water,\"Water, well\",input"]
        seen (decide pair [flow 1 "Water, well" Water Nothing Nothing] (flow 9 "Water" Water Nothing Nothing))
            `shouldBe` SeenNone
        seen (decide pair [flow 1 "Water, well" NaturalResource Nothing Nothing] (flow 9 "Water" NaturalResource Nothing Nothing))
            `shouldBe` SeenMatched "Water, well" (SynonymPair :| []) SamePlace
    describe "a within row of the compartment table" $ do
        it "lends a factor as an if_absent row does, and widens a place" $
            fmap (M.elems . cmRedirects) (buildCompartmentMapFromCSV (BL8.pack "a,b,c,d,e,f,kind\nwater,lake,,water,surface water,,within\n"))
                `shouldBe` Right [Within (Subcompartment "surface water")]
        it "is not an if_absent row's twin: an if_absent row widens nothing" $
            fmap (M.elems . cmRedirects) (buildCompartmentMapFromCSV (BL8.pack "a,b,c,d,e,f,kind\nwater,groundwater,,water,surface water,,if_absent\n"))
                `shouldBe` Right [IfAbsent (Subcompartment "surface water")]

-- ---------------------------------------------------------------------------
-- A whole database renamed
-- ---------------------------------------------------------------------------

productId :: UUID
productId = UUID.fromWords 7 0 0 0

-- | One activity making a kilogram of a product, with the elementary lines given.
inventory :: [BiosphereFlow] -> [Exchange] -> SimpleDatabase
inventory flows lines' =
    SimpleDatabase
        { sdbActivities = M.singleton (UUID.fromWords 8 0 0 0, productId) (mkActivity "Making" (reference productId : lines'))
        , sdbTechFlows = M.singleton productId (mkTechFlow productId "Product")
        , sdbBioFlows = M.fromList [(bfId f, f) | f <- flows]
        , sdbWasteFlows = M.empty
        , sdbUnits = TestHelpers.units <> M.fromList [(unitId u, u) | u <- map unitNamed ["kg", "g", "m3", "MJ", "kBq", "Bq"]]
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

-- | An emission line of a flow, in a unit, of an amount.
line :: BiosphereFlow -> Text -> Double -> Exchange
line f unit amount =
    BiosphereExchange
        { bioFlowId = bfId f
        , bioAmount = amount
        , bioUnitId = generateUnitUUID unit
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }

inUnit :: Text -> BiosphereFlow -> BiosphereFlow
inUnit unit f = f{bfUnitId = generateUnitUUID unit}

-- | What 'renameInto' gives with no synonym, and the decisions it took.
renamingWith :: [BiosphereFlow] -> SimpleDatabase -> (SimpleDatabase, [ReportRow], Renaming)
renamingWith targets = (\o -> (roWritten o, roReport o, roDecisions o)) . renameElementaryFlows (const True) (renameContext (RenamingTables unitTable densities compartments (synonyms [])) (target targets) :| [])

-- | The database 'renameElementaryFlows' writes, and its report.
renamedAndReported :: NonEmpty RenameContext -> SimpleDatabase -> (SimpleDatabase, [ReportRow])
renamedAndReported contexts = (\o -> (roWritten o, roReport o)) . renameElementaryFlows (const True) contexts

renameInto :: [String] -> [BiosphereFlow] -> SimpleDatabase -> (SimpleDatabase, [ReportRow])
renameInto rows targets = renamedAndReported (renameContext (RenamingTables unitTable densities compartments (synonyms rows)) (target targets) :| [])

densities :: EnergyDensityMap
densities = either error id (buildEnergyDensityMapFromCSV (BL8.pack "flow_name,value,target_unit,native_unit\nWater,0.001,m3,kg\n"))

unitTable :: UnitConfig
unitTable =
    either (error . T.unpack) id . UnitConversion.buildFromCSV . BL8.pack . unlines $
        ["name,dimension,factor", "kg,mass,1.0", "g,mass,0.001", "m3,volume,1.0", "MJ,energy,1.0", "kBq,/time,1.0", "Bq,/time,0.001"]

-- | The elementary lines of the one activity.
elementaryLines :: SimpleDatabase -> [Exchange]
elementaryLines sdb = [ex | act <- M.elems (sdbActivities sdb), ex@BiosphereExchange{} <- exchanges act]

-- | Each elementary line's flow name, amount and unit name.
elementary :: SimpleDatabase -> [(Text, Double, Text)]
elementary sdb =
    [ (maybe "?" bfName (M.lookup (bioFlowId ex) (sdbBioFlows sdb)), bioAmount ex, maybe "?" unitName (M.lookup (bioUnitId ex) (sdbUnits sdb)))
    | ex <- elementaryLines sdb
    ]

-- | What each row decided, by source name.
decisions :: [ReportRow] -> [(Text, Text)]
decisions = map (\r -> (bfName (rrSource r), said (rrDecision r)))
  where
    said = \case
        Renamed{rnTarget = t} -> "renamed " <> bfName t
        Kept NoCandidate -> "no candidate"
        Kept Several{} -> "several"
        Kept (UnknownConversion a b) -> "no conversion " <> a <> " to " <> b
        Kept TargetUnitUnknown -> "target unit unknown"
        Kept (TargetIdHeld t) -> "id held, " <> bfName t
        Kept (NoSimaProSpelling (Subcompartment sub)) -> "no SimaPro subcompartment for " <> sub
        Kept (PlaceNotWritten p) -> "place not written, " <> p
        Kept (LinePlaceApart p others) -> "a line states " <> T.intercalate ";" (NE.toList others) <> ", not " <> p

-- | The places SimaPro spells its own way, and the canonical place each spelling leads to.
simaProCompartments :: CompartmentMap
simaProCompartments =
    either error id . buildCompartmentMapFromCSV . BL8.pack . unlines $
        [ "source_medium,source_sub,source_qualifier,target_medium,target_sub,target_qualifier,kind"
        , "air,high population density,,air,urban air close to ground,"
        , "air,high. pop.,,air,urban air close to ground,"
        , "air,low. pop.,,air,non-urban air or from high stacks,"
        ]

simaProSpelling :: M.Map (Medium, Subcompartment) Text
simaProSpelling =
    M.fromList
        [ ((Air, Subcompartment "urban air close to ground"), "high. pop.")
        , ((Air, Subcompartment "non-urban air or from high stacks"), "low. pop.")
        ]

renameIntoSimaPro :: [SimaProSubstance] -> SimpleDatabase -> (SimpleDatabase, [ReportRow])
renameIntoSimaPro substances =
    renamedAndReported (renameContext (RenamingTables unitTable densities simaProCompartments (synonyms [])) (flowTargetFromSimaPro simaProSpelling "simapro" (SubstanceList substances [])) :| [])

-- | Each flow a line points at, by name and subcompartment.
placesOfLines :: SimpleDatabase -> [(Text, Maybe Text)]
placesOfLines sdb = [(bfName f, compartmentSub =<< bfCompartment f) | ex <- elementaryLines sdb, Just f <- [M.lookup (bioFlowId ex) (sdbBioFlows sdb)]]

simaProSpec :: Spec
simaProSpec = do
    let methane = SimaProSubstance "Methane, fossil" "kg" (readCas "000074-82-8") Air
    it "renames a flow into the substance of its medium, written at its own place in SimaPro's words" $ do
        let source = flow 31 "Methane, fossil" Air (Just "high population density") Nothing
            (sdb, rows) = renameIntoSimaPro [methane] (inventory [source] [line source "kg" 1])
        decisions rows `shouldBe` [("Methane, fossil", "renamed Methane, fossil")]
        placesOfLines sdb `shouldBe` [("Methane, fossil", Just "high. pop.")]

    it "keeps two places of one substance two flows" $ do
        let urban = flow 32 "Methane, fossil" Air (Just "high. pop.") Nothing
            rural = flow 33 "Methane, fossil" Air (Just "low. pop.") Nothing
            (sdb, _) = renameIntoSimaPro [methane] (inventory [urban, rural] [line urban "kg" 1, line rural "kg" 2])
        placesOfLines sdb `shouldBe` [("Methane, fossil", Just "high. pop."), ("Methane, fossil", Just "low. pop.")]
        length (S.fromList (map bioFlowId (elementaryLines sdb))) `shouldBe` 2

    it "keeps the name of a flow at a place SimaPro has no word for" $ do
        let indoor = flow 34 "Methane, fossil" Air (Just "indoor") Nothing
        decisions (snd (renameIntoSimaPro [methane] (inventory [indoor] [line indoor "kg" 1])))
            `shouldBe` [("Methane, fossil", "no SimaPro subcompartment for indoor")]

    it "keeps the name of a flow two substances of its medium qualify for" $ do
        let lead = flow 35 "Plumbum" Air (Just "high. pop.") (Just "7439-92-1")
            twoLeads = [SimaProSubstance "Lead" "kg" (readCas "007439-92-1") Air, SimaProSubstance "Lead, ion" "kg" (readCas "007439-92-1") Air]
        decisions (snd (renameIntoSimaPro twoLeads (inventory [lead] [line lead "kg" 1])))
            `shouldBe` [("Plumbum", "several")]

    it "says how many rows of a section it could not file under a medium" $
        ftLeftOut (flowTargetFromSimaPro simaProSpelling "simapro" (SubstanceList [] [UnreadSection "Odd things" 3]))
            `shouldBe` ["3 rows of simapro are left out: their section \"Odd things\" files no substance under a medium."]

-- | Rename after a method's flows first, then a list's.
renameThrough :: [BiosphereFlow] -> [BiosphereFlow] -> SimpleDatabase -> (SimpleDatabase, [ReportRow])
renameThrough method list =
    renamedAndReported (renameContext tables (targetNamed "method" method) :| [renameContext tables (targetNamed "list" list)])
  where
    tables = RenamingTables unitTable densities compartments (synonyms [])

-- | Each flow's decision, the list that renamed it, and the targets it passed over, by source name.
routes :: [ReportRow] -> [(Text, Text, Maybe Text, [(Text, Text)])]
routes rows =
    [ (bfName (rrSource r), d, listOf (rrDecision r), [(psTarget p, d') | p <- rrPassed r, (_, d') <- decisions [r{rrDecision = Kept (psWhy p)}]])
    | r <- rows
    , (_, d) <- decisions [r]
    ]
  where
    listOf = \case
        Renamed{rnTargetList = l} -> Just l
        Kept _ -> Nothing

orderedSpec :: Spec
orderedSpec = do
    let lead = flow 61 "Lead" Air air Nothing
        leadT = flow 71 "Lead" Air air Nothing
    it "renames a flow the method does not hold into the list's, and says the method was passed over" $
        routes (snd (renameThrough [] [leadT] (inventory [lead] [line lead "kg" 1])))
            `shouldBe` [("Lead", "renamed Lead", Just "list", [("method", "no candidate")])]

    it "keeps a flow two flows of the method qualify for, never asking the list" $
        routes (snd (renameThrough [flow 81 "Lead" Air air Nothing, flow 82 "Lead" Air air Nothing] [leadT] (inventory [lead] [line lead "kg" 1])))
            `shouldBe` [("Lead", "several", Nothing, [])]

    it "renames through the list a flow the method states in a unit no flow is measured in" $
        routes (snd (renameThrough [inUnit "kg CO2 eq" (flow 83 "Lead" Air air Nothing)] [leadT] (inventory [lead] [line lead "kg" 1])))
            `shouldBe` [("Lead", "renamed Lead", Just "list", [("method", "target unit unknown")])]

    it "renames through the list a flow whose line does not convert into the method's unit" $ do
        let gas = flow 62 "Argon" Air air Nothing
        routes (snd (renameThrough [flow 84 "Argon" Air air Nothing] [inUnit "m3" (flow 72 "Argon" Air air Nothing)] (inventory [gas] [line gas "m3" 1])))
            `shouldBe` [("Argon", "renamed Argon", Just "list", [("method", "no conversion m3 to kg")])]

    it "renames through the list a flow whose method target a kept flow's identifier holds" $ do
        let kept = flow 85 "Noise" Water Nothing Nothing
            (sdb, rows) = renameThrough [flow 85 "Lead" Air air Nothing] [leadT] (inventory [kept, lead] [line kept "kg" 1, line lead "kg" 1])
        routes rows `shouldBe` [("Lead", "renamed Lead", Just "list", [("method", "id held, Lead")]), ("Noise", "no candidate", Nothing, [("method", "no candidate")])]
        fmap bfName (M.lookup (bfId kept) (sdbBioFlows sdb)) `shouldBe` Just "Noise"

    it "passes a flow at a place SimaPro has no word for on to the next list" $ do
        let methane = flow 63 "Methane, fossil" Air (Just "indoor") Nothing
            simapro = renameContext (RenamingTables unitTable densities simaProCompartments (synonyms [])) (flowTargetFromSimaPro simaProSpelling "simapro" (SubstanceList [SimaProSubstance "Methane, fossil" "kg" CasAbsent Air] []))
            list = renameContext (RenamingTables unitTable densities simaProCompartments (synonyms [])) (target [flow 73 "Methane, fossil" Air (Just "indoor") Nothing])
        routes (snd (renamedAndReported (simapro :| [list]) (inventory [methane] [line methane "kg" 1])))
            `shouldBe` [("Methane, fossil", "renamed Methane, fossil", Just "list", [("simapro", "no SimaPro subcompartment for indoor")])]

    it "keeps a flow whose target holds the identifier an earlier target gave another flow" $ do
        let plumbum = flow 66 "Plumbum" Air air Nothing
            (sdb, rows) = renameThrough [leadT] [flow 71 "Plumbum" Air air Nothing] (inventory [lead, plumbum] [line lead "kg" 1, line plumbum "kg" 1])
        routes rows `shouldBe` [("Lead", "renamed Lead", Just "method", []), ("Plumbum", "id held, Lead", Nothing, [("method", "no candidate")])]
        fmap bfName (M.lookup (bfId leadT) (sdbBioFlows sdb)) `shouldBe` Just "Lead"

    it "writes once a unit two targets give two identifiers" $ do
        let otherBq = Unit (UUID.fromWords 9 0 0 1) "Bq" "Bq" ""
            radon = inUnit "kBq" (flow 64 "Radon-222" Air air Nothing)
            krypton = inUnit "kBq" (flow 65 "Krypton-85" Air air Nothing)
            tables = RenamingTables unitTable densities compartments (synonyms [])
            method = targetNamed "method" [inUnit "Bq" (flow 86 "Radon-222" Air air Nothing)]
            list = (targetNamed "list" [(flow 74 "Krypton-85" Air air Nothing){bfUnitId = unitId otherBq}]){ftUnits = M.singleton (unitId otherBq) otherBq}
            source = inventory [radon, krypton] [line radon "kBq" 1, line krypton "kBq" 1]
            (sdb, rows) = renamedAndReported (renameContext tables method :| [renameContext tables list]) source{sdbUnits = M.filter ((/= "Bq") . unitName) (sdbUnits source)}
        map (\(name, d, l, _) -> (name, d, l)) (routes rows) `shouldBe` [("Krypton-85", "renamed Krypton-85", Just "list"), ("Radon-222", "renamed Radon-222", Just "method")]
        length [u | u <- M.elems (sdbUnits sdb), unitName u == "Bq"] `shouldBe` 1

renameSpec :: Spec
renameSpec = do
    let mercury = flow 11 "Mercury" Air air Nothing
        noise = flow 12 "Noise" Air air Nothing
        mercuryT = flow 21 "Mercury" Air air Nothing
        radon = inUnit "kBq" (flow 13 "Radon-222" Air air Nothing)
        radonT = inUnit "Bq" (flow 23 "Radon-222" Air air Nothing)
    it "points a renamed flow's lines at the target, leaves a kept one, and reports both in name order" $ do
        let (sdb, rows) = renameInto [] [mercuryT] (inventory [mercury, noise] [line noise "kg" 1, line mercury "kg" 2])
        map bioFlowId (elementaryLines sdb) `shouldBe` [bfId noise, bfId mercuryT]
        decisions rows `shouldBe` [("Mercury", "renamed Mercury"), ("Noise", "no candidate")]
    it "converts a line into the target's unit" $
        elementary (fst (renameInto [] [radonT] (inventory [radon] [line radon "kBq" 2])))
            `shouldBe` [("Radon-222", 2000, "Bq")]
    it "converts each line by its own unit" $ do
        let (sdb, rows) = renameInto [] [mercuryT] (inventory [mercury] [line mercury "kg" 3, line mercury "g" 500])
        elementary sdb `shouldBe` [("Mercury", 3, "kg"), ("Mercury", 0.5, "kg")]
        [rnUnitFactors d | ReportRow{rrDecision = d@Renamed{}} <- rows] `shouldBe` [M.fromList [("g", 1.0e-3), ("kg", 1)]]
    it "converts a line of another dimension through the substance's density" $ do
        let water = flow 14 "Water" Air air Nothing
            waterT = inUnit "m3" (flow 24 "Water" Air air Nothing)
            (sdb, rows) = renameInto [] [waterT] (inventory [water] [line water "kg" 2000])
        decisions rows `shouldBe` [("Water", "renamed Water")]
        elementary sdb `shouldBe` [("Water", 2, "m3")]
        [rnUnitFactors d | ReportRow{rrDecision = d@Renamed{}} <- rows] `shouldBe` [M.fromList [("kg", 1.0e-3)]]
    it "keeps a flow whose name states a density of zero, rather than divide by it" $ do
        let gas = inUnit "MJ" (flow 15 "Gas, 0 MJ per kg" Air air Nothing)
            gasT = flow 25 "Gas, 0 MJ per kg" Air air Nothing
        decisions (snd (renameInto [] [gasT] (inventory [gas] [line gas "MJ" 1])))
            `shouldBe` [("Gas, 0 MJ per kg", "no conversion MJ to kg")]
    it "keeps a flow whose one target is stated in a unit the target does not hold" $ do
        let lead = flow 16 "Lead" Air air Nothing
            leadT = inUnit "kg CO2 eq" (flow 26 "Lead" Air air Nothing)
        decisions (snd (renameInto [] [leadT] (inventory [lead] [line lead "kg" 1])))
            `shouldBe` [("Lead", "target unit unknown")]
    it "keeps a flow whole when one of its lines does not convert" $ do
        let (sdb, rows) = renameInto [] [mercuryT] (inventory [mercury] [line mercury "kg" 3, line mercury "g" 500, line mercury "m3" 1])
        decisions rows `shouldBe` [("Mercury", "no conversion m3 to kg")]
        map bioFlowId (elementaryLines sdb) `shouldBe` replicate 3 (bfId mercury)
    it "writes an aggregated inventory under the targets, each amount in the target's unit" $ do
        let (_, _, renaming) = renamingWith [mercuryT, radonT] (inventory [mercury, noise, radon] [line mercury "kg" 1, line noise "kg" 1, line radon "kBq" 1])
        inventoryRenamed renaming (M.fromList [(here mercury, 3), (here noise, 5), (here radon, 2)])
            `shouldBe` Right (M.fromList [(here mercuryT, 3), (here noise, 5), (here radonT, 2000)])
    it "keeps in an aggregated inventory the place a renamed flow's lines state" $ do
        let (_, _, renaming) = renamingWith [mercuryT] (inventory [mercury] [line mercury "kg" 1])
        inventoryRenamed renaming (M.fromList [(here mercury, 3), (BioRow (bfId mercury) (Just "FR"), 2)])
            `shouldBe` Right (M.fromList [(here mercuryT, 3), (BioRow (bfId mercuryT) (Just "FR"), 2)])
    it "sums in an aggregated inventory two flows the target names alike, where the unit process writes two lines" $ do
        let mercury' = flow 17 "Mercury" Air air Nothing
            (sdb, _, renaming) = renamingWith [mercuryT] (inventory [mercury, mercury'] [line mercury "kg" 1, line mercury' "kg" 2])
        map bioFlowId (elementaryLines sdb) `shouldBe` [bfId mercuryT, bfId mercuryT]
        inventoryRenamed renaming (M.fromList [(here mercury, 1), (here mercury', 2)]) `shouldBe` Right (M.singleton (here mercuryT) 3)
    it "refuses an aggregated inventory summing lines of one flow its renaming converts differently" $ do
        let (_, _, renaming) = renamingWith [mercuryT] (inventory [mercury] [line mercury "kg" 3, line mercury "g" 500])
        inventoryRenamed renaming (M.singleton (here mercury) 3.5) `shouldBe` Left (bfId mercury :| [])
    it "writes an aggregated inventory holding none of a flow its renaming converts differently" $ do
        let (_, _, renaming) = renamingWith [mercuryT] (inventory [mercury, noise] [line mercury "kg" 3, line mercury "g" 500, line noise "kg" 1])
        inventoryRenamed renaming (M.fromList [(here mercury, 0), (here noise, 2)]) `shouldBe` Right (M.singleton (here noise) 2)
    it "moves an aggregated inventory as the unit processes, when a flow takes another's identifier that flow leaves" $ do
        let lead = flow 12 "Lead" Air air Nothing
            mercuryAsLead = mercuryT{bfId = bfId noise}
            leadT = flow 22 "Lead" Air air Nothing
            source = inventory [mercury, lead{bfId = bfId noise}] [line mercury "kg" 1, line lead{bfId = bfId noise} "kg" 1]
            (_, rows, renaming) = renamingWith [mercuryAsLead, leadT] source
        decisions rows `shouldBe` [("Lead", "renamed Lead"), ("Mercury", "renamed Mercury")]
        inventoryRenamed renaming (M.fromList [(here mercury, 1), (here noise, 2)]) `shouldBe` Right (M.fromList [(here noise, 1), (here leadT, 2)])
    it "writes the database at other values under the decisions taken on the database" $ do
        let (_, _, renaming) = renamingWith [radonT] (inventory [radon] [line radon "kBq" 2])
            withFormula = (line radon "kBq" 3){bioFormula = Just (ExchangeFormula Nothing "a*3")}
            atValues = inventory [radon] [withFormula]
        (fmap elementary (renamed renaming atValues), fmap (map bioFormula . elementaryLines) (renamed renaming atValues))
            `shouldBe` (Right [("Radon-222", 3000, "Bq")], Right [bioFormula (scaleExchange 1000 withFormula)])
    it "refuses to write the database at other values with a line in a unit the decisions never saw" $ do
        let (_, _, renaming) = renamingWith [radonT] (inventory [radon] [line radon "kBq" 2])
        either (const True) (const False) (renamed renaming (inventory [radon] [line radon "Bq" 3])) `shouldBe` True
    it "scales a renamed line's formula with its amount" $ do
        let withFormula = (line radon "kBq" 2){bioFormula = Just (ExchangeFormula Nothing "a*2")}
        map bioFormula (elementaryLines (fst (renameInto [] [radonT] (inventory [radon] [withFormula]))))
            `shouldBe` [bioFormula (scaleExchange 1000 withFormula)]
    describe "when the source and the target share an identifier" $ do
        let shared = flow 30 "Mercury" Air air Nothing
            source = inventory [shared] [line shared "kg" 1]
            renamed = fst (renameInto ["Mercury,\"Mercury, ion\""] [flow 30 "Mercury, ion" Air air Nothing] source)
        it "holds the identifier under the target's name" $
            fmap bfName (M.lookup (bfId shared) (sdbBioFlows renamed)) `shouldBe` Just "Mercury, ion"
        it "writes as many SimaPro lines as before" $
            fmap (length . BL8.lines . BL8.fromStrict) (SP.serializeSimaProCSV SP.defaultWriterConfig renamed)
                `shouldBe` fmap (length . BL8.lines . BL8.fromStrict) (SP.serializeSimaProCSV SP.defaultWriterConfig source)
        it "writes as many Brightway exchanges as before" $ do
            let exchangesIn sdb = case BE.renderWorkbook BE.defaultWriterConfig sdb of
                    Left err -> pure (Left err)
                    Right bytes -> withSystemTempFile "renamed.xlsx" $ \path h -> do
                        BL8.hPut h bytes >> hClose h
                        fmap (map (length . exchanges) . wbActivities) <$> parseBrightwayExcel defaultUnitConfig path
            after <- exchangesIn renamed
            before <- exchangesIn source
            after `shouldBe` before
    it "never overwrites a kept flow with a target holding its identifier" $ do
        let kept = flow 40 "Noise" Water Nothing Nothing
            heading = flow 41 "Lead" Air air Nothing
            (sdb, rows) = renameInto [] [flow 40 "Lead" Air air Nothing] (inventory [kept, heading] [line kept "kg" 1, line heading "kg" 1])
        fmap bfName (M.lookup (bfId kept) (sdbBioFlows sdb)) `shouldBe` Just "Noise"
        decisions rows `shouldBe` [("Lead", "id held, Lead"), ("Noise", "no candidate")]
    it "writes two flows renamed into one target as two lines, which EcoSpold 1 writes as one of their sum" $ do
        let viaName = flow 50 "Mercury" Air air Nothing
            viaPair = flow 51 "Mercury II" Air air Nothing
            (sdb, _) = renameInto ["\"Mercury II\",Mercury"] [mercuryT] (inventory [viaName, viaPair] [line viaName "kg" 1, line viaPair "kg" 2])
        map bioFlowId (elementaryLines sdb) `shouldBe` [bfId mercuryT, bfId mercuryT]
        case ES1.writeSimpleDatabase (ES1.canonicalWriterOptions (fromGregorian 2026 11 28)) sdb of
            Left err -> expectationFailure (T.unpack err)
            Right xml -> do
                length (T.breakOnAll "name=\"Mercury\"" xml) `shouldBe` 1
                T.unpack xml `shouldSatisfy` isInfixOf "meanValue=\"3.0\""

-- | A target list whose method gives each numbered flow the factors listed, per place.
decideFactors :: [(Int, [(Maybe Text, Double)])] -> [BiosphereFlow] -> BiosphereFlow -> Match
decideFactors rows targets =
    decideRename (renameContext (RenamingTables defaultUnitConfig mempty compartments (synonyms [])) (target targets){ftFactors = table})
  where
    table = M.filter (not . M.null) $ M.fromList [(UUID.fromWords 0 0 0 (fromIntegral n), M.fromList [(FactorKey method place "kg", v) | (place, v) <- fs, v /= 0 || isJust place]) | (n, fs) <- rows]
    method = UUID.fromWords 9 9 9 9

-- | How the target was told from the others, and the others it was told from.
settledOf :: Match -> (Text, [Text])
settledOf = \case
    Matched{mSettled = Alone} -> ("alone", [])
    Matched{mSettled = Characterised others} -> ("characterised", map bfName (toList' others))
    Matched{mSettled = SameFactors others} -> ("same factors", map bfName (toList' others))
    Unmatched _ -> ("kept", [])
  where
    toList' (x :| xs) = x : xs

factorSpec :: Spec
factorSpec = do
    let tin = flow 9 "Tin" Air air Nothing
        efTin = flow 1 "Tin" Air air (Just "007440-31-5")
        eiTin = flow 2 "Tin" Air air (Just "7440-31-5")
        both = [efTin, eiTin]
    it "takes the smallest identifier when the targets carry the same factors, and names the other" $ do
        let m = decideFactors [(1, [(Nothing, 295.36844038)]), (2, [(Nothing, 295.3684404)])] both tin
        fmap bfId (matchTarget m) `shouldBe` Just (bfId efTin)
        settledOf m `shouldBe` ("same factors", ["Tin"])
    it "keeps the source's own identifier when it is one of them" $
        fmap bfId (matchTarget (decideFactors [(1, [(Nothing, 1)]), (2, [(Nothing, 1)])] both tin{bfId = bfId eiTin})) `shouldBe` Just (bfId eiTin)
    it "prefers the one spelt exactly as the source" $
        fmap bfName (matchTarget (decideFactors [(1, [(Nothing, 1)]), (2, [(Nothing, 1)])] [flow 1 "Tin, ion" Air air Nothing, flow 2 "Tin ion" Air air Nothing] (flow 9 "Tin ion" Air air Nothing)))
            `shouldBe` Just "Tin ion"
    it "keeps the name when the factors differ" $
        seen (decideFactors [(1, [(Nothing, 1)]), (2, [(Nothing, 2)])] both tin) `shouldBe` SeenSeveral ["Tin", "Tin"]
    it "takes the only one the method characterises" $ do
        let m = decideFactors [(2, [(Nothing, 1)])] both tin
        fmap bfId (matchTarget m) `shouldBe` Just (bfId eiTin)
        settledOf m `shouldBe` ("characterised", ["Tin"])
    it "keeps the name when the method characterises none of them" $
        seen (decideFactors [(5, [(Nothing, 1)])] both tin) `shouldBe` SeenSeveral ["Tin", "Tin"]
    it "counts a factor written as zero for everywhere as no factor" $
        settledOf (decideFactors [(1, [(Nothing, 0)]), (2, [(Nothing, 1)])] both tin) `shouldBe` ("characterised", ["Tin"])
    it "counts a factor written as zero for a place, which replaces the factor for everywhere there" $
        seen (decideFactors [(1, [(Nothing, 1), (Just "FR", 0)]), (2, [(Nothing, 1)])] both tin) `shouldBe` SeenSeveral ["Tin", "Tin"]
    it "never chooses among candidates a CAS number alone reached" $
        seen (decideFactors [(3, [(Nothing, 1)])] [flow 3 "Carbon dioxide, fossil" Air air co2, flow 4 "Carbon dioxide, biogenic" Air air co2] (flow 9 "CO2 of some kind" Air air co2))
            `shouldBe` SeenSeveral ["Carbon dioxide, biogenic", "Carbon dioxide, fossil"]
    it "chooses among candidates a pair of the synonym table reached" $
        fmap bfName (matchTarget (decideRename (renameContext (RenamingTables defaultUnitConfig mempty compartments (synonyms ["Lead,Lead II", "Lead,Lead IV"])) (target [flow 3 "Lead II" Air air Nothing, flow 4 "Lead IV" Air air Nothing]){ftFactors = M.fromList [(UUID.fromWords 0 0 0 3, M.fromList [(FactorKey (UUID.fromWords 9 9 9 9) Nothing "kg", 1)])]}) (flow 9 "Lead" Air air Nothing)))
            `shouldBe` Just "Lead II"
    it "does not take a factor for France alone as the factor for everywhere" $
        seen (decideFactors [(1, [(Just "FR", 1)]), (2, [(Nothing, 1)])] both tin) `shouldBe` SeenSeveral ["Tin", "Tin"]
    it "does not pass over a target bearing the source's name for a characterised one of another name" $
        seen (decideFactors [(4, [(Nothing, 1)])] [flow 3 "Lead" Air air (Just "7439-92-1"), flow 4 "Lead, ion" Air air (Just "7439-92-1"), flow 5 "Lead" Air air (Just "007439-92-1")] (flow 9 "Lead" Air air (Just "7439-92-1")))
            `shouldBe` SeenSeveral ["Lead", "Lead", "Lead, ion"]
    it "changes nothing for a target holding no factors" $
        seen (decide [] both tin) `shouldBe` SeenSeveral ["Tin", "Tin"]
  where
    matchTarget = \case
        Matched{mTarget = t} -> Just t
        Unmatched _ -> Nothing

-- A flow's row in an inventory, at no place of its own.
here :: BiosphereFlow -> BioRow
here flow = BioRow (bfId flow) Nothing

namePlaceSpec :: Spec
namePlaceSpec = do
    let ammonia = Just "7664-41-7"
        ammoniaT = flow 1 "ammonia" Air air ammonia
        source = flow 71 "Ammonia, FR" Air air ammonia
        at place ex = ex{bioLocation = readExchangeLocation place}
        placesOf sdb = [(maybe "?" bfName (M.lookup (bioFlowId ex) (sdbBioFlows sdb)), locationCode (bioLocation ex)) | ex <- elementaryLines sdb]
        renameWith writes targets = (\o -> (roWritten o, roReport o, roDecisions o)) . renameElementaryFlows writes (renameContext (RenamingTables unitTable densities compartments (synonyms [])) (target targets) :| [])
    it "looks for the name without its place when nothing but a CAS number reaches a target under the whole name" $
        seen (decide [] [ammoniaT] source) `shouldBe` SeenMatched "ammonia" (SameName :| [SameCAS]) SamePlace
    it "takes the target bearing the whole name, place included, when there is one" $
        seen (decide [] [ammoniaT, flow 2 "Ammonia, FR" Air air ammonia] source) `shouldBe` SeenMatched "Ammonia, FR" (SameName :| [SameCAS]) SamePlace
    it "never takes a target named after another place, nor one named after a place the source's name lacks" $ do
        seen (decide [] [flow 2 "Ammonia, DE" Air air ammonia] source) `shouldBe` SeenNone
        seen (decide [] [flow 2 "Ammonia, FR" Air air ammonia] (flow 72 "Ammonia" Air air ammonia)) `shouldBe` SeenNone
    it "reads no place in a name ending in a code the geographies table lacks" $
        seen (decide [] [flow 1 "Nickel" Air air Nothing] (flow 73 "Nickel, Ni" Air air Nothing)) `shouldBe` SeenNone
    it "writes the name's place on the lines that state none, or the globe" $ do
        let (sdb, rows, _) = renameWith (const True) [ammoniaT] (inventory [source] [line source "kg" 1, at "GLO" (line source "kg" 2)])
        decisions rows `shouldBe` [("Ammonia, FR", "renamed ammonia")]
        placesOf sdb `shouldBe` [("ammonia", "FR"), ("ammonia", "FR")]
        map (rnNamePlace . rrDecision) rows `shouldSatisfy` \case
            [Just "FR"] -> True
            _ -> False
        drop 1 (lines (filter (/= '\r') (BL8.unpack (renamingReportCSV rows)))) `shouldSatisfy` all (",FR" `isSuffixOf`)
    it "carries the place through a target reached by its CAS number alone" $ do
        let (sdb, rows, _) = renameWith (const True) [flow 1 "NH3" Air air ammonia] (inventory [source] [line source "kg" 1])
        decisions rows `shouldBe` [("Ammonia, FR", "renamed NH3")]
        placesOf sdb `shouldBe` [("NH3", "FR")]
    it "keeps the name when the format leaves the place off a line" $ do
        let (sdb, rows, _) = renameWith (const False) [ammoniaT] (inventory [source] [line source "kg" 1])
        decisions rows `shouldBe` [("Ammonia, FR", "place not written, FR")]
        placesOf sdb `shouldBe` [("Ammonia, FR", "")]
    it "keeps the name of a flow named after the globe, which no line states apart from its process's" $ do
        let globe = flow 74 "Ammonia, GLO" Air air ammonia
        decisions (snd3 (renameWith (const True) [ammoniaT] (inventory [globe] [line globe "kg" 1])))
            `shouldBe` [("Ammonia, GLO", "place not written, GLO")]
    it "keeps the name when a line states another place, and reports the name's place and every other" $ do
        let rows = snd3 (renameWith (const True) [ammoniaT] (inventory [source] [line source "kg" 1, at "ES" (line source "kg" 2), at "DE" (line source "kg" 3), at "FR" (line source "kg" 4)]))
        decisions rows `shouldBe` [("Ammonia, FR", "a line states DE;ES, not FR")]
        drop 1 (lines (filter (/= '\r') (BL8.unpack (renamingReportCSV rows))))
            `shouldBe` ["\"Ammonia, FR\",air,urban air close to ground,kg,,,,,,,,,,a line states another place: DE;ES,,,FR"]
    it "renames a flow whose lines state the name's own place, read there either way" $ do
        let (sdb, rows, _) = renameWith (const True) [ammoniaT] (inventory [source] [line source "kg" 1, at "FR" (line source "kg" 2)])
        decisions rows `shouldBe` [("Ammonia, FR", "renamed ammonia")]
        placesOf sdb `shouldBe` [("ammonia", "FR"), ("ammonia", "FR")]
    it "reads every renamed line at the place it was read at before, in a process anywhere" $
        forM_ ["DE", "FR"] $ \home -> do
            let lines' = [line source "kg" 1, at "GLO" (line source "kg" 2)]
                (sdb, _, _) = renameWith (const True) [ammoniaT] (inventory [source] lines')
                readAt db ex = case bioRowAt (namePlaces (sdbBioFlows db)) home (bioFlowId ex) (bioLocation ex) of
                    BioRow _ place -> fromMaybe home place
            map (readAt (inventory [source] lines')) lines' `shouldBe` map (readAt sdb) (elementaryLines sdb)
    it "keeps, in an aggregated inventory, the row of the name's place" $ do
        let (_, _, renaming) = renameWith (const True) [ammoniaT] (inventory [source] [line source "kg" 1])
            row = bioRowAt (namePlaces (M.singleton (bfId source) source)) "DE" (bfId source) LocationNone
        inventoryRenamed renaming (M.singleton row 3) `shouldBe` Right (M.singleton (BioRow (bfId ammoniaT) (Just "FR")) 3)
  where
    snd3 (_, b, _) = b
