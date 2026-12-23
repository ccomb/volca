{-# LANGUAGE OverloadedStrings #-}

{- | The set of flows an export renames its elementary flows into: read from a
master data file, a loaded database or a loaded method collection.
-}
module FlowTargetSpec (spec) where

import Control.Monad (forM_)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..), statedCas)
import Test.Hspec

import Database.FlowTarget
import Database.Manager (loadMethodCollectionFromPath)
import EcoSpold.Parser2 (MasterFlow (..), parseElementaryExchanges)
import Method.Cache (MethodRead (..))
import Method.Parser.OlcaSchema (parseOlcaImpactCategoryBytes)
import Method.Types
import OlcaPackageFixture (writePackage)
import OlcaSchema.Package (readPackage)
import System.Directory (createDirectory, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import TestHelpers (loadSampleDatabase)
import Types (BiosphereFlow (..), Database (..), Medium (..), Unit (..))
import qualified Types as VT
import UnitConversion (UnitConfig, defaultUnitConfig)

idA, idB :: Text
idA = "0d9f52b2-f2d5-46a3-90a3-e22ef252cc37"
idB = "ab37a7bb-2a5c-4c6c-8a1d-4f0e6f1f9a10"

uuid :: Text -> UUID.UUID
uuid t = fromMaybe (error ("not a UUID: " <> T.unpack t)) (UUID.fromText t)

masterXml :: BS.ByteString
masterXml =
    BS8.pack . concat $
        [ "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
        , "<validElementaryExchanges xmlns=\"http://www.EcoInvent.org/EcoSpold02\">"
        , "<elementaryExchange id=\"" <> T.unpack idA <> "\" casNumber=\"007439-97-6\">"
        , "<name xml:lang=\"en\">Mercury II</name><unitName xml:lang=\"en\">kg</unitName>"
        , "<compartment><compartment xml:lang=\"en\">air</compartment><subcompartment xml:lang=\"en\">urban air close to ground</subcompartment></compartment>"
        , "</elementaryExchange>"
        , "<elementaryExchange id=\"" <> T.unpack idB <> "\">"
        , "<name xml:lang=\"en\">Gravel</name><unitName xml:lang=\"en\">kg</unitName>"
        , "<compartment><compartment xml:lang=\"en\">natural resource</compartment><subcompartment xml:lang=\"en\">in ground</subcompartment></compartment>"
        , "</elementaryExchange>"
        , "</validElementaryExchanges>"
        ]

factor :: Text -> Text -> Text -> MethodCF
factor ref name unit =
    MethodCF
        { mcfFlowRef = uuid ref
        , mcfFlowName = name
        , mcfDirection = Output
        , mcfValue = 1
        , mcfCompartment = Just (Compartment "air" "unspecified" "")
        , mcfCAS = CasAbsent
        , mcfUnit = unit
        , mcfConsumerLocation = Nothing
        }

method :: Text -> [MethodCF] -> Method
method name = Method (uuid idB) name Nothing "kg CO2 eq" name Nothing

-- | The first list a collection gives: the flows it charges.
chargedTarget :: UnitConfig -> CompartmentMap -> Text -> MethodCollection -> FlowTarget
chargedTarget cfg cmap name c = let first :| _ = flowTargetsFromCollection cfg cmap name c in first

collection :: [Method] -> MethodCollection
collection ms = MethodCollection ms [] [] noFlowUnits noPackageFlows

spec :: Spec
spec = do
    describe "parseElementaryExchanges" $
        it "keeps each flow's identifier as written" $
            map mfId <$> parseElementaryExchanges masterXml `shouldBe` Right [idA, idB]

    describe "flowTargetFromMaster" $ do
        let Right masters = parseElementaryExchanges masterXml
            target = flowTargetFromMaster "list" masters
            leftOut = ftLeftOut target
        it "files each flow under its medium and subcompartment" $
            map VT.bfCompartment (ftFlows target)
                `shouldBe` [Just (VT.Compartment Air (Just "urban air close to ground")), Just (VT.Compartment NaturalResource (Just "in ground"))]
        it "keeps identifiers, names and CAS numbers" $
            map (\f -> (bfId f, bfName f, statedCas (bfCAS f))) (ftFlows target)
                `shouldBe` [(uuid idA, "Mercury II", Just "7439-97-6"), (uuid idB, "Gravel", Nothing)]
        it "holds the unit of every flow" $
            map (\f -> M.member (bfUnitId f) (ftUnits target)) (ftFlows target) `shouldBe` [True, True]
        it "says nothing when every flow is kept" $
            leftOut `shouldBe` []
        it "leaves out a flow whose compartment names no medium, and says so" $ do
            let odd' = MasterFlow idA "Odd" "nonsense" "" "kg" CasAbsent
                t = flowTargetFromMaster "list" (odd' : drop 1 masters)
            map bfName (ftFlows t) `shouldBe` ["Gravel"]
            ftLeftOut t `shouldSatisfy` any (\s -> "nonsense" `T.isInfixOf` s && "Odd" `T.isInfixOf` s)
        it "leaves out a flow whose identifier is not a UUID, and says so" $ do
            let bad = MasterFlow "not-a-uuid" "Bad" "air" "" "kg" CasAbsent
                t = flowTargetFromMaster "list" (bad : drop 1 masters)
            map bfName (ftFlows t) `shouldBe` ["Gravel"]
            ftLeftOut t `shouldSatisfy` any (\s -> "not-a-uuid" `T.isInfixOf` s && "Bad" `T.isInfixOf` s)

    describe "flowTargetFromPackage" $ do
        let fromFixture = withSystemTempDirectory "olca-list" $ \dir -> do
                writePackage dir
                either (fail . T.unpack) (pure . flowTargetFromPackage "olca" M.empty) =<< readPackage dir
        it "takes the elementary flows of an openLCA package, each under its medium" $ do
            target <- fromFixture
            sort [(bfName f, VT.bfCompartment f) | f <- ftFlows target]
                `shouldBe` [ ("carbon dioxide", Just (VT.Compartment Air Nothing))
                           , ("iron ore", Just (VT.Compartment NaturalResource (Just "ground")))
                           , ("zinc", Just (VT.Compartment Soil Nothing))
                           ]
        it "states each flow in the reference unit of its reference property" $ do
            target <- fromFixture
            [VT.unitName <$> M.lookup (bfUnitId f) (ftUnits target) | f <- ftFlows target] `shouldBe` replicate 3 (Just "kg")
        it "leaves out an elementary flow whose category names no medium, and says so" $ do
            leftOut <- ftLeftOut <$> fromFixture
            leftOut `shouldSatisfy` any ("pollination" `T.isInfixOf`)

    describe "readPackageFactors" $ do
        let occupation = uuid "0305b169-255d-4041-8f5d-6e095bcb6358"
            withCategory bytes = withSystemTempDirectory "olca-categories" $ \dir -> do
                createDirectory (dir </> "lcia_categories")
                BS.writeFile (dir </> "lcia_categories" </> "c.json") bytes
                readPackageFactors dir
        it "holds no factor for a package without impact categories" $
            withSystemTempDirectory "olca-categories" (fmap (fmap M.size) . readPackageFactors) `shouldReturn` Right 0
        it "keeps a factor per place it applies to" $ do
            bytes <- BS.readFile "test-data/olca-schema-mini/impact-category-mini.json"
            Right table <- withCategory bytes
            fmap (sort . map (first fkPlace) . M.toList) (M.lookup occupation table)
                `shouldSatisfy` maybe False (elem (Just "FR", 22.15))
        it "says which category file it cannot read" $
            withCategory "{" >>= (`shouldSatisfy` either ("c.json" `T.isInfixOf`) (const False))

    describe "flowTargetFromDatabase" $
        it "takes the database's flows and units as they are" $ do
            db <- loadSampleDatabase "SAMPLE.min"
            let target = flowTargetFromDatabase "sample" db
            length (ftFlows target) `shouldBe` M.size (dbBioFlows db)
            all (\f -> M.member (bfUnitId f) (ftUnits target)) (ftFlows target) `shouldBe` True

    describe "inAskingOrder" $
        it "asks every target's first list, in the order named, before the lists after them" $ do
            let named n = FlowTarget n [] M.empty [] AtTheirPlace M.empty
                lists = (named "EF" :| [named "EF, its other emissions and resources"]) :| [named "SimaPro" :| []]
            map ftName (NE.toList (inAskingOrder lists)) `shouldBe` ["EF", "SimaPro", "EF, its other emissions and resources"]
    describe "flowTargetsFromCollection" $ do
        it "holds one flow per identifier, whatever the methods characterising it" $ do
            let exclusion = (factor idB "!Carbon dioxide" "kg"){mcfFlowRef = uuid idB}
                target =
                    chargedTarget defaultUnitConfig mempty "c" $
                        collection [method "one" [factor idA "Carbon dioxide" "kg", exclusion], method "two" [factor idA "Carbon dioxide" "kg"]]
            map bfId (ftFlows target) `shouldBe` [uuid idA]
        it "leaves out pattern rows" $
            map bfName (ftFlows (chargedTarget defaultUnitConfig mempty "c" (collection [method "one" [factor idA "Occupation, *" "m2*year"]])))
                `shouldBe` []
        it "holds no unit for a factor stated in a result's unit" $ do
            let target =
                    chargedTarget defaultUnitConfig mempty "c" $
                        collection [method "one" [factor idA "Carbon dioxide" "kg CO2 eq", factor idB "Methane" "kg"]]
            [(bfName f, M.member (bfUnitId f) (ftUnits target)) | f <- ftFlows target] `shouldBe` [("Carbon dioxide", False), ("Methane", True)]
        it "places a factor through the compartment table, as scoring does" $ do
            let land = (factor idA "Occupation, forest" "m2*year"){mcfCompartment = Just (Compartment "land occupation" "" "")}
                table = either error id (buildCompartmentMapFromCSV (BL8.pack "a,b,c,d,e,f\nland occupation,,,natural resource,land,\n"))
            map VT.bfCompartment (ftFlows (chargedTarget defaultUnitConfig table "c" (collection [method "one" [land]])))
                `shouldBe` [Just (VT.Compartment NaturalResource (Just "land"))]
        it "leaves out a factor whose compartment names no medium, and says so" $ do
            let odd' = (factor idA "Odd" "kg"){mcfCompartment = Just (Compartment "nonsense" "" "")}
                target = chargedTarget defaultUnitConfig mempty "c" (collection [method "one" [odd', factor idB "Methane" "kg"]])
            (map bfName (ftFlows target), ftLeftOut target) `shouldSatisfy` \(names, why) -> names == ["Methane"] && any (\s -> "nonsense" `T.isInfixOf` s && "Odd" `T.isInfixOf` s) why
        it "holds the unit of every flow" $ do
            let target = chargedTarget defaultUnitConfig mempty "c" (collection [method "one" [factor idA "Carbon dioxide" "kg"]])
            map (\f -> M.member (bfUnitId f) (ftUnits target)) (ftFlows target) `shouldBe` [True]
        it "holds the factors of each flow, patterns and exclusions aside" $ do
            let exclusion = (factor idB "!Methane" "kg"){mcfFlowRef = uuid idB}
                target = chargedTarget defaultUnitConfig mempty "c" (collection [method "one" [(factor idA "Carbon dioxide" "kg"){mcfValue = 2}, exclusion]])
            M.map M.elems (ftFactors target) `shouldBe` M.fromList [(uuid idA, [2])]
        it "states an ILCD factor's flow in the flow's own unit, and leaves out one the package gives none" $ do
            -- MJ is a unit the engine knows: an indicator in MJ must not pass for the unit of the flows it charges.
            let ilcd = (collection [method "one" [factor idA "Carbon dioxide" "MJ", factor idB "Methane" "MJ"]]){mcFlowUnits = FlowUnits (M.fromList [(uuid idA, Just "kg"), (uuid idB, Nothing)])}
                target = chargedTarget defaultUnitConfig mempty "c" ilcd
            [(bfName f, unitName <$> M.lookup (bfUnitId f) (ftUnits target)) | f <- ftFlows target] `shouldBe` [("Carbon dioxide", Just "kg")]
            ftLeftOut target `shouldSatisfy` any (\why -> "Methane" `T.isInfixOf` why && "no unit" `T.isInfixOf` why)
            map (map fkUnit . M.keys) (M.elems (ftFactors target)) `shouldBe` [["kg"]]
        it "states a flow no ILCD method charges in its factor's unit, as one added by hand" $ do
            let mixed = (collection [method "one" [factor idA "Carbon dioxide" "MJ", factor idB "Methane" "kg"]]){mcFlowUnits = FlowUnits (M.singleton (uuid idA) (Just "kg"))}
            [(bfName f, unitName <$> M.lookup (bfUnitId f) (ftUnits (chargedTarget defaultUnitConfig mempty "c" mixed))) | f <- ftFlows (chargedTarget defaultUnitConfig mempty "c" mixed)]
                `shouldBe` [("Carbon dioxide", Just "kg"), ("Methane", Just "kg")]
        it "asks the package's flows no category charges after the charged ones, each as its file states it" $ do
            let water = Just (Compartment "water" "surface water" "")
                described = M.fromList [(uuid idA, Just (PackageFlow "Carbon dioxide (file)" water CasAbsent (Just "kg"))), (uuid idB, Just (PackageFlow "Plastic litter" water CasAbsent (Just "item")))]
                withPackage = (collection [method "one" [factor idA "Carbon dioxide" "kg"]]){mcPackageFlows = packageFlows described S.empty}
                listed t = (ftName t, [(bfName f, unitName <$> M.lookup (bfUnitId f) (ftUnits t)) | f <- ftFlows t], M.keys (ftFactors t))
            map listed (NE.toList (flowTargetsFromCollection defaultUnitConfig mempty "c" withPackage))
                `shouldBe` [("c", [("Carbon dioxide", Just "kg")], [uuid idA]), ("c, its other emissions and resources", [("Plastic litter", Just "item")], [])]
        it "asks no second list when the package charges every elementary flow it holds, or holds only products" $ do
            let charged = M.singleton (uuid idA) (Just (PackageFlow "Carbon dioxide" Nothing CasAbsent (Just "kg")))
                products = M.singleton (uuid idB) Nothing
                lists described = length (flowTargetsFromCollection defaultUnitConfig mempty "c" ((collection [method "one" [factor idA "Carbon dioxide" "kg"]]){mcPackageFlows = packageFlows described S.empty}))
            map lists [charged, products, M.empty] `shouldBe` [1, 1, 1]
        it "keeps a long-term qualifier in the subcompartment" $ do
            let longTerm = (factor idA "Zinc" "kg"){mcfCompartment = Just (Compartment "water" "groundwater" "long-term")}
                target = chargedTarget defaultUnitConfig mempty "c" (collection [method "one" [longTerm]])
            map VT.bfCompartment (ftFlows target) `shouldBe` [Just (VT.Compartment Water (Just "groundwater, long-term"))]

    describe "a method collection read from an ILCD package" $ do
        it "gives each flow its reference property's unit, whatever unit comes first in its group" $
            withIlcdMethod WithUnitGroups $ \loaded ->
                fmap (mcFlowUnits . mrCollection) loaded `shouldBe` Right (FlowUnits (M.fromList [(uuid massFlow, Just "kg"), (uuid volumeFlow, Just "m3"), (uuid strayFlow, Nothing)]))
        it "keeps every flow of the package, charged or not, for the categories read from it" $
            withIlcdMethod WithUnitGroups $ \loaded -> do
                let package = mcPackageFlows . mrCollection <$> loaded
                fmap pfFlows package `shouldBe` Right (S.fromList (map uuid [massFlow, volumeFlow, strayFlow, unchargedFlow, productFlow]))
                fmap pfMethods package `shouldBe` Right (S.singleton (uuid "aaaaaaaa-0000-0000-0000-000000000001"))
        it "describes each elementary flow of the package as its file states it, and no product flow" $
            withIlcdMethod WithUnitGroups $ \loaded ->
                fmap (M.map (\f -> (pkName f, pkUnit f)) . pfElementary . mcPackageFlows . mrCollection) loaded
                    `shouldBe` Right (M.fromList [(uuid massFlow, ("Carbon dioxide", Just "kg")), (uuid volumeFlow, ("Methane", Just "m3")), (uuid strayFlow, ("Ozone", Nothing)), (uuid unchargedFlow, ("Butene", Just "kg"))])
        it "loads a package without unit groups, stating no flow's unit" $
            withIlcdMethod WithoutUnitGroups $ \loaded ->
                fmap (mcFlowUnits . mrCollection) loaded `shouldBe` Right (FlowUnits (M.fromList [(uuid f, Nothing) | f <- [massFlow, volumeFlow, strayFlow]]))
        it "says, in what it read, a unit group a newer version superseded" $
            withIlcdMethod WithASupersededUnitGroup $ \loaded -> do
                fmap (mcFlowUnits . mrCollection) loaded `shouldBe` Right (FlowUnits (M.fromList [(uuid massFlow, Just "kg"), (uuid volumeFlow, Just "m3"), (uuid strayFlow, Nothing)]))
                fmap mrWarnings loaded `shouldSatisfy` either (const False) (any ("old-mass" `T.isInfixOf`))
        it "loads without a file that does not read, and names it in what it read" $
            withIlcdMethod WithFilesThatDoNotRead $ \loaded ->
                forM_ ["cut-flow.xml", "cut-group.xml"] $ \name ->
                    fmap mrWarnings loaded `shouldSatisfy` either (const False) (any (name `T.isInfixOf`))

    describe "an openLCA impact category" $
        it "states each factor in its flow's unit" $ do
            bytes <- BS.readFile "test-data/olca-schema-mini/impact-category-mini.json"
            fmap (map (\cf -> (mcfFlowName cf, mcfUnit cf)) . methodFactors) (parseOlcaImpactCategoryBytes bytes)
                `shouldBe` Right (replicate 3 ("Occupation, agriculture", "m2*year") <> [("Water consumption", "m3")])

massFlow, volumeFlow, strayFlow, unchargedFlow, productFlow :: Text
massFlow = "aaaaaaaa-0000-0000-0000-00000000000a"
volumeFlow = "aaaaaaaa-0000-0000-0000-00000000000b"
strayFlow = "aaaaaaaa-0000-0000-0000-00000000000c"

-- | A flow the package defines and its one method does not charge.
unchargedFlow = "aaaaaaaa-0000-0000-0000-00000000000d"

-- | A product flow the package holds, which no export renames a flow into.
productFlow = "aaaaaaaa-0000-0000-0000-00000000000e"

-- | Which unit groups 'withIlcdMethod' writes.
data UnitGroups = WithUnitGroups | WithoutUnitGroups | WithASupersededUnitGroup | WithFilesThatDoNotRead

{- | An ILCD package of one method in MJ charging three flows: one in kilograms,
one in a volume group whose reference unit (m3) is not its first (l), and one
whose property the package does not hold. A superseded unit group is an older
version of the mass group, in grams. The files that do not read are a flow and
a unit group, cut short.
-}
withIlcdMethod :: UnitGroups -> (Either Text MethodRead -> IO ()) -> IO ()
withIlcdMethod groups check =
    withSystemTempDirectory "ilcd-method" $ \root -> do
        let dir = root </> "ILCD"
            write sub name body = createDirectoryIfMissing True (dir </> sub) >> writeFile (dir </> sub </> T.unpack name <> ".xml") body
            writeGroups version = do
                write "unitgroups" "aaaaaaaa-0000-0000-0000-000000000004" (unitGroupXml "aaaaaaaa-0000-0000-0000-000000000004" version 0 ["kg", "g"])
                write "unitgroups" "aaaaaaaa-0000-0000-0000-000000000005" (unitGroupXml "aaaaaaaa-0000-0000-0000-000000000005" "" 1 ["l", "m3"])
        write "lciamethods" "aaaaaaaa-0000-0000-0000-000000000001" $
            unlines $
                [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                , "<LCIAMethodDataSet><LCIAMethodInformation><dataSetInformation>"
                , "<UUID>aaaaaaaa-0000-0000-0000-000000000001</UUID><name>Energy</name>"
                , "</dataSetInformation><quantitativeReference><referenceQuantity><shortDescription>MJ</shortDescription></referenceQuantity></quantitativeReference>"
                , "</LCIAMethodInformation><characterisationFactors>"
                ]
                    <> concat
                        [ ["<factor><referenceToFlowDataSet refObjectId=\"" <> T.unpack f <> "\"/>", "<exchangeDirection>Output</exchangeDirection><meanValue>1</meanValue></factor>"]
                        | f <- [massFlow, volumeFlow, strayFlow]
                        ]
                    <> ["</characterisationFactors></LCIAMethodDataSet>"]
        mapM_
            (\(f, name, property, kind) -> write "flows" f (flowXml f name property kind))
            [ (massFlow, "Carbon dioxide", "aaaaaaaa-0000-0000-0000-000000000002", "Elementary flow")
            , (volumeFlow, "Methane", "aaaaaaaa-0000-0000-0000-000000000003", "Elementary flow")
            , (strayFlow, "Ozone", "aaaaaaaa-0000-0000-0000-000000000009", "Elementary flow")
            , (unchargedFlow, "Butene", "aaaaaaaa-0000-0000-0000-000000000002", "Elementary flow")
            , (productFlow, "Electricity", "aaaaaaaa-0000-0000-0000-000000000002", "Product flow")
            ]
        write "flowproperties" "aaaaaaaa-0000-0000-0000-000000000002" (propertyXml "aaaaaaaa-0000-0000-0000-000000000002" "aaaaaaaa-0000-0000-0000-000000000004")
        write "flowproperties" "aaaaaaaa-0000-0000-0000-000000000003" (propertyXml "aaaaaaaa-0000-0000-0000-000000000003" "aaaaaaaa-0000-0000-0000-000000000005")
        case groups of
            WithoutUnitGroups -> pure ()
            WithUnitGroups -> writeGroups ""
            WithASupersededUnitGroup -> do
                writeGroups "<common:dataSetVersion>02.00.000</common:dataSetVersion>"
                write "unitgroups" "old-mass" (unitGroupXml "aaaaaaaa-0000-0000-0000-000000000004" "<common:dataSetVersion>01.00.000</common:dataSetVersion>" 0 ["g"])
            WithFilesThatDoNotRead -> do
                writeGroups ""
                write "flows" "cut-flow" "<flowDataSet><UUID>aaaaaaaa"
                write "unitgroups" "cut-group" "<unitGroupDataSet><UUID>aaaaaaaa"
        check =<< loadMethodCollectionFromPath Nothing Nothing root
  where
    flowXml :: Text -> String -> Text -> String -> String
    flowXml f name property kind =
        concat
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?><flowDataSet xmlns=\"http://lca.jrc.it/ILCD/Flow\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\">"
            , "<flowInformation><dataSetInformation><common:UUID>" <> T.unpack f <> "</common:UUID>"
            , "<name><baseName xml:lang=\"en\">" <> name <> "</baseName></name>"
            , "<classificationInformation><common:elementaryFlowCategorization><common:category level=\"0\">Emissions</common:category><common:category level=\"1\">Emissions to air</common:category></common:elementaryFlowCategorization></classificationInformation>"
            , "</dataSetInformation><quantitativeReference><referenceToReferenceFlowProperty>0</referenceToReferenceFlowProperty></quantitativeReference></flowInformation>"
            , "<modellingAndValidation><LCIMethod><typeOfDataSet>" <> kind <> "</typeOfDataSet></LCIMethod></modellingAndValidation>"
            , "<flowProperties><flowProperty dataSetInternalID=\"0\"><referenceToFlowPropertyDataSet refObjectId=\"" <> T.unpack property <> "\"/><meanValue>1</meanValue></flowProperty></flowProperties></flowDataSet>"
            ]
    propertyXml :: Text -> Text -> String
    propertyXml property group =
        concat
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?><flowPropertyDataSet xmlns=\"http://lca.jrc.it/ILCD/FlowProperty\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\">"
            , "<flowPropertiesInformation><dataSetInformation><common:UUID>" <> T.unpack property <> "</common:UUID></dataSetInformation>"
            , "<quantitativeReference><referenceToReferenceUnitGroup refObjectId=\"" <> T.unpack group <> "\"/></quantitativeReference></flowPropertiesInformation></flowPropertyDataSet>"
            ]
    unitGroupXml :: Text -> String -> Int -> [String] -> String
    unitGroupXml group version reference units =
        concat $
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?><unitGroupDataSet xmlns=\"http://lca.jrc.it/ILCD/UnitGroup\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\">"
            , "<unitGroupInformation><dataSetInformation><common:UUID>" <> T.unpack group <> "</common:UUID></dataSetInformation>"
            , "<quantitativeReference><referenceToReferenceUnit>" <> show reference <> "</referenceToReferenceUnit></quantitativeReference></unitGroupInformation>"
            , "<administrativeInformation><publicationAndOwnership>" <> version <> "</publicationAndOwnership></administrativeInformation><units>"
            ]
                <> ["<unit dataSetInternalID=\"" <> show i <> "\"><name>" <> u <> "</name><meanValue>1</meanValue></unit>" | (i, u) <- zip [0 :: Int ..] units]
                <> ["</units></unitGroupDataSet>"]
