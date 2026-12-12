{-# LANGUAGE OverloadedStrings #-}

module SimaProSubstancesSpec (spec) where

import Builtin (BuiltinTable (BuiltinCompartments), builtinContent)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.List (find)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Method.Mapping (flowMediumSub)
import Method.Types (Subcompartment (..), buildCompartmentMapFromCSV)
import SimaPro.Substances (SimaProSubstance (..), SubstanceList (..), UnreadSection (..), parseSimaProSpelling, parseSimaProSubstances, shippedSimaProSpelling)
import SubstanceRegistry (Cas (..), readCas)
import Test.Hspec
import Types (BiosphereFlow (..), Compartment (..), Medium (..))

-- | The substance list SimaPro exports, in Windows-1252 with CRLF lines, as SimaPro writes it.
withList :: (SubstanceList -> Expectation) -> Expectation
withList check = do
    raw <- BS.readFile "test-data/simapro-substances.csv"
    either (expectationFailure . show) check (parseSimaProSubstances raw)

spec :: Spec
spec = do
    describe "a SimaPro substance list" substanceListSpec
    describe "SimaPro's spelling of each place" spellingSpec

spellingSpec :: Spec
spellingSpec = do
    it "reads each canonical place and SimaPro's word for it, an empty word meaning no subcompartment" $
        parseSimaProSpelling (BL8.pack "medium,subcompartment,simapro_subcompartment\nair,Urban air close to ground,high. pop.\nwater,unspecified,\nsoil,\"urban, non industrial\",\"urban, non industrial\"\n")
            `shouldBe` Right
                ( M.fromList
                    [ ((Air, Subcompartment "urban air close to ground"), "high. pop.")
                    , ((Water, Subcompartment "unspecified"), "")
                    , ((Soil, Subcompartment "urban, non industrial"), "urban, non industrial")
                    ]
                )

    -- Kept last in silence, a second word would move every flow of that place to it.
    it "refuses a place given two rows, naming it" $
        parseSimaProSpelling (BL8.pack "medium,subcompartment,simapro_subcompartment\nair,indoor,indoor\nair,Indoor,inside\n")
            `shouldSatisfy` either (T.isInfixOf "indoor") (const False)

    it "refuses a medium the flow model does not know, naming it" $
        parseSimaProSpelling (BL8.pack "medium,subcompartment,simapro_subcompartment\nspace,orbit,orbit\n")
            `shouldSatisfy` either (T.isInfixOf "space") (const False)

    it "keys each shipped word by a place the built-in compartment table keeps as it is, and each word leads back to it" $ do
        let compartments = either error id (buildCompartmentMapFromCSV (builtinContent BuiltinCompartments))
            placeOf medium sub = flowMediumSub compartments (BiosphereFlow UUID.nil "" UUID.nil M.empty CasAbsent Nothing (Just (Compartment medium (if T.null sub then Nothing else Just sub))))
            wrong =
                [ (medium, key, spelt)
                | ((medium, Subcompartment key), spelt) <- M.toList shippedSimaProSpelling
                , placeOf medium key /= (Just medium, Subcompartment key) || placeOf medium spelt /= (Just medium, Subcompartment key)
                ]
        wrong `shouldBe` []

    it "ships a word for the places SimaPro writes, and none for a place it has no word for" $ do
        M.lookup (Air, Subcompartment "urban air close to ground") shippedSimaProSpelling `shouldBe` Just "high. pop."
        M.lookup (Water, Subcompartment "surface water") shippedSimaProSpelling `shouldBe` Just "river"
        M.lookup (Waste, Subcompartment "unspecified") shippedSimaProSpelling `shouldBe` Just ""
        M.lookup (Soil, Subcompartment "non-agricultural") shippedSimaProSpelling `shouldBe` Nothing

-- | A substance list of the lines given, after SimaPro's header.
listOf :: [BS.ByteString] -> Either T.Text SubstanceList
listOf body = parseSimaProSubstances (BS.intercalate "\n" (["{SimaPro 10.3}", "{CSV separator: Semicolon}", ""] <> body))

substanceListSpec :: Spec
substanceListSpec = do
    -- One sentence per block would push every other warning of the export out of its header.
    it "counts the rows of every section of one name together" $
        fmap slUnread (listOf ["Process", "a;b", "End", "", "Process", "c;d", "e;f", "End", "", "Airborne emissions", "Lead;kg;", "End"])
            `shouldBe` Right [UnreadSection "Process" 3]

    -- A file whose rows use another separator than its header names would give an empty list, and every flow its source name.
    it "refuses a row of a medium's section that does not split into a name and a unit, naming the section" $
        listOf ["Airborne emissions", "Lead,kg,", "End"]
            `shouldSatisfy` either (T.isInfixOf "Airborne emissions") (const False)

    it "reads a substance's name, unit, CAS number and the medium its section gives" $
        withList $ \list ->
            find ((== "Water, cooling, unspecified natural origin, AT") . ssName) (slSubstances list)
                `shouldBe` Just (SimaProSubstance "Water, cooling, unspecified natural origin, AT" "m3" (readCas "007732-18-5") NaturalResource)

    it "reads an empty CAS column as no CAS number" $
        withList $ \list ->
            fmap ssCAS (find ((== "Gravel, in ground") . ssName) (slSubstances list)) `shouldBe` Just CasAbsent

    it "reads a name written in Windows-1252 as the text it spells" $
        withList $ \list ->
            fmap ssMedium (find ((== "Méthyl test") . ssName) (slSubstances list)) `shouldBe` Just Air

    it "files waste, social, economic and non-material rows under their own medium" $
        withList $ \list ->
            [(ssName s, ssMedium s) | s <- slSubstances list, ssMedium s `elem` [Waste, Social, Economic, Immaterial]]
                `shouldBe` [("Waste, unspecified", Waste), ("Child labour", Social), ("Value added", Economic), ("Noise, road", Immaterial)]

    it "says which sections it could not read, and files none of their rows under a medium" $
        withList $ \list -> do
            slUnread list `shouldBe` [UnreadSection "Odd things" 1]
            find ((== "Something odd") . ssName) (slSubstances list) `shouldBe` Nothing

    it "passes over the units and quantities a SimaPro file declares, which are no substances" $
        fmap slUnread (parseSimaProSubstances "{SimaPro 10.3.0.1}\r\n{CSV separator: Semicolon}\r\n\r\nQuantities\r\nMass;Yes\r\n\r\nEnd\r\n\r\nUnits\r\nkg;Mass;1;kg\r\n\r\nEnd\r\n")
            `shouldBe` Right []

    it "reads a list separated by semicolons" $
        fmap slSubstances (parseSimaProSubstances "{SimaPro 10.3.0.1}\r\n{CSV separator: Semicolon}\r\n\r\nAirborne emissions\r\nMethane, fossil;kg;000074-82-8;\r\n\r\nEnd\r\n")
            `shouldBe` Right [SimaProSubstance "Methane, fossil" "kg" (readCas "000074-82-8") Air]

    it "refuses a file SimaPro did not write" $
        parseSimaProSubstances "name,unit\r\nMethane,kg\r\n" `shouldSatisfy` either (const True) (const False)
