{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

{- | Tests for the export dispatcher ('Database.Export.serializeDatabase').

The dispatcher is the single entry point the CLI and HTTP handler use to turn an
in-memory 'Database' into bytes. It must: wire every writable format, fail loudly
(never emit empty bytes) for the formats with no writer, and propagate a writer's
own export-guard 'Left' rather than swallow it.
-}
module ExportSpec (spec) where

import Codec.Archive.Zip (fromEntry, toArchive, zEntries)
import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Either (fromRight, isLeft, isRight)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day, fromGregorian)
import qualified Data.UUID as UUID
import Database.ExportNote (ExportNote (..), NoteLevel (..), noteLines)
import OlcaSchema.ProductKey (OpenLcaProduct (..))
import SubstanceRegistry (Cas (..), readCas)
import Test.Hspec

import Builtin (BuiltinTable (BuiltinCompartments), builtinContent)
import qualified Database as DB
import Database.Export (Beyond (..), Exported (..), ExportedAs (..), MethodExportFormat (..), ProductIdentity (..), bytesOf, namedAfterLinks, ownProductsAsOpenLca, serializeDatabase, serializeMethodCollection)
import Database.ExportSupplier (Dependencies (..), Elsewhere (..), noDependencies)
import Database.FlowRenaming (Decision (..), RenamingTables (..), ReportRow (..), renameContext)
import Database.FlowTarget (FlowTarget (..), Subcompartments (..), flowTargetFromSimaPro, simaProFlowId)
import Database.Upload (DatabaseFormat (..))
import qualified ILCD.Writer as ILCD
import qualified Method.Types as MT
import SimaPro.Parser (SimaProFile (..), parseSimaProCSV)
import SimaPro.Substances (SimaProSubstance (..), SubstanceList (..), shippedSimaProSpelling)
import SynonymDB (emptySynonymDB)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Types
import UnitConversion (UnitConfig, buildFromCSV, defaultUnitConfig)

spec :: Spec
spec = describe "Database.Export dispatcher" $ do
    it "serializes a simple database to every writable format" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        forM_ [SimaProCSV, EcoSpold1, EcoSpold2, ILCDProcess, BrightwayExcel, OpenLcaPackage] $ \fmt ->
            case serializeDatabase (tablesOf defaultUnitConfig) exportDay fmt M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) db of
                Left err -> expectationFailure (show fmt <> ": " <> T.unpack err)
                Right (Exported (bytesOf -> bytes) _warnings _) -> BL.null bytes `shouldBe` False

    it "leaves out a text that is not a CAS number, and says so, in every writable format" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        let stating cas = db{dbBioFlows = M.map (\f -> f{bfCAS = readCas cas}) (dbBioFlows db)}
            notes fmt cas = case serializeDatabase (tablesOf defaultUnitConfig) exportDay fmt M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) (stating cas) of
                Left err -> [err]
                Right (Exported _ said _) -> filter ("in place of a CAS number" `T.isInfixOf`) (map noteLines said)
        forM_ [SimaProCSV, EcoSpold1, EcoSpold2, ILCDProcess, BrightwayExcel, OpenLcaPackage] $ \fmt -> do
            (fmt, map (T.isInfixOf "124-38-8") (notes fmt "124-38-8")) `shouldBe` (fmt, [True])
            (fmt, notes fmt "124-38-9") `shouldBe` (fmt, [])
        let written = either T.unpack (BLC.unpack . bytesOf . exBytes) (serializeDatabase (tablesOf defaultUnitConfig) exportDay EcoSpold1 M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) (stating "124-38-8"))
        written `shouldSatisfy` not . isInfixOf "124-38-8"

    it "says a quality rating has no place in a format without one, and writes the rest unchanged" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        let rated = db{dbActivities = fmap (\a -> a{activityQuality = noQualityRating{qrInventoryPrecision = gradeFromHalves 5}}) (dbActivities db)}
            exported fmt = serializeDatabase (tablesOf defaultUnitConfig) exportDay fmt M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty)
            notes fmt d = either (pure . (,0)) (\e -> [(enSentence n, enCount n) | n <- exWarnings e, "has no place for" `T.isInfixOf` enSentence n]) (exported fmt d)
        forM_ [SimaProCSV, EcoSpold1, EcoSpold2, OpenLcaPackage] $ \fmt -> do
            (fmt, map snd (notes fmt rated)) `shouldBe` (fmt, [length (dbActivities db)])
            (fmt, notes fmt db) `shouldBe` (fmt, [])
        forM_ [ILCDProcess, BrightwayExcel] $ \fmt ->
            (fmt, notes fmt rated) `shouldBe` (fmt, [])
        forM_ [SimaProCSV, EcoSpold2] $ \fmt ->
            (fmt, fmap (bytesOf . exBytes) (exported fmt rated)) `shouldBe` (fmt, fmap (bytesOf . exBytes) (exported fmt db))

    it "says nothing of a wrong CAS number on a flow no process exchanges, which the file does not hold" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        let idleId = UUID.fromWords 9 9 9 9
            idle = (snd (M.findMin (dbBioFlows db))){bfId = idleId, bfName = "Idle flow", bfCAS = readCas "0"}
            withIdle = db{dbBioFlows = M.insert idleId idle (dbBioFlows db)}
            notes fmt = case serializeDatabase (tablesOf defaultUnitConfig) exportDay fmt M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) withIdle of
                Left err -> [err]
                Right (Exported _ said _) -> filter ("in place of a CAS number" `T.isInfixOf`) (map noteLines said)
        forM_ [EcoSpold2, ILCDProcess, BrightwayExcel, OpenLcaPackage] $ \fmt ->
            (fmt, notes fmt) `shouldBe` (fmt, [])

    -- Suppliers that could not be worked out stop only the formats naming them.
    it "exports the formats pointing at a supplier when the suppliers could not be named" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        let unnamed fmt = serializeDatabase (tablesOf defaultUnitConfig) exportDay fmt M.empty (Left "its supplier is not loaded") (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) db
        forM_ [EcoSpold2, OpenLcaPackage] $ \fmt -> unnamed fmt `shouldSatisfy` isRight
        forM_ [SimaProCSV, EcoSpold1, ILCDProcess, BrightwayExcel] $ \fmt -> unnamed fmt `shouldSatisfy` isLeft

    it "writes a SimaPro file in SimaPro's words for the places the compartment table it is given knows" $ do
        db <- buildFixture (Compartment Air (Just "beside the chimney"))
        let ours = either error id (MT.buildCompartmentMapFromCSV (BLC.pack "a,b,c,d,e,f,kind\nair,beside the chimney,,air,urban air close to ground,\n"))
        case serializeDatabase (tablesOf defaultUnitConfig){rtCompartments = ours} exportDay SimaProCSV M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) db of
            Left err -> expectationFailure (T.unpack err)
            Right (Exported (bytesOf -> bytes) _ _) -> BLC.unpack bytes `shouldSatisfy` isInfixOf ";high. pop.;"

    it "states in the renaming report the place a SimaPro file writes" $ do
        db <- buildFixture (Compartment Air (Just "urban air close to ground"))
        let co2 = head (M.elems (dbBioFlows db))
            target = FlowTarget{ftName = "method", ftFlows = [co2{bfName = "Carbon dioxide, fossil"}], ftUnits = dbUnits db, ftLeftOut = [], ftSubcompartments = AtTheirPlace, ftFactors = M.empty}
        case serializeDatabase (tablesOf defaultUnitConfig) exportDay SimaProCSV M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond (Just (pure (renameContext (tablesOf defaultUnitConfig) target))) Nothing) Nothing M.empty) db of
            Left err -> expectationFailure (T.unpack err)
            Right (Exported _ _ report) -> fmap (map (\r -> case rrDecision r of Renamed{rnTarget = t} -> bfCompartment t; Kept _ -> Nothing)) report `shouldBe` Just [Just (Compartment Air (Just "high. pop."))]

    it "renames a flow named with its place only into a format that writes that place on its lines" $ do
        fixture <- buildFixture (Compartment Air (Just "unspecified"))
        let db = fixture{dbBioFlows = M.map (\f -> f{bfName = "Carbon dioxide, FR"}) (dbBioFlows fixture)}
            co2 = head (M.elems (dbBioFlows db))
            target = FlowTarget{ftName = "list", ftFlows = [co2{bfId = UUID.nil, bfName = "Carbon dioxide"}], ftUnits = dbUnits db, ftLeftOut = [], ftSubcompartments = AtTheirPlace, ftFactors = M.empty}
            decided fmt = case serializeDatabase (tablesOf defaultUnitConfig) exportDay fmt M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond (Just (pure (renameContext (tablesOf defaultUnitConfig) target))) Nothing) Nothing M.empty) db of
                Left err -> Left err
                Right (Exported _ _ report) -> Right (fmap (map (\r -> case rrDecision r of Renamed{rnNamePlace = p} -> p; Kept _ -> Nothing)) report)
        map decided [ILCDProcess, OpenLcaPackage, BrightwayExcel, EcoSpold1, EcoSpold2, SimaProCSV]
            `shouldBe` map Right [Just [Just "FR"], Just [Just "FR"], Just [Just "FR"], Just [Nothing], Just [Nothing], Just [Nothing]]

    it "names a Brightway workbook after the database it exports" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        case serializeDatabase (tablesOf defaultUnitConfig) exportDay BrightwayExcel M.empty (Right noDependencies) (ExportedAs "Kitchen inventory" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) db of
            Left err -> expectationFailure (T.unpack err)
            Right (Exported (bytesOf -> bytes) _ _) -> do
                let sheets = BL.concat [fromEntry e | e <- zEntries (toArchive bytes)]
                BLC.unpack sheets `shouldSatisfy` isInfixOf ">Kitchen inventory<"
                BLC.unpack sheets `shouldNotSatisfy` isInfixOf "exported-database"

    it "fails loudly for formats with no writer (never a silent empty file)" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        serializeDatabase (tablesOf defaultUnitConfig) exportDay OpenLcaImpactCategory M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) db `shouldSatisfy` isLeft
        serializeDatabase (tablesOf defaultUnitConfig) exportDay UnknownFormat M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) db `shouldSatisfy` isLeft

    it "writes each flow under its target's name, and says how many keep theirs" $ do
        db <- buildFixture (Compartment Air (Just "unspecified"))
        let co2 = head (M.elems (dbBioFlows db))
            into targets = serializeDatabase (tablesOf defaultUnitConfig) exportDay SimaProCSV M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond (Just (pure (renameContext (RenamingTables defaultUnitConfig mempty mempty emptySynonymDB) FlowTarget{ftName = "list", ftFlows = targets, ftUnits = dbUnits db, ftLeftOut = [], ftSubcompartments = AtTheirPlace, ftFactors = M.empty}))) Nothing) Nothing M.empty) db
        case into [co2{bfName = "Carbon dioxide, fossil"}] of
            Left err -> expectationFailure (T.unpack err)
            Right (Exported (bytesOf -> bytes) said report) -> do
                BLC.unpack bytes `shouldSatisfy` isInfixOf "Carbon dioxide, fossil"
                fmap length report `shouldBe` Just 1
                map noteLines said `shouldSatisfy` (not . any (T.isInfixOf "keep their source names"))
        case into [co2{bfId = UUID.nil, bfName = "Methane"}] of
            Left err -> expectationFailure (T.unpack err)
            Right (Exported _ said _) -> said `shouldSatisfy` elem (ExportNote Unlinked "1 of 1 emissions and resources keep their source names: FLOW-RENAMING.csv says why." [] 0)

    it "writes a flow renamed after SimaPro's list at its place in SimaPro's words, under the identifier SimaPro's file read back gives it" $ do
        db <- buildFixture (Compartment Air (Just "high population density"))
        let compartments = either error id (MT.buildCompartmentMapFromCSV (builtinContent BuiltinCompartments))
            list = flowTargetFromSimaPro shippedSimaProSpelling "simapro" (SubstanceList [SimaProSubstance "Carbon dioxide" "kg" CasAbsent Air] [])
            tables = RenamingTables defaultUnitConfig mempty compartments emptySynonymDB
        case serializeDatabase (tablesOf defaultUnitConfig) exportDay SimaProCSV M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond (Just (pure (renameContext tables list))) Nothing) Nothing M.empty) db of
            Left err -> expectationFailure (T.unpack err)
            Right (Exported (bytesOf -> bytes) _ _) -> withSystemTempDirectory "simapro-round-trip" $ \dir -> do
                BL.writeFile (dir </> "exported.csv") bytes
                read' <- parseSimaProCSV defaultUnitConfig (dir </> "exported.csv")
                [(bfId f, bfCompartment f) | f <- M.elems (either (const M.empty) spfBioFlows read')]
                    `shouldBe` [(simaProFlowId "Carbon dioxide" Air (Just "high. pop."), Just (Compartment Air (Just "high. pop.")))]

    it "writes an exclusion row only to the format that reads the marker back" $ do
        -- Volca's own columnar CSV parses "!…" as an exception and must keep it,
        -- or a round-trip loses it and the category counts what it excepted.
        -- SimaPro has no such notion: the row would land as a characterized flow
        -- named "!Occupation, sea*": the sea counted at 1, the exception inverted.
        let mc = MT.MethodCollection [landOccupied] [] [] MT.noFlowUnits MT.noPackageFlows
            landOccupied =
                MT.Method
                    { MT.methodId = UUID.nil
                    , MT.methodName = "Land occupied"
                    , MT.methodDescription = Nothing
                    , MT.methodUnit = "m2a"
                    , MT.methodCategory = "Land occupied"
                    , MT.methodMethodology = Nothing
                    , MT.methodFactors = [mkFactor "Occupation, annual crop", mkFactor "!Occupation, sea*"]
                    }
            mkFactor name =
                MT.MethodCF
                    { MT.mcfFlowRef = UUID.nil
                    , MT.mcfFlowName = name
                    , MT.mcfDirection = MT.Input
                    , MT.mcfValue = 1.0
                    , MT.mcfCompartment = Just (MT.Compartment "natural resource" "" "")
                    , MT.mcfCAS = CasAbsent
                    , MT.mcfUnit = "m2a"
                    , MT.mcfConsumerLocation = Nothing
                    }
            written fmt = case serializeMethodCollection fmt "plain-indicators" mc of
                Left err -> T.unpack err
                Right (bytes, _warnings) -> T.unpack (TE.decodeUtf8 (BL.toStrict bytes))
        written MethodColumnarCSV `shouldSatisfy` isInfixOf "!Occupation, sea*"
        written MethodSimaProCSV `shouldSatisfy` (not . isInfixOf "!Occupation")
        written MethodSimaProCSV `shouldSatisfy` isInfixOf "Occupation, annual crop"

    it "propagates a writer's export-guard failure" $ do
        -- A "raw" emission compartment has no faithful SimaPro section, so the
        -- SimaPro writer's own guard rejects it; the dispatcher must surface that
        -- Left rather than emit a corrupt file.
        db <- buildFixture (Compartment NaturalResource Nothing)
        serializeDatabase (tablesOf defaultUnitConfig) exportDay SimaProCSV M.empty (Right noDependencies) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) db `shouldSatisfy` isLeft

    describe "a database that came from openLCA, written as an openLCA package" $
        it "names each product as openLCA does, on its process and on every line it supplies" $ do
            let key = UUID.fromWords 7 7 7 7
                gridded =
                    databaseOf
                        ( M.fromList
                            [ ((gridAct, gridProd), activityOf "grid" "GLO" "kWh" [techLine gridProd 1 kwhU ReferenceProduct ClaimByProduct "GLO" Nothing])
                            , ((spinAct, spinProd), activityOf "spinning" "GLO" "kg" [techLine spinProd 1 kgU ReferenceProduct ClaimByProduct "GLO" Nothing, (techLine gridProd 2 kwhU Input ClaimByProduct "GLO" Nothing){techActivityLinkId = Just gridAct}])
                            ]
                        )
                        [TechnosphereFlow gridProd "electricity" kwhU M.empty CasAbsent Nothing, TechnosphereFlow spinProd "yarn" kgU M.empty CasAbsent Nothing]
                renamed' = ownProductsAsOpenLca (M.fromList [((gridAct, gridProd), Proven key), ((spinAct, spinProd), Unkeyed)]) gridded
                flowsOf k = map exchangeFlowId . exchanges <$> M.lookup k (sdbActivities renamed')
            M.keys (sdbActivities renamed') `shouldMatchList` [(gridAct, key), (spinAct, spinProd)]
            flowsOf (gridAct, key) `shouldBe` Just [key]
            flowsOf (spinAct, spinProd) `shouldBe` Just [spinProd, key]
            tfName <$> M.lookup key (sdbTechFlows renamed') `shouldBe` Just "electricity"

    describe "an input linked to another database" $ do
        it "is written under the supplier's product and pointed at it, in the unit it was written in" $ do
            let (sdb, said) = namedAfterLinks energyUnits SignedReferences AsTheEngine (suppliers [(1, grid)]) [linkAt 1 gridAct 1 "MJ"] spinning
            (\ex -> (techFlowId ex, techActivityLinkId ex, techAmount ex, techUnitId ex)) (lineAt 1 sdb)
                `shouldBe` (gridProd, Just gridAct, 33.336, mjU)
            fmap (\f -> (tfName f, tfUnitId f)) (M.lookup gridProd (sdbTechFlows sdb)) `shouldBe` Just ("Electricity, medium voltage, at grid", mjU)
            said `shouldBe` []

        it "names the product as openLCA does for an openLCA package, the supplier's database having come from openLCA" $ do
            let key = UUID.fromWords 7 7 7 7
                named identity known = techFlowId (lineAt 1 (fst (namedAfterLinks energyUnits SignedReferences identity (suppliers [(1, grid{elOpenLcaProduct = known})]) [linkAt 1 gridAct 1 "MJ"] spinning)))
            named AsOpenLca (Just (Proven key)) `shouldBe` key
            named AsOpenLca (Just (Assumed key)) `shouldBe` key
            named AsOpenLca (Just Unkeyed) `shouldBe` gridProd
            named AsTheEngine (Just (Proven key)) `shouldBe` gridProd

        it "is written in the unit its supplier makes the product in, where the table converts to it" $ do
            let (sdb, said) = namedAfterLinks energyUnits SignedReferences AsTheEngine (suppliers [(1, grid{elUnit = "kWh"})]) [linkAt 1 gridAct 1 "MJ"] spinning
            (\ex -> (round (techAmount ex * 1e6) :: Integer, techUnitId ex)) (lineAt 1 sdb) `shouldBe` (9260000, kwhU)
            fmap tfUnitId (M.lookup gridProd (sdbTechFlows sdb)) `shouldBe` Just kwhU
            said `shouldBe` []

        it "is written in its supplier's spelling of a unit the table converts at 1" $ do
            let spellings = either (error . T.unpack) id (buildFromCSV (BLC.pack "name,dimension,factor\nkg,mass,1.0\nMJ,energy,1.0\nmegajoule,energy,1.0\n"))
                (sdb, _) = namedAfterLinks spellings SignedReferences AsTheEngine (suppliers [(1, grid{elUnit = "megajoule"})]) [linkAt 1 gridAct 1 "MJ"] spinning
                line = lineAt 1 sdb
            (techAmount line, unitName <$> M.lookup (techUnitId line) (sdbUnits sdb)) `shouldBe` (33.336, Just "megajoule")

        it "is written in the link's unit when a relink bridged two measures, and says its formula is dropped" $ do
            let (sdb, said) = namedAfterLinks energyUnits SignedReferences AsTheEngine (suppliers [(1, grid)]) [linkAt 1 gridAct 0.5 "kg"] spinning
            (\ex -> (techAmount ex, techUnitId ex, isNothing (techFormula ex))) (lineAt 1 sdb) `shouldBe` (16.668, kgU, True)
            said `shouldSatisfy` any (T.isInfixOf "formula")

        it "is written converted when a relink row stated a ratio between units the table reads as one" $ do
            -- 0.599 MJ of cold per MJ of heat: the link asks 1 / 0.599 MJ of the supplier per MJ written.
            let (sdb, said) = namedAfterLinks energyUnits SignedReferences AsTheEngine (suppliers [(1, grid)]) [linkAt 1 gridAct (1 / 0.599) "MJ"] spinning
            (\ex -> (round (techAmount ex * 1e6) :: Integer, techUnitId ex, isNothing (techFormula ex))) (lineAt 1 sdb) `shouldBe` (55652755, mjU, True)
            said `shouldSatisfy` any (T.isInfixOf "formula")

        it "changes sign, and says its formula is dropped, when the format reads a line sent to a treatment the other way" $ do
            let treatment = grid{elReferenceSign = NegativeReference}
                (positive, said) = namedAfterLinks energyUnits PositiveReferences AsTheEngine (suppliers [(1, treatment)]) [linkAt 1 gridAct 1 "MJ"] spinning
                (signed, _) = namedAfterLinks energyUnits SignedReferences AsTheEngine (suppliers [(1, treatment)]) [linkAt 1 gridAct 1 "MJ"] spinning
            (\ex -> (techAmount ex, isNothing (techFormula ex))) (lineAt 1 positive) `shouldBe` (-33.336, True)
            said `shouldSatisfy` any (T.isInfixOf "opposite sign")
            techAmount (lineAt 1 signed) `shouldBe` 33.336

        it "is written turned, and says its formula is dropped, when a relink mapping turned it" $ do
            -- A mapping row's direction: the link asks the supplier for -1 per unit written.
            let (signed, said) = namedAfterLinks energyUnits SignedReferences AsTheEngine (suppliers [(1, grid)]) [linkAt 1 gridAct (-1) "MJ"] spinning
                (positive, _) = namedAfterLinks energyUnits PositiveReferences AsTheEngine (suppliers [(1, grid)]) [linkAt 1 gridAct (-1) "MJ"] spinning
            (\ex -> (techAmount ex, isNothing (techFormula ex))) (lineAt 1 signed) `shouldBe` (-33.336, True)
            said `shouldSatisfy` any (T.isInfixOf "opposite sign")
            techAmount (lineAt 1 positive) `shouldBe` (-33.336)

        it "takes the supplier of its own link when two lines of one product have two" $ do
            let (sdb, _) = namedAfterLinks energyUnits SignedReferences AsTheEngine (suppliers [(1, grid), (2, grid)]) [linkAt 1 gridAct 1 "MJ", linkAt 2 otherAct 1 "MJ"] spinning
            fmap techActivityLinkId (lookupLine 1 sdb) `shouldBe` Just (Just gridAct)
            fmap techActivityLinkId (lookupLine 2 sdb) `shouldBe` Just (Just otherAct)

        it "is written as its source named it, and said, when its suppliers could not be worked out" $ do
            linked <- linkedSpinning
            case serializeDatabase (tablesOf energyUnits) exportDay EcoSpold2 M.empty (Left "its supplier is not loaded") (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) linked of
                Left err -> expectationFailure (T.unpack err)
                Right (Exported _ said _) -> map noteLines said `shouldSatisfy` any (T.isInfixOf "as their source named them")

        it "exports to the formats that name or point at a supplier, two lines in MJ and kWh on one supplier included" $ do
            linked <- linkedSpinning
            let deps = Right (suppliers [(1, grid), (2, grid)])
            forM_ [SimaProCSV, EcoSpold2, BrightwayExcel, OpenLcaPackage, ILCDProcess] $ \fmt ->
                case serializeDatabase (tablesOf energyUnits) exportDay fmt M.empty deps (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) linked of
                    Left err -> expectationFailure (show fmt <> ": " <> T.unpack err)
                    Right _ -> pure ()
            let simapro = fmap (\(Exported (bytesOf -> bytes) _ _) -> BLC.unpack bytes) (serializeDatabase (tablesOf energyUnits) exportDay SimaProCSV M.empty deps (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) linked)
            fromRight "" simapro `shouldSatisfy` isInfixOf "Electricity, medium voltage, at grid {RER}| Electricity, medium voltage, at grid |"
            fromRight "" simapro `shouldSatisfy` (not . isInfixOf "market group for electricity")

        -- A reader holding the supplier's database beside the file links each
        -- such line there by name, unit and place, and only if no dataset of
        -- the file carries its number. Two lines of one supplier, both in its
        -- unit, carry one number, which names one flow: they are one line of
        -- their total.
        it "writes for EcoSpold 1 the lines of one supplier under its name, place and unit, numbered as no dataset of the file, as one line" $ do
            linked <- linkedSpinning
            case serializeDatabase (tablesOf energyUnits) exportDay EcoSpold1 M.empty (Right (suppliers [(1, gridInKwh), (2, gridInKwh)])) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) linked of
                Left err -> expectationFailure (T.unpack err)
                Right (Exported (bytesOf -> bytes) said _) -> do
                    let bought = filter (isInfixOf "name=\"Electricity, medium voltage, at grid\"") (lines (BLC.unpack bytes))
                    length bought `shouldBe` 1
                    bought `shouldSatisfy` all (\l -> all (`isInfixOf` l) ["location=\"RER\"", "unit=\"kWh\"", "meanValue=\"10.26\""] && not ("number=\"1\"" `isInfixOf` l))
                    map noteLines said `shouldSatisfy` any (T.isInfixOf "one line of their total")

        it "writes for EcoSpold 1 the lines of two suppliers of one product as two lines, each under its supplier's name" $ do
            consumer <- built spinning
            let linked = consumer{dbCrossDBLinks = [linkAt 1 gridAct 1 "MJ", linkAt 2 otherAct 3.6 "MJ"]}
                hydro = gridInKwh{elActivity = "Electricity, medium voltage, from hydro"}
            case serializeDatabase (tablesOf energyUnits) exportDay EcoSpold1 M.empty (Right (suppliers [(1, gridInKwh), (2, hydro)])) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) linked of
                Left err -> expectationFailure (T.unpack err)
                Right (Exported (bytesOf -> bytes) _ _) -> do
                    let bought name = filter (isInfixOf ("name=\"" <> name <> "\"")) (lines (BLC.unpack bytes))
                    (bought "Electricity, medium voltage, at grid", bought "Electricity, medium voltage, from hydro") `shouldSatisfy` \(grid', hydro') ->
                        map (isInfixOf "meanValue=\"9.26\"") grid' == [True] && map (isInfixOf "meanValue=\"1.0\"") hydro' == [True]

        -- A reader linking by name tells the supplier from another activity
        -- making its product at its place by the activity's name.
        it "writes for EcoSpold 1 a line whose supplier's product another activity makes at the same place" $ do
            linked <- linkedSpinning
            let twinned = gridInKwh{elTwins = ["Electricity, medium voltage, production mix"]}
            serializeDatabase (tablesOf energyUnits) exportDay EcoSpold1 M.empty (Right (suppliers [(1, twinned), (2, twinned)])) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) linked `shouldSatisfy` isRight

        forM_
            [ ("states no location", gridInKwh{elLocation = ""}, "states no location")
            , ("makes another product under the same name and place", gridInKwh{elNamesakes = ["Heat, at grid"]}, "also makes \"Heat, at grid\"")
            , ("has the name of a dataset of the file", gridInKwh{elActivity = "Spinning"}, "has the name of a dataset of the file")
            , ("makes it in a unit not known", grid, "is not known")
            , ("makes it in a unit the line does not convert to", gridInKwh{elUnit = "kg"}, "does not convert to the kg")
            ]
            $ \(why, supplier, said) ->
                it ("refuses for EcoSpold 1 a line whose supplier " <> why) $ do
                    linked <- linkedSpinning
                    case serializeDatabase (tablesOf energyUnits) exportDay EcoSpold1 M.empty (Right (suppliers [(1, supplier), (2, supplier)])) (ExportedAs "exported" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty) linked of
                        Left err -> T.unpack err `shouldSatisfy` isInfixOf said
                        Right _ -> expectationFailure "exported"

        it "puts a line in kWh of a flow in MJ in MJ for ILCD, whose exchanges have only their flow's unit" $
            fmap marketLines (ILCD.inFlowUnits energyUnits spinning) `shouldBe` Right [(33.336, mjU), (3.6, mjU)]

        it "multiplies the formula of a line it puts in MJ by what a kWh is worth there, and states a named one as its number" $ do
            let computed name ex = if exchangeUnitId ex == kwhU then withFormula (Just (ExchangeFormula name "power")) ex else ex
                with name = spinning{sdbActivities = M.map (\act -> act{activityLines = packExchanges (map (computed name) (exchanges act))}) (sdbActivities spinning)}
                kwhFormulas db = [efText f | act <- M.elems (sdbActivities db), ex <- exchanges act, exchangeFlowId ex == marketFlow, exchangeAmount ex == 3.6, Just f <- [exchangeFormula ex]]
            fmap kwhFormulas (ILCD.inFlowUnits energyUnits (with Nothing)) `shouldBe` Right ["power * 3.6"]
            fmap kwhFormulas (ILCD.inFlowUnits energyUnits (with (Just "power_line"))) `shouldBe` Right ["3.6"]

        it "refuses for ILCD a line whose unit does not convert to its flow's" $ do
            let inKg ex = if exchangeUnitId ex == kwhU then ex{techUnitId = kgU} else ex
                weighed = spinning{sdbActivities = M.map (\act -> act{activityLines = packExchanges (map inKg (exchanges act))}) (sdbActivities spinning)}
            fmap marketLines (ILCD.inFlowUnits energyUnits weighed) `shouldSatisfy` isLeft

{- | One activity: a reference product and a single biosphere emission whose
compartment is @comp@ (air for the all-formats case, "raw" for the guard case).
-}
buildFixture :: Compartment -> IO Database
buildFixture comp = do
    r <-
        DB.buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = M.singleton (actU, prodU) act
                , sdbTechFlows = M.singleton prodU (TechnosphereFlow prodU "product" unitU M.empty CasAbsent Nothing)
                , sdbBioFlows = M.singleton co2U (BiosphereFlow co2U "Carbon dioxide" unitU M.empty CasAbsent Nothing (Just comp))
                , sdbWasteFlows = M.empty
                , sdbUnits = M.singleton unitU (Unit unitU "kg" "kg" "")
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . ("buildDatabaseWithMatrices: " <>) . T.unpack) pure r
  where
    actU, prodU, co2U, unitU :: UUID
    actU = read "eeeeeeee-0000-4000-8000-000000000001"
    prodU = read "eeeeeeee-0000-4000-8000-0000000000a1"
    co2U = read "eeeeeeee-0000-4000-8000-0000000000c1"
    unitU = read "22222222-0000-4000-8000-000000000099"
    act =
        Activity
            "maker"
            []
            []
            M.empty
            M.empty
            "GLO"
            LocationDeclared
            "kg"
            ( packExchanges
                [ TechnosphereExchange prodU 1.0 unitU ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
                , BiosphereExchange co2U 0.5 unitU Emission "" Nothing Nothing Nothing Nothing
                ]
            )
            M.empty
            Nothing
            Nothing
            Nothing
            noDates
            noEdition
            noQualityRating

-- | A UnitConfig that knows kg and two energy units; the shipped default knows no energy.
energyUnits :: UnitConfig
energyUnits = either (error . T.unpack) id (buildFromCSV (BLC.pack "name,dimension,factor\nkg,mass,1.0\nMJ,energy,1.0\nkWh,energy,3.6\n"))

kgU, mjU, kwhU, spinAct, spinProd, marketFlow, gridAct, gridProd, otherAct :: UUID
kgU = read "33333333-0000-4000-8000-000000000001"
mjU = read "33333333-0000-4000-8000-000000000002"
kwhU = read "33333333-0000-4000-8000-000000000003"
spinAct = read "33333333-0000-4000-8000-0000000000a1"
spinProd = read "33333333-0000-4000-8000-0000000000a2"
marketFlow = read "33333333-0000-4000-8000-0000000000a3"
gridAct = read "33333333-0000-4000-8000-0000000000b1"
gridProd = read "33333333-0000-4000-8000-0000000000b2"
otherAct = read "33333333-0000-4000-8000-0000000000b3"

unitsOf :: M.Map UUID Unit
unitsOf = M.fromList [(u, Unit u n n "") | (u, n) <- [(kgU, "kg"), (mjU, "MJ"), (kwhU, "kWh")]]

techLine :: UUID -> Double -> UUID -> TechRole -> SupplierClaim -> ExchangeLocation -> Maybe ExchangeFormula -> Exchange
techLine flow amount unit role claim loc formula =
    TechnosphereExchange
        { techFlowId = flow
        , techAmount = amount
        , techUnitId = unit
        , techRole = role
        , techActivityLinkId = Nothing
        , techSupplierClaim = claim
        , techLocation = loc
        , techComment = Nothing
        , techPedigree = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techFormula = formula
        , techSpread = Nothing
        }

activityOf :: Text -> Text -> Text -> [Exchange] -> Activity
activityOf name loc unit lines' = Activity name [] [] M.empty M.empty loc LocationDeclared unit (packExchanges lines') M.empty Nothing Nothing Nothing noDates noEdition noQualityRating

databaseOf :: M.Map (UUID, UUID) Activity -> [TechnosphereFlow] -> SimpleDatabase
databaseOf acts flows =
    SimpleDatabase
        { sdbActivities = acts
        , sdbTechFlows = M.fromList [(tfId f, f) | f <- flows]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = unitsOf
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

{- | A spinning step buying electricity under the name its source gave it: 33.336
MJ through a formula at position 1, and 1 kWh at position 2.
-}
spinning :: SimpleDatabase
spinning =
    databaseOf
        ( M.singleton
            (spinAct, spinProd)
            ( activityOf
                "spinning"
                "GLO"
                "kg"
                [ techLine spinProd 1 kgU ReferenceProduct ClaimByProduct "GLO" Nothing
                , techLine marketFlow 33.336 mjU Input (ClaimByName "market group for electricity, medium voltage") "GLO" (Just (ExchangeFormula Nothing "33.336"))
                , techLine marketFlow 1 kwhU Input (ClaimByName "market group for electricity, medium voltage") "GLO" Nothing
                ]
            )
        )
        [ TechnosphereFlow spinProd "yarn" kgU M.empty CasAbsent Nothing
        , TechnosphereFlow marketFlow "market group for electricity, medium voltage" mjU M.empty CasAbsent Nothing
        ]

-- | The amount and unit of each line of the market flow, in order.
marketLines :: SimpleDatabase -> [(Double, UUID.UUID)]
marketLines db = [(exchangeAmount ex, exchangeUnitId ex) | act <- M.elems (sdbActivities db), ex <- exchanges act, exchangeFlowId ex == marketFlow]

grid :: Elsewhere
grid = Elsewhere{elDatabase = "grid", elActivity = "Electricity, medium voltage, at grid", elLocation = "RER", elReferenceSign = PositiveReference, elTwins = [], elUnit = "", elNamesakes = [], elOpenLcaProduct = Nothing}

-- | The grid as a loaded database states it: making its product in kWh.
gridInKwh :: Elsewhere
gridInKwh = grid{elUnit = "kWh"}

-- | The suppliers of the spinning lines at these positions.
suppliers :: [(Int, Elsewhere)] -> Dependencies
suppliers found = Dependencies (M.fromList [((spinAct, spinProd, position), e) | (position, e) <- found])

-- | The spinning step built, its MJ and kWh lines linked to the grid.
linkedSpinning :: IO Database
linkedSpinning = do
    consumer <- built spinning
    pure consumer{dbCrossDBLinks = [linkAt 1 gridAct 1 "MJ", linkAt 2 gridAct 3.6 "MJ"]}

-- | The link a relink records for the spinning line at a position.
linkAt :: Int -> UUID -> Double -> Text -> CrossDBLink
linkAt position supplier factor unit =
    CrossDBLink
        { cdlConsumerActUUID = spinAct
        , cdlConsumerProdUUID = spinProd
        , cdlConsumerFlowId = marketFlow
        , cdlSupplierActUUID = supplier
        , cdlSupplierProdUUID = gridProd
        , cdlCoefficient = factor
        , cdlExchangeUnit = unit
        , cdlFlowName = "Electricity, medium voltage, at grid"
        , cdlLocation = "RER"
        , cdlSourceDatabase = "grid"
        , cdlTiedAlternatives = []
        , cdlAnswers = Just AnsweredExchange{aePosition = position, aeFactor = factor}
        }

lookupLine :: Int -> SimpleDatabase -> Maybe Exchange
lookupLine position sdb = do
    act <- M.lookup (spinAct, spinProd) (sdbActivities sdb)
    case drop position (exchanges act) of
        ex : _ -> Just ex
        [] -> Nothing

lineAt :: Int -> SimpleDatabase -> Exchange
lineAt position = fromMaybe (error "no such line") . lookupLine position

built :: SimpleDatabase -> IO Database
built sdb = DB.buildDatabaseWithMatrices (BuildInputs energyUnits mempty ReadDeclared []) sdb >>= either (fail . T.unpack) pure

-- | The day every export of this spec is made on, so its output does not move with the clock.
exportDay :: Day
exportDay = fromGregorian 2026 11 25

-- | The tables an export reads: these units, and the compartment table the binary carries.
tablesOf :: UnitConfig -> RenamingTables
tablesOf units = RenamingTables units mempty (either error id (MT.buildCompartmentMapFromCSV (builtinContent BuiltinCompartments))) emptySynonymDB
