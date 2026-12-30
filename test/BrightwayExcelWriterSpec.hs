{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Round-trip tests for the Brightway Excel (.xlsx) /writer/, the inverse of
"BrightwayExcel.Parser".

The fixture 'SimpleDatabase' is built in Haskell using the very UUID generators
the parser feeds its flows/units/activities through ('generateFlowUUID',
'generateUnitUUID', 'generateActivityUUID'), so @parse (write D)@ reconstructs
the same identities: no committed binary fixture, and no dependence on the
cross-database link pass (technosphere links are left @nil@, exactly the state
the parser produces for a freshly imported workbook).

Three contracts are proven:

  (a) /logical-cell idempotence/: re-exporting the parsed content yields the
      same worksheet rows. Byte identity is not attempted (zip metadata is
      volatile); we compare the parsed-then-rewritten logical cells.
  (b) /semantic round-trip/: @parse (write D)@ is structurally equal to @D@,
      order-insensitively (activities, exchanges, flows, units).
  (c) /score equivalence/: the biosphere inventory of a sample activity is
      preserved across the round-trip, within tolerance, using the engine's
      matrix solver.
-}
module BrightwayExcelWriterSpec (spec) where

import BrightwayExcel.Parser (Workbook (..), parseBrightwayExcel)
import BrightwayExcel.Writer (
    Cell (..),
    Fitted (..),
    WriterConfig (..),
    checkBrightwayExportable,
    checkSheetFits,
    defaultWriterConfig,
    fitted,
    formatAmount,
    renderCategories,
    renderWorkbook,
    renderWorkbookWithWarnings,
    sheetRows,
    wasteManifest,
 )
import Codec.Archive.Zip (filesInArchive, toArchive)
import Control.Monad ((>=>))
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft, isRight)
import Data.List (find, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import qualified Data.UUID as UUID
import Database (buildDatabaseWithMatrices)
import Database.ActivityEntry (statedEntries)
import Database.ExportNote (ExportNote (..))
import Database.ExportSupplier (noDependencies)
import Database.Loader (getReferenceProductUUID, loadDatabase)
import Database.RecipeFile (SupplierHome (..))
import Matrix (computeInventoryMatrix)
import SimaPro.Parser (generateActivityUUID, generateFlowUUID, generateUnitUUID)
import SubstanceRegistry (Cas (..), readCas)
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import Test.Hspec
import TestHelpers (documentedBy, everySection, spreadEveryLine, statedSpreads)
import Types
import UnitConversion (UnitConfig, buildFromCSV, defaultUnitConfig)

spec :: Spec
spec = describe "BrightwayExcel.Writer" $ do
    describe "checkSheetFits" $
        it "takes the 1 048 576 rows a sheet holds and refuses one more" $ do
            checkSheetFits (replicate 1048576 []) `shouldBe` Right ()
            checkSheetFits (replicate 1048577 []) `shouldSatisfy` isLeft

    describe "formatAmount" $ do
        it "prints integers without a decimal point" $
            formatAmount 1 `shouldBe` "1"
        it "prints fractions with full precision" $
            formatAmount 8.5 `shouldBe` "8.5"
        it "renders a small magnitude as fixed-point that re-parses exactly" $ do
            -- show 3.3e-20 emits scientific notation the parser's TR.double
            -- re-reads lossily; fixed-point keeps it value-identical end to end.
            T.isInfixOf "e" (formatAmount 3.3e-20) `shouldBe` False
            TR.double (formatAmount 3.3e-20) `shouldBe` Right (3.3e-20, "")

    describe "renderCategories" $ do
        it "joins compartment and subcompartment with ::" $
            renderCategories (Just (Compartment NaturalResource (Just "in water")))
                `shouldBe` "natural resource::in water"
        it "emits the bare medium when there is no sub" $
            renderCategories (Just (Compartment Air Nothing)) `shouldBe` "air"
        -- Brightway writes an unspecified subcompartment as no subcompartment
        -- at all (biosphere3 holds ("air",)), so "air::unspecified" links to
        -- nothing there.
        it "emits the bare medium for an unspecified sub" $
            map (renderCategories . Just . Compartment Air . Just) ["unspecified", "(unspecified)", "Unspecified"]
                `shouldBe` ["air", "air", "air"]
        it "emits empty for no recorded compartment" $
            renderCategories Nothing `shouldBe` ""

    describe "package" $
        it "carries the OPC manifest every xlsx reader opens the archive through" $
            -- openpyxl (so bw2io, so Excel) resolves parts through
            -- [Content_Types].xml and fails with a bare KeyError without it;
            -- our own parser reads the sheet straight out of the zip and would
            -- never notice.
            case renderWorkbook defaultWriterConfig fixtureDb of
                Left err -> expectationFailure (T.unpack err)
                Right bytes ->
                    filesInArchive (toArchive bytes)
                        `shouldBe` [ "[Content_Types].xml"
                                   , "_rels/.rels"
                                   , "xl/workbook.xml"
                                   , "xl/_rels/workbook.xml.rels"
                                   , "xl/worksheets/sheet1.xml"
                                   ]

    describe "round-trip" $ do
        it "writes each line's distribution, which reads back around its amount" $ do
            let spread = spreadEveryLine fixtureDb
            parsed <- withWritten spread (parseBrightwayExcel defaultUnitConfig)
            statedSpreads spread `shouldSatisfy` (not . null)
            fmap (statedSpreads . rebuild) parsed `shouldBe` Right (statedSpreads spread)
        it "(b) parse (write D) is structurally equal to D" $
            withWritten fixtureDb $ \path -> do
                parseBrightwayExcel defaultUnitConfig path >>= \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed -> normalizeParsed parsed `shouldBe` expectedNormalized

        it "(a) re-exporting the parsed content yields the same logical cells" $
            withWritten fixtureDb $ \path -> do
                parseBrightwayExcel defaultUnitConfig path >>= \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed -> do
                        let db' = rebuild parsed
                        logicalCells db' `shouldBe` logicalCells fixtureDb

        it "brings each substance back with its CAS number" $ do
            let withCAS = fixtureDb{sdbBioFlows = M.map (\f -> f{bfCAS = readCas "000124-38-9"}) (sdbBioFlows fixtureDb)}
            withWritten withCAS $ \path -> do
                parseBrightwayExcel defaultUnitConfig path >>= \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed -> map bfCAS (M.elems (sdbBioFlows (rebuild parsed))) `shouldBe` [readCas "124-38-9"]

        it "(c) preserves a biosphere inventory amount across the round-trip" $
            withWritten fixtureDb $ \path -> do
                parseBrightwayExcel defaultUnitConfig path >>= \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed -> do
                        before <- co2Inventory fixtureDb
                        after <- co2Inventory (rebuild parsed)
                        case (before, after) of
                            (Right (Just b), Right (Just a)) ->
                                abs (a - b) < 1.0e-9 `shouldBe` True
                            other -> expectationFailure ("CO2 inventory missing: " <> show other)

        -- Some datasets take in a flow of air. The workbook writes no
        -- direction, so the line comes back emitted, with the same amount: the
        -- inventory is the same, and the export says the line changed side.
        it "writes a flow of air taken in, says so, and keeps the inventory" $ do
            let takenIn = fixtureDb{sdbActivities = M.map (\a -> a{activityLines = packExchanges (map takeIn (exchanges a))}) (sdbActivities fixtureDb)}
                takeIn ex@BiosphereExchange{} = ex{bioDirection = Resource}
                takeIn ex = ex
            case renderWorkbookWithWarnings cfg takenIn of
                Left err -> expectationFailure (T.unpack err)
                Right (_, notes) -> map enItems (filter (T.isInfixOf "take in an emission or give out a resource" . enSentence) notes) `shouldBe` [[activityName elec <> " · " <> bfName co2]]
            withWritten takenIn $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed -> do
                        before <- co2Inventory takenIn
                        after <- co2Inventory (rebuild parsed)
                        case (before, after) of
                            (Right (Just b), Right (Just a)) -> abs (a - b) < 1.0e-9 `shouldBe` True
                            other -> expectationFailure ("CO2 inventory missing: " <> show other)

        it "(d) reconstructs XML-special and non-ASCII names verbatim" $
            -- Drives the real emit path: the writer escapes & < > through
            -- 'escapeXml' and emits non-ASCII as UTF-8; the parser unescapes via
            -- 'decodeEntities' and decodes UTF-8. Round-tripping a fixture whose
            -- names carry those characters, quotes, and accented and CJK
            -- characters proves the two halves are inverses, not that the cells
            -- merely store raw strings.
            withWritten specialDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed -> normalizeParsed parsed `shouldBe` specialNormalized

        it "(e) round-trips a coproduct as a second production row" $
            -- Both outputs serialize with type "production"; the parser maps the
            -- first to ReferenceProduct and every further production row to
            -- Coproduct. Asserting the parsed roles and amounts proves the
            -- multi-output activity survives, where 'normalizeParsed' (which only
            -- projects reference + Input rows) cannot see the coproduct.
            withWritten coproductDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} -> case acts of
                        [a] -> do
                            roleAmounts a `shouldBe` [(ReferenceProduct, 1), (Coproduct, 0.25)]
                            -- The coproduct's comment also flows through productRowOut.
                            [techComment ex | ex@TechnosphereExchange{} <- exchanges a]
                                `shouldBe` [Just "ref note", Just "heat note"]
                        other -> expectationFailure ("expected one activity, got " <> show (length other))

        it "(f) round-trips an empty database to no activities" $
            -- The writer still emits the Database header sheet; the parser reads
            -- it back as a valid, activity-free import rather than erroring.
            withWritten emptyDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} -> length acts `shouldBe` 0

        it "(g) round-trips a boundary-magnitude (~1e15) amount" $
            -- At 1e15 'formatAmount' crosses from integer to fixed-point rendering;
            -- the parser reads it back through TR.double. The amount must survive
            -- the format switch exactly.
            withWritten bigAmountDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} -> case acts of
                        [a] -> [techAmount ex | ex@TechnosphereExchange{techRole = Input} <- exchanges a] `shouldBe` [1.0e15]
                        other -> expectationFailure ("expected one activity, got " <> show (length other))

        it "(h) round-trips exchange-level comments, including the reference product" $
            -- The reference product is a production row; its comment column flows
            -- through 'productRowOut' (the same path coproducts take), which once
            -- dropped it. Assert the product, input, and biosphere comments all
            -- survive.
            withWritten commentDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} -> case acts of
                        [a] -> do
                            [techComment ex | ex@TechnosphereExchange{techRole = ReferenceProduct} <- exchanges a]
                                `shouldBe` [Just "product note"]
                            [techComment ex | ex@TechnosphereExchange{techRole = Input} <- exchanges a]
                                `shouldBe` [Just "input note"]
                            [bioComment ex | ex@BiosphereExchange{} <- exchanges a]
                                `shouldBe` [Just "emission note"]
                        other -> expectationFailure ("expected one activity, got " <> show (length other))

        it "round-trips the supplier activity an input names apart from its product" $
            -- The name column carries the supplier activity, the reference
            -- product column the product: the parser reads its flow from the
            -- latter, so the two must not be written as one.
            withWritten supplierNamedDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts, wbTechFlows = techDB} -> case acts of
                        [a] -> do
                            [techSupplierClaim ex | ex@TechnosphereExchange{techRole = Input} <- exchanges a]
                                `shouldBe` [ClaimByName "market for natural gas, high pressure"]
                            [tfName f | ex@TechnosphereExchange{techRole = Input} <- exchanges a, Just f <- [M.lookup (techFlowId ex) techDB]]
                                `shouldBe` ["natural gas, high pressure"]
                        other -> expectationFailure ("expected one activity, got " <> show (length other))

        it "round-trips an input naming its supplier activity alone" $
            withWritten (claimedBy (ClaimByNameAlone "natural gas, high pressure")) $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} ->
                        [techSupplierClaim ex | a <- acts, ex@TechnosphereExchange{techRole = Input} <- exchanges a]
                            `shouldBe` [ClaimByNameAlone "natural gas, high pressure"]

        it "names a supplier recorded by its identifier by the product bought, the workbook having no word for the identifier" $
            withWritten (claimedBy (ClaimRecorded (RecordedSupplier (In "background") UUID.nil))) $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} ->
                        [techSupplierClaim ex | a <- acts, ex@TechnosphereExchange{techRole = Input} <- exchanges a]
                            `shouldBe` [ClaimByProduct]

        it "(i) canonicalizes a non-canonical reference unit, then is a fixed point" $
            -- The parser normalizes a reference product's unit to canonical at
            -- ingest (g→kg here, scaling 1000→1). So parse(write D) ≠ D for a
            -- non-canonical reference unit: the contract is fixed-point over the
            -- parser's image: a second round-trip reproduces the first exactly.
            withWritten gramRefDb $
                parseBrightwayExcel gramConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed1 -> do
                        refUnitAmount parsed1 `shouldBe` Just ("kg", 1.0)
                        withWritten (rebuild parsed1) $
                            parseBrightwayExcel gramConfig >=> \case
                                Left err -> expectationFailure (T.unpack err)
                                Right parsed2 -> refUnitAmount parsed2 `shouldBe` refUnitAmount parsed1

        it "(j) round-trips a single-paragraph activity description" $
            -- The writer newline-joins 'activityDescription' into the one comment
            -- the format allows; the parser reads it back as a one-element list.
            -- A single paragraph is therefore a fixed point, the realistic case,
            -- since the parser's own image has ≤1 element (see 'activityRows').
            withWritten describedDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} -> case acts of
                        [a] -> activityDescription a `shouldBe` ["a milling note"]
                        other -> expectationFailure ("expected one activity, got " <> show (length other))

        it "brings back what a process states about itself, whatever the titles of its sections" $
            withWritten statedDb $
                parseBrightwayExcel defaultUnitConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right parsed -> do
                        map statedEntries (wbActivities parsed) `shouldBe` map statedEntries (M.elems (sdbActivities statedDb))
                        normalizeParsed parsed `shouldBe` expectedNormalized
                        logicalCells (rebuild parsed) `shouldBe` logicalCells statedDb

        it "leaves what processes state about themselves out of a sheet with no room for it, and says so" $ do
            let room = length (logicalCells fixtureDb)
            fitted (length (logicalCells statedDb)) logicalCells statedDb `shouldBe` Fitted{ftRows = logicalCells statedDb, ftNotes = []}
            ftRows (fitted room logicalCells statedDb) `shouldBe` logicalCells fixtureDb
            length (ftNotes (fitted room logicalCells statedDb)) `shouldBe` 1
            fitted 1 logicalCells fixtureDb `shouldBe` Fitted{ftRows = logicalCells fixtureDb, ftNotes = []}

    describe "export guard" $ do
        it "best-efforts an orphan waste exchange as technosphere instead of rejecting it" $ do
            -- Brightway has no waste type. An orphan waste exchange (no producer link)
            -- never enters the matrix, so the writer rewrites it as a technosphere flow
            -- (inventory-neutral) and records it in the manifest, rather than refusing.
            checkBrightwayExportable defaultUnitConfig noDependencies wasteDb `shouldBe` Right ()
            wasteManifest noDependencies wasteDb `shouldSatisfy` (not . null)
            renderWorkbook defaultWriterConfig wasteDb `shouldSatisfy` isRight
        it "rejects a waste exchange naming a treatment the workbook does not hold" $ do
            -- The export writes a waste as the treatment bought when the file holds
            -- that treatment. This one names a process that is not there, so its row
            -- would be read back as bought from nobody. The guard must reject it,
            -- and it is not best-efforted (so it never appears in the manifest).
            checkBrightwayExportable defaultUnitConfig noDependencies linkedWasteDb `shouldSatisfy` isLeft
            wasteManifest noDependencies linkedWasteDb `shouldBe` []
        it "rejects a non-finite amount" $
            -- A non-finite amount has no numeric-cell form that re-parses; the
            -- guard rejects the database instead of emitting a misleading value.
            checkBrightwayExportable defaultUnitConfig noDependencies nonFiniteDb `shouldSatisfy` isLeft
        it "accepts a subnormal amount, which round-trips through the correctly-rounded reader" $
            -- 5e-324 (smallest positive subnormal) re-parses exactly through
            -- Amount.readAmount (Data.Text.Read.double used to lose it to 0), so it
            -- is faithfully representable; the guard must not reject it.
            checkBrightwayExportable defaultUnitConfig noDependencies subnormalDb `shouldSatisfy` isRight

    describe "a production row" $
        it "names its own block, which Brightway links it to" $
            listToMaybe [name | r@(name : _) <- sheetRows energyCfg (energyDb ReferenceProduct), length r > 6, r !! 2 == CText "electricity, gas", r !! 6 == CText "production"]
                `shouldBe` Just (CText "Gas power plant")

    describe "a line bought from a product of the file" $ do
        it "names its maker's block, whose name is not the product's" $
            fmap (!! 0) (boughtRow (energyDb ReferenceProduct)) `shouldBe` Just (CText "Gas power plant")
        it "is read back as the product its maker makes" $
            withWrittenBy energyCfg (energyDb ReferenceProduct) $
                parseBrightwayExcel energyConfig >=> \case
                    Left err -> expectationFailure (T.unpack err)
                    Right Workbook{wbActivities = acts} -> do
                        let made = [exchangeFlowId ex | a <- acts, activityName a == "Gas power plant", ex <- exchanges a, exchangeIsReference ex]
                            bought = [exchangeFlowId ex | a <- acts, activityName a == "Heating", ex@TechnosphereExchange{techRole = Input} <- exchanges a]
                        made `shouldSatisfy` (not . null)
                        bought `shouldBe` made
        it "is written in the unit the product is made in, its formula following" $ do
            let row = boughtRow (energyDb ReferenceProduct)
            fmap (!! 4) row `shouldBe` Just (CText "MJ")
            fmap (!! 1) row `shouldBe` Just (CNum (2 * 3.6))
            fmap (!! 10) row `shouldBe` Just (CText "x * 3.6")
        it "states its maker's location, its own being blank" $
            fmap (!! 3) (boughtRow (energyDb ReferenceProduct)) `shouldBe` Just (CText "FI")
        it "is converted to the unit of a coproduct of a block kept whole" $
            fmap (\r -> (r !! 4, r !! 1)) (boughtRow (energyDb Coproduct)) `shouldBe` Just (CText "MJ", CNum (2 * 3.6))
        it "keeps its amount when it is written in the maker's unit already" $
            fmap (\r -> (r !! 4, r !! 1)) (boughtRow (inMakerUnitDb (energyDb ReferenceProduct))) `shouldBe` Just (CText "MJ", CNum 2)
        it "lets one product counted in kWh by one activity and in MJ by another through" $
            checkBrightwayExportable energyConfig noDependencies (spelledTwiceDb "kWh" "DE") `shouldBe` Right ()
        it "refuses a line bought from a coproduct in a unit that does not convert to the coproduct's" $
            checkBrightwayExportable energyConfig noDependencies (inUnit "kg" (energyDb Coproduct)) `shouldSatisfy` isLeft
        let boughtBack label written =
                withWrittenBy energyCfg written $
                    loadDatabase energyConfig >=> \case
                        Left err -> fail (T.unpack err)
                        Right db -> do
                            let acts = sdbActivities db
                                unitOf ex = maybe "?" unitName (M.lookup (techUnitId ex) (sdbUnits db))
                                makers link = [label a | ((uuid, _), a) <- M.toList acts, uuid == link]
                            pure [unitOf ex <> " from " <> T.concat (makers link) | a <- M.elems acts, activityName a == "Heating", ex@TechnosphereExchange{techRole = Input, techActivityLinkId = Just link} <- exchanges a]
        it "reads back one name made in MJ and in kg as two products, each line bought from the maker of its unit, ids aside" $ do
            bought <- boughtBack activityLocation (spelledTwiceDb "kg" "DE")
            bought `shouldMatchList` ["MJ from FI", "kg from DE"]
        it "refuses one name made in MJ and in kg by two makers of one name and location" $
            checkBrightwayExportable energyConfig noDependencies (spelledTwiceDb "kg" "FI") `shouldSatisfy` isLeft
        it "lets two makers of one location through when their names tell them apart" $
            checkBrightwayExportable energyConfig noDependencies (renamingTheKgMaker "Gas boiler" (spelledTwiceDb "kg" "FI")) `shouldBe` Right ()
        it "reads back two makers of one location, one of them named like its product" $ do
            let named = renamingTheKgMaker "electricity, gas" (spelledTwiceDb "kg" "FI")
            checkBrightwayExportable energyConfig noDependencies named `shouldBe` Right ()
            bought <- boughtBack activityName named
            bought `shouldMatchList` ["MJ from Gas power plant", "kg from electricity, gas"]

    describe "ReferenceInput regression" $
        it "rejects a reference input rather than round-tripping it to a duplicated row" $ do
            -- Brightway has no marker for a reference input. Emitting it would
            -- re-parse to a synthetic reference product (from the meta row) PLUS an
            -- ordinary input (from the data row): two exchanges on one flow, whose
            -- duplicate (i,j) matrix entries sum and double the coefficient.
            let db =
                    refInputDb
                        { sdbActivities = M.singleton (generateActivityUUID refInputAct, tfId solventFlow) refInputAct
                        }
            checkBrightwayExportable defaultUnitConfig noDependencies db `shouldSatisfy` isLeft

-- ---------------------------------------------------------------------------
-- Fixture database, built with the parser's UUID conventions
-- ---------------------------------------------------------------------------

cfg :: WriterConfig
cfg = defaultWriterConfig{wcDatabaseName = "Test_Inventory_DB"}

-- One activity producing electricity, consuming gas, emitting CO2.
fixtureDb :: SimpleDatabase
fixtureDb =
    SimpleDatabase
        { sdbActivities = M.singleton (generateActivityUUID elec, getReferenceProductUUID elec) elec
        , sdbTechFlows = M.fromList [(tfId f, f) | f <- [elecFlow, gasFlow]]
        , sdbBioFlows = M.fromList [(bfId co2, co2)]
        , sdbWasteFlows = M.empty
        , sdbUnits = M.fromList [(unitId u, u) | u <- [kwh, m3, kg]]
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

elec :: Activity
elec =
    Activity
        { activityName = "Electricity production, natural gas"
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "GLO"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kilowatt hour"
        , activityLines = packExchanges [prodExch, gasExch, co2Exch]
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

prodExch :: Exchange
prodExch =
    TechnosphereExchange
        { techFlowId = generateFlowUUID "electricity, high voltage" ""
        , techAmount = 1
        , techUnitId = generateUnitUUID "kilowatt hour"
        , techRole = ReferenceProduct
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = "GLO"
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

gasExch :: Exchange
gasExch =
    TechnosphereExchange
        { techFlowId = generateFlowUUID "natural gas, high pressure" ""
        , techAmount = 8.5
        , techUnitId = generateUnitUUID "cubic meter"
        , techRole = Input
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = "RoW"
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

co2Exch :: Exchange
co2Exch =
    BiosphereExchange
        { bioFlowId = bfId co2
        , bioAmount = 0.5
        , bioUnitId = generateUnitUUID "kilogram"
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }

elecFlow :: TechnosphereFlow
elecFlow =
    TechnosphereFlow
        (generateFlowUUID "electricity, high voltage" "")
        "electricity, high voltage"
        (generateUnitUUID "kilowatt hour")
        M.empty
        CasAbsent
        Nothing

gasFlow :: TechnosphereFlow
gasFlow =
    TechnosphereFlow
        (generateFlowUUID "natural gas, high pressure" "")
        "natural gas, high pressure"
        (generateUnitUUID "cubic meter")
        M.empty
        CasAbsent
        Nothing

-- ---------------------------------------------------------------------------
-- Special-character fixture (XML-special + non-ASCII names)
-- ---------------------------------------------------------------------------

{- | An activity whose name and every flow name carry the escaped characters
(@& < >@), quotes and non-ASCII (accents + CJK), to exercise the writer's
'escapeXml' / UTF-8 emit and the parser's entity decode end to end. Units stay
canonical ("kilogram") so unit normalization does not perturb the names.
-}
specialDb :: SimpleDatabase
specialDb =
    SimpleDatabase
        { sdbActivities = M.singleton (generateActivityUUID specialAct, getReferenceProductUUID specialAct) specialAct
        , sdbTechFlows = M.fromList [(tfId f, f) | f <- [specialProdFlow, specialInputFlow]]
        , sdbBioFlows = M.fromList [(bfId specialBio, specialBio)]
        , sdbWasteFlows = M.empty
        , sdbUnits = M.singleton (unitId kg) kg
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

specialProductName, specialInputName, specialBioName :: Text
specialProductName = "Steel <profile> & \"bar\", éàü 鋼材"
specialInputName = "Coke & coal <feedstock> \"raw\", café"
specialBioName = "Carbon dioxide <CO₂> & \"fossil\""

specialAct :: Activity
specialAct =
    elec
        { activityName = "Steelmaking & forging <hot> \"strip\", München 製鋼"
        , activityUnit = "kilogram"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = tfId specialProdFlow
                    , techAmount = 1
                    , techUnitId = generateUnitUUID "kilogram"
                    , techRole = ReferenceProduct
                    , techActivityLinkId = Nothing
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = "GLO"
                    , techComment = Nothing
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
                , TechnosphereExchange
                    { techFlowId = tfId specialInputFlow
                    , techAmount = 0.7
                    , techUnitId = generateUnitUUID "kilogram"
                    , techRole = Input
                    , techActivityLinkId = Nothing
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = "RoW"
                    , techComment = Nothing
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
                , BiosphereExchange
                    { bioFlowId = bfId specialBio
                    , bioAmount = 0.3
                    , bioUnitId = generateUnitUUID "kilogram"
                    , bioDirection = Emission
                    , bioLocation = ""
                    , bioComment = Nothing
                    , bioPedigree = Nothing
                    , bioFormula = Nothing
                    , bioSpread = Nothing
                    }
                ]
        }

specialProdFlow :: TechnosphereFlow
specialProdFlow =
    TechnosphereFlow
        (generateFlowUUID specialProductName "")
        specialProductName
        (generateUnitUUID "kilogram")
        M.empty
        CasAbsent
        Nothing

specialInputFlow :: TechnosphereFlow
specialInputFlow =
    TechnosphereFlow
        (generateFlowUUID specialInputName "")
        specialInputName
        (generateUnitUUID "kilogram")
        M.empty
        CasAbsent
        Nothing

specialBio :: BiosphereFlow
specialBio =
    co2
        { bfId = generateFlowUUID specialBioName "air"
        , bfName = specialBioName
        }

specialNormalized :: [NormActivity]
specialNormalized =
    normalizeParsed (asWorkbook specialDb)

-- Regression fixtures: a treatment-style activity whose reference is a
-- technosphere *input* (ReferenceInput), which must serialize as a single row.
solventFlow :: TechnosphereFlow
solventFlow =
    TechnosphereFlow
        (generateFlowUUID "spent solvent" "")
        "spent solvent"
        (generateUnitUUID "kilogram")
        M.empty
        CasAbsent
        Nothing

refInputAct :: Activity
refInputAct =
    elec
        { activityName = "Solvent treatment"
        , activityUnit = "kilogram"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = tfId solventFlow
                    , techAmount = 1
                    , techUnitId = generateUnitUUID "kilogram"
                    , techRole = ReferenceInput
                    , techActivityLinkId = Nothing
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = "GLO"
                    , techComment = Nothing
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
                ]
        }

refInputDb :: SimpleDatabase
refInputDb =
    fixtureDb
        { sdbTechFlows = M.singleton (tfId solventFlow) solventFlow
        , sdbUnits = M.singleton (unitId kg) kg
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        }

{- | The base fixture with a comment attached to its reference product, its
technosphere input, and its biosphere emission, to prove exchange-level comments
survive the round-trip, including on production rows ('productRowOut').
-}
commentDb :: SimpleDatabase
commentDb =
    fixtureDb{sdbActivities = M.singleton (generateActivityUUID a, getReferenceProductUUID a) a}
  where
    a = elec{activityLines = packExchanges (map withComment (exchanges elec))}
    withComment ex = case ex of
        TechnosphereExchange{techRole = ReferenceProduct} -> ex{techComment = Just "product note"}
        TechnosphereExchange{techRole = Input} -> ex{techComment = Just "input note"}
        TechnosphereExchange{} -> ex
        BiosphereExchange{} -> ex{bioComment = Just "emission note"}
        WasteExchange{} -> ex

{- | The base fixture whose technosphere input names its supplier activity, as a
Brightway workbook's @name@ column does when @reference product@ holds the
product.
-}
supplierNamedDb :: SimpleDatabase
supplierNamedDb = claimedBy (ClaimByName "market for natural gas, high pressure")

-- | The base fixture whose technosphere input designates its supplier by this claim.
claimedBy :: SupplierClaim -> SimpleDatabase
claimedBy claim =
    fixtureDb{sdbActivities = M.singleton (generateActivityUUID a, getReferenceProductUUID a) a}
  where
    a = elec{activityLines = packExchanges (map named (exchanges elec))}
    named ex = case ex of
        TechnosphereExchange{techRole = Input} -> ex{techSupplierClaim = claim}
        TechnosphereExchange{} -> ex
        BiosphereExchange{} -> ex
        WasteExchange{} -> ex

-- | The base fixture carrying a single-paragraph activity-level description.
describedDb :: SimpleDatabase
describedDb =
    fixtureDb{sdbActivities = M.singleton (generateActivityUUID a, getReferenceProductUUID a) a}
  where
    a = elec{activityDescription = ["a milling note"]}

{- | The fixture, stating everything a process can about itself, its sections
under titles the format gives another meaning too, or that differ by case.
-}
statedDb :: SimpleDatabase
statedDb = stating (documentedBy (everySection <> hostile) fixtureDb)
  where
    hostile :: [DocSection]
    hostile = [DocSection title ("About " <> title <> ".\nOn two lines.") | title <- ["Location", "Unit", "Comment", "Exchanges", "Parameters", "Activity", "Database", "technology", "Title: with a colon"]]
    stating :: SimpleDatabase -> SimpleDatabase
    stating db = db{sdbActivities = M.map (\a -> a{activityClassification = M.fromList [("ISIC", "1050"), ("Category", "Energy/gas")], activityDates = DatasetDates (Just (read "2024-01-02")) (Just (read "2025-03-04")) (Just (read "2025-11-02")), activityEdition = Edition (mkYear 2019) (mkYear 2023) (mkDatasetVersion 2 1 0), activityQuality = QualityRating (gradeFromHalves 4) (gradeFromHalves 5) (Just NotApplicable) (Just NotApplicable) (Just NotApplicable)}) (sdbActivities db)}

-- ---------------------------------------------------------------------------
-- Coproduct / empty / boundary-amount fixtures
-- ---------------------------------------------------------------------------

{- | The CHP reference output and its coproduct, both in canonical kilograms so
amounts are preserved verbatim across the round-trip.
-}
chpRefFlow, chpHeatFlow :: TechnosphereFlow
chpRefFlow = kgFlow "electricity, high voltage"
chpHeatFlow = kgFlow "recovered heat"

kgFlow :: Text -> TechnosphereFlow
kgFlow n =
    TechnosphereFlow
        (generateFlowUUID n "")
        n
        (generateUnitUUID "kilogram")
        M.empty
        CasAbsent
        Nothing

{- | An activity with a reference product and a coproduct, both emitted as
@production@ rows; the parser maps the first to 'ReferenceProduct' and the
second to 'Coproduct'.
-}
coproductAct :: Activity
coproductAct =
    elec
        { activityName = "Combined heat and power"
        , activityUnit = "kilogram"
        , activityLines =
            packExchanges
                [ (kgProduction chpRefFlow ReferenceProduct 1){techComment = Just "ref note"}
                , (kgProduction chpHeatFlow Coproduct 0.25){techComment = Just "heat note"}
                ]
        }

kgProduction :: TechnosphereFlow -> TechRole -> Double -> Exchange
kgProduction flow role amount =
    TechnosphereExchange
        { techFlowId = tfId flow
        , techAmount = amount
        , techUnitId = generateUnitUUID "kilogram"
        , techRole = role
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = "GLO"
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

coproductDb :: SimpleDatabase
coproductDb =
    SimpleDatabase
        { sdbActivities = M.singleton (generateActivityUUID coproductAct, getReferenceProductUUID coproductAct) coproductAct
        , sdbTechFlows = M.fromList [(tfId f, f) | f <- [chpRefFlow, chpHeatFlow]]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = M.singleton (unitId kg) kg
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

{- | The (role, amount) pairs of an activity's technosphere production rows,
in exchange order.
-}
roleAmounts :: Activity -> [(TechRole, Double)]
roleAmounts a = [(role, techAmount ex) | ex@TechnosphereExchange{techRole = role} <- exchanges a]

-- | A database with no activities, flows, or units.
emptyDb :: SimpleDatabase
emptyDb = SimpleDatabase M.empty M.empty M.empty M.empty M.empty noDocumentation M.empty [] SignedReferences

{- | A single input exchange whose amount sits at the 1e15 integer/scientific
boundary of 'formatAmount'.
-}
bigAmountDb :: SimpleDatabase
bigAmountDb =
    fixtureDb
        { sdbActivities = M.singleton (generateActivityUUID act, getReferenceProductUUID act) act
        }
  where
    act = elec{activityLines = packExchanges [prodExch, gasExch{techAmount = 1.0e15}, co2Exch]}

-- ---------------------------------------------------------------------------
-- Reference-unit normalization fixture (non-canonical unit → canonical)
-- ---------------------------------------------------------------------------

{- | A unit config that knows grams as a non-canonical mass unit (factor 1e-3),
so the parser canonicalizes a @g@ reference product to @kg@ at ingest.
-}
gramConfig :: UnitConfig
gramConfig =
    either (error . T.unpack) id $
        buildFromCSV "name,dimension,factor\nkg,mass,1.0\ng,mass,1.0e-3\n"

gramUnit :: Unit
gramUnit = mkUnit "g"

gramProdFlow :: TechnosphereFlow
gramProdFlow = flowInUnit "milled flour" "g"

-- | A flow whose generated UUIDs key off the given unit string.
flowInUnit :: Text -> Text -> TechnosphereFlow
flowInUnit n u =
    TechnosphereFlow (generateFlowUUID n "") n (generateUnitUUID u) M.empty CasAbsent Nothing

{- | One activity whose reference product is stated in grams (1000 g). On import
under 'gramConfig' the parser rewrites it to 1 kg, so it is not a fixed point of
@parse . write@ until it has been through the parser once.
-}
gramRefDb :: SimpleDatabase
gramRefDb =
    SimpleDatabase
        { sdbActivities = M.singleton (generateActivityUUID act, getReferenceProductUUID act) act
        , sdbTechFlows = M.singleton (tfId gramProdFlow) gramProdFlow
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = M.singleton (unitId gramUnit) gramUnit
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    act =
        elec
            { activityName = "Flour milling"
            , activityUnit = "g"
            , activityLines =
                packExchanges
                    [ TechnosphereExchange
                        { techFlowId = tfId gramProdFlow
                        , techAmount = 1000
                        , techUnitId = generateUnitUUID "g"
                        , techRole = ReferenceProduct
                        , techActivityLinkId = Nothing
                        , techSupplierClaim = ClaimByProduct
                        , techLocation = "GLO"
                        , techComment = Nothing
                        , techPedigree = Nothing
                        , techFormula = Nothing
                        , techShare = Nothing
                        , techClassification = M.empty
                        , techProperties = noProperties
                        , techSpread = Nothing
                        }
                    ]
            }

-- | The (unit name, amount) of a parsed activity's reference exchange.
refUnitAmount :: Parsed -> Maybe (Text, Double)
refUnitAmount Workbook{wbActivities = acts, wbUnits = unitDB} = do
    a <- listToMaybe acts
    ex <- listToMaybe [e | e <- exchanges a, exchangeIsReference e]
    pure (maybe "" unitName (M.lookup (exchangeUnitId ex) unitDB), exchangeAmount ex)

-- ---------------------------------------------------------------------------
-- A line bought in kWh from a product made in MJ
-- ---------------------------------------------------------------------------

energyConfig :: UnitConfig
energyConfig =
    either (error . T.unpack) id $
        buildFromCSV "name,dimension,factor\nkg,mass,1.0\nMJ,energy,1.0\nkWh,energy,3.6\n"

energyCfg :: WriterConfig
energyCfg = cfg{wcUnits = energyConfig}

power :: TechnosphereFlow
power = flowInUnit "electricity, gas" "MJ"

-- | A line of an activity: its flow, role, amount and unit.
line :: TechnosphereFlow -> TechRole -> Double -> Text -> Exchange
line flow role amount u = (kgProduction flow role amount){techUnitId = generateUnitUUID u}

{- | A power plant making 'power' in MJ, as its reference or as the coproduct
of a block kept whole, and a heater buying 2 kWh of it by id, by the formula @x@.
-}
energyDb :: TechRole -> SimpleDatabase
energyDb role =
    emptyDb
        { sdbActivities = M.fromList [(key a, a) | a <- [plant, heater]]
        , sdbTechFlows = M.fromList [(tfId f, f) | f <- [power, heat, ash]]
        , sdbUnits = M.fromList [(unitId u, u) | u <- map mkUnit ["kg", "MJ", "kWh"]]
        }
  where
    key a = (generateActivityUUID a, getReferenceProductUUID a)
    shared ex = ex{techShare = Just (ShareDeclared DeclaredShare{dsPercent = 50, dsFormula = Nothing, dsBy = Nothing})}
    heat = flowInUnit "heat" "kg"
    ash = flowInUnit "ash" "kg"
    plant =
        elec
            { activityName = "Gas power plant"
            , activityLocation = "FI"
            , activityUnit = "MJ"
            , activityLines = packExchanges $ case role of
                -- Every product declares a share, and the block is still kept whole.
                Coproduct -> [shared (line ash ReferenceProduct 1 "kg"), shared (line power Coproduct 1 "MJ")]
                _ -> [line power ReferenceProduct 1 "MJ"]
            }
    heater =
        elec
            { activityName = "Heating"
            , activityUnit = "kg"
            , activityParameters = M.singleton "x" (Parameter (InputParameter 2 Nothing) Nothing "")
            , activityLines =
                packExchanges
                    [ line heat ReferenceProduct 1 "kg"
                    , (line power Input 2 "kWh")
                        { techActivityLinkId = Just (generateActivityUUID plant)
                        , techLocation = ""
                        , techFormula = Just (ExchangeFormula Nothing "x")
                        }
                    ]
            }

-- | The heater's line bought in MJ, as its maker counts it.
inMakerUnitDb :: SimpleDatabase -> SimpleDatabase
inMakerUnitDb = inUnit "MJ"

-- | The heater's line bought in the given unit.
inUnit :: Text -> SimpleDatabase -> SimpleDatabase
inUnit u db = db{sdbActivities = M.map restated (sdbActivities db)}
  where
    restated a = a{activityLines = packExchanges (map toUnit (exchanges a))}
    toUnit = \case
        ex@TechnosphereExchange{techRole = Input} -> ex{techUnitId = generateUnitUUID u}
        ex -> ex

-- | The row the heater writes for the line it buys.
boughtRow :: SimpleDatabase -> Maybe [Cell]
boughtRow db = listToMaybe [r | r <- sheetRows energyCfg db, length r > 6, r !! 2 == CText "electricity, gas", r !! 6 == CText "technosphere"]

{- | Two activities making a product of one name, one in MJ in FI and the other
in the given unit at the given location, each bought by a third.
-}
spelledTwiceDb :: Text -> Text -> SimpleDatabase
spelledTwiceDb other there =
    emptyDb
        { sdbActivities = M.fromList [((generateActivityUUID a, getReferenceProductUUID a), a) | a <- [inFI, elsewhere, buyer]]
        , sdbTechFlows = M.fromList [(tfId f, f) | f <- [inMJ, inOther, heat]]
        , sdbUnits = M.fromList [(unitId u, u) | u <- map mkUnit ["kg", "MJ", "kWh"]]
        }
  where
    inMJ = (flowInUnit "electricity, gas" "MJ"){tfId = generateFlowUUID "electricity, gas" "FI"}
    inOther = (flowInUnit "electricity, gas" other){tfId = generateFlowUUID "electricity, gas" "DE"}
    heat = flowInUnit "heat" "kg"
    maker place flow u = elec{activityName = "Gas power plant", activityLocation = place, activityLines = packExchanges [line flow ReferenceProduct 1 u]}
    inFI = maker "FI" inMJ "MJ"
    elsewhere = maker there inOther other
    from a ex = ex{techActivityLinkId = Just (generateActivityUUID a)}
    buyer = elec{activityName = "Heating", activityLines = packExchanges [line heat ReferenceProduct 1 "kg", from inFI (line inMJ Input 1 "MJ"), from elsewhere (line inOther Input 1 other)]}

-- | 'spelledTwiceDb' with its second maker, the one not counting in MJ, under another name.
renamingTheKgMaker :: Text -> SimpleDatabase -> SimpleDatabase
renamingTheKgMaker name db = db{sdbActivities = M.mapWithKey rename (sdbActivities db)}
  where
    rename :: (UUID, UUID) -> Activity -> Activity
    rename (_, product) a
        | product == generateFlowUUID "electricity, gas" "DE" = a{activityName = name}
        | otherwise = a

-- ---------------------------------------------------------------------------
-- Export-guard fixtures (rejected at the boundary)
-- ---------------------------------------------------------------------------

{- | A database whose activity carries an /orphan/ waste exchange (B4): no
producer link, so it never enters the matrix. Brightway has no native waste type,
so the writer best-efforts it as a technosphere flow and records it in
'wasteManifest'.
-}
wasteDb :: SimpleDatabase
wasteDb =
    fixtureDb
        { sdbActivities = M.singleton (generateActivityUUID act, getReferenceProductUUID act) act
        , sdbWasteFlows = M.singleton (wfId scrapFlow) scrapFlow
        }
  where
    act = elec{activityLines = packExchanges [prodExch, scrapExch]}

scrapFlow :: WasteFlow
scrapFlow =
    WasteFlow
        { wfId = generateFlowUUID "metal scrap" ""
        , wfName = "metal scrap"
        , wfUnitId = generateUnitUUID "kilogram"
        , wfSynonyms = M.empty
        , wfCAS = CasAbsent
        , wfSubstanceId = Nothing
        }

scrapExch :: Exchange
scrapExch =
    WasteExchange
        { waFlowId = wfId scrapFlow
        , waAmount = 0.1
        , waUnitId = generateUnitUUID "kilogram"
        , waIsInput = False
        , waActivityLinkId = Nothing
        , waSupplierClaim = ClaimByProduct
        , waLocation = ""
        , waComment = Nothing
        , waPedigree = Nothing
        , waFormula = Nothing
        , waSpread = Nothing
        }

{- | 'wasteDb' but the waste exchange links to a treatment the database does not
hold, which no row of the workbook can name: the guard rejects it rather than
best-efforting it.
-}
linkedWasteDb :: SimpleDatabase
linkedWasteDb =
    wasteDb
        { sdbActivities = M.singleton (generateActivityUUID act, getReferenceProductUUID act) act
        }
  where
    act = elec{activityLines = packExchanges [prodExch, scrapExch{waActivityLinkId = Just (generateActivityUUID elec)}]}

{- | A database whose input exchange carries a non-finite amount: rejected, since
it has no numeric-cell form that re-parses to the same value.
-}
nonFiniteDb :: SimpleDatabase
nonFiniteDb =
    fixtureDb
        { sdbActivities = M.singleton (generateActivityUUID act, getReferenceProductUUID act) act
        }
  where
    act = elec{activityLines = packExchanges [prodExch, gasExch{techAmount = 1 / 0}, co2Exch]}

{- | A database whose input exchange carries the smallest positive subnormal
(@5e-324@): rejected, since fixed-point rendering collapses it to @0@.
-}
subnormalDb :: SimpleDatabase
subnormalDb =
    fixtureDb
        { sdbActivities = M.singleton (generateActivityUUID act, getReferenceProductUUID act) act
        }
  where
    act = elec{activityLines = packExchanges [prodExch, gasExch{techAmount = 5.0e-324}, co2Exch]}

co2 :: BiosphereFlow
co2 =
    BiosphereFlow
        { bfId = generateFlowUUID "Carbon dioxide, fossil" "air"
        , bfName = "Carbon dioxide, fossil"
        , bfUnitId = generateUnitUUID "kilogram"
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (Compartment Air Nothing)
        }

kwh, m3, kg :: Unit
kwh = mkUnit "kilowatt hour"
m3 = mkUnit "cubic meter"
kg = mkUnit "kilogram"

mkUnit :: Text -> Unit
mkUnit n = Unit (generateUnitUUID n) n n ""

-- ---------------------------------------------------------------------------
-- Structural comparison (order-insensitive)
-- ---------------------------------------------------------------------------

{- | A normalized, comparable projection of a parsed database: activity names
each with their reference product, sorted technosphere inputs, and sorted
biosphere flows (name, amount, compartment, direction). This captures the
semantic content the format can carry without depending on Map/Set ordering or
on fields the format does not represent (links, pedigree).
-}
data NormActivity = NormActivity
    { nName :: Text
    , nLocation :: Text
    , nRefProduct :: Maybe Text
    , nInputs :: [(Text, Double, Text)]
    , nBio :: [(Text, Double, Text, BioDirection)]
    }
    deriving (Eq, Show)

type Parsed = Workbook

normalizeParsed :: Parsed -> [NormActivity]
normalizeParsed Workbook{wbActivities = acts, wbTechFlows = techDB, wbBioFlows = bioDB, wbUnits = unitDB} =
    sortOn nName (map norm acts)
  where
    norm a =
        NormActivity
            { nName = activityName a
            , nLocation = activityLocation a
            , nRefProduct = listTo [tfName f | ex <- exchanges a, exchangeIsReference ex, Just f <- [M.lookup (exchangeFlowId ex) techDB]]
            , nInputs =
                sortOn (\(n, _, _) -> n) $
                    [ (tfName f, techAmount ex, unitNameOf (techUnitId ex))
                    | ex@TechnosphereExchange{techRole = Input} <- exchanges a
                    , Just f <- [M.lookup (techFlowId ex) techDB]
                    ]
            , nBio =
                sortOn (\(n, _, _, _) -> n) $
                    [ (bfName f, bioAmount ex, bfCompartmentName f, bioDirection ex)
                    | ex@BiosphereExchange{} <- exchanges a
                    , Just f <- [M.lookup (bioFlowId ex) bioDB]
                    ]
            }
    unitNameOf uid = maybe "" unitName (M.lookup uid unitDB)
    listTo = \case
        (x : _) -> Just x
        [] -> Nothing

-- | The same projection over the original fixture database.
expectedNormalized :: [NormActivity]
expectedNormalized =
    normalizeParsed (asWorkbook fixtureDb)

-- ---------------------------------------------------------------------------
-- Logical-cell extraction (for idempotence)
-- ---------------------------------------------------------------------------

-- | A database as the workbook that holds it parses to.
asWorkbook :: SimpleDatabase -> Workbook
asWorkbook db =
    Workbook
        { wbActivities = M.elems (sdbActivities db)
        , wbTechFlows = sdbTechFlows db
        , wbBioFlows = sdbBioFlows db
        , wbUnits = sdbUnits db
        , wbParameters = sdbParameters db
        }

{- | Re-export the parsed workbook to the writer's input shape. Activities are
keyed exactly as 'Database.Loader.loadBrightwayExcel' keys them.
-}
rebuild :: Parsed -> SimpleDatabase
rebuild Workbook{wbActivities = acts, wbTechFlows = techDB, wbBioFlows = bioDB, wbUnits = unitDB, wbParameters = parameters} =
    SimpleDatabase
        { sdbActivities = M.fromList [((generateActivityUUID a, getReferenceProductUUID a), a) | a <- acts]
        , sdbTechFlows = techDB
        , sdbBioFlows = bioDB
        , sdbWasteFlows = M.empty
        , sdbUnits = unitDB
        , sdbDocumentation = noDocumentation
        , sdbParameters = parameters
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

{- | The deterministic logical cells the writer would emit for a database: its
'sheetRows' (which carry every value the format records, addressed by column).
Comparing these is the logical-cell idempotence contract: byte identity of the
zip is deliberately not required.
-}
logicalCells :: SimpleDatabase -> [[Cell]]
logicalCells = sheetRows cfg

-- ---------------------------------------------------------------------------
-- Scoring (c)
-- ---------------------------------------------------------------------------

-- | CO2 biosphere inventory for the electricity activity (ProcessId 0).
co2Inventory :: SimpleDatabase -> IO (Either Text (Maybe Double))
co2Inventory sdb = do
    built <-
        buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) sdb
    case built of
        Left err -> pure (Left err)
        Right db -> do
            inv <- either (fail . show) pure =<< computeInventoryMatrix db 0
            pure (Right (lookupCo2 db inv))
  where
    lookupCo2 db inv =
        case find ((== "Carbon dioxide, fossil") . bfName) (M.elems (dbBioFlows db)) of
            Just f -> M.lookup (bfId f) inv
            Nothing -> Nothing

-- ---------------------------------------------------------------------------
-- File helper
-- ---------------------------------------------------------------------------

withWritten :: SimpleDatabase -> (FilePath -> IO a) -> IO a
withWritten = withWrittenBy cfg

withWrittenBy :: WriterConfig -> SimpleDatabase -> (FilePath -> IO a) -> IO a
withWrittenBy config db action =
    withSystemTempFile "brightway-writer.xlsx" $ \path h -> do
        bytes <- either (\e -> error ("renderWorkbook: " <> T.unpack e)) pure (renderWorkbook config db)
        BL.hPut h bytes
        hClose h
        action path
