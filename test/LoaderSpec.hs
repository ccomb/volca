{-# LANGUAGE OverloadedStrings #-}

module LoaderSpec (spec) where

import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import SubstanceRegistry (Cas (..), readCas)
import System.Directory (copyFile, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Database.Allocation (noExchangeShares)
import Database.CrossLinking (LinkingContext (..), defaultLinkingThreshold, emptyAliasMap, locationHierarchy)
import Database.Loader
import EcoSpold.Common (ParsedDataset (..))
import SynonymDB (emptySynonymDB)
import TestHelpers (loadSampleDatabase)
import Types
import UnitConversion (defaultUnitConfig)

-- ---------------------------------------------------------------------------
-- Minimal fixtures
-- ---------------------------------------------------------------------------

flowUUID1, flowUUID2, actUUID1 :: UUID.UUID
flowUUID1 = read "aaaaaaaa-0000-0000-0000-000000000001"
flowUUID2 = read "bbbbbbbb-0000-0000-0000-000000000002"
actUUID1 = read "cccccccc-0000-0000-0000-000000000001"

minimalFlow :: UUID.UUID -> Text -> TechnosphereFlow
minimalFlow fid name =
    TechnosphereFlow
        { tfId = fid
        , tfName = name
        , tfUnitId = UUID.nil
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

minimalActivity :: Text -> Text -> [Exchange] -> Activity
minimalActivity name loc exs =
    Activity
        { activityName = name
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = loc
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines = packExchanges exs
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

-- | The same activity, filed in the source's obsolete category.
retired :: Activity -> Activity
retired act = act{activityClassification = M.singleton "Category" "Autres\\Obsolete"}

-- | One dataset as a reader hands it over: an activity and the flows it declared.
minimalDataset :: Activity -> [TechnosphereFlow] -> ParsedDataset
minimalDataset act techs =
    ParsedDataset
        { pdActivity = act
        , pdTechFlows = techs
        , pdBioFlows = []
        , pdWasteFlows = []
        , pdUnits = []
        , pdDatasetNumber = 0
        , pdProductNumbers = []
        , pdActivityId = Nothing
        , pdWarnings = []
        , pdLiterature = []
        , pdExchangeShares = noExchangeShares
        , pdEditionLeftOut = []
        }

{- | One reader's share of a load, always under the same (activity, product)
key, so that two of them collide and the merging law has to decide.
-}
share :: Text -> [TechnosphereFlow] -> ((UUID.UUID, UUID.UUID), ParsedDataset)
share name techs = ((actUUID1, flowUUID1), minimalDataset (minimalActivity name "GLO" []) techs)

{- | One reader's share carrying a waste flow instead of a technosphere one.
An EcoSpold 2 file fills a waste flow's synonyms from the same place as a
technosphere flow's, so the same collision is reachable there.
-}
wasting :: Text -> [WasteFlow] -> ((UUID.UUID, UUID.UUID), ParsedDataset)
wasting name wastes =
    ((actUUID1, flowUUID1), (minimalDataset (minimalActivity name "GLO" []) []){pdWasteFlows = wastes})

minimalWaste :: UUID.UUID -> Text -> [Text] -> WasteFlow
minimalWaste fid name syns =
    WasteFlow
        { wfId = fid
        , wfName = name
        , wfUnitId = UUID.nil
        , wfSynonyms = M.singleton "en" (S.fromList syns)
        , wfCAS = CasAbsent
        , wfSubstanceId = Nothing
        }

{- | One reader's share carrying units instead of flows, so two spellings of one
unit identifier can meet.
-}
metering :: Text -> [Unit] -> ((UUID.UUID, UUID.UUID), ParsedDataset)
metering name units =
    ((actUUID1, flowUUID1), (minimalDataset (minimalActivity name "GLO" []) []){pdUnits = units})

-- | The unit identifier the tests above and below spell two ways.
unitUUID1 :: UUID.UUID
unitUUID1 = read "dddddddd-0000-0000-0000-000000000001"

{- | One coproduct of a block published under dataset number 7: allocation gives
each of them its own key, and they all carry the number the block was read under.
-}
numbered :: (UUID.UUID, UUID.UUID) -> ((UUID.UUID, UUID.UUID), ParsedDataset)
numbered key = (key, (minimalDataset (minimalActivity "cogeneration" "GLO" []) []){pdDatasetNumber = 7})

refExchange :: UUID.UUID -> Exchange
refExchange fid =
    TechnosphereExchange
        { techFlowId = fid
        , techAmount = 1.0
        , techUnitId = UUID.nil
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

inputExchange :: UUID.UUID -> Text -> Exchange
inputExchange fid loc =
    TechnosphereExchange
        { techFlowId = fid
        , techAmount = 0.5
        , techUnitId = UUID.nil
        , techRole = Input
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = readExchangeLocation loc
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

actUUID2, missingActUUID :: UUID.UUID
actUUID2 = read "cccccccc-0000-0000-0000-000000000002"
missingActUUID = read "dddddddd-0000-0000-0000-000000000099"

-- | A name-only index holding one producer of one product name.
oneProducer :: Text -> UUID.UUID -> UUID.UUID -> Text -> NameOnlyIndex
oneProducer key actId prodId unit = M.singleton key (namedProducerOf "producer" actId prodId unit NE.:| [])

{- | A producer of a product, named, documented in no location and in service.
It offers its product in @GLO@, the geography 'refExchange' puts on a reference
row, so that an index built by hand here answers the same inputs as one built
from activities.
-}
namedProducerOf :: Text -> UUID.UUID -> UUID.UUID -> Text -> NameProducer
namedProducerOf name actId prodId unit =
    NameProducer
        { npActivityUUID = actId
        , npProductUUID = prodId
        , npActivityName = name
        , npLocation = ""
        , npProductLocation = "GLO"
        , npObsolete = False
        , npReferenceUnit = unit
        }

-- | A producer offering its product under one geography.
producerOffering :: ExchangeLocation -> UUID.UUID -> UUID.UUID -> NameProducer
producerOffering loc actId prodId =
    (namedProducerOf "producer" actId prodId ""){npProductLocation = loc}

-- | The producer the index ranks first, as (activity, product, reference unit).
firstProducer :: Text -> NameOnlyIndex -> Maybe (UUID.UUID, UUID.UUID, Text)
firstProducer key = fmap (triple . NE.head) . M.lookup key
  where
    triple :: NameProducer -> (UUID.UUID, UUID.UUID, Text)
    triple p = (npActivityUUID p, npProductUUID p, npReferenceUnit p)

{- | A minimal EcoSpold1 document, one @<dataset>@ per (name, location) pair.
Each dataset declares "<name> production" as its activity and @name@ as its
reference product, mirroring @test-data/SAMPLE.ecospold1@.
-}
es1Xml :: [(String, String)] -> String
es1Xml datasets =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
        <> "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">\n"
        <> concat (zipWith dataset [1 :: Int ..] datasets)
        <> "</ecoSpold>\n"
  where
    dataset n (name, loc) =
        "  <dataset number=\""
            <> show n
            <> "\" generator=\"Test\" timestamp=\"2025-01-01T00:00:00\">\n"
            <> "    <metaInformation><processInformation>\n"
            <> ("      <referenceFunction name=\"" <> name <> " production\" category=\"Energy\" subCategory=\"Electricity\" unit=\"kWh\" />\n")
            <> ("      <geography location=\"" <> loc <> "\" />\n")
            <> "      <timePeriod startYear=\"2020\" endYear=\"2024\" />\n"
            <> "    </processInformation></metaInformation>\n"
            <> "    <flowData>\n"
            <> ("      <exchange number=\"1\" name=\"" <> name <> "\" category=\"Energy\" subCategory=\"Electricity\" unit=\"kWh\" meanValue=\"1.0\"><outputGroup>0</outputGroup></exchange>\n")
            <> "    </flowData>\n"
            <> "  </dataset>\n"

-- | An input naming the dataset number its supplier is published under.
buyingDataset :: Int -> Exchange -> Exchange
buyingDataset n ex = ex{techSupplierClaim = ClaimByDatasetNumber n}

-- | An input linked (non-nil) to producer activity @actId@ producing @prodId@.
linkedInput :: UUID.UUID -> UUID.UUID -> Exchange
linkedInput actId prodId = (inputExchange prodId "GLO"){techActivityLinkId = Just actId}

{- | A treatment process's reference input (the waste it treats): an input-side
reference exchange that the matrix builder skips, so it is no supplier demand.
-}
referenceInput :: UUID.UUID -> Exchange
referenceInput fid = (inputExchange fid "GLO"){techRole = ReferenceInput}

simpleDBOf :: [((UUID.UUID, UUID.UUID), Activity)] -> [(UUID.UUID, Text)] -> SimpleDatabase
simpleDBOf acts flows =
    SimpleDatabase
        { sdbActivities = M.fromList acts
        , sdbTechFlows = M.fromList [(fid, minimalFlow fid name) | (fid, name) <- flows]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = M.empty
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
    -- -----------------------------------------------------------------------
    -- findFilesByExtRecursive
    -- -----------------------------------------------------------------------
    describe "findFilesByExtRecursive" $ do
        it "finds .spold datasets in a subdirectory beside a root CSV" $
            -- Native ecoinvent layout: datasets/*.spold plus a top-level
            -- FilenameToActivityLookup.csv. The package must load from its root.
            withSystemTempDirectory "ecospold-load" $ \dir -> do
                createDirectoryIfMissing True (dir </> "datasets")
                writeFile (dir </> "datasets" </> "a_b.spold") "<x/>"
                writeFile (dir </> "FilenameToActivityLookup.csv") "Filename;ActivityName\n"
                found <- findFilesByExtRecursive ".spold" dir
                found `shouldBe` [dir </> "datasets" </> "a_b.spold"]

    -- -----------------------------------------------------------------------
    -- normalizeText
    -- -----------------------------------------------------------------------
    describe "normalizeText" $ do
        it "lowercases text" $
            normalizeText "WHEAT Production" `shouldBe` "wheat production"

        it "strips leading and trailing whitespace" $
            normalizeText "  wheat  " `shouldBe` "wheat"

        it "handles empty text" $
            normalizeText "" `shouldBe` ""

    -- -----------------------------------------------------------------------
    -- mergeTechFlows
    -- -----------------------------------------------------------------------
    describe "mergeTechFlows" $ do
        it "unions synonyms from both flows" $ do
            let a = (minimalFlow flowUUID1 "CO2"){tfSynonyms = M.singleton "en" (S.fromList ["carbon dioxide"])}
                b = (minimalFlow flowUUID1 "CO2"){tfSynonyms = M.singleton "en" (S.fromList ["CO2"])}
                merged = mergeTechFlows a b
            M.lookup "en" (tfSynonyms merged) `shouldBe` Just (S.fromList ["carbon dioxide", "CO2"])

        it "keeps all other fields from the first flow" $ do
            let a = minimalFlow flowUUID1 "flow-a"
                b = minimalFlow flowUUID2 "flow-b"
            tfName (mergeTechFlows a b) `shouldBe` "flow-a"

    -- -----------------------------------------------------------------------
    -- Which row wins a duplicate key. The answer is not one rule but two
    -- facing opposite ways, and a load reads both: the files one reader
    -- harvested are folded into a table with 'fromListWith', several readers'
    -- tables are then merged with 'unionsWith'. Written down here because
    -- 'mergeTechFlows' above says what merging two flows does and nothing says
    -- which of the two is handed to it first.
    -- -----------------------------------------------------------------------
    describe "duplicate keys inside a harvest and between harvests" $ do
        it "keeps the last dataset read, inside one reader's share" $ do
            let a = (minimalFlow flowUUID1 "flow-a"){tfCAS = readCas "7732-18-5"}
                b = minimalFlow flowUUID1 "flow-b"
                harvest = harvestOf [share "activity-a" [a], share "activity-b" [b]]
            fmap tfName (M.lookup flowUUID1 (hvTechFlows harvest)) `shouldBe` Just "flow-b"
            -- The loser is not lost entirely: its CAS fills the gap.
            fmap tfCAS (M.lookup flowUUID1 (hvTechFlows harvest)) `shouldBe` Just (readCas "7732-18-5")

        it "keeps the first reader's flow, when two shares meet" $ do
            let a = minimalFlow flowUUID1 "flow-a"
                b = (minimalFlow flowUUID1 "flow-b"){tfCAS = readCas "7732-18-5"}
                merged = harvestOf [share "activity-a" [a]] <> harvestOf [share "activity-b" [b]]
            fmap tfName (M.lookup flowUUID1 (hvTechFlows merged)) `shouldBe` Just "flow-a"
            fmap tfCAS (M.lookup flowUUID1 (hvTechFlows merged)) `shouldBe` Just (readCas "7732-18-5")

        it "keeps a CAS number over the text one dataset wrote in its place" $ do
            let wrong = (minimalFlow flowUUID1 "flow"){tfCAS = readCas "0"}
                right = (minimalFlow flowUUID1 "flow"){tfCAS = readCas "7732-18-5"}
                inside a b = harvestOf [share "activity-a" [a], share "activity-b" [b]]
            map (fmap tfCAS . M.lookup flowUUID1 . hvTechFlows) [inside wrong right, inside right wrong]
                `shouldBe` replicate 2 (Just (readCas "7732-18-5"))

        it "keeps one entry of the literature for a source several datasets cite" $ do
            let cited = LibraryDocument "Overview and Methodology" "" [DocSection "Description" "Frischknecht R. (2007). Overview and Methodology."] []
                citing name = (\(key, parsed) -> (key, parsed{pdLiterature = [cited]})) (share name [])
                merged = harvestOf [citing "activity-a"] <> harvestOf [citing "activity-b"]
            S.toList (hvLiterature merged) `shouldBe` [cited]

        it "keeps the first reader's activity, when two shares meet" $ do
            let merged = harvestOf [share "activity-a" []] <> harvestOf [share "activity-b" []]
            fmap activityName (M.lookup (actUUID1, flowUUID1) (hvActivities merged))
                `shouldBe` Just "activity-a"

        -- A waste flow carries the same synonyms and the same CAS as the two
        -- tables beside it, and it used to keep one row of a repeated key
        -- whole, so a synonym declared only by the file that lost was gone.
        it "keeps the synonyms of every file that declared one waste flow" $ do
            let a = minimalWaste flowUUID2 "spoil" ["mine spoil"]
                b = minimalWaste flowUUID2 "spoil" ["overburden"]
                harvest = harvestOf [wasting "activity-a" [a], wasting "activity-b" [b]]
            fmap wfSynonyms (M.lookup flowUUID2 (hvWasteFlows harvest))
                `shouldBe` Just (M.singleton "en" (S.fromList ["mine spoil", "overburden"]))

        it "keeps them across two readers as well" $ do
            let a = minimalWaste flowUUID2 "spoil" ["mine spoil"]
                b = minimalWaste flowUUID2 "spoil" ["overburden"]
                merged = harvestOf [wasting "activity-a" [a]] <> harvestOf [wasting "activity-b" [b]]
            fmap wfSynonyms (M.lookup flowUUID2 (hvWasteFlows merged))
                `shouldBe` Just (M.singleton "en" (S.fromList ["mine spoil", "overburden"]))

        -- A unit identifier is the file's own, and the name under it is what a
        -- writer prints and what a conversion looks up. Two names under one
        -- identifier are two units, not two spellings of one.
        it "names both units when one identifier is given two names" $ do
            let harvest = harvestOf [metering "activity-a" [Unit unitUUID1 "kg" "kg" ""], metering "activity-b" [Unit unitUUID1 "t" "t" ""]]
            unitNamesDisagreeing harvest
                `shouldSatisfy` any (\line -> "kg" `T.isInfixOf` line && "t" `T.isInfixOf` line)

        it "names them across two readers as well" $ do
            let merged = harvestOf [metering "activity-a" [Unit unitUUID1 "kg" "kg" ""]] <> harvestOf [metering "activity-b" [Unit unitUUID1 "t" "t" ""]]
            unitNamesDisagreeing merged `shouldSatisfy` not . null

        it "says nothing about an identifier every file names the same way" $ do
            let merged = harvestOf [metering "activity-a" [Unit unitUUID1 "kg" "kg" ""]] <> harvestOf [metering "activity-b" [Unit unitUUID1 "kg" "kg" ""]]
            unitNamesDisagreeing merged `shouldBe` []

        -- A declaration with no name carries a placeholder, which is not a name
        -- the file gave: a real name takes its place and nothing is refused.
        it "lets a real name take the place of the placeholder, whichever came first" $ do
            let placeheld = Unit unitUUID1 "UNKNOWN_UNIT" "?" ""
                named = Unit unitUUID1 "kg" "kg" ""
                afterFirst = harvestOf [metering "activity-a" [placeheld], metering "activity-b" [named]]
                afterSecond = harvestOf [metering "activity-a" [named], metering "activity-b" [placeheld]]
            fmap unitName (M.lookup unitUUID1 (hvUnits afterFirst)) `shouldBe` Just "kg"
            fmap unitName (M.lookup unitUUID1 (hvUnits afterSecond)) `shouldBe` Just "kg"
            unitNamesDisagreeing afterFirst `shouldBe` []

        -- The dataset-number table is under neither law: an allocated block is
        -- written once per coproduct, all of them under the block's number, so
        -- a repeated number is the ordinary shape and every side is kept.
        it "keeps every coproduct of one dataset number, in reading order" $ do
            let harvest = harvestOf [numbered (actUUID1, flowUUID1), numbered (actUUID2, flowUUID2)]
            M.lookup 7 (hvDatasetNumbers harvest)
                `shouldBe` Just ((actUUID1, flowUUID1) NE.:| [(actUUID2, flowUUID2)])

        it "keeps both readers' datasets under one number, the first reader's first" $ do
            let merged = harvestOf [numbered (actUUID1, flowUUID1)] <> harvestOf [numbered (actUUID2, flowUUID2)]
            M.lookup 7 (hvDatasetNumbers merged)
                `shouldBe` Just ((actUUID1, flowUUID1) NE.:| [(actUUID2, flowUUID2)])

    -- -----------------------------------------------------------------------
    describe "indexActivities" $ do
        it "names the two spellings a case fold brings together, and keeps the last read" $ do
            let acts =
                    [ minimalActivity "Steel, low-alloyed" "GLO" [refExchange flowUUID1]
                    , minimalActivity "steel, low-alloyed" "GLO" [refExchange flowUUID1]
                    ]
                (procMap, collisions) = indexActivities acts
            M.size procMap `shouldBe` 1
            map activityName (M.elems procMap) `shouldBe` ["steel, low-alloyed"]
            length collisions `shouldBe` 1
            head collisions `shouldSatisfy` \msg ->
                all (`T.isInfixOf` msg) ["'Steel, low-alloyed'", "'steel, low-alloyed'", "GLO"]

        it "says nothing about one spelling written twice at two locations" $ do
            let acts =
                    [ minimalActivity "Steel, low-alloyed" "GLO" [refExchange flowUUID1]
                    , minimalActivity "Steel, low-alloyed" "FR" [refExchange flowUUID1]
                    ]
                (procMap, collisions) = indexActivities acts
            M.size procMap `shouldBe` 2
            collisions `shouldBe` []

        it "says nothing when the two blocks state two products" $ do
            let acts =
                    [ minimalActivity "Steel, low-alloyed" "GLO" [refExchange flowUUID1]
                    , minimalActivity "steel, low-alloyed" "GLO" [refExchange flowUUID2]
                    ]
                (procMap, collisions) = indexActivities acts
            M.size procMap `shouldBe` 2
            collisions `shouldBe` []

        it "leaves blocks their file identifies alone" $ do
            let published name = (minimalActivity name "GLO" [refExchange flowUUID1]){activityNativeId = Just (NativeProcessId name)}
                (procMap, collisions) = indexActivities [published "Steel, low-alloyed", published "steel, low-alloyed"]
            M.size procMap `shouldBe` 2
            collisions `shouldBe` []

    -- -----------------------------------------------------------------------
    -- generateActivityUUIDFromActivity
    -- -----------------------------------------------------------------------
    describe "generateActivityUUIDFromActivity" $ do
        it "is deterministic for the same activity" $ do
            let act = minimalActivity "wheat production" "GLO" []
            generateActivityUUIDFromActivity act
                `shouldBe` generateActivityUUIDFromActivity act

        it "differs for different name" $ do
            let a = minimalActivity "wheat production" "GLO" []
                b = minimalActivity "barley production" "GLO" []
            generateActivityUUIDFromActivity a
                `shouldNotBe` generateActivityUUIDFromActivity b

        it "differs for different location" $ do
            let a = minimalActivity "wheat production" "GLO" []
                b = minimalActivity "wheat production" "FR" []
            generateActivityUUIDFromActivity a
                `shouldNotBe` generateActivityUUIDFromActivity b

    -- -----------------------------------------------------------------------
    -- datasetUUIDFromPath
    -- -----------------------------------------------------------------------
    describe "datasetUUIDFromPath" $ do
        it "reads the identifier out of a process_<uuid>.xml file name" $
            datasetUUIDFromPath "/db/process_0004e814-c18d-42e2-a3f7-ce1fa51a3c2c.xml"
                `shouldBe` UUID.fromText "0004e814-c18d-42e2-a3f7-ce1fa51a3c2c"

        it "reads a bare <uuid>.xml file name too" $
            datasetUUIDFromPath "0004e814-c18d-42e2-a3f7-ce1fa51a3c2c.xml"
                `shouldBe` UUID.fromText "0004e814-c18d-42e2-a3f7-ce1fa51a3c2c"

        it "declines a numbered file name, so the minted UUID stands" $
            datasetUUIDFromPath "/db/1234.xml" `shouldBe` Nothing

        it "declines a name that only looks like an identifier" $
            datasetUUIDFromPath "process_not-a-uuid.xml" `shouldBe` Nothing

    -- -----------------------------------------------------------------------
    -- EcoSpold1 file-name identity, end to end through loadDatabase
    -- -----------------------------------------------------------------------
    describe "EcoSpold1 file-name identity" $ do
        let fileUUID = read "0004e814-c18d-42e2-a3f7-ce1fa51a3c2c" :: UUID.UUID
            loadedActUUIDs dir = do
                result <- loadDatabase defaultUnitConfig dir
                either (fail . show) (return . map fst . M.keys . sdbActivities) result

        it "keys each per-dataset file on its own identifier, minting only where the name carries none" $
            withSystemTempDirectory "es1-ident" $ \dir -> do
                writeFile (dir </> "process_0004e814-c18d-42e2-a3f7-ce1fa51a3c2c.xml") (es1Xml [("wind", "DE")])
                writeFile (dir </> "dataset2.xml") (es1Xml [("solar", "FR")])
                actUUIDs <- loadedActUUIDs dir
                actUUIDs `shouldMatchList` [fileUUID, generateActivityUUIDFromActivity (minimalActivity "solar production" "FR" [])]

        it "keys a lone single-dataset file on its identifier too" $
            withSystemTempDirectory "es1-ident" $ \dir -> do
                writeFile (dir </> "process_0004e814-c18d-42e2-a3f7-ce1fa51a3c2c.xml") (es1Xml [("wind", "DE")])
                actUUIDs <- loadedActUUIDs dir
                actUUIDs `shouldBe` [fileUUID]

        it "never hands one file's identifier to several datasets inside it" $
            withSystemTempDirectory "es1-ident" $ \dir -> do
                writeFile (dir </> "process_0004e814-c18d-42e2-a3f7-ce1fa51a3c2c.xml") (es1Xml [("wind", "DE"), ("solar", "FR")])
                actUUIDs <- loadedActUUIDs dir
                length actUUIDs `shouldBe` 2
                actUUIDs `shouldSatisfy` notElem fileUUID

    -- -----------------------------------------------------------------------
    -- EcoSpold2 file-name identity, end to end through loadDatabase
    -- -----------------------------------------------------------------------
    describe "EcoSpold2 file-name identity" $ do
        let dataset = "test-data/SAMPLE.min4/activityA_productX.spold"
            spoldActUUID = read "f0cc71ac-2d3e-49da-b798-f9b81fb6c0d2" :: UUID.UUID
            spoldProdUUID = read "759b89bd-3aa6-42ad-b767-5bb9ef5d331d" :: UUID.UUID
            numberedName = "22971_" ++ show spoldActUUID ++ "_" ++ show spoldProdUUID ++ ".spold"
            loadedKeys dir = do
                result <- loadDatabase defaultUnitConfig dir
                either (fail . show) (return . M.keys . sdbActivities) result

        it "reads a name the dataset number precedes, and keys it on the pair alone" $
            withSystemTempDirectory "es2-numbered" $ \dir -> do
                copyFile dataset (dir </> numberedName)
                keys <- loadedKeys dir
                keys `shouldBe` [(spoldActUUID, spoldProdUUID)]

        it "reads an archive that numbers some of its files and not others" $
            withSystemTempDirectory "es2-mixed" $ \dir -> do
                copyFile dataset (dir </> numberedName)
                copyFile "test-data/SAMPLE.min4/activityB_productY.spold" (dir </> "activityB_productY.spold")
                keys <- loadedKeys dir
                length keys `shouldBe` 2

        -- Neither half of this name is an identifier, so the name reads
        -- nothing: the dataset's own activity id and reference product are
        -- what files it.
        it "files a longer name whose last two parts are not identifiers under what the dataset states" $
            withSystemTempDirectory "es2-suffixed" $ \dir -> do
                copyFile dataset (dir </> "activityA_productX_v2.spold")
                keys <- loadedKeys dir
                map fst keys `shouldBe` [read "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa"]

        it "refuses a name it cannot read when the dataset states no activity id either" $
            withSystemTempDirectory "es2-suffixed-anonymous" $ \dir -> do
                contents <- readFile dataset
                writeFile (dir </> "activityA_productX_v2.spold") (withoutActivityId contents)
                result <- loadDatabase defaultUnitConfig dir
                case result of
                    Right _ -> expectationFailure "expected the load to refuse a dataset that names itself nowhere"
                    Left err -> do
                        T.unpack err `shouldContain` "activityA_productX_v2.spold"
                        T.unpack err `shouldContain` "states no activity id"

    -- -----------------------------------------------------------------------
    -- One EcoSpold 2 file on its own
    -- -----------------------------------------------------------------------
    describe "a single EcoSpold 2 file" $ do
        -- Named after its product and not after a pair of identifiers: the
        -- file is the whole database and its own content is the only identity.
        let dataset = "test-data/electricity-production.spold"
            statedActivity = read "12345678-1234-5678-9abc-123456789002" :: UUID.UUID
            loadedKeys source = do
                result <- loadDatabase defaultUnitConfig source
                either (fail . show) (return . M.keys . sdbActivities) result

        it "loads from a directory under the identity it states" $
            withSystemTempDirectory "es2-single-dir" $ \dir -> do
                copyFile dataset (dir </> "lyocell.spold")
                keys <- loadedKeys dir
                map fst keys `shouldBe` [statedActivity]
                map snd keys `shouldNotBe` [UUID.nil]

        it "loads when the path is the file itself" $
            withSystemTempDirectory "es2-single-file" $ \dir -> do
                copyFile dataset (dir </> "lyocell.spold")
                dirKeys <- loadedKeys dir
                fileKeys <- loadedKeys (dir </> "lyocell.spold")
                fileKeys `shouldBe` dirKeys

        it "keeps one identity whether the file is named after its pair or not" $
            withSystemTempDirectory "es2-single-named" $ \dir -> do
                copyFile dataset (dir </> "lyocell.spold")
                [(act, prod)] <- loadedKeys dir
                withSystemTempDirectory "es2-single-pair" $ \named -> do
                    copyFile dataset (named </> (show act ++ "_" ++ show prod ++ ".spold"))
                    loadedKeys named `shouldReturn` [(act, prod)]

        it "refuses a path that is a file stating no activity id and named by nothing" $
            withSystemTempDirectory "es2-single-anonymous" $ \dir -> do
                contents <- readFile dataset
                writeFile (dir </> "lyocell.spold") (withoutActivityId contents)
                result <- loadDatabase defaultUnitConfig (dir </> "lyocell.spold")
                case result of
                    Right _ -> expectationFailure "expected the load to refuse a file that names itself nowhere"
                    Left err -> T.unpack err `shouldContain` "states no activity id"

    describe "statedKey" $ do
        let stating act = (minimalDataset act []){pdActivityId = Just actUUID1}
            withReference = minimalActivity "prod" "GLO" [refExchange flowUUID1]
        it "is the activity id and the reference product the dataset states" $
            statedKey (stating withReference) `shouldBe` Just (actUUID1, flowUUID1)

        it "is nothing without an activity id" $
            statedKey ((stating withReference){pdActivityId = Nothing}) `shouldBe` Nothing

        it "is nothing without a reference product, which would file it under the nil UUID" $
            statedKey (stating (minimalActivity "prod" "GLO" [])) `shouldBe` Nothing

    -- -----------------------------------------------------------------------
    -- A file offered to a load that becomes no dataset
    -- -----------------------------------------------------------------------
    describe "a file that becomes no dataset" $ do
        -- The unreadable files are named in two parts, so their names read and
        -- only their content can refuse: this pins the parse gate rather than
        -- the file-name gate beside it.
        let notADataset = "<ecoSpold><nothing/></ecoSpold>"
            refusalOf dir = do
                result <- loadDatabase defaultUnitConfig dir
                either (return . T.unpack) (const (fail "expected the load to refuse")) result

        it "refuses an EcoSpold2 archive holding a file the parser cannot read" $
            withSystemTempDirectory "es2-unreadable" $ \dir -> do
                copyFile "test-data/SAMPLE.min4/activityA_productX.spold" (dir </> "activityA_productX.spold")
                writeFile (dir </> "brokenA_brokenX.spold") notADataset
                err <- refusalOf dir
                err `shouldContain` "brokenA_brokenX.spold"

        it "names every file it refused and counts them against what was offered" $
            withSystemTempDirectory "es2-two-unreadable" $ \dir -> do
                copyFile "test-data/SAMPLE.min4/activityA_productX.spold" (dir </> "activityA_productX.spold")
                writeFile (dir </> "brokenA_brokenX.spold") notADataset
                writeFile (dir </> "brokenB_brokenY.spold") notADataset
                err <- refusalOf dir
                err `shouldContain` "2 of 3 files became no process"
                err `shouldContain` "brokenA_brokenX.spold"
                err `shouldContain` "brokenB_brokenY.spold"

        it "refuses an EcoSpold1 directory holding a file the parser cannot read" $
            withSystemTempDirectory "es1-unreadable" $ \dir -> do
                copyFile "test-data/SAMPLE.ecospold1/process1.xml" (dir </> "process1.xml")
                writeFile (dir </> "broken.xml") notADataset
                err <- refusalOf dir
                err `shouldContain` "broken.xml"

        it "refuses a lone EcoSpold1 file no dataset could be read from, and says why" $
            withSystemTempDirectory "es1-empty" $ \dir -> do
                writeFile (dir </> "broken.xml") notADataset
                err <- refusalOf dir
                err `shouldContain` "broken.xml"
                err `shouldContain` "holds no process"

        -- A block divided into several processes is keyed on its file name
        -- once, not once per process, so a name with no reading is one
        -- refusal. Read per process it would name the file as many times as
        -- the block divided and count more refusals than files offered.
        it "counts a name with no reading once for the file, not once per product" $
            withSystemTempDirectory "es2-divided" $ \dir -> do
                let dividing = (defaultLoadOptions defaultUnitConfig){loAllocation = ReadDeclared}
                writeFile (dir </> "cheese_and_whey_v2.spold") (withoutActivityId twoProductsCarryingDryMass)
                refused <- loadDatabaseWithLocationAliases dividing dir
                err <- either (return . T.unpack) (const (fail "expected the load to refuse")) refused
                err `shouldContain` "1 of 1 files became no process"

        -- The same block, now stating the activity it belongs to: its name
        -- reads nothing, so the dataset files it under that activity and the
        -- first of its reference products.
        it "files a block of several products under the activity it states" $
            withSystemTempDirectory "es2-divided-stated" $ \dir -> do
                let dividing = (defaultLoadOptions defaultUnitConfig){loAllocation = ReadDeclared}
                writeFile (dir </> "cheese_and_whey_v2.spold") twoProductsCarryingDryMass
                loaded <- loadDatabaseWithLocationAliases dividing dir
                keys <- either (fail . show) (return . M.keys . sdbActivities) loaded
                map fst keys `shouldBe` [read "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa"]

    -- -----------------------------------------------------------------------
    -- getReferenceProductUUID
    -- -----------------------------------------------------------------------
    describe "getReferenceProductUUID" $ do
        it "returns the flow UUID of the reference exchange" $ do
            let act = minimalActivity "prod" "GLO" [refExchange flowUUID1]
            getReferenceProductUUID act `shouldBe` flowUUID1

        it "returns UUID.nil when there is no reference exchange" $ do
            let act = minimalActivity "prod" "GLO" []
            getReferenceProductUUID act `shouldBe` UUID.nil

    -- -----------------------------------------------------------------------
    -- UnlinkedSummary Monoid (product of monoids: Map-union + 3× Int addition)
    -- -----------------------------------------------------------------------
    describe "UnlinkedSummary Monoid" $ do
        it "sums all counters via (<>)" $ do
            let s1 = UnlinkedSummary M.empty 10 8 2 [] []
                s2 = UnlinkedSummary M.empty 5 3 2 [] []
                m = s1 <> s2
            usTotalLinks m `shouldBe` 15
            usFoundLinks m `shouldBe` 11
            usMissingLinks m `shouldBe` 4

        it "unions activity maps via (<>)" $ do
            let s1 = UnlinkedSummary (M.singleton "actA" []) 1 0 1 [] []
                s2 = UnlinkedSummary (M.singleton "actB" []) 1 0 1 [] []
                m = s1 <> s2
            M.size (usActivities m) `shouldBe` 2

        it "mempty is the identity" $ do
            let s = UnlinkedSummary M.empty 3 2 1 [] []
                m = s <> mempty
            usTotalLinks m `shouldBe` 3
            usFoundLinks m `shouldBe` 2
            usMissingLinks m `shouldBe` 1

    -- -----------------------------------------------------------------------
    -- buildSupplierIndex (name+location keyed, EcoSpold1 style)
    -- -----------------------------------------------------------------------
    describe "buildSupplierIndex" $ do
        it "indexes reference exchanges by (normalizedName, location)" $ do
            let act =
                    minimalActivity
                        "wheat production"
                        "GLO"
                        [refExchange flowUUID1]
                acts = M.fromList [((actUUID1, flowUUID1), act)]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "Wheat")]
                idx = buildSupplierIndex M.empty acts flows
            fmap (fmap npActivityUUID) (M.lookup ("wheat", "GLO") idx)
                `shouldBe` Just (actUUID1 NE.:| [])

        it "does not index input (non-reference) exchanges" $ do
            let act =
                    minimalActivity
                        "consumer"
                        "DE"
                        [inputExchange flowUUID1 "GLO"]
                acts = M.fromList [((actUUID1, flowUUID1), act)]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "Wheat")]
                idx = buildSupplierIndex M.empty acts flows
            M.null idx `shouldBe` True

        -- A name and a location do not tell two exports of one block apart, so
        -- the key holds both and the ranking says which supplies. The retired
        -- block here is the one a table keeping a single entry would have kept:
        -- it holds the later identifier and the earlier name.
        it "ranks a retired block behind the one still in service, at one location" $ do
            let live = minimalActivity "wheat production, z" "GLO" [refExchange flowUUID1]
                old = retired (minimalActivity "wheat production, a" "GLO" [refExchange flowUUID2])
                acts = M.fromList [((actUUID1, flowUUID1), live), ((actUUID2, flowUUID2), old)]
                flows =
                    M.fromList
                        [ (flowUUID1, minimalFlow flowUUID1 "Wheat")
                        , (flowUUID2, minimalFlow flowUUID2 "Wheat")
                        ]
                idx = buildSupplierIndex M.empty acts flows
            fmap (NE.toList . fmap npActivityUUID) (M.lookup ("wheat", "GLO") idx)
                `shouldBe` Just [actUUID1, actUUID2]

    -- -----------------------------------------------------------------------
    -- buildSupplierIndexByName (name-only keyed, SimaPro style)
    -- -----------------------------------------------------------------------
    describe "buildSupplierIndexByName" $ do
        it "indexes reference exchanges by normalized flow name" $ do
            let act =
                    minimalActivity
                        "wheat production"
                        "GLO"
                        [refExchange flowUUID1]
                acts = M.fromList [((actUUID1, flowUUID1), act)]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "Wheat Production")]
                idx = buildSupplierIndexByName M.empty acts flows
            -- empty UnitDB → reference unit resolves to the "unknown" sentinel
            firstProducer "wheat production" idx `shouldBe` Just (actUUID1, flowUUID1, "unknown")

        it "records the geography the product row offers, not the activity's" $ do
            -- A source can document a dataset in one place and offer its
            -- product under another, and a row buying that product names the
            -- second. Both are kept so each question has its own answer.
            let act =
                    minimalActivity
                        "wheat production"
                        "CH"
                        [(refExchange flowUUID1){techLocation = "GLO"}]
                acts = M.fromList [((actUUID1, flowUUID1), act)]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "Wheat Production")]
                idx = buildSupplierIndexByName M.empty acts flows
                producer = NE.head <$> M.lookup "wheat production" idx
            (npLocation <$> producer) `shouldBe` Just "CH"
            (npProductLocation <$> producer) `shouldBe` Just "GLO"

        it "picks a duplicate producer by name, never by identifier" $ do
            -- The typo pair: two blocks exported under names differing by one
            -- letter, both declaring the same product. Either answers, and the
            -- one picked must not move when identity is minted differently.
            let acts =
                    M.fromList
                        [ ((actUUID1, flowUUID1), minimalActivity "Pork, meat without bone" "FR" [refExchange flowUUID1])
                        , ((actUUID2, flowUUID2), minimalActivity "Pork, meat whitout bone" "FR" [refExchange flowUUID2])
                        ]
                flows =
                    M.fromList
                        [ (flowUUID1, minimalFlow flowUUID1 "Pork, bone")
                        , (flowUUID2, minimalFlow flowUUID2 "Pork, bone")
                        ]
            -- "whitout" sorts before "without", and holds flowUUID2.
            firstProducer "pork, bone" (buildSupplierIndexByName M.empty acts flows)
                `shouldBe` Just (actUUID2, flowUUID2, "unknown")

        it "lets the block the source retired lose the tie" $ do
            -- The same pair, one of them now filed under an obsolete
            -- category. The file says which of the two it means, so the name
            -- sort is not consulted and the block still in service supplies.
            let acts =
                    M.fromList
                        [ ((actUUID1, flowUUID1), minimalActivity "Pork, meat without bone" "FR" [refExchange flowUUID1])
                        , ((actUUID2, flowUUID2), retired (minimalActivity "Pork, meat whitout bone" "FR" [refExchange flowUUID2]))
                        ]
                flows =
                    M.fromList
                        [ (flowUUID1, minimalFlow flowUUID1 "Pork, bone")
                        , (flowUUID2, minimalFlow flowUUID2 "Pork, bone")
                        ]
            firstProducer "pork, bone" (buildSupplierIndexByName M.empty acts flows)
                `shouldBe` Just (actUUID1, flowUUID1, "unknown")

        it "reads the marker a source appends to the words of a subcategory" $ do
            -- The other convention: no segment of its own, the word is added to
            -- the words a segment already carries, one segment at a time, and
            -- written in whichever cell describes the retired thing. Here the
            -- category says nothing and the subcategory carries it all.
            let obsoleteWords act =
                    act
                        { activityClassification =
                            M.fromList
                                [ ("Category", "transport systems")
                                , ("SubCategory", "transport, obsolete\\road, obsolete")
                                ]
                        }
                acts =
                    M.fromList
                        [ ((actUUID1, flowUUID1), obsoleteWords (minimalActivity "lorry transport, a" "FR" [refExchange flowUUID1]))
                        , ((actUUID2, flowUUID2), minimalActivity "lorry transport, z" "FR" [refExchange flowUUID2])
                        ]
                flows =
                    M.fromList
                        [ (flowUUID1, minimalFlow flowUUID1 "Transport, lorry")
                        , (flowUUID2, minimalFlow flowUUID2 "Transport, lorry")
                        ]
            firstProducer "transport, lorry" (buildSupplierIndexByName M.empty acts flows)
                `shouldBe` Just (actUUID2, flowUUID2, "unknown")

        it "does not index a prefix of a product name" $ do
            -- "Urea {RER}| urea production" and "Urea {RoW}| urea production"
            -- are not the same product, and neither is "Urea".
            let act = minimalActivity "urea market" "RER" [refExchange flowUUID1]
                acts = M.fromList [((actUUID1, flowUUID1), act)]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "Urea {RER}| market for urea | Cut-off, S")]
                idx = buildSupplierIndexByName M.empty acts flows
            M.keys idx `shouldBe` ["urea {rer}| market for urea | cut-off, s"]

        it "does not index non-reference exchanges" $ do
            let act =
                    minimalActivity
                        "consumer"
                        "DE"
                        [inputExchange flowUUID1 "GLO"]
                acts = M.fromList [((actUUID1, flowUUID1), act)]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "Wheat")]
                idx = buildSupplierIndexByName M.empty acts flows
            M.null idx `shouldBe` True

    -- -----------------------------------------------------------------------
    -- fixExchangeLinkByName (SimaPro-style name-only linking)
    -- -----------------------------------------------------------------------
    describe "fixExchangeLinkByName" $ do
        it "resolves input exchange when supplier in index" $ do
            let flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "wheat")]
                idx = oneProducer "wheat" actUUID1 flowUUID2 ""
                ex = inputExchange flowUUID1 "GLO"
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig M.empty idx flows "consumer" ex
            techActivityLinkId fixed `shouldBe` Just actUUID1
            usFoundLinks summary `shouldBe` 1
            usMissingLinks summary `shouldBe` 0

        it "leaves exchange unlinked when supplier not in index" $ do
            let flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "wheat")]
                idx = M.empty
                ex = inputExchange flowUUID1 "GLO"
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig M.empty idx flows "consumer" ex
            techActivityLinkId fixed `shouldBe` Nothing
            usMissingLinks summary `shouldBe` 1

        it "leaves an input unlinked rather than resolving a prefix of its name" $ do
            -- The nine rows of the Agribalyse 4.0 export that name an ecoinvent
            -- unit process the export does not carry. Answering with the
            -- Chinese market because both start with "Urea" is not an answer.
            let flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "Urea {RoW}| urea production | Cut-off, S")]
                idx = oneProducer "urea" actUUID1 flowUUID2 ""
                ex = inputExchange flowUUID1 "GLO"
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig M.empty idx flows "consumer" ex
            techActivityLinkId fixed `shouldBe` Nothing
            usMissingLinks summary `shouldBe` 1

        it "leaves exchange unlinked when flow not in flowDB" $ do
            let flows = M.empty
                idx = M.empty
                ex = inputExchange flowUUID1 "GLO"
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig M.empty idx flows "consumer" ex
            techActivityLinkId fixed `shouldBe` Nothing
            usMissingLinks summary `shouldBe` 1

        it "does not touch output reference exchanges" $ do
            let flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "wheat")]
                idx = oneProducer "wheat" actUUID1 flowUUID2 ""
                ex = refExchange flowUUID1
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig M.empty idx flows "producer" ex
            techActivityLinkId fixed `shouldBe` Nothing -- unchanged
            usTotalLinks summary `shouldBe` 0 -- not counted
        it "does not touch biosphere exchanges" $ do
            let flows = M.empty
                idx = M.empty
                bioEx =
                    BiosphereExchange
                        { bioFlowId = flowUUID1
                        , bioAmount = 1.0
                        , bioUnitId = UUID.nil
                        , bioDirection = Emission
                        , bioLocation = ""
                        , bioComment = Nothing
                        , bioPedigree = Nothing
                        , bioFormula = Nothing
                        , bioSpread = Nothing
                        }
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig M.empty idx flows "act" bioEx
            -- BiosphereExchange is returned unchanged: verify it is still biosphere
            isBiosphereExchange fixed `shouldBe` True
            usTotalLinks summary `shouldBe` 0

        -- Regression: a candidate whose reference-product unit is in a different
        -- dimension than the consumer exchange must NOT be linked – the matrix
        -- builder could not convert it, and forming the link aborts the whole
        -- load. (This is what 'delete then re-export' surfaced on real data: a
        -- piece-counted input fuzzy-matched a mass-counted survivor.)
        it "rejects a dimensionally-incompatible candidate (count input vs mass supplier)" $ do
            let unitItemUUID = read "dddddddd-0000-0000-0000-00000000000a" :: UUID.UUID
                unitKgUUID = read "dddddddd-0000-0000-0000-00000000000b" :: UUID.UUID
                unitDB =
                    M.fromList
                        [ (unitItemUUID, Unit unitItemUUID "item" "item" "")
                        , (unitKgUUID, Unit unitKgUUID "kg" "kg" "")
                        ]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "pump")]
                -- supplier indexed with a mass (kg) reference unit
                idx = oneProducer "pump" actUUID1 flowUUID2 "kg"
                -- consumer wants the pump by the piece (item)
                ex = (inputExchange flowUUID1 "GLO"){techUnitId = unitItemUUID}
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig unitDB idx flows "consumer" ex
            techActivityLinkId fixed `shouldBe` Nothing
            usMissingLinks summary `shouldBe` 1

        it "links a dimensionally-compatible candidate (mass input vs mass supplier)" $ do
            let unitKgUUID = read "dddddddd-0000-0000-0000-00000000000b" :: UUID.UUID
                unitDB = M.fromList [(unitKgUUID, Unit unitKgUUID "kg" "kg" "")]
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "pump")]
                idx = oneProducer "pump" actUUID1 flowUUID2 "kg"
                ex = (inputExchange flowUUID1 "GLO"){techUnitId = unitKgUUID}
                (fixed, summary) = fixExchangeLinkByName defaultUnitConfig unitDB idx flows "consumer" ex
            techActivityLinkId fixed `shouldBe` Just actUUID1
            usFoundLinks summary `shouldBe` 1

        -- A Brightway Excel workbook names the activity each input buys from,
        -- and 51 of the products in one real inventory are made by more than
        -- one activity. The name is what tells them apart.
        let twoProducers =
                M.singleton
                    "electricity"
                    ( namedProducerOf "coal power plant" actUUID1 flowUUID2 ""
                        NE.:| [namedProducerOf "wind power plant" actUUID2 flowUUID2 ""]
                    )
            electricity = M.fromList [(flowUUID1, minimalFlow flowUUID1 "electricity")]
            buying claim = (inputExchange flowUUID1 "GLO"){techSupplierClaim = claim}

        it "links to the activity the input names, not the ranked first" $ do
            let (fixed, summary) =
                    fixExchangeLinkByName defaultUnitConfig M.empty twoProducers electricity "consumer" (buying (ClaimByName "Wind power plant"))
            techActivityLinkId fixed `shouldBe` Just actUUID2
            usAmbiguousProducers summary `shouldBe` []

        it "reports the tie when the input names no activity" $ do
            let (fixed, summary) =
                    fixExchangeLinkByName defaultUnitConfig M.empty twoProducers electricity "consumer" (buying ClaimByProduct)
            techActivityLinkId fixed `shouldBe` Just actUUID1
            map apCandidates (usAmbiguousProducers summary) `shouldBe` [2]
            map apChosen (usAmbiguousProducers summary) `shouldBe` ["coal power plant"]

        it "leaves the input for the cross-database linker when it names an activity this database has not" $ do
            -- A row can name an activity of a database this one only depends
            -- on. Answering it with a local producer of the same product would
            -- link it here and the cross-database linker, whose index answers
            -- on the pair, would never see it.
            let (fixed, summary) =
                    fixExchangeLinkByName defaultUnitConfig M.empty twoProducers electricity "consumer" (buying (ClaimByName "gas power plant"))
            techActivityLinkId fixed `shouldBe` Nothing
            usMissingLinks summary `shouldBe` 1

        it "reports the tie when several activities carry the name the input gives" $ do
            -- Two plants of the same name in two locations: the name narrowed
            -- the field and did not close it, so the ranking chose and says so.
            let sameName =
                    M.singleton
                        "electricity"
                        ( namedProducerOf "wind power plant" actUUID1 flowUUID2 ""
                            NE.:| [namedProducerOf "Wind Power Plant" actUUID2 flowUUID2 ""]
                        )
                (fixed, summary) =
                    fixExchangeLinkByName defaultUnitConfig M.empty sameName electricity "consumer" (buying (ClaimByName "wind power plant"))
            techActivityLinkId fixed `shouldBe` Just actUUID1
            map apCandidates (usAmbiguousProducers summary) `shouldBe` [2]

        it "reports no tie when one activity produces the name" $ do
            let idx = oneProducer "wheat" actUUID1 flowUUID2 ""
                flows = M.fromList [(flowUUID1, minimalFlow flowUUID1 "wheat")]
                (_, summary) = fixExchangeLinkByName defaultUnitConfig M.empty idx flows "consumer" (inputExchange flowUUID1 "GLO")
            usAmbiguousProducers summary `shouldBe` []

        -- Where the format writes the geography into the product name, one name
        -- covers every geography the product is made in and the consuming row
        -- states the one it buys. Of one real export's 17 705 technosphere
        -- rows, 8 601 state a geography and 4 012 of those name a product
        -- several activities produce. The producers are given in the order the
        -- ranking puts them, which ends on the location and so answers with the
        -- first in alphabetical order.
        let twoGeographies =
                M.singleton
                    "land use change"
                    ( producerOffering "AR" actUUID1 flowUUID2
                        NE.:| [producerOffering "MG" actUUID2 flowUUID2]
                    )
            landUseChange = M.fromList [(flowUUID1, minimalFlow flowUUID1 "land use change")]

        it "links to the producer offering the geography the input states" $ do
            let (fixed, summary) =
                    fixExchangeLinkByName defaultUnitConfig M.empty twoGeographies landUseChange "consumer" (inputExchange flowUUID1 "MG")
            techActivityLinkId fixed `shouldBe` Just actUUID2
            usAmbiguousProducers summary `shouldBe` []

        it "leaves the input for the cross-database linker when no producer offers the geography it states" $ do
            -- A geography this database does not offer is very often one of a
            -- database it depends on. Answering with a producer of another
            -- geography would be the substitution this narrowing exists to
            -- remove.
            let (fixed, summary) =
                    fixExchangeLinkByName defaultUnitConfig M.empty twoGeographies landUseChange "consumer" (inputExchange flowUUID1 "PE")
            techActivityLinkId fixed `shouldBe` Nothing
            usMissingLinks summary `shouldBe` 1

        it "leaves the ranking to decide when the input states no geography" $ do
            let (fixed, summary) =
                    fixExchangeLinkByName defaultUnitConfig M.empty twoGeographies landUseChange "consumer" (inputExchange flowUUID1 "")
            techActivityLinkId fixed `shouldBe` Just actUUID1
            map apCandidates (usAmbiguousProducers summary) `shouldBe` [2]

    -- -----------------------------------------------------------------------
    -- fixEcoSpold1ActivityLinks (name-only fallback, EcoSpold1 style)
    -- -----------------------------------------------------------------------
    describe "fixEcoSpold1ActivityLinks" $ do
        let consumerUUID = read "cccccccc-0000-0000-0000-000000000003" :: UUID.UUID
            breadUUID = read "bbbbbbbb-0000-0000-0000-000000000003" :: UUID.UUID
            wheatFR = ((actUUID1, flowUUID1), minimalActivity "wheat production" "FR" [refExchange flowUUID1])
            wheatDE = ((actUUID2, flowUUID2), minimalActivity "wheat production" "DE" [refExchange flowUUID2])
            bread =
                ( (consumerUUID, breadUUID)
                , minimalActivity "bread production" "CH" [refExchange breadUUID, inputExchange flowUUID1 ""]
                )
            flowNames = [(flowUUID1, "Wheat"), (flowUUID2, "Wheat"), (breadUUID, "Bread")]
            -- The suppliers the consumer's inputs end up naming.
            inputLinksIn acts =
                [ link
                | Just act <- [M.lookup (consumerUUID, breadUUID) acts]
                , TechnosphereExchange{techRole = Input, techActivityLinkId = link} <- exchanges act
                ]
            wheatLink = inputLinksIn . sdbActivities

        it "leaves an unlocated input unlinked when the product name covers several geographies" $ do
            fixed <- fixEcoSpold1ActivityLinks M.empty M.empty (simpleDBOf [wheatFR, wheatDE, bread] flowNames)
            wheatLink fixed `shouldBe` [Nothing]

        it "links an unlocated input when the product name covers one dataset" $ do
            fixed <- fixEcoSpold1ActivityLinks M.empty M.empty (simpleDBOf [wheatFR, bread] flowNames)
            wheatLink fixed `shouldBe` [Just actUUID1]

        -- BAFU 2026 v1 has power plants whose gas input carries the number of
        -- their own country's gas supply and the label RER (volca#347). The number
        -- is what the file links, and the official results follow it.
        let gasBG = ((actUUID1, flowUUID1), minimalActivity "gas supply" "BG" [refExchange flowUUID1])
            gasRER = ((actUUID2, flowUUID2), minimalActivity "gas supply" "RER" [refExchange flowUUID2])
            plantDeclaring loc =
                ( (consumerUUID, breadUUID)
                , minimalActivity "power plant" "BG" [refExchange breadUUID, buyingDataset 300474 (inputExchange flowUUID1 loc)]
                )
            gasNames = [(flowUUID1, "Natural gas"), (flowUUID2, "Natural gas"), (breadUUID, "Heat")]
            linkPlantDeclaring loc =
                let db = simpleDBOf [gasBG, gasRER, plantDeclaring loc] gasNames
                    ctx = ecoSpold1LinkContext M.empty (M.singleton 300474 ((actUUID1, flowUUID1) NE.:| [])) db
                 in fixAllActivities ctx (sdbActivities db)

        -- The number is on the row that carries it. Held in one map per
        -- database keyed by the flow, it said the same thing (the flow
        -- identifier is minted from that very number), but a reader had to
        -- know that to trust it.
        it "gives each consumer of one product the supplier its own number names" $ do
            let plantBuying n loc =
                    minimalActivity ("power plant " <> loc) loc [refExchange breadUUID, buyingDataset n (inputExchange flowUUID1 "")]
                plantBG = ((consumerUUID, breadUUID), plantBuying 1 "BG")
                plantRER = ((missingActUUID, flowUUID2), plantBuying 2 "RER")
                db = simpleDBOf [gasBG, gasRER, plantBG, plantRER] gasNames
                ctx =
                    ecoSpold1LinkContext
                        M.empty
                        (M.fromList [(1, (actUUID1, flowUUID1) NE.:| []), (2, (actUUID2, flowUUID2) NE.:| [])])
                        db
                (acts, _) = fixAllActivities ctx (sdbActivities db)
                supplierOf key =
                    [ link
                    | Just act <- [M.lookup key acts]
                    , TechnosphereExchange{techRole = Input, techActivityLinkId = link} <- exchanges act
                    ]
            supplierOf (consumerUUID, breadUUID) `shouldBe` [Just actUUID1]
            supplierOf (missingActUUID, flowUUID2) `shouldBe` [Just actUUID2]

        it "follows the dataset number over the declared location, and records the override" $ do
            let (acts, summary) = linkPlantDeclaring "RER"
            inputLinksIn acts `shouldBe` [Just actUUID1]
            usLocationOverrides summary
                `shouldBe` [ LocationOverride
                                { loConsumer = "power plant"
                                , loConsumerLocation = "BG"
                                , loFlowName = "Natural gas"
                                , loDeclared = "RER"
                                , loLinked = "BG"
                                , loDatasetNumber = 300474
                                }
                           ]

        it "records no override when the declared location names no dataset" $ do
            let (acts, summary) = linkPlantDeclaring "ENTSO"
            inputLinksIn acts `shouldBe` [Just actUUID1]
            usLocationOverrides summary `shouldBe` []

        -- One number, several suppliers: the block was allocated into a heat
        -- dataset and an electricity one, both published under number 7. Only
        -- the product name says which the input meant, and nothing else can:
        -- "Heat" is made in two places, so neither the name alone nor the name
        -- with a location the input does not declare reaches a dataset.
        it "links a numbered input to the coproduct its product names" $ do
            let rivalHeatUUID = read "bbbbbbbb-0000-0000-0000-000000000004" :: UUID.UUID
                cogenHeat = ((actUUID1, flowUUID1), minimalActivity "cogeneration, heat" "GLO" [refExchange flowUUID1])
                cogenPower = ((actUUID2, flowUUID2), minimalActivity "cogeneration, electricity" "GLO" [refExchange flowUUID2])
                boilerHeat = ((missingActUUID, rivalHeatUUID), minimalActivity "heat, boiler" "FR" [refExchange rivalHeatUUID])
                greenhouse =
                    ( (consumerUUID, breadUUID)
                    , minimalActivity "greenhouse" "CH" [refExchange breadUUID, buyingDataset 7 (inputExchange flowUUID1 "")]
                    )
                names = [(flowUUID1, "Heat"), (flowUUID2, "Electricity"), (rivalHeatUUID, "Heat"), (breadUUID, "Bread")]
                -- The electricity coproduct is read last, which is the one a
                -- table keeping a single dataset per number would have kept.
                dsIndex = hvDatasetNumbers (harvestOf [numbered (actUUID1, flowUUID1), numbered (actUUID2, flowUUID2)])
                db = simpleDBOf [cogenHeat, cogenPower, boilerHeat, greenhouse] names
                (acts, _) = fixAllActivities (ecoSpold1LinkContext M.empty dsIndex db) (sdbActivities db)
            inputLinksIn acts `shouldBe` [Just actUUID1]

        -- Two coproducts of one block published under one product name leave
        -- the number nothing to choose on, so it answers nothing and the tiers
        -- below take their turn.
        it "leaves a numbered input unlinked when two coproducts share its product name" $ do
            let heatA = ((actUUID1, flowUUID1), minimalActivity "cogeneration, heat a" "GLO" [refExchange flowUUID1])
                heatB = ((actUUID2, flowUUID2), minimalActivity "cogeneration, heat b" "GLO" [refExchange flowUUID2])
                greenhouse =
                    ( (consumerUUID, breadUUID)
                    , minimalActivity "greenhouse" "CH" [refExchange breadUUID, buyingDataset 7 (inputExchange flowUUID1 "")]
                    )
                names = [(flowUUID1, "Heat"), (flowUUID2, "Heat"), (breadUUID, "Bread")]
                dsIndex = hvDatasetNumbers (harvestOf [numbered (actUUID1, flowUUID1), numbered (actUUID2, flowUUID2)])
                db = simpleDBOf [heatA, heatB, greenhouse] names
                (acts, _) = fixAllActivities (ecoSpold1LinkContext M.empty dsIndex db) (sdbActivities db)
            inputLinksIn acts `shouldBe` [Nothing]

        -- Two exports of one block share a product name and a location, so the
        -- key reaches both and the ranking picks; the retired one holds the
        -- later identifier, which is what used to decide.
        it "links to the block still in service, and says the choice was made" $ do
            let live = ((actUUID1, flowUUID1), minimalActivity "wheat production, z" "GLO" [refExchange flowUUID1])
                old = ((actUUID2, flowUUID2), retired (minimalActivity "wheat production, a" "GLO" [refExchange flowUUID2]))
                consumer =
                    ( (consumerUUID, breadUUID)
                    , minimalActivity "bread production" "CH" [refExchange breadUUID, inputExchange flowUUID1 "GLO"]
                    )
                names = [(flowUUID1, "Wheat"), (flowUUID2, "Wheat"), (breadUUID, "Bread")]
                db = simpleDBOf [live, old, consumer] names
                (acts, summary) = fixAllActivities (ecoSpold1LinkContext M.empty M.empty db) (sdbActivities db)
            inputLinksIn acts `shouldBe` [Just actUUID1]
            usAmbiguousProducers summary
                `shouldBe` [AmbiguousProducer{apProduct = "Wheat", apChosen = "wheat production, z", apCandidates = 2}]

    -- -----------------------------------------------------------------------
    -- countTotalTechInputs / countUnlinkedExchanges / collectUnlinkedProductNames
    -- (integration tests via SAMPLE.min3)
    -- -----------------------------------------------------------------------
    describe "countTotalTechInputs" $ do
        it "counts all technosphere inputs in SAMPLE.min3" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let sdb = Types.toSimpleDatabase db
            countTotalTechInputs sdb `shouldSatisfy` (> 0)

        it "is what the search for suppliers in other databases counts" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let sdb = Types.toSimpleDatabase db
            cdlTotalInputs (findAllCrossDBLinks emptyLinkingContext sdb) `shouldBe` countTotalTechInputs sdb

    describe "countUnlinkedExchanges" $ do
        it "returns 0 for fully linked SAMPLE.min3" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let sdb = Types.toSimpleDatabase db
            countUnlinkedExchanges sdb `shouldBe` 0

    describe "collectUnlinkedProductNames" $ do
        it "returns empty map for fully linked SAMPLE.min3" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let sdb = Types.toSimpleDatabase db
            M.null (collectUnlinkedProductNames sdb) `shouldBe` True

    -- A partial EcoSpold2 import carries non-nil activityLinkIds that point at
    -- background activities it doesn't ship. Those links must read as unlinked,
    -- not silently masquerade as resolved internal links (the matrix builder
    -- drops them, so the score would otherwise undercount with no warning).
    describe "countUnlinkedExchanges (producer presence)" $ do
        it "counts a non-nil link to an absent activity as unlinked" $ do
            let consumer = minimalActivity "lyocell fibre" "GLO" [refExchange flowUUID1, linkedInput missingActUUID flowUUID2]
                sdb = simpleDBOf [((actUUID1, flowUUID1), consumer)] [(flowUUID1, "lyocell fibre"), (flowUUID2, "chemical, inorganic")]
            countUnlinkedExchanges sdb `shouldBe` 1

        it "does not count a non-nil link to a present activity" $ do
            let consumer = minimalActivity "lyocell fibre" "GLO" [refExchange flowUUID1, linkedInput actUUID2 flowUUID2]
                supplier = minimalActivity "chemical, inorganic" "GLO" [refExchange flowUUID2]
                sdb = simpleDBOf [((actUUID1, flowUUID1), consumer), ((actUUID2, flowUUID2), supplier)] [(flowUUID1, "lyocell fibre"), (flowUUID2, "chemical, inorganic")]
            countUnlinkedExchanges sdb `shouldBe` 0

    describe "collectUnlinkedProductNames (producer presence)" $ do
        it "surfaces the product of a dangling non-nil link" $ do
            let consumer = minimalActivity "lyocell fibre" "GLO" [refExchange flowUUID1, linkedInput missingActUUID flowUUID2]
                sdb = simpleDBOf [((actUUID1, flowUUID1), consumer)] [(flowUUID1, "lyocell fibre"), (flowUUID2, "chemical, inorganic")]
            collectUnlinkedProductNames sdb `shouldBe` M.fromList [("chemical, inorganic", 1)]

    -- A treatment process's reference input (ReferenceInput) is a self-edge the
    -- matrix builder skips, not a supplier demand. Counting it would drag a
    -- solvable treatment database below 100% complete and wrongly refuse
    -- finalize, so it must stay out of both the total and the unlinked tally.
    describe "reference inputs are not supplier demands" $ do
        it "excludes a treatment ReferenceInput from the input total" $ do
            let treatment = minimalActivity "waste treatment" "GLO" [referenceInput flowUUID1, linkedInput actUUID2 flowUUID2]
                supplier = minimalActivity "electricity" "GLO" [refExchange flowUUID2]
                sdb = simpleDBOf [((actUUID1, flowUUID1), treatment), ((actUUID2, flowUUID2), supplier)] [(flowUUID1, "waste"), (flowUUID2, "electricity")]
            -- only the linked electricity input is a demand; the ReferenceInput is not
            countTotalTechInputs sdb `shouldBe` 1

        it "does not count a nil-link ReferenceInput as unlinked" $ do
            let treatment = minimalActivity "waste treatment" "GLO" [referenceInput flowUUID1]
                sdb = simpleDBOf [((actUUID1, flowUUID1), treatment)] [(flowUUID1, "waste")]
            countUnlinkedExchanges sdb `shouldBe` 0

    -- ---------------------------------------------------------------------
    -- activityNormFactor – exercises every TechRole branch so the
    -- treatment-process (ReferenceInput) case can't silently regress to
    -- the "no reference output" 1.0 fallback.
    -- ---------------------------------------------------------------------
    describe "activityNormFactor" $ do
        let actUUID = actUUID1
            prodUUID = flowUUID1
            wasteUUID = flowUUID2
            withRole role amt fid =
                TechnosphereExchange
                    { techFlowId = fid
                    , techAmount = amt
                    , techUnitId = UUID.nil
                    , techRole = role
                    , techActivityLinkId = Nothing
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = ""
                    , techComment = Nothing
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
        it "returns the reference output amount for a normal producer" $ do
            let act = minimalActivity "producer" "GLO" [withRole ReferenceProduct 3.0 prodUUID]
            activityNormFactor act (actUUID, prodUUID) `shouldBe` 3.0

        it "returns abs(reference-input amount) for a treatment process" $ do
            -- ReferenceInput is the only role that drives the refInputs fallback;
            -- SimaPro waste-treatment processes encode a negative amount.
            let act = minimalActivity "incineration" "GLO" [withRole ReferenceInput (-2.5) wasteUUID]
            activityNormFactor act (actUUID, wasteUUID) `shouldBe` 2.5

        it "falls back to 1.0 when no reference exchange is present" $ do
            let act = minimalActivity "empty" "GLO" [withRole Input 1.0 wasteUUID]
            activityNormFactor act (actUUID, prodUUID) `shouldBe` 1.0

        it "subtracts self-loop consumption from the reference output" $ do
            let selfInput =
                    (withRole Input 0.2 prodUUID){techActivityLinkId = Just actUUID}
                refOut = withRole ReferenceProduct 1.0 prodUUID
                act = minimalActivity "self-looper" "GLO" [refOut, selfInput]
            activityNormFactor act (actUUID, prodUUID) `shouldBe` 0.8

        it "ignores Coproduct exchanges when computing the norm" $ do
            -- Coproducts are outputs but don't contribute to the activity's
            -- reference-output sum. An activity with only Coproducts (no
            -- ReferenceProduct, no ReferenceInput) hits the 1.0 fallback,
            -- not "sum of all outputs".
            let coproduct = withRole Coproduct 7.0 wasteUUID
                act = minimalActivity "coproduct-only" "GLO" [coproduct]
            activityNormFactor act (actUUID, prodUUID) `shouldBe` 1.0

    describe "activity classifications (full-load integration)" $ do
        it "EcoSpold2 SAMPLE.min3: every activity carries a non-empty classification map" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let activities = V.toList $ dbActivities db
            any (M.null . activityClassification) activities `shouldBe` False

        it "EcoSpold2 SAMPLE.min3: surfaces ISIC rev.4 ecoinvent values" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let activities = V.toList $ dbActivities db
                isicValues =
                    [ v
                    | a <- activities
                    , Just v <- [M.lookup "ISIC rev.4 ecoinvent" (activityClassification a)]
                    ]
            isicValues `shouldContain` ["2394:Manufacture of cement"]
            isicValues `shouldContain` ["0810:Quarrying of stone, sand and clay"]

        it "EcoSpold2 SAMPLE.min3: surfaces CPC values" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            let activities = V.toList $ dbActivities db
                cpcValues =
                    [ v
                    | a <- activities
                    , Just v <- [M.lookup "CPC" (activityClassification a)]
                    ]
            cpcValues `shouldBe` ["3744:Cement"]

        it "EcoSpold1 SAMPLE.ecospold1: category and subCategory promoted to classifications" $ do
            db <- loadSampleDatabase "SAMPLE.ecospold1"
            let activities = V.toList $ dbActivities db
            length activities `shouldSatisfy` (>= 1)
            let cls = activityClassification (head activities)
            M.lookup "Category" cls `shouldBe` Just "Energy"
            M.lookup "SubCategory" cls `shouldBe` Just "Electricity"

-- | The same EcoSpold 2 text with the @id@ its @\<activity\>@ states taken off.
withoutActivityId :: String -> String
withoutActivityId contents =
    T.unpack (before <> beforeId <> T.drop 1 (T.dropWhile (/= '"') (T.drop (T.length " id=\"") fromId)))
  where
    (before, fromActivity) = T.breakOn "<activity " (T.pack contents)
    (beforeId, fromId) = T.breakOn " id=\"" fromActivity

{- | One EcoSpold 2 block with two product outputs, each stating a dry mass, so
a load keyed on that property divides it into two processes. Written here
rather than kept under @test-data@ because what it is for is the division, not
the numbers.
-}
twoProductsCarryingDryMass :: String
twoProductsCarryingDryMass =
    unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold02\">"
        , "  <activityDataset>"
        , "    <activityDescription>"
        , "      <activity id=\"aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa\" activityNameId=\"two-outputs\">"
        , "        <activityName xml:lang=\"en\">Two outputs</activityName>"
        , "      </activity>"
        , "      <geography geographyId=\"TEST\"><shortname xml:lang=\"en\">TEST</shortname></geography>"
        , "    </activityDescription>"
        , "    <flowData>"
        , "      <intermediateExchange id=\"ref\" unitId=\"unit-kg\" amount=\"1.0\""
        , "                            intermediateExchangeId=\"bbbbbbbb-bbbb-bbbb-bbbb-bbbbbbbbbbbb\">"
        , "        <name xml:lang=\"en\">Cheese</name>"
        , "        <unitName xml:lang=\"en\">kg</unitName>"
        , "        <property propertyId=\"p1\" amount=\"0.6\" unitId=\"unit-kg\">"
        , "          <name xml:lang=\"en\">dry mass</name>"
        , "          <unitName xml:lang=\"en\">kg</unitName>"
        , "        </property>"
        , "        <outputGroup>0</outputGroup>"
        , "      </intermediateExchange>"
        , "      <intermediateExchange id=\"co\" unitId=\"unit-kg\" amount=\"2.0\""
        , "                            intermediateExchangeId=\"cccccccc-cccc-cccc-cccc-cccccccccccc\">"
        , "        <name xml:lang=\"en\">Whey</name>"
        , "        <unitName xml:lang=\"en\">kg</unitName>"
        , "        <property propertyId=\"p1\" amount=\"0.1\" unitId=\"unit-kg\">"
        , "          <name xml:lang=\"en\">dry mass</name>"
        , "          <unitName xml:lang=\"en\">kg</unitName>"
        , "        </property>"
        , "        <outputGroup>2</outputGroup>"
        , "      </intermediateExchange>"
        , "      <intermediateExchange id=\"in\" unitId=\"unit-kg\" amount=\"10.0\""
        , "                            intermediateExchangeId=\"dddddddd-dddd-dddd-dddd-dddddddddddd\">"
        , "        <name xml:lang=\"en\">Milk</name>"
        , "        <unitName xml:lang=\"en\">kg</unitName>"
        , "        <inputGroup>5</inputGroup>"
        , "      </intermediateExchange>"
        , "    </flowData>"
        , "  </activityDataset>"
        , "</ecoSpold>"
        ]

-- | Linking against no other database.
emptyLinkingContext :: LinkingContext
emptyLinkingContext =
    LinkingContext
        { lcIndexedDatabases = []
        , lcSynonymDB = emptySynonymDB
        , lcUnitConfig = defaultUnitConfig
        , lcThreshold = defaultLinkingThreshold
        , lcLocationHierarchy = locationHierarchy
        , lcGeographyPolicy = GeoGlobal
        , lcSupplierAliases = emptyAliasMap
        }
