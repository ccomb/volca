{-# LANGUAGE OverloadedStrings #-}

{- | The formats that name a supplier rather than point at it: each input must
come back from the supplier it was bought from, within the file and across a
dependency, or the export must refuse.
-}
module ExportSupplierSpec (spec) where

import qualified BrightwayExcel.Writer as BE
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import Data.Word (Word32)
import Database (buildDatabaseWithMatrices)
import Database.CrossLinking (buildIndexedDatabase)
import Database.ExportNote (ExportNote (..))
import Database.ExportSupplier (Dependencies (..), Elsewhere (..), dependenciesOf, noDependencies)
import Database.Loader (defaultLoadOptions, fixActivityLinksWithCrossDB, loadDatabase, loadSimaProCSV)
import ILCD.Parser (parseILCDDirectory)
import qualified ILCD.Writer as ILCD
import ILCDWriterSpec (supportingDeclarations)
import qualified SimaPro.Writer as SP
import SubstanceRegistry (Cas (..))
import SynonymDB (emptySynonymDB)
import System.IO (hClose)
import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)
import Test.Hspec
import TestHelpers (shippedHierarchy)
import Types
import UnitConversion (defaultUnitConfig)

spec :: Spec
spec = do
    describe "SimaPro CSV" $ do
        it "brings each gin back to its own farm" $ do
            db <- loadSimaPro =<< simaPro noDependencies (fixture "IN")
            map (supplierOf db) ["gin A", "gin B"] `shouldBe` [Just "farm A", Just "farm B"]

        it "names a supplier of a dependency by its activity and location" $ do
            out <- simaPro dependencies (fixture "IN")
            rowsUnder out "Materials/fuels"
                `shouldSatisfy` any ("power {TR}| power market | U;" `T.isPrefixOf`)

        it "refuses two makers of one product with one name at one place" $
            SP.serializeSimaProCSV SP.defaultWriterConfig (renamed "farm B" "farm A" (fixture "IN")) `shouldSatisfy` isLeft

        it "refuses a maker of a shared product stating no location" $
            SP.serializeSimaProCSV SP.defaultWriterConfig (fixture "") `shouldSatisfy` isLeft

        it "refuses a shared product whose name already states a location" $
            SP.serializeSimaProCSV SP.defaultWriterConfig (seedNamed "seed {IN}" (fixture "IN")) `shouldSatisfy` isLeft

        it "refuses a supplier of a dependency stating no location" $
            SP.serializeSimaProCSV
                SP.defaultWriterConfig{SP.wcDependencies = Dependencies (M.singleton (millU, yarnU, 2) (Elsewhere "background" "power market" "" PositiveReference [] "" [] Nothing))}
                (fixture "IN")
                `shouldSatisfy` isLeft

        -- A maker stating no place has nothing to be named by but its product.
        it "names each product row by its maker, and by the product alone for a maker stating no location" $ do
            out <- simaPro noDependencies (farmsOnly (fixture ""))
            map (T.takeWhile (/= ';')) (rowsUnder out "Products") `shouldMatchList` ["seed {IN}| farm A | U", "seed"]

        it "brings a substitution back to the farm it stands in for" $ do
            db <- loadSimaPro =<< simaPro noDependencies (avoiding (fixture "IN"))
            linkedFrom AvoidedProduct db "gin B" `shouldBe` Just "farm A"

    describe "Brightway workbook" $ do
        it "brings each gin back to its own farm" $ do
            db <- loadBrightway (fixture "IN")
            map (supplierOf db) ["gin A", "gin B"] `shouldBe` [Just "farm A", Just "farm B"]

        it "names a supplier of a dependency in its name, location and database columns" $
            BE.sheetRows BE.defaultWriterConfig{BE.wcDependencies = dependencies} (fixture "IN")
                `shouldSatisfy` any (\row -> all (`elem` row) [BE.CText "power market", BE.CText "power", BE.CText "TR", BE.CText "background"])

        it "refuses two makers of one product with one name at one place" $
            BE.renderWorkbook BE.defaultWriterConfig (renamed "farm B" "farm A" (fixture "IN")) `shouldSatisfy` isLeft

        it "brings a substitution back to the farm it stands in for" $ do
            db <- loadBrightway (avoiding (fixture "IN"))
            linkedFrom AvoidedProduct db "gin B" `shouldBe` Just "farm A"

    describe "ILCD" $ do
        it "brings each gin back to its own farm when the farms are at two places" $ do
            db <- ilcdRoundTrip (fixture "BR")
            map (supplierOf db) ["gin A", "gin B"] `shouldBe` [Just "farm A", Just "farm B"]

        -- Farm B in RER: the place gin B's input is written with, which the Environmental Footprint does not take.
        it "leaves out, under a declared profile, the place a line takes from its maker, and names its process alone" $ do
            d <- either fail pure (A.eitherDecode supportingDeclarations)
            (_, notes) <- either (fail . T.unpack) pure (ILCD.writeILCDArchiveWithNotes ILCD.defaultWriteOptions{ILCD.woDeclarations = Just d} (fixture "RER"))
            [enItems note | note <- notes, "does not take as the region of a flow" `T.isInfixOf` enSentence note] `shouldBe` [["gin B"]]
            let placesIn opts = [T.count "<location>" (TE.decodeUtf8 bytes) | (path, bytes) <- ILCD.ilcdFiles opts (fixture "RER"), "processes/" `T.isPrefixOf` T.pack path]
            sum (placesIn ILCD.defaultWriteOptions{ILCD.woDeclarations = Just d}) `shouldBe` sum (placesIn ILCD.defaultWriteOptions) - 1

        it "refuses two makers of one product at one place" $
            ILCD.writeILCDArchive ILCD.defaultWriteOptions (fixture "IN") `shouldSatisfy` isLeft

        -- The mill is in TR, where the background also makes power: only the written place sends it to CH.
        it "brings an input back to its supplier in a dependency, by the product and the place it is written with" $ do
            db <- ilcdRoundTripWith (Dependencies (M.singleton (millU, yarnU, 2) (Elsewhere "background" "power, CH" "CH" PositiveReference [] "" [] Nothing))) (fixture "BR")
            (_, stats) <- fixActivityLinksWithCrossDB [buildIndexedDatabase "background" emptySynonymDB twoPlaces] emptySynonymDB defaultUnitConfig shippedHierarchy GeoGlobal db
            [(cdlSupplierActUUID l, cdlCoefficient l) | l <- cdlLinks stats] `shouldBe` [(marketCHU, 2.0)]

        it "refuses a supplier of a dependency that makes its product at its place twice, naming both" $
            ILCD.writeILCDArchive ILCD.defaultWriteOptions{ILCD.woDependencies = Dependencies (M.singleton (millU, yarnU, 2) (Elsewhere "background" "power market" "TR" PositiveReference ["power plant"] "" [] Nothing))} (fixture "BR")
                `shouldSatisfy` either (\why -> all (`T.isInfixOf` why) ["power market", "power plant"]) (const False)

        it "refuses a supplier of a dependency stating no location" $
            ILCD.writeILCDArchive ILCD.defaultWriteOptions{ILCD.woDependencies = Dependencies (M.singleton (millU, yarnU, 2) (Elsewhere "background" "power market" "" PositiveReference [] "" [] Nothing))} (fixture "BR")
                `shouldSatisfy` isLeft

        it "refuses a supplier of a dependency whose product a process of the package also makes, naming it" $
            ILCD.writeILCDArchive ILCD.defaultWriteOptions{ILCD.woDependencies = dependencies} (makingPower (fixture "BR"))
                `shouldSatisfy` either ("power station" `T.isInfixOf`) (const False)

        it "keeps an input on its supplier in a dependency when an export with models merges the lines before it" $ do
            let opts =
                    ILCD.defaultWriteOptions
                        { ILCD.woDependencies = Dependencies (M.singleton (millU, yarnU, 3) (Elsewhere "background" "power, CH" "CH" PositiveReference [] "" [] Nothing))
                        , ILCD.woAggregates = M.singleton (ginAU, fibreAU) (ILCD.Aggregate M.empty [] (Just (M.singleton (ginAU, fibreAU) 1)))
                        }
            (files, _) <- either (fail . T.unpack) pure (ILCD.packaged opts (fibreTwice (fixture "BR")))
            [() | (path, bytes) <- files, path == "processes/" <> UUID.toString millU <> ".xml", "<location>CH</location>" `T.isInfixOf` TE.decodeUtf8 bytes] `shouldBe` [()]

        it "refuses an input linked to a process neither it nor a dependency holds" $
            ILCD.writeILCDArchive ILCD.defaultWriteOptions (linkedPower marketU (fixture "BR")) `shouldSatisfy` isLeft

    describe "dependenciesOf" $ do
        it "names the other activities of the dependency making the product at the supplier's place" $ do
            let background = buildIndexedDatabase "background" emptySynonymDB (withPlant backgroundDb)
            (linked, stats) <- fixActivityLinksWithCrossDB [background] emptySynonymDB defaultUnitConfig shippedHierarchy GeoGlobal (fixture "BR")
            built <- either (fail . T.unpack) pure =<< buildDatabaseWithMatrices (BuildInputs defaultUnitConfig M.empty ReadDeclared []) linked
            Dependencies found <- either (fail . T.unpack) pure (dependenciesOf (M.singleton "background" background) built{dbCrossDBLinks = cdlLinks stats})
            map elTwins (M.elems found) `shouldSatisfy` (`elem` [[["power plant"]], [["power market"]]])

        it "finds the input the engine linked, at its place among the exported exchanges" $ do
            let background = buildIndexedDatabase "background" emptySynonymDB backgroundDb
            (linked, stats) <- fixActivityLinksWithCrossDB [background] emptySynonymDB defaultUnitConfig shippedHierarchy GeoGlobal (fixture "BR")
            built <- either (fail . T.unpack) pure =<< buildDatabaseWithMatrices (BuildInputs defaultUnitConfig M.empty ReadDeclared []) linked
            let db = built{dbCrossDBLinks = cdlLinks stats}
                exported = toSimpleDatabase db
            Dependencies found <- either (fail . T.unpack) pure (dependenciesOf (M.singleton "background" background) db)
            [ (elsewhere, flowName exported ex)
              | ((act, prod, i), elsewhere) <- M.toList found
              , Just consumer <- [M.lookup (act, prod) (sdbActivities exported)]
              , ex <- take 1 (drop i (exchanges consumer))
              ]
                `shouldBe` [(Elsewhere "background" "power market" "TR" PositiveReference [] "kg" [] Nothing, "power")]
            out <- simaPro (Dependencies found) exported
            rowsUnder out "Materials/fuels"
                `shouldSatisfy` any ("power {TR}| power market | U;" `T.isPrefixOf`)

-- ---------------------------------------------------------------------------
-- Writing and reading back
-- ---------------------------------------------------------------------------

simaPro :: Dependencies -> SimpleDatabase -> IO BS.ByteString
simaPro deps = either (fail . T.unpack) pure . SP.serializeSimaProCSV SP.defaultWriterConfig{SP.wcDependencies = deps}

loadSimaPro :: BS.ByteString -> IO SimpleDatabase
loadSimaPro bytes = withSystemTempFile "export-supplier.csv" $ \path h -> do
    BS.hPut h bytes
    hClose h
    either (fail . T.unpack) pure =<< loadSimaProCSV (defaultLoadOptions defaultUnitConfig) path

loadBrightway :: SimpleDatabase -> IO SimpleDatabase
loadBrightway db = withSystemTempFile "export-supplier.xlsx" $ \path h -> do
    bytes <- either (fail . T.unpack) pure (BE.renderWorkbook BE.defaultWriterConfig db)
    BL.hPut h bytes
    hClose h
    either (fail . T.unpack) pure =<< loadDatabase defaultUnitConfig path

ilcdRoundTrip :: SimpleDatabase -> IO SimpleDatabase
ilcdRoundTrip = ilcdRoundTripWith noDependencies

ilcdRoundTripWith :: Dependencies -> SimpleDatabase -> IO SimpleDatabase
ilcdRoundTripWith deps db = withSystemTempDirectory "export-supplier-ilcd" $ \dir -> do
    _ <- either (fail . T.unpack) pure =<< ILCD.writeILCDDatabase ILCD.defaultWriteOptions{ILCD.woDependencies = deps} dir db
    either (fail . T.unpack) pure =<< parseILCDDirectory defaultUnitConfig ReadDeclared dir

-- | The name of the activity a gin buys its seed from, once read back.
supplierOf :: SimpleDatabase -> Text -> Maybe Text
supplierOf = linkedFrom Input

-- | The name of the activity the one seed exchange of this role of a gin links to.
linkedFrom :: TechRole -> SimpleDatabase -> Text -> Maybe Text
linkedFrom role db gin =
    case [ activityName supplier
         | act <- M.elems (sdbActivities db)
         , activityName act == gin
         , TechnosphereExchange{techRole = role', techActivityLinkId = Just link, techFlowId = flow} <- exchanges act
         , role' == role
         , Just "seed" == fmap (T.takeWhile (/= ' ') . tfName) (M.lookup flow (sdbTechFlows db))
         , ((supplierUUID, _), supplier) <- M.toList (sdbActivities db)
         , supplierUUID == link
         ] of
        [name] -> Just name
        _ -> Nothing

flowName :: SimpleDatabase -> Exchange -> Text
flowName db ex = maybe "?" tfName (M.lookup (exchangeFlowId ex) (sdbTechFlows db))

-- | The rows under a section header in every process of a SimaPro export, carriage returns off.
rowsUnder :: BS.ByteString -> Text -> [Text]
rowsUnder out header = go (map (T.dropWhileEnd (== '\r')) (T.lines (TE.decodeUtf8 out)))
  where
    go ls = case drop 1 (dropWhile (/= header) ls) of
        [] -> []
        rest -> let (rows, after) = break T.null rest in rows ++ go after

-- ---------------------------------------------------------------------------
-- Fixture
-- ---------------------------------------------------------------------------

-- | The mill's power, bought from an activity of a database it depends on.
dependencies :: Dependencies
dependencies = Dependencies (M.singleton (millU, yarnU, 2) (Elsewhere "background" "power market" "TR" PositiveReference [] "" [] Nothing))

{- | Two farms making one product, « seed », farm A in IN and farm B at the
place given; each gin buys its seed from one of them, and the mill buys
power nobody in the file makes.
-}
fixture :: Text -> SimpleDatabase
fixture farmBAt =
    simple
        [ ((farmAU, seedU), activity "farm A" "IN" [reference seedU])
        , ((farmBU, seedU), activity "farm B" farmBAt [reference seedU])
        , ((ginAU, fibreAU), activity "gin A" "IN" [reference fibreAU, input seedU (Just farmAU)])
        , ((ginBU, fibreBU), activity "gin B" "IN" [reference fibreBU, input seedU (Just farmBU)])
        , ((millU, yarnU), activity "mill" "TR" [reference yarnU, input fibreAU (Just ginAU), input powerU Nothing])
        ]
        [(seedU, "seed"), (fibreAU, "fibre A"), (fibreBU, "fibre B"), (yarnU, "yarn"), (powerU, "power")]

-- | The database the mill's power comes from.
backgroundDb :: SimpleDatabase
backgroundDb = simple [((marketU, powerU), activity "power market" "TR" [reference powerU])] [(powerU, "power")]

-- | A background making power in TR and in CH.
twoPlaces :: SimpleDatabase
twoPlaces = backgroundDb{sdbActivities = M.insert (marketCHU, powerU) (activity "power, CH" "CH" [reference powerU]) (sdbActivities backgroundDb)}

-- | A background whose power plant makes power in TR beside the market.
withPlant :: SimpleDatabase -> SimpleDatabase
withPlant db = db{sdbActivities = M.insert (marketCHU, powerU) (activity "power plant" "TR" [reference powerU]) (sdbActivities db)}

-- | A power station of the package makes the power the mill buys elsewhere.
makingPower :: SimpleDatabase -> SimpleDatabase
makingPower db = db{sdbActivities = M.insert (marketCHU, powerU) (activity "power station" "TR" [reference powerU]) (sdbActivities db)}

-- | The mill's power linked to this process.
linkedPower :: UUID -> SimpleDatabase -> SimpleDatabase
linkedPower supplier db = db{sdbActivities = M.adjust (\a -> a{activityLines = packExchanges [if exchangeFlowId ex == powerU then ex{techActivityLinkId = Just supplier} else ex | ex <- exchanges a]}) (millU, yarnU) (sdbActivities db)}

-- | The mill taking its fibre on two lines, both from gin A, before its power.
fibreTwice :: SimpleDatabase -> SimpleDatabase
fibreTwice db = db{sdbActivities = M.adjust (\a -> a{activityLines = packExchanges (concat [if exchangeFlowId ex == fibreAU then [ex, ex] else [ex] | ex <- exchanges a])}) (millU, yarnU) (sdbActivities db)}

-- | The two farms alone, whose seed nobody in the file buys.
farmsOnly :: SimpleDatabase -> SimpleDatabase
farmsOnly db = db{sdbActivities = M.filterWithKey (\(act, _) _ -> act `elem` [farmAU, farmBU]) (sdbActivities db)}

-- | Gin B's fibre also stands in for seed from farm A.
avoiding :: SimpleDatabase -> SimpleDatabase
avoiding db = db{sdbActivities = M.adjust (\a -> a{activityLines = packExchanges (exchanges a ++ [avoided])}) (ginBU, fibreBU) (sdbActivities db)}
  where
    avoided = TechnosphereExchange seedU 0.5 kgU AvoidedProduct (Just farmAU) ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing

renamed :: Text -> Text -> SimpleDatabase -> SimpleDatabase
renamed from to db = db{sdbActivities = M.map (\a -> if activityName a == from then a{activityName = to} else a) (sdbActivities db)}

seedNamed :: Text -> SimpleDatabase -> SimpleDatabase
seedNamed name db = db{sdbTechFlows = M.adjust (\f -> f{tfName = name}) seedU (sdbTechFlows db)}

simple :: [((UUID, UUID), Activity)] -> [(UUID, Text)] -> SimpleDatabase
simple acts flows =
    SimpleDatabase
        { sdbActivities = M.fromList acts
        , sdbTechFlows = M.fromList [(u, TechnosphereFlow u name kgU M.empty CasAbsent Nothing) | (u, name) <- flows]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = M.singleton kgU (Unit kgU "kg" "kg" "")
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

activity :: Text -> Text -> [Exchange] -> Activity
activity name location exs =
    Activity name [] [] M.empty M.empty location LocationDeclared "kg" (packExchanges exs) M.empty Nothing Nothing Nothing noDates noEdition noQualityRating

reference :: UUID -> Exchange
reference flow = TechnosphereExchange flow 1.0 kgU ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing

input :: UUID -> Maybe UUID -> Exchange
input flow link = TechnosphereExchange flow 2.0 kgU Input link ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing

testUUID :: Word32 -> UUID
testUUID n = UUID.fromWords n 0x4000 0x8000 1

farmAU, farmBU, ginAU, ginBU, millU, marketU, marketCHU, seedU, fibreAU, fibreBU, yarnU, powerU, kgU :: UUID
farmAU = testUUID 0x10
farmBU = testUUID 0x11
ginAU = testUUID 0x12
ginBU = testUUID 0x13
millU = testUUID 0x14
marketU = testUUID 0x15
marketCHU = testUUID 0x16
seedU = testUUID 0xa0
fibreAU = testUUID 0xa1
fibreBU = testUUID 0xa2
yarnU = testUUID 0xa3
powerU = testUUID 0xa4
kgU = testUUID 0x01
