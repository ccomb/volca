{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module EcoSpold1Spec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString.Char8 as BC
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import SubstanceRegistry (readCas)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Database.Loader (defaultBuildInputs, loadDatabaseWithLocationAliases)
import EcoSpold.Common (MadeUpDates (..), ParsedDataset (..), madeUpText)
import EcoSpold.Parser1
import Progress (LogLine (llText), getLogLines)
import Types
import UnitConversion (defaultUnitConfig)

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Minimal valid EcoSpold1 XML with one reference product and one air emission
minimalXml :: BC.ByteString
minimalXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"42\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"electricity production\" category=\"Energy\""
        , "                           subCategory=\"Electricity\" unit=\"kWh\""
        , "                           generalComment=\"A comment\"/>"
        , "        <geography location=\"DE\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"electricity, high voltage\" category=\"Energy\""
        , "                subCategory=\"Electricity\" unit=\"kWh\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\" category=\"air\""
        , "                subCategory=\"low population density\" unit=\"kg\" meanValue=\"0.05\""
        , "                CASNumber=\"124-38-9\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"3\" name=\"natural gas\" category=\"resource\""
        , "                subCategory=\"in ground\" unit=\"MJ\" meanValue=\"10.0\">"
        , "        <inputGroup>4</inputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"4\" name=\"fuel oil\" category=\"Liquid fuels\""
        , "                unit=\"kg\" meanValue=\"2.0\">"
        , "        <inputGroup>5</inputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | A dataset naming neither its activity nor its reference unit: both are
read as placeholders, which is what the reading has to say out loud.
-}
namelessXml :: BC.ByteString
namelessXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"7\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <geography location=\"DE\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"electricity, high voltage\" category=\"Energy\""
        , "                subCategory=\"Electricity\" unit=\"kWh\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

-- | A line of 'minimalXml', its reference function stating the infrastructure flag given.
withInfrastructure :: BC.ByteString -> BC.ByteString -> BC.ByteString
withInfrastructure stated line
    | "        <referenceFunction " `BC.isPrefixOf` line = "        <referenceFunction infrastructureProcess=\"" <> stated <> "\" " <> BC.drop 27 line
    | otherwise = line

-- | 'minimalXml' with the @number@ attribute taken off its dataset element.
unnumberedXml :: BC.ByteString
unnumberedXml = BC.unlines (map withoutNumber (BC.lines minimalXml))
  where
    withoutNumber :: BC.ByteString -> BC.ByteString
    withoutNumber line
        | "  <dataset number=" `BC.isPrefixOf` line = "  <dataset>"
        | otherwise = line

{- | The same two elementary flows as 'minimalXml', in another dataset written
by another author. The @<person number>@ sits where EcoSpold1 metadata really
carries one: under @<dataset>@, after the dataset's own number. The reference
product repeats the dataset's number, which is what every export observed does
and what lets a consumer name this dataset as its supplier.
-}
otherAuthorXml :: BC.ByteString
otherAuthorXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"43\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"heat production\" category=\"Energy\""
        , "                           subCategory=\"Heat\" unit=\"MJ\"/>"
        , "        <geography location=\"FR\" />"
        , "      </processInformation>"
        , "      <administrativeInformation>"
        , "        <dataGeneratorAndPublication person=\"777\" />"
        , "        <person number=\"777\" name=\"Doe\" />"
        , "      </administrativeInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"43\" name=\"heat, district network\" category=\"Energy\""
        , "                subCategory=\"Heat\" unit=\"MJ\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\" category=\"air\""
        , "                subCategory=\"low population density\" unit=\"kg\" meanValue=\"0.08\""
        , "                CASNumber=\"124-38-9\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"3\" name=\"natural gas\" category=\"resource\""
        , "                subCategory=\"in ground\" unit=\"MJ\" meanValue=\"14.0\">"
        , "        <inputGroup>4</inputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | Fixture exercising per-exchange `generalComment` attribute.
Exchange #1 (reference) carries a comment, #2 has none. The
referenceFunction also carries an activity-level generalComment to
regression-check that the two paths don't cross-contaminate.
-}
commentXml :: BC.ByteString
commentXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"99\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"steel mill\" category=\"metals\""
        , "                           subCategory=\"steel\" unit=\"kg\""
        , "                           generalComment=\"Process-level note\"/>"
        , "        <geography location=\"GLO\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"steel\" category=\"metals\" unit=\"kg\""
        , "                meanValue=\"1.0\" generalComment=\"Global&#10;\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"iron ore\" category=\"resource\""
        , "                subCategory=\"in ground\" unit=\"kg\" meanValue=\"1.5\">"
        , "        <inputGroup>4</inputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

-- | Multi-dataset EcoSpold1 XML
multiDatasetXml :: BC.ByteString
multiDatasetXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"1\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"process A\" unit=\"kg\"/>"
        , "        <geography location=\"CH\" />"
        , "      </processInformation>"
        , "      <administrativeInformation>"
        , "        <person number=\"777\" name=\"Doe\" />"
        , "      </administrativeInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"product A\" category=\"goods\" unit=\"kg\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "  <dataset number=\"2\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"process B\" unit=\"kg\"/>"
        , "        <geography location=\"FR\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"product B\" category=\"goods\" unit=\"kg\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | A placeholder process as some EcoSpold 1 exports write it: the flower draws
a young plant from a second dataset of the same file, and that dataset names
its product but carries no inventory at all, an empty @\<flowData/\>@.
-}
emptyInventoryXml :: BC.ByteString
emptyInventoryXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"1\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"Anemone\" unit=\"p\"/>"
        , "        <geography location=\"FR\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"Anemone\" category=\"Agricultural\" unit=\"p\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"311\" name=\"Young plant placeholder 1\" location=\"FR\" unit=\"p\" meanValue=\"0.6\">"
        , "        <inputGroup>5</inputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "  <dataset number=\"2\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"Young plant placeholder 1\" amount=\"1.0\" unit=\"p\" category=\"Agricultural\" subCategory=\"Horticultural production\"/>"
        , "        <geography location=\"FR\"/>"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData/>"
        , "  </dataset>"
        , "  <dataset number=\"3\">"
        , "    <flowData/>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | Fixture exercising the 'Final waste flows' export shape. Waste with no
modelled treatment lands on inputGroup=5, the export's way of fitting a fifth
flow class into a four-type model, with the category attribute preserved.
Exchange #1 is the reference product, #2 is such a row: nothing treats it, so
the parser must read it as an elementary flow rather than as a demand on a
supplier that cannot exist.
-}
wasteFlowXml :: BC.ByteString
wasteFlowXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"7\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"aluminium ingot\" category=\"metals\""
        , "                           subCategory=\"primary\" unit=\"kg\"/>"
        , "        <geography location=\"RoW\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"aluminium ingot\" category=\"metals\""
        , "                subCategory=\"primary\" unit=\"kg\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Organic carbon, placed in landfill\""
        , "                category=\"Final waste flows\" subCategory=\"landfill\""
        , "                unit=\"kg\" meanValue=\"0.02\">"
        , "        <inputGroup>5</inputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | The second compartment vocabulary EcoSpold 1 is written in. One family of
exports files an elementary exchange under the bare medium (@air@, as
'minimalXml' has it); another spells the direction out, @emissions to air@, and
abbreviates the subcompartment. Both are the same three media, and a reader
that places only the first leaves every emission of the second with no
compartment at all - which characterizes to zero in every method, in silence.
-}
spelledOutMediaXml :: BC.ByteString
spelledOutMediaXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"11\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"heat production\" category=\"heat\""
        , "                           subCategory=\"others\" unit=\"MJ\"/>"
        , "        <geography location=\"CH\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"heat\" category=\"heat\""
        , "                subCategory=\"others\" unit=\"MJ\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\""
        , "                category=\"emissions to air\" subCategory=\"high. pop.\""
        , "                unit=\"kg\" meanValue=\"0.07\" CASNumber=\"124-38-9\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"3\" name=\"BOD5, Biological Oxygen Demand\""
        , "                category=\"emissions to water\" subCategory=\"river\""
        , "                unit=\"kg\" meanValue=\"0.001\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"4\" name=\"Cadmium\" category=\"emissions to soil\""
        , "                subCategory=\"agricultural\" unit=\"kg\" meanValue=\"1.0E-9\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"5\" name=\"Water, cooling, unspecified natural origin\""
        , "                category=\"resources\" subCategory=\"in water\""
        , "                unit=\"m3\" meanValue=\"0.024\">"
        , "        <inputGroup>4</inputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"6\" name=\"Noise, road, lorry, average\""
        , "                category=\"non material emissions\" subCategory=\"unspecified\""
        , "                unit=\"km\" meanValue=\"0.1\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | An elementary exchange filed under a word that belongs to no medium this
reader knows. There is no right compartment to give it, so the reading says
which word it could not place rather than handing back a flow that scores zero
everywhere and looks like an answer.
-}
unplaceableMediumXml :: BC.ByteString
unplaceableMediumXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"12\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"heat production\" category=\"heat\""
        , "                           subCategory=\"others\" unit=\"MJ\"/>"
        , "        <geography location=\"CH\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"heat\" category=\"heat\""
        , "                subCategory=\"others\" unit=\"MJ\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\""
        , "                category=\"Luft\" subCategory=\"hoch\" unit=\"kg\" meanValue=\"0.07\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

-- | 'unplaceableMediumXml' with the offending category taken off entirely.
uncategorizedMediumXml :: BC.ByteString
uncategorizedMediumXml = BC.unlines (map withoutCategory (BC.lines unplaceableMediumXml))
  where
    withoutCategory :: BC.ByteString -> BC.ByteString
    withoutCategory line
        | "                category=\"Luft\"" `BC.isPrefixOf` line = BC.pack "                category=\"\" subCategory=\"hoch\" unit=\"kg\" meanValue=\"0.07\">"
        | otherwise = line

{- | Fixture carrying the provenance blocks a real export writes: two numbered
sources of which only the second is the one the dataset was published in, a
numbered person who proof-read it, and the free texts of the process
information. Shaped after the ESU/BAFU and ecoinvent 2.x exports.
-}
documentedXml :: BC.ByteString
documentedXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"9\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"natural gas, liquefied\" category=\"natural gas\""
        , "                           subCategory=\"production\" unit=\"Nm3\""
        , "                           includedProcesses=\"Transport on a freight ship.\"/>"
        , "        <geography location=\"KW\" text=\"not known\"/>"
        , "        <technology text=\"Distances based on port distances.\"/>"
        , "        <timePeriod text=\"Transport modes investigated for 2023.\">"
        , "          <startYear>2023</startYear>"
        , "          <endYear>2024</endYear>"
        , "        </timePeriod>"
        , "      </processInformation>"
        , "      <modellingAndValidation>"
        , "        <representativeness samplingProcedure=\"Literature.\" extrapolations=\"none\""
        , "                            productionVolume=\"not known\"/>"
        , "        <source number=\"1\" firstAuthor=\"Frischknecht R.\" year=\"2007\""
        , "                title=\"Overview and Methodology\""
        , "                titleOfAnthology=\"ecoinvent report No. 1\""
        , "                publisher=\"Swiss Centre for LCI\" placeOfPublications=\"Duebendorf, CH\"/>"
        , "        <source number=\"2\" firstAuthor=\"Bussa M.\" additionalAuthors=\"Jungbluth N.\""
        , "                year=\"2025\" title=\"LCI long-distance transport of natural gas\""
        , "                publisher=\"ESU-services Ltd.\" placeOfPublications=\"Schaffhausen, CH\"/>"
        , "        <source number=\"3\" title=\"Created for EcoSpold 1 compatibility\""
        , "                titleOfAnthology=\"Final report ecoinvent data v2.0\""
        , "                text=\"Hischier R. (2007) Packaging and Graphical Paper.\\nType: Measurement on site\\n\"/>"
        , "        <validation proofReadingDetails=\"Passed.\" proofReadingValidator=\"41\"/>"
        , "      </modellingAndValidation>"
        , "      <administrativeInformation>"
        , "        <dataGeneratorAndPublication person=\"41\" referenceToPublishedSource=\"2\"/>"
        , "        <person number=\"41\" name=\"Niels Jungbluth\" companyCode=\"ESU\"/>"
        , "      </administrativeInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"9\" name=\"natural gas, liquefied\" category=\"natural gas\""
        , "                subCategory=\"production\" unit=\"Nm3\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | A dataset whose only documentation is the period, stated with the bounds
given. EcoSpold1 has two ways to write them and a real export uses both.
-}
datedPeriodXml :: BC.ByteString -> BC.ByteString
datedPeriodXml bounds =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"10\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"dated process\" category=\"c\" subCategory=\"s\" unit=\"kg\"/>"
        , "        <timePeriod>" <> bounds <> "</timePeriod>"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"10\" name=\"dated product\" category=\"c\" subCategory=\"s\""
        , "                unit=\"kg\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | A dataset written by an exporter that fills what it has nothing for with
the literal @\<null\>@, as openLCA does across a third of the BAFU export.
-}
nullMarkerXml :: BC.ByteString
nullMarkerXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"11\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"null process\" category=\"c\" subCategory=\"s\" unit=\"kg\"/>"
        , "        <geography location=\"CH\" text=\"&lt;null&gt;\"/>"
        , "        <technology text=\"Port distances.\"/>"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"11\" name=\"null product\" category=\"c\" subCategory=\"s\""
        , "                unit=\"kg\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

-- | 'datedPeriodXml' whose dataset information states the version given.
versionedXml :: BC.ByteString -> BC.ByteString -> BC.ByteString
versionedXml bounds version = BC.unlines (concatMap withVersion (BC.lines (datedPeriodXml bounds)))
  where
    withVersion :: BC.ByteString -> [BC.ByteString]
    withVersion l
        | "</processInformation>" `BC.isInfixOf` l = ["        <dataSetInformation type=\"1\" version=\"" <> version <> "\"/>", l]
        | otherwise = [l]

-- | The fixture with its period described by the text given, as the Volca writer describes the period it dates.
withPeriodText :: BC.ByteString -> Text -> BC.ByteString
withPeriodText xml note = TE.encodeUtf8 (T.replace "<timePeriod>" ("<timePeriod text=\"" <> note <> "\">") (TE.decodeUtf8 xml))

-- | What reading the fixture gives as its edition, and the values it left out of it.
editionOf :: BC.ByteString -> Either String (Edition, [Text])
editionOf xml = (\p -> (activityEdition (pdActivity p), pdEditionLeftOut p)) <$> parseWithXeno xml

-- | The edition stating the years and the version given.
edition :: Maybe Int -> Maybe Int -> Maybe (Int, Int) -> Edition
edition reference validUntil version =
    Edition (mkYear =<< reference) (mkYear =<< validUntil) ((\(major, minor) -> mkDatasetVersion major minor 0) =<< version)

-- | The documentation section under that label, if the parser recorded one.
sectionNamed :: Text -> Activity -> Maybe Text
sectionNamed label act = lookup label [(docLabel s, docText s) | s <- activityDocumentation act]

{- | Parse 'documentedXml' and hand the activity to an expectation, failing the
example rather than the whole run when the fixture stops parsing.
-}
withDocumented :: (Activity -> Expectation) -> Expectation
withDocumented k = case parseWithXeno documentedXml of
    Left err -> expectationFailure $ "Parse failed: " ++ err
    Right ParsedDataset{pdActivity = act} -> k act

{- | A dataset whose emission states a meanValue that is not a number. The row
states no amount at all, so nothing here can say what it should be read as.
-}
unreadableAmountXml :: BC.ByteString
unreadableAmountXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"7\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"heat production\" category=\"Energy\""
        , "                           subCategory=\"Heat\" unit=\"MJ\"/>"
        , "        <geography location=\"FR\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"heat, district\" category=\"Energy\""
        , "                subCategory=\"Heat\" unit=\"MJ\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\" category=\"air\""
        , "                subCategory=\"low population density\" unit=\"kg\" meanValue=\"n/a\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | A dataset whose only exchange states a meanValue that is not a number,
so leaving the row out leaves the dataset with none.
-}
everyAmountUnreadableXml :: BC.ByteString
everyAmountUnreadableXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"8\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"heat production\" category=\"Energy\""
        , "                           subCategory=\"Heat\" unit=\"MJ\"/>"
        , "        <geography location=\"FR\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"heat, district\" category=\"Energy\""
        , "                subCategory=\"Heat\" unit=\"MJ\" meanValue=\"n/a\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

-- ---------------------------------------------------------------------------
-- Spec
-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
    describe "dataset edition" $ do
        it "reads the years of the period stated as years" $
            withDocumented $
                \act -> activityEdition act `shouldBe` edition (Just 2023) (Just 2024) Nothing

        it "reads the year a date of the period starts with" $
            editionOf (datedPeriodXml "<startDate>2000-01-01</startDate><endDate>2020-12-31</endDate>")
                `shouldBe` Right (edition (Just 2000) (Just 2020) Nothing, [])

        it "keeps the years in the order the source gives them, reversed or not" $
            editionOf (datedPeriodXml "<startYear>2020</startYear><endYear>2010</endYear>")
                `shouldBe` Right (edition (Just 2020) (Just 2010) Nothing, [])

        it "leaves out a year of five digits, and says which value it left out" $
            editionOf (datedPeriodXml "<startYear>20100</startYear><endYear>2015</endYear>")
                `shouldBe` Right (edition Nothing (Just 2015) Nothing, ["20100"])

        it "reads the version of the dataset information as a decimal number" $
            mapM (\v -> fst <$> editionOf (versionedXml "" v)) ["2.0", "2.2", "2.01", "2"]
                `shouldBe` Right [edition Nothing Nothing (Just (2, 0)), edition Nothing Nothing (Just (2, 20)), edition Nothing Nothing (Just (2, 1)), edition Nothing Nothing (Just (2, 0))]

        it "leaves out a version whose fraction has no place in two digits" $
            editionOf (versionedXml "" "2.001") `shouldBe` Right (noEdition, ["2.001"])

        it "takes no year out of a period the Volca writer dated itself" $
            forM_ [CreationYear, ExportYear] $ \madeUp ->
                editionOf (datedPeriodXml "<startDate>2024-01-01</startDate><endDate>2024-12-31</endDate>" `withPeriodText` madeUpText madeUp)
                    `shouldBe` Right (noEdition, [])

        it "says once for the database how many datasets left a value out, with the values" $
            editionWarning [["20100"], [], ["2.001", "20100"]]
                `shouldBe` Just "2 datasets state a year or a version that does not read as one (a year from 1 to 9999, a version up to 99.99.999), and it is left out: \"20100\", \"2.001\""

        it "says nothing when every dataset reads" $
            editionWarning [[], []] `shouldBe` Nothing

        it "warns once for a directory, not once per file" $
            withSystemTempDirectory "es1-edition" $ \dir -> do
                let unreadable = datedPeriodXml "<startYear>20100</startYear>"
                BC.writeFile (dir </> "first.xml") unreadable
                BC.writeFile (dir </> "second.xml") (TE.encodeUtf8 (T.replace "dated" "other" (TE.decodeUtf8 unreadable)))
                (since, _) <- getLogLines 0
                loaded <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
                (_, newLines) <- getLogLines since
                fmap (M.size . sdbActivities) loaded `shouldBe` Right 2
                filter ("year or a version" `isInfixOf`) (map llText newLines)
                    `shouldBe` ["[WARN] 2 datasets state a year or a version that does not read as one (a year from 1 to 9999, a version up to 99.99.999), and it is left out: \"20100\""]

    describe "dataset documentation" $ do
        it "names the source the dataset was published in, not the first one read" $
            withDocumented $ \act ->
                sectionNamed "Published in" act
                    `shouldBe` Just "Bussa M., Jungbluth N. (2025). LCI long-distance transport of natural gas. ESU-services Ltd., Schaffhausen, CH."

        it "keeps the methodological report the other source names" $
            withDocumented $ \act ->
                sectionNamed "Sources" act
                    `shouldBe` Just "Frischknecht R. (2007). Overview and Methodology. ecoinvent report No. 1. Swiss Centre for LCI, Duebendorf, CH.\nHischier R. (2007) Packaging and Graphical Paper."

        it "gives the database every source the dataset cites, titled" $
            case parseWithXeno documentedXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdLiterature = sources} ->
                    map documentName sources `shouldBe` ["Overview and Methodology", "LCI long-distance transport of natural gas", "Hischier R. (2007) Packaging and Graphical Paper."]

        it "names a source a converter titled with a placeholder by the reference it wrote in its text" $
            case parseWithXeno documentedXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdLiterature = sources} ->
                    map documentSections (drop 2 sources)
                        `shouldBe` [[DocSection "Description" "Hischier R. (2007) Packaging and Graphical Paper."]]

        it "reads a source titled with a placeholder from its fields when it names its author" $
            case parseWithXeno (BC.unlines [if "Hischier" `BC.isInfixOf` l then "firstAuthor=\"Smith J.\" year=\"2005\" text=\"Report\"/>" else l | l <- BC.lines documentedXml]) of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdLiterature = sources} ->
                    map documentName (drop 2 sources) `shouldBe` ["Smith J. (2005). Created for EcoSpold 1 compatibility. Final report ecoinvent data v2.0."]

        it "leaves out a source titled with a placeholder and no text, which says nothing" $
            case parseWithXeno (BC.unlines [if "Hischier" `BC.isInfixOf` l then "text=\"\"/>" else l | l <- BC.lines documentedXml]) of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdLiterature = sources} -> length sources `shouldBe` 2

        it "reads the free texts of the process information" $
            withDocumented $ \act -> do
                sectionNamed "Included processes" act `shouldBe` Just "Transport on a freight ship."
                sectionNamed "Technology" act `shouldBe` Just "Distances based on port distances."
                sectionNamed "Geography" act `shouldBe` Just "not known"
                sectionNamed "Sampling procedure" act `shouldBe` Just "Literature."

        it "reads the period as its years followed by what the dataset says about them" $
            withDocumented $ \act ->
                sectionNamed "Time period" act `shouldBe` Just "2023 - 2024 Transport modes investigated for 2023."

        it "prefers the dates over the years when a dataset states both" $
            case parseWithXeno (datedPeriodXml "<startYear>2000</startYear><endYear>2020</endYear><startDate>2000-01</startDate><endDate>2020-01</endDate>") of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> sectionNamed "Time period" act `shouldBe` Just "2000-01 - 2020-01"

        it "reads a period stated only as dates, the form most of a real export uses" $
            case parseWithXeno (datedPeriodXml "<startDate>2000-01</startDate><endDate>2020-01</endDate>") of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> sectionNamed "Time period" act `shouldBe` Just "2000-01 - 2020-01"

        it "names the proof reader by the person number the validation points at" $
            withDocumented $ \act ->
                sectionNamed "Review" act `shouldBe` Just "Passed. (Niels Jungbluth)"

        it "reads an exporter's null placeholder as an unfilled rubric" $
            case parseWithXeno nullMarkerXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> do
                    sectionNamed "Geography" act `shouldBe` Nothing
                    sectionNamed "Technology" act `shouldBe` Just "Port distances."

        it "records no section for a dataset that states none" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> activityDocumentation act `shouldBe` []

    describe "generateFlowUUID" $ do
        it "produces a stable UUID for known inputs" $
            generateFlowUUID 1 "CO2" "air" "" "kg"
                `shouldBe` read "10615fc0-b605-52fc-86d4-273d5523c752"

        it "differs when exchange number changes" $
            generateFlowUUID 1 "CO2" "air" "" "kg"
                `shouldNotBe` generateFlowUUID 2 "CO2" "air" "" "kg"

        it "differs when flow name changes" $
            generateFlowUUID 1 "CO2" "air" "" "kg"
                `shouldNotBe` generateFlowUUID 1 "methane" "air" "" "kg"

        it "differs when subcategory changes (river vs groundwater must not collapse)" $
            generateFlowUUID 1 "Hydrogen sulfide" "water" "river" "kg"
                `shouldNotBe` generateFlowUUID 1 "Hydrogen sulfide" "water" "groundwater, long-term" "kg"

        it "differs when the unit changes (MJ must not be summed into kWh)" $
            generateFlowUUID 1 "Heat, waste" "air" "unspecified" "MJ"
                `shouldNotBe` generateFlowUUID 1 "Heat, waste" "air" "unspecified" "kWh"

    describe "flow identity across datasets" $ do
        it "gives one substance one flow id in every dataset that draws it" $
            case (parseWithXeno minimalXml, parseWithXeno otherAuthorXml) of
                (Right ParsedDataset{pdBioFlows = bios1}, Right ParsedDataset{pdBioFlows = bios2}) ->
                    map bfId bios1 `shouldBe` map bfId bios2
                (Left err, _) -> expectationFailure ("minimalXml: " <> err)
                (_, Left err) -> expectationFailure ("otherAuthorXml: " <> err)

        it "reads the dataset number off <dataset>, not off a numbered <person>" $
            case parseWithXeno otherAuthorXml of
                Right ParsedDataset{pdDatasetNumber = dsNum} -> dsNum `shouldBe` 43
                Left err -> expectationFailure err

        it "reads every dataset's own number when a numbered person precedes them" $
            case parseAllWithXeno multiDatasetXml of
                Right results -> map (fmap pdDatasetNumber) results `shouldBe` [Right 1, Right 2]
                Left err -> expectationFailure err

    describe "generateUnitUUID" $ do
        it "produces a stable UUID for known inputs" $
            generateUnitUUID "kg" `shouldBe` read "d74bc05e-6502-555a-a40c-e6e7580dbf93"

        it "differs for different unit names" $
            generateUnitUUID "kg" `shouldNotBe` generateUnitUUID "m3"

    -- -----------------------------------------------------------------------
    -- parseWithXeno – parsing inline XML
    -- -----------------------------------------------------------------------
    describe "parseWithXeno" $ do
        it "returns Left for invalid XML" $
            case parseWithXeno "<not-xml" of
                Left _ -> return ()
                Right _ -> expectationFailure "Expected Left for invalid XML"

        it "returns Left on an empty input" $
            case parseWithXeno "" of
                Left _ -> return ()
                Right _ -> expectationFailure "Expected Left for empty input"

        it "returns Left on well-formed XML that is not an EcoSpold1 dataset" $
            -- A reasonable XML doc that doesn't carry the EcoSpold structure
            -- must surface as a parse error, not silently produce an empty Activity.
            case parseWithXeno "<?xml version=\"1.0\"?><root><child>hello</child></root>" of
                Left _ -> return ()
                Right _ -> expectationFailure "Expected Left for non-EcoSpold XML"

        it "parses activity name from referenceFunction" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> activityName act `shouldBe` "electricity production"

        it "parses activity location from geography" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> activityLocation act `shouldBe` "DE"

        it "files a process its reference function states infrastructure, as openLCA reads the flag" $
            forM_ [("true", Just "true"), ("1", Just "true"), ("True", Nothing), ("false", Nothing)] $ \(stated, filed) ->
                case parseWithXeno (BC.unlines (map (withInfrastructure stated) (BC.lines minimalXml))) of
                    Left err -> expectationFailure $ "Parse failed: " ++ err
                    Right ParsedDataset{pdActivity = act} -> M.lookup infrastructureClassification (activityClassification act) `shouldBe` filed

        it "parses activity unit from referenceFunction" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> activityUnit act `shouldBe` "kWh"

        it "parses dataset number" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdDatasetNumber = num} -> num `shouldBe` 42

        it "reads the number an input names its supplier dataset by" $
            -- An EcoSpold 1 input carries, on its own @number@ attribute, the
            -- number of the dataset producing it. An output's number names
            -- itself and designates nobody.
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    [techSupplierClaim ex | ex@TechnosphereExchange{} <- exchanges act]
                        `shouldBe` [ClaimByProduct, ClaimByDatasetNumber 4]

        it "keeps the dataset number as the identifier the source gave it" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    activityNativeId act `shouldBe` Just (NativeProcessId "42")

        -- A missing or unparseable number is read as 0, which is the loader
        -- saying the dataset published none. Displaying that as the identifier
        -- would put a number on a dataset that never had one.
        it "gives no identifier to a dataset that publishes no number" $
            case parseWithXeno unnumberedXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> activityNativeId act `shouldBe` Nothing

        it "produces 4 exchanges" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} -> length (exchanges act) `shouldBe` 4

        it "produces 4 flows (1 tech reference + 3 bio)" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdTechFlows = techs, pdBioFlows = bios} ->
                    (length techs + length bios) `shouldBe` 4

        it "marks the reference output (outputGroup 0) as isReference" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    length (filter exchangeIsReference (exchanges act)) `shouldBe` 1

        it "marks biosphere exchange (outputGroup 4) as BiosphereExchange" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    let bios = filter (\case BiosphereExchange{} -> True; _ -> False) (exchanges act)
                     in length bios `shouldBe` 2 -- CO2 output + natural gas input (inputGroup 4)
        it "parses flow with CAS number" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdBioFlows = bios} ->
                    let co2Flows = filter (\f -> bfName f == "Carbon dioxide, fossil") bios
                     in case co2Flows of
                            [f] -> bfCAS f `shouldBe` readCas "124-38-9"
                            _ -> expectationFailure "Expected exactly one CO2 flow"

        it "sets activity classification from category/subCategory" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    M.lookup "Category" (activityClassification act) `shouldBe` Just "Energy"

        it "captures per-exchange generalComment as exchangeComment" $
            case parseWithXeno commentXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    map exchangeComment (exchanges act) `shouldBe` [Just "Global", Nothing]

        it "still routes referenceFunction generalComment to activity description" $
            case parseWithXeno commentXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    activityDescription act `shouldBe` ["Process-level note"]

        it "says which fields it stood in for" $
            case parseWithXeno namelessXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act, pdWarnings = warns} -> do
                    activityName act `shouldBe` "Unknown Activity"
                    activityUnit act `shouldBe` "UNKNOWN_UNIT"
                    length warns `shouldBe` 2

        -- "12x" read as 12 would link the input to dataset 12, which its author did not name.
        it "names a number that is no whole number, and reads it as none" $ do
            let misnumbered = BC.unlines (map misnumber (BC.lines minimalXml))
                misnumber line
                    | "  <dataset number=" `BC.isPrefixOf` line = "  <dataset number=\"42x\">"
                    | Just rest <- BC.stripPrefix "      <exchange number=\"4\"" line = "      <exchange number=\"12x\"" <> rest
                    | otherwise = line
            case parseWithXeno misnumbered of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act, pdDatasetNumber = number, pdWarnings = warns} -> do
                    number `shouldBe` 0
                    [techSupplierClaim ex | ex@TechnosphereExchange{techRole = Input} <- exchanges act] `shouldBe` [ClaimByProduct]
                    warns `shouldBe` ["these are no whole numbers, and are read as none: dataset number \"42x\"; number \"12x\" of exchange \"fuel oil\""]

        it "has nothing to say about a dataset that named both" $
            case parseWithXeno minimalXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdWarnings = warns} -> warns `shouldBe` []

    -- -----------------------------------------------------------------------
    -- parseAllWithXeno – multi-dataset
    -- -----------------------------------------------------------------------
    describe "a directory of files holding several datasets each" $
        it "loads every dataset of every file, not the first of each" $
            withSystemTempDirectory "es1-multi" $ \dir -> do
                let others = TE.encodeUtf8 . T.replace "process B" "process D" . T.replace "product B" "product D" . T.replace "process A" "process C" . T.replace "product A" "product C" . TE.decodeUtf8
                BC.writeFile (dir </> "first.xml") multiDatasetXml
                BC.writeFile (dir </> "second.xml") (others multiDatasetXml)
                loaded <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
                case loaded of
                    Left err -> expectationFailure (T.unpack err)
                    Right db -> M.size (sdbActivities db) `shouldBe` 4

    describe "parseAllWithXeno" $ do
        it "returns Left for invalid XML" $
            case parseAllWithXeno "<not-xml" of
                Left _ -> return ()
                Right _ -> expectationFailure "Expected Left for invalid XML"

        it "parses two datasets from multi-dataset XML" $
            case parseAllWithXeno multiDatasetXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right results -> length results `shouldBe` 2

        it "parses activity names from both datasets" $
            case parseAllWithXeno multiDatasetXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right results ->
                    let names = [activityName act | Right ParsedDataset{pdActivity = act} <- results]
                     in names `shouldBe` ["process A", "process B"]

        it "preserves dataset numbers in order" $
            case parseAllWithXeno multiDatasetXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right results ->
                    let nums = [n | Right ParsedDataset{pdDatasetNumber = n} <- results]
                     in nums `shouldBe` [1, 2]

        it "parses location from each dataset" $
            case parseAllWithXeno multiDatasetXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right results ->
                    let locs = [activityLocation act | Right ParsedDataset{pdActivity = act} <- results]
                     in locs `shouldBe` ["CH", "FR"]

    describe "a dataset with no inventory" $ do
        let placeholder = case parseAllWithXeno emptyInventoryXml of
                Right [_, Right parsed, _] -> pure parsed
                other -> expectationFailure ("expected the placeholder second, got " ++ show (fmap (map (fmap (activityName . pdActivity))) other)) >> fail "no placeholder"

        it "makes its reference product and nothing else, so the input naming it has a supplier" $ do
            ParsedDataset{pdActivity = act, pdTechFlows = techs} <- placeholder
            [(techRole e, techAmount e, techLocation e) | e@TechnosphereExchange{} <- exchanges act]
                `shouldBe` [(ReferenceProduct, 1, "FR")]
            [tfName f | f <- techs] `shouldBe` ["Young plant placeholder 1"]
            activityUnit act `shouldBe` "p"

        it "says the dataset carried no inventory" $ do
            ParsedDataset{pdWarnings = warnings} <- placeholder
            warnings `shouldSatisfy` any (T.isInfixOf "no inventory")

        it "still refuses a dataset that names no product either" $
            case parseAllWithXeno emptyInventoryXml of
                Right [_, _, Left err] -> err `shouldSatisfy` isInfixOf "no exchange found"
                other -> expectationFailure ("expected the third dataset refused, got " ++ show (fmap (map (fmap (activityName . pdActivity))) other))

    -- -----------------------------------------------------------------------
    -- Final waste flows: waste with no modelled treatment is an elementary
    -- flow of medium "waste". Nothing treats it, so nothing produces it, and
    -- reading it as an input would demand a supplier no database can provide.
    -- -----------------------------------------------------------------------
    describe "Final waste flows routing" $ do
        it "reads category=\"Final waste flows\" as a biosphere flow of medium waste" $
            case parseWithXeno wasteFlowXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act, pdBioFlows = bios, pdWasteFlows = wastes} -> do
                    let bioExchanges = [e | e@BiosphereExchange{} <- exchanges act]
                    length bioExchanges `shouldBe` 1
                    map bfName bios `shouldBe` ["Organic carbon, placed in landfill"]
                    map bfCompartment bios
                        `shouldBe` [Just (Compartment Waste (Just "landfill"))]
                    length wastes `shouldBe` 0

        it "does not route the waste flow to the technosphere bucket" $
            case parseWithXeno wasteFlowXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdTechFlows = techs} ->
                    -- Only the reference product remains on the tech side;
                    -- the Final-waste-flows row must not show up there.
                    map tfName techs `shouldBe` ["aluminium ingot"]

        it "reads it as an emission despite the input group" $
            case parseWithXeno wasteFlowXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    -- inputGroup=5 is an artefact of the format, not a
                    -- direction: the row is waste leaving the system.
                    [bioDirection e | e@BiosphereExchange{} <- exchanges act]
                        `shouldBe` [Emission]

        it "states no place of its own when the line states none, so it follows its process" $
            case parseWithXeno wasteFlowXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    [bioLocation e | e@BiosphereExchange{} <- exchanges act] `shouldBe` [LocationNone]

    -- -----------------------------------------------------------------------
    -- Compartment vocabularies: EcoSpold 1 is written in more than one, and a
    -- flow left with no compartment is characterized by no method at all.
    -- -----------------------------------------------------------------------
    describe "Elementary compartments" $ do
        it "places the media an export spells out in full" $
            case parseWithXeno spelledOutMediaXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdBioFlows = bios} ->
                    map bfCompartment bios
                        `shouldBe` [ Just (Compartment Air (Just "high. pop."))
                                   , Just (Compartment Water (Just "river"))
                                   , Just (Compartment Soil (Just "agricultural"))
                                   , Just (Compartment NaturalResource (Just "in water"))
                                   , Just (Compartment Immaterial (Just "unspecified"))
                                   ]

        it "has nothing to say about a dataset whose media it placed" $
            case parseWithXeno spelledOutMediaXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdWarnings = warns} -> warns `shouldBe` []

        it "reports the absence when the exchange carries no category at all" $
            case parseWithXeno uncategorizedMediumXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdBioFlows = bios, pdWarnings = warns} -> do
                    map bfCompartment bios `shouldBe` [Nothing]
                    warns `shouldSatisfy` any (T.isInfixOf "no category")

        it "names the word it could not place, rather than scoring zero in silence" $
            case parseWithXeno unplaceableMediumXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdBioFlows = bios, pdWarnings = warns} -> do
                    map bfCompartment bios `shouldBe` [Nothing]
                    warns `shouldSatisfy` any (T.isInfixOf "Luft")

    describe "an exchange whose meanValue is not a number" $ do
        it "reads the rest of the dataset rather than failing the whole load" $
            case parseWithXeno unreadableAmountXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdActivity = act} ->
                    map exchangeAmount (exchanges act) `shouldBe` [1.0]

        it "leaves the row out and names it, rather than reading it as zero" $
            case parseWithXeno unreadableAmountXml of
                Left err -> expectationFailure $ "Parse failed: " ++ err
                Right ParsedDataset{pdBioFlows = bios, pdWarnings = warns} -> do
                    length bios `shouldBe` 0
                    warns `shouldSatisfy` any (T.isInfixOf "Carbon dioxide, fossil")

        it "refuses a dataset it emptied with the reading, not with no exchange found" $
            -- The reading only ever rode on pdWarnings, which the caller
            -- reads on the Right branch alone. A dataset left with nothing
            -- would otherwise be refused for a reason that is not the one.
            case parseWithXeno everyAmountUnreadableXml of
                Right _ -> expectationFailure "expected the emptied dataset to be refused"
                Left err -> do
                    err `shouldSatisfy` isInfixOf "heat, district"
                    err `shouldNotSatisfy` isInfixOf "no exchange found"
