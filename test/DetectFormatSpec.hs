{-# LANGUAGE OverloadedStrings #-}

module DetectFormatSpec (spec) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import System.Directory (copyFile, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), withFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import qualified Data.Map.Strict as M
import Database.Loader (defaultBuildInputs, loadDatabaseWithLocationAliases)
import Database.Manager (narrowToDataFile)
import Database.Upload (DatabaseFormat (..), countDataFilesIn, detectDatabaseFormat)
import OlcaPackageFixture (writePackage)
import TestHelpers (logOf)
import Types (SimpleDatabase (..))
import UnitConversion (defaultUnitConfig)

spec :: Spec
spec = describe "detectDatabaseFormat" $ do
    it "detects EcoSpold2 when .spold datasets sit in a subdirectory beside a root CSV" $
        -- Native ecoinvent layout: datasets/*.spold plus a top-level
        -- FilenameToActivityLookup.csv that must not mask the .spold files
        -- (otherwise the package misdetects as SimaPro CSV and loads nothing).
        withSystemTempDirectory "ecospold-detect" $ \dir -> do
            createDirectoryIfMissing True (dir </> "datasets")
            writeFile (dir </> "datasets" </> "a_b.spold") "<x/>"
            writeFile (dir </> "FilenameToActivityLookup.csv") "Filename;ActivityName\n"
            detectDatabaseFormat dir `shouldReturn` EcoSpold2

    it "still detects SimaPro CSV for a directory of only CSV files" $
        withSystemTempDirectory "csv-detect" $ \dir -> do
            writeFile (dir </> "export.csv") "{ SimaPro\n"
            detectDatabaseFormat dir `shouldReturn` SimaProCSV

    -- The detector knew four formats while the loader read five, so an
    -- uploaded workbook extracted into a directory came back "No supported
    -- database files found" naming the four it did know.
    it "detects a Brightway workbook sitting in a directory" $
        withSystemTempDirectory "xlsx-detect" $ \dir -> do
            writeFile (dir </> "inventory.xlsx") "PK\003\004"
            detectDatabaseFormat dir `shouldReturn` BrightwayExcel

    it "detects a workbook handed over as the path itself" $
        withSystemTempDirectory "xlsx-file-detect" $ \dir -> do
            let file = dir </> "inventory.xlsx"
            writeFile file "PK\003\004"
            detectDatabaseFormat file `shouldReturn` BrightwayExcel

    -- .spold beats a workbook the same way it beats a CSV: an EcoSpold package
    -- may ship a spreadsheet beside its datasets.
    it "keeps EcoSpold2 ahead of a workbook at the package root" $
        withSystemTempDirectory "xlsx-vs-spold" $ \dir -> do
            createDirectoryIfMissing True (dir </> "datasets")
            writeFile (dir </> "datasets" </> "a_b.spold") "<x/>"
            writeFile (dir </> "summary.xlsx") "PK\003\004"
            detectDatabaseFormat dir `shouldReturn` EcoSpold2

    -- Zipping a folder puts the workbook one level down, which is how an
    -- upload usually arrives. The .spold probe has always been recursive for
    -- the same reason.
    it "finds a workbook in a subdirectory, as it does .spold datasets" $
        withSystemTempDirectory "xlsx-nested" $ \dir -> do
            createDirectoryIfMissing True (dir </> "myinventory")
            writeFile (dir </> "myinventory" </> "inventory.xlsx") "PK\003\004"
            detectDatabaseFormat dir `shouldReturn` BrightwayExcel

    -- A sheet exported beside its workbook as CSV must not mask the workbook.
    it "prefers a workbook to a CSV sitting beside it" $
        withSystemTempDirectory "xlsx-vs-csv" $ \dir -> do
            writeFile (dir </> "inventory.xlsx") "PK\003\004"
            writeFile (dir </> "units.csv") "name;unit\n"
            detectDatabaseFormat dir `shouldReturn` BrightwayExcel

    -- The home of an upload whose files sit at the root of its archive is also
    -- its data directory, and the mapping a relink keeps there is a CSV.
    it "does not take the mapping a relink keeps beside EcoSpold 1 files for a SimaPro export" $
        withSystemTempDirectory "mapping-beside-xml" $ \dir -> do
            writeFile (dir </> "process.xml") "<ecoSpold/>"
            writeFile (dir </> "relink.csv") "source_name,target_name\n"
            detectDatabaseFormat dir `shouldReturn` EcoSpold1

    it "still announces a SimaPro export that has such a mapping beside it" $
        withSystemTempDirectory "mapping-beside-csv" $ \dir -> do
            writeFile (dir </> "export.csv") "{SimaPro 9.5}\n"
            writeFile (dir </> "relink.csv") "source_name,target_name\n"
            detectDatabaseFormat dir `shouldReturn` SimaProCSV

    -- A source used to be announced by one detector and loaded by another,
    -- which probed .csv ahead of .xml and never read a file: the first
    -- directory below was announced as EcoSpold 1 and parsed as SimaPro CSV,
    -- the second loaded as SimaPro CSV and was announced as no format at all.
    describe "a directory holding both .xml and .csv files" $ do
        it "is EcoSpold 1 when its XML is, whatever CSV sits beside it" $
            withSystemTempDirectory "xml-beside-csv" $ \dir -> do
                writeFile (dir </> "process.xml") "<ecoSpold/>"
                writeFile (dir </> "lookup.csv") "Filename;ActivityName\n"
                detectDatabaseFormat dir `shouldReturn` EcoSpold1

        it "is SimaPro CSV when its CSV is and its XML is no EcoSpold" $
            withSystemTempDirectory "csv-beside-xml" $ \dir -> do
                writeFile (dir </> "export.csv") "{SimaPro 9.5}\n"
                writeFile (dir </> "notes.xml") "<notes/>"
                detectDatabaseFormat dir `shouldReturn` SimaProCSV

        -- Two databases in one folder: the EcoSpold 1 files are the folder's
        -- datasets, which is what the loader reads of a directory.
        it "is EcoSpold 1 when both its XML and its CSV are databases" $
            withSystemTempDirectory "xml-and-csv" $ \dir -> do
                writeFile (dir </> "process.xml") "<ecoSpold/>"
                writeFile (dir </> "export.csv") "{SimaPro 9.5}\n"
                detectDatabaseFormat dir `shouldReturn` EcoSpold1

    it "is EcoSpold 1 whichever XML file the directory lists first" $
        withSystemTempDirectory "notes-beside-xml" $ \dir -> do
            mapM_ (\name -> writeFile (dir </> name) "<notes/>") ["a.xml", "m.xml", "z.xml"]
            writeFile (dir </> "process.xml") "<ecoSpold/>"
            detectDatabaseFormat dir `shouldReturn` EcoSpold1

    -- The folder is shown as SimaPro CSV because one of its CSV files is; the
    -- loader must be handed that file, not whichever the folder lists first.
    -- Tables written before and after the export, so that it is listed first
    -- neither in creation order nor in its reverse.
    it "hands the loader the SimaPro export, not a table beside it" $
        withSystemTempDirectory "export-beside-tables" $ \dir -> do
            let tables from = mapM_ (\n -> writeFile (dir </> ("table" <> show n <> ".csv")) "Filename;ActivityName\n") [from .. from + 9 :: Int]
            tables 1
            writeFile (dir </> "export.csv") "{SimaPro 9.5}\n"
            tables 11
            detectDatabaseFormat dir `shouldReturn` SimaProCSV
            narrowToDataFile SimaProCSV dir `shouldReturn` Right (dir </> "export.csv")

    -- The SimaPro parser skips blank lines before the header; so does the check.
    it "recognises a SimaPro export that starts with a blank line" $
        withSystemTempDirectory "blank-first-line" $ \dir -> do
            writeFile (dir </> "export.csv") "\r\n{SimaPro 9.5}\n"
            detectDatabaseFormat dir `shouldReturn` SimaProCSV

    -- An export whose header lines were cut away still opens on a process
    -- block, which the parser reads; a table that merely names a process
    -- in its first cell is not one.
    it "recognises a SimaPro export that starts on its first process block" $
        withSystemTempDirectory "no-header" $ \dir -> do
            writeFile (dir </> "export.csv") "Process\r\n\r\nCategory type\r\nmaterial\r\n"
            detectDatabaseFormat dir `shouldReturn` SimaProCSV

    it "does not take a table whose first cell is Process for a SimaPro export" $
        withSystemTempDirectory "process-table" $ \dir -> do
            writeFile (dir </> "steps.csv") "Process;Duration\nmixing;3\n"
            detectDatabaseFormat dir `shouldReturn` UnknownFormat

    -- The EcoSpold 1 parser reads bytes; a check that decodes the file as text
    -- under the locale would refuse a Latin-1 dataset the parser reads.
    it "recognises an EcoSpold 1 file written in Latin-1" $
        withSystemTempDirectory "latin1-xml" $ \dir -> do
            BS.writeFile (dir </> "process.xml") "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><ecoSpold><name>caf\233</name></ecoSpold>"
            detectDatabaseFormat dir `shouldReturn` EcoSpold1

    it "recognises none of them for a directory holding none of them" $
        withSystemTempDirectory "unknown-detect" $ \dir -> do
            writeFile (dir </> "notes.txt") "nothing to load here\n"
            detectDatabaseFormat dir `shouldReturn` UnknownFormat

    -- Held open for writing, a file cannot be opened to be read in the same
    -- program, on every platform; a permission would not stop root.
    it "names in the log a file it cannot read" $
        withSystemTempDirectory "unreadable-detect" $ \dir -> do
            let export = dir </> "export.csv"
            said <- logOf export $ withFile export WriteMode $ \_ ->
                detectDatabaseFormat dir `shouldReturn` UnknownFormat
            said `shouldSatisfy` any ("cannot be read" `isInfixOf`)

    it "says nothing of a folder named like a data file" $
        withSystemTempDirectory "folder-detect" $ \dir -> do
            let folder = dir </> "exports.csv"
            createDirectoryIfMissing True folder
            said <- logOf folder $ detectDatabaseFormat dir `shouldReturn` UnknownFormat
            said `shouldBe` []

    describe "an openLCA package" $ do
        it "is not taken for ILCD, though both have a processes folder" $
            withSystemTempDirectory "olca" $ \dir -> do
                writePackage dir
                detectDatabaseFormat dir `shouldReturn` OpenLcaPackage

        it "still leaves a processes folder without openlca.json to ILCD" $
            withSystemTempDirectory "ilcd" $ \dir -> do
                createDirectoryIfMissing True (dir </> "processes")
                detectDatabaseFormat dir `shouldReturn` ILCDProcess

        it "loads through the loader, as the configuration names it" $
            withSystemTempDirectory "olca" $ \dir -> do
                writePackage dir
                loaded <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
                fmap (M.size . sdbActivities) loaded `shouldBe` Right 18

    -- What an archive made on macOS holds beside the files: a hidden file for
    -- each, under a folder of its own or beside it when copied to a disk that
    -- keeps no such metadata. It has the file's extension, none of its content.
    describe "the hidden files a copy from macOS leaves" $ do
        it "are no dataset of an EcoSpold 2 folder" $
            withSystemTempDirectory "mirrored-spold" $ \dir -> do
                copyFile "test-data/SAMPLE.min3/aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa_productX-uuid.spold" (dir </> "a.spold")
                before <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
                leaveMirror dir "a.spold"
                after <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
                fmap (M.size . sdbActivities) before `shouldBe` Right 1
                fmap (M.size . sdbActivities) after `shouldBe` Right 1

        it "do not decide the format of a folder" $
            withSystemTempDirectory "mirrored-export" $ \dir -> do
                writeFile (dir </> "export.csv") "{SimaPro 9.5}\n"
                leaveMirror dir "datasets.spold"
                detectDatabaseFormat dir `shouldReturn` SimaProCSV
                countDataFilesIn dir `shouldReturn` 1

        it "are no document of an openLCA package" $
            withSystemTempDirectory "mirrored-olca" $ \dir -> do
                writePackage dir
                leaveMirror (dir </> "processes") "copied.json"
                loaded <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
                fmap (M.size . sdbActivities) loaded `shouldBe` Right 18
  where
    leaveMirror :: FilePath -> FilePath -> IO ()
    leaveMirror dir name = do
        createDirectoryIfMissing True (dir </> "__MACOSX")
        mapM_ (\place -> BS.writeFile (dir </> place </> ("._" <> name)) "\0\5\22\7") [".", "__MACOSX"]
