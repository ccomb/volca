{-# LANGUAGE OverloadedStrings #-}

-- | A database written to a file, then read as an engine that never saw it reads the file.
module ReadBackFixture (
    databaseFormats,
    exportedAs,
    exportedBeside,
    throughFile,
    readBack,
) where

import Codec.Archive.Zip (ZipOption (..), extractFilesFromArchive, toArchive)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Database (buildDatabaseWithMatrices)
import Database.Export (Beyond (..), Exported (..), ExportedAs (..), bytesOf, serializeDatabase)
import Database.ExportSupplier (Dependencies, noDependencies)
import Database.FlowRenaming (RenamingTables (..))
import Database.Loader (defaultBuildInputs, loadDatabase)
import Database.Upload (DatabaseFormat (..))
import SynonymDB (emptySynonymDB)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Types
import UnitConversion (UnitConfig)

-- | The formats a database is written in.
databaseFormats :: [DatabaseFormat]
databaseFormats = [EcoSpold2, EcoSpold1, SimaProCSV, ILCDProcess, OpenLcaPackage, BrightwayExcel]

-- | The database written in this format, or why the format refuses it.
exportedAs :: UnitConfig -> DatabaseFormat -> Database -> Either Text Exported
exportedAs = exportedBeside (Right noDependencies)

-- | The same, its inputs bought from the suppliers these name in other databases.
exportedBeside :: Either Text Dependencies -> UnitConfig -> DatabaseFormat -> Database -> Either Text Exported
exportedBeside dependencies units format = serializeDatabase tables (fromGregorian 2026 12 30) format M.empty dependencies described
  where
    described :: ExportedAs
    described = ExportedAs "kitchen" Nothing LicenceUnstated (Beyond Nothing Nothing) Nothing M.empty

    tables :: RenamingTables
    tables = RenamingTables units mempty mempty emptySynonymDB

throughFile :: UnitConfig -> DatabaseFormat -> Database -> IO Database
throughFile units format db = right (exportedAs units format db) >>= readBack units format

-- | The database a written file holds.
readBack :: UnitConfig -> DatabaseFormat -> Exported -> IO Database
readBack units format exported = withSystemTempDirectory "exported" $ \dir -> do
    let bytes = bytesOf (exBytes exported)
        alone name = dir </> name <$ BL.writeFile (dir </> name) bytes
        unpacked = dir <$ extractFilesFromArchive [OptDestination dir] (toArchive bytes)
        notADatabase = fail (show format <> " holds no database")
    path <- case format of
        SimaProCSV -> alone "kitchen.csv"
        EcoSpold1 -> alone "kitchen.xml"
        BrightwayExcel -> alone "kitchen.xlsx"
        EcoSpold2 -> unpacked
        ILCDProcess -> unpacked
        OpenLcaPackage -> unpacked
        OpenLcaImpactCategory -> notADatabase
        ColumnarCSV -> notADatabase
        UnknownFormat -> notADatabase
    loadDatabase units path >>= right >>= buildDatabaseWithMatrices (defaultBuildInputs units) >>= right

right :: Either Text a -> IO a
right = either (fail . T.unpack) pure
