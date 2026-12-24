{-# LANGUAGE OverloadedStrings #-}

module LoadOnlySpec (spec) where

import CLI.Command (failedToLoad)
import Config (Config (..), DatabaseConfig (..), MethodConfig (..), defaultConfig)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Database.DependencyChoices (Keeper (..), Kept (..), renderKept)
import Database.Manager (CachePolicy (..), initDatabaseManager)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import qualified TOML
import Test.Hspec
import TestHelpers (withDataDirAt)

spec :: Spec
spec = describe "what a configuration asks to load and the engine does not hold" $ do
    it "is nothing when everything loaded" $
        failedOf ["name = \"sample\"\npath = \"test-data/SAMPLE.min\"\nload = true\n"] [] `shouldReturn` []

    it "names a database and a method collection whose files are not there, and leaves out what was not asked" $
        failedOf
            [ "name = \"sample\"\npath = \"test-data/SAMPLE.min\"\nload = true\n"
            , "name = \"gone\"\npath = \"test-data/no-such-database\"\nload = true\n"
            , "name = \"idle\"\npath = \"test-data/no-such-database\"\nload = false\n"
            ]
            ["name = \"no method\"\npath = \"test-data/no-such-method.csv\"\nactive = true\n"]
            `shouldReturn` ["gone", "no method"]

    it "follows the dependencies kept from a setup page, not the ones the configuration names" $
        withSystemTempDirectory "load-only" $ \dataRoot -> withDataDirAt dataRoot $ do
            createDirectoryIfMissing True (dataRoot </> "uploads")
            TIO.writeFile (dataRoot </> "uploads" </> "dependencies.toml") (renderKept (M.fromList [("sample", Kept ByClick ["chosen"])]))
            failedOf
                [ "name = \"sample\"\npath = \"test-data/SAMPLE.min\"\nload = true\ndepends = [\"replaced\"]\n"
                , "name = \"replaced\"\npath = \"test-data/no-such-database\"\nload = false\n"
                , "name = \"chosen\"\npath = \"test-data/no-such-database\"\nload = false\n"
                ]
                []
                `shouldReturn` ["chosen"]

-- | What 'failedToLoad' finds after a start on these entries of a configuration.
failedOf :: [T.Text] -> [T.Text] -> IO [T.Text]
failedOf databases methods = do
    config <- either (fail . show) pure (configOf databases methods)
    failedToLoad config =<< initDatabaseManager config NoCache

configOf :: [T.Text] -> [T.Text] -> Either TOML.TOMLError Config
configOf databases methods = do
    dbs <- traverse TOML.decode databases :: Either TOML.TOMLError [DatabaseConfig]
    mcs <- traverse TOML.decode methods :: Either TOML.TOMLError [MethodConfig]
    pure defaultConfig{cfgDatabases = dbs, cfgMethods = mcs}
