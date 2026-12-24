{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The commands that load a database in this process instead of asking a
server: they write matrix files beside the caller, which a server has no way
to hand back. Every other command goes through "CLI.Client".
-}
module CLI.Command (
    failedToLoad,
    localCommand,
    requireDatabase,
    missingDatabase,
) where

import CLI.Types (Command (..), DebugMatricesOptions (..))
import Config (Config (..), DatabaseConfig (..), MethodConfig (..), resolveLoadOrder)
import Control.Concurrent.STM (readTVarIO)
import Data.Either (fromRight)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import Database.Manager (DatabaseManager (..), LoadedDatabase (..))
import Progress
import qualified Service
import System.Exit (exitFailure)
import Types (Database)

{- | What a command does with a database loaded here, or 'Nothing' when it
runs elsewhere: on a server, or in @main@ itself for @server@, @repl@, @stop@
and the hidden dumps, which @main@ matches before asking this. Every
constructor is named, so a new command has to be placed on one side or the
other.
-}
localCommand :: Command -> Maybe (Database -> IO ())
localCommand = \case
    DebugMatrices uuid opts -> Just (\db -> debugMatrices db uuid opts)
    ExportMatrices outputDir -> Just (`exportMatrices` outputDir)
    Server _ -> Nothing
    Activity _ -> Nothing
    Flow _ _ -> Nothing
    Inventory _ -> Nothing
    Tree _ -> Nothing
    SupplyChain _ _ -> Nothing
    Consumers _ _ -> Nothing
    PathTo _ _ -> Nothing
    SearchActivities _ -> Nothing
    SearchFlows _ -> Nothing
    Impacts _ _ -> Nothing
    Contributing{} -> Nothing
    ExplainCF _ _ -> Nothing
    Database _ -> Nothing
    Method _ -> Nothing
    Methods -> Nothing
    Synonyms -> Nothing
    CompartmentMappings -> Nothing
    Units -> Nothing
    FlowMapping _ -> Nothing
    QualityReport _ -> Nothing
    ComputedQualityReport _ -> Nothing
    Stop -> Nothing
    Repl -> Nothing
    Dump _ -> Nothing

{- | What the configuration asks to load at startup, a dependency included, and
the manager does not hold. A startup says each failure as it meets it and goes
on, since a server is worth having without one database. The databases are the
manager's own list, where the dependencies kept from a setup page or a linking
have settled the configuration's.
-}
failedToLoad :: Config -> DatabaseManager -> IO [Text]
failedToLoad config manager = do
    known <- M.elems <$> readTVarIO (dmAvailableDbs manager)
    databases <- readTVarIO (dmLoadedDbs manager)
    methods <- readTVarIO (dmLoadedMethods manager)
    pure $
        filter (`M.notMember` databases) (asked known)
            <> filter (`M.notMember` methods) [mcName m | m <- cfgMethods config, mcActive m]
  where
    asked :: [DatabaseConfig] -> [Text]
    asked known = fromRight [dcName d | d <- known, dcLoad d] (resolveLoadOrder known)

-- | Look up a database from the manager by name, or use the single loaded one
requireDatabase :: DatabaseManager -> Maybe Text -> IO Database
requireDatabase manager mName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    known <- readTVarIO (dmAvailableDbs manager)
    case mName of
        Just name ->
            case M.lookup name loadedDbs of
                Just ld -> return (ldDatabase ld)
                Nothing -> do
                    reportError (missingDatabase name (M.member name known) (M.keys loadedDbs))
                    exitFailure
        Nothing ->
            case M.elems loadedDbs of
                [ld] -> return (ldDatabase ld)
                [] -> do
                    reportError "No databases loaded"
                    exitFailure
                _ -> do
                    let available = map T.unpack (M.keys loadedDbs)
                    reportError $ "Multiple databases loaded, use --db to select one: " ++ unwords available
                    exitFailure

-- | Why a database is not there to read, given whether the configuration names it and which ones are loaded.
missingDatabase :: Text -> Bool -> [Text] -> String
missingDatabase name configured loaded =
    T.unpack ("Database '" <> name <> (if configured then "' is not loaded. " else "' not found. ") <> if null loaded then "None is loaded." else "Loaded: " <> T.intercalate ", " loaded)

debugMatrices :: Database -> Text -> DebugMatricesOptions -> IO ()
debugMatrices database uuid opts = do
    reportProgress Info $ "Extracting matrix debug data for process: " ++ T.unpack uuid
    reportProgress Info $ "Output base: " ++ debugOutput opts

    case debugFlowFilter opts of
        Just flowFilter -> reportProgress Info $ "Flow filter: " ++ T.unpack flowFilter
        Nothing -> reportProgress Info "No flow filter specified (all emissions and resources)"

    result <- Service.exportMatrixDebugData database uuid opts
    case result of
        Left err -> do
            reportError $ "Error: " ++ show err
            exitFailure
        Right _ -> do
            reportProgress Info "Matrix debug export completed"
            reportProgress Info $ "Upstream data: " ++ debugOutput opts ++ "_supply_chain.csv"
            reportProgress Info $ "Emissions and resources matrix: " ++ debugOutput opts ++ "_biosphere_matrix.csv"

exportMatrices :: Database -> FilePath -> IO ()
exportMatrices database outputDir = do
    reportProgress Info $ "Exporting matrices to: " ++ outputDir
    Service.exportUniversalMatrixFormat outputDir database
    reportProgress Info "Matrix export completed"
    reportProgress Info "  - ie_index.csv (process index)"
    reportProgress Info "  - ee_index.csv (emission and resource index)"
    reportProgress Info "  - A_public.csv (consumed products matrix)"
    reportProgress Info "  - B_public.csv (emissions and resources matrix)"
