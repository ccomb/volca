{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The usage log: one line per computation on a process of a database that
declares its release, numbered within a start of the engine, kept until a
collector says it has them.

The fixture is the root and dependency of "DependencyLicenceSpec": the root
buys from the dependency, so a computation on the root reads both.
-}
module UsageSpec (spec, callMcp, counting) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Monad (void)
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID (UUID)
import Network.Wai (defaultRequest, requestHeaders, requestMethod, setRequestBodyChunks)
import Network.Wai.Internal (ResponseReceived (..))
import Servant (errHTTPCode, runHandler)
import Test.Hspec

import API.DatabaseHandlers (recipesFromHandler)
import API.MCP (Era (..), mcpApp, modernVersion, toolUses)
import qualified API.Resources as R
import API.Routes (getActivityComparison, getActivityInventory, postVariants)
import API.Types (RecipesFromRequest (..), VariantsRequest (..))
import App.Env (AppEnv (..), AppM, runApp)
import Config (DatabaseConfig (..))
import Data.JournalFile (Author (..))
import qualified Database.Manager as DM
import DependencyLicenceSpec (dependency, managerOn, referenceOf, root, rootPid)
import SubstanceRegistry (Cas (..))
import Types (Acceptance (..), Attribution (..), CountedRelease (..), Database (..), Disclosure (..), Exchange (..), Licence (..), OwnLicence (..), Release (..), TechnosphereFlow (..), UsageCount (..), processIdToText, termsAsked)
import Usage

ecoinvent :: Release
ecoinvent = Release{releaseName = "ecoinvent", releaseVersion = "3.12", releaseSystemModel = Just "Allocation, cut-off by classification"}

{- | What the fixture's root database calls its process: its tech-flow table is
empty, so the product goes unnamed.
-}
rootNaming :: ProcessNaming
rootNaming = ProcessNaming{pnActivityName = "act-FR", pnProductName = Nothing, pnLocation = "FR"}

-- | A line numbered @n@, the rest of no interest to the bookkeeping.
lineNo :: Int -> UsageLine
lineNo n = UsageLine n (UTCTime (fromGregorian 2026 10 5) 0) Scoring "db" (ProcessKey "p") Nothing Nothing (NE.singleton (CountedRelease ecoinvent ReadersNamed))

-- | A log that has kept @n@ lines.
logOf :: Int -> LogState
logOf n = foldr (const (snd . appendLine 10 lineNo)) emptyLog [1 .. n]

seqs :: LogState -> [Int]
seqs = map ulSeq . foldr (:) [] . lsLines

-- | Terms that ask the computations counted, naming each reader's organization.
counting :: Licence
counting = LicenceOwn OwnLicence{ownText = "Counted", ownRefused = mempty, ownAttribution = AttributionRequired, ownAcceptance = AcceptanceAsked (Counted ReadersNamed)}

-- | Both databases loaded, the dependency declaring the release given under terms that count.
managerDeclaring :: Maybe Release -> IO DM.DatabaseManager
managerDeclaring = managerUnder counting

-- | Both databases loaded, the dependency declaring the release given under that licence.
managerUnder :: Licence -> Maybe Release -> IO DM.DatabaseManager
managerUnder licence release = do
    manager <- managerOn root dependency{dbTechFlows = M.singleton made (TechnosphereFlow made "steam" (techUnitId (referenceOf 1)) M.empty CasAbsent Nothing)} licence
    atomically $ modifyTVar' (DM.dmAvailableDbs manager) (M.adjust (\c -> c{dcRelease = release}) "dep")
    pure manager
  where
    made :: UUID
    made = techFlowId (referenceOf 1)

runLogged :: DM.DatabaseManager -> UsageLog -> Maybe Text -> AppM a -> IO (Either Int a)
runLogged manager lg reader handler = either (Left . errHTTPCode) Right <$> runHandler (runApp env handler)
  where
    env :: AppEnv
    env =
        AppEnv
            { aeDbManager = manager
            , aeMaxTreeDepth = 5
            , aePassword = Nothing
            , aeHostingConfig = Nothing
            , aeClassificationPresets = []
            , aeDataVersion = Nothing
            , aeUsageLog = Just lg
            , aeReader = reader
            , aeAuthor = Nothing
            }

-- | One tools/call on @\/mcp@ from a client of the old era, with the headers given.
callMcp :: DM.DatabaseManager -> UsageLog -> Maybe Text -> Text -> [(Text, Value)] -> IO ()
callMcp = callMcpIn Legacy

-- | One tools/call on @\/mcp@ from a client of the given era.
callMcpIn :: Era -> DM.DatabaseManager -> UsageLog -> Maybe Text -> Text -> [(Text, Value)] -> IO ()
callMcpIn era manager lg reader tool args = do
    app <- mcpApp manager [] [] False Nothing Nothing id (Just lg)
    let meta = case era of
            Legacy -> []
            Modern -> ["_meta" .= object ["io.modelcontextprotocol/protocolVersion" .= modernVersion, "io.modelcontextprotocol/clientCapabilities" .= object []]]
        eraHeaders = case era of
            Legacy -> []
            Modern -> [("MCP-Protocol-Version", TE.encodeUtf8 modernVersion), ("Mcp-Method", "tools/call"), ("Mcp-Name", TE.encodeUtf8 tool)]
        body =
            encode $
                object
                    [ "jsonrpc" .= ("2.0" :: Text)
                    , "id" .= (1 :: Int)
                    , "method" .= ("tools/call" :: Text)
                    , "params" .= object (["name" .= tool, "arguments" .= M.fromList args] <> meta)
                    ]
    chunks <- newIORef (BL.toChunks body)
    let next = atomicModifyIORef' chunks $ \case
            [] -> ([], mempty)
            (c : rest) -> (rest, c)
        req = defaultRequest{requestMethod = "POST", requestHeaders = [(readerHeader, TE.encodeUtf8 r) | Just r <- [reader]] <> eraHeaders}
    _ <- app (setRequestBodyChunks next req) (const (pure ResponseReceived))
    pure ()

spec :: Spec
spec = do
    describe "who a change is signed by" $
        it "is the account and its public name, and nobody when the name is missing or blank" $ do
            authorOf [(readerHeader, "acc-1"), (authorHandleHeader, "ana")] `shouldBe` Just (Author "acc-1" "ana")
            authorOf [(readerHeader, "acc-1"), (authorHandleHeader, "")] `shouldBe` Nothing
            authorOf [(readerHeader, "acc-1")] `shouldBe` Nothing
            authorOf [(authorHandleHeader, "ana")] `shouldBe` Nothing

    describe "the log's bookkeeping" $ do
        it "numbers lines from one and drops the oldest past the cap, saying how many" $ do
            let (d1, s1) = appendLine 2 lineNo emptyLog
                (d2, s2) = appendLine 2 lineNo s1
                (d3, s3) = appendLine 2 lineNo s2
            (d1, d2, d3) `shouldBe` (0, 0, 1)
            seqs s3 `shouldBe` [2, 3]

        it "pages after a cursor and says when more lines wait" $ do
            let full = logOf 5
            first (map ulSeq) (pageAfter 2 1 full) `shouldBe` ([2, 3], True)
            first (map ulSeq) (pageAfter 2 3 full) `shouldBe` ([4, 5], False)

        it "forgets what a collector kept, and keeps numbering after it" $ do
            let full = logOf 3
                kept = forgetThrough 2 full
            seqs kept `shouldBe` [3]
            seqs (snd (appendLine 10 lineNo kept)) `shouldBe` [3, 4]

        it "refuses to forget for a collector that read another start" $ do
            lg <- newUsageLog
            forgetUsage lg (BootId "an earlier start") 10 >>= (`shouldSatisfy` either (const True) (const False))

    describe "a computation through the REST surface" $ do
        it "leaves one line naming the kind, the process and what its database calls it, the reader and the releases read" $ do
            manager <- managerDeclaring (Just ecoinvent)
            lg <- newUsageLog
            _ <- runLogged manager lg (Just "account-7") (getActivityInventory "root" rootPid Nothing Nothing)
            UsagePage{upBoot = boot, upLines = ls} <- readUsage lg 0
            boot `shouldBe` usageBoot lg
            map (\l -> (ulKind l, ulDatabase l, ulProcess l, ulHeldAs l, ulReader l, NE.toList (ulCounted l))) ls
                `shouldBe` [(Inventorying, "root", ProcessKey rootPid, Just rootNaming, Just "account-7", [CountedRelease ecoinvent ReadersNamed])]

        it "leaves nothing when no database it reads declares a release" $ do
            manager <- managerDeclaring Nothing
            lg <- newUsageLog
            _ <- runLogged manager lg Nothing (getActivityInventory "root" rootPid Nothing Nothing)
            upLines <$> readUsage lg 0 `shouldReturn` []

        it "leaves nothing for a release whose terms do not ask its computations counted" $ do
            manager <- managerUnder LicenceUnstated (Just ecoinvent)
            lg <- newUsageLog
            _ <- runLogged manager lg Nothing (getActivityInventory "root" rootPid Nothing Nothing)
            upLines <$> readUsage lg 0 `shouldReturn` []

        it "counts both sides of a comparison, each with what it reads" $ do
            manager <- managerDeclaring (Just ecoinvent)
            lg <- newUsageLog
            _ <- runLogged manager lg Nothing (getActivityComparison "root" rootPid (Just (processIdToText dependency 0)) (Just "dep"))
            map (\l -> (ulKind l, ulDatabase l)) . upLines <$> readUsage lg 0
                `shouldReturn` [(Comparing, "dep"), (Comparing, "root")]

        it "counts every id put side by side that names a process, by the route as by the tool" $ do
            manager <- managerDeclaring (Just ecoinvent)
            let asked = [rootPid, rootPid, "not-a-process"]
                perLitre = Just "l"
                counts act = do
                    lg <- newUsageLog
                    () <- act lg
                    map (\l -> (ulKind l, ulDatabase l, ulProcess l)) . upLines <$> readUsage lg 0
                twice = replicate 2 (Comparing, "root", ProcessKey rootPid)
            DM.acceptTerms manager (Just "account-7") (termsAsked [("root", counting)])
            counts (\lg -> void (runLogged manager lg Nothing (postVariants "root" (VariantsRequest asked Nothing)))) `shouldReturn` twice
            counts (\lg -> void (runLogged manager lg Nothing (postVariants "root" (VariantsRequest asked perLitre)))) `shouldReturn` twice
            counts (\lg -> callMcp manager lg (Just "account-7") "compare_variants" [("database", "root"), ("process_ids", toJSON asked)]) `shouldReturn` twice

        it "counts the processes variants are made of in the database they are read from, by the route as by the tool" $ do
            manager <- managerDeclaring (Just ecoinvent)
            let supplied = processIdToText dependency 0
                counts act = do
                    lg <- newUsageLog
                    () <- act lg
                    map (\l -> (ulKind l, ulDatabase l, ulProcess l)) . upLines <$> readUsage lg 0
            DM.acceptTerms manager (Just "account-7") (termsAsked [("dep", counting)])
            counts (\lg -> void (runLogged manager lg Nothing (recipesFromHandler "root" (RecipesFromRequest (NE.singleton supplied) (Just "dep")))))
                `shouldReturn` [(Reading, "dep", ProcessKey supplied)]
            counts (\lg -> callMcp manager lg (Just "account-7") "propose_recipes" [("database", "root"), ("other_database", "dep"), ("process_ids", toJSON [supplied])])
                `shouldReturn` [(Reading, "dep", ProcessKey supplied)]

        it "counts the processes of a call where the tool reads them, whatever else the call names" $ do
            let told tool other = [(useKind use, useDatabase use) | use <- toolUses tool (KM.fromList [("database", "root"), ("other_database", other), ("process_ids", toJSON [rootPid])])]
            told "propose_recipes" Null `shouldBe` [(Reading, "root")]
            told "propose_recipes" "dep" `shouldBe` [(Reading, "dep")]
            told "score_activities" "dep" `shouldBe` [(Scoring, "root")]

        it "reads a copy's amounts as its source's release" $ do
            manager <- managerDeclaring Nothing
            atomically $
                modifyTVar' (DM.dmAvailableDbs manager) $
                    M.adjust (\c -> c{dcRelease = Just ecoinvent}) "dep"
                        . M.adjust (\c -> c{dcSource = Just "dep"}) "root"
            DM.releasesRead manager "root" `shouldReturn` [CountedRelease ecoinvent ReadersNamed]

        it "leaves nothing for a process the database does not hold" $ do
            manager <- managerDeclaring (Just ecoinvent)
            lg <- newUsageLog
            _ <- runLogged manager lg Nothing (getActivityInventory "root" "not-a-process" Nothing Nothing)
            upLines <$> readUsage lg 0 `shouldReturn` []

    describe "a tool call through MCP" $ do
        it "leaves the same line, the reader read from its header" $ do
            manager <- managerDeclaring (Just ecoinvent)
            lg <- newUsageLog
            -- Terms that count are accepted first, as the reader would through accept_terms.
            DM.acceptTerms manager (Just "account-7") (termsAsked [("dep", counting)])
            callMcp manager lg (Just "account-7") "get_inventory" [("database", "root"), ("process_id", String rootPid)]
            map (\l -> (ulKind l, ulProcess l, ulHeldAs l, ulReader l)) . upLines <$> readUsage lg 0
                `shouldReturn` [(Inventorying, ProcessKey rootPid, Just rootNaming, Just "account-7")]

        it "counts a call from a client of the 2026-07-28 era as one of the old era" $ do
            manager <- managerDeclaring (Just ecoinvent)
            lg <- newUsageLog
            DM.acceptTerms manager (Just "account-7") (termsAsked [("dep", counting)])
            callMcpIn Modern manager lg (Just "account-7") "get_inventory" [("database", "root"), ("process_id", String rootPid)]
            map (\l -> (ulKind l, ulProcess l, ulReader l)) . upLines <$> readUsage lg 0
                `shouldReturn` [(Inventorying, ProcessKey rootPid, Just "account-7")]

        it "leaves nothing for a tool that reads no process" $ do
            manager <- managerDeclaring (Just ecoinvent)
            lg <- newUsageLog
            callMcp manager lg Nothing "search_activities" [("database", "root"), ("name", "x")]
            upLines <$> readUsage lg 0 `shouldReturn` []

    describe "which operations are a usage" $
        it "classes every operation that computes on a process" $
            [r | r <- R.allResources, R.resourceUsage r == Just Scoring]
                `shouldBe` [R.GetImpacts, R.ComputeSensitivity, R.GetReducedModel, R.ExplainScoreDifference, R.ScoreActivity, R.ScoreActivities, R.RunMonteCarlo]
