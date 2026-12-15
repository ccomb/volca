{-# LANGUAGE OverloadedStrings #-}

{- | Where a characterised flow's two numbers land.

Scoring a flow yields two numbers of the same type: the characterisation factor
the method gives it, and the contribution that factor makes once multiplied by
the inventory amount. Every answer that lists contributing flows publishes
both, and publishing one in the other's place would compile and serialise just
as well. These specs pin each surface on a fixture where the two differ: the
sample database's product D emits 2 kg of fossil carbon dioxide and the method
gives that flow a factor of 27, so the factor is 27 and the contribution 54.
A single score weighing that indicator twice reads 54 per kilogram and 108.
-}
module FlowContributionSpec (
    spec,
    collectionName,
    managerUnder,
    mcpPayload,
    methodIdText,
    payloadOf,
    productD,
    runOk,
    sampleConfig,
) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Data.Aeson (Object, Value (..), decodeStrict)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Foldable (toList)
import qualified Data.Map as M
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified Data.UUID as UUID
import Servant (ServerError, errBody, errHTTPCode, runHandler)
import SubstanceRegistry (Cas (..))
import Test.Hspec

import API.MCP (callTool, noRequestId)
import API.Routes (getActivityLCIA, getContributingFlows, getScoreContributingFlows, postImpactsBatch, postMethodImpactsBatch)
import API.Types (
    BatchImpactsEntry (..),
    BatchImpactsRequest (..),
    BatchImpactsResponse (..),
    ContributingFlowsResult (..),
    FlowContributionEntry (..),
    LCIABatchResult (..),
    LCIAResult (..),
    SubstanceContributionEntry (..),
 )
import App.Env (AppEnv (..), AppM, runApp)
import Config (DatabaseConfig (..), Dependencies (..), defaultConfig)
import Database.Manager (CachePolicy (..), CollectionName (..), DatabaseManager (..), addDatabase, initDatabaseManager, loadDatabase)
import Method.Types (Compartment (..), FlowDirection (..), Method (..), MethodCF (..), MethodCollection (..), ScoringSet (..), ScoringSetOrigin (..), noFlowUnits, noPackageFlows)
import Types (FileReading (..), GeographyPolicy (..), Licence (..), Reading (..))
import Usage (anonymous)

-- | The factor and the contribution, in that order, as every surface reports them.
type FactorAndContribution = (Double, Double)

-- | What each surface must report for the carbon dioxide product D emits.
expected :: [FactorAndContribution]
expected = [(27, 54)]

-- | Product D, whose only elementary exchange is 2 kg of fossil carbon dioxide.
productD :: Text
productD = "dd000004-0000-0000-0000-000000000000"

collectionName :: Text
collectionName = "contribution-test"

climateChange :: Method
climateChange =
    Method
        { methodId = UUID.fromWords 0x464c4f57 0 0 1
        , methodName = "Climate change"
        , methodDescription = Nothing
        , methodUnit = "kg CO2 eq"
        , methodCategory = "Climate change"
        , methodMethodology = Nothing
        , methodFactors =
            [ MethodCF
                { mcfFlowRef = UUID.fromWords 0x464c4f57 0 0 2
                , mcfFlowName = "Carbon dioxide, fossil"
                , mcfDirection = Output
                , mcfValue = 27
                , mcfCompartment = Just (Compartment "air" "unspecified" "")
                , mcfCAS = CasAbsent
                , mcfUnit = "kg"
                , mcfConsumerLocation = Nothing
                }
            ]
        }

methodIdText :: Text
methodIdText = UUID.toText (methodId climateChange)

-- | What each surface must report for that flow's part of the single score.
expectedInScore :: [FactorAndContribution]
expectedInScore = [(54, 108)]

-- | A single score weighing climate change twice.
singleScore :: ScoringSet
singleScore =
    ScoringSet
        { ssName = "Single"
        , ssUnit = "Pts"
        , ssVariables = M.fromList [("cc", "Climate change")]
        , ssComputed = M.empty
        , ssLabels = M.empty
        , ssNormalization = M.empty
        , ssWeighting = M.fromList [("cc", 2)]
        , ssScores = M.fromList [("total", "cc")]
        , ssDisplayMultiplier = Nothing
        , ssUnits = M.empty
        , ssOrigin = DeclaredInConfig
        }

-- | The four-activity fixture, as a database the manager can load.
sampleConfig :: DatabaseConfig
sampleConfig =
    DatabaseConfig
        { dcName = "sample"
        , dcDisplayName = "sample"
        , dcPath = "test-data/SAMPLE.min"
        , dcDescription = Nothing
        , dcLoad = False
        , dcDefault = False
        , dcDepends = Unsettled
        , dcLocationAliases = M.empty
        , dcFormat = Nothing
        , dcIsUploaded = False
        , dcDeletable = False
        , dcGeographyPolicy = GeoGlobal
        , dcReading = FromFiles ReadDeclared
        , dcPatches = []
        , dcSource = Nothing
        , dcLicence = LicenceUnstated
        , dcRelease = Nothing
        , dcRequires = []
        , dcAdded = Nothing
        }

-- | A manager holding the sample database and the one-method collection.
loadedManager :: IO DatabaseManager
loadedManager = managerUnder LicenceUnstated

-- | The same, with the sample database served under the licence given.
managerUnder :: Licence -> IO DatabaseManager
managerUnder licence = do
    manager <- initDatabaseManager defaultConfig NoCache
    addDatabase manager sampleConfig{dcLicence = licence}
    loadDatabase manager "sample" >>= either (fail . T.unpack) (const (pure ()))
    atomically $
        modifyTVar' (dmLoadedMethods manager) $
            M.insert collectionName (MethodCollection [climateChange] [singleScore] [] noFlowUnits noPackageFlows)
    pure manager

-- | Run a REST handler against that manager, failing the test on an error status.
runOk :: AppM a -> IO a
runOk handler =
    runEither handler
        >>= either (\e -> fail (show (errHTTPCode e) <> ": " <> BSL.unpack (errBody e))) pure

-- | The error status a REST handler answers with, Nothing when it succeeds.
runStatus :: AppM a -> IO (Maybe Int)
runStatus handler = either (Just . errHTTPCode) (const Nothing) <$> runEither handler

runEither :: AppM a -> IO (Either ServerError a)
runEither handler = do
    manager <- loadedManager
    let env =
            AppEnv
                { aeDbManager = manager
                , aeMaxTreeDepth = 5
                , aePassword = Nothing
                , aeHostingConfig = Nothing
                , aeClassificationPresets = []
                , aeDataVersion = Nothing
                , aeUsageLog = Nothing
                , aeReader = Nothing
                , aeAuthor = Nothing
                }
    runHandler (runApp env handler)

-- | The two numbers of every row a REST answer lists.
restRows :: [FlowContributionEntry] -> [FactorAndContribution]
restRows entries = [(fcoCfValue e, fcoContribution e) | e <- entries]

{- | Call an MCP tool on product D, with the web UI served at the base given,
and read the payload of its reply.
-}
mcpPayload :: Maybe Text -> Text -> [(Key, Value)] -> IO Object
mcpPayload mBaseUrl tool extraArgs = do
    manager <- loadedManager
    reply <-
        callTool anonymous manager [] Nothing mBaseUrl noRequestId tool $
            KM.fromList $
                [ ("database", String "sample")
                , ("process_id", String productD)
                , ("method_id", String methodIdText)
                , ("collection", String collectionName)
                ]
                    ++ extraArgs
    maybe (fail ("unexpected " <> T.unpack tool <> " reply: " <> show reply)) pure (payloadOf reply)

-- | The JSON object an MCP tool reply carries as its text.
payloadOf :: Value -> Maybe Object
payloadOf reply = do
    Object o <- Just reply
    Object r <- KM.lookup "result" o
    Array content <- KM.lookup "content" r
    Object c <- listToMaybe (toList content)
    String text <- KM.lookup "text" c
    decodeStrict (encodeUtf8 text)

-- | Call an MCP tool on product D, and read the two numbers of every @top_flows@ row.
mcpRows :: Text -> [(Key, Value)] -> IO [FactorAndContribution]
mcpRows tool extraArgs = do
    payload <- mcpPayload Nothing tool extraArgs
    maybe (fail ("no top_flows in " <> show payload)) pure (topFlows payload)
  where
    topFlows :: Object -> Maybe [FactorAndContribution]
    topFlows payload = do
        Array rows <- KM.lookup "top_flows" payload
        traverse row (toList rows)
    row :: Value -> Maybe FactorAndContribution
    row v = do
        Object o <- Just v
        Number factor <- KM.lookup "cf_value" o
        Number contribution <- KM.lookup "contribution" o
        pure (realToFrac factor, realToFrac contribution)

spec :: Spec
spec = describe "a contributing flow's factor and contribution" $ do
    it "land in their own fields in the REST contributing flows" $ do
        result <- runOk (getContributingFlows "sample" productD (CollectionName collectionName) methodIdText Nothing Nothing Nothing Nothing)
        restRows (cfrTopFlows result) `shouldBe` expected

    it "add up to the same score in the REST rows gathered by substance, the flow rows left empty" $ do
        flows <- runOk (getContributingFlows "sample" productD (CollectionName collectionName) methodIdText Nothing Nothing Nothing Nothing)
        grouped <- runOk (getContributingFlows "sample" productD (CollectionName collectionName) methodIdText (Just True) Nothing Nothing Nothing)
        let total = sum (map sceContribution (cfrTopSubstances grouped))
        (null (cfrTopFlows grouped), null (cfrTopSubstances flows), abs (total - sum (map fcoContribution (cfrTopFlows flows))) < 1e-9)
            `shouldBe` (True, True, True)

    it "land in their own fields in a REST single-category score" $ do
        result <- runOk (getActivityLCIA "sample" productD (CollectionName collectionName) methodIdText Nothing)
        restRows (lrTopContributors result) `shouldBe` expected

    it "land in their own fields in a REST batch score asking for top flows" $ do
        response <- runOk (postImpactsBatch "sample" (CollectionName collectionName) (Just 5) Nothing (BatchImpactsRequest [productD] []))
        concatMap restRows [lrTopContributors r | e <- birResults response, r <- lbrResults (bieImpacts e)]
            `shouldBe` expected

    it "land in their own fields in a REST batch score under one method" $ do
        response <- runOk (postMethodImpactsBatch "sample" (CollectionName collectionName) methodIdText (Just 5) Nothing (BatchImpactsRequest [productD] []))
        concatMap restRows [lrTopContributors r | e <- birResults response, r <- lbrResults (bieImpacts e)]
            `shouldBe` expected

    -- A single score summed over one of its categories would be wrong without saying so.
    it "come back from a batch under one method without any single score" $ do
        let scoringSets = map (M.keys . lbrScoringResults . bieImpacts) . birResults
        whole <- runOk (postImpactsBatch "sample" (CollectionName collectionName) Nothing Nothing (BatchImpactsRequest [productD] []))
        one <- runOk (postMethodImpactsBatch "sample" (CollectionName collectionName) methodIdText Nothing Nothing (BatchImpactsRequest [productD] []))
        (scoringSets whole, scoringSets one) `shouldBe` ([["Single"]], [[]])
        -- Its weight of 2 is a value choice; the batch under one method ranks no single score.
        (fmap ("Single" `T.isInfixOf`) (birReadingNotice whole), birReadingNotice one) `shouldBe` (Just True, Nothing)

    it "are refused for a method the collection does not hold" $ do
        status <- runStatus (postMethodImpactsBatch "sample" (CollectionName collectionName) (UUID.toText UUID.nil) Nothing Nothing (BatchImpactsRequest [productD] []))
        status `shouldBe` Just 404

    it "land in their own fields in the MCP get_contributing_flows reply" $
        mcpRows "get_contributing_flows" [] `shouldReturn` expected

    it "land in their own fields in the MCP get_impacts reply" $
        mcpRows "get_impacts" [("top_flows", Number 5)] `shouldReturn` expected

    it "land in their own fields in the REST contributing flows of a single score" $ do
        result <- runOk (getScoreContributingFlows "sample" productD (CollectionName collectionName) "Single" "total" Nothing Nothing)
        restRows (cfrTopFlows result) `shouldBe` expectedInScore

    it "land in their own fields in the MCP get_score_contributing_flows reply" $
        mcpRows "get_score_contributing_flows" [("scoring_set", String "Single"), ("score", String "total")]
            `shouldReturn` expectedInScore

    -- The web UI shows them on a tab of the Impacts page, named in its fragment.
    it "are linked to the tab of the web UI that shows them" $ do
        payload <- mcpPayload (Just "http://ui") "get_contributing_flows" []
        KM.lookup "web_url" payload
            `shouldBe` Just (String ("http://ui/db/sample/activity/" <> productD <> "/impacts/" <> collectionName <> "#contributing-flows/" <> methodIdText))
