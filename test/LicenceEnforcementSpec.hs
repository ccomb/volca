{-# LANGUAGE OverloadedStrings #-}

{- | What a database's licence keeps to itself, on every surface that answers.

The sample database is served under two own licences: one keeping what weighs
in its scores (and so its inventory and its files), one keeping its inventory
alone. Product D emits 2 kg of fossil carbon dioxide, which the method weighs
at 27: the score of 54 stays readable under both, its contributors under the
second only, its exchange amounts under neither.
-}
module LicenceEnforcementSpec (detailKept, spec) where

import Data.Aeson (Object, Value (..), toJSON)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Servant (errHTTPCode, runHandler)
import Test.Hspec

import API.DatabaseHandlers (gapReportHandler, qualityReportHandler, readRecipesHandler, recipesFromHandler, sheetOfRecipesHandler, writeRecipesHandler)
import API.MCP (callTool, noRequestId)
import API.Routes (getActivityComparison, getActivityInventory, getActivityTree, getDatabaseComparison, getDatabaseParameters, getRecipeLines, postFormulaCheck, postVariants, tryRecipesH)
import API.Types (FormulaCheckRequest (..), RecipesFromRequest (..), RecipesSheetRequest (..), RecipesTryRequest (..), RecipesWriteRequest (..), VariantsRequest (..))
import App.Env (AppEnv (..), AppM, runApp)
import Config (DatabaseConfig (..))
import Database.Manager (DatabaseManager, addDatabase)
import FlowContributionSpec (collectionName, managerUnder, methodIdText, payloadOf, productD, sampleConfig)
import Types (Acceptance (..), Attribution (..), Licence (..), OwnLicence (..), Permission (..))
import Usage (anonymous)

own :: [Permission] -> Licence
own refused = LicenceOwn OwnLicence{ownText = "Ours", ownRefused = S.fromList refused, ownAttribution = AttributionRequired, ownAcceptance = NoAcceptance}

-- | Keeps what weighs in its scores, and the two levels that would rebuild it.
detailKept :: Licence
detailKept = own [SeeDetailedScores, ReadInventory, Download]

-- | Keeps its inventory and its files; its contributions stay readable.
inventoryKept :: Licence
inventoryKept = own [ReadInventory, Download]

-- | Call an MCP tool on product D of the sample database.
callOn :: DatabaseManager -> Text -> [(Key, Value)] -> IO Value
callOn manager tool extraArgs =
    callTool anonymous manager [] Nothing Nothing noRequestId tool $
        KM.fromList $
            [ ("database", String "sample")
            , ("process_id", String productD)
            , ("method_id", String methodIdText)
            , ("collection", String collectionName)
            ]
                ++ extraArgs

-- | The text of a tool error, or nothing when the tool answered.
errorText :: Value -> Maybe Text
errorText reply = do
    Object o <- Just reply
    Object r <- KM.lookup "result" o
    Bool True <- KM.lookup "isError" r
    Array content <- KM.lookup "content" r
    Object c <- listToMaybe (toList content)
    String text <- KM.lookup "text" c
    pure text

payload :: Value -> IO Object
payload reply = maybe (fail ("unexpected reply: " <> show reply)) pure (payloadOf reply)

-- | The HTTP status a REST handler answers with, against the manager given.
statusOf :: DatabaseManager -> AppM a -> IO (Maybe Int)
statusOf manager handler =
    either (Just . errHTTPCode) (const Nothing) <$> runHandler (runApp env handler)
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
            , aeUsageLog = Nothing
            , aeReader = Nothing
            , aeAuthor = Nothing
            }

spec :: Spec
spec = do
    describe "MCP, under a licence keeping what weighs in its scores" $ do
        it "refuses the contributing flows, naming the licence" $ do
            manager <- managerUnder detailKept
            reply <- callOn manager "get_contributing_flows" []
            errorText reply `shouldBe` Just "The licence of sample keeps to itself what weighs in its scores."

        it "refuses a formula check, whose value would read its amounts" $ do
            manager <- managerUnder detailKept
            reply <- callOn manager "check_formula" [("formula", String "1")]
            errorText reply `shouldSatisfy` maybe False ("sample" `T.isInfixOf`)

        it "refuses the database's parameters, whose values give amounts away" $ do
            manager <- managerUnder detailKept
            reply <- callOn manager "get_database_parameters" []
            errorText reply `shouldSatisfy` maybe False ("sample" `T.isInfixOf`)

        it "answers the score, with no flow and the reason" $ do
            manager <- managerUnder detailKept
            o <- payload =<< callOn manager "get_impacts" [("top_flows", Number 5)]
            (KM.lookup "score" o, KM.lookup "top_flows" o) `shouldBe` (Just (Number 54), Just (Array mempty))
            KM.lookup "withheld" o
                `shouldBe` Just (toJSON (["The licence of sample keeps to itself what weighs in its scores."] :: [Text]))

        it "says the inventory is kept only where the diagnostics would have shown it" $ do
            manager <- managerUnder inventoryKept
            o <- payload =<< callOn manager "get_impacts" [("include_diagnostics", Bool True)]
            (KM.lookup "uncharacterized_flows" o, KM.lookup "withheld" o)
                `shouldBe` (Just (Array mempty), Just (toJSON (["The licence of sample keeps the amounts of its exchanges to itself."] :: [Text])))

        it "refuses a comparison whose second database keeps it" $ do
            manager <- managerUnder LicenceUnstated
            addDatabase manager sampleConfig{dcName = "kept", dcLicence = detailKept}
            reply <- callOn manager "compare_impacts" [("database_a", String "sample"), ("database_b", String "kept")]
            errorText reply `shouldBe` Just "The licence of kept keeps to itself what weighs in its scores."

        it "refuses an activity comparison whose other database keeps its inventory" $ do
            manager <- managerUnder LicenceUnstated
            addDatabase manager sampleConfig{dcName = "kept", dcLicence = inventoryKept}
            reply <- callOn manager "compare_activities" [("other_process_id", String productD), ("other_database", String "kept")]
            errorText reply `shouldBe` Just "The licence of kept keeps the amounts of its exchanges to itself."

    describe "MCP, under a licence keeping its inventory" $ do
        it "refuses the supply chain" $ do
            manager <- managerUnder inventoryKept
            reply <- callOn manager "get_supply_chain" []
            errorText reply `shouldBe` Just "The licence of sample keeps the amounts of its exchanges to itself."

        it "refuses to read or write the process model, both giving its files" $ do
            manager <- managerUnder inventoryKept
            replies <- sequence [callOn manager "get_recipes" [], callOn manager "write_recipes" [("files", Object mempty)], callOn manager "get_recipe_lines" [], callOn manager "get_recipe_sheet" [("files", Object mempty)], callOn manager "propose_recipes" [("process_ids", toJSON [productD])]]
            map errorText replies `shouldBe` replicate 5 (Just "The licence of sample keeps the amounts of its exchanges to itself.")

        it "refuses processes side by side" $ do
            manager <- managerUnder inventoryKept
            reply <- callOn manager "compare_variants" [("process_ids", toJSON [productD])]
            errorText reply `shouldBe` Just "The licence of sample keeps the amounts of its exchanges to itself."
            statusOf manager (postVariants "sample" (VariantsRequest [productD] Nothing)) `shouldReturn` Just 403

        it "answers the contributing flows" $ do
            manager <- managerUnder inventoryKept
            reply <- callOn manager "get_contributing_flows" []
            errorText reply `shouldBe` Nothing

        it "gives a short activity without the amounts, saying why" $ do
            manager <- managerUnder inventoryKept
            o <- payload =<< callOn manager "get_activity" []
            Just (Object activity) <- pure (KM.lookup "activity" o)
            Just (Object withheld) <- pure (KM.lookup "withheld" activity)
            KM.lookup "reason" withheld `shouldBe` Just (String "The licence of sample keeps the amounts of its exchanges to itself.")
            T.pack (show (KM.lookup "lines" withheld, KM.lookup "exchanges" o)) `shouldSatisfy` (not . ("amount" `T.isInfixOf`))

        it "names an activity's exchanges without their amounts" $ do
            manager <- managerUnder inventoryKept
            o <- payload =<< callOn manager "get_activity" [("verbose", Bool True)]
            Just (Object activity) <- pure (KM.lookup "activity" o)
            KM.lookup "exchanges" activity `shouldBe` Just (Array mempty)
            Just (Object withheld) <- pure (KM.lookup "withheld" activity)
            KM.lookup "reason" withheld `shouldBe` Just (String "The licence of sample keeps the amounts of its exchanges to itself.")
            Just (Array lines') <- pure (KM.lookup "lines" withheld)
            lines' `shouldNotBe` mempty
            -- A name says what the process is made of; an amount would be the recipe.
            T.pack (show lines') `shouldSatisfy` (not . ("amount" `T.isInfixOf`))
            -- The product names the reference line already.
            [name | Object line <- toList lines', Just (String name) <- [KM.lookup "flowName" line]]
                `shouldNotContain` ["product D"]

    describe "REST, under a licence keeping its inventory" $ do
        it "refuses the inventory and the tree" $ do
            manager <- managerUnder inventoryKept
            statusOf manager (getActivityInventory "sample" productD Nothing Nothing) `shouldReturn` Just 403
            statusOf manager (getActivityTree "sample" productD) `shouldReturn` Just 403

        it "refuses them on a copy too, which is served under its source's licence" $ do
            manager <- managerUnder inventoryKept
            addDatabase manager sampleConfig{dcName = "copy", dcSource = Just "sample"}
            statusOf manager (getActivityTree "copy" productD) `shouldReturn` Just 403

        it "refuses the gap and quality reports, which quote amounts" $ do
            manager <- managerUnder inventoryKept
            statusOf manager (gapReportHandler "sample" Nothing) `shouldReturn` Just 403
            statusOf manager (qualityReportHandler "sample" Nothing) `shouldReturn` Just 403

        it "refuses a formula check, whose value would read its amounts" $ do
            manager <- managerUnder inventoryKept
            statusOf manager (postFormulaCheck "sample" (FormulaCheckRequest "1" Nothing Nothing)) `shouldReturn` Just 403
            statusOf manager (getDatabaseParameters "sample") `shouldReturn` Just 403

        it "refuses the files of a process model, which hold its amounts, to a write that would answer them too" $ do
            manager <- managerUnder inventoryKept
            statusOf manager (readRecipesHandler "sample") `shouldReturn` Just 403
            statusOf manager (getRecipeLines "sample" productD) `shouldReturn` Just 403
            statusOf manager (writeRecipesHandler "sample" (RecipesWriteRequest M.empty Nothing Nothing Nothing Nothing)) `shouldReturn` Just 403
            statusOf manager (tryRecipesH "sample" (RecipesTryRequest M.empty Nothing Nothing collectionName)) `shouldReturn` Just 403
            statusOf manager (sheetOfRecipesHandler "sample" (RecipesSheetRequest M.empty Nothing Nothing Nothing)) `shouldReturn` Just 403
            statusOf manager (recipesFromHandler "sample" (RecipesFromRequest (NE.singleton productD) Nothing)) `shouldReturn` Just 403

        it "refuses variants made of the processes of another database that keeps its inventory" $ do
            manager <- managerUnder LicenceUnstated
            addDatabase manager sampleConfig{dcName = "kept", dcLicence = inventoryKept}
            statusOf manager (recipesFromHandler "sample" (RecipesFromRequest (NE.singleton productD) (Just "kept"))) `shouldReturn` Just 403
            reply <- callOn manager "propose_recipes" [("process_ids", toJSON [productD]), ("other_database", String "kept")]
            errorText reply `shouldBe` Just "The licence of kept keeps the amounts of its exchanges to itself."

        it "refuses a comparison whose other database keeps its inventory" $ do
            manager <- managerUnder LicenceUnstated
            addDatabase manager sampleConfig{dcName = "kept", dcLicence = inventoryKept}
            statusOf manager (getActivityComparison "sample" productD (Just productD) (Just "kept")) `shouldReturn` Just 403
            statusOf manager (getDatabaseComparison "sample" (Just "kept") Nothing) `shouldReturn` Just 403

        it "answers them under a licence that keeps nothing" $ do
            manager <- managerUnder LicenceUnstated
            statusOf manager (getActivityTree "sample" productD) `shouldReturn` Nothing
            statusOf manager (postFormulaCheck "sample" (FormulaCheckRequest "1" Nothing Nothing)) `shouldReturn` Nothing
            statusOf manager (getDatabaseParameters "sample") `shouldReturn` Nothing
            statusOf manager (readRecipesHandler "sample") `shouldReturn` Nothing
