{-# LANGUAGE OverloadedStrings #-}

{- | What an assistant that asks for the short form of an answer still reads in
it, and the names it may use for an impact category in place of its identifier.
-}
module BriefAnswersSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Data.Aeson (Object, Value (..), object, (.=))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isRight)
import Data.Foldable (toList)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Test.Hspec

import API.MCP (callTool, noRequestId)
import API.MCP.CategoryName (categoryKeys, categoryNamed)
import API.Routes (CollectionAsk (..))
import Database.Manager (DatabaseManager (..))
import FlowContributionSpec (collectionName, managerUnder, methodIdText, payloadOf, productD)
import Method.Types (Method (..), MethodCollection (..), ScoringSet (..), ScoringSetOrigin (..), noFlowUnits, noPackageFlows)
import Service.CompareVariants (maxVariants)
import Types (Licence (..))
import Usage (anonymous)

-- | A category of this name, whose identifier is this number.
category :: Int -> Text -> Method
category n name =
    Method
        { methodId = UUID.fromWords 0 0 0 (fromIntegral n)
        , methodName = name
        , methodDescription = Nothing
        , methodUnit = "kg"
        , methodCategory = name
        , methodMethodology = Nothing
        , methodFactors = []
        }

-- | A scoring set that gives these categories these keys.
keyed :: Text -> [(Text, Text)] -> ScoringSet
keyed name variables =
    ScoringSet
        { ssName = name
        , ssUnit = "Pts"
        , ssVariables = M.fromList variables
        , ssComputed = M.empty
        , ssLabels = M.empty
        , ssNormalization = M.empty
        , ssWeighting = M.empty
        , ssScores = M.empty
        , ssDisplayMultiplier = Nothing
        , ssUnits = M.empty
        , ssOrigin = DeclaredInConfig
        }

footprint :: MethodCollection
footprint =
    MethodCollection
        [category 1 "Climate change", category 2 "Climate change, fossil", category 3 "Ecotoxicity, freshwater", category 4 "Ecotoxicity, marine", category 5 "Acidification"]
        [keyed "PEF" [("cch", "Climate change"), ("etf", "Ecotoxicity, freshwater")], keyed "ECS" [("cch", "Climate change"), ("etf", "Ecotoxicity, marine")]]
        []
        noFlowUnits
        noPackageFlows

-- | The number of the category these words name in one collection, or the refusal.
named :: Text -> Either Text Int
named asked = number <$> categoryNamed (Named "EF") asked (M.singleton "EF" footprint)
  where
    number found = case UUID.toWords found of (_, _, _, n) -> fromIntegral n

answer :: Text -> [(Text, Value)] -> IO Object
answer tool args = do
    manager <- managerUnder LicenceUnstated
    reply manager tool args >>= either fail pure

reply :: DatabaseManager -> Text -> [(Text, Value)] -> IO (Either String Object)
reply manager tool args = do
    said <- callTool anonymous manager [] Nothing (Just "https://x") noRequestId tool (KM.fromList [(fromText k, v) | (k, v) <- ("database", String "sample") : args])
    pure (maybe (Left (show said)) Right (payloadOf said))

at :: [Text] -> Value -> Maybe Value
at path v = case path of
    [] -> Just v
    key : rest -> case v of
        Object o -> KM.lookup (fromText key) o >>= at rest
        _ -> Nothing

rowsAt :: [Text] -> Object -> [Value]
rowsAt path o = case at path (Object o) of
    Just (Array rows) -> toList rows
    _ -> []

-- | A short process's lines in this group.
linesOf :: Text -> Object -> [Value]
linesOf group o = concat [rowsAt ["lines"] held | Object held <- rowsAt ["exchanges"] o, KM.lookup "group" held == Just (String group)]

spec :: Spec
spec = do
    describe "an impact category asked by name" $ do
        it "is the one of that whole name, whatever the case, though another name holds it too" $
            named "climate CHANGE" `shouldBe` Right 1
        it "is the one its key stands for in every scoring set" $
            named "cch" `shouldBe` Right 1
        it "is the only one whose name holds the words, in any order" $
            named "fossil climate" `shouldBe` Right 2
        it "is refused with the names that answer, when several do" $
            either id (T.pack . show) (named "ecotoxicity") `shouldSatisfy` \said -> all (`T.isInfixOf` said) ["Ecotoxicity, freshwater", "Ecotoxicity, marine"]
        it "is refused with every name when none answers, a key two sets read differently among them" $ do
            M.keys (categoryKeys footprint) `shouldBe` ["cch"]
            either id (T.pack . show) (named "etf") `shouldSatisfy` T.isInfixOf "Acidification"
        it "reads the default collection before the others" $ do
            let loaded = M.fromList [("EF", footprint), ("other", footprint{mcMethods = [category 9 "Climate change"]})]
                found preferred = categoryNamed (Unnamed preferred) "Climate change" loaded
            found (Just "EF") `shouldBe` Right (methodId (category 1 ""))
            either id (T.pack . show) (found Nothing) `shouldSatisfy` T.isInfixOf "Pass 'collection', one of EF, other"
        it "counts names that differ by case alone as one name, which the collection tells apart" $ do
            let loaded = M.fromList [("EF", footprint), ("other", footprint{mcMethods = [category 9 "Climate Change"]})]
            either id (T.pack . show) (categoryNamed (Unnamed Nothing) "climate change" loaded) `shouldSatisfy` T.isInfixOf "Pass 'collection', one of EF, other"

    describe "the tools given a category by name" $ do
        let given method = KM.lookup "processes" <$> answer "get_contributing_activities" [("process_id", String productD), ("collection", String collectionName), ("method_id", String method)]
        it "answer as they do to its identifier, linking to its page" $ do
            byId <- given methodIdText
            given "climate change" `shouldReturn` byId
            given "cc" `shouldReturn` byId

        it "link a factor's page by the category's identifier" $ do
            o <- answer "get_characterization" [("collection", String collectionName), ("method_id", String "cc")]
            let flow = T.concat $ take 1 [f | Just (String f) <- map (at ["flow_id"]) (rowsAt ["factors"] o)]
            explained <- answer "explain_cf" [("collection", String collectionName), ("method_id", String "cc"), ("flow_id", String flow)]
            [("/method/" <> methodIdText <> "/characterization/") `T.isInfixOf` url | Just (String url) <- [KM.lookup "web_url" explained]] `shouldBe` [True]
        it "refuse, for a score difference, a name no category has with the names there are" $ do
            manager <- managerUnder LicenceUnstated
            let difference method = reply manager "explain_score_difference" [("process_id", String productD), ("other_process_id", String productD), ("collection", String collectionName), ("method", String method)]
            unknown <- difference "noise"
            either T.pack (const "") unknown `shouldSatisfy` T.isInfixOf "No impact category is named noise"

    describe "a short process" $ do
        it "groups its lines, each at its position, with a link to its page" $ do
            o <- answer "get_activity" [("process_id", String productD)]
            at ["activity", "processId"] (Object o) `shouldSatisfy` (/= Nothing)
            at ["activity", "exchanges"] (Object o) `shouldBe` Nothing
            [(at ["flow"] line, at ["amount"] line, at ["unit"] line) | line <- linesOf "emissions" o]
                `shouldBe` [(Just (String "Carbon dioxide, fossil"), Just (Number 2), Just (String "kg"))]
            map (at ["position"]) (linesOf "products" o) `shouldSatisfy` notElem Nothing
            map (at ["group"]) (rowsAt ["exchanges"] o) `shouldBe` map (Just . String) ["products", "emissions"]
            KM.lookup "countsNotListed" o `shouldBe` Nothing
            [T.isPrefixOf "https://x/db/sample/activity/" url | Just (String url) <- [at ["web_url"] (Object o)]] `shouldBe` [True]
        it "is the whole record when asked verbose" $ do
            o <- answer "get_activity" [("process_id", String productD), ("verbose", Bool True)]
            at ["activity", "exchanges"] (Object o) `shouldSatisfy` (/= Nothing)

    it "a short search gives what names each process, and the address of their pages once" $ do
        o <- answer "search_activities" []
        rowsAt ["results"] o `shouldSatisfy` not . null
        [key | Object row <- rowsAt ["results"] o, key <- ["block", "nativeType", "allocationBy"], KM.member key row] `shouldBe` []
        KM.lookup "process_page" o `shouldBe` Just (String "https://x/db/sample/activity/{processId}")

    describe "short scores" $ do
        it "give every score once, with what they are for and rest on" $ do
            o <- answer "score_activity" [("process_id", String productD), ("collection", String collectionName)]
            map (at ["score"]) (rowsAt ["allScores", "impactCategories"] o) `shouldBe` [Just (Number 54)]
            map (at ["score"]) (rowsAt ["allScores", "scoringSets"] o) `shouldBe` [Just (Number 108)]
            map (`KM.member` o) ["functionalUnit", "basis", "web_url", "results", "scoringIndicators", "scoringShares"] `shouldBe` [True, True, True, False, False, False]
        it "detail the flows of the category asked" $ do
            o <- answer "score_activity" [("process_id", String productD), ("collection", String collectionName), ("method_id", String "cc")]
            [at ["methodName"] r | r <- rowsAt ["results"] o] `shouldBe` [Just (String "Climate change")]
            concat [rowsAt ["topContributors"] r | Object r <- rowsAt ["results"] o] `shouldSatisfy` not . null

    it "short categories carry the key that asks for each" $ do
        o <- answer "list_methods" [("collection", String collectionName)]
        rowsAt ["collections"] o
            `shouldBe` [object ["collection" .= collectionName, "categories" .= [object ["key" .= ("cc" :: Text), "name" .= ("Climate change" :: Text), "unit" .= ("kg CO2 eq" :: Text)]]]]

    it "score_activities compares on each category when several sets could rank and none is named" $ do
        manager <- managerUnder LicenceUnstated
        atomically (modifyTVar' (dmLoadedMethods manager) (M.adjust (\c -> c{mcScoringSets = map (\n -> (keyed n [("cc", "Climate change")]){ssScores = M.singleton "total" "cc"}) ["A", "B"]}) collectionName))
        let args = [("process_ids", toArray [productD]), ("collection", String collectionName)]
        o <- reply manager "score_activities" args >>= either fail pure
        (String "scores" `elem` rowsAt ["columns"] o, KM.member "scoring_set" o) `shouldBe` (True, False)
        ranked <- reply manager "score_activities" (("summary_only", Bool True) : args)
        ranked `shouldSatisfy` not . isRight

    it "a database named wrong is refused with the loaded ones" $ do
        manager <- managerUnder LicenceUnstated
        said <- reply manager "search_activities" [("database", String "simple")]
        either T.pack (const "") said `shouldSatisfy` T.isInfixOf "Loaded databases: sample"
        scored <- reply manager "score_activities" [("database", String "simple"), ("process_ids", toArray [productD]), ("collection", String collectionName)]
        either T.pack (const "") scored `shouldSatisfy` T.isInfixOf "Loaded databases: sample"

    it "processes side by side are refused when none is named, as on the route" $ do
        manager <- managerUnder LicenceUnstated
        said <- traverse (reply manager "compare_variants") [[], [("process_ids", toArray [])]]
        map (either (T.isInfixOf "Name at least one process" . T.pack) (const False)) said `shouldBe` [True, True]

    it "more processes side by side than one answer holds are refused, with the limit" $ do
        manager <- managerUnder LicenceUnstated
        said <- reply manager "compare_variants" [("process_ids", toArray (replicate (maxVariants + 1) productD))]
        either T.pack (const "") said `shouldSatisfy` T.isInfixOf (T.pack (show maxVariants))
  where
    toArray :: [Text] -> Value
    toArray = Array . foldMap (pure . String)
