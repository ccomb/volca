{-# LANGUAGE OverloadedStrings #-}

{- | A process model read and written over HTTP: what the engine answers is
pinned whole, since a script or a page reads it field by field.
-}
module RecipeHttpSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Data.Aeson (Value (..), decode, object, parseJSON, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import Test.Hspec

import API.MCP (callTool, noRequestId)
import qualified API.Resources as R
import ActivityWriteHandlerSpec (sent)
import Database.Edit (copyDatabase)
import Database.Manager (DatabaseManager (dmLoadedDbs))
import Database.RecipeFile (FileName (..), RecipeName (..), RowKey (..), Variant (..), reservedHeader)
import FlowFactorsSpec (envOf)
import ReadOnlySpec (isToolError, toolText)
import RecipeFixture
import Types (ProcessRef, processRefText)
import Usage (anonymous)

spec :: Spec
spec = describe "a process model over HTTP" $ do
    it "is written, and the answer says what was made, what blocks the rest and what was found" $
        withEmptyModel $ \manager -> do
            (status, answer) <- posting manager (files sentFiles)
            (status, decode answer) `shouldBe` (200, Just (object (written <> ["files" .= named chainFiles])))

    it "is read as it is kept, and sending what was read changes nothing" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            before <- history manager
            (status, answer) <- reading manager "model"
            (status, decode answer) `shouldBe` (200, Just (object (silent <> ["blocked" .= [lpgMissing], "files" .= named chainFiles])))
            posting manager ["files" .= named chainFiles] `shouldReturn` (200, answer)
            history manager `shouldReturn` before

    it "of a database that has none is empty lists" $
        withEmptyModel $ \manager -> do
            (status, answer) <- reading manager "model"
            (status, decode answer) `shouldBe` (200, Just (object (silent <> ["files" .= object []])))
            fst <$> reading manager "background" `shouldReturn` 200
            fst <$> reading manager "elsewhere" `shouldReturn` 404

    it "is refused with every fault at once, and nothing is written" $
        withEmptyModel $ \manager -> do
            let faulty = changed "farm.toml" "quantity / yield" "quantity / yeild" (changed "ginning.toml" "recipe = \"farm\"" "recipe = \"farn\"" sentFiles)
            (status, answer) <- posting manager (files faulty)
            status `shouldBe` 400
            mapM_ (\fault -> body answer `shouldSatisfy` T.isInfixOf fault) ["farm.toml", "yeild", "ginning.toml", "farn"]
            (_, kept) <- reading manager "model"
            (KM.lookup "files" =<< decode kept) `shouldBe` Just (object [])

    it "is refused in a file whose name leads elsewhere, and in a request that holds no file or misspells one" $
        withEmptyModel $ \manager -> do
            (status, answer) <- posting manager (files (M.fromList [("../place.csv", "place\nIN\n")]))
            (status, "../place.csv" `T.isInfixOf` body answer) `shouldBe` (400, True)
            fst <$> posting manager [] `shouldReturn` 400
            fst <$> posting manager ["files" .= object [], "nota" .= ("why" :: Text)] `shouldReturn` 400

    it "is refused in a database read from the configuration, and in one that is not there" $
        withEmptyModel $ \manager -> do
            fst <$> sent (envOf manager) "POST" ["background", "recipes"] (object (files sentFiles)) `shouldReturn` 400
            fst <$> sent (envOf manager) "POST" ["elsewhere", "recipes"] (object (files sentFiles)) `shouldReturn` 404

    it "names the processes that the files no longer describe, and keeps why" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            let left = foldr without sentFiles [("chain.csv", "TR conventional"), ("fertiliser_use.csv", "2,"), ("place.csv", "TR"), ("fertiliser.csv", "urea"), ("suppliers.csv", "urea"), ("suppliers.csv", "grid_tr")]
            (status, answer) <- posting manager (("note" .= ("Bought ginned" :: Text)) : files left)
            (status, KM.lookup "removed" =<< decode answer, KM.lookup "made" =<< decode answer) `shouldBe` (200, Just (toJSON [variantMade "farm" "TR conventional"]), Just (toJSON ([] :: [Value])))
            (_, told) <- sent (envOf manager) "GET" ["model", "history"] Null
            body told `shouldSatisfy` T.isInfixOf "Bought ginned"

    it "takes out the file sent as null" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            let growing = ["growing.toml" .= M.lookup "farm.toml" sentFiles, "ginning.toml" .= M.lookup "ginning.toml" (changed "ginning.toml" "recipe = \"farm\"" "recipe = \"growing\"" sentFiles)]
            (status, answer) <- posting manager ["files" .= object ("farm.toml" .= Null : growing)]
            status `shouldBe` 200
            fmap KM.keys (textsIn answer) `shouldBe` Just ["chain.csv", "common.csv", "fertiliser.csv", "fertiliser_use.csv", "flows.csv", "ginning.toml", "growing.toml", "place.csv", "suppliers.csv"]

    it "makes what was waiting for its suppliers with no file sent, once their database is loaded again" $
        withEmptyModel $ \manager -> do
            sold <- readTVarIO (dmLoadedDbs manager)
            atomically (modifyTVar' (dmLoadedDbs manager) (M.delete "background"))
            (_, waiting) <- posting manager (files chainFiles)
            (KM.lookup "made" =<< decode waiting) `shouldBe` Just (toJSON ([] :: [Value]))
            atomically (modifyTVar' (dmLoadedDbs manager) (<> sold))
            (_, back) <- reading manager "model"
            (KM.lookup "ready" =<< decode back) `shouldBe` Just (toJSON [variant recipe key | (Variant recipe key, _) <- mintedMade])
            (status, answer) <- posting manager ["files" .= object []]
            (status, KM.lookup "made" =<< decode answer) `shouldBe` (200, Just (toJSON madeNow))
    it "is named by the process it computes, with the row it computes it for, and by no other" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            let farm = minted "farm" "IN organic"
            madeBy manager "model" farm `shouldReturn` Just (variant "farm" "IN organic")
            madeBy manager "background" compostRef `shouldReturn` Just Null
            _ <- built =<< copyDatabase manager "model" "copied"
            madeBy manager "copied" farm `shouldReturn` Just (variant "farm" "IN organic")
    describe "through the tools of an assistant" $ do
        it "makes the example of the tool's description, sent as it is" $
            withEmptyModel $ \manager -> do
                told <- calling manager Nothing "write_recipes" ["files" .= M.fromList R.exampleModel]
                (KM.lookup "blocked" told, fmap variantIn <$> (KM.lookup "made" told >>= parseMaybe parseJSON)) `shouldBe` (Just (toJSON ([] :: [Value])), Just [Just ("bread", "north"), Just ("bread", "south")])
                mapM_ ((R.description R.WriteRecipes `shouldSatisfy`) . T.isInfixOf . snd) R.exampleModel
                mapM_ ((R.description R.WriteRecipes `shouldSatisfy`) . T.isInfixOf . reservedHeader) ["suppliers", "flows"]

        it "gives the address of the pages of what it made, and leaves out the files it was just sent" $
            withEmptyModel $ \manager -> do
                told <- calling manager (Just "https://volca.example") "write_recipes" ["files" .= named sentFiles]
                KM.lookup "files" told `shouldBe` Nothing
                KM.lookup "made" told `shouldBe` Just (toJSON madeNow)
                KM.lookup "process_page" told `shouldBe` Just "https://volca.example/db/model/activity/{processId}"
                kept <- calling manager Nothing "get_recipes" []
                KM.lookup "files" kept `shouldBe` Just (named chainFiles)

        it "names in a process what computes it" $
            withEmptyModel $ \manager -> do
                _ <- calling manager Nothing "write_recipes" ["files" .= named sentFiles]
                read' <- calling manager Nothing "get_activity" ["process_id" .= processRefText (minted "farm" "IN organic")]
                (KM.lookup "activity" read' >>= parseMaybe parseJSON >>= KM.lookup "madeBy") `shouldBe` Just (variant "farm" "IN organic")

        it "refuses what is not a set of files, naming the argument" $
            withEmptyModel $ \manager -> do
                missing <- calling manager Nothing "write_recipes" []
                KM.lookup "error" missing `shouldBe` Just "Missing required parameter: files"
                wrong <- calling manager Nothing "write_recipes" ["files" .= object ["place.csv" .= (3 :: Int)]]
                (KM.lookup "error" wrong >>= parseMaybe parseJSON) `shouldSatisfy` maybe False (T.isInfixOf "place.csv")
  where
    -- What a tool answered, or its refusal under @error@.
    calling :: DatabaseManager -> Maybe Text -> Text -> [(KM.Key, Value)] -> IO (KM.KeyMap Value)
    calling manager site tool args = do
        answer <- callTool anonymous manager [] Nothing site noRequestId tool (KM.fromList ("database" .= ("model" :: Text) : args))
        text <- maybe (fail ("no text in " <> show answer)) pure (toolText answer)
        pure (if isToolError answer then KM.singleton "error" (String text) else fromMaybe (KM.singleton "unread" (String text)) (decode (BL.fromStrict (TE.encodeUtf8 text))))

    variantIn :: KM.KeyMap Value -> Maybe (Text, Text)
    variantIn one = (,) <$> (KM.lookup "recipe" one >>= parseMaybe parseJSON) <*> (KM.lookup "variant" one >>= parseMaybe parseJSON)

    -- What the page of a process says computes it.
    madeBy :: DatabaseManager -> Text -> ProcessRef -> IO (Maybe Value)
    madeBy manager name ref = do
        (status, answer) <- sent (envOf manager) "GET" [name, "activity", processRefText ref] Null
        status `shouldBe` 200
        pure (KM.lookup "madeBy" =<< parseMaybe parseJSON =<< KM.lookup "activity" =<< decode answer)

    posting :: DatabaseManager -> [(KM.Key, Value)] -> IO (Int, BL.ByteString)
    posting manager = sent (envOf manager) "POST" ["model", "recipes"] . object

    reading :: DatabaseManager -> Text -> IO (Int, BL.ByteString)
    reading manager name = sent (envOf manager) "GET" [name, "recipes"] Null

    body :: BL.ByteString -> Text
    body = TE.decodeUtf8 . BL.toStrict

    named :: M.Map FileName Text -> Value
    named texts = toJSON (M.mapKeys (\(FileName name) -> name) texts)

    files :: M.Map FileName Text -> [(KM.Key, Value)]
    files texts = ["files" .= named texts]

    textsIn :: BL.ByteString -> Maybe (KM.KeyMap Value)
    textsIn answer = decode answer >>= KM.lookup "files" >>= parseMaybe parseJSON

    -- The files once the line that starts so is taken out of this one.
    without :: (FileName, Text) -> M.Map FileName Text -> M.Map FileName Text
    without (file, start) = M.adjust (T.unlines . filter (not . T.isPrefixOf start) . T.lines) file

    variant :: RecipeName -> RowKey -> Value
    variant recipe key = object (naming recipe key)

    variantMade :: RecipeName -> RowKey -> Value
    variantMade recipe key = object ("processId" .= processRefText (minted recipe key) : naming recipe key)

    naming :: RecipeName -> RowKey -> [(KM.Key, Value)]
    naming (RecipeName recipe) (RowKey key) = ["recipe" .= recipe, "variant" .= key]

    madeNow :: [Value]
    madeNow = [variantMade recipe key | (Variant recipe key, _) <- mintedMade]

    -- What the first write of the model answers, beside its files.
    written :: [(KM.Key, Value)]
    written =
        M.toList . M.union (M.fromList ["made" .= madeNow, "blocked" .= [lpgMissing], "changed" .= found]) $ M.fromList silent
      where
        found :: [Value]
        found =
            [object ["supplier" .= key, "flow" .= Null, "before" .= Null, "after" .= processRefText ref, "database" .= ("background" :: Text)] | (key, ref) <- bought]
                <> [object ["supplier" .= Null, "flow" .= ("n2o" :: Text), "before" .= Null, "after" .= UUID.toText n2oId, "database" .= Null]]

        bought :: [(Text, ProcessRef)]
        bought = [("compost", compostRef), ("grid_in", gridInRef), ("grid_tr", gridTrRef), ("lorry", lorryRef), ("lpg_heat", heatRef), ("urea", ureaRef)]

    lpgMissing :: Value
    lpgMissing = object ["reason" .= ("chain.csv, TR conventional: lpg_ginning is empty" :: Text), "variants" .= [variant "ginning" "TR conventional"]]

    -- Every list of an answer that has nothing to say.
    silent :: [(KM.Key, Value)]
    silent = [field .= ([] :: [Value]) | field <- ["made", "removed", "ready", "blocked", "uncounted", "lost", "elsewhere", "several", "changed", "warnings"]]

    history :: DatabaseManager -> IO BL.ByteString
    history manager = snd <$> sent (envOf manager) "GET" ["model", "history"] Null
