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
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import Test.Hspec

import ActivityWriteHandlerSpec (sent)
import Database.Edit (copyDatabase)
import Database.Manager (DatabaseManager (dmLoadedDbs))
import Database.RecipeFile (FileName (..), RecipeName (..), RowKey (..), Variant (..))
import FlowFactorsSpec (envOf)
import RecipeFixture
import Types (ProcessRef, processRefText)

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
  where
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
