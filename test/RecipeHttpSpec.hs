{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A process model read and written over HTTP: what the engine answers is
pinned whole, since a script or a page reads it field by field.
-}
module RecipeHttpSpec (spec) where

import Control.Concurrent.QSem (newQSem)
import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Data.Aeson (FromJSON, Value (..), decode, object, parseJSON, toJSON, (.:), (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import System.Timeout (timeout)
import Test.Hspec

import API.MCP (callTool, noRequestId)
import qualified API.Resources as R
import API.Types (ReachedKind (..), RecipeLineAPI (..), SheetLineAPI (..), SheetVariantAPI (..))
import ActivityWriteHandlerSpec (sent, sentAsking)
import App.Env (AppEnv (..))
import Config (DatabaseConfig (..), HostingConfig (..))
import Database.Author (AuthoredActivity (..))
import Database.Edit (copyDatabase)
import Database.Manager (DatabaseManager (..))
import Database.RecipeFile (FileName (..), RecipeName (..), RowKey (..), Variant (..), reservedHeader)
import FlowFactorsSpec (envOf, methodNamed)
import LicenceEnforcementSpec (detailKept)
import Method.Types (Method (..))
import ReadOnlySpec (hosting, isToolError, toolText)
import RecipeFixture
import RecipeFromSpec (boiler, boilerRef, input)
import RecipeScoresSpec (apart, counted, warming)
import RecipeTransferSpec (handWritten)
import Skill.Builtin (variantsExample)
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

    it "takes a file as what it says, writes the same text, and refuses what neither form is" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            before <- history manager
            let place = "place.csv" :: Text
                saying rows = ["files" .= object ["place.csv" .= object ["columns" .= concat (take 1 rows), "rows" .= drop 1 rows]]]
                cells = map (T.splitOn ",") (T.lines (M.findWithDefault "" (FileName place) chainFiles))
            fst <$> posting manager (saying cells) `shouldReturn` 200
            history manager `shouldReturn` before
            (status, answer) <- posting manager (saying (map (<> ["9"]) cells))
            (status, "place.csv: " `T.isInfixOf` body answer) `shouldBe` (400, True)
            fst <$> posting manager ["files" .= object ["place.csv" .= (3 :: Int)]] `shouldReturn` 400

    it "gives every line of files that are not written, and writes nothing" $
        withEmptyModel $ \manager -> do
            before <- history manager
            (status, answer) <- sheeting manager (files sentFiles)
            let field name = KM.lookup name =<< decode answer :: Maybe Value
            (status, field "choices", field "refusals") `shouldBe` (200, Just (toJSON ([] :: [Value])), Just (toJSON ([] :: [Value])))
            history manager `shouldReturn` before
            _ <- posting manager (files sentFiles)
            written <- history manager
            fst <$> posting manager ["files" .= field "says"] `shouldReturn` 200
            history manager `shouldReturn` written
            told <- calling manager Nothing "get_recipe_sheet" ["files" .= object [], "recipe" .= ("ginning" :: Text)]
            fmap (map lineStates) (parseMaybe parseJSON =<< KM.lookup "variants" told)
                `shouldBe` Just [("IN organic", True, ["seed_cotton", "electricity", "lpg", "lorry"], []), ("TR conventional", False, ["seed_cotton", "electricity", "lorry"], ["lpg"])]
            fst <$> sheeting manager ["files" .= object [], "recipe" .= ("spinning" :: Text)] `shouldReturn` 400

    it "computes a value changed for one process, changed for all, or set apart, and a write keeps the rest of the text" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            says <- fromMaybe M.empty . field' "says" <$> calling manager Nothing "get_recipe_sheet" ["files" .= object []]
            before <- history manager
            start <- lorries manager M.empty
            let itsOwn = M.adjust (KM.insert "rows" (toJSON [if take 1 row == ["IN organic"] then take 10 row <> ["60"] else row | row <- rowsIn "chain.csv" says])) "chain.csv" says
                unread = M.adjust (KM.mapWithKey (\key -> if key == "inputs" then ofLine "lorry" (KM.insert "amount" (Number 0.2)) else id)) "ginning.toml" says
                forAll = M.adjust (KM.insert "columns" (toJSON (take 10 (fromMaybe [] (field' "columns" =<< M.lookup "chain.csv" says) :: [Text]))) . KM.insert "rows" (toJSON (map (take 10) (rowsIn "chain.csv" says)))) "chain.csv" unread
                apartOne = M.adjust (KM.insert "exceptions" (toJSON [object ["variant" .= ("IN organic" :: Text), "line" .= ("lorry" :: Text), "replace" .= object ["amount" .= (0.5 :: Double)], "reason" .= ("The gin is on the farm" :: Text)]])) "ginning.toml" says
            lorries manager itsOwn `shouldReturn` zipWith (*) [2, 1] start
            lorries manager forAll `shouldReturn` [0.2, 0.2]
            refusalsOf manager unread `shouldReturn` Just ["chain.csv: haul_ginning is read by no recipe"]
            refusalsOf manager forAll `shouldReturn` Just []
            lorries manager apartOne `shouldReturn` (0.5 : drop 1 start)
            history manager `shouldReturn` before
            textAfter manager itsOwn "chain.csv" `shouldReturn` M.lookup "chain.csv" (changed "chain.csv" "180,0,30" "180,0,60" chainFiles)
            textAfter manager forAll "ginning.toml" `shouldReturn` M.lookup "ginning.toml" (changed "ginning.toml" "\"haul_ginning * fibre_share / fibre\"" "0.2" chainFiles)
            textAfter manager apartOne "ginning.toml" `shouldReturn` ((<> "\n[[exceptions]]\nvariant = \"IN organic\"\nline = \"lorry\"\nreplace = { amount = 0.5 }\nreason = \"The gin is on the farm\"\n") <$> M.lookup "ginning.toml" chainFiles)

    it "makes processes already written into variants, whose files and moves are a trial that changes nothing" $
        withCounted $ \manager -> do
            handWritten manager [boiler "gas" "IN" [input heatRef 3], (boiler "oil" "TR" [input heatRef 4]){aaDescription = ["Measured."]}]
            before <- history manager
            let ids = map processRefText [boilerRef "gas" "IN", boilerRef "oil" "TR"]
            (status, answer) <- from manager ["processIds" .= ids]
            (status, KM.lookup "takeOver" =<< decode answer, KM.lookup "unstated" =<< decode answer)
                `shouldBe` (200, Just (toJSON ids), Just (toJSON (M.fromList [(last ids, ["the description" :: Text])])))
            told <- calling manager Nothing "propose_recipes" ["process_ids" .= ids]
            Just told `shouldBe` decode answer
            let sentBack = [(key, value) | (key, value) <- KM.toList told, key `elem` ["files", "takeOver"]]
            (_, trial) <- trying manager (("collection" .= ("counted" :: Text)) : sentBack)
            (KM.lookup "processes" =<< decode trial, KM.lookup "refusals" =<< decode trial) `shouldBe` (Just (toJSON ([] :: [Value])), Just (toJSON ([] :: [Value])))
            history manager `shouldReturn` before
            fst <$> from manager ["processIds" .= ([] :: [Text])] `shouldReturn` 400
            (absent, why) <- from manager ["processIds" .= ids, "otherDatabase" .= ("elsewhere" :: Text)]
            (absent, "elsewhere" `T.isInfixOf` body why) `shouldBe` (404, True)

    it "offers the nearest processes for a supplier that no process answers" $
        withEmptyModel $ \manager -> do
            (_, answer) <- sheeting manager (files (changed "suppliers.csv" "lorry transport,GLO" "lorry transports,GLO" sentFiles))
            let choices = decode answer >>= field' "choices" :: Maybe [KM.KeyMap Value]
            [(field "supplier" one, field' "matching" one, take 1 <$> field' "candidates" one) | one <- fromMaybe [] choices]
                `shouldBe` [(Just "lorry", Just False, Just [object ["processId" .= processRefText lorryRef, "name" .= ("lorry transport" :: Text), "place" .= ("GLO" :: Text), "product" .= ("lorry transport" :: Text), "unit" .= ("t*km" :: Text), "database" .= ("background" :: Text)]])]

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

    it "moves the processes named between the hand and the model, and says which" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            let farm = processRefText (minted "farm" "IN organic")
                ginning = processRefText (minted "ginning" "IN organic")
                moved field answer = KM.lookup field =<< decode answer
                both = Just (toJSON [variantMade "farm" "IN organic", variantMade "ginning" "IN organic"])
            (status, kept) <- posting manager (("keep" .= [farm, ginning]) : files withoutOrganic)
            (status, moved "kept" kept, moved "removed" kept) `shouldBe` (200, both, Just (toJSON ([] :: [Value])))
            told <- calling manager Nothing "write_recipes" ["files" .= named chainFiles, "take_over" .= [farm, ginning]]
            (KM.lookup "takenOver" told, KM.lookup "made" told) `shouldBe` (both, Just (toJSON ([] :: [Value])))
            again <- calling manager Nothing "write_recipes" ["files" .= named withoutOrganic, "keep" .= [farm, ginning]]
            KM.lookup "kept" again `shouldBe` both
            (_, taken) <- posting manager (("takeOver" .= [farm, ginning]) : files chainFiles)
            moved "takenOver" taken `shouldBe` both
            (misspelt, why) <- posting manager (("take_over" .= [farm]) : files chainFiles)
            (misspelt, "unknown fields: [\"take_over\"]" `T.isInfixOf` body why) `shouldBe` (400, True)

    it "tries the same moves, in words an engine that knows none of them refuses" $
        withCounted $ \manager -> do
            _ <- posting manager (files sentFiles)
            let farm = processRefText (minted "farm" "IN organic")
                ginning = processRefText (minted "ginning" "IN organic")
                keeping = "keep" .= [farm, ginning]
                keptIn answer = KM.lookup "kept" =<< (\case Object write -> Just write; _ -> Nothing) =<< KM.lookup "write" answer
                both = Just (toJSON [variantMade "farm" "IN organic", variantMade "ginning" "IN organic"])
            (status, answer) <- trying manager (keeping : tried withoutOrganic)
            (status, keptIn =<< decode answer) `shouldBe` (200, both)
            keptIn <$> calling manager Nothing "try_recipes" ["files" .= named withoutOrganic, keeping, "collection" .= ("counted" :: Text)] `shouldReturn` both
            fst <$> trying manager (("kept" .= [farm]) : tried withoutOrganic) `shouldReturn` 400

    it "says where the numbers of a process come from: each line of its recipe, its formula and every cell it read" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            (status, answer) <- explaining manager (processRefText (minted "farm" "IN organic"))
            (status, decode answer)
                `shouldBe` ( 200
                           , Just
                                ( object
                                    [ "recipe" .= ("farm" :: Text)
                                    , "variant" .= ("IN organic" :: Text)
                                    , "lines"
                                        .= [ object
                                                [ "line" .= ("fertilisers" :: Text)
                                                , "formula" .= ("quantity / yield" :: Text)
                                                , "value" .= (5000 / 1700 :: Double)
                                                , "unit" .= ("kg" :: Text)
                                                , "cells" .= [cell "fertiliser_use" "1" "fertiliser" "compost", cell "fertiliser" "compost" "supplier" "compost", cell "fertiliser_use" "1" "quantity" "5000", yield]
                                                , "exception" .= Null
                                                , "reaches" .= object ["kind" .= ("input" :: Text), "name" .= ("compost" :: Text), "processId" .= processRefText compostRef, "database" .= ("background" :: Text), "flowId" .= Null, "amount" .= (5000 / 1700 :: Double), "unit" .= ("kg" :: Text)]
                                                , "notCounted" .= Null
                                                ]
                                           , object
                                                [ "line" .= ("n2o" :: Text)
                                                , "formula" .= ("total(fertiliser_use; quantity * fertiliser.n_content * ef_n2o) * 44/28 / yield" :: Text)
                                                , "value" .= emitted
                                                , "unit" .= ("kg" :: Text)
                                                , "cells" .= [object ["table" .= ("common" :: Text), "row" .= Null, "column" .= ("n2o" :: Text), "value" .= ("n2o" :: Text), "sources" .= ([] :: [Text])], cell "fertiliser_use" "1" "quantity" "5000", cell "fertiliser_use" "1" "fertiliser" "compost", cell "fertiliser" "compost" "n_content" "0.015", cell "chain" "IN organic" "ef_n2o" "0.01", yield]
                                                , "exception" .= Null
                                                , "reaches" .= object ["kind" .= ("emission" :: Text), "name" .= ("n2o" :: Text), "processId" .= Null, "database" .= Null, "flowId" .= n2oId, "amount" .= emitted, "unit" .= ("kg" :: Text)]
                                                , "notCounted" .= Null
                                                ]
                                           ]
                                    ]
                                )
                           )
            told <- calling manager Nothing "get_recipe_lines" ["process_id" .= processRefText (minted "farm" "IN organic")]
            Just told `shouldBe` decode answer

    it "says the process of the model that a line buys, and refuses a process that no model computes" $
        withEmptyModel $ \manager -> do
            _ <- posting manager (files sentFiles)
            ginning <- linesFrom manager (minted "ginning" "IN organic")
            let bought = [(field "line" line, within ["reaches", "processId"] line, within ["reaches", "database"] line) | line <- ginning]
            take 1 bought `shouldBe` [(Just "seed_cotton", Just (toJSON (processRefText (minted "farm" "IN organic"))), Just Null)]
            fst <$> explaining manager (processRefText compostRef) `shouldReturn` 404
            fst <$> explaining manager "compost" `shouldReturn` 400
            fst <$> explainingIn manager "elsewhere" (processRefText compostRef) `shouldReturn` 404
            fst <$> sent (envOf manager) "GET" ["model", "recipes", "lines"] Null `shouldReturn` 400
            (status, refused) <- explainingIn manager "background" (processRefText compostRef)
            (status, body refused) `shouldBe` (400, "compost production is computed by no process model: its lines hold the amounts its author gave.")

    it "names what a line reaches as a recipe does" $
        map toJSON [ReachedInput, ReachedWaste, ReachedEmission, ReachedResource] `shouldBe` ["input", "waste", "emission", "resource"]

    it "says which lines of a process an exception replaced or added, and why one gives nothing" $
        withEmptyModel $ \manager -> do
            let replaced = excepting "ginning.toml" "IN organic" ["line = \"lorry\"", "replace = { amount = 2 }"]
                added = excepting "ginning.toml" "IN organic" ["line = \"manure\"", "add = { kind = \"input\", supplier = \"compost\", amount = \"3 * fibre_share\", unit = \"kg\" }"]
            (status, answer) <- posting manager (files (replaced (added (changed "fertiliser.csv" "compost,compost" "compost,elsewhere: made on the farm" sentFiles))))
            (status, KM.lookup "blocked" =<< decode answer) `shouldBe` (200, Just (toJSON [lpgMissing]))
            ginning <- linesFrom manager (minted "ginning" "IN organic")
            [(field "line" line, KM.lookup "formula" line, exception) | line <- ginning, Just exception <- [KM.lookup "exception" line], exception /= Null]
                `shouldBe` [ (Just "lorry", Just Null, object ["reason" .= ("Told by the mill" :: Text), "added" .= False])
                           , (Just "manure", Just "3 * fibre_share", object ["reason" .= ("Told by the mill" :: Text), "added" .= True])
                           ]
            farm <- linesFrom manager (minted "farm" "IN organic")
            [(field "line" line, KM.lookup "reaches" line, field "notCounted" line) | line <- take 1 farm] `shouldBe` [(Just "fertilisers", Just Null, Just "elsewhere: made on the farm")]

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
    describe "tried" $ do
        it "answers each process that would change with its lines and its scores, before and after, and writes nothing" $
            withCounted $ \manager -> do
                _ <- posting manager (files sentFiles)
                past <- history manager
                before <- linesOf manager (minted "farm" "IN organic")
                (status, answer) <- trying manager (tried better)
                history manager `shouldReturn` past
                linesOf manager (minted "farm" "IN organic") `shouldReturn` before
                told <- maybe (fail ("unread: " <> show answer)) pure (decode answer)
                _ <- posting manager (files better)
                after <- linesOf manager (minted "farm" "IN organic")
                (status, KM.delete "processes" (KM.delete "write" told))
                    `shouldBe` (200, KM.fromList ["refusals" .= ([] :: [Text]), "methods" .= [object ["id" .= methodId climate, "name" .= ("Climate change" :: Text), "unit" .= ("kg CO2 eq" :: Text)]], "unchanged" .= (1 :: Int), "consumers" .= ([] :: [Value])])
                (KM.lookup "write" told >>= parseMaybe parseJSON)
                    `shouldBe` Just (KM.fromList (silent <> ["blocked" .= [lpgMissing], "files" .= named (changed "chain.csv" "IN,1700" "IN,2550" chainFiles)]))
                [farm, ginning] <- pure (processesOf told)
                KM.toList (KM.delete "before" (KM.delete "after" farm)) `shouldBe` KM.toList (KM.fromList (naming "farm" "IN organic" <> ["processId" .= processRefText (minted "farm" "IN organic"), "fate" .= ("changes" :: Text), "reasons" .= ([] :: [Text]), "heldBack" .= ([] :: [Text])]))
                KM.lookup "variant" ginning `shouldBe` Just "IN organic"
                (within ["before", "exchanges"] farm, within ["after", "exchanges"] farm) `shouldBe` (before, after)
                (before == after) `shouldBe` False
                [(moment, score) | moment <- ["before", "after"], Just score <- [scoreAt moment farm]] `shouldBeNear` [("before", ofFarm 1700), ("after", ofFarm 2550)]

        it "gives what would refuse the write beside the scores" $
            withCounted $ \manager -> do
                _ <- posting manager (files sentFiles)
                (status, answer) <- trying manager (tried (changed "chain.csv" "180,0,30" "180,,30" sentFiles))
                told <- maybe (fail ("unread: " <> show answer)) pure (decode answer)
                [ginning] <- pure (processesOf told)
                (status, KM.lookup "fate" ginning, KM.lookup "reasons" ginning, KM.lookup "after" ginning) `shouldBe` (200, Just "stops", Just (toJSON (["chain.csv, IN organic: lpg_ginning is empty"] :: [Text])), Just Null)
                KM.lookup "refusals" told `shouldNotBe` Just (toJSON ([] :: [Text]))

        it "is refused for a method collection that is not loaded, a database that is not there, and a request that misspells a field or lacks one" $
            withCounted $ \manager -> do
                (unknown, why) <- trying manager (files sentFiles <> ["collection" .= ("nowhere" :: Text)])
                (unknown, T.isInfixOf "counted" (body why)) `shouldBe` (404, True)
                fst <$> sent (envOf manager) "POST" ["elsewhere", "recipes", "try"] (object (tried sentFiles)) `shouldReturn` 404
                fst <$> trying manager (files sentFiles) `shouldReturn` 400
                fst <$> trying manager ("note" .= ("why" :: Text) : tried sentFiles) `shouldReturn` 400
                fst <$> trying manager (tried (M.singleton "farm.toml" "name = ")) `shouldReturn` 400

        it "is answered by a read-only engine, up to the processes it scores at once" $
            withCounted $ \manager -> do
                _ <- posting manager (files sentFiles)
                let limited most = (envOf manager){aeHostingConfig = Just (atMost most)}
                fst <$> sent (limited 1) "POST" ["model", "recipes", "try"] (object (tried better)) `shouldReturn` 403
                fst <$> sent (limited 2) "POST" ["model", "recipes", "try"] (object (tried better)) `shouldReturn` 200

        it "is scored whatever the licence of the database it buys from keeps to itself" $
            withCounted $ \manager -> do
                _ <- posting manager (files sentFiles)
                atomically (modifyTVar' (dmAvailableDbs manager) (M.adjust (\held -> held{dcLicence = detailKept}) "background"))
                (status, answer) <- trying manager (tried better)
                let farms = take 1 (maybe [] processesOf (decode answer))
                status `shouldBe` 200
                [("after", score) | farm <- farms, Just score <- [scoreAt "after" farm]] `shouldBeNear` [("after" :: Text, ofFarm 2550)]

        it "ends on an engine that scores one request at a time" $ do
            withCounted $ \manager -> do
                slot <- newQSem 1
                let one = manager{dmScoringSlots = Just slot}
                _ <- posting one (files sentFiles)
                timeout 60000000 (fst <$> trying one (tried better)) `shouldReturn` Just 200
                -- The slot is given back.
                timeout 60000000 (fst <$> trying one (tried better)) `shouldReturn` Just 200

    describe "through the tools of an assistant" $ do
        it "makes the example of the tool's description, sent as it is" $
            withEmptyModel $ \manager -> do
                told <- calling manager Nothing "write_recipes" ["files" .= M.fromList R.exampleModel]
                (KM.lookup "blocked" told, fmap variantIn <$> (KM.lookup "made" told >>= parseMaybe parseJSON)) `shouldBe` (Just (toJSON ([] :: [Value])), Just [Just ("bread", "north"), Just ("bread", "south")])
                mapM_ ((R.description R.WriteRecipes `shouldSatisfy`) . T.isInfixOf . snd) R.exampleModel
                mapM_ ((R.description R.WriteRecipes `shouldSatisfy`) . T.isInfixOf . reservedHeader) ["suppliers", "flows"]

        it "makes the example of the skill that reads a document, but for the plant whose heat is not said" $
            withEmptyModel $ \manager -> do
                told <- calling manager Nothing "write_recipes" ["files" .= M.fromList variantsExample]
                (fmap variantIn <$> (KM.lookup "made" told >>= parseMaybe parseJSON)) `shouldBe` Just [Just ("brick", "north"), Just ("brick", "south")]
                (KM.lookup "blocked" told >>= parseMaybe parseJSON >>= traverse (parseMaybe (.: "reason"))) `shouldBe` Just ["plant.csv, east: heat is empty" :: Text]

        it "gives the address of the pages of what it made, and leaves out the files it was just sent" $
            withEmptyModel $ \manager -> do
                told <- calling manager (Just "https://volca.example") "write_recipes" ["files" .= named sentFiles]
                KM.lookup "files" told `shouldBe` Nothing
                KM.lookup "made" told `shouldBe` Just (toJSON madeNow)
                KM.lookup "process_page" told `shouldBe` Just "https://volca.example/db/model/activity/{processId}"
                kept <- calling manager Nothing "get_recipes" []
                KM.lookup "files" kept `shouldBe` Just (named chainFiles)

        it "tries a change: the scores by category, before and after, and only the lines that differ" $
            withCounted $ \manager -> do
                _ <- posting manager (files sentFiles)
                told <- calling manager Nothing "try_recipes" ["files" .= named better, "collection" .= ("counted" :: Text)]
                KM.lookup "units" told `shouldBe` Just (object ["Climate change" .= ("kg CO2 eq" :: Text)])
                (KM.lookup "write" told >>= parseMaybe parseJSON >>= KM.lookup "files") `shouldBe` (Nothing :: Maybe Value)
                [farm, ginning] <- pure (processesOf told)
                [(moment, score) | moment <- ["before", "after"], Just score <- [within ["scores", "Climate change", moment] farm >>= parseMaybe parseJSON]] `shouldBeNear` [("before", ofFarm 1700), ("after", ofFarm 2550)]
                -- The ginning buys the same: its score alone moves.
                KM.lookup "lines" ginning `shouldBe` Nothing
                (length <$> (within ["lines", "before"] farm >>= parseMaybe parseJSON :: Maybe [Value]), length <$> (within ["lines", "after"] farm >>= parseMaybe parseJSON :: Maybe [Value])) `shouldBe` (Just 2, Just 2)
                whole <- calling manager Nothing "try_recipes" ["files" .= named better, "collection" .= ("counted" :: Text), "verbose" .= True]
                (_, answer) <- trying manager (tried better)
                (KM.lookup "processes" whole, KM.lookup "methods" whole) `shouldBe` (KM.lookup "processes" =<< decode answer, KM.lookup "methods" =<< decode answer)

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

    better :: M.Map FileName Text
    better = changed "chain.csv" "IN,1700" "IN,2550" sentFiles

    -- An engine that holds a method collection, and a model whose suppliers each emit something else.
    withCounted :: (DatabaseManager -> IO a) -> IO a
    withCounted act = withCreated apart $ \manager _ -> do
        atomically (modifyTVar' (dmLoadedMethods manager) (M.insert "counted" counted))
        act manager

    climate :: Method
    climate = methodNamed 1 "Climate change" "kg CO2 eq" []

    tried :: M.Map FileName Text -> [(KM.Key, Value)]
    tried texts = files texts <> ["collection" .= ("counted" :: Text)]

    trying :: DatabaseManager -> [(KM.Key, Value)] -> IO (Int, BL.ByteString)
    trying manager = sent (envOf manager) "POST" ["model", "recipes", "try"] . object

    -- The farm of the example, at this yield.
    ofFarm :: Double -> Double
    ofFarm hectare = warming * (5000 / hectare * 0.3 + 5000 * 0.015 * 0.01 * 44 / 28 / hectare)

    processesOf :: KM.KeyMap Value -> [KM.KeyMap Value]
    processesOf told = fromMaybe [] (KM.lookup "processes" told >>= parseMaybe parseJSON)

    within :: [KM.Key] -> KM.KeyMap Value -> Maybe Value
    within path one = foldl (\held key -> held >>= parseMaybe parseJSON >>= KM.lookup key) (Just (Object one)) path

    scoreAt :: KM.Key -> KM.KeyMap Value -> Maybe Double
    scoreAt moment one =
        within [moment, "scores"] one >>= parseMaybe parseJSON >>= \case
            [score] -> KM.lookup "score" score >>= parseMaybe parseJSON
            _ -> Nothing

    linesOf :: DatabaseManager -> ProcessRef -> IO (Maybe Value)
    linesOf manager ref = do
        (_, answer) <- sent (envOf manager) "GET" ["model", "activity", processRefText ref] Null
        pure (within ["activity", "exchanges"] =<< decode answer)

    atMost :: Int -> HostingConfig
    atMost most = (hosting True){hcMaxBatchActivities = Just most}

    variantIn :: KM.KeyMap Value -> Maybe (Text, Text)
    variantIn one = (,) <$> (KM.lookup "recipe" one >>= parseMaybe parseJSON) <*> (KM.lookup "variant" one >>= parseMaybe parseJSON)

    -- What the page of a process says computes it.
    madeBy :: DatabaseManager -> Text -> ProcessRef -> IO (Maybe Value)
    madeBy manager name ref = do
        (status, answer) <- sent (envOf manager) "GET" [name, "activity", processRefText ref] Null
        status `shouldBe` 200
        pure (KM.lookup "madeBy" =<< parseMaybe parseJSON =<< KM.lookup "activity" =<< decode answer)

    sheeting :: DatabaseManager -> [(KM.Key, Value)] -> IO (Int, BL.ByteString)
    sheeting manager = sent (envOf manager) "POST" ["model", "recipes", "sheet"] . object

    from :: DatabaseManager -> [(KM.Key, Value)] -> IO (Int, BL.ByteString)
    from manager = sent (envOf manager) "POST" ["model", "recipes", "from"] . object

    field' :: (FromJSON a) => KM.Key -> KM.KeyMap Value -> Maybe a
    field' name one = KM.lookup name one >>= parseMaybe parseJSON

    rowsIn :: Text -> M.Map Text (KM.KeyMap Value) -> [[Text]]
    rowsIn file says = fromMaybe [] (M.lookup file says >>= field' "rows")

    -- The lines of a recipe as it says them, one of them changed.
    ofLine :: Text -> (KM.KeyMap Value -> KM.KeyMap Value) -> Value -> Value
    ofLine name change lines' = toJSON [if field "line" one == Just name then change one else one | one <- fromMaybe [] (parseMaybe parseJSON lines')]

    -- What the ginning takes of the lorry in each chain, these files being sent.
    lorries :: DatabaseManager -> M.Map Text (KM.KeyMap Value) -> IO [Double]
    lorries manager says = do
        told <- calling manager Nothing "get_recipe_sheet" ["files" .= says, "recipe" .= ("ginning" :: Text)]
        pure [liaValue given | one <- fromMaybe [] (field' "variants" told), line <- shvLines one, shlLine line == "lorry", Just given <- [shlGiven line]]

    refusalsOf :: DatabaseManager -> M.Map Text (KM.KeyMap Value) -> IO (Maybe [Text])
    refusalsOf manager says = field' "refusals" <$> calling manager Nothing "get_recipe_sheet" ["files" .= says]

    -- A file once these are written over the model of the example.
    textAfter :: DatabaseManager -> M.Map Text (KM.KeyMap Value) -> FileName -> IO (Maybe Text)
    textAfter manager says (FileName file) = do
        (status, answer) <- posting manager ["files" .= says]
        (status, if status == 200 then "" else body answer) `shouldBe` (200, "")
        (_, kept) <- reading manager "model"
        _ <- posting manager (files chainFiles)
        pure (decode kept >>= field' "files" >>= M.lookup file)

    -- A variant, whether it is made, the lines that give something, and those that wait.
    lineStates :: SheetVariantAPI -> (Text, Bool, [Text], [Text])
    lineStates one = (shvVariant one, shvMade one, [shlLine line | line <- shvLines one, Just given <- [shlGiven line], isJust (liaReaches given)], [shlLine line | line <- shvLines one, not (null (shlWaits line))])

    explaining :: DatabaseManager -> Text -> IO (Int, BL.ByteString)
    explaining manager = explainingIn manager "model"

    explainingIn :: DatabaseManager -> Text -> Text -> IO (Int, BL.ByteString)
    explainingIn manager name process = sentAsking (envOf manager) "GET" [name, "recipes", "lines"] [("process_id", Just process)] Null

    linesFrom :: DatabaseManager -> ProcessRef -> IO [KM.KeyMap Value]
    linesFrom manager ref = do
        (_, answer) <- explaining manager (processRefText ref)
        pure (fromMaybe [] (parseMaybe parseJSON =<< KM.lookup "lines" =<< decode answer))

    yield :: Value
    yield = cell "chain" "IN organic" "yield" "1700"

    emitted :: Double
    emitted = 5000 * 0.015 * 0.01 * 44 / 28 / 1700

    cell :: Text -> Text -> Text -> Text -> Value
    cell table row column value = object ["table" .= table, "row" .= row, "column" .= column, "value" .= value, "sources" .= ([] :: [Text])]

    field :: KM.Key -> KM.KeyMap Value -> Maybe Text
    field name one = KM.lookup name one >>= parseMaybe parseJSON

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
    silent = [field .= ([] :: [Value]) | field <- ["made", "removed", "takenOver", "kept", "ready", "blocked", "uncounted", "lost", "elsewhere", "several", "changed", "warnings"]]

    history :: DatabaseManager -> IO BL.ByteString
    history manager = snd <$> sent (envOf manager) "GET" ["model", "history"] Null
