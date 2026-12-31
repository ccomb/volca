{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a write of a process model would change, scored without writing it: the
same scores as the write gives, and nothing left behind.
-}
module RecipeTrialSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Monad (void)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.JournalFile (noOrigin)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.VisibleFiles (listDirectoryRecursive)
import System.Environment (getEnv)
import Test.Hspec

import Config (DatabaseConfig (..))
import Database.Author (AmountFrom (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProducts (..))
import Database.Block (processName, rowActivity)
import Database.Edit (RecipesSent (..), WriteRefusal (..), WriteVerb (..), recipesSheet, refusalMessage, writeActivities, writeRecipes)
import Database.Journal (nothingStated)
import Database.Manager (CollectionName (..), DatabaseManager (..), DependencyEdit (..), LoadedDatabase (..), addDependencyToStaged, asideFor, carryTables, finalizeDatabase, loadDatabase, unloadDatabase)
import Database.Recipe (Blocking (..))
import Database.RecipeFile (FileName, RecipeName (..), RowKey (..), Variant (..))
import Database.RecipeWrite (Sheet (..), filesAlone)
import FlowFactorsSpec (carbonDioxideIn, methodNamed)
import Method.Types (MethodCF (..), MethodCollection (..), noFlowUnits, noPackageFlows)
import RecipeFixture
import RecipeScoresSpec (apart, counted, scoresUnder, warming, writeModel)
import RecipeTrial
import Types

spec :: Spec
spec = describe "a change of a process model, tried" $ do
    it "scores as the write will, each process that changes and those that buy from it, before and after" $
        sameAsWritten counted sentFiles (changed "chain.csv" "IN,1700" "IN,2550" sentFiles)
            `shouldReturn` [("farm for IN organic", "changes"), ("ginning for IN organic", "changes")]

    it "gives the numbers a person computes" $
        withCreated apart $ \manager _ -> do
            writeModel manager
            trial <- trying manager (changed "chain.csv" "IN,1700" "IN,2550" sentFiles)
            let farm hectare = warming * (5000 / hectare * 0.3 + 5000 * 0.015 * 0.01 * 44 / 28 / hectare)
            [(was, is) | TriedProcess{tpVariant = Variant "farm" _, tpFate = Changes before after} <- tlProcesses trial, Right was <- [scoreIn before], Right is <- [scoreIn after]]
                `shouldSatisfy` \case
                    [(was, is)] -> abs (was - farm 1700) < 1e-9 && abs (is - farm 2550) < 1e-9
                    _ -> False
            tlUnchanged trial `shouldBe` 1

    it "scores a process that appears, and one that leaves" $ do
        sameAsWritten counted sentFiles oneMore
            `shouldReturn` [("farm for IN modern", "appears"), ("ginning for IN modern", "appears")]
        sameAsWritten counted oneMore sentFiles
            `shouldReturn` [("farm for IN modern", "leaves"), ("ginning for IN modern", "leaves")]

    it "scores an emission that no process of the database had" $
        sameAsWritten inBothGases sentFiles withMethane
            `shouldReturn` [("farm for IN organic", "changes"), ("farm for TR conventional", "changes"), ("ginning for IN organic", "changes")]

    it "takes for each place the factor of that place" $ do
        sameAsWritten byPlace (M.adjust (<> "FR,grid_in\n") "place.csv" sentFiles) (M.adjust (<> "FR,grid_in\n") "place.csv" (changed "chain.csv" "TR conventional,TR,3800" "TR conventional,TR,1900" oneMoreElsewhere))
            `shouldReturn` [("farm for FR modern", "appears"), ("farm for TR conventional", "changes"), ("ginning for FR modern", "appears")]
        sameAsWritten byPlace (M.adjust (<> "FR,grid_in\n") "place.csv" oneMoreElsewhere) sentFiles
            `shouldReturn` [("farm for FR modern", "leaves"), ("ginning for FR modern", "leaves")]

    it "leaves the engine and its files as they were" $
        withCreated apart $ \manager _ -> do
            writeModel manager
            before <- scoresUnder counted manager "model"
            heldBefore <- heldModel manager
            filesBefore <- onDisk
            void (trying manager withMethane)
            heldAfter <- heldModel manager
            heldAfter `shouldHoldAs` heldBefore
            onDisk `shouldReturn` filesBefore
            scoresUnder counted manager "model" >>= (`shouldBeNear` byRef before) . byRef
            built =<< unloadDatabase manager "model"
            void (built =<< loadDatabase manager "model")
            reloaded <- heldModel manager
            keysOf reloaded `shouldBe` keysOf heldBefore

    it "keeps the scores of today of a process that could not be made any more, and says why" $
        withCreated apart $ \manager _ -> do
            writeModel manager
            trial <- trying manager (changed "chain.csv" "180,0,30" "180,,30" sentFiles)
            [(tpVariant one, why) | one@TriedProcess{tpFate = Stops _ why} <- tlProcesses trial] `shouldBe` [(Variant "ginning" "IN organic", pure (Blocking "chain.csv, IN organic: lpg_ginning is empty"))]
            tlRefusals trial `shouldSatisfy` (not . null)

    it "scores a process that a check holds back, and names the check" $
        withCreated apart $ \manager _ -> do
            trial <- trying manager (M.adjust (<> "\n[[checks]]\ncheck = \"yield\"\nname = \"Yield\"\nleft = \"yield\"\nright = 3800\nwithin = 5\n") "farm.toml" sentFiles)
            sortOn fst [(tpVariant one, tpHeldBack one) | one <- tlProcesses trial, not (null (tpHeldBack one))]
                `shouldBe` [ (variant, [Blocking "farm.toml, check yield: 1700 where 3800 is expected, within 5"])
                           | variant <- [Variant "farm" "IN organic", Variant "ginning" "IN organic"]
                           ]
            [() | TriedProcess{tpFate = Appears computed} <- tlProcesses trial, Right _ <- [scoreIn computed]] `shouldBe` [(), (), ()]

    it "scores a process that a filled cell lets the model make" $
        sameAsWritten counted (changed "chain.csv" "180,0,30" "180,,30" sentFiles) sentFiles
            `shouldReturn` [("ginning for IN organic", "appears")]

    it "scores every variant that one cell touches" $ do
        fates <- sameAsWritten counted (ovens 100) (changed "gas.csv" "0.5" "0.25" (ovens 100))
        (length fates, S.fromList (map snd fates)) `shouldBe` (100, S.singleton "changes")

    it "scores the processes whose suppliers are looked for in another release, which gives them the same identifiers" $
        withCreated background $ \manager _ -> do
            selling manager "release-2" apart
            (void <$> addDependencyToStaged manager (DependencyEdit "model" "release-2")) `shouldReturn` Right ()
            (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()
            sameAsWrittenIn manager counted sentFiles (M.adjust (T.replace "background" "release-2") "suppliers.csv" sentFiles)
                `shouldReturn` [("farm for IN organic", "changes"), ("farm for TR conventional", "changes"), ("ginning for IN organic", "changes")]

    it "scores two variants that buy from each other" $
        sameAsWritten counted mills (changed "mill.csv" "south,north,0.1,2" "south,north,0.1,3" mills)
            `shouldReturn` [("mill for north", "changes"), ("mill for south", "changes")]

    it "reads the tables of factors of the loaded database only where the factors meet the same flows" $
        withCreated apart $ \manager held -> do
            writeModel manager
            loaded <- maybe (fail "the model is not loaded") pure . M.lookup "model" =<< readTVarIO (dmLoadedDbs manager)
            atomically (modifyTVar' (dmLoadedMethods manager) (M.insert "counted" counted))
            let db = ldDatabase loaded
                carries other = do
                    aside <- asideFor manager "model" loaded{ldDatabase = other}
                    carryTables manager aside "model" (CollectionName "counted")
            length (dbBioFlows (ldDatabase held)) `shouldSatisfy` (< length (dbBioFlows db))
            carries db{dbActivities = mempty} `shouldReturn` True
            carries (ldDatabase held){dbSynonymDB = dbSynonymDB db, dbUnits = dbUnits db, dbDependsOn = dbDependsOn db} `shouldReturn` False
            carries db{dbUnits = M.empty} `shouldReturn` False
            carries db{dbDependsOn = "clothes" : dbDependsOn db} `shouldReturn` False
            carries db{dbSynonymDB = Nothing} `shouldReturn` False

    it "names the processes written by hand that buy from one that changes" $
        withCreated apart $ \manager _ -> do
            writeModel manager
            void (built . first refusalMessage =<< writeActivities manager "model" noOrigin nothingStated CreateActivities [spinning])
            trial <- trying manager (changed "chain.csv" "IN,1700" "IN,2550" sentFiles)
            [(processName (rowActivity (cnProcess one)), cnBuysFrom one) | one <- tlConsumers trial] `shouldBe` [("Spinning (IN)", minted "ginning" "IN organic")]

    it "scores what a loaded database that buys from this one would refuse to write, and says that refusal" $
        withCreated apart $ \manager created -> do
            writeModel manager
            atomically (modifyTVar' (dmLoadedDbs manager) (M.insert "clothes" created{ldDatabase = homeDb{dbDependsOn = ["model"]}}))
            trial <- trying manager (changed "chain.csv" "IN,1700" "IN,2550" sentFiles)
            tlRefusals trial `shouldBe` ["Cannot edit model: still required by clothes. Unload dependents first."]
            sheet <- either (fail . T.unpack . refusalMessage) pure =<< recipesSheet manager "model" (filesAlone (M.map Just (changed "chain.csv" "IN,1700" "IN,2550" sentFiles)))
            shRefusals sheet `shouldBe` tlRefusals trial
            length (tlProcesses trial) `shouldBe` 2

    it "gives the lines of a database that takes no write, and says that refusal" $
        withCreated apart $ \manager _ -> do
            writeModel manager
            atomically (modifyTVar' (dmLoadedDbs manager) (M.adjust (\held -> held{ldConfig = (ldConfig held){dcIsUploaded = False}}) "model"))
            sheet <- either (fail . T.unpack . refusalMessage) pure =<< recipesSheet manager "model" (filesAlone M.empty)
            M.null (shVariants sheet) `shouldBe` False
            shRefusals sheet `shouldBe` [refusalMessage (NotWritable "model")]

    it "changes nothing when the files are the ones written" $
        withCreated apart $ \manager _ -> do
            writeModel manager
            trial <- trying manager sentFiles
            (length (tlProcesses trial), tlUnchanged trial, tlRefusals trial) `shouldBe` (0, 3, [])

    it "refuses a database it cannot write in, files that mean nothing, and more processes than the engine scores at once" $
        withCreated apart $ \manager _ -> do
            writeModel manager
            let asking = asked (changed "chain.csv" "IN,1700" "IN,2550" sentFiles)
                refused what = either refusalOf (const "tried") <$> tryModel manager what
            refused asking{taDatabase = "nowhere"} >>= (`shouldBe` "not loaded: nowhere")
            refused asking{taDatabase = "background"} >>= (`shouldBe` "not writable: background")
            refused asking{taSent = filesAlone (M.singleton "farm.toml" (Just "name = "))} >>= (`shouldSatisfy` T.isPrefixOf "malformed: ")
            refused asking{taLimit = \n -> if n > 1 then Just (T.pack (show n) <> " processes") else Nothing} >>= (`shouldBe` "too many: 2 processes")
  where
    oneMore, oneMoreElsewhere, withMethane :: M.Map FileName Text
    oneMore = adding "IN modern" "IN"
    oneMoreElsewhere = adding "FR modern" "FR"
    withMethane =
        M.adjust (<> T.unlines ["", "[[emissions]]", "line   = \"methane\"", "flow   = \"common.methane\"", "amount = \"1 / yield\"", "unit   = \"kg\""]) "farm.toml" $
            M.adjust (<> "methane,Methane,air,,kg,,,burnt in the field\n") "flows.csv" $
                changed "common.csv" "lorry,lpg_heat,n2o\nlorry,lpg_heat,n2o" "lorry,lpg_heat,n2o,methane\nlorry,lpg_heat,n2o,methane" sentFiles

    -- As many ovens as asked, that all read one cell.
    ovens :: Int -> M.Map FileName Text
    ovens count =
        M.fromList
            [ ("oven.csv", T.unlines ("oven,size" : [T.pack (show one) <> "," <> T.pack (show one) | one <- [1 .. count]]))
            , ("gas.csv", "per_size,n2o\n0.5,n2o\n")
            , ("flows.csv", n2oFlow)
            , ("oven.toml", T.unlines ["name     = \"Baking\"", "variants = \"oven\"", "process  = \"baking, oven {oven}\"", "place    = \"IN\"", "product  = { name = \"bread\", amount = 1, unit = \"kg\" }", "", "[[emissions]]", "line   = \"n2o\"", "flow   = \"gas.n2o\"", "amount = \"size * gas.per_size\"", "unit   = \"kg\""])
            ]

    -- Two mills, each grinding with a part of what the other makes.
    mills :: M.Map FileName Text
    mills =
        M.fromList
            [ ("mill.csv", "mill,other,share,burnt,n2o\nnorth,south,0.2,1,n2o\nsouth,north,0.1,2,n2o\n")
            , ("flows.csv", n2oFlow)
            , ("mill.toml", T.unlines ["name     = \"Milling\"", "variants = \"mill\"", "process  = \"milling, {mill}\"", "place    = \"IN\"", "product  = { name = \"flour\", amount = 1, unit = \"kg\" }", "", "[[inputs]]", "line   = \"flour\"", "recipe = \"mill\"", "variant = \"other\"", "amount = \"share\"", "unit   = \"kg\"", "", "[[emissions]]", "line   = \"n2o\"", "flow   = \"n2o\"", "amount = \"burnt\"", "unit   = \"kg\""])
            ]

    n2oFlow :: Text
    n2oFlow = "flows,name,compartment,subcompartment,unit,cas,id,new\nn2o,Dinitrogen monoxide,air,,kg,,,\n"

    adding :: Text -> Text -> M.Map FileName Text
    adding chain place =
        M.adjust (<> "3," <> chain <> ",compost,2000\n") "fertiliser_use.csv" $
            M.adjust (<> chain <> "," <> place <> ",2100,0.01,340,560,1.60,0.25,180,0,30\n") "chain.csv" sentFiles

    spinning :: AuthoredActivity
    spinning =
        AuthoredActivity
            { aaName = "Spinning"
            , aaLocation = "IN"
            , aaDescription = []
            , aaProducts = OneProduct (made "yarn" 1)
            , aaExchanges = [AuthoredLine AuthoredTechInput{atiProvider = processRefText (minted "ginning" "IN organic"), atiAmount = 1.1, atiUnit = Just "kg", atiComment = Nothing, atiSpread = Nothing} FromCall]
            , aaEntries = []
            }

    refusalOf :: TrialRefusal -> Text
    refusalOf = \case
        TooMany why -> "too many: " <> why
        NothingToTry why -> case refusalMessage why of
            said
                | "nowhere" `T.isInfixOf` said -> "not loaded: nowhere"
                | "background is a database this engine reads" `T.isPrefixOf` said -> "not writable: background"
                | otherwise -> "malformed: " <> said

{- | Try these files on a model of the first ones, then write them: every
process the trial scores must score the same once written, every other keep its
score, and none that changed be left unsaid. What the trial said of each is
given.
-}
sameAsWritten :: MethodCollection -> M.Map FileName Text -> M.Map FileName Text -> IO [(Text, Text)]
sameAsWritten collection first' second' = withCreated apart (\manager _ -> sameAsWrittenIn manager collection first' second')

-- | The same, in an engine made ready by the caller.
sameAsWrittenIn :: DatabaseManager -> MethodCollection -> M.Map FileName Text -> M.Map FileName Text -> IO [(Text, Text)]
sameAsWrittenIn manager collection first' second' = do
    writing manager first'
    before <- byRef <$> scoresUnder collection manager "model"
    trial <- trying manager second'
    tlRefusals trial `shouldBe` []
    writing manager second'
    after <- byRef <$> scoresUnder collection manager "model"
    [(tpProcess one, score) | one <- tlProcesses trial, Just computed <- [beforeOf (tpFate one)], Right score <- [scoreIn computed]]
        `shouldBeNear` [one | one@(ref, _) <- before, ref `elem` map tpProcess (tlProcesses trial)]
    [(tpProcess one, score) | one <- tlProcesses trial, Just computed <- [afterOf (tpFate one)], Right score <- [scoreIn computed]]
        `shouldBeNear` [one | one@(ref, _) <- after, ref `elem` map tpProcess (tlProcesses trial)]
    let untold = filter ((`notElem` map tpProcess (tlProcesses trial)) . fst)
    untold after `shouldBeNear` untold before
    pure (sort [(recipe <> " for " <> key, called (tpFate one)) | one <- tlProcesses trial, let Variant (RecipeName recipe) (RowKey key) = tpVariant one])
  where
    called :: Fate -> Text
    called = \case
        Appears _ -> "appears"
        Leaves _ -> "leaves"
        Changes _ _ -> "changes"
        Stops _ _ -> "stops"

beforeOf, afterOf :: Fate -> Maybe Computed
beforeOf = \case
    Appears _ -> Nothing
    Leaves computed -> Just computed
    Changes computed _ -> Just computed
    Stops computed _ -> Just computed
afterOf = \case
    Appears computed -> Just computed
    Leaves _ -> Nothing
    Changes _ computed -> Just computed
    Stops _ _ -> Nothing

-- | The one score of a process, under the one method asked.
scoreIn :: Computed -> Either Text Double
scoreIn computed =
    cpScores computed >>= \case
        [one] -> tvScore <$> tsScore one
        several -> Left (T.pack (show (length several)) <> " scores")

byRef :: [((ProcessRef, Activity), Double)] -> [(ProcessRef, Double)]
byRef = map (first fst)

writing :: DatabaseManager -> M.Map FileName Text -> IO ()
writing manager files = built . first refusalMessage . void =<< writeRecipes manager "model" noOrigin RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just files)}

trying :: DatabaseManager -> M.Map FileName Text -> IO Trial
trying manager files = do
    atomically (modifyTVar' (dmLoadedMethods manager) (M.insertWith (\_ held -> held) "counted" counted))
    methods <- maybe [] mcMethods . M.lookup "counted" <$> readTVarIO (dmLoadedMethods manager)
    tryModel manager (asked files){taMethods = methods} >>= \case
        Right trial -> pure trial
        Left (TooMany why) -> fail (T.unpack why)
        Left (NothingToTry why) -> fail (T.unpack (refusalMessage why))

asked :: M.Map FileName Text -> TrialAsked
asked files = TrialAsked{taDatabase = "model", taSent = filesAlone (M.map Just files), taCollection = CollectionName "counted", taMethods = mcMethods counted, taLimit = const Nothing}

-- | One method that counts the methane too, under its name. Its factor by place is what makes a flow its tables do not know count for zero.
inBothGases :: MethodCollection
inBothGases = counted{mcMethods = [methodNamed 1 "Climate change" "kg CO2 eq" (n2o warming Nothing <> n2o 3 (Just "IN") <> [(carbonDioxideIn "kg" 28){mcfFlowName = "Methane"}])]}

-- | One method whose factor depends on where it is emitted.
byPlace :: MethodCollection
byPlace = MethodCollection [methodNamed 1 "Climate change" "kg CO2 eq" (concat [n2o value place | (value, place) <- [(1, Nothing), (3, Just "IN"), (7, Just "TR"), (31, Just "FR")]])] [] [] noFlowUnits noPackageFlows

n2o :: Double -> Maybe Text -> [MethodCF]
n2o value place = [(carbonDioxideIn "kg" value){mcfFlowRef = n2oId, mcfFlowName = "Dinitrogen monoxide", mcfConsumerLocation = place}]

-- | Every file of the engine's folder, with what it holds.
onDisk :: IO [(FilePath, BS.ByteString)]
onDisk = do
    root <- getEnv "VOLCA_DATA_DIR"
    traverse (\file -> (,) file <$> BS.readFile file) . sort =<< listDirectoryRecursive root
