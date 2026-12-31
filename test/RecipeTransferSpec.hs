{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Processes that change sides: written by hand, then made by a process model,
and made by one, then left as if written by hand.
-}
module RecipeTransferSpec (spec, handWritten, sending, trying) where

import Control.Monad (forM_, void)
import Data.Aeson (Value, decodeStrict, eitherDecodeStrict, parseJSON, toJSON)
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Store as Store
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified Data.UUID as UUID
import Test.Hspec

import CrossDBRegionalLCIAFixture (mkUUID)
import Data.JournalFile (noOrigin)
import Database.Author
import Database.Block (heldRows, productKey)
import Database.Edit (RecipesSent (..), WriteRefusal, WriteVerb (..), databaseHistory, refusalMessage, writeActivities, writeRecipes)
import Database.History (Carried (..), HistoryLine (..), Journal (..))
import Database.Journal
import Database.KeptProcess
import Database.Line (ProcessTexts (..), Quantity (..))
import Database.Loader (lostDemands)
import Database.Manager (CollectionName (..), DatabaseManager, DependencyEdit (..), addDependencyToStaged, finalizeDatabase)
import Database.Rebuild (Moved (..), RecipesWritten (..), Transfer (..), onlyWritten)
import Database.Recipe (Described (..), described)
import Database.RecipeFile (FileName, SupplierHome (..), Taken (..), Variant (..))
import Database.RecipeWrite (RecipesAsked (..), RecipesReport (..), filesAlone)
import RecipeFixture
import RecipeTrial
import Types

spec :: Spec
spec = describe "RecipeTransfer" $ do
    processSpec
    journalSpec
    keepSpec
    takeOverSpec

processSpec :: Spec
processSpec = describe "a process taken out of its model" $ do
    it "is the one the model made, whatever variant" $ do
        db <- built (modelDb (madeOf chainFiles mintedMade))
        forM_ mintedMade $ \(variant, ref) -> do
            act <- heldAt ref db
            kept <- built (textsOf variant db >>= (`keptProcess` act))
            again <- built (keptActivity db ref kept)
            Store.encode again `shouldBe` Store.encode act

    it "is refused when the database lacks a flow or a unit it uses, which is named" $ do
        db <- built (modelDb (madeOf chainFiles mintedMade))
        kept <- built (keptProcess (ProcessTexts "Farm" "IN" [] []) =<< maybe (Left "no farm") Right (activityAt (minted "farm" "IN organic") db))
        void (keptActivity db{dbBioFlows = M.empty} (minted "farm" "IN organic") kept)
            `shouldBe` Left ("this database has no flow " <> UUID.toText n2oId <> ", which Farm uses")

journalSpec :: Spec
journalSpec = describe "the line of a write that moves processes" $ do
    it "reads back what it wrote, every kind of line" $
        parseEither parseJSON (toJSON (event (RecipesTransferred moving))) `shouldBe` Right (event (RecipesTransferred moving))

    it "is spelled this way" $
        Just (toJSON (event (RecipesTransferred moving))) `shouldBe` (decodeStrict movingJSON :: Maybe Value)

    it "is the line of a plain write when nothing moves" $
        recipesOp (onlyWritten firstWrite) `shouldBe` RecipesChanged firstWrite

    it "is refused when it names no process, or one on both sides" $ do
        let reading said = parseEither parseJSON said :: Either String JournalEvent
            twice = T.replace (processRefText compostRef) (processRefText gridInRef) (decodeUtf8 movingJSON)
        reading (toJSON (event (RecipesTransferred moving{tnMoved = M.empty}))) `shouldSatisfy` isLeft
        (reading =<< eitherDecodeStrict (encodeUtf8 twice)) `shouldSatisfy` isLeft

    it "refuses a process that is not on the side it leaves, or not on the other one after" $ do
        let farm = minted "farm" "IN organic"
            gone = (rewriting withoutOrganic){rwMade = M.fromList [(Variant "farm" "IN organic", Nothing), (Variant "ginning" "IN organic", Nothing)]}
            left = KeptProcess (ProcessTexts "Farm" "IN" [] []) 1 (unitIdOf "kg") []
            outcome transfer = first (T.drop (T.length "journal event 2 (transfer): ")) (void (replayJournal (judgedIn emptyDb) (map event [RecipesChanged firstWrite, RecipesTransferred transfer])))
        outcome (onlyWritten (rewriting chainFiles)){tnMoved = M.singleton farm TakenOver} `shouldBe` Left (processRefText farm <> " is not written by hand")
        outcome (onlyWritten (rewriting chainFiles)){tnMoved = M.singleton farm (KeptOut left)} `shouldBe` Left (processRefText farm <> " is still made by the process model")
        outcome (onlyWritten gone){tnMoved = M.singleton diggerRef (KeptOut left)} `shouldBe` Left (processRefText diggerRef <> " was not made by the process model")
        outcome (onlyWritten gone){tnMoved = M.singleton farm (KeptOut left)} `shouldBe` Right ()

keepSpec :: Spec
keepSpec = describe "keep" $ do
    it "leaves a process with its identifier, its lines and what buys it, whatever becomes of the model" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            writes manager (changed "chain.csv" "IN,1700" "IN,2550" chainFiles)
            handWritten manager [weaving ginningIn]
            before <- heldModel manager
            told <- sending manager (filesAlone (M.map Just withoutOrganic)){raKeep = map processRefText [farmIn, ginningIn]}
            (M.elems (rtKept told), rtRemoved told, rtMade told) `shouldBe` ([farmIn, ginningIn], M.empty, M.empty)
            after <- heldModel manager
            keysOf after `shouldBe` keysOf before
            M.keysSet (variantsMade after) `shouldBe` S.singleton (Variant "farm" "TR conventional")
            forM_ [farmIn, ginningIn] $ \ref -> do
                linesOf ref after `shouldBe` linesOf ref before
                named after ref `shouldBe` named before ref
            writes manager (changed "chain.csv" "TR,3800" "TR,1900" withoutOrganic)
            live <- heldModel manager
            linesOf farmIn live `shouldBe` linesOf farmIn before
            reloaded manager >>= (`shouldBeAs` live)

    it "leaves a process that is corrected by hand afterwards" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            _ <- sending manager keepingBoth
            answered <- writeActivities manager "model" noOrigin nothingStated (ReplaceActivity (processRefText farmIn)) [byHand{aaDescription = ["Measured again."]}]
            first refusalMessage (void answered) `shouldBe` Right ()
            live <- heldModel manager
            activityDescription <$> activityAt farmIn live `shouldBe` Just ["Measured again."]
            reloaded manager >>= (`shouldBeAs` live)

    it "lets one leave alone when what bought it names it, in the same write" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            before <- heldModel manager
            let bought = "farm_in,,,,,," <> processRefText farmIn <> ",,\n"
                ginningAlone =
                    M.adjust (<> bought) "suppliers.csv"
                        . changed "ginning.toml" "recipe = \"farm\"" "supplier = \"common.farm\""
                        . M.insert "common.csv" "lorry,lpg_heat,farm\nlorry,lpg_heat,farm_in\n"
                        . changed "chain.csv" "ef_n2o,fibre" "fibre"
                        . changed "chain.csv" "IN,1700,0.01," "IN,"
                        . changed "chain.csv" "TR,3800,0.01," "TR,"
                        . changed "chain.csv" "yield," ""
                        . M.filterWithKey (\name _ -> name `notElem` ["farm.toml", "fertiliser.csv", "fertiliser_use.csv", "flows.csv"])
                        $ M.adjust (T.unlines . filter (not . (`elem` ["compost", "urea"]) . T.takeWhile (/= ',')) . T.lines) "suppliers.csv" chainFiles
                gone = M.fromList [(name, Nothing) | name <- ["farm.toml", "fertiliser.csv", "fertiliser_use.csv", "flows.csv"]]
            told <- sending manager (filesAlone (M.map Just ginningAlone <> gone)){raKeep = [processRefText farmIn]}
            (M.elems (rtKept told), M.elems (rtRemoved told)) `shouldBe` ([farmIn], [minted "farm" "TR conventional"])
            live <- heldModel manager
            linesOf ginningIn live `shouldBe` linesOf ginningIn before
            linesOf farmIn live `shouldBe` linesOf farmIn before
            reloaded manager >>= (`shouldBeAs` live)

    it "refuses to keep the buyer alone, naming the supplier to keep with it" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            refused manager (filesAlone (M.map Just withoutOrganic)){raKeep = [processRefText ginningIn]}
                `shouldReturn` ["the recipe farm for IN organic cannot be removed or renamed: what it makes is bought by cotton fibre production, ginning, IN organic (IN); to leave it there as a process written by hand, keep " <> processRefText farmIn]

    it "refuses one that the model still makes, one written by hand, and one that is not there" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            handWritten manager [weaving ginningIn]
            let weavingRef = ProcessRef (authoredActivityUUID "Weaving" "FR") (authoredProductUUID "Weaving" "kg")
                keeping ref = (filesAlone (M.map Just chainFiles)){raKeep = [processRefText ref]}
            refused manager (keeping farmIn) `shouldReturn` ["keep " <> processRefText farmIn <> ": the model still makes this process after the write, so it stays the model's: seed cotton production, IN organic (IN)"]
            refused manager (keeping weavingRef) `shouldReturn` ["keep " <> processRefText weavingRef <> ": no variant of the model makes it: it is there already as it was written"]
            refused manager (keeping diggerRef) `shouldReturn` ["keep " <> processRefText diggerRef <> ": this database holds no such process"]

    it "keeps what a process buys from a database that is gone, before or after, and finds it again when it comes back" $
        forM_ [(sending' keepingBoth, withoutBackground), (withoutBackground, sending' keepingBoth)] $ \(once, next) ->
            withEmptyModel $ \manager -> do
                writes manager sentFiles
                linked <- heldModel manager
                once manager
                next manager
                alone <- reloaded manager
                keysOf alone `shouldBe` keysOf linked
                forM_ [farmIn, ginningIn] $ \ref -> linesOf ref alone `shouldBe` linesOf ref linked
                length (lostDemands alone) `shouldSatisfy` (> 0)
                (void <$> addDependencyToStaged manager (DependencyEdit "model" "background")) `shouldReturn` Right ()
                (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()
                again <- heldModel manager
                lostDemands again `shouldBe` []
                S.fromList (dbCrossDBLinks again) `shouldBe` S.fromList (dbCrossDBLinks linked)

    it "leaves the process of the former name beside the one the model makes under the new name" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            before <- heldModel manager
            told <- sending manager (filesAlone (M.map Just (changed "farm.toml" "seed cotton production" "seed cotton growing" chainFiles))){raKeep = [processRefText farmIn]}
            (M.elems (rtKept told), M.keys (rtMade told), M.elems (rtRemoved told)) `shouldBe` ([farmIn], [Variant "farm" "IN organic", Variant "farm" "TR conventional"], [minted "farm" "TR conventional"])
            live <- heldModel manager
            linesOf farmIn live `shouldBe` linesOf farmIn before
            reloaded manager >>= (`shouldBeAs` live)
  where
    sending' :: RecipesAsked -> DatabaseManager -> IO ()
    sending' asked manager = void (sending manager asked)

takeOverSpec :: Spec
takeOverSpec = describe "take_over" $ do
    it "gives back to the model what it had left, and the database is as before" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            before <- heldModel manager
            _ <- sending manager keepingBoth
            told <- sending manager takingBoth
            (M.elems (rtTaken told), rtMade told, rtWarnings told) `shouldBe` ([farmIn, ginningIn], M.empty, [])
            live <- heldModel manager
            live `shouldHoldAs` before
            reloaded manager >>= (`shouldBeAs` live)

    it "is what the refusal says to do, and keeps the identifier and the buyers" $
        withEmptyModel $ \manager -> do
            handWritten manager [byHand]
            handWritten manager [weaving farmIn]
            asIs <- refused manager (filesAlone (M.map Just sentFiles))
            asIs `shouldBe` ["seed cotton production, IN organic (IN) and the recipe farm for IN organic have one identifier: for the model to make this process from now on, take over " <> processRefText farmIn]
            told <- sending manager (filesAlone (M.map Just sentFiles)){raTakeOver = [processRefText farmIn]}
            (M.elems (rtTaken told), M.elems (rtMade told)) `shouldBe` ([farmIn], [minted "farm" "TR conventional", ginningIn])
            rtWarnings told `shouldBe` ["seed cotton production, IN organic (IN) is made by the model from now on, which does not state the description and the comments of its lines it had"]
            live <- heldModel manager
            linesOf farmIn live `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
            length (filter ((== Just (prActivity farmIn)) . statedSupplier) (inputsOf (ProcessRef (authoredActivityUUID "Weaving" "FR") (authoredProductUUID "Weaving" "kg")) live)) `shouldBe` 1
            reloaded manager >>= (`shouldBeAs` live)

    it "says that the price and the masses its author gave of the product are not in the model" $
        withEmptyModel $ \manager -> do
            let weighed = (made "seed cotton" 1){apDryMass = Just (StatedAmount "kg" 0.9), apPrice = Just (AuthoredPrice{aqAmount = 2, aqCurrency = "EUR", aqPer = Nothing})}
            handWritten manager [byHand{aaProducts = OneProduct weighed, aaDescription = []}]
            told <- sending manager (filesAlone (M.map Just sentFiles)){raTakeOver = [processRefText farmIn]}
            rtWarnings told `shouldBe` ["seed cotton production, IN organic (IN) is made by the model from now on, which does not state the price and the masses of its product and the comments of its lines it had"]

    it "refuses one that no variant makes, one already made, one of several products, and one that is not there" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            let press = byHand{aaName = "Press", aaProducts = SharedByShares (AtLeastTwo (SharedProduct (made "compost" 2) 40) (SharedProduct (made "oil" 1) 60) [])}
                weavingRef = ProcessRef (authoredActivityUUID "Weaving" "FR") (authoredProductUUID "Weaving" "kg")
                taking ref = (filesAlone M.empty){raTakeOver = [processRefText ref]}
            handWritten manager [weaving ginningIn, press]
            refused manager (taking weavingRef) `shouldReturn` ["take over " <> processRefText weavingRef <> ": no variant of the model makes a process of this name, this place, this product and this unit: Weaving (FR)"]
            refused manager (taking farmIn) `shouldReturn` ["take over " <> processRefText farmIn <> ": the recipe farm for IN organic makes it already"]
            refused manager (taking (pressed "oil")) `shouldReturn` ["take over " <> processRefText (pressed "oil") <> ": a process of several products is not made by a model"]
            refused manager (taking diggerRef) `shouldReturn` ["take over " <> processRefText diggerRef <> ": this database holds no such process"]

    it "refuses to take over a process that a check of the model holds back" $
        withEmptyModel $ \manager -> do
            handWritten manager [byHand]
            let checked = M.adjust (<> "\n[[checks]]\ncheck = \"yield\"\nname = \"Yield\"\nleft = \"yield\"\nright = 3800\nwithin = 5\n") "farm.toml" sentFiles
            whys <- refused manager (filesAlone (M.map Just checked)){raTakeOver = [processRefText farmIn]}
            whys `shouldSatisfy` any ("1700 where 3800 is expected" `T.isInfixOf`)
            fmap activityDescription . activityAt farmIn <$> heldModel manager `shouldReturn` Just ["Measured."]

    it "changes nothing when it is tried on processes that hold the same lines" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            _ <- sending manager keepingBoth
            trial <- trying manager takingBoth
            (length (tlProcesses trial), length (tlConsumers trial), tlRefusals trial) `shouldBe` (0, 0, [])
            M.elems (rtTaken (tlReport trial)) `shouldBe` [farmIn, ginningIn]

    it "sees no change in the same amounts written in another unit, or on two lines" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            _ <- sending manager keepingBoth
            ginning <- heldAt ginningIn =<< heldModel manager
            let input ref amount unit = AuthoredLine AuthoredTechInput{atiProvider = processRefText ref, atiAmount = amount, atiUnit = unit, atiComment = Nothing, atiSpread = Nothing} FromCall
                fromFarm = sum [exchangeAmount one | one <- exchanges ginning, statedSupplier one == Just (prActivity farmIn)]
                others = [input (ProcessRef supplier (exchangeFlowId one)) (exchangeAmount one) Nothing | one <- exchanges ginning, not (exchangeIsReference one), Just supplier <- [statedSupplier one], supplier /= prActivity farmIn]
                rewritten farmLines = first refusalMessage . void <$> writeActivities manager "model" noOrigin nothingStated (ReplaceActivity (processRefText ginningIn)) [byHand{aaName = "cotton fibre production, ginning, IN organic", aaDescription = [], aaProducts = OneProduct (made "cotton fibre" 1), aaExchanges = others <> farmLines}]
            rewritten [input farmIn (fromFarm / 4000) (Just "t"), input farmIn (fromFarm * 3 / 4) (Just "kg")] `shouldReturn` Right ()
            same <- trying manager takingBoth
            (map tpProcess (tlProcesses same), tlRefusals same) `shouldBe` ([], [])
            rewritten [input farmIn (fromFarm / 1000) (Just "kg")] `shouldReturn` Right ()
            other <- trying manager takingBoth
            map tpProcess (tlProcesses other) `shouldBe` [ginningIn]

    it "is not a change when a process is only kept" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            trial <- trying manager keepingBoth
            (length (tlProcesses trial), tlRefusals trial) `shouldBe` (0, [])

    it "is said in the history of the database, with the processes named" $
        withEmptyModel $ \manager -> do
            writes manager sentFiles
            _ <- sending manager keepingBoth
            _ <- sending manager takingBoth
            told <- T.unpack . T.unlines <$> historyLines manager
            forM_ ["Kept \"seed cotton production, IN organic\" (IN) as a process written by hand", "Took over \"seed cotton production, IN organic\" (IN), written by hand before"] $ \said ->
                told `shouldSatisfy` (said `isInfixOf`)
            told `shouldNotSatisfy` ("Removed 2" `isInfixOf`)

farmIn, ginningIn :: ProcessRef
farmIn = minted "farm" "IN organic"
ginningIn = minted "ginning" "IN organic"

keepingBoth, takingBoth :: RecipesAsked
keepingBoth = (filesAlone (M.map Just withoutOrganic)){raKeep = map processRefText [farmIn, ginningIn]}
takingBoth = (filesAlone (M.map Just chainFiles)){raTakeOver = map processRefText [farmIn, ginningIn]}

-- | The farm of one chain as its author wrote it, with a comment and a yield of its own.
byHand :: AuthoredActivity
byHand =
    AuthoredActivity
        { aaName = "seed cotton production, IN organic"
        , aaLocation = "IN"
        , aaDescription = ["Measured."]
        , aaProducts = OneProduct (made "seed cotton" 1)
        , aaExchanges = [AuthoredLine AuthoredTechInput{atiProvider = processRefText compostRef, atiAmount = 3, atiUnit = Nothing, atiComment = Just "Farm records.", atiSpread = Nothing} FromCall]
        , aaEntries = []
        }

weaving :: ProcessRef -> AuthoredActivity
weaving supplier = byHand{aaName = "Weaving", aaLocation = "FR", aaDescription = [], aaProducts = OneProduct (made "Weaving" 1), aaExchanges = [AuthoredLine AuthoredTechInput{atiProvider = processRefText supplier, atiAmount = 1.1, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing} FromCall]}

handWritten :: DatabaseManager -> [AuthoredActivity] -> Expectation
handWritten manager acts = do
    answered <- writeActivities manager "model" noOrigin nothingStated CreateActivities acts
    first refusalMessage (void answered) `shouldBe` Right ()

asking :: DatabaseManager -> RecipesAsked -> IO (Either WriteRefusal RecipesReport)
asking manager sent = writeRecipes manager "model" noOrigin RecipesSent{stStated = nothingStated, stAsked = sent}

sending :: DatabaseManager -> RecipesAsked -> IO RecipesReport
sending manager sent = built . first refusalMessage =<< asking manager sent

writes :: DatabaseManager -> M.Map FileName Text -> IO ()
writes manager = void . sending manager . filesAlone . M.map Just

refused :: DatabaseManager -> RecipesAsked -> IO [Text]
refused manager sent = either (T.lines . refusalMessage) (const []) <$> asking manager sent

trying :: DatabaseManager -> RecipesAsked -> IO Trial
trying manager sent =
    tryModel manager TrialAsked{taDatabase = "model", taSent = sent, taCollection = CollectionName "none", taMethods = [], taLimit = const Nothing} >>= \case
        Right trial -> pure trial
        Left (TooMany why) -> fail (T.unpack why)
        Left (NothingToTry why) -> fail (T.unpack (refusalMessage why))

historyLines :: DatabaseManager -> IO [Text]
historyLines manager = concatMap (\line -> hlSummary line : hlDetails line) . journalLines . carriedOwn <$> (built =<< databaseHistory manager "model")

activityAt :: ProcessRef -> Database -> Maybe Activity
activityAt ref db = M.lookup (productKey ref) (heldRows db)

heldAt :: ProcessRef -> Database -> IO Activity
heldAt ref = maybe (fail (T.unpack (processRefText ref) <> " is not there")) pure . activityAt ref

variantsMade :: Database -> M.Map Variant ProcessRef
variantsMade = M.fromList . madeVariants . dbRecipes

named :: Database -> ProcessRef -> Maybe (Text, Text)
named db ref = (\act -> (activityName act, activityLocation act)) <$> activityAt ref db

textsOf :: Variant -> Database -> Either Text ProcessTexts
textsOf variant db = case M.lookup variant (described (rsBook (dbRecipes db))) of
    Just (Right texts) -> Right (dsTexts texts)
    _ -> Left "the model does not describe it"

event :: JournalOp -> JournalEvent
event = Entry "2026-08-03T09:12:41Z" Nothing Nothing . Change nothingStated

-- | One process taken over, and one kept that has a line of each kind.
moving :: Transfer
moving =
    Transfer
        { tnWritten = RecipesWritten{rwFiles = M.fromList [("farm.toml", Nothing)], rwFlows = mempty, rwMade = M.fromList [(Variant "farm" "TR", Just compostRef), (Variant "farm" "IN", Nothing)]}
        , tnMoved =
            M.insert compostRef TakenOver . M.singleton gridInRef $
                KeptOut
                    KeptProcess
                        { kpTexts = ProcessTexts{ptName = "Farm", ptPlace = "IN", ptDescription = ["In a dry year."], ptEntries = []}
                        , kpAmount = 2
                        , kpUnit = mkUUID 9
                        , kpLines =
                            [ KeptSupply AsInput (In "background") ureaRef (Quantity 0.5 (mkUUID 9) (Just "Spread twice."))
                            , KeptSupply AsWaste Here lorryRef (Quantity 3 (mkUUID 9) Nothing)
                            , KeptFlow Emission (mkUUID 3) 0.25 Nothing
                            , KeptFlow Resource (mkUUID 4) 8 (Just "From the well.")
                            ]
                        }
        }

movingJSON :: BS.ByteString
movingJSON =
    BS.concat
        [ "{\"v\":1,\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"transfer\","
        , "\"files\":{\"farm.toml\":null},"
        , "\"made\":{\"farm\":{\"TR\":\"" <> ref compostRef <> "\",\"IN\":null}},"
        , "\"taken\":[\"" <> ref compostRef <> "\"],"
        , "\"kept\":[{\"process\":\"" <> ref gridInRef <> "\",\"name\":\"Farm\",\"location\":\"IN\",\"description\":[\"In a dry year.\"],\"amount\":2,\"unit\":\"" <> uuid 9 <> "\",\"lines\":["
        , "{\"input\":\"" <> ref ureaRef <> "\",\"database\":\"background\",\"amount\":0.5,\"unit\":\"" <> uuid 9 <> "\",\"comment\":\"Spread twice.\"},"
        , "{\"waste\":\"" <> ref lorryRef <> "\",\"amount\":3,\"unit\":\"" <> uuid 9 <> "\"},"
        , "{\"flow\":\"" <> uuid 3 <> "\",\"direction\":\"emission\",\"amount\":0.25},"
        , "{\"flow\":\"" <> uuid 4 <> "\",\"direction\":\"resource\",\"amount\":8,\"comment\":\"From the well.\"}]}]}"
        ]
  where
    ref :: ProcessRef -> BS.ByteString
    ref = encodeUtf8 . processRefText

    uuid :: Integer -> BS.ByteString
    uuid = encodeUtf8 . UUID.toText . mkUUID
