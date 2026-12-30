{-# LANGUAGE OverloadedStrings #-}

{- | A process model kept by the journal of its database: what a line says, and
the database a replay gives.
-}
module RecipeJournalSpec (spec) where

import Control.Monad (foldM, forM_, void)
import Data.Aeson (Value, decodeStrict, parseJSON, toJSON)
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import CrossDBRegionalLCIAFixture (mkUUID)
import Data.JournalFile (noOrigin)
import Database.Author
import Database.Journal
import Database.Loader (lostDemands)
import Database.Rebuild (AdoptedFlows (..), RecipesWritten (..))
import Database.RecipeFile (FileName, Variant (..), judge)
import RecipeFixture
import SubstanceRegistry (Cas (..), readCas)
import TestHelpers (createdAs)
import Types
import UnitConversion (buildFromCSV)

spec :: Spec
spec = describe "RecipeJournal" $ do
    describe "the line of a write" $ do
        it "reads back what it wrote, flows and all" $ do
            let line = event (RecipesChanged everyFlow)
            parseEither parseJSON (toJSON line) `shouldBe` Right line

        it "is spelled this way" $
            Just (toJSON (event (RecipesChanged everyFlow))) `shouldBe` (decodeStrict everyFlowJSON :: Maybe Value)

        it "says nothing of what a write did not bring" $
            Just (toJSON (event (RecipesChanged (RecipesWritten M.empty mempty M.empty)))) `shouldBe` (decodeStrict "{\"v\":1,\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"recipes\",\"files\":{},\"made\":{}}" :: Maybe Value)

    describe "a replay" $ do
        it "applies consecutive writes as one, and names them all when they fail" $ do
            let writes = event (RecipesChanged firstWrite) : replicate 49 (event (RecipesChanged (rewriting chainFiles)))
            outcome (writes <> [event (RecipesChanged (rewriting yieldEmptied))])
                `shouldBe` Left "journal events 1 to 51 (recipes): chain.csv, IN organic: yield is empty"

        it "forgets a write that another one corrects right after" $
            outcome [event (RecipesChanged firstWrite), event (RecipesChanged (rewriting yieldEmptied)), event (RecipesChanged (rewriting chainFiles))]
                `shouldBe` Right ()

        it "stops a run of writes at the edit of a written process" $ do
            let correcting amount = Edited wellKey [EditLine (SetAmount (SelectBiosphere n2oId) amount FromCall KeepSpread) 1 PriorUnknown]
                history = [RecipesChanged firstWrite, drilling, RecipesChanged (rewriting chainFiles), correcting 0.3, RecipesChanged (rewriting (changed "chain.csv" "IN,1700" "IN,3400" chainFiles))]
            db <- built (replayJournal (judgedIn emptyDb) (map event history))
            linesOf wellRef db `shouldBeNear` [(n2oId, 0.3)]
            linesOf (minted "farm" "IN organic") db `shouldBeNear` [(prActivity compostRef, 5000 / 3400), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 3400)]
            outcome (map event (take 4 history) <> [event (RecipesChanged (rewriting yieldEmptied))])
                `shouldBe` Left "journal event 5 (recipes): chain.csv, IN organic: yield is empty"

        it "gives the database the writes gave, once read back from its file" $
            withSystemTempDirectory "model-journal" $ \home -> do
                let history = [RecipesChanged firstWrite, drilling, RecipesChanged renamedWrite]
                live <- built (foldM (applyOp . judgedIn) emptyDb history)
                mapM_ (\op -> built =<< appendEvent home noOrigin (Change nothingStated op)) history
                reopened <- built . (replayJournal (judgedIn emptyDb) =<<) =<< readJournal home
                keysOf reopened `shouldBe` S.fromList (wellRef : minted "ginning" "TR conventional" : map snd mintedMade)
                reopened `shouldHoldAs` live

        it "asks nothing of the databases the model buys from: they may be gone" $ do
            db <- built (replayJournal (judgedIn emptyDb) [event (RecipesChanged firstWrite)])
            keysOf db `shouldBe` S.fromList (map snd mintedMade)
            length (lostDemands db) `shouldBe` 4

        it "refuses a written process that buys in a database that is gone, the model beside it or not" $ do
            let buying = drilled{aaExchanges = [AuthoredLine AuthoredTechInput{atiProvider = processRefText compostRef, atiAmount = 1, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing} FromCall]}
            outcome [event (RecipesChanged firstWrite), event (Created [createdAs wellKey buying])]
                `shouldSatisfy` either ("journal event 2 (create): " `T.isPrefixOf`) (const False)

        it "takes files that a write would refuse today" $ do
            let files = changed "place.csv" "place,electricity\nIN,grid_in\nTR,grid_tr" "place,electricity,altitude\nIN,grid_in,12\nTR,grid_tr,900" chainFiles
            judge (rsBook (madeOf files mintedMade)) `shouldNotBe` []
            outcome [event (RecipesChanged (firstWrite <> rewriting files))] `shouldBe` Right ()

        it "keeps an identifier made from another spelling of its unit" $ do
            spellings <- built (buildFromCSV "name,dimension,factor\nkg,mass,1\nkilogram,mass,1\nt,mass,1000\nkWh,energy,3.6\nMJ,energy,1\nt*km,mass*length,1\nm3,volume,1\n")
            let spelled ref product' = ref{prProduct = authoredProductUUID product' "kilogram"}
                farm = spelled (minted "farm" "IN organic") "seed cotton"
                -- The row the write took from the database it bought from, then the same unit under its other name.
                rows = [afUnits adopted, map (\unit -> if unitName unit == "kg" then unit{unitName = "kilogram"} else unit) (afUnits adopted)]
            forM_ rows $ \units -> do
                let written = firstWrite{rwFlows = adopted{afUnits = units}, rwMade = M.singleton (Variant "farm" "IN organic") (Just farm)}
                db <- built (replayJournal (judgedIn emptyDb){acUnitConfig = spellings} [event (RecipesChanged written)])
                keysOf db `shouldBe` S.singleton farm
  where
    outcome :: [JournalEvent] -> Either Text ()
    outcome = void . replayJournal (judgedIn emptyDb)

    yieldEmptied :: M.Map FileName Text
    yieldEmptied = changed "chain.csv" "IN,1700" "IN," chainFiles

event :: JournalOp -> JournalEvent
event = Entry "2026-08-03T09:12:41Z" Nothing Nothing . Change nothingStated

-- | A process written by its author in the database that holds the model.
drilled :: AuthoredActivity
drilled =
    AuthoredActivity
        { aaName = "well drilling"
        , aaLocation = "IN"
        , aaDescription = []
        , aaProducts = oneProduct "well" 1 "kg"
        , aaExchanges = [AuthoredLine AuthoredBio{abFlow = FlowById n2oId, abDirection = Emission, abAmount = 0.1, abUnit = Just "kg", abComment = Nothing, abSpread = Nothing} FromCall]
        , aaEntries = []
        }

drilling :: JournalOp
drilling = Created [createdAs wellKey drilled]

wellRef :: ProcessRef
wellRef = ProcessRef (authoredActivityUUID "well drilling" "IN") (authoredProductUUID "well" "kg")

wellKey :: Text
wellKey = processRefText wellRef

-- | A write that brings one flow of each kind, with all a flow can say.
everyFlow :: RecipesWritten
everyFlow =
    RecipesWritten
        { rwFiles = M.fromList [("farm.toml", Just "name = \"Farm\"\n"), ("old.csv", Nothing)]
        , rwFlows =
            AdoptedFlows
                { afTech = [TechnosphereFlow{tfId = mkUUID 1, tfName = "compost", tfUnitId = mkUUID 9, tfSynonyms = M.fromList [("en", S.fromList ["humus", "manure"])], tfCAS = CasAbsent, tfSubstanceId = Nothing}]
                , afWaste = [WasteFlow{wfId = mkUUID 2, wfName = "stalks", wfUnitId = mkUUID 9, wfSynonyms = M.empty, wfCAS = CasAbsent, wfSubstanceId = Nothing}]
                , afBio =
                    [ BiosphereFlow{bfId = mkUUID 3, bfName = "Methane", bfUnitId = mkUUID 9, bfSynonyms = M.empty, bfCAS = readCas "74-82-8", bfSubstanceId = Nothing, bfCompartment = Just (Compartment Air (Just "high. pop."))}
                    , BiosphereFlow{bfId = mkUUID 4, bfName = "Unfiled", bfUnitId = mkUUID 9, bfSynonyms = M.empty, bfCAS = readCas "none", bfSubstanceId = Nothing, bfCompartment = Nothing}
                    ]
                , afUnits = [Unit{unitId = mkUUID 9, unitName = "kilogram", unitSymbol = "kg", unitComment = "of mass"}]
                }
        , rwMade = M.fromList [(Variant "farm" "IN organic", Just compostRef), (Variant "farm" "TR old", Nothing)]
        }

everyFlowJSON :: BS.ByteString
everyFlowJSON =
    BS.concat
        [ "{\"v\":1,\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"recipes\","
        , "\"files\":{\"farm.toml\":\"name = \\\"Farm\\\"\\n\",\"old.csv\":null},"
        , "\"products\":[{\"id\":\"" <> uuid 1 <> "\",\"name\":\"compost\",\"unit\":\"" <> uuid 9 <> "\",\"synonyms\":{\"en\":[\"humus\",\"manure\"]}}],"
        , "\"wastes\":[{\"id\":\"" <> uuid 2 <> "\",\"name\":\"stalks\",\"unit\":\"" <> uuid 9 <> "\"}],"
        , "\"biosphere\":[{\"id\":\"" <> uuid 3 <> "\",\"name\":\"Methane\",\"unit\":\"" <> uuid 9 <> "\",\"cas\":\"74-82-8\",\"compartment\":\"air\",\"sub_compartment\":\"high. pop.\"},"
        , "{\"id\":\"" <> uuid 4 <> "\",\"name\":\"Unfiled\",\"unit\":\"" <> uuid 9 <> "\",\"cas\":\"none\"}],"
        , "\"units\":[{\"id\":\"" <> uuid 9 <> "\",\"name\":\"kilogram\",\"symbol\":\"kg\",\"comment\":\"of mass\"}],"
        , "\"made\":{\"farm\":{\"IN organic\":\"" <> BS.pack (T.unpack (processRefText compostRef)) <> "\",\"TR old\":null}}}"
        ]
  where
    uuid = BS.pack . UUID.toString . mkUUID
