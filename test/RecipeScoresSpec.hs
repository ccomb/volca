{-# LANGUAGE OverloadedStrings #-}

{- | A process model against the same processes written by hand: they score the
same, they are exported the same, and the package of the model gives them again
on another engine.
-}
module RecipeScoresSpec (spec, apart, counted, warming, writeModel, scoresUnder) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Monad (forM_, void, (<=<))
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.JournalFile (noOrigin)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Servant (getResponse, runHandler)
import Servant.Types.SourceT (source)
import Test.Hspec

import API.DatabaseHandlers (exportDatabaseHandler, packageDatabaseHandler, uploadDatabaseHandler)
import API.Routes (batchedScoresFor)
import API.Types (DatabaseExportRequest (..), UploadChunk (..))
import App.Env (AppM, runApp)
import Config (DatabaseConfig (..))
import Database.Author (AmountFrom (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProducts (..), FlowRef (..))
import Database.Edit (RecipesSent (..), WriteVerb (..), databaseRecipes, refusalMessage, writeActivities, writeRecipes)
import Database.Journal (nothingStated)
import Database.Manager (CollectionName (..), DatabaseManager (..), LoadedDatabase (..), getDatabase, getMergedUnitConfig, loadDatabase, mkDepSolverLookup)
import Database.RecipeWrite (RecipesReport (..), filesAlone)
import Database.Upload (WritableFormat, writableKeyword)
import FlowFactorsSpec (carbonDioxideIn, envOf, methodNamed)
import Impact (checkSolution)
import Method.Types (MethodCF (..), MethodCollection (..), noFlowUnits, noPackageFlows)
import RecipeFixture
import qualified SharedSolver as SS
import TestHelpers (drained)
import Types

spec :: Spec
spec = describe "a process model, against the same processes written by hand" $ do
    it "scores the same" $ do
        let scores write = withCreated apart $ \manager _ -> write manager >> scoresOf manager "model"
        modelled <- scores writeModel
        byHand <- scores writeByHand
        modelled `shouldBeNear` byHand
        modelled `shouldBeNear` byTheFormulas

    it "is exported the same, in each format" $ do
        let exports write = withCreated apart $ \manager _ -> write manager >> mapM (exported manager) formats
        modelled <- exports writeModel
        byHand <- exports writeByHand
        forM_ (zip3 formats modelled byHand) $ \(format, one, other) ->
            (writableKeyword format, one == other) `shouldBe` (writableKeyword format, True)

    it "comes back from its package, under another name, where the database it buys from has another name" $ do
        (package, before) <- withCreated apart $ \manager _ -> do
            released manager "background"
            writeModel manager
            (,) <$> (getResponse <$> (drained =<< running manager (packageDatabaseHandler "model" False []))) <*> scoresOf manager "model"
        withCreated apart $ \manager _ -> do
            selling manager "supplies" apart
            released manager "supplies"
            _ <- running manager (uploadDatabaseHandler (Just "copied") Nothing (source (map UploadChunk (BL.toChunks package))))
            void (built =<< loadDatabase manager "copied")
            scoresOf manager "copied" >>= (`shouldBeNear` before)
            told <- built . first refusalMessage =<< databaseRecipes manager "copied"
            M.elems (rtElsewhere told) `shouldBe` replicate 6 "supplies"
  where
    formats :: [WritableFormat]
    formats = [minBound .. maxBound]

{- | The background database with another emission for each supplier, so that no
supplier can stand for another in a score.
-}
apart :: SimpleDatabase
apart = background{sdbActivities = M.fromList (zipWith emitting [1 ..] (M.toList (sdbActivities background)))}
  where
    emitting :: Double -> ((UUID, UUID), Activity) -> ((UUID, UUID), Activity)
    emitting rank (key, activity) = (key, activity{activityLines = packExchanges (map (weighing (emissionOf rank)) (exchanges activity))})

    weighing :: Double -> Exchange -> Exchange
    weighing amount line = case line of
        BiosphereExchange{} -> line{bioAmount = amount}
        TechnosphereExchange{} -> line
        WasteExchange{} -> line

-- | What the supplier of this rank emits, by the order of the identifiers: compost, urea, the grid of each country, lorry, heat.
emissionOf :: Double -> Double
emissionOf rank = 0.1 * 3 ** rank

-- | The score of each process of the worked example, computed from its formulas.
byTheFormulas :: [(Text, Double)]
byTheFormulas =
    [ ("cotton fibre production, ginning, IN organic", seedCotton * farmIn + warming * (180 * share / 340 / 3.6 * emissionOf 3 + 30 * share / 340 * emissionOf 5))
    , ("seed cotton production, IN organic", farmIn)
    , ("seed cotton production, TR conventional", warming * (150 / 3800 * emissionOf 2 + 150 * 0.46 * 0.01 * 44 / 28 / 3800))
    ]
  where
    farmIn :: Double
    farmIn = warming * (5000 / 1700 * emissionOf 1 + 5000 * 0.015 * 0.01 * 44 / 28 / 1700)

-- | What a kilogram of dinitrogen monoxide counts for.
warming :: Double
warming = 273

counted :: MethodCollection
counted = MethodCollection [methodNamed 1 "Climate change" "kg CO2 eq" [(carbonDioxideIn "kg" warming){mcfFlowRef = n2oId, mcfFlowName = "Dinitrogen monoxide"}]] [] [] noFlowUnits noPackageFlows

writeModel :: DatabaseManager -> IO ()
writeModel manager = built . first refusalMessage . void =<< writeRecipes manager "model" noOrigin RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just sentFiles)}

-- | The three processes the model makes, each amount computed by its author. The farms come first, for the ginning to buy from.
writeByHand :: DatabaseManager -> IO ()
writeByHand manager = do
    creating
        [ byHand "seed cotton production, IN organic" "IN" "seed cotton" [buying compostRef (5000 / 1700) "kg", emitting (5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
        , byHand "seed cotton production, TR conventional" "TR" "seed cotton" [buying ureaRef (150 / 3800) "kg", emitting (150 * 0.46 * 0.01 * 44 / 28 / 3800)]
        ]
    creating
        [ byHand
            "cotton fibre production, ginning, IN organic"
            "IN"
            "cotton fibre"
            [ buying (minted "farm" "IN organic") seedCotton "kg"
            , buying gridInRef (180 * share / 340 / 3.6) "kWh"
            , buying lorryRef (30 * share / 340) "t*km"
            ]
        ]
  where
    creating :: [AuthoredActivity] -> IO ()
    creating processes = built . first refusalMessage . void =<< writeActivities manager "model" noOrigin nothingStated CreateActivities processes

    byHand :: Text -> Text -> Text -> [AuthoredExchange] -> AuthoredActivity
    byHand called place product' lines' =
        AuthoredActivity{aaName = called, aaLocation = place, aaDescription = [], aaProducts = OneProduct (made product' 1), aaExchanges = map (`AuthoredLine` FromCall) lines', aaEntries = []}

    buying :: ProcessRef -> Double -> Text -> AuthoredExchange
    buying supplier amount unit = AuthoredTechInput{atiProvider = processRefText supplier, atiAmount = amount, atiUnit = Just unit, atiComment = Nothing, atiSpread = Nothing}

    emitting :: Double -> AuthoredExchange
    emitting amount = AuthoredBio{abFlow = FlowById n2oId, abDirection = Emission, abAmount = amount, abUnit = Just "kg", abComment = Nothing, abSpread = Nothing}

-- | The score of each process of a database, by the name of the process.
scoresOf :: DatabaseManager -> Text -> IO [(Text, Double)]
scoresOf manager name = map (first (activityName . snd)) <$> scoresUnder counted manager name

-- | The score of each process of a database under the one method of this collection, by its identifier and what is written of it.
scoresUnder :: MethodCollection -> DatabaseManager -> Text -> IO [((ProcessRef, Activity), Double)]
scoresUnder collection manager name = do
    loaded <- maybe (fail (T.unpack name <> " is not loaded")) pure =<< getDatabase manager name
    atomically $ modifyTVar' (dmLoadedMethods manager) (M.insert "counted" collection)
    units <- getMergedUnitConfig manager
    methods <- maybe [] mcMethods . M.lookup "counted" <$> readTVarIO (dmLoadedMethods manager)
    let score :: ProcessId -> IO Double
        score process = do
            solution <- built =<< SS.computeInventoryMatrixWithDepsCached units (mkDepSolverLookup manager) (ldDatabase loaded) name (ldSharedSolver loaded) process
            checked <- either (fail . show) pure =<< checkSolution manager SeeDetailedScores solution
            built . fmap sum . sequenceA =<< batchedScoresFor manager name (CollectionName "counted") (ldDatabase loaded) checked methods
    traverse
        (\(process, (ref, activity)) -> (,) (uncurry ProcessRef ref, activity) <$> score process)
        (zip [0 ..] (zip (V.toList (dbProcessIdTable (ldDatabase loaded))) (V.toList (dbActivities (ldDatabase loaded)))))

-- | The whole answer of an export to this format, without the files that describe it.
exported :: DatabaseManager -> WritableFormat -> IO BL.ByteString
exported manager format = getResponse <$> (drained =<< running manager (exportDatabaseHandler "model" (DatabaseExportRequest (writableKeyword format) (Just False) Nothing Nothing Nothing Nothing)))

-- | State which release this database is, as a package names the ones it needs.
released :: DatabaseManager -> Text -> IO ()
released manager name = atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\config -> config{dcRelease = Just Release{releaseName = "Supplies", releaseVersion = "1", releaseSystemModel = Nothing}}) name)

running :: DatabaseManager -> AppM a -> IO a
running manager = either (fail . show) pure <=< runHandler . runApp (envOf manager)
