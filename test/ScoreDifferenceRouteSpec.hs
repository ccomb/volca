{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | Why two scores differ, as the route says it: what each place of a
process, line or link, adds to its score.

The later release of the bakery buys half a unit of the grid's French
electricity that no line of its bread states.
-}
module ScoreDifferenceRouteSpec (spec) where

import API.Routes (LinePlace (..), PanelAsk (..), ScoreLines (..), SupplierAnswer (..), SupplierFrame (..), activityLCIABatchH, emissionsOnLines, linePlaces, loadCollection, requireDatabaseByName, solutionWithDeps, supplierAnswers)
import App.Env (AppEnv (..), AppM, runApp)
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Lazy.Char8 as BSL
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Database.Manager (CollectionName (..), DatabaseManager, getMergedUnitConfig)
import Matrix (referenceSign)
import Method.Mapping (LongTermMode (..))
import qualified ReducedModel as RM
import ScoreDifferenceFixture (aBread, aDE, aFR, differenceManager, pBread, pElectricity)
import Servant (ServerError (..), runHandler)
import Test.Hspec
import TestHelpers (withinTolerance)
import Types

spec :: Spec
spec = describe "the places of a process score" $ do
    it "places a link that answers no line as its supplier, the places adding up to the score" $ do
        manager <- differenceManager
        places <- answer manager (placesOf "bakery2" (aBread, pBread))
        let grid = RM.Elsewhere "grid" (aFR, pElectricity) "kg"
        -- Line 2 is the real link to the same supplier: the two stay apart.
        M.keys places `shouldBe` [AtLine 1, AtLine 2, AtLine 3, AtLine 4, LinkOnly grid]
        let stored = fst <$> M.lookup (LinkOnly grid) places
            contribution = concatMap snd (M.lookup (LinkOnly grid) places)
        stored `shouldBe` Just 0.5
        map (withinTolerance 1e-9 0.5) contribution `shouldBe` [True]
        let total = sum (concatMap snd (M.elems places))
        (total, withinTolerance 1e-9 7.9 total) `shouldBe` (total, True)

    it "keeps refusing the lines of a score that holds such a link" $ do
        manager <- differenceManager
        refused <- runHandler (runApp (envOf manager) (activityLCIABatchH "bakery2" (processIdText (aBread, pBread)) (CollectionName "co2") (PanelAsk Nothing IncludeLongTerm WithLines Nothing)))
        either (\e -> (errHTTPCode e, BSL.unpack (errBody e))) (const (200, "")) refused
            `shouldBe` (422, "A link to another database answers no line of the process.")

    it "refuses a column holding an emission that has no line, rather than dropping it" $ do
        manager <- differenceManager
        column <- answer manager $ do
            (db, _) <- requireDatabaseByName "bakery2"
            unitCfg <- liftIO (getMergedUnitConfig manager)
            process <- maybe (liftIO (fail "process not interned")) pure (findProcessId db aBread pBread)
            either (liftIO . fail . T.unpack) pure (RM.column unitCfg db process)
        let lineless = column{RM.columnBiosphere = [(row, e{RM.entryLine = Nothing}) | (row, e) <- RM.columnBiosphere column]}
            refusal = either Just (const Nothing) . emissionsOnLines
        (null (RM.columnBiosphere column), refusal column) `shouldBe` (False, Nothing)
        refusal lineless `shouldBe` Just "An emission of the process has no line."

    it "splits a supplier of another database onto its lines on the path of the root" $ do
        manager <- differenceManager
        -- The French electricity reads its located factor at the same row and column in either database; the German one does not.
        forM_ [aFR, aDE] $ \act -> do
            (sums, scores) <- answer manager $ do
                (bakery, bakerySolver) <- requireDatabaseByName "bakery"
                (grid, gridSolver) <- requireDatabaseByName "grid"
                (methods, _) <- loadCollection (CollectionName "model")
                bread <- interned bakery (aBread, pBread)
                opened <- interned grid (act, pElectricity)
                root <- solutionWithDeps "bakery" bakery bakerySolver bread
                let atRoot = SupplierFrame{sfName = "bakery", sfRootName = "bakery", sfDatabase = bakery, sfSolver = bakerySolver, sfCollection = CollectionName "model", sfMethods = methods, sfLongTerm = IncludeLongTerm, sfRoot = root}
                answered <- supplierAnswers atRoot [] [RM.Elsewhere "grid" (act, pElectricity) "kg"]
                places <- linePlaces atRoot{sfName = "grid", sfDatabase = grid, sfSolver = gridSolver} opened
                pure (foldr (zipWith (+) . snd) (map (const 0) methods) (M.elems places), [map (* referenceSign grid opened) (saScores a) | (_, a) <- answered])
            -- « Climate change, located », then « Climate change ».
            scores `shouldSatisfy` ((== 1) . length)
            zipWith (\s e -> (s, withinTolerance (1e-9 * max 1 (abs e)) e s)) sums (concat scores) `shouldBe` map (,True) (concat scores)

-- | The process of an activity and product, or a failed test.
interned :: Database -> (UUID.UUID, UUID.UUID) -> AppM ProcessId
interned db key = maybe (liftIO (fail "process not interned")) pure (uncurry (findProcessId db) key)

-- | The places of a process of a loaded database, scored by the one method of the « co2 » collection.
placesOf :: Text -> (UUID.UUID, UUID.UUID) -> AppM (M.Map LinePlace (Double, [Double]))
placesOf dbName (act, prod) = do
    (db, solver) <- requireDatabaseByName dbName
    (methods, _) <- loadCollection (CollectionName "co2")
    process <- maybe (liftIO (fail "process not interned")) pure (findProcessId db act prod)
    root <- solutionWithDeps dbName db solver process
    linePlaces SupplierFrame{sfName = dbName, sfRootName = dbName, sfDatabase = db, sfSolver = solver, sfCollection = CollectionName "co2", sfMethods = methods, sfLongTerm = IncludeLongTerm, sfRoot = root} process

processIdText :: (UUID.UUID, UUID.UUID) -> Text
processIdText (act, prod) = UUID.toText act <> "_" <> UUID.toText prod

envOf :: DatabaseManager -> AppEnv
envOf manager =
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

-- | Run a handler, failing the test on an error status.
answer :: DatabaseManager -> AppM a -> IO a
answer manager handler = runHandler (runApp (envOf manager) handler) >>= either (\e -> fail (show (errHTTPCode e) <> ": " <> BSL.unpack (errBody e))) pure
