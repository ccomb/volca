{-# LANGUAGE OverloadedStrings #-}

module MonteCarloSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import qualified Data.Vector as V
import Database.Loader (loadDatabase)
import Database.MatrixBuild (uncertainIndex, withActivities)
import Draw (Iteration (..), Seed (..), drawFactor, drawKey, drawnLineAt, factorValue, iterationHash)
import Matrix (Inventory)
import MonteCarlo (DrawnBase (..), IterationOutcome (..), Validity (..), drawnDatabase, runIterations)
import SharedSolver (CrossDBSolution (..), computeInventoryMatrixBatchWithDepsCached)
import Test.Hspec
import TestHelpers (buildFromSimple, linkDatabases, mkSolverFromDb, spreadEveryLineWith)
import Types
import UnitConversion (defaultUnitConfig)

spread :: Either a Spread -> Spread
spread = either (error "a spread the test states") id

-- | The three samples, every line but the products stating one of these spreads in turn.
sample :: [Spread] -> IO Database
sample kinds = loadDatabase defaultUnitConfig "test-data/SAMPLE.min3" >>= either (fail . show) (buildFromSimple . maybe id spreadEveryLineWith (nonEmpty kinds))
  where
    nonEmpty [] = Nothing
    nonEmpty ks = Just ks

kinds :: [Spread]
kinds = [spread (lognormalSpread 1.5), spread (normalSpread 0.2), spread (triangularSpread 0.5 1 1.8), spread (uniformSpread 0.7 1.4)]

pids :: Database -> [ProcessId]
pids db = [0 .. fromIntegral (dbActivityCount db) - 1]

-- | One solve of the database as it stands, each process its own demand.
deterministic :: Database -> IO [Either String Inventory]
deterministic db = do
    solver <- mkSolverFromDb db "sample"
    map (either (Left . show) (Right . csInventory)) <$> computeInventoryMatrixBatchWithDepsCached defaultUnitConfig (const (pure Nothing)) db "sample" solver (pids db)

{- | The database whose drawn lines have their amounts multiplied by their
factors, its columns built again as a load builds them: what an iteration
should answer, reached without the index.
-}
scaledByHand :: Seed -> Iteration -> Database -> Database
scaledByHand seed iteration db = either (error . show) id (withActivities defaultUnitConfig db (M.fromList [(j, scaled j act) | (j, act) <- zip (pids db) (V.toList (dbActivities db))]))
  where
    scaled j act = act{activityLines = packExchanges (zipWith (line j act) [0 ..] (exchanges act))}
    line j act i ex = case (exchangeSpread ex, drawnLineAt (fst (dbProcessIdTable db V.! fromIntegral j)) (exchanges act) i) of
        (Just s, Just drawn) -> withAmount (exchangeAmount ex * factorValue (drawFactor (drawKey (iterationHash seed iteration) drawn) s)) ex
        _ -> ex

answersOf :: IterationOutcome -> [Either String Inventory]
answersOf = map (either (Left . show) (Right . csInventory)) . ioAnswers

closeTo :: [Either String Inventory] -> [Either String Inventory] -> Bool
closeTo xs ys = length xs == length ys && and (zipWith same xs ys)
  where
    same (Right a) (Right b) = M.keysSet a == M.keysSet b && and (M.intersectionWith near a b)
    same a b = a == b
    near a b = abs (a - b) <= 1e-9 * max 1 (max (abs a) (abs b))

spec :: Spec
spec = describe "a Monte Carlo iteration" $ do
    it "answers what a solve of the database gives, each drawn line's amount multiplied by its factor" $ do
        db <- sample kinds
        outcomes <- runIterations defaultUnitConfig 4 (const (pure Nothing)) "sample" db (pids db) (Seed 11) (map Iteration [0 .. 7])
        expected <- traverse (\o -> deterministic (scaledByHand (Seed 11) (ioIteration o) db)) outcomes
        and (zipWith closeTo (map answersOf outcomes) expected) `shouldBe` True
        map ioValidity outcomes `shouldBe` replicate 8 Valid
        loaded <- deterministic db
        all (closeTo loaded . answersOf) outcomes `shouldBe` False

    it "answers the deterministic solve at every iteration when no line states a distribution" $ do
        db <- sample []
        outcomes <- runIterations defaultUnitConfig 2 (const (pure Nothing)) "sample" db (pids db) (Seed 3) (map Iteration [0 .. 3])
        expected <- deterministic db
        all (closeTo expected . answersOf) outcomes `shouldBe` True

    it "gives each iteration the same answer whatever the workers, the order and the slices" $ do
        db <- sample kinds
        let run workers its = map answersOf <$> runIterations defaultUnitConfig workers (const (pure Nothing)) "sample" db (pids db) (Seed 5) (map Iteration its)
        whole <- run 1 [0 .. 9]
        halves <- (<>) <$> run 4 [0 .. 4] <*> run 3 [5 .. 9]
        backwards <- reverse <$> run 8 (reverse [0 .. 9])
        and (zipWith closeTo whole halves) `shouldBe` True
        and (zipWith closeTo whole backwards) `shouldBe` True

    it "asks a supplier in another database for the drawn amount of the line its link answers" $ do
        consumer <- sample kinds
        supplier <- sample []
        let linked = linkDatabases consumer supplier "supplier" 0.1
            lineAt = head [i | (i, ex) <- zip [0 ..] (exchanges (V.head (dbActivities consumer))), isJust (exchangeSpread ex), not (exchangeIsProductOutput ex)]
            withAnswer = linked{dbCrossDBLinks = [(head (dbCrossDBLinks linked)){cdlAnswers = Just (AnsweredExchange lineAt 1)}]}
            DrawnBase drawn _ = drawnDatabase (Seed 2) (Iteration 1) (uncertainIndex defaultUnitConfig withAnswer) withAnswer
            act = V.head (dbActivities consumer)
            Just drawnLine = drawnLineAt (fst (dbProcessIdTable consumer V.! 0)) (exchanges act) lineAt
            Just lineSpread = exchangeSpread (exchanges act !! lineAt)
            factor = factorValue (drawFactor (drawKey (iterationHash (Seed 2) (Iteration 1)) drawnLine) lineSpread)
        map cdlCoefficient (dbCrossDBLinks drawn) `shouldBe` [0.1 * factor]
        supplierSolver <- mkSolverFromDb supplier "supplier"
        let lookupSupplier name = pure (if name == "supplier" then Just (supplier, supplierSolver) else Nothing)
        [outcome] <- runIterations defaultUnitConfig 1 lookupSupplier "sample" withAnswer [0] (Seed 2) [Iteration 1]
        map (fmap (length . csScalings)) (ioAnswers outcome) `shouldBe` [Right 2]
        M.keysSet (ioCutAtZero outcome) `shouldSatisfy` (`S.isSubsetOf` S.fromList ["sample", "supplier"])
