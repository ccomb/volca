{-# LANGUAGE OverloadedStrings #-}

module MonteCarloSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)
import Database.Loader (loadDatabase)
import Database.MatrixBuild (uncertainIndex)
import Draw (Iteration (..), Seed (..), drawFactor, drawKey, drawnLineAt, factorValue, iterationHash)
import Matrix (Inventory)
import MonteCarlo (Coverage (..), DrawnBase (..), IterationOutcome (..), Run (..), RunOutcome (..), Summary (..), Validity (..), baseOf, coverageOf, drawnDatabase, runIterations, summaryOf)
import SharedSolver (CrossDBSolution (..), DepSolverLookup, computeInventoryMatrixBatchWithDepsCached)
import Test.Hspec
import TestHelpers (buildFromSimple, drawnByHand, linkDatabases, mkSolverFromDb, spreadEveryLineWith)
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

answersOf :: IterationOutcome -> [Either String Inventory]
answersOf = map (either (Left . show) (Right . csInventory)) . ioAnswers

-- | A run of the root database alone or with its suppliers, each iteration summarised by its answers.
iterationsOf :: Int -> DepSolverLookup -> Database -> [ProcessId] -> Seed -> [Word64] -> IO [[Either String Inventory]]
iterationsOf workers others db demands seed its = do
    root <- baseOf defaultUnitConfig db =<< mkSolverFromDb db "sample"
    let run = Run{runUnits = defaultUnitConfig, runWorkers = workers, runRootName = "sample", runRoot = root, runBases = M.empty, runDatabases = others, runDemands = demands, runSeed = seed}
    roIterations <$> runIterations run (pure . answersOf) (map Iteration its)

-- | Whether every iteration of a run is valid.
validities :: Database -> Seed -> [Word64] -> IO [Bool]
validities db seed its = do
    root <- baseOf defaultUnitConfig db =<< mkSolverFromDb db "sample"
    let run = Run{runUnits = defaultUnitConfig, runWorkers = 2, runRootName = "sample", runRoot = root, runBases = M.empty, runDatabases = const (pure Nothing), runDemands = pids db, runSeed = seed}
    roIterations <$> runIterations run (pure . (== Valid) . ioValidity) (map Iteration its)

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
        outcomes <- iterationsOf 4 (const (pure Nothing)) db (pids db) (Seed 11) [0 .. 7]
        expected <- traverse (\n -> deterministic (drawnByHand defaultUnitConfig (Seed 11) (Iteration n) db)) [0 .. 7]
        and (zipWith closeTo outcomes expected) `shouldBe` True
        validities db (Seed 11) [0 .. 7] `shouldReturn` replicate 8 True
        loaded <- deterministic db
        all (closeTo loaded) outcomes `shouldBe` False

    it "answers the deterministic solve at every iteration when no line states a distribution" $ do
        db <- sample []
        outcomes <- iterationsOf 2 (const (pure Nothing)) db (pids db) (Seed 3) [0 .. 3]
        expected <- deterministic db
        all (closeTo expected) outcomes `shouldBe` True

    it "gives each iteration the same answer whatever the workers, the order and the slices" $ do
        db <- sample kinds
        let run workers = iterationsOf workers (const (pure Nothing)) db (pids db) (Seed 5)
        whole <- run 1 [0 .. 9]
        halves <- (<>) <$> run 4 [0 .. 4] <*> run 3 [5 .. 9]
        backwards <- reverse <$> run 8 (reverse [0 .. 9])
        and (zipWith closeTo whole halves) `shouldBe` True
        and (zipWith closeTo whole backwards) `shouldBe` True

    it "asks a supplier in another database for the drawn amount of the line its link answers" $ do
        consumer <- sample kinds
        supplier <- sample []
        let act = V.head (dbActivities consumer)
            lineAt = head [i | (i, ex) <- zip [0 ..] (exchanges act), isJust (exchangeSpread ex), not (exchangeIsProductOutput ex)]
            amount = exchangeAmount (exchanges act !! lineAt)
            linked = linkDatabases consumer supplier "supplier" amount
            withAnswer = linked{dbCrossDBLinks = [(head (dbCrossDBLinks linked)){cdlAnswers = Just (AnsweredExchange lineAt 1)}]}
            Right (DrawnBase drawn _) = drawnDatabase (Seed 2) (Iteration 1) (uncertainIndex defaultUnitConfig withAnswer) withAnswer
            Just drawnLine = drawnLineAt (fst (dbProcessIdTable consumer V.! 0)) (exchanges act) lineAt
            Just lineSpread = exchangeSpread (exchanges act !! lineAt)
            factor = factorValue (drawFactor (drawKey (iterationHash (Seed 2) (Iteration 1)) drawnLine) lineSpread)
        map cdlCoefficient (dbCrossDBLinks drawn) `shouldBe` [amount * factor]
        supplierSolver <- mkSolverFromDb supplier "supplier"
        let lookupSupplier name = pure (if name == "supplier" then Just (supplier, supplierSolver) else Nothing)
            byHand = drawnByHand defaultUnitConfig (Seed 2) (Iteration 1) withAnswer
        map cdlCoefficient (dbCrossDBLinks byHand) `shouldBe` [amount * factor]
        byHandSolver <- mkSolverFromDb byHand "sample"
        expected <- map (either (Left . show) (Right . csInventory)) <$> computeInventoryMatrixBatchWithDepsCached defaultUnitConfig lookupSupplier byHand "sample" byHandSolver [0]
        [answers] <- iterationsOf 1 lookupSupplier withAnswer [0] (Seed 2) [1]
        answers `shouldSatisfy` closeTo expected
        loaded <- deterministic withAnswer
        answers `shouldNotSatisfy` closeTo (take 1 loaded)
        linkedBase <- baseOf defaultUnitConfig withAnswer =<< mkSolverFromDb withAnswer "sample"
        bareBase <- baseOf defaultUnitConfig consumer =<< mkSolverFromDb consumer "sample"
        let ones = VU.replicate (fromIntegral (dbActivityCount consumer)) 1
            technosphereOf c = (covTechnosphereDrawn c, covTechnosphereEntries c)
            (drawnLinked, entriesLinked) = technosphereOf (coverageOf linkedBase ones)
            (drawnBare, entriesBare) = technosphereOf (coverageOf bareBase ones)
        (drawnLinked - drawnBare, entriesLinked - entriesBare) `shouldBe` (1, 1)

    describe "the summary of a sample" $ do
        -- numpy.percentile([3, 1, 4, 1, 5, 9, 2, 6], [2.5, 50, 97.5]) and pandas' std
        it "gives the percentiles numpy, pandas and R compute by default, and the deviation of a sample" $
            summaryOf [3, 1, 4, 1, 5, 9, 2, 6]
                `shouldSatisfy` maybe
                    False
                    ( \sm ->
                        and
                            [ near (smMean sm) 3.875
                            , maybe False (near 2.748376) (smSd sm)
                            , near (smMedian sm) 3.5
                            , near (smPercentile2_5 sm) 1
                            , near (smPercentile97_5 sm) 8.475
                            ]
                    )
        it "gives no deviation for one value and no summary for none" $ do
            fmap smSd (summaryOf [2]) `shouldBe` Just Nothing
            summaryOf [] `shouldBe` Nothing

    it "counts the entries a process's deterministic chain scales, and those that state a distribution" $ do
        db <- sample kinds
        root <- baseOf defaultUnitConfig db =<< mkSolverFromDb db "sample"
        let everywhere = coverageOf root (VU.replicate (fromIntegral (dbActivityCount db)) 1)
            nowhere = coverageOf root (VU.replicate (fromIntegral (dbActivityCount db)) 0)
        covTechnosphereEntries everywhere `shouldBe` VU.length (dbTechnosphereTriples db)
        covBiosphereEntries everywhere `shouldBe` VU.length (dbBiosphereTriples db)
        covTechnosphereDrawn everywhere `shouldSatisfy` (\n -> n > 0 && n <= covTechnosphereEntries everywhere)
        covBiosphereDrawn everywhere `shouldSatisfy` (> 0)
        nowhere `shouldBe` Coverage 0 0 0 0
  where
    near :: Double -> Double -> Bool
    near a b = abs (a - b) < 1e-5
