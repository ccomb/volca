{-# LANGUAGE OverloadedStrings #-}

module DrawSpec (spec) where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Database.Allocation (Allocating (..), allocateAll)
import Database.Loader (indexActivities, loadDatabase)
import Database.MatrixBuild (DrawnCells (..), NoColumn (..), UncertainCell (..), UncertainIndex (..), drawnCells, uncertainIndex)
import Draw (Factor (..), Iteration (..), LineKey (..), Seed (..), drawFactor, drawKey, drawnLine, drawnLineAt, drawnLineKey, factorValue, iterationHash)
import Test.Hspec
import TestHelpers (buildFromSimple, reference, spreadEveryLineWith, techInput)
import Types
import UnitConversion (defaultUnitConfig)

spread :: Either a Spread -> Spread
spread = either (error "a spread the test states") id

-- | The factors of the first n iterations of one line.
factors :: Int -> Spread -> [Double]
factors n s = [factorValue (drawFactor (drawKey (iterationHash (Seed 7) (Iteration i)) (drawnLine line)) s) | i <- [0 .. fromIntegral n - 1]]
  where
    line = LineKey (UUID.fromWords64 1 2) (UUID.fromWords64 3 4) "" 0

mean :: [Double] -> Double
mean xs = sum xs / fromIntegral (length xs)

deviation :: [Double] -> Double
deviation xs = sqrt (mean [(x - m) ^ (2 :: Int) | x <- xs])
  where
    m = mean xs

-- | A database of the samples whose every line, but its products, states this spread.
spreadSample :: [Spread] -> IO Database
spreadSample kinds = loadDatabase defaultUnitConfig "test-data/SAMPLE.min3" >>= either (fail . show) (buildFromSimple . spreadEveryLineWith kinds)

spec :: Spec
spec = do
    describe "a draw" $ do
        it "is the same for the same seed, iteration and line, and moves with each of them" $ do
            let line = LineKey (UUID.fromWords64 1 2) (UUID.fromWords64 3 4) "" 0
                at seed iteration l = drawFactor (drawKey (iterationHash (Seed seed) (Iteration iteration)) (drawnLine l)) (spread (lognormalSpread 1.5))
            at 7 0 line `shouldBe` at 7 0 line
            at 8 0 line `shouldNotBe` at 7 0 line
            at 7 1 line `shouldNotBe` at 7 0 line
            at 7 0 line{lkRank = 1} `shouldNotBe` at 7 0 line
            at 7 0 line{lkFlow = UUID.fromWords64 3 5} `shouldNotBe` at 7 0 line
            at 7 0 line{lkSupplier = "id:other"} `shouldNotBe` at 7 0 line

        it "draws a lognormal of geometric deviation 1.5 around the amount" $ do
            let logs = map log (factors 100000 (spread (lognormalSpread 1.5)))
            abs (mean logs) `shouldSatisfy` (< 0.005)
            abs (deviation logs / log 1.5 - 1) `shouldSatisfy` (< 0.01)

        it "draws a normal of a tenth of the amount, a triangle and a uniform at their means" $ do
            let normal = factors 100000 (spread (normalSpread 0.1))
                triangle = factors 100000 (spread (triangularSpread 0.5 1 2))
                uniform = factors 100000 (spread (uniformSpread 0.8 1.2))
            abs (mean normal - 1) `shouldSatisfy` (< 0.002)
            abs (deviation normal - 0.1) `shouldSatisfy` (< 0.002)
            abs (mean triangle - 3.5 / 3) `shouldSatisfy` (< 0.005)
            (minimum triangle, maximum triangle) `shouldSatisfy` (\(lo, hi) -> lo >= 0.5 && hi <= 2)
            abs (mean uniform - 1) `shouldSatisfy` (< 0.002)
            (minimum uniform, maximum uniform) `shouldSatisfy` (\(lo, hi) -> lo >= 0.8 && hi <= 1.2)

        it "cuts at zero a factor that would turn the exchange round" $ do
            let draws = [drawFactor (drawKey (iterationHash (Seed 7) (Iteration i)) (drawnLine (LineKey UUID.nil UUID.nil "" 0))) (spread (normalSpread 2)) | i <- [0 .. 999]]
            length (filter (== CutAtZero) draws) `shouldSatisfy` (> 100)
            all ((>= 0) . factorValue) draws `shouldBe` True

    describe "a line's key" $ do
        it "names one line the same in each process of an activity read one file per product, whatever else each file lists" $ do
            let [p1, p2, x, y, z] = map (UUID.fromWords64 0) [1, 2, 3, 4, 5]
                activity = UUID.fromWords64 9 9
                -- Each file keeps its own product where it put it; the second lists a line the first does not, and buys y twice.
                ofP1 = [reference p1, techInput x 1, techInput y 2]
                ofP2 = [techInput z 3, techInput x 1, reference p2, techInput y 2, techInput y 4]
                keys rows = [drawnLineKey <$> drawnLineAt activity rows i | i <- [0 .. length rows - 1]]
                bought = "product@FR"
            keys ofP1 `shouldBe` [Nothing, Just (LineKey activity x bought 0), Just (LineKey activity y bought 0)]
            keys ofP2 `shouldBe` [Just (LineKey activity z bought 0), Just (LineKey activity x bought 0), Nothing, Just (LineKey activity y bought 0), Just (LineKey activity y bought 1)]

        it "tells apart two lines of one product bought from two suppliers, when a file lists only the second" $ do
            let [p1, p2, y, a, b] = map (UUID.fromWords64 0) [1, 2, 3, 4, 5]
                activity = UUID.fromWords64 9 9
                from supplier = (techInput y 1){techSupplierClaim = ClaimById supplier}
                keys rows = [drawnLineKey <$> drawnLineAt activity rows i | i <- [0 .. length rows - 1]]
                fromB = Just (LineKey activity y ("id:" <> UUID.toText b <> "@FR") 0)
            keys [reference p1, from a, from b] `shouldBe` [Nothing, Just (LineKey activity y ("id:" <> UUID.toText a <> "@FR") 0), fromB]
            keys [reference p2, from b] `shouldBe` [Nothing, fromB]

    describe "the uncertain index" $ do
        it "holds every off-diagonal entry of A and every entry of B once, at its value, when every line states a distribution" $ do
            db <- spreadSample [spread (lognormalSpread 1.5)]
            let index = uncertainIndex defaultUnitConfig db
                summed triples = M.fromListWith (+) [((i, j), v) | SparseTriple i j v <- VU.toList triples]
            M.fromListWith (+) [((ucRow c, ucColumn c), ucValue c) | c <- V.toList (uiTechnosphere index)] `shouldBe` summed (dbTechnosphereTriples db)
            M.fromListWith (+) [((ucRow c, ucColumn c), ucValue c) | c <- V.toList (uiBiosphere index)] `shouldBe` summed (dbBiosphereTriples db)

        it "names the shares of one line allocated between coproducts by one key, so they draw together" $ do
            db <- loadDatabase defaultUnitConfig "test-data/SAMPLE.multiproduct" >>= either (fail . show) (buildFromSimple . sharedEqually . spreadEveryLineWith [spread (lognormalSpread 1.5)])
            let byLine = M.fromListWith (<>) [(drawnLineKey (ucLine c), [(ucRow c, ucColumn c)]) | c <- V.toList (uiBiosphere (uncertainIndex defaultUnitConfig db))]
            M.filter ((> 1) . length) byLine `shouldSatisfy` (not . M.null)
            -- One key, one exchange: every share sits on the row of the same flow, in a column of its own.
            M.filter (\cells -> S.size (S.fromList (map fst cells)) /= 1 || S.size (S.fromList (map snd cells)) /= length cells) byLine `shouldBe` M.empty

        it "names the processes with a distribution that the allocation gate leaves without a column" $ do
            db <- loadDatabase defaultUnitConfig "test-data/SAMPLE.multiproduct" >>= either (fail . show) (buildFromSimple . spreadEveryLineWith [spread (lognormalSpread 1.5)])
            let index = uncertainIndex defaultUnitConfig db
            map ncProcess (uiNoColumn index) `shouldBe` [0, 1, 2]
            (uiTechnosphere index, uiBiosphere index) `shouldBe` (V.empty, V.empty)

        it "is empty for a database whose lines state no distribution, so every draw is the amount" $ do
            db <- loadSampleWithout
            let index = uncertainIndex defaultUnitConfig db
            (uiTechnosphere index, uiBiosphere index, uiLinks index, uiNoColumn index) `shouldBe` (V.empty, V.empty, [], [])
            drawnCells (Seed 7) (Iteration 0) (uiTechnosphere index) `shouldBe` DrawnCells VU.empty S.empty

        it "counts a line cut at zero once, however many cells its shares enter" $ do
            let line = drawnLine (LineKey UUID.nil UUID.nil "" 0)
                shares = V.fromList [UncertainCell 0 j 1 (spread (normalSpread 3)) line | j <- [0, 1]]
                cuts = [dcCutAtZero drawn | i <- [0 .. 99], let drawn = drawnCells (Seed 7) (Iteration i) shares, VU.any (\(SparseTriple _ _ v) -> v == -1) (dcAdded drawn)]
            cuts `shouldSatisfy` (not . null)
            all ((== 1) . S.size) cuts `shouldBe` True

        it "adds to each cell its value times the factor drawn less one" $ do
            db <- spreadSample [spread (uniformSpread 0.8 1.2)]
            let cells = uiTechnosphere (uncertainIndex defaultUnitConfig db)
                DrawnCells added cut = drawnCells (Seed 7) (Iteration 3) cells
                factorOf c = factorValue (drawFactor (drawKey (iterationHash (Seed 7) (Iteration 3)) (ucLine c)) (ucSpread c))
            cut `shouldBe` S.empty
            VU.toList added `shouldBe` [SparseTriple (ucRow c) (ucColumn c) (ucValue c * (factorOf c - 1)) | c <- V.toList cells]
  where
    -- Every block divides its lines equally between its products, then is allocated as a load would.
    sharedEqually sdb = sdb{sdbActivities = fst (indexActivities (allocateAll (Allocating Declared defaultUnitConfig (sdbUnits sdb)) (map shared (M.elems (sdbActivities sdb)))))}
    shared act =
        let products = length (filter exchangeIsProductOutput (exchanges act))
            share ex@TechnosphereExchange{}
                | exchangeIsProductOutput ex = ex{techShare = Just (ShareDeclared (DeclaredShare (100 / fromIntegral products) Nothing Nothing))}
            share ex = ex
         in act{activityLines = packExchanges (map share (exchanges act))}
    loadSampleWithout = loadDatabase defaultUnitConfig "test-data/SAMPLE.min3" >>= either (fail . show) buildFromSimple
