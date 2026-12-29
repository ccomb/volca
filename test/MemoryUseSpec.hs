module MemoryUseSpec (spec) where

import MemoryUse (Collection (..), Figure (..), MemoryUse (..), closeToLimit, settled)
import Test.Hspec

-- | A use of so many hundredths of the limit.
percent :: Int -> MemoryUse
percent n = MemoryUse{muHeld = fromIntegral n, muLimit = 100}

{- | What was loaded, the tables built for it, the second it was read at, the
collection before it, and the use.
-}
figure :: String -> Int -> Double -> Collection -> Int -> Figure String
figure loaded tables second after n = Figure{fgLoaded = loaded, fgTables = tables, fgSecond = second, fgAfter = after, fgUse = percent n}

spec :: Spec
spec = do
    describe "closeToLimit" $
        it "starts at three quarters of the limit" $
            map (closeToLimit . percent) [0, 74, 75, 100] `shouldBe` [False, False, True, True]

    describe "settled" $ do
        let kept = figure "one" 5 0 Complete 60

        it "takes the figure of a complete collection as it is, however high" $ do
            let latest = figure "one" 5 10 Complete 90
            settled (Just kept) latest `shouldBe` Just latest

        it "takes a figure that counts garbage while even so it is far from the limit" $ do
            let latest = figure "one" 5 10 Partial 74
            settled Nothing latest `shouldBe` Just latest

        it "keeps the figure it had for ten minutes when nothing was loaded or built since" $
            settled (Just kept) (figure "one" 5 599 Partial 80) `shouldBe` Just kept

        it "asks for a complete collection after those ten minutes, for what it cannot see" $
            settled (Just kept) (figure "one" 5 600 Partial 80) `shouldBe` Nothing

        it "keeps it for a minute while tables are being built" $
            settled (Just kept) (figure "one" 6 59 Partial 80) `shouldBe` Just kept

        it "asks for a complete collection after that minute when tables were built since" $
            settled (Just kept) (figure "one" 6 60 Partial 80) `shouldBe` Nothing

        it "asks for a complete collection when the databases are no longer the same" $
            settled (Just kept) (figure "one and two" 5 10 Partial 80) `shouldBe` Nothing

        it "asks for a complete collection when it has no figure yet" $
            settled Nothing (figure "one" 5 10 Partial 80) `shouldBe` Nothing
