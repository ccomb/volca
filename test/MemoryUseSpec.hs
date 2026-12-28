module MemoryUseSpec (spec) where

import MemoryUse (Collection (..), Figure (..), MemoryUse (..), closeToLimit, settled)
import Test.Hspec

-- | A use of so many hundredths of the limit.
percent :: Int -> MemoryUse
percent n = MemoryUse{muHeld = fromIntegral n, muLimit = 100}

-- | What was loaded, the second it was read at, the collection before it, and the use.
figure :: String -> Double -> Collection -> Int -> Figure String
figure loaded second after n = Figure{fgLoaded = loaded, fgSecond = second, fgAfter = after, fgUse = percent n}

spec :: Spec
spec = do
    describe "closeToLimit" $
        it "starts at three quarters of the limit" $
            map (closeToLimit . percent) [0, 74, 75, 100] `shouldBe` [False, False, True, True]

    describe "settled" $ do
        let kept = figure "one" 0 Complete 60

        it "takes the figure of a complete collection as it is, however high" $ do
            let latest = figure "one" 10 Complete 90
            settled (Just kept) latest `shouldBe` Just latest

        it "takes a figure that counts garbage while even so it is far from the limit" $ do
            let latest = figure "one" 10 Partial 74
            settled Nothing latest `shouldBe` Just latest

        it "keeps the figure it had for the same databases when garbage may be what brings it close" $
            settled (Just kept) (figure "one" 299 Partial 80) `shouldBe` Just kept

        it "asks for a complete collection once the figure it had is five minutes old" $
            settled (Just kept) (figure "one" 300 Partial 80) `shouldBe` Nothing

        it "asks for a complete collection when the databases are no longer the same" $
            settled (Just kept) (figure "one and two" 10 Partial 80) `shouldBe` Nothing

        it "asks for a complete collection when it has no figure yet" $
            settled Nothing (figure "one" 10 Partial 80) `shouldBe` Nothing
