module MemoryUseSpec (spec) where

import MemoryUse (Collection (..), MemoryUse (..), closeToLimit, settled)
import Test.Hspec

-- | A use of so many hundredths of the limit.
percent :: Int -> MemoryUse
percent n = MemoryUse{muHeld = fromIntegral n, muLimit = 100}

spec :: Spec
spec = do
    describe "closeToLimit" $
        it "starts at three quarters of the limit" $
            map (closeToLimit . percent) [0, 74, 75, 100] `shouldBe` [False, False, True, True]

    describe "settled" $ do
        it "takes the figure of a complete collection as it is, however high" $
            settled (Just ("one", percent 60)) "one" (Complete, percent 90) `shouldBe` Just (percent 90)

        it "takes a figure that counts garbage while even so it is far from the limit" $
            settled Nothing "one" (Partial, percent 74) `shouldBe` Just (percent 74)

        it "keeps the figure it had for the same databases when garbage may be what brings it close" $
            settled (Just ("one", percent 60)) "one" (Partial, percent 80) `shouldBe` Just (percent 60)

        it "asks for a complete collection when the databases are no longer the same" $
            settled (Just ("one", percent 60)) "one and two" (Partial, percent 80) `shouldBe` Nothing

        it "asks for a complete collection when it has no figure yet" $
            settled Nothing "one" (Partial, percent 80) `shouldBe` Nothing
