{-# LANGUAGE OverloadedStrings #-}

module ReferenceUnitsSpec (spec) where

import Builtin (BuiltinTable (..), builtinContent, builtinOpenLcaUnits)
import Data.Bifunctor (bimap)
import qualified Data.Text as T
import OlcaSchema.ReferenceUnits
import Test.Hspec
import UnitConversion (buildFromCSV)

spec :: Spec
spec = do
    let units = either (error . T.unpack) id (buildFromCSV (builtinContent BuiltinUnits))
        writtenAs name = fmap (bimap rgName ruName) (referenceUnitFor units shippedReferenceUnits name)

    describe "the table the binary carries" $
        it "reads whole, one reference unit per group" $
            fmap length (parseReferenceUnits builtinOpenLcaUnits) `shouldBe` Right 18

    describe "referenceUnitFor" $ do
        it "takes the unit of the same name" $ do
            writtenAs "kWh" `shouldBe` Just ("Units of energy", "kWh")
            writtenAs "kg" `shouldBe` Just ("Units of mass", "kg")
        it "else the reference unit measuring the same quantity by the same factor" $ do
            writtenAs "p" `shouldBe` Just ("Units of count", "Item(s)")
            writtenAs "tkm" `shouldBe` Just ("Units of mass*length", "t*km")
            writtenAs "hr" `shouldBe` Just ("Units of time", "h")
        it "gives none where openLCA has no unit of that quantity" $
            writtenAs "km/h" `shouldBe` Nothing
        it "gives none to a unit the engine does not know" $
            writtenAs "furlong of joy" `shouldBe` Nothing
