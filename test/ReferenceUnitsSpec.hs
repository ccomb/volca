{-# LANGUAGE OverloadedStrings #-}

module ReferenceUnitsSpec (spec) where

import Builtin (BuiltinTable (..), builtinContent, builtinOpenLcaUnits)
import qualified Data.Text as T
import OlcaSchema.ReferenceUnits
import Test.Hspec
import UnitConversion (buildFromCSV)

spec :: Spec
spec = do
    let units = either (error . T.unpack) id (buildFromCSV (builtinContent BuiltinUnits))
        writtenAs name = fmap (\(WrittenUnit g u) -> (rgName g, ruName u)) (referenceUnitFor units shippedReferenceUnits name)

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
        it "takes one of two spellings of the same unit in a group" $ do
            fmap fst (writtenAs "litre") `shouldBe` Just "Units of volume"
            fmap fst (writtenAs "tonne") `shouldBe` Just "Units of mass"
        it "gives none where openLCA has no unit of that quantity" $
            writtenAs "km/h" `shouldBe` Nothing
        it "gives none to a unit the engine does not know" $
            writtenAs "furlong of joy" `shouldBe` Nothing
