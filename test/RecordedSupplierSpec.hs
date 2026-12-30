{-# LANGUAGE OverloadedStrings #-}

{- | A line whose supplier was found by its identifier and recorded with it. It
buys from that supplier, or from nothing: a namesake never takes its place.
-}
module RecordedSupplierSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Test.Hspec

import Database.Author (ExchangeSelector (..), lineSelector, selectorPredicate)
import Database.Line (Bought (..), Quantity (..), recorded, supplierLine, treatmentLine)
import Database.MatrixBuild (findProducer, linkedProducer)
import Database.RecipeFile (SupplierHome (..))
import Draw (LineKey (..), drawnLineAt, drawnLineKey)
import RecipeFixture
import Service (wasteRoleOf)
import TestHelpers (kgUnit)
import Tree (childTarget)
import Types

spec :: Spec
spec = describe "RecordedSupplier" claims

claims :: Spec
claims = describe "claim" $ do
    it "reads on the wire as it was written, wherever the supplier is" $
        map (decode . encode) [here, elsewhere] `shouldBe` [Just here, Just elsewhere]

    it "says the database of the supplier, none for the one that holds the line" $ do
        toJSON here `shouldBe` onWire Null farmRef
        toJSON elsewhere `shouldBe` onWire (String "background") compostRef

    it "names an activity by its identifier, and none by name" $ do
        map claimedId [here, elsewhere] `shouldBe` [Just (prActivity farmRef), Just (prActivity compostRef)]
        map claimedName [here, elsewhere] `shouldBe` [Nothing, Nothing]

    it "is drawn as a line that states the same identifier" $
        fmap (lkSupplier . drawnLineKey) (drawnLineAt (prActivity farmRef) [bought (In "background") compostRef] 0)
            `shouldBe` Just ("id:" <> UUID.toText (prActivity compostRef) <> "@")

    it "links a supplier of this database at once, and leaves another one to linking" $ do
        boLink (recorded Here farmRef) `shouldBe` Just (prActivity farmRef)
        boLink (recorded (In "background") compostRef) `shouldBe` Nothing

    it "names a treatment on a waste handed over, though none is linked" $
        wasteRoleOf Nothing (treated (In "background") compostRef) `shouldBe` Just TreatmentNotLoaded

    it "is selected by its supplier, two suppliers of one product being two selections" $ do
        let lines' = [bought (In "background") gridInRef, bought (In "background") gridTrRef]
        map lineSelector lines' `shouldBe` [Just (SelectInput (processRefText ref)) | ref <- [gridInRef, gridTrRef]]
        [[either (const False) ($ line) (selectorPredicate selector) | line <- lines'] | Just selector <- map lineSelector lines'] `shouldBe` [[True, False], [False, True]]

    it "is selected by its treatment on a waste handed over" $ do
        let line = treated (In "background") compostRef
        lineSelector line `shouldBe` Just (SelectWaste (processRefText compostRef))
        fmap ($ line) (either (const Nothing) Just (selectorPredicate (SelectWaste (UUID.toText (prActivity compostRef))))) `shouldBe` Just True

    it "is not among the lines that name no supplier" $ do
        chosen (SelectUnlinkedInput (prProduct compostRef) Nothing) (bought (In "background") compostRef) `shouldBe` False
        chosen (SelectUnlinkedWaste (prProduct compostRef) Nothing) (treated (In "background") compostRef) `shouldBe` False

    it "is a missing process in a tree, under the identifier recorded" $
        withRecorded $ \db ->
            fmap (either Just (const Nothing)) (childTarget db (bought (In "background") compostRef)) `shouldBe` Just (Just (prActivity compostRef))

    it "draws nothing from a process of this database that has the same identifier" $
        withRecorded $ \db -> do
            let line = bought (In "background") farmRef
            findProducer (dbProcessIdLookup db) line `shouldBe` Nothing
            linkedProducer db line `shouldBe` Nothing

    it "is what the lines of a model state" $
        withRecorded $ \db -> do
            let suppliersOf ref = [exchangeSupplierClaim ex | Just pid <- [findProcessId db (prActivity ref) (prProduct ref)], ex <- exchanges (dbActivities db V.! fromIntegral pid), isTechnosphereExchange ex, exchangeIsInput ex]
            suppliersOf farmRef `shouldBe` [elsewhere]
            suppliersOf ginningRef `shouldBe` here : [ClaimRecorded (RecordedSupplier (In "background") (prActivity ref)) | ref <- [gridInRef, lorryRef]]
  where
    here, elsewhere :: SupplierClaim
    here = ClaimRecorded (RecordedSupplier Here (prActivity farmRef))
    elsewhere = ClaimRecorded (RecordedSupplier (In "background") (prActivity compostRef))

    onWire :: Value -> ProcessRef -> Value
    onWire database ref = object ["tag" .= ("ClaimRecorded" :: Text), "contents" .= object ["database" .= database, "activity" .= prActivity ref]]

    chosen :: ExchangeSelector -> Exchange -> Bool
    chosen selector line = either (error . T.unpack) ($ line) (selectorPredicate selector)

bought, treated :: SupplierHome -> ProcessRef -> Exchange
bought home ref = supplierLine (recorded home ref) (Quantity 1 kgUnit Nothing)
treated home ref = treatmentLine (recorded home ref) (Quantity 1 kgUnit Nothing)

withRecorded :: (Database -> Expectation) -> Expectation
withRecorded check = either (expectationFailure . T.unpack) check recordedDb
