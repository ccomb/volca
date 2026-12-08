{-# LANGUAGE OverloadedStrings #-}

module ProductKeySpec (spec) where

import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Test.Hspec

import CrossDBRegionalLCIAFixture (mkActivity)
import OlcaSchema.ProductKey
import Types (Activity (..))

-- A process of a database built in openLCA, which names it after its location.
grid :: Activity
grid = classified "electricity" "production mix" (mkActivity 0 "NG"){activityName = "Electricity, low voltage, production NG, at grid", activityUnit = "kWh"}

classified :: Text -> Text -> Activity -> Activity
classified cat sub a = a{activityClassification = M.fromList [("Category", cat), ("SubCategory", sub)]}

uuid :: Text -> UUID
uuid = fromJust . UUID.fromText

-- Its file identifier, which is openLCA's key for the process.
gridFile, gridProduct :: UUID
gridFile = uuid "ffc21aa2-663f-37ff-9dc7-c624d8647891"
gridProduct = uuid "bde8a35e-aeaf-35d6-ac50-a3270d74ce51"

spec :: Spec
spec = do
    describe "openLcaKey" $
        it "hashes the fields trimmed, joined by a slash and lowercased" $
            openLcaKey ["electricity", "production mix ", "Electricity, low voltage, production NG, at grid {NG}", "kWh", "NG", "false", "U"] `shouldBe` gridFile

    describe "productKeys" $ do
        it "gives a process whose identifier is its own key the product openLCA made of it" $
            M.lookup (gridFile, UUID.nil) (productKeys [((gridFile, UUID.nil), grid)]) `shouldBe` Just (Proven gridProduct)

        it "keys a process its identifier does not prove under the spelling of its database" $ do
            let other = classified "electricity" "production mix" (mkActivity 0 "CH"){activityName = "Electricity, low voltage, at grid", activityUnit = "kWh"}
                otherFile = uuid "00000000-0000-4000-8000-000000000001"
            M.lookup (otherFile, UUID.nil) (productKeys [((gridFile, UUID.nil), grid), ((otherFile, UUID.nil), other)])
                `shouldBe` Just (Assumed (openLcaKey ["electricity", "production mix", "Electricity, low voltage, at grid {CH}", "kWh", "CH", "false"]))

        it "keys nothing in a database none of whose processes is its own key" $
            productKeys [((uuid "00000000-0000-4000-8000-000000000002", UUID.nil), grid)] `shouldBe` M.empty

        it "keys no product of a file of several, whose identifier openLCA keyed for one" $ do
            let several = uuid "00000000-0000-4000-8000-000000000003"
            M.delete (gridFile, UUID.nil) (productKeys [((gridFile, UUID.nil), grid), ((several, UUID.nil), grid), ((several, UUID.fromWords 0 0 0 1), grid)])
                `shouldBe` M.fromList [((several, UUID.nil), Unkeyed), ((several, UUID.fromWords 0 0 0 1), Unkeyed)]

        it "keys no unproven process where as many processes prove each spelling" $ do
            let plainGrid = grid{activityName = "Electricity, high voltage"}
                plainFile = openLcaKey ["electricity", "production mix", "Electricity, high voltage", "kWh", "NG", "false", "U"]
                other = uuid "00000000-0000-4000-8000-000000000004"
            M.lookup (other, UUID.nil) (productKeys [((gridFile, UUID.nil), grid), ((plainFile, UUID.nil), plainGrid), ((other, UUID.nil), grid{activityName = "Heat"})])
                `shouldBe` Just Unkeyed

        it "hashes the location code the file wrote, not the place the reader made of it" $ do
            let europe = grid{activityLocation = "Europe without Switzerland", activityName = "Electricity, at grid"}
                europeFile = openLcaKey ["electricity", "production mix", "Electricity, at grid {RER-CH}", "kWh", "RER-CH", "false", "U"]
            M.lookup (europeFile, UUID.nil) (productKeys [((europeFile, UUID.nil), europe)])
                `shouldBe` Just (Proven (openLcaKey ["electricity", "production mix", "Electricity, at grid {RER-CH}", "kWh", "RER-CH", "false"]))
