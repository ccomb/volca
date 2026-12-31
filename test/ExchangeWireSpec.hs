{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | An exchange says on the wire how its source designates its supplier.

The claim is a sum type inside the engine, and a client has to be able to read
it: which constructor, and what it carries. This holds the two shapes that
answer that - the key on a line, and the property on the schema a client
generates from.
-}
module ExchangeWireSpec (spec) where

import Data.Aeson (Key, Value (..), decode, encode, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map as M
import Data.OpenApi (toSchema)
import Data.Proxy (Proxy (..))
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Test.Hspec

import Types

spec :: Spec
spec = describe "the wire shape of an exchange" $ do
    it "declares the claim on both lines that carry one" $
        declaring "supplierClaim" `shouldBe` ["TechnosphereExchange", "WasteExchange"]

    it "does not promise the CAS number of a flow, which is null when the flow states none" $
        [keyOf "required" (toJSON s) >>= fields | s <- [toSchema (Proxy :: Proxy TechnosphereFlow), toSchema (Proxy :: Proxy BiosphereFlow), toSchema (Proxy :: Proxy WasteFlow)]]
            `shouldSatisfy` all (maybe False (\names -> "cAS" `notElem` names && "name" `elem` names))

    it "does not promise the database of a recorded supplier, which is null for the one that holds the line" $
        (keyOf "required" (toJSON (toSchema (Proxy :: Proxy RecordedSupplier))) >>= fields) `shouldBe` Just ["activity"]

    it "says nothing of it on a biosphere line, which designates no supplier" $
        keyOf "supplierClaim" (toJSON bioEx) `shouldBe` Nothing

    it "names the activity a row claims by name" $
        keyOf "supplierClaim" (toJSON techEx{techSupplierClaim = ClaimByName "market for electricity"})
            `shouldBe` Just (object ["tag" .= ("ClaimByName" :: T.Text), "contents" .= ("market for electricity" :: T.Text)])

    it "carries nothing beside the tag when the product row is the claim" $
        keyOf "supplierClaim" (toJSON techEx)
            `shouldBe` Just (object ["tag" .= ("ClaimByProduct" :: T.Text)])

    it "marks a product divided line by line, and gives it no percentage" $
        keyOf "share" (toJSON techEx{techShare = Just ShareByLine})
            `shouldBe` Just (object ["byLine" .= True])

    it "keeps the shape of a declared share" $
        keyOf "share" (toJSON techEx{techShare = Just (ShareDeclared (DeclaredShare 80 Nothing Nothing))})
            `shouldBe` Just (object ["percent" .= (80 :: Double), "formula" .= Null, "by" .= Null])

    it "reads both shapes back" $
        map (decode . encode) [ShareByLine, ShareDeclared (DeclaredShare 80 (Just "f") (Just Price))]
            `shouldBe` map Just [ShareByLine, ShareDeclared (DeclaredShare 80 (Just "f") (Just Price))]

    describe "its spread" $ do
        let Right wide = lognormalSpread 1.5
            spreadEx = bioEx{bioAmount = 4, bioSpread = Just wide}
        it "is declared on all three lines" $
            declaring "spread" `shouldBe` ["TechnosphereExchange", "BiosphereExchange", "WasteExchange"]
        it "is written in the numbers of the amount, as a parameter's uncertainty is" $
            keyOf "spread" (toJSON spreadEx) `shouldBe` Just (toJSON (Lognormal 4 1.5))
        it "is null when the source states none" $
            keyOf "spread" (toJSON bioEx) `shouldBe` Just Null
        it "reads back around the amount it is written beside" $
            decode (encode spreadEx) `shouldBe` Just spreadEx
        it "is none on an amount of 0, where every draw is 0, and the line still reads back" $ do
            let zero = spreadEx{bioAmount = 0}
            keyOf "spread" (toJSON zero) `shouldBe` Just Null
            decode (encode zero) `shouldBe` Just zero{bioSpread = Nothing}

-- | The value an object gives a key, when it is an object and gives it one.
keyOf :: Key -> Value -> Maybe Value
keyOf k (Object o) = KM.lookup k o
keyOf _ _ = Nothing

-- | The names a JSON array lists.
fields :: Value -> Maybe [Value]
fields = \case
    Array names -> Just (V.toList names)
    _ -> Nothing

{- | Titles of the exchange constructors whose published schema declares @key@,
read from the schema as a consumer reads it: as JSON.
-}
declaring :: Key -> [T.Text]
declaring key =
    [ title
    | Just (Array members) <- [keyOf "oneOf" (toJSON (toSchema (Proxy :: Proxy Exchange)))]
    , member <- V.toList members
    , Just (String title) <- [keyOf "title" member]
    , Just props <- [keyOf "properties" member]
    , Just _ <- [keyOf key props]
    ]

techEx :: Exchange
techEx =
    TechnosphereExchange
        { techFlowId = UUID.nil
        , techAmount = 1.0
        , techUnitId = UUID.nil
        , techRole = Input
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = "GLO"
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

bioEx :: Exchange
bioEx =
    BiosphereExchange
        { bioFlowId = UUID.nil
        , bioAmount = 1.0
        , bioUnitId = UUID.nil
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }
