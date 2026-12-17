{-# LANGUAGE OverloadedStrings #-}

module BM25Spec (spec) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (Down (Down))
import Data.Text (Text)
import Data.UUID (nil)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import SubstanceRegistry (Cas (..))
import Test.Hspec

import Search.BM25 (indexActivities, ranked, score)
import Search.Fuzzy (expandTokensGrouped)
import Search.Normalize (tokenize)
import Types

-- | Convenience wrapper: tokenize and tag every term with weight 1.0 (exact).
weighted :: Text -> [(Text, Double)]
weighted q = [(t, 1.0) | t <- tokenize q]

-- Minimal factory helpers ---------------------------------------------------

mkActivity :: Text -> Text -> [Exchange] -> Activity
mkActivity name loc xs =
    Activity
        { activityName = name
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = loc
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines = packExchanges xs
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

mkRefOutput :: UUID -> Exchange
mkRefOutput fid =
    TechnosphereExchange
        { techFlowId = fid
        , techAmount = 1.0
        , techUnitId = nil
        , techRole = ReferenceProduct
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = ""
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

mkFlow :: UUID -> Text -> TechnosphereFlow
mkFlow fid name =
    TechnosphereFlow
        { tfId = fid
        , tfName = name
        , tfUnitId = nil
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

f1 :: UUID
f1 = read "11111111-1111-1111-1111-111111111111"

-- | Return docIds sorted by descending score, filtering out zeros.
ranking :: VU.Vector Double -> [Int]
ranking v =
    map fst
        . sortOn (Down . snd)
        . filter ((> 0) . snd)
        $ zip [0 ..] (VU.toList v)

spec :: Spec
spec = describe "Search.BM25" $ do
    it "ranks the matching document first" $ do
        let acts =
                V.fromList
                    [ mkActivity "Electricity, grid, FR" "FR" []
                    , mkActivity "Viande bovine, steak haché, cru" "FR" []
                    , mkActivity "Lait demi-écrémé" "FR" []
                    ]
            idx = indexActivities acts M.empty
            scores = score idx (weighted "steak hache")
        head (ranking scores) `shouldBe` 1

    it "returns empty results for no query terms" $ do
        let acts = V.fromList [mkActivity "foo" "GLO" []]
            idx = indexActivities acts M.empty
        ranking (score idx []) `shouldBe` []

    it "returns zero scores when no term matches" $ do
        let acts = V.fromList [mkActivity "Electricity" "FR" []]
            idx = indexActivities acts M.empty
        ranking (score idx (weighted "steak")) `shouldBe` []

    it "matches reference product names too" $ do
        let flows = M.fromList [(f1, mkFlow f1 "Lait, demi-écrémé")]
            acts =
                V.fromList
                    [ mkActivity "Production activity alpha" "FR" [mkRefOutput f1]
                    , mkActivity "Electricity, grid" "FR" []
                    ]
            idx = indexActivities acts flows
            scores = score idx (weighted "lait")
        head (ranking scores) `shouldBe` 0

    it "is accent- and case-insensitive" $ do
        let acts =
                V.fromList
                    [ mkActivity "Steak haché 15% MG" "FR" []
                    , mkActivity "Electricity" "FR" []
                    ]
            idx = indexActivities acts M.empty
        head (ranking (score idx (weighted "HACHE"))) `shouldBe` 0
        head (ranking (score idx (weighted "Haché"))) `shouldBe` 0
        head (ranking (score idx (weighted "hache"))) `shouldBe` 0

    it "prefers shorter documents with the same term (BM25 length normalization)" $ do
        let short = "Bovine steak"
            longTxt = "Bovine steak cooked in a long-winded description with many extra words only tangentially related"
            acts =
                V.fromList
                    [ mkActivity longTxt "FR" []
                    , mkActivity short "FR" []
                    ]
            idx = indexActivities acts M.empty
            scores = score idx (weighted "bovine steak")
        head (ranking scores) `shouldBe` 1

    it "retrieves docs matching any query term (not AND-of-tokens)" $ do
        -- Query 'steak viande'. Doc 0 has only 'steak', doc 1 has only 'viande'.
        -- An AND filter would exclude both; BM25 must retrieve both.
        let acts =
                V.fromList
                    [ mkActivity "Steak haché grillé" "FR" []
                    , mkActivity "Viande de porc" "FR" []
                    , mkActivity "Electricity, grid" "FR" []
                    ]
            idx = indexActivities acts M.empty
            scores = score idx (weighted "steak viande")
            retrieved = ranking scores
        length retrieved `shouldBe` 2
        retrieved `shouldContain` [0]
        retrieved `shouldContain` [1]

    it "does not index location – query 'FR' does not match FR-located activity" $ do
        -- Location is a structured filter (geoParam), not a ranking signal.
        -- An activity whose name doesn't contain 'FR' must not score on 'FR'
        -- even if its location is 'FR'.
        let acts =
                V.fromList
                    [ mkActivity "Lait demi-écrémé" "FR" []
                    , mkActivity "Electricity grid" "FR" []
                    ]
            idx = indexActivities acts M.empty
            scores = score idx (weighted "FR")
        ranking scores `shouldBe` []

    it "ranks every name holding the word typed above a short name holding only a variant" $ do
        -- "glasswort" is a prefix variant of "glass"; its name is short and
        -- scored above long names that hold "glass" itself.
        let acts =
                V.fromList
                    [ mkActivity "Glasswort, consumption mix" "FR" []
                    , mkActivity "Jam, processed in FR, ambient, long shelf life, glass jar with capsule, at supermarket" "FR" []
                    , mkActivity "Electricity, grid" "FR" []
                    ]
            idx = indexActivities acts M.empty
            query = zip ["glass"] (expandTokensGrouped idx ["glass"])
        map fst (ranked idx query) `shouldBe` [1, 0]

    it "ranks a name holding more of the words typed first" $ do
        let acts =
                V.fromList
                    [ mkActivity "Common components" "FR" []
                    , mkActivity "Wheat grain, common wheat, at farm gate, conventional, organic farming practices" "FR" []
                    ]
            idx = indexActivities acts M.empty
            query = zip ["common", "wheat"] (expandTokensGrouped idx ["common", "wheat"])
        map fst (ranked idx query) `shouldBe` [1, 0]

    it "ranks a name holding the rare word typed above names holding only common ones" $ do
        -- No name says "market for bread": the bread name holds the word
        -- that tells the query apart, the markets only the common ones.
        let acts =
                V.fromList
                    ( mkActivity "Bread production" "FR" []
                        : [mkActivity ("market for " <> p) "FR" [] | p <- ["coffee", "tea", "salt", "sugar", "rice", "milk"]]
                    )
            idx = indexActivities acts M.empty
            query = zip ["market", "for", "bread"] (expandTokensGrouped idx ["market", "for", "bread"])
        take 1 (map fst (ranked idx query)) `shouldBe` [0]
