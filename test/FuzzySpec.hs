{-# LANGUAGE OverloadedStrings #-}

module FuzzySpec (spec) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Vector as V
import Test.Hspec

import Search.BM25 (indexActivities)
import Search.BM25.Types (BM25Index)
import Search.Fuzzy (expandTokens)
import Types

mkActivity :: Text -> [Exchange] -> Activity
mkActivity name xs =
    Activity
        { activityName = name
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "FR"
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

-- Index-builder helper: create a BM25 index over a list of activity names.
indexOfNames :: [Text] -> BM25Index
indexOfNames names =
    indexActivities (V.fromList [mkActivity n [] | n <- names]) M.empty

spec :: Spec
spec = describe "Search.Fuzzy" $ do
    it "passes exact-vocabulary token through at weight 1.0" $ do
        let idx = indexOfNames ["yaourt nature"]
        expandTokens idx ["yaourt"] `shouldBe` [("yaourt", 1.0)]

    it "expands a typo to the nearest vocabulary token at weight 0.5" $ do
        let idx = indexOfNames ["yaourt nature", "lait demi"]
        expandTokens idx ["yaourtt"] `shouldBe` [("yaourt", 0.5)]

    it "expands another typo (viandee → viande)" $ do
        let idx = indexOfNames ["viande de porc", "electricity grid"]
        expandTokens idx ["viandee"] `shouldBe` [("viande", 0.5)]

    it "expands a stem via prefix coverage at weight 0.7" $ do
        let idx = indexOfNames ["electricity grid"]
        expandTokens idx ["electr"] `shouldBe` [("electricity", 0.7)]

    it "expands a longer stem (electri → electricity) at 0.7" $ do
        let idx = indexOfNames ["electricity grid"]
        expandTokens idx ["electri"] `shouldBe` [("electricity", 0.7)]

    it "corrects one letter of a short word, which shares a single trigram with it" $ do
        let idx = indexOfNames ["Soft wheat grain", "Cardboard sheet"]
        map fst (expandTokens idx ["wheet"]) `shouldContain` ["wheat"]

    it "corrects two swapped letters as one typo" $ do
        let idx = indexOfNames ["Soft wheat grain"]
        expandTokens idx ["sotf"] `shouldBe` [("soft", 0.5)]
        expandTokens idx ["whaet"] `shouldBe` [("wheat", 0.5)]

    it "keeps the common word among several one letter away" $ do
        -- Five names one letter from "wheet", the wheat named most often: it
        -- must survive the cut to the closest few.
        let idx =
                indexOfNames
                    ( ["Cardboard sheet", "Steel wheel", "Garden sweet pea", "Tweet archive", "Wheeze relief"]
                        ++ replicate 5 "Soft wheat grain"
                    )
        map fst (expandTokens idx ["wheet"]) `shouldContain` ["wheat"]

    it "gives a known word as many variants as a typo, itself not taking a place" $ do
        let idx = indexOfNames ["trellis poles", "treillis poles", "trellise poles", "trelliss poles"]
        length (expandTokens idx ["trellis"]) `shouldBe` 4

    it "reaches no word two letters from a word the vocabulary holds" $ do
        let idx = indexOfNames ["Potato, canned", "Potash salt"]
        expandTokens idx ["potato"] `shouldBe` [("potato", 1.0)]

    it "merges edit-distance and prefix matches on the same candidate, keeping the higher weight" $ do
        -- "electricit" reaches "electricity" via both edit-distance (1 char)
        -- and prefix-coverage. After merge, the prefix weight (0.7) wins.
        let idx = indexOfNames ["electricity grid"]
        expandTokens idx ["electricit"] `shouldBe` [("electricity", 0.7)]

    it "still expands a short prefix when an edit-distance candidate exists" $ do
        -- 'elec' has an edit-distance neighbour ('elect') in vocab. Before the
        -- merge, that short-circuited prefix expansion and 'electricity' was
        -- never reached, so any user typing 'elec' got zero electricity hits.
        let idx =
                indexOfNames
                    [ "Electricity, high voltage market"
                    , "elect committee report"
                    ]
        map fst (expandTokens idx ["elec"]) `shouldContain` ["electricity"]

    it "keeps long stems like 'electricity' in the prefix expansion of 'elect'" $ do
        -- With many shorter prefix siblings (electric/election/electron…)
        -- a topN=3 cutoff dropped 'electricity'. prefixTopN=10 keeps it.
        let idx =
                indexOfNames
                    [ "Electricity, high voltage"
                    , "election day"
                    , "electrolyte balance"
                    , "electron microscope"
                    , "electric platform"
                    ]
        map fst (expandTokens idx ["elect"]) `shouldContain` ["electricity"]

    it "drops unmatchable tokens" $ do
        let idx = indexOfNames ["yaourt nature", "lait demi"]
        expandTokens idx ["xyzqwert"] `shouldBe` []

    it "does not expand tokens shorter than 4 chars via prefix path" $ do
        -- "ele" has only one trigram, and len < 4; edit distance alone can't
        -- reach "electricity" from "ele". Must drop.
        let idx = indexOfNames ["electricity"]
        expandTokens idx ["ele"] `shouldBe` []

    it "applies length ratio guard on prefix matches" $ do
        -- "elect" (5 chars) should not match a 25-char token
        -- (ratio > 3 – 25/5 = 5). Only the shorter candidate passes.
        let idx =
                indexOfNames
                    [ "electroencephalography used in diagnosis"
                    , "election local"
                    ]
        -- "elect" (len 5): max candidate length = 15.
        -- "electroencephalography" (len 22) is blocked by ratio guard.
        -- "election" (len 8) passes.
        expandTokens idx ["elect"] `shouldBe` [("election", 0.7)]

    it "mixed query: exact + typo carry correct weights" $ do
        let idx = indexOfNames ["yaourt nature", "viande de porc"]
        expandTokens idx ["viande", "yaourtt"]
            `shouldBe` [("viande", 1.0), ("yaourt", 0.5)]

    it "returns exact + close variants when both are in vocabulary (trellis/treillis)" $ do
        -- Real Agribalyse case: two activities use the English and French
        -- spellings. A search for either must surface both; exact ranks first
        -- via the 1.0 vs 0.5 weight gap.
        let idx =
                indexOfNames
                    [ "trellis system wooden poles"
                    , "treillis system wooden poles"
                    ]
        expandTokens idx ["trellis"] `shouldBe` [("trellis", 1.0), ("treillis", 0.5)]
        expandTokens idx ["treillis"] `shouldBe` [("treillis", 1.0), ("trellis", 0.5)]
