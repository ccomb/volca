{-# LANGUAGE OverloadedStrings #-}

{- | Pure-function tests for "API.MCP.Columnar".

The columnar projection is the heart of the @score_activities@ MCP
tool – it decides which keys land at the top level, which columns each
row carries, and how the dominant indicator is shaped. Every branch is
covered here so a wire-shape regression fails fast, independently of
the live server.
-}
module MCPColumnarSpec (spec) where

import API.MCP.Columnar (Detail (..), Projection (..), dominantIndicatorCell, resolveSingleScoringSet, toColumnarBatch)
import API.Types (
    BasisMethods (..),
    BatchImpactsEntry (..),
    BatchImpactsResponse (..),
    FunctionalUnit (..),
    LCIABatchResult (..),
    LCIAResult (..),
    ScoreBasis (..),
    ScoringIndicator (..),
    UnsolvableEntry (..),
 )
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Method.Scoring (readingNotice, weighs)
import Method.Types (ScoringSet (..), ScoringSetOrigin (..))
import Test.Hspec

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | Minimal PEF-shaped set: two primitive indicators, one score named "total".
pefSet :: ScoringSet
pefSet =
    ScoringSet
        { ssName = "PEF"
        , ssUnit = "µPts PEF"
        , ssVariables = M.fromList [("acd", "Acidification"), ("cch", "Climate change")]
        , ssComputed = M.empty
        , ssLabels = M.empty
        , ssNormalization = M.empty
        , ssWeighting = M.empty
        , ssScores = M.fromList [("total", "acd + cch")]
        , ssDisplayMultiplier = Nothing
        , ssUnits = M.empty
        , ssOrigin = DeclaredInConfig
        }

ecsSet :: ScoringSet
ecsSet = pefSet{ssName = "ECS"}

lciaResult :: FunctionalUnit -> LCIAResult
lciaResult fu =
    LCIAResult
        { lrMethodId = UUID.nil
        , lrMethodName = "m"
        , lrCategory = "cch"
        , lrDamageCategory = "cch"
        , lrScore = 1.0
        , lrUnit = "kg CO2 eq"
        , lrNormalizedScore = Nothing
        , lrWeightedScore = Nothing
        , lrMappedFlows = 0
        , lrFunctionalUnit = fu
        , lrTopContributors = []
        , lrWithheld = Nothing
        , lrWithheldDatabases = []
        , lrCutoffInputs = []
        , lrWithheldCutoffs = []
        , lrExchangeContributions = []
        , lrProbableMisses = Nothing
        , lrBasis = Nothing
        }

wood, milk, steak :: FunctionalUnit
wood = FunctionalUnit "m³" "wood"
milk = FunctionalUnit "kg" "milk"
steak = FunctionalUnit "kg" "steak"

-- | Build an entry against a single scoring set, with explicit total + indicators.
mkEntry :: Text -> Text -> FunctionalUnit -> Text -> Double -> [(Text, Double)] -> BatchImpactsEntry
mkEntry pid name fu setName total inds =
    BatchImpactsEntry
        { bieProcessId = pid
        , bieActivityName = name
        , bieProductAmount = Just 1
        , bieProductUnit = Just (fuUnit fu)
        , bieParameterSet = Nothing
        , bieImpacts =
            LCIABatchResult
                { lbrResults = [lciaResult fu]
                , lbrSingleScore = Just total
                , lbrSingleScoreUnit = Just "µPts PEF"
                , lbrNormWeightSetName = Nothing
                , lbrAvailableNWsets = []
                , lbrScoringResults = M.singleton setName (M.singleton "total" total)
                , lbrScoringUnits = M.singleton setName "µPts PEF"
                , lbrScoringIndicators =
                    M.singleton setName $
                        M.fromList [(k, ScoringIndicator (M.findWithDefault k k (ssVariables pefSet)) v) | (k, v) <- inds]
                , lbrScoringRows = M.empty
                , lbrScoringErrors = M.empty
                , lbrCutoffWaste = []
                , lbrWithheld = []
                , lbrCutoffInputs = []
                , lbrWithheldCutoffs = []
                , lbrBasis = Nothing
                , lbrFunctionalUnit = fu
                }
        }

emptyBir :: BatchImpactsResponse
emptyBir = BatchImpactsResponse{birResults = [], birNotFound = [], birInvalid = [], birUnscorable = [], birUnsolvable = [], birRefused = [], birBasis = basis, birReadingNotice = Nothing}

basis :: ScoreBasis
basis = ScoreBasis{sbEngine = "0.0 (test)", sbDatabases = [], sbMethods = BasisMethods{bmCollection = "EF31", bmCopyOf = Nothing, bmModified = False}, sbSubstitutions = [], sbParameterSets = []}

-- ---------------------------------------------------------------------------
-- Spec
-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
    describe "resolveSingleScoringSet" $ do
        it "returns the only configured set when caller passes none" $
            resolveSingleScoringSet [] [pefSet] `shouldBe` Right pefSet

        it "errors when nothing is configured" $
            resolveSingleScoringSet [] [] `shouldBe` Left "No scoring sets configured on this method collection."

        it "errors when multiple are configured and caller picks none, with each call that would work" $
            resolveSingleScoringSet [] [pefSet, ecsSet, ecsSet{ssName = "Carbon footprint"}]
                `shouldBe` Left "This method collection has several scoring sets, and score_activities scores one per call. Name one: \"scoring_sets\":[\"PEF\"] or \"scoring_sets\":[\"ECS\"] or \"scoring_sets\":[\"Carbon footprint\"]."

        it "accepts the configured set the caller named" $
            resolveSingleScoringSet ["PEF"] [pefSet, ecsSet] `shouldBe` Right pefSet

        it "errors when the requested name is unknown, saying what a scoring set is and each call that would work" $ do
            resolveSingleScoringSet ["Climate change"] [pefSet, ecsSet]
                `shouldBe` Left "There is no scoring set named Climate change on this method collection. A scoring set weighs the method collection's impact categories into a single score: it is neither an impact category nor a method collection. Name one: \"scoring_sets\":[\"PEF\"] or \"scoring_sets\":[\"ECS\"]."
            resolveSingleScoringSet ["PEF"] []
                `shouldBe` Left "There is no scoring set named PEF on this method collection. A scoring set weighs the method collection's impact categories into a single score: it is neither an impact category nor a method collection. This method collection has none."

        it "errors when caller passes more than one name" $
            case resolveSingleScoringSet ["PEF", "ECS"] [pefSet, ecsSet] of
                Left msg -> T.isPrefixOf "score_activities accepts at most one scoring set" msg `shouldBe` True
                Right _ -> expectationFailure "expected Left"

    describe "what a weighted ranking says" $ do
        -- Damages added up in one unit, each at one: no value choice.
        let summed = pefSet{ssName = "Damages", ssWeighting = M.fromList [("acd", 1), ("cch", 1)]}
            normalized = summed{ssName = "Normalized", ssNormalization = M.fromList [("acd", 2), ("cch", 3)]}
            halved = summed{ssName = "Halved", ssWeighting = M.fromList [("acd", 0.5), ("cch", 1)]}
            -- One normalized category scored alone adds nothing up.
            alone = normalized{ssName = "Alone", ssScores = M.fromList [("acd_n", "acd")]}
            coefficient = summed{ssName = "Coefficient", ssScores = M.fromList [("total", "0.5 * acd + cch")]}
            grouped = summed{ssName = "Grouped", ssComputed = M.fromList [("g", "2 * acd + cch")], ssWeighting = M.fromList [("g", 1)], ssScores = M.fromList [("total", "g")]}
            noticeOf set = case toColumnarBatch Nothing "ei" "EF31" (OnScoringSet EveryIndicator set) emptyBir of
                Object km -> KM.lookup (fromText "reading_notice") km
                _ -> Nothing
        it "takes a category counted otherwise than once, or normalized categories added up, for a value choice" $
            map weighs [normalized, halved, coefficient, grouped, summed, alone] `shouldBe` [True, True, True, True, False, False]
        it "names the sets that weigh, and says nothing when none does" $ do
            fmap (T.isInfixOf "Normalized, Halved") (readingNotice [normalized, summed, halved]) `shouldBe` Just True
            readingNotice [summed] `shouldBe` Nothing
        it "heads a ranking under a set that weighs, and only then" $ do
            noticeOf halved `shouldBe` String <$> readingNotice [halved]
            noticeOf summed `shouldBe` Nothing

    describe "toColumnarBatch (homogeneous FU)" $ do
        let bir =
                BatchImpactsResponse
                    { birResults =
                        [ mkEntry "pidA" "oak forestry, RoW" wood "PEF" 10.0 [("acd", 4.0), ("cch", 6.0)]
                        , mkEntry "pidB" "spruce forestry, RoW" wood "PEF" 20.0 [("acd", 5.0), ("cch", 15.0)]
                        ]
                    , birNotFound = []
                    , birInvalid = []
                    , birUnscorable = []
                    , birUnsolvable = []
                    , birRefused = []
                    , birBasis = basis
                    , birReadingNotice = Nothing
                    }
            Object km = toColumnarBatch (Just "https://x") "ei" "EF31" (OnScoringSet EveryIndicator pefSet) bir

        it "uses snake_case top-level keys throughout" $ do
            KM.lookup (fromText "scoring_set") km `shouldBe` Just (String "PEF")
            KM.lookup (fromText "scoring_unit") km `shouldBe` Just (String "µPts PEF")
            KM.lookup (fromText "not_found") km `shouldBe` Just (Array (V.fromList []))
            KM.lookup (fromText "invalid") km `shouldBe` Just (Array (V.fromList []))

        it "says why the set it ranks on gives no score, naming the processes it gives none for" $ do
            let broken = bir{birResults = [if bieProcessId e == "pidB" then e{bieImpacts = (bieImpacts e){lbrScoringErrors = M.singleton "PEF" "Score 'total': no value"}} else e | e <- birResults bir]}
                Object said = toColumnarBatch Nothing "ei" "EF31" (OnScoringSet EveryIndicator pefSet) broken
            KM.lookup (fromText "scoring_errors") said
                `shouldBe` Just (toJSON [object ["reason" .= ("Score 'total': no value" :: Text), "parameter_set" .= (Nothing :: Maybe Int), "process_ids" .= ["pidB" :: Text]]])
            KM.lookup (fromText "scoring_errors") km `shouldBe` Nothing

        it "says once what every score of the batch rests on" $
            KM.lookup (fromText "basis") km `shouldBe` Just (toJSON basis)

        it "lists what the solver has no answer for once per reason and set, with the processes it holds back" $ do
            let loop = "Database 'ei' has no answer to this demand: the upstream processes reach \"left\" (FR)"
                Object refused = toColumnarBatch Nothing "ei" "EF31" (OnScoringSet EveryIndicator pefSet) bir{birUnsolvable = [UnsolvableEntry "pidC" Nothing loop, UnsolvableEntry "pidD" Nothing loop, UnsolvableEntry "pidC" (Just 1) loop]}
            KM.lookup (fromText "unsolvable") refused
                `shouldBe` Just
                    ( toJSON
                        [ object ["reason" .= loop, "parameter_set" .= (Nothing :: Maybe Int), "process_ids" .= ["pidC", "pidD" :: Text]]
                        , object ["reason" .= loop, "parameter_set" .= Just (1 :: Int), "process_ids" .= ["pidC" :: Text]]
                        ]
                    )

        it "hoists functional_unit to top level when all rows share one" $
            KM.lookup (fromText "functional_unit") km `shouldBe` Just (toJSON wood)

        it "emits snake_case fixed columns followed by the sorted indicator keys" $
            KM.lookup (fromText "columns") km
                `shouldBe` Just
                    ( Array
                        ( V.fromList
                            [ String "activity_name"
                            , String "process_id"
                            , String "web_url"
                            , String "total"
                            , String "cutoffs"
                            , String "acd"
                            , String "cch"
                            ]
                        )
                    )

        it "names each impact category key, with the unit its cells are in" $
            KM.lookup (fromText "column_labels") km
                `shouldBe` Just
                    ( object
                        [ "acd" .= object ["label" .= ("Acidification" :: Text), "unit" .= ("µPts PEF" :: Text)]
                        , "cch" .= object ["label" .= ("Climate change" :: Text), "unit" .= ("µPts PEF" :: Text)]
                        ]
                    )

        it "packs each row as a flat array of scalars (no per-row functional_unit cell)" $ do
            let pidARow =
                    Array $
                        V.fromList
                            [ String "oak forestry, RoW"
                            , String "pidA"
                            , String "https://x/db/ei/activity/pidA/impacts/EF31"
                            , Number 10.0
                            , Number 0
                            , Number 4.0
                            , Number 6.0
                            ]
                pidBRow =
                    Array $
                        V.fromList
                            [ String "spruce forestry, RoW"
                            , String "pidB"
                            , String "https://x/db/ei/activity/pidB/impacts/EF31"
                            , Number 20.0
                            , Number 0
                            , Number 5.0
                            , Number 15.0
                            ]
            case KM.lookup (fromText "rows") km of
                Just (Array rs) -> V.toList rs `shouldBe` [pidARow, pidBRow]
                other -> expectationFailure ("expected rows array, got " <> show other)

    describe "toColumnarBatch (on the impact categories)" $ do
        let entry = mkEntry "pidA" "oak forestry, RoW" wood "PEF" 10.0 []
            onCategories = entry{bieImpacts = (bieImpacts entry){lbrResults = [(lciaResult wood){lrMethodName = "Climate change", lrScore = 2.5}]}}
            Object km = toColumnarBatch Nothing "ei" "EF31" OnCategories emptyBir{birResults = [onCategories]}
        it "names each category's score, in its own unit, and gives no total" $ do
            KM.lookup (fromText "columns") km `shouldBe` Just (toJSON ["activity_name", "process_id", "cutoffs", "scores" :: Text])
            KM.lookup (fromText "column_labels") km `shouldBe` Just (object ["Climate change" .= object ["label" .= ("Climate change" :: Text), "unit" .= ("kg CO2 eq" :: Text)]])
            KM.lookup (fromText "rows") km `shouldBe` Just (toJSON [[String "oak forestry, RoW", String "pidA", Number 0, object ["Climate change" .= (2.5 :: Double)]]])
        it "names no scoring set" $
            map (\k -> KM.member (fromText k) km) ["scoring_set", "scoring_unit", "reading_notice"] `shouldBe` [False, False, False]

    describe "toColumnarBatch (heterogeneous FU – the silent-misrepresentation fix)" $ do
        let bir =
                BatchImpactsResponse
                    { birResults =
                        [ mkEntry "pidM" "raw milk, FR" milk "PEF" 1.0 []
                        , mkEntry "pidS" "beef steak, FR" steak "PEF" 30.0 []
                        ]
                    , birNotFound = []
                    , birInvalid = []
                    , birUnscorable = []
                    , birUnsolvable = []
                    , birRefused = []
                    , birBasis = basis
                    , birReadingNotice = Nothing
                    }
            Object km = toColumnarBatch (Just "https://x") "agri" "EF31" (OnScoringSet EveryIndicator pefSet) bir

        it "drops the top-level functional_unit field when rows disagree" $
            KM.lookup (fromText "functional_unit") km `shouldBe` Nothing

        it "inserts functional_unit as a per-row column instead" $
            KM.lookup (fromText "columns") km
                `shouldBe` Just
                    ( Array
                        ( V.fromList
                            [ String "activity_name"
                            , String "process_id"
                            , String "web_url"
                            , String "functional_unit"
                            , String "total"
                            , String "cutoffs"
                            , String "acd"
                            , String "cch"
                            ]
                        )
                    )

        it "carries each row's actual functional unit, not the first row's" $ do
            case KM.lookup (fromText "rows") km of
                Just (Array rs) -> case V.toList rs of
                    [Array a, Array b] -> do
                        V.toList a !! 3 `shouldBe` toJSON milk
                        V.toList b !! 3 `shouldBe` toJSON steak
                    other -> expectationFailure ("expected two rows, got " <> show other)
                other -> expectationFailure ("expected rows array, got " <> show other)

    describe "toColumnarBatch (summary_only)" $ do
        let bir =
                BatchImpactsResponse
                    { birResults =
                        [ mkEntry "pidA" "oak" wood "PEF" 10.0 [("acd", 2.0), ("cch", 8.0)]
                        ]
                    , birNotFound = []
                    , birInvalid = []
                    , birUnscorable = []
                    , birUnsolvable = []
                    , birRefused = []
                    , birBasis = basis
                    , birReadingNotice = Nothing
                    }
            Object km = toColumnarBatch (Just "https://x") "ei" "EF31" (OnScoringSet SummaryOnly pefSet) bir

        it "replaces per-indicator columns with a single dominant_indicator column" $
            KM.lookup (fromText "columns") km
                `shouldBe` Just
                    ( Array
                        ( V.fromList
                            [ String "activity_name"
                            , String "process_id"
                            , String "web_url"
                            , String "total"
                            , String "cutoffs"
                            , String "dominant_indicator"
                            ]
                        )
                    )

        it "fills the cell with a {key, label, share_pct} object, not a delimited string" $ do
            case KM.lookup (fromText "rows") km of
                Just (Array rs) -> case V.toList rs of
                    [Array a] ->
                        last (V.toList a)
                            `shouldBe` object ["key" .= ("cch" :: Text), "label" .= ("Climate change" :: Text), "share_pct" .= (80.0 :: Double)]
                    other -> expectationFailure ("expected one row, got " <> show other)
                other -> expectationFailure ("expected rows array, got " <> show other)

    describe "toColumnarBatch (no frontend bundled – Nothing baseUrl)" $ do
        let bir =
                BatchImpactsResponse
                    { birResults =
                        [ mkEntry "pidA" "oak forestry, RoW" wood "PEF" 10.0 [("acd", 4.0), ("cch", 6.0)]
                        ]
                    , birNotFound = []
                    , birInvalid = []
                    , birUnscorable = []
                    , birUnsolvable = []
                    , birRefused = []
                    , birBasis = basis
                    , birReadingNotice = Nothing
                    }
            Object km = toColumnarBatch Nothing "ei" "EF31" (OnScoringSet EveryIndicator pefSet) bir

        it "drops the web_url column from the header" $
            KM.lookup (fromText "columns") km
                `shouldBe` Just
                    ( Array
                        ( V.fromList
                            [ String "activity_name"
                            , String "process_id"
                            , String "total"
                            , String "cutoffs"
                            , String "acd"
                            , String "cch"
                            ]
                        )
                    )

        it "drops the web_url cell from each row (no dead-link slot)" $
            case KM.lookup (fromText "rows") km of
                Just (Array rs) ->
                    V.toList rs
                        `shouldBe` [ Array $
                                        V.fromList
                                            [ String "oak forestry, RoW"
                                            , String "pidA"
                                            , Number 10.0
                                            , Number 0
                                            , Number 4.0
                                            , Number 6.0
                                            ]
                                   ]
                other -> expectationFailure ("expected rows array, got " <> show other)

    describe "toColumnarBatch (edge: empty results)" $ do
        let Object km = toColumnarBatch (Just "https://x") "ei" "EF31" (OnScoringSet EveryIndicator pefSet) emptyBir

        it "omits top-level functional_unit (nothing to hoist)" $
            KM.lookup (fromText "functional_unit") km `shouldBe` Nothing

        it "still emits scoring_set / scoring_unit / empty rows" $ do
            KM.lookup (fromText "scoring_set") km `shouldBe` Just (String "PEF")
            KM.lookup (fromText "scoring_unit") km `shouldBe` Just (String "µPts PEF")
            KM.lookup (fromText "rows") km `shouldBe` Just (Array (V.fromList []))

    describe "dominantIndicatorCell" $ do
        -- The indicator's siCategory is its display name – it rides along as
        -- 'label' so clients never have to show the raw variable key.
        let inds = M.fromList [("a", ScoringIndicator "a" 1.0), ("b", ScoringIndicator "Big impact" 9.0)]

        it "picks the indicator with the largest absolute share, labelled with its display name" $
            dominantIndicatorCell (Just 10.0) inds
                `shouldBe` object ["key" .= ("b" :: Text), "label" .= ("Big impact" :: Text), "share_pct" .= (90.0 :: Double)]

        it "uses absolute value so negative contributors can win" $
            dominantIndicatorCell
                (Just 10.0)
                (M.fromList [("a", ScoringIndicator "a" 1.0), ("b", ScoringIndicator "Big impact" (-9.0))])
                `shouldBe` object ["key" .= ("b" :: Text), "label" .= ("Big impact" :: Text), "share_pct" .= (90.0 :: Double)]

        it "returns Null when the total is zero (share undefined)" $
            dominantIndicatorCell (Just 0.0) inds `shouldBe` Null

        it "returns Null when the total is missing" $
            dominantIndicatorCell Nothing inds `shouldBe` Null

        it "returns Null when the indicator map is empty" $
            dominantIndicatorCell (Just 10.0) M.empty `shouldBe` Null
