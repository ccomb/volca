{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | Splitting the gap between two processes' scores onto their paired lines.

Each case builds the two sides by hand: the lines, what each position adds to
the score, and the supplier each position draws on.
-}
module ScoreDifferenceSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID.V5 as V5
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Gen, choose, elements, forAll, listOf1, oneof)

import API.Types (LineRole (..))
import Service.Compare (LineGroup (..), Sides (..))
import Service.ScoreDifference
import Types (BioDirection (..), TechRole (..))

-- | A group of lines of one flow, named so that the same name is the same flow.
group :: Text -> LineRole -> [(Text, Double)] -> [Int] -> LineGroup
group name role amounts positions =
    LineGroup
        { lgFlowId = V5.generateNamed V5.namespaceOID (map (fromIntegral . fromEnum) (T.unpack name))
        , lgFlowName = name
        , lgNameKey = Just name
        , lgCompartment = Nothing
        , lgRole = role
        , lgAmounts = M.fromList amounts
        , lgSuppliers = map (const Nothing) positions
        , lgMakers = map (const Nothing) positions
        , lgPositions = positions
        }

input :: LineRole
input = TechLine Input

side :: [LineGroup] -> [(Int, Double)] -> [(Int, Drawn)] -> SideLines
side groups contributions suppliers =
    SideLines
        { slGroups = groups
        , slContributionAt = M.fromList contributions
        , slSupplierAt = M.fromList suppliers
        , slWeightsAt = M.empty
        , slLinkOnly = M.empty
        , slPerUnit = 1
        }

s0, s1 :: ProcessAt
s0 = ProcessAt "a" "s0"
s1 = ProcessAt "b" "s1"

-- | The steel line of the worked example: 2 kg adding 0.5, then 3 kg adding 1.2.
steel :: Sides SideLines
steel =
    Sides
        (side [group "steel" input [("kg", 2)] [0]] [(0, 0.5)] [(0, Drawn s0 1)])
        (side [group "steel" input [("kg", 3)] [0]] [(0, 1.2)] [(0, Drawn s1 1)])

kilos :: Double -> M.Map Text Double
kilos = M.singleton "kg"

shown :: Sides SideLines -> Sides Side
shown = fmap Shown

swapped :: Sides a -> Sides a
swapped (Sides b o) = Sides o b

atScaleOne :: Sides ProcessAt -> Maybe Double
atScaleOne = const (Just 1)

bodies :: Sides SideLines -> [PartBody]
bodies = map ptBody . explain atScaleOne . shown

-- | The one split of an answer, or a failure naming what came instead.
soleSplit :: [Part] -> IO Split
soleSplit parts = case map ptBody parts of
    [SplitPart split] -> pure split
    other -> expectationFailure ("expected one split part, got " <> show other) >> fail "no split"

splitCore :: Split -> Core
splitCore (TechSplit k _) = k
splitCore (EmissionSplit k) = k

openingOf :: Split -> Maybe Opening
openingOf (TechSplit _ o) = o
openingOf (EmissionSplit _) = Nothing

within :: Double -> Double -> Double -> Expectation
within tolerance expected actual =
    abs (actual - expected) <= tolerance `shouldBe` True

spec :: Spec
spec = describe "Service.ScoreDifference" $ do
    describe "splitting a line" $ do
        it "splits a line at the midpoint" $ do
            split <- soleSplit (explain atScaleOne (shown steel))
            within 1e-12 0.325 (amountPart (splitCore split))
            within 1e-12 0.375 (supplierPart (splitCore split))
            openingOf split `shouldBe` Just (Opening (Sides s0 s1) 2.5)

        it "negates every part when the sides swap" $ do
            split <- soleSplit (explain atScaleOne (shown (swapped steel)))
            within 1e-12 (-0.325) (amountPart (splitCore split))
            within 1e-12 (-0.375) (supplierPart (splitCore split))

        it "opens nothing when both sides draw on one supplier" $ do
            let sameSupplier = steel{otherSide = (otherSide steel){slSupplierAt = M.fromList [(0, Drawn s0 1)]}}
            split <- soleSplit (explain atScaleOne (shown sameSupplier))
            openingOf split `shouldBe` Nothing

        it "opens nothing when the suppliers have no common basis or their conversions disagree" $ do
            noBasis <- soleSplit (explain (const Nothing) (shown steel))
            openingOf noBasis `shouldBe` Nothing
            let doubled = steel{otherSide = (otherSide steel){slSupplierAt = M.fromList [(0, Drawn s1 2)]}}
            disagreeing <- soleSplit (explain atScaleOne (shown doubled))
            openingOf disagreeing `shouldBe` Nothing

        it "opens nothing when a line of the group draws on no supplier" $ do
            let twoLines = steel{baseSide = side [group "steel" input [("kg", 2)] [0, 1]] [(0, 0.3), (1, 0.2)] [(0, Drawn s0 1)]}
            split <- soleSplit (explain atScaleOne (shown twoLines))
            openingOf split `shouldBe` Nothing
            within 1e-12 0.375 (supplierPart (splitCore split))

        it "splits a line whose supplier no database holds on one side" $ do
            let unheld = steel{baseSide = side [group "steel" input [("kg", 2)] [0]] [(0, 0)] []}
            split <- soleSplit (explain atScaleOne (shown unheld))
            within 1e-12 0.2 (amountPart (splitCore split))
            within 1e-12 1.0 (supplierPart (splitCore split))
            openingOf split `shouldBe` Nothing

        it "names why a line is not split" $ do
            let twoSuppliers = steel{baseSide = side [group "steel" input [("kg", 2)] [0, 1]] [(0, 0.3), (1, 0.2)] [(0, Drawn s0 1), (1, Drawn (ProcessAt "a" "s2") 1)]}
            bodies twoSuppliers `shouldBe` [Unsplit (Sides (kilos 2) (kilos 3)) (Sides 0.5 1.2) SeveralSuppliers]
            let inGrams = steel{otherSide = (otherSide steel){slGroups = [group "steel" input [("g", 3000)] [0]]}}
            bodies inGrams `shouldBe` [Unsplit (Sides (kilos 2) (M.fromList [("g", 3000)])) (Sides 0.5 1.2) (DifferentUnits "kg" "g")]
            let twoUnits = steel{otherSide = (otherSide steel){slGroups = [group "steel" input [("g", 3000), ("kg", 1)] [0]]}}
            bodies twoUnits `shouldBe` [Unsplit (Sides (kilos 2) (M.fromList [("g", 3000), ("kg", 1)])) (Sides 0.5 1.2) (SeveralUnits ["kg"] ["g", "kg"])]
            let noAmount = steel{baseSide = (baseSide steel){slGroups = [group "steel" input [("kg", 0)] [0]]}}
            bodies noAmount `shouldBe` [Unsplit (Sides (kilos 0) (kilos 3)) (Sides 0.5 1.2) ZeroAmount]

        it "splits an emission with no opening" $ do
            let co2 = BioLine Emission
                emission =
                    Sides
                        (side [group "carbon dioxide" co2 [("kg", 2)] [0]] [(0, 2)] [])
                        (side [group "carbon dioxide" co2 [("kg", 3)] [0]] [(0, 3)] [])
            split <- soleSplit (explain atScaleOne (shown emission))
            case split of
                EmissionSplit k -> within 1e-12 1 (amountPart k)
                TechSplit _ _ -> expectationFailure "an emission split as a consumed product"

    -- 3 kg on the base, 7 kg on the other: the contributions do not divide back to their weights in floats.
    describe "a line's weight on each side" $ do
        let steelAt w q draw = (side [group "steel" input [("kg", q)] [0]] [(0, q * w)] [(0, draw)]){slWeightsAt = M.fromList [(0, [w])]}
            co2At w q = (side [group "carbon dioxide" (BioLine Emission) [("kg", q)] [0]] [(0, q * w)] []){slWeightsAt = M.fromList [(0, [w])]}
            halves split = (supplierPart (splitCore split), amountPart (splitCore split))
            -- A supplier part of its own, the halves adding up to the gap, and nothing to open.
            ownWeights w1 split = do
                (supplierPart (splitCore split) /= 0, openingOf split) `shouldBe` (True, Nothing)
                within 1e-12 (7 * w1 - 3 * 0.1) (uncurry (+) (halves split))

        it "gives a line weighed the same on both sides no supplier part, the whole change to its amount" $ do
            split <- soleSplit (explain atScaleOne (shown (Sides (steelAt 0.1 3 (Drawn s0 1)) (steelAt 0.1 7 (Drawn s0 1)))))
            (halves split, openingOf split) `shouldBe` ((0, 7 * 0.1 - 3 * 0.1), Nothing)
            emitted <- soleSplit (explain atScaleOne (shown (Sides (co2At 0.1 3) (co2At 0.1 7))))
            halves emitted `shouldBe` (0, 7 * 0.1 - 3 * 0.1)

        it "splits a line drawn on one supplier that each side scores on its own path" $ do
            split <- soleSplit (explain atScaleOne (shown (Sides (steelAt 0.1 3 (Drawn s0 1)) (steelAt 0.2 7 (Drawn s0 1)))))
            ownWeights 0.2 split

        it "splits a line drawn on one supplier at two conversions" $ do
            split <- soleSplit (explain atScaleOne (shown (Sides (steelAt 0.1 3 (Drawn s0 1)) (steelAt 0.2 7 (Drawn s0 2)))))
            ownWeights 0.2 split

        it "splits an emission at two factors" $ do
            emitted <- soleSplit (explain atScaleOne (shown (Sides (co2At 0.1 3) (co2At 0.2 7))))
            ownWeights 0.2 emitted

    describe "lines without a pair" $ do
        it "lists a line on one side only as added or removed" $ do
            let lines' =
                    Sides
                        (side [group "steel" input [("kg", 2)] [0], group "zinc" input [("kg", 1)] [1]] [(0, 0.5), (1, 0.1)] [])
                        (side [group "steel" input [("kg", 2)] [0], group "copper" input [("kg", 4)] [1]] [(0, 0.5), (1, 0.7)] [])
                named = [(name, body) | Part (OnLine name _ _) body <- explain atScaleOne (shown lines')]
            named `shouldBe` [("zinc", Removed (M.fromList [("kg", 1)]) 0.1), ("copper", Added (M.fromList [("kg", 4)]) 0.7)]

        it "lists ambiguous lines as removed and added" $ do
            let ambiguous =
                    Sides
                        (side [group "steel" input [("kg", 2)] [0], group "steel" input [("kg", 1)] [1]] [(0, 0.5), (1, 0.2)] [])
                        (side [group "steel" input [("kg", 3)] [0]] [(0, 1.2)] [])
            bodies ambiguous `shouldBe` [Removed (M.fromList [("kg", 2)]) 0.5, Removed (M.fromList [("kg", 1)]) 0.2, Added (M.fromList [("kg", 3)]) 1.2]

        it "leaves out every part that adds nothing" $ do
            let quiet =
                    Sides
                        ( side
                            [group "bread" (TechLine ReferenceProduct) [("kg", 1)] [0], group "water" input [("kg", 2)] [1], group "steel" input [("kg", 2)] [2], group "salt" input [("kg", 1)] [3]]
                            [(1, 0), (2, 0.5), (3, 0.2)]
                            [(2, Drawn s0 1), (3, Drawn s0 1)]
                        )
                        ( side
                            [group "loaf" (TechLine ReferenceProduct) [("kg", 1)] [0], group "water" input [("kg", 3)] [1], group "steel" input [("kg", 2)] [2], group "salt" input [("kg", 2)] [3]]
                            [(1, 0), (2, 0.5), (3, 0.3)]
                            [(2, Drawn s0 1), (3, Drawn s0 1)]
                        )
            [name | Part (OnLine name _ _) _ <- explain atScaleOne (shown quiet)] `shouldBe` ["salt"]

        it "pairs links that answer no line by their supplier" $ do
            let grid = ProcessAt "x" "grid"
                heat = ProcessAt "x" "heat"
                linked = LinkOnlyLine "electricity" "kWh"
                links =
                    Sides
                        ((side [] [] []){slLinkOnly = M.fromList [(grid, linked 2 0.5)]})
                        ((side [] [] []){slLinkOnly = M.fromList [(grid, linked 3 1.2), (heat, LinkOnlyLine "heat" "MJ" 1 0.4)]})
            case explain atScaleOne (shown links) of
                [Part (OnLink "electricity") (SplitPart (TechSplit k Nothing)), Part (OnLink "heat") (Added amounts 0.4)] -> do
                    within 1e-12 0.325 (amountPart k)
                    amounts `shouldBe` M.fromList [("MJ", 1)]
                other -> expectationFailure ("unexpected parts " <> show other)

        it "gives a withheld side as one part and the other side lines as added" $ do
            let other = side [group "steel" input [("kg", 2)] [0], group "zinc" input [("kg", 1)] [1]] [(0, 1.0), (1, 0.5)] []
                parts = explain atScaleOne (Sides (Withheld "lic" 2.0) (Shown other))
            map ptBody parts `shouldBe` [WithheldPart "lic" (Sides 2.0 0), Added (M.fromList [("kg", 2)]) 1.0, Added (M.fromList [("kg", 1)]) 0.5]
            take 1 (map ptLine parts) `shouldBe` [WholeSide "lic"]

        it "gives two sides one database withholds as one part, none when their ends agree" $ do
            map ptBody (explain atScaleOne (Sides (Withheld "lic" 2.0) (Withheld "lic" 3.0))) `shouldBe` [WithheldPart "lic" (Sides 2.0 3.0)]
            explain atScaleOne (Sides (Withheld "lic" 2.0) (Withheld "lic" 2.0)) `shouldBe` []
            map ptLine (explain atScaleOne (Sides (Withheld "lic" 2.0) (Withheld "own" 3.0))) `shouldBe` [WholeSide "lic", WholeSide "own"]

    describe "summary" $ do
        let part = Part (OnLink "x")
            parts = [part (Added M.empty 0.5), part (Removed M.empty 0.2), part (Added M.empty 0.1)]
        it "keeps a split whose two halves cancel among the largest" $ do
            -- 1 kg adding 1, then 2 kg adding 1: amount part 0.75, supplier part -0.75, nothing to the gap.
            cancelling <- maybe (fail "no core") pure (core "kg" OwnWeights Measures{meAmounts = Sides 1 2, meContributions = Sides 1 1})
            let split = part (SplitPart (EmissionSplit cancelling))
                summary = summarise 2 (Ends 1.0 1.6 1) (parts ++ [split])
            map ptBody (suParts summary) `shouldBe` [ptBody split, Added M.empty 0.5]

        it "sums the parts beyond the limit, and gives the rest" $ do
            let summary = summarise 2 (Ends 1.0 1.4 1) parts
            map partDelta (suParts summary) `shouldBe` [0.5, -0.2]
            suOthers summary `shouldBe` Just (Others 1 0.1)
            within 1e-12 0.4 (suSum summary)
            within 1e-12 0 (suRest summary)
            let fromZero = summarise 2 (Ends 0 0.4 1) parts
            within 1e-12 0.4 (suGap fromZero)
            within 1e-12 0 (suRest fromZero)

    describe "exactness" $
        prop "sums every part to the difference of the two sides contributions" $
            forAll (listOf1 lineGen) $ \generated ->
                let named = zip [T.pack ("flow " <> show i) | i <- [1 :: Int ..]] generated
                    sideOf pick =
                        let held = [(name, l) | (name, entry) <- named, Just l <- [pick entry]]
                         in side
                                [group name input [(unit, q)] [i] | (i, (name, (unit, q, _))) <- zip [0 ..] held]
                                [(i, c) | (i, (_, (_, _, c))) <- zip [0 ..] held]
                                []
                    lines' = Sides (sideOf fst) (sideOf snd)
                    parts = explain atScaleOne (shown lines')
                    contributionsOf pick = sum [c | entry <- generated, Just (_, _, c) <- [pick entry]]
                    expected = contributionsOf snd - contributionsOf fst
                    scale = max 1 (sum [abs c | (b, o) <- generated, Just (_, _, c) <- [b, o]])
                    halvesAgree =
                        and
                            [ abs (amountPart k + supplierPart k - (c1 - c0)) <= 1e-12 * max 1 (abs c0 + abs c1)
                            | SplitPart split <- map ptBody parts
                            , let k = splitCore split
                            , let Sides c0 c1 = coreContributions k
                            ]
                 in halvesAgree && abs (sum (map partDelta parts) - expected) <= 1e-12 * scale
  where
    -- Amounts kept between 0.5 and 5 in size: the two halves cancel badly as an amount nears 0.
    amountGen :: Gen Double
    amountGen = (*) <$> elements [-1, 1] <*> choose (0.5, 5)
    lineOn :: Text -> Gen (Text, Double, Double)
    lineOn unit = (unit,,) <$> amountGen <*> choose (-10, 10)
    -- A line on both sides in one unit, on both in two units, or on one side only.
    lineGen :: Gen (Maybe (Text, Double, Double), Maybe (Text, Double, Double))
    lineGen =
        oneof
            [ (,) <$> (Just <$> lineOn "kg") <*> (Just <$> lineOn "kg")
            , (,) <$> (Just <$> lineOn "kg") <*> (Just <$> lineOn "g")
            , (\b -> (Just b, Nothing)) <$> lineOn "kg"
            , (\o -> (Nothing, Just o)) <$> lineOn "kg"
            ]
