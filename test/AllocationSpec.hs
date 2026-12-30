{-# LANGUAGE OverloadedStrings #-}

{- | The allocation gate: how an activity as its source wrote it becomes the
single-output processes the matrix holds, and what happens to one that
cannot.
-}
module AllocationSpec (spec) where

import Control.Monad ((<=<))
import qualified Data.ByteString as BS
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import SubstanceRegistry (Cas (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import API.Types (ActivitySummary (..), FunctionalUnit (..))
import Database (buildDatabaseWithMatrices)
import Database.Allocation
import Database.Loader (defaultBuildInputs, loadDatabaseWithLocationAliases)
import Database.MatrixBuild (InterningTables (..), buildInterningTables, buildSupplierRefUnits, buildTechTriples)
import Database.Quality (QualityCheck (..), QualityOffender (..), QualityReport (..), qualityReport)
import qualified Service
import TestHelpers (unitDef)
import Types
import UnitConversion (UnitConfig, defaultUnitConfig, mkUnitConfig, ucDimensionOrder, ucUnits)

-- | Amounts of the five products of the Abondance cheese block, in kilograms.
abondance :: NE.NonEmpty StatedAmount
abondance = NE.fromList [StatedAmount{saUnit = "kg", saAmount = q} | q <- [1.0, 5.58318, 1.12527, 0.775791, 0.0686462]]

-- | 'defaultUnitConfig' plus a gram and a megajoule, to have a second mass and a non-mass.
massUnits :: UnitConfig
massUnits =
    mkUnitConfig
        (ucDimensionOrder defaultUnitConfig)
        (M.union (M.fromList [("g", unitDef "mass" 0.001), ("MJ", unitDef "energy" 1.0)]) (ucUnits defaultUnitConfig))

{- | A product of a block as the products table reports it: the summary the
reader sees, and the row it was split from, which is where a mass is read.
-}
product_ :: Text -> Double -> Maybe Double -> (ActivitySummary, Maybe Exchange)
product_ unitName amount declared = (summary, Just row)
  where
    summary :: ActivitySummary
    summary =
        ActivitySummary
            { prsProcessId = ""
            , prsActivityName = ""
            , prsLocation = ""
            , prsProductName = ""
            , prsProductAmount = amount
            , prsProductUnit = unitName
            , prsAllocationPercent = declared
            , prsAllocationBy = Nothing
            , prsAllocationFormula = Nothing
            , prsMassAllocationPercent = Nothing
            , prsNativeType = Nothing
            , prsBlock = ""
            , prsBlockProducts = 2
            , prsTreatsWaste = Nothing
            }

    row :: Exchange
    row = (tech cheeseId amount ReferenceProduct){techUnitId = if unitName == "kg" then kgId else mjId}

kg :: Double -> StatedAmount
kg amount = StatedAmount{saUnit = "kg", saAmount = amount}

-- | Splitting on what the source declares, over the fixture's units.
declaredOn :: Allocating
declaredOn = Allocating{alKey = Declared, alUnitConfig = massUnits, alUnitDB = units}

-- | Splitting on a physical property instead.
byPropertyOn :: AllocationProperty -> Allocating
byPropertyOn prop = declaredOn{alKey = ByProperty prop}

-- | The share the reference exchange of a split process records.
appliedShare :: Activity -> Maybe Double
appliedShare act = listToMaybe [dsPercent d | ex <- exchanges act, exchangeIsReference ex, Just d <- [exchangeDeclaredShare ex]]

-- | The five Abondance quantities as the product rows of one block.
abondanceRows :: NE.NonEmpty Exchange
abondanceRows = NE.map (plainRow . saAmount) abondance

-- | A product row stating nothing but its amount, in kilograms.
plainRow :: Double -> Exchange
plainRow amount = tech cheeseId amount Coproduct

-- | A product row in megajoules, which no mass can be read from.
energyRow :: Double -> Exchange
energyRow amount = (tech cheeseId amount Coproduct){techUnitId = mjId}

-- | A product row declaring one property, stated per unit of the row.
declaring :: AllocationProperty -> Text -> Double -> Double -> Exchange
declaring prop unit perUnit amount = (tech cheeseId amount Coproduct){techProperties = stated}
  where
    stated :: ExchangeProperties
    stated = case prop of
        DryMass -> noProperties{epDryMass = Just (StatedAmount unit perUnit)}
        WetMass -> noProperties{epWetMass = Just (StatedAmount unit perUnit)}
        Price -> noProperties{epPrice = Just (StatedPrice (StatedAmount unit perUnit))}

-- | A product row carrying a price deduced from a declared share, per unit of the row.
deducedPriceRow :: Double -> Double -> Exchange
deducedPriceRow perUnit amount = (tech cheeseId amount Coproduct){techProperties = noProperties{epPrice = Just (DeducedFromShare perUnit)}}

-- | What the products table shows in the mass column for a block.
column :: [(ActivitySummary, Maybe Exchange)] -> [Maybe Double]
column = map prsMassAllocationPercent . Service.withMassAllocationPercent massUnits units

-- | A product whose row declares a wet mass per unit of itself.
declaringWetMass :: Double -> Double -> Maybe Double -> (ActivitySummary, Maybe Exchange)
declaringWetMass perUnit amount declared =
    (fst (product_ "kg" amount declared), Just (declaring WetMass "kg" perUnit amount))

round1 :: Double -> Double
round1 x = fromIntegral (round (x * 10) :: Int) / 10

spec :: Spec
spec = do
    describe "allocate Declared" $ do
        it "splits a block into one process per product, scaled by each declared share" $ do
            let processes = NE.toList (allocate declaredOn block)
            length processes `shouldBe` 3
            -- Each process keeps its own product as the reference, and only it.
            [exchangeFlowId ex | p <- processes, ex <- exchanges p, exchangeIsReference ex] `shouldBe` [cheeseId, wheyId, creamId]
            [length (filter exchangeIsProductOutput (exchanges p)) | p <- processes] `shouldBe` [1, 1, 1]
            -- The shared exchanges follow, scaled by share / 100, in source order.
            [inputAmounts p | p <- processes] `shouldBe` [[5.0], [3.0], [2.0]]
            [bioAmounts p | p <- processes] `shouldBe` [[2.0], [1.2], [0.8]]
            [avoidedAmounts p | p <- processes] `shouldBe` [[0.5], [0.3], [0.2]]

        it "keeps the declared share on each process's reference, for the writer and the wire" $ do
            let processes = NE.toList (allocate declaredOn block)
            map (fmap dsPercent . activityReferenceShare) processes `shouldBe` [Just 50, Just 30, Just 20]
            map (dsFormula <=< activityReferenceShare) processes `shouldBe` [Nothing, Just "Qw*DMw/total*100", Nothing]

        it "names each process's unit after its product, and its category after the product row" $ do
            let processes = NE.toList (allocate declaredOn block)
            map activityUnit processes `shouldBe` ["kg", "MJ", "kg"]
            map (M.lookup "Category" . activityClassification) processes
                `shouldBe` [Just "Food\\Transformation", Just "Animal feed\\Others", Just "Food\\Transformation"]
            -- What the block said beyond the category survives on every process.
            map (M.lookup "Category type" . activityClassification) processes `shouldBe` replicate 3 (Just "material")

        it "gives a process read whole what its reference row says, the row winning on a shared system" $ do
            let whole =
                    (activity [productRow cheeseId 1.0 ReferenceProduct Nothing (M.fromList [("CPC", "2225: Cheese"), ("ISIC", "1050:Dairy")]), input 10.0])
                        { activityClassification = M.fromList [("ISIC", "10:Food"), ("Category type", "material")]
                        }
            map activityClassification (NE.toList (allocate declaredOn whole))
                `shouldBe` [M.fromList [("CPC", "2225: Cheese"), ("ISIC", "1050:Dairy"), ("Category type", "material")]]

        it "keeps a split product's process free of what another product row says" $ do
            let split =
                    activity
                        [ productRow cheeseId 1.0 ReferenceProduct (Just 50) (M.singleton "HS" "0406: Cheese")
                        , productRow wheyId 2.0 Coproduct (Just 50) (M.singleton "CPC" "2290: Whey")
                        , input 10.0
                        ]
            map activityClassification (NE.toList (allocate declaredOn split))
                `shouldBe` [M.singleton "HS" "0406: Cheese", M.singleton "CPC" "2290: Whey"]

        it "keeps a block read whole as the source classed it, so a later split gives each product its own row only" $ do
            let block =
                    activity
                        [ productRow cheeseId 1.0 ReferenceProduct (Just 50) (M.singleton "HS" "0406: Cheese")
                        , productRow wheyId 2.0 Coproduct (Just 50) (M.singleton "CPC" "2290: Whey")
                        , input 10.0
                        ]
                readWhole = allocate declaredOn{alKey = Unallocated}
            map activityClassification (NE.toList (allocate declaredOn =<< readWhole block))
                `shouldBe` [M.singleton "HS" "0406: Cheese", M.singleton "CPC" "2290: Whey"]

        it "applies a single product's share as declared, 0 % included" $ do
            let zero = activity [productRow cheeseId 1.0 ReferenceProduct (Just 0) M.empty, input 10.0]
                half = activity [productRow cheeseId 1.0 ReferenceProduct (Just 51) M.empty, input 10.0]
            concatMap inputAmounts (allocate declaredOn zero) `shouldBe` [0.0]
            concatMap inputAmounts (allocate declaredOn half) `shouldBe` [5.1]

        it "leaves a single product with no share as it is" $ do
            let plain = activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, input 10.0]
            map shape (NE.toList (allocate declaredOn plain)) `shouldBe` [shape plain]

        it "leaves an activity whole when a product output carries no share" $ do
            let noShares = activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, productRow wheyId 2.0 Coproduct Nothing M.empty, input 10.0]
                oneShare = activity [productRow cheeseId 1.0 ReferenceProduct (Just 60) M.empty, productRow wheyId 2.0 Coproduct Nothing M.empty, input 10.0]
            map shape (NE.toList (allocate declaredOn noShares)) `shouldBe` [shape noShares]
            map shape (NE.toList (allocate declaredOn oneShare)) `shouldBe` [shape oneShare]

        it "lets an avoided product through unsplit, scaled with the other shared lines" $ do
            let substituting = activity [productRow cheeseId 1.0 ReferenceProduct (Just 50) M.empty, avoided 2.0]
            concatMap avoidedAmounts (allocate declaredOn substituting) `shouldBe` [1.0]

    describe "allocate under none, the key of a parent database" $ do
        let parentOf = NE.toList . allocate declaredOn{alKey = Unallocated}
            prices act = [epPrice (exchangeProperties ex) | ex <- exchanges act, exchangeIsProductOutput ex]
            -- 51 % on 1 kg of cheese, 49 % on 3 kg of cream.
            dairy = activity [productRow cheeseId 1.0 ReferenceProduct (Just 51) M.empty, productRow creamId 3.0 Coproduct (Just 49) M.empty, input 10.0]

        it "keeps a block of several products whole, its inventory as the source states it" $ do
            map inputAmounts (parentOf dairy) `shouldBe` [[10.0]]
            map (length . filter exchangeIsProductOutput . exchanges) (parentOf dairy) `shouldBe` [2]

        it "prices each product from its declared share, so the price key gives the shares back" $ do
            map prices (parentOf dairy) `shouldBe` [[Just (DeducedFromShare 51.0), Just (DeducedFromShare (49.0 / 3.0))]]
            map inputAmounts (concatMap (NE.toList . allocate (byPropertyOn Price)) (parentOf dairy))
                `shouldBe` [[5.1], [4.9]]

        it "prices a product declared at 0 % at nothing, and keeps a price the source states" $ do
            let stated = (productRow cheeseId 1.0 ReferenceProduct (Just 100) M.empty){techProperties = noProperties{epPrice = Just (StatedPrice (StatedAmount "EUR" 4.0))}}
            map prices (parentOf (activity [stated, productRow creamId 3.0 Coproduct (Just 0) M.empty, input 10.0]))
                `shouldBe` [[Just (StatedPrice (StatedAmount "EUR" 4.0)), Just (DeducedFromShare 0.0)]]

        it "prices nothing in a block one of whose products declares no share" $ do
            let incomplete = activity [productRow cheeseId 1.0 ReferenceProduct (Just 51) M.empty, productRow creamId 3.0 Coproduct Nothing M.empty, input 10.0]
            map prices (parentOf incomplete) `shouldBe` [[Nothing, Nothing]]
            -- Whole under declared as well, so none changed nothing there.
            map keptWhole (parentOf incomplete) `shouldBe` [False]
            map keptWhole (parentOf dairy) `shouldBe` [True]

        it "applies a lone product's declared share, as every other key does" $
            map inputAmounts (parentOf (activity [productRow cheeseId 1.0 ReferenceProduct (Just 51) M.empty, input 10.0]))
                `shouldBe` [[5.1]]

        it "answers a coproduct with the one block under its activity making it, and with none when two do" $ do
            -- Two whole blocks sharing an activity: cheese making cream, whey making germ and cream.
            let mill = u "a1"
                germId = u "a2"
                wheyBlock = activity [productRow wheyId 1.0 ReferenceProduct (Just 60) M.empty, productRow germId 1.0 Coproduct (Just 20) M.empty, productRow creamId 1.0 Coproduct (Just 20) M.empty, input 10.0]
                blocks = M.fromList [((mill, cheeseId), head (parentOf dairy)), ((mill, wheyId), head (parentOf wheyBlock))]
            map (producerKeyOf blocks) [(mill, germId), (mill, creamId), (mill, wheyId), (mill, feedId)]
                `shouldBe` [Just (mill, wheyId), Nothing, Just (mill, wheyId), Nothing]

        it "has the gate say the block was kept whole, not that a share is missing" $
            [T.unpack (describeRefusal refusal) | Left refusal <- map asAllocated (parentOf dairy)]
                `shouldSatisfy` (\said -> not (null said) && all (isInfixOfS "kept whole by the allocation key") said)

    describe "allocateWith, a share per product and exchange" $ do
        it "overrides the product's share for the one exchange a pair names" $ do
            let processes = NE.toList (allocateWith declaredOn (exchangeShares (M.singleton SharedExchange{seProduct = 0, seExchange = 4} 90)) block)
            [bioAmounts p | p <- processes] `shouldBe` [[3.6], [1.2], [0.8]]
            [inputAmounts p | p <- processes] `shouldBe` [[5.0], [3.0], [2.0]]

        it "counts positions as the reader built the activity, before zero products are dropped" $ do
            -- The zero-amount coproduct at position 1 is dropped; the CO2 line stays position 3.
            let withZero =
                    activity
                        [ productRow cheeseId 1.0 ReferenceProduct (Just 50) M.empty
                        , productRow wheyId 0.0 Coproduct Nothing M.empty
                        , productRow creamId 3.0 Coproduct (Just 50) M.empty
                        , bio 4.0
                        ]
            [bioAmounts p | p <- NE.toList (allocateWith declaredOn (exchangeShares (M.singleton SharedExchange{seProduct = 2, seExchange = 3} 10)) withZero)]
                `shouldBe` [[2.0], [0.4]]

        it "is ignored under a key on a physical property, which replaces every declared share" $ do
            let twoMasses =
                    activity
                        [ productRow cheeseId 1.0 ReferenceProduct (Just 50) M.empty
                        , productRow creamId 3.0 Coproduct (Just 50) M.empty
                        , input 10.0
                        , bio 4.0
                        ]
            [bioAmounts p | p <- NE.toList (allocateWith (byPropertyOn WetMass) (exchangeShares (M.singleton SharedExchange{seProduct = 0, seExchange = 3} 90)) twoMasses)]
                `shouldBe` [[1.0], [3.0]]

        it "with no pair, splits exactly as allocate" $
            map shape (NE.toList (allocateWith declaredOn noExchangeShares block))
                `shouldBe` map shape (NE.toList (allocate declaredOn block))

    {- The question a user of a multi-output block asks first, and the one the
    functional unit used to answer wrongly: a coproduct row states 3 kg where
    its block states 1 kg of cheese, and the matrix column is divided by that
    3, so the score beside it is per kilogram. -}
    describe "the functional unit of a split process" $ do
        it "names one unit of the product, not the amount the block states" $ do
            let processes = NE.toList (allocate declaredOn block)
            map (Service.functionalUnitOf flows units) processes
                `shouldBe` [FunctionalUnit "kg" "cheese", FunctionalUnit "MJ" "whey", FunctionalUnit "kg" "cream"]

    describe "allocate normalises first, as the EcoSpold parsers used to" $ do
        it "drops a zero-amount coproduct the source states no share for" $ do
            let act = activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, productRow wheyId 0.0 Coproduct Nothing M.empty]
            length (concatMap exchanges (allocate declaredOn act)) `shouldBe` 1

        it "keeps the name of a zero coproduct it drops, as a parameter at zero, for the formulas reading it" $ do
            let whey = withFormula (Just ExchangeFormula{efName = Just "whey_out", efText = "0"}) (productRow wheyId 0.0 Coproduct Nothing M.empty)
                act = activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, whey]
            [parameterDefinition <$> M.lookup "whey_out" (activityParameters p) | p <- NE.toList (allocate declaredOn act)]
                `shouldBe` [Just (InputParameter 0 Nothing)]

        it "keeps a zero-amount product row that declares a share: it is a process of its own" $ do
            let act = activity [productRow cheeseId 1.0 ReferenceProduct (Just 100) M.empty, productRow wheyId 0.0 Coproduct (Just 0) M.empty]
            length (allocate declaredOn act) `shouldBe` 2

        it "promotes the only non-zero output of an activity with no reference" $ do
            let act = activity [productRow wheyId 2.0 Coproduct Nothing M.empty, productRow creamId 0.0 Coproduct Nothing M.empty]
                result = NE.toList (allocate declaredOn act)
            [exchangeFlowId ex | p <- result, ex <- exchanges p, exchangeIsReference ex] `shouldBe` [wheyId]

        it "does not choose between two non-zero outputs" $ do
            let act = activity [productRow wheyId 2.0 Coproduct Nothing M.empty, productRow creamId 1.0 Coproduct Nothing M.empty]
            any (any exchangeIsReference . exchanges) (allocate declaredOn act) `shouldBe` False

        it "drops a reference listed at zero beside the one the dataset makes" $ do
            let act = activity [productRow wheyId 0.0 ReferenceProduct Nothing M.empty, productRow cheeseId 1.0 ReferenceProduct Nothing M.empty]
            [exchangeFlowId ex | p <- NE.toList (allocate declaredOn act), ex <- exchanges p, exchangeIsReference ex]
                `shouldBe` [cheeseId]

        it "keeps a reference at zero when no reference states an amount, and two that both do" $ do
            let references exs = length [ex | p <- NE.toList (allocate declaredOn (activity exs)), ex <- exchanges p, exchangeIsReference ex]
            references [productRow cheeseId 0.0 ReferenceProduct Nothing M.empty] `shouldBe` 1
            references [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, productRow wheyId 1.0 ReferenceProduct Nothing M.empty]
                `shouldBe` 2

    describe "asAllocated" $ do
        it "accepts a split process and a single-output activity alike" $ do
            let processes = NE.toList (allocate declaredOn block)
            map (either (const False) (const True) . asAllocated) processes `shouldBe` [True, True, True]
            either (const False) (const True) (asAllocated (activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty])) `shouldBe` True

        it "accepts an activity that displaces a product" $
            either (const False) (const True) (asAllocated (activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, avoided 2.0]))
                `shouldBe` True

        it "refuses an activity still carrying a coproduct, counting the outputs without a share" $ do
            refusalOf (activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, productRow wheyId 2.0 Coproduct Nothing M.empty])
                `shouldBe` Just (UnallocatedOutputs 2 2)
            refusalOf (activity [productRow cheeseId 1.0 ReferenceProduct (Just 60) M.empty, productRow wheyId 2.0 Coproduct Nothing M.empty])
                `shouldBe` Just (UnallocatedOutputs 2 1)

        it "refuses an activity with no reference, or with two" $ do
            refusalOf (activity [input 1.0]) `shouldBe` Just (NoSingleReference 0)
            refusalOf (activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, productRow wheyId 1.0 ReferenceProduct Nothing M.empty])
                `shouldBe` Just (NoSingleReference 2)

        it "says what is missing and what would repair it" $ do
            describeRefusal (UnallocatedOutputs 3 3) `shouldSatisfy` T.isInfixOf "3 product outputs, 3 without a declared share"
            describeRefusal (UnallocatedOutputs 3 3) `shouldSatisfy` T.isInfixOf "state a share on every product row"
            describeRefusal (NoSingleReference 0) `shouldSatisfy` T.isInfixOf "no reference exchange"
            describeRefusal (NoSingleReference 2) `shouldSatisfy` T.isInfixOf "2 reference exchanges"

    describe "massShares" $ do
        it "reads the Abondance block the way the mass would, against its declared key" $
            -- Quantities of AGRIBALU000000003100165, whose declared key is dry matter:
            -- cheese 51.4 %, permeate 24.3 %, concentrated whey 17.6 %, whey 4.4 %, cream 2.3 %.
            fmap (map round1 . NE.toList) (massShares massUnits abondance)
                `shouldBe` Right [11.7, 65.3, 13.2, 9.1, 0.8]

        it "converts before summing, so a half-kilo is a third and not almost everything" $
            fmap (map round1 . NE.toList) (massShares massUnits (NE.fromList [kg 1.0, StatedAmount{saUnit = "g", saAmount = 500.0}]))
                `shouldBe` Right [66.7, 33.3]

        it "refuses a block whose product is not stated in a mass" $
            massShares massUnits (NE.fromList [kg 1.0, StatedAmount{saUnit = "MJ", saAmount = 4.0}])
                `shouldBe` Left (NotAMass "MJ")

        it "refuses an amount no share can be read from, rather than dropping it to zero" $ do
            massShares massUnits (NE.fromList [kg 1.0, kg 0.0]) `shouldBe` Left (NonPositiveMass 0.0)
            massShares massUnits (NE.fromList [kg (-1.0)]) `shouldBe` Left (NonPositiveMass (-1.0))

    describe "allocate under a property key" $ do
        it "divides on the property rather than on what the source declares" $ do
            -- Two products of 1 kg and 3 kg, declared 60/40 by their source.
            let block = activity [productRow cheeseId 1.0 ReferenceProduct (Just 60) M.empty, productRow creamId 3.0 Coproduct (Just 40) M.empty, input 10.0]
            concatMap inputAmounts (allocate (byPropertyOn WetMass) block) `shouldBe` [2.5, 7.5]

        it "keeps a product its source cut out of the block at zero" $ do
            -- The residue row declares 0 %: its author took it out of the
            -- block on purpose, and the mass divides between the other two.
            let block =
                    activity
                        [ productRow cheeseId 1.0 ReferenceProduct (Just 60) M.empty
                        , productRow creamId 3.0 Coproduct (Just 40) M.empty
                        , productRow feedId 4.0 Coproduct (Just 0) M.empty
                        , input 10.0
                        ]
            concatMap inputAmounts (allocate (byPropertyOn WetMass) block) `shouldBe` [2.5, 7.5, 0.0]

        it "records on each process the share that was applied to it" $ do
            -- The SimaPro writer divides an exchange by this field to rebuild
            -- the block, so a row still claiming its declared share would
            -- export an inventory divided by the wrong factor.
            let block = activity [productRow cheeseId 1.0 ReferenceProduct (Just 60) M.empty, productRow creamId 3.0 Coproduct (Just 40) M.empty]
            map appliedShare (NE.toList (allocate (byPropertyOn WetMass) block)) `shouldBe` [Just 25.0, Just 75.0]

        it "leaves a process of one product as its source wrote it" $ do
            -- 51 % of a block whose other outputs the file does not carry. A
            -- key answering 100 % would hand this process the whole inventory
            -- its author had cut in half.
            let lone = activity [productRow cheeseId 1.0 ReferenceProduct (Just 51) M.empty, input 10.0]
            concatMap inputAmounts (allocate (byPropertyOn WetMass) lone) `shouldBe` [5.1]
            map appliedShare (NE.toList (allocate (byPropertyOn WetMass) lone)) `shouldBe` [Just 51.0]

        it "keeps a lone product's declared zero at zero" $ do
            -- The same reading from the other end: nothing to divide, and the
            -- source says this process carries none of the block.
            let lone = activity [productRow cheeseId 1.0 ReferenceProduct (Just 0) M.empty, input 10.0]
            concatMap inputAmounts (allocate (byPropertyOn WetMass) lone) `shouldBe` [0.0]

        it "never weighs a row it holds at zero" $ do
            -- The residue is stated in megajoules, which no mass reads. Its
            -- share is zero before its mass is looked at, so demanding one
            -- would refuse the block on the very row the zero rule protects.
            let block =
                    activity
                        [ productRow cheeseId 1.0 ReferenceProduct (Just 60) M.empty
                        , productRow creamId 3.0 Coproduct (Just 40) M.empty
                        , (productRow feedId 4.0 Coproduct (Just 0) M.empty){techUnitId = mjId}
                        , input 10.0
                        ]
            concatMap inputAmounts (allocate (byPropertyOn WetMass) block) `shouldBe` [2.5, 7.5, 0.0]

        it "hands back a block the property cannot divide, for the gate to refuse" $ do
            -- Neither row declares a dry mass, and no amount stands in for one.
            let block = activity [productRow cheeseId 1.0 ReferenceProduct (Just 60) M.empty, productRow creamId 3.0 Coproduct (Just 40) M.empty]
            map (length . exchanges) (NE.toList (allocate (byPropertyOn DryMass) block)) `shouldBe` [2]

    describe "propertyShares" $ do
        it "reads the Abondance block the way its wet mass would, against its declared key" $
            -- The same five quantities and the same answer as massShares gives
            -- them, reached from the exchanges rather than from a summary: the
            -- rows state no property, so their own amounts are their wet mass.
            fmap (map round1 . NE.toList) (propertyShares WetMass units massUnits abondanceRows)
                `shouldBe` Right [11.7, 65.3, 13.2, 9.1, 0.8]

        it "believes a declared mass over the one the amount implies" $
            -- Two lines of 2 kg and 1 kg, the first declaring half a kilo of
            -- wet mass per kilo. On the amounts alone this block would read
            -- 66.7 / 33.3.
            fmap
                (map round1 . NE.toList)
                (propertyShares WetMass units massUnits (NE.fromList [declaring WetMass "kg" 0.5 2.0, plainRow 1.0]))
                `shouldBe` Right [50.0, 50.0]

        it "reads a property stated per unit against the length of its line" $
            -- 614.4 kg of dry matter per m3, on 1 m3 and on 3 m3.
            fmap
                (map round1 . NE.toList)
                (propertyShares DryMass units massUnits (NE.fromList [declaring DryMass "kg" 614.4 1.0, declaring DryMass "kg" 614.4 3.0]))
                `shouldBe` Right [25.0, 75.0]

        it "refuses a dry mass no product states, rather than reading the amount as one" $
            -- A kilo of cheese says nothing about how much of it is water.
            propertyShares DryMass units massUnits (NE.fromList [plainRow 1.0])
                `shouldBe` Left NotStated

        it "refuses a line that neither declares a mass nor is stated in one" $
            propertyShares WetMass units massUnits (NE.fromList [plainRow 1.0, energyRow 4.0])
                `shouldBe` Left (NotAMass "MJ")

        it "refuses a declared mass stated in something that is not a mass" $
            propertyShares WetMass units massUnits (NE.fromList [declaring WetMass "dimensionless" 1.0 2.0])
                `shouldBe` Left (NotAMass "dimensionless")

    describe "propertyShares under price" $ do
        it "divides a block by what each product brings in, quantity times price" $
            -- 1 kg of cheese at 10 EUR beside 3 kg of whey at 2 EUR: 10 against 6.
            fmap
                (map round1 . NE.toList)
                (propertyShares Price units massUnits (NE.fromList [declaring Price "EUR2005" 10.0 1.0, declaring Price "EUR2005" 2.0 3.0]))
                `shouldBe` Right [62.5, 37.5]

        it "gives back the declared shares a deduced price was read from" $
            -- 51 % on 1 kg and 49 % on 3 kg deduce 51 and 49 / 3 per kilo.
            fmap
                (map round1 . NE.toList)
                (propertyShares Price units massUnits (NE.fromList [deducedPriceRow 51.0 1.0, deducedPriceRow (49.0 / 3.0) 3.0]))
                `shouldBe` Right [51.0, 49.0]

        it "keeps a product sold for nothing at zero beside one that sells" $
            fmap
                (map round1 . NE.toList)
                (propertyShares Price units massUnits (NE.fromList [declaring Price "EUR2005" 10.0 1.0, declaring Price "EUR2005" 0.0 3.0]))
                `shouldBe` Right [100.0, 0.0]

        it "refuses a product with no price" $
            propertyShares Price units massUnits (NE.fromList [declaring Price "EUR2005" 10.0 1.0, plainRow 3.0])
                `shouldBe` Left NotStated

        it "refuses prices in two currencies, and a deduced price beside a stated one" $ do
            propertyShares Price units massUnits (NE.fromList [declaring Price "EUR2005" 10.0 1.0, declaring Price "CHF" 2.0 3.0])
                `shouldBe` Left (PricesNotComparable ["EUR2005", "CHF"])
            propertyShares Price units massUnits (NE.fromList [declaring Price "EUR2005" 10.0 1.0, deducedPriceRow 2.0 3.0])
                `shouldBe` Left (PricesNotComparable ["EUR2005", "deduced from a declared share"])

        it "refuses a product that brings in less than nothing" $
            propertyShares Price units massUnits (NE.fromList [declaring Price "EUR2005" 10.0 1.0, declaring Price "EUR2005" (-2.0) 3.0])
                `shouldBe` Left (NegativeRevenue (-6.0))

        it "refuses a block where every product sells for nothing" $
            propertyShares Price units massUnits (NE.fromList [declaring Price "EUR2005" 0.0 1.0, declaring Price "EUR2005" 0.0 3.0])
                `shouldBe` Left NothingSold

    describe "withMassAllocationPercent" $ do
        it "fills a block whose source states a share on every product" $
            column [product_ "kg" 1 (Just 60), product_ "kg" 3 (Just 40)]
                `shouldBe` [Just 25, Just 75]

        it "leaves a lone product alone, there being nothing to compare it against" $
            column [product_ "kg" 1 (Just 100)] `shouldBe` [Nothing]

        it "leaves a block whose datasets arrived already allocated alone" $
            -- Each is normalised to one of its own product and states no
            -- share, so the amounts are not one run's joint outputs.
            column [product_ "kg" 1 Nothing, product_ "kg" 1 Nothing]
                `shouldBe` [Nothing, Nothing]

        it "leaves a block whose products are not all a mass alone" $
            column [product_ "kg" 1 (Just 60), product_ "MJ" 3 (Just 40)]
                `shouldBe` [Nothing, Nothing]

        it "reads a declared mass, so the column and an allocation key agree" $
            -- 2 kg declaring half a kilo of wet mass per kilo, beside 1 kg.
            -- On the amounts alone this block would read 66.7 / 33.3, and a
            -- database loaded under `wet mass` would show 50 beside it.
            column [declaringWetMass 0.5 2 (Just 60), product_ "kg" 1 (Just 40)]
                `shouldBe` [Just 50, Just 50]

    describe "the matrix" $ do
        it "gives a refused activity no column, and says why" $ do
            let refused = activity [productRow cheeseId 1.0 ReferenceProduct Nothing M.empty, productRow wheyId 2.0 Coproduct Nothing M.empty, input 10.0]
                consumer = (activity [productRow creamId 1.0 ReferenceProduct Nothing M.empty, (tech cheeseId 3.0 Input){techActivityLinkId = Just refusedActId}]){activityName = "consumer"}
                tables = buildInterningTables (M.fromList [((refusedActId, cheeseId), refused), ((consumerActId, creamId), consumer)])
                refUnits = buildSupplierRefUnits units (itActivities tables)
            case buildTechTriples defaultUnitConfig units tables refUnits of
                Left err -> expectationFailure (T.unpack err)
                Right (triples, warnings) -> do
                    -- Column 0 is the refused activity: nothing in it. Column 1 is
                    -- the consumer, whose input reaches the refused row (0) as usual.
                    [(i, j) | SparseTriple i j _ <- VU.toList triples] `shouldBe` [(0, 1)]
                    length warnings `shouldBe` 1
                    concat warnings `shouldSatisfy` isInfixOfS "is not allocated: 2 product outputs, 2 without a declared share"
            V.length (itActivities tables) `shouldBe` 2

    endToEnd

-- ---------------------------------------------------------------------------
-- Fixture: a cheese block with three products and one of each shared line.
-- ---------------------------------------------------------------------------

block :: Activity
block =
    ( activity
        [ productRow cheeseId 1.0 ReferenceProduct (Just 50) M.empty
        , productRow wheyId 2.0 Coproduct (Just 30) (M.singleton "Category" "Animal feed\\Others")
        , productRow creamId 3.0 Coproduct (Just 20) M.empty
        , input 10.0
        , bio 4.0
        , avoided 1.0
        ]
    )
        { activityClassification = M.fromList [("Category type", "material"), ("Category", "Food\\Transformation")]
        }

productRow :: UUID -> Double -> TechRole -> Maybe Double -> M.Map Text Text -> Exchange
productRow fid amount role share cls =
    (tech fid amount role)
        { techUnitId = if fid == wheyId then mjId else kgId
        , techShare = (\p -> ShareDeclared (DeclaredShare p (if fid == wheyId then Just "Qw*DMw/total*100" else Nothing) Nothing)) <$> share
        , techClassification = cls
        }

input :: Double -> Exchange
input amount = tech feedId amount Input

avoided :: Double -> Exchange
avoided amount = tech avoidedId amount AvoidedProduct

tech :: UUID -> Double -> TechRole -> Exchange
tech fid amount role =
    TechnosphereExchange
        { techFlowId = fid
        , techAmount = amount
        , techUnitId = kgId
        , techRole = role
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

bio :: Double -> Exchange
bio amount =
    BiosphereExchange
        { bioFlowId = co2Id
        , bioAmount = amount
        , bioUnitId = kgId
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }

activity :: [Exchange] -> Activity
activity exs =
    Activity
        { activityName = "cheese production"
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "FR"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines = packExchanges exs
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Just (NativeProcessId "block-1")
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

units :: UnitDB
units = M.fromList [(kgId, Unit kgId "kg" "kg" ""), (mjId, Unit mjId "MJ" "MJ" "")]

flows :: TechFlowDB
flows =
    M.fromList
        [ (fid, TechnosphereFlow fid name kgId M.empty CasAbsent Nothing)
        | (fid, name) <- [(cheeseId, "cheese"), (wheyId, "whey"), (creamId, "cream")]
        ]

inputAmounts, bioAmounts, avoidedAmounts :: Activity -> [Double]
inputAmounts act = [techAmount ex | ex@TechnosphereExchange{techRole = Input} <- exchanges act]
bioAmounts act = [bioAmount ex | ex@BiosphereExchange{} <- exchanges act]
avoidedAmounts act = [techAmount ex | ex@TechnosphereExchange{techRole = AvoidedProduct} <- exchanges act]

-- | What a test compares two activities on: their exchanges' flows, roles and amounts.
shape :: Activity -> [(UUID, TechRole, Double)]
shape act = [(techFlowId ex, techRole ex, techAmount ex) | ex@TechnosphereExchange{} <- exchanges act]

refusalOf :: Activity -> Maybe AllocationRefusal
refusalOf = either Just (const Nothing) . asAllocated

isInfixOfS :: String -> String -> Bool
isInfixOfS needle haystack = T.pack needle `T.isInfixOf` T.pack haystack

u :: String -> UUID
u suffix = read ("00000000-0000-0000-0000-0000000000" <> suffix)

cheeseId, wheyId, creamId, feedId, avoidedId, co2Id, kgId, mjId, refusedActId, consumerActId :: UUID
cheeseId = u "01"
wheyId = u "02"
creamId = u "03"
feedId = u "04"
avoidedId = u "05"
co2Id = u "06"
kgId = u "07"
mjId = u "08"
refusedActId = u "a1"
consumerActId = u "a2"

-- ---------------------------------------------------------------------------
-- End to end: an unlinked EcoSpold 2 dataset with a reference product and
-- a coproduct the source declares no share for.
-- ---------------------------------------------------------------------------

endToEnd :: Spec
endToEnd = do
    describe "an EcoSpold 2 dataset listing its activity's other products at zero, loaded" $
        it "is its own product's process, which a consumer reaches in the unit it asks for" $
            withSuppliedGas $ \db -> do
                -- Rows sort by key: the gas producer (aaaa...) is 0, its consumer 1.
                either (const False) (const True) (Service.resolveScorable db (processIdToText db 0)) `shouldBe` True
                [(i, j, v) | SparseTriple i j v <- VU.toList (dbTechnosphereTriples db)] `shouldBe` [(0, 1, 0.5)]
                -- The condensate is read last, and it is not what the file makes.
                activityUnit (dbActivities db V.! 0) `shouldBe` "m3"

    describe "an EcoSpold 2 dataset with an unallocated coproduct, loaded" $ do
        it "loads, reads, is refused a score and is named by the quality report" $
            withTwoOutputDataset $ \(simpleDb, db) -> do
                V.length (dbActivities db) `shouldBe` 1
                -- No column for it: the only tech triples would be its own inputs.
                VU.length (dbTechnosphereTriples db) `shouldBe` 0
                let pidText = processIdToText db 0
                either (const Nothing) (Just . activityName . snd) (Service.resolveActivityAndProcessId db pidText)
                    `shouldBe` Just "Two outputs"
                case Service.resolveScorable db pidText of
                    Left (Service.NotScorable msg) -> T.unpack msg `shouldContain` "2 product outputs, 2 without a declared share"
                    Left other -> expectationFailure ("expected NotScorable, got " ++ show other)
                    Right _ -> expectationFailure "expected a refusal, the activity resolved for scoring"
                map qoDetail (qcOffenders (qrUnallocated (qualityReport "two" simpleDb)))
                    `shouldBe` ["2 product outputs, 2 without a declared share: state a share on every product row, or load the data already allocated"]

withTwoOutputDataset :: ((SimpleDatabase, Database) -> IO ()) -> IO ()
withTwoOutputDataset k = withSystemTempDirectory "es2-two-outputs" $ \dir -> do
    BS.writeFile (dir </> "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa_bbbbbbbb-bbbb-bbbb-bbbb-bbbbbbbbbbbb.spold") twoOutputsXml
    loaded <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
    simpleDb <- either (fail . T.unpack) pure loaded
    built <- buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) simpleDb
    db <- either (fail . T.unpack) pure built
    k (simpleDb, db)

twoOutputsXml :: BS.ByteString
twoOutputsXml =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
    \<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold02\">\n\
    \  <activityDataset>\n\
    \    <activityDescription>\n\
    \      <activity id=\"aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa\" activityNameId=\"two-outputs\">\n\
    \        <activityName xml:lang=\"en\">Two outputs</activityName>\n\
    \      </activity>\n\
    \      <geography geographyId=\"TEST\"><shortname xml:lang=\"en\">TEST</shortname></geography>\n\
    \    </activityDescription>\n\
    \    <flowData>\n\
    \      <intermediateExchange id=\"ref\" unitId=\"unit-kg\" amount=\"1.0\"\n\
    \                           intermediateExchangeId=\"bbbbbbbb-bbbb-bbbb-bbbb-bbbbbbbbbbbb\">\n\
    \        <name xml:lang=\"en\">Cheese</name>\n\
    \        <unitName xml:lang=\"en\">kg</unitName>\n\
    \        <outputGroup>0</outputGroup>\n\
    \      </intermediateExchange>\n\
    \      <intermediateExchange id=\"co\" unitId=\"unit-kg\" amount=\"2.0\"\n\
    \                           intermediateExchangeId=\"cccccccc-cccc-cccc-cccc-cccccccccccc\">\n\
    \        <name xml:lang=\"en\">Whey</name>\n\
    \        <unitName xml:lang=\"en\">kg</unitName>\n\
    \        <outputGroup>2</outputGroup>\n\
    \      </intermediateExchange>\n\
    \      <intermediateExchange id=\"in\" unitId=\"unit-kg\" amount=\"10.0\"\n\
    \                           intermediateExchangeId=\"dddddddd-dddd-dddd-dddd-dddddddddddd\">\n\
    \        <name xml:lang=\"en\">Milk</name>\n\
    \        <unitName xml:lang=\"en\">kg</unitName>\n\
    \        <inputGroup>5</inputGroup>\n\
    \      </intermediateExchange>\n\
    \    </flowData>\n\
    \  </activityDataset>\n\
    \</ecoSpold>\n"

{- | A gas producer written the way a multi-output activity used to be
published one product per file: petroleum and condensate listed as references
at zero around the gas the file is for, in another unit. A consumer asks for
the gas in m3.
-}
withSuppliedGas :: (Database -> IO ()) -> IO ()
withSuppliedGas k = withSystemTempDirectory "es2-listed-at-zero" $ \dir -> do
    BS.writeFile (dir </> "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa_eeeeeeee-eeee-eeee-eeee-eeeeeeeeeeee.spold") gasProducerXml
    BS.writeFile (dir </> "cccccccc-cccc-cccc-cccc-cccccccccccc_dddddddd-dddd-dddd-dddd-dddddddddddd.spold") gasConsumerXml
    loaded <- loadDatabaseWithLocationAliases (defaultBuildInputs defaultUnitConfig) dir
    simpleDb <- either (fail . T.unpack) pure loaded
    built <- buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) simpleDb
    either (fail . T.unpack) k built

gasProducerXml :: BS.ByteString
gasProducerXml =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
    \<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold02\">\n\
    \  <activityDataset>\n\
    \    <activityDescription>\n\
    \      <activity id=\"aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa\" activityNameId=\"gas-production\">\n\
    \        <activityName xml:lang=\"en\">petroleum and gas production</activityName>\n\
    \      </activity>\n\
    \      <geography geographyId=\"TEST\"><shortname xml:lang=\"en\">TEST</shortname></geography>\n\
    \    </activityDescription>\n\
    \    <flowData>\n\
    \      <intermediateExchange id=\"oil\" unitId=\"unit-kg\" amount=\"0\"\n\
    \                           intermediateExchangeId=\"ffffffff-ffff-ffff-ffff-ffffffffffff\">\n\
    \        <name xml:lang=\"en\">petroleum</name>\n\
    \        <unitName xml:lang=\"en\">kg</unitName>\n\
    \        <outputGroup>0</outputGroup>\n\
    \      </intermediateExchange>\n\
    \      <intermediateExchange id=\"gas\" unitId=\"unit-m3\" amount=\"1\"\n\
    \                           intermediateExchangeId=\"eeeeeeee-eeee-eeee-eeee-eeeeeeeeeeee\">\n\
    \        <name xml:lang=\"en\">natural gas</name>\n\
    \        <unitName xml:lang=\"en\">m3</unitName>\n\
    \        <outputGroup>0</outputGroup>\n\
    \      </intermediateExchange>\n\
    \      <intermediateExchange id=\"condensate\" unitId=\"unit-kg\" amount=\"0\"\n\
    \                           intermediateExchangeId=\"99999999-9999-9999-9999-999999999999\">\n\
    \        <name xml:lang=\"en\">natural gas condensate</name>\n\
    \        <unitName xml:lang=\"en\">kg</unitName>\n\
    \        <outputGroup>0</outputGroup>\n\
    \      </intermediateExchange>\n\
    \    </flowData>\n\
    \  </activityDataset>\n\
    \</ecoSpold>\n"

gasConsumerXml :: BS.ByteString
gasConsumerXml =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
    \<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold02\">\n\
    \  <activityDataset>\n\
    \    <activityDescription>\n\
    \      <activity id=\"cccccccc-cccc-cccc-cccc-cccccccccccc\" activityNameId=\"heat\">\n\
    \        <activityName xml:lang=\"en\">heat production, natural gas</activityName>\n\
    \      </activity>\n\
    \      <geography geographyId=\"TEST\"><shortname xml:lang=\"en\">TEST</shortname></geography>\n\
    \    </activityDescription>\n\
    \    <flowData>\n\
    \      <intermediateExchange id=\"heat\" unitId=\"unit-mj\" amount=\"1\"\n\
    \                           intermediateExchangeId=\"dddddddd-dddd-dddd-dddd-dddddddddddd\">\n\
    \        <name xml:lang=\"en\">heat</name>\n\
    \        <unitName xml:lang=\"en\">MJ</unitName>\n\
    \        <outputGroup>0</outputGroup>\n\
    \      </intermediateExchange>\n\
    \      <intermediateExchange id=\"fuel\" unitId=\"unit-m3\" amount=\"0.5\"\n\
    \                           intermediateExchangeId=\"eeeeeeee-eeee-eeee-eeee-eeeeeeeeeeee\"\n\
    \                           activityLinkId=\"aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa\">\n\
    \        <name xml:lang=\"en\">natural gas</name>\n\
    \        <unitName xml:lang=\"en\">m3</unitName>\n\
    \        <inputGroup>5</inputGroup>\n\
    \      </intermediateExchange>\n\
    \    </flowData>\n\
    \  </activityDataset>\n\
    \</ecoSpold>\n"
