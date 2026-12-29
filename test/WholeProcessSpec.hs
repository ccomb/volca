{-# LANGUAGE OverloadedStrings #-}

{- | A whole process kept as written, and its products' processes divided from
it by the rebuild alone.

One kilogram of white sugar at 595 EUR/t, 0.253 kg of molasses at 182 and
0.373 kg of dried pulp at 136 bring in 0.692 EUR, 86 % of it from the sugar:
the sugar takes 5.74 of the 6.67 kg of beet.
-}
module WholeProcessSpec (spec) where

import Control.Monad (forM, forM_, void)
import CrossDBRegionalLCIAFixture (mkUUID)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Store (decode, encode)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as U
import Database.Author (ResolvedInsert (..))
import Database.Block (Row (..), Written (..), blockProducts, partOfWhole, processesAlone, writtenOf)
import Database.Rebuild (deleteActivities, insertActivities, rebuildFromActivities)
import Matrix (Inventory, computeInventoryMatrix)
import Test.Hspec
import TestHelpers (loadSampleDatabase, mkActivity, mkTechFlow, reference, withinTolerance)
import Types
import UnitConversion (defaultUnitConfig)
import WholeProcessFixture

spec :: Spec
spec = describe "WholeProcess" $ do
    describe "divided" $ do
        it "gives each product its part of every line, by price" $ do
            db <- opened (sugarFactory (By Price))
            amountsOf "sugar beet" db >>= near [5.737, 0.444, 0.489]
            amountsOf "carbon dioxide" db >>= near [0.0584, 0.0045, 0.0050]

        it "gives them other parts by wet mass" $ do
            db <- opened (sugarFactory (By WetMass))
            amountsOf "sugar beet" db >>= near [4.102, 1.038, 1.530]

        it "gives them the shares typed" $ do
            db <- opened (sharedAt [70, 20, 10])
            amountsOf "sugar beet" db >>= near [4.669, 1.334, 0.667]

        it "gives a product its part by price whatever share was left on it" $ do
            db <- opened (sharedAt [100, 0, 0]){blKey = By Price}
            amountsOf "sugar beet" db >>= near [5.737, 0.444, 0.489]

        it "records on each product the share applied" $ do
            db <- opened (sugarFactory (By Price))
            shares <- forM products $ \ref -> do
                act <- processOf ref db
                pure [dsPercent share | ex <- exchanges act, exchangeIsReference ex, Just share <- [exchangeDeclaredShare ex]]
            zipWith (map . withinTolerance 0.005) [86.01, 6.66, 7.33] shares `shouldBe` [[True], [True], [True]]

        it "keeps the whole process as written" $ do
            db <- opened (sugarFactory (By Price))
            (lineAmount "sugar beet" . blWhole =<< M.lookup factoryId (dbBlocks db)) `shouldBe` Just 6.67
            (blockProducts factoryId <$> M.lookup factoryId (dbBlocks db)) `shouldBe` Just products

        it "answers a consumer of a coproduct" $ do
            db <- opened (sugarFactory (By Price))
            consumer <- pidOf candy db
            supplier <- pidOf molasses db
            [(i, amount) | SparseTriple i j amount <- U.toList (dbTechnosphereTriples db), j == consumer] `shouldBe` [(supplier, 0.1)]

        it "adds up to the process written with one product" $ do
            let whole = blWhole (sugarFactory (By Price))
                sugarAlone = whole{activityLines = packExchanges [ex | ex <- exchanges whole, exchangeFlowId ex `notElem` map prProduct [molasses, driedPulp]]}
                others = M.delete (prActivity candy, prProduct candy) neighbours
            db <- opened (sugarFactory (By Price))
            alone <- built (kitchenOf (processesAlone (M.insert (factoryId, prProduct whiteSugar) sugarAlone others)))
            expected <- inventoryOf whiteSugar alone
            parts <- forM (zip products [1, 0.253, 0.373]) $ \(ref, amount) -> M.map (amount *) <$> inventoryOf ref db
            let total = M.unionsWith (+) parts
            sum expected `shouldSatisfy` (> 0.7)
            M.keys total `shouldBe` M.keys expected
            M.elems (M.intersectionWith (withinTolerance 1e-9) expected total) `shouldSatisfy` and

    describe "refused" $ do
        it "refuses a price that is missing, naming the product" $
            refusal (withProduct molasses withoutPrice (sugarFactory (By Price)))
                `shouldBe` Left "Sugar factory (FR) cannot be shared by price: molasses has no price"

        forM_ undivided $ \(why, block, expected) ->
            it ("says all at once " <> why) $ refusal block `shouldBe` Left ("Sugar factory (FR) cannot be shared by " <> expected)

        it "refuses a whole process beside a process of the same activity" $ do
            let pulpAlone = M.insert (factoryId, prProduct driedPulp) (blWhole (sugarFactory (By Price))) neighbours
            void (kitchenOf Written{wrProcesses = pulpAlone, wrBlocks = M.singleton factoryId (sugarFactory (By Price))})
                `shouldBe` Left "Sugar factory (FR) is a whole process: dried pulp cannot have a process of its own beside it"

        it "names in one sentence every process standing beside a whole process" $ do
            let whole = blWhole (sugarFactory (By Price))
                twoAlone = M.union neighbours (M.fromList [((factoryId, prProduct product'), whole) | product' <- [molasses, driedPulp]])
            void (kitchenOf Written{wrProcesses = twoAlone, wrBlocks = M.singleton factoryId (sugarFactory (By Price))})
                `shouldBe` Left "Sugar factory (FR) is a whole process: molasses and dried pulp cannot have a process of their own beside it"

        it "refuses a whole process of one product" $
            refusal (makingOnly [whiteSugar])
                `shouldBe` Left "Sugar factory (FR) is a whole process that makes white sugar alone: it takes two products or more to share one"

        it "refuses a whole process of no product" $
            refusal (makingOnly [])
                `shouldBe` Left "Sugar factory (FR) is a whole process that makes no product: it takes two products or more to share one"

    describe "rebuilt" $ do
        it "rebuilds a database that has none as before" $ do
            db <- loadSampleDatabase "SAMPLE.min3"
            again <- built (rebuildFromActivities defaultUnitConfig db (writtenOf db))
            sameProcesses db again

        it "rebuilds a database that has one as before" $ do
            db <- opened (sugarFactory (By Price))
            again <- built (kitchenOf (writtenOf db))
            sameProcesses db again

        it "keeps no whole process its writer did not hand over" $ do
            db <- opened (sugarFactory (By Price))
            again <- built (rebuildFromActivities defaultUnitConfig db (processesAlone M.empty))
            M.size (dbBlocks again) `shouldBe` 0

        it "keeps the whole process and its products when another process is written" $ do
            db <- opened (sugarFactory (By Price))
            let mill = ProcessRef (mkUUID 105) (mkUUID 209)
                flour = mkActivity "Mill" [reference (prProduct mill)]
                row = ResolvedInsert{riRow = ProcessRow mill flour, riNewTechFlows = [mkTechFlow (prProduct mill) "flour"], riNewWasteFlows = [], riNewBioFlows = []}
            after <- built (insertActivities defaultUnitConfig [row] db)
            expected <- built (kitchenOf (writtenOf db){wrProcesses = M.insert (prActivity mill, prProduct mill) flour neighbours})
            M.keys (dbBlocks after) `shouldBe` [factoryId]
            sameProcesses after expected

        it "comes back whole from its cache" $ do
            db <- opened (sugarFactory (By Price))
            back <- either (fail . show) pure (decode (encode db))
            M.keys (dbBlocks back) `shouldBe` [factoryId]
            sameProcesses db back
            encode back `shouldBe` encode db

    describe "deleted" $ do
        it "keeps the supplier of a process that consumes molasses when another process is deleted" $ do
            db <- opened (sugarFactory (By Price))
            farm <- pidOf beetFarm db
            after <- built (deleteActivities [farm] db)
            linksOf <$> processOf candy after `shouldReturn` [factoryId]

        it "takes the supplier off the whole process and its products when the beet is deleted" $ do
            db <- opened (sugarFactory (By Price))
            farm <- pidOf beetFarm db
            after <- built (deleteActivities [farm] db)
            whole <- wholeOf after
            boughtOf beetFarm whole `shouldBe` [(Nothing, "DE")]
            lineAmount "sugar beet" whole `shouldBe` Just 6.67
            linksOf whole `shouldSatisfy` ((== 2) . length)
            forM_ products $ \ref -> do
                piece <- processOf ref after
                boughtOf beetFarm piece `shouldBe` [(Nothing, "DE")]
            amountsOf "sugar beet" after >>= near [5.737, 0.444, 0.489]

        it "deletes the whole process with its three products" $ do
            let others = M.delete (prActivity candy, prProduct candy) neighbours
            before <- built (kitchenOf (processesAlone others))
            db <- built (kitchenOf Written{wrProcesses = others, wrBlocks = M.singleton factoryId (sugarFactory (By Price))})
            pids <- forM products (`pidOf` db)
            after <- built (deleteActivities pids db)
            M.keys (dbBlocks after) `shouldBe` []
            sameProcesses after before

        it "leaves on a consumer the place its molasses came from when the whole process is deleted" $ do
            db <- opened (sugarFactory (By Price))
            pids <- forM products (`pidOf` db)
            after <- built (deleteActivities pids db)
            boughtOf molasses <$> processOf candy after `shouldReturn` [(Nothing, "FR")]

        it "refuses to delete some of its products" $ do
            db <- opened (sugarFactory (By Price))
            sugar <- pidOf whiteSugar db
            void (deleteActivities [sugar] db)
                `shouldBe` Left "Sugar factory makes white sugar, molasses and dried pulp: delete the three, or change its products."

        it "says how many products to delete" $ do
            db <- opened (sugarFactory (By Price))
            let making made = partOfWhole (dbTechFlows db) Written{wrProcesses = M.empty, wrBlocks = M.singleton factoryId made} (S.singleton (factoryId, prProduct whiteSugar))
                five = foldr alsoMaking (sugarFactory (By Price)) [candy, beetFarm]
            making (makingOnly [whiteSugar, molasses]) `shouldBe` ["Sugar factory makes white sugar and molasses: delete both, or change its products."]
            making five `shouldBe` ["Sugar factory makes candy, sugar beet, white sugar, molasses and dried pulp: delete the 5, or change its products."]

products :: [ProcessRef]
products = [whiteSugar, molasses, driedPulp]

-- | What keeps the factory from being divided, and how it is said.
undivided :: [(String, Block, Text)]
undivided =
    [ ("every price that is missing", withProduct driedPulp withoutPrice (withProduct molasses withoutPrice (sugarFactory (By Price))), "price: molasses has no price; dried pulp has no price")
    , ("every dry mass that is missing", sugarFactory (By DryMass), "dry mass: white sugar has no dry mass; molasses has no dry mass; dried pulp has no dry mass")
    , ("a product that is not in a mass", withProduct molasses inLitres (sugarFactory (By WetMass)), "wet mass: molasses is in L, which is not a mass, and has no wet mass")
    , ("a product that weighs nothing", withProduct molasses (weighing (StatedAmount "kg" 0)) (sugarFactory (By WetMass)), "wet mass: molasses weighs 0 kg")
    , ("prices in two currencies", withProduct molasses (priced (StatedAmount "USD" 0.2)) (sugarFactory (By Price)), "price: the prices are in EUR and USD")
    , ("prices that are all nothing", foldr (`withProduct` priced (StatedAmount "EUR" 0)) (sugarFactory (By Price)) products, "price: every price is 0")
    , ("every share that is missing", sugarFactory ByShares, "shares: white sugar has no share; molasses has no share; dried pulp has no share")
    , ("an amount of nothing", withProduct molasses (\ex -> ex{techAmount = 0}) (sugarFactory (By Price)), "price: molasses has an amount of 0")
    , ("a wet mass that is not one", withProduct molasses (weighing (StatedAmount "MJ" 1)) (sugarFactory (By WetMass)), "wet mass: the wet mass of molasses is in MJ, which is not a mass")
    , ("a dry mass that is not one", withProduct molasses (dried (StatedAmount "MJ" 1)) (foldr (`withProduct` dried (StatedAmount "kg" 1)) (sugarFactory (By DryMass)) products), "dry mass: the dry mass of molasses is in MJ, which is not a mass")
    , ("a price below nothing", withProduct molasses (priced (StatedAmount "EUR" (-0.2))) (sugarFactory (By Price)), "price: the price of molasses is below 0")
    , ("a mass below nothing", withProduct molasses (weighing (StatedAmount "kg" (-1))) (sugarFactory (By WetMass)), "wet mass: molasses weighs less than 0 kg")
    , ("what the division alone finds", withProduct molasses (\ex -> (priced (StatedAmount "EUR" 0.5) ex){techAmount = -1}) (sugarFactory (By Price)), "price: price: a product brings in -0.5")
    ]
  where
    inLitres, withNoProperty :: Exchange -> Exchange
    inLitres ex = (withNoProperty ex){techUnitId = litre}
    withNoProperty ex = ex{techProperties = noProperties}

    priced, weighing, dried :: StatedAmount -> Exchange -> Exchange
    priced amount ex = ex{techProperties = noProperties{epPrice = Just (StatedPrice amount)}}
    weighing amount ex = ex{techProperties = noProperties{epWetMass = Just amount}}
    dried amount ex = ex{techProperties = noProperties{epDryMass = Just amount}}

withoutPrice :: Exchange -> Exchange
withoutPrice ex = ex{techProperties = noProperties}

-- | The factory with typed shares, in the order of its products.
sharedAt :: [Double] -> Block
sharedAt shares = foldr (\(ref, share) -> withProduct ref (\ex -> ex{techShare = Just (ShareDeclared (DeclaredShare share Nothing Nothing))})) (sugarFactory ByShares) (zip products shares)

withProduct :: ProcessRef -> (Exchange -> Exchange) -> Block -> Block
withProduct ref change block = block{blWhole = whole{activityLines = packExchanges [if exchangeFlowId ex == prProduct ref then change ex else ex | ex <- exchanges whole]}}
  where
    whole :: Activity
    whole = blWhole block

makingOnly :: [ProcessRef] -> Block
makingOnly kept = block{blWhole = whole{activityLines = packExchanges [ex | ex <- exchanges whole, not (exchangeIsProductOutput ex) || exchangeFlowId ex `elem` map prProduct kept]}}
  where
    block :: Block
    block = sugarFactory (By Price)

    whole :: Activity
    whole = blWhole block

-- | The whole process with one more product, first in its lines.
alsoMaking :: ProcessRef -> Block -> Block
alsoMaking ref block = block{blWhole = whole{activityLines = packExchanges ((reference (prProduct ref)){techRole = Coproduct} : filter ((/= prProduct ref) . exchangeFlowId) (exchanges whole))}}
  where
    whole :: Activity
    whole = blWhole block

refusal :: Block -> Either Text ()
refusal = void . kitchen

built :: Either Text Database -> IO Database
built = either (fail . T.unpack) pure

opened :: Block -> IO Database
opened = built . kitchen

pidOf :: ProcessRef -> Database -> IO ProcessId
pidOf ref db = maybe (fail ("no process " <> show ref)) pure (findProcessId db (prActivity ref) (prProduct ref))

processOf :: ProcessRef -> Database -> IO Activity
processOf ref db = pidOf ref db >>= maybe (fail ("no row for " <> show ref)) pure . getActivity db

wholeOf :: Database -> IO Activity
wholeOf db = maybe (fail "no whole process") (pure . blWhole) (M.lookup factoryId (dbBlocks db))

linksOf :: Activity -> [UUID]
linksOf = mapMaybe exchangeActivityLinkId . exchanges

-- | The link and the place of each line that consumes this product.
boughtOf :: ProcessRef -> Activity -> [(Maybe UUID, ExchangeLocation)]
boughtOf supplier act = [(link, place) | TechnosphereExchange{techFlowId = flow, techActivityLinkId = link, techLocation = place} <- exchanges act, flow == prProduct supplier]

-- | The amount of one line in the process of each product, for the amount that product makes.
amountsOf :: Text -> Database -> IO [Maybe Double]
amountsOf name db = forM products $ \ref -> lineAmount name <$> processOf ref db

near :: [Double] -> [Maybe Double] -> Expectation
near expected actual
    | length expected == length actual, and (zipWith (maybe False . withinTolerance 1e-3) expected actual) = pure ()
    | otherwise = actual `shouldBe` map Just expected

inventoryOf :: ProcessRef -> Database -> IO Inventory
inventoryOf ref db = pidOf ref db >>= computeInventoryMatrix db >>= either (fail . T.unpack) pure
