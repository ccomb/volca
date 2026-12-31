{-# LANGUAGE OverloadedStrings #-}

{- | A sugar factory written as it runs: white sugar, molasses and dried pulp
from the same beet, with the amounts of the whole process. Around it, the
processes supplying its lines, and a candy that consumes its molasses.
-}
module WholeProcessFixture (
    factoryId,
    whiteSugar,
    molasses,
    driedPulp,
    candy,
    beetFarm,
    boiler,
    treatment,
    sugarFactory,
    sharedAt,
    withProduct,
    kitchen,
    kitchenLacking,
    kitchenOf,
    suppliedBy,
    neighbours,
    lineAmount,
    sameProcesses,
    litre,
    megajoule,
    cubicMetre,
    kitchenUnits,

    -- * The same factory, as an author states it
    writtenFactory,
    byShares,
    threeMade,
    sugarMade,
    molassesMade,
    pulpMade,
    perKilogram,
    withoutPrices,
    writtenKey,
    madeHere,
    productsSetAs,
) where

import CrossDBRegionalLCIAFixture (mkDB, mkUUID)
import Data.Bifunctor (first)
import qualified Data.Map.Strict as M
import Data.Store (encode)
import Data.Text (Text)
import qualified Data.UUID as UUID
import Database.Author (AtLeastTwo (..), AuthorContext (..), AuthoredActivity (..), AuthoredPrice (..), AuthoredProduct (..), AuthoredProducts (..), SharedProduct (..), authoredActivityUUID, authoredProductUUID, mapProducts, withProducts)
import Database.Block (Written (..), resolveRow, writtenRow)
import Database.CrossLinking (LinkingContext (..), buildIndexedDatabaseFromDB, defaultLinkingThreshold, emptyAliasMap)
import Database.Journal (JournalOp, productsSet)
import Database.Rebuild (rebuildFromActivities)
import SubstanceRegistry (Cas (..))
import SynonymDB (emptySynonymDB)
import Test.Hspec
import TestHelpers (kgUnit, mkActivity, mkTechFlow, reference, techInput, unitDef, units, wasteInput)
import Types
import UnitConversion (UnitConfig, defaultDimensionOrder, defaultUnitConfig, mkUnitConfig)

factoryId :: UUID
factoryId = mkUUID 100

whiteSugar, molasses, driedPulp :: ProcessRef
whiteSugar = ProcessRef factoryId (mkUUID 201)
molasses = ProcessRef factoryId (mkUUID 202)
driedPulp = ProcessRef factoryId (mkUUID 203)

candy, beetFarm, boiler, treatment :: ProcessRef
candy = ProcessRef (mkUUID 101) (mkUUID 204)
beetFarm = ProcessRef (mkUUID 102) (mkUUID 205)
boiler = ProcessRef (mkUUID 103) (mkUUID 206)
treatment = ProcessRef (mkUUID 104) (mkUUID 207)

carbonDioxide :: UUID
carbonDioxide = mkUUID 208

megajoule, cubicMetre, litre :: UUID
megajoule = mkUUID 301
cubicMetre = mkUUID 302
litre = mkUUID 303

sugarFactory :: BlockKey -> Block
sugarFactory key =
    Block
        { blWhole =
            mkActivity
                "Sugar factory"
                [ (sold whiteSugar 1 0.595){techRole = ReferenceProduct}
                , sold molasses 0.253 0.182
                , sold driedPulp 0.373 0.136
                , boughtFrom beetFarm 6.67
                , (boughtFrom boiler 4.65){techUnitId = megajoule}
                , (wasteInput (prProduct treatment) 0.0030){waIsInput = False, waUnitId = cubicMetre, waActivityLinkId = Just (prActivity treatment), waSupplierClaim = ClaimById (prActivity treatment)}
                , emitted 0.0679
                ]
        , blKey = key
        }
  where
    -- A price per kilogram, where the factory counts by the tonne.
    sold :: ProcessRef -> Double -> Double -> Exchange
    sold product' amount price =
        (techInput (prProduct product') amount)
            { techRole = Coproduct
            , techProperties = noProperties{epPrice = Just (StatedPrice (StatedAmount "EUR" price))}
            }

-- | The factory with typed shares, in the order of its products.
sharedAt :: [Double] -> Block
sharedAt shares = foldr (\(ref, share) -> withProduct ref (\ex -> ex{techShare = Just (ShareDeclared (DeclaredShare share Nothing Nothing))})) (sugarFactory ByShares) (zip [whiteSugar, molasses, driedPulp] shares)

withProduct :: ProcessRef -> (Exchange -> Exchange) -> Block -> Block
withProduct ref change block = block{blWhole = whole{activityLines = packExchanges [if exchangeFlowId ex == prProduct ref then change ex else ex | ex <- exchanges whole]}}
  where
    whole :: Activity
    whole = blWhole block

writtenFactory :: AuthoredProducts -> AuthoredActivity
writtenFactory products = AuthoredActivity{aaName = "Sugar factory", aaLocation = "FR", aaDescription = [], aaProducts = products, aaExchanges = [], aaEntries = []}

threeMade :: AtLeastTwo AuthoredProduct
threeMade = AtLeastTwo sugarMade molassesMade [pulpMade]

byShares :: Double -> Double -> Double -> AuthoredProducts
byShares sugar syrup pulp = SharedByShares (AtLeastTwo (SharedProduct sugarMade sugar) (SharedProduct molassesMade syrup) [SharedProduct pulpMade pulp])

sugarMade, molassesMade, pulpMade :: AuthoredProduct
sugarMade = madeAt "white sugar" 1 595
molassesMade = madeAt "molasses" 0.253 182
pulpMade = madeAt "dried pulp" 0.373 136

-- | A product counted in kilograms, its price per tonne as a market gives it.
madeAt :: Text -> Double -> Double -> AuthoredProduct
madeAt name amount price = AuthoredProduct{apName = name, apAmount = amount, apUnit = "kg", apPrice = Just (AuthoredPrice price "EUR" (Just "t")), apWetMass = Nothing, apDryMass = Nothing}

-- | The product with its price per kilogram, for an engine whose units hold no tonne.
perKilogram :: AuthoredProduct -> AuthoredProduct
perKilogram p = p{apPrice = (\price -> price{aqAmount = aqAmount price / 1000, aqPer = Nothing}) <$> apPrice p}

-- | The products restated by an author who says nothing of their prices.
withoutPrices :: AuthoredProducts -> AuthoredProducts
withoutPrices = mapProducts (\p -> p{apPrice = Nothing})

-- | The identifier of the factory an author states, whatever it makes.
writtenKey :: Text
writtenKey = UUID.toText (authoredActivityUUID "Sugar factory" "FR")

-- | The identifier of the product of that name it makes, in kilograms.
madeHere :: Text -> ProcessRef
madeHere name = ProcessRef (authoredActivityUUID "Sugar factory" "FR") (authoredProductUUID name "kg")

-- | The journal line giving these products to the process this identifier names, as the live change judges it.
productsSetAs :: AuthorContext -> Text -> AuthoredProducts -> Either [Text] JournalOp
productsSetAs ctx target made = do
    row <- maybe (Left ["no process " <> target]) (first pure . writtenRow) (resolveRow (acDb ctx) target)
    productsSet row <$> withProducts ctx Nothing row made

-- | A line saying where it buys by its link alone, with no place of its own.
boughtFrom :: ProcessRef -> Double -> Exchange
boughtFrom supplier amount = (techInput (prProduct supplier) amount){techActivityLinkId = Just (prActivity supplier), techSupplierClaim = ClaimById (prActivity supplier), techLocation = LocationNone}

emitted :: Double -> Exchange
emitted amount =
    BiosphereExchange
        { bioFlowId = carbonDioxide
        , bioAmount = amount
        , bioUnitId = kgUnit
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }

-- | The processes around the factory: its suppliers, and the consumer of its molasses.
neighbours :: M.Map (UUID, UUID) Activity
neighbours =
    M.fromList
        [ (keyOf candy, mkActivity "Candy" [reference (prProduct candy), boughtFrom molasses 0.1])
        , (keyOf beetFarm, (mkActivity "Beet farm" [reference (prProduct beetFarm), emitted 0.05]){activityLocation = "DE"})
        , (keyOf boiler, mkActivity "Boiler" [(reference (prProduct boiler)){techUnitId = megajoule}, emitted 0.07])
        , (keyOf treatment, mkActivity "Wastewater plant" [(reference (prProduct treatment)){techRole = ReferenceInput, techUnitId = cubicMetre}, emitted 0.3])
        ]
  where
    keyOf :: ProcessRef -> (UUID, UUID)
    keyOf ref = (prActivity ref, prProduct ref)

kitchen :: Block -> Either Text Database
kitchen block = kitchenOf Written{wrProcesses = neighbours, wrBlocks = M.singleton factoryId block, wrRecipes = noRecipes}

-- | The kitchen without the process supplying a line of the factory.
kitchenLacking :: ProcessRef -> Block -> Either Text Database
kitchenLacking supplier block = kitchenOf Written{wrProcesses = M.delete (prActivity supplier, prProduct supplier) neighbours, wrBlocks = M.singleton factoryId block, wrRecipes = noRecipes}

-- | The same tables of flows and units, holding these processes.
kitchenOf :: Written -> Either Text Database
kitchenOf =
    rebuildFromActivities
        kitchenUnits
        (mkDB 0 [] [])
            { dbTechFlows = M.fromList [(prProduct ref, (mkTechFlow (prProduct ref) name){tfUnitId = M.findWithDefault kgUnit ref countedIn}) | (ref, name) <- technosphere]
            , dbBioFlows = M.singleton carbonDioxide (BiosphereFlow carbonDioxide "carbon dioxide" kgUnit M.empty CasAbsent Nothing (Just (Compartment Air Nothing)))
            , dbWasteFlows = M.singleton (prProduct treatment) (WasteFlow (prProduct treatment) "wastewater treatment" cubicMetre M.empty CasAbsent Nothing)
            , dbUnits = M.union units (M.fromList [(unit, Unit unit name name "") | (unit, name) <- [(megajoule, "MJ"), (cubicMetre, "m3"), (litre, "L")]])
            }

-- | The units the kitchen counts in.
kitchenUnits :: UnitConfig
kitchenUnits = mkUnitConfig defaultDimensionOrder (M.fromList [("kg", unitDef "mass" 1), ("MJ", unitDef "energy" 1), ("m3", unitDef "volume" 1), ("L", unitDef "volume" 0.001)])

-- | What links a database to the suppliers of this one, called @farms@.
suppliedBy :: Database -> LinkingContext
suppliedBy db =
    LinkingContext
        { lcIndexedDatabases = [buildIndexedDatabaseFromDB "farms" emptySynonymDB db]
        , lcSynonymDB = emptySynonymDB
        , lcUnitConfig = defaultUnitConfig
        , lcThreshold = defaultLinkingThreshold
        , lcLocationHierarchy = M.empty
        , lcGeographyPolicy = GeoGlobal
        , lcSupplierAliases = emptyAliasMap
        }

-- | The products counted otherwise than in kilograms.
countedIn :: M.Map ProcessRef UUID
countedIn = M.fromList [(boiler, megajoule), (treatment, cubicMetre)]

technosphere :: [(ProcessRef, Text)]
technosphere =
    [ (whiteSugar, "white sugar")
    , (molasses, "molasses")
    , (driedPulp, "dried pulp")
    , (candy, "candy")
    , (beetFarm, "sugar beet")
    , (boiler, "heat")
    , (treatment, "wastewater treatment")
    ]

lineAmount :: Text -> Activity -> Maybe Double
lineAmount name act = lookup name [(flow, exchangeAmount ex) | ex <- exchanges act, Just flow <- [M.lookup (exchangeFlowId ex) names]]
  where
    names :: M.Map UUID Text
    names = M.fromList ((carbonDioxide, "carbon dioxide") : [(prProduct ref, flow) | (ref, flow) <- technosphere])

{- | The same processes, whole processes and matrices once saved. The tables of
flows are left out: a line taken away may leave its flow there.
-}
sameProcesses :: Database -> Database -> Expectation
sameProcesses a b = do
    encode (dbProcessIdTable a) `shouldBe` encode (dbProcessIdTable b)
    encode (dbActivities a) `shouldBe` encode (dbActivities b)
    encode (dbBlocks a) `shouldBe` encode (dbBlocks b)
    encode (dbTechnosphereTriples a) `shouldBe` encode (dbTechnosphereTriples b)
    encode (dbBiosphereTriples a) `shouldBe` encode (dbBiosphereTriples b)
