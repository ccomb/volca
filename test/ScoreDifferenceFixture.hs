{-# LANGUAGE OverloadedStrings #-}

{- | The bakery of "ParametricSpec", and a later release of it loaded beside
it, so that two processes whose scores differ can be told apart line by line.

The later release has a heavier flour and more of it in the bread, German
electricity in the bread, more smoke, a dearer bin, and a link to the grid's
French electricity that answers no line of the bread. It also holds the bread
stated per tonne and per cubic metre, and a sandwich that draws its electricity
on the grid's German supplier, not its French one.
-}
module ScoreDifferenceFixture (
    -- * The two releases, loaded
    differenceManager,
    licencedDifferenceManager,
    bakeryV2Activities,

    -- * The bakery and its grid
    databases,
    scoringManagerWith,
    bakeryManager,
    bakeryUnits,
    bakeryParameters,
    bakeryActivities,
    gridActivities,
    build,

    -- * Writing a process
    activity,
    reference,
    line,
    emission,
    electricity,
    formulaOf,
    input,
    parameter,
    techFlows,
    units,

    -- * Identifiers
    kg,
    g,
    co2,
    aBread,
    pBread,
    aFlour,
    pFlour,
    aCake,
    pCake,
    aMill,
    pMeal,
    pBran,
    aJam,
    pJam,
    aFR,
    aDE,
    pElectricity,
    aMixFR,
    aMixDE,
    pMix,
    aLoaf,
    pLoaf,
    aDough,
    pDough,
    aBin,
    pWaste,
    aSandwich,
    pSandwich,
    aToast,
    pToast,
    aBreadT,
    pBreadT,
    aBreadM,
    pBreadM,
    aBreadU,
    pBreadU,
) where

import Config (DatabaseConfig (..), defaultConfig)
import Control.Concurrent.STM (atomically, modifyTVar')
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Database (buildDatabaseWithMatrices)
import Database.CrossLinking (LinkingContext (..), buildIndexedDatabaseFromDB, defaultLinkingThreshold, emptyAliasMap)
import Database.Loader (findAllCrossDBLinks)
import Database.Manager (CachePolicy (..), DatabaseManager (..), LoadedDatabase (..), initDatabaseManager)
import Method.Types (Method (..), MethodCF (..), MethodCollection (..), ScoringSet (..), ScoringSetOrigin (..), noFlowUnits, noPackageFlows)
import qualified Method.Types as MT
import SubstanceRegistry (Cas (..))
import SynonymDB (emptySynonymDB)
import TestHelpers (dbConfigFor, install, unitDef)
import Types
import UnitConversion (UnitConfig, UnitDef (..), defaultDimensionOrder, defaultUnitConfig, mergeUnitConfigs, mkUnitConfig)

-- | A manager holding these two databases, and the « co2 » and « model » method collections.
scoringManagerWith :: Database -> Database -> IO DatabaseManager
scoringManagerWith bakery grid = do
    manager <- bakeryManager
    install manager "grid" grid
    install manager "bakery" bakery
    atomically $ modifyTVar' (dmLoadedMethods manager) (M.insert "co2" (MethodCollection [climate] [] [] noFlowUnits noPackageFlows))
    atomically $ modifyTVar' (dmLoadedMethods manager) (M.insert "model" (MethodCollection [located, climate] [single, circular] [] noFlowUnits noPackageFlows))
    pure manager
  where
    -- Only the grid has German electricity, so only the grid's tables find a located factor.
    -- Declared before 'climate', whose identifier sorts first, and weighing carbon dioxide otherwise.
    located :: Method
    located =
        climate
            { methodId = UUID.fromWords 7 0 0 2
            , methodName = "Climate change, located"
            , methodFactors = [MethodCF co2 "carbon dioxide" MT.Output 3 (Just (MT.Compartment "air" "unspecified" "")) CasAbsent "kg" Nothing, MethodCF co2 "carbon dioxide" MT.Output 5 (Just (MT.Compartment "air" "unspecified" "")) CasAbsent "kg" (Just "DE")]
            }

    single :: ScoringSet
    single =
        ScoringSet
            { ssName = "Single"
            , ssUnit = "mPt"
            , ssVariables = M.fromList [("CC", "Climate change"), ("cl", "Climate change, located")]
            , ssComputed = M.fromList [("Both", "CC + 2 * cl")]
            , ssLabels = M.empty
            , ssNormalization = M.fromList [("Both", 4)]
            , ssWeighting = M.fromList [("Both", 1), ("CC", 0.5)]
            , ssScores = M.fromList [("Total", "both + cc")]
            , ssDisplayMultiplier = Just 1000
            , ssUnits = M.empty
            , ssOrigin = DeclaredInConfig
            }

    -- The engine leaves out a set it cannot compute; so must the model.
    circular :: ScoringSet
    circular = single{ssName = "Circular", ssComputed = M.fromList [("A", "B + 1"), ("B", "A + 1")], ssScores = M.fromList [("Total", "a")]}

    climate :: Method
    climate =
        Method
            { methodId = UUID.fromWords 7 0 0 1
            , methodName = "Climate change"
            , methodDescription = Nothing
            , methodUnit = "kg CO2 eq"
            , methodCategory = "Climate change"
            , methodMethodology = Nothing
            , methodFactors = [MethodCF co2 "carbon dioxide" MT.Output 1 (Just (MT.Compartment "air" "unspecified" "")) CasAbsent "kg" Nothing]
            }

-- | The units the fixture states amounts in: the kilogram, the gram, and for the later release's bread the tonne and the cubic metre.
bakeryUnits :: UnitConfig
bakeryUnits = mergeUnitConfigs [defaultUnitConfig, mkUnitConfig defaultDimensionOrder (M.fromList [("g", UnitDef [if d == "mass" then 1 else 0 | d <- defaultDimensionOrder] 0.001), ("t", unitDef "mass" 1000), ("m3", unitDef "volume" 1)])]

-- | A manager that reads those units.
bakeryManager :: IO DatabaseManager
bakeryManager = do
    manager <- initDatabaseManager defaultConfig NoCache
    atomically $ modifyTVar' (dmLoadedUnitDefs manager) (M.insert "bakery" bakeryUnits)
    pure manager

-- | The bakery, linked to the grid the way a load links it, and the grid.
databases :: IO (Database, Database)
databases = do
    grid <- build "grid" techFlows gridActivities M.empty
    bakery <- build "bakery" techFlows bakeryActivities bakeryParameters
    pure (linkedTo grid bakery, grid)

-- | A database with its links to this grid, found the way a load finds them.
linkedTo :: Database -> Database -> Database
linkedTo grid bakery =
    let context =
            LinkingContext
                { lcIndexedDatabases = [buildIndexedDatabaseFromDB "grid" emptySynonymDB grid]
                , lcSynonymDB = emptySynonymDB
                , lcUnitConfig = bakeryUnits
                , lcThreshold = defaultLinkingThreshold
                , lcLocationHierarchy = M.empty
                , lcGeographyPolicy = GeoExact
                , lcSupplierAliases = emptyAliasMap
                }
        links = cdlLinks (findAllCrossDBLinks context (toSimpleDatabase bakery))
     in bakery{dbCrossDBLinks = links}

{- | Electricity in France and in Germany, the second ten times as carbonated,
and each country's grid mix, which buys 1.1 kg of its plant's per kilogram.
-}
gridActivities :: M.Map (UUID, UUID) Activity
gridActivities =
    M.fromList
        [ ((aFR, pElectricity), electricity "FR" 1)
        , ((aDE, pElectricity), electricity "DE" 10)
        , ((aMixFR, pMix), mix "FR" aFR)
        , ((aMixDE, pMix), mix "DE" aDE)
        ]
  where
    mix location plant = (activity "electricity, grid mix" [reference pMix, (line pElectricity 1.1 Input){techActivityLinkId = Just plant}]){activityLocation = location}

build :: Text -> M.Map UUID TechnosphereFlow -> M.Map (UUID, UUID) Activity -> M.Map Text Parameter -> IO Database
build name flows acts parameters =
    either (\e -> fail (T.unpack name <> ": " <> T.unpack e)) pure
        =<< buildDatabaseWithMatrices
            (BuildInputs bakeryUnits M.empty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = acts
                , sdbTechFlows = flows
                , sdbBioFlows = M.singleton co2 (BiosphereFlow co2 "carbon dioxide" kg M.empty CasAbsent Nothing (Just (Compartment Air Nothing)))
                , sdbWasteFlows = M.empty
                , sdbUnits = units
                , sdbDocumentation = noDocumentation
                , sdbParameters = parameters
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }

bakeryParameters :: M.Map Text Parameter
bakeryParameters =
    M.fromList
        [ ("yield", input 1)
        , ("ratio", parameter (CalculatedParameter "yield * 4" (Just 4)))
        , ("share_pct", input 100)
        , ("hydration", input 1)
        ]

bakeryActivities :: M.Map (UUID, UUID) Activity
bakeryActivities =
    M.fromList
        [ ((aBread, pBread), (activity "bread" [reference pBread, flourLine, power "FR" "mix_fr" 1, power "DE" "mix_de" 0, emission "smoke" 1]){activityParameters = M.fromList [("mix_fr", input 1), ("mix_de", input 0), ("smoke", input 1)]})
        , ((aFlour, pFlour), activity "flour" [reference pFlour, emission "0.25 / yield" 0.25])
        , ((aCake, pCake), (activity "cake" [reference pCake, emission "ratio" 12]){activityParameters = M.singleton "yield" (input 3)})
        , ((aMill, pMeal), milled pMeal)
        , ((aMill, pBran), milled pBran)
        , ((aJam, pJam), activity "jam" [(reference pJam){techShare = Just (ShareDeclared DeclaredShare{dsPercent = 100, dsFormula = Just "share_pct", dsBy = Nothing})}])
        , ((aLoaf, pLoaf), activity "loaf" [withFormula (formulaOf "hydration") (reference pLoaf), from aDough (withFormula (formulaOf "1 + hydration") (line pDough 2 Input)), from aBread (line pBread 1 Input), from aBin (withFormula (formulaOf "-0.2 - 0.3 * hydration") (line pWaste (-0.5) Input)), emission "hydration * hydration" 1])
        , ((aDough, pDough), activity "dough" [reference pDough, from aLoaf (withFormula (formulaOf "0.1 * hydration") (line pLoaf 0.1 Input)), (emission "" 0.3){bioFormula = Nothing}])
        , -- A treatment, its reference a negative output.
          ((aBin, pWaste), activity "bin" [line pWaste (-1) ReferenceProduct, (emission "" 2){bioFormula = Nothing}])
        , ((aSandwich, pSandwich), activity "sandwich" [reference pSandwich, (from aBread (line pBread 500 Input)){techUnitId = g}, (line pElectricity 2000 Input){techLocation = "FR", techUnitId = g}, (emission "" 0.1){bioFormula = Nothing}])
        , ((aToast, pToast), toast "FR")
        ]
  where
    from supplier ex = ex{techActivityLinkId = Just supplier}
    flourLine = withFormula (formulaOf "2 * yield") (line pFlour 2 Input){techActivityLinkId = Just aFlour}
    power location formula amount = withFormula (formulaOf formula) (line pElectricity amount Input){techLocation = location}
    milled product' = (activity "mill" [reference product', emission "grind" 1]){activityParameters = M.singleton "grind" (input 1)}

-- | A toast, toasted on 2 kg of one country's grid mix.
toast :: ExchangeLocation -> Activity
toast location = activity "toast" [reference pToast, (line pMix 2 Input){techLocation = location}]

electricity :: Text -> Double -> Activity
electricity location amount = (activity "electricity" [reference pElectricity, (emission "" amount){bioFormula = Nothing}]){activityLocation = location}

activity :: Text -> [Exchange] -> Activity
activity name exs =
    Activity
        { activityName = name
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
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

reference :: UUID -> Exchange
reference product' = line product' 1 ReferenceProduct

line :: UUID -> Double -> TechRole -> Exchange
line product' amount role =
    TechnosphereExchange
        { techFlowId = product'
        , techAmount = amount
        , techUnitId = kg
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

emission :: Text -> Double -> Exchange
emission formula amount =
    BiosphereExchange
        { bioFlowId = co2
        , bioAmount = amount
        , bioUnitId = kg
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = formulaOf formula
        , bioSpread = Nothing
        }

formulaOf :: Text -> Maybe ExchangeFormula
formulaOf formula = Just ExchangeFormula{efName = Nothing, efText = formula}

input :: Double -> Parameter
input value = parameter (InputParameter value Nothing)

parameter :: ParameterDefinition -> Parameter
parameter definition = Parameter{parameterDefinition = definition, parameterUnit = Nothing, parameterDescription = ""}

techFlows :: M.Map UUID TechnosphereFlow
techFlows =
    M.fromList
        [ (product', TechnosphereFlow product' name kg M.empty CasAbsent Nothing)
        | (product', name) <- [(pBread, "bread"), (pFlour, "flour"), (pCake, "cake"), (pMeal, "meal"), (pBran, "bran"), (pJam, "jam"), (pElectricity, "electricity"), (pLoaf, "loaf"), (pDough, "dough"), (pWaste, "waste"), (pSandwich, "sandwich"), (pMix, "electricity, grid mix"), (pToast, "toast")]
        ]

units :: M.Map UUID Unit
units = M.fromList [(kg, Unit kg "kg" "kg" ""), (g, Unit g "g" "g" ""), (tonne, Unit tonne "t" "t" ""), (cubicMetre, Unit cubicMetre "m3" "m3" "")]

kg, g, co2, aBread, pBread, aFlour, pFlour, aCake, pCake, aMill, pMeal, pBran, aJam, pJam, aFR, aDE, pElectricity, aMixFR, aMixDE, pMix, aLoaf, pLoaf, aDough, pDough, aBin, pWaste, aSandwich, pSandwich, aToast, pToast :: UUID
kg = UUID.fromWords 0 0 0 1
g = UUID.fromWords 0 0 0 3
co2 = UUID.fromWords 0 0 0 2
aBread = UUID.fromWords 1 0 0 1
pBread = UUID.fromWords 1 0 0 2
aFlour = UUID.fromWords 2 0 0 1
pFlour = UUID.fromWords 2 0 0 2
aCake = UUID.fromWords 3 0 0 1
pCake = UUID.fromWords 3 0 0 2
aMill = UUID.fromWords 4 0 0 1
pMeal = UUID.fromWords 4 0 0 2
pBran = UUID.fromWords 4 0 0 3
aJam = UUID.fromWords 5 0 0 1
pJam = UUID.fromWords 5 0 0 2
aFR = UUID.fromWords 6 0 0 1
aDE = UUID.fromWords 6 0 0 2
pElectricity = UUID.fromWords 6 0 0 3
aMixFR = UUID.fromWords 6 0 0 4
aMixDE = UUID.fromWords 6 0 0 5
pMix = UUID.fromWords 6 0 0 6
aLoaf = UUID.fromWords 8 0 0 1
pLoaf = UUID.fromWords 8 0 0 2
aDough = UUID.fromWords 8 0 0 3
pDough = UUID.fromWords 8 0 0 4
aBin = UUID.fromWords 8 0 0 5
pWaste = UUID.fromWords 8 0 0 6
aSandwich = UUID.fromWords 8 0 0 7
pSandwich = UUID.fromWords 8 0 0 8
aToast = UUID.fromWords 8 0 0 9
pToast = UUID.fromWords 8 0 0 10

{- | The bakery as a later release writes it. The bread buys more flour, German
electricity and smoke; the flour is heavier; the bin dearer; the bread is also
stated per tonne and per cubic metre; the sandwich draws German electricity, the
toast the German grid mix. The bread keeps the position of each of
its lines, so a line of one release answers the same line of the other.
-}
bakeryV2Activities :: M.Map (UUID, UUID) Activity
bakeryV2Activities =
    M.union
        ( M.fromList
            [ ((aBread, pBread), laterBread (reference pBread))
            , ((aFlour, pFlour), activity "flour" [reference pFlour, emission "0.3 / yield" 0.3])
            , ((aBin, pWaste), activity "bin" [line pWaste (-1) ReferenceProduct, (emission "" 3){bioFormula = Nothing}])
            , ((aBreadT, pBreadT), (laterBread (statedIn tonne (reference pBreadT))){activityName = "bread, t", activityUnit = "t"})
            , ((aBreadM, pBreadM), (laterBread (statedIn cubicMetre (reference pBreadM))){activityName = "bread, m3", activityUnit = "m3"})
            , ((aBreadU, pBreadU), (laterBread (statedIn unregistered (reference pBreadU))){activityName = "bread, unregistered"})
            , ((aSandwich, pSandwich), activity "sandwich" [reference pSandwich, (line pBread 500 Input){techActivityLinkId = Just aBread, techUnitId = g}, (line pElectricity 2000 Input){techLocation = "DE", techUnitId = g}, (emission "" 0.1){bioFormula = Nothing}])
            , ((aToast, pToast), toast "DE")
            ]
        )
        bakeryActivities
  where
    statedIn unit ex = ex{techUnitId = unit}

-- | The later release's bread, its reference line given: 3 kg of flour, 0.4 of German electricity, 1.5 of smoke.
laterBread :: Exchange -> Activity
laterBread referenceLine =
    (activity "bread" [referenceLine, flourLine, power "FR" "mix_fr" 1, power "DE" "mix_de" 0.4, emission "smoke" 1.5]){activityParameters = M.fromList [("mix_fr", input 1), ("mix_de", input 0.4), ("smoke", input 1.5)]}
  where
    flourLine = withFormula (formulaOf "3 * yield") (line pFlour 3 Input){techActivityLinkId = Just aFlour}
    power location formula amount = withFormula (formulaOf formula) (line pElectricity amount Input){techLocation = location}

-- | The flows of the later release: the bakery's, and the bread in tonnes, in cubic metres and in a unit the release does not register.
laterFlows :: M.Map UUID TechnosphereFlow
laterFlows = M.union techFlows (M.fromList [(product', TechnosphereFlow product' "bread" unit M.empty CasAbsent Nothing) | (product', unit) <- [(pBreadT, tonne), (pBreadM, cubicMetre), (pBreadU, unregistered)]])

{- | The later release, linked to this grid as a load links it. Its bread also
buys half a unit of the grid's French electricity that no line of it states: a
fixed amount, which answers none.
-}
laterBakery :: Database -> IO Database
laterBakery grid = do
    built <- build "bakery2" laterFlows bakeryV2Activities bakeryParameters
    let linked = linkedTo grid built
        unstated = [l{cdlCoefficient = 0.5, cdlAnswers = Nothing} | l <- dbCrossDBLinks linked, cdlConsumerActUUID l == aBread, cdlLocation l == "FR"]
    pure linked{dbCrossDBLinks = dbCrossDBLinks linked <> unstated}

{- | « bakery », « bakery2 » and « grid » loaded together, with the collection
'scoringManagerWith' installs.
-}
differenceManager :: IO DatabaseManager
differenceManager = do
    (bakery, grid) <- databases
    bakery2 <- laterBakery grid
    manager <- scoringManagerWith bakery grid
    install manager "bakery2" bakery2
    atomically $ modifyTVar' (dmLoadedUnitDefs manager) (M.insert "bakery2" bakeryUnits)
    pure manager

-- | 'differenceManager', « bakery2 » under a licence that keeps its inventory to itself.
licencedDifferenceManager :: IO DatabaseManager
licencedDifferenceManager = do
    manager <- differenceManager
    atomically $ do
        modifyTVar' (dmAvailableDbs manager) (M.insert "bakery2" (licenced (dbConfigFor "bakery2")))
        modifyTVar' (dmLoadedDbs manager) (M.adjust (\loaded -> loaded{ldConfig = licenced (ldConfig loaded)}) "bakery2")
    pure manager
  where
    licenced :: DatabaseConfig -> DatabaseConfig
    licenced config = config{dcLicence = LicenceOwn OwnLicence{ownText = "Inventory kept private", ownRefused = S.fromList [ReadInventory], ownAttribution = AttributionRequired, ownAcceptance = NoAcceptance}}

-- | The units the later release states a bread in; it registers no unit by the last.
tonne, cubicMetre, unregistered :: UUID
tonne = UUID.fromWords 0 0 0 4
cubicMetre = UUID.fromWords 0 0 0 5
unregistered = UUID.fromWords 0 0 0 6

-- | The bread of the later release in tonnes, in cubic metres and in a unit it does not register.
aBreadT, pBreadT, aBreadM, pBreadM, aBreadU, pBreadU :: UUID
aBreadT = UUID.fromWords 10 0 0 1
pBreadT = UUID.fromWords 10 0 0 2
aBreadM = UUID.fromWords 10 0 0 3
pBreadM = UUID.fromWords 10 0 0 4
aBreadU = UUID.fromWords 10 0 0 5
pBreadU = UUID.fromWords 10 0 0 6
