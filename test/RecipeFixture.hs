{-# LANGUAGE OverloadedStrings #-}

{- | A process model small enough to be computed by hand: seed cotton grown in
two chains, and its fibre ginned from it. Every number is invented.
-}
module RecipeFixture (
    sentFiles,
    chainFiles,
    changed,
    excepting,
    compostRef,
    ureaRef,
    gridInRef,
    gridTrRef,
    lorryRef,
    heatRef,
    farmRef,
    farmTrRef,
    ginningRef,
    n2oId,
    vocabulary,
    fixtureUnits,
    unitIdOf,
    background,
    laterBackground,
    laterOf,
    homeDb,
    recordedDb,
    madeOf,
    chainMade,
    chainRecipes,
    modelDb,
    withModel,
    withModelBeside,
    withEmptyModel,
    withCreated,
    withWater,
    waterFiles,
    waterBackground,
    waterId,
    riverId,
    drawing,
    selling,
    coldStore,
    soldFrom,
    buyingFrom,
    share,
    seedCotton,
    shouldBeNear,
    built,
    heldModel,
    keysOf,
    pidsOf,
    inputsOf,
    linesOf,
    supplierHeld,
    diggerRef,
    digging,
    activityMaking,
    inserted,
    buyingHere,
    pressing,
    pressed,
    made,
    judgedIn,
    emptyDb,
    minted,
    mintedMade,
    adopted,
    firstWrite,
    rewriting,
    renamedWrite,
    shouldHoldAs,
    shouldBeAs,
    reloaded,
    withoutBackground,
    withoutOrganic,
) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Monad (void)
import Data.Bifunctor (first, second)
import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Store (encode)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Expectation, expectationFailure, shouldBe, shouldReturn)

import Config (defaultConfig)
import CrossDBRegionalLCIAFixture (mkDB, mkUUID)
import Data.JournalFile (noOrigin)
import Database.Author (AmountFrom (..), AtLeastTwo (..), AuthorContext (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProduct (..), AuthoredProducts (..), FlowRef (..), ResolvedInsert (..), SharedProduct (..), authoredActivityUUID, authoredProductUUID, validateAuthored)
import Database.Block (Row (..), Written (..), processesAlone, productKey, writtenOf)
import Database.CrossLinking (buildIndexedDatabaseFromDB)
import Database.Edit (RecipesSent (..), WriteVerb (..), createDatabase, refusalMessage, writeActivities, writeRecipes)
import Database.Journal (nothingStated)
import Database.Line (Quantity (..), flowLine, productLine, unitRowsOf, unitTable)
import Database.Manager (CachePolicy (..), DatabaseManager (..), DependencyEdit (..), LoadedDatabase (..), finalizeDatabase, getDatabase, initDatabaseManager, loadDatabase, relinkDatabase, removeDependencyFromStaged, unloadDatabase)
import Database.MatrixBuild (findProducer)
import Database.Rebuild (AdoptedFlows (..), RecipesWritten (..), insertActivities, rebuildFromActivities)
import Database.Recipe (Generated (..), GeneratedProcess (..), VariantAsked (..), Vocabulary (..), generate)
import Database.RecipeFile (FileName (..), RecipeName (..), RowKey (..), Variant (..), byRecipe, readBook)
import Database.RecipeWrite (Background (..), WriteContext (..), filesAlone)
import SubstanceRegistry (Cas (..))
import SynonymDB (emptySynonymDB)
import TestHelpers (dbConfigFor, install, mkActivity, withDataDirAt)
import Types
import UnitConversion (UnitConfig, buildFromCSV)

compostRef, ureaRef, gridInRef, gridTrRef, lorryRef, heatRef, farmRef, farmTrRef, ginningRef :: ProcessRef
compostRef = ProcessRef (mkUUID 1) (mkUUID 101)
ureaRef = ProcessRef (mkUUID 2) (mkUUID 102)
gridInRef = ProcessRef (mkUUID 3) (mkUUID 103)
gridTrRef = ProcessRef (mkUUID 4) (mkUUID 103)
lorryRef = ProcessRef (mkUUID 5) (mkUUID 105)
heatRef = ProcessRef (mkUUID 6) (mkUUID 106)
farmRef = ProcessRef (mkUUID 11) (mkUUID 111)
farmTrRef = ProcessRef (mkUUID 12) (mkUUID 111)
ginningRef = ProcessRef (mkUUID 13) (mkUUID 113)

n2oId :: UUID
n2oId = mkUUID 201

-- | What the database that holds the model knows: the units, the products of the six suppliers and the emission.
vocabulary :: Vocabulary
vocabulary =
    Vocabulary
        { vcUnits = unitTable fixtureUnits (M.fromList [(unitIdOf name, Unit{unitId = unitIdOf name, unitName = name, unitSymbol = name, unitComment = ""}) | name <- M.keys unitIds])
        , vcTech = M.fromList [(prProduct (suRef one), productOf one) | one <- suppliers]
        , vcBio = M.singleton n2oId BiosphereFlow{bfId = n2oId, bfName = "Dinitrogen monoxide", bfUnitId = unitIdOf "kg", bfSynonyms = M.empty, bfCAS = CasAbsent, bfSubstanceId = Nothing, bfCompartment = Just (Compartment Air Nothing)}
        , vcWaste = M.empty
        }
  where
    productOf :: Supplied -> TechnosphereFlow
    productOf one = TechnosphereFlow{tfId = prProduct (suRef one), tfName = suProduct one, tfUnitId = unitIdOf (suUnit one), tfSynonyms = M.empty, tfCAS = CasAbsent, tfSubstanceId = Nothing}

-- | The units the fixture counts in.
fixtureUnits :: UnitConfig
fixtureUnits = either (error . T.unpack) id (buildFromCSV "name,dimension,factor\nkg,mass,1\nt,mass,1000\nkWh,energy,3.6\nMJ,energy,1\nt*km,mass*length,1\nm3,volume,1\n")

unitIds :: M.Map Text UUID
unitIds = M.fromList (zip ["kg", "t", "kWh", "MJ", "t*km", "m3"] (map mkUUID [901 ..]))

unitIdOf :: Text -> UUID
unitIdOf name = M.findWithDefault UUID.nil name unitIds

-- | A process of the background database, as a row of @suppliers.csv@ says it.
data Supplied = Supplied
    { suRef :: ProcessRef
    , suName, suPlace, suProduct, suUnit :: Text
    }

suppliers :: [Supplied]
suppliers =
    [ Supplied compostRef "compost production" "IN" "compost" "kg"
    , Supplied ureaRef "urea production" "GLO" "urea" "kg"
    , Supplied gridInRef "electricity supply" "IN" "electricity" "kWh"
    , Supplied gridTrRef "electricity supply" "TR" "electricity" "kWh"
    , Supplied lorryRef "lorry transport" "GLO" "lorry transport" "t*km"
    , Supplied heatRef "heat from liquefied gas" "GLO" "heat" "MJ"
    ]

-- | The database the model buys from: each of its processes emits 0.1 kg of dinitrogen monoxide.
background :: SimpleDatabase
background = producing suppliers

-- | Another release of it: the same processes, each under another identifier.
laterBackground :: SimpleDatabase
laterBackground = producing [one{suRef = laterOf (suRef one)} | one <- suppliers]

laterOf :: ProcessRef -> ProcessRef
laterOf ref = ref{prActivity = UUID.fromWords64 (fst (UUID.toWords64 (prActivity ref))) 1}

producing :: [Supplied] -> SimpleDatabase
producing sold =
    SimpleDatabase
        { sdbActivities = M.fromList [(productKey (suRef one), production one) | one <- sold]
        , sdbTechFlows = vcTech vocabulary
        , sdbBioFlows = vcBio vocabulary
        , sdbWasteFlows = M.empty
        , sdbUnits = unitRowsOf (vcUnits vocabulary)
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    production :: Supplied -> Activity
    production one =
        (mkActivity (suName one) (productLine ReferenceProduct (suRef one) (Quantity 1 (unitIdOf (suUnit one)) Nothing) : emitted))
            { activityLocation = suPlace one
            , activityUnit = suUnit one
            }

    emitted :: [Exchange]
    emitted = [flowLine flow Emission 0.1 Nothing | flow <- M.elems (vcBio vocabulary)]

-- | The database that holds the model, before any process: it knows what the background one does, and what the model makes.
homeDb :: Database
homeDb =
    (mkDB 0 [] [])
        { dbTechFlows = M.union (M.fromList [(prProduct ref, productMade ref name) | (ref, name) <- [(farmRef, "seed cotton"), (ginningRef, "cotton fibre")]]) (sdbTechFlows background)
        , dbBioFlows = sdbBioFlows background
        , dbWasteFlows = sdbWasteFlows background
        , dbUnits = sdbUnits background
        , dbDependsOn = ["background"]
        }

productMade :: ProcessRef -> Text -> TechnosphereFlow
productMade ref name = TechnosphereFlow{tfId = prProduct ref, tfName = name, tfUnitId = unitIdOf "kg", tfSynonyms = M.empty, tfCAS = CasAbsent, tfSubstanceId = Nothing}

-- | The processes of the model that can be made, as ordinary written ones.
recordedDb :: Either Text Database
recordedDb = do
    book <- either (Left . T.unlines . NE.toList) Right (readBook chainFiles)
    let made = generate vocabulary book (M.fromList [(variant, VariantAsked (Right ref) M.empty) | (variant, ref) <- chainMade])
    rebuildFromActivities fixtureUnits homeDb (processesAlone (M.fromList [(productKey (gpProcess one), gpActivity one) | one <- M.elems (gnReady made)]))

-- | The variants of the model that are made, each with its process.
chainMade :: [(Variant, ProcessRef)]
chainMade = [(Variant "farm" "IN organic", farmRef), (Variant "farm" "TR conventional", farmTrRef), (Variant "ginning" "IN organic", ginningRef)]

-- | A model of these files, these variants of it being made.
madeOf :: M.Map FileName Text -> [(Variant, ProcessRef)] -> Recipes
madeOf files made =
    Recipes
        { rsBook = either (error . T.unpack . T.unlines . NE.toList) id (readBook files)
        , rsMade = byRecipe (M.fromList made)
        }

chainRecipes :: Recipes
chainRecipes = madeOf chainFiles chainMade

-- | A database that holds this model, and no written process.
modelDb :: Recipes -> Either Text Database
modelDb recipes = rebuildFromActivities fixtureUnits homeDb (processesAlone M.empty){wrRecipes = recipes}

-- | An engine that holds the model, written in a database of its own and linked to the one it buys from.
withModel :: (DatabaseManager -> IO a) -> IO a
withModel = withModelBeside background (modelDb chainRecipes)

-- | The same, these being the database it buys from and the one that holds the model.
withModelBeside :: SimpleDatabase -> Either Text Database -> (DatabaseManager -> IO a) -> IO a
withModelBeside sold holding act = withCreated sold $ \manager created -> do
    db <- built holding
    install manager "model" db{dbBuiltWith = dbBuiltWith (ldDatabase created)}
    atomically $ modifyTVar' (dmLoadedDbs manager) (M.adjust (\loaded -> loaded{ldConfig = ldConfig created}) "model")
    _ <- built =<< relinkDatabase manager "model"
    act manager

-- | An engine that holds the database the model buys from, and an empty one to write the model in.
withEmptyModel :: (DatabaseManager -> IO a) -> IO a
withEmptyModel act = withCreated background (const . act)

-- | The same water, stated without a subcompartment and filed at a river.
waterId, riverId :: UUID
waterId = mkUUID 202
riverId = mkUUID 203

-- | The background database, which knows the water both ways.
waterBackground :: SimpleDatabase
waterBackground = background{sdbBioFlows = M.union (M.fromList [(waterId, water waterId Nothing), (riverId, water riverId (Just "river"))]) (sdbBioFlows background)}
  where
    water :: UUID -> Maybe Text -> BiosphereFlow
    water flow place = BiosphereFlow{bfId = flow, bfName = "Water", bfUnitId = unitIdOf "m3", bfSynonyms = M.empty, bfCAS = CasAbsent, bfSubstanceId = Nothing, bfCompartment = Just (Compartment NaturalResource place)}

-- | The model whose farms draw water too, filed nowhere.
waterFiles :: M.Map FileName Text
waterFiles =
    M.adjust (<> T.unlines ["", "[[resources]]", "line   = \"water\"", "flow   = \"common.water\"", "amount = \"2550 / yield\"", "unit   = \"m3\""]) "farm.toml" $
        M.adjust (<> "water,Water,natural resource,,m3,,,\n") "flows.csv" $
            changed "common.csv" "lorry,lpg_heat,n2o\nlorry,lpg_heat,n2o" "lorry,lpg_heat,n2o,water\nlorry,lpg_heat,n2o,water" sentFiles

{- | An engine that holds this model, beside a process written by hand that draws
its water from a river, which has the database know that flow.
-}
withWater :: (DatabaseManager -> IO a) -> IO a
withWater act = withCreated waterBackground $ \manager _ -> do
    built . first refusalMessage . void =<< writeActivities manager "model" noOrigin nothingStated CreateActivities [drawing "River pump" riverId]
    built . first refusalMessage . void =<< writeRecipes manager "model" noOrigin RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just waterFiles)}
    act manager

-- | A process written by its author that draws this water.
drawing :: Text -> UUID -> AuthoredActivity
drawing name water =
    AuthoredActivity
        { aaName = name
        , aaLocation = "IN"
        , aaDescription = []
        , aaProducts = OneProduct (made name 1)
        , aaExchanges = [AuthoredLine AuthoredBio{abFlow = FlowById water, abDirection = Resource, abAmount = 1, abUnit = Just "m3", abComment = Nothing, abSpread = Nothing} FromCall]
        , aaEntries = []
        }

-- | The database of the model as a person creates it, which gives it its home and its settings.
withCreated :: SimpleDatabase -> (DatabaseManager -> LoadedDatabase -> IO a) -> IO a
withCreated sold act =
    withSystemTempDirectory "volca-model" $ \root -> withDataDirAt root $ do
        manager <- initDatabaseManager defaultConfig UseCache
        selling manager "background" sold
        (created, _) <- built =<< createDatabase manager "model" ["background"]
        act manager created

-- | Have an engine hold these processes, in a database of this name read from its configuration.
selling :: DatabaseManager -> Text -> SimpleDatabase -> IO ()
selling manager name sold = do
    supplying <- built (soldFrom sold)
    install manager name supplying
    atomically $ do
        modifyTVar' (dmAvailableDbs manager) (M.insert name (dbConfigFor name))
        modifyTVar' (dmIndexedDbs manager) (M.insert name (buildIndexedDatabaseFromDB name emptySynonymDB supplying))

-- | These processes as the engine holds them, in a database that buys from no other.
soldFrom :: SimpleDatabase -> Either Text Database
soldFrom sold = rebuildFromActivities fixtureUnits homeDb{dbTechFlows = sdbTechFlows sold, dbBioFlows = sdbBioFlows sold, dbWasteFlows = sdbWasteFlows sold, dbUnits = sdbUnits sold, dbDependsOn = []} (processesAlone (sdbActivities sold))

-- | What a model written in this database can buy from: itself, and these, each under its name.
buyingFrom :: [(Text, SimpleDatabase)] -> Database -> WriteContext
buyingFrom sellers db = WriteContext{wcDatabase = db, wcBackgrounds = map offered sellers, wcUnits = fixtureUnits}
  where
    offered :: (Text, SimpleDatabase) -> Background
    offered (name, sold) =
        let held = either (error . T.unpack) id (soldFrom sold)
         in Background{bgIndex = buildIndexedDatabaseFromDB name emptySynonymDB held, bgDatabase = held}

-- | What the fibre of one hectare of the first chain weighs in the value of its seed cotton, and what one kilogram of it takes.
share, seedCotton :: Double
share = 340 * 1.60 / (340 * 1.60 + 560 * 0.25)
seedCotton = 1000 / 340 * share

-- | The model as a person sends it, no supplier and no flow looked for yet.
sentFiles :: M.Map FileName Text
sentFiles =
    M.fromList
        [
            ( "chain.csv"
            , T.unlines
                [ "chain,place,yield,ef_n2o,fibre,seed,price_fibre,price_seed,elec_ginning,lpg_ginning,haul_ginning"
                , "IN organic,IN,1700,0.01,340,560,1.60,0.25,180,0,30"
                , "TR conventional,TR,3800,0.01,400,550,1.70,0.30,210,,25"
                ]
            )
        , ("place.csv", T.unlines ["place,electricity", "IN,grid_in", "TR,grid_tr"])
        , ("fertiliser.csv", T.unlines ["fertiliser,supplier,n_content", "compost,compost,0.015", "urea,urea,0.46"])
        , ("fertiliser_use.csv", T.unlines ["row,chain,fertiliser,quantity", "1,IN organic,compost,5000", "2,TR conventional,urea,150"])
        , ("common.csv", T.unlines ["lorry,lpg_heat,n2o", "lorry,lpg_heat,n2o"])
        ,
            ( "suppliers.csv"
            , T.unlines
                [ "suppliers,database,process,place,product,unit,id,recipe,variant"
                , "compost,background,compost production,IN,compost,kg,,,"
                , "urea,background,urea production,GLO,urea,kg,,,"
                , "grid_in,background,electricity supply,IN,electricity,kWh,,,"
                , "grid_tr,background,electricity supply,TR,electricity,kWh,,,"
                , "lorry,background,lorry transport,GLO,lorry transport,t*km,,,"
                , "lpg_heat,background,heat from liquefied gas,GLO,heat,MJ,,,"
                ]
            )
        , ("flows.csv", T.unlines ["flows,name,compartment,subcompartment,unit,cas,id,new", "n2o,Dinitrogen monoxide,air,,kg,,,"])
        ,
            ( "farm.toml"
            , T.unlines
                [ "name     = \"Seed cotton, at farm\""
                , "variants = \"chain\""
                , "process  = \"seed cotton production, {chain}\""
                , "place    = \"{place}\""
                , "product  = { name = \"seed cotton\", amount = 1, unit = \"kg\" }"
                , ""
                , "[[inputs]]"
                , "line     = \"fertilisers\""
                , "for_each = \"fertiliser_use\""
                , "supplier = \"fertiliser.supplier\""
                , "amount   = \"quantity / yield\""
                , "unit     = \"kg\""
                , ""
                , "[[emissions]]"
                , "line   = \"n2o\""
                , "flow   = \"common.n2o\""
                , "amount = \"total(fertiliser_use; quantity * fertiliser.n_content * ef_n2o) * 44/28 / yield\""
                , "unit   = \"kg\""
                ]
            )
        ,
            ( "ginning.toml"
            , T.unlines
                [ "name     = \"Cotton fibre, ginning\""
                , "variants = \"chain\""
                , "process  = \"cotton fibre production, ginning, {chain}\""
                , "place    = \"{place}\""
                , "product  = { name = \"cotton fibre\", amount = 1, unit = \"kg\" }"
                , ""
                , "[computed]"
                , "fibre_share = \"fibre * price_fibre / (fibre * price_fibre + seed * price_seed)\""
                , ""
                , "[[inputs]]"
                , "line   = \"seed_cotton\""
                , "recipe = \"farm\""
                , "amount = \"1000 / fibre * fibre_share\""
                , "unit   = \"kg\""
                , ""
                , "[[inputs]]"
                , "line     = \"electricity\""
                , "supplier = \"place.electricity\""
                , "amount   = \"elec_ginning * fibre_share / fibre / 3.6\""
                , "unit     = \"kWh\""
                , ""
                , "[[inputs]]"
                , "line     = \"lpg\""
                , "supplier = \"common.lpg_heat\""
                , "amount   = \"lpg_ginning * fibre_share / fibre\""
                , "unit     = \"MJ\""
                , ""
                , "[[inputs]]"
                , "line     = \"lorry\""
                , "supplier = \"common.lorry\""
                , "amount   = \"haul_ginning * fibre_share / fibre\""
                , "unit     = \"t*km\""
                ]
            )
        ]

-- | The same model once every supplier and flow has been found.
chainFiles :: M.Map FileName Text
chainFiles = foldr identified (changed "flows.csv" "kg,,," ("kg,," <> UUID.toText n2oId <> ",") sentFiles) found
  where
    identified :: (Text, ProcessRef) -> M.Map FileName Text -> M.Map FileName Text
    identified (words', ref) = changed "suppliers.csv" (words' <> ",,,") (words' <> "," <> processRefText ref <> ",,")

    found :: [(Text, ProcessRef)]
    found =
        [ ("compost,kg", compostRef)
        , ("urea,kg", ureaRef)
        , ("IN,electricity,kWh", gridInRef)
        , ("TR,electricity,kWh", gridTrRef)
        , ("t*km", lorryRef)
        , ("heat,MJ", heatRef)
        ]

-- | Another model, of one variant, that takes its electricity from this row of the suppliers.
coldStore :: Text -> M.Map FileName Text
coldStore power =
    M.fromList
        [ ("site.csv", T.unlines ["site,power,consumption", "north," <> power <> ",0.2"])
        ,
            ( "store.toml"
            , T.unlines
                [ "name     = \"Cold storage\""
                , "variants = \"site\""
                , "process  = \"cold storage, {site}\""
                , "place    = \"IN\""
                , "product  = { name = \"cold storage\", amount = 1, unit = \"kg\" }"
                , ""
                , "[[inputs]]"
                , "line     = \"electricity\""
                , "supplier = \"power\""
                , "amount   = \"consumption\""
                , "unit     = \"kWh\""
                ]
            )
        ]

-- | The files with one text of one of them in the place of another. A text that is not there is a mistake of the test.
changed :: FileName -> Text -> Text -> M.Map FileName Text -> M.Map FileName Text
changed file old new files = case M.lookup file files of
    Just text | old `T.isInfixOf` text -> M.insert file (T.replace old new text) files
    _ -> error (show file <> " does not hold " <> show old)

-- | The files with one exception more in this recipe: a variant, what it is made to, and why.
excepting :: FileName -> Text -> [Text] -> M.Map FileName Text -> M.Map FileName Text
excepting file variant said = M.adjust (<> T.unlines (["", "[[exceptions]]", "variant = \"" <> variant <> "\""] <> said <> ["reason = \"Told by the mill\""])) file

-- | The same keys, whatever their order, and amounts within a relative 1e-9 of the ones expected.
shouldBeNear :: (Ord key, Show key) => [(key, Double)] -> [(key, Double)] -> Expectation
shouldBeNear got wanted
    | map fst sorted == map fst expected && and (zipWith near (map snd sorted) (map snd expected)) = pure ()
    | otherwise = expectationFailure ("expected " <> show wanted <> "\nbut got  " <> show got)
  where
    sorted = sort got
    expected = sort wanted

    near :: Double -> Double -> Bool
    near x y = abs (x - y) <= 1e-9 * max (abs x) (abs y)

-- | The database that holds the model, as the engine has it now.
heldModel :: DatabaseManager -> IO Database
heldModel manager = getDatabase manager "model" >>= maybe (fail "the model is not loaded") (pure . ldDatabase)

built :: Either Text a -> IO a
built = either (fail . T.unpack) pure

keysOf :: Database -> S.Set ProcessRef
keysOf = S.fromList . map (uncurry ProcessRef) . V.toList . dbProcessIdTable

pidsOf :: [ProcessRef] -> Database -> [ProcessId]
pidsOf refs db = [pid | ref <- refs, Just pid <- [findProcessId db (prActivity ref) (prProduct ref)]]

inputsOf :: ProcessRef -> Database -> [Exchange]
inputsOf ref db = [line | pid <- pidsOf [ref] db, line <- exchanges (dbActivities db V.! fromIntegral pid), not (exchangeIsReference line)]

-- | What the lines of a process buy or emit, with how much.
linesOf :: ProcessRef -> Database -> [(UUID, Double)]
linesOf ref db = [(maybe (exchangeFlowId line) rsActivity (claimedRecord (exchangeSupplierClaim line)), exchangeAmount line) | line <- inputsOf ref db]

-- | Whether each line of the first that buys the product of the second finds its supplier in this database.
supplierHeld :: ProcessRef -> ProcessRef -> Database -> [Bool]
supplierHeld buyer supplier db = [isJust (findProducer (dbProcessIdLookup db) line) | line <- inputsOf buyer db, exchangeFlowId line == prProduct supplier]

-- | A process written by hand beside the model, which it can buy compost from.
diggerRef :: ProcessRef
diggerRef = ProcessRef (mkUUID 22) (mkUUID 101)

digging :: ResolvedInsert
digging = inserted diggerRef (activityMaking "Digger" diggerRef)

activityMaking :: Text -> ProcessRef -> Activity
activityMaking name ref = mkActivity name [productLine ReferenceProduct ref (Quantity 1 (unitIdOf "kg") Nothing)]

inserted :: ProcessRef -> Activity -> ResolvedInsert
inserted ref activity = ResolvedInsert{riRow = ProcessRow ref activity, riNewTechFlows = [], riNewWasteFlows = [], riNewBioFlows = []}

-- | The files with the compost bought from this process of the same database.
buyingHere :: ProcessRef -> M.Map FileName Text -> M.Map FileName Text
buyingHere ref = changed "suppliers.csv" ("compost,background,compost production,IN,compost,kg," <> processRefText compostRef) ("compost,,Digger,FR,compost,kg," <> processRefText ref)

-- | A process written by its author, making compost and oil, beside the model of these files.
pressing :: M.Map FileName Text -> IO Database
pressing files = do
    (rows, _) <- either (fail . show) pure (validateAuthored (judgedIn homeDb) [press])
    db <- built (insertActivities fixtureUnits rows homeDb)
    built (rebuildFromActivities fixtureUnits db (writtenOf db){wrRecipes = madeOf files chainMade})
  where
    press :: AuthoredActivity
    press = AuthoredActivity{aaName = "Press", aaLocation = "IN", aaDescription = [], aaProducts = SharedByShares (AtLeastTwo (SharedProduct (made "compost" 2) 40) (SharedProduct (made "oil" 1) 60) []), aaExchanges = [AuthoredLine AuthoredBio{abFlow = FlowById n2oId, abDirection = Emission, abAmount = 0.1, abUnit = Just "kg", abComment = Nothing, abSpread = Nothing} FromCall], aaEntries = []}

pressed :: Text -> ProcessRef
pressed product' = ProcessRef (authoredActivityUUID "Press" "IN") (authoredProductUUID product' "kg")

made :: Text -> Double -> AuthoredProduct
made name amount = AuthoredProduct{apName = name, apAmount = amount, apUnit = "kg", apPrice = Nothing, apWetMass = Nothing, apDryMass = Nothing}

-- | A database that knows no flow and no unit yet, and buys from the background one.
emptyDb :: Database
emptyDb = (mkDB 0 [] []){dbDependsOn = ["background"]}

-- | The identifier that the texts of a variant give its process.
minted :: RecipeName -> RowKey -> ProcessRef
minted recipe key@(RowKey chain) = case recipe of
    "farm" -> named "seed cotton production, " "seed cotton"
    "ginning" -> named "cotton fibre production, ginning, " "cotton fibre"
    _ -> error (show recipe <> " makes nothing in this model")
  where
    named :: Text -> Text -> ProcessRef
    named called product' = ProcessRef (authoredActivityUUID (called <> chain) (placeOfChain key)) (authoredProductUUID product' "kg")

    placeOfChain :: RowKey -> Text
    placeOfChain (RowKey name) = T.take 2 name

-- | The variants of the model that can be made, each under the identifier its texts give.
mintedMade :: [(Variant, ProcessRef)]
mintedMade = [(variant, minted (vrRecipe variant) (vrKey variant)) | (variant, _) <- chainMade]

-- | What the model needs that an empty database does not know: the flows of its suppliers, its own products, and the units.
adopted :: AdoptedFlows
adopted =
    AdoptedFlows
        { afTech = M.elems (sdbTechFlows background) <> [productMade (minted "farm" "IN organic") "seed cotton", productMade (minted "ginning" "IN organic") "cotton fibre"]
        , afWaste = []
        , afBio = M.elems (sdbBioFlows background)
        , afUnits = M.elems (sdbUnits background)
        }

-- | The same processes under the same identifiers, the same model, the same flows and units.
shouldHoldAs :: Database -> Database -> Expectation
shouldHoldAs got wanted = do
    keysOf got `shouldBe` keysOf wanted
    dbRecipes got `shouldBe` dbRecipes wanted
    -- An activity and a flow are not compared by value: what the cache would write of them is.
    differing `shouldBe` []
  where
    differing :: [Text]
    differing =
        [ what
        | (what, as) <-
            [ ("processes", encode . dbActivities)
            , ("whole processes", encode . dbBlocks)
            , ("products", encode . dbTechFlows)
            , ("wastes", encode . dbWasteFlows)
            , ("flows of nature", encode . dbBioFlows)
            , ("units", encode . dbUnits)
            , ("technosphere", encode . dbTechnosphereTriples)
            , ("biosphere", encode . dbBiosphereTriples)
            ]
        , as got /= as wanted
        ]

-- | The same, bought from the same databases.
shouldBeAs :: Database -> Database -> Expectation
shouldBeAs got wanted = do
    got `shouldHoldAs` wanted
    S.fromList (dbCrossDBLinks got) `shouldBe` S.fromList (dbCrossDBLinks wanted)

-- | The model as the engine gives it back from its files.
reloaded :: DatabaseManager -> IO Database
reloaded manager = do
    unloadDatabase manager "model" `shouldReturn` Right ()
    void (loadDatabase manager "model" >>= built)
    heldModel manager

-- | The model once the database it buys from is gone.
withoutBackground :: DatabaseManager -> Expectation
withoutBackground manager = do
    (void <$> removeDependencyFromStaged manager (DependencyEdit "model" "background")) `shouldReturn` Right ()
    (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()

-- | The files without one of the two chains, and so without its farm nor its ginning.
withoutOrganic :: M.Map FileName Text
withoutOrganic = changed "chain.csv" "IN organic,IN,1700,0.01,340,560,1.60,0.25,180,0,30\n" "" (changed "fertiliser_use.csv" "1,IN organic,compost,5000\n" "" chainFiles)

judgedIn :: Database -> AuthorContext
judgedIn db = AuthorContext{acDb = db, acDeps = [], acUnitConfig = fixtureUnits}

-- | The model written into a database that knows nothing yet.
firstWrite :: RecipesWritten
firstWrite = (rewriting chainFiles){rwFlows = adopted, rwMade = M.fromList (map (second Just) mintedMade)}

-- | The model written again with these files, which makes and removes nothing.
rewriting :: M.Map FileName Text -> RecipesWritten
rewriting files = RecipesWritten{rwFiles = M.map Just files, rwFlows = mempty, rwMade = M.empty}

-- | The farm recipe under another file name, and one variant more.
renamedWrite :: RecipesWritten
renamedWrite =
    RecipesWritten
        { rwFiles =
            M.fromList
                [ ("farm.toml", Nothing)
                , ("growing.toml", M.lookup "farm.toml" chainFiles)
                , ("ginning.toml", M.lookup "ginning.toml" (changed "ginning.toml" "recipe = \"farm\"" "recipe = \"growing\"" chainFiles))
                , ("chain.csv", M.lookup "chain.csv" (changed "chain.csv" "210,,25" "210,0,25" chainFiles))
                ]
        , rwFlows = mempty
        , rwMade =
            M.fromList
                ( (Variant "ginning" "TR conventional", Just (minted "ginning" "TR conventional"))
                    : concat [[(Variant "farm" key, Nothing), (Variant "growing" key, Just (minted "farm" key))] | key <- ["IN organic", "TR conventional"]]
                )
        }
