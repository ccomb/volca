{-# LANGUAGE OverloadedStrings #-}

{- | A chain is computed through the cut-offs its publisher made, and says so,
and refused when it reaches an input only a database not loaded would supply.

The fixture is the one 'CutoffsSpec' works out by hand: R takes 2 kg of P and
0.5 kg of M, P takes 3 kg of M, and M is named by an activity no database holds,
which in a database taking from no other is a dataset its release did not ship:
solving R meets 6.5 kg of M asked by two processes, and is served. P also emits
1 kg of carbon dioxide per kilogram, which the method weighs at 1. Z needs
nothing, D asks 0.5 kg of N from that same absent activity, and X asks 1 kg of
K, which no database makes under that name: a calculation that sums X's chain
is refused.
-}
module ComputeWithCutoffsSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Data.Aeson (Object, Value (..), object, (.=))
import Data.Aeson.Key (Key, fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Test.Hspec

import API.MCP (callTool, noRequestId)
import API.MCP.Enrich (cutoffNotice)
import API.Routes (
    getActivityAggregate,
    getActivityInventory,
    getActivityLCIA,
    getActivityLCIABatch,
    getActivitySupplyChain,
    getContributingActivities,
    getContributingFlows,
    getScoreContributingActivities,
    getScoreContributingFlows,
    postActivitySensitivity,
 )
import API.Types hiding (bioDirection)
import App.Env (AppM)
import Config (defaultConfig)
import CrossDBRegionalLCIAFixture (testFlow)
import Database (buildDatabaseWithMatrices)
import Database.CrossLinking (emptyAliasMap)
import Database.Cutoffs (Cutoffs (..))
import Database.Loader (relinkSimpleDatabase)
import qualified Database.Manager as DM
import DependencyFlowClosureSpec (install)
import DependencyLicenceSpec (climate, collection, configFor, own, runIn)
import FlowContributionSpec (payloadOf)
import Method.Types (Method (..), MethodCollection (..), ScoringSet (..), ScoringSetOrigin (..), noFlowUnits, noPackageFlows)
import SynonymDB (emptySynonymDB)
import TestHelpers (kgUnit, linkDatabases, mkActivity, mkTechFlow, reference, techInput, units)
import Types
import UnitConversion (defaultUnitConfig)
import Usage (anonymous)

u :: String -> UUID
u suffix = read ("00000000-0000-0000-0000-0000000002" <> suffix)

rFlow, pFlow, mFlow, nFlow, zFlow, dFlow, kFlow, xFlow :: UUID
rFlow = u "01"
pFlow = u "02"
mFlow = u "03"
nFlow = u "04"
zFlow = u "05"
dFlow = u "06"
kFlow = u "07"
xFlow = u "08"

actR, actP, actZ, actD, actS, actX, absentAct :: UUID
actR = u "a1"
actP = u "a2"
actZ = u "a3"
actD = u "a4"
actS = u "a5"
actX = u "a6"
absentAct = u "ff" -- named by a source identity, held by no database

-- | The flow the method weighs at 1, in the unit these fixtures use.
co2 :: BiosphereFlow
co2 = testFlow{bfUnitId = kgUnit}

emits :: Double -> Exchange
emits amount =
    BiosphereExchange
        { bioFlowId = bfId co2
        , bioAmount = amount
        , bioUnitId = kgUnit
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }

linkedTo :: UUID -> UUID -> Double -> Exchange
linkedTo act fid amount = (techInput fid amount){techActivityLinkId = Just act, techSupplierClaim = ClaimById act}

simple :: [((UUID, UUID), Activity)] -> SimpleDatabase
simple acts =
    SimpleDatabase
        { sdbActivities = M.fromList acts
        , sdbTechFlows =
            M.fromList
                [ (f, mkTechFlow f n)
                | (f, n) <- [(rFlow, "R"), (pFlow, "P"), (mFlow, "M"), (nFlow, "N"), (zFlow, "Z"), (dFlow, "D"), (kFlow, "K"), (xFlow, "X")]
                ]
        , sdbBioFlows = M.singleton (bfId co2) co2
        , sdbWasteFlows = M.empty
        , sdbUnits = units
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

{- | The database as the loader leaves it: its linking statistics name what
stayed unresolved, which is what the refusal used to read.
-}
build :: SimpleDatabase -> IO Database
build sdb = do
    db <- buildDatabaseWithMatrices (BuildInputs defaultUnitConfig M.empty ReadDeclared []) sdb >>= either (fail . show) pure
    pure db{dbLinkingStats = relinkSimpleDatabase [] emptySynonymDB defaultUnitConfig M.empty GeoGlobal emptyAliasMap sdb}

mainSdb :: SimpleDatabase
mainSdb =
    simple
        [ ((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo actP pFlow 2, linkedTo absentAct mFlow 0.5])
        , ((actP, pFlow), mkActivity "P" [reference pFlow, linkedTo absentAct mFlow 3, emits 1])
        , ((actZ, zFlow), mkActivity "Z" [reference zFlow])
        , ((actD, dFlow), mkActivity "D" [reference dFlow, linkedTo absentAct nFlow 0.5])
        , ((actX, xFlow), mkActivity "X" [reference xFlow, techInput kFlow 1, emits 1])
        ]

-- | A single score on the one method, so the score breakdowns have a score to break down.
single :: ScoringSet
single =
    ScoringSet
        { ssName = "Single"
        , ssUnit = "Pts"
        , ssVariables = M.fromList [("cc", methodName climate)]
        , ssComputed = M.empty
        , ssLabels = M.empty
        , ssNormalization = M.empty
        , ssWeighting = M.empty
        , ssScores = M.fromList [("total", "cc")]
        , ssDisplayMultiplier = Nothing
        , ssUnits = M.empty
        , ssOrigin = DeclaredInConfig
        }

-- | The databases given loaded under their licences, with the one-method collection.
managerOf :: [(Text, Licence, Database)] -> IO DM.DatabaseManager
managerOf dbs = do
    manager <- DM.initDatabaseManager defaultConfig DM.NoCache
    mapM_ (\(name, licence, _) -> DM.addDatabase manager (configFor name licence)) dbs
    mapM_ (\(name, _, db) -> install manager name db) dbs
    atomically $ modifyTVar' (DM.dmLoadedMethods manager) (M.insert collection (MethodCollection [climate] [single] [] noFlowUnits noPackageFlows))
    pure manager

mainManager :: IO (DM.DatabaseManager, Database)
mainManager = do
    db <- build mainSdb
    manager <- managerOf [("main", LicenceUnstated, db)]
    pure (manager, db)

pidOf :: Database -> (UUID, UUID) -> IO Text
pidOf db key = maybe (fail "fixture process not interned") (pure . processIdToText db) (M.lookup key (dbProcessIdLookup db))

methodText :: Text
methodText = UUID.toText (methodId climate)

coll :: DM.CollectionName
coll = DM.CollectionName collection

ok :: DM.DatabaseManager -> AppM a -> IO a
ok manager handler = runIn manager handler >>= either (\code -> fail ("HTTP " <> show code)) pure

noNameMatch, dangling :: NE.NonEmpty BlockerReason
noNameMatch = NE.singleton (BlockerReason "no_name_match" Nothing)
dangling = NE.singleton (BlockerReason "dangling_source_identity" Nothing)

cutoff :: Text -> Text -> Double -> Int -> NE.NonEmpty BlockerReason -> CutoffInput
cutoff db product amount consumers reasons =
    CutoffInput
        { ciDatabase = db
        , ciProduct = product
        , ciSupplier = Nothing
        , ciLocation = "FR"
        , ciUnit = "kg"
        , ciAmount = amount
        , ciConsumers = consumers
        , ciReasons = reasons
        , -- These databases declare no dependency: an identity nobody ships is a cut-off of their own.
          ciRefusing = reasons /= dangling
        }

-- | What solving R meets: 0.5 kg of M for R itself and 2 × 3 for P.
metByR :: [CutoffInput]
metByR = [cutoff "main" "M" 6.5 2 dangling]

{- | Amounts rounded to a billionth, so a sum the solver carries to the last bit
compares with the one worked out by hand.
-}
rounded :: [CutoffInput] -> [CutoffInput]
rounded = map (\c -> c{ciAmount = billionth (ciAmount c)})

billionth :: Double -> Double
billionth x = fromIntegral (round (x * 1e9) :: Integer) / 1e9

-- | Every REST surface that solves, asked about one process, read down to its list.
surfaces :: DM.DatabaseManager -> Text -> [(String, IO [CutoffInput])]
surfaces manager pid =
    map
        (fmap (fmap rounded))
        [ ("inventory", ieCutoffInputs <$> ok manager (getActivityInventory "main" pid Nothing Nothing))
        , ("single-method score", lrCutoffInputs <$> ok manager (getActivityLCIA "main" pid coll methodText Nothing))
        , ("score panel", lbrCutoffInputs <$> ok manager (getActivityLCIABatch "main" pid coll Nothing Nothing Nothing))
        , ("sensitivity baseline", srCutoffInputs <$> ok manager (postActivitySensitivity "main" pid coll methodText (SensitivityRequest [])))
        , ("contributing flows", cfrCutoffInputs <$> ok manager (getContributingFlows "main" pid coll methodText Nothing Nothing Nothing Nothing))
        , ("contributing activities", carCutoffInputs <$> ok manager (getContributingActivities "main" pid coll methodText Nothing Nothing Nothing))
        , ("flows of a single score", cfrCutoffInputs <$> ok manager (getScoreContributingFlows "main" pid coll "Single" "total" Nothing Nothing))
        , ("activities of a single score", carCutoffInputs <$> ok manager (getScoreContributingActivities "main" pid coll "Single" "total" Nothing Nothing))
        , ("supply chain", scrCutoffInputs <$> ok manager (supplyChainOf pid))
        , ("supply-chain aggregate", aggCutoffInputs <$> aggregateIn manager pid "supply_chain")
        , ("biosphere aggregate", aggCutoffInputs <$> aggregateIn manager pid "biosphere")
        , ("consumption aggregate", aggCutoffInputs <$> aggregateIn manager pid "consumption")
        ]

-- | Every REST surface that sums a chain, asked about one process: the HTTP status of a refusal, or nothing when served.
summing :: DM.DatabaseManager -> Text -> [(String, IO (Maybe Int))]
summing manager pid =
    [ ("inventory", refusal (getActivityInventory "main" pid Nothing Nothing))
    , ("single-method score", refusal (getActivityLCIA "main" pid coll methodText Nothing))
    , ("score panel", refusal (getActivityLCIABatch "main" pid coll Nothing Nothing Nothing))
    , ("sensitivity baseline", refusal (postActivitySensitivity "main" pid coll methodText (SensitivityRequest [])))
    , ("contributing flows", refusal (getContributingFlows "main" pid coll methodText Nothing Nothing Nothing Nothing))
    , ("contributing activities", refusal (getContributingActivities "main" pid coll methodText Nothing Nothing Nothing))
    , ("flows of a single score", refusal (getScoreContributingFlows "main" pid coll "Single" "total" Nothing Nothing))
    , ("activities of a single score", refusal (getScoreContributingActivities "main" pid coll "Single" "total" Nothing Nothing))
    , ("supply-chain aggregate", refusal (aggregateOf pid "supply_chain"))
    , ("biosphere aggregate", refusal (aggregateOf pid "biosphere"))
    , ("consumption aggregate", refusal (aggregateOf pid "consumption"))
    ]
  where
    refusal :: AppM a -> IO (Maybe Int)
    refusal handler = either Just (const Nothing) <$> runIn manager handler

supplyChainOf :: Text -> AppM SupplyChainResponse
supplyChainOf pid = getActivitySupplyChain "main" pid Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing [] [] [] Nothing Nothing Nothing

aggregateOf :: Text -> Text -> AppM Aggregation
aggregateOf pid scope = getActivityAggregate "main" pid (Just scope) Nothing Nothing Nothing Nothing Nothing Nothing [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing

aggregateIn :: DM.DatabaseManager -> Text -> Text -> IO Aggregation
aggregateIn manager pid scope = ok manager (aggregateOf pid scope)

-- | The status the manager lists a database under.
statusOf :: DM.DatabaseManager -> Text -> IO (Maybe DM.DatabaseLoadStatus)
statusOf manager name = lookup name . map (\s -> (DM.dsName s, DM.dsStatus s)) <$> DM.listDatabases manager

-- | An MCP tool's whole reply, as text, for an error a payload reader would not take.
mcpReply :: DM.DatabaseManager -> Text -> [(Key, Value)] -> IO Text
mcpReply manager tool args =
    T.pack . show
        <$> callTool anonymous manager [] Nothing Nothing noRequestId tool (KM.fromList ([("database", String "main"), ("collection", String collection), ("method_id", String methodText)] ++ args))

{- | R buys its 0.5 kg of M from S in a dependency keeping its detail; S, run at
0.5, takes 1 kg of K nobody makes.
-}
withheldDependency :: IO DM.DatabaseManager
withheldDependency = dependencyUnder (own [SeeDetailedScores])

-- | The same two databases, the dependency under the licence given.
dependencyUnder :: Licence -> IO DM.DatabaseManager
dependencyUnder licence = do
    (supplier, rootDb) <- linkedPair (linkedTo absentAct kFlow 1)
    managerOf [("dep", licence, supplier), ("main", LicenceUnstated, rootDb)]

{- | R buying its 0.5 kg of M from S in a dependency, S taking 1 kg of K the way
given, and R's database linked to S's.
-}
linkedPair :: Exchange -> IO (Database, Database)
linkedPair sInput = do
    supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow, sInput])])
    consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
    let linked = linkDatabases consumer supplier "dep" 0.5
    pure (supplier, linked{dbCrossDBLinks = map (\l -> l{cdlConsumerFlowId = mFlow}) (dbCrossDBLinks linked), dbDependsOn = ["dep"]})

rootOf :: DM.DatabaseManager -> IO Database
rootOf manager = DM.getDatabase manager "main" >>= maybe (fail "main not loaded") (pure . DM.ldDatabase)

{- | The product, consumer count and amount (to a millionth) of each entry of an
MCP list of cut-off inputs.
-}
inputsOf :: Value -> Maybe [(Value, Value, Integer)]
inputsOf v = do
    Array xs <- Just v
    traverse entry (toList xs)
  where
    entry :: Value -> Maybe (Value, Value, Integer)
    entry e = do
        Object o <- Just e
        product <- KM.lookup "product" o
        consumers <- KM.lookup "consumers" o
        Number amount <- KM.lookup "amount" o
        pure (product, consumers, round (realToFrac amount * 1e6 :: Double))

-- | What 'inputsOf' reads for the inputs solving R meets.
metByRInputs :: Maybe [(Value, Value, Integer)]
metByRInputs = Just [(String "M", Number 2, 6500000)]

-- | Call an MCP tool on the main database, and read its payload.
mcp :: DM.DatabaseManager -> Text -> [(Key, Value)] -> IO Object
mcp manager tool args = do
    reply <-
        callTool anonymous manager [] Nothing Nothing noRequestId tool $
            KM.fromList ([("database", String "main"), ("collection", String collection), ("method_id", String methodText)] ++ args)
    maybe (fail ("unexpected " <> T.unpack tool <> " reply: " <> show reply)) pure (payloadOf reply)

spec :: Spec
spec = describe "computing a database whose inputs stay unsupplied" $ do
    it "starts from a database the old refusal would have turned away" $ do
        (_, db) <- mainManager
        unresolvedCount (dbLinkingStats db) `shouldSatisfy` (> 0)

    describe "a chain meeting unsupplied inputs" $ do
        (manager, db) <- runIO mainManager
        pid <- runIO (pidOf db (actR, rFlow))
        mapM_ (\(name, run) -> it ("answers the " <> name <> " and names what it counted as zero") (run `shouldReturn` metByR)) (surfaces manager pid)

        it "gives each method of the panel the panel's list" $ do
            panel <- ok manager (getActivityLCIABatch "main" pid coll Nothing Nothing Nothing)
            map (rounded . lrCutoffInputs) (lbrResults panel) `shouldBe` [metByR]

        -- x_R = 1 and x_P = 2, R taking 2 kg of P; P emits 1 kg per kilogram, so 2 kg in
        -- all. The 6.5 kg of M nobody makes bring nothing, and the method weighs the
        -- carbon dioxide at 1: a score of 2.
        it "solves the chain with the unsupplied input at zero" $ do
            inventory <- ok manager (getActivityInventory "main" pid Nothing Nothing)
            [(bfId (ifdFlow f), billionth (ifdQuantity f)) | f <- ieFlows inventory] `shouldBe` [(bfId co2, 2)]
            billionth . lrScore <$> ok manager (getActivityLCIA "main" pid coll methodText Nothing) `shouldReturn` 2

        it "keeps the flows a name and a limit ask for, and counts the whole inventory" $ do
            let kept flow limit = do
                    inventory <- ok manager (getActivityInventory "main" pid flow limit)
                    let metadata = ieMetadata inventory
                    pure (map (bfId . ifdFlow) (ieFlows inventory), imMatchedFlows metadata, imTotalFlows metadata)
            kept (Just "carbon dioxide") Nothing `shouldReturn` ([bfId co2], 1, 1)
            kept (Just "methane") Nothing `shouldReturn` ([], 0, 1)
            kept (Just "carbon dioxide") (Just 0) `shouldReturn` ([], 1, 1)

        it "refuses a negative limit" $
            either Just (const Nothing) <$> runIn manager (getActivityInventory "main" pid Nothing (Just (-1))) `shouldReturn` Just 400

        it "gives nothing for the direct aggregate, which solves nothing" $
            (aggCutoffInputs <$> aggregateIn manager pid "direct") `shouldReturn` []

    describe "a chain reaching an input only a database not loaded would supply" $ do
        (manager, db) <- runIO mainManager
        pid <- runIO (pidOf db (actX, xFlow))
        mapM_ (\(name, run) -> it ("refuses the " <> name) (run `shouldReturn` Just 422)) (summing manager pid)

        it "serves the supply chain, naming the input as refusing" $
            (rounded . scrCutoffInputs <$> ok manager (supplyChainOf pid)) `shouldReturn` [cutoff "main" "K" 1 1 noNameMatch]

        it "serves the direct aggregate, which sums no chain" $
            isRight <$> runIn manager (aggregateOf pid "direct") `shouldReturn` True

        it "says why through MCP, naming the input" $ do
            reply <- mcpReply manager "get_impacts" [("process_id", String pid)]
            reply `shouldSatisfy` T.isInfixOf "Refused: the chain of X reaches 1 input that a database would supply once loaded and linked (K); its upstream names them."

        it "refuses the flows a method leaves out of it, rather than listing none" $ do
            reply <- mcpReply manager "get_flow_mapping" [("process_id", String pid), ("verbose", Bool True)]
            reply `shouldSatisfy` T.isInfixOf "Refused: the chain of X reaches 1 input that a database would supply once loaded and linked (K); its upstream names them."
            reply `shouldSatisfy` not . T.isInfixOf "unmatched_db_flows"

        it "refuses that row of a batch and scores the others" $ do
            pidZ <- pidOf db (actZ, zFlow)
            payload <- mcp manager "score_activities" [("process_ids", Array (V.fromList [String pid, String pidZ]))]
            (case KM.lookup "rows" payload of Just (Array rows) -> Just (length rows); _ -> Nothing) `shouldBe` Just 1
            KM.lookup "refused" payload
                `shouldBe` Just (Array (V.singleton (object ["process_id" .= pid, "parameter_set" .= Null, "count" .= (1 :: Int)])))
            KM.member "refused_notice" payload `shouldBe` True

        it "lists the database as partially linked" $
            statusOf manager "main" `shouldReturn` Just DM.PartiallyLinked

    it "lists a database whose cut-offs are all its publisher's as loaded" $ do
        db <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo absentAct mFlow 0.5])])
        manager <- managerOf [("main", LicenceUnstated, db)]
        statusOf manager "main" `shouldReturn` Just DM.Loaded

    it "refuses a chain whose dependency holds a refusing input, counting it without naming it when the licence keeps the detail" $ do
        (supplier, rootDb) <- linkedPair (techInput kFlow 1)
        manager <- managerOf [("dep", own [SeeDetailedScores], supplier), ("main", LicenceUnstated, rootDb)]
        pid <- pidOf rootDb (actR, rFlow)
        either Just (const Nothing) <$> runIn manager (getActivityLCIA "main" pid coll methodText Nothing) `shouldReturn` Just 422
        reply <- mcpReply manager "get_impacts" [("process_id", String pid)]
        reply `shouldSatisfy` T.isInfixOf "Refused: the chain of R reaches 1 input that a database would supply once loaded and linked; its upstream names them."

    it "refuses a chain linked to a dependency not loaded, until the dependency loads" $ do
        (supplier, rootDb) <- linkedPair (linkedTo absentAct kFlow 1)
        manager <- managerOf [("main", LicenceUnstated, rootDb)]
        pid <- pidOf rootDb (actR, rFlow)
        either Just (const Nothing) <$> runIn manager (getActivityLCIA "main" pid coll methodText Nothing) `shouldReturn` Just 422
        (map ciReasons . scrCutoffInputs <$> ok manager (supplyChainOf pid))
            `shouldReturn` [NE.singleton (BlockerReason "dependency_not_loaded" (Just "dep"))]
        statusOf manager "main" `shouldReturn` Just DM.PartiallyLinked
        -- Loading the dependency clears what was built against its absence, as a load publishes it.
        DM.addDatabase manager (configFor "dep" LicenceUnstated)
        install manager "dep" supplier
        DM.clearMethodMappingCacheForDb manager "dep"
        isRight <$> runIn manager (getActivityLCIA "main" pid coll methodText Nothing) `shouldReturn` True
        statusOf manager "main" `shouldReturn` Just DM.Loaded

    describe "a sibling whose chain meets none" $ do
        (manager, db) <- runIO mainManager
        pid <- runIO (pidOf db (actZ, zFlow))
        mapM_ (\(name, run) -> it ("answers the " <> name <> " with an empty list") (run `shouldReturn` [])) (surfaces manager pid)

    it "lists an input named by an activity no database holds" $ do
        (manager, db) <- mainManager
        pid <- pidOf db (actD, dFlow)
        ieCutoffInputs <$> ok manager (getActivityInventory "main" pid Nothing Nothing)
            `shouldReturn` [cutoff "main" "N" 0.5 1 dangling]

    it "counts, without naming it, the unsupplied input inside a dependency whose licence keeps its detail" $ do
        manager <- withheldDependency
        rootDb <- rootOf manager
        pid <- pidOf rootDb (actR, rFlow)
        result <- ok manager (getActivityLCIA "main" pid coll methodText Nothing)
        (lrCutoffInputs result, lrWithheldCutoffs result) `shouldBe` ([], [WithheldCutoffs "dep" 1 0])

    it "names in neither sensitivity the cut-offs of a dependency refusing detailed scores but not its inventory" $ do
        manager <- withheldDependency
        rootDb <- rootOf manager
        pid <- pidOf rootDb (actR, rFlow)
        rest <- ok manager (postActivitySensitivity "main" pid coll methodText (SensitivityRequest []))
        (srCutoffInputs rest, srWithheldCutoffs rest) `shouldBe` ([], [WithheldCutoffs "dep" 1 0])
        payload <- mcp manager "compute_sensitivity" [("process_id", String pid), ("perturbations", Array V.empty)]
        let namedIn = [d | Just (Array xs) <- [KM.lookup "cutoff_inputs" payload], Object o <- toList xs, Just d <- [KM.lookup "database" o]]
        namedIn `shouldBe` []

    describe "the supply chain and its consumption aggregate, solved into a dependency" $ do
        let reached licence = do
                manager <- dependencyUnder licence
                pid <- rootOf manager >>= \rootDb -> pidOf rootDb (actR, rFlow)
                chain <- ok manager (getActivitySupplyChain "main" pid Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing [] [] [] Nothing Nothing Nothing)
                consumption <- aggregateIn manager pid "consumption"
                pure
                    ( (rounded (scrCutoffInputs chain), scrWithheldCutoffs chain)
                    , (rounded (aggCutoffInputs consumption), aggWithheldCutoffs consumption)
                    )
        let named = [cutoff "dep" "K" 0.5 1 dangling]
            counted = [WithheldCutoffs "dep" 1 0]
        it "names the input the dependency leaves unsupplied" $
            reached LicenceUnstated `shouldReturn` ((named, []), (named, []))
        it "names it still when the dependency keeps only its detailed scores" $
            reached (own [SeeDetailedScores]) `shouldReturn` ((named, []), (named, []))
        it "counts it without naming it when the dependency keeps its inventory" $
            reached (own [ReadInventory]) `shouldReturn` (([], counted), ([], counted))

    it "counts, without naming them, the root's own when its licence refuses to show its inventory" $ do
        db <- build mainSdb
        manager <- managerOf [("main", own [ReadInventory], db)]
        pid <- pidOf db (actR, rFlow)
        panel <- ok manager (getActivityLCIABatch "main" pid coll Nothing Nothing Nothing)
        (lbrCutoffInputs panel, lbrWithheldCutoffs panel) `shouldBe` ([], [WithheldCutoffs "main" 1 0])
        map (\r -> (lrCutoffInputs r, lrWithheldCutoffs r)) (lbrResults panel) `shouldBe` [([], [WithheldCutoffs "main" 1 0])]

    it "says in the MCP notice how many a dependency keeping its detail holds, naming none" $ do
        manager <- withheldDependency
        rootDb <- rootOf manager
        pid <- pidOf rootDb (actR, rFlow)
        payload <- mcp manager "get_impacts" [("process_id", String pid)]
        KM.lookup "cutoff_notice" payload
            `shouldBe` Just (String "This result counts 1 input no loaded database supplies as zero: 1 inside dep, whose licence keeps the detail to itself.")
        KM.lookup "cutoff_inputs" payload `shouldBe` Just (Array V.empty)
        KM.lookup "withheld_cutoffs" payload `shouldBe` Just (Array (V.singleton (object ["database" .= ("dep" :: Text), "count" .= (1 :: Int), "refusing" .= (0 :: Int)])))

    it "names five inputs in the notice and puts one \"and\" before the last count" $ do
        let shown = [cutoff "main" name 1 1 noNameMatch | name <- ["A", "B", "C", "D", "E", "F", "G"]]
        cutoffNotice Cutoffs{cutoffShown = shown, cutoffWithheld = [WithheldCutoffs "dep" 1 0], cutoffUnallocated = []}
            `shouldBe` Just "This result counts 8 inputs no loaded database supplies as zero: A (1.000 kg), B (1.000 kg), C (1.000 kg), D (1.000 kg), E (1.000 kg), 2 more, and 1 inside dep, whose licence keeps the detail to itself; each listed input says why no database supplies it, and the gap report has them all."

    describe "what each score rests on, said once per answer" $ do
        manager <- runIO withheldDependency
        pid <- runIO (rootOf manager >>= \rootDb -> pidOf rootDb (actR, rFlow))
        let namesOf = fmap (map bdName . sbDatabases)
            keyedBasis = KM.member "basis"

        it "names the database asked and the dependency its chain reached, above a panel's methods and not in them" $ do
            panel <- ok manager (getActivityLCIABatch "main" pid coll Nothing Nothing Nothing)
            namesOf (lbrBasis panel) `shouldBe` Just ["main", "dep"]
            map (isJust . lrBasis) (lbrResults panel) `shouldBe` [False]

        it "gives it with the score of one method" $
            (namesOf . lrBasis <$> ok manager (getActivityLCIA "main" pid coll methodText Nothing)) `shouldReturn` Just ["main", "dep"]

        it "gives it to get_impacts, score_activity and score_activities, at the top only" $ do
            impacts <- mcp manager "get_impacts" [("process_id", String pid)]
            panel <- mcp manager "score_activity" [("process_id", String pid)]
            batch <- mcp manager "score_activities" [("process_ids", Array (V.singleton (String pid)))]
            map keyedBasis [impacts, panel, batch] `shouldBe` [True, True, True]
            let perMethod = do
                    Array results <- KM.lookup "results" panel
                    pure [keyedBasis o | Object o <- toList results]
            perMethod `shouldBe` Just [False]

        it "gives it with the flows and activities a score breaks down into, and the baseline of a sweep" $ do
            flows <- ok manager (getContributingFlows "main" pid coll methodText Nothing Nothing Nothing Nothing)
            activities <- ok manager (getContributingActivities "main" pid coll methodText Nothing Nothing Nothing)
            scoreFlows <- ok manager (getScoreContributingFlows "main" pid coll "Single" "total" Nothing Nothing)
            scoreActivities <- ok manager (getScoreContributingActivities "main" pid coll "Single" "total" Nothing Nothing)
            sweep <- ok manager (postActivitySensitivity "main" pid coll methodText (SensitivityRequest []))
            map (map bdName . sbDatabases) [cfrBasis flows, carBasis activities, cfrBasis scoreFlows, carBasis scoreActivities]
                `shouldBe` replicate 4 ["main", "dep"]
            namesOf (lrBasis (srBaseline sweep)) `shouldBe` Just ["main", "dep"]

        it "gives it to the MCP contribution tools and to a sweep" $ do
            let score = [("scoring_set", String "Single"), ("score", String "total")]
            payloads <-
                sequence
                    [ mcp manager "get_contributing_flows" [("process_id", String pid)]
                    , mcp manager "get_contributing_activities" [("process_id", String pid)]
                    , mcp manager "get_score_contributing_flows" (("process_id", String pid) : score)
                    , mcp manager "get_score_contributing_activities" (("process_id", String pid) : score)
                    , mcp manager "compute_sensitivity" [("process_id", String pid), ("perturbations", Array V.empty)]
                    ]
            map keyedBasis payloads `shouldBe` replicate 5 True

    describe "the MCP tools" $ do
        (manager, db) <- runIO mainManager
        pidR <- runIO (pidOf db (actR, rFlow))
        pidZ <- runIO (pidOf db (actZ, zFlow))

        it "open get_inventory with a notice naming the input and its amount" $ do
            payload <- mcp manager "get_inventory" [("process_id", String pidR)]
            KM.lookup "cutoff_notice" payload
                `shouldBe` Just (String "This result counts 1 input no loaded database supplies as zero: M (6.500 kg); each listed input says why no database supplies it, and the gap report has them all.")

        it "give the flows a method leaves out with the notice of what the chain counts as zero" $ do
            let mapping pid = mcp manager "get_flow_mapping" [("process_id", String pid), ("verbose", Bool True)]
            payloads <- mapM mapping [pidR, pidZ]
            map (KM.member "unmatched_db_flows") payloads `shouldBe` [True, True]
            map (KM.member "cutoff_notice") payloads `shouldBe` [True, False]

        it "say nothing when the chain meets none" $ do
            payload <- mcp manager "get_inventory" [("process_id", String pidZ)]
            KM.member "cutoff_notice" payload `shouldBe` False

        it "count each row's cut-offs in a score_activities column" $ do
            payload <- mcp manager "score_activities" [("process_ids", Array (V.fromList [String pidR, String pidZ]))]
            let column = do
                    Array columns <- KM.lookup "columns" payload
                    lookup (String "cutoffs") (zip (toList columns) [0 :: Int ..])
                cells = do
                    i <- column
                    Array rows <- KM.lookup "rows" payload
                    traverse (cellAt i) (toList rows)
            cells `shouldBe` Just [Number 1, Number 0]
            KM.member "cutoff_notice" payload `shouldBe` True
            let perRow = do
                    Object byPid <- KM.lookup "cutoff_inputs_by_process_id" payload
                    pure (KM.toList byPid)
            fmap (map (fmap inputsOf)) perRow `shouldBe` Just [(fromText pidR, metByRInputs)]

        it "give score_activity its list once, not once per method" $ do
            payload <- mcp manager "score_activity" [("process_id", String pidR)]
            KM.member "cutoff_notice" payload `shouldBe` True
            (inputsOf =<< KM.lookup "cutoffInputs" payload) `shouldBe` metByRInputs
            let perMethod = do
                    Array results <- KM.lookup "results" payload
                    pure [KM.member "cutoffInputs" o | Object o <- toList results]
            perMethod `shouldBe` Just [False]

        it "open score_activity with every score, its name and its unit" $ do
            payload <- mcp manager "score_activity" [("process_id", String pidR), ("verbose", Bool True)]
            let entries key = do
                    Object scores <- KM.lookup "allScores" payload
                    Array rows <- KM.lookup key scores
                    pure (toList rows)
                of' field row = do
                    Object o <- Just row
                    KM.lookup field o
            (map (of' "name") <$> entries "scoringSets") `shouldBe` Just [Just (String "total")]
            (map (of' "scoringSet") <$> entries "scoringSets") `shouldBe` Just [Just (String "Single")]
            (map (\row -> map (`of'` row) ["name", "score", "unit"]) <$> entries "impactCategories")
                `shouldBe` do
                    Array results <- KM.lookup "results" payload
                    pure [map (`of'` row) ["methodName", "score", "unit"] | row <- toList results]
            listToMaybe (sort (KM.keys payload)) `shouldBe` Just "allScores"

        it "give each side of compare_impacts its own list" $ do
            reply <-
                callTool anonymous manager [] Nothing Nothing noRequestId "compare_impacts" $
                    KM.fromList
                        [ ("database_a", String "main")
                        , ("process_id_a", String pidR)
                        , ("method_id_a", String methodText)
                        , ("collection_a", String collection)
                        , ("database_b", String "main")
                        , ("process_id_b", String pidZ)
                        , ("method_id_b", String methodText)
                        , ("collection_b", String collection)
                        ]
            compared <- maybe (fail ("unexpected compare_impacts reply: " <> show reply)) pure (payloadOf reply)
            let side key = do
                    Object o <- KM.lookup key compared
                    pure o
            (inputsOf =<< KM.lookup "cutoff_inputs" =<< side "a") `shouldBe` metByRInputs
            (KM.member "cutoff_notice" <$> side "b") `shouldBe` Just False
  where
    cellAt :: Int -> Value -> Maybe Value
    cellAt i row = do
        Array cs <- Just row
        cs V.!? i
