{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | Why two scores differ, as the route says it: what each place of a
process, line or link, adds to its score.

The later release of the bakery buys half a unit of the grid's French
electricity that no line of its bread states.
-}
module ScoreDifferenceRouteSpec (spec) where

import API.MCP (callTool, noRequestId)
import API.Routes (DifferenceAsk (..), LinePlace (..), OpenAsk (..), PanelAsk (..), ScoreLines (..), SupplierAnswer (..), SupplierFrame (..), activityLCIABatchH, emissionsOnLines, linePlaces, lineWeights, loadCollection, requireDatabaseByName, scoreDifferenceH, solutionWithDeps, supplierAnswers)
import API.Types (LCIABatchResult (..), LCIAResult (..))
import API.Types.Comparison (Quantity (..))
import API.Types.ScoreDifference (DifferenceEnd (..), DifferencePart (..), OpenedProcess (..), PartAmounts (..), PartContributions (..), PartKind (..), PartLine (..), PartOpening (..), ScoreDifference (..))
import App.Env (AppEnv (..), AppM, runApp)
import Config (MethodConfig (..), MethodOrigin (..))
import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Object, Value (..), encode, toJSON)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Foldable (toList)
import Data.List (find, isInfixOf)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Database.Manager (CollectionName (..), DatabaseManager (..), getMergedUnitConfig)
import FlowContributionSpec (payloadOf)
import Matrix (referenceSign)
import Method.Mapping (LongTermMode (..))
import qualified ReducedModel as RM
import ScoreDifferenceFixture (aBin, aBread, aBreadM, aBreadT, aBreadU, aDE, aFR, aFlour, aLoaf, aMixFR, aSandwich, aToast, differenceManager, licencedDifferenceManager, pBread, pBreadM, pBreadT, pBreadU, pElectricity, pFlour, pLoaf, pMix, pSandwich, pToast, pWaste)
import Servant (ServerError (..), runHandler)
import Service.Compare (Sides (..))
import Test.Hspec
import TestHelpers (withinTolerance)
import Types
import Usage (anonymous)

spec :: Spec
spec = placesSpec >> scoreDifferenceSpec

placesSpec :: Spec
placesSpec = describe "the places of a process score" $ do
    it "places a link that answers no line as its supplier, the places adding up to the score" $ do
        manager <- differenceManager
        places <- answer manager (placesOf "bakery2" (aBread, pBread))
        let grid = RM.Elsewhere "grid" (aFR, pElectricity) "kg"
        -- Line 2 is the real link to the same supplier: the two stay apart.
        M.keys places `shouldBe` [AtLine 1, AtLine 2, AtLine 3, AtLine 4, LinkOnly grid]
        map (withinTolerance 1e-9 0.5) (concat (M.lookup (LinkOnly grid) places)) `shouldBe` [True]
        let total = sum (concat (M.elems places))
        (total, withinTolerance 1e-9 7.9 total) `shouldBe` (total, True)

    it "keeps refusing the lines of a score that holds such a link" $ do
        manager <- differenceManager
        refused <- runHandler (runApp (envOf manager) (activityLCIABatchH "bakery2" (processIdText (aBread, pBread)) (CollectionName "co2") (PanelAsk Nothing IncludeLongTerm WithLines Nothing)))
        either (\e -> (errHTTPCode e, BSL.unpack (errBody e))) (const (200, "")) refused
            `shouldBe` (422, "A link to another database answers no line of the process.")

    it "refuses a column holding an emission that has no line, rather than dropping it" $ do
        manager <- differenceManager
        column <- answer manager $ do
            (db, _) <- requireDatabaseByName "bakery2"
            unitCfg <- liftIO (getMergedUnitConfig manager)
            process <- maybe (liftIO (fail "process not interned")) pure (findProcessId db aBread pBread)
            either (liftIO . fail . T.unpack) pure (RM.column unitCfg db process)
        let lineless = column{RM.columnBiosphere = [(row, e{RM.entryLine = Nothing}) | (row, e) <- RM.columnBiosphere column]}
            refusal = either Just (const Nothing) . emissionsOnLines
        (null (RM.columnBiosphere column), refusal column) `shouldBe` (False, Nothing)
        refusal lineless `shouldBe` Just "An emission of the process has no line."

    it "splits a supplier of another database onto its lines on the path of the root" $ do
        manager <- differenceManager
        -- The French electricity reads its located factor at the same row and column in either database; the German one does not.
        forM_ [aFR, aDE] $ \act -> do
            (sums, scores) <- answer manager $ do
                (bakery, bakerySolver) <- requireDatabaseByName "bakery"
                (grid, gridSolver) <- requireDatabaseByName "grid"
                (methods, _) <- loadCollection (CollectionName "model")
                bread <- interned bakery (aBread, pBread)
                opened <- interned grid (act, pElectricity)
                root <- solutionWithDeps "bakery" bakery bakerySolver bread
                let atRoot = SupplierFrame{sfName = "bakery", sfRootName = "bakery", sfDatabase = bakery, sfSolver = bakerySolver, sfCollection = CollectionName "model", sfMethods = methods, sfLongTerm = IncludeLongTerm, sfRoot = root}
                answered <- supplierAnswers atRoot [] [RM.Elsewhere "grid" (act, pElectricity) "kg"]
                places <- linePlaces <$> lineWeights atRoot{sfName = "grid", sfDatabase = grid, sfSolver = gridSolver} opened
                pure (foldr (zipWith (+)) (map (const 0) methods) (M.elems places), [map (* referenceSign grid opened) (saScores a) | (_, a) <- answered])
            -- « Climate change, located », then « Climate change ».
            scores `shouldSatisfy` ((== 1) . length)
            zipWith (\s e -> (e, withinTolerance (1e-9 * max 1 (abs e)) e s)) sums (concat scores) `shouldBe` map (,True) (concat scores)

scoreDifferenceSpec :: Spec
scoreDifferenceSpec = describe "why two scores differ" $ do
    it "splits the gap between two releases of a process so that the parts add up to it" $ do
        manager <- differenceManager
        answered <- differenceOf manager climate ("bakery", bread) ("bakery2", bread) Nothing
        scores <- mapM (\db -> batchScore manager db bread climate) ["bakery", "bakery2"]
        let batchGap = sum (zipWith (*) [-1, 1] scores)
        (sdGap answered, near 5.4 (sdGap answered), withinTolerance 1e-12 batchGap (sdGap answered)) `shouldBe` (sdGap answered, True, True)
        flour' <- partOn (flowNamed "flour") answered
        (dpKind flour', near 0.275 <$> dpAmountPart flour', near 0.125 <$> dpSupplierPart flour') `shouldBe` (Split, Just True, Just True)
        let links = [p | p <- sdParts answered, OnSupplier _ <- [dpLine p]]
        map (\p -> (dpKind p, near 0 (pcBase (dpContributions p)), near 0.5 (pcOther (dpContributions p)))) links `shouldBe` [(Added, True, True)]

    it "gives a zero supplier part for a supplier two processes share" $ do
        manager <- differenceManager
        -- The two breads of the later release buy the same flour, the second per tonne.
        answered <- differenceOf manager climate ("bakery2", bread) ("bakery2", (aBreadT, pBreadT)) Nothing
        flour' <- partOn (flowNamed "flour") answered
        (dpKind flour', dpSupplierPart flour', isJust (dpOpen flour')) `shouldBe` (Split, Just 0, False)

    it "negates the parts when the sides swap, rescaled" $ do
        manager <- differenceManager
        forward <- differenceOf manager climate ("bakery2", bread) ("bakery2", (aBreadT, pBreadT)) Nothing
        swapped <- differenceOf manager climate ("bakery2", (aBreadT, pBreadT)) ("bakery2", bread) Nothing
        (near 0.001 (sdScale forward), near 1000 (sdScale swapped)) `shouldBe` (True, True)
        -- A part per kilogram of the base is, per tonne of the swapped base, a thousand times the opposite.
        let deltas answered = M.fromList [(encode (dpLine p), delta p) | p <- sdParts answered]
            agree a b = abs (a * sdScale swapped + b) <= 1e-12 * max 1 (abs b)
        (M.size (deltas forward) > 1, M.keys (deltas forward)) `shouldBe` (True, M.keys (deltas swapped))
        M.elems (M.intersectionWith agree (deltas forward) (deltas swapped)) `shouldSatisfy` and

    it "refuses two processes with no common basis, before solving either" $ do
        manager <- differenceManager
        (code, body) <- refused manager (ask climate ("bakery2", bread) ("bakery2", (aBreadM, pBreadM)) Nothing)
        (code, body) `shouldBe` (422, "The two scores have no common basis: for bread in bakery2 and bread, m3 in bakery2, kg and m3 measure different things.")
        -- The flour of the later release is off the path of the first bakery's bread, which only a solve would tell.
        (offPath, offPathBody) <- refused manager (ask climate ("bakery", bread) ("bakery2", bread) (Just (("bakery2", flour), ("bakery2", (aBreadM, pBreadM)))))
        (offPath, offPathBody) `shouldBe` (422, "The two scores have no common basis: for flour in bakery2 and bread, m3 in bakery2, kg and m3 measure different things.")
        -- A refusal about one process names that one alone, whichever side it is on.
        (unregisteredCode, unregisteredBody) <- refused manager (ask climate ("bakery2", bread) ("bakery2", (aBreadU, pBreadU)) Nothing)
        (unregisteredCode, unregisteredBody) `shouldBe` (422, "The two scores have no common basis: for bread, unregistered in bakery2, a reference product in a unit its own database does not register.")

    it "gives no part between a process and itself" $ do
        manager <- differenceManager
        answered <- differenceOf manager climate ("bakery", bread) ("bakery", bread) Nothing
        (length (sdParts answered), sdGap answered, sdRest answered) `shouldBe` (0, 0, 0)

    it "opens supplier pairs down two levels, each level exact" $ do
        manager <- differenceManager
        let sandwiches = (("bakery", (aSandwich, pSandwich)), ("bakery2", (aSandwich, pSandwich)))
        top <- uncurry (differenceOf manager climate) sandwiches Nothing
        breads <- partOn (opensOn bread) top
        level1 <- openedBy manager climate sandwiches breads
        flours <- partOn (opensOn flour) level1
        level2 <- openedBy manager climate sandwiches flours
        [(near b (deScore (sdBase l)), near o (deScore (sdOther l))) | (l, (b, o)) <- zip [level1, level2] [(2.5, 7.9), (0.25, 0.3)]] `shouldBe` replicate 2 (True, True)

    it "leaves unsplit a line drawn on two suppliers" $ do
        manager <- differenceManager
        top <- differenceOf manager located ("bakery", bread) ("bakery2", bread) Nothing
        electricity <- partOn (flowNamed "electricity") top
        -- 1 kg of French electricity, then the same and 0.4 kg of German.
        let PartAmounts baseAmount otherAmount = dpAmounts electricity
        (dpKind electricity, isJust (dpOpen electricity), map (fmap qtyUnit) [baseAmount, otherAmount], zipWith (\q a -> near q . qtyAmount <$> a) [1, 1.4] [baseAmount, otherAmount])
            `shouldBe` (Unsplit, False, [Just "kg", Just "kg"], [Just True, Just True])

    it "opens a supplier pair in another database, under each method" $ do
        manager <- differenceManager
        -- The sandwich's electricity is French in the bakery, German in the later release, both from the grid.
        let sandwiches = (("bakery", (aSandwich, pSandwich)), ("bakery2", (aSandwich, pSandwich)))
        -- The located method weighs the German grid by its own factor, 5, against 3 elsewhere.
        forM_ [(located, (3, 50)), (climate, (1, 10))] $ \(category, (b, o)) -> do
            top <- uncurry (differenceOf manager category) sandwiches Nothing
            electricity <- partOn (flowNamed "electricity") top
            opened <- openedBy manager category sandwiches electricity
            (deDatabase (sdBase opened), deDatabase (sdOther opened), near b (deScore (sdBase opened)), near o (deScore (sdOther opened)))
                `shouldBe` ("grid", "grid", True, True)

    it "opens a second level inside another database" $ do
        manager <- differenceManager
        -- The toasts buy 2 kg of the French, then the German grid mix, each buying 1.1 kg of its plant's electricity.
        let toasts = (("bakery", (aToast, pToast)), ("bakery2", (aToast, pToast)))
        top <- uncurry (differenceOf manager located) toasts Nothing
        mixes <- partOn (opensOn (aMixFR, pMix)) top
        level1 <- openedBy manager located toasts mixes
        plants <- partOn (opensOn (aFR, pElectricity)) level1
        level2 <- openedBy manager located toasts plants
        -- Located, the French plant scores 3 and the German one 5 times 10: the mixes 1.1 times that, the toasts twice the mixes.
        [(deDatabase (sdOther l), near b (deScore (sdBase l)), near o (deScore (sdOther l))) | (l, (b, o)) <- zip [top, level1, level2] [(6.6, 110), (3.3, 55), (3, 50)]]
            `shouldBe` [("bakery2", True, True), ("grid", True, True), ("grid", True, True)]

    it "opens a treatment as a supplier" $ do
        manager <- differenceManager
        let loaves = (("bakery", (aLoaf, pLoaf)), ("bakery2", (aLoaf, pLoaf)))
        top <- uncurry (differenceOf manager climate) loaves Nothing
        bins <- partOn (opensOn (aBin, pWaste)) top
        opened <- openedBy manager climate loaves bins
        (near 2 (deScore (sdBase opened)), near 3 (deScore (sdOther opened))) `shouldBe` (True, True)

    it "refuses a pair to open named on one side only" $ do
        manager <- differenceManager
        refusal <- refused manager (scoreDifferenceH "bakery" (processIdText bread) (asking climate){daOpen = Sides (OpenAsk (Just "bakery") (Just (processIdText flour))) noOpening})
        refusal `shouldBe` (400, "Name the pair to open on both sides, or neither.")

    it "refuses a pair to open off the path of its root" $ do
        manager <- differenceManager
        -- The bakery's bread draws on the bakery and the grid, never on the later release.
        refusal <- refused manager (ask climate ("bakery", bread) ("bakery2", bread) (Just (("bakery2", flour), ("bakery2", flour))))
        refusal `shouldBe` (422, "bakery2 is not on the path of bread in bakery.")

    it "refuses a pair to open off the path of a side whose lines are withheld" $ do
        manager <- licencedDifferenceManager
        -- The first bakery's bread never draws on the later release, whose lines its licence withholds.
        refusal <- refused manager (ask climate ("bakery", bread) ("bakery", bread) (Just (("bakery2", flour), ("bakery2", flour))))
        refusal `shouldBe` (422, "bakery2 is not on the path of bread in bakery.")

    it "reads the category from the only collection that carries it, and refuses to guess between two" $ do
        manager <- differenceManager
        let unnamed category = scoreDifferenceH "bakery" (processIdText bread) (askingFor category){daCollection = Nothing}
        -- Only « model » holds the located category, written here in capitals; both « co2 » and « model » hold the other.
        alone <- answer manager (unnamed (T.toUpper (UUID.toText located)))
        named <- differenceOf manager located ("bakery", bread) ("bakery2", bread) Nothing
        (code, body) <- refused manager (unnamed (UUID.toText climate))
        (sdCollection alone, sdGap alone, code, "co2, model" `isInfixOf` body) `shouldBe` ("model", sdGap named, 409, True)

    it "refuses an unknown category, a malformed one and a scoring set" $ do
        manager <- differenceManager
        let asked collection category = refused manager (scoreDifferenceH "bakery" (processIdText bread) (askingFor category){daOtherDatabase = Nothing, daCollection = collection})
        unknown <- asked (Just "model") (UUID.toText (UUID.fromWords 9 9 9 9))
        malformed <- asked (Just "model") "climate"
        totals <- traverse (`asked` "Single") [Just "model", Nothing]
        (unknown, malformed, totals)
            `shouldBe` ( (404, "Impact category 00000009-0000-0009-0000-000900000009 not found in method collection 'model'. Loaded method collections: co2, model, plain-indicators")
                       , (400, "Invalid impact category UUID format")
                       , replicate 2 (400, "The difference is split for one impact category; a scoring set's total is not split.")
                       )

    it "withholds a side whose licence keeps its lines" $ do
        manager <- licencedDifferenceManager
        answered <- differenceOf manager climate ("bakery", bread) ("bakery2", bread) Nothing
        [dpDatabase p | p <- sdParts answered, dpKind p == Withheld] `shouldBe` [Just "bakery2"]

    it "answers the MCP tool as the route answers" $ do
        manager <- differenceManager
        -- The tool lists ten parts unless asked for another count, the route twenty.
        routed <- answer manager (scoreDifferenceH "bakery" (processIdText bread) (asking climate){daLimit = Just 10})
        served <- mcpAnswer manager (mcpArgs bread [])
        (KM.lookup "gap" <$> served, KM.lookup "parts" <$> served, KM.lookup "collection" <$> served) `shouldBe` (Right (KM.lookup "gap" (asObject routed)), Right (KM.lookup "parts" (asObject routed)), Right (Just "model"))

    it "opens the pair an MCP call names, as the route does" $ do
        manager <- differenceManager
        let sandwiches = (("bakery", (aSandwich, pSandwich)), ("bakery2", (aSandwich, pSandwich)))
        top <- uncurry (differenceOf manager climate) sandwiches Nothing
        breads <- partOn (opensOn bread) top
        opening <- maybe (fail "the part opens no pair") pure (dpOpen breads)
        routed <- openedBy manager climate sandwiches breads
        let side o = Object (KM.fromList [("database", String (oprDatabase o)), ("process_id", String (oprProcessId o))])
        served <- mcpAnswer manager (mcpArgs (aSandwich, pSandwich) [("open", Object (KM.fromList [("base", side (poBase opening)), ("other", side (poOther opening))]))])
        (KM.lookup "gap" <$> served, KM.lookup "base" <$> served) `shouldBe` (Right (KM.lookup "gap" (asObject routed)), Right (KM.lookup "base" (asObject routed)))

    it "opens the pair of an answer's open pasted back over MCP, its factor and all" $ do
        manager <- differenceManager
        let sandwiches = (("bakery", (aSandwich, pSandwich)), ("bakery2", (aSandwich, pSandwich)))
        top <- uncurry (differenceOf manager climate) sandwiches Nothing
        breads <- partOn (opensOn bread) top
        routed <- openedBy manager climate sandwiches breads
        pasted <- mcpAnswer manager (mcpArgs (aSandwich, pSandwich) [("open", toJSON (dpOpen breads))])
        let id' = String (processIdText bread)
            twice = Object (KM.fromList [("database", String "bakery"), ("process_id", id'), ("processId", id')])
        named <- mcpAnswer manager (mcpArgs (aSandwich, pSandwich) [("open", Object (KM.fromList [("base", twice), ("other", twice)]))])
        (KM.lookup "gap" <$> pasted, named)
            `shouldBe` (Right (KM.lookup "gap" (asObject routed)), Left "In 'open.base': name the process by process_id or processId, not both.")

    it "reads the category over MCP from the collection that carries it, when the default lacks it" $ do
        manager <- differenceManager
        -- « co2 », the default, lacks the located category; only « model » carries it.
        atomically (modifyTVar' (dmAvailableMethods manager) (M.insert "co2" (defaultMethods "co2")))
        let unnamed = KM.delete "collection" (mcpArgs bread [("method", String (UUID.toText located))])
        served <- mcpAnswer manager unnamed
        KM.lookup "collection" <$> served `shouldBe` Right (Just "model")

    it "refuses over MCP in the sentences of the route" $ do
        manager <- differenceManager
        let half = Object (KM.fromList [("base", Object (KM.fromList [("database", String "bakery"), ("process_id", String (processIdText flour))]))])
            unknown = String (UUID.toText (UUID.fromWords 9 9 9 9))
        oneSide <- mcpAnswer manager (mcpArgs bread [("open", half)])
        noCategory <- mcpAnswer manager (mcpArgs bread [("method", unknown)])
        (oneSide, noCategory) `shouldBe` (Left "Name the pair to open on both sides, or neither.", Left "Impact category 00000009-0000-0009-0000-000900000009 not found in method collection 'model'. Loaded method collections: co2, model, plain-indicators")

    it "refuses an open it cannot read, rather than answering without it" $ do
        manager <- differenceManager
        let fields = Object . KM.fromList
            at db process = ("database", String db) : [("process_id", process)]
            whole sideOf = fields [("base", sideOf), ("other", sideOf)]
            shape = "{base: {database, process_id}, other: {database, process_id}}, a side's process_id also read as processId, and a top-level factor accepted"
            flourId = String (processIdText flour)
        -- The two names of one side, written beside the sides instead of in them.
        flat <- mcpAnswer manager (mcpArgs bread [("open", fields (at "bakery" flourId))])
        -- A side written with names the tool does not have.
        renamed <- mcpAnswer manager (mcpArgs bread [("open", whole (fields [("database", String "bakery"), ("id", flourId)]))])
        notText <- mcpAnswer manager (mcpArgs bread [("open", whole (fields (at "bakery" (Number 3))))])
        (flat, renamed, notText)
            `shouldBe` ( Left ("Parameter 'open' has no field database, process_id: it reads " <> shape)
                       , Left ("Parameter 'open.base' has no field id: it reads " <> shape)
                       , Left "In 'open.base': Parameter 'process_id' must be a string, got number"
                       )

    it "refuses a limit under one, on the route and over MCP" $ do
        manager <- differenceManager
        routed <- refused manager (scoreDifferenceH "bakery" (processIdText bread) (asking climate){daLimit = Just 0})
        served <- mcpAnswer manager (mcpArgs bread [("limit", Number 0)])
        (routed, served) `shouldBe` ((400, "limit must be one or more"), Left "limit must be one or more")
  where
    bread, flour :: (UUID.UUID, UUID.UUID)
    bread = (aBread, pBread)
    flour = (aFlour, pFlour)
    climate, located :: UUID.UUID
    climate = UUID.fromWords 7 0 0 1
    located = UUID.fromWords 7 0 0 2

type Named = (Text, (UUID.UUID, UUID.UUID))

-- | The arguments of an MCP call for a process of the first bakery against the same process of the later release, and these others.
mcpArgs :: (UUID.UUID, UUID.UUID) -> [(Key, Value)] -> KM.KeyMap Value
mcpArgs p more = KM.fromList ([("database", String "bakery"), ("process_id", String (processIdText p)), ("other_process_id", String (processIdText p)), ("other_database", String "bakery2"), ("collection", String "model"), ("method", String (UUID.toText (UUID.fromWords 7 0 0 1)))] <> more)

-- | What the tool answers: its payload, or the sentence it refuses with.
mcpAnswer :: DatabaseManager -> KM.KeyMap Value -> IO (Either Text Object)
mcpAnswer manager args = do
    reply <- callTool anonymous manager [] Nothing Nothing noRequestId "explain_score_difference" args
    pure (maybe (Left (textOf reply)) Right (payloadOf reply))
  where
    textOf :: Value -> Text
    textOf reply = fromMaybe (T.pack (show reply)) $ do
        Object o <- Just reply
        Object r <- KM.lookup "result" o
        Array content <- KM.lookup "content" r
        Object c <- listToMaybe (toList content)
        String text <- KM.lookup "text" c
        pure text

asObject :: ScoreDifference -> Object
asObject answered = case toJSON answered of
    Object o -> o
    _ -> KM.empty

-- | The route's answer for two processes and a category of the « model » collection, and a pair to open.
ask :: UUID.UUID -> Named -> Named -> Maybe (Named, Named) -> AppM ScoreDifference
ask category (db, p) (otherDb, otherP) toOpen =
    scoreDifferenceH db (processIdText p) (asking category){daOtherProcess = processIdText otherP, daOtherDatabase = Just otherDb, daOpen = maybe (Sides noOpening noOpening) (\(b, o) -> Sides (opening b) (opening o)) toOpen}
  where
    opening :: Named -> OpenAsk
    opening (openDb, key) = OpenAsk (Just openDb) (Just (processIdText key))

{- | The bakery's bread against the later release's, for a category of the
« model » collection, opening nothing.
-}
asking :: UUID.UUID -> DifferenceAsk
asking = askingFor . UUID.toText

askingFor :: Text -> DifferenceAsk
askingFor category =
    DifferenceAsk
        { daOtherProcess = processIdText (aBread, pBread)
        , daOtherDatabase = Just "bakery2"
        , daCollection = Just "model"
        , daCategory = category
        , daLimit = Nothing
        , daLongTerm = IncludeLongTerm
        , daOpen = Sides noOpening noOpening
        }

noOpening :: OpenAsk
noOpening = OpenAsk Nothing Nothing

{- | The answer, failing the test unless its parts and rest add up to its gap,
and what no part accounts for is within the bound every level keeps.
-}
differenceOf :: DatabaseManager -> UUID.UUID -> Named -> Named -> Maybe (Named, Named) -> IO ScoreDifference
differenceOf manager category base other toOpen = do
    answered <- answer manager (ask category base other toOpen)
    let bound = 1e-9 * max 1 (abs (sdGap answered))
        within x = abs x <= bound
    (sdRest answered, within (sdRest answered), within (sdSum answered + sdRest answered - sdGap answered), within (deScore (sdOther answered) - deScore (sdBase answered) - sdGap answered))
        `shouldBe` (sdRest answered, True, True, True)
    pure answered

{- | The level a part opens, on the same roots, failing the test unless its gap
times the part's factor gives back the part's supplier part.
-}
openedBy :: DatabaseManager -> UUID.UUID -> (Named, Named) -> DifferencePart -> IO ScoreDifference
openedBy manager category (base, other) part = do
    opening <- maybe (fail "the part opens no pair") pure (dpOpen part)
    supplier <- maybe (fail "the part is not split") pure (dpSupplierPart part)
    sides <- traverse named [poBase opening, poOther opening]
    opened <- differenceOf manager category base other (Just (head sides, last sides))
    (supplier, abs (poFactor opening * sdGap opened - supplier) <= 1e-9 * max 1 (abs supplier)) `shouldBe` (supplier, True)
    pure opened
  where
    named :: OpenedProcess -> IO Named
    named o = case mapM UUID.fromText (T.splitOn "_" (oprProcessId o)) of
        Just [act, prod] -> pure (oprDatabase o, (act, prod))
        _ -> fail ("not a process id: " <> T.unpack (oprProcessId o))

-- | The one part a test names, or a failed test.
partOn :: (DifferencePart -> Bool) -> ScoreDifference -> IO DifferencePart
partOn wanted answered = maybe (fail "no such part") pure (find wanted (sdParts answered))

flowNamed :: Text -> DifferencePart -> Bool
flowNamed name p = case dpLine p of
    OnFlow flowName _ _ -> flowName == name
    OnSupplier _ -> False
    OnSide _ -> False

-- | A part whose base supplier to open is this process.
opensOn :: (UUID.UUID, UUID.UUID) -> DifferencePart -> Bool
opensOn key p = (oprProcessId . poBase <$> dpOpen p) == Just (processIdText key)

delta :: DifferencePart -> Double
delta p = pcOther (dpContributions p) - pcBase (dpContributions p)

near :: Double -> Double -> Bool
near expected = withinTolerance (1e-9 * max 1 (abs expected)) expected

-- | A process's « model » score for one category, as the batch route gives it.
batchScore :: DatabaseManager -> Text -> (UUID.UUID, UUID.UUID) -> UUID.UUID -> IO Double
batchScore manager db p category = do
    result <- answer manager (activityLCIABatchH db (processIdText p) (CollectionName "model") (PanelAsk Nothing IncludeLongTerm WithoutLines Nothing))
    maybe (fail "no such category") (pure . lrScore) (find ((== category) . lrMethodId) (lbrResults result))

-- | The status and body a handler refuses with.
refused :: DatabaseManager -> AppM a -> IO (Int, String)
refused manager handler = runHandler (runApp (envOf manager) handler) >>= either (\e -> pure (errHTTPCode e, BSL.unpack (errBody e))) (const (fail "answered"))

-- | The process of an activity and product, or a failed test.
interned :: Database -> (UUID.UUID, UUID.UUID) -> AppM ProcessId
interned db key = maybe (liftIO (fail "process not interned")) pure (uncurry (findProcessId db) key)

-- | The places of a process of a loaded database, scored by the one method of the « co2 » collection.
placesOf :: Text -> (UUID.UUID, UUID.UUID) -> AppM (M.Map LinePlace [Double])
placesOf dbName (act, prod) = do
    (db, solver) <- requireDatabaseByName dbName
    (methods, _) <- loadCollection (CollectionName "co2")
    process <- maybe (liftIO (fail "process not interned")) pure (findProcessId db act prod)
    root <- solutionWithDeps dbName db solver process
    linePlaces <$> lineWeights SupplierFrame{sfName = dbName, sfRootName = dbName, sfDatabase = db, sfSolver = solver, sfCollection = CollectionName "co2", sfMethods = methods, sfLongTerm = IncludeLongTerm, sfRoot = root} process

-- | A collection's configuration, marked as the instance's default.
defaultMethods :: Text -> MethodConfig
defaultMethods name =
    MethodConfig
        { mcName = name
        , mcOrigin = MethodFromFile "unused.csv"
        , mcActive = True
        , mcDefault = True
        , mcHome = Nothing
        , mcAdded = Nothing
        , mcSource = Nothing
        , mcDescription = Nothing
        , mcFormat = Nothing
        , mcScoringSets = []
        , mcGlobalMethods = []
        , mcPatches = []
        , mcPackageMethod = Nothing
        }

processIdText :: (UUID.UUID, UUID.UUID) -> Text
processIdText (act, prod) = UUID.toText act <> "_" <> UUID.toText prod

envOf :: DatabaseManager -> AppEnv
envOf manager =
    AppEnv
        { aeDbManager = manager
        , aeMaxTreeDepth = 5
        , aePassword = Nothing
        , aeHostingConfig = Nothing
        , aeClassificationPresets = []
        , aeDataVersion = Nothing
        , aeUsageLog = Nothing
        , aeReader = Nothing
        , aeAuthor = Nothing
        }

-- | Run a handler, failing the test on an error status.
answer :: DatabaseManager -> AppM a -> IO a
answer manager handler = runHandler (runApp (envOf manager) handler) >>= either (\e -> fail (show (errHTTPCode e) <> ": " <> BSL.unpack (errBody e))) pure
