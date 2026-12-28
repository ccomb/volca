{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What an emission would count in, asked before it exists.

The answer is held to the one a person gets by writing it: most examples ask,
then create the very emission in a process at the same place, and compare with
the scores. An empty database draws on the sample one, whose only flow the
methods know is its fossil carbon dioxide.
-}
module AnnouncedFlowSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO, writeTVar)
import Control.Monad (forM_, unless, void)
import Data.Bifunctor (first)
import Data.Either (rights)
import Data.JournalFile (noOrigin)
import Data.List (elemIndex, isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import API.Routes (batchedScoresFor)
import Database.Author (AmountFrom (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), FlowEdit (..), FlowRef (..), FoundBioFlow (..), NamedFlow (..), NewFlow (..))
import Database.Edit (WriteVerb (..), createDatabase, editFlows, refusalMessage, writeActivities)
import Database.Journal (nothingStated)
import Database.Manager (AnnouncedFlow (..), Announcement (..), BuiltFrom (..), CollectionExplanation (..), CollectionName (..), CollectionReach (..), DatabaseManager (..), FlowFactors (..), LoadedDatabase (..), MethodExplanation (..), MethodReach (..), VersionedCache (..), announceFlows, flowFactors, getDatabase, getMergedUnitConfig, mapMethodToTablesCached, mkDepSolverLookup)
import FlowFactorsSpec (carbonDioxideIn, climate, energy, loadedManager, methodNamed, scarcity, water)
import Impact (checkSolution)
import Method.Explain (CFExplanation (..), CFMatch (..), CFResolution (..), CategoryReach (..))
import Method.Mapping (CF (..), MethodTables (..), Resolution (..))
import Method.Types (Location (..), Method (..), MethodCF (..), MethodCollection (..), noFlowUnits, noPackageFlows)
import qualified Method.Types as Method
import Progress (LogLine (..), getLogLines, waitForNewLines)
import qualified SharedSolver as SS
import SubstanceRegistry (CASNumber, Cas (..))
import SynonymDB (buildFromPairs)
import TestHelpers (casNumber, withDataDirAt)
import Types (Activity (..), BioDirection (..), BiosphereFlow (..), Compartment (..), Database (..), FlowClosure (..), Medium (..), Permission (..))

-- | A factor on a substance, by its name alone, for a kilogram of it.
factorOn :: Text -> Text -> Double -> MethodCF
factorOn name medium value =
    (carbonDioxideIn "kg" value)
        { mcfFlowRef = UUID.nil
        , mcfFlowName = name
        , mcfCompartment = Just (Method.Compartment medium "unspecified" "")
        }

acidification :: Method
acidification =
    methodNamed
        5
        "Acidification"
        "mol H+ eq"
        [ (factorOn "Ammonia" "air" 3){mcfCAS = CasValid ammoniaCas}
        , (factorOn "Ammoniacal liquor" "water" 2){mcfCAS = CasValid ammoniaCas}
        , factorOn "Nickel" "water" 4
        , factorOn "Spent lye" "water" 6
        , (factorOn "Nitrogen" "air" 0){mcfCAS = CasValid nitrogenCas}
        , (factorOn "Heavy gas" "air" 5){mcfCAS = CasValid heavyCas, mcfUnit = "MJ"}
        , (factorOn "Located gas" "air" 7){mcfCAS = CasValid locatedCas, mcfConsumerLocation = Just "CH"}
        , (factorOn "Worldwide gas" "air" 8){mcfConsumerLocation = Just "CH"}
        , (factorOn "Worldwide gas" "air" 2){mcfConsumerLocation = Just "GLO"}
        , factorOn "Worldwide gas" "air" 1
        ]
  where
    locatedCas = casNumber "74-82-8"

{- | An empty database, « farm », that draws on the sample one, and the methods
these examples score with in place of every other.
-}
withFarm :: (DatabaseManager -> IO a) -> IO a
withFarm act =
    withSystemTempDirectory "volca-announced" $ \dir -> withDataDirAt dir $ do
        loaded <- loadedManager
        let manager = loaded{dmLocationHierarchy = M.fromList [(Location "CH-ZH", [Location "CH"]), (Location "FR", [Location "GLO"])]}
        (since, _) <- getLogLines 0
        createDatabase manager "farm" ("sample" :| []) >>= either (fail . T.unpack) (void . pure)
        warmedUp since
        -- After the farm: a write reads the synonyms loaded by then, not those the database was loaded with.
        atomically $ do
            modifyTVar' (dmLoadedFlowSyns manager) (M.insert "announced" (buildFromPairs [("azane", "ammonia"), ("fossil gas", "carbon dioxide, fossil"), ("spent lye", "caustic soda")]))
            writeTVar (dmMergedSynonymCache manager) Nothing
            writeTVar (dmLoadedMethods manager) (M.singleton "examined" (collectionOf [climate, energy, water, scarcity, acidification]))
        act manager

collectionOf :: [Method] -> MethodCollection
collectionOf methods = MethodCollection methods [] [] noFlowUnits noPackageFlows

examined :: CollectionName
examined = CollectionName "examined"

-- | Once the tables a load builds behind it are built, or they would write in the log during an example.
warmedUp :: Int -> IO ()
warmedUp since = do
    (next, said) <- waitForNewLines since
    unless (any (("[warm] farm: done" `isInfixOf`) . llText) said) (warmedUp next)

farmOf :: DatabaseManager -> IO LoadedDatabase
farmOf manager = getDatabase manager "farm" >>= maybe (fail "the farm is not loaded") pure

-- | An emission to air, in kilograms, stating no CAS number.
toAir :: Text -> NewFlow
toAir name = NewFlow{nfName = name, nfCompartment = Compartment Air Nothing, nfUnit = "kg", nfCas = Nothing}

toWater :: Text -> NewFlow
toWater name = (toAir name){nfCompartment = Compartment Water Nothing}

-- | A name no method knows, for the substance of ammonia's number.
byNumberAlone :: NewFlow
byNumberAlone = (toWater "Unnamed liquor"){nfCas = Just ammoniaCas}

ammoniaCas, nitrogenCas, heavyCas :: CASNumber
ammoniaCas = casNumber "7664-41-7"
nitrogenCas = casNumber "7727-37-9"
heavyCas = casNumber "2551-62-4"

-- | The sample's carbon dioxide.
heldGas :: NewFlow
heldGas = (toAir "Carbon dioxide, fossil"){nfCompartment = Compartment Air (Just "unspecified")}

ask :: DatabaseManager -> Text -> [NewFlow] -> IO [Either Text AnnouncedFlow]
ask manager place flows = do
    farm <- farmOf manager
    announceFlows manager farm Announcement{anFlows = flows, anPlace = Location place, anCollection = Nothing}
        >>= either (fail . T.unpack) pure

announced :: DatabaseManager -> Text -> NewFlow -> IO AnnouncedFlow
announced manager place flow =
    ask manager place [flow] >>= \case
        [Right answer] -> pure answer
        [Left why] -> fail (T.unpack why)
        other -> fail ("one flow asked about, " <> show (length other) <> " answers")

reaches :: AnnouncedFlow -> [(Text, CategoryReach)]
reaches answer = [(methodName (mrMethod m), mrReach m) | c <- afCollections answer, m <- crMethods c]

reachIn :: Method -> AnnouncedFlow -> Maybe CategoryReach
reachIn method = lookup (methodName method) . reaches

-- | What a kilogram of the emission adds to each impact category that counts it.
counted :: AnnouncedFlow -> [(Text, Double)]
counted answer = [(method, factor) | (method, Counts factor) <- reaches answer]

writtenAt :: AnnouncedFlow -> [Compartment]
writtenAt = concatMap crWrittenIn . afCollections

create :: DatabaseManager -> Text -> NewFlow -> IO ()
create manager place flow = createAll manager place [flow]

-- | Write, for each flow, a process at this place that emits 2 of it, then give the flows their CAS numbers, as a person would.
createAll :: DatabaseManager -> Text -> [NewFlow] -> IO ()
createAll manager place flows = do
    writeActivities manager "farm" noOrigin nothingStated CreateActivities (map (emitting place) flows)
        >>= either (fail . T.unpack . refusalMessage) (void . pure)
    held <- M.elems . dbBioFlows . ldDatabase <$> farmOf manager
    case [SetCas (bfId f) cas | flow <- flows, Just cas <- [nfCas flow], f <- held, bfName f == nfName flow] of
        [] -> pure ()
        edits -> editFlows manager "farm" noOrigin nothingStated edits >>= either (fail . T.unpack . refusalMessage) (void . pure)

emitting :: Text -> NewFlow -> AuthoredActivity
emitting place flow =
    AuthoredActivity
        { aaName = releaseOf flow
        , aaLocation = place
        , aaDescription = []
        , aaProductName = "wheat grain"
        , aaProductAmount = 1
        , aaProductUnit = "kg"
        , aaExchanges = [AuthoredLine (AuthoredBio (FlowByName (nfName flow) (nfCompartment flow) (nfUnit flow)) Emission 2 (Just (nfUnit flow)) Nothing Nothing) FromCall]
        , aaEntries = []
        }

-- | The name of the process that emits this flow.
releaseOf :: NewFlow -> Text
releaseOf flow = "release of " <> nfName flow

-- | The non-zero scores of the process that emits this flow.
scores :: DatabaseManager -> NewFlow -> IO [(Text, Double)]
scores manager flow = do
    farm <- farmOf manager
    process <- maybe (fail ("no process emits " <> T.unpack (nfName flow))) (pure . fromIntegral) (elemIndex (releaseOf flow) (map activityName (V.toList (dbActivities (ldDatabase farm)))))
    units <- getMergedUnitConfig manager
    solution <-
        either (fail . T.unpack) pure
            =<< SS.computeInventoryMatrixWithDepsCached units (mkDepSolverLookup manager) (ldDatabase farm) "farm" (ldSharedSolver farm) process
    checked <- either (fail . show) pure =<< checkSolution manager SeeDetailedScores solution
    methods <- maybe [] mcMethods . M.lookup "examined" <$> readTVarIO (dmLoadedMethods manager)
    byMethod <- batchedScoresFor manager "farm" examined (ldDatabase farm) checked methods
    concat <$> mapM (scoreIn byMethod) methods
  where
    scoreIn :: M.Map UUID (Either Text Double) -> Method -> IO [(Text, Double)]
    scoreIn byMethod method = case M.lookup (methodId method) byMethod of
        Just (Right score) -> pure [(methodName method, score) | score /= 0]
        Just (Left why) -> fail (T.unpack why)
        Nothing -> fail ("no score for " <> T.unpack (methodName method))

-- | Ask, then create: the factors announced, once checked against the scores.
announcedThenScored :: Text -> NewFlow -> IO [(Text, Double)]
announcedThenScored place flow = withFarm $ \manager -> do
    factors <- counted <$> announced manager place flow
    create manager place flow
    scores manager flow `shouldReturn` releasedTwice factors
    pure factors

{- | Ask about flows the farm holds and new ones at once, then create the new
ones: the factors announced for each, once checked against the scores of its
own process.
-}
togetherThenScored :: DatabaseManager -> Text -> [NewFlow] -> [NewFlow] -> IO [[(Text, Double)]]
togetherThenScored manager place already new = do
    factors <- map counted . rights <$> ask manager place (already <> new)
    createAll manager place new
    mapM (scores manager) (already <> new) `shouldReturn` map releasedTwice factors
    pure factors

releasedTwice :: [(Text, Double)] -> [(Text, Double)]
releasedTwice factors = [(method, 2 * factor) | (method, factor) <- factors]

spec :: Spec
spec = describe "an emission that does not exist yet" $ do
    describe "is announced where, and for how much, it counts once created" $ do
        it "known by its name" $
            announcedThenScored "FR" (toAir "Ammonia") `shouldReturn` [("Acidification", 3)]
        it "known by a synonym" $
            announcedThenScored "FR" (toAir "Azane") `shouldReturn` [("Acidification", 3)]
        it "known by its CAS number alone" $
            announcedThenScored "FR" byNumberAlone `shouldReturn` [("Acidification", 2)]
        it "known in several categories" $
            announcedThenScored "CH" (toAir "Fossil gas") `shouldReturn` [("Climate change", 27), ("Scarcity", 5)]
        it "held by a dependency only" $
            announcedThenScored "CH" heldGas `shouldReturn` [("Climate change", 27), ("Scarcity", 5)]
        it "at a place typed with spaces around it" $
            announcedThenScored " CH " (toAir "Fossil gas") `shouldReturn` [("Climate change", 27), ("Scarcity", 5)]

    it "counts in nothing when no method knows it" $ withFarm $ \manager -> do
        answer <- announced manager "FR" (toAir "Unobtainium")
        (map snd (reaches answer), writtenAt answer) `shouldBe` (replicate 5 NoFactor, [])

    it "says why when the unit cannot be converted" $ withFarm $ \manager -> do
        answer <- announced manager "FR" (toAir "Fossil gas")
        reachIn energy answer
            `shouldBe` Just (CannotConvert "The factor is written per MJ, which does not measure the same thing as this flow's kg. The engine refuses to convert between them, so the flow adds nothing to the score.")

    it "reads the factor of the process's place, then its parents', then the world's" $ do
        withFarm $ \manager -> do
            let at place = reachIn scarcity <$> announced manager place (toAir "Fossil gas")
            mapM at ["CH", "CH-ZH", "FR", ""]
                `shouldReturn` map Just [Counts 5, Counts 5, NoFactorAtPlace (Location "FR"), NoFactorAtPlace (Location "")]
        withFarm $ \manager -> do
            let at place = reachIn acidification <$> announced manager place (toAir "Worldwide gas")
            mapM at ["CH", "FR", ""] `shouldReturn` map Just [Counts 8, Counts 2, Counts 1]
        announcedThenScored "FR" (toAir "Worldwide gas") `shouldReturn` [("Acidification", 2)]
        announcedThenScored "" (toAir "Worldwide gas") `shouldReturn` [("Acidification", 1)]
        announcedThenScored "CH-ZH" (toAir "Fossil gas") `shouldReturn` [("Climate change", 27), ("Scarcity", 5)]
        announcedThenScored "FR" (toAir "Fossil gas") `shouldReturn` [("Climate change", 27)]

    it "reads the place its name ends in before the process's, as the score does" $ do
        announcedThenScored "FR" (toAir "Carbon dioxide, fossil, CH") `shouldReturn` [("Climate change", 27), ("Scarcity", 5)]
        let frenchGas = (toAir "Unnamed gas, FR"){nfCas = Just (casNumber "74-82-8")}
        withFarm $ \manager ->
            (reachIn acidification <$> announced manager "CH" frenchGas) `shouldReturn` Just (NoFactorAtPlace (Location "FR"))
        announcedThenScored "CH" frenchGas `shouldReturn` []

    it "says a factor of zero for what it is" $ do
        withFarm $ \manager ->
            (reachIn acidification <$> announced manager "FR" (toAir "Nitrogen")) `shouldReturn` Just CountsAsZero
        announcedThenScored "FR" (toAir "Nitrogen") `shouldReturn` []

    describe "names the compartments the emission would count in" $ do
        let toSoil name = (toAir name){nfCompartment = Compartment Soil Nothing}
            unspecified medium = Compartment medium (Just "unspecified")
            -- What acidification makes of it, and the compartments listed, each once checked to make it count.
            missedIn manager flow = do
                answer <- announced manager "FR" flow
                forM_ (writtenAt answer) $ \there -> do
                    moved <- announced manager "FR" flow{nfCompartment = there}
                    counted moved `shouldNotBe` []
                pure (reachIn acidification answer, writtenAt answer)
        it "when no loaded database holds it" $
            withFarm (\manager -> missedIn manager (toSoil "Nickel")) `shouldReturn` (Just NoFactor, [unspecified Water])
        it "when the number alone says which substance it is" $
            withFarm (\manager -> missedIn manager byNumberAlone{nfCompartment = Compartment Soil Nothing}) `shouldReturn` (Just NoFactor, [unspecified Air, unspecified Water])
        it "when a flow of the same substance is held elsewhere than the method's line" $ withFarm $ \manager -> do
            create manager "FR" (toSoil "Ammonia")
            missedIn manager byNumberAlone{nfCompartment = Compartment Soil Nothing} `shouldReturn` (Just NoFactor, [unspecified Air, unspecified Water])
        it "when a synonym took the method's line to another flow" $ withFarm $ \manager -> do
            create manager "FR" (toWater "Caustic soda")
            missedIn manager (toSoil "Spent lye") `shouldReturn` (Just NoFactor, [unspecified Water])
        it "when only another sub-compartment of the same medium has a line" $
            withFarm (\manager -> missedIn manager (toAir "Ammonia"){nfCompartment = Compartment Air (Just "indoor")}) `shouldReturn` (Just NoFactor, [unspecified Air])
        it "but none where the lines of its number went to flows named by the method" $ withFarm $ \manager -> do
            createAll manager "FR" [toAir "Ammonia", toWater "Ammoniacal liquor"]
            forM_ [Air, Soil] $ \medium ->
                missedIn manager byNumberAlone{nfCompartment = Compartment medium Nothing} `shouldReturn` (Just NoFactor, [])
        it "but none where the factor is zero, by its name or its number" $ withFarm $ \manager ->
            forM_ [toSoil "Nitrogen", (toSoil "Unnamed gas"){nfCas = Just nitrogenCas}] $ \flow ->
                missedIn manager flow `shouldReturn` (Just NoFactor, [])
        it "but none where its unit does not reach the factor's, by its name or its number" $ withFarm $ \manager ->
            forM_ [toSoil "Heavy gas", (toSoil "Unnamed gas"){nfCas = Just heavyCas}] $ \flow ->
                missedIn manager flow `shouldReturn` (Just NoFactor, [])

    describe "is about the flow already held under the same name and compartment" $ do
        it "by the database" $ withFarm $ \manager -> do
            create manager "FR" heldGas
            answer <- announced manager "FR" heldGas
            isHeldAs manager answer

        it "by a dependency" $ withFarm $ \manager -> do
            answer <- announced manager "FR" heldGas
            isHeldAs manager answer

        it "whatever CAS number is given for it" $ withFarm $ \manager -> do
            answer <- announced manager "FR" heldGas{nfCas = Just ammoniaCas}
            isHeldAs manager answer

    describe "is refused in the words of the write" $ do
        let refusedAlike :: NewFlow -> Expectation
            refusedAlike flow = withFarm $ \manager -> do
                asked <- ask manager "FR" [flow]
                written <- writeActivities manager "farm" noOrigin nothingStated CreateActivities [emitting "FR" flow]
                case (asked, first refusalMessage written) of
                    ([Left why], Left refusal) -> T.unpack refusal `shouldSatisfy` (T.unpack why `isInfixOf`)
                    _ -> expectationFailure "one of the two was accepted"
        it "in a unit nothing knows" $ refusedAlike (toAir "Ammonia"){nfUnit = "kgg"}
        it "in another unit than the held flow's" $ refusedAlike heldGas{nfUnit = "m3"}

    it "is accepted in a unit the engine knows and no database records" $
        announcedThenScored "FR" (toAir "Ammonia"){nfUnit = "t"} `shouldReturn` [("Acidification", 3000)]

    it "answers with no collection when none is loaded" $ withFarm $ \manager -> do
        atomically $ writeTVar (dmLoadedMethods manager) M.empty
        (null . afCollections <$> announced manager "FR" (toAir "Ammonia")) `shouldReturn` True

    it "is refused as a whole for a collection that is not loaded" $ withFarm $ \manager -> do
        farm <- farmOf manager
        answer <- announceFlows manager farm Announcement{anFlows = [toAir "Ammonia"], anPlace = Location "FR", anCollection = Just "absent"}
        first (T.isInfixOf "absent") (void answer) `shouldBe` Left True

    describe "leaves nothing behind" $ do
        it "in the caches of the database, nor in its scores" $ withFarm $ \manager -> do
            create manager "CH" heldGas
            before <- scores manager heldGas
            answer <- announced manager "CH" (toAir "Ammonia")
            fid <- case afFlow answer of
                Introduced flow _ -> pure (bfId flow)
                Held _ -> fail "ammonia is held"
            farm <- farmOf manager
            (either Just (const Nothing) <$> flowFactors manager "farm" (ldDatabase farm) Nothing fid)
                `shouldReturn` Just ("No such flow in farm: " <> UUID.toText fid)
            known <- idsKept manager
            (S.null known, S.member fid known) `shouldBe` (False, False)
            scores manager heldGas `shouldReturn` before

        it "in the log" $ withFarm $ \manager -> do
            -- A pattern no flow answers is said each time the lines are matched to be scored.
            let noisy = methodNamed 6 "Said once announced" "kg" [factorOn "Unanswered*" "air" 1]
                linesOn act = do
                    (since, _) <- getLogLines 0
                    void act
                    (_, after) <- getLogLines since
                    pure (filter ("Said once announced" `isInfixOf`) (map llText after))
            atomically $ writeTVar (dmLoadedMethods manager) (M.singleton "examined" (collectionOf [noisy]))
            farm <- farmOf manager
            linesOn (announced manager "FR" (toAir "Ammonia")) `shouldReturn` []
            said <- linesOn (mapMethodToTablesCached manager "farm" examined (ldDatabase farm) noisy)
            said `shouldSatisfy` (not . null)

    describe "is announced with the others of its request, as once all are created" $ do
        it "when two share a number and one of them bears the method's name for it" $ withFarm $ \manager -> do
            factors <- togetherThenScored manager "CH" [] [toWater "Ammoniacal liquor", byNumberAlone, toAir "Azane", heldGas, toAir "Unobtainium"]
            map null factors `shouldBe` [False, True, False, False, True]
        it "when a new one takes the line a held one was counted by" $ withFarm $ \manager -> do
            create manager "CH" byNumberAlone
            (null . counted <$> announced manager "CH" byNumberAlone) `shouldReturn` False
            factors <- togetherThenScored manager "CH" [byNumberAlone] [toWater "Ammoniacal liquor"]
            map null factors `shouldBe` [True, False]
        it "when two are one flow, only one of them stating its number" $ withFarm $ \manager -> do
            alone <- reaches <$> announced manager "CH" byNumberAlone
            let twice = [byNumberAlone, byNumberAlone{nfCas = Nothing}]
            forM_ [twice, reverse twice] $ \flows ->
                (map (fmap reaches) <$> ask manager "CH" flows) `shouldReturn` [Right alone, Right alone]
        it "when one of them is refused" $ withFarm $ \manager -> do
            answers <- ask manager "FR" [toAir "Ammonia", (toAir "Azane"){nfUnit = "kgg"}, toAir "Unobtainium"]
            map (either (const Nothing) (Just . counted)) answers `shouldBe` [Just [("Acidification", 3)], Nothing, Just []]

    it "is refused rather than said to count in nothing when the tables were read without it" $ withFarm $ \manager -> do
        void (announced manager "CH" heldGas)
        sampleGas <-
            announced manager "CH" heldGas >>= \answer -> case afFlow answer of
                Held found -> pure (fbFlow found)
                Introduced _ _ -> fail "the sample's gas is not held"
        let late = sampleGas{bfId = UUID.fromWords 0x4c415445 0 0 0, bfName = "Late gas"}
            withLate loaded = loaded{ldDatabase = (ldDatabase loaded){dbBioFlows = M.insert (bfId late) late (dbBioFlows (ldDatabase loaded))}}
        -- The caches as they stand when a database changes between the reading that finds the flow and theirs.
        atomically $ modifyTVar' (dmLoadedDbs manager) (M.adjust withLate "sample")
        answers <- ask manager "CH" [heldGas{nfName = "Late gas"}, heldGas]
        map (first (T.isInfixOf "Late gas") . fmap (null . counted)) answers `shouldBe` [Left True, Right False]

-- | The answer is the held flow, with the factors the database's own flow has.
isHeldAs :: DatabaseManager -> AnnouncedFlow -> Expectation
isHeldAs manager answer = case afFlow answer of
    Introduced _ _ -> expectationFailure "announced as a new flow"
    Held found -> do
        farm <- farmOf manager
        factors <- either (fail . T.unpack) pure =<< flowFactors manager "farm" (ldDatabase farm) Nothing (bfId (fbFlow found))
        bfName (fbFlow found) `shouldBe` "Carbon dioxide, fossil"
        counted answer
            `shouldBe` [ (methodName (mxMethod m), cfValue (cmCF match))
                       | c <- ffCollections factors
                       , m <- cxMethods c
                       , Characterized match _ <- [ceResolution (mxExplanation m)]
                       , cfValue (cmCF match) /= 0
                       ]
        map fst (counted answer) `shouldBe` ["Climate change"]

-- | Every flow the caches of the engine hold, whichever database they are kept for.
idsKept :: DatabaseManager -> IO (S.Set UUID)
idsKept manager = do
    metadata <- readTVarIO (dmMergedFlowMetadataCache manager)
    closures <- readTVarIO (dmFlowClosureCache manager)
    mappings <- readTVarIO (dmMethodMappingCache manager)
    tables <- readTVarIO (vcBuilt (dmMethodTablesCache manager))
    pure $
        S.unions $
            map (M.keysSet . fst) (M.elems metadata)
                <> map (M.keysSet . clByUUID) (M.elems closures)
                <> [S.fromList (map (bfId . resFlow) (mapMaybe snd kept)) | kept <- M.elems mappings]
                <> [S.union (mtJudged built) (M.keysSet (mtBroadcast built)) | BuiltFrom _ built <- M.elems tables]
