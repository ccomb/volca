{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | What an emission would count in, asked before it exists.

The answer is held to the one a person gets by writing it: most examples ask,
then create the very emission in a process at the same place, and compare with
the scores. An empty database draws on the sample one, whose only flow the
methods know is its fossil carbon dioxide.
-}
module AnnouncedFlowSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO, writeTVar)
import Control.Monad (forM_, unless, void)
import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.Bifunctor (first)
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.ByteString.Lazy as BSL
import Data.Either (rights)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.JournalFile (noOrigin)
import Data.List (elemIndex, isInfixOf)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Network.HTTP.Types (statusCode)
import Network.Wai (defaultRequest, pathInfo, requestHeaders, requestMethod, setRequestBodyChunks)
import Network.Wai.Internal (Response (..), ResponseReceived (..))
import Servant (serve)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import API.Routes (batchedScoresFor, lcaAPI, lcaServer)
import Database.Author (AmountFrom (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), FlowEdit (..), FlowRef (..), FoundBioFlow (..), NamedFlow (..), NewFlow (..), authoredBioFlowUUID)
import Database.Edit (WriteVerb (..), createDatabase, editFlows, refusalMessage, writeActivities)
import Database.Journal (nothingStated)
import Database.Manager (AnnouncedFlow (..), Announcement (..), AnnouncementFailure (..), BuiltFrom (..), CollectionExplanation (..), CollectionName (..), CollectionReach (..), DatabaseManager (..), FlowFactors (..), LoadedDatabase (..), MethodExplanation (..), MethodReach (..), VersionedCache (..), announceFlows, flowFactors, getDatabase, getMergedUnitConfig, mapMethodToTablesCached, mkDepSolverLookup)
import FlowFactorsSpec (carbonDioxideIn, climate, energy, envOf, loadedManager, methodNamed, scarcity, water)
import Impact (checkSolution)
import Method.Explain (CFExplanation (..), CFMatch (..), CFResolution (..), CategoryReach (..))
import Method.Mapping (CF (..), MethodTables (..), Resolution (..))
import Method.Types (FlowUnits (..), Location (..), Method (..), MethodCF (..), MethodCollection (..), noFlowUnits, noPackageFlows)
import qualified Method.Types as Method
import Progress (LogLine (..), getLogLines, waitForNewLines)
import qualified SharedSolver as SS
import SubstanceRegistry (CASNumber, Cas (..))
import SynonymDB (buildFromPairs)
import TestHelpers (casNumber, withDataDirAt)
import Types (Activity (..), BioDirection (..), BiosphereFlow (..), Compartment (..), Database (..), FlowClosure (..), Medium (..), Permission (..), Unit (..), addFlowNameIndexToDatabase)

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
        , (factorOn "Located gas" "air" 7){mcfCAS = CasValid methaneCas, mcfConsumerLocation = Just "CH"}
        , (factorOn "Worldwide gas" "air" 8){mcfConsumerLocation = Just "CH"}
        , (factorOn "Worldwide gas" "air" 2){mcfConsumerLocation = Just "GLO"}
        , factorOn "Worldwide gas" "air" 1
        ]

{- | An empty database, « farm », that draws on the sample one, and the methods
these examples score with in place of every other.
-}
withFarm :: (DatabaseManager -> IO a) -> IO a
withFarm act =
    withSystemTempDirectory "volca-announced" $ \dir -> withDataDirAt dir $ do
        loaded <- loadedManager
        let manager = loaded{dmLocationHierarchy = M.fromList [(Location "CH-ZH", [Location "CH"]), (Location "FR", [Location "GLO"])]}
        (since, _) <- getLogLines 0
        createDatabase manager "farm" ["sample"] >>= either (fail . T.unpack) (void . pure)
        warmedUp since
        -- After the farm: a write reads the synonyms loaded by then, not those the database was loaded with.
        atomically $ do
            modifyTVar' (dmLoadedFlowSyns manager) (M.insert "announced" (buildFromPairs [("azane", "ammonia"), ("fossil gas", "carbon dioxide, fossil"), ("spent lye", "caustic soda"), ("methane", "methane, fossil"), ("methane, land transformation", "methane, from soil or biomass stock")]))
            writeTVar (dmMergedSynonymCache manager) Nothing
            writeTVar (dmLoadedMethods manager) (M.singleton "examined" (collectionOf [climate, energy, water, scarcity, acidification]))
        act manager

-- | Score with one category made of these lines, in place of every other.
scoringOnly :: DatabaseManager -> [MethodCF] -> IO ()
scoringOnly manager factors =
    atomically $ writeTVar (dmLoadedMethods manager) (M.singleton "examined" (collectionOf [methodNamed 7 "Only category" "kg eq" factors]))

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

ammoniaCas, nitrogenCas, heavyCas, methaneCas :: CASNumber
ammoniaCas = casNumber "7664-41-7"
nitrogenCas = casNumber "7727-37-9"
heavyCas = casNumber "2551-62-4"
methaneCas = casNumber "74-82-8"

-- | The sample's carbon dioxide.
heldGas :: NewFlow
heldGas = (toAir "Carbon dioxide, fossil"){nfCompartment = Compartment Air (Just "unspecified")}

ask :: DatabaseManager -> Text -> [NewFlow] -> IO [Either Text AnnouncedFlow]
ask manager place flows = do
    farm <- farmOf manager
    announceFlows manager farm Announcement{anFlows = map Right flows, anPlace = Location place, anCollection = Nothing}
        >>= either (fail . show) pure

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

wouldCountIn :: AnnouncedFlow -> [Compartment]
wouldCountIn = concatMap crWouldCountIn . afCollections

create :: DatabaseManager -> Text -> NewFlow -> IO ()
create manager place flow = createAll manager place [flow]

-- | Write, for each flow, a process at this place that emits 2 of it, then give the flows their CAS numbers, as a person would.
createAll :: DatabaseManager -> Text -> [NewFlow] -> IO ()
createAll manager place flows = do
    writeActivities manager "farm" noOrigin nothingStated CreateActivities (map (emitting place) flows)
        >>= either (fail . T.unpack . refusalMessage) (void . pure)
    giveNumbers manager flows

-- | Give the flows created under these names the CAS numbers stated for them.
giveNumbers :: DatabaseManager -> [NewFlow] -> IO ()
giveNumbers manager flows = do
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

-- | The status and the body the engine answers this request with, about new emissions of a database.
posted :: DatabaseManager -> Text -> [Pair] -> IO (Int, BSL.ByteString)
posted manager dbName asked = do
    unread <- newIORef (BSL.toStrict (encode (object asked)))
    answer <- newIORef Nothing
    let request =
            defaultRequest
                { requestMethod = "POST"
                , pathInfo = ["api", "v1", "db", dbName, "new-flows", "factors"]
                , requestHeaders = [("Content-Type", "application/json")]
                }
    _ <- serve lcaAPI (lcaServer (envOf manager)) (setRequestBodyChunks (atomicModifyIORef' unread ("",)) request) $ \response ->
        ResponseReceived <$ writeIORef answer (Just response)
    readIORef answer >>= \case
        Just (ResponseBuilder status _ body) -> pure (statusCode status, toLazyByteString body)
        _ -> fail "the engine answered with no plain body"

-- | What the engine answers about these emissions of a process of the farm, when it answers.
answered :: DatabaseManager -> [Pair] -> IO Value
answered manager asked =
    posted manager "farm" asked >>= \case
        (200, body) -> either fail pure (eitherDecode body)
        (status, body) -> fail (show status <> ": " <> show body)

-- | An emission in kilograms, as a request writes it, with what else it states.
stated :: Text -> Text -> [Pair] -> Value
stated name compartment more = object (["name" .= name, "compartment" .= compartment, "unit" .= ("kg" :: Text)] <> more)

-- | What the collection of these examples makes of an emission: nothing but the fields given.
examinedWith :: [Pair] -> Pair
examinedWith fields = "collections" .= [M.union (M.fromList (("collection" .= ("examined" :: Text)) : fields)) nothingFound]
  where
    nothingFound = M.fromList [field .= ([] :: [Value]) | field <- ["counts", "countsAsZero", "cannotConvert", "noFactorHere", "wouldCountIn"]]

-- | A category that counts an emission, for so much.
countedBy :: Method -> Double -> Value
countedBy method factor = object ["methodId" .= methodId method, "method" .= methodName method, "unit" .= methodUnit method, "factor" .= factor]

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
        (map snd (reaches answer), wouldCountIn answer) `shouldBe` (replicate 5 NoFactor, [])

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
        let frenchGas = (toAir "Unnamed gas, FR"){nfCas = Just methaneCas}
        withFarm $ \manager ->
            (reachIn acidification <$> announced manager "CH" frenchGas) `shouldReturn` Just (NoFactorAtPlace (Location "FR"))
        announcedThenScored "CH" frenchGas `shouldReturn` []

    it "says a factor of zero for what it is" $ do
        withFarm $ \manager ->
            (reachIn acidification <$> announced manager "FR" (toAir "Nitrogen")) `shouldReturn` Just CountsAsZero
        announcedThenScored "FR" (toAir "Nitrogen") `shouldReturn` []

    describe "names the compartments an emission counted in nothing would count in" $ do
        let toSoil name = (toAir name){nfCompartment = Compartment Soil Nothing}
            unspecified medium = Compartment medium (Just "unspecified")
            soil = Compartment Soil Nothing
            -- The compartments listed for an emission nothing counts, each once checked to make it count.
            elsewhereFrom place manager flow = do
                answer <- announced manager place flow
                counted answer `shouldBe` []
                forM_ (wouldCountIn answer) $ \there -> do
                    moved <- announced manager place flow{nfCompartment = there}
                    counted moved `shouldNotBe` []
                pure (wouldCountIn answer)
            elsewhere = elsewhereFrom "FR"
        it "when no loaded database holds it" $
            withFarm (\manager -> elsewhere manager (toSoil "Nickel")) `shouldReturn` [unspecified Water]
        it "when the number alone says which substance it is" $
            withFarm (\manager -> elsewhere manager byNumberAlone{nfCompartment = soil}) `shouldReturn` [unspecified Air, unspecified Water]
        it "when a flow of the same substance is held elsewhere than the method's line" $ withFarm $ \manager -> do
            create manager "FR" (toSoil "Ammonia")
            elsewhere manager byNumberAlone{nfCompartment = soil} `shouldReturn` [unspecified Air, unspecified Water]
        it "when it is held where nothing counts it" $ withFarm $ \manager -> do
            create manager "FR" byNumberAlone{nfCompartment = soil}
            elsewhere manager byNumberAlone{nfCompartment = soil} `shouldReturn` [unspecified Air, unspecified Water]
            -- Moved as it was asked, without its number, it would be a flow nothing knows.
            elsewhere manager (toSoil "Unnamed liquor") `shouldReturn` []
        it "when a synonym took the method's line to another flow" $ withFarm $ \manager -> do
            create manager "FR" (toWater "Caustic soda")
            elsewhere manager (toSoil "Spent lye") `shouldReturn` [unspecified Water]
        it "when the method knows it by a synonym only" $
            withFarm (\manager -> elsewhere manager (toSoil "Azane")) `shouldReturn` [unspecified Air]
        it "when only another sub-compartment of the same medium has a line" $
            withFarm (\manager -> elsewhere manager (toAir "Ammonia"){nfCompartment = Compartment Air (Just "indoor")}) `shouldReturn` [unspecified Air]
        it "when the line there is written for the process's place" $ withFarm $ \manager -> do
            elsewhereFrom "CH" manager (toSoil "Located gas") `shouldReturn` [unspecified Air]
            elsewhereFrom "FR" manager (toSoil "Located gas") `shouldReturn` []
        it "as if all those of the request moved together" $ withFarm $ \manager -> do
            let listed flows = map wouldCountIn . rights <$> ask manager "FR" flows
                fossil = (toSoil "Methane, fossil"){nfCas = Just methaneCas}
            -- The line to water goes to the one it names, and still to the other by its number.
            listed [toSoil "Ammoniacal liquor", byNumberAlone{nfCompartment = soil}] `shouldReturn` [[unspecified Water], [unspecified Air, unspecified Water]]
            scoringOnly manager [(factorOn "Methane, land transformation" "air" 3){mcfCAS = CasValid methaneCas}]
            listed [fossil] `shouldReturn` [[]]
            -- A name the registry does not know takes the line by its number, which lends it to no other substance.
            listed [fossil, fossil{nfName = "Unnamed gas"}] `shouldReturn` [[], [unspecified Air]]
        it "by the last number stated, when two entries are one flow" $ withFarm $ \manager -> do
            let stating cas = byNumberAlone{nfCompartment = soil, nfCas = Just cas}
                listed flows = map wouldCountIn . rights <$> ask manager "FR" flows
            listed [stating ammoniaCas, stating nitrogenCas] `shouldReturn` [[], []]
            listed [stating nitrogenCas, stating ammoniaCas] `shouldReturn` replicate 2 [unspecified Air, unspecified Water]
        it "but none when a category counts it already" $ withFarm $ \manager -> do
            answer <- announced manager "FR" (toAir "Azane"){nfCas = Just ammoniaCas}
            (null (counted answer), wouldCountIn answer) `shouldBe` (False, [])
        it "even once emissions named by the method are written" $ withFarm $ \manager -> do
            createAll manager "FR" [toAir "Ammonia", toWater "Ammoniacal liquor"]
            elsewhere manager byNumberAlone{nfCompartment = soil} `shouldReturn` [unspecified Air, unspecified Water]
        it "but none where the line of its number went to an imported flow named by the method" $ withFarm $ \manager -> do
            let carbonDioxideCas = casNumber "124-38-9"
            scoringOnly manager [(carbonDioxideIn "kg" 27){mcfCAS = CasValid carbonDioxideCas}]
            forM_ [toAir, toSoil] $ \to ->
                elsewhere manager (to "Unnamed gas"){nfCas = Just carbonDioxideCas} `shouldReturn` []
        it "but none where the factor is zero, by its name or its number" $ withFarm $ \manager ->
            forM_ [toSoil "Nitrogen", (toSoil "Unnamed gas"){nfCas = Just nitrogenCas}] $ \flow ->
                elsewhere manager flow `shouldReturn` []
        it "but none where its unit does not reach the factor's, by its name or its number" $ withFarm $ \manager ->
            forM_ [toSoil "Heavy gas", (toSoil "Unnamed gas"){nfCas = Just heavyCas}] $ \flow ->
                elsewhere manager flow `shouldReturn` []
        it "but none where the line of its number is for another substance" $ withFarm $ \manager -> do
            scoringOnly manager [(factorOn "Methane, land transformation" "air" 3){mcfCAS = CasValid methaneCas}]
            forM_ [toSoil, toAir] $ \to ->
                elsewhere manager (to "Methane, fossil"){nfCas = Just methaneCas} `shouldReturn` []
        it "but none where the line of its number is for a family of other names" $ withFarm $ \manager -> do
            scoringOnly manager [(factorOn "Solvent*" "air" 3){mcfCAS = CasValid heavyCas}]
            elsewhere manager (toSoil "Unnamed gas"){nfCas = Just heavyCas} `shouldReturn` []
        it "but none where the method takes it back" $ withFarm $ \manager -> do
            scoringOnly manager [(factorOn "Solvent" "air" 3){mcfCAS = CasValid heavyCas}, factorOn "!Unnamed gas" "air" 1]
            elsewhere manager (toSoil "Unnamed gas"){nfCas = Just heavyCas} `shouldReturn` []
            elsewhere manager (toSoil "Other gas"){nfCas = Just heavyCas} `shouldReturn` [unspecified Air]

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

    describe "in a category whose package measures it in kilobecquerels" $ do
        let radon unit = (toAir "Radon"){nfUnit = unit}
            countedWith = countedIn "kBq U235 eq"
            countedIn resultUnit lineUnit flow = withFarm $ \manager -> do
                let category = methodNamed 7 "Ionising radiation" resultUnit [(factorOn "Radon" "air" 0.5){mcfUnit = lineUnit}]
                atomically $ writeTVar (dmLoadedMethods manager) (M.singleton "examined" (collectionOf [category]){mcFlowUnits = FlowUnits (M.singleton UUID.nil (Just "kBq"))})
                map (map snd) <$> togetherThenScored manager "FR" [] [flow]
        forM_ [("as the unit of the result", "kBq U235 eq"), ("not at all", "")] $ \(howStated, lineUnit) ->
            describe ("with the unit of the factor stated " <> howStated) $ do
                it "counts in that unit" $ countedWith lineUnit (radon "kBq") `shouldReturn` [[0.5]]
                it "counts once converted to it" $ countedWith lineUnit (radon "Bq") `shouldReturn` [[0.0005]]
                it "does not count in kilograms" $ countedWith lineUnit (radon "kg") `shouldReturn` [[]]
        it "does not count in kilograms either once the unit of the result is written another way" $
            countedIn "kBq U-235 eq" "kBq U235 eq" (radon "kg") `shouldReturn` [[]]
        forM_ ["kBq U235 eq", "kg"] $ \resultUnit ->
            it ("counts in kilograms where a line added by hand is written per kilogram, the result being in " <> T.unpack resultUnit) $
                countedIn resultUnit "kg" (radon "kg") `shouldReturn` [[0.5]]

    it "answers with no collection when none is loaded" $ withFarm $ \manager -> do
        atomically $ writeTVar (dmLoadedMethods manager) M.empty
        (null . afCollections <$> announced manager "FR" (toAir "Ammonia")) `shouldReturn` True

    it "is refused as a whole for a collection that is not loaded" $ withFarm $ \manager -> do
        farm <- farmOf manager
        answer <- announceFlows manager farm Announcement{anFlows = [Right (toAir "Ammonia")], anPlace = Location "FR", anCollection = Just "absent"}
        void answer `shouldBe` Left (UnknownCollection "Method collection not loaded: absent")

    describe "leaves nothing behind" $ do
        it "in the caches of the database, nor in its scores" $ withFarm $ \manager -> do
            create manager "CH" heldGas
            before <- scores manager heldGas
            answer <- announced manager "CH" (toAir "Ammonia")
            fid <- case afFlow answer of
                Introduced flow -> pure (bfId flow)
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
            alone <- counted <$> announced manager "CH" byNumberAlone
            factors <- togetherThenScored manager "CH" [] [toWater "Ammoniacal liquor", byNumberAlone, toAir "Azane", heldGas, toAir "Unobtainium"]
            map null factors `shouldBe` [False, False, False, False, True]
            take 1 (drop 1 factors) `shouldBe` [alone]
        it "when a new one bears the name of the line a held one is counted by: both are" $ withFarm $ \manager -> do
            create manager "CH" byNumberAlone
            before <- scores manager byNumberAlone
            before `shouldNotBe` []
            factors <- togetherThenScored manager "CH" [byNumberAlone] [toWater "Ammoniacal liquor"]
            map releasedTwice factors `shouldBe` [before, before]
        it "when a new one bears the name of the line an imported one is counted by: both are" $ withFarm $ \manager -> do
            let carbonDioxideCas = CasValid (casNumber "124-38-9")
                numbered db = addFlowNameIndexToDatabase db{dbBioFlows = M.map (\f -> if bfName f == nfName heldGas then f{bfCAS = carbonDioxideCas} else f) (dbBioFlows db)}
            atomically $ do
                modifyTVar' (dmLoadedDbs manager) (M.adjust (\sample -> sample{ldDatabase = numbered (ldDatabase sample)}) "sample")
                writeTVar (dmFlowClosureCache manager) M.empty
                writeTVar (dmMergedFlowMetadataCache manager) M.empty
            scoringOnly manager [(factorOn "Carbonic gas" "air" 27){mcfCAS = carbonDioxideCas}]
            create manager "CH" heldGas
            factors <- togetherThenScored manager "CH" [heldGas] [toAir "Carbonic gas"]
            map (map snd) factors `shouldBe` [[27], [27]]
        it "when a wildcard line takes a new one: a held one its name does not cover stays without a factor" $ withFarm $ \manager -> do
            scoringOnly manager [factorOn "Ammon*" "air" 3]
            create manager "CH" (toAir "Azane")
            factors <- togetherThenScored manager "CH" [toAir "Azane"] [toAir "Ammonia"]
            map (map snd) factors `shouldBe` [[], [3]]
        it "when a line was written for a new one, by its identifier: a held one of its number stays without a factor" $ withFarm $ \manager -> do
            let numbered name = (toAir name){nfCas = Just methaneCas}
            scoringOnly manager [(factorOn "Solvent mix S" "air" 3){mcfFlowRef = authoredBioFlowUUID "Solvent mix S" (Compartment Air Nothing) "kg", mcfCAS = CasValid methaneCas}]
            create manager "CH" (numbered "Unnamed gas")
            factors <- togetherThenScored manager "CH" [numbered "Unnamed gas"] [numbered "Solvent mix S"]
            map (map snd) factors `shouldBe` [[], [3]]
        forM_ [("written once", Nothing), ("written by place", Just "CH")] $ \(howWritten, place) ->
            it ("when a new one no table names shares its number with a held one of another substance than the line's, " <> howWritten) $ withFarm $ \manager -> do
                let numbered name = (toAir name){nfCas = Just methaneCas}
                scoringOnly manager [(factorOn "Methane, land transformation" "air" 29.8){mcfCAS = CasValid methaneCas, mcfConsumerLocation = place}]
                create manager "CH" (numbered "Methane, fossil")
                factors <- togetherThenScored manager "CH" [numbered "Methane, fossil"] [numbered "Peat gas"]
                map (map snd) factors `shouldBe` [[], [29.8]]
        it "when two are one flow, only one of them stating its number" $ withFarm $ \manager -> do
            alone <- reaches <$> announced manager "CH" byNumberAlone
            let twice = [byNumberAlone, byNumberAlone{nfCas = Nothing}]
            forM_ [twice, reverse twice] $ \flows ->
                (map (fmap reaches) <$> ask manager "CH" flows) `shouldReturn` [Right alone, Right alone]
        it "when two are one flow, each stating a number: the last one stated" $ withFarm $ \manager -> do
            let given = [byNumberAlone{nfCas = Just nitrogenCas}, byNumberAlone]
            answers <- rights <$> ask manager "CH" given
            createAll manager "CH" (take 1 given)
            giveNumbers manager (drop 1 given)
            scored <- scores manager byNumberAlone
            scored `shouldNotBe` []
            map (releasedTwice . counted) answers `shouldBe` [scored, scored]
        it "when one held by a dependency only is counted by a factor in another unit" $ withFarm $ \manager -> do
            -- The farm's row for the kilogram is not the dependency's, which the flow names.
            let ownKilogram = Unit{unitId = UUID.fromWords 0x4b494c4f 0 0 0, unitName = "kg", unitSymbol = "kg", unitComment = ""}
                withOwn loaded = loaded{ldDatabase = (ldDatabase loaded){dbUnits = M.insert (unitId ownKilogram) ownKilogram (dbUnits (ldDatabase loaded))}}
            atomically $ modifyTVar' (dmLoadedDbs manager) (M.adjust withOwn "farm")
            scoringOnly manager [carbonDioxideIn "t" 27000]
            factors <- togetherThenScored manager "CH" [] [heldGas, toAir "Unobtainium"]
            map null factors `shouldBe` [False, True]
        it "when one of them is refused" $ withFarm $ \manager -> do
            answers <- ask manager "FR" [toAir "Ammonia", (toAir "Azane"){nfUnit = "kgg"}, toAir "Unobtainium"]
            map (either (const Nothing) (Just . counted)) answers `shouldBe` [Just [("Acidification", 3)], Nothing, Just []]

    it "answers nothing rather than say it counts in nothing when the tables were read without it" $ withFarm $ \manager -> do
        sampleGas <- heldFlow =<< announced manager "CH" heldGas
        let late = sampleGas{bfId = UUID.fromWords 0x4c415445 0 0 0, bfName = "Late gas"}
            withLate loaded = loaded{ldDatabase = (ldDatabase loaded){dbBioFlows = M.insert (bfId late) late (dbBioFlows (ldDatabase loaded))}}
        -- The caches as they stand when a database changes between the reading that finds the flow and theirs.
        atomically $ modifyTVar' (dmLoadedDbs manager) (M.adjust withLate "sample")
        farm <- farmOf manager
        let whyNot = "the loaded databases changed while \"Late gas\" was looked up, so the impact categories were read without it; ask again"
        answer <- announceFlows manager farm Announcement{anFlows = map Right [heldGas{nfName = "Late gas"}, heldGas], anPlace = Location "CH", anCollection = Nothing}
        void answer `shouldBe` Left (ChangedMeanwhile whyNot)
        (status, body) <- posted manager "farm" ["flows" .= [stated "Late gas" "air" ["subCompartment" .= ("unspecified" :: Text)]]]
        (status, T.decodeUtf8 (BSL.toStrict body)) `shouldBe` (409, whyNot)

    describe "is asked about over HTTP" $ do
        let answers flows = object ["flows" .= flows]
            new fields = object ["status" .= ("new" :: Text), examinedWith fields]
            refused why = object ["status" .= ("refused" :: Text), "why" .= (why :: Text)]
            notPerMJ = object ["methodId" .= methodId energy, "method" .= methodName energy, "why" .= ("The factor is written per MJ, which does not measure the same thing as this flow's kg. The engine refuses to convert between them, so the flow adds nothing to the score." :: Text)]
            named method = object ["methodId" .= methodId method, "method" .= methodName method]
            nowhereIn fields = object (["methodId" .= methodId scarcity, "method" .= methodName scarcity] <> fields)
            ammonia = stated "Ammonia" "air" []
            refusal (status, body) = (status, T.decodeUtf8 (BSL.toStrict body))

        it "with every field of what each collection makes of it" $ withFarm $ \manager -> do
            let from place = answered manager (["flows" .= [stated "Fossil gas" "air" [], stated "Nitrogen" "air" [], stated "Nickel" "soil" []]] <> place)
                fossilAt place =
                    answers
                        [ new ["counts" .= [countedBy climate 27], "cannotConvert" .= [notPerMJ], "noFactorHere" .= [nowhereIn place]]
                        , new ["countsAsZero" .= [named acidification]]
                        , new ["wouldCountIn" .= [object ["compartment" .= ("water" :: Text), "subCompartment" .= ("unspecified" :: Text)]]]
                        ]
            from ["location" .= ("FR" :: Text)] `shouldReturn` fossilAt ["place" .= ("FR" :: Text)]
            from [] `shouldReturn` fossilAt []

        it "naming the compartment alone when the method gives no other" $ withFarm $ \manager -> do
            scoringOnly manager [(factorOn "Nickel" "water" 4){mcfCompartment = Just (Method.Compartment "water" "" "")}]
            answered manager ["flows" .= [stated "Nickel" "soil" []]]
                `shouldReturn` answers [new ["wouldCountIn" .= [object ["compartment" .= ("water" :: Text)]]]]

        it "with the flow already held, by its identifier" $ withFarm $ \manager -> do
            sampleGas <- heldFlow =<< announced manager "CH" heldGas
            answered manager ["flows" .= [stated "Carbon dioxide, fossil" "air" ["subCompartment" .= ("unspecified" :: Text)]], "location" .= ("CH" :: Text), "collection" .= ("examined" :: Text)]
                `shouldReturn` answers
                    [object ["status" .= ("held" :: Text), "flowId" .= bfId sampleGas, examinedWith ["counts" .= [countedBy climate 27, countedBy scarcity 5], "cannotConvert" .= [notPerMJ]]]]

        it "by the CAS number it states, none when it is blank" $ withFarm $ \manager -> do
            let numbered cas = answered manager ["flows" .= [stated "Unnamed liquor" "water" ["cas" .= (cas :: Text)]]]
            numbered "7664-41-7" `shouldReturn` answers [new ["counts" .= [countedBy acidification 2]]]
            numbered " " `shouldReturn` answers [new []]

        it "each refusal in the place of its emission, the others answered" $ withFarm $ \manager ->
            answered
                manager
                [ "flows"
                    .= [ stated "Ammonia" "air" ["cas" .= ("7664-41-8" :: Text)]
                       , ammonia
                       , stated "Ammonia" "the moon" []
                       , object ["name" .= ("Ammonia" :: Text), "compartment" .= ("air" :: Text), "unit" .= ("kgg" :: Text)]
                       , stated "Unobtainium" "air" []
                       ]
                ]
                `shouldReturn` answers
                    [ refused "\"7664-41-8\" is not a CAS registry number: its check digit should be 7"
                    , new ["counts" .= [countedBy acidification 3]]
                    , refused "unknown compartment medium \"the moon\" (expected one of: air, water, soil, natural resource, inventory indicator, economic, waste, social, immaterial emission)"
                    , refused "unknown unit \"kgg\" for flow \"Ammonia\""
                    , new []
                    ]

        it "and refused as a whole, with the reason" $ withFarm $ \manager -> do
            (refusal <$> posted manager "nowhere" ["flows" .= [ammonia]]) `shouldReturn` (404, "Database not loaded: nowhere")
            (refusal <$> posted manager "farm" ["flows" .= [ammonia], "collection" .= ("absent" :: Text)]) `shouldReturn` (400, "Method collection not loaded: absent")
            (refusal <$> posted manager "farm" ["flows" .= ([] :: [Value])]) `shouldReturn` (400, "No emission or resource to look up: flows is empty.")
            (fst <$> posted manager "farm" ["flows" .= [stated "Ammonia" "air" ["subcompartment" .= ("indoor" :: Text)]]]) `shouldReturn` 400

-- | The flow a database already holds, when the answer is about one.
heldFlow :: AnnouncedFlow -> IO BiosphereFlow
heldFlow answer = case afFlow answer of
    Held found -> pure (fbFlow found)
    Introduced _ -> fail "announced as a new flow"

-- | The answer is the held flow, with the factors the database's own flow has.
isHeldAs :: DatabaseManager -> AnnouncedFlow -> Expectation
isHeldAs manager answer = case afFlow answer of
    Introduced _ -> expectationFailure "announced as a new flow"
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
