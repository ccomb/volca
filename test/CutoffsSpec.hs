{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Which unsupplied product inputs a solution meets.

Each example solves a hand-built database and reads the cut-offs off the
solution. The expected amounts are worked out by hand from the matrix: a
process run at @x@ whose input is @a@ per reference amount @r@ asks @x * a / r@.
-}
module CutoffsSpec (spec) where

import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import API.Types (CutoffInput (..), WithheldCutoffs (..))
import Config (defaultConfig)
import Database (buildDatabaseWithMatrices)
import Database.Cutoffs (ChainRefusal (..), CheckedSolution, Cutoffs (..), GapIndex (..), checked, checkedCutoffs, checkedSolution, cutoffsReached, gapIndexIn, gapIndexOf, linkCheckIn, noCutoffs, refuses, refusesSomewhere)
import Database.Loader (GapReason (..), GapReport (..), gapReportForLoaded)
import Database.Manager (CachePolicy (..), clearMethodMappingCacheForDb, getGapIndex, initDatabaseManager)
import Database.RecipeFile (SupplierHome (..))
import Impact (LicencedSolution (..), WithheldPart (..), partitionByLicence)
import Service (ServiceError (ChainRefused))
import qualified Service.Aggregate as Agg
import qualified SharedSolver as SS
import TestHelpers (linkDatabases, mkActivity, mkDepLookupFromMap, mkSolverFromDb, mkTechFlow, reference, shippedGeographies, techInput, units)
import Types
import UnitConversion (defaultUnitConfig)

u :: String -> UUID
u suffix = read ("00000000-0000-0000-0000-0000000001" <> suffix)

rFlow, pFlow, mFlow, qFlow, nFlow, kFlow, wFlow :: UUID
rFlow = u "01"
pFlow = u "02"
mFlow = u "03"
qFlow = u "04"
nFlow = u "05"
kFlow = u "06"
wFlow = u "07"

actR, actP, actQ, actS, actW, absentAct :: UUID
actR = u "a1"
actP = u "a2"
actQ = u "a3"
actS = u "a4"
actW = u "a5"
absentAct = u "ff" -- named by a source identity, held by no database

-- | An input linked to the activity that produces it in the same database.
linkedTo :: UUID -> UUID -> Double -> Exchange
linkedTo act fid amount = (techInput fid amount){techActivityLinkId = Just act, techSupplierClaim = ClaimById act}

simple :: [((UUID, UUID), Activity)] -> SimpleDatabase
simple acts =
    SimpleDatabase
        { sdbActivities = M.fromList acts
        , sdbTechFlows =
            M.fromList
                [ (f, mkTechFlow f n)
                | (f, n) <- [(rFlow, "R"), (pFlow, "P"), (mFlow, "M"), (qFlow, "Q"), (nFlow, "N"), (kFlow, "K"), (wFlow, "W")]
                ]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = units
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

build :: SimpleDatabase -> IO Database
build sdb =
    buildDatabaseWithMatrices (BuildInputs defaultUnitConfig M.empty ReadDeclared []) sdb
        >>= either (fail . show) pure

{- | R takes 2 kg of P (internal) and 0.5 kg of M, P takes 3 kg of M, nobody
makes M. Q, off R's chain, takes 1 kg of N, which nobody makes either.
-}
mainDb :: IO Database
mainDb =
    build $
        simple
            [ ((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo actP pFlow 2, techInput mFlow 0.5])
            , ((actP, pFlow), mkActivity "P" [reference pFlow, techInput mFlow 3])
            , ((actQ, qFlow), mkActivity "Q" [reference qFlow, techInput nFlow 1])
            ]

{- | A dairy kept whole, 10 kg of P at 60 % and 2 kg of M at 40 % from 5 kg
of K that S makes; R buys P, its reference, Q buys the cream M given, W buys
Q.
-}
dairyDb :: Double -> IO Database
dairyDb cream =
    build $
        simple
            [ ((actP, pFlow), mkActivity "dairy" [(reference pFlow){techAmount = 10, techShare = shareOf 60}, (reference mFlow){techRole = Coproduct, techAmount = 2, techShare = shareOf 40}, linkedTo actS kFlow 5])
            , ((actS, kFlow), mkActivity "S" [reference kFlow])
            , ((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo actP pFlow 1])
            , ((actQ, qFlow), mkActivity "Q" [reference qFlow, linkedTo actP mFlow cream])
            , ((actW, wFlow), mkActivity "W" [reference wFlow, linkedTo actQ qFlow 1])
            ]

shareOf :: Double -> Maybe ProductShare
shareOf p = Just (ShareDeclared (DeclaredShare p Nothing Nothing))

-- | Solve one unit of a process; the databases listed are its dependencies.
solve :: [(Text, Database)] -> Text -> Database -> (UUID, UUID) -> IO SS.CrossDBSolution
solve deps name db key = do
    depSolvers <- traverse (\(n, d) -> (,) n . (,) d <$> mkSolverFromDb d n) deps
    solver <- mkSolverFromDb db name
    pid <- maybe (fail "no such process") pure (M.lookup key (dbProcessIdLookup db))
    SS.computeInventoryMatrixWithDepsCached defaultUnitConfig (mkDepLookupFromMap (M.fromList depSolvers)) db name solver pid
        >>= either (fail . show) pure

shown :: SS.CrossDBSolution -> LicencedSolution
shown sol = LicencedSolution{lsWhole = asChecked sol, lsShown = asChecked sol, lsWithheld = []}

-- | A solution taken as checked, against indexes holding no gap: what the licence split is handed.
asChecked :: SS.CrossDBSolution -> CheckedSolution
asChecked = either (error . show) id . checked (const noGap) S.empty

noGap :: GapIndex
noGap = GapIndex False M.empty M.empty M.empty

-- | The index of every database of the example, scanned as the cache would.
indexIn :: [(Text, Database)] -> Text -> GapIndex
indexIn dbs name = maybe noGap gapIndexOf (lookup name dbs)

noNameMatch :: NE.NonEmpty BlockerReason
noNameMatch = NE.singleton (BlockerReason "no_name_match" Nothing)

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
        , -- In these databases, which declare no dependency, an identity nobody ships is a cut-off of their own.
          ciRefusing = any ((/= "dangling_source_identity") . brReason) reasons
        }

-- | A link from R's input of M to the producer of M in another database.
linkM :: Database -> Database -> Database
linkM consumer supplier =
    let linked = linkDatabases consumer supplier "supplier" 0.5
     in linked{dbCrossDBLinks = map (\l -> l{cdlConsumerFlowId = mFlow, cdlExchangeUnit = "kg", cdlFlowName = "M"}) (dbCrossDBLinks linked)}

{- | The cut-offs a solution reaches, each withheld dependency counted, with
the amounts rounded to a billionth, so a sum the solver carries to the last
bit compares with the one worked out by hand.
-}
metBy :: (Text -> GapIndex) -> LicencedSolution -> Cutoffs
metBy indexOf sol =
    let met = cutoffsReached indexOf (S.fromList (map wpDatabase (lsWithheld sol))) (NE.toList (SS.csScalings (checkedSolution (lsWhole sol))))
     in met{cutoffShown = map (\c -> c{ciAmount = fromIntegral (round (ciAmount c * 1e9) :: Integer) / 1e9}) (cutoffShown met)}

spec :: Spec
spec = do
    describe "cutoffsReached" $ do
        it "sums an unsupplied product over every process of the chain that asks for it" $ do
            -- x_R = 1, x_P = 2: R asks 1 × 0.5 of M, P asks 2 × 3, together 6.5 by two processes.
            db <- mainDb
            sol <- solve [] "main" db (actR, rFlow)
            metBy (indexIn [("main", db)]) (shown sol)
                `shouldBe` Cutoffs [cutoff "main" "M" 6.5 2 noNameMatch] [] []

        it "keeps apart one product named from two absent suppliers, as the gap report does" $ do
            -- R asks 1 kg of M of mill A and 2 kg of M of mill B; neither mill is loaded.
            let fromMill mill amount = (techInput mFlow amount){techSupplierClaim = ClaimByName mill}
            db <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, fromMill "mill A" 1, fromMill "mill B" 2])])
            sol <- solve [] "main" db (actR, rFlow)
            map (\c -> (ciSupplier c, ciAmount c)) (cutoffShown (metBy (indexIn [("main", db)]) (shown sol)))
                `shouldBe` [(Just "mill B", 2), (Just "mill A", 1)]
            length (grGaps (gapReportForLoaded "main" db)) `shouldBe` 2

        it "leaves out a process the chain does not run" $ do
            -- Solving R scales Q by 0, so N is absent; solving Q gives x_Q = 1 and N at 1 × 1.
            db <- mainDb
            fromR <- solve [] "main" db (actR, rFlow)
            fromQ <- solve [] "main" db (actQ, qFlow)
            map ciProduct (cutoffShown (metBy (indexIn [("main", db)]) (shown fromR))) `shouldBe` ["M"]
            cutoffShown (metBy (indexIn [("main", db)]) (shown fromQ)) `shouldBe` [cutoff "main" "N" 1 1 noNameMatch]

        it "does not count an input another database supplies" $ do
            -- R's 0.5 kg of M goes to S in the dependency, which needs nothing.
            supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
            let linked = linkM consumer supplier
                dbs = [("consumer", linked), ("supplier", supplier)]
            sol <- solve [("supplier", supplier)] "consumer" linked (actR, rFlow)
            metBy (indexIn dbs) (shown sol) `shouldBe` noCutoffs

        it "counts, without naming them, the cut-offs inside a dependency whose licence keeps its detail" $ do
            -- S runs at 0.5 and takes 1 kg of K, which nobody makes: one entry inside the supplier.
            supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow, techInput kFlow 1])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
            let linked = linkM consumer supplier
                dbs = [("consumer", linked), ("supplier", supplier)]
            sol <- solve [("supplier", supplier)] "consumer" linked (actR, rFlow)
            metBy (indexIn dbs) (shown sol)
                `shouldBe` Cutoffs [cutoff "supplier" "K" 0.5 1 noNameMatch] [] []
            metBy (indexIn dbs) (partitionByLicence M.empty (S.singleton "supplier") (asChecked sol))
                `shouldBe` Cutoffs [] [WithheldCutoffs "supplier" 1 1] []

        it "lists an input whose source identity no database holds" $ do
            db <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo absentAct mFlow 0.5])])
            sol <- solve [] "main" db (actR, rFlow)
            cutoffShown (metBy (indexIn [("main", db)]) (shown sol))
                `shouldBe` [cutoff "main" "M" 0.5 1 (NE.singleton (BlockerReason "dangling_source_identity" Nothing))]

        it "asks a positive amount of a waste treatment run as the root" $ do
            -- The reference is -1 kg, so x_W = -1 and the input asks -1 × 0.5 / -1 = +0.5.
            db <- build (simple [((actW, wFlow), mkActivity "W" [(reference wFlow){techAmount = -1}, techInput mFlow 0.5])])
            sol <- solve [] "main" db (actW, wFlow)
            map ciAmount (cutoffShown (metBy (indexIn [("main", db)]) (shown sol))) `shouldBe` [0.5]

        it "puts the largest demand first, whatever its sign" $ do
            -- x_R = 1: K at -3, N at 2, M at 0.5, ranked by size.
            db <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5, techInput nFlow 2, techInput kFlow (-3)])])
            sol <- solve [] "main" db (actR, rFlow)
            map (\c -> (ciProduct c, ciAmount c)) (cutoffShown (metBy (indexIn [("main", db)]) (shown sol)))
                `shouldBe` [("K", -3), ("N", 2), ("M", 0.5)]

        it "adds up a database the solution lists twice, counting its processes once" $ do
            -- The same entry twice: R and P each ask 6.5 in all, twice over, still two processes.
            db <- mainDb
            sol <- solve [] "main" db (actR, rFlow)
            let twice = sol{SS.csScalings = NE.head (SS.csScalings sol) NE.:| NE.toList (SS.csScalings sol)}
            metBy (indexIn [("main", db)]) (shown twice)
                `shouldBe` Cutoffs [cutoff "main" "M" 13 2 noNameMatch] [] []

        it "says nothing when every input is supplied" $ do
            db <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo actP pFlow 2]), ((actP, pFlow), mkActivity "P" [reference pFlow])])
            sol <- solve [] "main" db (actR, rFlow)
            metBy (indexIn [("main", db)]) (shown sol) `shouldBe` noCutoffs

    describe "refuses" $ do
        it "refuses an input a loadable database would supply" $
            refuses False (GapBlocked noNameMatch) `shouldBe` True
        it "serves a link the curator declined" $
            refuses True (GapBlocked (NE.singleton (BlockerReason "alias_declined" Nothing))) `shouldBe` False
        it "refuses a declined link beside another reason" $
            refuses False (GapBlocked (BlockerReason "alias_declined" Nothing NE.:| [BlockerReason "unit_incompatible" Nothing])) `shouldBe` True
        it "serves an identity nobody ships in a database that takes from no other" $
            refuses False GapDanglingIdentity `shouldBe` False
        it "refuses an identity nobody ships in a database that takes from another" $
            refuses True GapDanglingIdentity `shouldBe` True
        it "refuses a supplier that was recorded and is lost, in a database that takes from no other too" $
            [refuses takes (GapLostSupplier home) | takes <- [False, True], home <- [Here, In "background"]] `shouldBe` [True, True, True, True]
        it "serves a waste left without a treatment" $
            refuses True GapWasteInput `shouldBe` False

    describe "checked" $ do
        it "refuses a chain reaching an input no loaded database supplies, naming it" $ do
            db <- mainDb
            sol <- solve [] "main" db (actR, rFlow)
            either Just (const Nothing) (checked (indexIn [("main", db)]) S.empty sol)
                `shouldBe` Just (ReachesCutoffs 1 ["M"])

        it "serves a chain that does not reach the missing input" $ do
            -- Q needs N, which nobody makes; P alone, run from a database without Q, reaches nothing missing.
            db <- build (simple [((actP, pFlow), mkActivity "P" [reference pFlow]), ((actQ, qFlow), mkActivity "Q" [reference qFlow, techInput nFlow 1])])
            sol <- solve [] "main" db (actP, pFlow)
            fmap checkedCutoffs (checked (indexIn [("main", db)]) S.empty sol) `shouldBe` Right noCutoffs

        it "serves a cut-off the publisher made, and keeps naming it" $ do
            db <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo absentAct mFlow 0.5])])
            sol <- solve [] "main" db (actR, rFlow)
            fmap (map ciProduct . cutoffShown . checkedCutoffs) (checked (indexIn [("main", db)]) S.empty sol) `shouldBe` Right ["M"]

        it "refuses an identity nobody ships once the database declares a dependency" $ do
            db <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, linkedTo absentAct mFlow 0.5])])
            sol <- solve [] "main" db (actR, rFlow)
            let declaring = gapIndexIn (const Nothing) ["background"] db
            either Just (const Nothing) (checked (const declaring) S.empty sol) `shouldBe` Just (ReachesCutoffs 1 ["M"])
            refusesSomewhere declaring `shouldBe` True
            refusesSomewhere (gapIndexOf db) `shouldBe` False

        it "counts, without naming it, a refusing input inside a dependency whose licence keeps its detail" $ do
            supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow, techInput kFlow 1])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
            let linked = linkM consumer supplier
            sol <- solve [("supplier", supplier)] "consumer" linked (actR, rFlow)
            either Just (const Nothing) (checked (indexIn [("consumer", linked), ("supplier", supplier)]) (S.singleton "supplier") sol)
                `shouldBe` Just (ReachesCutoffs 1 [])

    describe "a process the allocation gate refused" $ do
        let refusal = either Just (const Nothing)
            named = \case
                Just ReachesUnallocated{crProcess = process} -> Just process
                Just ReachesCutoffs{} -> Nothing
                Nothing -> Nothing
            checkedIn db key = checked (indexIn [("main", db)]) S.empty <$> solve [] "main" db key

        it "refuses a chain buying the reference of a block kept whole, which has no column, naming it" $ do
            db <- dairyDb 1
            checkedIn db (actR, rFlow) >>= ((`shouldBe` Just (Just "dairy")) . named . refusal)

        it "refuses a chain buying a coproduct of a block kept whole, a line the matrix drops" $ do
            db <- dairyDb 1
            checkedIn db (actQ, qFlow) >>= ((`shouldBe` Just (Just "dairy")) . named . refusal)

        it "refuses a chain running a buyer further down" $ do
            db <- dairyDb 1
            checkedIn db (actW, wFlow) >>= ((`shouldBe` Just (Just "dairy")) . named . refusal)

        it "serves a chain upstream of the block" $ do
            db <- dairyDb 1
            checkedIn db (actS, kFlow) >>= ((`shouldBe` Nothing) . refusal)

        it "serves a buyer whose line takes none of the coproduct" $ do
            db <- dairyDb 0
            checkedIn db (actQ, qFlow) >>= ((`shouldBe` Nothing) . refusal)

        it "refuses a chain reaching such a block in a database it takes from" $ do
            supplier <- build (simple [((actP, pFlow), mkActivity "dairy" [(reference pFlow){techAmount = 10, techShare = shareOf 60}, (reference mFlow){techRole = Coproduct, techAmount = 2, techShare = shareOf 40}]), ((actS, kFlow), mkActivity "S" [reference kFlow])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow])])
            let linked = linkDatabases consumer supplier "supplier" 1
            sol <- solve [("supplier", supplier)] "consumer" linked (actR, rFlow)
            refusal (checked (indexIn [("consumer", linked), ("supplier", supplier)]) S.empty sol)
                `shouldBe` Just ReachesUnallocated{crProcess = Just "dairy", crDatabase = "supplier", crWhy = "2 product outputs kept whole by the allocation key this database was read under: a database derived from it under another key divides them"}

        it "refuses every aggregate that sums the chain, naming the block" $ do
            db <- dairyDb 1
            solver <- mkSolverFromDb db "main"
            pid <- maybe (fail "no such process") pure (M.lookup (actR, rFlow) (dbProcessIdLookup db))
            let summed scope =
                    Agg.aggregate defaultUnitConfig shippedGeographies (dbBioFlows db) (dbUnits db) db "main" solver (mkDepLookupFromMap M.empty) (\_ d -> pure (gapIndexOf d)) (processIdToText db pid) (Agg.emptyAggregateParams scope)
                refusedNaming = \case
                    Left (ChainRefused sentence) -> "\"dairy\"" `T.isInfixOf` sentence
                    _ -> False
            traverse (fmap refusedNaming . summed) [Agg.ScopeSupplyChain, Agg.ScopeBiosphere, Agg.ScopeConsumption] >>= (`shouldBe` [True, True, True])

        it "names no process of a database whose licence keeps its detail" $ do
            db <- dairyDb 1
            sol <- solve [] "main" db (actR, rFlow)
            named (refusal (checked (indexIn [("main", db)]) (S.singleton "main") sol)) `shouldBe` Just Nothing

    describe "a link to another database" $ do
        it "refuses the chain while the database it names is not loaded" $ do
            -- The link stays on the consumer, cached, while its supplier's database is gone: the solve counts it as zero.
            supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
            let linked = linkM consumer supplier
                alone = gapIndexIn (linkCheckIn (const Nothing)) [] linked
            sol <- solve [] "consumer" linked (actR, rFlow)
            map (\c -> (ciProduct c, ciAmount c, ciReasons c, ciRefusing c)) (cutoffShown (cutoffsReached (const alone) S.empty (NE.toList (SS.csScalings sol))))
                `shouldBe` [("M", 0.5, NE.singleton (BlockerReason "dependency_not_loaded" (Just "supplier")), True)]
            refusesSomewhere alone `shouldBe` True

        it "reads each link at the parameter values the chain was solved at" $ do
            -- The index is scanned at default values, where the link carries nothing; a parameter set gives it 0.5.
            supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
            let atValues = linkM consumer supplier
                atDefaults = atValues{dbCrossDBLinks = map (\l -> l{cdlCoefficient = 0}) (dbCrossDBLinks atValues)}
                indexOf = gapIndexIn (linkCheckIn (const Nothing)) []
                met index db = do
                    sol <- solve [] "consumer" db (actR, rFlow)
                    pure (map (\c -> (ciAmount c, ciRefusing c)) (cutoffShown (cutoffsReached (const index) S.empty (NE.toList (SS.csScalings sol)))))
            met (indexOf atDefaults) atValues `shouldReturn` [(0.5, True)]
            -- And the other way: a link a parameter set zeroes refuses nothing.
            met (indexOf atValues) atDefaults `shouldReturn` []

        it "refuses the chain when the database loaded lacks the supplier" $ do
            supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow])])
            other <- build (simple [((actQ, qFlow), mkActivity "Q" [reference qFlow])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
            let linked = linkM consumer supplier
                lacking = gapIndexIn (linkCheckIn (\n -> if n == "supplier" then Just other else Nothing)) [] linked
            sol <- solve [] "consumer" linked (actR, rFlow)
            map ciReasons (cutoffShown (cutoffsReached (const lacking) S.empty (NE.toList (SS.csScalings sol))))
                `shouldBe` [NE.singleton (BlockerReason "supplier_missing" (Just "supplier"))]

        it "is answered once the database that supplies it is loaded" $ do
            supplier <- build (simple [((actS, mFlow), mkActivity "S" [reference mFlow])])
            consumer <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5])])
            let linked = linkM consumer supplier
                loaded = gapIndexIn (linkCheckIn (\n -> if n == "supplier" then Just supplier else Nothing)) [] linked
            sol <- solve [("supplier", supplier)] "consumer" linked (actR, rFlow)
            refusesSomewhere loaded `shouldBe` False
            fmap checkedCutoffs (checked (\n -> if n == "consumer" then loaded else gapIndexOf supplier) S.empty sol) `shouldBe` Right noCutoffs

    describe "getGapIndex" $
        it "never serves one version's index to another version of the same database" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            before <- mainDb
            edited <- build (simple [((actR, rFlow), mkActivity "R" [reference rFlow, techInput mFlow 0.5, techInput kFlow 1])])
            gapIndexOf edited `shouldNotBe` gapIndexOf before
            getGapIndex manager "main" before `shouldReturn` gapIndexOf before
            -- A request still holding the old version writes its index after the edit's clear.
            clearMethodMappingCacheForDb manager "main"
            getGapIndex manager "main" before `shouldReturn` gapIndexOf before
            getGapIndex manager "main" edited `shouldReturn` gapIndexOf edited
            getGapIndex manager "main" edited `shouldReturn` gapIndexOf edited
            getGapIndex manager "main" before `shouldReturn` gapIndexOf before
