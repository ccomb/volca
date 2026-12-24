{-# LANGUAGE OverloadedStrings #-}

-- | An openLCA package read into a database, checked on the inventories it computes.
module OlcaSchemaParserSpec (spec) where

import Control.Monad (forM_)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.UUID as UUID
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Database (buildDatabaseWithMatrices)
import qualified Expr
import Matrix (computeInventoryMatrix)
import OlcaPackageFixture
import OlcaSchema.Package
import qualified OlcaSchema.Package as P
import OlcaSchema.Parser
import Types hiding (Parameter (Parameter))
import qualified Types
import UnitConversion (defaultUnitConfig)

readFixture :: IO Package
readFixture = withSystemTempDirectory "olca-package" $ \dir -> do
    writePackage dir
    readPackage dir >>= either (fail . T.unpack) pure

built :: Package -> IO Built
built = either (fail . T.unpack) pure . buildDatabase defaultUnitConfig ReadDeclared

matrices :: Built -> IO Database
matrices b = buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) (builtDatabase b) >>= either (fail . T.unpack) pure

loaded :: IO (Built, Database)
loaded = do
    b <- built =<< readFixture
    db <- matrices b
    pure (b, db)

inventoryOf :: Database -> UUID -> UUID -> IO (M.Map UUID Double)
inventoryOf db process product = case M.lookup (process, product) (dbProcessIdLookup db) of
    Nothing -> fail ("no process " <> show (process, product))
    Just pid -> computeInventoryMatrix db pid >>= either (fail . T.unpack) pure

-- | The non-zero flows of an inventory are these, each within rounding of its amount.
carriesOnly :: M.Map UUID Double -> [(UUID, Double)] -> Expectation
carriesOnly inventory expected = do
    sort (M.keys (M.filter (/= 0) inventory)) `shouldBe` sort (map fst expected)
    forM_ expected $ \(flow, amount) ->
        (UUID.toString flow, M.findWithDefault 0 flow inventory)
            `shouldSatisfy` (\(_, got) -> abs (got - amount) <= 1e-9 * max 1 (abs amount))

-- | A parameter's value at the dataset's defaults, where it has one.
parameterValue :: Types.Parameter -> Maybe Double
parameterValue p = case parameterDefinition p of
    InputParameter v _ -> Just v
    CalculatedParameter _ v -> v

-- | An exchange of one process as read, by its flow.
exchangeOf :: Built -> UUID -> UUID -> UUID -> Maybe Exchange
exchangeOf b process product flow = case M.lookup (process, product) (sdbActivities (builtDatabase b)) of
    Nothing -> Nothing
    Just act -> case filter ((== flow) . exchangeFlowId) (exchanges act) of
        [ex] -> Just ex
        _ -> Nothing

-- | The package with one process changed.
editing :: UUID -> (Process -> Process) -> Package -> Package
editing process change pkg = pkg{pkProcesses = map (\p -> if prId p == process then change p else p) (pkProcesses pkg)}

-- | A process as openLCA writes its documentation: a version nobody set, a date that is none, and how complete its flows are.
documentedProcess :: BL.ByteString
documentedProcess =
    "{\"@id\": \"00000000-0000-0000-0000-0000000003e7\", \"name\": \"documented\", \"version\": \"00.00.000\", \"lastChange\": \"2020-05-06T07:08:09.123Z\", \"processDocumentation\": {\"technologyDescription\": \"Average.\", \"timeDescription\": \"As measured.\", \"validFrom\": \"2012\", \"validUntil\": \"2015\", \"creationDate\": \"last spring\", \"intendedApplication\": \"Teaching.\", \"useAdvice\": \" \", \"isCopyrightProtected\": false, \"sources\": [], \"flowCompleteness\": [{\"aspect\": \"Climate change\", \"value\": \"All flows.\"}]}}"

spec :: Spec
spec = beforeAll loaded $ describe "an openLCA package read into a database" $ do
    it "converts units and other flow properties, and links a default provider" $ \(_, db) -> do
        inv <- inventoryOf db steelA steelF
        inv `carriesOnly` [(co2F, 0.46305), (oreF, 0.018), (zincF, 5.0e-5)]

    it "computes a waste treatment per unit treated, as openLCA does" $ \(_, db) -> do
        inv <- inventoryOf db slagD slagF
        inv `carriesOnly` [(co2F, 0.025), (zincF, 0.001)]

    it "prefers an aggregated producer when an input names none" $ \(b, _) ->
        (exchangeOf b slagD slagF electricityF >>= exchangeActivityLinkId) `shouldBe` Just elecB2

    it "splits a process on its physical factors" $ \(_, db) -> do
        heat <- inventoryOf db cogenF heatF
        power <- inventoryOf db cogenF powerF
        heat `carriesOnly` [(co2F, 0.303), (oreF, 0.03)]
        power `carriesOnly` [(co2F, 0.404), (oreF, 0.04)]

    it "splits a process on its causal factors, an exchange with none kept whole" $ \(_, db) -> do
        heat <- inventoryOf db cogenG heatF
        power <- inventoryOf db cogenG powerF
        heat `carriesOnly` [(co2F, 0.4525), (oreF, 0.025)]
        power `carriesOnly` [(co2F, 0.11), (oreF, 0.1)]

    it "marks the products of a causal division as divided line by line, those of a physical one by their share" $ \(b, _) -> do
        (exchangeOf b cogenG heatF heatF >>= exchangeProductShare) `shouldBe` Just ShareByLine
        (exchangeOf b cogenF heatF heatF >>= exchangeDeclaredShare) `shouldSatisfy` maybe False ((> 0) . dsPercent)

    it "applies a causal factor naming no product to none, and says so" $ \(b, _) ->
        [what | StrayFactor what <- builtNotices b] `shouldBe` ["cogeneration, causal"]

    it "gives every product the whole inventory when the process names no method, and says so" $ \(b, db) -> do
        heat <- inventoryOf db boilerH heatF
        ash <- inventoryOf db boilerH ashF
        heat `carriesOnly` [(co2F, 0.052), (oreF, 0.02)]
        ash `carriesOnly` [(co2F, 2.6), (oreF, 1.0)]
        [n | n@(WithoutFactor _) <- builtNotices b] `shouldBe` [WithoutFactor "boiler"]

    it "credits an avoided product to its provider" $ \(_, db) -> do
        inv <- inventoryOf db recyclingI recycledF
        inv `carriesOnly` [(co2F, -0.11944), (oreF, -0.0044), (zincF, -4.0e-5)]

    it "computes amounts from formulas and parameters, keeping the stored amount where one cannot be read" $ \(_, db) -> do
        inv <- inventoryOf db formulasJ widgetF
        inv `carriesOnly` [(co2F, 0.85), (oreF, 0.06), (zincF, 0.001)]

    it "says which formulas disagree with the file and which could not be read" $ \(b, _) -> do
        [n | n@(Divergent _) <- builtNotices b] `shouldSatisfy` ((== 1) . length)
        [what | Unevaluable what <- builtNotices b] `shouldSatisfy` any (T.isInfixOf "random")
        fmap fcDivergent (activityFormulaCheck =<< M.lookup (formulasJ, widgetF) (sdbActivities (builtDatabase b))) `shouldBe` Just 1

    it "leaves an input no process produces cut off, and counts it" $ \(b, _) -> do
        (exchangeOf b formulasJ widgetF landF >>= exchangeActivityLinkId) `shouldBe` Nothing
        [what | CutOff what <- builtNotices b] `shouldBe` ["widget assembly · land occupation"]

    it "breaks a tie between producers by identifier, and reports it" $ \(b, db) -> do
        inv <- inventoryOf db tieL thingF
        inv `carriesOnly` [(co2F, 1)]
        [what | Tied what <- builtNotices b] `shouldBe` ["thing making · tie"]

    it "nets an elementary flow met on both sides, signed by its kind as openLCA nets it" $ \(_, db) -> do
        inv <- inventoryOf db sortingM sortedF
        -- Ore 1 taken, 0.25 returned; CO2 1 emitted, 0.4 captured; the unplaced service counts as an emission, so taking it is negative.
        inv `carriesOnly` [(oreF, 0.75), (co2F, 0.6), (serviceF, -0.3)]

    it "says each kind of notice once, counted, its first ten named in the order met" $ \_ ->
        describeNotices ([CutOff (T.pack (show i)) | i <- [1 .. 12 :: Int]] <> [Tied "x"])
            `shouldBe` [ "1 inputs had several producers; the first by identifier was linked:\n  x"
                       , "12 inputs have no producer in the package and stay cut off:" <> foldMap (\i -> "\n  " <> T.pack (show i)) [1 .. 10 :: Int]
                       ]

    it "adds up a product a process lists on two lines, as openLCA does" $ \(_, db) -> do
        inv <- inventoryOf db pairN pairF
        inv `carriesOnly` [(oreF, 0.5)]

    it "keeps causal factors on their lines once a product's two lines are merged" $ \_ -> do
        pkg <- readFixture
        -- Heat's 2 MJ on two lines: merging drops the second, so every later line moves up one place.
        let halved x = x{rxAmount = 1}
            twice p = case prExchanges p of
                heat : rest -> p{prExchanges = halved heat : (halved heat){rxInternalId = 99, rxReference = False} : rest}
                [] -> p
        db <- matrices =<< built (editing cogenG twice pkg)
        heat <- inventoryOf db cogenG heatF
        power <- inventoryOf db cogenG powerF
        heat `carriesOnly` [(co2F, 0.4525), (oreF, 0.025)]
        power `carriesOnly` [(co2F, 0.11), (oreF, 0.1)]

    it "evaluates a global calculated parameter among the globals, whatever a process redefines" $ \_ -> do
        pkg <- readFixture
        let globals = [Parameter "base" (InputValue 1) "" Nothing, Parameter "doubled" (Calculated "base * 2" 2) "" Nothing]
            uses p = p{prParameters = Parameter "base" (InputValue 5) "" Nothing : prParameters p, prExchanges = map (\x -> if rxFlow x == co2F then x{rxFormula = Just "doubled", rxAmount = 2} else x) (prExchanges p)}
        b <- built (editing steelA uses pkg{pkGlobals = globals <> pkGlobals pkg})
        [what | Divergent what <- builtNotices b, "steel production" `T.isPrefixOf` what] `shouldBe` []

    it "reads the distribution a line states, moved onto its amount, and names the one that does not spread it" $ \_ -> do
        pkg <- readFixture
        let spreading stated p = p{prExchanges = map (\x -> if rxFlow x == co2F then x{rxAmount = 2, rxFormula = Nothing, rxSpread = Right (Just stated)} else x) (prExchanges p)}
        centred <- built (editing steelA (spreading (Lognormal 2 1.5)) pkg)
        (spreadAt 2 . exchangeSpread =<< exchangeOf centred steelA steelF co2F) `shouldBe` Just (Lognormal 2 1.5)
        offCentre <- built (editing steelA (spreading (Lognormal 3 1.5)) pkg)
        (spreadAt 2 . exchangeSpread =<< exchangeOf offCentre steelA steelF co2F) `shouldBe` Just (Lognormal 2 1.5)
        outside <- built (editing steelA (spreading (Triangular 3 1 4)) pkg)
        (exchangeSpread =<< exchangeOf outside steelA steelF co2F) `shouldBe` Nothing
        [what | SpreadUnread what <- builtNotices outside] `shouldSatisfy` any ("steel production" `T.isPrefixOf`)

    it "keeps the parameter sets of the product systems as scenarios, named by system and set" $ \(b, _) ->
        fst (shippedScenarios (sdbProductSystems (builtDatabase b)))
            `shouldBe` M.fromList [("Widgets: Baseline", [ScenarioValue Nothing "leak_method" 1, ScenarioValue (Just formulasJ) "a" 3])]

    it "keeps each product system's reference row and target in its flow's unit, and every set as read" $ \(b, _) ->
        [(systemName s, systemReference s, systemTarget s, map parameterSetName (systemSets s)) | s <- sdbProductSystems (builtDatabase b)]
            `shouldBe` [ ("Widgets", Just (ProcessRef formulasJ widgetF), 2, ["Baseline", "High", "Method only", "Empty"])
                       , ("Widgets", Just (ProcessRef formulasJ widgetF), 500, ["High"])
                       , ("Lost line", Nothing, 1, [])
                       , ("Wrong unit", Nothing, 1, [])
                       , ("No process", Nothing, 1, [])
                       ]

    it "says which product systems have a reference it cannot tell, and why" $ \(b, _) ->
        [what | Unreferenced what <- builtNotices b]
            `shouldBe` [ "Lost line: its reference line 9 is not a line of process " <> UUID.toText formulasJ
                       , "Wrong unit: its target unit has no factor to the reference flow's unit"
                       , "No process: it names a process the package does not hold: " <> UUID.toText (UUID.fromWords 0 0 0 506)
                       ]

    it "leaves out two sets of one name, a set of nothing the engine reads, and the values it does not read, and says so" $ \(b, _) -> do
        [what | ScenarioLeftOut what <- builtNotices b]
            `shouldBe` ["Widgets: High: 2 parameter sets of this name", "Widgets: Method only: sets no parameter the engine reads"]
        [what | ValueLeftOut what <- builtNotices b]
            `shouldBe` [ "Widgets: Baseline · cf, an impact category's parameter"
                       , "Widgets: Method only · cf, an impact category's parameter"
                       , "Widgets: Method only · m, a parameter of a ImpactMethod"
                       ]

    it "keeps the package's global parameters on the database, not on each process" $ \_ -> do
        pkg <- readFixture
        b <- built pkg{pkGlobals = [Parameter "base" (InputValue 1) "" Nothing, Parameter "doubled" (Calculated "base * 2" 2) "Twice the base" Nothing] <> pkGlobals pkg}
        M.lookup "doubled" (sdbParameters (builtDatabase b)) `shouldBe` Just (Types.Parameter (CalculatedParameter "base * 2" (Just 2)) Nothing "Twice the base")
        parameterDefinition <$> M.lookup "leak_method" (sdbParameters (builtDatabase b)) `shouldBe` Just (InputParameter 1 Nothing)
        concatMap (M.keys . activityParameters) (M.elems (sdbActivities (builtDatabase b))) `shouldBe` ["a", "b", "c", "d"]

    it "keeps the formulas that give their line's amount, and only those" $ \(b, _) -> do
        let values = M.mapMaybe parameterValue
            checked =
                [ Expr.evaluate Expr.Volca (values (activityParameters act) <> values (sdbParameters (builtDatabase b))) (efText f)
                    `shouldSatisfy` either (const False) (Expr.agrees (exchangeAmount e))
                | act <- M.elems (sdbActivities (builtDatabase b))
                , e <- exchanges act
                , Just f <- [exchangeFormula e]
                ]
        -- Of the widget's four formulas, the one that draws a random number gives no amount to keep.
        length checked `shouldBe` 3
        sequence_ checked
        (exchangeFormula =<< exchangeOf b formulasJ widgetF co2F) `shouldBe` Just (ExchangeFormula Nothing "b / 10")
        (exchangeFormula =<< exchangeOf b formulasJ widgetF zincF) `shouldBe` Nothing

    it "writes a line's formula in its flow's reference unit and with the sign the engine gives the line" $ \_ -> do
        pkg <- readFixture
        -- Ore returned, 0.25 kg stated in tonnes: the engine counts it as -0.25 kg taken.
        let returned x = if rxFlow x == oreF && rxSide x == Produced then x{rxUnit = tU, rxAmount = 0.00025, rxFormula = Just "1 / 4000"} else x
        b <- built (editing sortingM (\p -> p{prExchanges = map returned (prExchanges p)}) pkg)
        let formulas = [(exchangeAmount e, efText f) | Just act <- [M.lookup (sortingM, sortedF) (sdbActivities (builtDatabase b))], e <- exchanges act, Just f <- [exchangeFormula e]]
        formulas `shouldBe` [(-0.25, "1 / 4000 * 1000 * -1")]
        map (Expr.evaluate Expr.Volca M.empty . snd) formulas `shouldBe` [Right (-0.25)]

    it "keeps no formula that gives no finite number" $ \_ -> do
        pkg <- readFixture
        let dividing p = p{prParameters = Parameter "zero" (InputValue 0) "" Nothing : prParameters p, prExchanges = map (\x -> if rxFlow x == co2F then x{rxFormula = Just "1 / zero"} else x) (prExchanges p)}
        b <- built (editing steelA dividing pkg)
        (exchangeFormula =<< exchangeOf b steelA steelF co2F) `shouldBe` Nothing

    it "leaves no formula on a product it adds up from two lines" $ \_ -> do
        pkg <- readFixture
        let both p = p{prExchanges = map (\x -> if rxFlow x == pairF then x{rxFormula = Just "0.5 * 2"} else x) (prExchanges p)}
        b <- built (editing pairN both pkg)
        (exchangeFormula =<< exchangeOf b pairN pairF pairF) `shouldBe` Nothing

    it "places elementary flows in their compartment, and counts those it cannot place" $ \(b, _) -> do
        let compartment fid = bfCompartment =<< M.lookup fid (sdbBioFlows (builtDatabase b))
        compartment co2F `shouldBe` Just (Compartment Air Nothing)
        compartment zincF `shouldBe` Just (Compartment Soil Nothing)
        compartment oreF `shouldBe` Just (Compartment NaturalResource (Just "ground"))
        compartment serviceF `shouldBe` Nothing
        [what | Unplaced what <- builtNotices b] `shouldBe` ["pollination"]

    it "places elementary flows filed under the plural categories a flow list imported from ILCD carries" $ \_ -> do
        pkg <- readFixture
        let filed f c = M.adjust (\x -> x{flCategory = c}) f
            plural = pkg{pkFlows = filed co2F "Elementary flows/Emissions/Emissions to air/Emissions to air, unspecified" (filed oreF "Elementary flows/Resources/Resources from ground" (pkFlows pkg))}
        b <- built plural
        let compartment fid = bfCompartment =<< M.lookup fid (sdbBioFlows (builtDatabase b))
        compartment co2F `shouldBe` Just (Compartment Air (Just "Emissions to air, unspecified"))
        compartment oreF `shouldBe` Just (Compartment NaturalResource (Just "Resources from ground"))

    it "refuses a line it cannot convert, naming every one" $ \_ -> do
        pkg <- readFixture
        -- CO2 is a mass flow; kWh is in the energy group.
        let wrong = editing steelA (\p -> p{prExchanges = map (\x -> if rxFlow x == co2F then x{rxUnit = kwhU} else x) (prExchanges p)}) pkg
        case buildDatabase defaultUnitConfig ReadDeclared wrong of
            Left why -> T.unpack why `shouldContain` "steel production · carbon dioxide"
            Right _ -> expectationFailure "loaded a line in a unit its flow has no conversion from"

    it "lists every line it cannot read, each under why" $ \_ -> do
        pkg <- readFixture
        let inEnergy x = if rxFlow x == co2F || rxFlow x == slagF then x{rxUnit = kwhU} else x
            unknown x = if rxFlow x == co2F then x{rxFlow = uid' 998} else x
            wrong = editing recyclingI (\p -> p{prExchanges = map unknown (prExchanges p)}) (editing steelA (\p -> p{prExchanges = map inEnergy (prExchanges p)}) pkg)
        case buildDatabase defaultUnitConfig ReadDeclared wrong of
            Left why -> do
                let said = T.unpack why
                said `shouldContain` "3 lines cannot be read"
                said `shouldContain` "1 name a flow the package does not carry:\n    steel recycling · 00000000-0000-0000-0000-0000000003e6"
                said `shouldContain` "2 are in a unit with no conversion to their flow's reference unit:"
                said `shouldContain` "steel production · carbon dioxide"
                said `shouldContain` "steel production · slag"
            Right _ -> expectationFailure "loaded lines it cannot read"

    it "uses an allocation factor's formula over the stored factor, and says they disagree" $ \_ -> do
        pkg <- readFixture
        -- Stored 0.6, computed 0.5: openLCA allocates by the formula.
        let disagreeing = editing cogenF (\p -> p{prFactors = map (\f -> if P.afMethod f == Physical && P.afProduct f == Just heatF then f{afFormula = Just "1 / 2"} else f) (prFactors p)}) pkg
        b <- built disagreeing
        [what | Divergent what <- builtNotices b, "cogeneration, physical" `T.isPrefixOf` what]
            `shouldBe` ["cogeneration, physical · heat · allocation factor 1 / 2: computes 0.5, the file stores 0.6"]
        db <- matrices b
        heat <- inventoryOf db cogenF heatF
        heat `carriesOnly` [(co2F, 0.2525), (oreF, 0.025)]

    it "lets a process parameter shadow a global one, case aside" $ \_ -> do
        pkg <- readFixture
        -- LEAK_METHOD = 2 sends b to its missing branch, which only the process's value can do.
        let shadowing = editing formulasJ (\p -> p{prParameters = Parameter "LEAK_METHOD" (InputValue 2) "" Nothing : prParameters p}) pkg
        b <- built shadowing
        [what | Unsettled what <- builtNotices b] `shouldBe` ["widget assembly · b: unknown variable missing_name"]

    it "reads what a process documents, and says which of it is not read" $ \_ -> do
        Right process <- pure (A.eitherDecode documentedProcess)
        b <- built . editing gasP (\p -> p{prDocumentation = prDocumentation process, prUnread = prUnread process}) =<< readFixture
        let [act] = [a | ((process', _), a) <- M.toList (sdbActivities (builtDatabase b)), process' == gasP]
        activityDocumentation act
            `shouldBe` [ DocSection "Technology" "Average."
                       , DocSection "Time period" "2012 - 2015 As measured."
                       , DocSection "Intended application" "Teaching."
                       ]
        activityEdition act `shouldBe` Edition (mkYear 2012) (mkYear 2015) Nothing
        activityDates act `shouldBe` noDates{datesLastRevised = Just (read "2020-05-06")}
        [n | n@(EditionUnread _) <- builtNotices b] `shouldBe` [EditionUnread "gas production: creationDate: unreadable date \"last spring\""]
        [n | n@(NotRead _) <- builtNotices b] `shouldBe` [NotRead Citations]

    it "says which allocation factor formulas could not be read, keeping the stored factor" $ \_ -> do
        pkg <- readFixture
        let unreadable = editing cogenF (\p -> p{prFactors = map (\f -> if P.afMethod f == Physical && P.afProduct f == Just heatF then f{afFormula = Just "unknown_name * 2"} else f) (prFactors p)}) pkg
        b <- built unreadable
        [what | Unevaluable what <- builtNotices b, "cogeneration, physical" `T.isPrefixOf` what]
            `shouldSatisfy` (\whats -> length whats == 1 && all (T.isInfixOf "heat · allocation factor unknown_name * 2") whats)
        db <- matrices b
        heat <- inventoryOf db cogenF heatF
        heat `carriesOnly` [(co2F, 0.303), (oreF, 0.03)]

    it "says a formula thirty times a tiny stored value disagrees with the file" $ \_ -> do
        pkg <- readFixture
        let tiny = editing cogenF (\p -> p{prFactors = map (\f -> if P.afMethod f == Physical && P.afProduct f == Just heatF then f{afValue = 1e-11, afFormula = Just "3e-10"} else f) (prFactors p)}) pkg
        b <- built tiny
        length [what | Divergent what <- builtNotices b, "cogeneration, physical" `T.isPrefixOf` what] `shouldBe` 1

    it "keeps a default provider the package does not hold" $ \_ -> do
        pkg <- readFixture
        let elsewhere = uid' 999
            moved = editing recyclingI (\p -> p{prExchanges = map (\x -> if rxSide x == Avoided then x{rxProvider = Just elsewhere} else x) (prExchanges p)}) pkg
        b <- built moved
        fmap exchangeSupplierClaim (exchangeOf b recyclingI recycledF steelF) `shouldBe` Just (ClaimById elsewhere)
        db <- matrices b
        inv <- inventoryOf db recyclingI recycledF
        -- The credit is gone: electricity's burden and the direct CO2 remain.
        inv `carriesOnly` [(co2F, 0.251), (oreF, 0.01)]
  where
    uid' :: Int -> UUID
    uid' n = UUID.fromWords 0 0 0 (fromIntegral n)
