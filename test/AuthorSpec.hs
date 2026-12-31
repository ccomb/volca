{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Tests for authoring activities into an editable database
('Database.Author.validateAuthored', 'Database.Edit.insertActivities' and
'Database.Edit.replaceActivities').

Authoring is the strict counterpart of importing. Where the loader warns and
drops a row it cannot resolve, authoring refuses, so most of what follows is
one red case per refusal, plus the two properties that make repeated authoring
safe: identity is a function of what was written (author twice, get the same
key), and writing then deleting leaves the activity set it started from.
-}
module AuthorSpec (spec) where

import Control.Monad (forM_, void)
import Data.Bifunctor (first)
import Data.Either (fromLeft)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text, isInfixOf)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import SubstanceRegistry (Cas (..), readCas)
import Test.Hspec
import TestHelpers (insertActivity, insertKey)

import API.Types (ActivityForAPI (..), ExchangeWithUnit (..))
import API.Types.Authoring (FlowsEditRequest (..), SetCasAPI (..), SetSubcompartmentAPI (..), toFlowEdits)
import Database (buildDatabaseWithMatrices)
import Database.Author (
    AmountFrom (..),
    AtLeastTwo (..),
    AuthorContext (..),
    AuthoredActivity (..),
    AuthoredExchange (..),
    AuthoredLine (..),
    AuthoredPrice (..),
    AuthoredProduct (..),
    AuthoredProducts (..),
    ChosenLines (..),
    EditedActivity (..),
    ExchangeEdit (..),
    ExchangeSelector (..),
    FlowEdit (..),
    FlowRef (..),
    IdentityWords (..),
    Minted (..),
    ResolvedInsert (..),
    SharedProduct (..),
    SpreadEdit (..),
    StatedProduct (..),
    WithIdentity (..),
    amountsBeforeEach,
    applyExchangeEdits,
    authoredActivityUUID,
    authoredProductUUID,
    authoredProducts,
    describeSelector,
    editingContext,
    identityOf,
    lineSelector,
    nameAdded,
    nameChosen,
    oneProduct,
    spelledBy,
    validateAuthored,
    validateRecorded,
    withStatedUnits,
 )
import Database.Block (Row (..), rowActivity)
import Database.Rebuild (deleteActivities, insertActivities, replaceActivities)
import EcoSpold.Writer2 (checkEcoSpold2Exportable)
import Service (convertActivityForAPI)
import Types (
    Activity (..),
    AllocationProperty (..),
    BioDirection (..),
    BiosphereFlow (..),
    Block (..),
    BlockKey (..),
    BuildInputs (..),
    Compartment (..),
    Database (..),
    DeclaredShare (..),
    Exchange (..),
    ExchangeFormula (..),
    ExchangeLocation (..),
    ExchangeProperties (..),
    FileReading (..),
    LocationSource (..),
    Medium (..),
    NamedSubcompartment (..),
    Parameter (..),
    ParameterDefinition (..),
    Pedigree (..),
    Price (..),
    ProcessRef (..),
    ReferenceConvention (..),
    SimpleDatabase (..),
    SparseTriple (..),
    StatedAmount (..),
    SupplierClaim (..),
    TechRole (..),
    TechnosphereFlow (..),
    UUID,
    Uncertainty (..),
    Unit (..),
    WasteFlow (..),
    WasteRole (..),
    activityReferenceShare,
    dbActivityCount,
    exchangeAmount,
    exchangeComment,
    exchangeDeclaredShare,
    exchangeSpread,
    exchanges,
    findProcessId,
    getActivity,
    isTechnosphereExchange,
    noDates,
    noDocumentation,
    noEdition,
    noProperties,
    noQualityRating,
    packExchanges,
    processIdToText,
    processRefText,
    spreadAt,
    toSimpleDatabase,
 )
import UnitConversion (UnitConfig, buildFromCSV, defaultUnitConfig)
import WholeProcessFixture (byShares, driedPulp, factoryId, kitchen, molasses, molassesMade, perKilogram, pulpMade, sugarFactory, sugarMade, threeMade, whiteSugar, writtenFactory)

spec :: Spec
spec = do
    fixtureDb <- runIO buildFixture
    let failsWith = refusalOf fixtureDb
    describe "API.Types.Authoring.toFlowEdits" $
        it "takes a valid CAS number, and refuses a wrong one or none, saying why" $ do
            let asked flow cas = toFlowEdits (FlowsEditRequest [SetCasAPI flow cas] [] Nothing Nothing)
                flow = "00000000-0000-0000-0000-000000000001"
                refusal = fromLeft []
            either (const Nothing) (\edits -> Just [f | SetCas f _ <- edits]) (asked flow "0007446-09-5") `shouldBe` Just (maybe [] pure (UUID.fromText flow))
            map (length . refusal . asked flow) ["0", "7446-09-6", "", "7446095"] `shouldBe` [1, 1, 1, 1]
            refusal (asked "not-a-flow" "7446-09-5") `shouldBe` ["not a flow identifier: not-a-flow"]
    describe "API.Types.Authoring.toFlowEdits, a subcompartment" $
        it "takes a subcompartment, and refuses one that names the whole medium" $ do
            let asked place = toFlowEdits (FlowsEditRequest [] [SetSubcompartmentAPI "00000000-0000-0000-0000-000000000001" place] Nothing Nothing)
            either (const []) (\edits -> [subcompartmentText place | SetSubcompartment _ place <- edits]) (asked " in ground ") `shouldBe` ["in ground"]
            map (either length (const 0) . asked) ["", "unspecified", "(unspecified)"] `shouldBe` [1, 1, 1]
    describe "Database.Author" $ do
        describe "validateAuthored (refusals)" $ do
            it "refuses an empty activity name" $
                failsWith "the activity name is empty" (baseActivity{aaName = "  "})

            it "refuses an empty product name" $
                failsWith "the product name is empty" (baseActivity{aaProducts = oneProduct "" 1 "kg"})

            it "refuses a zero product amount" $
                -- Zero output would divide the whole column by a zero normalization
                -- factor; it is a line that should not have been written.
                failsWith "finite non-zero" (baseActivity{aaProducts = oneProduct "cheese" 0 "kg"})

            it "refuses a non-finite product amount" $
                failsWith "finite non-zero" (baseActivity{aaProducts = oneProduct "cheese" (0 / 0) "kg"})

            it "refuses a product unit the database does not know" $
                failsWith "unknown unit \"furlong\"" (baseActivity{aaProducts = oneProduct "cheese" 1 "furlong"})

            it "refuses a supplier that resolves to nothing" $
                -- The loader warns and drops this case; authoring will not, because
                -- a dropped input silently undercounts the activity's inventory.
                failsWith
                    "unknown supplier"
                    (baseActivity{aaExchanges = fromCall [techInput "no-such-process" 1 Nothing]})

            it "refuses an input whose unit cannot reach the supplier's" $
                failsWith
                    "cannot convert \"m\" into the supplier's \"kg\""
                    (baseActivity{aaExchanges = fromCall [techInput supplierPid 1 (Just "m")]})

            it "refuses a waste output restated in a unit its treatment does not use" $
                -- The matrix never converts into a reference input, so a
                -- mismatched unit would land as a wrong raw number.
                failsWith
                    "amounts to a supplier with no produced output are not converted"
                    (baseActivity{aaExchanges = fromCall [wasteOut treatPid 1 (Just "m")]})

            it "refuses a non-finite exchange amount" $
                failsWith
                    "finite non-zero"
                    (baseActivity{aaExchanges = fromCall [techInput supplierPid (1 / 0) Nothing]})

            it "refuses a biosphere flow identifier nothing declares" $
                failsWith
                    "no emission or resource flow"
                    (baseActivity{aaExchanges = fromCall [bioOf (FlowById (mkUUID 999)) 1 Nothing]})

            it "refuses a biosphere amount restated in another unit" $
                -- The biosphere matrix carries amounts through unconverted, so a
                -- unit the flow does not use would land as a wrong number.
                failsWith
                    "emission and resource amounts are not converted"
                    (baseActivity{aaExchanges = fromCall [bioOf (FlowById co2Id) 1 (Just "m")]})

            it "reports a bad product unit and a bad exchange together" $
                case validateAuthored (contextOf fixtureDb) [baseActivity{aaProducts = oneProduct "cheese" 1 "furlong", aaExchanges = fromCall [techInput "nope" 1 Nothing]}] of
                    Right _ -> expectationFailure "expected both defects to be refused"
                    Left errs -> do
                        length errs `shouldBe` 2
                        errs `shouldSatisfy` any (isInfixOf "unknown unit \"furlong\"")
                        errs `shouldSatisfy` any (isInfixOf "unknown supplier")

            it "reports every defect of a batch at once, each naming its activity" $ do
                let bad =
                        baseActivity
                            { aaName = "two-problems"
                            , aaExchanges = fromCall [techInput "nope" 1 Nothing, bioOf (FlowById (mkUUID 998)) 1 Nothing]
                            }
                case validateAuthored (contextOf fixtureDb) [bad, baseActivity{aaProducts = oneProduct "cheese" 1 "furlong"}] of
                    Right _ -> expectationFailure "expected the batch to be refused"
                    Left errs -> do
                        length errs `shouldBe` 3
                        errs `shouldSatisfy` any (isInfixOf "two-problems {FR}: input from \"nope\": unknown supplier")
                        errs `shouldSatisfy` any (isInfixOf ": no emission or resource flow")
                        errs `shouldSatisfy` any (isInfixOf "unknown unit \"furlong\"")

            it "refuses a batch that mints one identity twice" $
                case validateAuthored (contextOf fixtureDb) [baseActivity, baseActivity] of
                    Right _ -> expectationFailure "expected the duplicate identity to be refused"
                    Left errs ->
                        errs
                            `shouldBe` [ "Two processes in this batch mint the same identity ("
                                            <> authoredKeyText
                                            <> "): same name, location, product and unit."
                                       ]

        describe "validateAuthored (several products)" $ do
            market <- runIO (either (fail . T.unpack) pure (buildFromCSV "name,dimension,factor\nkg,mass,1.0\nt,mass,1000\nMJ,energy,1.0\n"))
            factoryDb <- runIO (either (fail . T.unpack) pure (kitchen (sugarFactory (By Price))))
            let marketCtx = (contextOf fixtureDb){acUnitConfig = market}
                judged = first (const ()) . validateAuthored marketCtx . pure
                refusals ctx = fromLeft [] . validateAuthored ctx . pure
                refused = refusals marketCtx
                warned = either (map ("refused: " <>)) snd . validateAuthored marketCtx . pure . writtenFactory
                ofFactory = map ("Sugar factory {FR}: " <>)
                byPrice = writtenFactory . SharedByProperty Price
                withMolasses change = byPrice (AtLeastTwo sugarMade (change molassesMade) [pulpMade])
                ownKey name = processRefText (ProcessRef (authoredActivityUUID "Sugar factory" "FR") (authoredProductUUID name "kg"))

            it "makes one whole process of them, the first its reference and the others beside it" $
                case fmap (map riRow . fst) (judged (byPrice threeMade)) of
                    Right [WholeRow activity block] -> do
                        activity `shouldBe` authoredActivityUUID "Sugar factory" "FR"
                        blKey block `shouldBe` By Price
                        activityUnit (blWhole block) `shouldBe` "kg"
                        [(techFlowId ex, techAmount ex, techRole ex, techActivityLinkId ex) | ex@TechnosphereExchange{} <- exchanges (blWhole block)]
                            `shouldBe` [ (authoredProductUUID name "kg", amount, role, Just activity)
                                       | (name, amount, role) <- [("white sugar", 1, ReferenceProduct), ("molasses", 0.253, Coproduct), ("dried pulp", 0.373, Coproduct)]
                                       ]
                    _ -> expectationFailure "expected one whole process"

            it "keeps the shares typed on its products" $
                fmap (map (sharesOf . riRow) . fst) (judged (writtenFactory (byShares 70 20 10))) `shouldBe` Right [[70, 20, 10]]

            it "keeps a price per unit of the product" $
                fmap (map (pricesOf . riRow) . fst) (judged (writtenFactory (OneProduct sugarMade)))
                    `shouldBe` Right [[StatedPrice (StatedAmount "EUR" 0.595)]]

            it "mints the sugar the same alone or with molasses" $ do
                let sugarOf products = fmap (map (NE.head . miProducts) . fst) (validateRecorded marketCtx [WithIdentity (writtenFactory products) Nothing])
                sugarOf (SharedByProperty Price threeMade) `shouldBe` sugarOf (oneProduct "white sugar" 1 "kg")
                sugarOf (SharedByProperty Price threeMade) `shouldBe` Right [ProcessRef (authoredActivityUUID "Sugar factory" "FR") (authoredProductUUID "white sugar" "kg")]

            it "refuses two products of the same name and unit" $
                refused (byPrice (AtLeastTwo sugarMade molassesMade [molassesMade{apAmount = 2}])) `shouldBe` ofFactory ["two products are named molasses (kg)"]

            it "refuses an amount that is not above 0" $
                refused (withMolasses (\p -> p{apAmount = -1})) `shouldBe` ofFactory ["the amount of molasses is -1.0; it must be above 0"]

            it "still takes a process of one product whose amount is below 0" $
                refused baseActivity{aaProducts = oneProduct "cheese" (-1) "kg"} `shouldBe` []

            it "refuses a unit nothing knows, naming the product" $
                refused (withMolasses (\p -> p{apUnit = "furlong"})) `shouldSatisfy` \case
                    [only] -> "unknown unit \"furlong\"" `isInfixOf` only && " for molasses" `T.isSuffixOf` only
                    _ -> False

            it "refuses a price per a unit the product does not convert to" $
                refused (withMolasses (\p -> p{apPrice = Just (AuthoredPrice 182 "EUR" (Just "MJ"))}))
                    `shouldBe` ofFactory ["the price of molasses is per MJ, which does not convert to kg"]

            it "refuses a share out of range" $
                refused (writtenFactory (byShares (-20) 120 0))
                    `shouldBe` ofFactory ["the share of white sugar is -20.0 %; it must be between 0 and 100", "the share of molasses is 120.0 %; it must be between 0 and 100"]

            it "refuses shares that do not add up" $ do
                refused (writtenFactory (byShares 70 20 8)) `shouldBe` ofFactory ["the shares add up to 98.0 %; they must add up to 100 %"]
                map (length . refused . writtenFactory . byShares 70 20) [9.4, 9.5, 10.5, 10.6] `shouldBe` [1, 0, 0, 1]

            it "refuses products that lack what they are shared by" $ do
                refused (withMolasses (\p -> p{apPrice = Nothing})) `shouldBe` ofFactory ["molasses has no price"]
                refused (writtenFactory (SharedByProperty DryMass threeMade)) `shouldBe` ofFactory (map (<> " has no dry mass") ["white sugar", "molasses", "dried pulp"])

            it "refuses a price that reads as nothing once, beside what else is wrong" $
                refused (withMolasses (\p -> p{apPrice = Just (AuthoredPrice 182 " " Nothing)})) `shouldBe` ofFactory ["molasses: a price names its currency"]

            it "refuses a mass that is no mass, though the process is shared by price" $
                refused (withMolasses (\p -> p{apWetMass = Just (StatedAmount "MJ" 1)})) `shouldBe` ofFactory ["molasses: a wet mass is a mass, and MJ is not one"]

            it "refuses a whole process as a supplier, naming its products" $ do
                let supplier = UUID.toText factoryId
                    consuming = baseActivity{aaExchanges = fromCall [techInput supplier 1 Nothing]}
                    said =
                        supplier
                            <> " is Sugar factory, which makes 3 products: name one as the supplier: "
                            <> T.intercalate ", " [name <> " (" <> processRefText ref <> ")" | (name, ref) <- [("white sugar", whiteSugar), ("molasses", molasses), ("dried pulp", driedPulp)]]
                refusals (contextOf factoryDb) consuming `shouldBe` ["cheese, at dairy {FR}: " <> said]
                refusals (contextOf fixtureDb){acDeps = [factoryDb]} consuming `shouldBe` ["cheese, at dairy {FR}: " <> said]
                refusals (contextOf factoryDb) baseActivity{aaExchanges = fromCall [techInput (processRefText molasses) 1 Nothing]} `shouldBe` []

            it "says the same of an edit adding it" $
                case applyExchangeEdits (contextOf factoryDb) [AddExchange (techInput (UUID.toText factoryId) 1 Nothing) FromCall] importedActivity of
                    Right _ -> expectationFailure "expected the edit to be refused"
                    Left errs -> errs `shouldSatisfy` any (isInfixOf "is Sugar factory, which makes 3 products: name one as the supplier: white sugar (")

            it "refuses a line consuming a product of its own process" $ do
                refused (byPrice threeMade){aaExchanges = fromCall [techInput (ownKey "white sugar") 1 Nothing]}
                    `shouldBe` ofFactory ["a line consumes white sugar, which this process makes"]
                refused (writtenFactory (oneProduct "white sugar" 1 "kg")){aaExchanges = fromCall [techInput (ownKey "white sugar") 1 Nothing]}
                    `shouldSatisfy` any (isInfixOf "unknown supplier")

            it "gives every defect at once" $
                refused (withMolasses (\p -> p{apAmount = -1, apPrice = Just (AuthoredPrice 182 "EUR" (Just "MJ"))})){aaExchanges = fromCall [techInput "nope" 1 Nothing]}
                    `shouldBe` ofFactory ["the amount of molasses is -1.0; it must be above 0", "the price of molasses is per MJ, which does not convert to kg", "input from \"nope\": unknown supplier \"nope\""]

            it "takes a price of 0, and says so" $ do
                let free p = p{apPrice = Just (AuthoredPrice 0 "EUR" Nothing)}
                warned (SharedByProperty Price (AtLeastTwo sugarMade (free molassesMade) [pulpMade])) `shouldBe` ofFactory ["molasses has a price of 0: it carries nothing of the process"]
                warned (SharedByShares (AtLeastTwo (SharedProduct sugarMade 60) (SharedProduct (free molassesMade) 40) [])) `shouldBe` []

            it "takes shares of 99.9 % as typed, and says so" $ do
                warned (byShares 70 20 9.9) `shouldBe` ofFactory ["the shares add up to 99.9 %: 0.1 % of the process goes to no product"]
                warned (byShares 70 20 10.3) `shouldBe` ofFactory ["the shares add up to 100.3 %: 0.3 % of the process is counted twice"]
                warned (byShares 70 20 10) `shouldBe` []
                fmap (map (sharesOf . riRow) . fst) (judged (writtenFactory (byShares 70 20 9.9))) `shouldBe` Right [[70, 20, 9.9]]

            it "refuses a batch writing one name and place twice when it makes several products" $
                fromLeft [] (validateAuthored marketCtx [byPrice threeMade, writtenFactory (oneProduct "syrup" 1 "kg")])
                    `shouldBe` ["Sugar factory (FR) is in this batch more than once, and makes several products: write it once, with all of them"]

        describe "authoredProducts" $ do
            let refusedOf key = fromLeft "taken" . authoredProducts key
                bare = map (`StatedProduct` Nothing)
            it "takes one product, shares with each product's own, or a property alone" $ do
                authoredProducts Nothing (bare [sugarMade]) `shouldBe` Right (OneProduct sugarMade)
                authoredProducts (Just ByShares) [StatedProduct sugarMade (Just 70), StatedProduct molassesMade (Just 20), StatedProduct pulpMade (Just 10)] `shouldBe` Right (byShares 70 20 10)
                authoredProducts (Just (By Price)) (bare [sugarMade, molassesMade, pulpMade]) `shouldBe` Right (SharedByProperty Price threeMade)

            it "refuses what it would have to leave out or guess" $ do
                refusedOf Nothing [] `shouldBe` "a process makes at least one product"
                refusedOf (Just (By Price)) (bare [sugarMade]) `shouldBe` "sharedBy is for two products or more"
                refusedOf Nothing [StatedProduct sugarMade (Just 100)] `shouldBe` "white sugar has a share, which counts only when the process is shared by shares"
                refusedOf Nothing (bare [sugarMade, molassesMade]) `shouldBe` "say how the process is shared between its products: price, wet mass, dry mass or shares"
                refusedOf (Just ByShares) [StatedProduct sugarMade (Just 100), StatedProduct molassesMade Nothing] `shouldBe` "molasses has no share"
                refusedOf (Just (By Price)) [StatedProduct sugarMade Nothing, StatedProduct molassesMade (Just 20)] `shouldBe` "molasses has a share, which counts only when the process is shared by shares"

        describe "validateAuthored (resolution)" $ do
            it "mints the same identity for the same description, twice" $ do
                a <- resolveOrFail fixtureDb baseActivity
                b <- resolveOrFail fixtureDb baseActivity
                insertKey a `shouldBe` insertKey b
                insertKey a
                    `shouldBe` ProcessRef
                        (authoredActivityUUID "cheese, at dairy" "FR")
                        (authoredProductUUID "cheese" "kg")

            it "gives the same product two units two identities" $ do
                a <- resolveOrFail fixtureDb baseActivity
                b <- resolveOrFail fixtureDb baseActivity{aaProducts = oneProduct "cheese" 1 "item"}
                prProduct (insertKey a) `shouldNotBe` prProduct (insertKey b)

            -- The unit table holds `L` and `l` as two rows, so the two spellings
            -- no longer meet on a key: what makes them one unit is the factor of
            -- 1 between them. `kilogram` against a database recording `kg` is
            -- the same case.
            it "takes a unit the database records under another spelling of it" $
                withSpellings $ \cfg -> do
                    let ctx = (contextOf fixtureDb){acUnitConfig = cfg}
                    case validateAuthored ctx [baseActivity{aaProducts = oneProduct "cheese" 1 "kilogram", aaExchanges = fromCall [bioOf (FlowById co2Id) 1 (Just "kilogram")]}] of
                        Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                        Right ([r], _) -> do
                            activityUnit (insertActivity r) `shouldBe` "kg"
                            prProduct (insertKey r) `shouldBe` authoredProductUUID "cheese" "kg"
                        Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            -- The fixture records kilograms, not tonnes; the unit table knows
            -- both, so the tonne is a row the write brings, not a refusal.
            it "takes a product unit the table knows and the database does not record" $
                withTonnes $ \cfg ->
                    case validateAuthored (contextOf fixtureDb){acUnitConfig = cfg} [baseActivity{aaProducts = oneProduct "cheese" 1 "t"}] of
                        Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                        Right ([r], _) -> do
                            activityUnit (insertActivity r) `shouldBe` "t"
                            prProduct (insertKey r) `shouldBe` authoredProductUUID "cheese" "t"
                        Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "adds one row for a unit stated under several spellings, and none for one it records" $
                withTonnes $ \cfg -> do
                    let ctx = (contextOf fixtureDb){acUnitConfig = cfg}
                        added = M.difference (dbUnits (acDb (withStatedUnits ["t", "tonne", "Mg", "kg", "furlong"] ctx))) (dbUnits fixtureDb)
                    map unitName (M.elems added) `shouldBe` ["t"]

            it "names the units a spelling could be when the database records two of them" $
                withSpellings $ \cfg -> do
                    let kilogramId = mkUUID 13
                        twoKilos = fixtureDb{dbUnits = M.insert kilogramId Unit{unitId = kilogramId, unitName = "kilogram", unitSymbol = "kilogram", unitComment = ""} (dbUnits fixtureDb)}
                        ctx = (contextOf twoKilos){acUnitConfig = cfg}
                    case validateAuthored ctx [baseActivity{aaProducts = oneProduct "cheese" 1 "kilo"}] of
                        Right _ -> expectationFailure "expected a refusal naming both units"
                        Left errs -> errs `shouldSatisfy` any (isInfixOf "unit \"kilo\" could be \"kg\" or \"kilogram\"")

            -- A unit row is named by whichever database brought it: the
            -- identifier minted under the other name is still the process's own.
            describe "the identity its words give" $ do
                let words' = IdentityWords{iwProcess = "Dairy", iwPlace = "FR", iwProduct = "cheese", iwUnit = "kilogram"}
                    mintedIn unit = ProcessRef (authoredActivityUUID "Dairy" "FR") (authoredProductUUID "cheese" unit)
                    withWords check = withSpellings $ \cfg -> check (contextOf fixtureDb){acUnitConfig = cfg}
                it "is the recorded one when another spelling of its unit gives it" $
                    withWords $ \ctx -> do
                        identityOf ctx words' (Just (NE.singleton (mintedIn "kg"))) `shouldBe` mintedIn "kg"
                        spelledBy ctx words' (mintedIn "kg") `shouldBe` True
                it "is its own when no spelling gives the recorded one" $
                    withWords $ \ctx -> do
                        identityOf ctx words' (Just (NE.singleton (mintedIn "t"))) `shouldBe` mintedIn "kilogram"
                        spelledBy ctx words' (mintedIn "t") `shouldBe` False

            it "links a local supplier by UUIDs, never by process id" $ do
                -- Process ids renumber on every rebuild; an embedded one would
                -- silently point at whichever row inherits the number.
                r <- resolveOrFail fixtureDb baseActivity{aaExchanges = fromCall [techInput supplierPid 2 Nothing]}
                case [ex | ex <- exchanges (insertActivity r), isTechnosphereExchange ex, exchangeAmount ex == 2] of
                    [TechnosphereExchange{techActivityLinkId = Just link}] -> link `shouldBe` supplierActId
                    other -> expectationFailure ("expected one resolved input, got " <> show (length other))

            it "defaults a waste output to the treatment's reference unit" $ do
                -- A treatment has no produced unit to borrow; the omitted unit
                -- falls back to its reference input's.
                r <- resolveOrFail fixtureDb baseActivity{aaExchanges = fromCall [wasteOut treatPid 1 Nothing]}
                case [ex | ex@WasteExchange{} <- exchanges (insertActivity r)] of
                    [WasteExchange{waActivityLinkId = Just link, waUnitId = unit}] -> do
                        link `shouldBe` treatActId
                        unit `shouldBe` kgUnitId
                    other -> expectationFailure ("expected one waste output, got " <> show (length other))

            describe "the unit a supplier's lines are stated in" $ do
                -- A supplier that produces is judged on its produced unit even
                -- when a reference input in another unit is listed first.
                let inputFirst = withSupplierLines (oilInMetres :) fixtureDb
                    -- With no reference at all there is no unit to borrow or convert into.
                    noReference = withSupplierLines (map unreferenced) fixtureDb

                it "defaults an input to the produced unit, not a reference input listed before it" $ do
                    r <- resolveOrFail inputFirst baseActivity{aaExchanges = fromCall [techInput supplierPid 2 Nothing]}
                    [techUnitId ex | ex@TechnosphereExchange{} <- exchanges (insertActivity r), exchangeAmount ex == 2]
                        `shouldBe` [kgUnitId]

                it "converts into the produced unit, not a reference input listed before it" $
                    refusalOf
                        inputFirst
                        "cannot convert \"m\" into the supplier's \"kg\""
                        (baseActivity{aaExchanges = fromCall [techInput supplierPid 1 (Just "m")]})

                it "refuses an input with no unit to a supplier with no reference" $
                    refusalOf
                        noReference
                        "unknown unit \"\""
                        (baseActivity{aaExchanges = fromCall [techInput supplierPid 1 Nothing]})

                it "takes any stated unit for a supplier with no reference" $ do
                    r <- resolveOrFail noReference baseActivity{aaExchanges = fromCall [techInput supplierPid 2 (Just "m")]}
                    [techUnitId ex | ex@TechnosphereExchange{} <- exchanges (insertActivity r), exchangeAmount ex == 2]
                        `shouldBe` [metreUnitId]

                it "labels an added line with the supplier's default unit" $ do
                    nameAdded (contextOf fixtureDb) (techInput supplierPid 1 Nothing) `shouldBe` "milk production (FR), kg"
                    nameAdded (contextOf fixtureDb) (wasteOut treatPid 1 Nothing) `shouldBe` "waste oil incineration (FR), kg"
                    nameAdded (contextOf inputFirst) (techInput supplierPid 1 Nothing) `shouldBe` "milk production (FR), kg"
                    nameAdded (contextOf noReference) (techInput supplierPid 1 Nothing) `shouldBe` "milk production (FR)"

            it "leaves a dependency's supplier for cross-database relinking" $ do
                -- A supplier in another database has no process id here; the link
                -- carries the activity UUID and waits for the relink.
                depDb <- buildFixture
                let ctx = (contextOf fixtureDb){acDeps = [depDb]}
                    authored = baseActivity{aaName = "from-dep", aaExchanges = fromCall [techInput supplierPid 3 Nothing]}
                case validateAuthored ctx{acDb = emptyOf fixtureDb} [authored] of
                    Left errs -> expectationFailure ("expected resolution, got " <> show errs)
                    Right ([r], _) ->
                        case [ex | ex <- exchanges (insertActivity r), exchangeAmount ex == 3] of
                            [TechnosphereExchange{techActivityLinkId = Just link}] -> link `shouldBe` supplierActId
                            other -> expectationFailure ("expected one dependency input, got " <> show (length other))
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "copies a dependency's product flow into the edited database" $ do
                -- Cross-database relinking reads the consumer's own flow table
                -- and drops in silence what is not in it, so an exchange on a
                -- flow only the dependency declares would score zero.
                depDb <- buildFixture
                let writing = (emptyOf fixtureDb){dbTechFlows = M.empty}
                    ctx = (contextOf writing){acDeps = [depDb]}
                    authored = baseActivity{aaExchanges = fromCall [techInput supplierPid 3 Nothing]}
                case validateAuthored ctx [authored] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([r], _) -> do
                        map tfName (riNewTechFlows r) `shouldSatisfy` elem "milk"
                        [tfUnitId f | f <- riNewTechFlows r, tfName f == "milk"] `shouldBe` [kgUnitId]
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "files the flow of a waste output to a dependency's treatment as a waste flow" $ do
                -- Every reader of a waste line looks its flow up among waste
                -- flows; filed as a product, the line exports as "a flow absent
                -- from the registry" and shows as an unresolved flow.
                depDb <- buildFixture
                let writing = (emptyOf fixtureDb){dbTechFlows = M.empty, dbWasteFlows = M.empty}
                    ctx = (contextOf writing){acDeps = [depDb]}
                case validateAuthored ctx [baseActivity{aaExchanges = fromCall [wasteOut treatPid 2 Nothing]}] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([r], _) -> do
                        [(wfName f, wfUnitId f) | f <- riNewWasteFlows r] `shouldBe` [("used oil", kgUnitId)]
                        map tfName (riNewTechFlows r) `shouldNotSatisfy` elem "used oil"
                        case insertActivities defaultUnitConfig [r] writing of
                            Left err -> expectationFailure (T.unpack err)
                            Right db -> checkEcoSpold2Exportable (toSimpleDatabase db) `shouldBe` Right ()
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "files the flow of a waste output to its own treatment as a waste flow" $ do
                -- The treatment's flow is a product of the edited database, so
                -- it may be absent from its waste flows all the same.
                case validateAuthored (contextOf fixtureDb{dbWasteFlows = M.empty}) [baseActivity{aaExchanges = fromCall [wasteOut treatPid 2 Nothing]}] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([r], _) -> map wfName (riNewWasteFlows r) `shouldBe` ["used oil"]
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "files each flow its lines bring under its own kind, after its own product, in the order of the lines" $ do
                depDb <- buildFixture
                let writing = (emptyOf fixtureDb){dbTechFlows = M.empty, dbWasteFlows = M.empty}
                    ctx = (contextOf writing){acDeps = [depDb]}
                case validateAuthored ctx [baseActivity{aaExchanges = fromCall mixedNewFlows}] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([r], _) -> do
                        map bfName (riNewBioFlows r) `shouldBe` ["Nitrous oxide", "Methane"]
                        map tfName (riNewTechFlows r) `shouldBe` ["cheese", "milk"]
                        map wfName (riNewWasteFlows r) `shouldBe` ["used oil"]
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "refuses an amount to a dependency stated in another unit than its product's" $ do
                -- The link into a dependency carries the flow's unit, not the
                -- exchange's, and the matrix converts the raw amount from it.
                -- A unit the local path would convert would land here as a
                -- number in the wrong one, which is the silent kind of wrong.
                built <- buildFixture
                let depDb =
                        built
                            { dbTechFlows =
                                M.adjust (\f -> f{tfUnitId = metreUnitId}) supplierProdId (dbTechFlows built)
                            }
                    writing = (emptyOf fixtureDb){dbTechFlows = M.empty}
                    ctx = (contextOf writing){acDeps = [depDb]}
                case validateAuthored ctx [baseActivity{aaExchanges = fromCall [techInput supplierPid 3 Nothing]}] of
                    Left errs ->
                        errs `shouldSatisfy` any (isInfixOf "is not converted, so restate it")
                    Right _ -> expectationFailure "expected a refusal on the unit the amount is stated in"

            it "takes a dependency's supplier in its product's own unit" $ do
                -- The ordinary case, and the one the refusal above must not
                -- catch: the flow and the reference exchange agree, so an
                -- omitted unit defaults to the right one.
                depDb <- buildFixture
                let writing = (emptyOf fixtureDb){dbTechFlows = M.empty}
                    ctx = (contextOf writing){acDeps = [depDb]}
                case validateAuthored ctx [baseActivity{aaExchanges = fromCall [techInput supplierPid 3 (Just "kg")]}] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([_], _) -> pure ()
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "refuses a dependency's supplier whose product unit is not here" $ do
                -- Same rule the biosphere side states: a flow copied in has to
                -- carry a unit this database can name, or the link would read
                -- its unit out of the wrong table. Two databases are two unit
                -- tables, so the dependency records its product in one the
                -- writing database does not have.
                built <- buildFixture
                let depDb =
                        built
                            { dbTechFlows =
                                M.adjust (\f -> f{tfUnitId = metreUnitId}) supplierProdId (dbTechFlows built)
                            }
                    writing =
                        (emptyOf fixtureDb)
                            { dbTechFlows = M.empty
                            , dbUnits = M.delete metreUnitId (dbUnits fixtureDb)
                            }
                    ctx = (contextOf writing){acDeps = [depDb]}
                case validateAuthored ctx [baseActivity{aaExchanges = fromCall [techInput supplierPid 3 Nothing]}] of
                    Left errs ->
                        errs `shouldSatisfy` any (isInfixOf "a unit this database does not have")
                    Right _ -> expectationFailure "expected a refusal on the copied flow's unit"

            it "takes the dependency's unit row when the edited database has none" $ do
                -- What every edit is judged in: a database read from SimaPro
                -- keeps base units only, so its link to a supplier sold by
                -- the metre (a kWh, a t*km) needs the dependency's row.
                built <- buildFixture
                let inMetres ex@TechnosphereExchange{techFlowId = flow}
                        | flow == supplierProdId = ex{techUnitId = metreUnitId}
                    inMetres ex = ex
                    depDb =
                        built
                            { dbTechFlows =
                                M.adjust (\f -> f{tfUnitId = metreUnitId}) supplierProdId (dbTechFlows built)
                            , dbActivities = V.map (\a -> a{activityLines = packExchanges (map inMetres (exchanges a))}) (dbActivities built)
                            }
                    writing =
                        (emptyOf fixtureDb)
                            { dbTechFlows = M.empty
                            , dbUnits = M.delete metreUnitId (dbUnits fixtureDb)
                            }
                    ctx = editingContext defaultUnitConfig writing [depDb]
                M.member metreUnitId (dbUnits (acDb ctx)) `shouldBe` True
                M.keys (dbUnits (acDb ctx)) `shouldBe` M.keys (dbUnits fixtureDb)
                case validateAuthored ctx [baseActivity{aaExchanges = fromCall [techInput supplierPid 3 (Just "m")]}] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([r], _) ->
                        [tfUnitId f | f <- riNewTechFlows r] `shouldSatisfy` elem metreUnitId
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "keeps its own unit row for a unit it already names" $ do
                -- Same spelling, other identifier: the edited database's row
                -- wins, so its own exchanges and the new ones agree.
                built <- buildFixture
                let ownKg = (dbUnits fixtureDb M.! kgUnitId){unitId = UUID.nil}
                    writing = (emptyOf fixtureDb){dbUnits = M.fromList [(UUID.nil, ownKg)]}
                    ctx = editingContext defaultUnitConfig writing [built]
                M.member kgUnitId (dbUnits (acDb ctx)) `shouldBe` False

            it "adopts one row of a unit two dependencies both name" $ do
                -- One spelling, one row: two rows for the metre would leave
                -- which one a line names to the order of their identifiers.
                built <- buildFixture
                let otherMetre = (dbUnits fixtureDb M.! metreUnitId){unitId = UUID.nil}
                    other = built{dbUnits = M.insert UUID.nil otherMetre (M.delete metreUnitId (dbUnits built))}
                    writing = (emptyOf fixtureDb){dbUnits = M.delete metreUnitId (dbUnits fixtureDb)}
                    units = dbUnits (acDb (editingContext defaultUnitConfig writing [built, other]))
                (M.member metreUnitId units, M.member UUID.nil units) `shouldBe` (True, False)

            it "warns about a biosphere flow new to the database without refusing it" $ do
                let authored = baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Nitrous oxide" air "kg") 0.5 Nothing]}
                case validateAuthored (contextOf fixtureDb) [authored] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([r], warnings) -> do
                        map bfName (riNewBioFlows r) `shouldBe` ["Nitrous oxide"]
                        warnings `shouldSatisfy` any (T.isSuffixOf "emission or resource flow \"Nitrous oxide\" is new to this database")
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "copies a dependency's biosphere flow into the edited database" $ do
                -- Characterization resolves flows through the edited database's
                -- own vocabulary; a flow left only in the dependency would
                -- score zero in silence.
                bare <- buildBareFixture
                dep <- buildFixture
                let ctx = AuthorContext{acDb = bare, acDeps = [dep], acUnitConfig = defaultUnitConfig}
                case validateAuthored ctx [baseActivity{aaExchanges = fromCall [bioOf (FlowById co2Id) 1 Nothing]}] of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right ([r], _) -> do
                        map bfName (riNewBioFlows r) `shouldBe` ["Carbon dioxide"]
                        map bfUnitId (riNewBioFlows r) `shouldBe` [kgUnitId]
                    Right (rs, _) -> expectationFailure ("expected one insert, got " <> show (length rs))

            it "reuses a biosphere flow the database already declares" $ do
                -- Same three coordinates the flow was minted on: re-declaring it is
                -- not a second flow.
                r <- resolveOrFail fixtureDb baseActivity{aaExchanges = fromCall [bioOf (FlowById co2Id) 1 Nothing]}
                map bfName (riNewBioFlows r) `shouldBe` []

            it "reads a flow named in words as the one the database already declares" $ do
                -- The name an inventory shows is what an author writes back;
                -- a twin of a curated flow would have none of its synonyms, so a
                -- factor that reaches the one could miss the other.
                r <- resolveOrFail fixtureDb baseActivity{aaExchanges = fromCall [bioOf (FlowByName "carbon dioxide" air "kg") 2 Nothing]}
                map bfName (riNewBioFlows r) `shouldBe` []
                bioFlowIds r `shouldBe` [co2Id]

            it "keeps a name in another compartment apart" $ do
                let urban = Compartment{compartmentName = Air, compartmentSub = Just "urban air"}
                r <- resolveOrFail fixtureDb baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" urban "kg") 2 Nothing]}
                map bfName (riNewBioFlows r) `shouldBe` ["Carbon dioxide"]
                bioFlowIds r `shouldSatisfy` (/= [co2Id])

            it "refuses a named flow restated in another unit" $
                failsWith
                    "emission and resource amounts are not converted"
                    (baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" air "m") 1 Nothing]})

            it "tells two flows of one name apart by the unit the exchange states" $ do
                -- An energy carrier recorded in kg and in MJ is the real case:
                -- the author has already written which one they mean.
                r <- resolveOrFail (withTwinFlow fixtureDb) baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" air "kg") 2 Nothing]}
                bioFlowIds r `shouldBe` [co2Id]

            it "refuses a name two flows answer to in the unit stated, naming their identifiers" $
                -- The refusal is where the author reads the identifier they
                -- then have to write, so it carries them.
                refusalOf
                    (withSameUnitFlow fixtureDb)
                    (UUID.toText sameUnitFlowId)
                    (baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" air "kg") 1 Nothing]})

            it "names the units on offer when the stated one is none of them" $
                refusalOf
                    (withTwinFlow fixtureDb)
                    "restate it in one of them"
                    (baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" air "item") 1 Nothing]})

            describe "a biosphere flow found in the database or a dependency" $ do
                it "lists the units on offer, each once, in the refusal" $
                    refusalOf
                        (withSameUnitFlow (withTwinFlow fixtureDb))
                        "the flows carrying this name are recorded in \"kg\" and \"m\" but the exchange states \"item\"; emission and resource amounts are not converted, so restate it in one of them"
                        (baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" air "item") 1 Nothing]})

                it "names each identifier with its unit when one unit cannot tell them apart" $
                    refusalOf
                        (withSameUnitFlow fixtureDb)
                        ("more than one flow carries this name in air: " <> UUID.toText co2Id <> " (kg), " <> UUID.toText sameUnitFlowId <> " (kg); name the one this exchange means by its identifier")
                        (baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" air "kg") 1 Nothing]})

                it "copies a flow named in words that only a dependency declares" $ do
                    bare <- buildBareFixture
                    dep <- buildFixture
                    let ctx = AuthorContext{acDb = bare, acDeps = [dep], acUnitConfig = defaultUnitConfig}
                    case validateAuthored ctx [baseActivity{aaExchanges = fromCall [bioOf (FlowByName "Carbon dioxide" air "kg") 1 Nothing]}] of
                        Right ([r], _) -> map bfUnitId (riNewBioFlows r) `shouldBe` [kgUnitId]
                        other -> expectationFailure ("expected one insert, got " <> show (fmap (length . fst) other))

                it "refuses a dependency's flow stated in a unit the edited database lacks" $ do
                    bare <- buildBareFixture
                    dep <- buildFixture
                    let furlongId = mkUUID 40
                        inFurlongs =
                            dep
                                { dbUnits = M.insert furlongId Unit{unitId = furlongId, unitName = "furlong", unitSymbol = "fur", unitComment = ""} (dbUnits dep)
                                , dbBioFlows = M.adjust (\f -> f{bfUnitId = furlongId}) co2Id (dbBioFlows dep)
                                }
                        ctx = AuthorContext{acDb = bare, acDeps = [inFurlongs], acUnitConfig = defaultUnitConfig}
                    case validateAuthored ctx [baseActivity{aaExchanges = fromCall [bioOf (FlowById co2Id) 1 Nothing]}] of
                        Right _ -> expectationFailure "expected a refusal"
                        Left errs -> errs `shouldSatisfy` any (isInfixOf "emission or resource flow \"Carbon dioxide\" from a dependency is stated in \"furlong\", a unit this database does not have")

                it "labels an added biosphere line with its flow's unit, or the one stated" $ do
                    bare <- buildBareFixture
                    dep <- buildFixture
                    nameAdded (contextOf fixtureDb) (bioOf (FlowById co2Id) 1 Nothing) `shouldBe` "Carbon dioxide (air), kg"
                    nameAdded (contextOf fixtureDb) (bioOf (FlowById co2Id) 1 (Just "m")) `shouldBe` "Carbon dioxide (air), m"
                    nameAdded AuthorContext{acDb = bare, acDeps = [dep], acUnitConfig = defaultUnitConfig} (bioOf (FlowById co2Id) 1 Nothing) `shouldBe` "Carbon dioxide (air), kg"
                    nameAdded (contextOf fixtureDb) (bioOf (FlowById (mkUUID 999)) 1 Nothing) `shouldBe` UUID.toText (mkUUID 999)

        describe "insertActivities" $ do
            it "adds the activity, its product flow and its new biosphere flow together" $ do
                let authored =
                        baseActivity
                            { aaExchanges =
                                fromCall
                                    [ techInput supplierPid 2 Nothing
                                    , bioOf (FlowByName "Nitrous oxide" air "kg") 0.5 Nothing
                                    ]
                            }
                r <- resolveOrFail fixtureDb authored
                case insertActivities defaultUnitConfig [r] fixtureDb of
                    Left err -> expectationFailure ("insertActivities: " <> show err)
                    Right db' -> do
                        dbActivityCount db' `shouldBe` dbActivityCount fixtureDb + 1
                        M.member (prProduct (insertKey r)) (dbTechFlows db') `shouldBe` True
                        map bfName (M.elems (dbBioFlows db')) `shouldSatisfy` elem "Nitrous oxide"
                        findProcessId db' (prActivity (insertKey r)) (prProduct (insertKey r)) `shouldSatisfy` (/= Nothing)

            it "names the treatment a waste output was linked to" $ do
                -- A waste output with no target is what a final waste flow looks
                -- like. An authored one always has a treatment, so reading its
                -- link as no target would report every one of them as final.
                r <- resolveOrFail fixtureDb baseActivity{aaExchanges = fromCall [wasteOut treatPid 0.5 Nothing]}
                case insertedWasteOutput fixtureDb r of
                    Left err -> expectationFailure (T.unpack err)
                    Right (ewu, treatment) -> do
                        ewuFlowName ewu `shouldBe` "used oil"
                        ewuTargetProcessId ewu `shouldBe` Just treatment
                        ewuTargetActivityName ewu `shouldBe` Just "waste oil incineration"
                        ewuWasteRole ewu `shouldBe` Just SentToTreatment

            it "names the treatment's own row, not another product of the same activity" $ do
                -- The matrix routes the waste on the pair (activity, flow); an
                -- activity that answers to two process ids would otherwise be
                -- reported at whichever product the UUID index happens to hold,
                -- naming a row the score never charged.
                db <- buildTwoProductTreatment
                r <- resolveOrFail db baseActivity{aaExchanges = fromCall [wasteOut treatPid 0.5 Nothing]}
                case insertedWasteOutput db r of
                    Left err -> expectationFailure (T.unpack err)
                    Right (ewu, treatment) -> ewuTargetProcessId ewu `shouldBe` Just treatment

            it "refuses a key the database already holds" $ do
                r <- resolveOrFail fixtureDb baseActivity
                case insertActivities defaultUnitConfig [r] fixtureDb >>= insertActivities defaultUnitConfig [r] of
                    Left err -> err `shouldBe` ("Refusing to write: " <> authoredKeyText <> " already exists in this database")
                    Right _ -> expectationFailure "expected the second insert to be refused"

            -- Each row is judged against the database before the other is written, as two writes at once are.
            it "refuses a whole process beside another process of its name and place, whichever came first" $ do
                let several one other = writtenFactory (SharedByProperty Price (perKilogram <$> AtLeastTwo one other []))
                    sugarAndMolasses = several sugarMade molassesMade
                    pulpAndLime = several pulpMade molassesMade{apName = "lime"}
                    syrup = writtenFactory (oneProduct "syrup" 1 "kg")
                forM_ [(sugarAndMolasses, pulpAndLime), (sugarAndMolasses, syrup), (syrup, sugarAndMolasses)] $ \(held, added) -> do
                    before <- resolveOrFail fixtureDb held
                    after <- resolveOrFail fixtureDb added
                    void (insertActivities defaultUnitConfig [before] fixtureDb >>= insertActivities defaultUnitConfig [after])
                        `shouldBe` Left "Refusing to write: already in this database, where a whole process is the only one of its name and place: Sugar factory (FR)"

            it "leaves the database untouched on an empty batch" $
                -- A rebuild would clear cross-database links; "nothing to write"
                -- must not silently unlink the database.
                case insertActivities defaultUnitConfig [] fixtureDb{dbDependsOn = ["other"]} of
                    Left err -> expectationFailure ("expected a no-op, got " <> show err)
                    Right db' -> dbDependsOn db' `shouldBe` ["other"]

            it "keeps the supplier linked when insertion renumbers the rows" $ do
                -- An authored key sorting before the supplier's shifts every
                -- process id at rebuild; the input must still reach the
                -- supplier's row, so links carry UUIDs and never a row number.
                highDb <- buildFixtureAt highActId highProdId
                let pidText = UUID.toText highActId <> "_" <> UUID.toText highProdId
                r <- resolveOrFail highDb baseActivity{aaExchanges = fromCall [techInput pidText 2 Nothing]}
                insertKey r < ProcessRef highActId highProdId `shouldBe` True
                case insertActivities defaultUnitConfig [r] highDb of
                    Left err -> expectationFailure ("insertActivities: " <> show err)
                    Right db' ->
                        case (findProcessId db' (prActivity (insertKey r)) (prProduct (insertKey r)), findProcessId db' highActId highProdId) of
                            (Just col, Just row) ->
                                [ v
                                | SparseTriple i j v <- VU.toList (dbTechnosphereTriples db')
                                , i == row
                                , j == col
                                ]
                                    `shouldBe` [2]
                            other -> expectationFailure ("missing process ids after insert: " <> show other)

            it "restores the original activity set when the insert is deleted again" $ do
                r <- resolveOrFail fixtureDb baseActivity
                case insertActivities defaultUnitConfig [r] fixtureDb of
                    Left err -> expectationFailure ("insertActivities: " <> show err)
                    Right db' -> case findProcessId db' (prActivity (insertKey r)) (prProduct (insertKey r)) of
                        Nothing -> expectationFailure "the inserted activity has no process id"
                        Just pid -> case deleteActivities [pid] db' of
                            Left err -> expectationFailure ("deleteActivities: " <> show err)
                            Right db'' -> do
                                processKeys db'' `shouldBe` processKeys fixtureDb
                                dbActivityCount db'' `shouldBe` dbActivityCount fixtureDb

        describe "replaceActivities" $ do
            it "refuses a key the database does not hold" $ do
                r <- resolveOrFail fixtureDb baseActivity
                case replaceActivities defaultUnitConfig [r] fixtureDb of
                    Left err -> err `shouldSatisfy` isInfixOf "does not exist"
                    Right _ -> expectationFailure "expected the replace to be refused"

            it "rewrites the activity in place, keeping its identity" $ do
                first <- resolveOrFail fixtureDb baseActivity{aaExchanges = fromCall [techInput supplierPid 2 Nothing]}
                case insertActivities defaultUnitConfig [first] fixtureDb of
                    Left err -> expectationFailure ("insertActivities: " <> show err)
                    Right db' -> do
                        second <- resolveOrFail db' baseActivity{aaExchanges = fromCall [techInput supplierPid 7 Nothing]}
                        insertKey second `shouldBe` insertKey first
                        case replaceActivities defaultUnitConfig [second] db' of
                            Left err -> expectationFailure ("replaceActivities: " <> show err)
                            Right db'' -> do
                                dbActivityCount db'' `shouldBe` dbActivityCount db'
                                inputAmounts db'' (prActivity (insertKey second)) `shouldBe` [7]

        -- Editing an imported activity is the operation authoring cannot do:
        -- the row keeps its identity and everything a description would drop.
        describe "applyExchangeEdits" $ do
            let editOrFail edits = case applyExchangeEdits (contextOf fixtureDb) edits importedActivity of
                    Left errs -> fail ("applyExchangeEdits: " <> show errs)
                    Right edited -> pure edited
                editRefused needle edits =
                    case applyExchangeEdits (contextOf fixtureDb) edits importedActivity of
                        Right _ -> expectationFailure ("expected a refusal mentioning " <> show needle)
                        Left errs -> errs `shouldSatisfy` any (isInfixOf needle)
                inputsOf act = [ex | ex@TechnosphereExchange{techRole = Input} <- exchanges act]

            it "warns when a price is set beside one a share was turned into, never otherwise" $ do
                let cheesePrice = SetProperty Price importedProdId (Just (StatedAmount "EUR2005" 12))
                    deducedWhey ex = case ex of
                        TechnosphereExchange{techRole = Coproduct} -> ex{techProperties = noProperties{epPrice = Just (DeducedFromShare 30)}}
                        _ -> ex
                    parentRow = importedActivity{activityLines = packExchanges (map deducedWhey (exchanges importedActivity))}
                    warningsOn act = either (const ["refused"]) eaWarnings (applyExchangeEdits (contextOf fixtureDb) [cheesePrice] act)
                warningsOn parentRow `shouldSatisfy` any (isInfixOf "price each of them")
                warningsOn importedActivity `shouldBe` []
                -- Pricing every product in one edit leaves nothing deduced, in
                -- whichever order the prices come.
                let wheyPrice = SetProperty Price coproductId (Just (StatedAmount "EUR2005" 1))
                    warningsAfter edits = either (const ["refused"]) eaWarnings (applyExchangeEdits (contextOf fixtureDb) edits parentRow)
                warningsAfter [cheesePrice, wheyPrice] `shouldBe` []
                warningsAfter [wheyPrice, cheesePrice] `shouldBe` []

            it "keeps every field an edit does not name" $ do
                -- The reason this operation exists: classification, synonyms,
                -- parameters and allocation survive an edit, where
                -- re-describing the activity would silently drop them.
                edited <-
                    editOrFail
                        [ RemoveExchange (SelectBiosphere co2Id)
                        , SetAmount (SelectInput supplierPid) 3 FromCall KeepSpread
                        , AddExchange (wasteOut treatPid 0.1 Nothing) FromCall
                        ]
                activityFacts (eaActivity edited) `shouldBe` activityFacts importedActivity

            -- The history reads each edit as the batch applies it: a line just
            -- added in a unit the database had no row for is one the next edit
            -- sets, beside the line that was there.
            it "reads the amounts before each edit with the unit rows the edits bring" $
                withTonnes $ \cfg -> do
                    let edits = [AddExchange (AuthoredTechInput supplierPid 0.5 (Just "t") Nothing Nothing) FromCall, SetAmount (SelectInput supplierPid) 0.7 FromCall KeepSpread]
                    map length (amountsBeforeEach (contextOf fixtureDb){acUnitConfig = cfg} importedActivity edits) `shouldBe` [0, 2]

            it "keeps the pedigree of the lines it leaves alone" $ do
                edited <- editOrFail [RemoveExchange (SelectBiosphere co2Id)]
                map techPedigree (inputsOf (eaActivity edited)) `shouldBe` [Just milkPedigree]

            it "never addresses the product side" $ do
                -- Both products link to the activity itself, so a selector can
                -- name their key; neither is an input, so neither is reachable.
                editRefused "matches no exchange" [RemoveExchange (SelectInput importedPid)]
                editRefused "matches no exchange" [RemoveExchange (SelectInput coproductPid)]

            it "leaves a waste input where it is" $ do
                -- Same provider key as the waste output, opposite direction:
                -- one line matches, the other is not an edit's business.
                edited <- editOrFail [RemoveExchange (SelectWaste treatPid)]
                eaMatched edited `shouldBe` [1]
                [waAmount ex | ex@WasteExchange{waIsInput = True} <- exchanges (eaActivity edited)]
                    `shouldBe` [0.2]

            it "applies one selector to every line it matches, and says how many" $ do
                -- Two emissions of one substance, in two compartments.
                edited <- editOrFail [RemoveExchange (SelectBiosphere co2Id)]
                eaMatched edited `shouldBe` [2]
                length (exchanges (eaActivity edited)) `shouldBe` length (exchanges importedActivity) - 2

            it "addresses a provider by bare activity UUID" $ do
                edited <- editOrFail [RemoveExchange (SelectInput (UUID.toText supplierActId))]
                eaMatched edited `shouldBe` [1]

            describe "a line that names no provider" $ do
                -- Milk bought in France and in Germany with no supplier named,
                -- next to the linked French milk, and used oil sent nowhere named.
                let unlinked =
                        importedActivity
                            { activityLines =
                                packExchanges $
                                    exchanges importedActivity
                                        <> [unlinkedMilk "FR" 2, unlinkedMilk "DE" 3, unlinkedOil]
                            }
                    editUnlinked edits = case applyExchangeEdits (contextOf fixtureDb) edits unlinked of
                        Left errs -> fail ("applyExchangeEdits: " <> show errs)
                        Right edited -> pure edited

                it "is named by its flow and its location, apart from a linked line of that flow" $ do
                    edited <- editUnlinked [SetAmount (SelectUnlinkedInput supplierProdId (Just (LocationCode "FR"))) 5 FromCall KeepSpread]
                    eaMatched edited `shouldBe` [1]
                    map techAmount (inputsOf (eaActivity edited)) `shouldBe` [8, 5, 3]

                it "is named at every location when the selector states none" $ do
                    edited <- editUnlinked [SetAmount (SelectUnlinkedInput supplierProdId Nothing) 4 FromCall KeepSpread]
                    map techAmount (inputsOf (eaActivity edited)) `shouldBe` [8, 4, 4]

                it "is named for the person by its flow, with what each line chosen holds now" $ do
                    let chosen = nameChosen (contextOf fixtureDb) unlinked (SelectUnlinkedInput supplierProdId Nothing)
                    fmap clAmounts chosen `shouldBe` Just [2, 3]
                    fmap (T.isPrefixOf "milk" . clLabel) chosen `shouldBe` Just True

                it "is told apart by its location when the selector states one" $
                    fmap clLabel (nameChosen (contextOf fixtureDb) unlinked (SelectUnlinkedInput supplierProdId (Just (LocationCode "DE"))))
                        `shouldSatisfy` maybe False (T.isInfixOf "(DE)")

                it "says a formula computes it only when the formula is more than a number" $ do
                    let named formula = (unlinkedMilk "FR" 2){techFormula = Just (ExchangeFormula (Just "milk_kg") formula)}
                        fromFormula formula = clFromFormula <$> nameChosen (contextOf fixtureDb) unlinked{activityLines = packExchanges [named formula]} (SelectUnlinkedInput supplierProdId Nothing)
                    fromFormula "2" `shouldBe` Just False
                    fromFormula "2 * yield" `shouldBe` Just True

                it "is a waste output named by its flow, apart from the linked one" $ do
                    edited <- editUnlinked [RemoveExchange (SelectUnlinkedWaste usedOilId (Just LocationNone))]
                    [waAmount ex | ex@WasteExchange{waIsInput = False} <- exchanges (eaActivity edited)] `shouldBe` [0.5]

                it "gets from each line the selector that reaches it, and none on the product side" $ do
                    -- Every line but the products and the treated waste is reached by
                    -- its own selector: setting through it moves that line.
                    let reached = [(i, s) | (i, ex) <- zip [0 :: Int ..] (exchanges unlinked), Just s <- [lineSelector ex]]
                    map fst reached `shouldBe` [2, 3, 4, 5, 7, 8, 9]
                    mapM_
                        ( \(i, s) -> do
                            edited <- editUnlinked [SetAmount s 42 FromCall KeepSpread]
                            exchangeAmount (exchanges (eaActivity edited) !! i) `shouldBe` 42
                        )
                        reached

            it "sets an amount and leaves the rest of the line alone" $ do
                edited <- editOrFail [SetAmount (SelectInput supplierPid) 3 FromCall KeepSpread]
                map (\ex -> (techAmount ex, techComment ex, techPedigree ex)) (inputsOf (eaActivity edited))
                    `shouldBe` [(3, Just "milk in", Just milkPedigree)]

            it "keeps, replaces or removes the distribution of the lines whose amount it sets" $ do
                let spreadOfInput edits = do
                        edited <- editOrFail (SetAmount (SelectInput supplierPid) 2 FromCall (ReplaceSpread (Lognormal 2 1.5)) : edits)
                        pure (map (\ex -> spreadAt (exchangeAmount ex) (exchangeSpread ex)) (inputsOf (eaActivity edited)))
                spreadOfInput [] `shouldReturn` [Just (Lognormal 2 1.5)]
                spreadOfInput [SetAmount (SelectInput supplierPid) 4 FromCall KeepSpread] `shouldReturn` [Just (Lognormal 4 1.5)]
                spreadOfInput [SetAmount (SelectInput supplierPid) 4 FromCall (ReplaceSpread (Uniform 3 5))] `shouldReturn` [Just (Uniform 3 5)]
                spreadOfInput [SetAmount (SelectInput supplierPid) 4 FromCall RemoveSpread] `shouldReturn` [Nothing]

            it "refuses a distribution that does not spread the amount it is stated with" $ do
                case applyExchangeEdits (contextOf fixtureDb) [SetAmount (SelectInput supplierPid) 2 FromCall (ReplaceSpread (Lognormal 3 1.5))] importedActivity of
                    Left errs -> errs `shouldSatisfy` any (isInfixOf "does not spread its amount")
                    Right _ -> expectationFailure "a lognormal centred on 3 accepted around an amount of 2"
                case applyExchangeEdits (contextOf fixtureDb) [AddExchange (techInput supplierPid 2 Nothing){atiSpread = Just (Uniform 3 3)} FromCall] importedActivity of
                    Left errs -> errs `shouldSatisfy` any (isInfixOf "does not spread its amount")
                    Right _ -> expectationFailure "a uniform of no width accepted"

            it "adds a line with the distribution it states" $ do
                edited <- editOrFail [AddExchange (bioOf (FlowByName "Nitrous oxide" air "kg") 0.5 Nothing){abSpread = Just (Triangular 0.4 0.5 0.6)} FromCall]
                [spreadAt (exchangeAmount ex) (Just spread) | ex <- exchanges (eaActivity edited), Just spread <- [exchangeSpread ex]]
                    `shouldBe` [Just (Triangular 0.4 0.5 0.6)]

            it "adds a line the way authoring resolves one" $ do
                edited <- editOrFail [AddExchange (bioOf (FlowByName "Nitrous oxide" air "kg") 0.5 Nothing) FromCall]
                eaMatched edited `shouldBe` [1]
                map bfName (eaNewBioFlows edited) `shouldBe` ["Nitrous oxide"]
                eaWarnings edited `shouldSatisfy` any (T.isSuffixOf "emission or resource flow \"Nitrous oxide\" is new to this database")

            it "brings along the product flow an added dependency line needs" $ do
                -- The technosphere twin of the line above: an added input whose
                -- supplier lives in a dependency has to bring that supplier's
                -- product flow with it, or the relink drops the line.
                depDb <- buildFixture
                let writing = (emptyOf fixtureDb){dbTechFlows = M.empty}
                    ctx = (contextOf writing){acDeps = [depDb]}
                case applyExchangeEdits ctx [AddExchange (techInput supplierPid 2 Nothing) FromCall] importedActivity of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right edited -> map tfName (eaNewTechFlows edited) `shouldBe` ["milk"]

            it "files each flow added lines bring under its own kind, in the order of the lines" $ do
                depDb <- buildFixture
                let writing = (emptyOf fixtureDb){dbTechFlows = M.empty, dbWasteFlows = M.empty}
                    ctx = (contextOf writing){acDeps = [depDb]}
                case applyExchangeEdits ctx (map (`AddExchange` FromCall) mixedNewFlows) importedActivity of
                    Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                    Right edited -> do
                        map bfName (eaNewBioFlows edited) `shouldBe` ["Nitrous oxide", "Methane"]
                        map tfName (eaNewTechFlows edited) `shouldBe` ["milk"]
                        map wfName (eaNewWasteFlows edited) `shouldBe` ["used oil"]

            it "refuses a selector that matches nothing" $
                editRefused "matches no exchange" [RemoveExchange (SelectBiosphere (mkUUID 998))]

            describe "a supplier changed on a line" $ do
                -- The same milk sold by another dairy: the database holds the
                -- supplier under other ids, and the cheese still buys from the first.
                let movedTo = UUID.toText highActId <> "_" <> UUID.toText highProdId
                    formulated = importedActivity{activityLines = packExchanges (map withMilkFormula (exchanges importedActivity))}
                    withMilkFormula ex = case ex of
                        TechnosphereExchange{techRole = Input} -> ex{techFormula = Just ExchangeFormula{efName = Just "milk", efText = "8"}}
                        _ -> ex
                    resupply act edits = do
                        otherDairy <- buildFixtureAt highActId highProdId
                        pure (applyExchangeEdits (contextOf otherDairy) edits act)

                it "moves the line and keeps its amount, unit, formula, comment, pedigree and place" $ do
                    result <- resupply formulated [SetSupplier (SelectInput supplierPid) movedTo]
                    case result of
                        Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                        Right edited -> do
                            eaMatched edited `shouldBe` [1]
                            let place act = [i | (i, TechnosphereExchange{techRole = Input}) <- zip [0 :: Int ..] (exchanges act)]
                            place (eaActivity edited) `shouldBe` place formulated
                            map (\ex -> (techFlowId ex, techActivityLinkId ex, techSupplierClaim ex)) (inputsOf (eaActivity edited))
                                `shouldBe` [(highProdId, Just highActId, ClaimById highActId)]
                            map (\ex -> (techAmount ex, techUnitId ex, techFormula ex, techComment ex, techPedigree ex)) (inputsOf (eaActivity edited))
                                `shouldBe` map (\ex -> (techAmount ex, techUnitId ex, techFormula ex, techComment ex, techPedigree ex)) (inputsOf formulated)

                it "links a line that named no supplier" $ do
                    let unlinked = importedActivity{activityLines = packExchanges (exchanges importedActivity <> [unlinkedMilk "DE" 3])}
                    result <- resupply unlinked [SetSupplier (SelectUnlinkedInput supplierProdId (Just (LocationCode "DE"))) movedTo]
                    case result of
                        Left errs -> expectationFailure ("expected acceptance, got " <> show errs)
                        Right edited ->
                            [(techActivityLinkId ex, techAmount ex) | ex <- inputsOf (eaActivity edited), techFlowId ex == highProdId]
                                `shouldBe` [(Just highActId, 3)]

                it "gives no supplier to a waste output or a flow of nature" $ do
                    editRefused "takes no supplier" [SetSupplier (SelectWaste treatPid) supplierPid]
                    editRefused "takes no supplier" [SetSupplier (SelectBiosphere co2Id) supplierPid]

                it "refuses a supplier the database does not hold" $
                    editRefused "input from" [SetSupplier (SelectInput supplierPid) (UUID.toText (mkUUID 997))]

            describe "the comment of a line" $ do
                -- A field using one line of diesel and two of a same fertiliser,
                -- beside the lines of the cheese, one emission among them.
                let field fertiliserComments =
                        importedActivity
                            { activityLines =
                                packExchanges $
                                    filter ((/= Just "second compartment") . exchangeComment) (exchanges importedActivity)
                                        <> (boughtFrom dieselId Nothing : map (boughtFrom fertiliserId) fertiliserComments)
                            }
                    boughtFrom supplier comment = (unlinkedMilk "FR" 2){techActivityLinkId = Just supplier, techComment = comment}
                    dieselId = mkUUID 701
                    fertiliserId = mkUUID 702
                    fromSupplier supplier = SelectInput (UUID.toText supplier <> "_" <> UUID.toText supplierProdId)
                    diesel = fromSupplier dieselId
                    fertiliser = fromSupplier fertiliserId
                    commenting act edits = applyExchangeEdits (contextOf fixtureDb) edits act
                    commented act edits = case commenting act edits of
                        Left errs -> fail ("applyExchangeEdits: " <> show errs)
                        Right edited -> pure edited
                    linesOf = exchanges . eaActivity
                    uncommented ex = case ex of
                        TechnosphereExchange{} -> ex{techComment = Nothing}
                        BiosphereExchange{} -> ex{bioComment = Nothing}
                        WasteExchange{} -> ex{waComment = Nothing}

                it "is written on an input, a waste or an emission, and nothing else moves" $ do
                    let before = field []
                        writes selector = do
                            edited <- commented before [SetComment selector (Just "page 9")]
                            eaMatched edited `shouldBe` [1]
                            map exchangeComment (linesOf edited)
                                `shouldBe` [if lineSelector ex == Just selector then Just "page 9" else exchangeComment ex | ex <- exchanges before]
                            map uncommented (linesOf edited) `shouldBe` map uncommented (exchanges before)
                            activityFacts (eaActivity edited) `shouldBe` activityFacts before
                    mapM_ writes [diesel, SelectWaste treatPid, SelectBiosphere co2Id]

                it "is taken away by none, and by a blank text" $ do
                    -- The milk reads "milk in" before; the diesel has no comment.
                    byNone <- commented (field []) [SetComment (SelectInput supplierPid) Nothing]
                    byBlank <- commented (field []) [SetComment (SelectInput supplierPid) (Just "   ")]
                    linesOf byNone `shouldBe` linesOf byBlank
                    map techComment (inputsOf (eaActivity byNone)) `shouldBe` [Nothing, Nothing]

                it "goes on every line one supplier has, when they all said the same" $ do
                    edited <- commented (field [Nothing, Nothing]) [SetComment fertiliser (Just "page 9")]
                    eaMatched edited `shouldBe` [2]
                    [techComment ex | ex <- inputsOf (eaActivity edited), techActivityLinkId ex == Just fertiliserId]
                        `shouldBe` [Just "page 9", Just "page 9"]

                it "is refused when those lines say different things, a line without a comment being different from one that has one, and a removal being refused too" $ do
                    let refusal comments comment = fromLeft [] (commenting (field comments) [SetComment fertiliser comment])
                        different said =
                            [ describeSelector fertiliser
                                <> ": its "
                                <> T.pack (show (length said))
                                <> " lines have different comments: "
                                <> T.intercalate ", " said
                                <> ". Writing one would erase the other. Remove these lines, which takes their formulas and distributions along, and add each again with its own."
                            ]
                    refusal [Just "page 9", Nothing] (Just "page 12") `shouldBe` different ["\"page 9\"", "none"]
                    refusal [Just "page 9", Nothing] Nothing `shouldBe` different ["\"page 9\"", "none"]
                    refusal [Just "page 9", Just "page 12"] (Just "page 9") `shouldBe` different ["\"page 9\"", "\"page 12\""]

                it "is refused for a line that is not there, as an amount is" $ do
                    let absent = SelectBiosphere (mkUUID 998)
                        refusal edit = fromLeft [] (commenting (field []) [edit])
                    refusal (SetComment absent (Just "page 9")) `shouldBe` refusal (SetAmount absent 1 FromCall KeepSpread)
                    refusal (SetComment absent (Just "page 9")) `shouldSatisfy` any (isInfixOf "matches no exchange")

            it "refuses a provider that is not a process id" $
                -- Otherwise "matches nothing" would send the author looking for
                -- a missing line instead of a mistyped identifier.
                editRefused "is not a process id" [RemoveExchange (SelectInput "milk production")]

            it "refuses a set on the line the remove before it took away" $
                -- Edits apply in order; reordering them into something that
                -- works would not be the edit that was asked for.
                editRefused
                    "matches no exchange"
                    [RemoveExchange (SelectBiosphere co2Id), SetAmount (SelectBiosphere co2Id) 1 FromCall KeepSpread]

            it "reports every defect of an edit list at once" $
                case applyExchangeEdits
                    (contextOf fixtureDb)
                    [ RemoveExchange (SelectBiosphere (mkUUID 998))
                    , SetAmount (SelectInput supplierPid) (0 / 0) FromCall KeepSpread
                    , AddExchange (techInput "nope" 1 Nothing) FromCall
                    ]
                    importedActivity of
                    Right _ -> expectationFailure "expected the edits to be refused"
                    Left errs -> do
                        length errs `shouldBe` 3
                        errs `shouldSatisfy` any (isInfixOf "matches no exchange")
                        errs `shouldSatisfy` any (isInfixOf "finite non-zero")
                        errs `shouldSatisfy` any (isInfixOf "unknown supplier")

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | The shares and the prices stated on the products of a row, in order.
sharesOf :: Row -> [Double]
sharesOf row = [dsPercent share | ex <- exchanges (rowActivity row), Just share <- [exchangeDeclaredShare ex]]

pricesOf :: Row -> [Price]
pricesOf row = [price | TechnosphereExchange{techProperties = stated} <- exchanges (rowActivity row), Just price <- [epPrice stated]]

-- | "Authoring this against that database is refused, and says why."
refusalOf :: Database -> Text -> AuthoredActivity -> Expectation
refusalOf db needle authored =
    case validateAuthored (contextOf db) [authored] of
        Right _ -> expectationFailure ("expected a refusal mentioning " <> show needle)
        Left errs -> errs `shouldSatisfy` any (isInfixOf needle)

resolveOrFail :: Database -> AuthoredActivity -> IO ResolvedInsert
resolveOrFail db authored = case validateAuthored (contextOf db) [authored] of
    Left errs -> fail ("validateAuthored: " <> show errs)
    Right ([r], _) -> pure r
    Right (rs, _) -> fail ("expected one insert, got " <> show (length rs))

contextOf :: Database -> AuthorContext
contextOf db = AuthorContext{acDb = db, acDeps = [], acUnitConfig = defaultUnitConfig}

-- | The fixture with the milk supplier's lines rewritten, every index left as built.
withSupplierLines :: ([Exchange] -> [Exchange]) -> Database -> Database
withSupplierLines f db = db{dbActivities = V.map rewrite (dbActivities db)}
  where
    rewrite :: Activity -> Activity
    rewrite act
        | activityName act == "milk production" = act{activityLines = packExchanges (f (exchanges act))}
        | otherwise = act

-- | A reference input stated in metres, the shape a treatment's would have.
oilInMetres :: Exchange
oilInMetres =
    TechnosphereExchange
        { techFlowId = usedOilId
        , techAmount = 1.0
        , techUnitId = metreUnitId
        , techRole = ReferenceInput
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

-- | A line kept, with its reference role taken away.
unreferenced :: Exchange -> Exchange
unreferenced ex@TechnosphereExchange{techRole = ReferenceProduct} = ex{techRole = Coproduct}
unreferenced ex = ex

-- | A unit table holding three spellings of the kilogram, each a row of its own.
withSpellings :: (UnitConfig -> Expectation) -> Expectation
withSpellings check =
    either
        (expectationFailure . T.unpack)
        check
        (buildFromCSV "name,dimension,factor\nkg,mass,1.0\nkilogram,mass,1.0\nkilo,mass,1.0\n")

-- | A unit table holding the kilogram and three spellings of the tonne, each a row of its own.
withTonnes :: (UnitConfig -> Expectation) -> Expectation
withTonnes check =
    either
        (expectationFailure . T.unpack)
        check
        (buildFromCSV "name,dimension,factor\nkg,mass,1.0\nt,mass,1000\ntonne,mass,1000\nMg,mass,1000\n")

-- | The same database with no activities, used to prove a dependency link resolves.
emptyOf :: Database -> Database
emptyOf db = db{dbActivities = V.empty, dbProcessIdTable = V.empty, dbProcessIdLookup = M.empty}

processKeys :: Database -> S.Set (UUID, UUID)
processKeys = S.fromList . V.toList . dbProcessIdTable

-- | Amounts of the non-reference technosphere inputs of one activity.
inputAmounts :: Database -> UUID -> [Double]
inputAmounts db actUUID =
    [ exchangeAmount ex
    | (key, act) <- zip (V.toList (dbProcessIdTable db)) (V.toList (dbActivities db))
    , fst key == actUUID
    , ex@TechnosphereExchange{techRole = Input} <- exchanges act
    ]

-- | The key 'baseActivity' mints, spelled out so a refusal's wording is pinned.
authoredKeyText :: Text
authoredKeyText = UUID.toText (authoredActivityUUID "cheese, at dairy" "FR") <> "_" <> UUID.toText (authoredProductUUID "cheese" "kg")

baseActivity :: AuthoredActivity
baseActivity =
    AuthoredActivity
        { aaName = "cheese, at dairy"
        , aaLocation = "FR"
        , aaDescription = ["An authored activity."]
        , aaProducts = oneProduct "cheese" 1 "kg"
        , aaExchanges = fromCall []
        , aaEntries = []
        }

-- | Lines whose amounts the call gave.
fromCall :: [AuthoredExchange] -> [AuthoredLine]
fromCall = map (`AuthoredLine` FromCall)

techInput :: Text -> Double -> Maybe Text -> AuthoredExchange
techInput provider amount unit =
    AuthoredTechInput{atiProvider = provider, atiAmount = amount, atiUnit = unit, atiComment = Nothing, atiSpread = Nothing}

wasteOut :: Text -> Double -> Maybe Text -> AuthoredExchange
wasteOut provider amount unit =
    AuthoredWasteOutput{awProvider = provider, awAmount = amount, awUnit = unit, awComment = Nothing, awSpread = Nothing}

{- | Lines that each bring a flow new to a database holding no products or
waste flows of its own: two biosphere flows around a dependency's product and
treatment, so that both kind and order are visible.
-}
mixedNewFlows :: [AuthoredExchange]
mixedNewFlows =
    [ bioOf (FlowByName "Nitrous oxide" air "kg") 0.5 Nothing
    , techInput supplierPid 2 Nothing
    , wasteOut treatPid 1 Nothing
    , bioOf (FlowByName "Methane" air "kg") 0.1 Nothing
    ]

treatPid :: Text
treatPid = UUID.toText treatActId <> "_" <> UUID.toText usedOilId

{- | Insert one resolved activity and read back its single waste-output line as
the activity view describes it, next to the process id its treatment sits at.
-}
insertedWasteOutput :: Database -> ResolvedInsert -> Either Text (ExchangeWithUnit, Text)
insertedWasteOutput db r = do
    db' <- insertActivities defaultUnitConfig [r] db
    pid <- note "the authored activity has no process id" (findProcessId db' (prActivity (insertKey r)) (prProduct (insertKey r)))
    act <- note "the inserted activity is not in the database" (getActivity db' pid)
    treatment <- note "the treatment has no process id" (findProcessId db' treatActId usedOilId)
    case [ewu | ewu <- pfaExchanges (convertActivityForAPI db' pid act), WasteExchange{waIsInput = False} <- [ewuExchange ewu]] of
        [ewu] -> Right (ewu, processIdToText db' treatment)
        other -> Left ("expected one waste output, got " <> T.pack (show (length other)))
  where
    note :: Text -> Maybe a -> Either Text a
    note msg = maybe (Left msg) Right

-- | The biosphere flows one resolved activity points at, in exchange order.
bioFlowIds :: ResolvedInsert -> [UUID]
bioFlowIds r = [flowId | BiosphereExchange{bioFlowId = flowId} <- exchanges (insertActivity r)]

-- | The same database with a second "Carbon dioxide" in air, recorded in another unit.
withTwinFlow :: Database -> Database
withTwinFlow db =
    db{dbBioFlows = M.insert twinFlowId co2Flow{bfId = twinFlowId, bfUnitId = metreUnitId} (dbBioFlows db)}

{- | The same database with a second "Carbon dioxide" in air in the very same
unit - two rows a file left behind, which no stated unit can tell apart.
-}
withSameUnitFlow :: Database -> Database
withSameUnitFlow db =
    db{dbBioFlows = M.insert sameUnitFlowId co2Flow{bfId = sameUnitFlowId} (dbBioFlows db)}

twinFlowId, sameUnitFlowId :: UUID
twinFlowId = mkUUID 6
sameUnitFlowId = mkUUID 7

bioOf :: FlowRef -> Double -> Maybe Text -> AuthoredExchange
bioOf flow amount unit =
    AuthoredBio
        { abFlow = flow
        , abDirection = Emission
        , abAmount = amount
        , abUnit = unit
        , abComment = Nothing
        , abSpread = Nothing
        }

air :: Compartment
air = Compartment{compartmentName = Air, compartmentSub = Nothing}

-- ---------------------------------------------------------------------------
-- Fixture: an activity as a database file would have brought it in
-- ---------------------------------------------------------------------------

{- | Everything about an activity except its inventory. An edit must carry all
of it through untouched, and it is exactly what a re-description would lose,
since an authored activity has none of it to state.
-}
type ActivityFacts =
    ( (Text, Text, [Text], Text)
    , (M.Map Text Text, M.Map Text (S.Set Text))
    , M.Map Text Parameter
    , Maybe DeclaredShare
    )

activityFacts :: Activity -> ActivityFacts
activityFacts act =
    ( (activityName act, activityLocation act, activityDescription act, activityUnit act)
    , (activityClassification act, activitySynonyms act)
    , activityParameters act
    , activityReferenceShare act
    )

importedActId, importedProdId, coproductId :: UUID
importedActId = mkUUID 20
importedProdId = mkUUID 21
coproductId = mkUUID 22

importedPid, coproductPid :: Text
importedPid = UUID.toText importedActId <> "_" <> UUID.toText importedProdId
coproductPid = UUID.toText importedActId <> "_" <> UUID.toText coproductId

milkPedigree :: Pedigree
milkPedigree =
    Pedigree
        { pedReliability = 2
        , pedCompleteness = 3
        , pedTemporal = 4
        , pedGeographical = 5
        , pedTechnological = 1
        }

{- | An imported activity, with everything on it that authoring cannot express:
a coproduct, a classification, synonyms, parameters, an allocation, a pedigree.
Its inventory holds one line of every addressable kind, plus two emissions of
one substance (a selector matching more than one line) and a waste input (a
line no selector reaches).
-}
importedActivity :: Activity
importedActivity =
    Activity
        { activityName = "cheese production"
        , activityDescription = ["Imported from a database file, never authored."]
        , activityDocumentation = []
        , activitySynonyms = M.singleton "en" (S.fromList ["cheese making"])
        , activityClassification = M.singleton "ISIC rev.4" "1050:Manufacture of dairy products"
        , activityLocation = "FR"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = importedProdId
                    , techAmount = 1.0
                    , techUnitId = kgUnitId
                    , techRole = ReferenceProduct
                    , techActivityLinkId = Just importedActId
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
                , TechnosphereExchange
                    { techFlowId = coproductId
                    , techAmount = 0.3
                    , techUnitId = kgUnitId
                    , techRole = Coproduct
                    , techActivityLinkId = Just importedActId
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
                , TechnosphereExchange
                    { techFlowId = supplierProdId
                    , techAmount = 8.0
                    , techUnitId = kgUnitId
                    , techRole = Input
                    , techActivityLinkId = Just supplierActId
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = "FR"
                    , techComment = Just "milk in"
                    , techPedigree = Just milkPedigree
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
                , BiosphereExchange
                    { bioFlowId = co2Id
                    , bioAmount = 1.2
                    , bioUnitId = kgUnitId
                    , bioDirection = Emission
                    , bioLocation = ""
                    , bioComment = Nothing
                    , bioPedigree = Nothing
                    , bioFormula = Nothing
                    , bioSpread = Nothing
                    }
                , BiosphereExchange
                    { bioFlowId = co2Id
                    , bioAmount = 0.4
                    , bioUnitId = kgUnitId
                    , bioDirection = Emission
                    , bioLocation = "FR"
                    , bioComment = Just "second compartment"
                    , bioPedigree = Nothing
                    , bioFormula = Nothing
                    , bioSpread = Nothing
                    }
                , WasteExchange
                    { waFlowId = usedOilId
                    , waAmount = 0.5
                    , waUnitId = kgUnitId
                    , waIsInput = False
                    , waActivityLinkId = Just treatActId
                    , waSupplierClaim = ClaimByProduct
                    , waLocation = ""
                    , waComment = Nothing
                    , waPedigree = Nothing
                    , waFormula = Nothing
                    , waSpread = Nothing
                    }
                , WasteExchange
                    { waFlowId = usedOilId
                    , waAmount = 0.2
                    , waUnitId = kgUnitId
                    , waIsInput = True
                    , waActivityLinkId = Just treatActId
                    , waSupplierClaim = ClaimByProduct
                    , waLocation = ""
                    , waComment = Nothing
                    , waPedigree = Nothing
                    , waFormula = Nothing
                    , waSpread = Nothing
                    }
                ]
        , activityParameters = M.singleton "yield" (Parameter (CalculatedParameter "0.9 * 0.94" (Just 0.846)) Nothing "")
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

-- | Milk bought with no supplier named, at a location.
unlinkedMilk :: Text -> Double -> Exchange
unlinkedMilk location amount =
    TechnosphereExchange
        { techFlowId = supplierProdId
        , techAmount = amount
        , techUnitId = kgUnitId
        , techRole = Input
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = LocationCode location
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

-- | Used oil sent to no treatment named.
unlinkedOil :: Exchange
unlinkedOil =
    WasteExchange
        { waFlowId = usedOilId
        , waAmount = 0.7
        , waUnitId = kgUnitId
        , waIsInput = False
        , waActivityLinkId = Nothing
        , waSupplierClaim = ClaimByProduct
        , waLocation = ""
        , waComment = Nothing
        , waPedigree = Nothing
        , waFormula = Nothing
        , waSpread = Nothing
        }

-- ---------------------------------------------------------------------------
-- Fixture: one supplier producing "milk" in kg, emitting CO2
-- ---------------------------------------------------------------------------

buildFixture :: IO Database
buildFixture = buildFixtureAt supplierActId supplierProdId

{- | The same fixture with the supplier under chosen UUIDs, high ones sort
after any authored key, which forces a renumbering on insert.
-}
buildFixtureAt :: UUID -> UUID -> IO Database
buildFixtureAt actId prodId = do
    r <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities =
                    M.fromList
                        [ ((actId, prodId), supplierActivityAt actId prodId)
                        , ((treatActId, usedOilId), treatmentActivity)
                        ]
                , sdbTechFlows =
                    M.fromList
                        [ (prodId, milkFlowAt prodId)
                        , (usedOilId, usedOilFlow)
                        ]
                , sdbBioFlows = M.singleton co2Id co2Flow
                , sdbWasteFlows = M.singleton usedOilId usedOilWasteFlow
                , sdbUnits = unitTable
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . show) pure r

{- | The same fixture with a second product on the treatment, so its activity
UUID answers to two process ids. Which of them a waste output resolves to is
then a real question, and only the pair the matrix routes on answers it.
-}
buildTwoProductTreatment :: IO Database
buildTwoProductTreatment = do
    r <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities =
                    M.fromList
                        [ ((supplierActId, supplierProdId), supplierActivityAt supplierActId supplierProdId)
                        , ((treatActId, usedOilId), treatmentWithHeat)
                        , ((treatActId, heatId), treatmentWithHeat)
                        ]
                , sdbTechFlows =
                    M.fromList
                        [ (supplierProdId, milkFlowAt supplierProdId)
                        , (usedOilId, usedOilFlow)
                        , (heatId, heatFlow)
                        ]
                , sdbBioFlows = M.singleton co2Id co2Flow
                , sdbWasteFlows = M.singleton usedOilId usedOilWasteFlow
                , sdbUnits = unitTable
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . show) pure r

{- | A database that declares no biosphere flow at all, bio vocabulary can
only come from a dependency.
-}
buildBareFixture :: IO Database
buildBareFixture = do
    let act = supplierActivityAt supplierActId supplierProdId
        noBio = act{activityLines = packExchanges (filter isTechnosphereExchange (exchanges act))}
    r <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = M.singleton (supplierActId, supplierProdId) noBio
                , sdbTechFlows = M.singleton supplierProdId (milkFlowAt supplierProdId)
                , sdbBioFlows = M.empty
                , sdbWasteFlows = M.empty
                , sdbUnits = unitTable
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . show) pure r

mkUUID :: Int -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

supplierActId, supplierProdId, co2Id, treatActId, usedOilId, heatId, highActId, highProdId, kgUnitId, itemUnitId, metreUnitId :: UUID
supplierActId = mkUUID 1
supplierProdId = mkUUID 2
co2Id = mkUUID 3
treatActId = mkUUID 4
usedOilId = mkUUID 5
heatId = mkUUID 30
highActId = UUID.fromWords64 maxBound 1
highProdId = UUID.fromWords64 maxBound 2
kgUnitId = mkUUID 10
itemUnitId = mkUUID 11
metreUnitId = mkUUID 12

supplierPid :: Text
supplierPid = UUID.toText supplierActId <> "_" <> UUID.toText supplierProdId

unitTable :: M.Map UUID Unit
unitTable =
    M.fromList
        [ (kgUnitId, Unit{unitId = kgUnitId, unitName = "kg", unitSymbol = "kg", unitComment = ""})
        , (itemUnitId, Unit{unitId = itemUnitId, unitName = "item", unitSymbol = "item", unitComment = ""})
        , (metreUnitId, Unit{unitId = metreUnitId, unitName = "m", unitSymbol = "m", unitComment = ""})
        ]

milkFlowAt :: UUID -> TechnosphereFlow
milkFlowAt prodId =
    TechnosphereFlow
        { tfId = prodId
        , tfName = "milk"
        , tfUnitId = kgUnitId
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

co2Flow :: BiosphereFlow
co2Flow =
    BiosphereFlow
        { bfId = co2Id
        , bfName = "Carbon dioxide"
        , bfUnitId = kgUnitId
        , bfSynonyms = M.empty
        , bfCAS = readCas "124-38-9"
        , bfSubstanceId = Nothing
        , bfCompartment = Just air
        }

{- | The same waste declared on the waste axis. A treatment's reference stays a
technosphere product while the lines that send waste to it sit on the waste
axis, so an import declares the flow in both tables.
-}
usedOilWasteFlow :: WasteFlow
usedOilWasteFlow =
    WasteFlow
        { wfId = usedOilId
        , wfName = "used oil"
        , wfUnitId = kgUnitId
        , wfSynonyms = M.empty
        , wfCAS = CasAbsent
        , wfSubstanceId = Nothing
        }

-- | The heat a treatment recovers, its second product.
heatFlow :: TechnosphereFlow
heatFlow =
    TechnosphereFlow
        { tfId = heatId
        , tfName = "heat, recovered"
        , tfUnitId = kgUnitId
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

usedOilFlow :: TechnosphereFlow
usedOilFlow =
    TechnosphereFlow
        { tfId = usedOilId
        , tfName = "used oil"
        , tfUnitId = kgUnitId
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

{- | The same treatment, recovering heat as a second product. Its activity UUID
then answers to two process ids, only one of which treats the waste.
-}
treatmentWithHeat :: Activity
treatmentWithHeat =
    treatmentActivity
        { activityLines =
            packExchanges $
                exchanges treatmentActivity
                    ++ [ TechnosphereExchange
                            { techFlowId = heatId
                            , techAmount = 3.0
                            , techUnitId = kgUnitId
                            , techRole = Coproduct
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
                       ]
        }

{- | A treatment process: its only reference is an input, so it has no
produced unit for the matrix to convert into.
-}
treatmentActivity :: Activity
treatmentActivity =
    Activity
        { activityName = "waste oil incineration"
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "FR"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = usedOilId
                    , techAmount = 1.0
                    , techUnitId = kgUnitId
                    , techRole = ReferenceInput
                    , techActivityLinkId = Just treatActId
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
                ]
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

supplierActivityAt :: UUID -> UUID -> Activity
supplierActivityAt actId prodId =
    Activity
        { activityName = "milk production"
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "FR"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = prodId
                    , techAmount = 1.0
                    , techUnitId = kgUnitId
                    , techRole = ReferenceProduct
                    , techActivityLinkId = Just actId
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
                , BiosphereExchange
                    { bioFlowId = co2Id
                    , bioAmount = 1.2
                    , bioUnitId = kgUnitId
                    , bioDirection = Emission
                    , bioLocation = ""
                    , bioComment = Nothing
                    , bioPedigree = Nothing
                    , bioFormula = Nothing
                    , bioSpread = Nothing
                    }
                ]
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }
