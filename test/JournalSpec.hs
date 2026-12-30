{-# LANGUAGE OverloadedStrings #-}

{- | Tests for the edit journal ("Database.Journal").

The journal is what makes an edit outlive the process without rewriting the
database's own files, so two properties carry the whole design: what it writes
it can read back, and replaying it produces the database the edit produced.
The rest is about the ways a file can be wrong, and each of them says so
rather than quietly losing an edit.
-}
module JournalSpec (spec) where

import Control.Monad (foldM, forM_, void)
import Data.Aeson (Value, decodeStrict, toJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (isRight)
import Data.JournalFile (Channel (..), noOrigin, sourceFrom)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Store (encode)
import Data.Text (Text, isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import SubstanceRegistry (CASNumber, Cas (..), readCas)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import TestHelpers (casNumber, createdAs, insertKey)

import Database (buildDatabaseWithMatrices)
import Database.ActivityEntry (ActivityEntry, EntryKind (..), EntryText (..), readEntry)
import Database.Author (
    ActivityText (..),
    AmountFrom (..),
    AtLeastTwo (..),
    AuthorContext (..),
    AuthoredActivity (..),
    AuthoredExchange (..),
    AuthoredLine (..),
    AuthoredPrice (..),
    AuthoredProduct (..),
    AuthoredProducts (..),
    ExchangeEdit (..),
    ExchangeSelector (..),
    FlowRef (..),
    SpreadEdit (..),
    authoredActivityUUID,
    authoredProductUUID,
    editingContext,
    oneProduct,
    productsOf,
    sharedBy,
    validateAuthored,
 )
import Database.Journal (
    Change (..),
    CreatedProcess (..),
    EditLine (..),
    Entry (..),
    FlowLine (..),
    JournalEvent,
    JournalOp (..),
    ParameterLine (..),
    Prior (..),
    ProductsChange (..),
    Refiling (..),
    Stated (..),
    appendEvent,
    applyOp,
    applyOps,
    journalPath,
    noteFrom,
    nothingStated,
    readJournal,
    replayJournal,
 )
import Database.Rebuild (insertActivities, resolveProcess)
import Types (
    Activity (..),
    AllocationProperty (..),
    Applicable (..),
    BioDirection (..),
    BiosphereFlow (..),
    BlockKey (..),
    BuildInputs (..),
    Compartment (..),
    Database (..),
    DatasetDates (..),
    DocSection (..),
    Edition (..),
    Exchange (..),
    ExchangeLocation (..),
    ExchangeProperties (..),
    FileReading (..),
    LocationSource (..),
    Medium (..),
    NamedSubcompartment (..),
    Parameter (..),
    ParameterDefinition (..),
    Price (..),
    ProcessRef (..),
    QualityRating (..),
    ReferenceConvention (..),
    SimpleDatabase (..),
    StatedAmount (..),
    SupplierClaim (..),
    TechRole (..),
    TechnosphereFlow (..),
    UUID,
    Uncertainty (..),
    Unit (..),
    exchangeComment,
    exchangeUnitId,
    exchanges,
    flowCasIn,
    getActivity,
    gradeFromHalves,
    noDates,
    noDocumentation,
    noEdition,
    noProperties,
    noQualityRating,
    packExchanges,
    processRefText,
    yearNumber,
 )
import UnitConversion (buildFromCSV, defaultUnitConfig)
import WholeProcessFixture (byShares, molassesMade, perKilogram, productsSetAs, pulpMade, sameProcesses, sugarMade, threeMade, writtenFactory, writtenKey)

rightOf :: Either Text a -> Maybe a
rightOf = either (const Nothing) Just

spec :: Spec
spec = do
    fixture <- runIO buildFixture
    dependency <- runIO buildDepFixture
    spellings <- runIO (either (fail . T.unpack) pure (buildFromCSV spellingsCSV))
    let ctx = AuthorContext{acDb = fixture, acDeps = [], acUnitConfig = defaultUnitConfig}
        cheeseKey = mintedKey fixture cheese

    describe "Database.Journal (codec)" $ do
        it "writes the shape it documents" $
            -- A golden on names and nesting rather than on bytes: what has to
            -- stay stable is the vocabulary on disk, not the order aeson
            -- happens to serialize an object in.
            Just (toJSON (event (Created [createdAs "a_b" cheese])))
                `shouldBe` (decodeStrict expectedCreateJSON :: Maybe Value)

        it "writes a process of one product as it always has" $
            Aeson.encode (event (Created [createdAs "a_b" cheese{aaExchanges = [AuthoredLine usedOilOut FromCall]}]))
                `shouldBe` "{\"activities\":[{\"description\":[\"An authored activity.\"],\"exchanges\":[{\"amount\":0.2,\"kind\":\"waste\",\"provider\":\"00000000-0000-0001-0000-000000000000_00000000-0000-0002-0000-000000000000\"}],\"location\":\"FR\",\"name\":\"cheese, at dairy\",\"product\":{\"amount\":1,\"name\":\"cheese\",\"unit\":\"kg\"}}],\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"create\",\"v\":1,\"written\":[\"a_b\"]}"

        it "writes the products, the key and their identifiers" $ do
            let line = factoryLine (writtenFactory (SharedByProperty Price threeMade)){aaExchanges = [AuthoredLine usedOilOut FromCall]}
            Just (toJSON line) `shouldBe` (decodeStrict expectedWholeJSON :: Maybe Value)

        it "reads back what it writes" $ do
            let weighed = sugarMade{apWetMass = Just (StatedAmount "kg" 1), apDryMass = Just (StatedAmount "kg" 0.99)}
                lines' =
                    map
                        (factoryLine . writtenFactory)
                        [ byShares 70 20 10
                        , SharedByProperty Price threeMade
                        , SharedByProperty Price (AtLeastTwo weighed molassesMade [])
                        , SharedByProperty DryMass (AtLeastTwo weighed weighed{apName = "molasses"} [])
                        , SharedByProperty WetMass (AtLeastTwo weighed weighed{apName = "molasses", apPrice = Nothing} [])
                        ]
            map (decodeStrict . BL.toStrict . Aeson.encode) lines' `shouldBe` map Just lines'

        it "writes a process of one product with its price under products, shared by nothing" $ do
            let priced = event (Created [createdAs "f_s" (writtenFactory (OneProduct sugarMade))])
                written = BL.toStrict (Aeson.encode priced)
            decodeStrict written `shouldBe` Just priced
            written `shouldSatisfy` BS.isInfixOf "\"products\":[{"
            written `shouldSatisfy` not . BS.isInfixOf "sharedBy"
            written `shouldSatisfy` not . BS.isInfixOf "\"product\":"

        it "refuses a line whose processes and identifiers differ in number" $
            withJournalFile
                ["{\"v\":1,\"at\":\"now\",\"op\":\"create\",\"activities\":[{\"name\":\"a\",\"location\":\"FR\",\"description\":[],\"product\":{\"name\":\"a\",\"amount\":1,\"unit\":\"kg\"},\"exchanges\":[]}],\"written\":[\"a_b\",\"c_d\"]}", deleteLine]
                (`shouldSatisfy` failsWith "the line adds processes and gives identifiers in different numbers: 1 and 2")

        it "reads the word a process is shared by, and refuses one that names nothing" $ do
            let sharedLine word = "{\"v\":1,\"at\":\"now\",\"op\":\"create\",\"activities\":[{\"name\":\"a\",\"location\":\"FR\",\"description\":[],\"products\":[{\"name\":\"b\",\"amount\":1,\"unit\":\"kg\"},{\"name\":\"c\",\"amount\":1,\"unit\":\"kg\"}],\"sharedBy\":\"" <> word <> "\",\"exchanges\":[]}],\"written\":[[\"a_b\",\"a_c\"]]}"
                wordsOf journal = [sharedBy (aaProducts activity) | Entry{jeOp = Change _ (Created created)} <- journal, CreatedProcess activity _ <- created]
            withJournalFile [sharedLine "dry mass", deleteLine] ((`shouldBe` Right [Just (By DryMass)]) . fmap wordsOf)
            withJournalFile [sharedLine "colour", deleteLine] (`shouldSatisfy` failsWith "expected one of price | wet mass | dry mass | shares, got: colour")

        it "refuses a share on the product of a process stating one" $
            withJournalFile
                ["{\"v\":1,\"at\":\"now\",\"op\":\"create\",\"activities\":[{\"name\":\"a\",\"location\":\"FR\",\"description\":[],\"product\":{\"name\":\"b\",\"amount\":1,\"unit\":\"kg\",\"share\":100},\"exchanges\":[]}],\"written\":[\"a_b\"]}", deleteLine]
                (`shouldSatisfy` failsWith "b has a share, which counts only when the process is shared by shares")

        it "refuses a process stating one product and several" $
            withJournalFile
                ["{\"v\":1,\"at\":\"now\",\"op\":\"create\",\"activities\":[{\"name\":\"a\",\"location\":\"FR\",\"product\":{\"name\":\"a\",\"amount\":1,\"unit\":\"kg\"},\"products\":[{\"name\":\"a\",\"amount\":1,\"unit\":\"kg\"}],\"exchanges\":[]}],\"written\":[\"a_b\"]}", deleteLine]
                (`shouldSatisfy` failsWith "product or products, not both")

        it "writes the shape an inventory edit documents" $
            Just (toJSON (event editedInventory))
                `shouldBe` (decodeStrict expectedEditJSON :: Maybe Value)

        it "reads a line written before reasons and earlier values were kept" $
            decodeStrict expectedEditJSON `shouldBe` Just (event editedInventory)

        it "writes a reason only when one is given" $ do
            noteFrom "   " `shouldBe` Nothing
            noteFrom "" `shouldBe` Nothing
            Just (toJSON (Entry "now" Nothing Nothing (Change (Stated (noteFrom " Measured on site ") Nothing) (Deleted []))))
                `shouldBe` decodeStrict "{\"v\":1,\"at\":\"now\",\"op\":\"delete\",\"targets\":[],\"note\":\"Measured on site\"}"

        it "writes a source beside the reason, and reads it back" $ do
            let sourced = Entry "now" Nothing Nothing (Change (Stated Nothing (rightOf (sourceFrom "Camplone 2025" (Just 7) (Just "63 kg N/ha")))) (Deleted []))
            Just (toJSON sourced)
                `shouldBe` decodeStrict "{\"v\":1,\"at\":\"now\",\"op\":\"delete\",\"targets\":[],\"source\":{\"document\":\"Camplone 2025\",\"page\":7,\"passage\":\"63 kg N/ha\"}}"
            decodeStrict (BL.toStrict (Aeson.encode sourced)) `shouldBe` Just sourced

        it "still reads a source carrying a key a later engine added" $
            (statedSource . changeStated . jeOp <$> (decodeStrict "{\"v\":1,\"at\":\"now\",\"op\":\"delete\",\"targets\":[],\"source\":{\"document\":\"d\",\"doi\":\"10.1/x\"}}" :: Maybe JournalEvent))
                `shouldBe` Just (rightOf (sourceFrom "d" Nothing Nothing))

        it "reads back every event it writes" $
            -- One event per operation, and one exchange per kind, so a field
            -- lost in the codec cannot hide behind the others.
            mapM_ (\written -> decodeStrict (BL.toStrict (Aeson.encode written)) `shouldBe` Just written) richEvents

        it "marks an added line whose amount the person typed, and only that line" $ do
            let typedLine = event (edited supplierPid [(AddExchange usedOilOut TypedByPerson, 1), (AddExchange usedOilOut FromCall, 1)])
                written = BL.toStrict (Aeson.encode typedLine)
            decodeStrict written `shouldBe` Just typedLine
            T.count "\"typed\":true" (TE.decodeUtf8 written) `shouldBe` 1

        it "marks an amount set that the person typed, and only that one" $ do
            let set = event (edited supplierPid [(SetAmount (SelectBiosphere co2Id) 3 TypedByPerson KeepSpread, 1), (SetAmount (SelectInput supplierPid) 4 FromCall KeepSpread, 1)])
                written = BL.toStrict (Aeson.encode set)
            decodeStrict written `shouldBe` Just set
            T.count "\"typed\":true" (TE.decodeUtf8 written) `shouldBe` 1

        it "marks a created line whose amount the person typed, and only that line" $ do
            let created = event (Created [createdAs "a_b" cheese{aaExchanges = [AuthoredLine usedOilOut TypedByPerson, AuthoredLine usedOilOut FromCall]}])
                written = BL.toStrict (Aeson.encode created)
            decodeStrict written `shouldBe` Just created
            T.count "\"typed\":true" (TE.decodeUtf8 written) `shouldBe` 1

    describe "Database.Journal (file)" $ do
        it "reads a database that has never been edited as an empty journal" $
            withSystemTempDirectory "journal" $ \home ->
                readJournal home `shouldReturn` Right []

        it "appends and reads back in order" $
            withSystemTempDirectory "journal" $ \home -> do
                mapM_ (appendOrFail home . jeOp) richEvents
                read' <- readJournal home
                fmap (map jeOp) read' `shouldBe` Right (map jeOp richEvents)

        it "refuses a version it does not read" $
            withJournalFile
                ["{\"v\":2,\"at\":\"now\",\"op\":\"delete\",\"targets\":[]}"]
                (`shouldSatisfy` failsWith "version 2")

        it "refuses a line it cannot parse, naming it" $
            withJournalFile
                [deleteLine, "{ this is not json", deleteLine]
                (`shouldSatisfy` failsWith "line 2")

        it "drops a torn last line, because its edit was never acknowledged" $
            -- The line is written and flushed before the caller is told the
            -- edit happened, so a half-written final line belongs to an edit
            -- nobody knows about.
            withJournalFile
                [deleteLine, deleteLine, "{\"v\":1,\"at\":\"now\",\"op\":\"del"]
                (\result -> fmap length result `shouldBe` Right 2)

        it "never fuses an edit onto the torn tail a crash left behind" $
            -- A torn tail has no newline, so a blind append would glue the
            -- next line onto it, and that line's edit IS acknowledged. The
            -- append truncates the tail first: what is dropped is exactly the
            -- unacknowledged debris, never the edit being recorded.
            withSystemTempDirectory "journal" $ \home -> do
                appendOrFail home (Change nothingStated (Deleted ["a_b"]))
                appendFile (journalPath home) "{\"v\":1,\"at\":\"now\",\"op\":\"del"
                appendOrFail home (Change nothingStated (Deleted ["c_d"]))
                read' <- readJournal home
                fmap (map (changeOp . jeOp)) read' `shouldBe` Right [Deleted ["a_b"], Deleted ["c_d"]]

    describe "Database.Journal (replay)" $ do
        it "applies a create" $
            case replayJournal ctx [event (Created [createdAs cheeseKey cheese])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> processKeys db `shouldBe` S.insert cheeseKey (processKeys fixture)

        it "records one row for a unit the database lacks, whichever spelling comes next" $ do
            -- The fixture records kilograms only. A process per tonne mints a
            -- row for the tonne, and a later line in "tonne" finds that row
            -- rather than minting a second one of the same unit.
            tonnes <- either (fail . T.unpack) pure (buildFromCSV "name,dimension,factor\nkg,mass,1.0\nt,mass,1000\ntonne,mass,1000\n")
            let withTonnes = ctx{acUnitConfig = tonnes}
                perTonne = cheese{aaProducts = oneProduct "cheese" 1 "t"}
                tonneKey = either (const "the activity does not resolve") (\(rs, _) -> T.concat (map (processRefText . insertKey) rs)) (validateAuthored withTonnes [perTonne])
                addTonne = AuthoredTechInput{atiProvider = supplierPid, atiAmount = 0.5, atiUnit = Just "tonne", atiComment = Nothing, atiSpread = Nothing}
                journal =
                    [ event (Created [createdAs tonneKey perTonne])
                    , event (Edited tonneKey [EditLine (AddExchange addTonne FromCall) 1 (Prior [])])
                    ]
            case replayJournal withTonnes journal of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> do
                    let added = M.difference (dbUnits db) (dbUnits fixture)
                    map unitName (M.elems added) `shouldBe` ["t"]
                    [ex | act <- V.toList (dbActivities db), ex <- exchanges act, M.notMember (exchangeUnitId ex) (dbUnits db)] `shouldBe` []

        it "keeps a process's identity once a dependency names its unit another way" $ do
            -- Written in "t" when no row said "t": the write minted one, and
            -- the identity came from it. A dependency added since brings a
            -- "tonne" row, which answers "t" on replay; the identity the
            -- journal recorded must still be the one the process gets, and
            -- the second activity of the batch keeps its own.
            let perTonne = cheese{aaProducts = oneProduct "cheese" 1 "t"}
                written = map (processRefText . insertKey) (either (const []) fst (validateAuthored ctx{acUnitConfig = spellings} [perTonne, butter]))
                later = editingContext spellings fixture [dependency{dbUnits = M.insert tonneUnitId (namedUnit tonneUnitId "tonne") (dbUnits dependency)}]
            length written `shouldBe` 2
            case replayJournal later [event (Created (zipWith createdAs written [perTonne, butter]))] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> S.fromList written `S.isSubsetOf` processKeys db `shouldBe` True

        it "replays twins whose units are one unit spelt twice, and rewrites the second" $ do
            -- A database with rows "kg" and "kilogram" held two processes,
            -- one per row, before identities followed the unit. They stay two.
            let twin = cheese{aaProducts = oneProduct "cheese" 1 "kilogram"}
                withKilogram = fixture{dbUnits = M.insert kilogramUnitId (namedUnit kilogramUnitId "kilogram") (dbUnits fixture)}
                twinKey = processRefText (ProcessRef (authoredActivityUUID (aaName twin) (aaLocation twin)) (authoredProductUUID "cheese" "kilogram"))
                journal =
                    [ event (Created [createdAs cheeseKey cheese])
                    , event (Created [createdAs twinKey twin])
                    , event (Replaced twinKey twin{aaProducts = oneProduct "cheese" 2 "kilogram"})
                    ]
            case replayJournal ctx{acDb = withKilogram, acUnitConfig = spellings} journal of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> S.fromList [cheeseKey, twinKey] `S.isSubsetOf` processKeys db `shouldBe` True

        it "takes a process restated under another spelling of its unit for the one already there" $ do
            -- The database has a "kilogram" row of its own, so the restatement
            -- would otherwise mint from that row a twin of the cheese per "kg".
            let withKilogram = fixture{dbUnits = M.insert kilogramUnitId (namedUnit kilogramUnitId "kilogram") (dbUnits fixture)}
            withCheese <- either (fail . T.unpack) pure (replayJournal ctx{acDb = withKilogram} [event (Created [createdAs cheeseKey cheese])])
            fmap (map (processRefText . insertKey) . fst) (validateAuthored ctx{acDb = withCheese, acUnitConfig = spellings} [cheese{aaProducts = oneProduct "cheese" 1 "kilogram"}])
                `shouldBe` Right [cheeseKey]

        it "gives the same database every time it is replayed" $
            let journal = [event (Created [createdAs cheeseKey cheese]), event (Replaced cheeseKey cheese{aaProducts = oneProduct "cheese" 2 "kg"})]
             in fmap processKeys (replayJournal ctx journal)
                    `shouldBe` fmap processKeys (replayJournal ctx journal)

        it "gives the same database with or without a source and a channel" $
            let plain = event (Created [createdAs cheeseKey cheese])
                cited = plain{jeVia = Just ThroughMcp, jeOp = (jeOp plain){changeStated = Stated Nothing (rightOf (sourceFrom "d" Nothing Nothing))}}
             in fmap processKeys (replayJournal ctx [cited])
                    `shouldBe` fmap processKeys (replayJournal ctx [plain])

        it "applies a delete, leaving the database it started from" $
            case replayJournal ctx [event (Created [createdAs cheeseKey cheese]), event (Deleted [cheeseKey])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> processKeys db `shouldBe` processKeys fixture

        it "refuses an identity that no longer mints the same way" $
            -- The guard the whole file exists for: if minting ever moves, a
            -- replay must stop rather than land the activity somewhere else.
            replayOutcome ctx [event (Created [createdAs "8f3c-not-what-this-mints" cheese])]
                `shouldSatisfy` failsWith "now mints"

        it "gives the same database by replay as by writing" $ do
            let marketCtx = ctx{acUnitConfig = spellings}
                factory = (writtenFactory (SharedByProperty Price threeMade)){aaExchanges = [AuthoredLine usedOilOut FromCall]}
            resolved <- either (fail . show) (pure . fst) (validateAuthored marketCtx [factory])
            live <- either (fail . T.unpack) pure (insertActivities spellings resolved fixture)
            M.size (dbBlocks live) `shouldBe` 1
            either (fail . T.unpack) (sameProcesses live) (replayJournal marketCtx [factoryLine factory])

        it "keeps the process of a product that takes nothing, by a share of 0 % or a price of 0" $ do
            let marketCtx = ctx{acUnitConfig = spellings}
                free = molassesMade{apPrice = (\price -> price{aqAmount = 0}) <$> apPrice molassesMade}
                usedOilOf db key = do
                    act <- either (fail . T.unpack) (maybe (fail "no process") pure . getActivity db) (resolveProcess db key)
                    pure (sum [waAmount ex | ex@WasteExchange{} <- exchanges act])
            forM_ [(byShares 70 30 0, [False, False, True]), (SharedByProperty Price (AtLeastTwo sugarMade free [pulpMade]), [False, True, False])] $ \(products, takesNothing) -> do
                let factory = (writtenFactory products){aaExchanges = [AuthoredLine usedOilOut FromCall]}
                resolved <- either (fail . show) (pure . fst) (validateAuthored marketCtx [factory])
                live <- either (fail . T.unpack) pure (insertActivities spellings resolved fixture)
                oil <- traverse (usedOilOf live) (NE.toList (factoryKeys factory))
                map (== 0) oil `shouldBe` takesNothing
                sum oil `shouldSatisfy` (< 1e-9) . abs . subtract 0.2
                either (fail . T.unpack) (sameProcesses live) (replayJournal marketCtx [factoryLine factory])

        it "refuses the identifier of any one product that no longer mints the same way" $ do
            let marketCtx = ctx{acUnitConfig = spellings}
                factory = writtenFactory (SharedByProperty Price threeMade)
                replayedAs keys = replayOutcome marketCtx [event (Created [CreatedProcess factory keys])]
            replayedAs (factoryKeys factory) `shouldBe` Right ()
            forM_ [0, 1, 2] $ \rank ->
                replayedAs (NE.zipWith (\i key -> if i == rank then "8f3c-not-what-this-mints" else key) (0 :| [1 :: Int ..]) (factoryKeys factory))
                    `shouldSatisfy` failsWith "now mint"
            replayedAs (NE.head (factoryKeys factory) :| []) `shouldSatisfy` failsWith "now mint"

        it "replays two processes of one name and place written before" $ do
            let whey = cheese{aaProducts = oneProduct "whey" 1 "kg"}
                wheyKey = mintedKey fixture whey
                journals =
                    [ [event (Created [createdAs cheeseKey cheese, createdAs wheyKey whey])]
                    , [event (Created [createdAs cheeseKey cheese]), event (Created [createdAs wheyKey whey])]
                    ]
            forM_ journals $ \journal -> do
                db <- either (fail . T.unpack) pure (replayJournal ctx journal)
                processKeys db `shouldBe` S.fromList [cheeseKey, wheyKey] <> processKeys fixture
                M.size (dbBlocks db) `shouldBe` 0

        it "names the event that failed" $
            replayOutcome ctx [event (Deleted [cheeseKey]), event (Created [createdAs cheeseKey cheese])]
                `shouldSatisfy` failsWith "journal event 1 (delete)"

        it "refuses a delete that would leave no process read from elsewhere" $
            -- The supplier was read from the fixture, not written here: a
            -- replay that would empty the database stops, as the live delete does.
            replayOutcome ctx [event (Deleted [supplierPid])]
                `shouldSatisfy` failsWith "no processes"

        it "refuses a delete of something the database does not have" $
            replayOutcome ctx [event (Deleted [cheeseKey])]
                `shouldSatisfy` failsWith "Unknown process id"

        it "refuses a replace whose description no longer addresses its target" $
            replayOutcome ctx [event (Replaced supplierPid cheese)]
                `shouldSatisfy` failsWith "now mints"

        it "edits an inventory in place, leaving the activity's identity alone" $
            case replayJournal ctx [event (edited supplierPid [(SetAmount (SelectBiosphere co2Id) 3 FromCall KeepSpread, 1)])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> do
                    processKeys db `shouldBe` processKeys fixture
                    emissionsOf db `shouldBe` [3]

        it "shows the comment written on a line once the database is reopened, and none once it is taken away" $
            withSystemTempDirectory "journal" $ \home -> do
                let comments db = [exchangeComment ex | act <- V.toList (dbActivities db), ex@BiosphereExchange{} <- exchanges act]
                    written comment = appendOrFail home (Change nothingStated (edited supplierPid [(SetComment (SelectBiosphere co2Id) comment, 1)]))
                    reopened = fmap comments . (replayJournal ctx =<<) <$> readJournal home
                written (Just "page 9")
                reopened `shouldReturn` Right [Just "page 9"]
                written Nothing
                reopened `shouldReturn` Right [Nothing]

        it "restates an activity's texts in place, leaving its identity alone" $
            case replayJournal ctx [event retexted] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> do
                    processKeys db `shouldBe` processKeys fixture
                    let texts a = (activityName a, activityLocation a, activityDescription a)
                    map texts (V.toList (dbActivities db))
                        `shouldSatisfy` elem ("milk production, corrected", "CH", ["From the 2024 farm survey.", "Second paragraph."])

        it "prices a product in place, and takes the price off again" $ do
            let priced = event (edited supplierPid [(SetProperty Price supplierProdId (Just milkPrice), 1)])
            case replayJournal ctx [priced] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> pricesOf db `shouldSatisfy` elem (Just (StatedPrice milkPrice))
            case replayJournal ctx [priced, event (edited supplierPid [(SetProperty Price supplierProdId Nothing, 1)])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> pricesOf db `shouldBe` pricesOf fixture

        it "prices only a product output of the activity, in a currency it names" $ do
            replayOutcome ctx [event (edited supplierPid [(SetProperty Price co2Id (Just milkPrice), 1)])]
                `shouldSatisfy` failsWith "is no product output of this process"
            replayOutcome ctx [event (edited supplierPid [(SetProperty Price supplierProdId (Just (StatedAmount " " 0.42)), 1)])]
                `shouldSatisfy` failsWith "a price names its currency"
            replayOutcome ctx [event (edited supplierPid [(SetProperty Price supplierProdId (Just (StatedAmount "EUR2005" (-0.42))), 1)])]
                `shouldSatisfy` failsWith "zero or more"

        it "states a product's dry mass in place, and takes it off again" $ do
            let stated = event (edited supplierPid [(SetProperty DryMass supplierProdId (Just milkDryMass), 1)])
            case replayJournal ctx [stated] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> dryMassesOf db `shouldSatisfy` elem (Just milkDryMass)
            case replayJournal ctx [stated, event (edited supplierPid [(SetProperty DryMass supplierProdId Nothing, 1)])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> dryMassesOf db `shouldBe` dryMassesOf fixture

        it "states a dry mass only on a product output, as a mass above zero" $ do
            replayOutcome ctx [event (edited supplierPid [(SetProperty DryMass co2Id (Just milkDryMass), 1)])]
                `shouldSatisfy` failsWith "is no product output of this process"
            replayOutcome ctx [event (edited supplierPid [(SetProperty DryMass supplierProdId (Just (StatedAmount "%" 13)), 1)])]
                `shouldSatisfy` failsWith "% is not one"
            replayOutcome ctx [event (edited supplierPid [(SetProperty DryMass supplierProdId (Just (StatedAmount "kg" 0)), 1)])]
                `shouldSatisfy` failsWith "above zero"

        it "states a product's wet mass in place, and takes it off again" $ do
            let stated = event (edited supplierPid [(SetProperty WetMass supplierProdId (Just milkWetMass), 1)])
            case replayJournal ctx [stated] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> wetMassesOf db `shouldSatisfy` elem (Just milkWetMass)
            case replayJournal ctx [stated, event (edited supplierPid [(SetProperty WetMass supplierProdId Nothing, 1)])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> wetMassesOf db `shouldBe` wetMassesOf fixture
            replayOutcome ctx [event (edited supplierPid [(SetProperty WetMass supplierProdId (Just (StatedAmount "l" 1)), 1)])]
                `shouldSatisfy` failsWith "a wet mass is a mass, and l is not one"

        it "brings along the flow an added line introduces" $
            case replayJournal ctx [event (edited supplierPid [(AddExchange methane FromCall, 1)])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> map bfName (M.elems (dbBioFlows db)) `shouldSatisfy` elem "Methane"

        it "brings along the product flow an added dependency line needs" $ do
            -- The technosphere twin of the line above. A replay that dropped
            -- the flow would rebuild a database whose exchange links nothing,
            -- and the edit would score zero where the live one did not.
            depDb <- buildDepFixture
            let depCtx = ctx{acDeps = [depDb]}
                added = AuthoredTechInput depPid 2.0 (Just "kg") Nothing Nothing
            case replayJournal depCtx [event (edited supplierPid [(AddExchange added FromCall, 1)])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> M.member depProdId (dbTechFlows db) `shouldBe` True

        it "files the flow of a replayed waste output as a waste flow" $
            -- The live edit files it there; a replay that filed it elsewhere
            -- would give back, after a restart, a database that cannot export.
            case replayJournal ctx [event (Created [createdAs cheeseKey cheese{aaExchanges = [AuthoredLine usedOilOut FromCall]}])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> M.member supplierProdId (dbWasteFlows db) `shouldBe` True

        it "gives a flow its CAS number" $
            case replayJournal ctx [event (FlowsEdited [CasLine co2Id co2Cas CasAbsent])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> flowCasIn db co2Id `shouldBe` [CasValid co2Cas]

        it "refuses a CAS number for a flow the database no longer holds" $
            replayOutcome ctx [event (FlowsEdited [CasLine methaneId methaneCas CasAbsent])]
                `shouldSatisfy` failsWith (UUID.toText methaneId)

        it "refuses a subcompartment line whose receiving flow is not the one the live edit would choose" $
            replayOutcome ctx [event (FlowsEdited [SubcompartmentLine (Refiling co2Id (NamedSubcompartment "in ground") methaneId 1)])]
                `shouldSatisfy` failsWith "no longer holds"

        it "refuses a change filing one flow twice" $
            replayOutcome ctx [event (FlowsEdited [SubcompartmentLine (Refiling co2Id (NamedSubcompartment "in ground") methaneId 1), SubcompartmentLine (Refiling co2Id (NamedSubcompartment "in water") methaneId 1)])]
                `shouldSatisfy` failsWith "more than once"

        it "refuses a journal line giving both a CAS number and a subcompartment, or a subcompartment that names none" $ do
            (decodeStrict "{\"v\":1,\"at\":\"t\",\"op\":\"flows\",\"edits\":[{\"flow\":\"00000000-0000-0000-0000-000000000063\",\"cas\":\"124-38-9\",\"subcompartment\":\"in ground\",\"into\":\"00000000-0000-0000-0000-000000000064\",\"moved\":1}]}" :: Maybe JournalEvent)
                `shouldBe` Nothing
            (decodeStrict "{\"v\":1,\"at\":\"t\",\"op\":\"flows\",\"edits\":[{\"flow\":\"00000000-0000-0000-0000-000000000063\",\"subcompartment\":\"(unspecified)\",\"into\":\"00000000-0000-0000-0000-000000000064\",\"moved\":1}]}" :: Maybe JournalEvent)
                `shouldBe` Nothing

        it "refuses a journal line whose CAS number is not one" $
            (decodeStrict "{\"v\":1,\"at\":\"t\",\"op\":\"flows\",\"edits\":[{\"flow\":\"00000000-0000-0000-0000-000000000063\",\"cas\":\"0\"}]}" :: Maybe JournalEvent)
                `shouldBe` Nothing

        it "edits a line naming no supplier by its flow and location, whatever supplies it" $ do
            -- Such a line is answered by another database at load, so its
            -- supplier depends on what is loaded; its flow and location do not.
            withWheat <- buildFixtureWith [wheatIn "FR" 2, wheatIn "DE" 5]
            let wheatCtx = ctx{acDb = withWheat}
                wheatAmounts db = [techAmount ex | act <- V.toList (dbActivities db), ex@TechnosphereExchange{techRole = Input} <- exchanges act]
            case replayJournal wheatCtx [event (edited supplierPid [(SetAmount (SelectUnlinkedInput depProdId (Just (LocationCode "FR"))) 3 FromCall KeepSpread, 1)])] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db -> wheatAmounts db `shouldBe` [3, 5]

        it "keeps what a process states about itself when it is rewritten" $
            case replayJournal
                ctx
                [ event (Created [createdAs cheeseKey cheese])
                , event (edited cheeseKey [(stating Documentation "Technology" (Just "Pressed."), 1), (stating Classification "ISIC" (Just "1050"), 1), (stating Dates "created" (Just "2025-11-02"), 1), (stating Editions "validUntil" (Just "2030"), 1)])
                , event (Replaced cheeseKey cheese{aaDescription = ["Rewritten."]})
                ] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db ->
                    [ (activityDescription a, map docText (activityDocumentation a), M.elems (activityClassification a), fmap show (datesCreated (activityDates a)), fmap yearNumber (edValidUntil (activityEdition a)))
                    | a <- V.toList (dbActivities db)
                    , activityName a == "cheese, at dairy"
                    ]
                        `shouldBe` [(["Rewritten."], ["Pressed."], ["1050"], Just "2025-11-02", Just 2030)]

        it "replays a quality rating set criterion by criterion, one erased, and keeps it when the process is rewritten" $
            case replayJournal
                ctx
                [ event (Created [createdAs cheeseKey cheese])
                , event (edited cheeseKey [(stating QualityRatings "inventoryValues.precision" (Just "2.0"), 1), (stating QualityRatings "inventoryValues.representativeness" (Just "3.5"), 1), (stating QualityRatings "includedDatasets.precision" (Just "not applicable"), 1)])
                , event (edited cheeseKey [(stating QualityRatings "inventoryValues.precision" Nothing, 1)])
                , event (Replaced cheeseKey cheese{aaDescription = ["Rewritten."]})
                ] of
                Left err -> expectationFailure ("replay: " <> show err)
                Right db ->
                    [activityQuality a | a <- V.toList (dbActivities db), activityName a == "cheese, at dairy"]
                        `shouldBe` [noQualityRating{qrInventoryRepresentativeness = gradeFromHalves 7, qrIncludedPrecision = Just NotApplicable}]

        it "records a written process that states something under a verb an older engine refuses" $ do
            let documented = cheese{aaEntries = [entry Documentation "Technology" (Just "Pressed."), entry Editions "referenceYear" (Just "2025")]}
                op logged = case toJSON logged of
                    Aeson.Object fields -> KM.lookup "op" fields
                    _ -> Nothing
            map (op . event) [Created [createdAs "a_b" cheese], Created [createdAs "a_b" cheese, createdAs "c_d" documented], Replaced "a_b" documented]
                `shouldBe` map (Just . Aeson.String) ["create", "createDocumented", "replaceDocumented"]
            map (Aeson.decode . Aeson.encode . event) [Created [createdAs "a_b" documented], Replaced "a_b" documented]
                `shouldBe` map (Just . event) [Created [createdAs "a_b" documented], Replaced "a_b" documented]

        it "refuses a recorded entry that does not read" $
            (decodeStrict "{\"v\":1,\"at\":\"now\",\"op\":\"edit\",\"target\":\"a_b\",\"edits\":[{\"matched\":1,\"edit\":\"edition\",\"name\":\"referenceYear\",\"value\":\"20255\"}]}" :: Maybe JournalEvent)
                `shouldBe` Nothing

        it "replays an edit recorded under the bare identifier of a process of one product as one recorded under both" $ do
            let bare = T.takeWhile (/= '_') cheeseKey
                lessCo2 target amount matched = event (edited target [(SetAmount (SelectBiosphere co2Id) amount FromCall KeepSpread, matched)])
                described target = event (edited target [(SetText (ActivityDescription ["Measured on site."]), 1)])
                replayed first' second' = either (fail . T.unpack) pure (replayJournal ctx [event (Created [createdAs cheeseKey cheese]), lessCo2 first' 0.4 1, described second', lessCo2 first' 0.3 1])
            asPairs <- replayed cheeseKey cheeseKey
            replayed bare bare >>= sameProcesses asPairs
            replayed bare cheeseKey >>= sameProcesses asPairs

        describe "the products of a process given anew" $ do
            let marketCtx = ctx{acUnitConfig = spellings}
                alone = (writtenFactory (OneProduct sugarMade)){aaExchanges = [AuthoredLine usedOilOut FromCall]}
                byPrice = SharedByProperty Price threeMade
                step db op = either (fail . T.unpack) pure (applyOp marketCtx{acDb = db} op)
                setIn db made = either (fail . show) pure (productsSetAs marketCtx{acDb = db} writtenKey made)
                oil = SelectWaste supplierPid
                moreOil target amount = edited target [(SetAmount oil amount FromCall KeepSpread, 1)]

            it "is recorded, replayed, and replays after an old edit of the bare identifier" $ do
                let before = [changeOp (jeOp (factoryLine alone)), moreOil writtenKey 0.3]
                one <- foldM step fixture before
                set <- setIn one byPrice
                after <- foldM step one [set, moreOil writtenKey 0.4]
                M.size (dbBlocks after) `shouldBe` 1
                let journal = map event (before <> [set, moreOil writtenKey 0.4])
                    reread = mapM (decodeStrict . BL.toStrict . Aeson.encode) journal
                reread `shouldBe` Just journal
                either (fail . T.unpack) (sameProcesses after) (replayJournal marketCtx journal)

            it "drifts loudly when the products no longer mint the same" $ do
                one <- step fixture (changeOp (jeOp (factoryLine alone)))
                set <- setIn one byPrice
                [change] <- pure [change | ProductsSet change <- [set]]
                let recordedAs keys = replayOutcome marketCtx [factoryLine alone, event (ProductsSet change{pcWritten = keys})]
                recordedAs (pcWritten change) `shouldBe` Right ()
                recordedAs (NE.head (pcWritten change) :| ["8f3c-not-what-this-mints"]) `shouldSatisfy` failsWith "journal event 2 (setProducts): recorded as"
                recordedAs (NE.head (pcWritten change) :| []) `shouldSatisfy` failsWith "now mint"

            it "replays a line that changes nothing, which only the live change refuses" $ do
                one <- step fixture (changeOp (jeOp (factoryLine alone)))
                set <- setIn one byPrice
                both <- step one set
                unchanged <- setIn both byPrice
                [pcProducts change == pcBefore change | ProductsSet change <- [unchanged]] `shouldBe` [True]
                either (fail . T.unpack) (sameProcesses both) (replayJournal marketCtx [factoryLine alone, event set, event unchanged])

            it "keeps the identity of a product restated in another spelling of its unit, and once a dependency names that unit" $ do
                -- The pulp is written in "t" when no row says "t": the change mints one. A dependency
                -- added since brings a "tonne" row, which answers "t" when the journal is replayed.
                let inUnit unit p = (perKilogram p){apUnit = unit}
                    made unit amount = SharedByProperty Price (AtLeastTwo sugarMade (inUnit unit pulpMade){apAmount = amount} [])
                    later = editingContext spellings fixture [dependency{dbUnits = M.insert tonneUnitId (namedUnit tonneUnitId "tonne") (dbUnits dependency)}]
                one <- step fixture (changeOp (jeOp (factoryLine alone)))
                first' <- setIn one (made "t" 0.373)
                both <- step one first'
                again <- setIn both (made "tonne" 0.4)
                [written, restated] <- pure [pcWritten change | ProductsSet change <- [first', again]]
                restated `shouldBe` written
                corrected <- step both again
                processKeys corrected `shouldBe` processKeys both
                writtenOnce <- setIn one (made "t" 0.4) >>= step one
                sameProcesses writtenOnce corrected
                case replayJournal later [factoryLine alone, event first'] of
                    Left err -> expectationFailure ("replay: " <> show err)
                    Right db -> processKeys both `S.isSubsetOf` processKeys db `shouldBe` True

            it "writes the shape it documents" $
                Just (toJSON (event (ProductsSet backToOne))) `shouldBe` (decodeStrict expectedProductsJSON :: Maybe Value)

        it "refuses an edit whose selectors no longer match what they matched" $
            -- The guard that makes a recorded edit safe to replay: the
            -- inventory it was made against must still be the one it named.
            replayOutcome ctx [event (edited supplierPid [(RemoveExchange (SelectBiosphere co2Id), 2)])]
                `shouldSatisfy` failsWith "now match"

        it "refuses an edit of an activity the database does not have" $
            replayOutcome ctx [event (edited cheeseKey [(RemoveExchange (SelectBiosphere co2Id), 1)])]
                `shouldSatisfy` failsWith "Unknown process id"

    describe "Database.Journal (edits of several activities)" $ do
        withCream <- runIO buildSiblingFixture
        let creamCtx = ctx{acDb = withCream}
            created = Created [createdAs (mintedKey withCream activity) activity | activity <- [cheese, butter]]
            -- The supplier's rename reaches its sibling, the cream row.
            supplierEdit = edited supplierPid [(SetText (ActivityName "milk production, corrected"), 1), (SetAmount (SelectBiosphere co2Id) 3 FromCall KeepSpread, 1)]
            dairyEdit activity amount = edited (mintedKey withCream activity) [(SetAmount (SelectBiosphere co2Id) amount FromCall KeepSpread, 1)]
            oneByOne = foldM (\db op -> applyOp creamCtx{acDb = db} op) withCream
            encoded = fmap encode

        it "gives the database the edits give one by one, siblings included" $ do
            let ops = created :| [supplierEdit, dairyEdit cheese 0.7, dairyEdit butter 0.9]
            encoded (applyOps creamCtx ops) `shouldBe` encoded (oneByOne (NE.toList ops))
            encoded (replayJournal creamCtx (map event (NE.toList ops))) `shouldBe` encoded (oneByOne (NE.toList ops))

        it "lets an edit of an activity already in the run see the run's result" $ do
            -- The second edit of the cheese matches the line the first one adds.
            let moreCo2 = AuthoredBio{abFlow = FlowById co2Id, abDirection = Emission, abAmount = 0.1, abUnit = Nothing, abComment = Nothing, abSpread = Nothing}
                ops = created :| [edited (mintedKey withCream cheese) [(AddExchange moreCo2 FromCall, 1)], supplierEdit, edited (mintedKey withCream cheese) [(SetAmount (SelectBiosphere co2Id) 0.4 FromCall KeepSpread, 2)]]
            void (oneByOne (NE.toList ops)) `shouldSatisfy` isRight
            encoded (applyOps creamCtx ops) `shouldBe` encoded (oneByOne (NE.toList ops))

        it "names the edit of the run that failed" $
            replayOutcome creamCtx (map event [created, supplierEdit, edited (mintedKey withCream cheese) [(RemoveExchange (SelectBiosphere co2Id), 2)]])
                `shouldSatisfy` failsWith "journal event 3 (edit)"

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

event :: JournalOp -> JournalEvent
event = Entry "2026-08-03T09:12:41Z" Nothing Nothing . Change nothingStated

-- | The line adding the factory, its products under the identifiers a write gives them.
factoryLine :: AuthoredActivity -> JournalEvent
factoryLine factory = event (Created [CreatedProcess factory (factoryKeys factory)])

factoryKeys :: AuthoredActivity -> NonEmpty Text
factoryKeys factory = processRefText . ProcessRef (authoredActivityUUID (aaName factory) (aaLocation factory)) . (\p -> authoredProductUUID (apName p) (apUnit p)) <$> productsOf (aaProducts factory)

-- | An inventory edit written before the amounts it replaced were kept.
edited :: Text -> [(ExchangeEdit, Int)] -> JournalOp
edited target = Edited target . map (\(edit, matched) -> EditLine edit matched PriorUnknown)

-- | Database parameters edited before their earlier values were kept.
parametersEdited :: [(Text, Maybe Parameter)] -> JournalOp
parametersEdited = ParametersEdited . map (\(name, parameter) -> ParameterLine name parameter PriorUnknown)

-- | Replay, keeping only what a failed assertion can print.
replayOutcome :: AuthorContext -> [JournalEvent] -> Either Text ()
replayOutcome ctx = void . replayJournal ctx

failsWith :: Text -> Either Text a -> Bool
failsWith needle = either (isInfixOf needle) (const False)

appendOrFail :: FilePath -> Change -> IO ()
appendOrFail home op = appendEvent home noOrigin op >>= either (fail . show) pure

{- | Run a check against a journal file written verbatim, so a line this
engine would never write can still be read.
-}
withJournalFile :: [BS.ByteString] -> (Either Text [JournalEvent] -> Expectation) -> Expectation
withJournalFile lines' check =
    withSystemTempDirectory "journal" $ \home -> do
        BS.writeFile (journalPath home) (BS.intercalate "\n" lines')
        readJournal home >>= check

deleteLine :: BS.ByteString
deleteLine = "{\"v\":1,\"at\":\"now\",\"op\":\"delete\",\"targets\":[\"" <> ascii supplierPid <> "\"]}"

-- | A 'Text' that is known to be ASCII, spliced into a JSON literal.
ascii :: Text -> BS.ByteString
ascii = BS.pack . T.unpack

{- | The identity an authored activity mints against a given database. A
fixture that does not resolve yields a key nothing matches, so the test that
depends on it fails on the assertion rather than here.
-}
mintedKey :: Database -> AuthoredActivity -> Text
mintedKey db activity = case validateAuthored ctx [activity] of
    Right ([resolved], _) -> processRefText (insertKey resolved)
    Right _ -> "the fixture activity resolved to something other than one process"
    Left errs -> "the fixture activity does not resolve: " <> T.intercalate "; " errs
  where
    ctx = AuthorContext{acDb = db, acDeps = [], acUnitConfig = defaultUnitConfig}

processKeys :: Database -> S.Set Text
processKeys = S.fromList . map (processRefText . uncurry ProcessRef) . V.toList . dbProcessIdTable

-- | Every biosphere amount in the database, so an edit's effect is visible.
emissionsOf :: Database -> [Double]
emissionsOf db =
    [ bioAmount ex
    | act <- V.toList (dbActivities db)
    , ex@BiosphereExchange{} <- exchanges act
    ]

-- ---------------------------------------------------------------------------
-- What the journal carries
-- ---------------------------------------------------------------------------

-- | An activity using every exchange kind the journal has to record.
cheese :: AuthoredActivity
cheese =
    AuthoredActivity
        { aaName = "cheese, at dairy"
        , aaLocation = "FR"
        , aaDescription = ["An authored activity."]
        , aaEntries = []
        , aaProducts = oneProduct "cheese" 1 "kg"
        , aaExchanges =
            map
                (`AuthoredLine` FromCall)
                [ AuthoredTechInput
                    { atiProvider = supplierPid
                    , atiAmount = 8.0
                    , atiUnit = Just "kg"
                    , atiComment = Just "milk in"
                    , atiSpread = Just (Lognormal 8.0 1.5)
                    }
                , AuthoredBio
                    { abFlow = FlowById co2Id
                    , abDirection = Emission
                    , abAmount = 0.5
                    , abUnit = Nothing
                    , abComment = Nothing
                    , abSpread = Nothing
                    }
                , AuthoredBio
                    { abFlow =
                        FlowByName
                            "Methane"
                            Compartment{compartmentName = Air, compartmentSub = Just "low population density"}
                            "kg"
                    , abDirection = Emission
                    , abAmount = 0.01
                    , abUnit = Just "kg"
                    , abComment = Nothing
                    , abSpread = Nothing
                    }
                ]
        }

-- | A second authored activity, so a run of edits can name several.
butter :: AuthoredActivity
butter = cheese{aaName = "butter, at dairy", aaProducts = oneProduct "butter" 1 "kg"}

-- | A biosphere line introducing a flow the fixture does not have.
methane :: AuthoredExchange
methane =
    AuthoredBio
        { abFlow =
            FlowByName
                "Methane"
                Compartment{compartmentName = Air, compartmentSub = Just "low population density"}
                "kg"
        , abDirection = Emission
        , abAmount = 0.01
        , abUnit = Just "kg"
        , abComment = Nothing
        , abSpread = Nothing
        }

usedOilOut :: AuthoredExchange
usedOilOut =
    AuthoredWasteOutput{awProvider = supplierPid, awAmount = 0.2, awUnit = Nothing, awComment = Nothing, awSpread = Nothing}

{- | One edit of every kind an inventory edit records, each with the number of
exchanges it matched, including a selector that named more than one line.
-}
editedInventory :: JournalOp
editedInventory =
    edited
        supplierPid
        [ (RemoveExchange (SelectBiosphere co2Id), 2)
        , (RemoveExchange (SelectWaste supplierPid), 1)
        , (SetAmount (SelectInput supplierPid) 4 FromCall KeepSpread, 1)
        , (AddExchange usedOilOut FromCall, 1)
        ]

-- | Lines naming no provider, by flow, with a location, with none stated, and at any location.
unlinkedEdits :: JournalOp
unlinkedEdits =
    edited
        supplierPid
        [ (SetAmount (SelectUnlinkedInput depProdId (Just (LocationCode "FR"))) 3 FromCall KeepSpread, 1)
        , (SetAmount (SelectUnlinkedInput depProdId (Just LocationNone)) 3 FromCall KeepSpread, 1)
        , (RemoveExchange (SelectUnlinkedWaste depProdId Nothing), 2)
        ]

-- | An input of wheat that names no supplier, at a location.
wheatIn :: Text -> Double -> Exchange
wheatIn location amount =
    TechnosphereExchange
        { techFlowId = depProdId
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

-- | A factory that stops making molasses.
backToOne :: ProductsChange
backToOne =
    ProductsChange
        { pcProcess = "f"
        , pcProducts = oneProduct "white sugar" 1 "kg"
        , pcWritten = "f_s" :| []
        , pcBefore = SharedByProperty Price (AtLeastTwo sugarMade{apPrice = Just (AuthoredPrice 0.595 "EUR" Nothing)} molassesMade{apPrice = Just (AuthoredPrice 0.182 "EUR" Nothing)} [])
        }

expectedProductsJSON :: BS.ByteString
expectedProductsJSON =
    "{\"v\":1,\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"setProducts\",\"target\":\"f\",\
    \\"product\":{\"name\":\"white sugar\",\"amount\":1,\"unit\":\"kg\"},\"written\":[\"f_s\"],\
    \\"before\":{\"products\":[\
    \{\"name\":\"white sugar\",\"amount\":1,\"unit\":\"kg\",\"price\":{\"amount\":0.595,\"unit\":\"EUR\"}},\
    \{\"name\":\"molasses\",\"amount\":0.253,\"unit\":\"kg\",\"price\":{\"amount\":0.182,\"unit\":\"EUR\"}}],\
    \\"sharedBy\":\"price\"}}"

richEvents :: [JournalEvent]
richEvents =
    [ event (Created [createdAs "a_b" cheese])
    , event (Replaced "a_b" cheese)
    , event (Deleted ["a_b", "c_d"])
    , event (Created [createdAs "a_b" cheese{aaExchanges = [AuthoredLine usedOilOut FromCall]}])
    , event editedInventory
    , event unlinkedEdits
    , event retexted
    , event parametrised
    , event databaseParameters
    , event (FlowsEdited [CasLine co2Id co2Cas CasAbsent, CasLine methaneId methaneCas (readCas "0")])
    , event (FlowsEdited [SubcompartmentLine (Refiling co2Id (NamedSubcompartment "in ground") methaneId 2)])
    , event repriced
    , event dryMassed
    , event wetMassed
    , event resupplied
    , event recommented
    , event respread
    , event (ProductsSet backToOne)
    , event (ProductsSet ProductsChange{pcProcess = "f", pcProducts = byShares 70 20 10, pcWritten = "f_s" :| ["f_m", "f_p"], pcBefore = OneProduct sugarMade})
    , Entry "2026-10-21T10:00:00Z" Nothing Nothing (Change (Stated (noteFrom "Measured on site") Nothing) rememberedEdit)
    , Entry "2026-10-21T10:05:00Z" Nothing Nothing (Change nothingStated rememberedParameters)
    ]

co2Cas, methaneCas :: CASNumber
co2Cas = casNumber "124-38-9"
methaneCas = casNumber "74-82-8"

methaneId :: UUID.UUID
methaneId = UUID.fromWords 0 0 0 99

-- | Amounts set with each of the three things a set can do to a distribution, and a line added with one.
respread :: JournalOp
respread =
    edited
        supplierPid
        [ (SetAmount (SelectInput supplierPid) 4 FromCall KeepSpread, 1)
        , (SetAmount (SelectInput supplierPid) 4 FromCall (ReplaceSpread (Triangular 3 4 6)), 1)
        , (SetAmount (SelectInput supplierPid) 4 FromCall RemoveSpread, 1)
        , (AddExchange usedOilOut{awSpread = Just (Uniform 0.1 0.3)} FromCall, 1)
        ]

-- | An inventory edit keeping the amounts it replaced, one per line matched.
rememberedEdit :: JournalOp
rememberedEdit =
    Edited
        supplierPid
        [ EditLine (SetAmount (SelectBiosphere co2Id) 3 FromCall KeepSpread) 2 (Prior [1.5, 2])
        , EditLine (AddExchange usedOilOut FromCall) 1 (Prior [])
        ]

-- | Parameters keeping what they were: one that did not exist, one replaced.
rememberedParameters :: JournalOp
rememberedParameters =
    ParametersEdited
        [ ParameterLine "distance" (Just Parameter{parameterDefinition = InputParameter 90 Nothing, parameterUnit = Just "km", parameterDescription = ""}) (Prior Nothing)
        , ParameterLine "old" Nothing (Prior (Just Parameter{parameterDefinition = InputParameter 1 Nothing, parameterUnit = Nothing, parameterDescription = ""}))
        ]

-- | A database's parameters set, of both kinds, and one removed.
databaseParameters :: JournalOp
databaseParameters =
    parametersEdited
        [ ("distance", Just Parameter{parameterDefinition = InputParameter 120 (Just (Triangular 80 120 200)), parameterUnit = Just "km", parameterDescription = "Truck route"})
        , ("tonne_km", Just Parameter{parameterDefinition = CalculatedParameter "distance / 1000" Nothing, parameterUnit = Nothing, parameterDescription = ""})
        , ("old", Nothing)
        ]

-- | Formulas set and dropped, parameters of both kinds set and one removed, so none is lost in the codec.
parametrised :: JournalOp
parametrised =
    edited
        supplierPid
        [ (SetFormula (SelectInput supplierPid) (Just "1 / yield"), 1)
        , (SetFormula (SelectBiosphere co2Id) Nothing, 2)
        , (SetParameter "yield" Parameter{parameterDefinition = InputParameter 0.8 (Just (Uniform 0.5 1)), parameterUnit = Just "kg", parameterDescription = "Flour per loaf"}, 1)
        , (SetParameter "ratio" Parameter{parameterDefinition = CalculatedParameter "2 * yield" Nothing, parameterUnit = Nothing, parameterDescription = ""}, 1)
        , (RemoveParameter "old", 1)
        ]

-- | An input moved to another supplier, linked and naming none.
resupplied :: JournalOp
resupplied =
    edited
        supplierPid
        [ (SetSupplier (SelectInput supplierPid) "00000000-0000-0001-0000-000000000000", 1)
        , (SetSupplier (SelectUnlinkedInput supplierProdId (Just (LocationCode "FR"))) supplierPid, 1)
        ]

-- | A comment written on a line, and one taken away.
recommented :: JournalOp
recommented =
    edited
        supplierPid
        [ (SetComment (SelectInput supplierPid) (Just "page 9"), 1)
        , (SetComment (SelectBiosphere co2Id) Nothing, 1)
        ]

-- | A product priced, then its price taken off.
repriced :: JournalOp
repriced =
    edited
        supplierPid
        [ (SetProperty Price supplierProdId (Just milkPrice), 1)
        , (SetProperty Price supplierProdId Nothing, 1)
        ]

milkPrice :: StatedAmount
milkPrice = StatedAmount "EUR2005" 0.42

-- | A product given a dry mass, then its dry mass taken off.
dryMassed :: JournalOp
dryMassed =
    edited
        supplierPid
        [ (SetProperty DryMass supplierProdId (Just milkDryMass), 1)
        , (SetProperty DryMass supplierProdId Nothing, 1)
        ]

-- | A kilogram of milk at 13 % dry matter.
milkDryMass :: StatedAmount
milkDryMass = StatedAmount "kg" 0.13

-- | A product given a wet mass, then its wet mass taken off.
wetMassed :: JournalOp
wetMassed =
    edited
        supplierPid
        [ (SetProperty WetMass supplierProdId (Just milkWetMass), 1)
        , (SetProperty WetMass supplierProdId Nothing, 1)
        ]

-- | A litre of milk weighs 1.03 kg.
milkWetMass :: StatedAmount
milkWetMass = StatedAmount "kg" 1.03

wetMassesOf :: Database -> [Maybe StatedAmount]
wetMassesOf db =
    [ epWetMass (techProperties ex)
    | act <- V.toList (dbActivities db)
    , ex@TechnosphereExchange{techRole = ReferenceProduct} <- exchanges act
    ]

dryMassesOf :: Database -> [Maybe StatedAmount]
dryMassesOf db =
    [ epDryMass (techProperties ex)
    | act <- V.toList (dbActivities db)
    , ex@TechnosphereExchange{techRole = ReferenceProduct} <- exchanges act
    ]

-- | The price of each product output of the database, in activity order.
pricesOf :: Database -> [Maybe Price]
pricesOf db =
    [ epPrice (techProperties ex)
    | act <- V.toList (dbActivities db)
    , ex@TechnosphereExchange{techRole = ReferenceProduct} <- exchanges act
    ]

-- | One edit of each text, so none of the three can be lost in the codec.
retexted :: JournalOp
retexted =
    edited
        supplierPid
        [ (SetText (ActivityName "milk production, corrected"), 1)
        , (SetText (ActivityLocation "CH"), 1)
        , (SetText (ActivityDescription ["From the 2024 farm survey.", "Second paragraph."]), 1)
        , (stating Documentation "Technology" (Just "Machine milking."), 1)
        , (stating Documentation "Sampling" Nothing, 1)
        , (stating Classification "ISIC" (Just "0141"), 1)
        , (stating Dates "created" (Just "2025-11-02"), 1)
        , (stating Editions "referenceYear" (Just "2025"), 1)
        , (stating Editions "version" (Just "01.02.003"), 1)
        , (stating QualityRatings "inventoryValues.precision" (Just "2.5"), 1)
        , (stating QualityRatings "dataConnections.representativeness" (Just "not applicable"), 1)
        ]

-- | An edit of one value a process states about itself.
stating :: EntryKind -> Text -> Maybe Text -> ExchangeEdit
stating kind name value = SetText (ActivityStates (entry kind name value))

entry :: EntryKind -> Text -> Maybe Text -> ActivityEntry
entry kind name value = either (error . T.unpack) id (readEntry (EntryText kind name value))

expectedCreateJSON :: BS.ByteString
expectedCreateJSON =
    "{\"v\":1,\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"create\",\"written\":[\"a_b\"],\
    \\"activities\":[{\
    \\"name\":\"cheese, at dairy\",\"location\":\"FR\",\
    \\"description\":[\"An authored activity.\"],\
    \\"product\":{\"name\":\"cheese\",\"amount\":1,\"unit\":\"kg\"},\
    \\"exchanges\":[\
    \{\"kind\":\"input\",\"provider\":\""
        <> ascii supplierPid
        <> "\",\"amount\":8,\"unit\":\"kg\",\"comment\":\"milk in\",\"spread\":{\"distribution\":\"lognormal\",\"geometricMean\":8,\"geometricSd\":1.5}},\
           \{\"kind\":\"biosphere\",\"flow\":{\"id\":\""
        <> ascii (UUID.toText co2Id)
        <> "\"},\"direction\":\"emission\",\"amount\":0.5},\
           \{\"kind\":\"biosphere\",\"flow\":{\"name\":\"Methane\",\"compartment\":\"air\",\
           \\"sub_compartment\":\"low population density\",\"unit\":\"kg\"},\
           \\"direction\":\"emission\",\"amount\":0.01,\"unit\":\"kg\"}]}]}"

-- | A process of several products as it lands on disk.
expectedWholeJSON :: BS.ByteString
expectedWholeJSON =
    "{\"v\":1,\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"create\",\"activities\":[{\
    \\"name\":\"Sugar factory\",\"location\":\"FR\",\"description\":[],\
    \\"products\":[\
    \{\"name\":\"white sugar\",\"amount\":1,\"unit\":\"kg\",\"price\":{\"amount\":595,\"unit\":\"EUR\",\"per\":\"t\"}},\
    \{\"name\":\"molasses\",\"amount\":0.253,\"unit\":\"kg\",\"price\":{\"amount\":182,\"unit\":\"EUR\",\"per\":\"t\"}},\
    \{\"name\":\"dried pulp\",\"amount\":0.373,\"unit\":\"kg\",\"price\":{\"amount\":136,\"unit\":\"EUR\",\"per\":\"t\"}}],\
    \\"sharedBy\":\"price\",\
    \\"exchanges\":[{\"kind\":\"waste\",\"provider\":\""
        <> ascii supplierPid
        <> "\",\"amount\":0.2}]}],\"written\":[["
        <> BS.intercalate "," ["\"" <> ascii key <> "\"" | key <- NE.toList (factoryKeys (writtenFactory (SharedByProperty Price threeMade)))]
        <> "]]}"

{- | An inventory edit as it lands on disk. A selector's flow is a bare
identifier where a written biosphere line nests an object, because a selector
names a flow that exists and never introduces one.
-}
expectedEditJSON :: BS.ByteString
expectedEditJSON =
    "{\"v\":1,\"at\":\"2026-08-03T09:12:41Z\",\"op\":\"edit\",\"target\":\""
        <> ascii supplierPid
        <> "\",\"edits\":[\
           \{\"matched\":2,\"edit\":\"remove\",\
           \\"select\":{\"kind\":\"biosphere\",\"flow\":\""
        <> ascii (UUID.toText co2Id)
        <> "\"}},\
           \{\"matched\":1,\"edit\":\"remove\",\
           \\"select\":{\"kind\":\"waste\",\"provider\":\""
        <> ascii supplierPid
        <> "\"}},\
           \{\"matched\":1,\"edit\":\"set\",\
           \\"select\":{\"kind\":\"input\",\"provider\":\""
        <> ascii supplierPid
        <> "\"},\"amount\":4},\
           \{\"matched\":1,\"edit\":\"add\",\
           \\"exchange\":{\"kind\":\"waste\",\"provider\":\""
        <> ascii supplierPid
        <> "\",\"amount\":0.2}}]}"

-- ---------------------------------------------------------------------------
-- Fixture: one supplier producing milk in kg, emitting CO2
-- ---------------------------------------------------------------------------

{- | A second database, sharing nothing with the fixture but its unit table:
the dependency a replayed edit consumes from.
-}
buildDepFixture :: IO Database
buildDepFixture = do
    built <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = M.singleton (depActId, depProdId) depActivity
                , sdbTechFlows = M.singleton depProdId wheatFlow
                , sdbBioFlows = M.empty
                , sdbWasteFlows = M.empty
                , sdbUnits = unitTable
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . show) pure built

buildFixture :: IO Database
buildFixture = buildFixtureWith []

-- | The fixture with a second product on the supplier's activity: two rows under one activity UUID.
buildSiblingFixture :: IO Database
buildSiblingFixture = do
    built <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = M.fromList [((supplierActId, supplierProdId), supplierActivity), ((supplierActId, creamProdId), creamRow)]
                , sdbTechFlows = M.fromList [(supplierProdId, milkFlow), (creamProdId, milkFlow{tfId = creamProdId, tfName = "cream"})]
                , sdbBioFlows = M.singleton co2Id co2Flow
                , sdbWasteFlows = M.empty
                , sdbUnits = unitTable
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . show) pure built
  where
    creamRow = supplierActivity{activityLines = packExchanges [ex{techFlowId = creamProdId} | ex@TechnosphereExchange{} <- exchanges supplierActivity]}
    creamProdId = mkUUID 6

-- | The fixture with more lines on its activity, and then the wheat flow they may name.
buildFixtureWith :: [Exchange] -> IO Database
buildFixtureWith extra = do
    built <-
        buildDatabaseWithMatrices
            (BuildInputs defaultUnitConfig mempty ReadDeclared [])
            SimpleDatabase
                { sdbActivities = M.singleton (supplierActId, supplierProdId) supplierActivity{activityLines = packExchanges (exchanges supplierActivity <> extra)}
                , sdbTechFlows = M.fromList ((supplierProdId, milkFlow) : [(depProdId, wheatFlow) | not (null extra)])
                , sdbBioFlows = M.singleton co2Id co2Flow
                , sdbWasteFlows = M.empty
                , sdbUnits = unitTable
                , sdbDocumentation = noDocumentation
                , sdbParameters = M.empty
                , sdbProductSystems = []
                , sdbReferenceConvention = SignedReferences
                }
    either (fail . show) pure built

mkUUID :: Int -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

supplierActId, supplierProdId, co2Id, depActId, depProdId, kgUnitId :: UUID
supplierActId = mkUUID 1
supplierProdId = mkUUID 2
co2Id = mkUUID 3
depActId = mkUUID 4
depProdId = mkUUID 5
kgUnitId = mkUUID 10

supplierPid, depPid :: Text
supplierPid = processRefText (ProcessRef supplierActId supplierProdId)
depPid = processRefText (ProcessRef depActId depProdId)

wheatFlow :: TechnosphereFlow
wheatFlow =
    TechnosphereFlow
        { tfId = depProdId
        , tfName = "wheat"
        , tfUnitId = kgUnitId
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

-- | The dependency's one activity: a reference product and nothing else.
depActivity :: Activity
depActivity =
    supplierActivity
        { activityName = "wheat production"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = depProdId
                    , techAmount = 1.0
                    , techUnitId = kgUnitId
                    , techRole = ReferenceProduct
                    , techActivityLinkId = Just depActId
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

-- | A unit table where each unit has several spellings, as the engine's own does.
spellingsCSV :: BL.ByteString
spellingsCSV = "name,dimension,factor\nkg,mass,1.0\nkilogram,mass,1.0\nt,mass,1000\ntonne,mass,1000"

tonneUnitId, kilogramUnitId :: UUID
tonneUnitId = mkUUID 11
kilogramUnitId = mkUUID 12

namedUnit :: UUID -> Text -> Unit
namedUnit uid name = Unit{unitId = uid, unitName = name, unitSymbol = name, unitComment = ""}

unitTable :: M.Map UUID Unit
unitTable =
    M.singleton kgUnitId Unit{unitId = kgUnitId, unitName = "kg", unitSymbol = "kg", unitComment = ""}

milkFlow :: TechnosphereFlow
milkFlow =
    TechnosphereFlow
        { tfId = supplierProdId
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
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just Compartment{compartmentName = Air, compartmentSub = Nothing}
        }

supplierActivity :: Activity
supplierActivity =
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
                    { techFlowId = supplierProdId
                    , techAmount = 1.0
                    , techUnitId = kgUnitId
                    , techRole = ReferenceProduct
                    , techActivityLinkId = Just supplierActId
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
