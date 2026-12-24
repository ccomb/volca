{-# LANGUAGE OverloadedStrings #-}

module ConfigSpec (spec) where

import Builtin (BuiltinMethod (..), BuiltinTable (..), DataVersion (..), builtinDataVersion, builtinMethods, builtinName, builtinTables)
import Config (
    ClassificationEntry (..),
    ClassificationPreset (..),
    Config (..),
    DatabaseConfig (..),
    FlowListConfig (..),
    HostingConfig (..),
    Listen (..),
    MethodConfig (..),
    MethodOrigin (..),
    MethodPatch (..),
    MethodPatchMatch (..),
    RefDataConfig (..),
    RefDataSource (..),
    ScoringSetConfig (..),
    ServerConfig (..),
    SoftwareConfig (..),
    applyDataDir,
    builtinEntry,
    clientHost,
    configKeys,
    dataBundleDir,
    defaultConfig,
    documentKeyPaths,
    expandClassificationPreset,
    keyPaths,
    licenceOf,
    listenOn,
    loadConfigOrDefault,
    readDataVersion,
    redirectIntoDataDir,
    refDataDecoder,
    resolveConfigPaths,
    unknownKeys,
    validateConfig,
    withBuiltins,
    withSourcePatches,
 )
import Control.Monad (forM_)
import Data.Either (isLeft, isRight)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Database.Upload (WritableFormat (..))
import System.FilePath (normalise)
import TOML (getArrayOf, getFieldWith)
import qualified TOML
import Test.Hspec
import TestHelpers (membersOnly)
import Types (ClassificationFilter (..), ClassificationMatch (..), ExchangePatch (..), Licence (..), PatchChange (..), PatchOp (..), Permission (Download), Release (..), SpreadPatch (..), StandardLicence (..), granted, licenceFingerprint, lognormalSpread, normalSpread)

serverOn :: Text -> ServerConfig
serverOn host =
    ServerConfig
        { scPort = 8080
        , scHost = host
        , scPassword = Nothing
        , scName = Nothing
        , scUsageLog = False
        }

mkRef :: FilePath -> RefDataConfig
mkRef p =
    RefDataConfig
        { rdName = "test"
        , rdSource = FromFile p
        , rdActive = True
        , rdIsUploaded = False
        , rdIsAuto = False
        , rdDescription = Nothing
        , rdAdded = Nothing
        }

{- | A decoded database and method entry carrying the given paths. Read through
the real decoders so a required key added to either one fails here rather than
in whichever test happened to hand-build the record.
-}
withParsedPaths :: FilePath -> FilePath -> (DatabaseConfig -> MethodConfig -> Expectation) -> Expectation
withParsedPaths dbPath methodPath body =
    case ( TOML.decode (entry "agb" dbPath) :: Either TOML.TOMLError DatabaseConfig
         , TOML.decode (entry "EF" methodPath) :: Either TOML.TOMLError MethodConfig
         ) of
        (Right db, Right method) -> body db method
        (Left e, _) -> expectationFailure (show e)
        (_, Left e) -> expectationFailure (show e)
  where
    entry name path = "name = \"" <> name <> "\"\npath = \"" <> T.pack path <> "\"\n"

spec :: Spec
spec = do
    describe "a [[flow-lists]] entry" $ do
        let list = FlowListConfig{flName = "reader-flows", flPath = "lists/ElementaryExchanges.xml", flDescription = Just "The flows a reader's software knows"}
        it "reads the name, the path and the description of a list of flows" $
            case TOML.decode "[[flow-lists]]\nname = \"reader-flows\"\npath = \"lists/ElementaryExchanges.xml\"\ndescription = \"The flows a reader's software knows\"\n" :: Either TOML.TOMLError Config of
                Right cfg -> cfgFlowLists cfg `shouldBe` [list]
                Left err -> expectationFailure (show err)

        it "finds the list's file from the directory the configuration sits in" $
            map flPath (cfgFlowLists (resolveConfigPaths (Just "/etc/volca/volca.toml") defaultConfig{cfgFlowLists = [list]}))
                `shouldBe` [normalise "/etc/volca/lists/ElementaryExchanges.xml"]

        it "refuses two lists of one name, which an export request could not tell apart" $
            validateConfig defaultConfig{cfgFlowLists = [list, list]} `shouldSatisfy` isLeft

    describe "a [[software]] entry" $ do
        let readsList = "[[flow-lists]]\nname = \"reader-flows\"\npath = \"lists/b.xml\"\n\n"
            softwareOf t = cfgSoftware <$> (TOML.decode t :: Either TOML.TOMLError Config)
            brightway =
                SoftwareConfig
                    { swName = "Brightway"
                    , swDescription = Nothing
                    , swFormats = WriteBrightway :| [WriteEcoSpold1, WriteEcoSpold2, WriteSimaPro]
                    , swFlowList = Just "reader-flows"
                    }
            refusal t = either (T.pack . show) (const "") (softwareOf t)
        it "reads its name, its formats in the order given and the flow list it links to" $
            softwareOf (readsList <> "[[software]]\nname = \"Brightway\"\nformats = [\"brightway\", \"ecospold1\", \"ecospold2\", \"simapro\"]\nflow-list = \"reader-flows\"\n")
                `shouldBe` Right [brightway]

        it "reads a software with no flow list, whose names then stay the source's" $
            map swFlowList <$> softwareOf "[[software]]\nname = \"SimaPro\"\nformats = [\"simapro\", \"ecospold1\"]\n"
                `shouldBe` Right [Nothing]

        it "refuses a format the engine does not write, naming it" $
            refusal "[[software]]\nname = \"X\"\nformats = [\"papyrus\"]\n" `shouldSatisfy` T.isInfixOf "unknown export format: papyrus"

        it "refuses a format listed twice, naming it" $
            refusal "[[software]]\nname = \"X\"\nformats = [\"simapro\", \"SimaPro\"]\n" `shouldSatisfy` T.isInfixOf "simapro is listed twice"

        it "refuses a software that reads no format" $
            refusal "[[software]]\nname = \"X\"\nformats = []\n" `shouldSatisfy` T.isInfixOf "formats"

        it "refuses a flow list no [[flow-lists]] entry names" $
            validateConfig defaultConfig{cfgSoftware = [brightway{swFlowList = Just "nowhere"}]}
                `shouldBe` Left "Software \"Brightway\" names an unknown flow list: \"nowhere\""

        it "refuses two software of one name, which the page could not tell apart" $
            validateConfig defaultConfig{cfgSoftware = [brightway{swFlowList = Nothing}, brightway{swFlowList = Nothing}]}
                `shouldBe` Left "Duplicate software names: Brightway"

    describe "an entry missing a field it needs" $ do
        -- One entry without its name used to make the whole list read as
        -- absent: the engine started with no database and said nothing.
        it "is refused, and does not empty the list it is in" $
            case TOML.decode "[[databases]]\nname = \"a\"\npath = \"a\"\n\n[[databases]]\npath = \"b\"\n" :: Either TOML.TOMLError Config of
                Right cfg -> expectationFailure ("expected a refusal, read " <> show (length (cfgDatabases cfg)) <> " databases")
                Left err -> T.pack (show err) `shouldSatisfy` T.isInfixOf "name"

    describe "a database entry's allocation" $ do
        -- Dividing by a property is what a child of a parent does, by its
        -- system model; a configured database reads its files as they declare
        -- or whole, and says what to do instead of loading something else.
        it "refuses a property, and says to derive a child instead" $
            case TOML.decode "name = \"agb\"\npath = \"agb\"\nallocation = \"price\"\n" :: Either TOML.TOMLError DatabaseConfig of
                Right _ -> expectationFailure "expected a refusal, the database was read under price"
                Left err -> T.pack (show err) `shouldSatisfy` T.isInfixOf "derive a child from it with a system model"

    describe "listenOn" $ do
        it "listens on the interface the configuration names" $
            listenOn Nothing (serverOn "0.0.0.0") `shouldBe` ListenOn "0.0.0.0" 8080

        -- Read through the real decoder rather than a hand-built record: what
        -- has to hold is the decoder's own fallback, since it is what a file
        -- with no host at all gets, and what a password left unset assumes.
        it "keeps a configuration that names no host on loopback" $
            case TOML.decode "port = 8080\n" :: Either TOML.TOMLError ServerConfig of
                Left err -> expectationFailure (show err)
                Right sc -> listenOn Nothing sc `shouldBe` ListenOn "127.0.0.1" 8080

        it "lets --port override the configured port without moving the interface" $
            listenOn (Just 9000) (serverOn "0.0.0.0") `shouldBe` ListenOn "0.0.0.0" 9000

        -- --port 0 goes through the free-port path, which binds loopback and
        -- takes no host, so the configured one cannot be honoured there.
        it "asks for a free loopback port whatever host the configuration names" $
            listenOn (Just 0) (serverOn "0.0.0.0") `shouldBe` ListenOnFreeLoopbackPort

    describe "clientHost" $ do
        -- A listening address names interfaces to accept on. Handing one to a
        -- client as a destination gives http://0.0.0.0:8080, which fails
        -- outright on Windows, or http://*:8080, which is not a URL at all.
        it "sends a client to this machine when the server accepts on every interface" $
            map clientHost ["0.0.0.0", "::", "*", "*4", "!4", "*6", "!6"]
                `shouldBe` replicate 7 "localhost"

        it "leaves an address that names one interface alone" $
            map clientHost ["127.0.0.1", "::1", "192.168.1.10", "engine.internal"]
                `shouldBe` ["127.0.0.1", "::1", "192.168.1.10", "engine.internal"]

    describe "unknownKeys" $ do
        let unread t = case TOML.decode t :: Either TOML.TOMLError TOML.Table of
                Left err -> ["did not parse: " <> T.pack (show err)]
                Right doc -> unknownKeys configKeys doc

        -- The one that matters: a key wrongly reported unread is a warning on
        -- a file that is perfectly good, which teaches the reader to ignore
        -- warnings. The shipped configuration exercises about a quarter of the
        -- schema, so the fixture below names the rest.
        it "reads every key of the configuration this repository ships" $ do
            shipped <- TIO.readFile "volca.toml"
            unread shipped `shouldBe` []

        it "reads every key a document can name" $ do
            everyKey <- TIO.readFile "test/data/every-config-key.toml"
            unread everyKey `shouldBe` []

        -- The other direction, so the fixture cannot quietly stop covering
        -- what it claims to: whatever the schema names, the fixture spells
        -- out. Without this, a key dropped from configKeys would go on being
        -- reported unread on every valid file and no test would notice.
        it "leaves no key of the schema unexercised" $ do
            everyKey <- TIO.readFile "test/data/every-config-key.toml"
            case TOML.decode everyKey :: Either TOML.TOMLError TOML.Table of
                Left err -> expectationFailure (show err)
                Right doc ->
                    -- Compared without the [] an array carries in a path: the
                    -- schema names keys, not how many of each a file holds.
                    let named = map (T.replace "[]" "") (documentKeyPaths doc)
                     in filter (`notElem` named) (keyPaths configKeys) `shouldBe` []

        -- How geographies went missing from the Docker image's own config: a
        -- top-level key written below a header belongs to that header.
        it "names a top-level key written under a section" $
            unread "[server]\nport = 8080\ngeographies = \"data/geographies.csv\"\n"
                `shouldBe` ["server.geographies"]

        it "names a key a [[software]] entry does not carry" $
            unread "[[software]]\nname = \"X\"\nformats = [\"simapro\"]\nflow-lists = \"y\"\n"
                `shouldBe` ["software[].flow-lists"]

        it "names a key an array of tables does not carry" $
            unread "[[databases]]\nname = \"a\"\npath = \"a.zip\"\nactive = true\n"
                `shouldBe` ["databases[].active"]

        it "says once what twenty entries get wrong" $
            unread "[[databases]]\nname=\"a\"\npath=\"a\"\nactive=true\n[[databases]]\nname=\"b\"\npath=\"b\"\nactive=true\n"
                `shouldBe` ["databases[].active"]

        -- Scoring variables, computed formulas and location aliases are named
        -- by whoever writes the file, so no name there can be unknown.
        it "leaves the keys the file's author invents alone" $
            unread
                "[[methods]]\nname=\"EF\"\npath=\"x.zip\"\n\
                \[[methods.scoring]]\nname=\"ECS\"\n\
                \[methods.scoring.variables]\ncch = \"Climate change\"\n\
                \[methods.scoring.weighting]\ncch = 0.21\n"
                `shouldBe` []

        it "reaches a section nested two deep" $
            unread
                "[[methods]]\nname=\"EF\"\npath=\"x.zip\"\n\
                \[[methods.patches]]\nscale = 0.6\nmatch = { flow-name = \"Uranium\", flavour = \"x\" }\n"
                `shouldBe` ["methods[].patches[].match.flavour"]

    describe "keyPaths" $ do
        -- What `volca dump-config-schema` prints, which another build reads.
        it "names a key of every section, sorted" $ do
            let paths = keyPaths configKeys
            paths `shouldSatisfy` elem "hosting.read_only"
            paths `shouldSatisfy` elem "methods.scoring.weighting"
            paths `shouldSatisfy` elem "geographies"
            paths `shouldBe` sort paths

        -- A section whose keys the file's author invents is named, but its
        -- contents cannot be enumerated, so the list stops there.
        it "stops at a section the file's author fills" $
            filter (T.isPrefixOf "methods.scoring.variables") (keyPaths configKeys)
                `shouldBe` ["methods.scoring.variables"]

    describe "a classification preset's mode" $ do
        let modeOf t = ceMode <$> (TOML.decode ("system = \"AGB\"\nvalue = \"Food\"\n" <> t) :: Either TOML.TOMLError ClassificationEntry)
        it "reads exact when none is written, and the words every other surface reads" $ do
            modeOf "" `shouldBe` Right MatchExact
            modeOf "mode = \"contains\"\n" `shouldBe` Right MatchContains
            modeOf "mode = \"Equals\"\n" `shouldBe` Right MatchExact

        -- Read as contains, a negative mode would keep exactly what it names.
        it "refuses a mode that leaves out, and an unknown one" $ do
            modeOf "mode = \"not-exact\"\n" `shouldSatisfy` isLeft
            modeOf "mode = \"exatc\"\n" `shouldSatisfy` isLeft

    describe "expandClassificationPreset" $ do
        let raw =
                ClassificationPreset
                    { cpName = "raw"
                    , cpLabel = "Raw"
                    , cpDescription = Nothing
                    , cpFilters =
                        [ ClassificationEntry{ceSystem = "AGB", ceValue = "Agriculture", ceMode = MatchExact}
                        , ClassificationEntry{ceSystem = "AGB", ceValue = "Food", ceMode = MatchContains}
                        ]
                    }
        it "expands a configured preset into its filters" $
            expandClassificationPreset [raw] (Just "raw")
                `shouldBe` Right
                    [ ClassificationFilter{clfSystem = "AGB", clfValue = "Agriculture", clfMatch = MatchExact}
                    , ClassificationFilter{clfSystem = "AGB", clfValue = "Food", clfMatch = MatchContains}
                    ]

        it "filters nothing when no preset was asked for" $
            expandClassificationPreset [raw] Nothing `shouldBe` Right []

        -- An unknown name used to expand to no filters at all, which turned a
        -- request for one slice of the database into a request for all of it.
        it "refuses an unknown name instead of widening the query" $
            case expandClassificationPreset [raw] (Just "transformed") of
                Right filters -> expectationFailure ("expected a refusal, got " <> show filters)
                Left err -> do
                    err `shouldSatisfy` T.isInfixOf "transformed"
                    err `shouldSatisfy` T.isInfixOf "raw"

        it "says so when the instance carries no preset at all" $
            case expandClassificationPreset [] (Just "raw") of
                Right filters -> expectationFailure ("expected a refusal, got " <> show filters)
                Left err -> err `shouldSatisfy` T.isInfixOf "no classification presets"

    describe "HostingConfig" $ do
        -- The [hosting] fragment is the one interface the operator actually
        -- touches; a typo in a key name here would silently drop their words.
        let decodeHosting t = TOML.decode t :: Either TOML.TOMLError HostingConfig
        it "parses read_only_message" $
            case decodeHosting "read_only = true\nread_only_message = \"Ask the operator.\"\n" of
                Right hc -> hcReadOnlyMessage hc `shouldBe` "Ask the operator."
                Left e -> expectationFailure (show e)
        it "defaults read_only_message to unset when the key is absent" $
            case decodeHosting "read_only = true\n" of
                Right hc -> hcReadOnlyMessage hc `shouldBe` ""
                Left e -> expectationFailure (show e)

    describe "validateConfig" $ do
        let preset name =
                ClassificationPreset
                    { cpName = name
                    , cpLabel = name
                    , cpDescription = Nothing
                    , cpFilters = []
                    }
            decodeMethod t = TOML.decode t :: Either TOML.TOMLError MethodConfig

        -- Presets and methods are looked up by name, so a duplicate would
        -- silently shadow one of its bearers; startup refuses it instead.
        it "refuses two classification presets sharing a name" $
            case validateConfig defaultConfig{cfgClassificationPresets = [preset "raw", preset "raw"]} of
                Right _ -> expectationFailure "expected a refusal"
                Left err -> do
                    err `shouldSatisfy` T.isInfixOf "Duplicate classification preset"
                    err `shouldSatisfy` T.isInfixOf "raw"

        it "refuses two method collections sharing a name" $
            case decodeMethod "name = \"EF\"\npath = \"x.zip\"\n" of
                Left e -> expectationFailure (show e)
                Right mc -> case validateConfig defaultConfig{cfgMethods = [mc, mc]} of
                    Right _ -> expectationFailure "expected a refusal"
                    Left err -> do
                        err `shouldSatisfy` T.isInfixOf "Duplicate method collection"
                        err `shouldSatisfy` T.isInfixOf "EF"

        -- A reader is offered one collection first; two would leave the
        -- interface to pick between them, which is the guess this key removes.
        it "refuses two method collections marked as default" $
            case (decodeMethod "name = \"EF\"\npath = \"x.zip\"\ndefault = true\n", decodeMethod "name = \"IPCC\"\npath = \"y.zip\"\ndefault = true\n") of
                (Right ef, Right ipcc) -> case validateConfig defaultConfig{cfgMethods = [ef, ipcc]} of
                    Right _ -> expectationFailure "expected a refusal"
                    Left err -> do
                        err `shouldSatisfy` T.isInfixOf "default"
                        err `shouldSatisfy` T.isInfixOf "EF"
                        err `shouldSatisfy` T.isInfixOf "IPCC"
                failed -> expectationFailure (show failed)

        it "refuses a default method collection that is switched off" $
            case decodeMethod "name = \"EF\"\npath = \"x.zip\"\nactive = false\ndefault = true\n" of
                Left e -> expectationFailure (show e)
                Right mc -> case validateConfig defaultConfig{cfgMethods = [mc]} of
                    Right _ -> expectationFailure "expected a refusal"
                    Left err -> do
                        err `shouldSatisfy` T.isInfixOf "active = false"
                        err `shouldSatisfy` T.isInfixOf "EF"

        it "reads default on a method collection, false when absent" $
            case (decodeMethod "name = \"EF\"\npath = \"x.zip\"\ndefault = true\n", decodeMethod "name = \"EF\"\npath = \"x.zip\"\n") of
                (Right marked, Right plain) -> (mcDefault marked, mcDefault plain) `shouldBe` (True, False)
                failed -> expectationFailure (show failed)

        it "accepts distinct names" $
            case decodeMethod "name = \"EF\"\npath = \"x.zip\"\n" of
                Left e -> expectationFailure (show e)
                Right mc ->
                    validateConfig
                        defaultConfig
                            { cfgClassificationPresets = [preset "raw", preset "transformed"]
                            , cfgMethods = [mc]
                            }
                        `shouldSatisfy` isRight

    describe "MethodConfig global-methods" $ do
        let decodeMethod t = TOML.decode t :: Either TOML.TOMLError MethodConfig
        it "parses the global-methods list" $
            case decodeMethod "name = \"EF\"\npath = \"x.zip\"\nglobal-methods = [\"Land use\"]\n" of
                Right mc -> mcGlobalMethods mc `shouldBe` ["Land use"]
                Left e -> expectationFailure (show e)
        it "defaults global-methods to empty when the key is absent" $
            case decodeMethod "name = \"EF\"\npath = \"x.zip\"\n" of
                Right mc -> mcGlobalMethods mc `shouldBe` []
                Left e -> expectationFailure (show e)

    describe "MethodConfig patches" $ do
        let decodeMethod t = TOML.decode t :: Either TOML.TOMLError MethodConfig

        it "defaults patches to empty when the key is absent" $
            case decodeMethod "name = \"EF\"\npath = \"x.zip\"\n" of
                Right mc -> mcPatches mc `shouldBe` []
                Left e -> expectationFailure (show e)

        it "parses a scale patch with a category + flow-name-prefix selector" $
            case decodeMethod
                "name = \"EF\"\npath = \"x.zip\"\n\n\
                \[[patches]]\n\
                \description = \"uraniumFRU\"\n\
                \match = { category = \"Resource use, fossils\", flow-name-prefix = \"Uranium\" }\n\
                \scale = 0.6\n" of
                Right mc -> case mcPatches mc of
                    [patch] -> do
                        mpDescription patch `shouldBe` Just "uraniumFRU"
                        mpmCategory (mpMatch patch) `shouldBe` Just "Resource use, fossils"
                        mpmFlowNamePrefix (mpMatch patch) `shouldBe` Just "Uranium"
                        mpOp patch `shouldBe` ScaleBy 0.6
                    ps -> expectationFailure ("expected exactly one patch, got " <> show (length ps))
                Left e -> expectationFailure (show e)

        it "parses a set-value patch with a subcompartment-contains selector" $
            case decodeMethod
                "name = \"EF\"\npath = \"x.zip\"\n\n\
                \[[patches]]\n\
                \match = { subcompartment-contains = \"long-term\" }\n\
                \set-value = 0.0\n" of
                Right mc -> case mcPatches mc of
                    [patch] -> do
                        mpmSubcompartmentContains (mpMatch patch) `shouldBe` Just "long-term"
                        mpOp patch `shouldBe` SetValueTo 0.0
                    ps -> expectationFailure ("expected exactly one patch, got " <> show (length ps))
                Left e -> expectationFailure (show e)

        it "rejects a patch with both scale and set-value" $
            case decodeMethod
                "name = \"EF\"\npath = \"x.zip\"\n\n\
                \[[patches]]\n\
                \match = { flow-name = \"Uranium\" }\n\
                \scale = 0.6\n\
                \set-value = 0.0\n" of
                Left _ -> pure ()
                Right _ -> expectationFailure "expected a decode error for scale + set-value together"

        it "rejects a patch with neither scale nor set-value" $
            case decodeMethod
                "name = \"EF\"\npath = \"x.zip\"\n\n\
                \[[patches]]\n\
                \match = { flow-name = \"Uranium\" }\n" of
                Left _ -> pure ()
                Right _ -> expectationFailure "expected a decode error when neither scale nor set-value is set"

        it "rejects a patch whose selector matches every CF" $
            case decodeMethod
                "name = \"EF\"\npath = \"x.zip\"\n\n\
                \[[patches]]\n\
                \match = {}\n\
                \scale = 0.6\n" of
                Left _ -> pure ()
                Right _ -> expectationFailure "expected a decode error for an empty selector"

        it "rejects a selector whose CAS number is not one, saying why" $
            case decodeMethod
                "name = \"EF\"\npath = \"x.zip\"\n\n\
                \[[patches]]\n\
                \match = { cas = \"7446-09-6\" }\n\
                \scale = 0.6\n" of
                Left e -> show e `shouldContain` "check digit"
                Right _ -> expectationFailure "expected a decode error for a wrong CAS number"

        it "rejects a blank CAS selector, which would reach every factor of the category" $
            case decodeMethod
                "name = \"EF\"\npath = \"x.zip\"\n\n\
                \[[patches]]\n\
                \match = { category = \"Climate change\", cas = \"\" }\n\
                \scale = 0.5\n" of
                Left e -> show e `shouldContain` "missing"
                Right _ -> expectationFailure "expected a decode error for a blank CAS number"

        it "rejects a blank part of a name, which would reach every factor" $
            forM_ ["flow-name-prefix", "subcompartment-contains"] $ \key ->
                case decodeMethod (T.unlines ["name = \"EF\"", "path = \"x.zip\"", "[[patches]]", "match = { " <> key <> " = \" \" }", "scale = 0.0"]) of
                    Left e -> show e `shouldContain` "blank"
                    Right _ -> expectationFailure ("expected a decode error for a blank " <> T.unpack key)

    describe "DatabaseConfig patches" $ do
        let decodeDatabase t = TOML.decode t :: Either TOML.TOMLError DatabaseConfig
            patched selector =
                T.unlines
                    [ "name = \"src\""
                    , "path = \"src.csv\""
                    , "[[patches]]"
                    , "match = { flow-name-contains = \"" <> selector <> "\" }"
                    , "set-value = 0.0"
                    ]

        let withChange change =
                fmap (map xpChange . dcPatches) . decodeDatabase . T.unlines $
                    ["name = \"src\"", "path = \"src.csv\"", "[[patches]]", "match = { flow-name = \"Diesel\" }"] <> change

        it "gives the matched lines a spread stated as factors of their amount" $
            withChange ["spread = { distribution = \"lognormal\", geometric-sd = 1.2 }"]
                `shouldBe` Right [ChangeSpread (SetSpread (either (error . T.unpack) id (lognormalSpread 1.2)))]

        it "changes an amount and its spread together, or takes the spread away" $ do
            withChange ["scale = 0.5", "spread = { distribution = \"normal\", sd = 0.1 }"]
                `shouldBe` Right [ChangeAmount (ScaleBy 0.5) (Just (SetSpread (either (error . T.unpack) id (normalSpread 0.1))))]
            withChange ["spread = { distribution = \"none\" }"] `shouldBe` Right [ChangeSpread DropSpread]
            withChange ["set-value = 2.0"] `shouldBe` Right [ChangeAmount (SetValueTo 2) Nothing]

        it "refuses a patch that changes nothing, and a spread stated for another amount" $ do
            withChange [] `shouldSatisfy` isLeft
            withChange ["spread = { distribution = \"uniform\", minimum = 1.2, maximum = 1.5 }"] `shouldSatisfy` isLeft
            withChange ["spread = { distribution = \"pareto\" }"] `shouldSatisfy` isLeft

        it "refuses a field the distribution does not take, rather than drop it" $ do
            withChange ["spread = { distribution = \"uniform\", minimum = 0.8, mode = 1.0, maximum = 1.2 }"] `shouldSatisfy` isLeft
            withChange ["spread = { distribution = \"none\", geometric-sd = 1.2 }"] `shouldSatisfy` isLeft

        it "rejects a blank part of a name, which every name contains" $
            case decodeDatabase (patched " ") of
                Left _ -> pure ()
                Right _ -> expectationFailure "expected a decode error for a blank selector"

        it "gives a derived database, and a copy of it, the patches of the database whose files they read" $
            case decodeDatabase (patched "creosote") of
                Left e -> expectationFailure (show e)
                Right source -> do
                    let derived = source{dcName = "derived", dcPatches = [], dcIsUploaded = True, dcSource = Just "src"}
                        copy = derived{dcName = "copy", dcSource = Just "derived"}
                        upload = derived{dcName = "upload", dcSource = Nothing}
                    dcPatches source `shouldNotBe` []
                    map dcPatches (withSourcePatches [source, derived, copy, upload])
                        `shouldBe` [dcPatches source, dcPatches source, dcPatches source, []]

    describe "DatabaseConfig licence" $ do
        let decodeDatabase t = TOML.decode t :: Either TOML.TOMLError DatabaseConfig
            entry extra = T.unlines (["name = \"src\"", "path = \"src.csv\""] ++ extra)
            refused = membersOnly
            accepted = either (const False) (const True)

        it "reads no licence when the entry says nothing" $
            fmap dcLicence (decodeDatabase (entry [])) `shouldBe` Right LicenceUnstated

        it "reads a standard licence by its identifier" $
            fmap dcLicence (decodeDatabase (entry ["licence = \"CC-BY-NC-4.0\""])) `shouldBe` Right (LicenceStandard CCBYNC)

        it "reads an own licence and what it refuses" $
            fmap dcLicence (decodeDatabase (entry ["licence_text = \"Members only\"", "refuses = [\"download\"]", "attribution = true"]))
                `shouldBe` Right refused

        it "reads whether its readers accept it first" $
            fmap (isJust . licenceFingerprint . dcLicence) (decodeDatabase (entry ["licence_text = \"Ours\"", "accept = true"])) `shouldBe` Right True

        -- Ignored, the switch these keys replaced would read a refusal as no licence at all.
        it "stops on the downloads key it no longer reads" $
            decodeDatabase (entry ["downloads = \"refused\""]) `shouldNotSatisfy` accepted

        it "stops on a permission it cannot read" $
            decodeDatabase (entry ["licence_text = \"Ours\"", "refuses = [\"downloads\"]"]) `shouldNotSatisfy` accepted

        it "serves a copy, and a copy of it, under the licence of the database whose files they read" $
            case decodeDatabase (entry ["licence_text = \"Members only\"", "refuses = [\"download\"]"]) of
                Left e -> expectationFailure (show e)
                Right source -> do
                    let copy = source{dcName = "copy", dcIsUploaded = True, dcSource = Just "src", dcLicence = LicenceUnstated}
                        copyOfCopy = copy{dcName = "copy2", dcSource = Just "copy"}
                        configs = M.fromList [(dcName c, c) | c <- [source, copy, copyOfCopy]]
                    map (`granted` Download) [licenceOf configs copy, licenceOf configs copyOfCopy] `shouldBe` [False, False]

        it "reads a licence changed since a loaded database took its copy of the config" $
            case decodeDatabase (entry []) of
                Left e -> expectationFailure (show e)
                Right held ->
                    licenceOf (M.singleton "src" held{dcLicence = refused}) held `shouldBe` refused

        it "keeps a copy's own licence when its source is gone, and stops on a loop" $
            case decodeDatabase (entry []) of
                Left e -> expectationFailure (show e)
                Right base -> do
                    let orphan = base{dcName = "orphan", dcSource = Just "gone", dcLicence = refused}
                        a = base{dcName = "a", dcSource = Just "b", dcLicence = refused}
                        b = base{dcName = "b", dcSource = Just "a"}
                        configs = M.fromList [(dcName c, c) | c <- [orphan, a, b]]
                    licenceOf configs orphan `shouldBe` refused
                    -- A loop ends at the last database before one repeats.
                    licenceOf configs a `shouldBe` dcLicence b

    let registry path uploaded = RefDataConfig{rdName = "flows", rdSource = FromFile path, rdActive = True, rdIsUploaded = uploaded, rdIsAuto = False, rdDescription = Nothing, rdAdded = Nothing}
        reading path = defaultConfig{cfgFlowSynonyms = [registry path False]}

    describe "DatabaseConfig release" $ do
        let decodeDatabase t = TOML.decode t :: Either TOML.TOMLError DatabaseConfig
            entry extra = T.unlines (["name = \"src\"", "path = \"src.csv\""] ++ extra)

        it "reads no release when the entry declares none" $
            fmap dcRelease (decodeDatabase (entry [])) `shouldBe` Right Nothing

        it "reads a release with its system model" $
            fmap dcRelease (decodeDatabase (entry ["release = { name = \"ecoinvent\", version = \"3.12\", system_model = \"cut-off\" }"]))
                `shouldBe` Right (Just (Release "ecoinvent" "3.12" (Just "cut-off")))

        it "refuses a release without its version" $
            either (const True) (const False) (decodeDatabase (entry ["release = { name = \"ecoinvent\" }"])) `shouldBe` True

    describe "dataBundleDir" $ do
        it "is the directory of the flow registry the engine reads" $
            dataBundleDir (reading "/opt/volca-data/3/flows.csv") `shouldBe` Just "/opt/volca-data/3"

        it "skips an uploaded registry, which lives with the uploads, not the bundle" $
            dataBundleDir defaultConfig{cfgFlowSynonyms = [registry "uploads/mine.csv" True, registry "data/flows.csv" False]}
                `shouldBe` Just "data"

        it "is Nothing when the registry is the built-in one: no bundle on disk" $
            dataBundleDir defaultConfig `shouldBe` Nothing

    describe "readDataVersion" $ do
        it "reads the VERSION file beside the registry the engine reads" $ do
            expected <- T.strip <$> TIO.readFile "data/VERSION"
            v <- readDataVersion (reading "data/flows.csv")
            v `shouldBe` Just (DataVersion expected)

        it "is the built-in version when the registry is built in" $
            readDataVersion defaultConfig `shouldReturn` Just builtinDataVersion

        it "is Nothing when the registry's directory carries no VERSION" $
            readDataVersion (reading "test/flows.csv") `shouldReturn` Nothing

    describe "refDataDecoder" $ do
        let decodeUnits = TOML.decodeWith (getFieldWith (getArrayOf (refDataDecoder BuiltinUnits)) "units")

        it "reads a path as a file, named after it by default" $
            fmap (map (\r -> (rdName r, rdSource r))) (decodeUnits "[[units]]\npath = \"mine.csv\"\n")
                `shouldBe` Right [("mine.csv", FromFile "mine.csv")]

        it "reads a name without a path as the built-in table, which is how a file switches it off" $
            fmap (map (\r -> (rdSource r, rdActive r))) (decodeUnits "[[units]]\nname = \"Default units\"\nactive = false\n")
                `shouldBe` Right [(BuiltIn BuiltinUnits, False)]

        it "refuses a pathless entry that is not the built-in of its own table" $
            case decodeUnits "[[units]]\nname = \"Default flow synonyms\"\n" of
                Left err -> show err `shouldContain` "Default units"
                Right _ -> expectationFailure "expected a decode error naming the built-in table"

    describe "withBuiltins" $ do
        it "lists the built-in table of a kind the configuration says nothing about" $
            map rdSource (cfgUnits (withBuiltins defaultConfig{cfgUnits = []})) `shouldBe` [BuiltIn BuiltinUnits]

        it "lets a file of the same name stand in for the built-in" $ do
            let mine = (builtinEntry BuiltinUnits){rdSource = FromFile "mine.csv"}
            cfgUnits (withBuiltins defaultConfig{cfgUnits = [mine]}) `shouldBe` [mine]

        -- Tables of one kind are merged in name order, "Default ..." first,
        -- so adding the built-in beside an operator's own file would let it
        -- win on every key they share, without a word. Their list is theirs.
        it "leaves a kind the configuration lists alone, whatever the names" $ do
            let mine = mkRef "mine.csv"
            cfgUnits (withBuiltins defaultConfig{cfgUnits = [mine]}) `shouldBe` [mine]

        it "keeps the built-in beside the operator's own when named" $ do
            let mine = mkRef "mine.csv"
                both = [mine, builtinEntry BuiltinUnits]
            cfgUnits (withBuiltins defaultConfig{cfgUnits = both}) `shouldBe` both

        it "keeps a switched-off built-in listed, off" $ do
            let off = (builtinEntry BuiltinUnits){rdActive = False}
            map rdActive (cfgUnits (withBuiltins defaultConfig{cfgUnits = [off]})) `shouldBe` [False]

        it "is what the defaults are" $
            map (fmap rdName . listToMaybe) [cfgFlowSynonyms defaultConfig, cfgCompartmentMappings defaultConfig, cfgUnits defaultConfig, cfgEnergyDensities defaultConfig]
                `shouldBe` map (Just . builtinName) builtinTables

    describe "built-in methods" $ do
        let decodeMethods :: Text -> Either TOML.TOMLError [MethodConfig]
            decodeMethods = TOML.decodeWith (getFieldWith (getArrayOf TOML.tomlDecoder) "methods")
            originsAfterBuiltins :: Text -> Either TOML.TOMLError [(Text, MethodOrigin, Bool)]
            originsAfterBuiltins toml =
                map (\m -> (mcName m, mcOrigin m, mcActive m)) . cfgMethods . withBuiltins . (\ms -> defaultConfig{cfgMethods = ms})
                    <$> decodeMethods toml

        it "are listed, on, when the configuration names none" $
            map (\m -> (mcOrigin m, mcActive m)) (cfgMethods defaultConfig)
                `shouldBe` map (\b -> (MethodBuiltIn b, True)) builtinMethods

        -- Collections are never merged, so the built-in beside an operator's
        -- own changes none of their scores: unlike a table, it stays.
        it "stay beside a collection the configuration adds" $
            originsAfterBuiltins "[[methods]]\nname = \"EF\"\npath = \"ef.zip\"\n"
                `shouldBe` Right [("EF", MethodFromFile "ef.zip", True), ("plain-indicators", MethodBuiltIn BuiltinPlainIndicators, True)]

        it "are switched off by naming one without a path" $
            originsAfterBuiltins "[[methods]]\nname = \"plain-indicators\"\nactive = false\n"
                `shouldBe` Right [("plain-indicators", MethodBuiltIn BuiltinPlainIndicators, False)]

        it "are replaced by a file of the same name" $
            originsAfterBuiltins "[[methods]]\nname = \"plain-indicators\"\npath = \"mine.csv\"\n"
                `shouldBe` Right [("plain-indicators", MethodFromFile "mine.csv", True)]

        it "refuse a pathless entry that names none of them" $
            case decodeMethods "[[methods]]\nname = \"EF\"\n" of
                Left err -> show err `shouldContain` "plain-indicators"
                Right _ -> expectationFailure "expected a decode error naming the built-in collections"

        it "have no path to redirect or resolve" $
            map mcOrigin (cfgMethods (resolveConfigPaths (Just "/etc/volca/volca.toml") (applyDataDir (Just "/d") defaultConfig)))
                `shouldBe` map MethodBuiltIn builtinMethods

    describe "redirectIntoDataDir" $ do
        it "leaves paths unchanged when VOLCA_DATA_DIR is unset" $
            redirectIntoDataDir Nothing "data/flows.csv" `shouldBe` "data/flows.csv"

        it "redirects unix-style data/ prefix to the env-var dir" $
            redirectIntoDataDir (Just "/opt/volca-data/v1") "data/flows.csv"
                `shouldBe` "/opt/volca-data/v1/flows.csv"

        it "redirects windows-style data\\ prefix the same way" $
            redirectIntoDataDir (Just "/opt/volca-data/v1") "data\\flows.csv"
                `shouldBe` "/opt/volca-data/v1/flows.csv"

        it "leaves non-data paths alone (user databases must not be redirected)" $
            redirectIntoDataDir (Just "/opt/volca-data/v1") "DBs/agribalyse.7z"
                `shouldBe` "DBs/agribalyse.7z"

        it "leaves absolute paths alone even if they happen to start with 'data'" $
            redirectIntoDataDir (Just "/opt/volca-data/v1") "/etc/data/flows.csv"
                `shouldBe` "/etc/data/flows.csv"

    describe "applyDataDir" $ do
        let cfg =
                defaultConfig
                    { cfgGeographies = Just "data/geographies.csv"
                    , cfgChemSynonyms = Just "data/chem.csv"
                    , cfgSubstanceEdges = Just "data/edges.csv"
                    , cfgFlowSynonyms = [mkRef "data/flows.csv"]
                    , cfgCompartmentMappings = [mkRef "data/compartments.csv"]
                    , cfgUnits = [mkRef "data/units.csv"]
                    , cfgEnergyDensities = [mkRef "data/energy.csv"]
                    }

        it "rewrites every reference-data path when the env var is set" $ do
            let resolved = applyDataDir (Just "/d") cfg
            cfgGeographies resolved `shouldBe` Just "/d/geographies.csv"
            cfgChemSynonyms resolved `shouldBe` Just "/d/chem.csv"
            cfgSubstanceEdges resolved `shouldBe` Just "/d/edges.csv"
            map rdSource (cfgFlowSynonyms resolved) `shouldBe` [FromFile "/d/flows.csv"]
            map rdSource (cfgCompartmentMappings resolved) `shouldBe` [FromFile "/d/compartments.csv"]
            map rdSource (cfgUnits resolved) `shouldBe` [FromFile "/d/units.csv"]
            map rdSource (cfgEnergyDensities resolved) `shouldBe` [FromFile "/d/energy.csv"]

        -- Both rewrites walk one enumeration of the path-bearing fields, so
        -- what keeps them apart is the kind each field is tagged with. The
        -- fixture paths open with "data/" on purpose: that prefix is the only
        -- input redirectIntoDataDir acts on, so a database tagged as reference
        -- data would be visibly redirected here and nowhere else.
        it "leaves user content where the operator put it" $
            withParsedPaths "data/agb.CSV" "data/ef.zip" $ \db method -> do
                let userCfg = cfg{cfgDatabases = [db], cfgMethods = [method]}
                applyDataDir (Just "/d") userCfg
                    `shouldBe` (applyDataDir (Just "/d") cfg){cfgDatabases = [db], cfgMethods = [method]}

        it "is a no-op when the env var is unset" $
            applyDataDir Nothing cfg `shouldBe` cfg

        it "leaves a built-in table alone: it has no path to redirect" $
            map rdSource (cfgUnits (applyDataDir (Just "/d") defaultConfig)) `shouldBe` [BuiltIn BuiltinUnits]

    describe "resolveConfigPaths" $ do
        let withParsed = withParsedPaths "agb.CSV" "ef.zip"

        it "prefixes every relative path with the config file's directory" $
            withParsed $ \db method -> do
                let cfg =
                        defaultConfig
                            { cfgDatabases = [db]
                            , cfgMethods = [method]
                            , cfgFlowSynonyms = [mkRef "flows.csv"]
                            , cfgCompartmentMappings = [mkRef "compartments.csv"]
                            , cfgUnits = [mkRef "units.csv"]
                            , cfgEnergyDensities = [mkRef "energy.csv"]
                            , cfgGeographies = Just "geographies.csv"
                            , cfgChemSynonyms = Just "chem.csv"
                            , cfgSubstanceEdges = Just "edges.csv"
                            }
                    resolved = resolveConfigPaths (Just "/etc/volca/volca.toml") cfg
                -- A method path used to follow the process while the database
                -- path beside it followed the file. They move together now.
                -- Expected values go through 'normalise' too: on Windows the
                -- resolver emits backslashes.
                map dcPath (cfgDatabases resolved) `shouldBe` [normalise "/etc/volca/agb.CSV"]
                map mcOrigin (cfgMethods resolved) `shouldBe` [MethodFromFile (normalise "/etc/volca/ef.zip")]
                map rdSource (cfgFlowSynonyms resolved) `shouldBe` [FromFile (normalise "/etc/volca/flows.csv")]
                map rdSource (cfgCompartmentMappings resolved) `shouldBe` [FromFile (normalise "/etc/volca/compartments.csv")]
                map rdSource (cfgUnits resolved) `shouldBe` [FromFile (normalise "/etc/volca/units.csv")]
                map rdSource (cfgEnergyDensities resolved) `shouldBe` [FromFile (normalise "/etc/volca/energy.csv")]
                cfgGeographies resolved `shouldBe` Just (normalise "/etc/volca/geographies.csv")
                cfgChemSynonyms resolved `shouldBe` Just (normalise "/etc/volca/chem.csv")
                cfgSubstanceEdges resolved `shouldBe` Just (normalise "/etc/volca/edges.csv")

        it "leaves an absolute path alone" $
            withParsed $ \_ method -> do
                let cfg = defaultConfig{cfgMethods = [method{mcOrigin = MethodFromFile "/srv/methods/ef.zip"}]}
                map mcOrigin (cfgMethods (resolveConfigPaths (Just "/etc/volca/volca.toml") cfg))
                    `shouldBe` [MethodFromFile (normalise "/srv/methods/ef.zip")]

        it "falls back to the process directory when there is no config file" $
            withParsed $ \_ method -> do
                let cfg = defaultConfig{cfgMethods = [method]}
                map mcOrigin (cfgMethods (resolveConfigPaths Nothing cfg)) `shouldBe` [MethodFromFile "ef.zip"]

        it "keeps the shipped data bundle applyDataDir already pointed at" $ do
            -- applyDataDir runs first and turns "data/x" into an absolute path;
            -- resolving after it must not prefix that a second time.
            let cfg = defaultConfig{cfgFlowSynonyms = [mkRef "data/flows.csv"]}
                bundled = applyDataDir (Just "/opt/volca/data") cfg
            map rdSource (cfgFlowSynonyms (resolveConfigPaths (Just "/etc/volca/volca.toml") bundled))
                `shouldBe` [FromFile (normalise "/opt/volca/data/flows.csv")]

    describe "loadConfigOrDefault" $ do
        it "yields the validated defaults when no path is given" $ do
            result <- loadConfigOrDefault Nothing
            case result of
                Right cfg -> cfgDatabases cfg `shouldBe` []
                Left err -> expectationFailure (show err)

        it "still fails loudly on an explicit path that does not exist" $ do
            result <- loadConfigOrDefault (Just "/nonexistent/volca.toml")
            case result of
                Left err -> err `shouldSatisfy` ("Config file not found" `T.isPrefixOf`)
                Right _ -> expectationFailure "expected a missing explicit config to fail"

    describe "ScoringSetConfig labels" $ do
        let decodeSet :: Text -> Either TOML.TOMLError ScoringSetConfig
            decodeSet = TOML.decode

        it "accepts a label on a computed variable" $ do
            let toml =
                    "name = \"ECS\"\n\
                    \[computed]\n\
                    \etf = \"2 * etfo + etfi\"\n\
                    \[labels]\n\
                    \etf = \"Ecotoxicity, freshwater\"\n"
            fmap sscLabels (decodeSet toml)
                `shouldBe` Right (M.singleton "etf" "Ecotoxicity, freshwater")

        it "accepts a label on a primitive variable" $ do
            let toml =
                    "name = \"ECS\"\n\
                    \[variables]\n\
                    \cch = \"Climate change\"\n\
                    \[labels]\n\
                    \cch = \"Changement climatique\"\n"
            fmap sscLabels (decodeSet toml)
                `shouldBe` Right (M.singleton "cch" "Changement climatique")

        it "rejects a label whose key matches no scoring variable" $ do
            let toml =
                    "name = \"ECS\"\n\
                    \[computed]\n\
                    \etf = \"2 * etfo + etfi\"\n\
                    \[labels]\n\
                    \eft = \"Ecotoxicity, freshwater\"\n"
            case decodeSet toml of
                Right _ -> expectationFailure "orphan label key must be rejected"
                Left err -> show err `shouldContain` "eft"
