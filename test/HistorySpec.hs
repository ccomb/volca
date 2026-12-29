{-# LANGUAGE OverloadedStrings #-}

module HistorySpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Test.Hspec

import Data.JournalFile (Author (..), Channel (..), Entry (..), sourceFrom)
import Database.ActivityEntry (EntryKind (..), EntryText (..), readEntry)
import Database.Author (ActivityText (..), AmountFrom (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProducts (..), ExchangeEdit (..), ExchangeSelector (..), SpreadEdit (..), oneProduct)
import Database.History
import Database.Journal (Change (..), CreatedProcess (..), EditLine (..), FlowLine (..), JournalEvent, JournalOp (..), ParameterLine (..), Prior (..), Refiling (..), Stated (..), noteFrom, nothingStated)
import SubstanceRegistry (Cas (..), readCas, validCas)
import TestHelpers (createdAs, modelDividingBy)
import Types (AllocationProperty (..), NamedSubcompartment (..), Parameter (..), ParameterDefinition (..), Reading (..), Release (..), StatedAmount (..), Uncertainty (..))
import WholeProcessFixture (threeMade, writtenFactory)

bread :: AuthoredActivity
bread =
    AuthoredActivity
        { aaName = "bread"
        , aaLocation = "FR"
        , aaDescription = []
        , aaProducts = oneProduct "bread" 1 "kg"
        , aaExchanges = []
        , aaEntries = []
        }

flowId :: UUID.UUID
flowId = UUID.nil

value :: Double -> Parameter
value amount = Parameter{parameterDefinition = InputParameter amount Nothing, parameterUnit = Just "km", parameterDescription = ""}

history :: [HistoryLine]
history =
    describeJournal
        (namerFor Nothing)
        [ Entry "2026-10-01" Nothing Nothing (Change nothingStated (Created [createdAs "a_b" bread]))
        , Entry "2026-10-02" (Just (Author "acc-1" "ana")) Nothing (Change (Stated (noteFrom "Measured on site") Nothing) (Edited "a_b" [EditLine (SetAmount (SelectBiosphere flowId) 3 FromCall KeepSpread) 1 (Prior [1.2]), EditLine (RemoveExchange (SelectInput "c_d")) 1 PriorUnknown, EditLine (SetProperty Price flowId (Just (StatedAmount "EUR2005" 0.42))) 1 (Prior []), EditLine (SetProperty Price flowId Nothing) 1 (Prior [])]))
        , Entry "2026-10-03" Nothing Nothing (Change nothingStated (ParametersEdited [ParameterLine "distance" (Just (value 90)) (Prior (Just (value 120))), ParameterLine "new" (Just (value 1)) (Prior Nothing)]))
        , Entry "2026-10-04" Nothing Nothing (Change nothingStated (Deleted ["a_b"]))
        ]

{- | The one report line each change owes, without the provenance of the
database around them.
-}
reportOf :: [JournalEvent] -> [Text]
reportOf events =
    filter
        (\line -> any (`T.isPrefixOf` line) ["Through:", "Source:"])
        (T.lines (changesReport Provenance{pvDatabase = "d", pvOriginal = Just (Original "o" Nothing), pvReallocated = Nothing} (Carried Nothing (Journal "d" (describeJournal (namerFor Nothing) events)))))

spec :: Spec
spec = describe "Database.History" $ do
    it "says what it makes and how it is shared" $ do
        let created = CreatedProcess{cdActivity = writtenFactory (SharedByProperty Price threeMade), cdWritten = "f_s" :| ["f_m", "f_p"]}
        concatMap hlDetails (describeJournal (namerFor Nothing) [Entry "t" Nothing Nothing (Change nothingStated (Created [created]))])
            `shouldBe` ["Sugar factory (FR), which makes white sugar, molasses and dried pulp, shared by price"]

    it "says a database written from an empty one modifies no original" $ do
        let report = changesReport Provenance{pvDatabase = "duvet", pvOriginal = Nothing, pvReallocated = Nothing} (Carried Nothing (Journal "duvet" []))
        take 3 (T.lines report) `shouldBe` ["# Changes to duvet", "", "Written in Volca from an empty database, change by change."]
        report `shouldNotSatisfy` T.isInfixOf "publisher of the original"
    it "reports a change made through the assistant tools, and the source it cites" $
        reportOf [Entry "t" Nothing (Just ThroughMcp) (Change (Stated Nothing (either (const Nothing) Just (sourceFrom "Camplone 2025" (Just 7) (Just "63 kg N/ha")))) (Deleted ["a_b"]))]
            `shouldBe` ["Through: the assistant tools (MCP)", "Source: Camplone 2025, p. 7: \"63 kg N/ha\""]

    it "reports a change without the name asked for, nor another its account signed with, with its date, its reason and its source" $ do
        let signed account name at = Entry at (Just (Author account name)) Nothing (Change (Stated (noteFrom "Measured on site") (either (const Nothing) Just (sourceFrom "Camplone 2025" Nothing Nothing))) (Deleted ["a_b"]))
            told = unsignedBy (S.singleton "ana") (describeJournal (namerFor Nothing) [signed "acc-1" "ana" "2026-10-01", signed "acc-2" "ben" "2026-10-02", signed "acc-1" "ana-martin" "2026-10-03"])
            report = T.lines (changesReport Provenance{pvDatabase = "d", pvOriginal = Nothing, pvReallocated = Nothing} (Carried Nothing (Journal "d" told)))
        filter (\line -> any (`T.isPrefixOf` line) ["##", "By:", "Reason:", "Source:"]) report
            `shouldBe` [ "## 2026-10-01: Deleted 1 process"
                       , "Reason: Measured on site"
                       , "Source: Camplone 2025"
                       , "## 2026-10-02: Deleted 1 process"
                       , "By: @ben"
                       , "Reason: Measured on site"
                       , "Source: Camplone 2025"
                       , "## 2026-10-03: Deleted 1 process"
                       , "Reason: Measured on site"
                       , "Source: Camplone 2025"
                       ]

    it "says nothing of a change made over HTTP, nor of one with no channel kept" $
        reportOf [Entry "t" Nothing via (Change nothingStated (Deleted ["a_b"])) | via <- [Just ThroughHttp, Nothing]]
            `shouldBe` []

    it "says each change in words, with the value it replaced when it was kept" $
        map (\line -> (hlSummary line, hlDetails line)) history
            `shouldBe` [ ("Added 1 process", ["\"bread\" (FR), a_b"])
                       , ("Edited \"a_b\"", ["Flow 00000000-0000-0000-0000-000000000000: amount from 1.2 set to 3.0", "Input from \"c_d\": removed", "Product 00000000-0000-0000-0000-000000000000: price set to 0.42 EUR2005", "Product 00000000-0000-0000-0000-000000000000: price removed"])
                       , ("Changed 2 database parameters", ["distance changed from 120.0 km to 90.0 km", "new added: 1.0 km"])
                       , ("Deleted 1 process", ["\"a_b\""])
                       ]

    it "says where a flow was filed, and in how many exchanges" $
        map (\line -> (hlSummary line, hlDetails line)) (describeJournal (namerFor Nothing) [Entry "t" Nothing Nothing (Change nothingStated (FlowsEdited [SubcompartmentLine (Refiling flowId (NamedSubcompartment "in ground") flowId 3)]))])
            `shouldBe` [("Corrected 1 flow", [UUID.toText flowId <> " filed in ground, in 3 exchanges"])]

    it "says the CAS number a flow was given, and the one it replaced when there was one" $ do
        cas <- maybe (fail "not a CAS number") pure (validCas (readCas "7446-09-5"))
        map (\line -> (hlSummary line, hlDetails line)) (describeJournal (namerFor Nothing) [Entry "t" Nothing Nothing (Change nothingStated (FlowsEdited [CasLine flowId cas (readCas "0"), CasLine flowId cas CasAbsent]))])
            `shouldBe` [
                           ( "Corrected 2 flows"
                           ,
                               [ "CAS number of 00000000-0000-0000-0000-000000000000 changed from 0 to 7446-09-5"
                               , "CAS number of 00000000-0000-0000-0000-000000000000 set to 7446-09-5"
                               ]
                           )
                       ]

    it "names each value a process states about itself that an edit sets or removes" $ do
        let stating kind name set = either (error . T.unpack) (\entry -> EditLine (SetText (ActivityStates entry)) 1 (Prior [])) (readEntry (EntryText kind name set))
        map hlDetails (describeJournal (namerFor Nothing) [Entry "t" Nothing Nothing (Change nothingStated (Edited "a_b" [stating Documentation "Technology" (Just "Pressed."), stating Classification "ISIC" (Just "1050"), stating Dates "created" Nothing, stating Editions "referenceYear" (Just "2025")]))])
            `shouldBe` [["Documentation \"Technology\" rewritten", "Classification \"ISIC\" set to 1050", "Date \"created\" removed", "Edition \"referenceYear\" set to 2025"]]

    it "marks an amount set that the person typed" $
        map hlDetails (describeJournal (namerFor Nothing) [Entry "t" Nothing Nothing (Change nothingStated (Edited "a_b" [EditLine (SetAmount (SelectBiosphere flowId) 3 TypedByPerson KeepSpread) 1 (Prior [1.2])]))])
            `shouldBe` [["Flow " <> UUID.toText flowId <> ": amount from 1.2 set to 3.0 (typed by the user)"]]

    it "says when an amount set replaces or removes the line's distribution" $ do
        let set spreadEdit = EditLine (SetAmount (SelectBiosphere flowId) 3 FromCall spreadEdit) 1 (Prior [1.2])
        map hlDetails (describeJournal (namerFor Nothing) [Entry "t" Nothing Nothing (Change nothingStated (Edited "a_b" [set (ReplaceSpread (Uniform 2 4)), set RemoveSpread]))])
            `shouldBe` [
                           [ "Flow " <> UUID.toText flowId <> ": amount from 1.2 set to 3.0, with a new distribution"
                           , "Flow " <> UUID.toText flowId <> ": amount from 1.2 set to 3.0, without its distribution"
                           ]
                       ]

    it "lists the lines of a created process whose amount the person typed, and only those" $ do
        let flour = AuthoredLine (AuthoredTechInput "c_d" 0.42 Nothing Nothing Nothing) TypedByPerson
            water = AuthoredLine (AuthoredTechInput "e_f" 0.6 Nothing Nothing Nothing) FromCall
        map hlDetails (describeJournal (namerFor Nothing) [Entry "t" Nothing Nothing (Change nothingStated (Created [createdAs "a_b" bread{aaExchanges = [flour, water]}]))])
            `shouldBe` [["\"bread\" (FR), a_b", "\"bread\" (FR): input from \"c_d\", 0.42 (typed by the user)"]]

    it "reports each change with who made it when known, and its reason or that it was given none" $ do
        let report = changesReport Provenance{pvDatabase = "my bakery", pvOriginal = Just (Original "bakery" (Just (Release "Bakery data" "2025" Nothing))), pvReallocated = Just (ByModel (modelDividingBy DryMass))} (Carried Nothing (Journal "my bakery" history))
        T.lines report
            `shouldStartWith` [ "# Changes to my bakery"
                              , ""
                              , "Modified from bakery, Bakery data 2025."
                              , ""
                              , "Modified data; not endorsed by the publisher of the original."
                              , ""
                              , "Multi-output processes are divided by the system model every block by dry mass 1.0.0, not as the original divides them."
                              , ""
                              , "## 2026-10-01: Added 1 process"
                              , ""
                              , "Reason: No reason given"
                              , ""
                              , "- \"bread\" (FR), a_b"
                              , ""
                              , "## 2026-10-02: Edited \"a_b\""
                              , ""
                              , "By: @ana"
                              , "Reason: Measured on site"
                              ]
