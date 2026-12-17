{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module ActivityEntrySpec (spec) where

import Data.Either (fromLeft, isLeft)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Database.ActivityEntry
import TestHelpers (mkActivity)
import Types

-- | What an activity says after these entries, stated as a list, a name and a value.
saying :: [(EntryKind, Text, Maybe Text)] -> Activity
saying = foldl (\act (kind, name, value) -> either (error . T.unpack) (`applyEntry` act) (readEntry (EntryText kind name value))) documented

documented :: Activity
documented =
    (mkActivity "milk" [])
        { activityDocumentation = [DocSection "Technology" "Old.", DocSection "Sampling" "Kept.", DocSection "Technology" "Older."]
        , activityClassification = M.fromList [("ISIC", "1050"), ("CPC", "2211")]
        }

spec :: Spec
spec = describe "Database.ActivityEntry" $ do
    it "replaces every section of a label, at the place of the first" $
        activityDocumentation (saying [(Documentation, " Technology ", Just "New.")])
            `shouldBe` [DocSection "Technology" "New.", DocSection "Sampling" "Kept."]

    it "adds a section of a new label after the others" $
        map docLabel (activityDocumentation (saying [(Documentation, "Published in", Just "Smith 2024")]))
            `shouldBe` ["Technology", "Sampling", "Technology", "Published in"]

    it "erases one value and leaves the others" $ do
        activityDocumentation (saying [(Documentation, "Technology", Nothing)]) `shouldBe` [DocSection "Sampling" "Kept."]
        activityClassification (saying [(Classification, "ISIC", Nothing)]) `shouldBe` M.fromList [("CPC", "2211")]

    it "sets a date or a year and leaves the others" $ do
        let act = saying [(Dates, "created", Just "2025-11-02"), (Editions, "referenceYear", Just "2025"), (Editions, "version", Just "2.1")]
        activityDates act `shouldBe` noDates{datesCreated = Just (read "2025-11-02")}
        activityEdition act `shouldBe` Edition (mkYear 2025) Nothing (mkDatasetVersion 2 1 0)

    it "reads back every entry it writes" $ do
        let written =
                [ EntryText Documentation "Technology" (Just "New.")
                , EntryText Documentation "Technology" Nothing
                , EntryText Classification "ISIC" (Just "1051")
                , EntryText Dates "created" (Just "2025-11-02")
                , EntryText Dates "lastRevised" Nothing
                , EntryText Dates "stated" (Just "2025-11-02")
                , EntryText Editions "referenceYear" (Just "2025")
                , EntryText Editions "validUntil" Nothing
                , EntryText Editions "version" (Just "02.01.000")
                ]
        traverse (fmap entryText . readEntry) written `shouldBe` Right written

    it "lists all a process states, which states it again" $ do
        let act =
                documented
                    { activityDocumentation = [DocSection systemModelLabel "Cut-off", DocSection "Technology" "Old."]
                    , activityDates = noDates{datesStated = Just (read "2025-11-02")}
                    , activityEdition = Edition (mkYear 2025) Nothing (mkDatasetVersion 2 1 0)
                    }
        fmap (statedEntries . (`applyEntries` mkActivity "milk" [])) (traverse (readStatedEntry . entryText) (statedEntries act)) `shouldBe` Right (statedEntries act)
        map docLabel (activityDocumentation (withoutEntries act)) `shouldBe` []

    it "names an entry by one key, and reads it back" $ do
        fmap entryKey (readEntryKey "Documentation :  Time period") `shouldBe` Just "documentation: Time period"
        fmap etName (readEntryKey "documentation: Yields: wet") `shouldBe` Just "Yields: wet"
        map (fmap etName . readEntryKey) ["comment", "database: x", "date"] `shouldBe` [Nothing, Nothing, Nothing]

    it "refuses what names nothing, says nothing or does not read" $
        map
            (isLeft . readEntry)
            [ EntryText Documentation " " (Just "x")
            , EntryText Documentation "Technology" (Just " ")
            , EntryText Classification "" (Just "x")
            , EntryText Dates "modified" (Just "2025-11-02")
            , EntryText Dates "created" (Just "02/11/2025")
            , EntryText Editions "referenceYear" (Just "20255")
            , EntryText Editions "version" (Just "two")
            ]
            `shouldSatisfy` and

    it "refuses the system model, which a database's settings state" $
        fromLeft "" (readEntry (EntryText Documentation "System model" (Just "Cut-off")))
            `shouldSatisfy` T.isInfixOf "settings"

    it "warns of a value to erase that is not there" $ do
        let warning name = either (const Nothing) (`absentEntry` documented) (readEntry (EntryText Documentation name Nothing))
        warning "Technology" `shouldBe` Nothing
        warning "Tecnology" `shouldSatisfy` maybe False (T.isInfixOf "Tecnology")

    it "states one entry per date that changed" $
        map entryText (dateEntries noDates{datesCreated = Just (read "2024-01-01")} noDates{datesCreated = Just (read "2024-01-01"), datesStated = Just (read "2025-01-01")})
            `shouldBe` [EntryText Dates "stated" (Just "2025-01-01")]

    describe "the quality rating" $ do
        let rating name value = readEntry (EntryText QualityRatings name value)
        it "reads a rating on the grid, and writes a whole one with its decimal" $ do
            fmap entryText (rating "inventoryValues.precision" (Just "2.5")) `shouldBe` Right (EntryText QualityRatings "inventoryValues.precision" (Just "2.5"))
            map (fmap (etValue . entryText) . rating "includedDatasets.precision" . Just) ["2", "2.0", "5", "not applicable"]
                `shouldBe` map (Right . Just) ["2.0", "2.0", "5.0", "not applicable"]

        it "refuses a rating off the grid, naming the criterion" $
            map (fromLeft "" . rating "inventoryValues.representativeness" . Just) ["4.5", "2.3", "0", "6", "2,5", "1.50"]
                `shouldSatisfy` all (T.isInfixOf "inventoryValues.representativeness")

        it "refuses inventory values not applicable, and reads the other criteria so" $ do
            fromLeft "" (rating "inventoryValues.precision" (Just "not applicable")) `shouldSatisfy` T.isInfixOf "always rated"
            map (\name -> isLeft (rating name (Just "not applicable"))) ["includedDatasets.precision", "includedDatasets.representativeness", "dataConnections.representativeness"]
                `shouldBe` [False, False, False]
            rating "dataConnections.precision" (Just "2.0") `shouldSatisfy` isLeft

        it "sets and erases each criterion alone, and says what a rating lacks to be whole" $ do
            let act = saying [(QualityRatings, "inventoryValues.precision", Just "2.0"), (QualityRatings, "inventoryValues.representativeness", Just "3"), (QualityRatings, "dataConnections.representativeness", Just "not applicable")]
                erased = either (error . T.unpack) (`applyEntry` act) (rating "inventoryValues.precision" Nothing)
            qrInventoryRepresentativeness (activityQuality act) `shouldBe` gradeFromHalves 6
            qrInventoryPrecision (activityQuality erased) `shouldBe` Nothing
            qrInventoryRepresentativeness (activityQuality erased) `shouldBe` gradeFromHalves 6
            completeRating (activityQuality act) `shouldBe` Left ["includedDatasets.precision is not rated", "includedDatasets.representativeness is not rated"]

        it "takes included datasets and data connections as applicable together or not at all" $ do
            let whole linked = saying ([(QualityRatings, "inventoryValues.precision", Just "1.0"), (QualityRatings, "inventoryValues.representativeness", Just "1.5")] <> [(QualityRatings, name, Just value) | (name, value) <- linked])
                names = ["includedDatasets.precision", "includedDatasets.representativeness", "dataConnections.representativeness"]
            fmap crLinked (completeRating (activityQuality (whole (map (,"not applicable") names)))) `shouldBe` Right Nothing
            fmap (fmap lrConnections . crLinked) (completeRating (activityQuality (whole (zip names ["3.0", "4.0", "2.0"])))) `shouldBe` Right (gradeFromHalves 4)
            fromLeft [] (completeRating (activityQuality (whole (zip names ["not applicable", "4.0", "2.0"])))) `shouldSatisfy` any (T.isInfixOf "together")

        it "warns of a criterion to erase that is not rated, and states it among the process's entries" $ do
            let act = saying [(QualityRatings, "includedDatasets.precision", Just "not applicable")]
                warning name = either (const Nothing) (`absentEntry` act) (rating name Nothing)
            warning "includedDatasets.precision" `shouldBe` Nothing
            warning "inventoryValues.precision" `shouldSatisfy` maybe False (T.isInfixOf "inventoryValues.precision")
            map entryText (statedEntries act) `shouldSatisfy` elem (EntryText QualityRatings "includedDatasets.precision" (Just "not applicable"))
            activityQuality (withoutEntries act) `shouldBe` noQualityRating

        it "keeps its kind under its key, whatever the case a spreadsheet gives it" $
            fmap etKind (readEntryKey "qualityrating: inventoryValues.precision") `shouldBe` Just QualityRatings
