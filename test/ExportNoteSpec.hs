{-# LANGUAGE OverloadedStrings #-}

module ExportNoteSpec (spec) where

import qualified Data.Aeson as A
import qualified Data.Text as T
import Database.ExportNote
import Test.Hspec

spec :: Spec
spec = do
    describe "noteLines" $ do
        it "writes the sentence, then each item indented by two spaces" $
            noteLines (itemized Refused "2 datasets are too long:" ["a", "b"]) `shouldBe` "2 datasets are too long:\n  a\n  b"
        it "writes a note naming nothing as its sentence alone" $
            noteLines (changed "the scenarios are not in the export") `shouldBe` "the scenarios are not in the export"

    describe "summary" $ do
        it "drops the items, keeps the count, and closes the sentence the items would have followed" $
            summary (itemized Changed "3 inputs link to no supplier:" ["a", "b", "c"]) `shouldBe` ExportNote Changed "3 inputs link to no supplier." [] 3
        it "leaves a note naming nothing as it is" $
            summary (changed "The scenarios are not in the export.") `shouldBe` changed "The scenarios are not in the export."

    describe "itemized" $
        it "keeps every item a note names" $
            fmap (\n -> (length (enItems n), enCount n)) [itemized Changed "s" (map (T.pack . show) [1 .. 25 :: Int])]
                `shouldBe` [(25, 25)]

    describe "the JSON a client reads" $
        it "names the level in lower case, beside the sentence, the items and the count" $
            A.encode (itemized Unlinked "1 of 3 keep their names" ["Lead"])
                `shouldBe` "{\"count\":1,\"items\":[\"Lead\"],\"level\":\"unlinked\",\"sentence\":\"1 of 3 keep their names\"}"

    describe "reading the report back" $ do
        it "reads the notes and how many were left out" $
            A.decode "{\"notes\":[{\"level\":\"refused\",\"sentence\":\"s\",\"items\":[\"a\"],\"count\":3}],\"omitted\":2}"
                `shouldBe` Just (ExportReport [ExportNote Refused "s" ["a"] 3] 2)
        it "reads a level it does not know as a change, so a newer engine's note still shows" $
            fmap (map enLevel . erNotes) (A.decode "{\"notes\":[{\"level\":\"rounded\",\"sentence\":\"s\",\"items\":[],\"count\":0}],\"omitted\":0}")
                `shouldBe` Just [Changed]
