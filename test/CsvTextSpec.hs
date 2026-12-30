{-# LANGUAGE OverloadedStrings #-}

-- | A CSV text read so that what is not changed is printed back as it was.
module CsvTextSpec (spec) where

import Control.Monad (void)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Arbitrary (..), Gen, chooseInt, elements, listOf, vectorOf)

import Data.CsvText

-- | A table as a person or a program may write it: any cell quoted, whether it needs it or not.
newtype PlainCsv = PlainCsv Text
    deriving (Show)

instance Arbitrary PlainCsv where
    arbitrary = do
        columns <- chooseInt (1, 4)
        header <- vectorOf columns (written . T.cons 'c' =<< content)
        rows <- listOf (vectorOf columns (written =<< content))
        lineEnd <- elements ["\n", "\r\n"]
        ending <- elements ["", lineEnd]
        pure (PlainCsv (T.intercalate lineEnd (map (T.intercalate ",") (header : rows)) <> ending))
      where
        content :: Gen Text
        content = T.pack <$> listOf (elements "ab ,\"\n\r")

        written :: Text -> Gen Text
        written value = do
            anyway <- arbitrary
            pure (if anyway || T.any (`elem` (",\"\n\r" :: String)) value then "\"" <> T.replace "\"" "\"\"" value <> "\"" else value)

spec :: Spec
spec = do
    describe "readCsv and showCsv" $ do
        prop "print back the very text read" $ \(PlainCsv t) -> (showCsv <$> readCsv t) == Right t

    describe "readCsv" $ do
        it "drops the mark a spreadsheet puts before the first column" $
            (csvHeader <$> readCsv "\xFEFF\&chain,yield\nA,1\n") `shouldBe` Right ["chain", "yield"]
        it "reads the line ends of Windows, and gives each row the line it is on" $
            (csvRows <$> readCsv "a,b\r\n1,2\r\n\"x\r\ny\",3\r\n4,5") `shouldBe` Right [AtLine 2 ["1", "2"], AtLine 3 ["x\r\ny", "3"], AtLine 5 ["4", "5"]]
        it "leaves out the rows that hold nothing" $
            (csvRows <$> readCsv "a,b\n1,2\n\n,\n , \n") `shouldBe` Right [AtLine 2 ["1", "2"]]
        it "reads a cell of spaces as an empty one" $
            (csvRows <$> readCsv "a,b\n1,  \n") `shouldBe` Right [AtLine 2 ["1", ""]]
        it "says what to write when semicolons part the cells" $
            void (readCsv "chain;yield\nA;1\n") `shouldBe` Left "the cells are parted by semicolons: part them with commas"
        it "refuses a row that is not as wide as the header, by its line" $ do
            void (readCsv "a,b\n1\n") `shouldBe` Left "line 2 has 1 cell where the header has 2"
            void (readCsv "a\nx\n1,2\n") `shouldBe` Left "line 3 has 2 cells where the header has 1"
        it "refuses a quote that is not closed, and one within a bare cell" $ do
            void (readCsv "a,b\n1,\"two\n") `shouldBe` Left "line 2: a quote is not closed"
            void (readCsv "a,b\n1,\"two\" pieces\n") `shouldBe` Left "line 2: a quoted cell is followed by other text"
        it "refuses a text without a header" $
            void (readCsv "\n") `shouldBe` Left "the file is empty"

    describe "setCells" $ do
        it "changes the cells named and leaves the others as they were written" $
            (showCsv . setCells (M.singleton (2, "id") "x") <$> readCsv "name,id,note\n\"mill, old\",,\"said \"\"so\"\"\"\n")
                `shouldBe` Right "name,id,note\n\"mill, old\",x,\"said \"\"so\"\"\"\n"
        it "quotes a value that needs it" $
            (showCsv . setCells (M.singleton (2, "a") "x, \"y\"") <$> readCsv "a,b\n1,2") `shouldBe` Right "a,b\n\"x, \"\"y\"\"\",2"

    describe "withColumn" $ do
        it "puts the column first when it is missing" $
            (showCsv . withColumn "row" (M.fromList [(2, "1"), (3, "2")]) <$> readCsv "a\nx\ny\n") `shouldBe` Right "row,a\n1,x\n2,y\n"
        it "leaves the rows that hold nothing" $
            (showCsv . withColumn "row" (M.fromList [(2, "1"), (4, "2")]) <$> readCsv "a\nx\n\ny\n") `shouldBe` Right "row,a\n1,x\n\n2,y\n"
        it "leaves a text that has it" $
            (showCsv . withColumn "row" (M.fromList [(2, "9")]) <$> readCsv "a,row\nx,1\n") `shouldBe` Right "a,row\nx,1\n"
