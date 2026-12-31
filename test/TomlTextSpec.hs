{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A TOML text made to say something else, what is not asked about left as its author wrote it.
module TomlTextSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.List ((\\))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Test.Hspec

import Data.TomlText

layout :: Layout
layout = Layout{loNamed = ["variant", "line", "check"], loOrder = ["name", "variant", "line", "supplier", "amount", "unit", "reason"]}

-- | A recipe as a person writes it: aligned, commented, with what a hasty reader would take for a header or a comment.
farm :: Text
farm =
    T.unlines
        [ "# Seed cotton, two chains"
        , "name     = \"Seed cotton # 1\"   # the title"
        , "variants = \"chain\""
        , "description = ["
        , "  \"Grown in {place}\","
        , "  \"[[inputs]] is not a header here\", # nor here"
        , "]"
        , "product  = { name = \"seed cotton\", amount = 1, unit = \"kg\" }"
        , ""
        , "[computed]"
        , "# what a hectare gives"
        , "yield = \"mass / area\""
        , "loss  = 0.10"
        , ""
        , "# ---- What is bought ----"
        , ""
        , "# measured in 2024"
        , "[[inputs]]"
        , "line     = \"compost\""
        , "supplier = \"common.compost\""
        , "amount   = 1.0   # per kg"
        , "unit     = \"kg\""
        , ""
        , "[[inputs]]"
        , "line     = \"urea\""
        , "supplier = \"common.urea\""
        , "amount   = \"urea / yield\""
        , "unit     = \"kg\""
        , ""
        , "# the mill of the south"
        , "[[exceptions]]"
        , "variant = \"TR\""
        , "line    = \"urea\""
        , "reason  = \"\"\""
        , "[[exceptions]]"
        , "# told by the mill\"\"\""
        , "[exceptions.replace]"
        , "amount = 3"
        ]

-- | The same, each block without a table of its own: every value can then be changed where it stands.
flat :: Text
flat = replaced "[exceptions.replace]\namount = 3\n" "replace = { amount = 3 } # not 2\n" farm

asSaid :: Text -> IO (KM.KeyMap Value)
asSaid = either (fail . T.unpack) pure . saidByToml

-- | What the text says once this is made of what it said, and the text.
saying :: (KM.KeyMap Value -> KM.KeyMap Value) -> Text -> IO Text
saying change text = do
    said <- asSaid text
    result <- either (fail . T.unpack) pure (tomlSaying layout (change said) text)
    asSaid result >>= (`shouldBe` change said)
    pure result

entries :: ([Value] -> [Value]) -> Value -> Value
entries change (Array items) = toJSON (change (V.toList items))
entries _ other = other

inBlock :: Int -> (KM.KeyMap Value -> KM.KeyMap Value) -> Value -> Value
inBlock place change = entries (zipWith one [0 ..])
  where
    one :: Int -> Value -> Value
    one n (Object fields) | n == place = Object (change fields)
    one _ other = other

on :: KM.Key -> (Value -> Value) -> KM.KeyMap Value -> KM.KeyMap Value
on key change = KM.mapWithKey (\held value -> if held == key then change value else value)

-- | The value with one of those it holds made another, for each of them.
oneChanged :: Value -> [Value]
oneChanged = \case
    Object fields -> [Object (KM.insert key other fields) | (key, value) <- KM.toList fields, other <- oneChanged value]
    Array items -> [Array (items V.// [(place, other)]) | (place, value) <- zip [0 ..] (V.toList items), other <- oneChanged value]
    String text -> [String (text <> " \"more\" # [x]")]
    Number n -> [Number (n + 1.5)]
    Bool b -> [Bool (not b)]
    Null -> []

-- | The value with one of those it holds taken out, for each of them.
oneLess :: Value -> [Value]
oneLess = \case
    Object fields -> concat [Object (KM.delete key fields) : [Object (KM.insert key other fields) | other <- oneLess value] | (key, value) <- KM.toList fields]
    Array items -> concat [Array (V.ifilter (\at _ -> at /= place) items) : [Array (items V.// [(place, other)]) | other <- oneLess value] | (place, value) <- zip [0 ..] (V.toList items)]
    _other -> []

replaced :: Text -> Text -> Text -> Text
replaced old new text
    | T.count old text == 1 = T.replace old new text
    | otherwise = error ("not there once: " <> show old)

spec :: Spec
spec = do
    describe "saidByToml" $ do
        it "gives strings, numbers, lists and tables under their names" $ do
            said <- asSaid farm
            KM.lookup "product" said `shouldBe` Just (object ["name" .= ("seed cotton" :: Text), "amount" .= (1 :: Int), "unit" .= ("kg" :: Text)])
            KM.lookup "computed" said `shouldBe` Just (object ["yield" .= ("mass / area" :: Text), "loss" .= (0.1 :: Double)])
        it "refuses what a JSON text cannot say" $
            forM_ ["day = 2024-01-01", "top = inf", "list = [nan]"] $ \text ->
                saidByToml text `shouldSatisfy` either (const True) (const False)

    describe "tomlSaying" $ do
        it "leaves a text that says it already as it is, whatever its form" $
            forM_ [farm, T.replace "\n" "\r\n" farm, T.dropEnd 1 farm, "\xFEFF" <> farm, "", "# nothing\n", "a.b = 1\na.c = 2\n[d]\n[d.e]\nf = 1\n"] $ \text ->
                saying id text `shouldReturnText` text
        it "takes 1 and 1.0 for the same number" $ do
            said <- asSaid farm
            tomlSaying layout (on "inputs" (inBlock 0 (KM.insert "amount" (Number 1))) said) farm `shouldBe` Right farm
        it "changes one value, and keeps the comment that follows it" $ do
            saying (on "inputs" (inBlock 0 (KM.insert "amount" (Number 2.5)))) farm `shouldReturnText` replaced "amount   = 1.0   # per kg" "amount   = 2.5   # per kg" farm
            saying (KM.insert "name" (String "Cotton \"B\"")) farm `shouldReturnText` replaced "\"Seed cotton # 1\"   # the title" "\"Cotton \\\"B\\\"\"   # the title" farm
        it "changes a value written over several lines" $
            saying (KM.insert "description" (toJSON ["Grown" :: Text])) farm
                `shouldReturnText` replaced "[\n  \"Grown in {place}\",\n  \"[[inputs]] is not a header here\", # nor here\n]" "[\"Grown\"]" farm
        it "changes a computed value, adds one, and takes one out" $ do
            saying (on "computed" (const (object ["yield" .= ("mass" :: Text), "loss" .= (0.1 :: Double), "area" .= (3 :: Int)]))) farm
                `shouldReturnText` replaced "yield = \"mass / area\"\nloss  = 0.10\n" "yield = \"mass\"\nloss  = 0.10\narea = 3\n" farm
            saying (on "computed" (const (object ["yield" .= ("mass / area" :: Text)]))) farm `shouldReturnText` replaced "loss  = 0.10\n" "" farm
        it "takes a block out with the comment above it, and no other" $
            saying (on "inputs" (entries (drop 1))) farm
                `shouldReturnText` replaced "# measured in 2024\n[[inputs]]\nline     = \"compost\"\nsupplier = \"common.compost\"\namount   = 1.0   # per kg\nunit     = \"kg\"\n\n" "" farm
        it "takes an entry out with the comment above it, and no other" $ do
            saying (on "computed" (const (object ["loss" .= (0.1 :: Double)]))) farm `shouldReturnText` replaced "# what a hectare gives\nyield = \"mass / area\"\n" "" farm
            saying (KM.delete "b") "# the file\n\n# of a\na = 1\n# of b\nb = 2\n# the end\n" `shouldReturnText` "# the file\n\n# of a\na = 1\n# the end\n"
        it "ends the line of an entry it adds last" $ do
            saying (KM.insert "b" (Number 2)) "a = 1\n" `shouldReturnText` "a = 1\nb = 2\n"
            saying (KM.insert "a" (Number 1)) "" `shouldReturnText` "a = 1\n"
            saying (on "inputs" (inBlock 0 (KM.insert "unit" (String "kg")))) "[[inputs]]\r\namount = 1\r\n" `shouldReturnText` "[[inputs]]\r\namount = 1\r\nunit = \"kg\"\r\n"
        it "puts a new block after the last of its kind" $
            saying (on "inputs" (entries (<> [object ["unit" .= ("kWh" :: Text), "amount" .= (0.00045 :: Double), "line" .= ("power" :: Text)]]))) farm
                `shouldReturnText` replaced "amount   = \"urea / yield\"\nunit     = \"kg\"\n" "amount   = \"urea / yield\"\nunit     = \"kg\"\n\n[[inputs]]\nline = \"power\"\namount = 0.00045\nunit = \"kWh\"\n" farm
        it "moves the blocks as they are asked, each with its comment" $ do
            moved <- saying (on "inputs" (entries reverse)) farm
            fst (T.breakOn "# measured in 2024" moved) `shouldSatisfy` T.isInfixOf "line     = \"urea\""
            T.count "# measured in 2024\n[[inputs]]\nline     = \"compost\"" moved `shouldBe` 1
        it "keeps the comments of a block that changes its name" $ do
            renamed <- saying (on "inputs" (inBlock 0 (KM.insert "line" (String "manure")))) farm
            renamed `shouldBe` replaced "line     = \"compost\"" "line     = \"manure\"" farm
        it "writes a block of several tables again when one of them changes" $ do
            rewritten <- saying (on "exceptions" (inBlock 0 (KM.insert "replace" (object ["amount" .= (4 :: Int)])))) farm
            rewritten `shouldSatisfy` T.isPrefixOf (fst (T.breakOn "[[exceptions]]\nvariant" farm))
        it "takes out the last block of a kind, and gives a kind its first" $ do
            saying (KM.delete "exceptions") farm >>= (`shouldNotSatisfy` T.isInfixOf "mill of the south")
            added <- saying (KM.insert "checks" (toJSON [object ["check" .= ("mass" :: Text), "within" .= (0.01 :: Double)]])) farm
            added `shouldBe` farm <> "\n[[checks]]\ncheck = \"mass\"\nwithin = 0.01\n"
        it "writes a new key of the file before its first table" $
            saying (KM.insert "place" (String "{place}")) farm `shouldReturnText` replaced "unit = \"kg\" }\n" "unit = \"kg\" }\nplace = \"{place}\"\n" farm
        it "changes tables written on one line, with dots, or without their own header" $
            forM_
                [ "inputs = [{ line = \"a\", amount = 1 }, { line = \"b\", amount = 2 }] # both\n"
                , "[[inputs]]\nline = \"a\"\namount = 1\n[[inputs]]\nline = \"b\"\namount = 2"
                ]
                (saying (on "inputs" (inBlock 1 (KM.insert "amount" (Number 5)))))
        it "changes a table written with dots" $
            forM_ ["product.name = \"a\"\nproduct.amount = 1\nother = 2\n", "[product.name]\nx = 1\n", "\"product\" = { name = \"a\" }\n"] $
                saying (KM.insert "product" (object ["name" .= ("b" :: Text)]))
        it "keeps the line ends of the text" $ do
            text <- saying (on "inputs" (entries (<> [object ["line" .= ("power" :: Text)]]))) (T.replace "\n" "\r\n" farm)
            T.replace "\r\n" "" text `shouldNotSatisfy` T.isInfixOf "\n"
        it "writes any string and any number so that it reads back" $
            forM_ ["", "a\nb", "tab\t\"q\" \\ ' \x7F \x01 é \x1F600", "'''", "\"\"\"", "# [x]"] $ \text ->
                forM_ [0, -3, 1e-12, 123456.789, 6.02e23, 1e300] $ \number ->
                    saying (KM.insert "odd key = #" (toJSON [object ["s" .= (text :: Text), "n" .= (number :: Double)]])) farm
        it "writes a whole text from nothing, the same" $ do
            said <- asSaid farm
            text <- either (fail . T.unpack) pure (tomlSaying layout said "")
            asSaid text >>= (`shouldBe` said)
            text `shouldSatisfy` T.isPrefixOf "name = "
        it "changes each value in turn and nothing else, whatever is written around it" $ do
            said <- asSaid flat
            forM_ (oneChanged (Object said)) $ \case
                Object fields -> do
                    text <- saying (const fields) flat
                    length (T.lines flat \\ T.lines text) `shouldSatisfy` (<= 5)
                _other -> pure ()
        it "takes each entry and each block out in turn" $ do
            said <- asSaid flat
            forM_ (oneLess (Object said)) $ \case
                Object fields -> do
                    text <- saying (const fields) flat
                    (T.lines text \\ T.lines flat) `shouldSatisfy` ((<= 1) . length)
                _other -> pure ()
        it "refuses what TOML cannot say" $
            tomlSaying layout (KM.singleton "x" Null) farm `shouldSatisfy` either (const True) (const False)
  where
    shouldReturnText :: IO Text -> Text -> Expectation
    shouldReturnText got wanted = got >>= (`shouldBe` wanted)
