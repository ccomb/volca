{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module ExchangeSpreadSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Either (isLeft)
import qualified Data.Map as M
import qualified Data.Text as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import EcoSpold.Common (ParsedDataset (..))
import qualified EcoSpold.Parser1 as ES1
import EcoSpold.Parser2 (streamParseActivityAndFlowsFromFile)
import SimaPro.Parser (rowSpread)
import Types

spec :: Spec
spec = do
    describe "a spread is built only from numbers that spread the amount" $ do
        it "refuses a geometric standard deviation of 1 or less" $ do
            lognormalSpread 1 `shouldSatisfy` isLeft
            lognormalSpread 0.5 `shouldSatisfy` isLeft
        it "refuses a likeliest value outside the bounds" $
            triangularSpread 0.8 1.5 1.2 `shouldSatisfy` isLeft
        it "puts the bounds in order, whichever way they come" $
            fmap (uncertaintyAt 1) (uniformSpread 1.2 0.8) `shouldBe` Right (Uniform 0.8 1.2)

    describe "a distribution stated in numbers becomes factors of the amount" $ do
        it "keeps a lognormal's deviation and centres it on the amount" $
            fmap (uncertaintyAt 2) (spreadAround 2 (Lognormal 2 1.5)) `shouldBe` Right (Lognormal 2 1.5)
        it "refuses a lognormal centred elsewhere than the amount" $
            spreadAround 2 (Lognormal 3 1.5) `shouldSatisfy` isLeft
        it "accepts a lognormal whose mean is the amount without its sign" $
            spreadAround (-2) (Lognormal 2 1.5) `shouldSatisfy` either (const False) (const True)
        it "follows the amount: the same factors spread a doubled amount twice as wide" $
            fmap (uncertaintyAt 4) (spreadAround 2 (Triangular 1 2 3)) `shouldBe` Right (Triangular 2 4 6)
        it "keeps the bounds in order around a negative amount" $
            fmap (uncertaintyAt (-2)) (spreadAround (-2) (Uniform (-3) (-1))) `shouldBe` Right (Uniform (-3) (-1))
        it "keeps a lognormal on an amount of zero, which it multiplies" $
            spreadAround 0 (Lognormal 0 1.5) `shouldSatisfy` either (const False) (const True)
        it "refuses bounds stated around an amount of zero" $
            spreadAround 0 (Uniform (-1) 1) `shouldSatisfy` isLeft

    describe "a source's distribution stated for another amount than the line's" $ do
        let around amount stated = fmap (fmap (uncertaintyAt amount)) (statedAround amount stated)
        it "moves a lognormal onto the amount, keeping its geometric deviation" $
            -- A part of 6.17e-6 of a line of 2.92e-3 split among suppliers, which keeps the line's distribution.
            around 6.17e-6 (Lognormal 2.92e-3 1.28) `shouldBe` Right (Just (Lognormal 6.17e-6 1.28))
        it "moves a normal onto the amount, keeping the ratio of its deviation to its mean" $
            around (-1) (Normal 4 0.4) `shouldBe` Right (Just (Normal (-1) 0.1))
        it "keeps a normal stated for another amount on an amount of zero, which it spreads by its ratio" $
            fmap (fmap (uncertaintyAt 2)) (statedAround 0 (Normal 5 1)) `shouldSatisfy` closeTo (Normal 2 0.4)
        it "moves a triangle onto the amount through its mean, the bounds out of the amount or not" $ do
            around 2 (Triangular 25 30 35) `shouldSatisfy` closeTo (Triangular (5 / 3) 2 (7 / 3))
            -- A part of a split line that still lies within the whole line's bounds.
            around 1.9e-3 (Triangular 1.46e-3 2.92e-3 4.38e-3) `shouldSatisfy` closeTo (Triangular 0.95e-3 1.9e-3 2.85e-3)
        it "keeps a triangle stated for the amount, as its likeliest value or as its mean" $ do
            around 1 (Triangular 0.6 1 1.5) `shouldBe` Right (Just (Triangular 0.6 1 1.5))
            around 1 (Triangular 0.6 0.9 1.5) `shouldSatisfy` closeTo (Triangular 0.6 0.9 1.5)
        it "moves uniform bounds that leave the amount out through their middle, and keeps those that hold it" $ do
            around 1 (Uniform 0.06 0.08) `shouldSatisfy` closeTo (Uniform (6 / 7) (8 / 7))
            around 1 (Uniform 0.9 1.5) `shouldBe` Right (Just (Uniform 0.9 1.5))
        it "refuses a distribution centred on 0 stated for another amount" $
            around 1 (Normal 0 0.4) `shouldSatisfy` isLeft
        it "refuses, from an author, a distribution stated for another amount, bounds included" $ do
            spreadAround 5 (Uniform 6 8) `shouldSatisfy` isLeft
            spreadAround 1 (Triangular 0.8 0.9 1.5) `shouldSatisfy` isLeft

    describe "a spread as a writer writes it" $
        it "is none on an amount of 0, where every draw is 0" $ do
            let Right spread = normalSpread 0.1
            spreadAt 0 (Just spread) `shouldBe` Nothing
            spreadAt 2 (Just spread) `shouldBe` Just (Normal 2 0.2)

    describe "an exchange whose amount is scaled, as an allocation or a copy scales it" $
        it "keeps its spread, which then spreads the scaled amount" $ do
            let Right spread = triangularSpread 0.5 1 2
                Right parsed = ES1.parseWithXeno (es1Xml "")
                emission = [withSpread (Just spread) ex | Just ex <- [lookupEmission (exchanges (pdActivity parsed))]]
                scaled = map (scaleExchange 0.25) emission
            map exchangeSpread scaled `shouldBe` [Just spread]
            [uncertaintyAt (exchangeAmount ex) s | ex <- scaled, Just s <- [exchangeSpread ex]] `shouldBe` [Triangular 0.5 1 2]

    describe "EcoSpold 1" $ do
        it "reads a lognormal whose standardDeviation95 is the squared deviation" $
            es1Spread "uncertaintyType=\"1\" standardDeviation95=\"2.25\"" `shouldBe` Right (Just (Lognormal 4 1.5))
        it "reads a normal whose standardDeviation95 is twice the deviation" $
            es1Spread "uncertaintyType=\"2\" standardDeviation95=\"0.8\"" `shouldBe` Right (Just (Normal 4 0.4))
        it "reads a triangular, its likeliest value the amount when unstated" $
            es1Spread "uncertaintyType=\"3\" minValue=\"3\" maxValue=\"6\"" `shouldBe` Right (Just (Triangular 3 4 6))
        it "reads a uniform" $
            es1Spread "uncertaintyType=\"4\" minValue=\"3\" maxValue=\"5\"" `shouldBe` Right (Just (Uniform 3 5))
        it "reads a deviation stated with no type as a lognormal, the schema's default" $
            es1Spread "standardDeviation95=\"2.25\"" `shouldBe` Right (Just (Lognormal 4 1.5))
        it "says why a triangular whose amount lies outside its bounds does not read" $
            case ES1.parseWithXeno (es1Xml "uncertaintyType=\"3\" minValue=\"5\" maxValue=\"6\"") of
                Left err -> expectationFailure err
                Right parsed -> do
                    map exchangeSpread (exchanges (pdActivity parsed)) `shouldBe` [Nothing, Nothing]
                    pdWarnings parsed `shouldSatisfy` any ("fixed amount" `T.isInfixOf`)
        it "states none for type 0, or for a deviation an exporter left at 1" $ do
            es1Spread "uncertaintyType=\"0\"" `shouldBe` Right Nothing
            es1Spread "uncertaintyType=\"1\" standardDeviation95=\"1\"" `shouldBe` Right Nothing
        it "keeps the exchange at a fixed amount, and says why, when the distribution does not read" $
            case ES1.parseWithXeno (es1Xml "uncertaintyType=\"1\" standardDeviation95=\"wide\"") of
                Left err -> expectationFailure err
                Right parsed -> do
                    map exchangeSpread (exchanges (pdActivity parsed)) `shouldBe` [Nothing, Nothing]
                    pdWarnings parsed `shouldSatisfy` any (\w -> "standardDeviation95" `T.isInfixOf` w && "fixed amount" `T.isInfixOf` w)

    describe "EcoSpold 2" $ do
        it "reads a lognormal from its variance widened by the pedigree" $
            withEs2 "<lognormal meanValue=\"4\" mu=\"1.386\" variance=\"0.01\" varianceWithPedigreeUncertainty=\"0.04\"/>" $ \parsed ->
                emissionSpread parsed `shouldBe` Just (Lognormal 4 (exp 0.2))
        it "reads a triangular" $
            withEs2 "<triangular minValue=\"3\" mostLikelyValue=\"4\" maxValue=\"6\"/>" $ \parsed ->
                emissionSpread parsed `shouldBe` Just (Triangular 3 4 6)
        it "keeps a beta distribution's exchange at a fixed amount, and says so" $
            withEs2 "<beta minValue=\"3\" mostLikelyValue=\"4\" maxValue=\"6\"/>" $ \parsed -> do
                emissionSpread parsed `shouldBe` Nothing
                pdWarnings parsed `shouldSatisfy` any (\w -> "beta" `T.isInfixOf` w && "fixed amount" `T.isInfixOf` w)

    describe "SimaPro" $ do
        it "reads a lognormal whose cell is the squared deviation" $
            fmap (fmap (uncertaintyAt 4)) (rowSpread 4 ["Lognormal", "2.25", "0", "0"]) `shouldBe` Right (Just (Lognormal 4 1.5))
        it "reads a triangle around the row's amount" $
            fmap (fmap (uncertaintyAt 4)) (rowSpread 4 ["Triangle", "0", "3", "6"]) `shouldBe` Right (Just (Triangular 3 4 6))
        it "states none for Undefined" $
            rowSpread 4 ["Undefined", "0", "0", "0"] `shouldBe` Right Nothing
        it "says why a triangle whose amount lies outside its bounds does not read" $
            rowSpread 5 ["Triangle", "0", "6", "8"] `shouldSatisfy` isLeft
        it "says why a distribution of no known kind does not read" $
            rowSpread 4 ["Pareto", "1", "0", "0"] `shouldSatisfy` isLeft

-- | A distribution with the same shape and numbers equal to rounding.
closeTo :: Uncertainty -> Either T.Text (Maybe Uncertainty) -> Bool
closeTo expected = \case
    Right (Just got) -> shape got == shape expected && and (zipWith near (numbers got) (numbers expected))
    _ -> False
  where
    near a b = abs (a - b) <= 1e-12 * max 1 (abs b)
    shape = takeWhile (/= ' ') . show
    numbers = \case
        Lognormal m g -> [m, g]
        Normal m s -> [m, s]
        Triangular a m b -> [a, m, b]
        Uniform a b -> [a, b]

-- | The distribution of the emission of a one-line EcoSpold 1 dataset, of amount 4, in absolute numbers.
es1Spread :: BS.ByteString -> Either String (Maybe Uncertainty)
es1Spread attributes = do
    parsed <- ES1.parseWithXeno (es1Xml attributes)
    pure (uncertaintyAt 4 <$> (exchangeSpread =<< lookupEmission (exchanges (pdActivity parsed))))

lookupEmission :: [Exchange] -> Maybe Exchange
lookupEmission exs = case [ex | ex@BiosphereExchange{} <- exs] of
    ex : _ -> Just ex
    [] -> Nothing

es1Xml :: BS.ByteString -> BS.ByteString
es1Xml attributes =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"42\">"
        , "    <metaInformation><processInformation>"
        , "      <referenceFunction name=\"widget\" category=\"Goods\" subCategory=\"Parts\" unit=\"kg\"/>"
        , "      <geography location=\"CH\"/>"
        , "    </processInformation></metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"widget\" category=\"Goods\" subCategory=\"Parts\" unit=\"kg\" meanValue=\"1.0\"><outputGroup>0</outputGroup></exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\" category=\"air\" subCategory=\"low population density\" unit=\"kg\" meanValue=\"4\" " <> attributes <> "><outputGroup>4</outputGroup></exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

emissionSpread :: ParsedDataset -> Maybe Uncertainty
emissionSpread parsed = uncertaintyAt 4 <$> (exchangeSpread =<< lookupEmission (exchanges (pdActivity parsed)))

withEs2 :: BS.ByteString -> (ParsedDataset -> IO ()) -> IO ()
withEs2 distribution k = withSystemTempDirectory "es2-spread-spec" $ \dir -> do
    let path = dir </> "12345678-1234-5678-9abc-123456789001_12345678-1234-5678-9abc-123456789002.spold"
    BS.writeFile path (es2Xml distribution)
    result <- streamParseActivityAndFlowsFromFile M.empty path
    either (\err -> expectationFailure ("Parse failed: " ++ err)) k result

es2Xml :: BS.ByteString -> BS.ByteString
es2Xml distribution =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold02\">"
        , "  <activityDataset>"
        , "    <activityDescription>"
        , "      <activity id=\"aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa\" activityNameId=\"spread-test\" activityType=\"1\">"
        , "        <activityName xml:lang=\"en\">spread test activity</activityName>"
        , "      </activity>"
        , "      <geography geographyId=\"TEST\"><shortname xml:lang=\"en\">TEST</shortname></geography>"
        , "    </activityDescription>"
        , "    <flowData>"
        , "      <intermediateExchange id=\"ref\" unitId=\"unit-kg\" amount=\"1.0\" intermediateExchangeId=\"bbbbbbbb-bbbb-bbbb-bbbb-bbbbbbbbbbbb\">"
        , "        <name xml:lang=\"en\">spread test product</name>"
        , "        <unitName xml:lang=\"en\">kg</unitName>"
        , "        <outputGroup>0</outputGroup>"
        , "      </intermediateExchange>"
        , "      <elementaryExchange id=\"emission\" unitId=\"unit-kg\" amount=\"4\" elementaryExchangeId=\"cccccccc-cccc-cccc-cccc-cccccccccccc\">"
        , "        <name xml:lang=\"en\">Carbon dioxide, fossil</name>"
        , "        <unitName xml:lang=\"en\">kg</unitName>"
        , "        <uncertainty>" <> distribution <> "</uncertainty>"
        , "        <outputGroup>4</outputGroup>"
        , "      </elementaryExchange>"
        , "    </flowData>"
        , "  </activityDataset>"
        , "</ecoSpold>"
        ]
