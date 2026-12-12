module SubstanceRegistrySpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Data.UUID (nil)
import Test.Hspec
import TestHelpers (casNumber)

import SubstanceRegistry (
    CASNumber,
    Cas (..),
    CasDefect (..),
    ClassResult (..),
    ConversionFactor (..),
    FlowUUID (..),
    NormName (..),
    Relation (..),
    SourceId (..),
    SplitWeight (..),
    SubstanceEdge (..),
    SubstanceKey (..),
    casBindingsFromEdges,
    classesFromEdges,
    equivalenceClasses,
    parseSubstanceEdges,
    readCas,
 )

-- | Normalize the result to a set of sets, so assertions are order-independent.
classesOf :: (Ord a) => [(a, a)] -> S.Set (S.Set a)
classesOf = S.fromList . map S.fromList . equivalenceClasses

-- Helpers for the typed-edge tests (avoid OverloadedStrings so the String-keyed
-- equivalenceClasses tests keep their defaulting).
nm :: String -> String -> SubstanceKey
nm s n = ByName (SourceId (T.pack s)) (NormName (T.pack n))

cas :: String -> SubstanceKey
cas c = ByCAS (casNumber (T.pack c))

sameAs :: SubstanceKey -> SubstanceKey -> SubstanceEdge
sameAs a b = SubstanceEdge a b SameAs

-- A singleton name→CAS binding map, the shape 'casBindingsFromEdges' returns.
byName1 :: String -> String -> M.Map NormName CASNumber
byName1 n c = M.singleton (NormName (T.pack n)) (casNumber (T.pack c))

-- A trivial normalizer for the parser tests (the real one is SynonymDB.normalizeName).
testNorm :: T.Text -> NormName
testNorm = NormName . T.toLower . T.strip

-- Prefix the header row so each body line is a data row.
edgesCsv :: String -> BLC.ByteString
edgesCsv body =
    BLC.pack ("from_keytype,from_source,from_key,to_keytype,to_source,to_key,relation,scale\n" <> body)

-- readCas asserted on String, so these read without OverloadedStrings.
readAs :: String -> Cas
readAs = readCas . T.pack

valid :: String -> Cas
valid = CasValid . casNumber . T.pack

invalid :: String -> CasDefect -> Cas
invalid = CasInvalid . T.pack

spec :: Spec
spec = do
    describe "readCas" $ do
        it "takes a CAS registry number whose check digit confirms it" $
            readAs "7446-09-5" `shouldBe` valid "7446-09-5"

        it "reads the zero-padded, blank and typographic-dash spellings to the canonical one" $
            map readAs ["007446-09-5", " 7446 - 09 - 5 ", "7446\x2013\&09\x2013\&5"]
                `shouldBe` replicate 3 (valid "7446-09-5")

        it "says nothing for an empty or blank field" $
            map readAs ["", "   "] `shouldBe` [CasAbsent, CasAbsent]

        it "takes 0 for an error, not for a missing number" $
            readAs "0" `shouldBe` invalid "0" NotACasShape

        it "refuses a check digit that disagrees, saying which one the digits call for" $
            readAs "7446-09-6" `shouldBe` invalid "7446-09-6" (WrongCheckDigit (T.pack "7446-09-6") 5)

        it "refuses a number without hyphens, even one its check digit would confirm" $
            map readAs ["7446095", "2025884"]
                `shouldBe` [invalid "7446095" NotACasShape, invalid "2025884" NotACasShape]

        it "refuses a registry longer than seven digits, or segments of the wrong width" $
            map readAs ["12345678-90-1", "7446-9-5", "7446-09-55", "not-a-cas"]
                `shouldBe` [ invalid "12345678-90-1" NotACasShape
                           , invalid "7446-9-5" NotACasShape
                           , invalid "7446-09-55" NotACasShape
                           , invalid "not-a-cas" NotACasShape
                           ]

    describe "several statements of one CAS" $ do
        it "keep the number, whichever side the wrong text or the silence is on" $
            [readAs a <> readAs b | (a, b) <- [("0", "7446-09-5"), ("7446-09-5", "0"), ("", "7446-09-5"), ("7446-09-5", "")]]
                `shouldBe` replicate 4 (valid "7446-09-5")

        it "keep a wrong text rather than nothing, so it stays visible" $
            [readAs "0" <> readAs "", readAs "" <> readAs "0"] `shouldBe` replicate 2 (invalid "0" NotACasShape)

        it "keep the first of two numbers" $
            readAs "7446-09-5" <> readAs "124-38-9" `shouldBe` valid "7446-09-5"

    describe "a CAS on the wire" $ do
        it "is the number, the wrong text, or null" $
            map (Aeson.encode . readAs) ["007446-09-5", "0", ""] `shouldBe` map BLC.pack ["\"7446-09-5\"", "\"0\"", "null"]

        it "reads back what it wrote" $
            map (Aeson.decode . Aeson.encode . readAs) ["7446-09-5", "7446-09-6", "0", ""]
                `shouldBe` map (Just . readAs) ["7446-09-5", "7446-09-6", "0", ""]

    describe "equivalenceClasses" $ do
        it "takes the transitive closure of chained pairs (A=B, B=C ⟹ {A,B,C})" $
            classesOf [("a", "b"), ("b", "c")]
                `shouldBe` S.fromList [S.fromList ["a", "b", "c"]]

        it "keeps disjoint pairs in separate classes" $
            classesOf [("a", "b"), ("c", "d")]
                `shouldBe` S.fromList [S.fromList ["a", "b"], S.fromList ["c", "d"]]

        it "collapses a cycle into a single class" $
            classesOf [("a", "b"), ("b", "c"), ("c", "a")]
                `shouldBe` S.fromList [S.fromList ["a", "b", "c"]]

        it "is unaffected by duplicate or reversed pairs" $
            classesOf [("a", "b"), ("b", "a"), ("a", "b")]
                `shouldBe` S.fromList [S.fromList ["a", "b"]]

        it "merges two chains that share a midpoint, leaving others apart" $
            classesOf [("a", "b"), ("c", "b"), ("d", "e")]
                `shouldBe` S.fromList [S.fromList ["a", "b", "c"], S.fromList ["d", "e"]]

        it "returns no classes for no pairs" $
            equivalenceClasses ([] :: [(Int, Int)]) `shouldBe` []

    describe "classesFromEdges" $ do
        it "fuses a name and a CAS joined by SameAs into one class" $ do
            let r = classesFromEdges [sameAs (nm "ei" "formaldehyde") (cas "50-00-0")]
            map S.fromList (crClasses r)
                `shouldBe` [S.fromList [nm "ei" "formaldehyde", cas "50-00-0"]]
            crConflicts r `shouldBe` []

        it "bridges two source-scoped names through a shared CAS anchor" $ do
            let r =
                    classesFromEdges
                        [ sameAs (nm "ei" "formaldehyde") (cas "50-00-0")
                        , sameAs (nm "sp" "methanal") (cas "50-00-0")
                        ]
            map S.fromList (crClasses r)
                `shouldBe` [S.fromList [nm "ei" "formaldehyde", nm "sp" "methanal", cas "50-00-0"]]

        it "does not fuse a Subsumes fan-out (SOx ⊃ SO2, SO) into a class" $ do
            let sox = nm "ef" "sulfur oxides"
                so2 = nm "ef" "sulfur dioxide"
                so1 = nm "ef" "sulfur monoxide"
                r =
                    classesFromEdges
                        [ SubstanceEdge sox so2 (Subsumes (SplitWeight 0.9))
                        , SubstanceEdge sox so1 (Subsumes (SplitWeight 0.1))
                        ]
            crClasses r `shouldBe` []
            crConflicts r `shouldBe` []

        it "surfaces a DistinctFrom that the SameAs closure violates" $ do
            let a = nm "ei" "carbon"
                b = nm "ei" "toc total organic carbon"
                r = classesFromEdges [sameAs a b, SubstanceEdge a b DistinctFrom]
            crConflicts r `shouldBe` [(a, b)]

        it "reports no conflict for a DistinctFrom the closure respects" $ do
            let a = nm "ei" "sulfur dioxide"
                b = nm "ei" "sulfur monoxide"
                r = classesFromEdges [SubstanceEdge a b DistinctFrom]
            crClasses r `shouldBe` []
            crConflicts r `shouldBe` []

    describe "parseSubstanceEdges" $ do
        it "parses a name↔CAS SameAs edge, normalizing the name" $
            parseSubstanceEdges testNorm (edgesCsv "name,simapro,Formaldehyde,cas,,50-00-0,sameas,\n")
                `shouldBe` Right [SubstanceEdge (nm "simapro" "formaldehyde") (cas "50-00-0") SameAs]

        it "parses a ProxyFor edge with its conversion factor" $
            parseSubstanceEdges testNorm (edgesCsv "cas,,1336-36-3,name,jrc,PCB,proxyfor,0.5\n")
                `shouldBe` Right [SubstanceEdge (cas "1336-36-3") (nm "jrc" "pcb") (ProxyFor (ConversionFactor 0.5))]

        it "parses a Subsumes edge with its split weight" $
            parseSubstanceEdges testNorm (edgesCsv "name,ef,sulfur oxides,name,ef,sulfur dioxide,subsumes,0.9\n")
                `shouldBe` Right [SubstanceEdge (nm "ef" "sulfur oxides") (nm "ef" "sulfur dioxide") (Subsumes (SplitWeight 0.9))]

        it "resolves a UUID anchor (ignoring its source annotation)" $
            fmap (map seFrom) (parseSubstanceEdges testNorm (edgesCsv "uuid,ecoinvent-3.11,00000000-0000-0000-0000-000000000000,cas,,124-38-9,sameas,\n"))
                `shouldBe` Right [ByUUID (FlowUUID nil)]

        it "parses several rows" $
            fmap length (parseSubstanceEdges testNorm (edgesCsv "name,a,x,name,a,y,sameas,\nname,a,y,name,a,z,sameas,\n"))
                `shouldBe` Right 2

        it "rejects a name key with no source" $
            parseSubstanceEdges testNorm (edgesCsv "name,,x,cas,,124-38-9,sameas,\n") `shouldSatisfy` isLeft

        it "rejects a Subsumes edge with no weight" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,name,a,y,subsumes,\n") `shouldSatisfy` isLeft

        it "rejects a Subsumes weight outside (0,1]" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,name,a,y,subsumes,1.5\n") `shouldSatisfy` isLeft

        it "rejects a ProxyFor factor of zero" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,name,a,y,proxyfor,0\n") `shouldSatisfy` isLeft

        it "rejects a SameAs edge carrying a scale" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,name,a,y,sameas,0.5\n") `shouldSatisfy` isLeft

        it "rejects an unknown relation" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,name,a,y,equals,\n") `shouldSatisfy` isLeft

        it "rejects an unknown key type" $
            parseSubstanceEdges testNorm (edgesCsv "thing,a,x,name,a,y,sameas,\n") `shouldSatisfy` isLeft

        it "rejects a malformed UUID" $
            parseSubstanceEdges testNorm (edgesCsv "uuid,,not-a-uuid,cas,,124-38-9,sameas,\n") `shouldSatisfy` isLeft

        it "rejects a row with the wrong field count" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,cas,,124-38-9,sameas\n") `shouldSatisfy` isLeft

        it "canonicalizes the CAS through the injected normalizer (leading zeros)" $
            fmap (map seTo) (parseSubstanceEdges testNorm (edgesCsv "name,simapro,Lead,cas,,007439-92-1,sameas,\n"))
                `shouldBe` Right [cas "7439-92-1"]
        it "refuses a CAS key that is not a CAS number, naming its line" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,cas,,7446-09-6,sameas,\n")
                `shouldSatisfy` either (T.isInfixOf (T.pack "7446-09-6")) (const False)
        it "refuses an empty CAS key" $
            parseSubstanceEdges testNorm (edgesCsv "name,a,x,cas,,,sameas,\n") `shouldSatisfy` isLeft

    describe "casBindingsFromEdges" $ do
        let bindings = fst . casBindingsFromEdges
            conflicts = snd . casBindingsFromEdges
        it "binds a name to a CAS from a SameAs edge, both orientations" $ do
            bindings [sameAs (nm "agb" "2,4-d") (cas "94-75-7")]
                `shouldBe` byName1 "2,4-d" "94-75-7"
            bindings [sameAs (cas "94-75-7") (nm "agb" "2,4-d")]
                `shouldBe` byName1 "2,4-d" "94-75-7"

        it "ignores ProxyFor, Subsumes, DistinctFrom and name↔name edges" $
            bindings
                [ SubstanceEdge (cas "124-38-9") (nm "a" "x") (ProxyFor (ConversionFactor 2))
                , SubstanceEdge (nm "a" "x") (nm "a" "y") (Subsumes (SplitWeight 0.5))
                , SubstanceEdge (nm "a" "x") (cas "124-38-9") DistinctFrom
                , sameAs (nm "a" "x") (nm "a" "y")
                ]
                `shouldBe` mempty

        it "reports a name bound to two distinct CAS (first kept)" $ do
            let es = [sameAs (nm "a" "x") (cas "124-38-9"), sameAs (nm "a" "x") (cas "74-82-8")]
            bindings es `shouldBe` byName1 "x" "124-38-9"
            map fst (conflicts es) `shouldBe` [NormName (T.pack "x")]
