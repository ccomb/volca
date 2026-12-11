{-# LANGUAGE OverloadedStrings #-}

{- | Offline lint of the curated flow-name registry (@data/flows.csv@).

The registry asserts substance identities that the LCIA matcher applies
blindly, so these checks constrain what the file may SAY, at commit time –
a bad bridge fails CI here instead of silently corrupting scores:

* every equivalence class stays plausibly small (a large closure means an
  ambiguous bridge fused unrelated substances – the junk-hub failure mode);
* no class fuses distinct carbon-origin qualifiers (fossil, biogenic,
  land-use-change) – those are different flows with different CFs by design;
* CAS metadata, where provided, is well-formed (check digit) and consistent
  within a class (one class = one substance = one CAS).
-}
module RegistryLintSpec (spec) where

import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit, ord)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import SubstanceRegistry (normalizeCAS)
import SynonymDB (
    BridgeDirection (..),
    RegistryRow (..),
    SynEdge (..),
    SynonymDB (..),
    buildFromEdges,
    inputView,
    lookupSynonymGroup,
    normalizeName,
    outputView,
    parseRegistryCSV,
 )

{- | An accidental transitive fusion shows up as a class an order of magnitude
larger than curation produces (largest legitimate class today: 7 names).
-}
maxClassSize :: Int
maxClassSize = 12

spec :: Spec
spec = do
    describe "curated registry lint (data/flows.csv)" $ do
        parsed <- runIO (parseRegistryCSV <$> BL.readFile "data/flows.csv")
        case parsed of
            Left err -> it "parses" $ expectationFailure err
            Right rows -> do
                let db = buildFromEdges (map rrEdge rows)
                    classes = M.elems (synIdToNames db)
                    classOf = lookupSynonymGroup db

                it "keeps every equivalence class plausibly small" $
                    filter ((> maxClassSize) . length) classes `shouldBe` []

                it "never fuses distinct carbon-origin qualifiers into one class" $
                    filter ((> 1) . S.size . originQualifiers) classes `shouldBe` []

                -- A coal that states its calorific value ("Coal, 29.3 MJ per kg")
                -- is not the same flow as its family's average coal: a synonym
                -- cannot carry the scale between them. The energy rungs read
                -- the content from the name instead.
                it "keeps every coal stating its calorific value out of the coal families" $ do
                    let hard = classOf "Energy, from coal"
                        brown = classOf "Energy, from coal, brown"
                    hard `shouldNotBe` Nothing
                    brown `shouldNotBe` Nothing
                    classOf "Coal, hard" `shouldBe` hard
                    classOf "Coal, brown" `shouldBe` brown
                    classOf "Coal, 29.3 MJ per kg" `shouldBe` Nothing
                    classOf "Coal, brown, 8 MJ per kg" `shouldBe` Nothing

                -- EcoSpold 1 names the aggregate NMVOC flow with an origin
                -- suffix that the characterization methods no longer write, so
                -- without this bridge that flow reaches no factor at all.
                it "bridges the origin-suffixed NMVOC spelling to the unsuffixed one" $ do
                    let unsuffixed = classOf "NMVOC, non-methane volatile organic compounds"
                    unsuffixed `shouldNotBe` Nothing
                    classOf "NMVOC, non-methane volatile organic compounds, unspecified origin"
                        `shouldBe` unsuffixed

                -- Older SimaPro sources write these emissions without the
                -- charge, or under an older name of the molecule, and carry no
                -- CAS: without a bridge each reaches no factor at all.
                it "bridges older emission spellings to the ones the adapted EF 3.1 method writes" $
                    [ pair
                    | pair@(older, current) <- olderEmissionSpellings
                    , isNothing (classOf current) || classOf older /= classOf current
                    ]
                        `shouldBe` []

                -- EcoSpold 1 sources still write land use, ores and regional
                -- water under their ecoinvent 2 names, which EF 3.1 methods
                -- do not know: without a bridge each reaches no factor at all.
                it "bridges ecoinvent 2 resource names to the ones the adapted EF 3.1 method writes" $
                    [ pair
                    | pair@(older, current) <- ecoinvent2ResourceNames
                    , isNothing (classOf current) || classOf older /= classOf current
                    ]
                        `shouldBe` []

                -- The EF 3.1 method of the JRC writes land use without the
                -- "Occupation, " or "Transformation, " prefix and has no
                -- organic class: each name below otherwise reaches no factor.
                it "bridges the land use names EcoSpold 1 sources write to the ones the JRC EF 3.1 method writes" $
                    [ pair
                    | pair@(written, jrc) <- ecospold1LandUseNames
                    , isNothing (classOf jrc) || classOf written /= classOf jrc
                    ]
                        `shouldBe` []

                -- A transformation is bridged on both sides, or land leaving
                -- urban/industrial fallow scores nothing while land arriving
                -- there scores its full factor.
                it "bridges both sides of the transformation through urban/industrial fallow" $ do
                    classOf "to urban/industrial fallow" `shouldNotBe` Nothing
                    classOf "from urban/industrial fallow" `shouldNotBe` Nothing
                    classOf "Transformation, to urban/industrial fallow (non-use)" `shouldBe` classOf "to urban/industrial fallow"
                    classOf "Transformation, from urban/industrial fallow (non-use)" `shouldBe` classOf "from urban/industrial fallow"

                -- The adapted EF 3.1 method writes fresh water only without a
                -- region, and every region under the unspecified-origin name:
                -- the class is what lets a regional fresh-water flow find its
                -- region's factor. A named source stays its own substance.
                it "reads fresh water as water of unspecified natural origin" $ do
                    classOf "Water, fresh" `shouldNotBe` Nothing
                    classOf "Water, fresh" `shouldBe` classOf "Water, unspecified natural origin"
                    classOf "Water, fresh" `shouldNotBe` classOf "Water, river"

                -- A synonym written for two intensities of one land use names
                -- neither: bridged, it would give an extensive field the larger
                -- factor of an intensive one, or of the unspecified class.
                it "keeps extensive and intensive arable land apart" $ do
                    classOf "arable, non-irrigated, extensive" `shouldNotBe` Nothing
                    classOf "arable, non-irrigated, extensive" `shouldNotBe` classOf "arable, non-irrigated, intensive"
                    classOf "Produktion von Getreide, Hackfrüchten, Gemüse, etc." `shouldBe` Nothing

                -- Inventories write these pesticides under their common name,
                -- the methods under the chemical one, and the inventory carries
                -- no CAS number that would bridge them.
                it "bridges pesticide common names to the names the EF 3.1 methods write" $
                    [ pair
                    | pair@(common, written) <- pesticideCommonNames
                    , isNothing (classOf written) || classOf common /= classOf written
                    ]
                        `shouldBe` []

                -- Bare Antimony carries the amounts EcoSpold 2 records as
                -- Antimony ion, the method's form for antimony of unstated
                -- valence; without the bridge it reaches no toxicity factor.
                it "reads antimony written without its valence as the method's unspecified form" $ do
                    classOf "Antimony" `shouldNotBe` Nothing
                    classOf "Antimony, ion" `shouldBe` classOf "Antimony"

                -- 1,1,2- and 1,1,1-trifluoroethane are two molecules, which
                -- warm the climate by different amounts.
                it "keeps the two trifluoroethane isomers apart" $ do
                    classOf "Ethane, 1,1,1-trifluoro-, HFC-143a" `shouldNotBe` Nothing
                    classOf "Ethane, 1,1,2-trifluoro-, HFC-143"
                        `shouldNotBe` classOf "Ethane, 1,1,1-trifluoro-, HFC-143a"

                -- Stibnite is the ore antimony is mined from, a resource name:
                -- an emission of it is not the dissolved ion.
                it "keeps the antimony ore out of the antimony emission class" $ do
                    let emitted = lookupSynonymGroup (outputView db)
                    emitted "Antimony, ion" `shouldNotBe` Nothing
                    filter ((== emitted "Antimony, ion") . emitted) ["Stibnite", "antimony sulfide"]
                        `shouldBe` []

                -- The carbon a crop takes from the air counts zero under EF, as
                -- biogenic carbon dioxide. A name of it the registry did not
                -- know was bound by its CAS number to the land use change line
                -- (-1), and the CAS bridge then lent that factor to every
                -- carbon dioxide taken from the air.
                it "reads the carbon a crop takes from the air as biogenic" $ do
                    let taken = lookupSynonymGroup (inputView db)
                        biogenic = taken "Carbon dioxide, biogenic"
                    biogenic `shouldNotBe` Nothing
                    filter ((/= biogenic) . taken) ["Carbon dioxide, in air", "Carbon dioxide, non-fossil, resource correction"]
                        `shouldBe` []
                    taken "Carbon dioxide (land use change)" `shouldNotBe` biogenic

                -- The adapted EF 3.1 method counts peat oxidation in its fossil
                -- sub-category and land transformation in its land use one.
                -- One class for both made each sub-category also count the
                -- other's flows, so the two no longer added up to the total.
                it "keeps peat oxidation with fossil emissions, apart from land transformation" $
                    [ gas
                    | gas <- ["Carbon dioxide", "Methane"]
                    , classOf (gas <> ", peat oxidation") /= classOf (gas <> ", fossil")
                        || classOf (gas <> ", peat oxidation") == classOf (gas <> ", land transformation")
                    ]
                        `shouldBe` []

                -- Older SimaPro exports write trivalent chromium as bare
                -- Chromium. Bridged to Chromium, ion, the form EF 3.1
                -- characterizes as hexavalent, it scored cancer toxicity from
                -- inorganics 57 % above published reference results (#178).
                it "keeps chromium written without its valence trivalent" $ do
                    classOf "Chromium" `shouldNotBe` Nothing
                    classOf "Chromium (III)" `shouldBe` classOf "Chromium"
                    classOf "Chromium, ion" `shouldNotBe` classOf "Chromium"

                -- The adapted EF 3.1 gives Mecoprop-P an ecotoxicity line of its
                -- own and no human toxicity line. A flow's own name wins over a
                -- bridge, so this lends it the racemic mixture's human toxicity
                -- alone, as for S-metolachlor.
                it "reads the human toxicity of mecoprop-P from its racemic mixture" $ do
                    classOf "Mecoprop" `shouldNotBe` Nothing
                    classOf "Mecoprop-P" `shouldBe` classOf "Mecoprop"

                it "keeps hard and brown coal in separate classes" $
                    classOf "Energy, from coal" == classOf "Energy, from coal, brown"
                        `shouldBe` False

                it "has well-formed CAS numbers (format + check digit)" $
                    [c | r <- rows, Just c <- [rrCas r], not (casValid c)] `shouldBe` []

                it "gives every equivalence class at most one CAS" $
                    filter ((> 1) . S.size . classCas rows) classes `shouldBe` []

    -- The checks above assert the SHIPPED registry passes, so a helper that
    -- degenerates to always-empty would keep them green. These fixtures prove
    -- each helper still fires on data it must reject.
    describe "registry lint helpers (negative controls)" $ do
        it "detects two carbon-origin families fused in one class" $
            originQualifiers ["carbon dioxide fossil", "carbon dioxide biogenic"]
                `shouldBe` S.fromList ["fossil", "biogenic"]

        it "lets an unqualified name coexist with a single family" $
            originQualifiers ["carbon dioxide", "carbon dioxide land transformation"]
                `shouldBe` S.singleton "luluc"

        it "rejects a CAS with a wrong check digit" $
            casValid "75-69-5" `shouldBe` False

        it "rejects malformed CAS shapes" $
            filter casValid ["", "75694", "7-69-4", "75-6-4", "75-69-44", "7x-69-4", "12345678-69-4"]
                `shouldBe` []

        it "accepts a valid CAS" $
            casValid "75-69-4" `shouldBe` True

        it "counts a zero-padded and a canonical spelling of one CAS as one" $ do
            let row n cas = RegistryRow (SynEdge n "peer" BridgeBoth) (Just cas) Nothing
                rows = [row "alpha" "075-69-4", row "beta" "75-69-4"]
            classCas rows ["alpha", "beta"] `shouldBe` S.singleton "75-69-4"

{- | Emission names older SimaPro sources write, each paired with the name the
adapted EF 3.1 method gives the same substance.
-}
olderEmissionSpellings :: [(Text, Text)]
olderEmissionSpellings =
    [ ("Strontium", "Strontium (II)")
    , ("Barium", "Barium (II)")
    , ("Beryllium", "Beryllium (II)")
    , ("Cesium", "Cesium (I)")
    , ("Silver", "Silver (I)")
    , ("Thallium", "Thallium (I)")
    , ("Manganese", "Manganese (II)")
    , ("Molybdenum", "Molybdenum (VI)")
    , ("AOX, Adsorbable Organic Halogen as Cl", "AOX, Adsorbable Organic Halogen")
    , ("Ethene", "Ethylene")
    , ("Ethene, chloro-", "Chloroethylene")
    , ("Ethene, tetrachloro-", "Tetrachloroethylene")
    , ("Ethene, trichloro-", "Trichloroethylene")
    , ("Methyl pentane", "Methylpentane")
    , ("Prothioconazol", "Prothioconazole")
    , ("Diclofop", "2-[4-(2,4-Dichlorophenoxy)phenoxy]propanoic acid")
    ]

-- | Older name, the one the adapted EF 3.1 method characterizes.
ecoinvent2ResourceNames :: [(Text, Text)]
ecoinvent2ResourceNames =
    [ ("Transformation, from unknown", "Transformation, from unspecified")
    , ("Transformation, to unknown", "Transformation, to unspecified")
    , ("Transformation, from arable, organic", "Transformation, from annual crop, organic")
    , ("Transformation, to arable, non-irrigated, fallow", "Transformation, to annual crop, non-irrigated, fallow")
    , ("Transformation, from pasture and meadow", "Transformation, from grassland/pasture/meadow")
    , ("Aluminium, resource correction", "Aluminium")
    , ("Silver, 3.2ppm in sulfide, Ag 1.2ppm, Cu and Te, in crude ore", "Silver")
    , ("Water, unspecified, Europe", "Water, unspecified natural origin, RER")
    ]

{- | Land use name an EcoSpold 1 source writes, the JRC EF 3.1 name whose factor
the adapted EF 3.1 method gives it.
-}
ecospold1LandUseNames :: [(Text, Text)]
ecospold1LandUseNames =
    [ ("Occupation, urban", "urban")
    , ("Transformation, to traffic area", "to traffic area")
    , ("Transformation, from traffic area", "from traffic area")
    , ("Transformation, from agriculture, mosaic", "from agriculture, mosaic")
    , ("Transformation, to agriculture, mosaic", "to agriculture, mosaic")
    , ("Transformation, from forest, intensive, normal", "from forest, intensive")
    , ("Occupation, tropical rain forest", "forest, natural")
    , ("Occupation, annual crop, organic", "arable")
    , ("Transformation, from arable, organic", "from arable")
    , ("Transformation, to arable, organic", "to arable")
    , ("Transformation, from arable, non-irrigated, diverse-intensive", "from arable, non-irrigated, intensive")
    , ("Transformation, to permanent crop, fruit, extensive", "to permanent crops, non-irrigated, extensive")
    ]

-- | Common pesticide name, the name the EF 3.1 methods characterize.
pesticideCommonNames :: [(Text, Text)]
pesticideCommonNames =
    [ ("Fenpropimorph", "cis-4-[3-(p-tert-butylphenyl)-2-methylpropyl]-2,6-dimethylmorpholine")
    , ("Abamectin", "Avermectin B1")
    ]

{- | Carbon-origin families named inside a class. A name with no qualifier is
compatible with any single family (SimaPro's bare \"Carbon dioxide\" IS the
fossil flow), but two DIFFERENT families in one class means the registry
equates flows that characterization methods deliberately split.
Names arrive normalized (lowercased, punctuation stripped).
-}
originQualifiers :: [Text] -> S.Set Text
originQualifiers = S.fromList . concatMap families
  where
    families n =
        ["fossil" | "fossil" `T.isInfixOf` n, not ("non-fossil" `T.isInfixOf` n)]
            <> ["biogenic" | "biogenic" `T.isInfixOf` n || "non-fossil" `T.isInfixOf` n]
            <> ["luluc" | any (`T.isInfixOf` n) lulucPhrases]
    lulucPhrases =
        ["land transformation", "land use change", "soil or biomass stock"]

{- | CAS numbers declared for a class's member names, in canonical form
('normalizeCAS' strips ecoinvent-style zero-padding, so padded spellings of one
substance count as one CAS). A row's CAS applies to both endpoints of its
bridge (the bridge asserts one substance), keyed by normalized name to line up
with the class members.
-}
classCas :: [RegistryRow] -> [Text] -> S.Set Text
classCas rows cls = S.unions (mapMaybe (`M.lookup` byName) cls)
  where
    byName =
        M.fromListWith
            S.union
            [ (n, S.singleton (normalizeCAS cas))
            | r <- rows
            , Just cas <- [rrCas r]
            , n <- [normalizeName (seA (rrEdge r)), normalizeName (seB (rrEdge r))]
            ]

{- | CAS format @NNNNNNN-NN-N@ (2-7 digits, 2 digits, check digit): the check
digit is the mod-10 weighted sum of the other digits, weighted 1.. from the
right. Catches transcription typos at commit time.
-}
casValid :: Text -> Bool
casValid t = case traverse digits (T.splitOn "-" t) of
    Just [body, mid, [check]] ->
        between 2 7 (length body)
            && length mid == 2
            && sum (zipWith (*) [1 ..] (reverse (body <> mid))) `mod` 10 == check
    _ -> False
  where
    digits = traverse digitVal . T.unpack
    digitVal ch = if isDigit ch then Just (ord ch - ord '0') else Nothing
    between lo hi n = lo <= n && n <= hi
