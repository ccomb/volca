{-# LANGUAGE OverloadedStrings #-}

{- | What a field's own lines say of a label it claims. The label is a small one
written here, so that the rule is tested and not the list the engine ships.
-}
module LabelSpec (spec) where

import qualified Data.ByteString.Lazy as BL
import Data.Either (fromLeft)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..), readCas)
import Test.Hspec

import Database.Label
import Database.Quality (QualityCheck (..), QualityOffender (..), QualityReport (..), qualityReport)
import Types

table :: [Text] -> BL.ByteString
table = BL.fromStrict . encodeUtf8 . T.unlines . ("kind,text,cas,note" :)

organicRows :: [Text]
organicRows =
    [ "concerned-flow,\"Occupation, annual crop\",,"
    , "claim,organic,,"
    , "claim,bio,,"
    , "not-a-claim,organic fertiliser,,says how it is fed"
    , "allowed-emission,Spinosad,168316-95-8,"
    , "allowed-emission,Kaolin,,"
    , "excluded-purchase,Nitrogen fertiliser,,"
    ]

organic :: Label
organic = either (error . T.unpack) id (parseLabel "organic" (table organicRows))

uuid :: Int -> UUID
uuid n = UUID.fromWords 0 0 0 (fromIntegral n)

kg :: UUID
kg = uuid 1

-- | One line of a field: what it makes, buys, occupies or leaves behind.
data Line
    = Makes Text
    | BuysOf Text
    | Occupies Text
    | Leaves Medium Text Cas Double

inSoil :: Text -> Line
inSoil name = Leaves Soil name CasAbsent 1

type Field = (Activity, TechFlowDB, BioFlowDB)

field :: Text -> [Line] -> Field
field name written = (activity, M.fromList techs, M.fromList bios)
  where
    numbered = zip (map uuid [10 ..]) written
    techs = [(fid, TechnosphereFlow fid n kg M.empty CasAbsent Nothing) | (fid, l) <- numbered, Just n <- [product_ l]]
    product_ l = case l of
        Makes n -> Just n
        BuysOf n -> Just n
        Occupies _ -> Nothing
        Leaves{} -> Nothing
    bios = [(fid, BiosphereFlow fid n kg M.empty cas Nothing (Just (Compartment medium Nothing))) | (fid, l) <- numbered, Just (medium, n, cas) <- [nature l]]
    nature l = case l of
        Makes _ -> Nothing
        BuysOf _ -> Nothing
        Occupies n -> Just (NaturalResource, n, CasAbsent)
        Leaves medium n cas _ -> Just (medium, n, cas)
    line (fid, l) = case l of
        Makes _ -> tech fid ReferenceProduct
        BuysOf _ -> tech fid Input
        Occupies _ -> bio fid Resource 1
        Leaves _ _ _ amount -> bio fid Emission amount
    tech fid role =
        TechnosphereExchange
            { techFlowId = fid
            , techAmount = 1
            , techUnitId = kg
            , techRole = role
            , techActivityLinkId = Nothing
            , techSupplierClaim = ClaimByProduct
            , techLocation = "FR"
            , techComment = Nothing
            , techPedigree = Nothing
            , techFormula = Nothing
            , techShare = Nothing
            , techClassification = M.empty
            , techProperties = noProperties
            , techSpread = Nothing
            }
    bio fid dir amount =
        BiosphereExchange
            { bioFlowId = fid
            , bioAmount = amount
            , bioUnitId = kg
            , bioDirection = dir
            , bioLocation = "FR"
            , bioComment = Nothing
            , bioPedigree = Nothing
            , bioFormula = Nothing
            , bioSpread = Nothing
            }
    activity =
        Activity
            { activityName = name
            , activityDescription = []
            , activityDocumentation = []
            , activitySynonyms = M.empty
            , activityClassification = M.empty
            , activityLocation = "FR"
            , activityLocationSource = LocationDeclared
            , activityUnit = "kg"
            , activityLines = packExchanges (map line numbered)
            , activityParameters = M.empty
            , activityNativeType = Nothing
            , activityNativeId = Nothing
            , activityFormulaCheck = Nothing
            , activityDates = noDates
            , activityEdition = noEdition
            , activityQuality = noQualityRating
            }

judge :: Field -> Maybe Verdict
judge (act, techs, bios) = labelVerdict organic techs bios act

againstOf :: [Line] -> Maybe [Evidence]
againstOf ls = vdAgainst <$> judge (field "wheat, organic" (Occupies "Occupation, annual crop" : BuysOf "tractor" : ls))

claimOf :: Text -> Maybe Claim
claimOf name = claimWith name []

claimWith :: Text -> [Line] -> Maybe Claim
claimWith name ls = vdClaim <$> judge (field name (Occupies "Occupation, annual crop" : BuysOf "tractor" : ls))

claimed, unclaimed :: Maybe Claim
claimed = Just (Claimed ["Occupation, annual crop"])
unclaimed = Just NotClaimed

labelCheck :: Field -> QualityCheck
labelCheck (act, techs, bios) =
    qrLabelClaims . qualityReport [organic] "farm" $
        SimpleDatabase
            { sdbActivities = M.singleton (uuid 2, uuid 3) act
            , sdbTechFlows = techs
            , sdbBioFlows = bios
            , sdbWasteFlows = M.empty
            , sdbUnits = M.singleton kg (Unit kg "kg" "kg" "")
            , sdbDocumentation = noDocumentation
            , sdbParameters = M.empty
            , sdbProductSystems = []
            , sdbReferenceConvention = SignedReferences
            }

spec :: Spec
spec = describe "Labels" $ do
    describe "verdict" $ do
        let land = Occupies "Occupation, annual crop"
            verdictOf name ls = judge (field name (land : ls))
        it "says of every process both whether it claims and what its lines show" $
            [ verdictOf name (BuysOf "tractor" : ls)
            | name <- ["wheat, organic", "wheat"]
            , ls <- [[], [inSoil "Isoproturon"]]
            ]
                `shouldBe` [ Just (Verdict claim against)
                           | claim <- [Claimed ["Occupation, annual crop"], NotClaimed]
                           , against <- [[], [EmitsToSoil "Isoproturon"]]
                           ]

        it "leaves alone a process that buys nothing: its emissions are those of its whole chain" $
            verdictOf "wheat, organic" [inSoil "Isoproturon"] `shouldBe` Nothing

        it "leaves alone a process that uses none of the resources it is about" $
            judge (field "bread, organic" [BuysOf "flour", inSoil "Isoproturon"]) `shouldBe` Nothing

        it "is about a resource by its first words, not by letters it starts with" $
            map (\n -> vdClaim <$> judge (field "wheat" [Occupies n, BuysOf "tractor"])) ["Occupation, annual crop, irrigated", "Occupation, annual cropland"]
                `shouldBe` [unclaimed, Nothing]

    describe "claim" $ do
        it "is read in the name of the process, of its product, or of its land" $ do
            claimOf "wheat, organic" `shouldBe` claimed
            claimWith "wheat" [Makes "Wheat, Bio"] `shouldBe` claimed
            (vdClaim <$> judge (field "wheat" [Occupies "Occupation, annual crop, organic", BuysOf "tractor"])) `shouldBe` Just (Claimed [])

        it "is a whole word" $
            map claimOf ["inorganic wheat", "maize for biogas"] `shouldBe` [unclaimed, unclaimed]

        it "is not made by a phrase that says something else, unless the name also makes it" $
            map claimOf ["ryegrass, organic fertiliser 60 kg N", "ryegrass, organic, organic fertiliser"] `shouldBe` [unclaimed, claimed]

        describe "in a process name SimaPro may have cut at 80 characters" $ do
            let long n end = T.replicate (n - T.length end) "x" <> end
            it "is not read in the last word" $
                map (claimOf . (`long` ", organic")) [78, 79, 80, 81] `shouldBe` [claimed, unclaimed, unclaimed, claimed]

            it "is not read in the beginning of a phrase that says something else" $
                map (claimOf . long 80) [", organic f", ", organic fertil", ", organic fertiliser"] `shouldBe` [unclaimed, unclaimed, unclaimed]

            it "is read when another word follows, even a cut one" $
                map (claimOf . long 80) [", organic, at", ", organic (", ", organic, organic fertil"] `shouldBe` [claimed, claimed, claimed]

            it "is read in a product name of that length, which SimaPro does not cut" $
                claimWith "wheat" [Makes (long 80 ", organic")] `shouldBe` claimed

    describe "evidence" $ do
        it "lets a listed substance through by its CAS number or by its name" $
            againstOf [Leaves Soil "Spinosyn A and D" (readCas "168316-95-8") 1, inSoil "kaolin"] `shouldBe` Just []

        it "holds an unknown substance against the claim" $
            againstOf [inSoil "Something new"] `shouldBe` Just [EmitsToSoil "Something new"]

        it "holds a substance set to zero against the claim" $
            againstOf [Leaves Soil "Isoproturon" CasAbsent 0] `shouldBe` Just [EmitsToSoil "Isoproturon"]

        it "does not read what goes to air or water" $
            againstOf [Leaves Air "Isoproturon" CasAbsent 1, Leaves Water "Isoproturon" CasAbsent 1] `shouldBe` Just []

        it "reads a purchase by its first words, so an organic nitrogen fertiliser passes" $ do
            againstOf [BuysOf "Organic nitrogen fertiliser, as N"] `shouldBe` Just []
            againstOf [BuysOf "Nitrogen fertiliser, as N"] `shouldBe` Just [Buys "Nitrogen fertiliser, as N"]

    describe "table" $ do
        let refusalOf = fromLeft "read" . parseLabel "organic" . table
            refusal rows = refusalOf (organicRows <> rows)
        it "names the line it cannot read" $ do
            refusal ["claims,organic,,"] `shouldSatisfy` T.isPrefixOf "organic: line 9: unknown kind 'claims'"
            refusal ["claim,organic,7440-50-8,"] `shouldBe` "organic: line 9: only an allowed-emission row takes a CAS number"
            refusal ["allowed-emission,Copper,7440-50-9,"] `shouldSatisfy` T.isPrefixOf "organic: line 9: "
            refusal ["claim,organic"] `shouldBe` "organic: line 9: expected 4 fields, got 2"
            refusal ["claim,\" , \",,"] `shouldBe` "organic: line 9: the text holds no word"

        it "refuses a label nothing can claim, or that is about nothing" $
            map refusalOf [take 1 organicRows, drop 1 organicRows]
                `shouldBe` ["organic: no claim row", "organic: no concerned-flow row"]

    describe "quality report" $ do
        let farm name ls = labelCheck (field name (Occupies "Occupation, annual crop" : BuysOf "tractor" : ls))
            found check = [(qoSeverity o, qoDetail o) | o <- qcOffenders check]
        it "warns of a claim the process's own lines contradict" $
            found (farm "wheat, organic" [BuysOf "Nitrogen fertiliser, as N", inSoil "Isoproturon"])
                `shouldBe` [(WarningSev, "claims the label organic but buys \"Nitrogen fertiliser, as N\", emits \"Isoproturon\" to soil")]

        it "says when the land of a clean claim does not repeat it" $
            found (farm "wheat, organic" [])
                `shouldBe` [(InfoSev, "claims the label organic and nothing here contradicts it, but its land is filed as \"Occupation, annual crop\", which does not say so; an impact category that counts such land apart cannot see it")]

        it "finds nothing to say of a conventional field, nor of land that says it" $ do
            found (farm "wheat" [inSoil "Isoproturon"]) `shouldBe` []
            found (labelCheck (field "wheat, organic" [Occupies "Occupation, annual crop, organic", BuysOf "tractor"])) `shouldBe` []

        it "names the product, which tells the grain from the straw of one field" $
            map qoProductName (qcOffenders (farm "wheat, organic" [Makes "Straw", inSoil "Isoproturon"]))
                `shouldBe` [Just "Straw"]

        it "is not applicable to a database with no field that can be read" $
            map (qcApplicable . labelCheck) [field "bread" [BuysOf "flour"], field "wheat, organic" [Occupies "Occupation, annual crop"]]
                `shouldBe` [False, False]
