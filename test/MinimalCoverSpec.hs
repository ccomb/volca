{-# LANGUAGE OverloadedStrings #-}

module MinimalCoverSpec (spec) where

import Data.Text (Text)
import qualified Data.UUID as UUID
import Test.Hspec
import Types (CrossDBLink (..), CrossDBLinkingStats (..), SupplierAmbiguity (..), computeMinimalSelectedDeps, crossDBRedundantSources, foundDependencies)

spec :: Spec
spec = do
    describe "computeMinimalSelectedDeps" $ do
        it "returns [] for no cross-DB links" $
            computeMinimalSelectedDeps [] `shouldBe` []

        it "keeps a single contributing DB" $
            computeMinimalSelectedDeps [mkLink "agribalyse-3-2" []]
                `shouldBe` ["agribalyse-3-2"]

        it "keeps a DB that is the only supplier for at least one link" $ do
            -- A wins one link with no alternative → A is essential. B wins
            -- another link with A as a tied alternative → already covered.
            let links =
                    [ mkLink "agribalyse-3-2" []
                    , mkLink "wfldb" ["agribalyse-3-2"]
                    ]
            computeMinimalSelectedDeps links `shouldBe` ["agribalyse-3-2"]

        it "drops a fully-redundant DB (PastoEco-shaped case)" $ do
            -- 168 links resolved uniquely by agribalyse, 1 link tied between
            -- wfldb (winner) and agribalyse → wfldb is redundant.
            let agriLinks = replicate 168 (mkLink "agribalyse-3-2" [])
                tiedLink = mkLink "wfldb" ["agribalyse-3-2"]
            computeMinimalSelectedDeps (agriLinks ++ [tiedLink])
                `shouldBe` ["agribalyse-3-2"]

        it "picks one representative deterministically when DBs only cover each other (D1 trap)" $ do
            -- Every link has tied set {A, B}, neither is uniquely essential.
            -- Greedy alphabetical pick → A only, not both.
            let links =
                    [ mkLink "alpha" ["beta"]
                    , mkLink "beta" ["alpha"]
                    , mkLink "alpha" ["beta"]
                    ]
            computeMinimalSelectedDeps links `shouldBe` ["alpha"]

        it "keeps both DBs when each is essential for at least one link" $ do
            let links =
                    [ mkLink "agribalyse-3-2" [] -- only agribalyse covers this
                    , mkLink "wfldb" [] -- only wfldb covers this
                    ]
            computeMinimalSelectedDeps links `shouldBe` ["agribalyse-3-2", "wfldb"]

        it "expands beyond essentials when a tied link uses none of them" $ do
            -- A is essential. A separate link is tied between {C, D} – neither
            -- A nor any essential covers it, so pick C alphabetically.
            let links =
                    [ mkLink "agribalyse-3-2" []
                    , mkLink "ginko" ["wfldb"] -- tied between ginko and wfldb
                    ]
            computeMinimalSelectedDeps links `shouldBe` ["agribalyse-3-2", "ginko"]

        {- An EcoSpold 2 dataset keeps its inputs of zero, and linking finds a
        supplier for them in any database loaded beside it: counted, a complete
        database depended on every other one, which was then loaded with it. -}
        it "leaves out a database whose links carry no amount" $
            computeMinimalSelectedDeps [mkLink "agribalyse-3-2" [], zero (mkLink "ecoinvent" [])]
                `shouldBe` ["agribalyse-3-2"]

    describe "foundDependencies" $ do
        it "keeps the databases a link carrying an amount draws on, and the links into them alone" $ do
            let links = [mkLink "agribalyse-3-2" [], zero (mkLink "agribalyse-3-2" []), zero (mkLink "ecoinvent" [])]
                (names, kept) = foundDependencies mempty{cdlLinks = links}
            names `shouldBe` ["agribalyse-3-2"]
            map cdlSourceDatabase (cdlLinks kept) `shouldBe` ["agribalyse-3-2", "agribalyse-3-2"]

        it "forgets what linking said of the suppliers of a database it leaves out" $ do
            let ambiguity = SupplierAmbiguity "dye" "" "dye production" 2
                (_, kept) = foundDependencies mempty{cdlLinks = [mkLink "agribalyse-3-2" [], zero (mkLink "ecoinvent" [])], cdlSupplierAmbiguities = [ambiguity "agribalyse-3-2", ambiguity "ecoinvent"]}
            map saSourceDatabase (cdlSupplierAmbiguities kept) `shouldBe` ["agribalyse-3-2"]

        it "finds none when every link carries nothing" $ do
            let (names, kept) = foundDependencies mempty{cdlLinks = [zero (mkLink "ecoinvent" [])]}
            names `shouldBe` []
            cdlLinks kept `shouldBe` []

    describe "crossDBRedundantSources" $ do
        it "returns winners that are not in the selected set" $ do
            let links =
                    [ mkLink "agribalyse-3-2" []
                    , mkLink "wfldb" ["agribalyse-3-2"]
                    ]
                selected = ["agribalyse-3-2"]
            crossDBRedundantSources links selected `shouldBe` ["wfldb"]

        it "is empty when every winner is selected" $ do
            let links = [mkLink "agribalyse-3-2" []]
            crossDBRedundantSources links ["agribalyse-3-2"] `shouldBe` []

        it "does not offer a database whose links carry no amount" $
            crossDBRedundantSources [zero (mkLink "ecoinvent" [])] [] `shouldBe` []

-- | The same link, carrying no amount.
zero :: CrossDBLink -> CrossDBLink
zero link = link{cdlCoefficient = 0}

{- | Build a minimal CrossDBLink whose only meaningful fields here are
cdlSourceDatabase and cdlTiedAlternatives. It carries an amount.
-}
mkLink :: Text -> [Text] -> CrossDBLink
mkLink src tied =
    CrossDBLink
        { cdlConsumerActUUID = UUID.nil
        , cdlConsumerProdUUID = UUID.nil
        , cdlConsumerFlowId = UUID.nil
        , cdlSupplierActUUID = UUID.nil
        , cdlSupplierProdUUID = UUID.nil
        , cdlCoefficient = 1
        , cdlExchangeUnit = ""
        , cdlFlowName = ""
        , cdlLocation = ""
        , cdlSourceDatabase = src
        , cdlTiedAlternatives = tied
        , cdlAnswers = Nothing
        }
