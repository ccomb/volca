{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module DatabaseStatusSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (decode, encode)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import qualified Data.Text as T
import Test.Hspec

import API.DatabaseHandlers (convertDbStatus)
import API.Types (DatabaseStatusAPI (..))
import Config (DatabaseConfig (..))
import Database.Arrival (Arrival (..), Asked (..), OriginRetained (..), Retained (..))
import Database.Crate (PackageOriginal (..))
import Database.Manager (DatabaseLoadStatus (..), DatabaseStatus (..), PackageBase (..), PackageOffer (..), databaseModification, packageBase, packageOffer)
import TestHelpers (dbConfigFor, membersOnly, modelDividingBy)
import Types (AllocationKey (..), AllocationProperty (..), CopiedFrom (..), FileReading (..), Licence (..), Modification (..), Reading (..), Release (..), parseAdded)

mkStatus :: [A.Value -> A.Value] -> DatabaseStatus
mkStatus _ =
    DatabaseStatus
        { dsName = "agribalyse-3-2"
        , dsDisplayName = "Agribalyse 3.2"
        , dsDescription = Nothing
        , dsLoadAtStartup = True
        , dsStatus = Loaded
        , dsIsUploaded = False
        , dsPath = "data/agribalyse"
        , dsFormat = Nothing
        , dsActivityCount = 42
        , dsDependsOn = ["ecoinvent-3-9-1-adapted", "wfldb"]
        , dsAllocation = ByProperty WetMass
        , dsSystemModel = Nothing
        , dsSource = Just "agribalyse-3-2-declared"
        , dsLicence = membersOnly
        , dsCopiedFrom = Just [CopiedFrom{cfDatabase = "wfldb", cfLicence = membersOnly}]
        , dsSharingRefusal = Just "The licence of wfldb does not allow downloading it."
        , dsRelease = Just (Release "Agribalyse" "3.2" Nothing)
        , dsModification = Modification{modificationEdited = True, modificationReallocated = False, modificationOriginal = Just "agribalyse-3-2-declared"}
        , dsPackage = Right (OfferOriginal PackageOriginal{poName = "agribalyse-3-2-declared", poDisplayName = "Agribalyse 3.2 declared", poRefusal = Just "Its files are not on this engine's disk."})
        , dsAdded = Nothing
        , dsArrival = Just Arrival{arOrigin = Just (OriginRetained (Asked "agribalyse" Nothing) "agribalyse-3-2-declared" True), arDepends = [Retained (Asked "ei-391" (Just (Release "ecoinvent" "3.9.1" Nothing))) "ecoinvent-3-9-1-adapted"]}
        }

spec :: Spec
spec = do
    describe "databaseModification" $ do
        -- None of these keeps a journal: what is checked is the division alone.
        let original = dbConfigFor "original"
            derived = (dbConfigFor "dry"){dcSource = Just "original", dcReading = ByModel (modelDividingBy DryMass)}
            copyOfDerived = (dbConfigFor "copy"){dcSource = Just "dry", dcReading = ByModel (modelDividingBy DryMass)}
            backToDeclared = (dbConfigFor "back"){dcSource = Just "dry", dcReading = FromFiles ReadDeclared}
            configs = M.fromList [(dcName c, c) | c <- [original, derived, copyOfDerived, backToDeclared]]
            reallocated config = modificationReallocated <$> databaseModification configs config
        it "says a database re-divided from its original is modified" $
            mapM reallocated [original, derived] `shouldReturn` [False, True]
        it "judges a copy against the files, not against the database it copies" $
            mapM reallocated [copyOfDerived, backToDeclared] `shouldReturn` [True, False]
        it "gives no package for another Volca to a database the configuration declares, nor to one divided by a model" $ do
            refusals <- mapM (fmap (either Just (const Nothing)) . packageOffer configs) [original, derived]
            map (fmap (T.isInfixOf "declared by this engine's configuration")) refusals `shouldBe` [Just True, Just False]
            map (fmap (T.isInfixOf "system model")) refusals `shouldBe` [Just False, Just True]
        it "packages an uploaded database on its files, and a copy of it on those of its original" $ do
            let uploaded = (dbConfigFor "uploaded"){dcIsUploaded = True}
                copied = (dbConfigFor "copied"){dcIsUploaded = True, dcSource = Just "uploaded"}
                written = (dbConfigFor "written"){dcIsUploaded = True, dcReading = FromJournal}
                copyOfWritten = (dbConfigFor "again"){dcIsUploaded = True, dcSource = Just "written"}
                known = M.fromList [(dcName c, c) | c <- [uploaded, copied, written, copyOfWritten]]
                said = \case
                    Right BaseItsFiles -> "its files"
                    Right (BaseOriginal owner) -> dcName owner
                    Right BaseNothing -> "nothing"
                    Left refusal -> refusal
            map (said . packageBase known) [uploaded, copied, written, copyOfWritten] `shouldBe` ["its files", "uploaded", "nothing", "nothing"]

    describe "DatabaseStatus with dsDependsOn" $ do
        it "round-trips through JSON" $ do
            let ds = mkStatus []
                bs = encode ds
                decoded = decode bs :: Maybe DatabaseStatus
            decoded `shouldBe` Just ds

        it "defaults dsDependsOn to [] for payloads written before the field existed" $ do
            let legacy =
                    A.object
                        [ "dsName" A..= ("x" :: String)
                        , "dsDisplayName" A..= ("X" :: String)
                        , "dsLoadAtStartup" A..= True
                        , "dsStatus" A..= Loaded
                        , "dsIsUploaded" A..= False
                        , "dsPath" A..= ("p" :: String)
                        , "dsActivityCount" A..= (0 :: Int)
                        ]
            let decoded = A.fromJSON legacy :: A.Result DatabaseStatus
            case decoded of
                A.Success ds -> do
                    dsDependsOn ds `shouldBe` []
                    dsRelease ds `shouldBe` Nothing
                    -- Written before a database could be re-keyed, so it was
                    -- divided the way its source declares.
                    dsAllocation ds `shouldBe` Declared
                    dsSource ds `shouldBe` Nothing
                    dsAdded ds `shouldBe` Nothing
                A.Error e -> expectationFailure e

    describe "convertDbStatus" $ do
        it "copies dsDependsOn into dsaDependsOn" $ do
            let api = convertDbStatus (mkStatus [])
            dsaDependsOn api `shouldBe` ["ecoinvent-3-9-1-adapted", "wfldb"]

    describe "DatabaseStatusAPI wire shape" $ do
        it "emits a 'dependsOn' JSON key (stripped-prefix convention)" $ do
            let api = convertDbStatus (mkStatus [])
            case A.toJSON api of
                A.Object o ->
                    KM.lookup "dependsOn" o
                        `shouldBe` Just (A.toJSON ["ecoinvent-3-9-1-adapted" :: String, "wfldb"])
                other -> expectationFailure ("expected object, got: " <> show other)

        it "round-trips through the API envelope" $ do
            let api = convertDbStatus (mkStatus [])
                roundTripped = fromJust (decode (encode api)) :: DatabaseStatusAPI
            dsaDependsOn roundTripped `shouldBe` dsaDependsOn api

        it "says which key divided it, and whose files it reads" $ do
            let api = convertDbStatus (mkStatus [])
            dsaAllocation api `shouldBe` "wet mass"
            dsaSource api `shouldBe` Just "agribalyse-3-2-declared"

        it "says whether its package carries its own files, and reads a status written before as not" $ do
            let own = (mkStatus []){dsPackage = Right OfferItsFiles}
            map (dsaPackageItsFiles . convertDbStatus) [own, mkStatus []] `shouldBe` [True, False]
            case A.toJSON own of
                A.Object o -> (dsaPackageItsFiles . convertDbStatus <$> A.decode (encode (KM.delete "dsPackageItsFiles" o))) `shouldBe` Just False
                other -> expectationFailure ("expected object, got: " <> show other)

        it "keeps what its package carries, or why it has none, through the status's own JSON" $
            forM_ [Left "divided by a model", Right OfferJournalAlone, Right OfferItsFiles, dsPackage (mkStatus [])] $ \offer ->
                let offered = (mkStatus []){dsPackage = offer}
                 in decode (encode offered) `shouldBe` Just offered

        it "says the licence it is served under" $
            dsaLicence (convertDbStatus (mkStatus [])) `shouldBe` membersOnly

        it "says when the engine made it, as text that sorts in the order of time, or nothing" $ do
            dsaAdded (convertDbStatus (mkStatus [])) `shouldBe` Nothing
            dsaAdded (convertDbStatus (mkStatus []){dsAdded = parseAdded "2026-10-28T13:30:59Z"}) `shouldBe` Just "2026-10-28T13:30:59Z"

        it "keeps the moment through the status's own JSON" $
            let made = (mkStatus []){dsAdded = parseAdded "2026-10-28T13:30:59Z"}
             in decode (encode made) `shouldBe` Just made

        it "reads an origin recorded before packages carried their original's files as not carried" $
            A.decode "{\"asked\":{\"name\":\"bakery\"},\"here\":\"bakery\"}" `shouldBe` Just (OriginRetained (Asked "bakery" Nothing) "bakery" False)

        it "reads a status written before the licence was on the wire as having none" $
            case A.toJSON (mkStatus []) of
                A.Object o -> (dsLicence <$> A.decode (encode (KM.delete "dsLicence" o))) `shouldBe` Just LicenceUnstated
                other -> expectationFailure ("expected object, got: " <> show other)
