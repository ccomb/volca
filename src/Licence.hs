{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Licence
Description : What the publisher of a database allows

The licences, what they refuse, and the two ways they are written: the keys of
a configuration file, and the object of the wire. Apart from "Types", which
holds the database: a recipe kept in one records the licence of what it was
made from.
-}
module Licence where

import Control.Lens ((&), (?~))
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson (FromJSON (..), ToJSON (..), withObject, withText, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Maybe (fromMaybe, isJust)
import Data.OpenApi (NamedSchema (..), OpenApiType (..), ToSchema (..), enum_, type_)
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)

import API.JsonOptions (Stripped (..))

{- | One thing a licence allows or refuses. Attribution is not one of them:
it is what a licence requires, see 'Attribution'.
-}
data Permission
    = -- | Reading the inventory: exchanges, flows, supply chain
      ReadInventory
    | -- | Seeing scores broken down, beyond the single score
      SeeDetailedScores
    | -- | Taking the data out as a file: an export in any format, the files its literature ships
      Download
    | -- | Sharing the data once modified: a modified copy, or a database that holds variants of its processes
      ShareModified
    | -- | Publishing results computed from the data
      PublishResults
    | -- | Reselling the data itself
      Resell
    | -- | Using the data in an application that is paid for
      PaidApplications
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

permissionCode :: Permission -> Text
permissionCode ReadInventory = "inventory"
permissionCode SeeDetailedScores = "scores"
permissionCode Download = "download"
permissionCode ShareModified = "modified"
permissionCode PublishResults = "results"
permissionCode Resell = "resell"
permissionCode PaidApplications = "paid-applications"

parsePermission :: Text -> Either Text Permission
parsePermission = parseCode "permission" permissionCode

instance ToJSON Permission where
    toJSON = toJSON . permissionCode

instance FromJSON Permission where
    parseJSON = withText "Permission" (either (fail . T.unpack) pure . parsePermission)

instance ToSchema Permission where
    declareNamedSchema _ = pure (codeSchema "Permission" permissionCode)

{- | Whether the engine itself refuses a permission a licence does not grant,
or can only show it to the reader as their undertaking. The engine holds back
what it serves: the files, the exchanges with their amounts, and what weighs
in a score. What is done with a result once it is out happens outside it.
-}
data Enforcement = Enforced | Commitment
    deriving (Show, Eq)

enforcement :: Permission -> Enforcement
enforcement Download = Enforced
enforcement ShareModified = Enforced
enforcement ReadInventory = Enforced
enforcement SeeDetailedScores = Enforced
enforcement PublishResults = Commitment
enforcement Resell = Commitment
enforcement PaidApplications = Commitment

-- | Whether results built on the data must name its publisher.
data Attribution = AttributionRequired | AttributionNotRequired
    deriving (Show, Eq, Generic)

attributionRequired :: Attribution -> Bool
attributionRequired AttributionRequired = True
attributionRequired AttributionNotRequired = False

attributionFrom :: Bool -> Attribution
attributionFrom True = AttributionRequired
attributionFrom False = AttributionNotRequired

{- | A common licence, named by its SPDX identifier. Its permissions follow
from its text ('standardTerms'), and nobody adjusts them: CC BY-NC that also
refused downloads would no longer be CC BY-NC, and showing that name over it
would misstate it. Restricting anything a standard licence grants is writing
an 'OwnLicence'.
-}
data StandardLicence = CC0 | CCBY | CCBYSA | CCBYNC | ODbL | Etalab
    deriving (Show, Eq, Enum, Bounded, Generic)

spdxId :: StandardLicence -> Text
spdxId CC0 = "CC0-1.0"
spdxId CCBY = "CC-BY-4.0"
spdxId CCBYSA = "CC-BY-SA-4.0"
spdxId CCBYNC = "CC-BY-NC-4.0"
spdxId ODbL = "ODbL-1.0"
spdxId Etalab = "etalab-2.0"

parseSpdx :: Text -> Either Text StandardLicence
parseSpdx = parseCode "licence" spdxId

-- | What a standard licence says, read from its text.
data StandardTerms = StandardTerms
    { stName :: !Text
    , stUrl :: !Text
    , stRefused :: !(S.Set Permission)
    , stAttribution :: !Attribution
    , stConditions :: ![Text]
    -- ^ What the permissions cannot say, such as sharing an adaptation under the same licence
    }

standardTerms :: StandardLicence -> StandardTerms
standardTerms CC0 = StandardTerms "CC0 1.0 Universal" "https://creativecommons.org/publicdomain/zero/1.0/" S.empty AttributionNotRequired []
standardTerms CCBY = StandardTerms "Creative Commons Attribution 4.0" "https://creativecommons.org/licenses/by/4.0/" S.empty AttributionRequired []
standardTerms CCBYSA =
    StandardTerms "Creative Commons Attribution-ShareAlike 4.0" "https://creativecommons.org/licenses/by-sa/4.0/" S.empty AttributionRequired [shareAlike]
standardTerms CCBYNC =
    StandardTerms
        "Creative Commons Attribution-NonCommercial 4.0"
        "https://creativecommons.org/licenses/by-nc/4.0/"
        (S.fromList [Resell, PaidApplications])
        AttributionRequired
        ["Any other use primarily intended for commercial advantage is refused too."]
standardTerms ODbL =
    StandardTerms "Open Data Commons Open Database License 1.0" "https://opendatacommons.org/licenses/odbl/1-0/" S.empty AttributionRequired [shareAlike]
standardTerms Etalab =
    StandardTerms "Licence Ouverte 2.0 (Etalab)" "https://www.etalab.gouv.fr/wp-content/uploads/2017/04/ETALAB-Licence-Ouverte-v2.0.pdf" S.empty AttributionRequired []

shareAlike :: Text
shareAlike = "A copy or an adaptation is shared under this same licence."

{- | Whether a reader accepts a licence's text before the engine opens its
database to them. Only an own licence asks it: a standard licence binds by its
text alone, and its publisher has nothing to add to it.
-}
data Acceptance = AcceptanceAsked !UsageCount | NoAcceptance
    deriving (Show, Eq, Generic)

{- | Whether the engine counts the computations made on a database for its
publisher. Only terms its readers accept can ask it, so it lives under
'AcceptanceAsked': a reader who never saw the clause is never counted.
-}
data UsageCount = NotCounted | Counted !Disclosure
    deriving (Show, Eq, Generic)

-- | What the publisher of a counted database sees of whoever computed on it.
data Disclosure
    = -- | Counts only; a process too few readers computed is not shown apart
      ReadersAnonymous
    | -- | Each reader's organization and email domain, never their address
      ReadersNamed
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

disclosureCode :: Disclosure -> Text
disclosureCode ReadersAnonymous = "anonymous"
disclosureCode ReadersNamed = "organizations"

-- | The counting clause as a reader reads it before accepting the terms.
disclosureSentence :: Disclosure -> Text
disclosureSentence ReadersAnonymous = "Its publisher sees how often each of its processes is computed with, without the readers' names."
disclosureSentence ReadersNamed = "Its publisher sees how often each of its processes is computed with, and the organization and email domain of each reader, never the address."

parseDisclosure :: Text -> Either Text Disclosure
parseDisclosure = parseCode "usage" disclosureCode

instance ToJSON Disclosure where
    toJSON = toJSON . disclosureCode

instance FromJSON Disclosure where
    parseJSON = withText "Disclosure" (either (fail . T.unpack) pure . parseDisclosure)

instance ToSchema Disclosure where
    declareNamedSchema _ = pure (codeSchema "Disclosure" disclosureCode)

acceptanceAsked :: Acceptance -> Bool
acceptanceAsked (AcceptanceAsked _) = True
acceptanceAsked NoAcceptance = False

-- | How a database's computations are counted for its publisher, if at all.
licenceUsage :: Licence -> UsageCount
licenceUsage (LicenceOwn OwnLicence{ownAcceptance = AcceptanceAsked usage}) = usage
licenceUsage _ = NotCounted

countedDisclosure :: UsageCount -> Maybe Disclosure
countedDisclosure (Counted d) = Just d
countedDisclosure NotCounted = Nothing

{- | Whether readers accept the terms first, and the counting those terms ask.
A count without acceptance is refused: it would count readers who never saw
the clause.
-}
acceptanceFrom :: Bool -> Maybe Disclosure -> Either Text Acceptance
acceptanceFrom True usage = Right (AcceptanceAsked (maybe NotCounted Counted usage))
acceptanceFrom False Nothing = Right NoAcceptance
acceptanceFrom False (Just _) = Left "usage counts the readers' computations, so they accept the terms first: write accept = true too"

{- | A licence its publisher writes: their text, what it refuses, whether it
requires attribution, and whether its readers accept it first.
-}
data OwnLicence = OwnLicence
    { ownText :: !Text
    , ownRefused :: !(S.Set Permission)
    , ownAttribution :: !Attribution
    , ownAcceptance :: !Acceptance
    }
    deriving (Show, Eq, Generic)

{- | An own licence has a text: one with none would claim terms nobody can read.

Its refusals nest, because each level rebuilds the one below it: the file holds
the inventory, and the inventory recomputes the contributions. Refusing one
while granting what rebuilds it refuses nothing, so it is not a licence anyone
can be held to, and it is refused with what it is missing.
-}
ownLicence :: Text -> S.Set Permission -> Attribution -> Acceptance -> Either Text OwnLicence
ownLicence text refused attribution acceptance
    | T.null (T.strip text) = Left "an own licence needs its text, and this one is empty"
    | (p, missing) : _ <- unnested refused = Left (nestingRefusal p missing)
    | otherwise = Right (OwnLicence text refused attribution acceptance)

{- | Each refused permission whose refusal is undone by another one granted,
with what has to be refused beside it.
-}
unnested :: S.Set Permission -> [(Permission, [Permission])]
unnested refused =
    [ (p, missing)
    | p <- S.toList refused
    , let missing = filter (`S.notMember` refused) (rebuiltBy p)
    , not (null missing)
    ]

-- | The permissions whose grant would rebuild what this one holds back.
rebuiltBy :: Permission -> [Permission]
rebuiltBy SeeDetailedScores = [ReadInventory, Download]
rebuiltBy ReadInventory = [Download]
rebuiltBy Download = []
rebuiltBy ShareModified = []
rebuiltBy PublishResults = []
rebuiltBy Resell = []
rebuiltBy PaidApplications = []

nestingRefusal :: Permission -> [Permission] -> Text
nestingRefusal p missing =
    "refusing " <> permissionCode p <> " refuses " <> T.intercalate " and " (map permissionCode missing) <> " too, since they rebuild it"

{- | What the publisher of a database allows. Unstated is not CC0: nothing is
refused, and nothing is claimed either.
-}
data Licence = LicenceUnstated | LicenceStandard !StandardLicence | LicenceOwn !OwnLicence
    deriving (Show, Eq, Generic)

refusedBy :: Licence -> S.Set Permission
refusedBy LicenceUnstated = S.empty
refusedBy (LicenceStandard l) = stRefused (standardTerms l)
refusedBy (LicenceOwn own) = ownRefused own

granted :: Licence -> Permission -> Bool
granted licence = (`S.notMember` refusedBy licence)

{- | What a reader presents to show they accepted a licence, when it asks it:
a fingerprint of its text and of the counting it asks. A new text, or a new
clause, has a new one, so a reader who accepted the old terms is asked again.
Terms that count nothing hash their text alone, as before counting was a
clause, so the acceptances already given stay valid.
-}
licenceFingerprint :: Licence -> Maybe Text
licenceFingerprint (LicenceOwn OwnLicence{ownText = text, ownAcceptance = AcceptanceAsked usage}) =
    Just (T.take 16 (T.pack (show (hashWith SHA256 (TE.encodeUtf8 (text <> clause usage))))))
  where
    clause NotCounted = ""
    -- A NUL, which a written licence never holds: no text, however it ends, passes for a clause.
    clause (Counted d) = "\0usage: " <> disclosureCode d
licenceFingerprint _ = Nothing

-- | The terms a reader of a database accepts before it is opened to them.
data Terms = Terms
    { termsDatabase :: !Text
    , termsText :: !Text
    , termsFingerprint :: !Text
    , termsUsage :: !(Maybe Disclosure)
    -- ^ The counting the terms ask, accepted with their text; none when nothing is counted
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Terms)

{- | The terms the licences of these databases ask a reader to accept, once per
text: a copy is served under its source's licence, and is accepted with it.
-}
termsAsked :: [(Text, Licence)] -> [Terms]
termsAsked licences =
    nubOrdOn
        termsFingerprint
        [ Terms name (ownText own) fingerprint (countedDisclosure (licenceUsage licence))
        | (name, licence@(LicenceOwn own)) <- licences
        , Just fingerprint <- [licenceFingerprint licence]
        ]

-- | The terms among these that the reader has not accepted.
missingTerms :: S.Set Text -> [Terms] -> [Terms]
missingTerms accepted = filter ((`S.notMember` accepted) . termsFingerprint)

{- | What a reader is told in place of what the licence of a database holds
back. Said of the database rather than quoted from the licence: an own
licence's text is the publisher's, of any length.
-}
withheldSentence :: Text -> Permission -> Text
withheldSentence dbName p = "The licence of " <> dbName <> " " <> withheld p <> "."
  where
    withheld :: Permission -> Text
    withheld SeeDetailedScores = "keeps to itself what weighs in its scores"
    withheld ReadInventory = "keeps the amounts of its exchanges to itself"
    withheld Download = "does not allow downloading it"
    withheld ShareModified = "does not allow sharing a modified version of it"
    withheld PublishResults = "does not allow publishing results computed from it"
    withheld Resell = "does not allow reselling it"
    withheld PaidApplications = "does not allow using it in a paid application"

-- | A database whose data another one holds in its variants, and the licence these are held to.
data CopiedFrom = CopiedFrom
    { cfDatabase :: !Text
    , cfLicence :: !Licence
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CopiedFrom)

-- | Why a database's licence refuses a permission, when it does.
licenceRefusal :: Permission -> Text -> Licence -> Maybe Text
licenceRefusal p dbName licence
    | granted licence p = Nothing
    | otherwise = Just (withheldSentence dbName p)

{- | Why the aggregated inventory of a database is refused: it sums a
dependency's exchanges, whose amounts that dependency's licence keeps.
-}
includedSentence :: Text -> Text -> Text
includedSentence dbName dependency =
    "The inventory of " <> dbName <> " includes " <> dependency <> "'s, whose licence keeps the amounts of its exchanges to itself."

{- | The keys a database states its licence with, in the engine's config and in
an upload's metadata alike: @licence@ names a standard one, @licence_text@,
@refuses@, @attribution@, @accept@ and @usage@ write an own one.
-}
data LicenceKeys = LicenceKeys
    { lkId :: !(Maybe Text)
    , lkText :: !(Maybe Text)
    , lkRefuses :: !(Maybe [Text])
    , lkAttribution :: !(Maybe Bool)
    , lkAccept :: !(Maybe Bool)
    , lkUsage :: !(Maybe Text)
    }

{- | Read the keys as exactly one licence, or refuse: a permission nobody can
read, or both forms at once, has more than one reading, and reading it as
granted would hand out what its publisher refused. An own licence that says
nothing of attribution requires it, the cautious reading; one that says
nothing of acceptance does not ask it, since only its publisher can.
-}
licenceFromKeys :: LicenceKeys -> Either Text Licence
licenceFromKeys (LicenceKeys Nothing Nothing Nothing Nothing Nothing Nothing) = Right LicenceUnstated
licenceFromKeys (LicenceKeys (Just spdx) Nothing Nothing Nothing Nothing Nothing) = LicenceStandard <$> parseSpdx spdx
licenceFromKeys (LicenceKeys Nothing (Just text) refuses attribution accept usage) = do
    refused <- traverse parsePermission (concat refuses)
    acceptance <- acceptanceFrom (fromMaybe False accept) =<< traverse parseDisclosure usage
    LicenceOwn <$> ownLicence text (S.fromList refused) (maybe AttributionRequired attributionFrom attribution) acceptance
licenceFromKeys (LicenceKeys (Just _) _ _ _ _ _) =
    Left "licence names a standard licence, which is not adjusted: drop licence_text, refuses, attribution, accept and usage, or drop licence to write an own one"
licenceFromKeys (LicenceKeys Nothing Nothing _ _ _ _) = Left "refuses, attribution, accept and usage belong to an own licence: write its licence_text too"

-- | The keys a licence is written back with, the inverse of 'licenceFromKeys'.
licenceKeys :: Licence -> LicenceKeys
licenceKeys LicenceUnstated = LicenceKeys Nothing Nothing Nothing Nothing Nothing Nothing
licenceKeys (LicenceStandard l) = LicenceKeys (Just (spdxId l)) Nothing Nothing Nothing Nothing Nothing
licenceKeys licence@(LicenceOwn own) =
    LicenceKeys
        Nothing
        (Just (ownText own))
        (Just (map permissionCode (S.toList (ownRefused own))))
        (Just (attributionRequired (ownAttribution own)))
        (Just (acceptanceAsked (ownAcceptance own)))
        (disclosureCode <$> countedDisclosure (licenceUsage licence))

data LicenceKind = KindUnstated | KindStandard | KindOwn
    deriving (Show, Eq, Enum, Bounded)

licenceKindCode :: LicenceKind -> Text
licenceKindCode KindUnstated = "unstated"
licenceKindCode KindStandard = "standard"
licenceKindCode KindOwn = "own"

instance ToJSON LicenceKind where
    toJSON = toJSON . licenceKindCode

instance ToSchema LicenceKind where
    declareNamedSchema _ = pure (codeSchema "LicenceKind" licenceKindCode)

-- | One permission as a licence settles it, and whether the engine holds it back.
data PermissionState = PermissionState
    { psPermission :: !Permission
    , psGranted :: !Bool
    , psEnforced :: !Bool
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped PermissionState)

{- | A licence on the wire. A request names one with @kind@ and the fields
that kind takes (@id@; or @text@, @refused@, @attribution@, @accept@ and @usage@); the answer is
the same object completed with what the engine derives from it, so a client
has one shape to read and write.
-}
data LicenceView = LicenceView
    { lvKind :: !LicenceKind
    , lvId :: !(Maybe Text)
    , lvName :: !(Maybe Text)
    , lvUrl :: !(Maybe Text)
    , lvText :: !(Maybe Text)
    , lvRefused :: ![Permission]
    , lvAttribution :: !Bool
    , lvConditions :: ![Text]
    , lvPermissions :: ![PermissionState]
    , lvAccept :: !Bool
    , lvUsage :: !(Maybe Disclosure)
    -- ^ The counting the licence asks for its publisher; none when nothing is counted
    , lvAcceptance :: !(Maybe Text)
    -- ^ The fingerprint a reader presents to show they accepted the text, when the licence asks it
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped LicenceView)

licenceView :: Licence -> LicenceView
licenceView licence = case licence of
    LicenceUnstated -> base KindUnstated
    LicenceStandard l ->
        let terms = standardTerms l
         in (base KindStandard)
                { lvId = Just (spdxId l)
                , lvName = Just (stName terms)
                , lvUrl = Just (stUrl terms)
                , lvAttribution = attributionRequired (stAttribution terms)
                , lvConditions = stConditions terms
                }
    LicenceOwn own ->
        (base KindOwn)
            { lvText = Just (ownText own)
            , lvAttribution = attributionRequired (ownAttribution own)
            , lvAccept = acceptanceAsked (ownAcceptance own)
            , lvUsage = countedDisclosure (licenceUsage licence)
            }
  where
    base :: LicenceKind -> LicenceView
    base kind =
        LicenceView
            { lvKind = kind
            , lvId = Nothing
            , lvName = Nothing
            , lvUrl = Nothing
            , lvText = Nothing
            , lvRefused = S.toList (refusedBy licence)
            , lvAttribution = False
            , lvConditions = []
            , lvPermissions = [PermissionState p (granted licence p) (enforcement p == Enforced) | p <- [minBound .. maxBound]]
            , lvAccept = False
            , lvUsage = Nothing
            , lvAcceptance = licenceFingerprint licence
            }

instance ToJSON Licence where
    toJSON = toJSON . licenceView

-- | Reads only what a request names; the derived fields an answer carries are ignored, so an answer can be sent back as it came.
instance FromJSON Licence where
    parseJSON = withObject "Licence" $ \o ->
        o .: "kind" >>= \case
            "unstated" -> pure LicenceUnstated
            "standard" -> do
                licence <- o .: "id" >>= either (fail . T.unpack) (pure . LicenceStandard) . parseSpdx
                -- An answer sent back carries what its licence derives; anything else would adjust it.
                refused <- o .:? "refused"
                attribution <- o .:? "attribution"
                text <- o .:? "text" :: Parser (Maybe Text)
                accept <- o .:? "accept"
                usage <- o .:? "usage" :: Parser (Maybe Disclosure)
                let view = licenceView licence
                    adjusted =
                        maybe False ((/= S.fromList (lvRefused view)) . S.fromList) refused
                            || maybe False (/= lvAttribution view) attribution
                            || isJust text
                            || accept == Just True
                            || isJust usage
                if adjusted
                    then fail "a standard licence is not adjusted: send an own licence to say more than its text does"
                    else pure licence
            "own" -> do
                text <- o .: "text"
                refused <- o .:? "refused" .!= []
                attribution <- o .: "attribution"
                accept <- o .:? "accept" .!= False
                usage <- o .:? "usage"
                either (fail . T.unpack) (pure . LicenceOwn) (ownLicence text (S.fromList refused) (attributionFrom attribution) =<< acceptanceFrom accept usage)
            other -> fail ("kind: expected unstated, standard or own, got " <> T.unpack other)

instance ToSchema Licence where
    declareNamedSchema _ = (\(NamedSchema _ schema) -> NamedSchema (Just "Licence") schema) <$> declareNamedSchema (Proxy :: Proxy LicenceView)

-- | Every standard licence, as the engine describes it.
standardLicences :: [Licence]
standardLicences = map LicenceStandard [minBound .. maxBound]

-- | Read a code back through the function that writes it, naming every admitted one when it is not.
parseCode :: (Enum a, Bounded a) => Text -> (a -> Text) -> Text -> Either Text a
parseCode what code raw =
    -- Case does not tell two codes apart, so a code in another case has one reading.
    maybe (Left refusal) Right (lookup (T.toCaseFold raw) [(T.toCaseFold (code a), a) | a <- [minBound .. maxBound]])
  where
    refusal :: Text
    refusal = what <> ": expected one of " <> T.intercalate ", " (map code [minBound .. maxBound]) <> ", got \"" <> raw <> "\""

{- | OpenAPI schema for an enum spelled on the wire as lowercase codes. The
generic schema would expose the raw Haskell constructor names; taking the codes
from the same function the encoder uses keeps the spec in sync with the ToJSON.
-}
codeSchema :: (Enum a, Bounded a) => Text -> (a -> Text) -> NamedSchema
codeSchema name code =
    NamedSchema (Just name) $
        mempty
            & type_ ?~ OpenApiString
            & enum_ ?~ map (toJSON . code) [minBound .. maxBound]
