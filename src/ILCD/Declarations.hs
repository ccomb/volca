{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What an ILCD export declares of every process on the word of whoever asks
for it: who owns the data, the compliance systems it meets, and, for a primary
dataset, the review that qualifies it. The Environmental Footprint profile
checks all three, and no database states them in its terms, so they come from
the export request alone.

A profile names the systems rather than listing them, so a declaration the
profile would refuse cannot be asked: two Environmental Footprint versions, a
supporting dataset declared primary too, a primary one without the ISO
standards, without its review report or without its five quality ratings.
-}
module ILCD.Declarations (
    Declarations (..),
    Profile (..),
    SupportingProfile (..),
    PrimaryProfile (..),
    EFVersion (..),
    Rules (..),
    Review (..),
    Independence (..),
    Report (..),
    Link,
    link,
    linkText,
    Quality (..),
    Aspect (..),
    ratingOf,
    aspectName,
    Rating (..),
    Level (..),
    levelName,
    Score,
    score,
    scoreValue,
    Contact,
    contact,
    contactName,
    contactEmail,
    ComplianceSystem (..),
    complianceSystems,
    reviewOf,
    regionalisedLocation,
    systemSourceId,
    systemSourceName,
    independenceName,
) where

import API.JsonOptions (Stripped (..), parseClosed)
import Control.Lens ((&), (?~))
import Data.Aeson (FromJSON (..), Options (..), SumEncoding (..), ToJSON (..), Value, defaultOptions, genericParseJSON, genericToJSON, withText)
import Data.Aeson.Types (Parser)
import Data.Char (isSpace, toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.OpenApi (NamedSchema (..), OpenApiType (..), ToSchema (..), format, fromAesonOptions, genericDeclareNamedSchema, maximum_, minimum_, type_)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Network.URI (parseURI, uriAuthority, uriRegName, uriScheme)
import Types (codeSchema, codedBy)

{- | What every process of an export declares: its owner, whom both profiles
require, and the profile it meets.
-}
data Declarations = Declarations
    { dcOwner :: !Contact
    , dcProfile :: !Profile
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Declarations)

-- Closed: a misspelt key would be read as absent, and the request refused for a reason that is not the real one.
instance FromJSON Declarations where
    parseJSON = parseClosed

{- | The profile the datasets meet: @{"supporting": {...}}@ or
@{"primary": {...}}@, exactly one key, so a misspelt one is refused.
-}
data Profile
    = -- | A dataset that supports a study without being its primary data: no review asked
      Supporting !SupportingProfile
    | -- | A primary dataset, reviewed under rules of the Environmental Footprint
      Primary !PrimaryProfile
    deriving (Eq, Show, Generic)

-- | One key, the profile's name in lower case, holding its fields.
profileOptions :: Options
profileOptions = defaultOptions{sumEncoding = ObjectWithSingleField, constructorTagModifier = map toLower}

instance ToJSON Profile where
    toJSON = genericToJSON profileOptions

instance FromJSON Profile where
    parseJSON = genericParseJSON profileOptions

instance ToSchema Profile where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions profileOptions)

-- | A supporting dataset declares the Environmental Footprint version it is made for.
newtype SupportingProfile = SupportingProfile
    { spEf :: EFVersion
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped SupportingProfile)

instance FromJSON SupportingProfile where
    parseJSON = parseClosed

{- | A primary dataset declares its Environmental Footprint version, the rules
it follows and the review that qualifies it; ISO 14040, ISO 14044 and the
ILCD entry level go with them.
-}
data PrimaryProfile = PrimaryProfile
    { ppEf :: !EFVersion
    , ppRules :: !Rules
    , ppReview :: !Review
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped PrimaryProfile)

instance FromJSON PrimaryProfile where
    parseJSON = parseClosed

-- | The versions of the Environmental Footprint a dataset can declare, spelt @2.0@, @3.0@, @3.1@, @4.0@.
data EFVersion = EF20 | EF30 | EF31 | EF40
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | The version as the request spells it.
efCode :: EFVersion -> Text
efCode v = case v of
    EF20 -> "2.0"
    EF30 -> "3.0"
    EF31 -> "3.1"
    EF40 -> "4.0"

instance ToJSON EFVersion where
    toJSON = toJSON . efCode

instance FromJSON EFVersion where
    parseJSON = coded "EFVersion" efCode

instance ToSchema EFVersion where
    declareNamedSchema _ = pure (codeSchema "EFVersion" efCode)

{- | The rules a primary dataset follows, the parts of the Commission's
recommendation 2021/2279: @pef-method@, @oef-method@, @pefcr-requirements@,
@oefsr-requirements@.
-}
data Rules = PEFMethod | OEFMethod | PEFCRRequirements | OEFSRRequirements
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | The rules as the request spells them.
rulesCode :: Rules -> Text
rulesCode r = case r of
    PEFMethod -> "pef-method"
    OEFMethod -> "oef-method"
    PEFCRRequirements -> "pefcr-requirements"
    OEFSRRequirements -> "oefsr-requirements"

instance ToJSON Rules where
    toJSON = toJSON . rulesCode

instance FromJSON Rules where
    parseJSON = coded "Rules" rulesCode

instance ToSchema Rules where
    declareNamedSchema _ = pure (codeSchema "Rules" rulesCode)

-- | The review that qualifies a primary dataset.
data Review = Review
    { rvIndependence :: !Independence
    , rvReviewers :: !(NonEmpty Contact)
    -- ^ Each once: the profile wants a reviewer, and one named twice is refused
    , rvReport :: !Report
    -- ^ The complete review report, which the profile requires
    , rvQuality :: !Quality
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Review)

instance FromJSON Review where
    parseJSON v = do
        r <- parseClosed v
        if length (nubOrd (NE.toList (rvReviewers r))) < length (rvReviewers r)
            then fail "reviewers: each reviewer once"
            else pure r

{- | The kinds of review the profile accepts for a primary dataset:
@accredited-third-party@, @independent-external@, @independent-panel@.
-}
data Independence = AccreditedThirdParty | IndependentExternal | IndependentPanel
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | The kind of review as the request spells it.
independenceCode :: Independence -> Text
independenceCode i = case i of
    AccreditedThirdParty -> "accredited-third-party"
    IndependentExternal -> "independent-external"
    IndependentPanel -> "independent-panel"

-- | The kind of review in the words ILCD writes it.
independenceName :: Independence -> Text
independenceName i = case i of
    AccreditedThirdParty -> "Accredited third party review"
    IndependentExternal -> "Independent external review"
    IndependentPanel -> "Independent review panel"

instance ToJSON Independence where
    toJSON = toJSON . independenceCode

instance FromJSON Independence where
    parseJSON = coded "Independence" independenceCode

instance ToSchema Independence where
    declareNamedSchema _ = pure (codeSchema "Independence" independenceCode)

-- | The review report, by its title, and where to read it when it is published.
data Report = Report
    { rpTitle :: !Text
    , rpLink :: !(Maybe Link)
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Report)

-- The title names the report's dataset, which a reader lists by it.
instance FromJSON Report where
    parseJSON v = parseClosed v >>= \r -> if blank (rpTitle r) then fail "report: a title is required" else pure r

-- | An address on the web, @http@ or @https@. Built by 'link' only.
newtype Link = Link Text
    deriving (Eq, Show)

-- | The text, when it is an absolute @http@ or @https@ address naming a host.
link :: Text -> Either Text Link
link t = case parseURI (T.unpack t) of
    Just uri
        | uriScheme uri `elem` ["http:", "https:"]
        , Just authority <- uriAuthority uri
        , not (null (uriRegName authority)) ->
            Right (Link t)
    _ -> Left ("link: " <> t <> " is not an http or https address")

-- | The address, as given.
linkText :: Link -> Text
linkText (Link t) = t

instance ToJSON Link where
    toJSON = toJSON . linkText

instance FromJSON Link where
    parseJSON = withText "Link" (either (fail . T.unpack) pure . link)

instance ToSchema Link where
    declareNamedSchema _ = pure (NamedSchema (Just "Link") (mempty & type_ ?~ OpenApiString & format ?~ "uri"))

-- | The five ratings of a review, each in words and in a score, as the request gives both.
data Quality = Quality
    { qlTechnological :: !Rating
    , qlTime :: !Rating
    , qlGeographical :: !Rating
    , qlPrecision :: !Rating
    , qlOverall :: !Rating
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Quality)

instance FromJSON Quality where
    parseJSON = parseClosed

-- | The aspects a review rates, one per field of 'Quality'.
data Aspect = Technological | Time | Geographical | Precision | Overall
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | The rating a review gives an aspect.
ratingOf :: Quality -> Aspect -> Rating
ratingOf q a = case a of
    Technological -> qlTechnological q
    Time -> qlTime q
    Geographical -> qlGeographical q
    Precision -> qlPrecision q
    Overall -> qlOverall q

-- | The aspect in the words ILCD names its quality indicator.
aspectName :: Aspect -> Text
aspectName a = case a of
    Technological -> "Technological representativeness"
    Time -> "Time representativeness"
    Geographical -> "Geographical representativeness"
    Precision -> "Precision"
    Overall -> "Overall quality"

-- | One rating: the level in words and the score, neither deduced from the other.
data Rating = Rating
    { rtLevel :: !Level
    , rtScore :: !Score
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Rating)

instance FromJSON Rating where
    parseJSON = parseClosed

-- | The levels the profile accepts for a primary dataset: @very-good@, @good@, @fair@.
data Level = VeryGood | Good | Fair
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | The level as the request spells it.
levelCode :: Level -> Text
levelCode l = case l of
    VeryGood -> "very-good"
    Good -> "good"
    Fair -> "fair"

-- | The level in the words ILCD writes it.
levelName :: Level -> Text
levelName l = case l of
    VeryGood -> "Very good"
    Good -> "Good"
    Fair -> "Fair"

instance ToJSON Level where
    toJSON = toJSON . levelCode

instance FromJSON Level where
    parseJSON = coded "Level" levelCode

instance ToSchema Level where
    declareNamedSchema _ = pure (codeSchema "Level" levelCode)

{- | A score from 1 to 5, a real number as the profile's extension types it:
the overall rating is often the mean of the others, such as 2.25. Built by
'score' only.
-}
newtype Score = Score Double
    deriving (Eq, Show)

-- | The score, when it is from 1 to 5 (which leaves out a number that is not finite).
score :: Double -> Maybe Score
score n
    | n >= 1 && n <= 5 = Just (Score n)
    | otherwise = Nothing

-- | The score, as a number.
scoreValue :: Score -> Double
scoreValue (Score n) = n

instance ToJSON Score where
    toJSON = toJSON . scoreValue

instance FromJSON Score where
    parseJSON v = parseJSON v >>= maybe (fail "score: a number from 1 to 5") pure . score

instance ToSchema Score where
    declareNamedSchema _ = pure (NamedSchema (Just "Score") (mempty & type_ ?~ OpenApiNumber & minimum_ ?~ 1 & maximum_ ?~ 5))

-- | A person or an organisation, by name, and its email when given. Built by 'contact' only.
data Contact = Contact
    { ctName :: !Text
    , ctEmail :: !(Maybe Text)
    }
    deriving (Eq, Ord, Show, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Contact)

-- | A contact, when its name and its email, if given, say something.
contact :: Text -> Maybe Text -> Either Text Contact
contact name email
    | blank name = Left "contact: a name is required"
    | maybe False blank email = Left ("contact: the email of " <> name <> " is empty")
    | otherwise = Right (Contact name email)

-- | The name, never blank.
contactName :: Contact -> Text
contactName = ctName

-- | The email, when given, never blank.
contactEmail :: Contact -> Maybe Text
contactEmail = ctEmail

instance FromJSON Contact where
    parseJSON v = parseClosed v >>= \c -> either (fail . T.unpack) pure (contact (ctName c) (ctEmail c))

-- | The compliance systems a dataset can declare, each a source dataset of the ILCD data network.
data ComplianceSystem
    = ISO14040
    | ISO14044
    | EntryLevel
    | Footprint !EFVersion
    | SupportingData
    | Following !Rules
    deriving (Eq, Ord, Show)

-- | The systems a profile declares, each once.
complianceSystems :: Profile -> [ComplianceSystem]
complianceSystems profile = case profile of
    Supporting p -> [SupportingData, Footprint (spEf p)]
    Primary p -> [Footprint (ppEf p), ISO14040, ISO14044, EntryLevel, Following (ppRules p)]

-- | The review a profile carries: a primary dataset's.
reviewOf :: Profile -> Maybe Review
reviewOf profile = case profile of
    Supporting _ -> Nothing
    Primary p -> Just (ppReview p)

-- | The identifier the ILCD data network gives the system's source dataset, which its validator looks for.
systemSourceId :: ComplianceSystem -> Text
systemSourceId s = case s of
    ISO14040 -> "1ea48531-e397-4ca7-ac08-056e4fa11826"
    ISO14044 -> "1adb438d-4a8b-4919-885e-0a66da3c0f2a"
    EntryLevel -> "d92a1a12-2545-49e2-a585-55c259997756"
    Footprint EF20 -> "c2633e08-f120-4def-b761-a63acbd75d8c"
    Footprint EF30 -> "3f5b0b56-60e6-4df7-869d-a811830386d9"
    Footprint EF31 -> "0eb2b770-2cb1-43cf-9fbc-215df36fe9f0"
    Footprint EF40 -> "d6a16320-0d7e-4b53-8248-1a74413ec87a"
    SupportingData -> "2f8a3ebd-befc-4ea9-a6de-34bb6d426d2f"
    Following PEFMethod -> "779fb9ea-de54-4707-b7fc-6154661552b5"
    Following OEFMethod -> "cbeab91f-74a4-4b5a-84dc-69915a22dc71"
    Following PEFCRRequirements -> "909ae358-42e0-4365-8767-22b92c3229f4"
    Following OEFSRRequirements -> "cec792b1-58ce-4310-bc09-6612256633b8"

-- | The name the data network gives the system's source dataset.
systemSourceName :: ComplianceSystem -> Text
systemSourceName s = case s of
    ISO14040 -> "ISO 14040"
    ISO14044 -> "ISO 14044"
    EntryLevel -> "ILCD Data Network entry-level"
    Footprint v -> "Environmental Footprint " <> efCode v
    SupportingData -> "Environmental Footprint non-primary supporting data sets"
    Following PEFMethod -> "COM Recommendation (EU) 2021/2279 Annex I. PEF Method"
    Following OEFMethod -> "COM Recommendation (EU) 2021/2279 Annex III. OEF Method"
    Following PEFCRRequirements -> "COM Recommendation (EU) 2021/2279 Annex II Part A. Requirements to develop PEFCRs and perform PEF studies in compliance with an existing PEFCR"
    Following OEFSRRequirements -> "COM Recommendation (EU) 2021/2279 Annex IV Part A. Requirements to develop OEFSRs and perform OEF studies in compliance with an existing OEFSR"

-- | One of the values a closed vocabulary spells, read off its spelling function so the two cannot drift apart.
coded :: (Enum a, Bounded a) => String -> (a -> Text) -> Value -> Parser a
coded what code = withText what $ \t -> maybe (fail (what <> ": " <> T.unpack t <> " is not one of " <> T.unpack (T.intercalate ", " (map code [minBound .. maxBound])))) pure (codedBy code t)

-- | Nothing but spaces, or nothing at all.
blank :: Text -> Bool
blank = T.all isSpace

{- | Whether the Environmental Footprint takes a line's location: it reads the
location of a line as the region of an elementary flow, for regionalised
characterisation factors, and takes only the codes of its regionalisation
list (@EF_Regionalization_Locations_Reference.xml@ of the profile's
validation stylesheets), neither RER nor GLO among them. The location of a
supplier, which the engine writes on a line, is no such region.
-}
regionalisedLocation :: Text -> Bool
regionalisedLocation = (`S.member` regionalisationList)
  where
    regionalisationList :: S.Set Text
    regionalisationList =
        S.fromList
            [ "AD"
            , "AE"
            , "AF"
            , "AG"
            , "AI"
            , "AL"
            , "AM"
            , "AN"
            , "AO"
            , "AR"
            , "AS"
            , "AT"
            , "AU"
            , "AW"
            , "AZ"
            , "BA"
            , "BB"
            , "BD"
            , "BE"
            , "BF"
            , "BG"
            , "BH"
            , "BI"
            , "BJ"
            , "BL"
            , "BN"
            , "BO"
            , "BQ"
            , "BR"
            , "BS"
            , "BT"
            , "BW"
            , "BY"
            , "BZ"
            , "CA"
            , "CD"
            , "CF"
            , "CG"
            , "CH"
            , "CI"
            , "CL"
            , "CM"
            , "CN"
            , "CO"
            , "CR"
            , "CS"
            , "CU"
            , "CV"
            , "CW"
            , "CY"
            , "CZ"
            , "DE"
            , "DJ"
            , "DK"
            , "DM"
            , "DO"
            , "DZ"
            , "EC"
            , "EE"
            , "EG"
            , "EH"
            , "ER"
            , "ES"
            , "ES-ca"
            , "ET"
            , "FI"
            , "FJ"
            , "FK"
            , "FO"
            , "FR"
            , "GA"
            , "GAM"
            , "GB"
            , "GD"
            , "GE"
            , "GF"
            , "GG"
            , "GH"
            , "GI"
            , "GL"
            , "GM"
            , "GN"
            , "GP"
            , "GQ"
            , "GR"
            , "GT"
            , "GW"
            , "GY"
            , "HN"
            , "HR"
            , "HT"
            , "HU"
            , "ID"
            , "IE"
            , "IL"
            , "IM"
            , "IN"
            , "IQ"
            , "IR"
            , "IS"
            , "IT"
            , "JE"
            , "JM"
            , "JO"
            , "JP"
            , "KE"
            , "KG"
            , "KH"
            , "KM"
            , "KN"
            , "KP"
            , "KR"
            , "KW"
            , "KY"
            , "KZ"
            , "LA"
            , "LB"
            , "LC"
            , "LI"
            , "LK"
            , "LR"
            , "LS"
            , "LT"
            , "LU"
            , "LV"
            , "LY"
            , "MA"
            , "MC"
            , "MD"
            , "ME"
            , "MF"
            , "MG"
            , "MK"
            , "ML"
            , "MM"
            , "MN"
            , "MQ"
            , "MR"
            , "MS"
            , "MT"
            , "MU"
            , "MW"
            , "MX"
            , "MY"
            , "MZ"
            , "NA"
            , "NC"
            , "NE"
            , "NG"
            , "NI"
            , "NL"
            , "NO"
            , "NP"
            , "NZ"
            , "OM"
            , "OPT"
            , "PA"
            , "PE"
            , "PG"
            , "PH"
            , "PK"
            , "PL"
            , "PM"
            , "PR"
            , "PS"
            , "PT"
            , "PT-ma"
            , "PY"
            , "QA"
            , "RE"
            , "RO"
            , "RS"
            , "RU"
            , "RW"
            , "SA"
            , "SB"
            , "SD"
            , "SE"
            , "SG"
            , "SI"
            , "SK"
            , "SL"
            , "SM"
            , "SN"
            , "SO"
            , "SR"
            , "SS"
            , "ST"
            , "SV"
            , "SX"
            , "SY"
            , "SZ"
            , "TC"
            , "TD"
            , "TG"
            , "TH"
            , "TJ"
            , "TL"
            , "TM"
            , "TN"
            , "TO"
            , "TR"
            , "TT"
            , "TW"
            , "TZ"
            , "UA"
            , "UG"
            , "US"
            , "UY"
            , "UZ"
            , "VA"
            , "VC"
            , "VE"
            , "VG"
            , "VI"
            , "VN"
            , "VU"
            , "WS"
            , "YE"
            , "YT"
            , "ZA"
            , "ZM"
            , "ZW"
            ]
