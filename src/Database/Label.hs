{-# LANGUAGE OverloadedStrings #-}

{- | Labels a process may claim, such as organic farming, and what its own
inventory says against the claim.

Neither the name nor the inputs settle it alone. "Organic" also qualifies a
fertiliser, and a field named organic may buy mineral nitrogen; a natural
meadow receives nothing and claims nothing. So a label says which processes it
concerns, which words claim it, and what contradicts it.

What contradicts is whatever the label does not list as allowed, so a substance
nobody thought of shows up instead of passing for clean. A line contradicts by
being there, whatever its amount: a correction that sets a pesticide to zero
does not change how the field was farmed.
-}
module Database.Label (
    Label,
    labelName,
    parseLabel,
    readyLabels,
    Verdict (..),
    Claim (..),
    LabelReading (..),
    Evidence (..),
    labelVerdict,
) where

import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)
import Data.Csv (HasHeader (..), decode)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

import Builtin (builtinLabelContent, builtinLabelName, builtinLabels)
import SubstanceRegistry (CASNumber, Cas (..), casDefectText, readCas, validCas)
import Types (
    Activity (..),
    BioDirection (..),
    BioFlowDB,
    BiosphereFlow (..),
    Compartment (..),
    Exchange (..),
    Medium (..),
    TechFlowDB,
    TechRole (..),
    TechnosphereFlow (..),
    exchangeFlowId,
    exchangeIsReference,
    exchanges,
    nonPlainExchanges,
 )

{- | A text reduced to its words, each between two spaces of its own. "Copper,
ion" and "copper ion" are one value, and a text found inside another is found
at whole words: "inorganic" does not hold "organic".
-}
newtype Words = Words Text
    deriving (Eq, Ord, Show)

readWords :: Text -> Words
readWords = Words . T.concat . map (\w -> " " <> w <> " ") . T.words . T.map letterOrSpace . T.toCaseFold
  where
    letterOrSpace :: Char -> Char
    letterOrSpace c = if isAlphaNum c then c else ' '

opens :: Words -> Words -> Bool
opens (Words start) (Words text) = start `T.isPrefixOf` text

isWithin :: Words -> Words -> Bool
isWithin (Words part) (Words text) = part `T.isInfixOf` text

-- | The text without a phrase; what stood on each side of it stays apart.
without :: Words -> Words -> Words
without (Words phrase) (Words text) = Words (T.replace phrase "|" text)

-- | A label, as its table describes it. Only 'parseLabel' makes one.
data Label = Label
    { labelName :: !Text
    , lbConcerned :: !(NonEmpty Words)
    -- ^ How the resources open whose use makes a process one the label is about
    , lbClaims :: !(NonEmpty Words)
    , lbNotClaims :: ![Words]
    -- ^ Phrases that hold a claiming word and claim nothing
    , lbAllowedNames :: !(S.Set Words)
    , lbAllowedCas :: !(S.Set CASNumber)
    , lbExcludedPurchases :: ![Words]
    -- ^ How the products open whose purchase contradicts the label
    }
    deriving (Show)

-- | One row of a label's table.
data Row
    = ConcernedFlow !Words
    | ClaimWord !Words
    | NotAClaim !Words
    | AllowedEmission !Words !(Maybe CASNumber)
    | ExcludedPurchase !Words

{- | Read the table of a label, under the name given. Every malformed row is
refused with its line number.
-}
parseLabel :: Text -> BL.ByteString -> Either Text Label
parseLabel name csv = first ((name <> ": ") <>) $ do
    raw <- first T.pack (decode HasHeader csv)
    rows <- traverse parseRow (zip [2 :: Int ..] (V.toList raw))
    concerned <- atLeastOne "concerned-flow" [w | ConcernedFlow w <- rows]
    claiming <- atLeastOne "claim" [w | ClaimWord w <- rows]
    pure
        Label
            { labelName = name
            , lbConcerned = concerned
            , lbClaims = claiming
            , lbNotClaims = [w | NotAClaim w <- rows]
            , lbAllowedNames = S.fromList [w | AllowedEmission w _ <- rows]
            , lbAllowedCas = S.fromList [cas | AllowedEmission _ (Just cas) <- rows]
            , lbExcludedPurchases = [w | ExcludedPurchase w <- rows]
            }
  where
    atLeastOne :: Text -> [a] -> Either Text (NonEmpty a)
    atLeastOne kind = maybe (Left ("no " <> kind <> " row")) Right . nonEmpty

    parseRow :: (Int, (Text, Text, Text, Text)) -> Either Text Row
    parseRow (line, (kind, text, cas, _note)) = first (("line " <> T.pack (show line) <> ": ") <>) $ do
        phrase <- if T.any isAlphaNum text then Right (readWords text) else Left "the text holds no word"
        number <- case readCas cas of
            CasAbsent -> Right Nothing
            CasValid n -> Right (Just n)
            CasInvalid written defect -> Left (casDefectText written defect)
        case (kind, number) of
            ("allowed-emission", _) -> Right (AllowedEmission phrase number)
            (_, Just _) -> Left "only an allowed-emission row takes a CAS number"
            ("concerned-flow", Nothing) -> Right (ConcernedFlow phrase)
            ("claim", Nothing) -> Right (ClaimWord phrase)
            ("not-a-claim", Nothing) -> Right (NotAClaim phrase)
            ("excluded-purchase", Nothing) -> Right (ExcludedPurchase phrase)
            (other, Nothing) -> Left ("unknown kind '" <> other <> "' (concerned-flow|claim|not-a-claim|allowed-emission|excluded-purchase)")

-- | The labels the engine carries. 'BuiltinSpec' checks that they read.
readyLabels :: Either Text [Label]
readyLabels = traverse (\l -> parseLabel (builtinLabelName l) (builtinLabelContent l)) builtinLabels

-- | Where a process the label is about stands.
data Verdict = Verdict
    { vdClaim :: !Claim
    , vdReading :: !LabelReading
    }
    deriving (Eq, Show)

data Claim
    = NotClaimed
    | {- | By the name of the process, of its product, or of a resource it uses.
      Carries the concerned resources whose own name does not say it.
      -}
      Claimed ![Text]
    deriving (Eq, Show)

data LabelReading
    = {- | The process buys nothing: it is aggregated, and its emissions are
      those of its whole chain.
      -}
      Unreadable
    | NothingAgainst
    | Against !(NonEmpty Evidence)
    deriving (Eq, Show)

data Evidence
    = EmitsToSoil !Text
    | Buys !Text
    deriving (Eq, Show)

-- | What the lines of a process say of a label, or 'Nothing' when it is not about that process.
labelVerdict :: Label -> TechFlowDB -> BioFlowDB -> Activity -> Maybe Verdict
labelVerdict label techFlows bioFlows act = verdict <$> nonEmpty concerned
  where
    concerned :: [Text]
    concerned = nub [bfName f | (Resource, f) <- natureLines, any (`opens` readWords (bfName f)) (lbConcerned label)]

    natureLines :: [(BioDirection, BiosphereFlow)]
    natureLines = [(dir, f) | BiosphereExchange{bioFlowId = fid, bioDirection = dir} <- exchanges act, Just f <- [M.lookup fid bioFlows]]

    verdict :: NonEmpty Text -> Verdict
    verdict resources = Verdict (claimOf (NE.toList resources)) reading

    claimOf :: [Text] -> Claim
    claimOf resources
        | any (claims label) (resources <> names) = Claimed (filter (not . claims label) resources)
        | otherwise = NotClaimed

    names :: [Text]
    names = activityName act : productNames (filter exchangeIsReference (nonPlainExchanges act))

    reading :: LabelReading
    reading
        | null purchases = Unreadable
        | otherwise = maybe NothingAgainst Against (nonEmpty (nub (bought <> emitted)))

    purchases :: [Exchange]
    purchases = [ex | ex@TechnosphereExchange{techRole = Input} <- nonPlainExchanges act]

    bought, emitted :: [Evidence]
    bought = [Buys n | n <- productNames purchases, any (`opens` readWords n) (lbExcludedPurchases label)]
    emitted = [EmitsToSoil (bfName f) | (Emission, f) <- natureLines, (compartmentName <$> bfCompartment f) == Just Soil, not (allows label f)]

    productNames :: [Exchange] -> [Text]
    productNames = mapMaybe (fmap tfName . (`M.lookup` techFlows) . exchangeFlowId)

allows :: Label -> BiosphereFlow -> Bool
allows label flow =
    readWords (bfName flow) `S.member` lbAllowedNames label
        || maybe False (`S.member` lbAllowedCas label) (validCas (bfCAS flow))

claims :: Label -> Text -> Bool
claims label name = any (`isWithin` said) (lbClaims label)
  where
    said :: Words
    said = foldr without (readWords (wholeWords name)) (lbNotClaims label)

{- | A name without its last word when that word may be cut. SimaPro keeps 80
characters of a name, trailing spaces dropped afterwards, so "ryegrass,
August-April, organic" may have been "organic fertiliser 60 kg N".
-}
wholeWords :: Text -> Text
wholeWords name
    | T.length name >= 78 && T.length name <= 80 = T.dropWhileEnd isAlphaNum name
    | otherwise = name
