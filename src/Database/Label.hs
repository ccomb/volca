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
    Evidence (..),
    labelVerdict,
) where

import Control.Monad (zipWithM)
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)
import Data.Csv (HasHeader (..), decode)
import Data.List (nub, sortOn)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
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
    simaproNameLimit,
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

{- | The text without an end that begins one of the phrases, down to its first
letter: "ryegrass, organic fertil" ends on the beginning of "organic
fertiliser". The longest such end goes.
-}
withoutBeginning :: [Words] -> Words -> Words
withoutBeginning phrases (Words text) = Words (fromMaybe text (listToMaybe (sortOn T.length kept)))
  where
    kept :: [Text]
    kept = [before | Words phrase <- phrases, start <- drop 2 (T.inits phrase), Just before <- [T.stripSuffix start (T.stripEnd text)]]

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
    rows <- zipWithM parseRow [2 ..] (map V.toList (V.toList raw))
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

    parseRow :: Int -> [Text] -> Either Text Row
    parseRow line = first (("line " <> T.pack (show line) <> ": ") <>) . rowOf

    rowOf :: [Text] -> Either Text Row
    rowOf [kind, text, cas, _note] = do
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
    rowOf fields = Left ("expected 4 fields, got " <> T.pack (show (length fields)))

-- | The labels the engine carries. 'BuiltinSpec' checks that they read.
readyLabels :: Either Text [Label]
readyLabels = traverse (\l -> parseLabel (builtinLabelName l) (builtinLabelContent l)) builtinLabels

-- | Where a process the label is about stands.
data Verdict = Verdict
    { vdClaim :: !Claim
    , vdAgainst :: ![Evidence]
    -- ^ What its own lines hold against the label, whether it claims it or not
    }
    deriving (Eq, Show)

data Claim
    = NotClaimed
    | {- | By the name of the process, of its product, or of a resource it uses.
      Carries the concerned resources whose own name does not say it.
      -}
      Claimed ![Text]
    deriving (Eq, Show)

data Evidence
    = EmitsToSoil !Text
    | Buys !Text
    deriving (Eq, Show)

{- | What the lines of a process say of a label. 'Nothing' when the label is not
about that process, or when the process buys nothing: it is aggregated then, and
its emissions are those of its whole chain.
-}
labelVerdict :: Label -> TechFlowDB -> BioFlowDB -> Activity -> Maybe Verdict
labelVerdict label techFlows bioFlows act
    | null purchases || null concerned = Nothing
    | otherwise = Just Verdict{vdClaim = claim, vdAgainst = nub (bought <> emitted)}
  where
    concerned :: [Text]
    concerned = nub [bfName f | (Resource, f) <- natureLines, any (`opens` readWords (bfName f)) (lbConcerned label)]

    natureLines :: [(BioDirection, BiosphereFlow)]
    natureLines = [(dir, f) | BiosphereExchange{bioFlowId = fid, bioDirection = dir} <- exchanges act, Just f <- [M.lookup fid bioFlows]]

    claim :: Claim
    claim
        | any (claims label) (processWords label (activityName act) : map readWords (concerned <> products)) =
            Claimed (filter (not . claims label . readWords) concerned)
        | otherwise = NotClaimed

    products :: [Text]
    products = productNames (filter exchangeIsReference (nonPlainExchanges act))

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

claims :: Label -> Words -> Bool
claims label said = any (`isWithin` foldr without said (lbNotClaims label)) (lbClaims label)

{- | The words of a process name that are sure to be whole. SimaPro cuts the name
of a process, and the space it may end on is dropped afterwards: "ryegrass,
August-April, organic" may have been "organic fertiliser 60 kg N", so the end of
such a name claims nothing when more letters could make it say something else.
-}
processWords :: Label -> Text -> Words
processWords label name
    | maybeCut = withoutBeginning (lbNotClaims label <> NE.toList (lbClaims label)) (readWords name)
    | otherwise = readWords name
  where
    maybeCut :: Bool
    maybeCut = T.length name `elem` [simaproNameLimit - 1, simaproNameLimit] && T.any isAlphaNum (T.takeEnd 1 name)
