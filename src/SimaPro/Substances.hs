{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | The substance list SimaPro exports: a SimaPro CSV made of the sections a
database file ends with (« Raw materials », « Airborne emissions », …), each
row a substance's name, unit, CAS number and comment. The section says the
medium; no subcompartment is written, since SimaPro lets a substance be
written at any subcompartment of its compartment.
-}
module SimaPro.Substances (
    SimaProSubstance (..),
    SubstanceList (..),
    UnreadSection (..),
    parseSimaProSubstances,
    parseSimaProSpelling,
    shippedSimaProSpelling,
    simaProPlace,
) where

import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromRight)
import Data.Indexing (uniqueIndex)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

import Builtin (builtinSimaProSubcompartments)
import Method.Mapping (flowMediumSub)
import Method.Types (CompartmentMap, Subcompartment (..))
import SimaPro.Parser (SimaProConfig (..), decodeBS, ensureUtf8, extractConfig, splitCSV, stripBytes)
import SubstanceRegistry (Cas, readCas)
import Types (BiosphereFlow, Compartment (..), Medium (..), mediumText, parseMedium)

data SimaProSubstance = SimaProSubstance
    { ssName :: !Text
    , ssUnit :: !Text
    , ssCAS :: !Cas
    , ssMedium :: !Medium
    }
    deriving (Show, Eq)

-- | A section of the file whose rows are no substance the flow model has a medium for.
data UnreadSection = UnreadSection
    { usHeader :: !Text
    , usRows :: !Int
    }
    deriving (Show, Eq)

data SubstanceList = SubstanceList
    { slSubstances :: ![SimaProSubstance]
    , slUnread :: ![UnreadSection]
    }
    deriving (Show, Eq)

-- | One section of the file: its header line and its rows.
data Section = Section !Text ![BS.ByteString]

{- | Read a substance list, refused when SimaPro did not write it (its first
line names the tool that wrote the file).
-}
parseSimaProSubstances :: BS.ByteString -> Either Text SubstanceList
parseSimaProSubstances raw = case spTool cfg of
    Just tool | "SimaPro" `T.isPrefixOf` tool -> do
        (read', unread) <- unzip <$> traverse readSection (sections (dropWhile isHeaderOrBlank ls))
        -- Counted by section name: a whole database names a "Process" section per process.
        pure (SubstanceList (concat read') [UnreadSection header n | (header, n) <- M.toList (M.fromListWith (+) [(usHeader u, usRows u) | u <- concat unread])])
    _ -> Left "its first line does not name SimaPro, which writes a substance list as {SimaPro <version>}"
  where
    ls :: [BS.ByteString]
    ls = map (BS8.dropWhileEnd (== '\r')) (BS8.lines (ensureUtf8 raw))
    cfg :: SimaProConfig
    cfg = extractConfig ls
    isHeaderOrBlank :: BS.ByteString -> Bool
    isHeaderOrBlank l = BS.null (stripBytes l) || "{" `BS.isPrefixOf` stripBytes l
    -- The units and quantities a SimaPro file declares are no substances, and nothing of the list is lost by passing over them.
    readSection :: Section -> Either Text ([SimaProSubstance], [UnreadSection])
    readSection (Section header rows)
        | Just medium <- mediumOf header = (,[]) <$> traverse (substance header medium) rows
        | header `elem` ["Units", "Quantities"] = Right ([], [])
        | otherwise = Right ([], [UnreadSection header (length rows)])
    -- A row left out here would leave its flows under their source names, and a separator other than the header's would leave out all of them.
    substance :: Text -> Medium -> BS.ByteString -> Either Text SimaProSubstance
    substance header medium row = case map (decodeBS . stripBytes) (splitCSV (spDelimiter cfg) row) of
        name : unit : rest
            | not (T.null name) -> Right (SimaProSubstance name unit (foldMap readCas (take 1 rest)) medium)
        _ -> Left ("a row of its section \"" <> header <> "\" gives no name and unit, split on the separator its header names (" <> T.singleton (spDelimiter cfg) <> "): " <> decodeBS row)

{- | Each section runs from its header line to its @End@; blank lines are no
rows.
-}
sections :: [BS.ByteString] -> [Section]
sections ls = case dropWhile (BS.null . stripBytes) ls of
    [] -> []
    header : rest ->
        let (body, after) = break ((== "End") . stripBytes) rest
         in Section (T.strip (decodeBS header)) (filter (not . BS.null . stripBytes) body) : sections (drop 1 after)

-- | The medium each section of a substance list files its substances under.
mediumOf :: Text -> Maybe Medium
mediumOf header =
    lookup
        header
        [ ("Raw materials", NaturalResource)
        , ("Airborne emissions", Air)
        , ("Waterborne emissions", Water)
        , ("Emissions to soil", Soil)
        , ("Final waste flows", Waste)
        , ("Social issues", Social)
        , ("Economic issues", Economic)
        , ("Non material emissions", Immaterial)
        ]

{- | SimaPro's word for each place, keyed by the place as the compartment
table makes it canonical; an empty word means SimaPro writes no
subcompartment. A place with no row has no word in SimaPro.
-}
parseSimaProSpelling :: BL.ByteString -> Either Text (M.Map (Medium, Subcompartment) Text)
parseSimaProSpelling raw = traverse row (drop 1 (filter (not . BS.null . stripBytes) (map (BS8.dropWhileEnd (== '\r')) (BS8.lines (BL.toStrict raw))))) >>= first twice . uniqueIndex
  where
    twice :: NonEmpty (Medium, Subcompartment) -> Text
    twice places = "SimaPro's subcompartments give two words for " <> T.intercalate "; " [mediumText m <> ", " <> s | (m, Subcompartment s) <- NE.toList places]
    row :: BS.ByteString -> Either Text ((Medium, Subcompartment), Text)
    row line = case map (T.strip . decodeBS) (splitCSV ',' line) of
        [medium, sub, spelt] -> (\m -> ((m, Subcompartment (T.toLower sub)), spelt)) <$> parseMedium medium
        cells -> Left ("a row of SimaPro's subcompartments holds " <> T.pack (show (length cells)) <> " columns, not 3: " <> decodeBS line)

{- | The table the binary carries. 'SimaProSubstancesSpec' reads it, so a
broken row fails a test rather than leave every flow under its source name.
-}
shippedSimaProSpelling :: M.Map (Medium, Subcompartment) Text
shippedSimaProSpelling = fromRight M.empty (parseSimaProSpelling builtinSimaProSubcompartments)

{- | A flow's place as SimaPro writes it: its medium as the compartment table
reads it, and SimaPro's word for its subcompartment there, an empty word
meaning none. Nothing where SimaPro has no word for the place.
-}
simaProPlace :: M.Map (Medium, Subcompartment) Text -> CompartmentMap -> BiosphereFlow -> Maybe Compartment
simaProPlace spelling cmap flow = case flowMediumSub cmap flow of
    (Just medium, sub) -> (\spelt -> Compartment medium (if T.null spelt then Nothing else Just spelt)) <$> M.lookup (medium, sub) spelling
    (Nothing, _) -> Nothing
