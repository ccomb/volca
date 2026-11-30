{-# LANGUAGE OverloadedStrings #-}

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
) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromRight)
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Builtin (builtinSimaProSubcompartments)
import Method.Types (Subcompartment (..))
import SimaPro.Parser (SimaProConfig (..), decodeBS, ensureUtf8, extractConfig, splitCSV)
import Types (Medium (..), parseMedium)

data SimaProSubstance = SimaProSubstance
    { ssName :: !Text
    , ssUnit :: !Text
    , ssCAS :: !(Maybe Text)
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
    Just tool | "SimaPro" `T.isPrefixOf` tool -> Right (SubstanceList (concat read') (concat unread))
    _ -> Left "its first line does not name SimaPro, which writes a substance list as {SimaPro <version>}"
  where
    ls :: [BS.ByteString]
    ls = map (BS8.dropWhileEnd (== '\r')) (BS8.lines (ensureUtf8 raw))
    cfg :: SimaProConfig
    cfg = extractConfig ls
    read' :: [[SimaProSubstance]]
    unread :: [[UnreadSection]]
    (read', unread) = unzip (map readSection (sections (dropWhile isHeaderOrBlank ls)))
    isHeaderOrBlank :: BS.ByteString -> Bool
    isHeaderOrBlank l = BS.null (BS8.strip l) || "{" `BS.isPrefixOf` BS8.strip l
    -- The units and quantities a SimaPro file declares are no substances, and nothing of the list is lost by passing over them.
    readSection :: Section -> ([SimaProSubstance], [UnreadSection])
    readSection (Section header rows)
        | Just medium <- mediumOf header = (mapMaybe (substance medium) rows, [])
        | header `elem` ["Units", "Quantities"] = ([], [])
        | otherwise = ([], [UnreadSection header (length rows)])
    substance :: Medium -> BS.ByteString -> Maybe SimaProSubstance
    substance medium row = case map (T.strip . decodeBS) (splitCSV (spDelimiter cfg) row) of
        name : unit : rest
            | not (T.null name) -> Just (SimaProSubstance name unit (find (not . T.null) (take 1 rest)) medium)
        _ -> Nothing

{- | Each section runs from its header line to its @End@; blank lines are no
rows.
-}
sections :: [BS.ByteString] -> [Section]
sections ls = case dropWhile (BS.null . BS8.strip) ls of
    [] -> []
    header : rest ->
        let (body, after) = break ((== "End") . BS8.strip) rest
         in Section (T.strip (decodeBS header)) (filter (not . BS.null . BS8.strip) body) : sections (drop 1 after)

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
parseSimaProSpelling raw = M.fromList <$> traverse row (drop 1 (filter (not . BS.null . BS8.strip) (map (BS8.dropWhileEnd (== '\r')) (BS8.lines (BL.toStrict raw)))))
  where
    row :: BS.ByteString -> Either Text ((Medium, Subcompartment), Text)
    row line = case map (T.strip . decodeBS) (splitCSV ',' line) of
        [medium, sub, spelt] -> (\m -> ((m, Subcompartment (T.toLower sub)), spelt)) <$> parseMedium medium
        cells -> Left ("a row of SimaPro's subcompartments holds " <> T.pack (show (length cells)) <> " columns, not 3: " <> decodeBS line)

{- | The table the binary carries. 'SimaProSubstancesSpec' reads it, so a
broken row fails a test rather than leave every flow under its source name.
-}
shippedSimaProSpelling :: M.Map (Medium, Subcompartment) Text
shippedSimaProSpelling = fromRight M.empty (parseSimaProSpelling builtinSimaProSubcompartments)
