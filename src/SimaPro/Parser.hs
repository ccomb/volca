{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- | SimaPro CSV Parser for volca
Parses SimaPro CSV exports (like Agribalyse) into volca data structures
-}
module SimaPro.Parser (
    parseSimaProCSV,
    SimaProFile (..),
    exportStamp,
    exportWarnings,
    extractConfig,
    SimaProConfig (..),
    ProcessBlock (..),
    ProductRow (..),
    TechExchangeRow (..),
    BioExchangeRow (..),
    GlobalParams (..),
    ParamLevel (..),
    ParamRow (..),
    emptyProcessBlock,
    fallbackAmounts,
    rowSpread,
    buildParamEnv,
    StatedDate (..),
    DateNote (..),
    readStatedDate,
    dateWarnings,
    dropAmbiguousNativeIds,
    generateActivityUUID,
    generateFlowUUID,
    generateUnitUUID,
    canonicalRow,
    canonicalFactor,
    unitDeclarations,
    workerRanges,
    normalizeSimaProCompartment,
    indexFlows,
    techFlowInUnit,
    bioFlowInUnit,
    extractLocation,
    productNamed,
    Located (..),
    NameReading (..),

    -- * Shared utilities (used by Method.ParserSimaPro)
    defaultConfig,
    simaproNamespace,
    ensureUtf8,
    splitCSV,
    parseAmount,
    readAmountCell,
    parseProductRow,
    ProductSection (..),
    parseTechRow,
    parseBioRow,
    parsePedigreePrefix,
    isMetadataKey,
    decodeBS,
    stripBytes,
) where

import Amount (readAmount)
import Control.Applicative ((<|>))
import Control.Concurrent.Async (mapConcurrently)
import Control.DeepSeq (NFData, force, ($!!))
import Control.Exception (evaluate)
import Control.Monad (foldM, forM_, mfilter, (<=<))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlpha, isAlphaNum, isDigit, toLower)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Csv as Csv
import Data.Either (fromRight)
import Data.Functor ((<&>))
import Data.List (dropWhileEnd, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time (Day, TimeOfDay, defaultTimeLocale, diffUTCTime, fromGregorian, getCurrentTime, parseTimeM)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUID5
import qualified Data.Vector as V
import Data.Word (Word8)
import qualified Expr
import GHC.Conc (getNumCapabilities)
import GHC.Generics (Generic)
import Geographies (shippedPlaces)
import Progress (ProgressLevel (..), reportColdLoad, reportProgress)
import SubstanceRegistry (Cas (..), NormName (..), casBindings, readCas, statedCas, validCas)
import SynonymDB (normalizeName)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Types
import qualified UnitConversion

-- ============================================================================
-- Configuration Types
-- ============================================================================

-- | SimaPro file configuration extracted from header
data SimaProConfig = SimaProConfig
    { spTool :: !(Maybe Text) -- The banner, the tool that wrote the file ("SimaPro 9.6.0.1")
    , spFormatVersion :: !(Maybe Text) -- CSV Format version
    , spExportDate :: !(Maybe Text) -- As written: it reads in a format declared further down
    , spExportTime :: !(Maybe Text)
    , spProject :: !(Maybe Text)
    , spFileType :: !Text -- "processes", "methods", "product stages"
    , spDelimiter :: !Char -- CSV delimiter (';', ',', '\t')
    , spDecimal :: !Char -- Decimal separator (',' or '.')
    , spDateFormat :: !Text -- Short date format, where "/" stands for the date separator
    , spDateSeparator :: !Char
    }
    deriving (Show, Eq, Generic)

instance NFData SimaProConfig

-- | Default configuration (semicolon delimiter, comma decimal)
defaultConfig :: SimaProConfig
defaultConfig =
    SimaProConfig
        { spTool = Nothing
        , spFormatVersion = Nothing
        , spExportDate = Nothing
        , spExportTime = Nothing
        , spProject = Nothing
        , spFileType = "processes"
        , spDelimiter = ';'
        , spDecimal = ','
        , spDateFormat = "dd/MM/yyyy"
        , spDateSeparator = '/'
        }

-- ============================================================================
-- Intermediate Row Types
-- ============================================================================

-- | Product row (reference output)
data ProductRow = ProductRow
    { prName :: !Text
    , prUnit :: !Text
    , prAmount :: !Double
    , prAmountRaw :: !Text
    , prAllocation :: !Double
    , prAllocRaw :: !Text
    , prWasteType :: !Text
    , prCategory :: !Text
    , prComment :: !Text
    }
    deriving (Show, Eq, Generic)

instance NFData ProductRow

-- | Technosphere exchange row (inputs from other processes)
data TechExchangeRow = TechExchangeRow
    { terName :: !Text
    , terUnit :: !Text
    , terAmount :: !Double
    , terAmountRaw :: !Text
    , terSpread :: ![Text] -- the distribution's cells: its kind, deviation, lowest and highest value
    , terComment :: !Text
    }
    deriving (Show, Eq, Generic)

instance NFData TechExchangeRow

-- | Biosphere exchange row (emissions/resources)
data BioExchangeRow = BioExchangeRow
    { berName :: !Text
    , berCompartment :: !Text
    , berUnit :: !Text
    , berAmount :: !Double
    , berAmountRaw :: !Text
    , berSpread :: ![Text] -- as on a technosphere row
    , berComment :: !Text
    }
    deriving (Show, Eq, Generic)

instance NFData BioExchangeRow

-- ============================================================================
-- Process Block Accumulator
-- ============================================================================

-- | Accumulated data for a single process block
data ProcessBlock = ProcessBlock
    { pbIdentifier :: !Text
    , pbName :: !Text
    , pbCategoryType :: !Text
    , pbType :: !Text -- "Unit process" or "System"
    , pbLocation :: !Text
    , pbComment :: !Text
    , pbDocRows :: ![DocSection] -- One per row of a documentation field, rendered, reversed
    , pbDate :: !StatedDate
    , pbProducts :: ![ProductRow]
    , pbAvoidedProducts :: ![ProductRow]
    , pbMaterials :: ![TechExchangeRow]
    , pbElectricity :: ![TechExchangeRow]
    , pbWasteToTreatment :: ![TechExchangeRow]
    , pbResources :: ![BioExchangeRow]
    , pbEmissionsAir :: ![BioExchangeRow]
    , pbEmissionsWater :: ![BioExchangeRow]
    , pbEmissionsSoil :: ![BioExchangeRow]
    , pbFinalWaste :: ![BioExchangeRow]
    , pbNonMaterial :: ![BioExchangeRow]
    , pbInputParams :: ![ParamRow]
    , pbCalcParams :: ![ParamRow]
    , pbOpening :: !BlockOpening
    }
    deriving (Show, Eq, Generic)

instance NFData ProcessBlock

-- | What line a block opened on: the @Process@ line SimaPro writes, or a @Process name@ with none above it.
data BlockOpening = ProcessLine | ProcessNameOnly
    deriving (Show, Eq, Generic)

instance NFData BlockOpening

-- | Empty process block
emptyProcessBlock :: ProcessBlock
emptyProcessBlock =
    ProcessBlock
        { pbIdentifier = ""
        , pbName = ""
        , pbCategoryType = ""
        , pbType = ""
        , pbLocation = ""
        , pbComment = ""
        , pbDocRows = []
        , pbDate = DateBlank
        , pbProducts = []
        , pbAvoidedProducts = []
        , pbMaterials = []
        , pbElectricity = []
        , pbWasteToTreatment = []
        , pbResources = []
        , pbEmissionsAir = []
        , pbEmissionsWater = []
        , pbEmissionsSoil = []
        , pbFinalWaste = []
        , pbNonMaterial = []
        , pbInputParams = []
        , pbCalcParams = []
        , pbOpening = ProcessLine
        }

-- ============================================================================
-- Parser State Machine
-- ============================================================================

{- | A section of the process block being read. Each one owns one list of
'ProcessBlock', and 'addRowToBlock' is the only thing that reads it.
-}
data BlockSection
    = SecProducts
    | SecWasteTreatment
    | SecAvoidedProducts
    | SecMaterials
    | SecElectricity
    | SecWasteToTreatment
    | SecResources
    | SecEmissionsAir
    | SecEmissionsWater
    | SecEmissionsSoil
    | SecFinalWaste
    | SecNonMaterial
    | SecInputParams
    | SecCalcParams
    deriving (Show, Eq)

{- | A section of the file rather than of a block: the four parameter tables in
scope for every process it declares, and the trailing @name;unit;cas;comment@
substance registry. Each one owns one field of 'ParseAcc'.
-}
data FileSection
    = SecDbInputParams
    | SecDbCalcParams
    | SecProjInputParams
    | SecProjCalcParams
    | SecSubstanceRegistry
    deriving (Show, Eq)

{- | What a recognised section header opens.

The split is what keeps the two functions that route a row from wildcarding
over each other's half: a block section can only reach 'addRowToBlock', a file
section can only reach the accumulator, and neither match has anything left to
cover. 'SecIgnored' is a header read on purpose and dropped; it still opens a
section, so the rows under it are swallowed rather than read as metadata.
-}
data SectionType
    = InBlock BlockSection
    | FileLevel FileSection
    | SecIgnored
    deriving (Show, Eq)

-- | The trailing blocks that document what the processes name.
data LibraryKind = SystemDescriptionBlock | LiteratureReferenceBlock
    deriving (Show, Eq)

-- | Parser state
data ParseState
    = InHeader
    | InProcessMeta !BS.ByteString -- Current metadata key being read
    | InSection !SectionType
    | -- | In a trailing documentation block, with the field whose value comes next.
      InLibraryBlock !LibraryKind !(Maybe BS.ByteString)
    | BetweenBlocks
    deriving (Show, Eq)

-- | Parse state accumulator

{- | What a fold does with a block when its @End@ line closes it, and the only
difference between the file's two passes.

The format lets a file declare parameters that every block is evaluated in, and
lets it declare them anywhere, so no block can be converted before the last line
has been read. Reading the file twice is what lets a block be converted where it
closes: the first pass keeps no block at all and answers only what is file-wide,
the second converts each block and drops it. Holding every block until the end
is what reading once costs, and it is most of what a large file costs.
-}
data BlockSink
    = -- | First pass: the block is not even read, let alone kept.
      CollectGlobals
    | -- | Second pass: the block becomes an activity where it closes.
      Convert !UnitConversion.UnitConfig !GlobalParams

data ParseAcc = ParseAcc
    { paConfig :: !SimaProConfig
    , paSink :: !BlockSink
    , paState :: !ParseState
    , paInProcess :: !Bool -- inside a Process…End pair (vs the file trailer)
    , paCurrentBlock :: !ProcessBlock
    , paActivities :: ![Activity] -- reversed; file order is restored per worker
    , paTechFlows :: !(M.Map FlowInUnit TechnosphereFlow)
    , paBioFlows :: !(M.Map FlowInUnit BiosphereFlow)
    , paUnits :: !(M.Map UUID.UUID Unit)
    , paFallbacks :: ![(Text, Text, Double)] -- reversed, as the activities are
    , paDateNotes :: ![DateNote] -- reversed
    , paNameOnlyBlocks :: ![Text] -- blocks with no Process line, by 'blockLabel', reversed
    , paUnreadableSpreads :: ![UnreadableSpread] -- reversed
    , paLineNum :: !Int
    , paDbInputParams :: ![ParamRow]
    , paDbCalcParams :: ![ParamRow]
    , paProjInputParams :: ![ParamRow]
    , paProjCalcParams :: ![ParamRow]
    , paSubstanceCAS :: ![(Text, Text)] -- (name, CAS) from the trailer registry
    , paLibraryFields :: ![DocSection] -- the documentation block being read, reversed
    , paSystems :: ![LibraryDocument] -- reversed
    , paLiterature :: ![LibraryDocument] -- reversed
    }

{- | A flow and the unit it is written in, which is what a worker keeps one
record per rather than one per exchange row.

The pair and not the flow alone: a file that writes one flow in two units must
still reach 'indexFlows' as two records, because refusing that is 'indexFlows''
job and this is only meant to stop the same record being built a million times.
The flow comes first in the order, as it did when this was a pair: the records
reach 'indexFlows' sorted by flow identifier, and that, not the order of the
file, is what decides which conflict its refusal names.
-}
data FlowInUnit = FlowInUnit
    { fiuFlow :: !UUID.UUID
    , fiuUnit :: !UUID.UUID
    }
    deriving (Eq, Ord, Generic)

instance NFData FlowInUnit

-- | The one identity of each kind of flow: its identifier, in the unit it is written in.
techFlowInUnit :: TechnosphereFlow -> FlowInUnit
techFlowInUnit f = FlowInUnit{fiuFlow = tfId f, fiuUnit = tfUnitId f}

bioFlowInUnit :: BiosphereFlow -> FlowInUnit
bioFlowInUnit f = FlowInUnit{fiuFlow = bfId f, fiuUnit = bfUnitId f}

-- ============================================================================
-- Global parameter bundle
-- ============================================================================

{- | Parameters declared outside any single process block – database- and
project-level Input/Calculated params – threaded into every block's evaluation
environment. The 'Monoid' instance merges the params each parallel worker
collected from its own chunk.
-}
data GlobalParams = GlobalParams
    { gpDbInput :: ![ParamRow]
    , gpDbCalc :: ![ParamRow]
    , gpProjInput :: ![ParamRow]
    , gpProjCalc :: ![ParamRow]
    }
    deriving (Show, Eq, Generic)

instance NFData GlobalParams

-- | A parameter line: the name, the value or formula as written, what its comment says, the spread of an input, and its unit where the format states one.
data ParamRow = ParamRow
    { parName :: !Text
    , parValue :: !Text
    , parComment :: !Text
    , parUncertainty :: !(Maybe Uncertainty)
    , parUnit :: !(Maybe Text)
    }
    deriving (Show, Eq, Generic)

instance NFData ParamRow

-- | The parameters one level of a file defines: the database, the project or a process.
data ParamLevel = ParamLevel
    { levelInputs :: ![ParamRow]
    , levelCalculated :: ![ParamRow]
    }

instance Semigroup GlobalParams where
    GlobalParams a1 b1 c1 d1 <> GlobalParams a2 b2 c2 d2 =
        GlobalParams (a1 <> a2) (b1 <> b2) (c1 <> c2) (d1 <> d2)

instance Monoid GlobalParams where
    mempty = GlobalParams [] [] [] []

{- | What the first pass over a range answers: the parameters every block in the
file is evaluated in, and the substance registry every flow draws its CAS from.
Kilobytes, whatever the file's size.
-}
data FileGlobals = FileGlobals
    { fgParams :: !GlobalParams
    , fgSubstanceCAS :: ![(Text, Text)]
    , fgSystems :: ![LibraryDocument]
    , fgLiterature :: ![LibraryDocument]
    }
    deriving (Show, Eq, Generic)

instance NFData FileGlobals

instance Semigroup FileGlobals where
    FileGlobals p1 c1 s1 l1 <> FileGlobals p2 c2 s2 l2 = FileGlobals (p1 <> p2) (c1 <> c2) (s1 <> s2) (l1 <> l2)

instance Monoid FileGlobals where
    mempty = FileGlobals mempty [] [] []

{- | What the second pass over a range yields: the activities its blocks became
and the flows they name, already one record per flow rather than one per row.
-}
data WorkerResult = WorkerResult
    { wrActivities :: ![Activity]
    , wrTechFlows :: !(M.Map FlowInUnit TechnosphereFlow)
    , wrBioFlows :: !(M.Map FlowInUnit BiosphereFlow)
    , wrUnits :: !(M.Map UUID.UUID Unit)
    , wrFallbacks :: ![(Text, Text, Double)]
    , wrDateNotes :: ![DateNote]
    , wrNameOnlyBlocks :: ![Text]
    , wrUnreadableSpreads :: ![UnreadableSpread]
    }
    deriving (Generic)

instance NFData WorkerResult

-- ============================================================================
-- Header Parsing
-- ============================================================================

-- | Parse a header line like "{key: value}" or "{value}"
parseHeaderLine :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
parseHeaderLine line
    | BS8.isPrefixOf "{" line && BS8.isSuffixOf "}" line =
        let content = BS.dropEnd 1 (BS.drop 1 line)
         in case BS8.breakSubstring ": " content of
                (key, rest) | not (BS.null rest) -> Just (stripBytes key, stripBytes (BS.drop 2 rest))
                _ -> Just (stripBytes content, "")
    | otherwise = Nothing

-- | Update config from header line (takes ByteString, stores Text)
updateConfigFromHeader :: SimaProConfig -> BS.ByteString -> BS.ByteString -> SimaProConfig
updateConfigFromHeader cfg key value = case BS8.map toLower key of
    "csv format version" -> cfg{spFormatVersion = stated}
    "date" -> cfg{spExportDate = stated}
    "time" -> cfg{spExportTime = stated}
    "project" -> cfg{spProject = stated}
    "processes" -> cfg{spFileType = "processes"}
    "methods" -> cfg{spFileType = "methods"}
    "product stages" -> cfg{spFileType = "product stages"}
    "csv separator" -> cfg{spDelimiter = parseDelimiter value}
    "decimal separator" -> cfg{spDecimal = maybe ',' fst (BS8.uncons value)}
    "short date format" -> cfg{spDateFormat = localDecodeBS value}
    "date separator" -> cfg{spDateSeparator = maybe '/' fst (BS8.uncons value)}
    _ -> cfg
  where
    stated = nonEmptyText (localDecodeBS value)
    localDecodeBS = TE.decodeUtf8With TEE.lenientDecode
    parseDelimiter v
        | v == "Semicolon" = ';'
        | v == "Comma" = ','
        | v == "Tab" = '\t'
        | otherwise = ';'

-- ============================================================================
-- Section Detection
-- ============================================================================

-- | Detect section type from line (ByteString)
detectSection :: BS.ByteString -> Maybe SectionType
detectSection line = case stripBytes line of
    "Products" -> Just (InBlock SecProducts)
    "Waste treatment" -> Just (InBlock SecWasteTreatment)
    "Avoided products" -> Just (InBlock SecAvoidedProducts)
    "Materials/fuels" -> Just (InBlock SecMaterials)
    "Electricity/heat" -> Just (InBlock SecElectricity)
    "Waste to treatment" -> Just (InBlock SecWasteToTreatment)
    "Resources" -> Just (InBlock SecResources)
    "Emissions to air" -> Just (InBlock SecEmissionsAir)
    "Emissions to water" -> Just (InBlock SecEmissionsWater)
    "Emissions to soil" -> Just (InBlock SecEmissionsSoil)
    "Final waste flows" -> Just (InBlock SecFinalWaste)
    "Input parameters" -> Just (InBlock SecInputParams)
    "Calculated parameters" -> Just (InBlock SecCalcParams)
    "Database Input parameters" -> Just (FileLevel SecDbInputParams)
    "Database Calculated parameters" -> Just (FileLevel SecDbCalcParams)
    "Project Input parameters" -> Just (FileLevel SecProjInputParams)
    "Project Calculated parameters" -> Just (FileLevel SecProjCalcParams)
    "Non material emissions" -> Just (InBlock SecNonMaterial)
    "Social issues" -> Just SecIgnored
    "Economic issues" -> Just SecIgnored
    _ -> Nothing

{- | Classify a section header, resolving the two names a SimaPro file reuses
for both a process section and a trailing substance-registry block. Inside a
@Process@…@End@ pair the process meaning wins; in the file trailer (no open
process) @Emissions to soil@ – and the registry-only @Raw materials@ /
@Airborne emissions@ / @Waterborne emissions@ – introduce the substance
registry, a @name;unit;cas;comment@ list of every substance with its CAS.
The trailer's @Final waste flows@ block collides too but is deliberately left
to its process-section reading: every one of its rows leaves the CAS column
blank, so it has nothing to contribute to the registry (and its productless
block is discarded as before).
-}
classifyHeader :: Bool -> BS.ByteString -> Maybe SectionType
classifyHeader inProcess line
    | not inProcess, stripBytes line `elem` registryHeaders = Just (FileLevel SecSubstanceRegistry)
    | otherwise = detectSection line
  where
    registryHeaders =
        ["Raw materials", "Airborne emissions", "Waterborne emissions", "Emissions to soil", "Non material emissions"]

-- | Known metadata keys in process block (ByteString)
isMetadataKey :: BS.ByteString -> Bool
isMetadataKey key =
    key
        `elem` [ "Category type"
               , "Process identifier"
               , "Type"
               , "Process name"
               , "Status"
               , "Time period"
               , "Geography"
               , "Technology"
               , "Representativeness"
               , "Multiple output allocation"
               , "Waste treatment allocation"
               , "Substitution allocation"
               , "Cut off rules"
               , "Capital goods"
               , "Boundary with nature"
               , "Infrastructure"
               , "Date"
               , "Record"
               , "Generator"
               , "External documents"
               , "Literature references"
               , "Collection method"
               , "Data treatment"
               , "Verification"
               , "Comment"
               , "Allocation rules"
               , "System description"
               , "PlatformId"
               ]

-- ============================================================================
-- Row Parsing (ByteString based, decode to Text only when storing)
-- ============================================================================

-- | Decode ByteString to Text (lenient UTF-8)
decodeBS :: BS.ByteString -> Text
decodeBS = TE.decodeUtf8With TEE.lenientDecode
{-# INLINE decodeBS #-}

{- | A cell without the spaces, tabs and line ends around it, ASCII ones only.
The file is UTF-8 by the time it is read ('ensureUtf8'), and 'BS8.strip' takes
byte A0 for a space, which ends a no-break space (C2 A0), an @à@ (C3 A0) and
other characters: a name ending in one lost that byte and came back ending in
an invalid character, another name.
-}
stripBytes :: BS.ByteString -> BS.ByteString
stripBytes = BS.dropWhileEnd asciiSpace . BS.dropWhile asciiSpace
  where
    asciiSpace :: Word8 -> Bool
    asciiSpace w = w == 32 || (w >= 9 && w <= 13)

{- | Read a plain decimal cell, with the file's decimal separator. 0 when the
cell holds anything else.

The whole cell has to be the number. Reading it up to the first character that
is not part of one used to turn @0,45+0,247+,067@ into 0.45 – a number of the
right order of magnitude, wrong by a third, indistinguishable from a real one
downstream. An amount cell that is not a literal is an expression, and
'resolveAmount' evaluates it; one that is neither is surfaced by
'fallbackAmounts' rather than approximated here.
-}
parseAmount :: Char -> BS.ByteString -> Double
parseAmount decimalSep = fromMaybe 0.0 . readAmountCell decimalSep

-- | Read a plain decimal cell, with the file's decimal separator, or nothing when it holds anything else.
readAmountCell :: Char -> BS.ByteString -> Maybe Double
readAmountCell decimalSep bs = readAmount (decodeBS normalized)
  where
    normalized
        | decimalSep == ',' = BS8.map (\c -> if c == ',' then '.' else c) bs
        | otherwise = bs

-- | Split a CSV line by delimiter, respecting RFC 4180 quoted fields.
splitCSV :: Char -> BS.ByteString -> [BS.ByteString]
splitCSV delim bs =
    -- 'BS8.lines' leaves the CR of a CRLF terminator on the line. A lone
    -- trailing CR makes cassava's incremental parser wait for the LF of a
    -- CRLF and fail with "not enough input" at end of line (observably, its
    -- success even varies with the optimization level), silently degrading
    -- every CRLF row to the naive split below – which tears quoted fields
    -- apart. Strip it before parsing: it is line-terminator residue, never
    -- field data.
    let clean = BS8.dropWhileEnd (== '\r') bs
        opts =
            Csv.defaultDecodeOptions
                { Csv.decDelimiter = fromIntegral (fromEnum delim)
                }
     in case Csv.decodeWith opts Csv.NoHeader (BL.fromStrict clean) of
            Right rows | Just (row, _) <- V.uncons rows -> V.toList row
            _ -> BS8.split delim clean -- fallback to naive on parse error

{- | Parse a parameter line. An input parameter's comment follows its value
and five columns of uncertainty and visibility; a calculated one's follows its
formula. A pedigree matrix opening the comment is no part of what it says.
-}
parseParamRow :: SimaProConfig -> ParamKind -> BS.ByteString -> Maybe ParamRow
parseParamRow cfg kind line =
    case splitCSV (spDelimiter cfg) line of
        (name : value : rest) ->
            let n = decodeBS (stripBytes name)
                cell = Expr.normalizeExpr (spDecimal cfg) . decodeBS . stripBytes
                comment = case kind of
                    InputParam -> drop 5 rest
                    CalculatedParam -> rest
             in if T.null n
                    then Nothing
                    else
                        Just
                            ParamRow
                                { parName = n
                                , parValue = cell value
                                , parComment = fromMaybe "" (nonEmptyText =<< snd (parsePedigreePrefix (joinComment comment)))
                                , parUncertainty = case kind of
                                    InputParam -> (`spread` map cell rest) =<< readAmount (cell value)
                                    CalculatedParam -> Nothing
                                , parUnit = Nothing
                                }
        _ -> Nothing

{- | The distribution an input parameter's columns state around its value: the
lognormal's cell is the squared geometric standard deviation, the normal's
twice the standard deviation.
-}
spread :: Double -> [Text] -> Maybe Uncertainty
spread value = spreading <=< fromRight Nothing . statedSpread value

{- | What a row's distribution cells state around its value: nothing (no
cells, @Undefined@, or numbers that spread nothing), a distribution, or why
the cells do not read, which a parameter drops and an exchange reports.
-}
statedSpread :: Double -> [Text] -> Either Text (Maybe Uncertainty)
statedSpread value cells = case cells of
    [] -> Right Nothing
    "" : _ -> Right Nothing
    "Undefined" : _ -> Right Nothing
    kind : deviation : low : high : _ -> case kind of
        "Lognormal" -> stated (Lognormal value . sqrt <$> number deviation)
        "Normal" -> stated (Normal value . (/ 2) <$> number deviation)
        "Triangle" -> stated (Triangular <$> number low <*> pure value <*> number high)
        "Uniform" -> stated (Uniform <$> number low <*> number high)
        _ -> Left ("a distribution called \"" <> kind <> "\"")
    kind : _ -> Left ("a " <> kind <> " distribution short of its cells")
  where
    number :: Text -> Either Text Double
    number cell = maybe (Left ("\"" <> cell <> "\" is not a number")) Right (readAmount cell)
    stated :: Either Text Uncertainty -> Either Text (Maybe Uncertainty)
    stated = fmap Just

-- | The distribution an exchange row's cells state, as factors of its amount in the row's own unit.
rowSpread :: Double -> [Text] -> Either Text (Maybe Spread)
rowSpread amount cells = statedSpread amount cells >>= maybe (Right Nothing) (statedAround amount)

{- | The exchange rows of a block whose distribution does not read, by block,
row and reason. Each keeps a fixed amount.
-}

-- | An exchange row whose distribution does not read, which keeps a fixed amount.
data UnreadableSpread = UnreadableSpread
    { usProcess :: !Text -- the block, by 'blockLabel'
    , usRow :: !Text
    , usReason :: !Text
    }
    deriving (Generic)

instance NFData UnreadableSpread

unreadableSpreads :: GlobalParams -> ProcessBlock -> [UnreadableSpread]
unreadableSpreads gp pb@ProcessBlock{..} =
    [ UnreadableSpread (blockLabel pb) name reason
    | (name, raw, amount, cells) <- rows
    , Left reason <- [rowSpread (resolveAmount env raw amount) cells]
    ]
  where
    env = fst (blockParamEnv gp pb)
    rows =
        map (\r -> (terName r, terAmountRaw r, terAmount r, terSpread r)) (pbMaterials ++ pbElectricity ++ pbWasteToTreatment)
            ++ map (\r -> (berName r, berAmountRaw r, berAmount r, berSpread r)) (pbResources ++ pbEmissionsAir ++ pbEmissionsWater ++ pbEmissionsSoil ++ pbFinalWaste ++ pbNonMaterial)

-- | Which of the two parameter tables a line is in.
data ParamKind = InputParam | CalculatedParam

{- | Parse a reference product line.
SimaPro CSV format:
  0. name
  1. unit
  2. value or formula
  3. allocation
  4. waste type
  5. category (separated by \)
  6. comment
A waste treatment's own row, in the @Waste treatment@ section, has no allocation
field: a waste treatment has one product and nothing to share. There field 3 is
the waste type, and only a plain number is still read as an allocation, since no
waste type is a number. A one-word waste type (@Wood@, @Water@, @PE@) reads as a
formula naming a parameter, and taken for an allocation it scored the whole
treatment at 0 %.
In the @Products@ section an allocation may be a formula (@allocMain@), so there
field 3 is an allocation whenever it reads as one ('isAllocationField').
Without this detection, the comment (which often contains \x7f-separated EcoSpold
property metadata) ends up being parsed as the category.
-}
parseProductRow :: SimaProConfig -> ProductSection -> BS.ByteString -> Maybe ProductRow
parseProductRow cfg section line =
    let fields = splitCSV (spDelimiter cfg) line
        norm = Expr.normalizeExpr (spDecimal cfg) . decodeBS . stripBytes
     in case fields of
            -- 7+ fields with allocation (number or formula): name;unit;amount;alloc;waste;cat;comment
            (name : unit : amount : alloc : waste : cat : rest)
                | hasAllocation alloc ->
                    Just
                        ProductRow
                            { prName = decodeBS (stripBytes name)
                            , prUnit = decodeBS (stripBytes unit)
                            , prAmount = parseAmount (spDecimal cfg) (stripBytes amount)
                            , prAmountRaw = norm amount
                            , prAllocation = parseAmount (spDecimal cfg) (stripBytes alloc)
                            , prAllocRaw = norm alloc
                            , prWasteType = decodeBS (stripBytes waste)
                            , prCategory = decodeBS (stripBytes cat)
                            , prComment = joinComment rest
                            }
            -- 6+ fields without allocation: name;unit;amount;waste;cat;comment
            (name : unit : amount : waste : cat : rest) ->
                Just
                    ProductRow
                        { prName = decodeBS (stripBytes name)
                        , prUnit = decodeBS (stripBytes unit)
                        , prAmount = parseAmount (spDecimal cfg) (stripBytes amount)
                        , prAmountRaw = norm amount
                        , prAllocation = 100
                        , prAllocRaw = "100"
                        , prWasteType = decodeBS (stripBytes waste)
                        , prCategory = decodeBS (stripBytes cat)
                        , prComment = joinComment rest
                        }
            _ -> Nothing
  where
    hasAllocation :: BS.ByteString -> Bool
    hasAllocation = case section of
        ProductsSection -> isAllocationField cfg
        WasteTreatmentSection -> isNumericFormula . Expr.normalizeExpr (spDecimal cfg) . decodeBS . stripBytes

-- | The section a reference product row is read in, which decides how its columns are laid out.
data ProductSection = ProductsSection | WasteTreatmentSection

{- | Check if a ByteString field is a valid expression (number, variable, or formula).
Uses the Megaparsec expression parser syntactically – accepts any identifier without
needing parameter values. Waste type descriptions ("All waste types") fail to parse.

An @and@ or @or@ outside every parenthesis makes a waste type, even when the
field reads as a formula: such a formula is worth 0 or 1, never a share, while
@Paper and board@ or @Wood/paper and board@ taken for an allocation would shift
every column after it by one. @iff(a and b;60;40)@ stays an allocation.
-}
isAllocationField :: SimaProConfig -> BS.ByteString -> Bool
isAllocationField cfg bs = not prose && Expr.isExpression Expr.SimaPro (Expr.normalizeExpr (spDecimal cfg) field)
  where
    field :: Text
    field = decodeBS (stripBytes bs)

    prose :: Bool
    prose = any ((`elem` ["and", "or"]) . T.toLower) (T.split (\c -> not (isAlphaNum c || c == '_')) outside)

    outside :: Text
    outside = snd (T.mapAccumL blank (0 :: Int) field)
    blank depth c = case c of
        '(' -> (depth + 1, ' ')
        ')' -> (depth - 1, ' ')
        _ -> (depth, if depth == 0 then c else ' ')

-- | Parse a technosphere exchange row (ByteString input, Text output)

{- | Re-join the trailing CSV columns that hold the free-text comment.
A comment may itself contain ';' (un-escaped in SimaPro exports), so
we have to glue the tail back together. Empty padding columns on
either side get dropped so a blank-comment row produces "" rather
than ";;;" and a comment in the last filled column doesn't carry
leading ";"s from skipped intermediate columns.
-}
joinComment :: [BS.ByteString] -> Text
joinComment = decodeBS . BS8.intercalate ";" . dropWhile BS.null . dropWhileEnd BS.null

parseTechRow :: SimaProConfig -> BS.ByteString -> Maybe TechExchangeRow
parseTechRow cfg line =
    let fields = splitCSV (spDelimiter cfg) line
        norm = Expr.normalizeExpr (spDecimal cfg) . decodeBS . stripBytes
     in case fields of
            (name : unit : amount : kind : deviation : lowest : highest : rest) ->
                Just
                    TechExchangeRow
                        { terName = decodeBS (stripBytes name)
                        , terUnit = decodeBS (stripBytes unit)
                        , terAmount = parseAmount (spDecimal cfg) (stripBytes amount)
                        , terAmountRaw = norm amount
                        , terSpread = map norm [kind, deviation, lowest, highest]
                        , terComment = joinComment rest
                        }
            (name : unit : amount : rest) ->
                Just
                    TechExchangeRow
                        { terName = decodeBS (stripBytes name)
                        , terUnit = decodeBS (stripBytes unit)
                        , terAmount = parseAmount (spDecimal cfg) (stripBytes amount)
                        , terAmountRaw = norm amount
                        , terSpread = []
                        , terComment = joinComment rest
                        }
            _ -> Nothing

-- | Parse a biosphere exchange row (ByteString input, Text output)
parseBioRow :: SimaProConfig -> BS.ByteString -> Maybe BioExchangeRow
parseBioRow cfg line =
    let fields = splitCSV (spDelimiter cfg) line
        norm = Expr.normalizeExpr (spDecimal cfg) . decodeBS . stripBytes
     in case fields of
            (name : compartment : unit : amount : kind : deviation : lowest : highest : rest) ->
                Just
                    BioExchangeRow
                        { berName = decodeBS (stripBytes name)
                        , berCompartment = decodeBS (stripBytes compartment)
                        , berUnit = decodeBS (stripBytes unit)
                        , berAmount = parseAmount (spDecimal cfg) (stripBytes amount)
                        , berAmountRaw = norm amount
                        , berSpread = map norm [kind, deviation, lowest, highest]
                        , berComment = joinComment rest
                        }
            (name : compartment : unit : amount : rest) ->
                Just
                    BioExchangeRow
                        { berName = decodeBS (stripBytes name)
                        , berCompartment = decodeBS (stripBytes compartment)
                        , berUnit = decodeBS (stripBytes unit)
                        , berAmount = parseAmount (spDecimal cfg) (stripBytes amount)
                        , berAmountRaw = norm amount
                        , berSpread = []
                        , berComment = joinComment rest
                        }
            _ -> Nothing

{- | Parse one row of a trailing substance-registry block
(@name;unit;cas;comment@), returning the @(name, CAS)@ pair when the CAS column
is populated. The registry lists every elementary substance the file uses with
its CAS; waste rows and a few substances leave the CAS column blank and are
skipped (a name→CAS binding needs a CAS).
-}
parseSubstanceRow :: SimaProConfig -> BS.ByteString -> Maybe (Text, Text)
parseSubstanceRow cfg line =
    case splitCSV (spDelimiter cfg) line of
        (name : _unit : cas : _) ->
            let n = decodeBS (stripBytes name)
                c = decodeBS (stripBytes cas)
             in if T.null n || T.null c then Nothing else Just (n, c)
        _ -> Nothing

-- ============================================================================
-- State Machine Processing (ByteString based)
-- ============================================================================

-- | Process a single line (ByteString)
processLine :: ParseAcc -> BS.ByteString -> ParseAcc
processLine acc@ParseAcc{..} line
    | InLibraryBlock kind pending <- paState = libraryLine kind pending line acc
    -- Empty line handling
    | BS.null (stripBytes line) = case paState of
        InProcessMeta _ -> acc{paState = BetweenBlocks}
        InSection _ -> acc{paState = BetweenBlocks}
        _ -> acc
    -- Header lines
    | Just (key, value) <- parseHeaderLine line
    , paState == InHeader =
        acc{paConfig = updateConfigFromHeader paConfig key value}
    -- Process block start
    | stripBytes line == "Process" =
        acc
            { paState = BetweenBlocks
            , paInProcess = True
            , paCurrentBlock = emptyProcessBlock
            }
    -- A Process name outside a block can only open the next one: the export
    -- left out its Process line. Without this, the block's System description
    -- would open a trailing documentation block and swallow the process whole.
    | not paInProcess
    , stripBytes line == "Process name" =
        acc
            { paState = InProcessMeta "Process name"
            , paInProcess = True
            , paCurrentBlock = emptyProcessBlock{pbOpening = ProcessNameOnly}
            }
    -- End of block
    | stripBytes line == "End" = closeBlock acc
    -- Outside a process, a System description or a Literature reference opens
    -- one of the trailing blocks the processes name; inside one, a System
    -- description is the field that names it.
    | not paInProcess
    , Just kind <- libraryKind (stripBytes line) =
        acc{paState = InLibraryBlock kind Nothing, paLibraryFields = []}
    -- Section detection (trailer registry blocks resolve against paInProcess)
    | Just sec <- classifyHeader paInProcess line =
        acc{paState = InSection sec}
    -- In a section, parse row (file-level sections to ParseAcc, block sections to the block)
    | InSection sec <- paState
    , not (BS.null (stripBytes line)) =
        case sec of
            FileLevel f -> addFileRow paConfig f line acc
            InBlock b -> editBlock (addRowToBlock paConfig b line) acc
            SecIgnored -> acc
    -- Metadata key-value pairs
    | paState == BetweenBlocks || isMetadataKey (stripBytes line) =
        if isMetadataKey (stripBytes line)
            then acc{paState = InProcessMeta (stripBytes line)}
            else case paState of
                InProcessMeta key -> (editBlock (setMetadata paConfig key line) acc){paState = afterValue key}
                _ -> acc
    -- Value for metadata key
    | InProcessMeta key <- paState =
        (editBlock (setMetadata paConfig key line) acc){paState = afterValue key}
    | otherwise = acc{paLineNum = paLineNum + 1}

{- | Where a field's value leaves the reading: a field holding a list takes
every row up to the next blank line, any other one its first line only.
-}
afterValue :: BS.ByteString -> ParseState
afterValue key
    | isListKey key = InProcessMeta key
    | otherwise = BetweenBlocks

-- | The fields whose value is a list of @name;comment@ rows, one per object named.
isListKey :: BS.ByteString -> Bool
isListKey key = key `elem` ["Literature references", "External documents", "System description"]

-- | The trailing block a line opens, when it opens one.
libraryKind :: BS.ByteString -> Maybe LibraryKind
libraryKind = \case
    "System description" -> Just SystemDescriptionBlock
    "Literature reference" -> Just LiteratureReferenceBlock
    _ -> Nothing

{- | One line of a trailing documentation block: a field, the line under it
that holds its value (blank when the field is), or the @End@ that closes it.
-}
libraryLine :: LibraryKind -> Maybe BS.ByteString -> BS.ByteString -> ParseAcc -> ParseAcc
libraryLine kind pending line acc = case (pending, stripBytes line) of
    -- A field with no value line under it still ends at the block's End,
    -- rather than taking End for its value and running into the next block.
    (_, "End") -> (closed kind){paState = BetweenBlocks, paLibraryFields = []}
    (Nothing, "") -> acc
    (Nothing, field) -> acc{paState = InLibraryBlock kind (Just field)}
    (Just field, value) ->
        acc
            { paState = InLibraryBlock kind Nothing
            , paLibraryFields = (: paLibraryFields acc) $!! DocSection (decodeBS field) (cellText value)
            }
  where
    closed :: LibraryKind -> ParseAcc
    closed SystemDescriptionBlock = acc{paSystems = (: paSystems acc) $!! document}
    closed LiteratureReferenceBlock = acc{paLiterature = (: paLiterature acc) $!! document}
    document :: LibraryDocument
    document = libraryDocumentOf (reverse (paLibraryFields acc))

{- | A documentation block from its fields, in the file's order: the name and
the category it is filed under, then every other field that says something.
-}
libraryDocumentOf :: [DocSection] -> LibraryDocument
libraryDocumentOf fields =
    LibraryDocument
        { documentName = field "Name"
        , documentCategory = field "Category"
        , documentSections =
            [ DocSection label text
            | DocSection label raw <- fields
            , label `notElem` ["Name", "Category"]
            , Just text <- [documentedText raw]
            ]
        , documentFiles = []
        }
  where
    field :: Text -> Text
    field label = fromMaybe "" (listToMaybe [T.strip t | DocSection l t <- fields, l == label])

{- | Edit the block being read, or do nothing at all: the first pass keeps no
block, so it reads no row into one and names none.
-}
editBlock :: (ProcessBlock -> ProcessBlock) -> ParseAcc -> ParseAcc
editBlock edit acc = case paSink acc of
    CollectGlobals -> acc
    Convert{} -> acc{paCurrentBlock = edit (paCurrentBlock acc)}

{- | The @End@ line that closes a block.

The second pass converts it here and drops it, which is the whole point of
reading the file twice: a worker holds one block rather than every block of its
range, and the conversion's own intermediate lists die with it. A block with no
product row is dropped whole, amounts included: @End@ also closes the trailer's
registry blocks, whose fourth column is a comment rather than an amount.
-}
closeBlock :: ParseAcc -> ParseAcc
closeBlock acc =
    (harvested acc)
        { paState = BetweenBlocks
        , paInProcess = False
        , paCurrentBlock = emptyProcessBlock
        }
  where
    harvested :: ParseAcc -> ParseAcc
    harvested a = case paSink a of
        CollectGlobals -> a
        Convert unitCfg gp -> absorbBlock unitCfg gp (paCurrentBlock a) a

{- | Everything one block yields, folded into the worker's accumulator: its
activity, the flows it names, and any amount its conversion could not read.

Flows go into maps keyed by flow and unit rather than onto a list, because a
file names a few thousand distinct flows and writes one exchange row per use of
one. Keeping the last record for a key is what 'indexFlows' does at the end, so
keeping the last one here leaves the answer alone.
-}
absorbBlock :: UnitConversion.UnitConfig -> GlobalParams -> ProcessBlock -> ParseAcc -> ParseAcc
absorbBlock unitCfg gp block acc = case processBlockToActivity unitCfg gp block of
    Nothing -> warned
    Just BlockYield{..} ->
        warned
            { paActivities = (: paActivities warned) $!! byActivity
            , paTechFlows = keyedBy techFlowInUnit (paTechFlows warned) byTechFlows
            , paBioFlows = keyedBy bioFlowInUnit (paBioFlows warned) byBioFlows
            , paUnits = foldl' (\m u -> M.insert (unitId u) u m) (paUnits warned) byUnits
            }
  where
    {- Everything a block yields is forced as the block closes, and that is the
    point of closing it here: an activity or a warning left as a closure retains
    the block it was read from, which is precisely the block this is letting go
    of. A strict field and a strict map both stop at WHNF, which is not enough
    for a record holding lists. -}
    -- A block with no product row is not a process: @End@ also closes the
    -- trailer's registry blocks, whose columns are @name;unit;cas;comment@, so
    -- reading their comment as an amount would warn on every one of them.
    warned :: ParseAcc
    warned
        | null (pbProducts block) = acc
        | otherwise =
            acc
                { paFallbacks = foldl' (flip (:)) (paFallbacks acc) $!! fallbackAmounts gp block
                , paDateNotes = maybe (paDateNotes acc) (: paDateNotes acc) $!! dateNote block
                , paNameOnlyBlocks = (++ paNameOnlyBlocks acc) $!! [blockLabel block | pbOpening block == ProcessNameOnly]
                , paUnreadableSpreads = foldl' (flip (:)) (paUnreadableSpreads acc) $!! unreadableSpreads gp block
                }

    -- A date the block states is the normal case and says nothing; a blank one
    -- is a date nobody entered, which the zero says too, but in a way a
    -- reader of the file could take for a real day.
    dateNote :: ProcessBlock -> Maybe DateNote
    dateNote b = case pbDate b of
        DateStated _ -> Nothing
        DateBlank -> Nothing
        DateZero -> Just (DateNote (blockLabel b) DateZero)
        DateZeroOrDay -> Just (DateNote (blockLabel b) DateZeroOrDay)
        unreadable@(DateUnreadable _) -> Just (DateNote (blockLabel b) unreadable)

    keyedBy :: (NFData a) => (a -> FlowInUnit) -> M.Map FlowInUnit a -> [a] -> M.Map FlowInUnit a
    keyedBy key = foldl' (\m x -> (\y -> M.insert (key y) y m) $!! x)

{- | Add a row of a file-level section to the accumulator field it belongs to.
The four parameter tables are in scope for every process the file declares;
the registry is the trailing substance list every name draws its CAS from.
-}
addFileRow :: SimaProConfig -> FileSection -> BS.ByteString -> ParseAcc -> ParseAcc
addFileRow cfg sec line acc = case sec of
    SecDbInputParams -> withParam InputParam $ \p -> acc{paDbInputParams = p : paDbInputParams acc}
    SecDbCalcParams -> withParam CalculatedParam $ \p -> acc{paDbCalcParams = p : paDbCalcParams acc}
    SecProjInputParams -> withParam InputParam $ \p -> acc{paProjInputParams = p : paProjInputParams acc}
    SecProjCalcParams -> withParam CalculatedParam $ \p -> acc{paProjCalcParams = p : paProjCalcParams acc}
    SecSubstanceRegistry ->
        placed (parseSubstanceRow cfg line) $ \nc -> acc{paSubstanceCAS = nc : paSubstanceCAS acc}
  where
    withParam :: ParamKind -> (ParamRow -> ParseAcc) -> ParseAcc
    withParam kind = placed (parseParamRow cfg kind line)

    -- Forced as the line closes, for the reason 'addRowToBlock' gives.
    placed :: (NFData a) => Maybe a -> (a -> ParseAcc) -> ParseAcc
    placed parsed place = maybe acc (place $!!) parsed

{- | Add a row to the appropriate list in the block (ByteString).

The row is forced as its line closes. Every field of a row record is declared
strict, but a strict field only forces to WHNF and the WHNF of @Just row@ is the
@Just@: without this, a worker's whole range stays a graph of closures over the
bytes it read, and the strictness written on the fields acts only when the chunk
ends and the accumulator is forced.
-}
addRowToBlock :: SimaProConfig -> BlockSection -> BS.ByteString -> ProcessBlock -> ProcessBlock
addRowToBlock cfg sec line block = case sec of
    SecProducts -> withProduct ProductsSection $ \r -> block{pbProducts = r : pbProducts block}
    SecWasteTreatment -> withProduct WasteTreatmentSection $ \r -> block{pbProducts = r : pbProducts block}
    SecAvoidedProducts -> withProduct ProductsSection $ \r -> block{pbAvoidedProducts = r : pbAvoidedProducts block}
    SecMaterials -> withTech $ \r -> block{pbMaterials = r : pbMaterials block}
    SecElectricity -> withTech $ \r -> block{pbElectricity = r : pbElectricity block}
    SecWasteToTreatment -> withTech $ \r -> block{pbWasteToTreatment = r : pbWasteToTreatment block}
    SecResources -> withBio $ \r -> block{pbResources = r : pbResources block}
    SecEmissionsAir -> withBio $ \r -> block{pbEmissionsAir = r : pbEmissionsAir block}
    SecEmissionsWater -> withBio $ \r -> block{pbEmissionsWater = r : pbEmissionsWater block}
    SecEmissionsSoil -> withBio $ \r -> block{pbEmissionsSoil = r : pbEmissionsSoil block}
    SecFinalWaste -> withBio $ \r -> block{pbFinalWaste = r : pbFinalWaste block}
    SecNonMaterial -> withBio $ \r -> block{pbNonMaterial = r : pbNonMaterial block}
    SecInputParams -> withParam InputParam $ \p -> block{pbInputParams = p : pbInputParams block}
    SecCalcParams -> withParam CalculatedParam $ \p -> block{pbCalcParams = p : pbCalcParams block}
  where
    withProduct :: ProductSection -> (ProductRow -> ProcessBlock) -> ProcessBlock
    withProduct section = placed (parseProductRow cfg section line)

    withTech :: (TechExchangeRow -> ProcessBlock) -> ProcessBlock
    withTech = placed (parseTechRow cfg line)

    withBio :: (BioExchangeRow -> ProcessBlock) -> ProcessBlock
    withBio = placed (parseBioRow cfg line)

    withParam :: ParamKind -> (ParamRow -> ProcessBlock) -> ProcessBlock
    withParam kind = placed (parseParamRow cfg kind line)

    -- A line the section's parser makes nothing of leaves the block as it was.
    placed :: (NFData a) => Maybe a -> (a -> ProcessBlock) -> ProcessBlock
    placed parsed place = maybe block (place $!!) parsed

-- | Set metadata field in block (ByteString key, decode value to Text)
setMetadata :: SimaProConfig -> BS.ByteString -> BS.ByteString -> ProcessBlock -> ProcessBlock
setMetadata cfg key value block = case key of
    "Category type" -> block{pbCategoryType = decodeBS (stripBytes value)}
    "Process identifier" -> block{pbIdentifier = decodeBS (stripBytes value)}
    "Type" -> block{pbType = decodeBS (stripBytes value)}
    "Process name" -> block{pbName = decodeBS (stripBytes value)}
    "Geography" -> block{pbLocation = decodeBS (stripBytes value)}
    "Comment" -> block{pbComment = cellText value}
    "Date" -> block{pbDate = readStatedDate cfg (decodeBS value)}
    "PlatformId" -> block
    -- Every other field is the documentation the process carries about itself.
    _
        | isListKey key -> documented (listRow cfg value)
        | otherwise -> documented (cellText value)
  where
    documented :: Text -> ProcessBlock
    documented text = block{pbDocRows = DocSection (decodeBS key) text : pbDocRows block}

{- | A value as SimaPro writes it: one holding the separator or a quote is
quoted, its own quotes doubled.
-}
cellText :: BS.ByteString -> Text
cellText bs = maybe text (T.replace "\"\"" "\"") (T.stripPrefix "\"" text >>= T.stripSuffix "\"")
  where
    text :: Text
    text = T.strip (decodeBS bs)

-- | A @name;comment@ row of a list field, as a reader wants it: the name, then the comment in brackets.
listRow :: SimaProConfig -> BS.ByteString -> Text
listRow cfg value = case mapMaybe (nonEmptyText . decodeBS) (splitCSV (spDelimiter cfg) value) of
    [] -> ""
    name : comments -> name <> foldMap (\c -> " (" <> c <> ")") (nonEmptyText (T.intercalate "; " comments))

{- | A documentation text that says something: not blank, and not the
@Unspecified@ SimaPro fills a field with until someone chooses a value.
-}
documentedText :: Text -> Maybe Text
documentedText = mfilter ((/= "unspecified") . T.toLower) . nonEmptyText

-- | The rows of a block's documentation fields, each field's rows read as one section.
documentationOf :: [DocSection] -> [DocSection]
documentationOf rows =
    [ DocSection (docLabel (NE.head field)) (T.intercalate "\n" texts)
    | field <- NE.groupWith docLabel rows
    , let texts = mapMaybe (documentedText . docText) (NE.toList field)
    , not (null texts)
    ]

-- | What a process block's @Date@ line says.
data StatedDate
    = DateStated !Day
    | -- | No @Date@ line, or an empty one.
      DateBlank
    | {- | 30/12/1899, day zero of the calendar SimaPro keeps its dates in: what
      it writes for a date nobody entered.
      -}
      DateZero
    | {- | 30/12/99 under a two-digit year: either the zero or 30 December 1999,
      two readings, so neither is taken.
      -}
      DateZeroOrDay
    | -- | Not a date in the format the header declares, with the reason.
      DateUnreadable !Text
    deriving (Show, Eq, Generic)

instance NFData StatedDate

-- | A block whose Date the load has to say something about: zero or unreadable.
data DateNote = DateNote
    { dnProcess :: !Text -- what a warning calls the block ('blockLabel')
    , dnDate :: !StatedDate
    }
    deriving (Show, Eq, Generic)

instance NFData DateNote

-- | The day a block states, when it states one.
statedDay :: StatedDate -> Maybe Day
statedDay = \case
    DateStated day -> Just day
    DateBlank -> Nothing
    DateZero -> Nothing
    DateZeroOrDay -> Nothing
    DateUnreadable _ -> Nothing

{- | Read a @Date@ value in the short date format the header declares. In that
format, as in the Delphi convention it comes from, @/@ stands for the date
separator rather than for itself: @dd/MM/yyyy@ with separator @.@ reads
@15.01.2016@.
-}
readStatedDate :: SimaProConfig -> Text -> StatedDate
readStatedDate cfg raw = case T.strip raw of
    "" -> DateBlank
    written -> either DateUnreadable classify $ do
        timePattern <- timeFormatOf (spDateSeparator cfg) (spDateFormat cfg)
        maybe (Left ("\"" <> written <> "\" is not a date written " <> spDateFormat cfg)) Right $
            mfilter (const (fullYear written)) $
                parseTimeM False defaultTimeLocale timePattern (T.unpack written)
  where
    classify :: Day -> StatedDate
    classify day
        | day == fromGregorian 1899 12 30 = DateZero
        | twoDigitYear
        , day == fromGregorian 1999 12 30 =
            DateZeroOrDay
        | otherwise = DateStated day
    -- %Y reads one to four digits, so without this 15/01/16 under yyyy would
    -- be read as the year 16.
    fullYear :: Text -> Bool
    fullYear written =
        maybe True ((== 4) . T.length) $
            lookup "yyyy" (zip (filter (T.all isAlpha) (T.group (spDateFormat cfg))) (T.split (not . isDigit) written))
    twoDigitYear :: Bool
    twoDigitYear = "yy" `elem` T.group (spDateFormat cfg)

-- | The 'parseTimeM' pattern of a short date format, given the date separator.
timeFormatOf :: Char -> Text -> Either Text String
timeFormatOf separator format = concat <$> traverse token (T.group format)
  where
    token :: Text -> Either Text String
    token t = case T.unpack t of
        -- Unpadded on reading: a padded day reads the same, and a file whose
        -- format says dd but writes 2 still means the second.
        "d" -> Right "%-d"
        "dd" -> Right "%-d"
        "M" -> Right "%-m"
        "MM" -> Right "%-m"
        "yy" -> Right "%y"
        "yyyy" -> Right "%Y"
        written
            | all (== '/') written -> Right (concatMap (const (literal separator)) written)
            | T.any isAlpha t -> Left ("the short date format \"" <> format <> "\" is not one this reader knows")
            | otherwise -> Right (concatMap literal written)
    literal :: Char -> String
    literal '%' = "%%"
    literal c = [c]

-- ============================================================================
-- UUID Generation
-- ============================================================================

-- | Namespace for SimaPro UUIDs
simaproNamespace :: UUID
simaproNamespace = UUID5.generateNamed UUID5.namespaceURL (BS.unpack $ TE.encodeUtf8 "simapro.pre.nl")

{- | Generate deterministic activity UUID from an Activity.

A SimaPro block publishes its own identifier on the "Process identifier" line,
and that is what names the activity when it is there. It is what the producer
says the dataset is, it survives a re-export of the same version, and it
survives the producer changing the spelling or the case of a name.

Without it the identifier falls back to the name and the location, folded in
case for the same reason the flow name is: two exports of one database write
one product two ways. 'dropAmbiguousNativeIds' has already taken away any
identifier that named more than one process, so this stays a total function of
the activity.
-}
generateActivityUUID :: Activity -> UUID
generateActivityUUID act =
    UUID5.generateNamed simaproNamespace . BS.unpack . TE.encodeUtf8 $ case activityNativeId act of
        Just (NativeProcessId nativeId) -> "process:" <> nativeId
        Nothing -> "activity:" <> T.toCaseFold (activityName act) <> "@" <> activityLocation act

{- | Take a native identifier away from the activities when it names more than
one process.

Every coproduct of one block shares the block's identifier, which is the point:
they are one process with several outputs. Two /different/ blocks sharing one
is a naming mistake on the producer's side, and the identifier then names
neither: those activities fall back to their name and location. The file still
loads, and the identifiers dropped are returned so the caller can name them.
-}
dropAmbiguousNativeIds :: [Activity] -> ([Activity], [Text])
dropAmbiguousNativeIds activities =
    (map forget activities, S.toList ambiguous)
  where
    named =
        M.fromListWith
            S.union
            [ (nativeId, S.singleton (activityName act, activityLocation act))
            | act <- activities
            , Just (NativeProcessId nativeId) <- [activityNativeId act]
            ]
    ambiguous = M.keysSet (M.filter ((> 1) . S.size) named)
    forget act = case activityNativeId act of
        Just (NativeProcessId nativeId) | nativeId `S.member` ambiguous -> act{activityNativeId = Nothing}
        _ -> act

{- | The product a row's name names: the name less a place it gives after a
slash. The product's identifier is made from it ('generateFlowUUID'), case
aside, so two rows naming one product this way are one product.
-}
productNamed :: Text -> Text
productNamed name = maybe name locatedName (extractLocation name)

{- | Generate deterministic flow UUID from name and compartment.

The unit is deliberately absent. It is a property of the row, not of the flow:
the same substance written in g by one block and in kg by another is one flow,
and 'canonicalRow' has already brought both rows to the reference unit of the
dimension. Keeping the unit in the key also made the identifier depend on the
engine's own unit table, so renaming a reference unit moved identifiers no data
had touched.

The name is folded in case for the same reason: two exports of one database
disagree on the case of a product name, and a flow is not two flows because a
producer capitalised it differently.
-}
generateFlowUUID :: Text -> Text -> UUID
generateFlowUUID name compartment =
    UUID5.generateNamed simaproNamespace (BS.unpack $ TE.encodeUtf8 $ "flow:" <> T.toCaseFold name <> ":" <> compartment)

{- | Canonical (compartment, subcompartment) string for SimaPro flow UUIDs.

The inventory parser ('bioRowToExchange') and the method CF parser
('Method.ParserSimaPro') both feed flow UUIDs through 'generateFlowUUID'.
They MUST agree on the compartment string or a CF will never match its
inventory flow by UUID – the lookup falls through to the slower name-based
cascade, and any CF whose canonical entry is keyed on a different medium is
silently dropped.

Normalization rules:

* lower-case + trim both inputs
* put the medium through 'parseMedium', so the SimaPro method CSVs' \"Raw\"
  section header and the inventory side's own word reach one spelling. A
  medium the reader cannot place is kept as written: this is a hash input, and
  refusing it here would leave the flow with no identity at all
* collapse the SimaPro placeholder sub @(unspecified)@ to empty so a CF
  carrying an explicit @(unspecified)@ subcompartment lands on the same
  UUID as an inventory row whose sub column is blank
* join non-empty parts with @\/@; emit just the medium when sub is empty
-}
normalizeSimaProCompartment :: Text -> Text -> Text
normalizeSimaProCompartment comp sub =
    let lcComp = either id mediumText (parseMedium comp)
        lcSub = T.toLower (T.strip sub)
        normSub
            | T.null lcSub || lcSub == "(unspecified)" = T.empty
            | otherwise = lcSub
     in if T.null normSub then lcComp else lcComp <> "/" <> normSub

-- | Generate deterministic unit UUID from name
generateUnitUUID :: Text -> UUID
generateUnitUUID unitName =
    UUID5.generateNamed simaproNamespace (BS.unpack $ TE.encodeUtf8 $ "unit:" <> unitName)

-- ============================================================================
-- Conversion to volca Types
-- ============================================================================

{- | How a location was read out of a SimaPro name. (Not to be confused with
'Types.LocationSource', which says whether an activity's location was declared
at all – every reading here is an inferred one by that measure.)

A tag is a location the producer wrote down. A slash suffix is a guess made by
cutting the name, and names end in a slash for reasons that have nothing to do
with geography – in "Already packed - PP/PE", PE is a plastic, not Peru. So the
ordering here says a tag beats a suffix, wherever each of the two sits.
-}
data NameReading
    = Tagged
    | SlashSuffix
    deriving (Eq, Ord, Show)

-- | A location read out of a name, with the name the reading leaves behind.
data Located = Located
    { locatedName :: Text
    {- ^ The name without the location: unchanged for a tag, which is only
    informational, shortened for a suffix, which is part of the name.
    -}
    , locatedLocation :: Text
    , locatedSource :: NameReading
    }
    deriving (Eq, Show)

{- | Extract location from SimaPro-style names
Handles three forms:
  * Curly-brace tag (ecoinvent 3.10+): "Name {FR}| market for ..."
  * Embedded bracket tag (ecoinvent 3.9.1 SimaPro export): "name//[FR] ..."
  * WFLDB-style "/XX" suffix: "Ammonium nitrate .../CN".
The first two preserve the full name (the tag is informational); the WFLDB
form strips at the slash because the geo code is a true suffix.

Nothing when the name states no location – callers keep the name they passed in
rather than a shortened one.
-}
extractLocation :: Text -> Maybe Located
extractLocation name =
    case T.breakOn "{" name of
        (_, rest) | not (T.null rest) ->
            case T.breakOn "}" (T.drop 1 rest) of
                (loc, afterBrace)
                    | not (T.null afterBrace) ->
                        let cleanLoc = T.strip loc
                         in if T.length cleanLoc >= 2
                                then Just (Located (T.strip name) cleanLoc Tagged)
                                else Nothing
                _ -> Nothing
        _ -> case extractBracketLocation name of
            Just loc -> Just (Located (T.strip name) loc Tagged)
            Nothing -> case extractSlashLocation name of
                Just (cleanName, loc) -> Just (Located cleanName loc SlashSuffix)
                Nothing -> Nothing
  where
    -- Match "//[XX]" anywhere in the string (older SimaPro exports of
    -- ecoinvent embed the geo code mid-name, so we keep the full name).
    extractBracketLocation n = case T.breakOn "//[" n of
        (_, rest) | not (T.null rest) ->
            case T.breakOn "]" (T.drop 3 rest) of
                (loc, afterBracket)
                    | not (T.null afterBracket) ->
                        let cleanLoc = T.strip loc
                         in if T.length cleanLoc >= 2 then Just cleanLoc else Nothing
                _ -> Nothing
        _ -> Nothing

    -- Extract location from WFLDB-style slash suffixes like:
    --   "Product (WFLDB)/CN U"       → ("Product (WFLDB)", "CN")
    --   "Product/ha/GLO/I U"         → ("Product/ha", "GLO")
    -- Scans rightward through slash-separated segments for the first geo code.
    extractSlashLocation = go
      where
        go t = case T.breakOnEnd "/" t of
            ("", _) -> Nothing
            (before, suffix) -> case placeIn (T.words suffix) of
                Just loc -> Just (T.strip (T.dropWhileEnd (== '/') before), loc)
                Nothing -> go (T.dropWhileEnd (== '/') before)
        -- The place ends the name, alone or before a one-letter flag (« /US U »):
        -- « Polyester/Cotton blend » names a fabric, not a place called Cotton.
        placeIn = \case
            [loc] -> mfilter isGeoCode (Just loc)
            [loc, flag] | T.length flag == 1 -> mfilter isGeoCode (Just loc)
            _ -> Nothing
    -- A place code is one the geographies table knows: « B-S » in « cement,
    -- CEM II/B-S » is a cement type, though it has the shape of a code as
    -- « UN-SEASIA » does. The table is the shipped one, so that reading and
    -- writing a file agree on what names a place whatever a configuration loads.
    isGeoCode t = S.member t shippedPlaces

-- | Resolve a parameterized amount: try expression evaluation, fall back to numeric parse
resolveAmount :: M.Map Text Double -> Text -> Double -> Double
resolveAmount env raw fallback
    | T.null raw = fallback
    | otherwise = fromMaybe fallback (resolveExpr env raw)

-- | A number, or an expression over the parameter environment. Nothing: neither.
resolveExpr :: M.Map Text Double -> Text -> Maybe Double
resolveExpr env raw = readAmount raw <|> either (const Nothing) Just (Expr.evaluate Expr.SimaPro env raw)

{- | Every raw amount in a block that 'resolveAmount' will replace with its
lenient fallback: not a number, and not an expression the block's parameter
environment can evaluate. Reported as warnings at the IO edge, like the CAS
conflicts, so the conversion itself stays pure and a wrong amount never
passes without a word.
-}
fallbackAmounts :: GlobalParams -> ProcessBlock -> [(Text, Text, Double)]
fallbackAmounts gp pb@ProcessBlock{..} =
    [ (blockLabel pb, raw, fallback)
    | (raw, fallback) <- rawAmounts
    , not (T.null raw)
    , isNothing (resolveExpr env raw)
    ]
  where
    -- Forced only when a raw fails 'readAmount', so a block of plain numbers
    -- never builds its environment a second time.
    env = fst (blockParamEnv gp pb)
    rawAmounts =
        concatMap (\p -> [(prAmountRaw p, prAmount p), (prAllocRaw p, prAllocation p)]) pbProducts
            ++ map (\p -> (prAmountRaw p, prAmount p)) pbAvoidedProducts
            ++ map (\r -> (terAmountRaw r, terAmount r)) (pbMaterials ++ pbElectricity ++ pbWasteToTreatment)
            ++ map (\r -> (berAmountRaw r, berAmount r)) (pbResources ++ pbEmissionsAir ++ pbEmissionsWater ++ pbEmissionsSoil ++ pbFinalWaste ++ pbNonMaterial)

-- | What a warning calls a block: its process name, or a product's when it has none.
blockLabel :: ProcessBlock -> Text
blockLabel pb = case nonEmptyText (T.strip (pbName pb)) of
    Just n -> n
    Nothing -> maybe "unnamed process" prName (listToMaybe (pbProducts pb))

{- | Build the resolved parameter environment and the parameters from the
levels of a file, the most general first: database, project, process in a
SimaPro file, project, database, activity group in a Brightway workbook, each
read in the dialect given. Each
level is its input parameters and its calculated ones. A name means its
definition at the finest level that has one, input or calculated, and every
formula reads it so: a process input replaces a project formula of its name.
Within one level a calculated parameter replaces an input of its name, and a
later input an earlier one, as formulas read names whatever their case; two
formulas of one name in one level are refused as ambiguous. Inputs are
resolved in a single pass; calculated parameters in the order they read each
other, so one may depend on another defined later in the CSV. A calculated
parameter without a value is left out of the environment, and an amount
reading it is among the 'fallbackAmounts'; so is an input whose value does
not read, which is no parameter. Either still replaces the more general
definition of its name, whose value would not be the one the level meant.
-}
buildParamEnv :: Expr.Dialect -> [ParamLevel] -> (M.Map Text Double, M.Map Text Parameter)
buildParamEnv dialect levels =
    ( env
    , foldl' (flip (uncurry respell)) M.empty ([(parName r, described r (InputParameter value (parUncertainty r))) | r <- inputGroup, Just value <- [M.lookup (parName r) inputs]] ++ calculated)
    )
  where
    inForce :: ParamLevel
    inForce = foldl' over (ParamLevel [] []) levels

    -- A level's names replace those of the levels above it.
    over :: ParamLevel -> ParamLevel -> ParamLevel
    over general level =
        ParamLevel
            { levelInputs = outside own (levelInputs general) ++ outside calculatedHere (levelInputs level)
            , levelCalculated = outside own (levelCalculated general) ++ levelCalculated level
            }
      where
        names = S.fromList . map (T.toLower . parName)
        calculatedHere = names (levelCalculated level)
        own = names (levelInputs level) <> calculatedHere
        outside taken = filter (\r -> S.notMember (T.toLower (parName r)) taken)

    inputGroup, calcGroup :: [ParamRow]
    inputGroup = levelInputs inForce
    calcGroup = levelCalculated inForce

    inputs :: M.Map Text Double
    inputs = foldl' evalParam M.empty inputGroup

    -- A formula that does not settle has no value: no input of its name is left to lend one.
    env :: M.Map Text Double
    env = fst (Expr.settle dialect inputs [(parName r, parValue r) | r <- calcGroup])

    calculated :: [(Text, Parameter)]
    calculated = [(parName r, described r p) | r <- calcGroup, Just p <- [definition (parValue r) (M.lookup (parName r) env)]]

    -- A formula Volca's language cannot write leaves its value only.
    definition :: Text -> Maybe Double -> Maybe ParameterDefinition
    definition formula value = either (const ((`InputParameter` Nothing) <$> value)) (\text -> Just (CalculatedParameter text value)) (Expr.translate dialect formula)

    described :: ParamRow -> ParameterDefinition -> Parameter
    described r d = Parameter{parameterDefinition = d, parameterUnit = parUnit r, parameterDescription = parComment r}

    evalParam :: M.Map Text Double -> ParamRow -> M.Map Text Double
    evalParam acc r =
        either (const acc) (\v -> respell (parName r) v acc) (Expr.evaluate dialect acc (parValue r))

-- | Bind a name, dropping the spellings of it that differ only in case.
respell :: Text -> a -> M.Map Text a -> M.Map Text a
respell name value = M.insert name value . M.filterWithKey (\other _ -> T.toLower other /= T.toLower name)

{- | The parameter environment a block's amounts are evaluated in, and the
parameters the block itself defines: the file's are the database's.
-}
blockParamEnv :: GlobalParams -> ProcessBlock -> (M.Map Text Double, M.Map Text Parameter)
blockParamEnv GlobalParams{..} ProcessBlock{..} =
    (env, M.filterWithKey (\name _ -> S.member (T.toLower name) own) parameters)
  where
    own = S.fromList (map (T.toLower . parName) (pbInputParams ++ pbCalcParams))
    (env, parameters) =
        buildParamEnv Expr.SimaPro [ParamLevel (reverse gpDbInput) (reverse gpDbCalc), ParamLevel (reverse gpProjInput) (reverse gpProjCalc), ParamLevel (reverse pbInputParams) (reverse pbCalcParams)]

-- | The database and project parameters, a project one replacing the database one of its name.
globalParameters :: GlobalParams -> M.Map Text Parameter
globalParameters GlobalParams{..} =
    snd (buildParamEnv Expr.SimaPro [ParamLevel (reverse gpDbInput) (reverse gpDbCalc), ParamLevel (reverse gpProjInput) (reverse gpProjCalc)])

-- | The names a project parameter takes from a database parameter.
shadowedByProject :: GlobalParams -> [Text]
shadowedByProject GlobalParams{..} =
    nubOrd [parName r | r <- gpProjInput ++ gpProjCalc, S.member (T.toLower (parName r)) database]
  where
    database = S.fromList (map (T.toLower . parName) (gpDbInput ++ gpDbCalc))

{- | What one process block becomes: its activity, the flows it names and the
units they are written in. SimaPro has no waste flows to yield: its two waste
sections are elementary ('Final waste flows') and technosphere ('Waste to
treatment').
-}
data BlockYield = BlockYield
    { byActivity :: Activity
    , byTechFlows :: [TechnosphereFlow]
    , byBioFlows :: [BiosphereFlow]
    , byUnits :: [Unit]
    }

{- | Convert ProcessBlock to list of Activities (one per product)
This matches EcoSpold behavior where multi-product processes create multiple activities
Global params (db + project level) are passed in so the amounts read them; the
activities keep only the block's own parameters.
-}
processBlockToActivity ::
    UnitConversion.UnitConfig ->
    GlobalParams ->
    ProcessBlock ->
    Maybe BlockYield
processBlockToActivity unitCfg gp pb@ProcessBlock{..} =
    case productsInFileOrder of
        [] -> Nothing
        reference : coproducts -> Just (block reference coproducts)
  where
    -- pbProducts is accumulated by prepending; restore file order so the
    -- first row is the reference (main) product of the block.
    productsInFileOrder = reverse pbProducts

    (env, parameters) = blockParamEnv gp pb

    processReading = extractLocation pbName

    -- The Geography field, when the producer filled it in. It outranks anything
    -- read out of a name, being the one place meant to hold a location – a name
    -- reading is recorded as such below, for the quality report.
    statedLocation = mfilter ((/= "unspecified") . T.toLower) (nonEmptyText pbLocation)

    {- Trimmed Process name (without curly-brace location tag). Empty when the
    SimaPro "Process name" field is empty (typical for mono-product blocks
    where only the Product line carries the human-readable name).

    A name only loses its tail when that tail is what named the place. When the
    reference product states a tag, the tail was never a location and the whole
    name stays: "… - PP/PE | No preparation" keeps its packaging and its
    preparation step instead of ending at the PP. -}
    processNameTrimmed
        | (locatedSource <$> processReading) == Just SlashSuffix
        , (locatedSource <$> referenceReading) == Just Tagged =
            T.strip pbName
        | otherwise = T.strip (maybe pbName locatedName processReading)

    referenceReading = case productsInFileOrder of
        (p : _) -> extractLocation (prName p)
        [] -> Nothing

    -- Convert each section's rows to (exchange, flow, unit) triples in one pass.
    -- 'Final waste flows' are elementary: nothing treats them, so nothing
    -- produces them, and a method characterizes them under the medium the
    -- section is named after. Waste sent to treatment is 'pbWasteToTreatment',
    -- which goes to the technosphere with the rest.
    (avoidedExs, avoidedFlows, avoidedUnits) =
        unzip3 (productToExchange unitCfg env AvoidedProduct <$> pbAvoidedProducts)
    (techExs, techFlows, techUnits) =
        unzip3 (techRowToExchange unitCfg env <$> (pbMaterials ++ pbElectricity ++ pbWasteToTreatment))
    (bioExs, bioFlows, bioUnits) =
        unzip3 $
            (bioRowToExchange unitCfg env True NaturalResource <$> pbResources)
                ++ (bioRowToExchange unitCfg env False Air <$> pbEmissionsAir)
                ++ (bioRowToExchange unitCfg env False Water <$> pbEmissionsWater)
                ++ (bioRowToExchange unitCfg env False Soil <$> pbEmissionsSoil)
                ++ (bioRowToExchange unitCfg env False Waste <$> pbFinalWaste)
                ++ (bioRowToExchange unitCfg env False Immaterial <$> pbNonMaterial)

    -- Exchanges/flows/units the block's products share. They are written once,
    -- unscaled: "Database.Allocation" splits the block into one process per
    -- product and scales them by each product's declared share.
    sharedExchanges = avoidedExs ++ techExs ++ bioExs
    sharedTechFlows = avoidedFlows ++ techFlows
    sharedBioFlows = bioFlows
    sharedUnitNames =
        S.toList . S.fromList $ unitName <$> (avoidedUnits ++ techUnits ++ bioUnits)

    descriptionLines = maybeToList (nonEmptyText pbComment)
    nativeType = SimaProProcessType <$> nonEmptyText pbType

    -- Block identity, and what 'generateActivityUUID' mints the activity from
    -- when the block publishes one. That is what keeps two blocks apart where
    -- their name would not: a SimaPro "Process name" is truncated to 80
    -- characters and reused verbatim across unrelated blocks, so blocks with no
    -- identifier fall back to name and location and can still collide there.
    nativeId = NativeProcessId <$> nonEmptyText pbIdentifier

    block :: ProductRow -> [ProductRow] -> BlockYield
    block reference coproducts =
        let (referenceExchange, referenceFlow, referenceUnit) = productToExchange unitCfg env ReferenceProduct reference
            (coproductExs, coproductFlows, coproductUnits) = unzip3 (productToExchange unitCfg env Coproduct <$> coproducts)
            -- Activity name = Process name when present, otherwise the reference
            -- product's name (with its location). Never a coproduct's own: the
            -- block is one activity, and every process split from it keeps
            -- its name, so they share one activityUUID.
            -- The readings that may name the place are the ones behind the name
            -- we settled on; the reference product's comes last, so a tie goes
            -- to the Process name, which is what named the block.
            -- Neither a Process name nor a named reference row: the first
            -- named product names the block, so a malformed export does not
            -- blank it and collide with every other blank block at its place.
            fallbackName =
                fromMaybe "" . listToMaybe $
                    [ maybe n locatedName (extractLocation n)
                    | p <- reference : coproducts
                    , let n = T.strip (prName p)
                    , not (T.null n)
                    ]
            (effectiveActivityName, readings)
                | not (T.null processNameTrimmed) = (processNameTrimmed, [processReading, referenceReading])
                | otherwise = (fallbackName, [referenceReading])
            -- Best-founded reading wins; sortOn is stable, so a tie goes to the
            -- Process name.
            readLocation =
                foldMap locatedLocation
                    . listToMaybe
                    . sortOn locatedSource
                    $ catMaybes readings
            effectiveLoc = fromMaybe readLocation statedLocation
            effectiveLocSource
                | isJust statedLocation = LocationDeclared
                | T.null effectiveLoc = LocationUnspecified
                | otherwise = LocationInferredFromName
            activity =
                Activity
                    { activityName = effectiveActivityName
                    , activityDescription = descriptionLines
                    , activityDocumentation = documentationOf (reverse pbDocRows)
                    , activitySynonyms = M.empty
                    , -- The reference row's category names the block; each product
                      -- row's own travels on its exchange ('techClassification')
                      -- and takes over on the process split for that product.
                      activityClassification =
                        M.fromList $
                            filter
                                (not . T.null . snd)
                                [ ("Category type", pbCategoryType)
                                , ("Category", prCategory reference)
                                ]
                    , activityLocation = effectiveLoc
                    , activityLocationSource = effectiveLocSource
                    , activityUnit = unitName referenceUnit
                    , activityLines = packExchanges (referenceExchange : coproductExs ++ sharedExchanges)
                    , activityParameters = parameters
                    , activityNativeType = nativeType
                    , activityNativeId = nativeId
                    , activityFormulaCheck = Nothing
                    , activityDates = noDates{datesStated = statedDay pbDate}
                    , activityEdition = noEdition
                    , activityQuality = noQualityRating
                    }
            allUnits =
                map
                    (\name -> Unit (generateUnitUUID name) name name "")
                    (S.toList . S.fromList $ map unitName (referenceUnit : coproductUnits) ++ sharedUnitNames)
         in BlockYield activity (referenceFlow : coproductFlows ++ sharedTechFlows) sharedBioFlows allUnits

{- | The formula a row's amount follows, in Volca's language and in the unit the
row is recorded in, when its cell holds one that gives that amount. A cell
holding a number follows no formula.
-}
rowFormula :: M.Map Text Double -> Double -> Text -> Double -> Maybe ExchangeFormula
rowFormula env factor raw amount = do
    text <- if isNumericFormula raw then Nothing else either (const Nothing) (Just . Expr.times factor) (Expr.translate Expr.SimaPro raw)
    value <- either (const Nothing) Just (Expr.evaluate Expr.Volca env text)
    if Expr.agrees value amount then Just (ExchangeFormula Nothing text) else Nothing

-- | What one of a unit is in the reference unit of its dimension, as 'canonicalRow' records it.
canonicalFactor :: UnitConversion.UnitConfig -> Text -> Double
canonicalFactor unitCfg unit = snd (canonicalRow unitCfg unit 1)

-- | True when a raw amount or allocation cell is a plain decimal literal (no formula).
isNumericFormula :: Text -> Bool
isNumericFormula = isJust . readAmount

{- | The reference unit of a row's dimension, and the row's amount in it.

Every row is recorded in the reference unit of its dimension (kg for a mass,
mj for an energy, m3 for a volume), so one flow carries one unit and a matrix
row never sums two of them. A unit the table does not know is left as written:
an import stays tolerant, and the matrix builder in "Database" surfaces the
unknown unit with its own message.
-}
canonicalRow :: UnitConversion.UnitConfig -> Text -> Double -> (Text, Double)
canonicalRow unitCfg unit amount =
    fromMaybe (unit, amount) (UnitConversion.normalizeToCanonical unitCfg unit amount)

{- | Convert a product row to exchange, flow, and unit in one pass, under the
role its section gives it: @Products@ rows are the reference and its
coproducts, @Avoided products@ rows are substitutions.

The declared amount is converted to the reference unit of its dimension by
'canonicalRow', reference product and coproduct alike. For the reference that
is what makes 'activityNormFactor' and the matrix column read per 1 base unit:
a reference declared as "1 ton" would otherwise produce impacts 1000x too
large. For a coproduct it is what lets the row carry the same identifier as
the input that consumes it elsewhere.
-}
productToExchange :: UnitConversion.UnitConfig -> M.Map Text Double -> TechRole -> ProductRow -> (Exchange, TechnosphereFlow, Unit)
productToExchange unitCfg env role ProductRow{..} =
    let reading = extractLocation prName
        cleanName = productNamed prName
        prodRowLoc = foldMap locatedLocation reading
        rawAmount = resolveAmount env prAmountRaw prAmount
        (effUnitName, amount) = canonicalRow unitCfg prUnit rawAmount
        flowUUID = generateFlowUUID cleanName ""
        unitUUID = generateUnitUUID effUnitName
        (pedigree, cleanedComment) = parsePedigreePrefix prComment
        exchange =
            TechnosphereExchange
                { techFlowId = flowUUID
                , techAmount = amount
                , techUnitId = unitUUID
                , techRole = role
                , techActivityLinkId = Nothing
                , techSupplierClaim = ClaimByProduct
                , -- Preserve the location encoded on the Products row (e.g.
                  -- WFLDB writes "Product (WFLDB)/m2/GLO U" while the
                  -- enclosing Process name may be "/CH"). The activity's
                  -- own location is set independently in makeActivity; this
                  -- field lets the cross-DB supplier index expose the
                  -- product under its declared geographic scope as well.
                  techLocation = readExchangeLocation prodRowLoc
                , techComment = cleanedComment
                , techPedigree = pedigree
                , techFormula = rowFormula env (canonicalFactor unitCfg prUnit) prAmountRaw amount
                , techShare = share
                , techClassification = M.fromList [("Category", prCategory) | not (T.null prCategory)]
                , techProperties = noProperties
                , techSpread = Nothing
                }
        -- A product row states its share of the block; an avoided product row
        -- has the same columns but names a substitution, not a share of anything.
        share = case role of
            ReferenceProduct -> Just (ShareDeclared declared)
            Coproduct -> Just (ShareDeclared declared)
            AvoidedProduct -> Nothing
            ReferenceInput -> Nothing
            Input -> Nothing
        declared =
            DeclaredShare
                { dsPercent = resolveAmount env prAllocRaw prAllocation
                , dsFormula = mfilter (not . isNumericFormula) (nonEmptyText prAllocRaw)
                , dsBy = Nothing
                }
        flow =
            TechnosphereFlow
                { tfId = flowUUID
                , tfName = cleanName
                , tfUnitId = unitUUID
                , tfSynonyms = M.empty
                , tfCAS = CasAbsent
                , tfSubstanceId = Nothing
                }
        unit = Unit{unitId = unitUUID, unitName = effUnitName, unitSymbol = effUnitName, unitComment = ""}
     in (exchange, flow, unit)

{- | Drop empty / whitespace-only text, decoding SimaPro's in-cell line
breaks: a multi-line comment is exported on one physical line with @\\x7f@
(DEL) separating the lines. Single normalisation point for comment cleanup.
-}
nonEmptyText :: Text -> Maybe Text
nonEmptyText t =
    let s = T.strip (T.replace "\x7f" "\n" t)
     in if T.null s then Nothing else Just s

{- | Split SimaPro's trailing comment column into the pedigree matrix (when
present at the start) and the cleaned free-text comment.

SimaPro encodes pedigree as a `(r,c,t,g,f)` quintuple with each value in
1..5. It is conventionally followed by a separator (`,` or `;`) and then
the user-authored comment. Examples:

* `"(3,3,2,1,2),"`                          → pedigree only, no comment
* `"(3,3,2,1,2),. Water must be added"`     → pedigree + comment
* `"Free comment with no pedigree"`         → no pedigree, comment as-is

Out-of-range or malformed digits return `(Nothing, Just raw)` so we never
silently drop data we cannot interpret.
-}
parsePedigreePrefix :: Text -> (Maybe Pedigree, Maybe Text)
parsePedigreePrefix raw =
    let trimmed = T.stripStart raw
     in case T.stripPrefix "(" trimmed of
            Nothing -> (Nothing, nonEmptyText trimmed)
            Just rest -> case T.breakOn ")" rest of
                (_, "") -> (Nothing, nonEmptyText trimmed)
                (inside, afterClose) ->
                    let digits = map T.strip (T.splitOn "," inside)
                        leftover = T.drop 1 afterClose -- drop ')'
                     in case traverse readDigit digits of
                            Just [r, c, t, g, f]
                                | Just ped <- mkPedigree r c t g f ->
                                    (Just ped, nonEmptyText (stripCommentSeparators leftover))
                            _ -> (Nothing, nonEmptyText trimmed)
  where
    readDigit txt = case T.unpack (T.strip txt) of
        s | all (`elem` ("0123456789" :: String)) s -> readMaybe s
        _ -> Nothing
    -- After the closing paren SimaPro emits e.g. ",", ", ", ",. ", ";" before
    -- the comment proper. Strip leading separators and whitespace.
    stripCommentSeparators = T.dropWhile (`elem` (",;. \t" :: String))

{- | Convert a technosphere row to its exchange, flow and unit.

A row whose amount is zero is kept like any other. Zero is a modelling
statement: an input the author disabled, or a parameter that evaluates to zero
in this scenario, and the file says so on purpose. Dropping it lost that
statement without a word, made the reader disagree with the writer, and left
the biosphere side (which never dropped a zero) reading a different rule from
the same file. Nothing downstream is disturbed by the coefficient itself: both
matrix builders skip a zero entry on their own.
-}
techRowToExchange :: UnitConversion.UnitConfig -> M.Map Text Double -> TechExchangeRow -> (Exchange, TechnosphereFlow, Unit)
techRowToExchange unitCfg env TechExchangeRow{..} =
    let reading = extractLocation terName
        cleanName = productNamed terName
        location = foldMap locatedLocation reading
        rowAmount = resolveAmount env terAmountRaw terAmount
        (effUnitName, resolvedAmount) = canonicalRow unitCfg terUnit rowAmount
        flowUUID = generateFlowUUID cleanName ""
        unitUUID = generateUnitUUID effUnitName
        (pedigree, cleanedComment) = parsePedigreePrefix terComment
        exchange =
            TechnosphereExchange
                { techFlowId = flowUUID
                , techAmount = resolvedAmount
                , techUnitId = unitUUID
                , techRole = Input
                , techActivityLinkId = Nothing
                , techSupplierClaim = ClaimByProduct
                , techLocation = readExchangeLocation location
                , techComment = cleanedComment
                , techPedigree = pedigree
                , techFormula = rowFormula env (canonicalFactor unitCfg terUnit) terAmountRaw resolvedAmount
                , techShare = Nothing
                , techClassification = M.empty
                , techProperties = noProperties
                , techSpread = fromRight Nothing (rowSpread rowAmount terSpread)
                }
        flow =
            TechnosphereFlow
                { tfId = flowUUID
                , tfName = cleanName
                , tfUnitId = unitUUID
                , tfSynonyms = M.empty
                , tfCAS = CasAbsent
                , tfSubstanceId = Nothing
                }
        unit = Unit{unitId = unitUUID, unitName = effUnitName, unitSymbol = effUnitName, unitComment = ""}
     in (exchange, flow, unit)

{- | Convert biosphere row to exchange, flow, and unit in one pass
The compartment parameter is the medium the section names; berCompartment is
the row-level sub-compartment ("high. pop.", "river", etc. or empty).

'Waste' is @Final waste flows@: waste that leaves the system with no treatment
modelled for it, hence elementary. The flow's UUID is hashed from the medium's
canonical spelling, and the method reader hashes the same one, so the two sides
of a CF match meet on it.
-}
bioRowToExchange :: UnitConversion.UnitConfig -> M.Map Text Double -> Bool -> Medium -> BioExchangeRow -> (Exchange, BiosphereFlow, Unit)
bioRowToExchange unitCfg env isInput compartment BioExchangeRow{..} =
    let
        -- Keep SimaPro's per-region flow variants (`Nitrogen dioxide, FR`,
        -- `Water, FR`, …) as distinct elementary flows. EF 3.1 (and any
        -- SimaPro-style method) characterises them via suffix-keyed CFs of
        -- matching name, so collapsing them to a canonical name breaks
        -- per-region characterisation (Water use net cancellation, regional
        -- AWaRe CFs). Universal-CF matching still works through the
        -- (name, medium) fallback cascade by virtue of synonym fan-out.
        cleanName = berName
        -- UUID input goes through the shared normalizer so this side and
        -- 'Method.ParserSimaPro' agree on the hash, regardless of sub-
        -- compartment case or the SimaPro CF placeholder '(unspecified)'
        -- (which inventory rows leave blank in the same medium).
        rowAmount = resolveAmount env berAmountRaw berAmount
        (effUnitName, amount) = canonicalRow unitCfg berUnit rowAmount
        flowUUID = generateFlowUUID cleanName (normalizeSimaProCompartment (mediumText compartment) berCompartment)
        unitUUID = generateUnitUUID effUnitName
        subcomp = if T.null berCompartment then Nothing else Just berCompartment
        (pedigree, cleanedComment) = parsePedigreePrefix berComment
        exchange =
            BiosphereExchange
                { bioFlowId = flowUUID
                , bioAmount = amount
                , bioUnitId = unitUUID
                , bioDirection = if isInput then Resource else Emission
                , bioLocation = ""
                , bioComment = cleanedComment
                , bioPedigree = pedigree
                , bioFormula = rowFormula env (canonicalFactor unitCfg berUnit) berAmountRaw amount
                , bioSpread = fromRight Nothing (rowSpread rowAmount berSpread)
                }
        flow =
            BiosphereFlow
                { bfId = flowUUID
                , bfName = cleanName
                , bfUnitId = unitUUID
                , bfSynonyms = M.empty
                , bfCAS = CasAbsent
                , bfSubstanceId = Nothing
                , bfCompartment = Just (Compartment compartment subcomp)
                }
        unit = Unit{unitId = unitUUID, unitName = effUnitName, unitSymbol = effUnitName, unitComment = ""}
     in
        (exchange, flow, unit)

-- ============================================================================
-- Encoding Conversion
-- ============================================================================

{- | Ensure ByteString is proper UTF-8, converting from Windows-1252 if needed.
SimaPro CSV files use Windows-1252 encoding (no encoding header in the format).
Handles three cases:
  1. Already valid UTF-8 with no C1 controls -> pass through
  2. Valid UTF-8 but contains C1 controls (bad prior conversion) -> fix C1 chars
  3. Raw Windows-1252 bytes (not valid UTF-8) -> full Win-1252 decode
-}
ensureUtf8 :: BS.ByteString -> BS.ByteString
ensureUtf8 bs = case TE.decodeUtf8' bs of
    Right text
        | T.any isC1Control text -> TE.encodeUtf8 (fixWindows1252Controls text)
        | otherwise -> bs -- Already proper UTF-8, no changes needed
    Left _ -> TE.encodeUtf8 (decodeWindows1252 bs)
  where
    isC1Control c = c >= '\x0080' && c <= '\x009F'

{- | Decode raw Windows-1252 bytes to Text.
decodeLatin1 maps each byte to the same-valued Unicode codepoint,
then fixWindows1252Controls corrects the 0x80-0x9F range.
-}
decodeWindows1252 :: BS.ByteString -> Text
decodeWindows1252 = fixWindows1252Controls . TE.decodeLatin1

{- | Map C1 control characters (U+0080-U+009F) to their Windows-1252 equivalents.
These control characters never appear in real text; when present, they're
always Win-1252 bytes that were incorrectly mapped to Unicode codepoints.
-}
fixWindows1252Controls :: Text -> Text
fixWindows1252Controls = T.map fixChar
  where
    fixChar '\x0080' = '\x20AC' -- Euro sign
    fixChar '\x0082' = '\x201A' -- Single low-9 quotation mark
    fixChar '\x0083' = '\x0192' -- Latin small f with hook
    fixChar '\x0084' = '\x201E' -- Double low-9 quotation mark
    fixChar '\x0085' = '\x2026' -- Horizontal ellipsis
    fixChar '\x0086' = '\x2020' -- Dagger
    fixChar '\x0087' = '\x2021' -- Double dagger
    fixChar '\x0088' = '\x02C6' -- Modifier letter circumflex
    fixChar '\x0089' = '\x2030' -- Per mille sign
    fixChar '\x008A' = '\x0160' -- Latin capital S with caron
    fixChar '\x008B' = '\x2039' -- Single left-pointing angle quote
    fixChar '\x008C' = '\x0152' -- Latin capital ligature OE
    fixChar '\x008E' = '\x017D' -- Latin capital Z with caron
    fixChar '\x0091' = '\x2018' -- Left single quotation mark
    fixChar '\x0092' = '\x2019' -- Right single quotation mark
    fixChar '\x0093' = '\x201C' -- Left double quotation mark
    fixChar '\x0094' = '\x201D' -- Right double quotation mark
    fixChar '\x0095' = '\x2022' -- Bullet
    fixChar '\x0096' = '\x2013' -- En dash
    fixChar '\x0097' = '\x2014' -- Em dash
    fixChar '\x0098' = '\x02DC' -- Small tilde
    fixChar '\x0099' = '\x2122' -- Trade mark sign
    fixChar '\x009A' = '\x0161' -- Latin small s with caron
    fixChar '\x009B' = '\x203A' -- Single right-pointing angle quote
    fixChar '\x009C' = '\x0153' -- Latin small ligature oe
    fixChar '\x009E' = '\x017E' -- Latin small z with caron
    fixChar '\x009F' = '\x0178' -- Latin capital Y with diaeresis
    fixChar c = c

-- ============================================================================
-- Main Parser
-- ============================================================================

-- ============================================================================
-- Parallel Parsing Helpers
-- ============================================================================

{- | Extract SimaProConfig from header lines (lines starting with '{').
Stops at the first non-header, non-empty line.
-}
extractConfig :: [BS.ByteString] -> SimaProConfig
extractConfig ls = (foldl' step defaultConfig headers){spTool = banner}
  where
    headers = filter (not . BS.null) . map stripBytes $ takeWhile isHeaderOrEmpty ls
    isHeaderOrEmpty l = let s = stripBytes l in BS.null s || BS8.isPrefixOf "{" s
    step cfg line = case parseHeaderLine line of
        Just (key, value) -> updateConfigFromHeader cfg key value
        Nothing -> cfg
    -- The first line names the tool that wrote the file, unless the file has
    -- no banner and starts with what it holds.
    banner :: Maybe Text
    banner = case parseHeaderLine <$> listToMaybe headers of
        Just (Just (tool, ""))
            | BS8.map toLower tool `notElem` ["processes", "methods", "product stages"] -> nonEmptyText (decodeBS tool)
        _ -> Nothing

{- | The export a file's header describes, when it names the tool that wrote it.
A date or a time the header writes in a way that does not read is left out, and
'exportWarnings' says so.
-}
exportStamp :: SimaProConfig -> Maybe ExportStamp
exportStamp cfg = stamp <$> spTool cfg
  where
    stamp :: Text -> ExportStamp
    stamp tool =
        ExportStamp
            { exportTool = tool
            , exportFormatVersion = spFormatVersion cfg
            , exportDate = statedDay (exportDay cfg)
            , exportTime = readClock =<< spExportTime cfg
            , exportProject = spProject cfg
            }

-- | The header's export date, read in the short date format the header declares.
exportDay :: SimaProConfig -> StatedDate
exportDay cfg = maybe DateBlank (readStatedDate cfg) (spExportDate cfg)

-- | A time as a SimaPro header writes it, @17:56:59@.
readClock :: Text -> Maybe TimeOfDay
readClock = parseTimeM False defaultTimeLocale "%-H:%M:%S" . T.unpack

-- | The versions of the CSV format this reader was written against.
knownFormatVersions :: [Text]
knownFormatVersions = ["9.0.0"]

-- | What the load says about a header it could not take as written.
exportWarnings :: SimaProConfig -> [Text]
exportWarnings cfg =
    catMaybes
        [ (\reason -> "header Date " <> reason <> ": the export is read with no date") <$> dateProblem (exportDay cfg)
        , mfilter (isNothing . readClock) (spExportTime cfg) <&> \t ->
            "header Time \"" <> t <> "\" is not a time written H:mm:ss: the export is read with no time"
        , if isNothing (spTool cfg) && any isJust [spExportDate cfg, spExportTime cfg, spProject cfg]
            then Just "the header states an export but names no tool on its first line: the export is read with no stamp"
            else Nothing
        , mfilter (`notElem` knownFormatVersions) (spFormatVersion cfg) <&> \v ->
            "CSV Format version " <> v <> " is not one this reader was written against (" <> T.intercalate ", " knownFormatVersions <> "): it is read as if it were"
        ]
  where
    dateProblem :: StatedDate -> Maybe Text
    dateProblem = \case
        DateStated _ -> Nothing
        DateBlank -> Nothing
        DateZero -> Just "is the date SimaPro writes for none (30 December 1899)"
        DateZeroOrDay -> Just "30/12/99 with a two-digit year is either the date SimaPro writes for none or 30 December 1999"
        DateUnreadable reason -> Just reason

{- | A file's lines, with the CR of a Windows line ending removed.

Called on a range rather than on the file, and called afresh wherever lines are
wanted, so that the list is consumed as it is produced. Naming one for the whole
file and reading it twice is what materialises nine million slices.
-}
linesOf :: BS.ByteString -> [BS.ByteString]
linesOf = map stripCR . BS8.lines
  where
    stripCR :: BS.ByteString -> BS.ByteString
    stripCR bs = fromMaybe bs (BS.stripSuffix "\r" bs)

{- | Cut the file into roughly @n@ ranges, each ending just past an @End@ line.

Ranges of bytes rather than runs of lines: a worker then walks its own slice and
the file's lines never exist all at once. Cutting only just past an @End@ is what
keeps a block whole, and it is the same boundary a run of lines was cut at.

Balanced by bytes, where runs of lines were balanced by block count. Blocks vary
in size far more than they vary in number, so bytes is the better share of the
work, and neither is exact.
-}
workerRanges :: Int -> BS.ByteString -> [BS.ByteString]
workerRanges n bs
    | n <= 1 || BS.length bs <= n = [bs]
    | otherwise = cut bs
  where
    target :: Int
    target = BS.length bs `div` n

    cut :: BS.ByteString -> [BS.ByteString]
    cut s
        | BS.null s = []
        | otherwise = case endBoundary s of
            Nothing -> [s]
            Just k -> BS.take k s : cut (BS.drop k s)

    -- The offset just past the first whole @End@ line at or after the target.
    endBoundary :: BS.ByteString -> Maybe Int
    endBoundary s = nextLine target >>= scan
      where
        -- Start at a line boundary: a cut that lands mid-line must not read the
        -- remainder of that line as though it were a line of its own.
        nextLine :: Int -> Maybe Int
        nextLine i
            | i >= BS.length s = Nothing
            | otherwise = (\j -> i + j + 1) <$> BS8.elemIndex '\n' (BS.drop i s)

        scan :: Int -> Maybe Int
        scan i = case BS8.elemIndex '\n' (BS.drop i s) of
            Nothing -> Nothing
            Just j
                | stripBytes (BS.take j (BS.drop i s)) == "End" -> Just (i + j + 1)
                | otherwise -> scan (i + j + 1)

-- | An accumulator ready to fold over a range, reading its blocks the way the sink says.
emptyParseAcc :: SimaProConfig -> BlockSink -> ParseAcc
emptyParseAcc cfg sink =
    ParseAcc
        { paConfig = cfg
        , paSink = sink
        , paState = BetweenBlocks
        , paInProcess = False
        , paCurrentBlock = emptyProcessBlock
        , paActivities = []
        , paTechFlows = M.empty
        , paBioFlows = M.empty
        , paUnits = M.empty
        , paFallbacks = []
        , paDateNotes = []
        , paNameOnlyBlocks = []
        , paUnreadableSpreads = []
        , paLineNum = 0
        , paDbInputParams = []
        , paDbCalcParams = []
        , paProjInputParams = []
        , paProjCalcParams = []
        , paSubstanceCAS = []
        , paLibraryFields = []
        , paSystems = []
        , paLiterature = []
        }

{- | First pass over a range: what it declares for the whole file. It keeps no
block, so it costs a walk and holds kilobytes.
-}
scanGlobals :: SimaProConfig -> BS.ByteString -> FileGlobals
scanGlobals cfg range =
    FileGlobals
        { fgParams =
            GlobalParams
                { gpDbInput = paDbInputParams finalAcc
                , gpDbCalc = paDbCalcParams finalAcc
                , gpProjInput = paProjInputParams finalAcc
                , gpProjCalc = paProjCalcParams finalAcc
                }
        , -- Restore file order (rows accumulate reversed): downstream the
          -- first binding of a name wins, and "first" must mean the file's.
          fgSubstanceCAS = reverse (paSubstanceCAS finalAcc)
        , fgSystems = reverse (paSystems finalAcc)
        , fgLiterature = reverse (paLiterature finalAcc)
        }
  where
    finalAcc :: ParseAcc
    finalAcc = foldl' processLine (emptyParseAcc cfg CollectGlobals) (linesOf range)

{- | Second pass over a range: the activities its blocks become, converted block
by block as each one closes.
-}
parseWorkerRange :: SimaProConfig -> UnitConversion.UnitConfig -> GlobalParams -> BS.ByteString -> WorkerResult
parseWorkerRange cfg unitCfg gp range =
    WorkerResult
        { wrActivities = reverse (paActivities finalAcc)
        , wrTechFlows = paTechFlows finalAcc
        , wrBioFlows = paBioFlows finalAcc
        , wrUnits = paUnits finalAcc
        , wrFallbacks = reverse (paFallbacks finalAcc)
        , wrDateNotes = reverse (paDateNotes finalAcc)
        , wrNameOnlyBlocks = reverse (paNameOnlyBlocks finalAcc)
        , wrUnreadableSpreads = reverse (paUnreadableSpreads finalAcc)
        }
  where
    finalAcc :: ParseAcc
    finalAcc = foldl' processLine (emptyParseAcc cfg (Convert unitCfg gp)) (linesOf range)

{- | What the load says about the dates it did not keep. An unreadable one is
named, block by block, since each is a fault in the file; the zero is SimaPro's
own way of storing no date, so it is counted once.
-}
dateWarnings :: [DateNote] -> [Text]
dateWarnings notes =
    [ "process '" <> name <> "': Date " <> reason <> "; the process is read with no date"
    | DateNote name (DateUnreadable reason) <- notes
    ]
        ++ [ T.pack (show zeros) <> " processes write the date SimaPro writes for none (30 December 1899): read as no date"
           | let zeros = length [() | DateNote _ DateZero <- notes]
           , zeros > 0
           ]
        ++ [ T.pack (show twoWays) <> " processes write 30/12/99 under a two-digit year, either the date SimaPro writes for none or 30 December 1999: read as no date"
           | let twoWays = length [() | DateNote _ DateZeroOrDay <- notes]
           , twoWays > 0
           ]

{- | Fill empty biosphere-flow CAS from the @(name, CAS)@ pairs a SimaPro
export lists in its trailing substance registry. Holes only – reuses
'fillBioFlowCAS', so a CAS the flow already carries is never overwritten. A
registry binding one name to two different CAS follows the runtime registry's
rule (the first wins, a valid one before a text that is not one) and the
conflicts come back for the caller to report. A no-op when the file had no
registry.
-}
fillCASFromRegistry :: [(Text, Text)] -> BioFlowDB -> (BioFlowDB, [(NormName, (Cas, Cas))])
fillCASFromRegistry substanceCAS db = (fillBioFlowCAS bindings db, conflicts)
  where
    (bindings, conflicts) =
        casBindings . sortOn (isNothing . validCas . snd) $
            [ (NormName (normalizeName nm), readCas cas)
            | (nm, cas) <- substanceCAS
            ]

-- ============================================================================
-- Main Entry Point
-- ============================================================================

{- | Parse a SimaPro CSV file
Handles Windows-1252/Latin-1 encoding common in SimaPro exports.

Reference-product amounts are normalized to the canonical base unit of their
dimension (e.g. 1 t → 1000 kg) during parsing, so downstream matrix
construction yields per-base-unit columns.
-}

{- | Index flows by their identifier, refusing a pair that disagrees on the unit.

Two rows of the same name and compartment land on one entry. When their units
convert into each other the conversion at ingest has already brought both to
the reference unit of the dimension, so they agree. When no conversion relates
them -- an energy against a mass -- nothing can make them one flow, and
'M.fromList' would silently keep whichever row came last. Refuse the file
instead, naming the flow and both units.
-}
indexFlows :: M.Map UUID.UUID Text -> (a -> FlowInUnit) -> (a -> Text) -> [a] -> Either Text (M.Map UUID.UUID a)
indexFlows unitNames key nameOfFlow = foldM add M.empty
  where
    add acc flow =
        let FlowInUnit{fiuFlow = flowId, fiuUnit = unitRef} = key flow
         in case fiuUnit . key <$> M.lookup flowId acc of
                Just seen
                    | seen /= unitRef ->
                        Left $
                            "flow '"
                                <> nameOfFlow flow
                                <> "' is written in two units that no conversion relates ('"
                                <> nameOf seen
                                <> "' and '"
                                <> nameOf unitRef
                                <> "'), so they cannot be one flow"
                _ -> Right (M.insert flowId flow acc)
    nameOf u = M.findWithDefault (UUID.toText u) u unitNames

{- | The units a SimaPro file declares for itself, in its @Units@ block: one
row of @name;quantity;conversion;reference unit@ between a line reading
@Units@ and the next @End@. The quantity is the file's own word for the
dimension and is not read: the dimension comes from the reference unit, which
is the one row of its quantity that states itself.
-}
unitDeclarations :: SimaProConfig -> [BS.ByteString] -> [UnitConversion.UnitDeclaration]
unitDeclarations cfg = mapMaybe row . takeWhile (/= "End") . drop 1 . dropWhile (/= "Units")
  where
    row :: BS.ByteString -> Maybe UnitConversion.UnitDeclaration
    row line = case splitCSV (spDelimiter cfg) line of
        (name : _quantity : howMany : reference : _)
            | not (BS.null name)
            , not (BS.null reference) ->
                UnitConversion.UnitDeclaration (decodeBS name) (decodeBS reference)
                    <$> readAmount (Expr.normalizeExpr (spDecimal cfg) (decodeBS howMany))
        _ -> Nothing

-- | What a SimaPro CSV file holds, read: its processes, the flows and units they name, and what the file says about itself.
data SimaProFile = SimaProFile
    { spfActivities :: ![Activity]
    , spfTechFlows :: !TechFlowDB
    , spfBioFlows :: !BioFlowDB
    , spfWasteFlows :: !WasteFlowDB
    , spfUnits :: !UnitDB
    , spfDocumentation :: !DatabaseDocumentation
    , spfParameters :: !(M.Map Text Parameter)
    }

parseSimaProCSV :: UnitConversion.UnitConfig -> FilePath -> IO (Either Text SimaProFile)
parseSimaProCSV unitCfg path = do
    reportProgress Info $ "Loading SimaPro CSV file: " ++ path
    startTime <- getCurrentTime

    -- Read as ByteString and convert from Windows-1252 to proper UTF-8.
    rawContent <- BS.readFile path
    let !utf8Content = ensureUtf8 rawContent

    -- Extract config from header (fast, sequential, ~5 lines)
    let !cfg = extractConfig (linesOf utf8Content)
    mapM_ (reportProgress Warning . T.unpack) (exportWarnings cfg)

    -- A file carries its own unit table, and it is the one its amounts were
    -- written against: a spelling the shipped table never had, or a size it has
    -- differently, is settled here rather than guessed at row by row.
    let (fileUnits, unitNotes) = UnitConversion.addDeclaredUnits unitCfg (unitDeclarations cfg (linesOf utf8Content))
    forM_ unitNotes (reportProgress Warning . T.unpack)

    numWorkers <- getNumCapabilities
    let ranges = workerRanges numWorkers utf8Content

    reportProgress Info $ printf "Parsing with %d parallel workers" numWorkers
    reportColdLoad

    -- First pass: only what the file declares for every block in it. A block
    -- cannot be converted before this is known, and knowing it is what lets the
    -- second pass convert each block where it closes instead of keeping it.
    globals <- mconcat <$> mapConcurrently (evaluate . force . scanGlobals cfg) ranges
    let globalParams = fgParams globals
        substanceCAS = fgSubstanceCAS globals

    -- Second pass: each range folded to the activities and flows it yields.
    results <- mapConcurrently (evaluate . force . parseWorkerRange cfg fileUnits globalParams) ranges

    -- Surface every amount the conversion replaced with its lenient fallback:
    -- a number that silently shrinks is worse than a warned one.
    let fallbacks = concatMap wrFallbacks results
    forM_ fallbacks $ \(name, raw, fallback) ->
        reportProgress Warning $
            printf
                "amount '%s' in '%s' is neither a number nor a resolvable expression; using %g"
                (T.unpack raw)
                (T.unpack name)
                fallback
    mapM_ (reportProgress Warning . T.unpack) (dateWarnings (concatMap wrDateNotes results))
    -- One line per file: a file can hold thousands of such rows.
    case concatMap wrUnreadableSpreads results of
        [] -> pure ()
        spreads@(UnreadableSpread{usProcess = process, usRow = row, usReason = reason} : _) ->
            reportProgress Warning $
                printf
                    "%d exchange rows state a distribution that does not read, and keep a fixed amount; the first, '%s' in '%s': %s"
                    (length spreads)
                    (T.unpack row)
                    (T.unpack process)
                    (T.unpack reason)
    forM_ (concatMap wrNameOnlyBlocks results) $ \name ->
        reportProgress Warning $
            printf "process '%s' has no Process line above its Process name; read as a process" (T.unpack name)
    let (activities, ambiguousIds) = dropAmbiguousNativeIds (concatMap wrActivities results)
    forM_ ambiguousIds $ \nativeId ->
        reportProgress Warning $
            printf
                "process identifier '%s' names more than one process; those blocks are identified by name and location instead"
                (T.unpack nativeId)
    -- Each worker already keeps one record per (flow, unit): what reaches
    -- 'indexFlows' is a few thousand per range rather than one per exchange row.
    let
        allTechFlows = concatMap (M.elems . wrTechFlows) results
        allBioFlows = concatMap (M.elems . wrBioFlows) results

    -- Build deduplicated maps – UUID disjointness across kinds is guaranteed
    -- by construction: a technosphere flow hashes with an empty compartment, an
    -- elementary one with the compartment of the section it came from.
    -- Units of one id are one record, so which worker's copy survives is moot.
    let unitDB = M.unions (map wrUnits results)
        unitNames = M.map unitName unitDB
        indexed = do
            techFlowDB <- indexFlows unitNames techFlowInUnit tfName allTechFlows
            -- Fill empty flow CAS from the file's own substance registry (the
            -- trailing name;unit;cas blocks) so the native CAS bridge fires on
            -- a SimaPro export, which otherwise carries no per-flow CAS at all.
            bioIndexed <- indexFlows unitNames bioFlowInUnit bfName allBioFlows
            pure (techFlowDB, fillCASFromRegistry substanceCAS bioIndexed)

    case indexed of
        Left err -> pure (Left err)
        Right (techFlowDB, (bioFlowDB, casConflicts)) -> do
            forM_ (shadowedByProject (fgParams globals)) $ \name ->
                reportProgress Warning $
                    printf "project parameter '%s' replaces the database parameter of the same name" (T.unpack name)
            forM_ casConflicts $ \(NormName n, (kept, ignored)) ->
                reportProgress Warning $
                    printf
                        "substance registry binds '%s' to two CAS (%s kept, %s ignored)"
                        (T.unpack n)
                        (foldMap T.unpack (statedCas kept))
                        (foldMap T.unpack (statedCas ignored))

            -- Force evaluation before returning
            let !numActivities = length activities
            let !numTechFlows = M.size techFlowDB
            let !numBioFlows = M.size bioFlowDB
            let !numBioFlowsCAS = length [() | f <- M.elems bioFlowDB, bfCAS f /= CasAbsent]
            let !numUnits = M.size unitDB

            endTime <- getCurrentTime
            let duration = realToFrac (diffUTCTime endTime startTime) :: Double
            reportProgress Info $ printf "SimaPro parsing completed in %.2fs:" duration
            reportProgress Info $ printf "  Activities: %d processes" numActivities
            reportProgress Info $ printf "  Technosphere flows: %d unique" numTechFlows
            reportProgress Info $ printf "  Biosphere flows: %d unique (%d carry a CAS)" numBioFlows numBioFlowsCAS
            reportProgress Info $ printf "  Waste flows: %d unique" (0 :: Int)
            reportProgress Info $ printf "  Units: %d unique" numUnits

            return . Right $
                SimaProFile
                    { spfActivities = activities
                    , spfTechFlows = techFlowDB
                    , spfBioFlows = bioFlowDB
                    , spfWasteFlows = M.empty
                    , spfUnits = unitDB
                    , spfDocumentation =
                        DatabaseDocumentation
                            { dbdocExport = exportStamp cfg
                            , dbdocSystems = fgSystems globals
                            , dbdocLiterature = fgLiterature globals
                            }
                    , spfParameters = globalParameters (fgParams globals)
                    }
