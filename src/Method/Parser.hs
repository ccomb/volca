{-# LANGUAGE OverloadedStrings #-}

{- | Parser for ILCD LCIA Method XML files using Xeno SAX parser.

Parses the Environmental Footprint LCIA method format to extract
characterization factors for impact assessment.
-}
module Method.Parser (
    parseMethodFile,
    parseMethodBytes,
    parseMethodFileWithFlows,
    parseMethodBytesWithFlows,
    extractFlowName,
    extractCompartmentFromDesc,
) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Xeno.SAX as X

import Amount (readAmount, refusingUnread)
import EcoSpold.Common (bsToText, isElement)
import ILCD.Common (readILCDFile)
import Method.FlowResolver (ILCDFlowInfo (..))
import Method.Types
import SubstanceRegistry (Cas (..))

-- | Parse an ILCD LCIA Method XML file
parseMethodFile :: FilePath -> IO (Either String Method)
parseMethodFile = parseMethodFileWithFlows M.empty

-- | Parse with ILCD flow info enrichment
parseMethodFileWithFlows :: M.Map UUID ILCDFlowInfo -> FilePath -> IO (Either String Method)
parseMethodFileWithFlows flowInfo path = do
    whole <- readILCDFile path
    return $ maybe (Left "the file is cut short: its first element is never closed") (parseMethodBytesWithFlows flowInfo) whole

-- | Parse ILCD LCIA Method XML from ByteString
parseMethodBytes :: BS.ByteString -> Either String Method
parseMethodBytes = parseMethodBytesWithFlows M.empty

-- | Parse with ILCD flow info enrichment
parseMethodBytesWithFlows :: M.Map UUID ILCDFlowInfo -> BS.ByteString -> Either String Method
parseMethodBytesWithFlows flowInfo bytes =
    case X.fold openTag attribute endOpen textHandler closeTag cdataHandler initialState bytes of
        Left err -> Left $ "XML parse error: " ++ show err
        Right state -> buildMethod flowInfo state

-- | Parser state accumulator
data ParseState = ParseState
    { psMethodId :: !Text
    , psMethodName :: !Text
    , psDescription :: !Text
    , psUnit :: !Text
    , psCategory :: !Text
    , psMethodology :: !Text
    , psFactors :: ![MethodCF]
    , psUnread :: ![Text] -- factor values and directions that do not read (reversed)
    , -- Current factor being parsed
      psCurrentFlowId :: !Text
    , psCurrentFlowURI :: !Text
    , psCurrentFlowName :: !Text
    , psCurrentDirection :: !Text
    , psCurrentValue :: !Text
    , psCurrentLocation :: !Text -- per-country CF location (e.g. "CH"), empty = global
    , -- Context tracking
      psPath :: ![BS.ByteString] -- Stack of element names
    , psInFactor :: !Bool
    , psInRefQuantity :: !Bool -- Inside referenceQuantity element
    , psTextAccum :: ![BS.ByteString] -- Accumulated text content
    }

initialState :: ParseState
initialState =
    ParseState
        { psMethodId = ""
        , psMethodName = ""
        , psDescription = ""
        , psUnit = ""
        , psCategory = ""
        , psMethodology = ""
        , psFactors = []
        , psUnread = []
        , psCurrentFlowId = ""
        , psCurrentFlowURI = ""
        , psCurrentFlowName = ""
        , psCurrentDirection = ""
        , psCurrentValue = ""
        , psCurrentLocation = ""
        , psPath = []
        , psInFactor = False
        , psInRefQuantity = False
        , psTextAccum = []
        }

-- | Handle opening tags - update path and context
openTag :: ParseState -> BS.ByteString -> ParseState
openTag state tagName =
    let newPath = tagName : psPath state
        newInFactor = psInFactor state || isElement tagName "factor"
        newInRefQuantity = psInRefQuantity state || isElement tagName "referenceQuantity"
     in state
            { psPath = newPath
            , psInFactor = newInFactor
            , psInRefQuantity = newInRefQuantity
            , psTextAccum = []
            }

-- | Handle attributes
attribute :: ParseState -> BS.ByteString -> BS.ByteString -> ParseState
attribute state attrName attrValue
    -- Capture flow UUID from referenceToFlowDataSet
    | psInFactor state && attrName == "refObjectId" && inFlowRef =
        state{psCurrentFlowId = bsToText attrValue}
    -- Capture URI as secondary UUID source
    | psInFactor state && attrName == "uri" && inFlowRef =
        state{psCurrentFlowURI = bsToText attrValue}
    | otherwise = state
  where
    inFlowRef = case psPath state of
        (x : _) -> isElement x "referenceToFlowDataSet"
        _ -> False

-- | Handle end of opening tag (after all attributes processed)
endOpen :: ParseState -> BS.ByteString -> ParseState
endOpen state _tagName = state

-- | Handle text content
textHandler :: ParseState -> BS.ByteString -> ParseState
textHandler state text =
    state{psTextAccum = text : psTextAccum state}

-- | Handle CDATA sections (treat same as text)
cdataHandler :: ParseState -> BS.ByteString -> ParseState
cdataHandler = textHandler

-- | Handle closing tags
closeTag :: ParseState -> BS.ByteString -> ParseState
closeTag state tagName
    -- End of factor element - build the CF (enrichment happens in buildMethod)
    | isElement tagName "factor" && psInFactor state =
        let flowUUID = resolveFlowUUID (psCurrentFlowId state) (psCurrentFlowURI state)
            flowName = extractFlowName (psCurrentFlowName state)
            place = if T.null (psCurrentLocation state) then "" else " in " <> psCurrentLocation state
            named written = "'" <> written <> "' for '" <> flowName <> "' (" <> UUID.toText flowUUID <> ")" <> place
            read' = readAmount (psCurrentValue state)
            direction' = parseDirection (psCurrentDirection state)
            unread =
                [named (psCurrentValue state) | isNothing read']
                    <> ["exchangeDirection " <> named (psCurrentDirection state) | isNothing direction']
            factor direction value =
                MethodCF
                    { mcfFlowRef = flowUUID
                    , mcfFlowName = flowName
                    , mcfDirection = direction
                    , mcfValue = value
                    , mcfCompartment = extractCompartmentFromDesc (psCurrentFlowName state)
                    , mcfCAS = CasAbsent -- enriched in buildMethod from flow XMLs
                    , mcfUnit = psUnit state
                    , mcfConsumerLocation =
                        if T.null (psCurrentLocation state)
                            then Nothing
                            else Just (psCurrentLocation state)
                    }
         in state
                { psPath = dropPath
                , psInFactor = False
                , psFactors = maybe id (:) (factor <$> direction' <*> read') (psFactors state)
                , psUnread = unread <> psUnread state
                , psCurrentFlowId = ""
                , psCurrentFlowURI = ""
                , psCurrentFlowName = ""
                , psCurrentDirection = ""
                , psCurrentValue = ""
                , psCurrentLocation = ""
                , psTextAccum = []
                }
    -- UUID element - capture method UUID (only the first one, not flow UUIDs)
    | isElement tagName "UUID" && T.null (psMethodId state) && not (psInFactor state) =
        state
            { psPath = dropPath
            , psMethodId = accumulatedText
            , psTextAccum = []
            }
    -- Method name (only first one at top level)
    | isElement tagName "name" && T.null (psMethodName state) && not (psInFactor state) =
        state
            { psPath = dropPath
            , psMethodName = accumulatedText
            , psTextAccum = []
            }
    -- General comment (description)
    | isElement tagName "generalComment" =
        state
            { psPath = dropPath
            , psDescription = accumulatedText
            , psTextAccum = []
            }
    -- Impact category
    | isElement tagName "impactCategory" =
        state
            { psPath = dropPath
            , psCategory = accumulatedText
            , psTextAccum = []
            }
    -- Methodology
    | isElement tagName "methodology" =
        state
            { psPath = dropPath
            , psMethodology = accumulatedText
            , psTextAccum = []
            }
    -- Short description - could be unit or flow name depending on context
    | isElement tagName "shortDescription" =
        if psInFactor state
            then
                state
                    { psPath = dropPath
                    , psCurrentFlowName = accumulatedText
                    , psTextAccum = []
                    }
            -- Only capture unit when inside referenceQuantity element
            else
                if psInRefQuantity state && T.null (psUnit state)
                    then
                        state
                            { psPath = dropPath
                            , psUnit = accumulatedText
                            , psTextAccum = []
                            }
                    else state{psPath = dropPath, psTextAccum = []}
    -- End of referenceQuantity element
    | isElement tagName "referenceQuantity" =
        state
            { psPath = dropPath
            , psInRefQuantity = False
            , psTextAccum = []
            }
    -- Exchange direction (Input/Output)
    | isElement tagName "exchangeDirection" =
        state
            { psPath = dropPath
            , psCurrentDirection = accumulatedText
            , psTextAccum = []
            }
    -- Mean value (CF value)
    | isElement tagName "meanValue" =
        state
            { psPath = dropPath
            , psCurrentValue = accumulatedText
            , psTextAccum = []
            }
    -- Per-country location for regionalized CFs (e.g. <location>CH</location>)
    | isElement tagName "location" && psInFactor state =
        state
            { psPath = dropPath
            , psCurrentLocation = accumulatedText
            , psTextAccum = []
            }
    -- Default: just pop the path
    | otherwise =
        state{psPath = dropPath, psTextAccum = []}
  where
    dropPath = case psPath state of
        (_ : rest) -> rest
        [] -> []
    accumulatedText = T.strip $ T.concat $ reverse $ map bsToText (psTextAccum state)

-- | Build the final Method from parsed state, enriching CFs with flow XML data
buildMethod :: M.Map UUID ILCDFlowInfo -> ParseState -> Either String Method
buildMethod flowInfo state = do
    when (T.null (psMethodId state)) $
        Left "Missing impact category UUID"
    when (T.null (psMethodName state)) $
        Left "Missing impact category name"

    methodUUID <- case UUID.fromText (psMethodId state) of
        Just u -> Right u
        Nothing -> Left $ "Invalid impact category UUID: " ++ T.unpack (psMethodId state)

    let factors = reverse (psFactors state)
        enrichedFactors = map (enrichCF flowInfo) factors

    refusingUnread (reverse (psUnread state)) $
        Method
            { methodId = methodUUID
            , methodName = psMethodName state
            , methodDescription =
                if T.null (psDescription state)
                    then Nothing
                    else Just (psDescription state)
            , methodUnit = if T.null (psUnit state) then "unknown" else psUnit state
            , methodCategory = if T.null (psCategory state) then "unknown" else psCategory state
            , methodMethodology =
                if T.null (psMethodology state)
                    then Nothing
                    else Just (psMethodology state)
            , methodFactors = enrichedFactors
            }

{- | Enrich a MethodCF with data from ILCD flow XMLs. When a flow file exists it
is the authority for all three fields: a flow file without a categorization
block means the flow has no compartment, so the name-derived guess from the
method file's shortDescription must not survive (it would fabricate a
compartment for any flow whose name merely contains "Resources" or
"Emissions to ..."). The shortDescription fallback only applies when the
package ships no flow file at all.
-}
enrichCF :: M.Map UUID ILCDFlowInfo -> MethodCF -> MethodCF
enrichCF flowInfo cf = case M.lookup (mcfFlowRef cf) flowInfo of
    Nothing -> cf -- no flow XML found, keep fallback data from shortDescription
    Just info ->
        cf
            { mcfFlowName = ilcdBaseName info -- proper baseName replaces extracted name
            , mcfCompartment = ilcdCompartment info
            , mcfCAS = ilcdCAS info
            }

-- | Resolve flow UUID: prefer refObjectId, fall back to extracting UUID from URI path
resolveFlowUUID :: Text -> Text -> UUID
resolveFlowUUID refId uri
    | not (T.null refId), Just u <- UUID.fromText refId = u
    | not (T.null uri) = extractUUIDFromURI uri
    | otherwise = UUID.nil

-- | Extract UUID from a URI like "../flows/08a91e70-3ddc-11dd-a2a8-0050c2490048.xml"
extractUUIDFromURI :: Text -> UUID
extractUUIDFromURI uri =
    let filename = T.takeWhileEnd (/= '/') uri
        stem = fromMaybe filename $ T.stripSuffix ".xml" filename
     in fromMaybe UUID.nil (UUID.fromText stem)

-- | The direction a factor states, an output when it states none; nothing for a word that is neither.
parseDirection :: Text -> Maybe FlowDirection
parseDirection txt
    | T.null txt = Just Output
    | "input" `T.isPrefixOf` T.toLower txt = Just Input
    | "output" `T.isPrefixOf` T.toLower txt = Just Output
    | otherwise = Nothing

{- | Extract flow name from shortDescription
Format: "methane (fossil) (Mass, kg, Emissions to ...)"
The flow name may contain parentheses (e.g. "methane (fossil)"),
so we find the "(Mass" / "(Volume" marker as the boundary.
-}
extractFlowName :: Text -> Text
extractFlowName txt =
    let markers = ["(Mass", "(Volume", "(Area", "(Energy", "(Length", "(Number of items"]
        findMarker [] = Nothing
        findMarker (m : ms) = case T.breakOn m txt of
            (before, rest) | not (T.null rest) -> Just before
            _ -> findMarker ms
     in T.strip $ fromMaybe txt (findMarker markers) -- no marker found: use full text

{- | Extract compartment info from shortDescription as fallback
Format: "... Emissions to air, non-urban ..."
-}
extractCompartmentFromDesc :: Text -> Maybe Compartment
extractCompartmentFromDesc txt
    | "Emissions to air" `T.isInfixOf` txt =
        Just (Compartment "air" (extractSubFromDesc "Emissions to air" txt) "")
    | "Emissions to water" `T.isInfixOf` txt =
        Just (Compartment "water" (extractSubFromDesc "Emissions to water" txt) "")
    | "Emissions to soil" `T.isInfixOf` txt =
        Just (Compartment "soil" (extractSubFromDesc "Emissions to soil" txt) "")
    | "Resources" `T.isInfixOf` txt =
        Just (Compartment "natural resource" "" "")
    | otherwise = Nothing
  where
    extractSubFromDesc prefix t =
        let (_, after) = T.breakOn prefix t
            rest = T.drop (T.length prefix) after
            -- Rest might be ", non-urban air or from high stacks)"
            cleaned = T.dropWhile (\c -> c == ',' || c == ' ') rest
            sub = T.takeWhile (/= ')') cleaned
         in T.strip sub
