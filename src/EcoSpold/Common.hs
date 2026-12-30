{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Common utilities shared between EcoSpold1 and EcoSpold2 parsers
module EcoSpold.Common (
    bsToText,
    escapeXml,
    escapeXmlAttr,
    decodeXmlEntities,
    decodeXmlEntitiesFull,
    decodeNumericRefs,
    numericRefChar,
    statedNumber,
    isElement,
    distributeFiles,
    acrossCapabilities,
    nonEmptyText,
    pickComment,
    docSection,
    joinParts,
    showFFloatTrim,
    formatDouble,
    formatPlain,
    deducedPriceProperty,
    Period (..),
    statedPeriod,

    -- * What one dataset yields
    ParsedDataset (..),

    -- * What the EcoSpold 1 writer and reader agree on
    MadeUpDates (..),
    madeUpText,
    PeriodText (..),
    readMadeUp,
    unstated,
    writtenLocation,
    placeOfCode,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.Monad (guard, mfilter)
import qualified Data.ByteString as BS
import Data.Char (chr, isSpace)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import Data.Time.Calendar (Day, DayPeriod (..), fromGregorian, toGregorian)
import Data.Time.Calendar.Month (Month, fromYearMonthValid)
import Data.Time.Format.ISO8601 (formatParseM, iso8601ParseM, yearMonthFormat)
import Data.Time.LocalTime (TimeZone)
import Data.UUID (UUID)
import Database.Allocation (ExchangeShares)
import Numeric (showFFloat)
import Types (Activity, BiosphereFlow, DocSection (..), Edition (..), LibraryDocument, TechnosphereFlow, Unit, WasteFlow, Year, mkYear, statedAs, wholeNumber, yearNumber)

{- | One dataset as a reader read it: the activity, the flows and units it
names, and whatever the reader has to say about the reading.

'pdDatasetNumber' is EcoSpold 1's: that format numbers its datasets, and an
exchange points at the numbered dataset that supplies it on its own row, where
EcoSpold 2 addresses a supplier by UUID. A reader with nothing to say there
leaves it empty.
-}
data ParsedDataset = ParsedDataset
    { pdActivity :: !Activity
    , pdTechFlows :: ![TechnosphereFlow]
    , pdBioFlows :: ![BiosphereFlow]
    , pdWasteFlows :: ![WasteFlow]
    , pdUnits :: ![Unit]
    , pdDatasetNumber :: !Int
    , pdProductNumbers :: ![(Int, UUID)]
    {- ^ The number each product line carries, with its flow: what an input of
    another dataset quotes to buy that product, when it is not the dataset's.
    -}
    , pdActivityId :: !(Maybe UUID)
    {- ^ The identifier the dataset states for its activity, when it states one
    that is a UUID: what names a file whose own name carries none.
    -}
    , pdWarnings :: ![Text]
    -- ^ What the reader could not make sense of, for the caller to report.
    , pdEditionLeftOut :: ![Text]
    {- ^ The years and the version the dataset states that do not read, left
    out of its edition: counted once for the database ('editionWarning'), not
    reported with the dataset's own warnings.
    -}
    , pdLiterature :: ![LibraryDocument]
    -- ^ The sources the dataset cites, gathered into the database's literature.
    , pdExchangeShares :: !ExchangeShares
    {- ^ The fractions the dataset gives single lines of one product's
    process, keyed by positions in 'pdActivity' as read: what allocating it
    applies on top of each product's share, and nothing once it is divided.
    -}
    }

-- | ByteString to Text conversion with UTF-8 decoding and XML entity decoding
bsToText :: BS.ByteString -> Text
bsToText = decodeXmlEntities . TE.decodeUtf8

-- | Escape a text for the content of an XML element. @&@ goes first, so that the entities written here are not escaped again.
escapeXml :: Text -> Text
escapeXml =
    T.replace ">" "&gt;"
        . T.replace "<" "&lt;"
        . T.replace "&" "&amp;"

{- | Escape a text for the value of an XML attribute, which 'decodeXmlEntities'
reads back. An XML reader turns a raw line break inside an attribute into a
space, so line breaks are written as numeric references.
-}
escapeXmlAttr :: Text -> Text
escapeXmlAttr =
    T.replace "\r" "&#13;"
        . T.replace "\n" "&#10;"
        . T.replace "'" "&apos;"
        . T.replace "\"" "&quot;"
        . escapeXml

{- | Decode the common XML entities Xeno (a fast SAX parser) leaves intact: the
five named entities plus the line-feed/carriage-return numeric refs that appear
inside EcoSpold attribute values (e.g. @generalComment="text&#10;"@).

Deliberately limited to those two numeric refs. This runs on the whole 'bsToText'
read path, so decoding arbitrary @&#NNN;@ here would collapse a double-encoded
literal @&amp;#NNN;@ to a control character instead of round-tripping it to the
literal @&#NNN;@. Full numeric decoding lives in 'decodeXmlEntitiesFull', applied
only where the text is afterwards split on @;@ (ILCD synonyms).
-}

-- @&amp;@ is resolved LAST (leftmost in the composition runs last), the exact
-- inverse of the writers escaping @&@ FIRST. Resolving it first would turn an
-- escaped literal @"&lt;"@ (written as @"&amp;lt;"@) back into @"<"@ instead of
-- @"&lt;"@ – a silent round-trip corruption for entity-like text.
decodeXmlEntities :: Text -> Text
decodeXmlEntities =
    T.replace "&amp;" "&"
        . T.replace "&lt;" "<"
        . T.replace "&gt;" ">"
        . T.replace "&quot;" "\""
        . T.replace "&apos;" "'"
        . T.replace "&#10;" "\n"
        . T.replace "&#13;" "\r"

{- | Fully decode XML entities, including arbitrary numeric character references,
iterating to a fixed point. The ILCD flow data double-encodes entities
(@&amp;#039;@, @&amp;lt;@): one 'decodeXmlEntities' pass exposes the inner
@&#039;@ / @&lt;@, 'decodeNumericRefs' (composed in here, NOT on the general read
path) resolves @&#039;@ to its character, and repeating until stable finishes the
named half. Use this only on free text afterwards split on @;@ (ILCD synonyms),
where a surviving entity's own @;@ would be taken for a separator – not on the
general read path, where it would collapse an escaped literal that
'decodeXmlEntities' deliberately preserves.
-}
decodeXmlEntitiesFull :: Text -> Text
decodeXmlEntitiesFull = go
  where
    go t =
        let t' = decodeNumericRefs (decodeXmlEntities t)
         in if t' == t then t else go t'

{- | Decode every XML numeric character reference in a text – decimal @&#NNN;@
and hex @&#xHH;@ – to its character, via 'numericRefChar'. A malformed or
out-of-range reference is left verbatim rather than crashing.
-}
decodeNumericRefs :: Text -> Text
decodeNumericRefs t =
    case T.breakOn "&#" t of
        (before, rest)
            | T.null rest -> before
            | otherwise ->
                let (body, semi) = T.span (/= ';') (T.drop 2 rest)
                 in case (numericRefChar body, T.null semi) of
                        (Just c, False) ->
                            before <> T.singleton c <> decodeNumericRefs (T.drop 1 semi)
                        _ ->
                            before <> "&#" <> decodeNumericRefs (T.drop 2 rest)

{- | Decode the body of a single XML numeric character reference – the text
between @&#@ and @;@ – to its character. Decimal by default, hexadecimal when
prefixed @x@/@X@. 'Nothing' on a malformed or out-of-range value (no partial
'chr' on bad input); 'Integer' parsing avoids overflow on absurdly long digit
runs. Shared with "BrightwayExcel.Parser".
-}
numericRefChar :: Text -> Maybe Char
numericRefChar body = case T.uncons body of
    Just (x, hexits)
        | x == 'x' || x == 'X' -> readRef TR.hexadecimal hexits
    _ -> readRef TR.decimal body
  where
    readRef :: TR.Reader Integer -> Text -> Maybe Char
    readRef reader digits = case reader digits of
        Right (n, leftover)
            | T.null leftover, n >= 0, n <= 0x10FFFF -> Just (chr (fromInteger n))
        _ -> Nothing

{- | The whole number an attribute states: none when it is empty, and what it
says when that is no whole number. A number followed by anything else is not
one: its leading digits would name what the author did not write.
-}
statedNumber :: BS.ByteString -> Either Text (Maybe Int)
statedNumber = statedAs wholeNumber . bsToText

{- | Check if element name matches (with or without namespace prefix)
Handles both "tagName" and "prefix:tagName" forms
-}
isElement :: BS.ByteString -> BS.ByteString -> Bool
isElement tagName expected =
    tagName == expected || BS.isSuffixOf (":" `BS.append` expected) tagName

-- | Drop empty / whitespace-only text. Single normalisation point.
nonEmptyText :: Text -> Maybe Text
nonEmptyText t =
    let s = T.strip t
     in if T.null s then Nothing else Just s

{- | Update a comment slot with a newly seen translation of a comment, as
@(language, text)@. Prefer English; otherwise keep the first non-empty entry.
Empty or blank incoming text never overwrites an existing slot.
-}
pickComment :: Maybe (Text, Text) -> Text -> Text -> Maybe (Text, Text)
pickComment existing lang txt =
    let s = T.strip txt
     in if T.null s
            then existing
            else case existing of
                Just ("en", _) -> existing
                _ | lang == "en" -> Just ("en", s)
                Nothing -> Just (lang, s)
                Just _ -> existing

{- | One documentation section, or none at all when the dataset left the field
blank. Both EcoSpold parsers assemble their sections through this, so "a rubric
the source did not fill is not a rubric" is decided once.

A field an exporter filled with its own placeholder for absence counts as
blank: openLCA writes the literal @\<null\>@ where it has nothing, 3794 of the
11947 datasets of the BAFU export among them, and reporting that to a reader as
what the dataset says about its geography would be worse than saying nothing.
Only the placeholder alone is read that way - "none" and "not known" are
statements a person wrote, and they are reported as written.
-}
docSection :: Text -> Text -> [DocSection]
docSection label = maybe [] (pure . DocSection label) . nonEmptyText . dropNullMarker
  where
    dropNullMarker t = if T.strip t == "<null>" then "" else t

{- | Join the pieces a format spreads one section over, dropping the blanks:
a publisher with no place of publication reads as the publisher alone, not as
a dangling separator.
-}
joinParts :: Text -> [Text] -> Text
joinParts sep = T.intercalate sep . mapMaybe nonEmptyText

-- | Distribute a list evenly across N buckets (for parallel workers)
distributeFiles :: Int -> [a] -> [[a]]
distributeFiles n xs =
    let len = length xs
        baseSize = len `div` n
        remainder = len `mod` n
        sizes = replicate remainder (baseSize + 1) ++ replicate (n - remainder) baseSize
     in go sizes xs
  where
    go [] _ = []
    go _ [] = []
    go (s : ss) ys = let (h, t) = splitAt s ys in h : go ss t

{- | Run an action over every element, split into one slice per capability,
and return the results in the order of the input.

One slice per capability rather than one thread per element: however large the
request, it fans out no wider than the machine. The slices are balanced, the
way the loaders split their files, so 25 elements on 24 capabilities still
make 24 slices, not 13 of two.
-}
acrossCapabilities :: (a -> IO b) -> [a] -> IO [b]
acrossCapabilities act xs = do
    capabilities <- getNumCapabilities
    concat <$> mapConcurrently (mapM act) (distributeFiles capabilities xs)

{- | Render a 'Double' in fixed-point notation (never scientific) with trailing
zeros trimmed but at least one fractional digit kept. This is the canonical
amount format for the EcoSpold/ILCD/Brightway writers and the exact inverse of
'Amount.readAmount': through that correctly-rounded reader every finite 'Double'
– subnormals included – re-parses to the same value. Fixed-point is also the
form these exchange formats and their external readers expect. The writers'
export guards reject any amount that does not re-parse, which now leaves only the
non-finite @Infinity@/@NaN@.
-}
showFFloatTrim :: Double -> String
showFFloatTrim d =
    case break (== '.') (showFFloat Nothing d "") of
        (intPart, '.' : fracPart) ->
            let trimmed = reverse (dropWhile (== '0') (reverse fracPart))
             in intPart <> "." <> (if null trimmed then "0" else trimmed)
        (intPart, _) -> intPart <> ".0"

-- | A number as a person writes it: @900@, not @900.0@.
formatPlain :: Double -> Text
formatPlain x = fromMaybe written (T.stripSuffix ".0" written)
  where
    written :: Text
    written = T.pack (showFFloatTrim x)

{- | An amount as the EcoSpold and ILCD writers put it in a file: 'showFFloatTrim',
with a negative zero written @0.0@.

A non-finite value renders as its (non-parseable) @"NaN"@/@"Infinity"@ form, so a
re-import fails loudly rather than reading @0@. The writers' export guards refuse
it before it gets here.
-}
formatDouble :: Double -> Text
formatDouble x
    | isNaN x || isInfinite x = T.pack (show x)
    | x == 0 = "0.0"
    | otherwise = T.pack (showFFloatTrim x)

{- | The name an EcoSpold 2 @\<property\>@ carries for a price deduced from a
declared share, beside the @price@ ecoinvent writes for one stated in money.

A name of its own rather than @price@ in some unit: another reader takes a
@price@ for money, and a deduced price is not one. Under this name such a
reader sees a property it does not know, and leaves it.
-}
deducedPriceProperty :: Text
deducedPriceProperty = "price deduced from a declared share"

-- | The days a dataset's data holds for, where it states them, and its text about them.
data Period = Period
    { pdStart :: !(Maybe Day)
    , pdEnd :: !(Maybe Day)
    , pdText :: !Text
    }

-- | The days a date covers: one, or all those of the month or year it names.
data Span = Span {spanFirst :: !Day, spanLast :: !Day}

{- | The period a dataset states: its edition's years, as whole ones, and the
text of its documentation on them. Both readers open that text on the days of
the period, so the days it opens on, when they are of these years, are the
period's and leave the text: written again beside them, they would be read
twice. A text that opens on a lone year is words about it (@2010 and after@).
-}
statedPeriod :: Edition -> Text -> Period
statedPeriod edition text = fromMaybe (Period (spanFirst . wholeYear <$> from) (spanLast . wholeYear <$> to) text) $ do
    (start, rest) <- opening spanFirst from text
    (end, after) <- (if both then T.stripPrefix "- " rest else Just rest) >>= opening spanLast to
    pure (Period start end after)
  where
    from, to :: Maybe Year
    from = edReferenceYear edition
    to = edValidUntil edition

    both :: Bool
    both = isJust from && isJust to

    opening :: (Span -> Day) -> Maybe Year -> Text -> Maybe (Maybe Day, Text)
    opening _ Nothing t = Just (Nothing, t)
    opening edge (Just year) t = (\day -> (Just day, T.stripStart rest)) <$> mfilter (inYear year) (edge <$> (oneDay <|> wholeMonth <|> loneYear))
      where
        word, rest :: Text
        (word, rest) = T.break isSpace t

        oneDay, wholeMonth, loneYear :: Maybe Span
        oneDay = (\day -> Span day day) <$> (iso8601ParseM (T.unpack word) <|> zonedDay)
        wholeMonth = monthDays <$> (formatParseM yearMonthFormat (T.unpack word) >>= uncurry fromYearMonthValid)
        loneYear = guard (both || T.null rest) >> wholeYear <$> (wholeNumber word >>= mkYear)

        -- An XML date may end on the offset of its time zone.
        zonedDay :: Maybe Day
        zonedDay = (iso8601ParseM (T.unpack (T.takeEnd 6 word)) :: Maybe TimeZone) >> iso8601ParseM (T.unpack (T.dropEnd 6 word))

    inYear :: Year -> Day -> Bool
    inYear year day = let (y, _, _) = toGregorian day in y == toInteger (yearNumber year)

    wholeYear :: Year -> Span
    wholeYear year = let y = toInteger (yearNumber year) in Span (fromGregorian y 1 1) (fromGregorian y 12 31)

    monthDays :: Month -> Span
    monthDays month = Span (periodFirstDay month) (periodLastDay month)

{- | The dates the EcoSpold 1 writer makes up. The schema wants a timestamp and
a period on every dataset; the writer says which of them the source does not
state at the head of the period's text, so that the reader takes neither for
the source's and the next export makes them up anew.
-}
data MadeUpDates
    = -- | The period, dated by the creation.
      CreationYear
    | -- | The period and the timestamp, dated by the export.
      ExportYear
    | -- | The timestamp alone, dated by the export.
      ExportDay
    deriving (Eq, Show, Enum, Bounded)

madeUpText :: MadeUpDates -> Text
madeUpText = \case
    CreationYear -> "The year the dataset was created."
    ExportYear -> "The source states no creation date: the year of the export."
    ExportDay -> "The source states no creation date."

-- | The text of a period: the dates the writer says it made up, and what the source says.
data PeriodText = PeriodText
    { ptMadeUp :: !(Maybe MadeUpDates)
    , ptStated :: !Text
    }

readMadeUp :: Text -> PeriodText
readMadeUp text = fromMaybe (PeriodText Nothing text) (listToMaybe [PeriodText (Just madeUp) (T.strip rest) | madeUp <- [minBound .. maxBound], Just rest <- [T.stripPrefix (madeUpText madeUp) text]])

-- | What the EcoSpold 1 writer writes where the schema wants a text the source does not give.
unstated :: Text
unstated = "not stated"

{- | The code EcoSpold 1 writes for a place whose name is longer than the
seven characters its schema gives a location, and the place a code stands for
on reading back. @RER@ is not « Europe without Switzerland »: it is the whole
of Europe, and a database may hold one product in both.
-}
locationCodes :: [(Text, Text)]
locationCodes = [("Europe without Switzerland", "RER-CH")]

-- | The location EcoSpold 1 writes for a place: its code when it has one, else its name.
writtenLocation :: Text -> Text
writtenLocation place = fromMaybe place (lookup place locationCodes)

-- | The place a location read from EcoSpold 1 names: the one its code stands for, else itself.
placeOfCode :: Text -> Text
placeOfCode location = fromMaybe location (lookup location [(code, place) | (place, code) <- locationCodes])
