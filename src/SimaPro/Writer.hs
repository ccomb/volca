{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- | SimaPro CSV Writer for volca – the inverse of "SimaPro.Parser".

Serializes an in-memory 'Database' / 'SimpleDatabase' back to a SimaPro CSV
export. The output is /canonical/ and /deterministic/: given the same database
(modulo a pinned header version) it always produces byte-identical bytes.

Determinism is achieved by:

  * sorting every activity by (name, location, product row) and every section's rows by
    (flow name, unit, signed amount), so 'Map'/'Set' iteration order never
    leaks into the output;
  * a single fixed numeric formatter ('formatAmount') that round-trips through
    the parser's 'parseAmount' / 'Expr.normalizeExpr';
  * pinning the only volatile header field – the banner naming the tool and
    its version – via 'WriterConfig'. No export timestamp or generator line is emitted, so a
    write→parse→write cycle is stable.

Encoding/layout mirrors the parser's expectations:

  * semicolon-separated fields, CRLF line endings;
  * dot decimal separator (matching @{Decimal separator: .}@);
  * the @{VoLCA …}@ / @{CSV Format version: 9.0.0}@ / @{CSV separator: Semicolon}@ /
    @{Decimal separator: .}@ header block;
  * one @Process … End@ block per activity, with the metadata keys and section
    headers the parser recognises.

Field shapes are kept aligned with the parser's row parsers
('parseProductRow', 'parseTechRow', 'parseBioRow') so a faithful round-trip is
possible. CSV escaping reuses the same rule as 'Matrix.Export.escapeCsvField'.

== Known lossy round-trips

The writer is a faithful inverse for /SimaPro-origin/ databases: a
@parse → write → parse@ cycle preserves activities, units, and the LCIA
inventory exactly (pinned by "SimaProWriterSpec"). Every product is written
under its maker's designation, @Wheat grain {FR}| wheat production | U@, as
SimaPro names the processes it exports; one whose name stated no place comes
back under that designation, and with it a new identifier. A second cycle
changes nothing. It writes the amounts, the
parameters and formulas SimaPro reads back unchanged, and only the metadata
SimaPro itself carries: documentation it has no free text for goes in the
comment, and comes back as part of the description. So a few things present in
databases imported from /other/ formats are dropped – always score-preserving (the numbers that drive
the matrix are kept), never silently wrong:

  * a formula SimaPro reads otherwise, or not at all, is written as its value,
    and a parameter's unit has no column; both are listed in the warnings
    ('serializeSimaProCSVWithWarnings', from "Database.ExportFormulas"), and
    every other parameter and formula is written as SimaPro reads it;
  * classification keys other than @Category type@ / @Category@ (e.g. ISIC/CPC
    from an EcoSpold import) are not emitted;
  * reference- and co-product comments are dropped (SimaPro product rows carry a
    comment column, but a SimaPro parse never populates it);
  * an emission with an empty (unspecified) medium is written to
    @Emissions to air@ and re-parses as @air@ – SimaPro has no
    unspecified-emission section. This shifts the flow's medium (and hence its
    generated UUID); air/water/soil media and all SimaPro-origin emissions are
    unaffected;
  * a line taking in a flow of air, water or soil, which some datasets
    state, is written under that medium's emission section with its amount,
    and re-parses as emitted ('bioSection'): the inventory, which adds amounts
    whatever their direction, is the same;
  * an export writes each place in SimaPro's words ('inSimaProWords'), so a
    flow placed in @high population density@ re-parses at @high. pop.@, and
    one at @air / unspecified@ at @air@ alone, each under the identifier
    SimaPro's words give it. With the empty medium above, these are the lossy
    cases that can affect characterisation for a cross-format export;
  * multi-paragraph descriptions are joined into the single physical @Comment@
    line with @\\x7f@ separators, so the re-parse reads one description entry
    holding the paragraph breaks rather than the original list. A description
    that already /contains/ a literal @\\x7f@ re-parses with that character read
    as a line break, since the format reserves it for exactly that; no SimaPro
    parse can produce one, so this only reaches a cross-format import.

Anything the format /cannot/ represent without silently corrupting the data on
re-import (non-finite amounts, a zero allocation, a missing unit, newlines in an
identity field, a pedigree-shaped comment, a metadata-key collision, an activity
without exactly one reference product) is rejected outright by
'checkSimaProExportable' rather than written lossily.
-}
module SimaPro.Writer (
    WriterConfig (..),
    defaultWriterConfig,
    writeSimaProCSV,
    serializeSimaProCSV,
    checkSimaProExportable,
    serializeSimaProCSVWithWarnings,

    -- * Pure helpers (exposed for testing and for "Method.WriterSimaPro")
    escapeField,
    formatAmount,
    inSimaProWords,
    headerLines,
) where

import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import qualified Data.ByteString as BS
import Data.Either (lefts)
import Data.Indexing (groupInOrder)
import qualified Data.IntMap.Strict as IM
import Data.List (find, sort, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Database.ExportDocumentation (commentParagraphs, commented, commentedNote)
import Database.ExportNote (ExportNote, NoteLevel (..), itemized)
import Numeric (showEFloat)

import Data.Foldable (fold)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, defaultTimeLocale, formatTime)
import Database.Allocation (AllocationRefusal (..), asAllocated, describeRefusal)
import Database.CrossLinking (normalizeText)
import Database.ExportFormulas (Exported (..), ProcessExport (..), Scaled (..), Written (..), exportFormulas, formulaWarnings, processExport)
import Database.ExportSupplier (Dependencies, Elsewhere (..), Maker (..), Reader (..), Suppliers (..), boughtShared, clashing, inDependency, keyGroups, madeAt, makerOf, noDependencies, productName, unnamedWarnings)
import qualified Expr
import Method.Types (CompartmentMap)
import SimaPro.Parser (Located (..), extractLocation, isMetadataKey, parsePedigreePrefix, productNamed)
import SimaPro.Substances (shippedSimaProSpelling, simaProPlace)
import SubstanceRegistry (casText, validCas)
import SynonymDB (normalizeName)
import Text.Read (readMaybe)
import Types
import qualified Version

-- ============================================================================
-- Configuration
-- ============================================================================

{- | Writer knobs. The only volatile field a SimaPro export normally carries is
the version banner; pinning it here keeps a round-trip byte-stable. We
deliberately omit the export date and time lines entirely, so there is no
timestamp to normalise away.
-}
data WriterConfig = WriterConfig
    { wcVersion :: Text
    -- ^ Value of the banner line, the tool that wrote the file.
    , wcDependencies :: Dependencies
    -- ^ What the inputs buy from the databases this one depends on, which their rows name.
    }
    deriving (Eq, Show)

{- | Default config: the banner names this engine rather than passing the file
off as a SimaPro export, which SimaPro imports all the same.
-}
defaultWriterConfig :: WriterConfig
defaultWriterConfig = WriterConfig{wcVersion = "VoLCA " <> T.pack Version.version, wcDependencies = noDependencies}

-- ============================================================================
-- Export guard
-- ============================================================================

{- | Every activity must have exactly one reference product. The writer emits
one @Process@ block per activity, with one @Products@ row per reference output;
zero references would leave an empty @Products@ section that the parser discards
(it keeps a block only if it has a product), and more than one would re-parse
into a separate activity per row. Reject either rather than silently drop or
split the activity on re-import.

SimaPro CSV files emissions into air / water / soil sections only. An
emission whose compartment medium is some other non-empty value has no faithful
section, so report it rather than silently filing it under @Emissions to air@.
An unspecified (empty) medium is allowed – it carries no medium to lose and
follows SimaPro's air default. A line taking a flow in is not held to this:
it goes to its medium's section, or to Resources ('bioSection').

Amounts must also be finite: a NaN or ±Infinity has no parseable literal, so
'formatAmount' would otherwise flatten it to @0@ and silently undercount the
inventory. Report it here instead. This is the export-boundary check;
'serializeSimaProCSV' itself stays pure and total.

Identity fields must also be free of newline characters. 'escapeField'
RFC-4180-quotes them, but the parser splits the file on physical lines
('BS8.lines') /before/ CSV parsing, so an embedded @\\n@ or @\\r@ tears the row
apart and corrupts or drops it. Reject such fields rather than emit a row the
parser cannot read back. Free text is the exception, and never reaches this
guard: 'encodeNewlines' turns its line breaks into @\\x7f@, SimaPro's in-cell
newline, before they are written, so descriptions and exchange comments
round-trip instead of being rejected. That distinction is the whole rule: a line
break carries meaning in prose and none in a name, and a @\\x7f@ in a name would
poison the matching a re-import does on it.

Two more round-trip hazards are specific to SimaPro's textual layout, and bite
only for databases imported from other formats (a SimaPro parse can't produce
them):

  * a pedigree-less exchange whose comment /begins/ with a @(r,c,t,g,f)@
    quintuple – 'parsePedigreePrefix' would read it back as a 'Pedigree' and
    strip it, fabricating a data-quality score; and
  * a metadata value (activity name, location, …) equal to a SimaPro metadata
    key – the parser checks 'isMetadataKey' before reading a value line, so it
    would mistake the value for a new field and silently drop it.

Both are rejected here rather than emitted as a row the parser misreads.
-}
checkSimaProExportable :: SimpleDatabase -> Either Text ()
checkSimaProExportable db = unitsInNames db >>= checkWritable . fst

-- | 'checkSimaProExportable' on the database as written, its products named with their unit where they need it.
checkWritable :: SimpleDatabase -> Either Text ()
checkWritable db =
    case lefts
        [ checkReferences
        , checkMedia
        , checkAmounts
        , checkAllocation
        , checkCoproducts
        , checkUnits
        , checkNewlines
        , checkComments
        , checkMetaKeys
        , checkShared
        ] of
        [] -> Right ()
        violations -> Left (T.intercalate "\n\n" violations)
  where
    checkReferences =
        case referenceOffenders of
            [] -> Right ()
            ((name, n) : _) ->
                Left $
                    "SimaPro export cannot represent activity \""
                        <> name
                        <> "\": it has "
                        <> T.pack (show n)
                        <> " reference products, but a faithful round-trip needs exactly"
                        <> " one – zero would drop the whole Process block on re-import"
                        <> " (the parser keeps a block only if it has a product), and more"
                        <> " than one would split it into separate activities."
    checkMedia =
        case mediumOffenders of
            [] -> Right ()
            ((name, medium) : _) ->
                Left $
                    "SimaPro export cannot represent emission \""
                        <> name
                        <> "\": compartment medium \""
                        <> medium
                        <> "\" is not one of air, water, soil."
    checkAmounts =
        case amountOffenders of
            [] -> Right ()
            ((name, amt) : _) ->
                Left $
                    "SimaPro export cannot represent activity \""
                        <> name
                        <> "\": exchange amount "
                        <> T.pack (show amt)
                        <> " is not finite."
    checkNewlines =
        case newlineOffenders of
            [] -> Right ()
            (field : _) ->
                Left $
                    "SimaPro export cannot represent field \""
                        <> field
                        <> "\": it contains a newline, which the line-based parser"
                        <> " would split across rows."
    checkAllocation =
        case allocationOffenders of
            [] -> Right ()
            ((name, pct) : _) ->
                Left $
                    "SimaPro export cannot represent activity \""
                        <> name
                        <> "\": allocation percentage "
                        <> T.pack (show pct)
                        <> " is not finite – the writer divides the allocation-scaled"
                        <> " amounts back out, so a non-finite percentage would lose"
                        <> " them on re-import."
    -- A block gives every product row a share, so an activity whose products
    -- carry none cannot be written as one: each row would claim the whole
    -- and re-import would give every product the full inventory.
    checkCoproducts =
        case coproductOffenders of
            [] -> Right ()
            ((name, refusal) : _) ->
                Left $
                    "SimaPro export cannot represent activity \""
                        <> name
                        <> "\": "
                        <> describeRefusal refusal
                        <> ". A SimaPro block carries a share on every product row, so"
                        <> " re-importing it would give each product the whole inventory."
    checkUnits =
        case unitOffenders of
            [] -> Right ()
            ((name, uid) : _) ->
                Left $
                    "SimaPro export cannot represent activity \""
                        <> name
                        <> "\": an exchange references unit "
                        <> T.pack (show uid)
                        <> ", which is absent from the unit registry (it would be"
                        <> " written as a blank unit and re-parsed as UNKNOWN)."
    checkComments =
        case commentOffenders of
            [] -> Right ()
            ((name, cmt) : _) ->
                Left $
                    "SimaPro export cannot represent a comment of \""
                        <> name
                        <> "\": \""
                        <> cmt
                        <> "\" begins with a pedigree-shaped (r,c,t,g,f) quintuple, so the"
                        <> " parser would re-read it as a data-quality pedigree on import."
    checkMetaKeys =
        case metaKeyOffenders of
            [] -> Right ()
            ((name, val) : _) ->
                Left $
                    "SimaPro export cannot represent activity \""
                        <> name
                        <> "\": the metadata value \""
                        <> val
                        <> "\" collides with a SimaPro metadata key, so the parser would"
                        <> " mistake it for a new field and drop it on import."
    -- Every product is named, on its product rows and on every row buying it,
    -- by its maker's location and name. For a product two activities of the
    -- file make, a maker with no location, two makers of one name at one
    -- place, or a product name already stating a location leave a re-import
    -- nothing to tell them by.
    checkShared =
        case sharedOffenders of
            [] -> Right ()
            ((product', why) : _) ->
                Left $
                    "SimaPro export cannot tell apart the activities making \""
                        <> product'
                        <> "\": "
                        <> why
                        <> ", so a re-import would link every input of it to one of them."
    sharedOffenders =
        [ (name, why)
        | (flows, makers) <- boughtShared simaProReader db
        , let names = mapMaybe (productName db) (NE.toList flows)
        , name <- take 1 names
        , why <-
            take 1 $
                ["its name already states a location" | any (isJust . extractLocation) names]
                    ++ ["\"" <> activityName a <> "\" states no location" | a <- NE.toList makers, T.null (T.strip (madeAt a))]
                    ++ ["two of them are named \"" <> activityName a <> "\" at " <> madeAt a | a <- map NE.head (clashing (\a -> (normalizeText (activityName a), madeAt a)) makers)]
        ]
    -- Each activity must have exactly one reference product. The writer emits
    -- one Process block per activity with one Products row per reference; zero
    -- references → an empty Products section → the parser drops the block, and
    -- >1 → several Products rows → the parser splits it into one activity each.
    coproductOffenders =
        [ (activityName act, refusal)
        | act <- M.elems (sdbActivities db)
        , Left refusal <- [asAllocated act]
        , keptWholeRefusal refusal
        ]
    keptWholeRefusal :: AllocationRefusal -> Bool
    keptWholeRefusal refusal = case refusal of
        UnallocatedOutputs{} -> True
        ProductsDividedByLine{} -> True
        NoSingleReference{} -> False
    referenceOffenders =
        [ (activityName act, n)
        | act <- M.elems (sdbActivities db)
        , let n = length (filter exchangeIsReference (nonPlainExchanges act))
        , n /= 1
        ]
    mediumOffenders =
        [ (bfName flow, bfCompartmentName flow)
        | act <- M.elems (sdbActivities db)
        , ex@BiosphereExchange{bioDirection = Emission} <- exchanges act
        , Just flow <- [M.lookup (exchangeFlowId ex) (sdbBioFlows db)]
        , Just comp <- [bfCompartment flow]
        , -- A final waste flow is not an emission to a medium, nor is noise;
        -- each has its own section ('SecWaste', 'SecNonMaterial'), so neither
        -- is held to the emission media.
        compartmentName comp `notElem` [Waste, InventoryIndicator, Immaterial, Air, Water, Soil]
        ]
    amountOffenders =
        [ (activityName act, amt)
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , let amt = exchangeAmount ex
        , isNaN amt || isInfinite amt
        ]
    allocationOffenders =
        [ (activityName act, pct)
        | act <- M.elems (sdbActivities db)
        , pct <- map (maybe 100 dsPercent) (activityDeclaredShares act)
        , isNaN pct || isInfinite pct
        ]
    unitOffenders =
        [ (activityName act, exchangeUnitId ex)
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , M.notMember (exchangeUnitId ex) (sdbUnits db)
        ]
    commentOffenders =
        [ (activityName act, cmt)
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , Nothing <- [exchangePedigree ex]
        , Just cmt <- [exchangeComment ex]
        , isJust (fst (parsePedigreePrefix cmt))
        ]
            -- A parameter's description is read as a comment too.
            <> [ (place, cmt)
               | (place, params) <- ("the database", sdbParameters db) : [(activityName act, activityParameters act) | act <- M.elems (sdbActivities db)]
               , cmt <- map parameterDescription (M.elems params)
               , isJust (fst (parsePedigreePrefix cmt))
               ]
    metaKeyOffenders =
        [ (activityName act, val)
        | act <- M.elems (sdbActivities db)
        , val <- map snd (activityMetaLines (systemNamesOf db) act)
        , not (T.null val)
        , isMetadataKey (TE.encodeUtf8 (T.strip val))
        ]
    hasNewline = T.any (\c -> c == '\n' || c == '\r')
    -- Every text field that lands in the output verbatim: the bare metadata
    -- value lines (so a newline in any of them – the Type label included – is
    -- caught), the "Category" product-column value, and all flow names.
    -- Free text never offends: 'activityMetaLines' and 'renderComment' both
    -- run 'encodeNewlines' over it first, so what this sees is already
    -- \x7f-encoded. The line-based parser splits on physical newlines /before/
    -- CSV parsing, so even a quoted newline tears a row apart; reject upstream.
    activityTexts act =
        map snd (activityMetaLines (systemNamesOf db) act)
            ++ M.elems (activityClassification act)
    newlineOffenders =
        filter hasNewline $
            concatMap activityTexts (M.elems (sdbActivities db))
                ++ map tfName (M.elems (sdbTechFlows db))
                ++ map bfName (M.elems (sdbBioFlows db))
                ++ map wfName (M.elems (sdbWasteFlows db))

-- ============================================================================
-- Constants
-- ============================================================================

-- | Field delimiter – semicolon, matching @{CSV separator: Semicolon}@.
delim :: Text
delim = ";"

-- | Line terminator – SimaPro exports use Windows CRLF.
crlf :: Text
crlf = "\r\n"

-- ============================================================================
-- Numeric formatting
-- ============================================================================

{- | Canonical numeric formatter. Produces a dot-decimal literal that the
parser's 'parseAmount' / 'Expr.normalizeExpr' read back to the same 'Double'.

Integral values are written without a trailing @.0@ (e.g. @100@, not
@100.0@) so allocation percentages match the parser's @"100"@ raw form;
all other values use Haskell's 'show', which is dot-decimal and exact
enough to round-trip a 'Double'.

A non-finite value has no parseable literal: it renders as its (non-parseable)
@"NaN"@/@"Infinity"@ form so a re-import fails loudly rather than silently
reading @0@. 'checkSimaProExportable' rejects non-finite amounts at the export
boundary, so this never fires for a validated database – but the formatter
stays honest for any direct caller.
-}
formatAmount :: Double -> Text
formatAmount x
    | isNaN x || isInfinite x = T.pack (show x)
    | x == fromIntegral (round x :: Integer) =
        T.pack (show (round x :: Integer))
    | otherwise = T.pack (show x)

-- ============================================================================
-- CSV escaping
-- ============================================================================

{- | Escape a field for semicolon-delimited CSV. Same rule as
'Matrix.Export.escapeCsvField': quote only when the field contains the
delimiter, a quote, or a newline, doubling embedded quotes.

The newline case is kept only for parity with 'Matrix.Export.escapeCsvField':
it never fires in practice because 'checkSimaProExportable' rejects newlines
upstream, and quoting would not help anyway – the parser splits the file on
physical lines /before/ CSV parsing, so an embedded newline tears the row apart
regardless of quoting.
-}
escapeField :: Text -> Text
escapeField text
    | T.any (\c -> c == ';' || c == '"' || c == '\n' || c == '\r') text =
        "\"" <> T.replace "\"" "\"\"" text <> "\""
    | otherwise = text

-- | Join fields with the delimiter (each escaped).
row :: [Text] -> Text
row = T.intercalate delim . map escapeField

-- ============================================================================
-- Flow / unit name resolution
-- ============================================================================

{- | Resolve a unit UUID to its name via the unit DB, falling back to the empty
string when absent (a missing unit is surfaced downstream by the matrix
builder, not silently defaulted to a wrong unit here).
-}
unitNameOf :: UnitDB -> UUID -> Text
unitNameOf units uid = maybe "" unitName (M.lookup uid units)

{- | What an activity is serialized against: the flow and unit catalogs, plus
the products the file itself makes, which a row linked to no maker does not
designate. Gathered into one record so the per-section helpers take a single
argument instead of threading four maps positionally (which invites silent
arg-swaps between maps of the same shape).
-}
data Catalogs = Catalogs
    { catTech :: !TechFlowDB
    , catBio :: !BioFlowDB
    , catWaste :: !WasteFlowDB
    , catUnits :: !UnitDB
    , catProducedHere :: !(S.Set UUID)
    -- ^ Products the file makes, which its own rows name each other by.
    , catSystems :: !(S.Set Text)
    -- ^ The system descriptions the file writes, which a process may name.
    , catMaker :: (UUID, UUID) -> (Int, Exchange) -> Maker
    -- ^ Who supplies the exchange at a place of a consumer.
    }

{- | Where a row's product comes from: the geography, and the activity making it
where one is known. A designation states no activity without a geography, the
convention having nowhere to put one. Built by 'boughtAt' alone, which refuses
a blank geography or activity: braces or bars around nothing are read back as
part of the product's name.
-}
data BoughtFrom = BoughtFrom
    { bfGeography :: !Text
    , bfMaker :: !(Maybe NamedMaker)
    }

-- | The activity a designation names, and the letter its kind ends it with.
data NamedMaker = NamedMaker
    { nmActivity :: !Text
    , nmKind :: !Aggregation
    }

-- | Whether the activity making a product is a unit process or an aggregated system.
data Aggregation = UnitProcess | SystemProcess

-- | Where a row's product comes from, if the place is stated; the activity is kept where it is named.
boughtAt :: Text -> Maybe NamedMaker -> Maybe BoughtFrom
boughtAt geography maker = do
    place <- nonEmpty geography
    pure (BoughtFrom place (maker >>= \m -> (\activity -> m{nmActivity = activity}) <$> nonEmpty (nmActivity m)))

{- | How a row designates its product.

SimaPro gives a row one string for it, and the processes SimaPro exports pack
the product, the geography in braces, the activity between bars and a letter
saying unit process or system into that string:
@Wheat grain {FR}| wheat production | U@. Every row naming a product the file
makes or a dependency supplies is written so, on the maker's product row and on
every row buying from it alike, so the two stay one string and link.

A name its own parser already reads a location out of designates its supply
itself, and is left exactly as its source wrote it. So is one whose designation
the parser would not read the same geography back from, such as a name holding
braces of its own: each export would otherwise append another.
-}
designation :: Text -> Maybe BoughtFrom -> Text
designation product' boughtFrom
    | isJust (extractLocation product') = product'
    | otherwise = maybe product' designated boughtFrom
  where
    designated :: BoughtFrom -> Text
    designated from
        | (locatedLocation <$> extractLocation written) == Just (bfGeography from) = written
        | otherwise = product'
      where
        written :: Text
        written = product' <> " {" <> bfGeography from <> "}" <> foldMap named (bfMaker from)

    named :: NamedMaker -> Text
    named maker = "| " <> nmActivity maker <> " | " <> letter (nmKind maker)

    letter :: Aggregation -> Text
    letter = \case
        UnitProcess -> "U"
        SystemProcess -> "S"

{- | How every row names a product made in the file: the maker's product row,
and every row buying it or sending it a waste.
-}
madeBy :: Activity -> Maybe BoughtFrom
madeBy act = boughtAt (madeAt act) (Just (NamedMaker (activityName act) (aggregationOf act)))

{- | What the @Type@ line written for an activity tells SimaPro: @System@ is an
aggregated process, anything else is read as a unit process.
-}
aggregationOf :: Activity -> Aggregation
aggregationOf act
    | T.toCaseFold (T.strip (typeLabelOf (activityNativeType act))) == "system" = SystemProcess
    | otherwise = UnitProcess

{- | How a row names the supplier its maker says it buys from, or the treatment
it sends a waste to. A row linked to no maker keeps what the source stated of
its supply, if anything: written as a maker's, it would link on re-import where
the database did not.
-}
suppliedBy :: Maybe BoughtFrom -> Maker -> Maybe BoughtFrom
suppliedBy stated = \case
    SoleMaker maker -> madeBy maker
    OneOfMakers maker -> madeBy maker
    -- shortcut: a dependency's supplier carries no activity type here, so it is written a unit process; carry it in 'Elsewhere' when one is a system.
    InDependency e -> boughtAt (elLocation e) (Just (NamedMaker (elActivity e) UnitProcess))
    Dangling _ -> stated
    NoLink -> stated

-- | A field a source left blank states nothing, and is not written as if it did.
nonEmpty :: Text -> Maybe Text
nonEmpty t = if T.null (T.strip t) then Nothing else Just (T.strip t)

-- ============================================================================
-- Process block serialization
-- ============================================================================

{- | A single technosphere/biosphere/waste exchange projected to the
(name, unit, compartment, amount, comment) tuple the writer needs, plus a
sort key. Keeping this intermediate makes the per-section sorting and
formatting uniform.
-}
data Line = Line
    { lName :: !Text
    , lCompartment :: !Text -- sub-compartment for bio rows; "" otherwise
    , lUnit :: !Text
    , lAmount :: !Double
    , lFormula :: !(Maybe Text) -- As SimaPro writes it, in place of the amount
    , lComment :: !Text
    , lSpread :: !(Maybe Spread) -- in factors of 'lAmount'
    }

-- | Deterministic ordering key for a section's lines.
lineKey :: Line -> (Text, Text, Text, Double)
lineKey l = (lName l, lCompartment l, lUnit l, lAmount l)

{- | The @Type@ metadata value the writer emits for an activity's native type,
or @""@ when there is none (so the line is omitted). Shared between
'serializeActivity' and 'checkSimaProExportable' so the export guard inspects
exactly the value that gets written.
-}
typeLabelOf :: Maybe NativeActivityType -> Text
typeLabelOf mnt = case mnt of
    Just (SimaProProcessType lbl) -> lbl
    Just (EcoSpoldActivityType{eatLabel = lbl}) -> lbl
    Just (ILCDProcessType lbl) -> lbl
    Nothing -> ""

{- | The metadata @key/value@ pairs the writer emits as bare @key⏎value⏎@ lines
in a @Process@ block. Single source of truth shared by 'serializeActivity'
(which writes them) and 'checkSimaProExportable' (which guards every value
against the two hazards a bare value line is prone to): an embedded newline,
which the line-based parser would split across rows, and a value equal to a
SimaPro metadata key, which the parser would mistake for a new field. Empty
values are dropped on emission by 'serializeActivity'’s @meta@, but kept here so
the guards still inspect exactly what /would/ be written.

The "Category" classification value is intentionally absent: it rides the
@Products@ row's category column, not a bare metadata line. The description,
and the documentation SimaPro has no free text for, is joined and 'encodeNewlines'-encoded, so paragraph breaks survive as @\\x7f@ on
the one physical "Comment" line the format allows; the re-parse decodes them
back into a single description entry carrying the breaks. A missing native type
yields an empty "Type" value, so @meta@ omits the line and a re-parse yields
'Nothing' again rather than drifting to "Unit process".

"Date" is a date SimaPro keeps without saying what it marks, so any day the
dataset states is true there: the one it stated the same way first, then its
last revision, then its creation. Read back, it is a stated date again.
-}
activityMetaLines :: S.Set Text -> Activity -> [(Text, Text)]
activityMetaLines systems act@Activity{..} =
    [ ("Category type", M.findWithDefault "" "Category type" activityClassification)
    , ("Process identifier", foldMap (\(NativeProcessId nativeId) -> nativeId) activityNativeId)
    , ("Process name", activityName)
    , ("Type", typeLabelOf activityNativeType)
    , ("Geography", activityLocation)
    , ("Date", foldMap simaProDate (datesStated activityDates <|> datesLastRevised activityDates <|> datesCreated activityDates))
    ]
        ++ documented freeTextFields
        ++ [("Comment", freeText (T.intercalate "\n" (commentParagraphs (hasField systems) act)))]
        ++ documented lastFreeTextFields
        ++ [("System description", escapeField system <> delim) | system <- systemNamed]
  where
    -- The System description a process names is written when the file writes
    -- that description too, so the name finds it again on import.
    systemNamed :: [Text]
    systemNamed = [docText s | s <- activityDocumentation, namesSystem systems s]

    documented :: [Text] -> [(Text, Text)]
    documented fields = [(docLabel s, freeText (docText s)) | field <- fields, s <- activityDocumentation, docLabel s == field]

{- | The documentation fields SimaPro keeps as free text, in its own order,
those before the comment and those after it. The others hold a value from a
list or name an object SimaPro has to know, so what another format wrote under
the same name may not import.
-}
freeTextFields, lastFreeTextFields :: [Text]
freeTextFields = ["Record", "Generator", "Collection method", "Data treatment", "Verification"]
lastFreeTextFields = ["Allocation rules"]

-- | Whether a section names one of the system descriptions the file writes.
namesSystem :: S.Set Text -> DocSection -> Bool
namesSystem systems s = docLabel s == "System description" && S.member (docText s) systems

-- | Whether a section has a field of its own, given the system descriptions the file writes.
hasField :: S.Set Text -> DocSection -> Bool
hasField systems s = docLabel s `elem` (freeTextFields <> lastFreeTextFields) || namesSystem systems s

-- | Free text on one value line: its line breaks encoded, quoted when it holds a quote or the separator.
freeText :: Text -> Text
freeText = escapeField . encodeNewlines

-- | A day in the short date format 'headerLines' declares.
simaProDate :: Day -> Text
simaProDate = T.pack . formatTime defaultTimeLocale "%d/%m/%Y"

{- | Encode line breaks as @\\x7f@ (DEL), SimaPro's in-cell newline, after
normalising CRLF and lone CR to LF. This is how the format itself carries
multi-line free text: the row stays one physical line, and the parser decodes
@\\x7f@ back to a newline ('SimaPro.Parser.nonEmptyText'), so the text
round-trips instead of tearing the row apart.

Every free-text field the writer emits goes through this. Identity fields
(names, geography, type, classification) do not: a line break there is rejected
by 'checkSimaProExportable' rather than encoded, because it carries no meaning
worth keeping and a @\\x7f@ would poison the name a re-import matches on.
-}
encodeNewlines :: Text -> Text
encodeNewlines = T.replace "\n" "\x7f" . T.replace "\r" "\n" . T.replace "\r\n" "\n"

{- | Render the comment column, re-attaching a pedigree prefix when present.
Line breaks are 'encodeNewlines'-encoded, so multi-line comments round-trip.
-}
renderComment :: Maybe Pedigree -> Maybe Text -> Text
renderComment ped cmt =
    let pedTxt = maybe "" renderPedigree ped
        cmtTxt = encodeNewlines (fromMaybe "" cmt)
     in case (pedTxt, cmtTxt) of
            ("", c) -> c
            (p, "") -> p <> ","
            (p, c) -> p <> "," <> c

-- | @(r,c,t,g,f)@ pedigree quintuple, matching 'parsePedigreePrefix'.
renderPedigree :: Pedigree -> Text
renderPedigree Pedigree{..} =
    "("
        <> T.intercalate
            ","
            (map (T.pack . show) [pedReliability, pedCompleteness, pedTemporal, pedGeographical, pedTechnological])
        <> ")"

{- | Build a 'Line' for the @Materials\/fuels@ section, which holds inputs and
only inputs. 'Nothing' for every other role, and for an input whose flow is
unknown to the tech-flow catalogue.

Each of the other roles has a section of its own: the reference, product or
treatment input, and the coproducts go to @Products@, a substitution to
@Avoided products@.
Writing one here as well puts it in the file twice, and a reader then sees two
exchanges where the source had one. On a substitution that is not a duplicate
but a cancellation: the credit meets an equal input, and the activity loses the
benefit it existed to record, along with every chain standing on it.
-}
techInputLine :: Catalogs -> Maker -> Exchange -> Maybe Line
techInputLine cats maker TechnosphereExchange{..} = case techRole of
    Input -> inputLine
    ReferenceProduct -> Nothing
    ReferenceInput -> Nothing
    Coproduct -> Nothing
    AvoidedProduct -> Nothing
  where
    {- Where the row bought: its maker, in the file or in a dependency, as
    'suppliedBy' names it. A row linked to none keeps the place it states, and
    the supplier it claims, unless the file makes the product: its maker's row
    is named after the maker, and a row stating the same would link to it on
    re-import where the database did not. It keeps the product's name, which
    meets the maker's row only where that row keeps it too. -}
    boughtFrom :: Maybe BoughtFrom
    boughtFrom = suppliedBy stated maker
    stated
        | S.member techFlowId (catProducedHere cats) = Nothing
        -- shortcut: a claimed supplier carries no activity type, so it is written a unit process.
        | otherwise = boughtAt (fromMaybe "" (statedCode techLocation)) ((`NamedMaker` UnitProcess) <$> claimedName techSupplierClaim)

    inputLine :: Maybe Line
    inputLine = do
        flow <- M.lookup techFlowId (catTech cats)
        pure
            Line
                { lName = designation (tfName flow) boughtFrom
                , lCompartment = ""
                , lUnit = unitNameOf (catUnits cats) techUnitId
                , lAmount = techAmount
                , lFormula = Nothing
                , lComment = renderComment techPedigree techComment
                , lSpread = techSpread
                }
techInputLine _ _ BiosphereExchange{} = Nothing
techInputLine _ _ WasteExchange{} = Nothing

-- | Build a 'Line' for a biosphere exchange (resource or emission).
bioLine :: Catalogs -> Exchange -> Maybe Line
bioLine cats BiosphereExchange{..} =
    case M.lookup bioFlowId (catBio cats) of
        Nothing -> Nothing
        Just flow ->
            Just
                Line
                    { lName = bfName flow
                    , lCompartment = fromMaybe "" (bfCompartmentSub flow)
                    , lUnit = unitNameOf (catUnits cats) bioUnitId
                    , lAmount = bioAmount
                    , lFormula = Nothing
                    , lComment = renderComment bioPedigree bioComment
                    , lSpread = bioSpread
                    }
bioLine _ TechnosphereExchange{} = Nothing
bioLine _ WasteExchange{} = Nothing

{- | Build a 'Line' for a waste exchange. One sent to a treatment names that
treatment by its location and activity, as an input names its supplier: by its
product alone it reads back sent to whichever treatment of that waste comes
first, a market for that waste being one of them. The name is the product's as
the treatment's own row writes it, the product catalogue first.
-}
wasteLine :: Catalogs -> Maker -> Exchange -> Maybe Line
wasteLine cats maker WasteExchange{..} =
    case M.lookup waFlowId (catWaste cats) of
        Nothing -> Nothing
        Just flow ->
            Just
                Line
                    { lName = designation (maybe (wfName flow) tfName (M.lookup waFlowId (catTech cats))) (suppliedBy Nothing maker)
                    , lCompartment = ""
                    , lUnit = unitNameOf (catUnits cats) waUnitId
                    , lAmount = waAmount
                    , lFormula = Nothing
                    , lComment = renderComment waPedigree waComment
                    , lSpread = waSpread
                    }
wasteLine _ _ TechnosphereExchange{} = Nothing
wasteLine _ _ BiosphereExchange{} = Nothing

{- | The section a biosphere exchange is written under. SimaPro splits
biosphere rows into six sections: Resources, Emissions to air/water/soil, Final
waste flows, and Non material emissions, which holds noise. A re-import reads
the medium, and the direction, from the section alone.

The flow's medium decides first. A final waste flow and an inventory indicator
both count what the activity sends away rather than naming a substance
exchanged with a medium, so they belong to Final waste flows. A flow of air,
water or soil goes to its medium's section even when the activity takes it in:
under Resources it would read back as a natural resource, another flow. It is
written with its amount, on the side its compartment says ('directionOf'), and
'sideWarnings' says so. Only a flow whose medium names no emission section
falls back on the direction.
-}
bioSection :: Catalogs -> Exchange -> Maybe BioSec
bioSection cats ex@BiosphereExchange{bioDirection = dir} = case medium of
    Just Waste -> Just SecWaste
    Just InventoryIndicator -> Just SecWaste
    Just Immaterial -> Just SecNonMaterial
    Just Air -> Just SecAir
    Just Water -> Just SecWater
    Just Soil -> Just SecSoil
    Just NaturalResource -> bySide
    Just Economic -> bySide
    Just Social -> bySide
    Nothing -> bySide
  where
    flow :: Maybe BiosphereFlow
    flow = M.lookup (exchangeFlowId ex) (catBio cats)

    medium :: Maybe Medium
    medium = compartmentName <$> (bfCompartment =<< flow)

    bySide :: Maybe BioSec
    bySide = case dir of
        Resource -> Just SecRes
        -- Unknown flow → Nothing, mirroring 'bioLine' so an emission keeps a
        -- section only when it also keeps a row (the two are paired in
        -- 'serializeActivity'). A *known* flow that records no compartment
        -- keeps both: it has a row, so it needs a section, and air is where
        -- this format files an emission it cannot place.
        -- 'checkSimaProExportable' refuses an emission of a natural resource,
        -- an economic or a social flow, so an emission met here records no
        -- compartment or names no known flow.
        Emission -> SecAir <$ flow
bioSection _ TechnosphereExchange{} = Nothing
bioSection _ WasteExchange{} = Nothing

-- | The lines a re-import reads back on another side than the database states, each under its activity.
sideWarnings :: Catalogs -> SimpleDatabase -> [ExportNote]
sideWarnings cats db =
    [ itemized Changed (T.pack (show (length against)) <> " lines take in an emission to air, water or soil, which SimaPro can only write as emitted, and are written so with the same inventory:") against
    | not (null against)
    ]
  where
    against :: [Text]
    against =
        S.toList . S.fromList $
            [ activityName act <> " · " <> bfName flow
            | act <- M.elems (sdbActivities db)
            , ex@BiosphereExchange{bioDirection = Resource} <- exchanges act
            , Just written <- [bioSection cats ex]
            , written /= SecRes
            , Just flow <- [M.lookup (exchangeFlowId ex) (catBio cats)]
            ]

data BioSec = SecRes | SecAir | SecWater | SecSoil | SecWaste | SecNonMaterial
    deriving (Eq)

{- | Output rows (@name;unit;amount;allocation;waste_type;category;comment@) for
the technosphere outputs given, each with its place in the activity and named
by @nameOf@. Used for both the @Products@ section
(references) and the @Avoided products@ section (coproducts) – the two are
rendered identically but the parser routes them to different exchange roles, so
they must be emitted under their own headers, never merged.
-}
productLines :: ((Int, Exchange) -> TechnosphereFlow -> Text) -> Catalogs -> Text -> [(Int, (Maybe Text, Exchange))] -> [Text]
productLines nameOf cats category exchs =
    let
        -- Extract the row fields in the comprehension, where the exchange is
        -- known to be a TechnosphereExchange – so mkRow is total (no unreachable
        -- blank-row arm). Sort by (name, unit, amount) for determinism. Each
        -- row carries the share and the category its source row declared;
        -- a row that declared none takes the whole and the activity's category.
        entries =
            [ ( nameOf (i, ex) flow
              , unitNameOf (catUnits cats) (exchangeUnitId ex)
              , amountCell (exchangeAmount ex) formula
              , maybe "100" shareCell (exchangeDeclaredShare ex)
              , M.findWithDefault category "Category" (exchangeClassification ex)
              , renderComment (exchangePedigree ex) (exchangeComment ex)
              )
            | (i, (formula, ex@TechnosphereExchange{})) <- exchs
            , Just flow <- [M.lookup (exchangeFlowId ex) (catTech cats)]
            ]
        shareCell share = maybe (formatAmount (dsPercent share)) simaProCell (dsFormula share)
        mkRow (nm, unit, amt, share, rowCategory, comment) =
            row [nm, unit, amt, share, "not defined", rowCategory, comment]
     in
        map mkRow (sortOn id entries)

{- | The products a set of activities makes, on a product row. A row buying
one of these buys from inside the file, which links its rows by product name.
-}
productsOf :: M.Map (UUID, UUID) Activity -> S.Set UUID
productsOf activities =
    S.fromList
        [ exchangeFlowId ex
        | act <- M.elems activities
        , ex <- nonPlainExchanges act
        , exchangeIsReference ex || isCoproduct ex
        ]

-- | The names the product rows of the file write, as SimaPro's reader folds them.
productRowNames :: SimpleDatabase -> S.Set Text
productRowNames db =
    S.fromList
        [ normalizeText (designation (fold (productName db (exchangeFlowId ex))) (madeBy act))
        | act <- M.elems (sdbActivities db)
        , ex <- nonPlainExchanges act
        , exchangeIsReference ex || isCoproduct ex
        ]

-- | A product output the gate left unsplit: written as a further @Products@ row of its block.
isCoproduct :: Exchange -> Bool
isCoproduct ex = case ex of
    TechnosphereExchange{techRole = Coproduct} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

-- | A substitution (SimaPro @Avoided products@ section), which the parser reads back as 'AvoidedProduct'.
isAvoidedProduct :: Exchange -> Bool
isAvoidedProduct ex = case ex of
    TechnosphereExchange{techRole = AvoidedProduct} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

{- | Prepend the @Avoided products@ header to coproduct rows, or emit nothing
when there are none (an empty section would be noise the parser ignores).
-}
avoidedHeader :: [Text] -> [Text]
avoidedHeader [] = []
avoidedHeader rows = "Avoided products" : rows

{- | Render one section: a header line followed by its sorted rows. Emits
nothing when there are no rows, matching the parser (it tolerates absent
sections).
-}
section :: Text -> (Line -> Text) -> [Line] -> [Text]
section _ _ [] = []
section header render ls = header : map render (sortOn lineKey ls)

{- | Render a technosphere input row: name;unit;amount, its distribution in four
columns ('spreadCells'), then the comment, in the eighth column the parser
reads it from (parseTechRow: name:unit:amount:kind:deviation:low:high:rest).
-}
techRowText :: Line -> Text
techRowText l@Line{..} =
    row ([lName, lUnit, amountCell lAmount lFormula] <> spreadCells (lineSpread l) <> [lComment])

{- | Render a biosphere/waste row: name;compartment;unit;amount, its
distribution in four columns, left empty when it states none, two empty
columns as SimaPro writes them, then the comment (parseBioRow: name:compartment:unit:amount:kind:deviation:low:high:rest).
-}
bioRowText :: Line -> Text
bioRowText l@Line{..} =
    row ([lName, lCompartment, lUnit, amountCell lAmount lFormula] <> maybe ["Undefined", "", "", ""] (spreadCells . Just) (lineSpread l) <> ["", "", lComment])

-- | A line's distribution in the numbers of its amount; none on an amount of 0, where every draw is 0.
lineSpread :: Line -> Maybe Uncertainty
lineSpread Line{..} = spreadAt lAmount (mfilter (not . offAmount) lSpread)

{- | A triangle whose likeliest value is not the amount: SimaPro has no column
for it and reads the row's amount there, so such a line is written at a fixed
amount ('simaProWarnings').
-}
offAmount :: Spread -> Bool
offAmount = \case
    TriangularSpread _ likely _ -> not (Expr.agrees likely 1)
    _ -> False

{- | Serialize a single activity to a @Process … End@ block (list of lines,
without trailing terminator). Flow/unit names are resolved through the
respective DBs; exchanges whose flow is missing are dropped (the matrix
builder is the authority on unknown flows, not the serializer).
-}
serializeActivity :: Catalogs -> (UUID, UUID) -> ProcessExport -> Activity -> [Text]
serializeActivity cats consumer ProcessExport{peParameters = parameters, peLines = formulas, peShares = shares} act@Activity{..} =
    let category = M.findWithDefault "" "Category" activityClassification

        -- The parser scales every shared exchange (everything but the reference
        -- product) by allocFraction = allocPercent/100 on import. To be its exact
        -- inverse, emit the *pre-allocation* amounts: divide the shared exchanges
        -- back out so the re-import lands on the stored amounts again (emitting
        -- them as-is would let the parser scale a second time). The reference
        -- product is never scaled, so it passes through untouched.
        -- A 0% allocation is the degenerate case: the parser scaled every shared
        -- amount to 0, so there is nothing to divide back out – emit the stored
        -- zeros as-is and the re-import scales 0 by 0 again. 'checkSimaProExportable'
        -- still rejects a non-finite allocation, so the division below is finite.
        allocFraction = allocationFraction act
        unscale ex
            | exchangeIsReference ex = ex
            | allocFraction == 0 = ex
            | otherwise = scaleExchange (1 / allocFraction) (withFormula Nothing ex)
        -- Each exchange with its formula, and its share's, as SimaPro writes them, where it has them.
        unscaledExchanges = [(IM.lookup i formulas, withShare i (unscale ex)) | (i, ex) <- zip [0 ..] (exchanges act)]
        withShare i ex = case ex of
            TechnosphereExchange{techShare = Just (ShareDeclared share)} -> ex{techShare = Just (ShareDeclared share{dsFormula = IM.lookup i shares})}
            TechnosphereExchange{techShare = Just ShareByLine} -> ex
            TechnosphereExchange{techShare = Nothing} -> ex
            BiosphereExchange{} -> ex
            WasteExchange{} -> ex
        numbered = zip [0 ..] unscaledExchanges
        rowsOf keep = filter (keep . snd . snd) numbered
        techLines = [l{lFormula = formula} | (i, (formula, ex)) <- numbered, Just l <- [techInputLine cats (catMaker cats consumer (i, ex)) ex]]
        -- A product the file makes is named by who makes it here, on every product row.
        madeName _ flow = designation (tfName flow) (madeBy act)
        -- And a substitution standing in for one, by the maker it stands in for.
        avoidedName iex flow = designation (tfName flow) (suppliedBy Nothing (catMaker cats consumer iex))
        bioByName name = [l | (sec, l) <- bioPaired, sec == name]
        bioPaired =
            [ (sec, l{lFormula = formula})
            | (formula, ex@BiosphereExchange{}) <- unscaledExchanges
            , Just sec <- [bioSection cats ex]
            , Just l <- [bioLine cats ex]
            ]
        -- A waste row goes to the section that says what the format will
        -- read back: a named treatment makes it an input from that treatment,
        -- and with none nothing treats it, which is a final waste flow.
        wasteRows treated =
            [ l{lFormula = formula}
            | (i, (formula, ex)) <- numbered
            , let maker = catMaker cats consumer (i, ex)
            , treated == (linkedWaste ex || inDependency maker)
            , Just l <- [wasteLine cats maker ex]
            ]
        treatmentLines = wasteRows True
        wasteLines = wasteRows False
        (inputParameters, calculatedParameters) = parameterRows parameters
     in concat
            [ ["Process", ""]
            , concatMap (uncurry meta) (activityMetaLines (catSystems cats) act)
            , -- Products section is always present (an activity has a reference).
              -- The reference comes first, which is how the parser tells it; the
              -- coproducts of a block the gate left unsplit follow, each with its
              -- declared share. Avoided products go under their own header.
              "Products"
                : productLines madeName cats category (rowsOf exchangeIsReference)
                ++ productLines madeName cats category (rowsOf isCoproduct)
            , [""]
            , withBlank (avoidedHeader (productLines avoidedName cats category (rowsOf isAvoidedProduct)))
            , -- Inputs.
              withBlank (section "Materials/fuels" techRowText techLines)
            , withBlank (section "Waste to treatment" techRowText treatmentLines)
            , withBlank (section "Resources" bioRowText (bioByName SecRes))
            , withBlank (section "Emissions to air" bioRowText (bioByName SecAir))
            , withBlank (section "Emissions to water" bioRowText (bioByName SecWater))
            , withBlank (section "Emissions to soil" bioRowText (bioByName SecSoil))
            , -- Both readings of a final waste flow: the elementary one every
              -- source but this format's own waste axis produces
              -- ('bioSection'), and a waste exchange that names no treatment.
              withBlank (section "Final waste flows" bioRowText (bioByName SecWaste ++ wasteLines))
            , withBlank (section "Non material emissions" bioRowText (bioByName SecNonMaterial))
            , withBlank (headed "Input parameters" inputParameters)
            , withBlank (headed "Calculated parameters" calculatedParameters)
            , ["End", ""]
            ]
  where
    -- A metadata line is emitted only when its value is non-empty; an empty
    -- value drops the whole key/value/blank triple so a re-parse yields the
    -- absent field again rather than an empty string.
    meta key val = if T.null val then [] else [key, val, ""]
    -- Append a blank separator line after a non-empty section.
    withBlank [] = []
    withBlank ls = ls ++ [""]
    headed _ [] = []
    headed header rows = header : rows

-- ============================================================================
-- Header
-- ============================================================================

-- | The fixed SimaPro header block, in the version of the format the writer follows. No timestamp is emitted.
headerLines :: WriterConfig -> [Text]
headerLines cfg =
    [ "{" <> wcVersion cfg <> "}"
    , "{CSV Format version: 9.0.0}"
    , "{CSV separator: Semicolon}"
    , "{Decimal separator: .}"
    , "{Date separator: /}"
    , "{Short date format: dd/MM/yyyy}"
    , ""
    ]

-- ============================================================================
-- Top-level serialization
-- ============================================================================

{- | Serialize a 'SimpleDatabase' to canonical SimaPro CSV bytes (UTF-8, CRLF).
Runs 'checkSimaProExportable' first and returns its 'Left' on a database the
format cannot represent faithfully, so an unguarded caller can never silently
emit a corrupt or lossy file. Activities are sorted by (name, location, product
row) so the
byte stream is independent of the underlying 'Map' iteration order.
-}
serializeSimaProCSV :: WriterConfig -> SimpleDatabase -> Either Text BS.ByteString
serializeSimaProCSV cfg db = fst <$> serializeSimaProCSVWithWarnings cfg db

-- | The bytes 'serializeSimaProCSV' writes, and what they say differently from the database.
serializeSimaProCSVWithWarnings :: WriterConfig -> SimpleDatabase -> Either Text (BS.ByteString, [ExportNote])
serializeSimaProCSVWithWarnings cfg source = do
    (db@SimpleDatabase{..}, renamed) <- unitsInNames source
    checkWritable db
    let suppliers = Suppliers simaProReader (wcDependencies cfg) db
        maker = makerOf suppliers
    checkNamedSuppliers maker db
    let cats = Catalogs sdbTechFlows sdbBioFlows sdbWasteFlows sdbUnits (productsOf sdbActivities) (systemNamesOf db) maker
        exported = simaProFormulas db
        -- Two processes of one name at one place, the products of a split block, follow their product row, written as it reads back.
        acts = sortOn (\(_, a) -> (activityName a, activityLocation a, [designation (tfName f) (madeBy a) | ex <- nonPlainExchanges a, exchangeIsReference ex, Just f <- [M.lookup (exchangeFlowId ex) sdbTechFlows]])) (M.toList sdbActivities)
        blocks = concatMap (\(key, act) -> serializeActivity cats key (processExport exported key) act) acts
        registry = substanceRegistry db
        allLines = headerLines cfg ++ blocks ++ databaseParameterLines (exDatabase exported) ++ srLines registry ++ libraryLines sdbDocumentation
    pure (TE.encodeUtf8 (T.intercalate crlf allLines <> crlf), unitWarnings renamed <> simaProWarnings db exported <> sideWarnings cats db <> unnamedWarnings suppliers <> unlinkedWarnings maker db <> srWarnings registry <> commentedNote (commented (hasField (systemNamesOf db))) db)

{- | How SimaPro's reader links a row to the product it names: by the name as
the loader folds it (case, dashes, spaces), then by place. Two products whose
names fold alike are one to it, and only their makers tell them apart.
-}
simaProReader :: Reader
simaProReader = ReadsNames normalizeText

{- | How SimaPro's reader makes a product's identifier: from the name less a
place given after a slash, case aside. Products of one identifier are one
product, which the reader refuses in two units no conversion relates.
-}
productIdentity :: Reader
productIdentity = ReadsNames (T.toCaseFold . productNamed)

{- | The database with the products it makes under one identifier in several
units named with their unit. Where a dataset is named after its product, as
EcoSpold 1 names them, the makers' names cannot tell them apart either
("irrigating" per hectare and per cubic metre, both in CH). Each takes its unit
into its name: "irrigating, per ha". Comes back with the names it gave, or
refuses a product whose unit the database does not hold.
-}
unitsInNames :: SimpleDatabase -> Either Text (SimpleDatabase, [Text])
unitsInNames db = do
    renames <- M.fromList <$> traverse withUnit [flow | (flows, _) <- keyGroups productIdentity db, inSeveralUnits flows, flow <- NE.toList flows]
    let renamed :: UUID -> Text -> Text
        renamed flow name = M.findWithDefault name flow renames
    pure
        ( db
            { sdbTechFlows = M.mapWithKey (\flow f -> f{tfName = renamed flow (tfName f)}) (sdbTechFlows db)
            , sdbWasteFlows = M.mapWithKey (\flow f -> f{wfName = renamed flow (wfName f)}) (sdbWasteFlows db)
            }
        , M.elems renames
        )
  where
    unitOf :: UUID -> Maybe UUID
    unitOf flow = maybe (wfUnitId <$> M.lookup flow (sdbWasteFlows db)) (Just . tfUnitId) (M.lookup flow (sdbTechFlows db))

    inSeveralUnits :: NE.NonEmpty UUID -> Bool
    inSeveralUnits flows = S.size (S.fromList (mapMaybe unitOf (NE.toList flows))) > 1

    withUnit :: UUID -> Either Text (UUID, Text)
    withUnit flow = maybe (Left (unitless flow)) Right $ do
        name <- productName db flow
        unit <- unitOf flow >>= (`M.lookup` sdbUnits db)
        pure (flow, name <> ", per " <> unitName unit)

    unitless :: UUID -> Text
    unitless flow =
        "SimaPro export cannot tell apart the products named \""
            <> fold (productName db flow)
            <> "\" in several units: one of them is in a unit the database does not hold, so it cannot be named with its unit, and SimaPro reads one name as one product."

unitWarnings :: [Text] -> [ExportNote]
unitWarnings renamed =
    [ itemized Changed (T.pack (show (length renamed)) <> " products share their name with another made in another unit, and are named with their unit, as SimaPro reads one name as one product:") renamed
    | not (null renamed)
    ]

{- | Each elementary flow placed in SimaPro's words, read through the
compartment table: SimaPro links a flow by its name and the word for its place,
and reads no other spelling of that place. Only the word changes: the medium
decides the section, which the table may read otherwise, unless it is the
medium the section reads back: Final waste flows holds the inventory
indicators too, and reads every row as waste, where the table puts an
indicator of waste. A word already SimaPro's stays. A place SimaPro has no
word for keeps the database's, and is said when a line writes it.
-}
inSimaProWords :: CompartmentMap -> SimpleDatabase -> (SimpleDatabase, [ExportNote])
inSimaProWords cmap db = (db{sdbBioFlows = M.map fst respelt}, [said | not (null unspelt)])
  where
    respelt :: M.Map UUID (BiosphereFlow, Maybe Text)
    respelt = M.map respell (sdbBioFlows db)

    respell :: BiosphereFlow -> (BiosphereFlow, Maybe Text)
    respell flow = case bfCompartment flow of
        Just (Compartment medium sub)
            | Just place <- simaProPlace shippedSimaProSpelling cmap flow, compartmentName place == readBack medium -> (flow{bfCompartment = Just place}, Nothing)
            -- A medium SimaPro gives no words for is written as it always was.
            | S.member (medium, fromMaybe "" sub) simaProWords || S.notMember medium (S.map fst simaProWords) -> (flow, Nothing)
            | otherwise -> (flow, Just (mediumText medium <> ", " <> fromMaybe "" sub))
        Nothing -> (flow, Nothing)

    readBack :: Medium -> Medium
    readBack = \case
        InventoryIndicator -> Waste
        Air -> Air
        Water -> Water
        Soil -> Soil
        NaturalResource -> NaturalResource
        Economic -> Economic
        Waste -> Waste
        Social -> Social
        Immaterial -> Immaterial

    simaProWords :: S.Set (Medium, Text)
    simaProWords = S.fromList [(medium, spelt) | ((medium, _), spelt) <- M.toList shippedSimaProSpelling]

    written :: S.Set UUID
    written = S.fromList [exchangeFlowId ex | act <- M.elems (sdbActivities db), ex@BiosphereExchange{} <- exchanges act]

    unspelt :: [Text]
    unspelt = S.toList (S.fromList [place | (flowId, (_, Just place)) <- M.toList respelt, S.member flowId written])

    said :: ExportNote
    said = itemized Unlinked (T.pack (show (length unspelt)) <> " places have no SimaPro subcompartment and keep the database's word, which SimaPro will not link:") unspelt

{- | Guard an export against a supplier in a dependency it cannot name apart.
A row names such a supplier by its location and its activity: with no location,
the designation is read back as part of the product's name; and one the file's
own product rows write too is read back bought from the file, as SimaPro links
a row to the product of that name.
-}
checkNamedSuppliers :: ((UUID, UUID) -> (Int, Exchange) -> Maker) -> SimpleDatabase -> Either Text ()
checkNamedSuppliers maker db =
    case [ refusal consumer e why
         | (key, act) <- M.toList (sdbActivities db)
         , let consumer = activityName act
         , iex@(_, ex) <- zip [0 ..] (exchanges act)
         , InDependency e <- [maker key iex]
         , let named = designation (fold (productName db (exchangeFlowId ex))) (suppliedBy Nothing (InDependency e))
         , why <-
            take 1 $
                ["it states no location, and SimaPro names a supplier by its location and activity" | T.null (T.strip (elLocation e))]
                    ++ ["the file makes \"" <> named <> "\" too, and SimaPro links a line to the product of its name, so a re-import would buy it from the file" | S.member (normalizeText named) rows]
         ] of
        [] -> Right ()
        (why : _) -> Left why
  where
    rows :: S.Set Text
    rows = productRowNames db

    refusal :: Text -> Elsewhere -> Text -> Text
    refusal consumer e why =
        "SimaPro export cannot name the supplier \""
            <> elActivity e
            <> "\" in "
            <> elDatabase e
            <> " of a line of \""
            <> consumer
            <> "\": "
            <> why
            <> ". EcoSpold 2 and openLCA point at the supplier itself."

{- | The inputs of a product the file makes, made by one activity, that the
database links to no maker. Written under the product's name, they meet no
product row now that a product row names its maker, and come back linked to
none. One whose maker's row keeps the product's name too links to it on
re-import, and is not said to link to none. The products several activities
make are said by 'unnamedWarnings'.
-}
unlinkedWarnings :: ((UUID, UUID) -> (Int, Exchange) -> Maker) -> SimpleDatabase -> [ExportNote]
unlinkedWarnings maker db =
    [ itemized Changed (T.pack (show (length unlinked)) <> " inputs consume a product one process of the file makes and link to none, so a re-import links them to none:") unlinked
    | not (null unlinked)
    ]
  where
    unlinked :: [Text]
    unlinked =
        [ activityName act <> " · " <> name
        | (key, act) <- M.toList (sdbActivities db)
        , iex@(_, ex@TechnosphereExchange{techRole = Input}) <- zip [0 ..] (exchanges act)
        , S.member (techFlowId ex) made
        , S.notMember (techFlowId ex) shared
        , NoLink <- [maker key iex]
        , Just name <- [productName db (techFlowId ex)]
        , S.notMember (normalizeText name) rows
        ]

    made :: S.Set UUID
    made = productsOf (sdbActivities db)

    rows :: S.Set Text
    rows = productRowNames db

    shared :: S.Set UUID
    shared = S.fromList [flow | (flows, makers) <- keyGroups simaProReader db, S.size makers > 1, flow <- NE.toList flows]

-- | The parameters and formulas a SimaPro export writes, each line's formula brought back from its share as its amount is.
simaProFormulas :: SimpleDatabase -> Exported
simaProFormulas db = exportFormulas Expr.SimaPro unscaling db
  where
    unscaling :: (UUID, UUID) -> Exchange -> Scaled
    unscaling key ex = case M.lookup key (sdbActivities db) of
        Just act | not (exchangeIsReference ex), allocationFraction act /= 0 -> DividedBy (allocationFraction act)
        _ -> Times 1

-- | What a SimaPro export writes differently from the database: the formulas it writes as their values, the parameters' units.
simaProWarnings :: SimpleDatabase -> Exported -> [ExportNote]
simaProWarnings db exported =
    formulaWarnings exported
        <> [ itemized Changed (T.pack (show (length offCentre)) <> " parameters spread around another value than their own, which SimaPro reads centred on the value:") offCentre
           | not (null offCentre)
           ]
        <> [ itemized Changed (T.pack (show (length spreadless)) <> " processes write lines at a fixed amount, though they state a distribution: a product row has no column for one, and a triangle has none for a likeliest value other than the amount:") spreadless
           | not (null spreadless)
           ]
  where
    spreadless =
        [ activityName act
        | act <- M.elems (sdbActivities db)
        , any lostSpread (exchanges act)
        ]
    lostSpread ex = case exchangeSpread ex of
        Just spread | exchangeAmount ex /= 0 -> exchangeIsProductOutput ex || isAvoidedProduct ex || offAmount spread
        _ -> False
    offCentre =
        [ place <> " · " <> name
        | (place, params) <- ("the database", sdbParameters db) : [(activityName act, activityParameters act) | act <- M.elems (sdbActivities db)]
        , (name, Parameter{parameterDefinition = InputParameter value (Just spread)}) <- M.toList params
        , any (/= value) (centre spread)
        ]
    centre = \case
        Lognormal m _ -> Just m
        Normal m _ -> Just m
        Triangular _ mode _ -> Just mode
        Uniform _ _ -> Nothing

-- | The share of its block an activity's reference takes, which the parser scales every other line by.
allocationFraction :: Activity -> Double
allocationFraction act = maybe 100 dsPercent (activityReferenceShare act) / 100

{- | An amount cell: the line's formula where SimaPro writes one, its amount
otherwise. In a file whose decimal mark is a point, SimaPro parts the
arguments of a function with a comma.
-}
amountCell :: Double -> Maybe Text -> Text
amountCell amount = maybe (formatAmount amount) simaProCell

simaProCell :: Text -> Text
simaProCell = T.replace ";" ","

{- | A table of input parameters and one of calculated parameters, as rows:
an input's distribution in the columns 'SimaPro.Parser.spread' reads (the
lognormal's cell the squared geometric deviation, the normal's twice the
deviation), never hidden, its description as the comment.
-}
parameterRows :: M.Map Text (Parameter, Written) -> ([Text], [Text])
parameterRows parameters =
    ( [row ([name, formatAmount v] <> spreadCells u <> ["No", described p]) | (name, (p, WrittenValue v u)) <- M.toList parameters]
    , [row [name, simaProCell f, described p] | (name, (p, WrittenFormula f)) <- M.toList parameters]
    )
  where
    described :: Parameter -> Text
    described = encodeNewlines . parameterDescription

{- | A distribution in the four columns 'SimaPro.Parser.spread' reads: the
lognormal's cell the squared geometric deviation, the normal's twice the
deviation. A triangle's likeliest value is the row's amount, which it has no
column for.
-}
spreadCells :: Maybe Uncertainty -> [Text]
spreadCells = \case
    Nothing -> ["Undefined", "0", "0", "0"]
    Just (Lognormal _ g) -> ["Lognormal", formatAmount (significant (g * g)), "0", "0"]
    Just (Normal _ sd) -> ["Normal", formatAmount (2 * sd), "0", "0"]
    Just (Triangular lo _ hi) -> ["Triangle", "0", formatAmount lo, formatAmount hi]
    Just (Uniform lo hi) -> ["Uniform", "0", formatAmount lo, formatAmount hi]
  where
    -- The square of a deviation read as a square root carries noise in its last digit.
    significant :: Double -> Double
    significant x = fromMaybe x (readMaybe (showEFloat (Just 14) x ""))

-- | The database's parameters, in the file-level blocks SimaPro writes after its processes.
databaseParameterLines :: M.Map Text (Parameter, Written) -> [Text]
databaseParameterLines parameters =
    concat [header : rows <> ["", "End", ""] | (header, rows) <- [("Database Input parameters", inputs), ("Database Calculated parameters", calculated)], not (null rows)]
  where
    (inputs, calculated) = parameterRows parameters

-- | The names of the system descriptions a database writes in its trailer.
systemNamesOf :: SimpleDatabase -> S.Set Text
systemNamesOf = S.fromList . map documentName . dbdocSystems . sdbDocumentation

-- | The substance registry a file ends with, and what it could not say.
data SubstanceRegistry = SubstanceRegistry
    { srLines :: ![Text]
    , srWarnings :: ![ExportNote]
    }

{- | The substance registry: the trailing blocks binding each substance's name
to its CAS number, the one place this format carries a CAS. The reader binds by
normalized name, so flows are grouped by that same key. A key whose flows state
two CAS gets no row, since a wrong CAS is worse than none; a key some of whose
flows state none gives its CAS to all of them on re-import. Both are warned.
-}
substanceRegistry :: SimpleDatabase -> SubstanceRegistry
substanceRegistry SimpleDatabase{..} =
    SubstanceRegistry
        { srLines = concat [header : sort rows ++ ["", "End", ""] | header <- mediumBlocks, let rows = [r | (h, r) <- registryRows, h == header], not (null rows)]
        , srWarnings =
            [ itemized Changed (T.pack (show (length clashes)) <> " substances state two CAS numbers under one name, which SimaPro binds to one, so none is written:") clashes
            | not (null clashes)
            ]
                <> [ itemized Changed (T.pack (show (length partial)) <> " substances state a CAS number on some of their flows only, and a re-import gives it to all of them:") partial
                   | not (null partial)
                   ]
        }
  where
    mediumBlocks :: [Text]
    mediumBlocks = ["Raw materials", "Airborne emissions", "Waterborne emissions", "Emissions to soil", "Non material emissions"]
    byName :: [[BiosphereFlow]]
    byName = map NE.toList (M.elems (groupInOrder [(normalizeName (bfName f), f) | f <- M.elems sdbBioFlows]))
    casOf :: BiosphereFlow -> Maybe Text
    casOf f = casText <$> validCas (bfCAS f)
    stating :: [([BiosphereFlow], [(BiosphereFlow, Text)])]
    stating = [(fs, [(f, c) | f <- fs, Just c <- [casOf f]]) | fs <- byName]
    registryRows :: [(Text, Text)]
    registryRows =
        [ (blockOf f, row [bfName f, unitNameOf sdbUnits (bfUnitId f), cas, ""])
        | (_, stated@((f, cas) : _)) <- stating
        , all ((== cas) . snd) stated
        ]
    -- Each spelling with its CAS: the clash is between them.
    clashes :: [Text]
    clashes =
        [ T.intercalate ", " [bfName f <> " " <> cas | (f, cas) <- stated]
        | (_, stated@((_, first) : _)) <- stating
        , any ((/= first) . snd) stated
        ]
    partial :: [Text]
    partial = [bfName f | (fs, stated@((f, cas) : _)) <- stating, all ((== cas) . snd) stated, length stated < length fs]
    -- The reader binds a CAS by name whichever of these blocks holds it.
    blockOf :: BiosphereFlow -> Text
    blockOf f = case compartmentName <$> bfCompartment f of
        Just NaturalResource -> "Raw materials"
        Just Water -> "Waterborne emissions"
        Just Soil -> "Emissions to soil"
        Just Air -> "Airborne emissions"
        Just Immaterial -> "Non material emissions"
        -- No block of the registry is theirs, and the trailing "Final waste
        -- flows" block is read as a process section, so they go with air.
        Just Waste -> "Airborne emissions"
        Just InventoryIndicator -> "Airborne emissions"
        Just Economic -> "Airborne emissions"
        Just Social -> "Airborne emissions"
        -- Where 'bioSection' files an emission of a flow stating no compartment.
        Nothing -> "Airborne emissions"

-- | The trailing blocks a database documents its processes with.
libraryLines :: DatabaseDocumentation -> [Text]
libraryLines DatabaseDocumentation{..} =
    concatMap (libraryBlockLines "System description" systemFields) dbdocSystems
        ++ concatMap (libraryBlockLines "Literature reference" literatureFields) dbdocLiterature
  where
    literatureFields :: [Text]
    literatureFields = ["Name", "Documentation link", "Category", "Description"]
    systemFields :: [Text]
    systemFields =
        [ "Name"
        , "Category"
        , "Description"
        , "Sub-systems"
        , "Cut-off rules"
        , "Energy model"
        , "Transport model"
        , "Waste model"
        , "Other assumptions"
        , "Other information"
        , "Allocation rules"
        ]

{- | One trailing documentation block. Every field SimaPro writes for its kind
is written in SimaPro's order, blank when the document leaves it so, then any
other field it was read with.
-}
libraryBlockLines :: Text -> [Text] -> LibraryDocument -> [Text]
libraryBlockLines keyword fields LibraryDocument{..} =
    [keyword, ""]
        ++ concatMap (\label -> field label (valueOf label)) fields
        ++ concat [field (docLabel s) (docText s) | s <- documentSections, docLabel s `notElem` fields]
        ++ ["End", ""]
  where
    field :: Text -> Text -> [Text]
    field label value = [label, freeText value, ""]
    valueOf :: Text -> Text
    valueOf "Name" = documentName
    valueOf "Category" = documentCategory
    valueOf label = foldMap docText (find ((== label) . docLabel) documentSections)

-- | Write canonical SimaPro CSV bytes to a file, or return the guard's 'Left'.
writeSimaProCSV :: WriterConfig -> FilePath -> SimpleDatabase -> IO (Either Text ())
writeSimaProCSV cfg path db =
    case serializeSimaProCSV cfg db of
        Left err -> pure (Left err)
        Right bytes -> Right <$> BS.writeFile path bytes
