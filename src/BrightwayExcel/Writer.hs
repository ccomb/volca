{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Writer for the Brightway Excel (@.xlsx@) inventory interchange format – the
inverse of "BrightwayExcel.Parser".

It serializes a 'SimpleDatabase' (the natural writer input, obtained from a
'Database' via 'toSimpleDatabase') back into the linear block-stream layout that
@bw2io@'s @ExcelImporter@ – and our own parser – consumes:

@
Database              <database name>

Database parameters
name        amount  formula          unit  uncertainty type  loc  scale  minimum  maximum  description
yield_rate  0.8                            4                              0.6      0.9
loss        0.2     1 - yield_rate

Activity              <activity name>
production amount     1
reference product     <product>
location              GLO
unit                  kilogram
documentation: Technology   <the section's text>
classification: ISIC        <the class>
date: created               2025-11-02
edition: referenceYear      2025
Parameters
name   amount   formula ...
Exchanges
name   amount   reference product   location   unit   categories   type           comment  database  formula   uncertainty type  loc  scale  minimum  maximum
...    1        <product>           GLO        kg                  production              <db>
...    0.5      <supplier product>  RoW        kg                  technosphere            <db>      2 * loss
Water  1.6e-4                       GLO        m3     air           biosphere               <db>                2                 ...  ...

@

== Parameters and formulas

The database's parameters and each process's own are written with their
formulas in Python, as Brightway reads them ('Database.ExportFormulas'): a
formula Python cannot state is written as its value and the warnings name it.
An activity's @Parameters@ row names no group, which Brightway reads as the
activity's own. Brightway recomputes a line's formula only in an activity with
parameters of its own, which the warnings say of the others.

== What a process states about itself

Its documentation sections, classifications, dates and years are written one
to a row, under a key 'Database.ActivityEntry' names them by: Brightway keeps
any key it does not know on the activity. Excel holds so many rows to a sheet,
and a database that needs them all for its processes is written without these
rows, which the warnings say.

== Determinism

The output is canonical and deterministic: activities are emitted sorted by
@(name, location)@, exchanges in a fixed role order (reference product, then
coproducts, then technosphere inputs, then biosphere flows – each group sorted
by flow name), and a single fixed @Exchanges@ column order is used regardless of
how the source file was laid out. Numbers are rendered with 'formatAmount' so
@1.0@ and @8.5@ are stable. The only volatile field – the workbook-level
database name – is supplied explicitly via 'WriterConfig', so a round-trip never
depends on ambient state (timestamps, tool version, machine).

== Encoding

An @.xlsx@ is a zip of XML parts, packed by "Zip" like every archive the engine
writes, of hand-built SpreadsheetML in the shape openpyxl/bw2io emit: one
worksheet @xl/worksheets/sheet1.xml@
of inline-string / numeric cells, wired through @xl/workbook.xml@ and its rels,
and announced by the OPC package manifest (@[Content_Types].xml@ and
@_rels/.rels@) that every reader but our own parser opens the archive through.
Inline strings (@t="inlineStr"@) are used throughout, so no shared-string table
is needed – and the parser already resolves either form.

Byte-identical round-trips are not a goal (zip stores per-entry metadata): the
contract proven by the spec is /logical-cell/ idempotence – re-exporting the
parsed content yields the same workbook, and 'parseBrightwayExcel' of the output
is structurally equal to the input.
-}
module BrightwayExcel.Writer (
    WriterConfig (..),
    defaultWriterConfig,
    writeBrightwayExcel,
    renderWorkbook,
    renderWorkbookWithWarnings,
    checkBrightwayExportable,
    checkSheetFits,
    wasteManifest,

    -- * Exposed for testing
    Cell (..),
    Fitted (..),
    fitted,
    sheetRows,
    formatAmount,
    renderCategories,
) where

import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, ord)
import qualified Data.IntMap.Strict as IM
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.ActivityEntry (EntryText (..), entryKey, entryText, statedEntries, withoutEntries)
import Database.ExportNote (ExportNote, NoteLevel (..), changed, itemized)

import Amount (readAmount)
import Data.Indexing (collisions)
import Database.ExportFormulas (Exported (..), ProcessExport (..), Scaled (..), Written (..), exportFormulas, frozenWarnings, processExport)
import Database.ExportSupplier (Dependencies, Elsewhere (..), Maker (..), Reader (..), Suppliers (..), boughtShared, buys, clashing, inDependency, makerOf, noDependencies, producerOf, unnamedWarnings)
import Database.Loader (normalizeText)
import EcoSpold.Common (showFFloatTrim)
import qualified Expr
import SubstanceRegistry (casText, validCas)
import Types
import UnitConversion (UnitConfig, canonicalUnitFor, convertUnit, defaultUnitConfig)
import Zip (zipFiles)

-- ---------------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------------

{- | The only export-time choice that is not derived from the database content:
the workbook-level @Database@ name written at the top of the sheet and into each
exchange's @database@ column. Pinning it here (rather than reading a clock or a
build version) is what makes round-trips reproducible.
-}
data WriterConfig = WriterConfig
    { wcDatabaseName :: Text
    , wcDependencies :: Dependencies
    -- ^ What the inputs buy from the databases this one depends on, which their rows name.
    , wcUnits :: UnitConfig
    -- ^ The unit table a line bought from the file is converted with ('writtenUnit').
    }
    deriving (Eq, Show)

-- | A neutral default name for ad-hoc exports.
defaultWriterConfig :: WriterConfig
defaultWriterConfig = WriterConfig{wcDatabaseName = "exported-database", wcDependencies = noDependencies, wcUnits = defaultUnitConfig}

-- ---------------------------------------------------------------------------
-- Cell model (mirrors the parser's CellValue / the spec emitter)
-- ---------------------------------------------------------------------------

-- | A cell to emit: text, a number, or an empty (omitted) cell.
data Cell
    = CText !Text
    | CNum !Double
    | CEmpty
    deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Top-level
-- ---------------------------------------------------------------------------

{- | Serialize a 'SimpleDatabase' to a Brightway @.xlsx@ workbook on disk, or
return the export guard's 'Left' without touching disk.
-}
writeBrightwayExcel :: WriterConfig -> SimpleDatabase -> FilePath -> IO (Either Text ())
writeBrightwayExcel cfg db path =
    case renderWorkbook cfg db of
        Left err -> pure (Left err)
        Right bytes -> Right <$> BL.writeFile path bytes

-- | Pure: assemble the full @.xlsx@ byte stream from the database.
renderWorkbook :: WriterConfig -> SimpleDatabase -> Either Text BL.ByteString
renderWorkbook cfg = fmap fst . renderWorkbookWithWarnings cfg

-- | The workbook, and what it could not write as the database holds it.
renderWorkbookWithWarnings :: WriterConfig -> SimpleDatabase -> Either Text (BL.ByteString, [ExportNote])
renderWorkbookWithWarnings cfg db = do
    checkBrightwayExportable (wcUnits cfg) (wcDependencies cfg) db
    checkSheetFits rows
    workbook <-
        zipFiles
            [ ("[Content_Types].xml", enc contentTypesXml)
            , ("_rels/.rels", enc packageRelsXml)
            , ("xl/workbook.xml", enc workbookXml)
            , ("xl/_rels/workbook.xml.rels", enc relsXml)
            , ("xl/worksheets/sheet1.xml", enc (sheetXml rows))
            ]
    pure
        ( workbook
        , ftNotes sheet
            <> wasteManifest (wcDependencies cfg) db
            <> unnamedWarnings (Suppliers FollowsFlows (wcDependencies cfg) db)
            <> frozenWarnings exported
            <> [itemized Changed (tshow (length spreadless) <> " parameters are written without their spread, a lognormal whose mean is not the amount or a number with no finite value:") spreadless | not (null spreadless)]
            <> [ itemized Changed (tshow (length unrecomputed) <> " processes have formulas and no parameter of their own, so Brightway keeps their formulas without recomputing them:") unrecomputed
               | not (null unrecomputed)
               ]
            <> [ itemized Changed (tshow (length against) <> " lines take in an emission or give out a resource, written on the side its compartment says with the same inventory:") against
               | not (null against)
               ]
        )
  where
    enc = TE.encodeUtf8

    rows :: [[Cell]]
    rows = ftRows sheet

    sheet :: Fitted
    sheet = fitted excelRows (rowsWith exported cfg) db

    exported :: Exported
    exported = exportedOf (wcUnits cfg) db

    against :: [Text]
    against =
        S.toList . S.fromList $
            [ activityName act <> " · " <> bfName flow
            | act <- M.elems (sdbActivities db)
            , ex@BiosphereExchange{bioDirection = dir} <- exchanges act
            , Just flow <- [M.lookup (exchangeFlowId ex) (sdbBioFlows db)]
            , dir /= directionOf (bfCompartment flow)
            ]

    spreadless :: [Text]
    spreadless =
        [ place <> " · " <> name
        | (place, params) <- ("the database", exDatabase exported) : [(activityName act, peParameters (processExport exported key)) | (key, act) <- M.toAscList (sdbActivities db)]
        , (name, (_, WrittenValue v (Just u))) <- M.toAscList params
        , isNothing (spreadCells v u)
        ]

    unrecomputed :: [Text]
    unrecomputed =
        [ activityName act
        | (key, act) <- M.toAscList (sdbActivities db)
        , let pe = processExport exported key
        , M.null (peParameters pe)
        , not (IM.null (peLines pe))
        ]

-- | The parameters and formulas as the workbook writes them: a formula follows its line into the unit 'writtenUnit' writes it in.
exportedOf :: UnitConfig -> SimpleDatabase -> Exported
exportedOf units db = exportFormulas Expr.Python (\_ ex -> Times (maybe 1 luPerLine (writtenUnit units db ex))) db

{- | Guard a Brightway Excel export against exchanges the writer cannot encode.
'exchangeRow' resolves each exchange's flow name and unit name from the database
maps; when either lookup misses, the row is 'Nothing' and dropped from the sheet,
silently losing an amount-bearing exchange. This check rejects such a database at
the export boundary instead, reporting the first offending activity and whether a
flow or a unit is missing.

Brightway also has no native waste exchange type. A waste sent to a treatment
of a dependency is written as a @technosphere@ row naming that treatment, its
amount times the sign of the treatment's reference: -3 kg to a treatment giving
out -1 kg, as Brightway writes it, and +3 kg to one taking in +1 kg; either reads
back as 3 kg treated. A waste linked to a treatment of the file itself is
rejected here: the row would read back as a purchase of the waste, inverting
it. An /orphan/ waste exchange (no treatment at all) never enters the matrix,
so 'exchangeRow' best-efforts it as technosphere and 'wasteManifest' reports it.

A biosphere exchange's 'BioDirection' is never written: the parser re-derives
it from the @categories@ compartment ('directionOf'). A line stating the other
direction, such as a flow of air an activity takes in, is written with its
amount and reads back on its compartment's side: the inventory adds amounts
whatever their direction, so it is the same, and the export says so.

An amount that does not re-parse to itself is rejected. The written decimal must
re-parse through 'Amount.readAmount' (the importer's correctly-rounded reader);
every finite amount does, so this rejects only the non-finite @NaN@/@Infinity@
that would otherwise substitute a different value on re-import.

Two products spelt alike in different units are rejected when their makers
share a name and a location, or a location where one is named like its product
('productsSpeltAlike'): a row names its maker by those alone, so the reader
could not link each row to the maker of its unit.

Databases whose exchanges all resolve, send no waste to a treatment of the file,
give no two makers of products spelt alike in different units one name and
location, and whose amounts all re-parse pass unchanged.
-}

-- | Where a waste exchange is treated, which decides how a workbook can write it.
data WasteFate = TreatedInDependency | TreatedInFile | Untreated
    deriving (Eq)

-- | The names of the activities with a waste exchange of this fate.
activitiesWithWaste :: Dependencies -> SimpleDatabase -> WasteFate -> [Text]
activitiesWithWaste deps db fate =
    [ activityName act
    | (key, act) <- M.toList (sdbActivities db)
    , any (\iex@(_, ex) -> isWasteExchange ex && fateOf (maker key iex) ex == fate) (zip [0 ..] (exchanges act))
    ]
  where
    maker = makerOf (Suppliers FollowsFlows deps db)
    fateOf m ex
        | inDependency m = TreatedInDependency
        | linkedWaste ex = TreatedInFile
        | otherwise = Untreated

{- | Best-effort export note for a database with /orphan/ waste exchanges –
waste rows that name no producer at all. Brightway has no waste
type, so 'exchangeRow' writes each as a technosphere flow. Such an exchange never
participates in the technosphere matrix ('Database.MatrixBuild.findProducer'
returns 'Nothing'), so the rewrite is inventory-neutral; only the waste
classification is lost on re-import. (A waste linked to a treatment of the file
would invert its sign and is rejected by 'checkBrightwayExportable'.)
Report which activities are affected so the loss is never silent.
-}
wasteManifest :: Dependencies -> SimpleDatabase -> [ExportNote]
wasteManifest deps db = case wasteActs of
    [] -> []
    _ -> [changed summary]
  where
    wasteActs = activitiesWithWaste deps db Untreated
    summary =
        tshow (length wasteActs)
            <> " activit"
            <> (if length wasteActs == 1 then "y" else "ies")
            <> " with end-of-life waste exchanges: Brightway has no waste type, so each"
            <> " was written as a technosphere flow. These outputs carry no producer link,"
            <> " so the inventory result is unchanged – only the waste classification is"
            <> " lost on re-import: "
            <> T.intercalate ", " (take 10 wasteActs)
            <> (if length wasteActs > 10 then ", … and " <> tshow (length wasteActs - 10) <> " more" else "")

{- | A sheet holds at most 1 048 576 rows, Excel's limit, which Brightway's
reader inherits: a longer one would open cut, or not at all.
-}
checkSheetFits :: [[Cell]] -> Either Text ()
checkSheetFits rows
    | length (take (excelRows + 1) rows) <= excelRows = Right ()
    | otherwise = Left ("Brightway Excel export cannot write this database: it takes more rows than the " <> tshow excelRows <> " a sheet holds.")

-- | How many rows a sheet holds.
excelRows :: Int
excelRows = 1048576

-- | The rows of a sheet, and what was left out of them for want of room.
data Fitted = Fitted
    { ftRows :: ![[Cell]]
    , ftNotes :: ![ExportNote]
    }
    deriving (Eq, Show)

{- | The rows of a database in a sheet holding so many: without what its
processes state about themselves when there is no room for it, rather than
refused for it.
-}
fitted :: Int -> (SimpleDatabase -> [[Cell]]) -> SimpleDatabase -> Fitted
fitted room rowsOf db
    | null (drop room rows) || rows == bare = Fitted{ftRows = rows, ftNotes = []}
    | otherwise = Fitted{ftRows = bare, ftNotes = [changed "The documentation, classifications, dates and years of the processes are left out: with them, the database takes more rows than a sheet holds."]}
  where
    rows, bare :: [[Cell]]
    rows = rowsOf db
    bare = rowsOf db{sdbActivities = M.map withoutEntries (sdbActivities db)}

checkBrightwayExportable :: UnitConfig -> Dependencies -> SimpleDatabase -> Either Text ()
checkBrightwayExportable units deps db =
    case catMaybes
        [ flowMsg <$> listToMaybe flowOffenders
        , unitMsg <$> listToMaybe unitOffenders
        , wasteMsg <$> listToMaybe wasteOffenders
        , refInputMsg <$> listToMaybe refInputOffenders
        , roundTripMsg <$> listToMaybe roundTripOffenders
        , parameterMsg <$> listToMaybe parameterOffenders
        , otherUnitMsg <$> listToMaybe otherUnitOffenders
        , alikeMsg <$> listToMaybe (productsSpeltAlike units db)
        , sharedMsg <$> listToMaybe sharedOffenders
        ] of
        [] -> Right ()
        violations -> Left (T.intercalate "\n\n" violations)
  where
    cannot consumer = "Brightway Excel export cannot represent activity \"" <> consumer <> "\": "
    flowMsg consumer = cannot consumer <> "an exchange references a flow absent from the database."
    unitMsg consumer = cannot consumer <> "an exchange references a unit absent from the registry."
    wasteMsg consumer =
        cannot consumer
            <> "a waste exchange links to a treatment of the file; Brightway has no waste type,"
            <> " and rewriting it as a technosphere flow would invert its sign on re-import."
    refInputMsg consumer =
        cannot consumer
            <> "a reference input (treatment process) has no Brightway encoding;"
            <> " it would round-trip to a duplicated, role-flipped exchange."
    parameterMsg (place, name, v) =
        "Brightway Excel export cannot represent " <> place <> ": parameter " <> name <> " is " <> tshow v <> ", which has no decimal form that re-parses to it."
    roundTripMsg (consumer, amt) =
        cannot consumer
            <> "exchange amount "
            <> tshow amt
            <> " does not re-parse to the same value (a non-finite amount)."
    -- The matrix converts a line to its maker's reference unit, so a line bought
    -- from a coproduct in a unit that does not convert to the coproduct's loads.
    otherUnitOffenders =
        [ (activityName a, own, theirs)
        | a <- M.elems (sdbActivities db)
        , ex <- exchanges a
        , Just theirs <- [makerUnitOf db ex]
        , Just own <- [unitNameOf (exchangeUnitId ex) db]
        , own /= theirs
        , isNothing (convertUnit units own theirs 1)
        ]
    otherUnitMsg (consumer, own, theirs) =
        cannot consumer
            <> "a line in "
            <> own
            <> " buys a product its maker makes in "
            <> theirs
            <> ", which it does not convert to, so Brightway could not link it."
    -- A row buying a product two activities of the file make names its maker
    -- by name and location, which two makers may not both write alike.
    sharedOffenders =
        [ (maybe "?" tfName (M.lookup (NE.head flows) (sdbTechFlows db)), NE.head same)
        | (flows, makers) <- boughtShared FollowsFlows db
        , same <- take 1 (clashing (\a -> (activityName a, activityLocation a)) makers)
        ]
    sharedMsg (product', a) =
        "Brightway Excel export cannot tell apart the activities making \""
            <> product'
            <> "\": two of them are named \""
            <> activityName a
            <> "\" at "
            <> activityLocation a
            <> ", so a re-import would link every input of it to one of them."
    alikeMsg :: NE.NonEmpty (Activity, TechnosphereFlow) -> Text
    alikeMsg makers =
        "Brightway Excel export cannot tell apart the products "
            <> T.intercalate " and " (map spelt (NE.toList (NE.nubBy (\x y -> tfId x == tfId y) (NE.map snd makers))))
            <> ": "
            <> T.intercalate " and " (map (\n -> "\"" <> n <> "\"") (NE.toList (NE.nub (NE.map (activityName . fst) makers))))
            <> " at "
            <> activityLocation (fst (NE.head makers))
            <> " make them, and a workbook names a maker by its name and location alone,"
            <> " so a re-import would link every input of them to one of the makers."
    spelt :: TechnosphereFlow -> Text
    spelt flow =
        "\"" <> tfName flow <> "\" (" <> maybe "unknown unit" unitName (M.lookup (tfUnitId flow) (sdbUnits db)) <> ")"
    -- Names of activities with at least one exchange satisfying @p@. Only the
    -- first offender is ever reported, so one entry per activity (not per
    -- exchange) is equivalent – and lets every guard share one comprehension.
    activitiesWith p =
        [activityName act | act <- M.elems (sdbActivities db), any p (exchanges act)]
    flowOffenders = activitiesWith (not . flowResolvable db)
    unitOffenders = activitiesWith (\ex -> M.notMember (exchangeUnitId ex) (sdbUnits db))
    wasteOffenders = activitiesWithWaste deps db TreatedInFile
    refInputOffenders = activitiesWith isReferenceInput
    roundTripOffenders =
        [ (activityName act, amt)
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , let amt = exchangeAmount ex
        , not (amountRoundTrips amt)
        ]
    amountRoundTrips amt = readAmount (formatAmount amt) == Just amt
    parameterOffenders =
        [ (place, name, v)
        | (place, params) <- ("the database", sdbParameters db) : [("activity \"" <> activityName act <> "\"", activityParameters act) | act <- M.elems (sdbActivities db)]
        , (name, parameter) <- M.toAscList params
        , v <- case parameterDefinition parameter of
            InputParameter x _ -> [x]
            CalculatedParameter _ x -> maybeToList x
        , not (amountRoundTrips v)
        ]

{- | The makers of products spelt alike in different units that a workbook
cannot tell apart, grouped by the location they share. The reader keeps a name
counted in two units as two products, but links a row to its maker by the
product name, the maker's name and its location only, so two makers writing all
three alike leave it one to pick for rows of both units. A maker named like its
product names no maker at all on its rows, so it is alike to every maker at its
location. Units are compared as the reader reads them, in the reference unit of
their dimension: a product counted in kWh by one activity and in MJ by another
is one product in MJ to it.
-}
productsSpeltAlike :: UnitConfig -> SimpleDatabase -> [NE.NonEmpty (Activity, TechnosphereFlow)]
productsSpeltAlike units db =
    [ same
    | (_, flows) <- collisions [(T.toCaseFold (T.strip (tfName f)), f) | f <- written]
    , NE.length (NE.nub (NE.map readAs flows)) > 1
    , let makers = [(a, f) | ((_, p), a) <- M.toList (sdbActivities db), f <- NE.toList flows, tfId f == p]
    , atPlace <- NE.groupAllWith (activityLocation . fst) makers
    , same <- if any namedLikeProduct atPlace then [atPlace] else NE.groupAllWith (normalizeText . activityName . fst) (NE.toList atPlace)
    , NE.length (NE.nub (NE.map (readAs . snd) same)) > 1
    ]
  where
    -- The reader takes a row repeating the product in its name cell as naming no maker.
    namedLikeProduct :: (Activity, TechnosphereFlow) -> Bool
    namedLikeProduct (a, f) = activityName a == tfName f

    -- A unit the table does not know is read as written, as the reader does.
    readAs :: TechnosphereFlow -> Maybe Text
    readAs f = (\u -> fromMaybe u (canonicalUnitFor units u)) . unitName <$> M.lookup (tfUnitId f) (sdbUnits db)

    written :: [TechnosphereFlow]
    written =
        mapMaybe
            (`M.lookup` sdbTechFlows db)
            (S.toList (S.fromList [exchangeFlowId ex | act <- M.elems (sdbActivities db), ex@TechnosphereExchange{} <- nonPlainExchanges act]))

{- | Whether an exchange's flow is present in the map 'exchangeRow' reads it
from – the same per-role lookup as 'flowNameOf', so this predicts exactly the
rows the writer would drop.
-}
flowResolvable :: SimpleDatabase -> Exchange -> Bool
flowResolvable db ex = case ex of
    TechnosphereExchange{} -> M.member (exchangeFlowId ex) (sdbTechFlows db)
    WasteExchange{} -> M.member (exchangeFlowId ex) (sdbWasteFlows db)
    BiosphereExchange{} -> M.member (exchangeFlowId ex) (sdbBioFlows db)

-- ---------------------------------------------------------------------------
-- Sheet content (pure)
-- ---------------------------------------------------------------------------

{- | The whole worksheet as a list of rows. A leading @Database@ section, the
database's parameters, then one activity block per activity, separated by
blank rows. Activities are sorted by @(name, location)@ for determinism.
Brightway reads a section's rows down to the next blank one, so the
parameters stand between two.
-}
sheetRows :: WriterConfig -> SimpleDatabase -> [[Cell]]
sheetRows cfg db = rowsWith (exportedOf (wcUnits cfg) db) cfg db

-- | The rows, from the parameters and formulas already computed for the warnings.
rowsWith :: Exported -> WriterConfig -> SimpleDatabase -> [[Cell]]
rowsWith exported cfg db =
    [ [CText "Database", CText (wcDatabaseName cfg)]
    , []
    ]
        ++ (if M.null (exDatabase exported) then [] else [CText "Database parameters"] : parameterTable (exDatabase exported) ++ [[]])
        ++ concatMap (\(key, a) -> activityRows cfg db (maker key) (processExport exported key) a ++ [[]]) sortedActivities
  where
    maker = makerOf (Suppliers FollowsFlows (wcDependencies cfg) db)
    sortedActivities :: [((UUID, UUID), Activity)]
    sortedActivities =
        sortOn (\(_, a) -> (activityName a, activityLocation a)) (M.toList (sdbActivities db))

-- | A parameter table: its header, then one row per parameter, by name.
parameterTable :: M.Map Text (Parameter, Written) -> [[Cell]]
parameterTable params =
    map CText ["name", "amount", "formula", "unit", "uncertainty type", "loc", "scale", "minimum", "maximum", "description"]
        : [ [CText name, amount, formula, maybe CEmpty CText (parameterUnit p)] ++ spread ++ [if T.null (parameterDescription p) then CEmpty else CText (parameterDescription p)]
          | (name, (p, written)) <- M.toAscList params
          , let (amount, formula, spread) = case written of
                    WrittenValue v u -> (CNum v, CEmpty, fromMaybe noSpread (spreadCells v =<< u))
                    WrittenFormula f -> (maybe CEmpty CNum (storedValue p), CText f, noSpread)
          ]

-- | The five spread columns of a row that states no distribution.
noSpread :: [Cell]
noSpread = replicate 5 CEmpty

{- | A spread as the columns @uncertainty type@, @loc@, @scale@, @minimum@ and
@maximum@ state it, the inverse of 'BrightwayExcel.Parser.uncertaintyOf'. None
for a lognormal whose geometric mean is not the amount, which the reader would
leave out, and for one with a number of no finite value.
-}
spreadCells :: Double -> Uncertainty -> Maybe [Cell]
spreadCells amount u = if all finite numbers && agreeing then Just (map numberCell cells) else Nothing
  where
    cells :: [Maybe Double]
    cells = case u of
        Lognormal mean deviation -> [Just 2, Just (log (abs mean)), Just (log deviation), Nothing, Nothing]
        Normal mean deviation -> [Just 3, Just mean, Just deviation, Nothing, Nothing]
        Uniform low high -> [Just 4, Nothing, Nothing, Just low, Just high]
        Triangular low likely high -> [Just 5, Just likely, Nothing, Just low, Just high]
    numbers :: [Double]
    numbers = catMaybes cells
    agreeing :: Bool
    agreeing = case u of
        Lognormal mean _ -> Expr.agrees (exp (log (abs mean))) (abs amount)
        Normal{} -> True
        Uniform{} -> True
        Triangular{} -> True
    finite :: Double -> Bool
    finite x = not (isNaN x || isInfinite x)
    numberCell :: Maybe Double -> Cell
    numberCell = maybe CEmpty CNum

-- | The fixed canonical @Exchanges@ table header.
exchangeHeader :: [Cell]
exchangeHeader =
    map
        CText
        ["name", "amount", "reference product", "location", "unit", "categories", "type", "comment", "database", "CAS number", "formula", "uncertainty type", "loc", "scale", "minimum", "maximum"]

{- | One activity block: the @Activity@ row, metadata key/value rows, the
@Exchanges@ header, then one row per exchange in canonical order. The metadata
@production amount@ / @unit@ / @reference product@ are taken from the activity's
reference exchange so a parse → write round-trip reproduces them, and the
@production amount@ fallback stays consistent with the reference row's amount.

'activityDescription' is newline-joined into the single @comment@ cell the
format allows. The parser reads it back as a one-element description
('Data.Maybe.maybeToList'), so an activity carrying a /multi-paragraph/
description is not a fixed point of @parse . write@ (the text survives; the
paragraph split does not). Once parsed it has ≤1 element and round-trips exactly
– the same "fixed-point over the parser's image" caveat the parser documents for
reference-unit canonicalization.
-}
activityRows :: WriterConfig -> SimpleDatabase -> ((Int, Exchange) -> Maker) -> ProcessExport -> Activity -> [[Cell]]
activityRows cfg db makerAt pe act =
    [ [CText "Activity", CText (activityName act)]
    , [CText "production amount", CNum refAmount]
    ]
        ++ [[CText "reference product", CText p] | p <- maybeToList refProduct]
        ++ [[CText "location", CText (activityLocation act)]]
        ++ [[CText "unit", CText u] | u <- maybeToList refUnit, not (T.null u)]
        ++ [[CText "comment", CText comment] | not (null (activityDescription act))]
        ++ [[CText (entryKey stated), CText value] | stated <- map entryText (statedEntries act), Just value <- [etValue stated]]
        ++ (if M.null (peParameters pe) then [] else [CText "Parameters"] : parameterTable (peParameters pe))
        ++ [[CText "Exchanges"], exchangeHeader]
        ++ exchangeDataRows
  where
    comment = T.intercalate "\n" (activityDescription act)
    -- Numbered before the sort: a line's formula is found by its place in the activity.
    numbered :: [(Int, Exchange)]
    numbered = orderedExchanges snd db (zip [0 ..] (exchanges act))
    ordered :: [Exchange]
    ordered = map snd numbered
    exchangeDataRows :: [[Cell]]
    exchangeDataRows = mapMaybe (\(i, ex) -> exchangeRow cfg db act (makerAt (i, ex)) (IM.lookup i (peLines pe)) ex) numbered
    refExchange = lookup' exchangeIsReference ordered
    refProduct = refExchange >>= flowNameOf db
    refUnit = (`unitNameOf` db) . exchangeUnitId =<< refExchange
    refAmount = maybe 1 exchangeAmount refExchange

{- | Canonical exchange order: reference product first, then coproducts, then
ordinary technosphere inputs, then biosphere flows – each group sorted by flow
name, with the flow id as a stable tiebreaker for same-named flows. Sorting by
name keeps the exported columns legible; the id tiebreaker keeps the order total
and deterministic, so two databases with the same content serialize identically.
-}
orderedExchanges :: (a -> Exchange) -> SimpleDatabase -> [a] -> [a]
orderedExchanges exchangeOf db exs = concatMap (sortOn (sortKey . exchangeOf)) groups
  where
    groups = [refs, coproducts, techInputs, bios, wastes]
    refs = filter (exchangeIsReference . exchangeOf) exs
    coproducts = filter ((\ex -> isCoproduct ex || isAvoidedProduct ex) . exchangeOf) exs
    techInputs = filter (isTechInput . exchangeOf) exs
    bios = filter (isBio . exchangeOf) exs
    wastes = filter (isWaste . exchangeOf) exs
    sortKey ex = (flowNameOf db ex, exchangeFlowId ex)

isCoproduct :: Exchange -> Bool
isCoproduct = \case
    TechnosphereExchange{techRole = Coproduct} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

{- | Ordinary technosphere inputs only. 'ReferenceInput' is intentionally
excluded: it already belongs to the reference group ('exchangeIsReference'),
so matching it here too would emit the exchange twice – double-counting its
coefficient when the workbook is re-imported and duplicate (i,j) entries are
summed. Each role thus lands in exactly one group.
-}
isAvoidedProduct :: Exchange -> Bool
isAvoidedProduct = \case
    TechnosphereExchange{techRole = AvoidedProduct} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

isTechInput :: Exchange -> Bool
isTechInput = \case
    TechnosphereExchange{techRole = Input} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

isBio :: Exchange -> Bool
isBio = \case
    BiosphereExchange{} -> True
    TechnosphereExchange{} -> False
    WasteExchange{} -> False

isWaste :: Exchange -> Bool
isWaste = \case
    WasteExchange{} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False

-- | A treatment process's reference input – rejected by 'checkBrightwayExportable'.
isReferenceInput :: Exchange -> Bool
isReferenceInput = \case
    TechnosphereExchange{techRole = ReferenceInput} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

{- | Render one exchange to a data row aligned to 'exchangeHeader'. Returns
'Nothing' for an exchange whose flow or unit is missing from the database (it
cannot be written faithfully, so it is dropped rather than emitted with blanks
that would re-parse into a different flow). The @reference product@ column
carries the flow name, from which the parser reconstructs the same flow UUID for
a product made in the workbook. A row buying from a database this one depends
on names that database, that supplier's activity and its location, which the
parser reads as bought there. A production row names its own block, and a row
bought from an activity of the workbook names that activity and the location
of its block, as Brightway links them. Any other row names the
workbook, with @name@ carrying the supplier activity where the source named
one and repeating the flow name where it did not; a supplier named with no
product leaves @reference product@ empty. Then come the line's formula, if
it has one, and its distribution, if it states one.
-}
exchangeRow :: WriterConfig -> SimpleDatabase -> Activity -> Maker -> Maybe Text -> Exchange -> Maybe [Cell]
exchangeRow cfg db act maker formula = \case
    ex@TechnosphereExchange{techAmount = amt, techRole = role, techLocation = loc, techSupplierClaim = claim} -> do
        name <- flowNameOf db ex
        LineUnit{luName = unit, luPerLine = perLine} <- writtenUnit (wcUnits cfg) db ex
        -- Brightway links a row to the block whose name, reference product, unit
        -- and location it states: a production row states its own block, a row
        -- bought in the file its maker's block, a row bought in a dependency that
        -- supplier. The line's own location may be blank or spelt otherwise.
        let (supplier, product', location, database)
                | exchangeIsProductOutput ex = blockOf act
                | otherwise = case maker of
                    InDependency e -> (elActivity e, CText name, elLocation e, elDatabase e)
                    OneOfMakers a -> blockOf a
                    SoleMaker a -> blockOf a
                    Dangling _ -> asStated
                    NoLink -> asStated
            blockOf a = (activityName a, CText name, activityLocation a, wcDatabaseName cfg)
            asStated = (namedSupplier claim name, statedProduct claim name, locationCode loc, wcDatabaseName cfg)
        Just $
            [ CText supplier
            , CNum (amt * perLine)
            , product'
            , locCell location
            , CText unit
            , CEmpty
            , CText (techTypeLabel role)
            , commentCell (techComment ex)
            , CText database
            , CEmpty
            , formulaCell formula
            ]
                ++ lineSpread (amt * perLine) ex
    ex@BiosphereExchange{bioAmount = amt, bioLocation = loc} -> do
        flow <- M.lookup (exchangeFlowId ex) (sdbBioFlows db)
        unit <- unitNameOf (exchangeUnitId ex) db
        Just $
            [ CText (bfName flow)
            , CNum amt
            , CEmpty
            , locCell (locationCode loc)
            , CText unit
            , CText (renderCategories (bfCompartment flow))
            , CText "biosphere"
            , commentCell (bioComment ex)
            , CText (wcDatabaseName cfg)
            , maybe CEmpty (CText . casText) (validCas (bfCAS flow))
            , formulaCell formula
            ]
                ++ lineSpread amt ex
    ex@WasteExchange{waAmount = amt, waLocation = loc} -> do
        name <- flowNameOf db ex
        unit <- unitNameOf (exchangeUnitId ex) db
        -- Brightway has no waste type. A waste a dependency treats is a row
        -- naming the treatment, signed as its reference ('checkBrightwayExportable').
        -- Any other reaching here is an orphan, which never enters the technosphere
        -- matrix: written as a technosphere flow it is inventory-neutral, and only
        -- the waste classification is lost on re-import. 'wasteManifest' reports it.
        -- A formula turns with its amount, or Brightway would recompute the waste
        -- the other way round.
        let (supplier, turned, location, database) = case maker of
                InDependency e -> (elActivity e, signFactor (elReferenceSign e), elLocation e, elDatabase e)
                _ -> (name, 1, locationCode loc, wcDatabaseName cfg)
            amount = amt * turned
            formula' = if turned < 0 then (\f -> "-(" <> f <> ")") <$> formula else formula
        Just $
            [ CText supplier
            , CNum amount
            , CText name
            , locCell location
            , CText unit
            , CEmpty
            , CText "technosphere"
            , commentCell (waComment ex)
            , CText database
            , CEmpty
            , formulaCell formula'
            ]
                ++ lineSpread amount ex
  where
    locCell l = if T.null l then CEmpty else CText l
    commentCell = maybe CEmpty CText
    formulaCell = maybe CEmpty CText
    -- A line's distribution around the amount its row states; none on an amount of 0, where every draw is 0.
    lineSpread written ex = fromMaybe noSpread (spreadCells written =<< spreadAt written (exchangeSpread ex))

{- | The @name@ column: the supplier activity where the source named one, and
the flow name where it designated by the product row instead.
-}
namedSupplier :: SupplierClaim -> Text -> Text
namedSupplier claim flowName = case claim of
    ClaimByName supplier -> supplier
    ClaimByNameAlone supplier -> supplier
    ClaimByProduct -> flowName
    ClaimById _ -> flowName
    ClaimByDatasetNumber _ -> flowName

{- | The @reference product@ column: left empty for a supplier named with no
product, so the row reads back as naming the activity alone.
-}
statedProduct :: SupplierClaim -> Text -> Cell
statedProduct claim flowName = case claim of
    ClaimByNameAlone _ -> CEmpty
    ClaimByName _ -> CText flowName
    ClaimByProduct -> CText flowName
    ClaimById _ -> CText flowName
    ClaimByDatasetNumber _ -> CText flowName

-- | Brightway @type@ label for a technosphere role.
techTypeLabel :: TechRole -> Text
techTypeLabel = \case
    ReferenceProduct -> "production"
    Coproduct -> "production"
    AvoidedProduct -> "substitution"
    ReferenceInput -> "technosphere"
    Input -> "technosphere"

{- | Render a 'Compartment' to a Brightway @categories@ cell (@"air"@ or
@"natural resource::in water"@). 'Nothing' (no compartment recorded) and an
empty medium both become an empty cell – the inverse of 'splitCategories'.
An unspecified subcompartment is written as none, the way Brightway holds it:
biosphere3 has @("air",)@, never @("air", "unspecified")@.
-}
renderCategories :: Maybe Compartment -> Text
renderCategories = \case
    Nothing -> ""
    Just (Compartment comp sub) -> case sub of
        Just s | T.toLower (T.strip s) `notElem` ["", "unspecified", "(unspecified)"] -> mediumText comp <> "::" <> s
        _ -> mediumText comp

-- ---------------------------------------------------------------------------
-- Lookups (pure)
-- ---------------------------------------------------------------------------

-- | Resolve the display name of a technosphere/waste exchange's flow.
flowNameOf :: SimpleDatabase -> Exchange -> Maybe Text
flowNameOf db = \case
    ex@TechnosphereExchange{} -> tfName <$> M.lookup (exchangeFlowId ex) (sdbTechFlows db)
    ex@WasteExchange{} -> wfName <$> M.lookup (exchangeFlowId ex) (sdbWasteFlows db)
    ex@BiosphereExchange{} -> bfName <$> M.lookup (exchangeFlowId ex) (sdbBioFlows db)

-- | The unit a line is written in, and what one unit of the line is in it.
data LineUnit = LineUnit {luName :: !Text, luPerLine :: !Double}

{- | A line bought from a product of the file is written in the unit its maker's
row for that product states: Brightway links a line by its unit, and would
leave one bought in kWh from a product made in MJ unlinked. Any other line
keeps its unit. A line whose unit does not convert to its maker's is refused
by 'checkBrightwayExportable' before any row is written.
-}
writtenUnit :: UnitConfig -> SimpleDatabase -> Exchange -> Maybe LineUnit
writtenUnit units db ex = do
    own <- unitNameOf (exchangeUnitId ex) db
    Just . fromMaybe (LineUnit own 1) $ do
        theirs <- makerUnitOf db ex
        if theirs == own then Nothing else LineUnit theirs <$> convertUnit units own theirs 1

{- | The unit the maker of the file states for the product a line buys, found
from the line alone as 'makerOf' finds it, so the formula hook reaches it too.
The maker's row for this very product: a block kept whole makes it as a
coproduct, in a unit of its own.
-}
makerUnitOf :: SimpleDatabase -> Exchange -> Maybe Text
makerUnitOf db = \case
    TechnosphereExchange{techRole = role, techActivityLinkId = Just supplier, techFlowId = flow}
        | buys role -> do
            maker <- producerOf db supplier flow
            made <- lookup' (\p -> exchangeIsProductOutput p && exchangeFlowId p == flow) (exchanges maker)
            unitNameOf (exchangeUnitId made) db
    TechnosphereExchange{} -> Nothing
    BiosphereExchange{} -> Nothing
    WasteExchange{} -> Nothing

unitNameOf :: UUID -> SimpleDatabase -> Maybe Text
unitNameOf uid db = unitName <$> M.lookup uid (sdbUnits db)

-- | First element matching a predicate (total; no partial 'head').
lookup' :: (a -> Bool) -> [a] -> Maybe a
lookup' p = foldr (\x acc -> if p x then Just x else acc) Nothing

-- ---------------------------------------------------------------------------
-- Numeric formatting (pure, deterministic)
-- ---------------------------------------------------------------------------

{- | Canonical numeric rendering for amount cells. Integers print without a
decimal point (@1@, not @1.0@); every other value uses the shared fixed-point
'showFFloatTrim' (never scientific), the exact inverse of 'Amount.readAmount':
every finite amount re-parses through that correctly-rounded reader. A
non-finite value has no numeric-cell form; 'checkBrightwayExportable' rejects it,
so the guarded path never emits one. A non-finite value still renders as
its (non-parseable) @"NaN"@/@"Infinity"@ form so a stray re-import fails loudly
rather than reading a misleading number.
-}
formatAmount :: Double -> Text
formatAmount d
    | isNaN d || isInfinite d = tshow d
    | d == fromIntegral i && abs d < 1.0e15 = T.pack (show i)
    | otherwise = T.pack (showFFloatTrim d)
  where
    i = round d :: Integer

-- ---------------------------------------------------------------------------
-- SpreadsheetML emitter (hand-built, mirrors the parser's reader)
-- ---------------------------------------------------------------------------

{- | The OPC package manifest. Our parser reads @xl/worksheets/sheet1.xml@
straight out of the zip, but openpyxl (and so @bw2io@, and Excel) resolves parts
through this map of extension and part name to content type, and fails with a
plain @KeyError@ when the archive has none.
-}
contentTypesXml :: Text
contentTypesXml =
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
        <> "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
        <> "<Default Extension=\"rels\""
        <> " ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
        <> "<Default Extension=\"xml\" ContentType=\"application/xml\"/>"
        <> "<Override PartName=\"/xl/workbook.xml\""
        <> " ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml\"/>"
        <> "<Override PartName=\"/xl/worksheets/sheet1.xml\""
        <> " ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml\"/>"
        <> "</Types>"

-- | Package-level relationships: which part is the workbook.
packageRelsXml :: Text
packageRelsXml =
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
        <> "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
        <> "<Relationship Id=\"rId1\""
        <> " Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\""
        <> " Target=\"xl/workbook.xml\"/>"
        <> "</Relationships>"

workbookXml :: Text
workbookXml =
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
        <> "<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\""
        <> " xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\">"
        <> "<sheets><sheet name=\"data\" sheetId=\"1\" r:id=\"rId1\"/></sheets>"
        <> "</workbook>"

relsXml :: Text
relsXml =
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
        <> "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
        <> "<Relationship Id=\"rId1\""
        <> " Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet\""
        <> " Target=\"worksheets/sheet1.xml\"/>"
        <> "</Relationships>"

sheetXml :: [[Cell]] -> Text
sheetXml rows =
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
        <> "<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetData>"
        <> T.concat [rowXml n r | (n, r) <- zip [1 ..] rows]
        <> "</sheetData></worksheet>"

rowXml :: Int -> [Cell] -> Text
rowXml n cells =
    "<row r=\""
        <> tshow n
        <> "\">"
        <> T.concat [cellXml col n cell | (col, cell) <- zip [0 ..] cells]
        <> "</row>"

-- | Empty cells are omitted entirely (sparse rows, like the parser expects).
cellXml :: Int -> Int -> Cell -> Text
cellXml _ _ CEmpty = ""
cellXml col n (CNum d) =
    "<c r=\"" <> cellRef col n <> "\" t=\"n\"><v>" <> formatAmount d <> "</v></c>"
cellXml col n (CText t) =
    "<c r=\""
        <> cellRef col n
        <> "\" t=\"inlineStr\"><is><t xml:space=\"preserve\">"
        <> escapeXml t
        <> "</t></is></c>"

-- | A1-style cell reference. Columns beyond Z use multi-letter references.
cellRef :: Int -> Int -> Text
cellRef col n = columnLetters col <> tshow n

columnLetters :: Int -> Text
columnLetters = T.pack . reverse . go
  where
    go c =
        let (q, r) = (c `div` 26, c `mod` 26)
            letter = chr (ord 'A' + r)
         in letter : if q == 0 then [] else go (q - 1)

escapeXml :: Text -> Text
escapeXml =
    T.replace "\"" "&quot;"
        . T.replace ">" "&gt;"
        . T.replace "<" "&lt;"
        . T.replace "&" "&amp;"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
