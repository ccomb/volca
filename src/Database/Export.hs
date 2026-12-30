{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | Format dispatch for database export.

Inverts the upload/parse path: given an in-memory 'Database', serialize it to
bytes in one of the supported formats by delegating to the per-format writer.

Single-file formats (SimaPro CSV, EcoSpold 1, Brightway Excel) serialize to one
byte stream. Multi-file formats (EcoSpold 2, ILCD, an openLCA package) are inherently
directory trees, so they are packaged into a deterministic zip archive.
'OpenLcaImpactCategory' has no database writer (methods have their own) and
'UnknownFormat' is not a real target, so both fail loudly ('Left') rather than
emit a silent empty file.
-}
module Database.Export (
    serializeDatabase,
    ExportedAs (..),
    ownProductsAsOpenLca,
    Beyond (..),
    AggregatedDatasets (..),
    Exported (..),
    ExportBytes (..),
    bytesOf,
    extentOf,
    namedAfterLinks,
    ProductIdentity (..),
    MethodExportFormat (..),
    parseMethodExportFormat,
    serializeMethodCollection,
) where

import Control.Monad (mfilter)
import Data.Bifunctor (bimap, first)
import qualified Data.ByteString.Lazy as BL
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day)
import Database.ExportNote (ExportNote (..), NoteLevel (..), changed, itemized)

import qualified BrightwayExcel.Writer as BE
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.UUID (UUID)
import Database.Allocation (producerKeyOf)
import Database.ExportFormulas (valuesOnly)
import qualified Database.ExportFormulas as EF
import Database.ExportSupplier (Dependencies (..), Elsewhere (..))
import Database.ExportWaste (wastesAsInputs, wastesAsPurchases)
import Database.FlowRenaming (Decision (..), RenameContext, RenamingOutcome (..), RenamingTables (..), ReportRow (..), inventoryRenamed, renameElementaryFlows, renamed, renamingFile)
import Database.Loader (lineInLinkUnit)
import Database.RecipeFile (DatabaseName (..), SupplierHome (..))
import Database.Upload (DatabaseFormat (..), referenceConventionOf)
import qualified EcoSpold.Writer1 as ES1
import qualified EcoSpold.Writer2 as ES2
import ILCD.Declarations (Declarations, regionalisedLocation)
import qualified ILCD.Writer as ILCD
import Method.Mapping (isExclusionCF)
import Method.Types (Method (..), MethodCollection (..))
import qualified Method.WriterCSV as MWC
import qualified Method.WriterILCD as MWI
import qualified Method.WriterOlcaSchema as MWO
import qualified Method.WriterSimaPro as MW
import OlcaSchema.ProductKey (OpenLcaProduct (..), openLcaId)
import qualified OlcaSchema.Writer as OLCA
import SimaPro.Parser (generateUnitUUID)
import qualified SimaPro.Writer as SP
import SubstanceRegistry (Cas (..))
import Types (
    Activity (..),
    AnsweredExchange (..),
    BiosphereFlow (..),
    CrossDBLink (..),
    Database (..),
    Exchange (..),
    FlowKind (..),
    Licence,
    RecordedSupplier (..),
    ReferenceConvention (..),
    Release,
    ScenarioValue,
    SimpleDatabase (..),
    TechnosphereFlow (..),
    Unit (..),
    WasteFlow (..),
    claimedRecord,
    exchangeFlowId,
    exchangeIsReference,
    exchangeSupplierClaim,
    exchangeUnitId,
    exchanges,
    findProcessId,
    flowKindCAS,
    flowKindName,
    noQualityRating,
    nonPlainExchanges,
    packExchanges,
    readingSign,
    scaleExchange,
    simpleDatabaseOf,
    toSimpleDatabase,
 )
import UnitConversion (UnitConfig)
import Zip (Extent (..), zipFiles)

{- | How a database is written: what it says of itself that a format writes
(its name, which Brightway's rows use to tell the file's own products from
bought ones, its release, which EcoSpold 1 cites as every dataset's source,
and its licence, from which EcoSpold 1 says whether the data is under
copyright), what it does beyond writing the database, and what every
process declares on the request's word, which only ILCD writes.
-}
data ExportedAs = ExportedAs
    { eaName :: !Text
    , eaRelease :: !(Maybe Release)
    , eaLicence :: !Licence
    , eaBeyond :: !Beyond
    , eaDeclarations :: !(Maybe Declarations)
    , eaOpenLcaProducts :: !(M.Map (UUID, UUID) OpenLcaProduct)
    {- ^ The product openLCA made of each of its processes, for a database that
    came from openLCA; empty for any other.
    -}
    }

{- | What an export does beyond writing the database: name its elementary
flows after targets, write processes a second time as aggregated datasets,
which only ILCD holds, both, or neither. With both, the aggregated
inventories and the life cycle models name the flows as the unit processes do.
-}
data Beyond = Beyond
    { byRenaming :: !(Maybe (NonEmpty RenameContext))
    , byAggregates :: !(Maybe AggregatedDatasets)
    }

{- | The aggregated datasets asked, the database at the values the life cycle
models set their processes to, when they set any, and the scores each unit
process states, when they are asked.
-}
data AggregatedDatasets = AggregatedDatasets
    { adMade :: !(M.Map (UUID, UUID) ILCD.Aggregate)
    , adScenario :: !(Maybe Database)
    , adUnitScores :: !(M.Map (UUID, UUID) [ILCD.ImpactResult])
    }

-- | The aggregated datasets an ILCD export writes, the database at its models' values, and what it says of them.
data AsWritten = AsWritten
    { awMade :: !(M.Map (UUID, UUID) ILCD.Aggregate)
    , awAtValues :: !(Maybe ILCD.AtValues)
    , awNotes :: ![ExportNote]
    }

{- | The bytes of a database written, and how they come: built whole in memory,
so their size is known for the asking, or written as they are read, so they
are never held whole and their size is known only at the end.
-}
data ExportBytes
    = Whole BL.ByteString
    | Streamed BL.ByteString
    deriving (Show)

-- | The bytes, however they come.
bytesOf :: ExportBytes -> BL.ByteString
bytesOf = \case
    Whole bytes -> bytes
    Streamed bytes -> bytes

-- | What is known of their size without reading them: measuring streamed bytes would hold them whole.
extentOf :: ExportBytes -> Extent
extentOf = \case
    Whole bytes -> Measured (BL.length bytes)
    Streamed _ -> Unmeasured

-- | A database written: the bytes, what the writers had to approximate, and the report on every flow when it was renamed.
data Exported = Exported
    { exBytes :: !ExportBytes
    , exWarnings :: ![ExportNote]
    , exRenaming :: !(Maybe [ReportRow])
    }
    deriving (Show)

{- | Serialize a database to a single byte stream in the requested format, paired
with any best-effort approximation warnings. Pure: the multi-file formats are
zipped in-memory. Fails loudly for formats without a writer. The saved
scenarios given, by name, are written by an openLCA package alone, on its
product systems.

The warning list is empty for a faithful export and non-empty when a writer had
to approximate. Three writers approximate today (an openLCA package as ILCD does,
plus what 'OlcaSchema.Writer.serializeOlcaPackage' lists): Brightway has no waste type, so
it rewrites /orphan/ waste exchanges as technosphere flows (inventory-neutral,
but the waste tag is lost on re-import); ILCD keys one process per dataset UUID,
so a multi-output activity's products export as separate, unlinked datasets
('ILCD.Writer.splitWarnings'). Returning bytes and warnings together shares the
one 'toSimpleDatabase' conversion and keeps them from drifting apart.

The dependencies are the suppliers its inputs buy from the databases it
depends on ('Database.ExportSupplier.dependenciesOf'). SimaPro and Brightway
name them on the rows buying from them, ILCD writes the place each states,
and EcoSpold 1 writes the name, place and unit of each, for a reader holding
that database beside the file. Only those four read them, so only they fail when the suppliers
could not be worked out: the formats pointing at a supplier export all the
same, under the names the source gave. Only Brightway writes the database's
name, which its rows use to tell the file's own products from bought ones. Before any writer, each input a dependency supplies is
written under that supplier's product and identity ('namedAfterLinks').

The day given is the export's: EcoSpold 1 dates a dataset that states no date
of its own with it.

Given a target list of flows, every elementary flow is then written under the
name of the one target flow it is the same as ('renameElementaryFlows'), and
the report on every flow comes back beside the bytes.
-}
serializeDatabase :: RenamingTables -> Day -> DatabaseFormat -> M.Map Text [ScenarioValue] -> Either Text Dependencies -> ExportedAs -> Database -> Either Text Exported
serializeDatabase tables today fmt saved dependencies ExportedAs{eaName = name, eaRelease = release, eaLicence = licence, eaBeyond = beyond, eaDeclarations = declarations, eaOpenLcaProducts = openLcaProducts} db
    | isJust (byAggregates beyond), fmt /= ILCDProcess = Left "Aggregated datasets are written by the ILCD export only."
    | isJust declarations, fmt /= ILCDProcess = Left "Declarations are written by the ILCD export only."
    | otherwise = fmap (\(bytes, said) -> Exported bytes (linkWarnings <> renameWarnings <> casWarnings <> ratingWarnings <> said) report) $ case fmt of
        -- Each writer runs its own check*Exportable and returns 'Left' on a database
        -- the format cannot represent faithfully, so the guard is unskippable.
        SimaProCSV -> dependencies >>= \deps -> fmap (spellingWarnings <>) . first (Whole . BL.fromStrict) <$> SP.serializeSimaProCSVWithWarnings SP.defaultWriterConfig{SP.wcDependencies = deps} sdb
        -- One lazy chunk per dataset, never one value holding the file: see
        -- 'ES1.writeSimpleDatabaseChunks' for what a single chunk costs at this size.
        EcoSpold1 ->
            dependencies >>= \deps ->
                let opts = (ES1.canonicalWriterOptions today){ES1.woDependencies = deps, ES1.woUnits = units, ES1.woRelease = release, ES1.woLicence = licence}
                 in valuesOnlyWith (ES1.renamedProducts sdb ++ ES1.blockWarnings opts sdb) (Streamed . BL.fromChunks . map TE.encodeUtf8 <$> ES1.writeSimpleDatabaseChunks opts sdb)
        EcoSpold2 -> do
            supplierToldApart "EcoSpold 2" db
            (files, said) <- ES2.writeEcoSpold2WithWarnings ES2.noVolatileMeta sdb
            (,said) . Whole <$> zipText files
        ILCDProcess -> do
            deps <- dependencies
            AsWritten{awMade = aggregates, awAtValues = atValues, awNotes = aggregateNotes} <- aggregatedAsWritten
            bimap Whole ((aggregateNotes <> ILCD.splitWarnings sdb) <>) <$> ILCD.writeILCDArchiveWithNotes ILCD.defaultWriteOptions{ILCD.woDependencies = deps, ILCD.woUnits = units, ILCD.woAggregates = aggregates, ILCD.woScenario = atValues, ILCD.woUnitResults = unitResults, ILCD.woDeclarations = declarations} sdb
        BrightwayExcel -> dependencies >>= \deps -> first Whole <$> BE.renderWorkbookWithWarnings BE.defaultWriterConfig{BE.wcDatabaseName = name, BE.wcDependencies = deps, BE.wcUnits = units} sdb
        OpenLcaImpactCategory ->
            Left "openLCA JSON-LD export is not supported"
        ColumnarCSV ->
            Left "a columnar CSV holds a method collection, not a database"
        OpenLcaPackage -> do
            supplierToldApart "openLCA" db
            (files, said) <- OLCA.serializeOlcaPackage units saved (ownProductsAsOpenLca openLcaProducts sdb)
            (,ownProductNote openLcaProducts <> said) . Whole <$> zipFiles files
        UnknownFormat ->
            Left "cannot export to an unknown format"
  where
    units = rtUnits tables
    asked :: M.Map (UUID, UUID) ILCD.Aggregate
    asked = maybe M.empty adMade (byAggregates beyond)
    unitResults :: M.Map (UUID, UUID) [ILCD.ImpactResult]
    unitResults = maybe M.empty adUnitScores (byAggregates beyond)
    -- Only the processes of the models are read at the values, so only they are carried.
    modelled :: Database -> SimpleDatabase
    modelled at = linksStated $ simpleDatabaseOf at [pid | Just factors <- map ILCD.agModel (M.elems asked), (act, prod) <- M.keys factors, Just pid <- [findProcessId at act prod]]
    decided :: Maybe RenamingOutcome
    decided = (\targets -> renameElementaryFlows writesPlace targets linked) <$> byRenaming beyond
    -- The places the format writes on an elementary line. EcoSpold 1 writes
    -- one number per flow, which two places of one flow would share.
    writesPlace :: Text -> Bool
    writesPlace = case fmt of
        ILCDProcess -> if isJust declarations then regionalisedLocation else const True
        OpenLcaPackage -> const True
        BrightwayExcel -> const True
        EcoSpold1 -> const False
        EcoSpold2 -> const False
        SimaProCSV -> const False
        OpenLcaImpactCategory -> const False
        ColumnarCSV -> const False
        UnknownFormat -> const False
    named :: SimpleDatabase
    named = maybe linked roWritten decided
    renamedReport :: Maybe [ReportRow]
    renamedReport = roReport <$> decided
    {- The aggregated datasets and the database at the scenario's values, under
    the decisions that named the unit processes' flows: never a second renaming,
    which could decide otherwise on a part of the flows. An aggregated dataset
    whose inventory holds a flow the database writes in units its renaming
    converts differently is left out, and said. Their scores are the source
    flows'. -}
    aggregatedAsWritten :: Either Text AsWritten
    aggregatedAsWritten = case roDecisions <$> decided of
        Nothing -> Right (AsWritten asked (ILCD.AtValues . modelled <$> scenario) [])
        Just renaming -> do
            atValues <- traverse (fmap ILCD.AtValues . renamed renaming . modelled) scenario
            let (refused, written) = M.mapEither (\ag -> (\inventory -> ag{ILCD.agInventory = inventory}) <$> inventoryRenamed renaming (ILCD.agInventory ag)) asked
                mixed = [processLabel key <> " (" <> T.intercalate ", " (map flowLabel (toList fids)) <> ")" | (key, fids) <- M.toList refused]
            pure
                ( AsWritten written atValues $
                    [itemized Refused (T.pack (show (length mixed)) <> " processes are not written as aggregated datasets: their inventory holds a flow the database writes in units its renaming converts differently, whose sum is in no one unit.") mixed | not (null mixed)]
                        <> [changed "The scores the export states are those of the flows as the database names them, before their renaming." | not (all (null . ILCD.agResults) written && all null unitResults)]
                )
    scenario :: Maybe Database
    scenario = byAggregates beyond >>= adScenario
    processLabel :: (UUID, UUID) -> Text
    processLabel key = maybe (T.pack (show key)) activityName (M.lookup key (sdbActivities linked))
    flowLabel :: UUID -> Text
    flowLabel fid = maybe (T.pack (show fid)) bfName (M.lookup fid (sdbBioFlows linked))
    -- A SimaPro file writes each place in SimaPro's words, and the report states the place the file writes.
    (sdb, spellingWarnings) = case fmt of
        SimaProCSV -> SP.inSimaProWords (rtCompartments tables) (wastesAsInputs named)
        EcoSpold1 -> (wastesAsInputs named, [])
        BrightwayExcel -> (wastesAsPurchases named, [])
        EcoSpold2 -> (named, [])
        ILCDProcess -> (named, [])
        OpenLcaPackage -> (named, [])
        OpenLcaImpactCategory -> (named, [])
        ColumnarCSV -> (named, [])
        UnknownFormat -> (named, [])
    report = map writtenPlace <$> renamedReport
    writtenPlace row = case rrDecision row of
        d@Renamed{rnTarget = t} -> row{rrDecision = d{rnTarget = t{bfCompartment = maybe (bfCompartment t) bfCompartment (M.lookup (bfId t) (sdbBioFlows sdb))}}}
        Kept _ -> row
    -- EcoSpold 1 says it dataset by dataset ('ES1.blockWarnings'). SimaPro
    -- lists every emission and resource of the tables; the other formats write
    -- only the flows a process exchanges.
    casWarnings :: [ExportNote]
    casWarnings = case fmt of
        EcoSpold1 -> []
        EcoSpold2 -> wrongCas [f | f@(BioKind _) <- exportedKinds]
        SimaProCSV -> wrongCas emitted
        BrightwayExcel -> wrongCas [f | f@(BioKind _) <- exportedKinds]
        ILCDProcess -> wrongCas exportedKinds
        OpenLcaPackage -> wrongCas exportedKinds
        OpenLcaImpactCategory -> []
        ColumnarCSV -> []
        UnknownFormat -> []
    -- ILCD writes a quality rating in its validation, Brightway under the entry's key; the other formats have no place for one.
    ratingWarnings :: [ExportNote]
    ratingWarnings = case fmt of
        EcoSpold1 -> unplaced
        EcoSpold2 -> unplaced
        SimaProCSV -> unplaced
        OpenLcaPackage -> unplaced
        ILCDProcess -> []
        BrightwayExcel -> []
        OpenLcaImpactCategory -> []
        ColumnarCSV -> []
        UnknownFormat -> []
    unplaced :: [ExportNote]
    unplaced =
        [ itemized Changed (T.pack (show (length rated)) <> " processes carry a quality rating, which this format has no place for, so it is left out:") rated
        | not (null rated)
        ]
      where
        rated :: [Text]
        rated = [activityName act | act <- M.elems (sdbActivities sdb), activityQuality act /= noQualityRating]
    emitted :: [FlowKind]
    emitted = map BioKind (M.elems (sdbBioFlows sdb))
    exportedKinds :: [FlowKind]
    exportedKinds = map fst (ILCD.exportedFlows sdb)
    wrongCas :: [FlowKind] -> [ExportNote]
    wrongCas flows =
        [ itemized Changed (T.pack (show (length found)) <> " flows carry, in place of a CAS number, a text that is not one, which is left out:") found
        | not (null found)
        ]
      where
        found = nubOrd [flowKindName f <> ": " <> raw | f <- flows, CasInvalid raw _ <- [flowKindCAS f]]
    renameWarnings =
        [ ExportNote Unlinked (T.pack (show kept) <> " of " <> T.pack (show (length rows)) <> " emissions and resources keep their source names: " <> T.pack renamingFile <> " says why.") [] 0
        | Just rows <- [report]
        , let kept = length [() | ReportRow{rrDecision = Kept _} <- rows]
        , kept > 0
        ]
    (linked, linkWarnings) = case dependencies of
        Right deps -> bimap linksStated ((<> openLcaProductNotes identity deps) . map changed) (namedAfterLinks units (referenceConventionOf fmt) identity deps (dbCrossDBLinks db) (toSimpleDatabase db))
        Left _ -> (linksStated (toSimpleDatabase db), [changed "The inputs supplied by other databases are written as their source named them: not all their suppliers could be worked out." | not (null (dbCrossDBLinks db))])
    identity = productIdentityOf fmt
    -- The EcoSpold 1 writer writes no parameter: what it writes as values is said.
    valuesOnlyWith own = fmap (,own <> valuesOnly sdb)

{- | The identifier a line bought from a dependency names its product by: the
engine's, or the one openLCA gives it, under which alone an openLCA package
links the line to a supplier openLCA imported.
-}
data ProductIdentity = AsTheEngine | AsOpenLca

productIdentityOf :: DatabaseFormat -> ProductIdentity
productIdentityOf = \case
    OpenLcaPackage -> AsOpenLca
    SimaProCSV -> AsTheEngine
    EcoSpold1 -> AsTheEngine
    EcoSpold2 -> AsTheEngine
    ILCDProcess -> AsTheEngine
    OpenLcaImpactCategory -> AsTheEngine
    BrightwayExcel -> AsTheEngine
    ColumnarCSV -> AsTheEngine
    UnknownFormat -> AsTheEngine

productIdOf :: ProductIdentity -> UUID -> Maybe OpenLcaProduct -> UUID
productIdOf AsTheEngine own _ = own
productIdOf AsOpenLca own known = fromMaybe own (openLcaId =<< known)

{- | A database that came from openLCA, its products renamed as openLCA
identifies them: each process's reference, and each line one of its processes
supplies. Its processes already carry openLCA's identifiers, so the package
then names what the database openLCA holds names, and a line bought from either
links to the other. A line no process supplies keeps its product.
-}
ownProductsAsOpenLca :: M.Map (UUID, UUID) OpenLcaProduct -> SimpleDatabase -> SimpleDatabase
ownProductsAsOpenLca made sdb
    | M.null keyed = sdb
    | otherwise =
        sdb
            { sdbActivities = M.fromList [(rekey key, act{activityLines = packExchanges (map (line key) (exchanges act))}) | (key, act) <- M.toList (sdbActivities sdb)]
            , sdbTechFlows = M.union (sdbTechFlows sdb) (M.fromList [(new, f{tfId = new}) | ((_, prod), new) <- M.toList keyed, Just f <- [M.lookup prod (sdbTechFlows sdb)]])
            , sdbWasteFlows = M.union (sdbWasteFlows sdb) (M.fromList [(new, f{wfId = new}) | ((_, prod), new) <- M.toList keyed, Just f <- [M.lookup prod (sdbWasteFlows sdb)]])
            }
  where
    keyed :: M.Map (UUID, UUID) UUID
    keyed = M.mapMaybe openLcaId made
    rekey :: (UUID, UUID) -> (UUID, UUID)
    rekey key@(act, _) = maybe key (act,) (M.lookup key keyed)
    line :: (UUID, UUID) -> Exchange -> Exchange
    line (act, prod) ex = case ex of
        TechnosphereExchange{techFlowId = flow, techActivityLinkId = link}
            | flow == prod, exchangeIsReference ex -> ex{techFlowId = snd (rekey (act, prod))}
            | Just supplier <- link -> ex{techFlowId = snd (rekey (supplier, flow))}
            | otherwise -> ex
        WasteExchange{waFlowId = flow, waActivityLinkId = link}
            | Just supplier <- link -> ex{waFlowId = snd (rekey (supplier, flow))}
            | otherwise -> ex
        BiosphereExchange{} -> ex

-- | What renaming the database's own products as openLCA does rests on.
ownProductNote :: M.Map (UUID, UUID) OpenLcaProduct -> [ExportNote]
ownProductNote made =
    [ changed
        ( "The database came from openLCA: its products are written as openLCA identifies them, "
            <> T.pack (show assumed)
            <> " of them under the spelling most of its processes prove, their own identifier proving none."
        )
    | not (M.null made)
    , let assumed = length [() | Assumed _ <- M.elems made]
    ]
        <> [ changed
                ( T.pack (show unkeyed)
                    <> " products are made by a file of several, which openLCA identifies by one of them, and keep the engine's identifier: beside the openLCA database, they are added rather than merged."
                )
           | let unkeyed = length [() | Unkeyed <- M.elems made]
           , unkeyed > 0
           ]

{- | What naming the bought products as openLCA does leaves open: a product
whose key rests on its database's spelling, a supplier of a file of several
products, which keeps the engine's identifier, and a treatment openLCA may hold
as a waste, which the line buys as a product.
-}
openLcaProductNotes :: ProductIdentity -> Dependencies -> [ExportNote]
openLcaProductNotes AsTheEngine _ = []
openLcaProductNotes AsOpenLca (Dependencies deps) =
    [ note
    | (kept, note) <-
        [ (assumed, itemized Changed (T.pack (show (length assumed)) <> " suppliers name their product as openLCA would under the spelling of their database, their own identifier proving none:") assumed)
        , (unkeyed, itemized Unlinked (T.pack (show (length unkeyed)) <> " suppliers make one of several products of one file, which openLCA identifies by one of them, and keep the engine's identifier: their lines may not link in openLCA:") unkeyed)
        , (keyed, changed "The inputs bought from a database that came from openLCA name their product as openLCA does. One bought from a treatment is written as a bought product: where the openLCA database holds that treatment's product as a waste, the line links to no provider.")
        ]
    , not (null kept)
    ]
  where
    suppliers = S.toList (S.fromList [(elOpenLcaProduct e, elActivity e <> " {" <> elLocation e <> "}") | e <- M.elems deps])
    assumed = [named | (Just (Assumed _), named) <- suppliers]
    unkeyed = [named | (Just Unkeyed, named) <- suppliers]
    keyed = [named | (Just made, named) <- suppliers, made /= Unkeyed]

{- | Each input a dependency supplies, written under that supplier's product
and identity rather than under the name its source gave it.

A relink can answer « market group for electricity, medium voltage » {GLO} with
« Electricity, medium voltage, at grid » {RER} in another database. Written as
the source said it, the line reads back beside that database asking for a
product it does not ship, and links to nothing. So the line takes the
supplier's product, and points at the supplier, for the formats that write an
identifier; the formats that name a supplier read its activity and location
from the dependencies themselves.

The amount stays as written when the link reads it as the unit table does,
since a reader converts it the same way. A link that read it through a relink
mapping's conversion (1200 kg for 1 p, or 2.17 kg of urea for 1 kg "as N") is
written in the link's unit, its amount converted, and its formula, which spoke
of the amount before the conversion, dropped and said.
The line takes the sign that makes the format, reading it against the
supplier, ask what the link asks. A line reaching a treatment written as giving
out its waste changes sign when the format reads such a line the other way than
the database does: SimaPro's +3 kg sent to it is EcoSpold 2's -3 kg. A line a
relink mapping turned (its @direction@ column) is written turned. A turned
line's formula is dropped and said too.
-}
namedAfterLinks :: UnitConfig -> ReferenceConvention -> ProductIdentity -> Dependencies -> [CrossDBLink] -> SimpleDatabase -> (SimpleDatabase, [Text])
namedAfterLinks units target identity (Dependencies deps) links sdb0 = foldl' answer (sdb0, []) links
  where
    answer :: (SimpleDatabase, [Text]) -> CrossDBLink -> (SimpleDatabase, [Text])
    answer (sdb, said) link = fromMaybe (sdb, said) $ do
        AnsweredExchange{aePosition = position, aeFactor = factor} <- cdlAnswers link
        let key = (cdlConsumerActUUID link, cdlConsumerProdUUID link)
        supplier <- M.lookup (fst key, snd key, position) deps
        activity <- M.lookup key (sdbActivities sdb)
        (before, line@TechnosphereExchange{techFlowId = flow, techAmount = amount, techUnitId = unit, techFormula = formula} : after) <- Just (splitAt position (exchanges activity))
        consumerFlow <- if flow == cdlConsumerFlowId link then M.lookup flow (sdbTechFlows sdb) else Nothing
        -- Read through a mapping's conversion where the link's factor is not what the unit table gives.
        let bridged = maybe True (\perLine -> abs (abs factor - perLine) > 1e-9 * perLine) (lineInLinkUnit units (sdbUnits sdb) line (cdlExchangeUnit link))
            -- The link asks factor × amount; the format reads the written line times its own sign.
            turned = signum factor * readingSign target (elReferenceSign supplier)
            linkUnit = fromMaybe (newUnit (cdlExchangeUnit link)) (find ((== cdlExchangeUnit link) . unitName) (M.elems (sdbUnits sdb)))
            -- The consumer's own unit: the supplier's lives in another database's table.
            supplied =
                consumerFlow
                    { tfId = productIdOf identity (cdlSupplierProdUUID link) (elOpenLcaProduct supplier)
                    , tfName = cdlFlowName link
                    , tfUnitId = if bridged then unitId linkUnit else tfUnitId consumerFlow
                    , tfSynonyms = M.empty
                    }
            unitsLinked = if bridged then M.insertWith (\_ kept -> kept) (unitId linkUnit) linkUnit (sdbUnits sdb) else sdbUnits sdb
            -- Then in the supplier's own unit where the unit table converts to it:
            -- a format linking by unit finds the supplier only there.
            supplierUnit = fromMaybe (newUnit (elUnit supplier)) (find ((== elUnit supplier) . unitName) (M.elems unitsLinked))
            -- Decided on the spelling, not the factor: "kilogram" converts to "kg" at 1, and is still not "kg".
            statedUnit = maybe "" unitName (M.lookup (exchangeUnitId stated) unitsLinked)
            perSupplier = mfilter (const (not (T.null statedUnit || T.null (elUnit supplier)) && statedUnit /= elUnit supplier)) (lineInLinkUnit units unitsLinked stated (elUnit supplier))
            written = case (perSupplier, maybe stated (`scaleExchange` stated) perSupplier) of
                (Just _, scaled@TechnosphereExchange{}) -> scaled{techUnitId = unitId supplierUnit}
                (_, scaled) -> scaled
            stated =
                line
                    { techFlowId = tfId supplied
                    , techActivityLinkId = Just (cdlSupplierActUUID link)
                    , -- The factor's sign is how the database reads the line, not part of the conversion.
                      techAmount = (if bridged then amount * abs factor else amount) * turned
                    , techUnitId = if bridged then unitId linkUnit else unit
                    , techFormula = if bridged || turned < 0 then Nothing else formula
                    }
            formulaDropped =
                [ activityName activity <> ", input " <> tfName consumerFlow <> ": written as a value in " <> cdlExchangeUnit link <> ", its formula spoke of the amount before its mapping's conversion"
                | bridged
                , Just _ <- [formula]
                ]
                    <> [ activityName activity <> ", input " <> tfName consumerFlow <> ": written as a value of the opposite sign, the sign the format reads against its supplier"
                       | not bridged
                       , turned < 0
                       , Just _ <- [formula]
                       ]
        pure
            ( sdb
                { sdbActivities = M.insert key activity{activityLines = packExchanges (before <> (written : after))} (sdbActivities sdb)
                , sdbTechFlows = M.insertWith (\_ kept -> kept) (tfId supplied) (maybe supplied (const supplied{tfUnitId = unitId supplierUnit}) perSupplier) (sdbTechFlows sdb)
                , sdbUnits = maybe unitsLinked (const (M.insertWith (\_ kept -> kept) (unitId supplierUnit) supplierUnit unitsLinked)) perSupplier
                }
            , said <> formulaDropped
            )

    newUnit :: Text -> Unit
    newUnit name = Unit{unitId = generateUnitUUID name, unitName = name, unitSymbol = name, unitComment = ""}

{- | The database with each line that buys from a supplier that was recorded
linked to that supplier, there or gone: a file has no other word for it. A
process of the file that has the same identifier is not the supplier recorded
in another database, so a line it would answer keeps no link: the formats that
name a supplier name the one of the other database, and those that point at it
by its identifier refuse ('supplierToldApart').
-}
linksStated :: SimpleDatabase -> SimpleDatabase
linksStated db = db{sdbActivities = M.map stating (sdbActivities db)}
  where
    stating :: Activity -> Activity
    stating act
        | any (isJust . claimedRecord . exchangeSupplierClaim) (nonPlainExchanges act) = act{activityLines = packExchanges (map linked (exchanges act))}
        | otherwise = act

    linked :: Exchange -> Exchange
    linked ex = case claimedRecord (exchangeSupplierClaim ex) of
        Nothing -> ex
        Just supplier -> case ex of
            TechnosphereExchange{techFlowId = flow} -> ex{techActivityLinkId = answering flow supplier}
            WasteExchange{waFlowId = flow} -> ex{waActivityLinkId = answering flow supplier}
            BiosphereExchange{} -> ex

    answering :: UUID -> RecordedSupplier -> Maybe UUID
    answering flow RecordedSupplier{rsDatabase = home, rsActivity = supplier} = case home of
        Here -> Just supplier
        In _ | isJust (producerKeyOf (sdbActivities db) (supplier, flow)) -> Nothing
        In _ -> Just supplier

{- | Refuses a database whose file would name the wrong supplier, in a format
that names one by its identifier alone: a line buys from another database, and
a process of this one has the identifier of its supplier. Written without a
supplier the line would be no better, since a reader links it to the process of
the file that makes its product.
-}
supplierToldApart :: Text -> Database -> Either Text ()
supplierToldApart format db = maybe (Right ()) Left (listToMaybe refusals)
  where
    held :: SimpleDatabase
    held = toSimpleDatabase db

    refusals :: [Text]
    refusals =
        [ format <> " export cannot name the supplier of " <> quoted (EF.flowName held ex) <> " bought by " <> quoted (activityName act) <> ": it was found in " <> quoted home <> ", and " <> quoted (activityName own) <> " of this database has the same identifier, which is all the format names a supplier by."
        | act <- M.elems (sdbActivities held)
        , ex <- nonPlainExchanges act
        , Just RecordedSupplier{rsDatabase = In (DatabaseName home), rsActivity = supplier} <- [claimedRecord (exchangeSupplierClaim ex)]
        , Just key <- [producerKeyOf (sdbActivities held) (supplier, exchangeFlowId ex)]
        , Just own <- [M.lookup key (sdbActivities held)]
        ]

    quoted :: Text -> Text
    quoted name = "\"" <> name <> "\""

{- | Export targets for a method collection – a space of its own, not
'DatabaseFormat': most database formats carry no method writer, and method
formats need not be database formats at all. A request naming a format
outside this type is rejected at parse time instead of dispatching into a
wall of runtime 'Left's.
-}
data MethodExportFormat
    = MethodSimaProCSV -- SimaPro method CSV ({methods} block)
    | MethodColumnarCSV -- columnar CSV (one column per impact category)
    | MethodOpenLcaJsonLd -- openLCA JSON-LD zip (one ImpactCategory per method)
    | MethodIlcdXml -- ILCD LCIA-method package zip (lciamethods/ + flows/)
    deriving (Show, Eq)

{- | Parse a user-facing method-export format name (case- and
whitespace-insensitive). Shared by the CLI and the HTTP handler so the
accepted spellings and the error message stay in one place.
-}
parseMethodExportFormat :: Text -> Either Text MethodExportFormat
parseMethodExportFormat raw = case T.toLower (T.strip raw) of
    "simapro" -> Right MethodSimaProCSV
    "csv" -> Right MethodColumnarCSV
    "openlca" -> Right MethodOpenLcaJsonLd
    "ilcd" -> Right MethodIlcdXml
    other -> Left ("unknown method collection export format: " <> other <> " (expected simapro|csv|openlca|ilcd)")

{- | Serialize a loaded method collection in the requested format, paired with
the projection warnings. The name is the collection's own (used as the
file-level method name when the impact categories don't share a methodology).
-}
serializeMethodCollection :: MethodExportFormat -> Text -> MethodCollection -> Either Text (BL.ByteString, [ExportNote])
serializeMethodCollection fmt name mc =
    fmap (map changed) <$> case fmt of
        MethodSimaProCSV ->
            first BL.fromStrict
                <$> MW.serializeSimaProMethodCSV SP.defaultWriterConfig name (withoutExclusions mc)
        MethodColumnarCSV ->
            first BL.fromStrict <$> MWC.serializeColumnarMethodCSV mc
        MethodOpenLcaJsonLd ->
            MWO.serializeOlcaMethodEntries (withoutExclusions mc) >>= \(files, said) -> (,said) <$> zipFiles files
        MethodIlcdXml ->
            MWI.serializeIlcdMethodEntries (withoutExclusions mc) >>= \(files, said) -> (,said) <$> zipFiles files

{- | Drop the exclusion rows before writing a format that has no notion of one.
A @"!Occupation, sea*"@ row would otherwise land as a flow characterized at the
number its value cell only ever used to name a category – the export would
characterize exactly what the exception takes out. The columnar CSV is Volca's
own method format and reads the marker back, so it keeps them and round-trips.
-}
withoutExclusions :: MethodCollection -> MethodCollection
withoutExclusions mc = mc{mcMethods = map dropExclusionRows (mcMethods mc)}
  where
    dropExclusionRows m = m{methodFactors = filter (not . isExclusionCF) (methodFactors m)}

-- | Pack @(path, text)@ entries into a deterministic zip.
zipText :: [(FilePath, Text)] -> Either Text BL.ByteString
zipText = zipFiles . map (fmap TE.encodeUtf8)
