{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Serialize a Volca 'Database'/'SimpleDatabase' to an ILCD process-dataset
package – the inverse of "ILCD.Parser".

The output is a canonical, deterministic ILCD directory tree (and, optionally,
a zip of it) with five subdirectories, a sixth when the processes declare an
owner or a reviewer, and a seventh when life cycle models are asked:

@
  processes/      one XML per (activity, product) pair (see 'ilcdProcessUUID')
  flows/          one XML per flow the processes exchange
  flowproperties/ one XML per unit group (1:1 with units)
  unitgroups/     one XML per unit
  sources/        the source dataset of the ILCD format every process declares,
                  and of each compliance system and review report it declares
  contacts/       one XML per owner or reviewer the processes declare
  lifecyclemodels/ one XML per life cycle model asked (see 'lifeCycleModels'), in
                  the eILCD form, valid against its schema in the same folder
@

Determinism is the contract:

* every Map/Set-derived list is sorted by key before emission;
* every 'Double' is formatted through one fixed formatter ('formatDouble');
* the timestamp is the activity's own last revision. We never inject @now@, so
  @write (parse (write d)) == write d@ holds byte-for-byte, but for an export
  declaring an Environmental Footprint profile: a line then leaves out a
  location the profile does not take ('placedLine'), and a reader may choose
  another maker of its product.

Every file is valid against the ILCD 1.1 schemas (@test-data/ilcd-schemas@),
which the tests check, but for two limits the schema sets and the data may
exceed: a name or a parameter's comment over 500 characters and a CAS number
whose registry part has seven digits are written whole, an invalid field being
better than a part of the data lost. A line's comment over 500 characters is cut, and its whole text
kept in the line's extension slot, which the reader takes back; so is a
product's share with more digits than the schema's percentage holds, written
rounded.

What round-trips: process UUID, name, location, classifications, the type of
dataset where it is one the format lists, the description (its paragraphs
joined by a blank line in one general comment), the reference year, the year
the data is valid until, the version, the texts of the time period and of the
technology (what a process or an activity includes is written after the
technology, in the one field ILCD has for both, and comes back as part of it),
the texts of the other sections (written after the description, and coming back
as part of it),
every exchange (flow ref, direction, amount, location, per-exchange comment;
the amount in the flow's unit, so 1 kWh of a flow in MJ comes back 3.6 MJ), a
line's formula through the parameter it refers to, the process's parameters
(formula, value, the spreads ILCD's fields state, comment; the database's own
copied into each process that reads them, under names ILCD holds), the
exchanged flows (names, CAS, biosphere compartment, flow type, the flow→unit
reference), the unit catalog, and a whole quality rating (a partial one is
written by neither side). These are exactly the fields "ILCD.Parser" reads back;
fields the parser drops (synonyms, pedigree) are not representable in this
ILCD profile and are not emitted. An aggregated
dataset's impact scores (@LCIAResults@), and a unit process's when asked, are
the other exception: written, and not read back, since the engine computes scores rather than reading them. Neither is the
type another format gives its datasets (SimaPro's \"Unit process\", an EcoSpold
activity type): ILCD's @typeOfDataSet@ takes only its own five values. Every
process declares the format it is written in, ILCD 1.1, and the package
carries that format's source dataset, which the parser leaves out of the
sources a database cites. The owner, compliance systems and review an export
declares ('ILCD.Declarations') come from the request and are written on every
process alike, with the datasets they cite.

A block of several products kept whole (a database read under
@allocation = "none"@) states each product's share as allocated to itself,
the form the parser reads: weighed as every writer of such a block weighs it
('blockWeights'), rounded to the schema's percentage, and kept whole in the
extension slot when that changes it. Read under @declared@ it is divided as
the database read it would have been; under @none@ it is the block again. A
process whose share is already applied to its lines states none. So
@write (parse (write d)) == write d@ holds under the reading @d@ was read with.
An avoided product, which ILCD has no place for, is written as an input of the
opposite amount and comes back as one. A waste sent to a treatment of the
package whose reference is an output (a product of -1 kg, as ecoinvent writes
it) is written as an input of that treatment, and comes back as one too.

The flow→unit indirection mirrors the parser's resolution chain
@flow → flowProperty → unitGroup@: we emit one flowProperty and one unitGroup
per Volca unit, all sharing the unit's UUID, so the parser reconstructs the
same unit key.
-}
module ILCD.Writer (
    -- * Options
    WriteOptions (..),
    Aggregate (..),
    ImpactResult (..),
    aggregatedKey,
    defaultWriteOptions,

    -- * Writing
    writeILCDDatabase,
    writeILCDArchive,
    writeILCDArchiveWithNotes,
    ilcdFiles,
    exportable,
    packaged,
    modelUUID,
    AtValues (..),
    checkILCDExportable,
    checkILCDSuppliers,
    inFlowUnits,
    exportedFlows,

    -- * Pure helpers (exported for testing)
    ilcdProcessUUID,
    sharedActivityUUIDs,
    splitWarnings,
    ProcessWritten (..),
    processXML,
    flowXML,
    flowPropertyXML,
    unitGroupXML,
) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight, lefts, partitionEithers, rights)
import Data.Indexing (groupInOrder, repeated)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (find, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUID5
import System.Directory (createDirectoryIfMissing)
import System.FilePath (joinPath, splitDirectories, takeDirectory, (</>))

import Amount (readAmount)
import Control.Applicative ((<|>))
import Database.Allocation (BlockShares (..), KeyBasis (..), blockShares, isAvoidedProduct, producerKeyOf, productsMade, sharesOverridden, weighedShares)
import Database.ExportDocumentation (commentParagraphs, commented, commentedNote)
import Database.ExportFormulas (Exported (..), ProcessExport (..), Scaled (..), Written (..), exportFormulas, formulaWarnings, processExport)
import qualified Database.ExportFormulas as EF
import Database.ExportNote (ExportNote (..), NoteLevel (..), itemized)
import Database.ExportSupplier (Dependencies (..), Elsewhere (..), Maker (..), Reader (..), Suppliers (..), boughtShared, clashing, makerOf, noDependencies)
import Database.ExportWaste (takenInAsOutputs, wastesAsInputs)
import EcoSpold.Common (escapeXml, escapeXmlAttr, formatDouble)
import qualified Expr
import ILCD.Common (CommentParts (..), commentParts, extensionNamespace, schemaPercent)
import ILCD.DataQualityRating (RatingWord (..), WrittenRating (..), ratingNamespace, ratingWord, writtenRatings)
import ILCD.Declarations (Aspect, ComplianceSystem, Contact, Declarations (..), EFVersion (..), PrimaryProfile (..), Profile (..), Quality, Rating (..), Report (..), Review (..), SupportingProfile (..), aspectName, complianceSystems, contactEmail, contactName, independenceName, levelName, linkText, ratedByDataset, ratingOf, regionalisedLocation, reviewOf, scoreValue, systemSourceId, systemSourceName)
import ILCD.Parameters (Spread (..), ilcdShaped, ownParameters, spreadOf)
import SubstanceRegistry (CASNumber, Cas, casText, validCas)
import Types hiding (Spread)
import qualified Types (Spread)
import UnitConversion (UnitConfig, convertUnit, defaultUnitConfig)
import Zip (zipFiles)

--------------------------------------------------------------------------------
-- Options
--------------------------------------------------------------------------------

-- | What an export knows beyond the database itself.
data WriteOptions = WriteOptions
    { woDependencies :: Dependencies
    -- ^ Who supplies the inputs bought from the databases this one depends on: each is written under its product and its place.
    , woUnits :: UnitConfig
    -- ^ What each unit is worth, to write a line in its flow's unit.
    , woAggregates :: M.Map (UUID, UUID) Aggregate
    -- ^ The processes written a second time as aggregated datasets, each with what its whole chain computes.
    , woScenario :: Maybe AtValues
    -- ^ The models' processes at the values the models set them to; the database's own when none is given.
    , woUnitResults :: M.Map (UUID, UUID) [ImpactResult]
    -- ^ The scores each unit process states, by its key: those of the emissions and resources it writes itself
    , woDeclarations :: Maybe Declarations
    -- ^ The owner, compliance systems and review every process declares, as the request gives them
    }

-- | An export of the database alone, with the units the engine ships.
defaultWriteOptions :: WriteOptions
defaultWriteOptions = WriteOptions{woDependencies = noDependencies, woUnits = defaultUnitConfig, woAggregates = M.empty, woScenario = Nothing, woUnitResults = M.empty, woDeclarations = Nothing}

{- | What a process's whole chain computes for one unit of its product, as
its aggregated dataset states it: the emissions and resources, by flow and
by the place a line is read at ('BioRows.bioRowAt'), and the impact scores.
-}
data Aggregate = Aggregate
    { agInventory :: !(M.Map BioRow Double)
    , agResults :: ![ImpactResult]
    , agModel :: !(Maybe (M.Map (UUID, UUID) Double))
    {- ^ When a life cycle model is asked, how many times each process of the
    chain, as its dataset writes it, takes part in one unit of the product:
    the process's scaling over its own reference amount.
    -}
    }
    deriving (Eq, Show)

-- | One impact score of an aggregated dataset or a unit process, under the method that gives it.
data ImpactResult = ImpactResult
    { irMethod :: !UUID
    , irName :: !Text
    , irAmount :: !Double
    }
    deriving (Eq, Show)

{- | The key of a process's aggregated dataset: its own dataset and its own
product flow, so that a reader links no input to it in place of the process.
-}
aggregatedKey :: (UUID, UUID) -> (UUID, UUID)
aggregatedKey (actUUID, prodUUID) = (lciResult actUUID, lciResult prodUUID)
  where
    lciResult :: UUID -> UUID
    lciResult u = minted ("lci-result:" <> uuidText u)

{- | The database with each process asked an aggregated dataset beside it:
named and placed as the process, of type @LCI result@, making one unit of a
product flow of its own, and exchanging the emissions and resources its whole
chain does. A process that is not in the database, has no product output for
its reference, whose chain reaches an emission or resource the database does
not describe, or whose aggregated dataset the database already holds (a
package exported with it, read back), is refused, and named with the reason
beside the database.
-}
withAggregates :: M.Map (UUID, UUID) Aggregate -> SimpleDatabase -> Ready
withAggregates aggregates db =
    Ready
        { rdDependencies = noDependencies
        , rdDatabase =
            db
                { sdbActivities = M.union (sdbActivities db) (M.fromList [(key, act) | (key, act, _) <- made])
                , sdbTechFlows = M.union (sdbTechFlows db) (M.fromList [(tfId flow, flow) | (_, _, flow) <- made])
                }
        , rdAggregates = M.withoutKeys aggregates (M.keysSet refusals)
        , rdNotes = [itemized Refused (T.pack (show (M.size refusals)) <> " processes are not written as aggregated datasets:") (M.elems refusals) | not (M.null refusals)]
        }
  where
    (unwritten, made) = partitionEithers [either (\why -> Left (key, why)) Right (one (key, aggregate)) | (key, aggregate) <- M.toList aggregates]

    refusals :: M.Map (UUID, UUID) Text
    refusals = M.fromList unwritten

    one :: ((UUID, UUID), Aggregate) -> Either Text ((UUID, UUID), Activity, TechnosphereFlow)
    one (key, aggregate) = do
        act <- maybe (Left ("No process " <> processRefText (uncurry ProcessRef key) <> " to aggregate in the database.")) Right (M.lookup key (sdbActivities db))
        let refused why = Left (activityName act <> ": " <> why)
        (productId, remade) <- case [ (productId', \to unit -> TechnosphereExchange{techFlowId = to, techAmount = 1, techUnitId = unit, techRole = ReferenceProduct, techActivityLinkId = link, techSupplierClaim = claim, techLocation = location, techComment = Nothing, techPedigree = Nothing, techShare = Nothing, techClassification = classes, techProperties = properties, techFormula = Nothing, techSpread = Nothing})
                                    | TechnosphereExchange{techRole = ReferenceProduct, techFlowId = productId', techActivityLinkId = link, techSupplierClaim = claim, techLocation = location, techClassification = classes, techProperties = properties} <- exchanges act
                                    ] of
            ref : _ -> Right ref
            [] -> refused "its reference is not a product it makes"
        product' <- maybe (refused "its product flow is not described") Right (M.lookup productId (sdbTechFlows db))
        elementary <- traverse (line refused) [(row, amount) | (row, amount) <- M.toAscList (agInventory aggregate), amount /= 0]
        let newKey@(_, newFlow) = aggregatedKey key
            flow = product'{tfId = newFlow}
            reference = remade newFlow (tfUnitId product')
        when (M.member newKey (sdbActivities db) || M.member newFlow (sdbTechFlows db)) (refused "the database already holds its aggregated dataset, read back from an earlier export")
        pure
            ( newKey
            , act
                { activityLines = packExchanges (reference : elementary)
                , activityParameters = M.empty
                , activityNativeType = Just (ILCDProcessType "LCI result")
                , activityFormulaCheck = Nothing
                }
            , flow
            )

    line :: (Text -> Either Text Exchange) -> (BioRow, Double) -> Either Text Exchange
    line refused (BioRow flow place, amount) = case M.lookup flow (sdbBioFlows db) of
        Nothing -> refused ("its chain exchanges an emission or resource the database does not describe (" <> uuidText flow <> ")")
        Just bf ->
            Right
                BiosphereExchange
                    { bioFlowId = flow
                    , bioAmount = amount
                    , bioUnitId = bfUnitId bf
                    , bioDirection = if fmap compartmentName (bfCompartment bf) == Just NaturalResource then Resource else Emission
                    , bioLocation = maybe LocationNone readExchangeLocation place
                    , bioComment = Nothing
                    , bioPedigree = Nothing
                    , bioFormula = Nothing
                    , bioSpread = Nothing
                    }

--------------------------------------------------------------------------------
-- Process dataset identity
--------------------------------------------------------------------------------

-- | Namespace for the UUIDs this writer has to mint itself.
ilcdExportNamespace :: UUID
ilcdExportNamespace =
    UUID5.generateNamed UUID5.namespaceURL (BS.unpack (TE.encodeUtf8 "ilcd-export"))

-- | The activity UUIDs carried by more than one @(activity, product)@ entry.
sharedActivityUUIDs :: SimpleDatabase -> S.Set UUID
sharedActivityUUIDs db = S.fromList (repeated [actUUID | (actUUID, _) <- M.keys (sdbActivities db)])

{- | The @common:UUID@ – and the filename – of one exported process dataset.

ILCD keys a process by a single dataset UUID, one process per file. An activity
UUID shared by several @(activity, product)@ entries therefore cannot name them
all: a multi-output activity, or a name collision in the source format, would
write every product to the same file. Such an entry gets a UUID derived from its
pair instead; an unshared activity UUID passes through unchanged.

That condition is what makes the mapping a fixed point of @parse . write@: the
parser reads @common:UUID@ back as the activity UUID, and every re-imported
process is single-output, so a second export reproduces the first byte for byte.
Deriving unconditionally would not – @UUID5(UUID5(a,p),p) /= UUID5(a,p)@.
-}
ilcdProcessUUID :: S.Set UUID -> (UUID, UUID) -> UUID
ilcdProcessUUID sharedActUUIDs (actUUID, prodUUID)
    | actUUID `S.member` sharedActUUIDs =
        UUID5.generateNamed ilcdExportNamespace $
            BS.unpack (TE.encodeUtf8 ("process:" <> processRefText (ProcessRef actUUID prodUUID)))
    | otherwise = actUUID

{- | The activities whose products 'ilcdProcessUUID' spreads over several
process datasets, in one note. Every product is kept, but ILCD has no way to
say the datasets came from one activity, so a re-import yields independent
single-output activities – the grouping is the one thing the export loses,
and the caller deserves to hear about it rather than discover it on re-import.
One note for them all, so a database of thousands of such activities leaves
room in the answer for the export's other notes. Empty when every activity
UUID is unique.
-}
splitWarnings :: SimpleDatabase -> [ExportNote]
splitWarnings db =
    [ itemized Changed (T.pack (show (length split)) <> " activities of several products export as separate processes, which a re-import does not group back:") split
    | not (null split)
    ]
  where
    split :: [Text]
    split =
        [ "\"" <> activityName act <> "\" (UUID " <> uuidText actUUID <> "): " <> T.pack (show (length acts)) <> " products"
        | (actUUID, acts@(act : _ : _)) <- M.toAscList byActivity
        ]

    byActivity = M.fromListWith (++) [(actUUID, [act]) | ((actUUID, _), act) <- M.toAscList (sdbActivities db)]

--------------------------------------------------------------------------------
-- Top-level: directory / archive
--------------------------------------------------------------------------------

{- | Produce the full set of @(relativePath, contents)@ pairs for the ILCD
package. Pure and deterministic. The result is sorted by path.

Paths use a forward slash on every OS: the ILCD package layout and the zip
archive both mandate @/@ regardless of host (a backslash from
'System.FilePath.</>' on Windows would yield a non-portable archive and break
the @processes/@ prefix the parser keys on). 'writeILCDDatabase' maps them to
the native separator before touching disk.
-}
ilcdFiles :: WriteOptions -> SimpleDatabase -> [(FilePath, BS.ByteString)]
ilcdFiles opts db = filesWith opts (ilcdFormulas db) db

-- | 'ilcdFiles', with the formulas 'ilcdFormulas' gives the database.
filesWith :: WriteOptions -> Exported -> SimpleDatabase -> [(FilePath, BS.ByteString)]
filesWith opts formulas db = sortOn fst (processes ++ flows ++ flowProps ++ unitGroups ++ formats ++ declared)
  where
    shared = sharedActivityUUIDs db
    placed = placedLine opts db

    -- The impact scores each aggregated dataset and each unit process states, by its key; the two never share one.
    results :: M.Map (UUID, UUID) [ImpactResult]
    results = M.fromList [(aggregatedKey key, agResults a) | (key, a) <- M.toList (woAggregates opts)] `M.union` woUnitResults opts

    processes =
        [ ("processes/" <> uuidStr dsUUID <> ".xml", render (processXML ProcessWritten{pwExport = processExport formulas pair, pwImpacts = M.findWithDefault [] pair results, pwDataset = dsUUID, pwDeclarations = woDeclarations opts, pwBlock = blockShares (woUnits opts) (sdbUnits db) act} act{activityLines = packExchanges (zipWith (placed pair) [0 ..] (exchanges act))}))
        | (pair, act) <- M.toAscList (sdbActivities db)
        , let dsUUID = ilcdProcessUUID shared pair
        ]

    flows =
        [ ("flows/" <> uuidStr (flowKindId fk) <> ".xml", render (flowXML fk unitRef))
        | (fk, unitRef) <- oneFilePerFlow (exportedFlows db)
        ]

    flowProps =
        [ ("flowproperties/" <> uuidStr uid <> ".xml", render (flowPropertyXML u))
        | (uid, u) <- M.toAscList (sdbUnits db)
        ]

    unitGroups =
        [ ("unitgroups/" <> uuidStr uid <> ".xml", render (unitGroupXML u))
        | (uid, u) <- M.toAscList (sdbUnits db)
        ]

    -- Every process declares the format, so the format's source goes with them.
    formats = [sourceFile formatSource | not (null processes)]

    -- The datasets the declarations cite, each once: an owner may review too.
    declared :: [(FilePath, BS.ByteString)]
    declared = nubOrd [file | not (null processes), Just d <- [woDeclarations opts], file <- map sourceFile (citedSources d) ++ map contactFile (citedContacts d)]

    -- The owner, when a process names it, then the reviewers.
    citedContacts :: Declarations -> [Contact]
    citedContacts d = [dcOwner d | owned] ++ foldMap (NE.toList . rvReviewers) (reviewOf (dcProfile d))

    -- A process names its owner beside its version only: without one anywhere, the owner's dataset would be cited by none.
    owned :: Bool
    owned = any (isJust . edVersion . activityEdition) (sdbActivities db)

    sourceFile :: SourceDataset -> (FilePath, BS.ByteString)
    sourceFile src = ("sources/" <> T.unpack (sdId src) <> ".xml", render (sourceXML src))

    contactFile :: Contact -> (FilePath, BS.ByteString)
    contactFile c = ("contacts/" <> uuidStr (contactUUID c) <> ".xml", render (contactXML c))

    -- Render the list of lines to canonical UTF-8 bytes.
    render = TE.encodeUtf8 . renderLines

{- | Guard an ILCD export against data the parser cannot read back losslessly.

A multi-output activity is /not/ one of those: ILCD keys a process by a single
dataset UUID, but 'ilcdProcessUUID' hands each @(activity, product)@ entry a
distinct one, so each product becomes its own process dataset.

* /Media this classification cannot name./ 'compartmentBlock' emits
  @"Emissions to <medium>"@ for any non-resource medium but noise and waste,
  but 'Method.FlowResolver.parseCompartment' only inverts the
  air\/water\/soil\/natural-resource phrasings, noise's own
  @"Immaterial emission"@ and waste's @"Final waste flows"@.
  A flow of any other medium ('InventoryIndicator', 'Economic', 'Social')
  re-imports under a different compartment, silently shifting LCIA scores.

* /A final waste whose file is a waste flow./ A final waste is an elementary
  flow under @"Final waste flows"@, as openLCA writes one, except when its
  identifier is also a waste: the one file is then a waste flow, which the
  parser reads back as a final waste only when an LCI result gives it out.

* /Empty classification levels./ 'classificationBlock' joins levels with @"/"@
  and the parser splits on it, dropping empty parts. A value with an empty level
  – @""@ (key vanishes), or @"a//b"@ \/ @"a/"@ (collapses to @"a/b"@ \/ @"a"@) –
  therefore does not round-trip.

* /Amounts that do not re-parse./ The written decimal must re-parse to the same
  'Double' through 'Amount.readAmount' (the importer's correctly-rounded
  reader). Every finite amount does, so this rejects only the non-finite
  (@NaN@\/@Infinity@) that would otherwise shift LCIA scores on re-import.

Rather than silently corrupting any of these, report the first offending flow,
activity or exchange so the caller can fail loudly. Databases whose biosphere
media are all canonical, whose classification levels are all non-empty and whose
amounts all re-parse pass unchanged.
-}
checkILCDExportable :: SimpleDatabase -> Either Text ()
checkILCDExportable db =
    case lefts [checkMedia, checkFinalWaste, checkClassifications, checkAmounts] of
        [] -> Right ()
        violations -> Left (T.intercalate "\n\n" violations)
  where
    -- The media 'Method.FlowResolver.parseCompartment' inverts back.
    canonicalMedia = [Air, Water, Soil, NaturalResource, Immaterial, Waste]
    checkMedia =
        case [f | (BioKind f, _) <- exportedFlows db, notInvertible f] of
            [] -> Right ()
            (f : _) ->
                Left $
                    "ILCD export cannot represent biosphere flow \""
                        <> bfName f
                        <> "\" (UUID "
                        <> uuidText (bfId f)
                        <> "): compartment medium \""
                        <> bfCompartmentName f
                        <> "\" is not one the ILCD parser can read back; "
                        <> "only air, water, soil, natural resource, immaterial emission and waste round-trip."
    notInvertible f = case bfCompartment f of
        Nothing -> False
        Just c -> compartmentName c `notElem` canonicalMedia

    -- A final waste whose identifier is also a waste has one file, a waste
    -- flow, which the parser reads back as a final waste only when an LCI
    -- result gives it out. Anywhere else it would come back a waste sent to
    -- treatment, or without its subcompartment.
    checkFinalWaste :: Either Text ()
    checkFinalWaste =
        case [ (activityName act, bfName f, why)
             | (_, act) <- M.toList (sdbActivities db)
             , BiosphereExchange{bioFlowId = fid, bioDirection = direction} <- exchanges act
             , M.member fid (sdbWasteFlows db)
             , Just f <- [M.lookup fid (sdbBioFlows db)]
             , Just (Compartment Waste sub) <- [bfCompartment f]
             , why <- take 1 (finalWasteRefusals act direction sub)
             ] of
            [] -> Right ()
            ((consumer, flow, why) : _) ->
                Left ("ILCD export cannot write the final waste \"" <> flow <> "\" of \"" <> consumer <> "\": " <> why)

    finalWasteRefusals :: Activity -> BioDirection -> Maybe Text -> [Text]
    finalWasteRefusals act direction sub =
        ["ILCD carries it only as a waste an LCI result gives out, and this activity is not one." | nativeTypeLabel (activityNativeType act) /= Just "LCI result"]
            ++ ["it is taken in, and ILCD reads a waste taken in as one sent to treatment." | direction == Resource]
            ++ ["its subcompartment \"" <> s <> "\" has no place on an ILCD waste flow." | Just s <- [sub]]

    nameOf actUUID =
        case [activityName act | ((a, _), act) <- M.toList (sdbActivities db), a == actUUID] of
            (nm : _) -> nm
            [] -> "?"

    -- A classification value round-trips only when none of its "/"-joined levels
    -- is empty; the parser splits on "/" and drops empty parts.
    checkClassifications =
        case [ (actUUID, name, value)
             | ((actUUID, _), act) <- M.toList (sdbActivities db)
             , (name, value) <- M.toList (activityClassification act)
             , any T.null (T.splitOn "/" value)
             ] of
            [] -> Right ()
            ((actUUID, name, value) : _) ->
                Left $
                    "ILCD export cannot represent classification \""
                        <> name
                        <> "\" = \""
                        <> value
                        <> "\" on activity \""
                        <> nameOf actUUID
                        <> "\" (UUID "
                        <> uuidText actUUID
                        <> "): an empty classification level does not round-trip "
                        <> "because the ILCD parser drops empty levels."

    -- An amount round-trips when its fixed-point rendering re-parses to the same
    -- value through 'Amount.readAmount' (the importer's correctly-rounded
    -- reader). Every finite amount does, so this rejects only the non-finite.
    checkAmounts =
        case [ (actUUID, exchangeAmount ex)
             | ((actUUID, _), act) <- M.toList (sdbActivities db)
             , ex <- exchanges act
             , not (amountRoundTrips (exchangeAmount ex))
             ] of
            [] -> Right ()
            ((actUUID, amt) : _) ->
                Left $
                    "ILCD export cannot represent amount "
                        <> T.pack (show amt)
                        <> " on activity \""
                        <> nameOf actUUID
                        <> "\" (UUID "
                        <> uuidText actUUID
                        <> "): it does not re-parse to the same value through the "
                        <> "ILCD parser (a non-finite amount)."
    amountRoundTrips amt = readAmount (formatDouble amt) == Just amt

{- | Write the ILCD package as a directory tree rooted at @dir@, or return the
export guard's 'Left' without touching disk.
-}
writeILCDDatabase :: WriteOptions -> FilePath -> SimpleDatabase -> IO (Either Text ())
writeILCDDatabase opts dir source =
    case packaged opts source of
        Left err -> pure (Left err)
        Right (files, _) -> do
            createDirectoryIfMissing True (dir </> "processes")
            createDirectoryIfMissing True (dir </> "flows")
            createDirectoryIfMissing True (dir </> "flowproperties")
            createDirectoryIfMissing True (dir </> "unitgroups")
            mapM_ (\(rel, bytes) -> let path = dir </> nativePath rel in createDirectoryIfMissing True (takeDirectory path) >> BS.writeFile path bytes) files
            pure (Right ())
  where
    -- ilcdFiles yields forward-slash package paths; rejoin with the native
    -- separator so the on-disk write is correct on Windows too.
    nativePath = joinPath . splitDirectories

{- | Build a deterministic zip archive of the ILCD package and return its
serialized bytes. Runs 'checkILCDExportable' first and returns its 'Left' on a
database the format cannot represent faithfully, so an unguarded caller cannot
silently emit a corrupt archive.
-}
writeILCDArchive :: WriteOptions -> SimpleDatabase -> Either Text BL.ByteString
writeILCDArchive opts = fmap fst . writeILCDArchiveWithNotes opts

-- | The archive, and what the export says of the parameters and formulas it renamed, left out or wrote as values.
writeILCDArchiveWithNotes :: WriteOptions -> SimpleDatabase -> Either Text (BL.ByteString, [ExportNote])
writeILCDArchiveWithNotes opts source = do
    (files, notes) <- packaged opts source
    bytes <- zipFiles files
    pure (bytes, notes)

{- | A line as the package writes it: located ('locatedLine'), then, when the
export declares an Environmental Footprint profile, without a location the
profile does not take as the region of a flow ('regionalisedLocation'). The
process file, the connections of a life cycle model and the guard telling a
model's lines apart all read this one line.
-}
placedLine :: WriteOptions -> SimpleDatabase -> (UUID, UUID) -> Int -> Exchange -> Exchange
placedLine opts db = \pair i -> regionalised . located pair i
  where
    -- Bound once: its makers' index is built for the database, not for each line.
    located :: (UUID, UUID) -> Int -> Exchange -> Exchange
    located = locatedLine opts db

    regionalised :: Exchange -> Exchange
    regionalised ex
        | isJust (woDeclarations opts), not (regionalisedLocation (exchangeLocation ex)) = withLocation LocationNone ex
        | otherwise = ex

{- | A line with the location the reader tells makers apart by. An input of a
product several processes make, in the package or in a dependency, states
where its maker is, and a waste where the one of the package treating it is;
'checkILCDSuppliers' has made sure no two of them are at one place. A waste
sent to a dependency states none: its treatment is found by the waste alone.
-}
locatedLine :: WriteOptions -> SimpleDatabase -> (UUID, UUID) -> Int -> Exchange -> Exchange
locatedLine opts db = placed
  where
    maker = makerOf (Suppliers FollowsFlows (woDependencies opts) db)

    placed :: (UUID, UUID) -> Int -> Exchange -> Exchange
    placed pair i ex = case maker pair (i, ex) of
        OneOfMakers m -> atLocation (activityLocation m) ex
        SoleMaker _ -> ex
        InDependency e -> if isWasteExchange ex then ex else atLocation (elLocation e) ex
        Dangling _ -> ex
        NoLink -> ex

    atLocation :: Text -> Exchange -> Exchange
    atLocation loc = \case
        ex@TechnosphereExchange{} -> ex{techLocation = readExchangeLocation loc}
        ex@BiosphereExchange{} -> ex
        ex@WasteExchange{} -> ex{waLocation = readExchangeLocation loc}

-- | The line stating the location given.
withLocation :: ExchangeLocation -> Exchange -> Exchange
withLocation loc = \case
    ex@TechnosphereExchange{} -> ex{techLocation = loc}
    ex@BiosphereExchange{} -> ex{bioLocation = loc}
    ex@WasteExchange{} -> ex{waLocation = loc}

-- | The package's files once every guard has passed, and the export's notes, the formulas computed once for both.
packaged :: WriteOptions -> SimpleDatabase -> Either Text ([(FilePath, BS.ByteString)], [ExportNote])
packaged asked source = do
    Ready{rdDatabase = db, rdDependencies = suppliers, rdAggregates = written, rdNotes = notes} <- ready asked source
    scenario <- traverse (\(AtValues at) -> AtValues . shDatabase <$> shapedFor asked at) (woScenario asked)
    -- A refused aggregated dataset has no model, and no scores to state.
    let opts = asked{woAggregates = written, woDependencies = suppliers}
        formulas = ilcdFormulas db
        (models, modelNotes) = lifeCycleModels opts formulas db (fromMaybe (AtValues db) scenario)
    pure (sortOn fst (filesWith opts formulas db ++ models), notes <> unplacedNote opts db <> parameterNotes formulas db <> modelNotes)

{- | The life cycle model of each aggregated dataset that asks for one, as
files, and a note naming the models refused. A model holds every process of
the chain, the aggregated process first, each as many times as its scaling
says and set to the values of the scenario, and a connection for each of
their lines another process of the chain supplies. The aggregated process
takes part once, its reference flow free as the format asks; when the chain
uses its product too, a second instance of it, after the others, makes what
the chain uses. A model is refused when a reader would not rebuild the
aggregated dataset from it: both ends of a link are written on one side, a
process exchanges a linked flow twice on one side from one place, or the
values move an amount the written process cannot follow, its formula being
written as a value.
-}
lifeCycleModels :: WriteOptions -> Exported -> SimpleDatabase -> AtValues -> ([(FilePath, BS.ByteString)], [ExportNote])
lifeCycleModels opts formulas db (AtValues scenario) =
    ( [("lifecyclemodels/" <> uuidStr (modelUUID key) <> ".xml", TE.encodeUtf8 (renderLines xml)) | (key, Right xml) <- outcomes]
    , [itemized Refused (T.show (length refused) <> " life cycle models are not written:") refused | not (null refused)]
    )
  where
    shared :: S.Set UUID
    shared = sharedActivityUUIDs db

    placed :: (UUID, UUID) -> Int -> Exchange -> Exchange
    placed = placedLine opts db . writtenKey

    {- The process a member of a chain is written as: itself, or the block
    kept whole whose product it makes, when the chain was computed with the
    block divided. Its instance keeps the member's own factor, so a block
    makes each product the chain buys of it by an instance of its own. -}
    writtenKey :: (UUID, UUID) -> (UUID, UUID)
    writtenKey key = fromMaybe key (producerKeyOf (sdbActivities db) key)

    outcomes :: [((UUID, UUID), Either Text [Text])]
    outcomes = [(key, modelFor key factors) | (key, Aggregate{agModel = Just factors}) <- M.toAscList (woAggregates opts)]

    refused :: [Text]
    refused = [nameOf key <> ": " <> why | (key, Left why) <- outcomes]

    nameOf :: (UUID, UUID) -> Text
    nameOf key = maybe (processRefText (uncurry ProcessRef key)) activityName (M.lookup (writtenKey key) (sdbActivities db))

    activityOf :: (UUID, UUID) -> Either Text Activity
    activityOf key = maybe (Left ("its chain reaches " <> processRefText (uncurry ProcessRef key) <> ", which the package does not hold")) Right (M.lookup (writtenKey key) (sdbActivities db))

    modelFor :: (UUID, UUID) -> M.Map (UUID, UUID) Double -> Either Text [Text]
    modelFor root factors = do
        acts <- traverse (\key -> (,) key <$> activityOf key) members
        let twin = twinOf acts
        links <- concat <$> traverse (linksOf root twin index) acts
        mapM_ (aloneOnItsSide (byIdOf twin acts)) links
        allConnected links
        mapM_ (sharesFollow . fst) acts
        instances <- traverse (\(key, act) -> Instance (M.findWithDefault 0 key index) (M.findWithDefault 0 key factors) (writtenKey key) <$> settingsOf key act) acts
        pure (modelXML root (groupInOrder [(cnUpstream c, c) | c <- links]) (withTwin twin acts instances))
      where
        members :: [(UUID, UUID)]
        members = root : filter (/= root) (M.keys factors)

        index :: M.Map (UUID, UUID) Int
        index = M.fromList (zip members [0 ..])

        -- The second instance of the aggregated process, when the chain uses its product, after the others.
        twinOf :: [((UUID, UUID), Activity)] -> Maybe Int
        twinOf acts
            | or [(l, exchangeFlowId ex) == root | (_, act) <- acts, ex <- nonPlainExchanges act, not (exchangeIsReference ex), Just l <- [exchangeActivityLinkId ex]] = Just (length members)
            | otherwise = Nothing

        byIdOf :: Maybe Int -> [((UUID, UUID), Activity)] -> IM.IntMap ((UUID, UUID), Activity)
        byIdOf twin acts = IM.fromList ([(i, keyed) | (keyed, i) <- zip acts [0 ..]] <> [(t, first) | Just t <- [twin], first : _ <- [acts]])

        -- A process the chain reaches by no line the model can connect would take part in it unseen.
        allConnected :: [Connection] -> Either Text ()
        allConnected links =
            let connected = IS.fromList (concat [[cnUpstream c, cnDownstream c] | c <- links])
             in case [nameOf key | (key, i) <- M.toList index, i /= 0, not (IS.member i connected)] of
                    unconnected : _ -> Left (unconnected <> " takes part in the chain by no line a model can connect")
                    [] -> Right ()

        {- With a second instance, the aggregated process makes the one unit of
        product its aggregated dataset states, which is one over its reference
        amount as written, and the second makes the rest of what the chain
        asks of it. -}
        withTwin :: Maybe Int -> [((UUID, UUID), Activity)] -> [Instance] -> [Instance]
        withTwin twin acts instances = case (instances, twin, acts) of
            (first : others, Just t, (_, act) : _) ->
                let oneUnit = case [abs (exchangeAmount r) | r <- nonPlainExchanges act, exchangeIsReference r] of
                        amount : _ | amount /= 0 -> 1 / amount
                        _ -> 1
                 in first{inFactor = oneUnit} : others <> [first{inId = t, inFactor = inFactor first - oneUnit}]
            _ -> instances

    {- Each line of a process another process of the chain supplies, connected
    from the end written as an output. The aggregated process's product comes
    from its second instance, which takes the same lines as it does. -}
    linksOf :: (UUID, UUID) -> Maybe Int -> M.Map (UUID, UUID) Int -> ((UUID, UUID), Activity) -> Either Text [Connection]
    linksOf root twin index (key, act) =
        concat
            <$> sequence
                [ link
                | (i, ex) <- zip [0 ..] (exchanges act)
                , not (exchangeIsReference ex)
                , not (isBiosphereExchange ex)
                , Just supplierActivity <- [exchangeActivityLinkId ex]
                , let supplier = (supplierActivity, exchangeFlowId ex)
                , Just found <- [M.lookup supplier index]
                , let there = if supplier == root then fromMaybe found twin else found
                      heres = M.findWithDefault 0 key index : [t | key == root, Just t <- [twin]]
                      made = writtenKey supplier
                      link = case [exchangeIsInput r | Just s <- [M.lookup made (sdbActivities db)], (_, r) <- productsMade (snd made) s, exchangeFlowId r == exchangeFlowId ex] of
                        [supplierInput]
                            | supplierInput == exchangeIsInput ex -> Left ("both ends of " <> EF.flowName db ex <> " between " <> nameOf supplier <> " and " <> activityName act <> " are written as " <> (if supplierInput then "inputs" else "outputs"))
                            | supplierInput -> Right [Connection here (exchangeFlowId ex) there "" | here <- heres]
                            | otherwise -> Right [Connection there (exchangeFlowId ex) here (exchangeLocation (placed key i ex)) | here <- heres]
                        _ -> Left (nameOf supplier <> " does not make " <> EF.flowName db ex <> " once")
                ]

    {- A connection names its flow at both ends, and the place it comes from at
    the downstream one, which tells a line apart only when it is the one of
    that flow, from that place, on its side. -}
    aloneOnItsSide :: IM.IntMap ((UUID, UUID), Activity) -> Connection -> Either Text ()
    aloneOnItsSide byId (Connection upstream flow downstream location) = do
        once AsOutput upstream
        once AsInput downstream
      where
        once :: Side -> Int -> Either Text ()
        once side i = case IM.lookup i byId of
            Just (key, act)
                | length [() | (j, ex) <- zip [0 ..] (exchanges act), not (isBiosphereExchange ex), exchangeFlowId ex == flow, exchangeIsInput ex == isInput side, fromPlace side key j ex] /= 1 ->
                    Left (activityName act <> " exchanges one flow more than once as " <> sideName side <> ", which a connection cannot tell apart")
            _ -> Right ()

        fromPlace :: Side -> (UUID, UUID) -> Int -> Exchange -> Bool
        fromPlace side key j ex = case side of
            AsInput -> T.null location || exchangeLocation (placed key j ex) == location
            AsOutput -> True

        isInput :: Side -> Bool
        isInput = \case
            AsInput -> True
            AsOutput -> False

        sideName :: Side -> Text
        sideName = \case
            AsInput -> "an input"
            AsOutput -> "an output"

    -- A block states its shares as numbers: values moving them leave its written process divided otherwise than the chain. The scenario holds the processes the values move.
    sharesFollow :: (UUID, UUID) -> Either Text ()
    sharesFollow member =
        let key = writtenKey member
            sharesOf act = weighedShares (blockShares (woUnits opts) (sdbUnits db) act)
         in case (M.lookup key (sdbActivities db), M.lookup key (sdbActivities scenario)) of
                (Just act, Just moved) | sharesOf act /= sharesOf moved -> Left ("the values move the shares of the products of " <> activityName act <> ", which its written process states as numbers")
                _ -> Right ()

    {- The values of the scenario that differ from the written process's own,
    by the names it writes; refused when a line would not follow them as the
    scenario moves it. -}
    settingsOf :: (UUID, UUID) -> Activity -> Either Text [(Text, Double)]
    settingsOf member act = do
        let key = writtenKey member
            written = peParameters (processExport formulas key)
            atScenario = maybe M.empty activityParameters (M.lookup key (sdbActivities scenario))
            overrides =
                M.fromList
                    [ (name, value)
                    | (name, (Parameter{parameterDefinition = InputParameter own _}, _)) <- M.toList written
                    , Just Parameter{parameterDefinition = InputParameter value _} <- [M.lookup name atScenario]
                    , value /= own
                    ]
            known = M.fromList ([(T.toLower name, M.findWithDefault own name overrides) | (name, (Parameter{parameterDefinition = InputParameter own _}, _)) <- M.toList written] <> [(T.toLower name, v) | (name, (Parameter{parameterDefinition = CalculatedParameter _ _}, WrittenValue v _)) <- M.toList written])
            calculated = [(T.toLower name, formula) | (name, (Parameter{parameterDefinition = CalculatedParameter formula _}, WrittenFormula _)) <- M.toList written]
            values = fst (Expr.settle Expr.Volca known calculated)
            -- A line refers to a parameter only when its formula names one, as the file writes it; any other is written as its amount.
            followed i ex = fromMaybe (exchangeAmount ex) ((`M.lookup` values) . T.toLower =<< IM.lookup i (peLines (processExport formulas key)))
            lagging =
                [ EF.flowName db ex
                | (i, ex, moved) <- zip3 [0 ..] (exchanges act) (maybe (exchanges act) exchanges (M.lookup key (sdbActivities scenario)))
                , not (Expr.agrees (followed i ex) (exchangeAmount moved))
                ]
        case lagging of
            flow : _ -> Left ("the values move the " <> flow <> " of " <> activityName act <> ", which its written process cannot follow, a formula on the way being written as a value")
            [] -> Right (M.toList overrides)

    modelXML :: (UUID, UUID) -> M.Map Int (NE.NonEmpty Connection) -> [Instance] -> [Text]
    modelXML root outgoing instances =
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<lifeCycleModelDataSet xmlns=\"http://eplca.jrc.ec.europa.eu/ILCD/LifeCycleModel/2017\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" locations=\"../ILCDLocations.xml\" version=\"" <> formatVersion <> "\">"
        , "  <lifeCycleModelInformation>"
        , "    <dataSetInformation>"
        , elem' "common:UUID" (uuidText (modelUUID root))
        , "      <name>"
        , attrElem "baseName" [("xml:lang", "en")] (nameOf root)
        , "      </name>"
        ]
            ++ processReference "referenceToResultingProcess" (aggregatedKey root)
            ++ [ "    </dataSetInformation>"
               , "    <quantitativeReference>"
               , elem' "referenceToReferenceProcess" "0"
               , "    </quantitativeReference>"
               , "    <technology>"
               , "      <processes>"
               ]
            ++ concatMap instanceXML instances
            ++ [ "      </processes>"
               , "    </technology>"
               , "  </lifeCycleModelInformation>"
               , "  <modellingAndValidation/>"
               , "  <administrativeInformation/>"
               , "</lifeCycleModelDataSet>"
               ]
      where
        instanceXML :: Instance -> [Text]
        instanceXML Instance{inId = i, inFactor = factor, inProcess = key, inSettings = settings} =
            let outputs = M.toAscList (groupInOrder [(cnFlow c, c) | c <- maybe [] NE.toList (M.lookup i outgoing)])
             in [attrOnlyOpen "processInstance" [("dataSetInternalID", T.show i), ("multiplicationFactor", formatDouble factor)]]
                    ++ processReference "referenceToProcess" key
                    ++ (if null settings then [] else ["        <parameters>"] ++ [attrElem "parameter" [("name", name)] (formatDouble value) | (name, value) <- settings] ++ ["        </parameters>"])
                    ++ ( if null outputs
                            then []
                            else
                                ["        <connections>"]
                                    ++ concat
                                        [ [attrOnlyOpen "outputExchange" [("flowUUID", uuidText flow)]]
                                            ++ [attrOnly "downstreamProcess" ([("flowUUID", uuidText flow), ("id", T.show (cnDownstream c))] <> [("location", cnLocation c) | not (T.null (cnLocation c))]) | c <- NE.toList downstreams]
                                            ++ ["        </outputExchange>"]
                                        | (flow, downstreams) <- outputs
                                        ]
                                    ++ ["        </connections>"]
                       )
                    ++ ["        </processInstance>"]

    processReference :: Text -> (UUID, UUID) -> [Text]
    processReference tag key =
        let ds = ilcdProcessUUID shared key
         in [ attrOnlyOpen tag [("refObjectId", uuidText ds), ("type", "process data set"), ("uri", "../processes/" <> uuidText ds <> ".xml")]
            , attrElem "common:shortDescription" [("xml:lang", "en")] (nameOf key)
            , "        </" <> tag <> ">"
            ]

-- | A line of a model's process another of its processes supplies, by the instances' internal identifiers.
data Connection = Connection
    { cnUpstream :: !Int
    -- ^ The instance writing the flow as an output.
    , cnFlow :: !UUID
    , cnDownstream :: !Int
    -- ^ The instance writing it as an input.
    , cnLocation :: !Text
    -- ^ Where the downstream line says its supplier is, empty when it says nowhere.
    }

-- | Processes at the values a life cycle model sets them to, which the written database is not.
newtype AtValues = AtValues SimpleDatabase

-- | Which side of a process a line is written on.
data Side = AsInput | AsOutput
    deriving (Eq, Ord)

-- | What makes lines one in a model's eyes: their flow, their side and their supplier.
data Repeated = Repeated
    { rpFlow :: !UUID
    , rpSide :: !Side
    , rpSupplier :: !UUID
    }
    deriving (Eq, Ord)

-- | A process of a model, by the instance's internal identifier, with its factor and the values it is set to.
data Instance = Instance
    { inId :: !Int
    , inFactor :: !Double
    , inProcess :: !(UUID, UUID)
    , inSettings :: ![(Text, Double)]
    }

-- | The identifier of a process's life cycle model, which its two own identifiers give.
modelUUID :: (UUID, UUID) -> UUID
modelUUID (actUUID, prodUUID) = UUID5.generateNamed ilcdExportNamespace (BS.unpack (TE.encodeUtf8 ("lifecycle-model:" <> uuidText actUUID <> ":" <> uuidText prodUUID)))

{- | The database as 'ilcdFiles' writes it, once every guard has passed, and
what the export says of the parameters it copied and renamed. The database's parameters and named
lines become each process's own before its lines go to their flows' units,
so that a formula another reads keeps reading the amount in its own unit.
-}
exportable :: WriteOptions -> SimpleDatabase -> Either Text (SimpleDatabase, [ExportNote])
exportable opts source = (\r -> (rdDatabase r, rdNotes r)) <$> ready opts source

-- | A database ready to write, the aggregated datasets it holds, and what the export says of it.
data Ready = Ready
    { rdDatabase :: !SimpleDatabase
    , rdDependencies :: !Dependencies
    -- ^ The suppliers in other databases, by the positions of the lines as written.
    , rdAggregates :: !(M.Map (UUID, UUID) Aggregate)
    -- ^ The aggregates asked that are written, the refused ones left out.
    , rdNotes :: ![ExportNote]
    }

ready :: WriteOptions -> SimpleDatabase -> Either Text Ready
ready opts source = do
    Shaped{shDatabase = shaped, shDependencies = suppliers, shNotes = notes} <- shapedFor opts source
    let aggregated = (withAggregates (woAggregates opts) shaped){rdDependencies = suppliers}
    checkILCDExportable (rdDatabase aggregated)
    checkILCDSuppliers opts{woDependencies = suppliers} (rdDatabase aggregated)
    pure aggregated{rdNotes = notes <> rdNotes aggregated <> unversionedPublications (woDeclarations opts) (rdDatabase aggregated) <> declaredNote (woDeclarations opts) (rdDatabase aggregated) <> commentedNote (commented hasField) (rdDatabase aggregated) <> cutComments (rdDatabase aggregated) <> blockNotes (woUnits opts) (rdDatabase aggregated) <> ratingNotes (woDeclarations opts) (rdDatabase aggregated)}

-- | The database as ILCD holds its parameters and formulas, in its flows' units, and what the export says of it.
shapedFor :: WriteOptions -> SimpleDatabase -> Either Text Shaped
shapedFor opts source = do
    let (owned, ownNotes) = ownParameters source
    converted <- inFlowUnits (woUnits opts) owned
    let (substituted, avoidedNotes) = avoidedAsInputs (wastesAsInputs converted)
        weighed = sharesAsWritten (woUnits opts) (takenInAsOutputs substituted)
        merged
            | any (isJust . agModel) (woAggregates opts) = withRepeatsMerged (woDependencies opts) weighed
            | otherwise = Shaped weighed (woDependencies opts) []
        (shaped, shapedNotes) = ilcdShaped (shDatabase merged)
    pure merged{shDatabase = shaped, shNotes = ownNotes <> avoidedNotes <> shNotes merged <> shapedNotes}

{- | Each product of a block weighed in the file that declares no share,
given the one the file states ('blockShares'): a block weighed by its prices
reads back kept whole, and its coproducts make what an input buys there
('productsMade'), so the guards count them as makers as a reader will.
-}
sharesAsWritten :: UnitConfig -> SimpleDatabase -> SimpleDatabase
sharesAsWritten cfg db = db{sdbActivities = M.map stamped (sdbActivities db)}
  where
    stamped :: Activity -> Activity
    stamped act = case blockShares cfg (sdbUnits db) act of
        Just (WeighedBy _ shares) -> act{activityLines = packExchanges (zipWith (stamp shares) [0 ..] (exchanges act))}
        Just (Unweighed _) -> act
        Nothing -> act

    stamp :: IM.IntMap Double -> Int -> Exchange -> Exchange
    stamp shares i ex = case ex of
        TechnosphereExchange{techShare = Nothing}
            | Just share <- IM.lookup i shares -> ex{techShare = Just (ShareDeclared (DeclaredShare share Nothing Nothing))}
        TechnosphereExchange{} -> ex
        BiosphereExchange{} -> ex
        WasteExchange{} -> ex

{- | Every avoided product as an input of the opposite amount, the way the
EcoSpold writers write it, and a note naming the processes changed. ILCD has
no place for a substitution: written as the output it is, it reads back as a
coproduct with no share, which the allocation gate refuses. As a negative
input it reads back with the same effect on the inventory, under the role of
an input.
-}
avoidedAsInputs :: SimpleDatabase -> (SimpleDatabase, [ExportNote])
avoidedAsInputs db =
    ( db{sdbActivities = M.union (M.map snd changed) (sdbActivities db)}
    , [itemized Changed (T.show (M.size changed) <> " processes write an avoided product as an input of the opposite amount, which ILCD reads back as an input:") (map fst (M.elems changed)) | not (M.null changed)]
    )
  where
    changed :: M.Map (UUID, UUID) (Text, Activity)
    changed = M.mapMaybe substituted (sdbActivities db)

    substituted :: Activity -> Maybe (Text, Activity)
    substituted act
        | any isAvoidedProduct (exchanges act) = Just (activityName act, act{activityLines = packExchanges (map negativeInput (exchanges act))})
        | otherwise = Nothing

    negativeInput :: Exchange -> Exchange
    negativeInput ex = case ex of
        TechnosphereExchange{techRole = AvoidedProduct, techAmount = amount} -> restated (-1) (negate amount) ex{techRole = Input}
        TechnosphereExchange{} -> ex
        BiosphereExchange{} -> ex
        WasteExchange{} -> ex

-- | A database shaped for ILCD, its suppliers in other databases by the positions of its lines as written, and what the shaping says.
data Shaped = Shaped
    { shDatabase :: !SimpleDatabase
    , shDependencies :: !Dependencies
    , shNotes :: ![ExportNote]
    }

{- | Every process with its lines of one product from one supplier, on one
side, written as one line, and a note naming the processes changed. A life
cycle model's connection names the product and where it comes from, not the
line: a reader would link one of two such lines and leave the other out of
the chain. The amounts and formulas add up, the comments are joined, and a
data quality score the lines do not share is left out. The suppliers in other
databases follow their lines to the positions they take.
-}
withRepeatsMerged :: Dependencies -> SimpleDatabase -> Shaped
withRepeatsMerged (Dependencies suppliers) db =
    Shaped
        { shDatabase = db{sdbActivities = M.union (M.fromList [(key, act) | (key, (_, act, _)) <- changedActs]) (sdbActivities db)}
        , shDependencies = Dependencies (M.fromList [((a, p, maybe i (IM.findWithDefault i i) (M.lookup (a, p) moved)), e) | ((a, p, i), e) <- M.toList suppliers])
        , shNotes =
            [itemized Changed (T.show (length changedActs) <> " processes write as one line their lines of one product from one supplier, which a life cycle model's connection cannot tell apart:") [name | (_, (name, _, _)) <- changedActs] | not (null changedActs)]
                <> [itemized Changed (T.show (length spreadsDropped) <> " processes merge lines of different distributions into one line at a fixed amount:") spreadsDropped | not (null spreadsDropped)]
        }
  where
    changedActs :: [((UUID, UUID), (Text, Activity, IM.IntMap Int))]
    changedActs = [(key, (activityName act, merged, positions)) | (key, act) <- M.toAscList (sdbActivities db), Just (merged, positions) <- [mergedRepeats act]]

    spreadsDropped :: [Text]
    spreadsDropped = [activityName act | act <- M.elems (sdbActivities db), any (differ . fmap (exchangeSpread . snd)) (repeatGroups act)]
      where
        differ (first' NE.:| others) = any (/= first') others

    moved :: M.Map (UUID, UUID) (IM.IntMap Int)
    moved = M.fromList [(key, positions) | (key, (_, _, positions)) <- changedActs]

{- | The activity with its repeated lines merged ('withRepeatsMerged'), and the
position each of its lines takes; Nothing when it has none.
-}

{- | An activity's lines by position, those of one product from one supplier
grouped together, each group where its first line was.
-}
repeatGroups :: Activity -> [NE.NonEmpty (Int, Exchange)]
repeatGroups act = sortOn (fst . NE.head) (M.elems (groupInOrder [(repeatKey i ex, (i, ex)) | (i, ex) <- zip [0 :: Int ..] (exchanges act)]))
  where
    repeatKey :: Int -> Exchange -> Either Int Repeated
    repeatKey i ex = case exchangeActivityLinkId ex of
        Just supplier | not (exchangeIsReference ex), not (exchangeIsProductOutput ex), not (isBiosphereExchange ex) -> Right Repeated{rpFlow = exchangeFlowId ex, rpSide = if exchangeIsInput ex then AsInput else AsOutput, rpSupplier = supplier}
        _ -> Left i

mergedRepeats :: Activity -> Maybe (Activity, IM.IntMap Int)
mergedRepeats act
    | length groups == length (exchanges act) = Nothing
    | otherwise = Just (act{activityLines = packExchanges (map (merged . fmap snd) groups)}, IM.fromList [(i, n) | (n, group) <- zip [0 ..] groups, (i, _) <- NE.toList group])
  where
    groups :: [NE.NonEmpty (Int, Exchange)]
    groups = repeatGroups act

    merged :: NE.NonEmpty Exchange -> Exchange
    merged (ex NE.:| []) = ex
    merged group =
        withRemarks
            (nubOrd (mapMaybe exchangeComment (NE.toList group)))
            (case map exchangePedigree (NE.toList group) of p : ps | all (== p) ps -> p; _ -> Nothing)
            (withSpread spread (withFormula formula (withAmount (sum (fmap exchangeAmount group)) (NE.head group))))
      where
        -- The distribution its lines share, in factors of the amount; none when they differ.
        spread :: Maybe Types.Spread
        spread = case map exchangeSpread (NE.toList group) of
            first' : others | all (== first') others -> first'
            _ -> Nothing

        formula :: Maybe ExchangeFormula
        formula
            | all (isNothing . exchangeFormula) group = Nothing
            | otherwise = Just (ExchangeFormula Nothing (T.intercalate " + " ["(" <> maybe (Expr.render (Expr.Literal (exchangeAmount l))) efText (exchangeFormula l) <> ")" | l <- NE.toList group]))

    withRemarks :: [Text] -> Maybe Pedigree -> Exchange -> Exchange
    withRemarks comments pedigree ex =
        let comment = if null comments then Nothing else Just (T.intercalate "; " comments)
         in case ex of
                TechnosphereExchange{} -> ex{techComment = comment, techPedigree = pedigree}
                BiosphereExchange{} -> ex{bioComment = comment, bioPedigree = pedigree}
                WasteExchange{} -> ex{waComment = comment, waPedigree = pedigree}

{- | The formulas a database's processes are written with, in ILCD's language.
A formula longer than the 255 characters ILCD's tools read is written as its
value.
-}
ilcdFormulas :: SimpleDatabase -> Exported
ilcdFormulas db = exported{exProcesses = M.map short (exProcesses exported), exFrozen = exFrozen exported <> long}
  where
    exported :: Exported
    exported = exportFormulas Expr.Ilcd (\_ _ -> Times 1) db

    short :: ProcessExport -> ProcessExport
    short pe = pe{peParameters = M.map shortened (peParameters pe)}

    shortened :: (Parameter, Written) -> (Parameter, Written)
    shortened (p, w) = case (w, parameterDefinition p) of
        (WrittenFormula text, CalculatedParameter _ (Just v)) | T.length text > 255 -> (p, WrittenValue v Nothing)
        _ -> (p, w)

    long :: [Text]
    long =
        [ maybe "?" activityName (M.lookup key (sdbActivities db)) <> " · " <> name <> ": longer than 255 characters"
        | (key, pe) <- M.toAscList (exProcesses exported)
        , (name, (_, WrittenFormula text)) <- M.toAscList (peParameters pe)
        , T.length text > 255
        ]

-- | What the export says of the formulas it wrote as values, and of the spreads it could not write.
parameterNotes :: Exported -> SimpleDatabase -> [ExportNote]
parameterNotes formulas db =
    formulaWarnings formulas
        <> [itemized Changed (T.pack (show (length spreadless)) <> " parameters are written without their spread, which ILCD's fields cannot state:") spreadless | not (null spreadless)]
        <> [itemized Changed (T.pack (show (length linesSpreadless)) <> " processes write lines without their distribution, which ILCD's fields cannot state (a normal, a triangle off the middle of its bounds, a squared deviation of 100 or more), at a fixed amount:") linesSpreadless | not (null linesSpreadless)]
  where
    linesSpreadless :: [Text]
    linesSpreadless =
        [ activityName act
        | act <- M.elems (sdbActivities db)
        , any (\ex -> isJust (exchangeSpread ex) && exchangeAmount ex /= 0 && isNothing (exchangeILCDSpread Nothing ex)) (exchanges act)
        ]

    spreadless :: [Text]
    spreadless =
        [ activityName act <> " · " <> name
        | (key, act) <- M.toAscList (sdbActivities db)
        , (name, (_, WrittenValue v (Just u))) <- M.toAscList (peParameters (processExport formulas key))
        , isNothing (spreadOf v u)
        ]

{- | Every line in its flow's unit. An ILCD exchange has no unit of its own:
the reader takes it from the flow, so 2 kWh asked of a flow in MJ is written
7.2, never 2. The amount goes through 'convertUnit', as the matrix converts a
line, so the reread number is the same 'Double'; a formula no other reads is
multiplied by the unit's worth. A unit pair the table cannot
convert is refused, naming the lines. A line whose flow the database does not
describe is left as it is.
-}
inFlowUnits :: UnitConfig -> SimpleDatabase -> Either Text SimpleDatabase
inFlowUnits units db = case concatMap (lefts . snd) (M.elems converted) of
    [] -> Right db{sdbActivities = M.map (\(act, ls) -> act{activityLines = packExchanges (rights ls)}) converted}
    refused ->
        Left $
            T.intercalate "\n" $
                ("ILCD export cannot write " <> T.pack (show (length refused)) <> (if length refused == 1 then " line" else " lines") <> " in its flow's unit, the only one an ILCD exchange has:")
                    : map ("  " <>) (take 20 refused)
                        <> ["  and " <> T.pack (show (length refused - 20)) <> " more" | length refused > 20]
  where
    converted = M.map (\act -> (act, map (inFlowUnit act) (exchanges act))) (sdbActivities db)
    inFlowUnit act ex = case flowUnitOf (exchangeFlowId ex) of
        Just unit | unit /= exchangeUnitId ex -> do
            let from = unitNamed (exchangeUnitId ex)
                to = unitNamed unit
            let refused = Left (activityName act <> " · " <> from <> " does not convert to " <> to)
            amount <- maybe refused Right (convertUnit units from to (exchangeAmount ex))
            factor <- maybe refused Right (convertUnit units from to 1)
            Right (inUnit unit (perUnitOf factor (restated factor amount ex)))
        _ -> Right ex
    flowUnitOf uid =
        (tfUnitId <$> M.lookup uid (sdbTechFlows db))
            <|> (bfUnitId <$> M.lookup uid (sdbBioFlows db))
            <|> (wfUnitId <$> M.lookup uid (sdbWasteFlows db))
    unitNamed uid = maybe (uuidText uid) unitName (M.lookup uid (sdbUnits db))
    -- A property is stated per unit of its line ('productProperty'), so it follows the line into the flow's unit.
    perUnitOf factor = \case
        ex@TechnosphereExchange{techProperties = props} ->
            ex{techProperties = props{epDryMass = per <$> epDryMass props, epWetMass = per <$> epWetMass props, epPrice = price <$> epPrice props}}
        ex@BiosphereExchange{} -> ex
        ex@WasteExchange{} -> ex
      where
        per stated = stated{saAmount = saAmount stated / factor}
        price = \case
            StatedPrice stated -> StatedPrice (per stated)
            DeducedFromShare amount -> DeducedFromShare (amount / factor)
    inUnit uid = \case
        ex@TechnosphereExchange{} -> ex{techUnitId = uid}
        ex@BiosphereExchange{} -> ex{bioUnitId = uid}
        ex@WasteExchange{} -> ex{waUnitId = uid}

{- | A line restated as the factor given times what it was, @amount@ being
that product already: a formula no other reads follows it, scaled; a named
line is stated as its number ('withAmount').
-}
restated :: Double -> Double -> Exchange -> Exchange
restated factor amount ex = case exchangeFormula ex of
    Just f@ExchangeFormula{efName = Nothing}
        | not (formulaIsNumber ex) -> withFormula (Just f{efText = Expr.times factor (efText f)}) (withAmount amount ex)
    _ -> withAmount amount ex

{- | Guard an ILCD export against inputs whose supplier a re-import would not find.

An ILCD exchange names a flow and, at most, a location: never the process
making it. A reader finds the supplier by that product and that place, in the
package or in the databases loaded beside it. So a supplier of a dependency is
written under its product and its place, and refused when it states no place,
when that database makes the product at that place more than once, or when a
process of the package makes it too, since the reader looks there first. A waste
sent to a dependency, or to no treatment the export holds, is refused only when
another process of the package takes that waste in, where a reader sends it. A link
to a process neither the package nor a dependency holds cannot be written at
all. Within the package, two makers of a product at one place, or one at none,
cannot be told apart either. An export declaring an Environmental Footprint
profile then leaves out the places the profile does not take ('placedLine'),
and says so: this guard answers for the places as located.
-}
checkILCDSuppliers :: WriteOptions -> SimpleDatabase -> Either Text ()
checkILCDSuppliers opts db =
    case (unfound, indistinct) of
        ((consumer, product', why) : _, _) ->
            Left $
                "ILCD export cannot name the supplier of \""
                    <> product'
                    <> "\" bought by \""
                    <> consumer
                    <> "\": "
                    <> why
                    <> ", and ILCD names a product and a place, never the process making it. "
                    <> "EcoSpold 2 and openLCA point at the supplier itself."
        ([], (product', why) : _) ->
            Left $
                "ILCD export cannot tell apart the processes making \""
                    <> product'
                    <> "\": "
                    <> why
                    <> ", and ILCD tells them apart by location alone."
        ([], []) -> Right ()
  where
    flowName :: UUID -> Text
    flowName flow = fromMaybe "?" ((tfName <$> M.lookup flow (sdbTechFlows db)) <|> (wfName <$> M.lookup flow (sdbWasteFlows db)))
    unfound =
        [ (activityName act, flowName (exchangeFlowId ex), why)
        | (pair, act) <- M.toList (sdbActivities db)
        , (i, ex) <- zip [0 ..] (exchanges act)
        , Just why <- [unwritable (fst pair) ex (maker pair (i, ex))]
        ]
    maker = makerOf (Suppliers FollowsFlows (woDependencies opts) db)
    -- The reader links an input to a process of the package making its flow, whatever place it states.
    packageMakers :: M.Map UUID Activity
    packageMakers = M.fromList [(exchangeFlowId r, a) | ((_, prod), a) <- M.toList (sdbActivities db), (_, r) <- productsMade prod a]
    packageTakers :: M.Map UUID (NE.NonEmpty (UUID, Activity))
    packageTakers = M.fromListWith (<>) [(exchangeFlowId r, NE.singleton (act, a)) | ((act, prod), a) <- M.toList (sdbActivities db), (_, r) <- productsMade prod a, exchangeIsInput r]
    -- It links a waste given out to a process taking it in, other than the one giving it out.
    linkedAstray :: UUID -> Exchange -> Text -> Maybe Text
    linkedAstray act ex sent =
        (\(_, own) -> sent <> ", while \"" <> activityName own <> "\" of the package takes in that waste, and a reader links it there")
            <$> (find ((/= act) . fst) =<< M.lookup (exchangeFlowId ex) packageTakers)
    unwritable :: UUID -> Exchange -> Maker -> Maybe Text
    unwritable act ex = \case
        InDependency e
            | isWasteExchange ex -> linkedAstray act ex ("its treatment \"" <> elActivity e <> "\" is in " <> elDatabase e)
            | Just own <- M.lookup (exchangeFlowId ex) packageMakers ->
                Just ("its supplier \"" <> elActivity e <> "\" in " <> elDatabase e <> " makes a product that \"" <> activityName own <> "\" of the package also makes, and a reader links it there")
            | T.null (T.strip (elLocation e)) -> Just ("its supplier \"" <> elActivity e <> "\" in " <> elDatabase e <> " states no location")
            | twin : _ <- elTwins e -> Just (elDatabase e <> " makes it at " <> elLocation e <> " in both \"" <> elActivity e <> "\" and \"" <> twin <> "\"")
            | otherwise -> Nothing
        Dangling _ -> Just "it is neither in the exported database nor in a database loaded beside it"
        SoleMaker _ -> Nothing
        OneOfMakers _ -> Nothing
        NoLink
            | isWasteExchange ex && not (exchangeIsInput ex) -> linkedAstray act ex "it goes to no treatment the export holds"
            | otherwise -> Nothing
    indistinct =
        [ (flowName (NE.head flows), why)
        | (flows, makers) <- boughtShared FollowsFlows db
        , why <-
            take 1 $
                ["\"" <> activityName a <> "\" states no location" | a <- NE.toList makers, T.null (T.strip (activityLocation a))]
                    ++ ["two of them are at " <> activityLocation a | a <- map NE.head (clashing activityLocation makers)]
        ]

--------------------------------------------------------------------------------
-- Flow enumeration (tech ∪ bio ∪ waste), tagged with their unit id
--------------------------------------------------------------------------------

{- | The flows the package describes, as 'FlowKind' + unit id: those its
processes exchange, and no others.

A database's flow tables are a vocabulary, wider than what its own processes
use, and a subset carved out of a larger database keeps the whole of it. Writing
that vocabulary describes flows the package has no process for, and lets a
compartment none of them mentions refuse the export.
-}
exportedFlows :: SimpleDatabase -> [(FlowKind, UUID)]
exportedFlows db = filter (exchanged . flowKindId . fst) everyFlow
  where
    everyFlow :: [(FlowKind, UUID)]
    everyFlow =
        [(TechKind f, tfUnitId f) | f <- M.elems (sdbTechFlows db)]
            ++ [(BioKind f, bfUnitId f) | f <- M.elems (sdbBioFlows db)]
            ++ [(WasteKind f, wfUnitId f) | f <- M.elems (sdbWasteFlows db)]

    exchanged :: UUID -> Bool
    exchanged fid = S.member fid exchangedIds

    -- Named once: the section kept it under the lambda, rebuilt from every line for each flow.
    exchangedIds = exchangedFlowIds db

-- | Every flow id the database's processes exchange, on all three axes.
exchangedFlowIds :: SimpleDatabase -> S.Set UUID
exchangedFlowIds db =
    S.fromList
        [ exchangeFlowId ex
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        ]

--------------------------------------------------------------------------------
-- Process XML
--------------------------------------------------------------------------------

-- | What a process dataset writes beyond its activity.
data ProcessWritten = ProcessWritten
    { pwExport :: !ProcessExport
    -- ^ Its parameters, and the lines whose amount is one
    , pwImpacts :: ![ImpactResult]
    , pwDataset :: !UUID
    -- ^ The dataset UUID 'ilcdProcessUUID' assigned it
    , pwDeclarations :: !(Maybe Declarations)
    , pwBlock :: !(Maybe BlockShares)
    -- ^ How a block kept whole is weighed ('blockShares')
    }

{- | Render one ILCD process dataset for an activity, under the dataset UUID
'ilcdProcessUUID' assigned it – not necessarily the activity's own UUID, which
several products may share. The reference exchange gets @dataSetInternalID@
matching @referenceToReferenceFlow@; remaining exchanges follow in their list
order, so the parser reads them back in the same order it would re-serialize.
-}
processXML :: ProcessWritten -> Activity -> [Text]
processXML ProcessWritten{pwExport = written, pwImpacts = impacts, pwDataset = dsUUID, pwDeclarations = declarations, pwBlock = block} act =
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
    , "<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\"" <> extension <> rated <> " version=\"" <> formatVersion <> "\">"
    , "  <processInformation>"
    , "    <dataSetInformation>"
    , elem' "common:UUID" (uuidText dsUUID)
    , "      <name>"
    , attrElem "baseName" [("xml:lang", "en")] (activityName act)
    , "      </name>"
    ]
        ++ classificationBlock (activityClassification act)
        ++ descriptionBlock (commentParagraphs hasField act)
        ++ [ "    </dataSetInformation>"
           , "    <quantitativeReference>"
           , elem' "referenceToReferenceFlow" (T.pack (show refIdx))
           , "    </quantitativeReference>"
           ]
        ++ timeBlock (activityEdition act) (sectionText timePeriodLabel act)
        ++ [ "    <geography>"
           , attrOnly "locationOfOperationSupplyOrProduction" [("location", activityLocation act)]
           , "    </geography>"
           ]
        ++ technologyBlock act
        ++ parametersBlock (peParameters written)
        ++ [ "  </processInformation>"
           ]
        ++ modellingBlock (activityNativeType act) (approachOf =<< block) declarations (activityQuality act)
        ++ administrativeBlock (activityDates act) (edVersion (activityEdition act)) (dcOwner <$> declarations)
        ++ ["  <exchanges>"]
        ++ concatMap (\(i, ex) -> exchangeXML (variableOf i) (allocationOf i) i ex) indexedExchanges
        ++ ["  </exchanges>"]
        ++ impactsBlock impacts
        ++ ["</processDataSet>"]
  where
    -- The review's quality scores are an extension of the format, under the namespace the data network gives it.
    extension :: Text
    extension
        | isJust (reviewOf . dcProfile =<< declarations) = " xmlns:ext=\"http://eplca.jrc.ec.europa.eu/ILCD/Extensions/2017\""
        | otherwise = ""

    rated :: Text
    rated
        | isRight (completeRating (activityQuality act)) = " xmlns:extdq=\"" <> ratingNamespace <> "\""
        | otherwise = ""

    -- Exchanges are emitted in list order; reference index is the position of
    -- the (first) reference exchange. When none is marked, emit a sentinel past
    -- the last internalID so the parser's findRefExchange matches no exchange
    -- and preserves the "no reference" state instead of fabricating one at 0.
    indexedExchanges = zip [0 ..] (exchanges act)

    -- The parameter a line's amount is, when it is one written, as its definition spells it.
    variableOf :: Int -> Maybe Text
    variableOf i = (`M.lookup` spellings) . T.toLower =<< IM.lookup i (peLines written)

    spellings :: M.Map Text Text
    spellings = M.fromList [(T.toLower name, name) | name <- M.keys (peParameters written)]

    shares :: IM.IntMap Double
    shares = weighedShares block

    {- A product states its own share; every other line of a weighed block
    states each product's, so that a reader dividing it line by line divides
    it as the products' shares do, where a line stating none would go whole to
    every product. -}
    allocationOf :: Int -> Allocated
    allocationOf i = case IM.lookup i shares of
        Just own -> OwnShare own
        Nothing
            | IM.null shares -> NotAllocated
            | otherwise -> SharedBy (IM.toList shares)

    refIdx :: Int
    refIdx = case [i | (i, ex) <- indexedExchanges, exchangeIsReference ex] of
        (i : _) -> i
        [] -> length indexedExchanges

{- | One @<exchange>@ block. @i@ is the @dataSetInternalID@. An amount that
is a parameter refers to it, its mean amount 1: ILCD's tools compute the
amount as the mean times the parameter. A product of a block kept whole
states its share of the block as allocated to itself, the one form
"ILCD.Parser" reads, rounded to the schema's percentage and kept whole in the
extension slot when that changes it.
-}
exchangeXML :: Maybe Text -> Allocated -> Int -> Exchange -> [Text]
exchangeXML variable allocated i ex =
    [ "    <exchange dataSetInternalID=\"" <> T.pack (show i) <> "\">"
    , attrOnly "referenceToFlowDataSet" [("refObjectId", uuidText (exchangeFlowId ex)), ("type", "flow data set")]
    ]
        ++ locationBlock (exchangeLocation ex)
        ++ [elem' "exchangeDirection" direction]
        ++ maybe [] (\name -> [elem' "referenceToVariable" name]) variable
        ++ [ elem' "meanAmount" (maybe amount (const "1.0") variable)
           , elem' "resultingAmount" amount
           ]
        ++ foldMap spreadXML (exchangeILCDSpread variable ex)
        ++ allocationsXML
        ++ shown
        ++ extensionBlock (kept ++ [attrElem "volca:allocatedFraction" [("xmlns:volca", extensionNamespace)] (formatDouble p) | Just p <- [share], schemaPercent p /= p])
        ++ ["    </exchange>"]
  where
    direction = if exchangeIsInput ex then "Input" else "Output"
    amount = formatDouble (exchangeAmount ex)
    CommentLines{clShown = shown, clKept = kept} = commentBlock (exchangeComment ex)

    share :: Maybe Double
    share = case allocated of
        OwnShare p -> Just p
        SharedBy _ -> Nothing
        NotAllocated -> Nothing

    allocationsXML :: [Text]
    allocationsXML = case allocated of
        OwnShare p -> ["      <allocations>", allocationXML (i, p), "      </allocations>"]
        SharedBy products -> ["      <allocations>"] ++ map allocationXML products ++ ["      </allocations>"]
        NotAllocated -> []

    allocationXML :: (Int, Double) -> Text
    allocationXML (product', p) = attrOnly "allocation" [("internalReferenceToCoProduct", T.pack (show product')), ("allocatedFraction", formatDouble (schemaPercent p))]

-- | What a line of a process states of its block's shares.
data Allocated
    = -- | A product's own share of its block, which "ILCD.Parser" reads
      OwnShare !Double
    | -- | Each product's share of a line the products share, by the products' positions
      SharedBy ![(Int, Double)]
    | NotAllocated

{- | The approach a weighed block declares: shares assigned explicitly, the
numbers its lines state. Prices are not written, so a block weighed by them
reads back weighed by its shares, and says so from the first write.
-}
approachOf :: BlockShares -> Maybe Text
approachOf = \case
    WeighedBy _ _ -> Just "Allocation - other explicit assignment"
    Unweighed _ -> Nothing

{- | An exchange's distribution as ILCD's fields write it, around its mean
amount as written: the amount, or 1 for an amount a parameter multiplies.
None when the fields cannot state it ('spreadOf'), or on an amount
of 0, where every draw is 0.
-}
exchangeILCDSpread :: Maybe Text -> Exchange -> Maybe Spread
exchangeILCDSpread variable ex = spreadOf mean =<< spreadAt mean (exchangeSpread ex)
  where
    mean = maybe (exchangeAmount ex) (const 1) variable

{- | The impact scores of an aggregated dataset, each referring to its
method by the method's own identifier.
-}
impactsBlock :: [ImpactResult] -> [Text]
impactsBlock [] = []
impactsBlock impacts = ["  <LCIAResults>"] ++ concatMap one impacts ++ ["  </LCIAResults>"]
  where
    one :: ImpactResult -> [Text]
    one r =
        [ "    <LCIAResult>"
        , attrOnlyOpen "referenceToLCIAMethodDataSet" [("type", "LCIA method data set"), ("refObjectId", uuidText (irMethod r))]
        , attrElem "common:shortDescription" [("xml:lang", "en")] (irName r)
        , "        </referenceToLCIAMethodDataSet>"
        , elem' "meanAmount" (formatDouble (irAmount r))
        , "    </LCIAResult>"
        ]

{- | A process's parameters, each with its formula when it has one, its value,
and its spread when ILCD's fields can state it ('spreadOf'). In name order.
-}
parametersBlock :: M.Map Text (Parameter, Written) -> [Text]
parametersBlock params
    | M.null params = []
    | otherwise = ["    <mathematicalRelations>"] ++ concatMap parameterXML (M.toAscList params) ++ ["    </mathematicalRelations>"]
  where
    parameterXML :: (Text, (Parameter, Written)) -> [Text]
    parameterXML (name, (p, w)) =
        [attrOnlyOpen "variableParameter" [("name", name)]]
            ++ ( case w of
                    WrittenFormula text -> elem' "formula" text : maybe [] meanXML (storedValue p)
                    WrittenValue v u -> meanXML v ++ maybe [] (spreadXMLOf "Value") (spreadOf v =<< u)
               )
            ++ [attrElem "comment" [("xml:lang", "en")] (parameterDescription p) | not (T.null (parameterDescription p))]
            ++ ["        </variableParameter>"]

    -- A formula that divides by zero has no value a reader takes.
    meanXML :: Double -> [Text]
    meanXML v = [elem' "meanValue" (formatDouble v) | not (isNaN v || isInfinite v)]

-- | An exchange's spread in the elements of its own: @minimumAmount@, @maximumAmount@…
spreadXML :: Spread -> [Text]
spreadXML = spreadXMLOf "Amount"

-- | A spread in ILCD's elements, their bounds named for a parameter's value or an exchange's amount.
spreadXMLOf :: Text -> Spread -> [Text]
spreadXMLOf bound sp =
    maybe [] (\v -> [elem' ("minimum" <> bound) (formatDouble v)]) (spMinimum sp)
        ++ maybe [] (\v -> [elem' ("maximum" <> bound) (formatDouble v)]) (spMaximum sp)
        ++ [elem' "uncertaintyDistributionType" (spDistribution sp)]
        ++ maybe [] (\d -> [elem' "relativeStandardDeviation95In" d]) (spDeviation sp)

{- | Per-exchange @<location>@, which the parser reads back into the exchange's
location field. Omitted when empty – the common case, since ILCD geography lives
at the process level – so it never perturbs the byte-stable round-trip.
-}
locationBlock :: Text -> [Text]
locationBlock loc
    | T.null loc = []
    | otherwise = [elem' "location" loc]

{- | A line's comment, English-tagged to match the parser's preference, cut
to the 500 characters the schema allows, and the whole text for the extension
slot the schema closes a line with, which the reader takes back
('commentParts').
-}
commentBlock :: Maybe Text -> CommentLines
commentBlock = maybe (CommentLines [] []) $ \c -> case commentParts c of
    Whole whole -> CommentLines [shown whole] []
    Cut{cpShown, cpWhole} -> CommentLines [shown cpShown] [attrElem "volca:fullText" [("xmlns:volca", extensionNamespace)] cpWhole]
  where
    shown = attrElem "generalComment" [("xml:lang", "en")]

-- | A line's comment: what its own element shows, and what the extension slot keeps.
data CommentLines = CommentLines
    { clShown :: ![Text]
    , clKept :: ![Text]
    }

-- | The one extension slot a line closes with, holding what the engine keeps there; none when it keeps nothing.
extensionBlock :: [Text] -> [Text]
extensionBlock [] = []
extensionBlock kept = ["      <common:other>"] ++ kept ++ ["      </common:other>"]

{- | What writing the blocks kept whole says: those nothing weighs, written
without shares; those weighed by their prices and not their shares; those
whose shares do not add up to the 100 % the schema asks; those whose shares
the schema's percentage rounds, kept whole beside it.
-}
blockNotes :: UnitConfig -> SimpleDatabase -> [ExportNote]
blockNotes cfg db =
    noted Changed "blocks of several products are written without shares, which leaves a reader nothing to divide them by:" [name <> ": " <> why | (_, name, Unweighed why) <- blocks]
        <> noted Changed "blocks of several products are written divided by the prices their products state, not by the shares they declare:" [name | (act, name, WeighedBy FromPrices shares) <- blocks, sharesOverridden (IM.elems shares) (productsOf act)]
        <> noted Changed "blocks of several products are written divided by the shares their products declare, since their prices cannot weigh them:" [name <> ": " <> why | (_, name, WeighedBy (SharesOverPrices why) _) <- blocks]
        <> noted Changed "blocks of several products state shares adding up to other than the 100 % the schema asks, written as declared:" [name <> " (" <> T.pack (show total) <> " %)" | (_, name, WeighedBy _ shares) <- blocks, let total = sum (IM.elems shares), abs (total - 100) > 0.01]
        <> noted Changed "blocks of several products state a share with more digits than the schema's percentage holds, written rounded and kept whole in an extension that other tools may not read:" [name | (_, name, WeighedBy _ shares) <- blocks, any (\p -> schemaPercent p /= p) (IM.elems shares)]
        <> noted Changed "blocks of several products declare a share by a formula, which the schema has no place for, written at the share's value:" [name | (act, name, WeighedBy basis _) <- blocks, basis /= FromPrices, any (isJust . dsFormula) (mapMaybe exchangeDeclaredShare (productsOf act))]
        <> noted Changed "blocks of several products take one of their own products, a line that a reader dividing a block line by line may read as a product's share rather than the line's, and keep whole:" [name | (act, name, WeighedBy _ _) <- blocks, any (\ex -> not (exchangeIsProductOutput ex) && exchangeFlowId ex `elem` map exchangeFlowId (productsOf act)) (exchanges act)]
  where
    blocks :: [(Activity, Text, BlockShares)]
    blocks = [(act, activityName act, b) | act <- M.elems (sdbActivities db), Just b <- [blockShares cfg (sdbUnits db) act]]

    productsOf :: Activity -> [Exchange]
    productsOf = filter exchangeIsProductOutput . exchanges

    noted :: NoteLevel -> Text -> [Text] -> [ExportNote]
    noted level heading named = [itemized level (T.pack (show (length named)) <> " " <> heading) named | not (null named)]

{- | Classification block. Each classification system becomes one
@<common:classification name="...">@ with one @<common:class>@ per
"/"-joined level, preserving the parser's join semantics. Systems are
sorted by name for determinism.
-}
classificationBlock :: M.Map Text Text -> [Text]
classificationBlock cls
    | M.null cls = []
    | otherwise =
        ["      <classificationInformation>"]
            ++ concatMap system (M.toAscList cls)
            ++ ["      </classificationInformation>"]
  where
    system (name, value) =
        [attrOnlyOpen "common:classification" [("name", name)]]
            ++ [ attrElem "common:class" [("level", T.pack (show lvl))] part
               | (lvl :: Int, part) <- zip [0 ..] (T.splitOn "/" value)
               ]
            ++ ["        </common:classification>"]

{- | @<modellingAndValidation>@: the ILCD @<typeOfDataSet>@, where the parser
reads it back, then the review, the process's quality rating and the compliance
systems declared. The schema
lists five types; another format's label (SimaPro @Type@, an EcoSpold
@activityType@) is none of them and is left out rather than written where it
does not belong. Omitted when there is nothing to write.
-}
modellingBlock :: Maybe NativeActivityType -> Maybe Text -> Maybe Declarations -> QualityRating -> [Text]
modellingBlock nt approach declarations rating
    | null inner = []
    | otherwise = ["  <modellingAndValidation>"] ++ inner ++ ["  </modellingAndValidation>"]
  where
    inner :: [Text]
    inner =
        (if null method then [] else ["    <LCIMethodAndAllocation>"] ++ method ++ ["    </LCIMethodAndAllocation>"])
            ++ validationBlock (reviewOf . dcProfile =<< declarations) (either (const Nothing) Just (completeRating rating))
            ++ foldMap (complianceBlock . complianceSystems . dcProfile) declarations

    method :: [Text]
    method = [elem' "typeOfDataSet" label | Just label <- [nativeTypeLabel nt], label `elem` ilcdProcessTypes] ++ [elem' "LCIMethodApproaches" a | Just a <- [approach]]

-- | @<validation>@: the review of a primary dataset, then the process's quality rating when it is whole; omitted when neither is there.
validationBlock :: Maybe Review -> Maybe CompleteRating -> [Text]
validationBlock review rating
    | null inner = []
    | otherwise = ["    <validation>"] ++ inner ++ ["    </validation>"]
  where
    inner :: [Text]
    inner = foldMap reviewBlock review ++ foldMap ratingBlock rating

{- | @<review>@: its quality indicators, its reviewers and its report. The
review rates five indicators, each in words and in a score; under the
Environmental Footprint 4.0, which rates each process on its own instead, six
of them are not applicable, as its rules ask, and precision is not written.
-}
reviewBlock :: Review -> [Text]
reviewBlock r =
    [attrOnlyOpen "review" [("type", independenceName (rvIndependence r))], "        <common:dataQualityIndicators>"]
        ++ maybe (map notApplicable ratedByProcess) (\q -> map (indicator q) [minBound .. maxBound]) (rvQuality r)
        ++ ["        </common:dataQualityIndicators>"]
        ++ concatMap (contactReference "common:referenceToNameOfReviewerAndInstitution") (rvReviewers r)
        ++ sourceReference "common:referenceToCompleteReviewReport" (reportSource (rvReport r))
        ++ ["        </review>"]
  where
    indicator :: Quality -> Aspect -> Text
    indicator q aspect = attrOnly "common:dataQualityIndicator" [("name", aspectName aspect), ("value", levelName (rtLevel rating)), ("ext:numericValue", formatDouble (scoreValue (rtScore rating)))]
      where
        rating :: Rating
        rating = ratingOf q aspect

    notApplicable :: Text -> Text
    notApplicable name = attrOnly "common:dataQualityIndicator" [("name", name), ("value", "Not applicable")]

    ratedByProcess :: [Text]
    ratedByProcess =
        [ "Methodological appropriateness and consistency"
        , "Completeness"
        , "Overall quality"
        , "Technological representativeness"
        , "Time representativeness"
        , "Geographical representativeness"
        ]

{- | @<common:other>@ holding the process's quality rating, one
@dataQualityRatings@ per component, a criterion not applicable in words alone.
-}
ratingBlock :: CompleteRating -> [Text]
ratingBlock r =
    ["      <common:other>", "        <extdq:dataSetDataQualityRating>"]
        ++ concatMap component (NE.groupWith wrComponent (writtenRatings r))
        ++ ["        </extdq:dataSetDataQualityRating>", "      </common:other>"]
  where
    component :: NE.NonEmpty WrittenRating -> [Text]
    component ratings =
        ["          <extdq:dataQualityRatings" <> attrsText [("type", ratingWord (ComponentWord (wrComponent (NE.head ratings))))] <> ">"]
            ++ map rated (NE.toList ratings)
            ++ ["          </extdq:dataQualityRatings>"]

    rated :: WrittenRating -> Text
    rated w = "            <extdq:dataQualityRating" <> attrsText ([("name", ratingWord (FacetWord (wrFacet w))), ("value", ratingWord (ValueWord (wrRating w)))] ++ number (wrRating w)) <> "/>"

    number :: Applicable -> [(Text, Text)]
    number a = case a of
        NotApplicable -> []
        Graded g -> [("numericValue", gradeText g)]

-- | @<complianceDeclarations>@: one compliance per system, naming its source dataset.
complianceBlock :: [ComplianceSystem] -> [Text]
complianceBlock systems = ["    <complianceDeclarations>"] ++ concatMap one systems ++ ["    </complianceDeclarations>"]
  where
    one :: ComplianceSystem -> [Text]
    one system = ["      <compliance>"] ++ sourceReference "common:referenceToComplianceSystem" (systemSource system) ++ ["      </compliance>"]

-- | The version of the ILCD format every dataset root states, as the schemas require.
formatVersion :: Text
formatVersion = "1.1"

-- | The values of the schema's @TypeOfProcessValues@.
ilcdProcessTypes :: [Text]
ilcdProcessTypes =
    [ "Unit process, single operation"
    , "Unit process, black box"
    , "LCI result"
    , "Partly terminated system"
    , "Avoided product system"
    ]

{- | Native-type display label, across all source formats (the value
'modellingBlock' writes when ILCD lists it). 'Nothing' when no native type is set.
-}
nativeTypeLabel :: Maybe NativeActivityType -> Maybe Text
nativeTypeLabel nt = case nt of
    Just (ILCDProcessType label) -> Just label
    Just (SimaProProcessType label) -> Just label
    Just (EcoSpoldActivityType{eatLabel = label}) -> Just label
    Nothing -> Nothing

{- | The process's description, and the sections of its documentation the
format has no field for, its paragraphs joined by a blank line into the one
general comment ILCD gives it, which the parser cuts back at each blank
line. Omitted when there is none.
-}
descriptionBlock :: [Text] -> [Text]
descriptionBlock paragraphs =
    [attrElem "common:generalComment" [("xml:lang", "en")] text | not (T.null (T.strip text))]
  where
    text :: Text
    text = T.intercalate "\n\n" paragraphs

{- | @<time>@: the reference year, the year the data is valid until, and the
text describing the period, each where the dataset states it. Omitted when it
states none.
-}
timeBlock :: Edition -> Text -> [Text]
timeBlock edition description
    | null fields = []
    | otherwise = ["    <time>"] ++ fields ++ ["    </time>"]
  where
    fields :: [Text]
    fields =
        [elem' "common:referenceYear" (yearText y) | Just y <- [edReferenceYear edition]]
            ++ [elem' "common:dataSetValidUntil" (yearText y) | Just y <- [edValidUntil edition]]
            ++ [attrElem "common:timeRepresentativenessDescription" [("xml:lang", "en")] description | not (T.null (T.strip description))]

    yearText :: Year -> Text
    yearText = T.pack . show . yearNumber

{- | @<technology>@: the technology the dataset describes, then what its
process or activity includes, the one field ILCD has for both. Omitted when the
dataset states neither.
-}
technologyBlock :: Activity -> [Text]
technologyBlock act
    | T.null text = []
    | otherwise = ["    <technology>", attrElem "technologyDescriptionAndIncludedProcesses" [("xml:lang", "en")] text, "    </technology>"]
  where
    text :: Text
    text = T.intercalate "\n\n" (filter (not . T.null . T.strip) [sectionText label act | label <- technologyLabels])

-- | The labels of the sections 'technologyBlock' writes.
technologyLabels :: [Text]
technologyLabels = [technologyLabel, includedProcessesLabel, includedActivitiesLabel]

-- | Whether the format has a field for a section: the texts 'timeBlock' and 'technologyBlock' write.
hasField :: DocSection -> Bool
hasField section = docLabel section `elem` (timePeriodLabel : technologyLabels)

{- | @<administrativeInformation>@: the day the dataset was last saved, as the
time its data was entered, the format it is written in, and its version, with
that day as its last revision and its owner. ILCD requires a version where it
puts the last revision and the owner, so without one the day is written only
as the time of entry and the owner not at all ('unversionedPublications').
-}
administrativeBlock :: DatasetDates -> Maybe DatasetVersion -> Maybe Contact -> [Text]
administrativeBlock dates version owner =
    ["  <administrativeInformation>", "    <dataEntryBy>"]
        ++ [elem' "common:timeStamp" (isoDateTime d) | Just d <- [datesLastRevised dates]]
        ++ sourceReference "common:referenceToDataSetFormat" formatSource
        ++ ["    </dataEntryBy>"]
        ++ foldMap published version
        ++ ["  </administrativeInformation>"]
  where
    published :: DatasetVersion -> [Text]
    published v =
        ["    <publicationAndOwnership>"]
            ++ [elem' "common:dateOfLastRevision" (isoDateTime d) | Just d <- [datesLastRevised dates]]
            ++ [elem' "common:dataSetVersion" (writtenDatasetVersion v)]
            ++ foldMap (contactReference "common:referenceToOwnershipOfDataSet") owner
            ++ ["    </publicationAndOwnership>"]

{- | The processes that state no version, and what each is left without: ILCD
writes the date of last revision and the owner beside a version, and the
export does not make one up. A last revision is still written as the time the
data was entered. One note for them all.
-}
unversionedPublications :: Maybe Declarations -> SimpleDatabase -> [ExportNote]
unversionedPublications declarations db =
    [ itemized Changed (T.pack (show (length named)) <> " processes state no version, beside which alone ILCD writes a date of last revision and an owner, so each leaves out what it names (a last revision is still written as the time its data was entered):") named
    | not (null named)
    ]
  where
    named :: [Text]
    named = [activityName act <> ": " <> T.intercalate ", " left | act <- M.elems (sdbActivities db), isNothing (edVersion (activityEdition act)), let left = leftOut act, not (null left)]

    leftOut :: Activity -> [Text]
    leftOut act = ["date of last revision" | isJust (datesLastRevised (activityDates act))] ++ ["owner" | isJust declarations]

{- | What the export says of the processes' quality ratings, ILCD writing one
only whole: each one not whole, left out; under the Environmental Footprint
4.0, a primary dataset rated by none, and one rated 5.0, which its profile does
not accept; and a process rated as linked to no other dataset that buys from a
supplier all the same, which its rating then misdescribes.
-}
ratingNotes :: Maybe Declarations -> SimpleDatabase -> [ExportNote]
ratingNotes declarations db =
    [itemized Changed (count partial <> " processes carry a quality rating that is not whole, which ILCD writes only whole, so it is left out:") partial | not (null partial)]
        ++ [itemized Changed (count unrated <> " processes carry no quality rating, which the Environmental Footprint 4.0 asks of a primary dataset in place of its review's ratings:") unrated | primaryUnder4, not (null unrated)]
        ++ [itemized Refused (count unacceptable <> " processes are rated 5.0 on a criterion, a quality the Environmental Footprint 4.0 does not accept:") unacceptable | under4, not (null unacceptable)]
        ++ [itemized Changed (count linkedless <> " processes rate included datasets or data connections not applicable, as for a process linked to no other dataset, yet buy from a supplier:") linkedless | not (null linkedless)]
  where
    acts :: [Activity]
    acts = M.elems (sdbActivities db)

    count :: [Text] -> Text
    count = T.pack . show . length

    partial, unrated, unacceptable, linkedless :: [Text]
    partial = [activityName act <> ": " <> T.intercalate "; " why | act <- acts, activityQuality act /= noQualityRating, Left why <- [completeRating (activityQuality act)]]
    unrated = [activityName act | act <- acts, activityQuality act == noQualityRating]
    unacceptable = [activityName act | act <- acts, Right whole <- [completeRating (activityQuality act)], any notAcceptable (completeGrades whole)]
    linkedless = [activityName act | act <- acts, Just NotApplicable `elem` [linkedGrade c (activityQuality act) | c <- [minBound .. maxBound]], buys act]

    buys :: Activity -> Bool
    buys act = not (null [() | TechnosphereExchange{techRole = Input} <- nonPlainExchanges act])

    under4, primaryUnder4 :: Bool
    under4 = maybe False (ratedByDataset . footprintOf . dcProfile) declarations
    primaryUnder4 = maybe False (\d -> ratedByDataset (footprintOf (dcProfile d)) && isJust (reviewOf (dcProfile d))) declarations

    footprintOf :: Profile -> EFVersion
    footprintOf profile = case profile of
        Supporting p -> spEf p
        Primary p -> ppEf p

{- | The note that every process declares what the request gives, which no
database states, naming the processes.
-}
declaredNote :: Maybe Declarations -> SimpleDatabase -> [ExportNote]
declaredNote declarations db =
    [ itemized Changed (T.pack (show (length named)) <> " processes declare the compliance systems" <> reviewed d <> " the export request gives, and its owner where they state a version, which their database does not state:") named
    | not (null named)
    , Just d <- [declarations]
    ]
  where
    named :: [Text]
    named = map activityName (M.elems (sdbActivities db))

    reviewed :: Declarations -> Text
    reviewed d = maybe "" (const " and the review") (reviewOf (dcProfile d))

-- | The note naming the processes with a line's comment cut to the 500 characters ILCD allows ('commentBlock').
cutComments :: SimpleDatabase -> [ExportNote]
cutComments db =
    [ itemized Changed (T.pack (show (length named)) <> " processes write a line's comment of more than 500 characters cut, the whole text kept in an extension that other tools may not read:") named
    | not (null named)
    ]
  where
    named :: [Text]
    named = [activityName act | act <- M.elems (sdbActivities db), any (maybe False (isCut . commentParts) . exchangeComment) (exchanges act)]

    isCut :: CommentParts -> Bool
    isCut = \case
        Cut{} -> True
        Whole _ -> False

{- | The note naming the processes whose lines leave out a location the
Environmental Footprint does not take, when the request declares it
('placedLine'): the location of a supplier mostly, by which a reader of the
process alone then no longer tells two makers of one product apart.
-}
unplacedNote :: WriteOptions -> SimpleDatabase -> [ExportNote]
unplacedNote opts db =
    [ itemized Changed (T.pack (show (length named)) <> " processes leave out the location of a line that the Environmental Footprint does not take as the region of a flow, often the place of its supplier, which a reader of the process alone then chooses without it:") named
    | isJust (woDeclarations opts)
    , not (null named)
    ]
  where
    located :: (UUID, UUID) -> Int -> Exchange -> Exchange
    located = locatedLine opts db
    named :: [Text]
    named = [activityName act | (pair, act) <- M.toAscList (sdbActivities db), any (leftOut . exchangeLocation) (zipWith (located pair) [0 ..] (exchanges act))]
    leftOut loc = not (T.null loc) && not (regionalisedLocation loc)

-- | A source dataset the package writes: its identifier, its name, its class, and where to read it.
data SourceDataset = SourceDataset
    { sdId :: !Text
    , sdName :: !Text
    , sdClass :: !Text
    , sdLink :: !(Maybe Text)
    }

{- | The source dataset of the ILCD format 1.1, under the identifier the data
network gives it, which a process names as the format it is written in. Its
class tells a reader it is a format, not a source of data.
-}
formatSource :: SourceDataset
formatSource = SourceDataset{sdId = "a97a0155-0234-4b87-b4ce-a45da52f2a40", sdName = "ILCD format " <> formatVersion, sdClass = "Data set formats", sdLink = Nothing}

-- | The source dataset of a compliance system, under the network's identifier, in the class a reader leaves out of the literature.
systemSource :: ComplianceSystem -> SourceDataset
systemSource s = SourceDataset{sdId = systemSourceId s, sdName = systemSourceName s, sdClass = "Compliance systems", sdLink = Nothing}

{- | The source dataset of a review report, under an identifier its title and
link give, in the class of the publications: a document the datasets cite,
which a reader lists among the literature.
-}
reportSource :: Report -> SourceDataset
reportSource r = SourceDataset{sdId = uuidText (minted ("review-report:" <> T.pack (show (rpTitle r, linkText <$> rpLink r)))), sdName = rpTitle r, sdClass = "Publications and communications", sdLink = linkText <$> rpLink r}

-- | The identifier of a contact's dataset, which all its fields give: two people of one name are two contacts.
contactUUID :: Contact -> UUID
contactUUID c = minted ("contact:" <> T.pack (show (contactName c, contactEmail c)))

-- | A UUID this writer mints, from the text that identifies what it names.
minted :: Text -> UUID
minted = UUID5.generateNamed ilcdExportNamespace . BS.unpack . TE.encodeUtf8

-- | The source datasets the declarations cite: the systems, then the review report.
citedSources :: Declarations -> [SourceDataset]
citedSources d = map systemSource (complianceSystems (dcProfile d)) ++ foldMap (pure . reportSource . rvReport) (reviewOf (dcProfile d))

-- | A reference to a source dataset, by the element given.
sourceReference :: Text -> SourceDataset -> [Text]
sourceReference element src = referenceLines element [("type", "source data set"), ("refObjectId", sdId src)] (sdName src)

-- | A reference to a contact dataset, by the element given.
contactReference :: Text -> Contact -> [Text]
contactReference element c = referenceLines element [("type", "contact data set"), ("refObjectId", uuidText (contactUUID c))] (contactName c)

-- | A reference: the element with its attributes, and the short description of what it names.
referenceLines :: Text -> [(Text, Text)] -> Text -> [Text]
referenceLines element attrs description =
    [attrOnlyOpen element attrs, attrElem "common:shortDescription" [("xml:lang", "en")] description, "      </" <> element <> ">"]

{- | A source dataset, its classification and link when it has them. It states
no version, so a node that holds the network's own dataset of that identifier
keeps it.
-}
sourceXML :: SourceDataset -> [Text]
sourceXML src =
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
    , "<sourceDataSet xmlns=\"http://lca.jrc.it/ILCD/Source\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" version=\"" <> formatVersion <> "\">"
    , "  <sourceInformation>"
    , "    <dataSetInformation>"
    , elem' "common:UUID" (sdId src)
    , attrElem "common:shortName" [("xml:lang", "en")] (sdName src)
    ]
        ++ ["      <classificationInformation>", "        <common:classification>", attrElem "common:class" [("level", "0")] (sdClass src), "        </common:classification>", "      </classificationInformation>"]
        ++ [attrOnly "referenceToDigitalFile" [("uri", uri)] | Just uri <- [sdLink src]]
        ++ [ "    </dataSetInformation>"
           , "  </sourceInformation>"
           , "</sourceDataSet>"
           ]

-- | A contact dataset: its name, and its email when given.
contactXML :: Contact -> [Text]
contactXML c =
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
    , "<contactDataSet xmlns=\"http://lca.jrc.it/ILCD/Contact\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" version=\"" <> formatVersion <> "\">"
    , "  <contactInformation>"
    , "    <dataSetInformation>"
    , elem' "common:UUID" (uuidText (contactUUID c))
    , attrElem "common:shortName" [("xml:lang", "en")] (contactName c)
    ]
        ++ [elem' "email" e | Just e <- [contactEmail c]]
        ++ [ "    </dataSetInformation>"
           , "  </contactInformation>"
           , "</contactDataSet>"
           ]

--------------------------------------------------------------------------------
-- Flow XML
--------------------------------------------------------------------------------

{- | Render one ILCD flow dataset. @typeOfDataSet@ is set so the parser's
'classifyFlowType' re-buckets the flow into the same kind. Biosphere flows
carry their compartment categories; CAS round-trips when present.
-}
flowXML :: FlowKind -> UUID -> [Text]
flowXML fk unitRef =
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
    , "<flowDataSet xmlns=\"http://lca.jrc.it/ILCD/Flow\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" version=\"" <> formatVersion <> "\">"
    , "  <flowInformation>"
    , "    <dataSetInformation>"
    , elem' "common:UUID" (uuidText (flowKindId fk))
    , "      <name>"
    , attrElem "baseName" [("xml:lang", "en")] (flowKindName fk)
    , "      </name>"
    ]
        ++ compartmentBlock (flowKindCompartment fk)
        ++ casBlock (flowKindCAS fk)
        ++ [ "    </dataSetInformation>"
           , "    <quantitativeReference>"
           , elem' "referenceToReferenceFlowProperty" "0"
           , "    </quantitativeReference>"
           , "  </flowInformation>"
           , "  <modellingAndValidation>"
           , "    <LCIMethod>"
           , elem' "typeOfDataSet" (flowTypeText fk)
           , "    </LCIMethod>"
           , "  </modellingAndValidation>"
           , "  <flowProperties>"
           , "    <flowProperty dataSetInternalID=\"0\">"
           , attrOnly "referenceToFlowPropertyDataSet" [("refObjectId", uuidText unitRef), ("type", "flow property data set")]
           , elem' "meanValue" "1"
           , "    </flowProperty>"
           , "  </flowProperties>"
           , "</flowDataSet>"
           ]

{- | One flow dataset per identifier. A flow in two tables (a treatment's
reference is its product and a waste for the processes giving it out, a final
waste an LCI result gives out is elementary and a waste) is written as a waste
flow, which the parser reads back as both.
-}
oneFilePerFlow :: [(FlowKind, UUID)] -> [(FlowKind, UUID)]
oneFilePerFlow flows = M.elems (M.fromListWith (\_ first -> first) [(flowKindId (fst f), f) | f <- sortOn (rank . fst) flows])
  where
    rank :: FlowKind -> Int
    rank = \case
        WasteKind _ -> 0
        TechKind _ -> 1
        BioKind _ -> 2

-- | @typeOfDataSet@ string mirroring 'ILCD.Parser.classifyFlowType'.
flowTypeText :: FlowKind -> Text
flowTypeText (TechKind _) = "Product flow"
flowTypeText (BioKind _) = "Elementary flow"
flowTypeText (WasteKind _) = "Waste flow"

casBlock :: Cas -> [Text]
casBlock cas = [elem' "CASNumber" (schemaCAS number) | Just number <- [validCas cas]]

{- | A CAS number as the schema spells it, its registry number zero-padded to six
digits (@000124-38-9@); the reader strips the zeros again. A seven-digit registry
number, which the 2012 schema predates, is written as it is: an invalid field is
better than a characterisation lost.
-}
schemaCAS :: CASNumber -> Text
schemaCAS = T.justifyRight (T.length "000124-38-9") '0' . casText

{- | Emit the biosphere @elementaryFlowCategorization@. We reverse the parser's
'parseCompartment': level 0 is "Emissions"/"Resources", level 1 names the
medium, level 2 (when a sub-compartment exists) is "<medium-phrase>, <sub>".
A final waste is filed as openLCA files the final wastes of SimaPro: level 0
"Final waste flows", level 1 its sub-compartment, when it has one.
-}
compartmentBlock :: Maybe Compartment -> [Text]
compartmentBlock Nothing = []
compartmentBlock (Just (Compartment Waste sub)) =
    [ "      <classificationInformation>"
    , "        <common:elementaryFlowCategorization>"
    , attrElem "common:category" [("level", "0")] "Final waste flows"
    ]
        ++ [attrElem "common:category" [("level", "1")] s | Just s <- [sub], not (T.null s)]
        ++ [ "        </common:elementaryFlowCategorization>"
           , "      </classificationInformation>"
           ]
compartmentBlock (Just (Compartment medium sub)) =
    [ "      <classificationInformation>"
    , "        <common:elementaryFlowCategorization>"
    , attrElem "common:category" [("level", "0")] level0
    , attrElem "common:category" [("level", "1")] level1
    ]
        ++ level2
        ++ [ "        </common:elementaryFlowCategorization>"
           , "      </classificationInformation>"
           ]
  where
    m = mediumText medium
    isResource = medium == NaturalResource
    level0 = if isResource then "Resources" else "Emissions"
    level1
        | isResource = "Resources"
        -- Noise is emitted to no medium; openLCA's name for it reads back as itself.
        | medium == Immaterial = "Immaterial emission"
        | otherwise = "Emissions to " <> m
    level2 = case sub of
        Nothing -> []
        Just s
            | T.null s -> []
            | isResource -> [attrElem "common:category" [("level", "2")] ("Resources " <> s)]
            | medium == Immaterial -> [attrElem "common:category" [("level", "2")] (level1 <> ", " <> s)]
            | otherwise -> [attrElem "common:category" [("level", "2")] ("Emissions to " <> m <> ", " <> s)]

--------------------------------------------------------------------------------
-- FlowProperty XML  (one per unit; shares the unit's UUID)
--------------------------------------------------------------------------------

flowPropertyXML :: Unit -> [Text]
flowPropertyXML u =
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
    , "<flowPropertyDataSet xmlns=\"http://lca.jrc.it/ILCD/FlowProperty\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" version=\"" <> formatVersion <> "\">"
    , "  <flowPropertiesInformation>"
    , "    <dataSetInformation>"
    , elem' "common:UUID" (uuidText (unitId u))
    , attrElem "common:name" [("xml:lang", "en")] (unitName u)
    , "    </dataSetInformation>"
    , "    <quantitativeReference>"
    , attrOnly "referenceToReferenceUnitGroup" [("refObjectId", uuidText (unitId u)), ("type", "unit group data set")]
    , "    </quantitativeReference>"
    , "  </flowPropertiesInformation>"
    , "</flowPropertyDataSet>"
    ]

--------------------------------------------------------------------------------
-- UnitGroup XML  (one per unit; shares the unit's UUID; single reference unit)
--------------------------------------------------------------------------------

unitGroupXML :: Unit -> [Text]
unitGroupXML u =
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
    , "<unitGroupDataSet xmlns=\"http://lca.jrc.it/ILCD/UnitGroup\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" version=\"" <> formatVersion <> "\">"
    , "  <unitGroupInformation>"
    , "    <dataSetInformation>"
    , elem' "common:UUID" (uuidText (unitId u))
    , attrElem "common:name" [("xml:lang", "en")] (unitName u)
    , "    </dataSetInformation>"
    , "    <quantitativeReference>"
    , elem' "referenceToReferenceUnit" "0"
    , "    </quantitativeReference>"
    , "  </unitGroupInformation>"
    , "  <units>"
    , "    <unit dataSetInternalID=\"0\">"
    , elem' "name" (unitName u)
    , elem' "meanValue" "1"
    , "    </unit>"
    , "  </units>"
    , "</unitGroupDataSet>"
    ]

--------------------------------------------------------------------------------
-- XML primitives
--------------------------------------------------------------------------------

-- | Join the rendered lines with newlines and a trailing newline.
renderLines :: [Text] -> Text
renderLines = (<> "\n") . T.intercalate "\n"
{-# INLINE renderLines #-}

-- | @<tag>escaped-text</tag>@ on one indented line.
elem' :: Text -> Text -> Text
elem' tag txt = "      <" <> tag <> ">" <> escapeXml txt <> "</" <> tag <> ">"

-- | @<tag a=\"v\" ...>escaped</tag>@ on one indented line.
attrElem :: Text -> [(Text, Text)] -> Text -> Text
attrElem tag attrs txt =
    "      <" <> tag <> attrsText attrs <> ">" <> escapeXml txt <> "</" <> tag <> ">"

-- | Self-closing @<tag a=\"v\" .../>@.
attrOnly :: Text -> [(Text, Text)] -> Text
attrOnly tag attrs = "      <" <> tag <> attrsText attrs <> "/>"

-- | Open-only @<tag a=\"v\" ...>@ (caller emits the close).
attrOnlyOpen :: Text -> [(Text, Text)] -> Text
attrOnlyOpen tag attrs = "        <" <> tag <> attrsText attrs <> ">"

attrsText :: [(Text, Text)] -> Text
attrsText = T.concat . map (\(k, v) -> " " <> k <> "=\"" <> escapeXmlAttr v <> "\"")

--------------------------------------------------------------------------------
-- UUID rendering
--------------------------------------------------------------------------------

uuidText :: UUID -> Text
uuidText = UUID.toText

uuidStr :: UUID -> FilePath
uuidStr = UUID.toString
