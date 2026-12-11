{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | EcoSpold1 export writer – the canonical re-emitter for "EcoSpold.Parser1".

Serializes a 'Database' / 'SimpleDatabase' back to the EcoSpold1 XML format
(Ecoinvent 2.x, @http://www.EcoInvent.org/EcoSpold01@). The output is
__canonical and deterministic__:

  * activities are emitted in a stable order (sorted by @(activityName,
    location)@), each in its own @\<dataset\>@ inside one @\<ecoSpold\>@;
  * dataset numbers are assigned sequentially (1-based) in that order, and
    exchange numbers follow the convention EcoSpold1 exports use, which the
    parser reads as a flow's identity: a number names a flow for the whole
    export, not a position in one dataset. A reference product carries its own
    dataset's number, a coproduct of a block kept whole a number of its own in
    that block, a linked technosphere input carries its supplier's (one
    bought from a database it depends on, a number no dataset of the file
    has), and every other exchange carries a number assigned once per
    distinct flow.
    That makes the writer's output __self-stable for every exchange except a
    linked technosphere input__: reference products, co-products, biosphere
    exchanges and /unlinked/ inputs all reproduce the same flow UUIDs on
    a write→parse→write cycle, and one substance stays one flow across the
    re-imported export. A waste exchange is the one row that changes axis by
    design: EcoSpold1 has no third flow class, so it is written as the
    technosphere or biosphere row the mapping below names, and it is that shape
    which is stable from then on. This is fixed-point stability of the writer's own
    canonical form, __not__ reproduction of the UUIDs of an arbitrary parsed
    source file – that source carried its own numbering, which the writer does
    not preserve;
  * a /linked/ technosphere input is the one exception. Its @number@ attribute
    carries the /supplier's/ dataset number (so the loader can re-link it by
    'techActivityLinkId'); but 'SimpleDatabase' has no field for that link, so a
    bare re-parse drops it and the next write falls back to the positional
    index. Byte-stability of a linked input therefore relies on the full
    loader re-resolving the link (by supplier name/location) rather than on a
    direct 'SimpleDatabase' round-trip. The semantic round-trip – amount,
    role, unit, and the flow name of every exchange but a reference product
    and an input bought inside the file, which say their dataset's name
    ('datasetNames'), and an input bought from a database it depends on, which
    says its supplier's activity name – is preserved either way;
  * exchange numbers come from the flow, not from the position in the dataset;
  * attributes appear in a fixed order, classification maps are sorted by
    key, numbers use a fixed textual form, and there is no insignificant
    whitespace beyond a single newline between top-level lines;
  * the @timestamp@ is the activity's own creation date, or the export day
    'WriterOptions' pins for an undated dataset, and the @generator@ is always
    "VoLCA", so a write→parse→write round-trip with the same options is
    byte-stable.

The mapping mirrors 'EcoSpold.Parser1.buildExchange' exactly:

  * 'ReferenceProduct' / 'ReferenceInput' → @\<outputGroup\>0\</outputGroup\>@
  * 'Coproduct'                          → @\<outputGroup\>2\</outputGroup\>@
  * 'AvoidedProduct'                     → @\<inputGroup\>5\</inputGroup\>@,
    amount negated (a substitution re-parses to a negative input, the same
    matrix entry)
  * technosphere 'Input'                 → @\<inputGroup\>5\</inputGroup\>@
    (parser treats any non-empty inputGroup as a tech input)
  * biosphere 'Resource'                 → @\<inputGroup\>4\</inputGroup\>@
  * biosphere 'Emission'                 → @\<outputGroup\>4\</outputGroup\>@
  * waste input  (waIsInput=True)        → @\<inputGroup\>5\</inputGroup\>@,
    written as a technosphere input, carrying its supplier's dataset number
    when the treatment it names is exported too
  * waste output, unlinked                → @\<outputGroup\>4\</outputGroup\>@,
    category=@"waste"@, written as a biosphere emission
  * waste output naming a treatment       → rejected by
    'checkEcoSpold1Exportable'

One rule shapes those three: EcoSpold1 can name a supplier only from an
input's @number@ attribute. A waste input is therefore the only waste row the
format can carry with its link intact, and an output that names a treatment
has to be refused rather than written with the link dropped. An output that
names none is what a final waste flow is, and the parser reads it back as the
elementary flow of medium 'Waste' that it is.

A block of several products kept whole is one dataset: its reference product
in group 0 and each coproduct in group 2, each line named after its product,
the @referenceFunction@ after the activity. When its products are weighed, by
the prices they state and failing that by the shares they declare, the dataset
ends with one @\<allocation\>@ per product over every line they share, at its
share scaled to 100, and one giving each product the whole of its own line;
stated prices make the key economic (@allocationMethod="1"@). A block nothing
weighs is written without keys, and an input buying one of its coproducts is
refused: read back, the block states no share and answers no such input. Keys
address lines by number, so one flow stated on several lines of a dataset is
written as one line of their total, and a dataset with keys whose lines still
share a number is refused.

The SimaPro writer partitions on the link alone, so it sends an /unlinked/
waste input to its own final-waste section, where this writer sends it to the
technosphere. The matrix agrees with this one: an unlinked input is a demand
of +1 still waiting for a supplier, and a technosphere input keeps it.

Flow names, categories, CAS numbers and units are not stored on the
'Exchange'; they live on the flow / unit tables and are resolved by UUID.
A biosphere flow's @category@ / @subCategory@ come from its 'Compartment';
a product, and an input bought from a dataset of the file, carry the category
of the activity making it ('exchangeAttrs'), other technosphere lines none,
and a waste flow borrows whichever of the two shapes its row was
written in.
-}
module EcoSpold.Writer1 (
    -- * Options
    WriterOptions (..),
    canonicalWriterOptions,

    -- * Writers
    writeSimpleDatabase,
    writeSimpleDatabaseChunks,

    -- * Export boundary check
    checkEcoSpold1Exportable,

    -- * What the format makes the export say
    renamedProducts,
    blockWarnings,

    -- * A dataset as the file writes it (exported for testing)
    Written1 (..),
    writtenDatasets,

    -- * Pure helpers (exported for testing)
    escapeXmlAttr,
    formatAmount,
) where

import Amount (readAmount)
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (lefts)
import Data.Indexing (groupInOrder)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Data.UUID as UUID
import Database.Allocation (KeyBasis (..), blockBasis, isCoproduct, producerKeyOf, sharesOverridden)
import Database.CrossLinking (normalizeText)
import Database.ExportDocumentation (commented, commentedNote, inComment)
import Database.ExportNote (ExportNote (..), NoteLevel (..), changed, itemized)
import Database.ExportSupplier (Dependencies, Elsewhere (..), Maker (..), Reader (..), Suppliers (..), madeAt, makerOf, noDependencies)
import EcoSpold.Allocation1 (Allocation1 (..))
import EcoSpold.Common (MadeUpDates (..), Period (..), joinParts, madeUpText, placeOfCode, showFFloatTrim, statedPeriod, unstated, writtenLocation)
import Types
import UnitConversion (UnitConfig, defaultUnitConfig)

-- ----------------------------------------------------------------------------
-- Options
-- ----------------------------------------------------------------------------

{- | What the output depends on beyond the database itself. Given the same
options, a round-trip is byte-stable: write on one day and the second write
reproduces the first exactly.
-}
data WriterOptions = WriterOptions
    { woExportDay :: Day
    {- ^ The day of the export. A dataset stating no date of its own is written
    with it, since a reader such as Brightway's needs a timestamp and a period
    of validity on every dataset.
    -}
    , woDependencies :: Dependencies
    {- ^ The suppliers its inputs buy from the databases it depends on, each
    such input written under its supplier's name, place and unit.
    -}
    , woUnits :: UnitConfig
    -- ^ What each unit is worth, to compare the prices weighing the products of a block.
    , woRelease :: Maybe Release
    -- ^ The release the database is, which every dataset cites as its source.
    , woLicence :: Licence
    -- ^ What its publisher allows, which says whether the data is under copyright.
    }
    deriving (Eq, Show)

-- | The options of a database depending on none, of no declared release and no stated licence.
canonicalWriterOptions :: Day -> WriterOptions
canonicalWriterOptions day = WriterOptions day noDependencies defaultUnitConfig Nothing LicenceUnstated

-- ----------------------------------------------------------------------------
-- Top-level writers
-- ----------------------------------------------------------------------------

{- | Serialize a 'SimpleDatabase'. Flow / unit names are resolved from its
tables. Runs 'checkEcoSpold1Exportable' first and returns its 'Left' on a
database the format cannot represent faithfully, so an unguarded caller can
never silently emit a lossy or role-flipped file.

The whole file as one value. A caller that sends it somewhere wants
'writeSimpleDatabaseChunks' instead.
-}
writeSimpleDatabase :: WriterOptions -> SimpleDatabase -> Either Text Text
writeSimpleDatabase opts = fmap T.concat . writeSimpleDatabaseChunks opts

{- | The same file as the pieces it can be sent in: the opening envelope, then
one chunk per dataset, then the closing tag. @'T.concat'@ of them is what
'writeSimpleDatabase' answers, to the byte.

The pieces matter because this format has no directory to break a database up:
one archive of aggregated inventories runs to several gigabytes of XML. Held as
one value it is copied twice more before it reaches the socket, and the chunked
transfer encoding writes a single chunk's length in eight hexadecimal digits, so
a body past four gibibytes announces its length modulo 2^32 and the reader finds
XML where the next chunk header belongs. A dataset is about a megabyte, which
answers both.

The list is produced lazily, so a caller that consumes it as it goes holds one
dataset rather than the file.
-}
writeSimpleDatabaseChunks :: WriterOptions -> SimpleDatabase -> Either Text [Text]
writeSimpleDatabaseChunks opts sdb = do
    checkEcoSpold1Exportable opts sdb
    pure (activityChunks opts (prepared opts sdb))

{- | What the writer and its guard both work from: the datasets in the order
they are numbered in, and the tables resolving their lines.
-}
data Prepared = Prepared !Resolvers ![((UUID, UUID), Activity)]

prepared :: WriterOptions -> SimpleDatabase -> Prepared
prepared opts sdb =
    Prepared
        Resolvers
            { rTech = techs
            , rBio = sdbBioFlows sdb
            , rWaste = sdbWasteFlows sdb
            , rUnits = sdbUnits sdb
            , rSupplierNumbers = suppliers
            , rFlowNumbers = flowNumberIndex said (1 + foldr max 0 suppliers) ordered
            , rDatasetNames = datasetNames techs ordered <> M.fromList (supplierNames deps sdb)
            , rCategories = categoryIndex ordered
            , rUnitConfig = woUnits opts
            }
        ordered
  where
    deps = woDependencies opts
    techs = sdbTechFlows sdb
    activities = placedAtMakers deps sdb
    -- Stable, content-derived order so dataset numbers (and thus flow UUIDs)
    -- are reproducible regardless of the source Map's ordering.
    ordered = orderedActivities techs activities
    -- What the file says of a flow, the unit of the line included, as the parser hashes it.
    said :: Exchange -> (FlowFields, Text)
    said ex = (flowFieldsIn techs (sdbBioFlows sdb) (sdbWasteFlows sdb) ex, maybe "" unitName (M.lookup (exchangeUnitId ex) (sdbUnits sdb)))
    suppliers :: M.Map (UUID, UUID) Int
    suppliers = supplierNumberIndex ordered

-- | A line a database it depends on supplies.
data BoughtLine = BoughtLine
    { blRow :: !(UUID, UUID)
    , blPosition :: !Int
    -- ^ Its place among the row's exchanges.
    , blActivity :: !Activity
    , blExchange :: !Exchange
    , blSupplier :: !Elsewhere
    }

-- | Each line a database it depends on supplies.
dependencyLines :: Dependencies -> SimpleDatabase -> [BoughtLine]
dependencyLines deps sdb =
    [ BoughtLine row position act ex e
    | (row, act) <- M.toList (sdbActivities sdb)
    , (position, ex) <- zip [0 ..] (exchanges act)
    , InDependency e <- [maker row (position, ex)]
    ]
  where
    maker = makerOf (Suppliers FollowsFlows deps sdb)

-- | The activity name each supplier in a database it depends on is written under, by supplier row.
supplierNames :: Dependencies -> SimpleDatabase -> [((UUID, UUID), Text)]
supplierNames deps sdb = [(supplier, elActivity (blSupplier l)) | l <- dependencyLines deps sdb, Just supplier <- [suppliedBy (blExchange l)]]

{- | Each input linked to a dataset of the file, placed where that dataset
makes its product.

A reader holding the whole file links the input by its @number@. One holding a
dataset alone, beside the database it was taken from, links it by name and
location, the name being its maker's dataset name ('datasetNames'), that is its
activity's. An input that states no location takes any maker of that name:
the Italian tap water comes back as the Dutch one. Each country's tap water is
its own product in a file read from this format, so this holds whether the file
makes the product once or several times. An input that states a place other
than its maker's is placed at its maker's, since that is the link the database
scores. An input bought from a database it depends on is placed where its
supplier is, for a reader holding that database beside the file.
-}
placedAtMakers :: Dependencies -> SimpleDatabase -> ActivityMap
placedAtMakers deps sdb = M.mapWithKey place (sdbActivities sdb)
  where
    maker = makerOf (Suppliers FollowsFlows deps sdb)
    place key act = act{activityLines = packExchanges (zipWith (placed key) [0 ..] (exchanges act))}
    placed key i ex@TechnosphereExchange{} = case maker key (i, ex) of
        SoleMaker m -> ex{techLocation = readExchangeLocation (madeAt m)}
        OneOfMakers m -> ex{techLocation = readExchangeLocation (madeAt m)}
        InDependency e -> ex{techLocation = readExchangeLocation (elLocation e)}
        _ -> ex
    placed _ _ ex = ex

{- | Serialize the database's activities against the flow / unit tables that
resolve their exchange UUIDs, one chunk per dataset between the envelope's two
halves. Internal: it does no export-boundary checking, so it is reached only
through 'writeSimpleDatabaseChunks', which runs 'checkEcoSpold1Exportable'
first. Not exported, so no caller can bypass the guard.
-}
activityChunks :: WriterOptions -> Prepared -> [Text]
activityChunks opts (Prepared res ordered) =
    T.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        ]
        : zipWith dataset [1 ..] ordered
        ++ [T.unlines ["</ecoSpold>"]]
  where
    dataset :: Int -> ((UUID, UUID), Activity) -> Text
    dataset num row = T.unlines (datasetLines opts res num row)

{- | The name each dataset's reference exchange, and every input buying its
reference product, is written under, by its row key.

EcoSpold 1 gives a dataset making one product a single name: its
@referenceFunction@, its reference exchange and every input buying from it say
the same words, and a reader linking by name, as Brightway's does, matches an
input on them. It is the activity's name, which tells the activities of a file
apart where their products need not: one file can make one yarn by three
spinning processes, each its own activity. Activities sharing a name at one
place are the datasets of one allocated activity, one per coproduct, and they
are named after their coproduct and that activity, "biogas, from treatment of
biowaste": the coproduct tells them apart within the activity, the activity
tells them apart from another making the same coproduct at that place, and a
reader tells activities apart by name and place.

A dataset making several products names each product line after its product,
and its @referenceFunction@ after the activity ('referenceFunctionName'): the
products are what its buyers name, a reader linking each to the product line of
that name, and the activity's name is what is left to tell it by.
-}
datasetNames :: TechFlowDB -> [((UUID, UUID), Activity)] -> M.Map (UUID, UUID) Text
datasetNames techs ordered = M.fromList [(key, named key act) | (key, act) <- ordered]
  where
    place act = (activityName act, activityLocation act)
    shared = M.keysSet (M.filter (> (1 :: Int)) (M.fromListWith (+) [(place act, 1) | (_, act) <- ordered]))
    named (_, productId) act
        | makesCoproducts act = productName
        | S.member (place act) shared && productName `notElem` ["", activityName act] && not (T.null (activityName act)) = productName <> ", from " <> activityName act
        | S.member (place act) shared = productName
        | otherwise = activityName act
      where
        productName = maybe (activityName act) tfName (M.lookup productId techs)

-- | The @referenceFunction@ name of a dataset: its activity's where it makes several products, else the name its buyers say.
referenceFunctionName :: Resolvers -> (UUID, UUID) -> Activity -> Text
referenceFunctionName res = referenceNameIn (rDatasetNames res)

-- | 'referenceFunctionName', from the names each dataset is written under ('datasetNames').
referenceNameIn :: M.Map (UUID, UUID) Text -> (UUID, UUID) -> Activity -> Text
referenceNameIn names key act
    | makesCoproducts act = activityName act
    | otherwise = M.findWithDefault (activityName act) key names

{- | The datasets written under the name and place of another, which a reader,
telling datasets apart by them, reads back as one: said once, with the first
datasets it concerns. Read from the names alone, so the datasets themselves
are not held for it ('blockWarnings').
-}
repeatedNames :: SimpleDatabase -> [ExportNote]
repeatedNames sdb = case clashing of
    [] -> []
    _ -> [itemized Changed ("EcoSpold 1: " <> T.pack (show (length clashing)) <> " datasets share their name and place with another, so a reader, which tells datasets apart by them, reads them back as one:") clashing]
  where
    ordered = orderedActivities (sdbTechFlows sdb) (sdbActivities sdb)
    names = datasetNames (sdbTechFlows sdb) ordered
    identity (key, act) = (referenceNameIn names key act, writtenLocation (activityLocation act))
    repeated = M.keysSet (M.filter (> (1 :: Int)) (M.fromListWith (+) [(identity row, 1) | row <- ordered]))
    clashing = [name <> " @ " <> place <> " (" <> activityName act <> ")" | row@(_, act) <- ordered, let (name, place) = identity row, S.member (name, place) repeated]

-- | Whether a dataset makes a product beside its reference.
makesCoproducts :: Activity -> Bool
makesCoproducts act = any isCoproduct (nonPlainExchanges act)

{- | What writing one name per dataset costs, said once with the first case:
the products written under their dataset's name ('datasetNames'), which a
database read beside the file does not know them by.
-}
renamedProducts :: SimpleDatabase -> [ExportNote]
renamedProducts sdb = map changed (products renamed)
  where
    products = \case
        [] -> []
        [(productName, name)] -> ["EcoSpold 1 gives a dataset one name: the product \"" <> productName <> "\" is written under its dataset's name, \"" <> name <> "\"."]
        all'@((productName, name) : _) ->
            [ "EcoSpold 1 gives a dataset one name: "
                <> T.pack (show (length all'))
                <> " products are written under their dataset's name, \""
                <> productName
                <> "\" as \""
                <> name
                <> "\" first."
            ]
    ordered = orderedActivities (sdbTechFlows sdb) (sdbActivities sdb)
    names = datasetNames (sdbTechFlows sdb) ordered
    renamed =
        [ (tfName flow, name)
        | (key@(_, productId), _) <- ordered
        , Just name <- [M.lookup key names]
        , Just flow <- [M.lookup productId (sdbTechFlows sdb)]
        , tfName flow /= name
        ]

-- | How many datasets a warning concerns, and the first ten of them, the latest first.
data Tally = Tally !Int ![Text]

-- | One kind of note the datasets as written can call for: its level, its sentence, and what each dataset gives it to name.
data NoteKind = NoteKind
    { nkLevel :: !NoteLevel
    , nkSentence :: !Text
    , nkNames :: Written1 -> Maybe Text
    }

tally :: Tally -> Maybe Text -> Tally
tally t Nothing = t
tally (Tally n named) (Just name)
    | n < 10 = name `seq` Tally (n + 1) (name : named)
    | otherwise = Tally (n + 1) named

{- | What writing the datasets of several products, and merging repeated
lines, costs the export: each kind once, with the first datasets it concerns.

The datasets are read in one pass, each let go once every kind has read it.
A dataset as written holds every line of its activity, unpacked, so a list of
them kept for a second pass holds the whole database several times over,
before the first byte of the file is sent.
-}
blockWarnings :: WriterOptions -> SimpleDatabase -> [ExportNote]
blockWarnings opts sdb = catMaybes (zipWith counted kinds (foldl' readOne (map (const (Tally 0 [])) kinds) (writtenDatasets opts sdb))) ++ repeatedNames sdb ++ commentedNote (c1Held . commentOf) sdb
  where
    readOne :: [Tally] -> Written1 -> [Tally]
    readOne tallies w = forced (zipWith (\kind t -> tally t (nkNames kind w)) kinds tallies)

    -- Every tally taken now, so none is left holding the dataset for later.
    forced :: [Tally] -> [Tally]
    forced tallies = foldr seq () tallies `seq` tallies

    counted :: NoteKind -> Tally -> Maybe ExportNote
    counted _ (Tally 0 _) = Nothing
    counted kind (Tally n named) = Just (ExportNote (nkLevel kind) ("EcoSpold 1: " <> T.pack (show n) <> " " <> nkSentence kind) (reverse named) n)

    naming :: Bool -> Text -> Maybe Text
    naming concerned name = if concerned then Just name else Nothing

    -- Refused where a reader checking the schema rejects the file; Changed where the file says less, or otherwise.
    kinds :: [NoteKind]
    kinds =
        [ NoteKind Changed "datasets of several products are written without allocation keys, which leaves a reader nothing to divide them by:" (\w -> case w1Division w of Unkeyed why -> Just (nameOf w <> ": " <> why); SingleProduct -> Nothing; Keyed _ _ -> Nothing)
        , NoteKind Changed "datasets of several products are divided by the prices their products state, not by the shares they declare, which the format has no place for:" (\w -> case w1Division w of Keyed FromPrices shares -> naming (sharesOverridden shares (products w)) (nameOf w); Keyed FromShares _ -> Nothing; Keyed (SharesOverPrices _) _ -> Nothing; SingleProduct -> Nothing; Unkeyed _ -> Nothing)
        , NoteKind Changed "datasets of several products are divided by the shares their products declare, since their prices cannot weigh them:" (\w -> case w1Division w of Keyed (SharesOverPrices why) _ -> Just (nameOf w <> ": " <> why); Keyed FromPrices _ -> Nothing; Keyed FromShares _ -> Nothing; SingleProduct -> Nothing; Unkeyed _ -> Nothing)
        , NoteKind Changed "datasets declare shares adding up to other than 100 %, written scaled to 100 %:" (\w -> let total = sum (map dsPercent (declared w)) in naming (byShares w && abs (total - 100) > 0.01) (nameOf w <> " (" <> T.pack (show total) <> " %)"))
        , NoteKind Changed "datasets have a share formula, which the format has no place for, and are written at the share's value:" (\w -> naming (byShares w && any (isJust . dsFormula) (declared w)) (nameOf w))
        , NoteKind Changed "datasets state one flow on several lines, written as one line of their total, the comment of the first kept:" (\w -> naming (length (w1Lines w) < length (exchanges (w1Activity w))) (nameOf w))
        , NoteKind Changed "datasets state one flow on several lines of different distributions, written as one line of fixed amount:" (\w -> naming (w1SpreadsDropped w) (nameOf w))
        , NoteKind Refused "datasets name a place longer than the 7 characters the schema gives a location, written whole, so a reader that checks it, such as Brightway's, refuses the whole file:" (\w -> listed w (tooLong w))
        , NoteKind Refused "datasets hold a name or category longer than the 255 characters the schema allows, or a unit longer than its 20, so a reader that checks it, such as Brightway's, refuses the whole file:" (\w -> listed w (overLong w))
        , NoteKind Changed ("datasets leave out documentation the schema has no room for, a text holding " <> T.show textRoom <> " characters at most:") (\w -> listed w (map docLabel (c1LeftOut (commentOf (w1Activity w)))))
        , NoteKind Changed "datasets carry a CAS number the schema refuses, which is left out:" (\w -> listed w (refusedCAS w))
        , NoteKind Changed "datasets name a place spelt as the code the format writes for another, so it reads back as that other place:" (\w -> listed w (nubOrd (filter (\place -> placeOfCode place /= place) (placesOf w))))
        , NoteKind Refused "datasets give one number to lines of one flow kept apart, which the schema refuses, so a reader that checks it, such as Brightway's, refuses the whole file:" (\w -> let numbers = map fst (w1Lines w) in naming (length (nubOrd numbers) < length numbers) (nameOf w))
        ]

    -- A dataset named with what it holds that concerns this kind, if anything does.
    listed :: Written1 -> [Text] -> Maybe Text
    listed w found = naming (not (null found)) (nameOf w <> ": " <> T.intercalate ", " found)

    tooLong :: Written1 -> [Text]
    tooLong w = nubOrd [place | place <- placesOf w, T.length (writtenLocation place) > 7]

    overLong :: Written1 -> [Text]
    overLong w = nubOrd ([v | v <- names, T.length v > 255] ++ [u | u <- units, T.length u > 20])
      where
        act = w1Activity w
        filing = filingOf act
        fields = [flowFieldsIn (sdbTechFlows sdb) (sdbBioFlows sdb) (sdbWasteFlows sdb) ex | (_, ex) <- w1Lines w]
        names = w1Name w : filingCategory filing : filingSubCategory filing : concat [[name, cat, sub] | FlowFields name cat sub _ <- fields]
        units = activityUnit act : [unitNameFor (sdbUnits sdb) (exchangeUnitId ex) | (_, ex) <- w1Lines w]

    -- A 0 says the substance has none, which leaving it out keeps.
    refusedCAS :: Written1 -> [Text]
    refusedCAS w = nubOrd [cas | (_, ex) <- w1Lines w, Just cas <- [statedCAS ex], T.strip cas `notElem` ["", "0"], isNothing (casNumber cas)]

    statedCAS :: Exchange -> Maybe Text
    statedCAS = \case
        TechnosphereExchange{techFlowId = fid} -> M.lookup fid (sdbTechFlows sdb) >>= tfCAS
        BiosphereExchange{bioFlowId = fid} -> M.lookup fid (sdbBioFlows sdb) >>= bfCAS
        WasteExchange{waFlowId = fid} -> M.lookup fid (sdbWasteFlows sdb) >>= wfCAS

    placesOf :: Written1 -> [Text]
    placesOf w = activityLocation (w1Activity w) : map (exchangeLocation . snd) (w1Lines w)

    byShares :: Written1 -> Bool
    byShares w = case w1Division w of
        Keyed basis _ -> fromShares basis
        SingleProduct -> False
        Unkeyed _ -> False

    fromShares :: KeyBasis -> Bool
    fromShares = \case
        FromPrices -> False
        FromShares -> True
        SharesOverPrices _ -> True

    nameOf :: Written1 -> Text
    nameOf = activityName . w1Activity

    declared :: Written1 -> [DeclaredShare]
    declared w = mapMaybe exchangeDeclaredShare (products w)

    products :: Written1 -> [Exchange]
    products w = filter exchangeIsProductOutput (exchanges (w1Activity w))

{- | Canonical export order: sorted by the name each dataset is written under
('datasetNames') and its location, so dataset numbers (and thus flow UUIDs)
are reproducible regardless of the source Map's ordering, and come out the
same once the file is read back under those names. Each activity is paired with the stored activity UUID – the first
component of its 'sdbActivities' key – that a technosphere input's
'techActivityLinkId' points at. Shared by the writer and
'checkEcoSpold1Exportable'.
-}
orderedActivities :: TechFlowDB -> ActivityMap -> [((UUID, UUID), Activity)]
orderedActivities techs activities = sortOn (\(key, a) -> (M.findWithDefault (activityName a) key names, activityLocation a)) rows
  where
    rows = M.toList activities
    names = datasetNames techs rows

{- | Map each exported row to the dataset number it is assigned in canonical
order. A technosphere input names its supplier by the pair 'techActivityLinkId'
plus 'techFlowId' – the supplier row's 'sdbActivities' key – and the parser reads
the input's @number@ attribute back as that supplier dataset number
('EcoSpold.Parser1.closeExchange'). Keying by the stored UUIDs rather than
re-deriving them lets a link resolve whatever namespace the source format minted
them in.

The key is the whole pair because an allocated activity is exported as one
dataset per coproduct, each with its own number. Keying on the activity UUID
alone kept one of them and gave every link to that supplier the number of an
arbitrary coproduct, which the parser then read back as a link to the wrong
product.

A coproduct of a block kept whole is a supplier too, under the pair of the
block's activity and its own flow ('producerKeyOf'). It gets a number of its own
after the datasets', which its line in the block carries and its buyers quote:
two blocks making one product are two suppliers of it, as two datasets making
one reference product are, and a buyer of one must read back linked to that one.
-}
supplierNumberIndex :: [((UUID, UUID), Activity)] -> M.Map (UUID, UUID) Int
supplierNumberIndex ordered =
    M.fromList (zip (map fst ordered <> coproducts) [1 ..])
  where
    coproducts :: [(UUID, UUID)]
    coproducts = [(activity, exchangeFlowId ex) | ((activity, _), act) <- ordered, ex <- exchanges act, isCoproduct ex]

{- | The category and sub-category a supplier's lines say, under the pairs of
'supplierNumberIndex': a dataset's own, and its block's for a coproduct of a
block kept whole. The key is the whole pair because each process of an
allocated activity keeps the category of its own product.
-}
categoryIndex :: [((UUID, UUID), Activity)] -> M.Map (UUID, UUID) Filing
categoryIndex ordered =
    M.fromList (coproducts <> [(row, filingOf act) | (row, act) <- ordered])
  where
    coproducts = [((activity, exchangeFlowId ex), filingOf act) | ((activity, _), act) <- ordered, ex <- exchanges act, isCoproduct ex]

{- | Map each flow that is not a reference product to the number the export
gives it, once, across every dataset that carries it.

EcoSpold1 numbers a flow for the whole export, not for the dataset it appears
in, and the parser reads that number as part of the flow's identity. Numbering
by position instead would re-import one substance as one flow per position it
happens to occupy, which is exactly the splintering the parser stopped doing.

Numbers start at the first one no supplier carries ('supplierNumberIndex'):
the suppliers' numbers are what a product line and a linked input carry.

The flows are numbered in the order of what the file says of them, their
identifier only breaking a tie. The parser makes a flow's identifier from its
number, so an order by identifier would number the flows of the file read back
otherwise, and writing it again would not give the same file.
-}
flowNumberIndex :: forall said. (Ord said) => (Exchange -> said) -> Int -> [((UUID, UUID), Activity)] -> M.Map UUID Int
flowNumberIndex fieldsOf first ordered =
    M.fromList (zip (map snd (S.toAscList flows)) [first ..])
  where
    flows :: S.Set (said, UUID)
    flows =
        S.fromList
            [ (fields, flow)
            | (flow, fields) <-
                M.toList $
                    M.fromListWith
                        min
                        [ (exchangeFlowId ex, fieldsOf ex)
                        | (_, act) <- ordered
                        , ex <- exchanges act
                        , not (exchangeIsReference ex)
                        ]
            ]

{- | Guard an EcoSpold1 export against data the writer cannot faithfully
re-encode. Each check reports its first offender and fails loudly rather than
emit silently wrong data:

  * __Dangling supplier links.__ The format names a supplier from a
    technosphere input's @number@ attribute, which the parser reads as the
    supplier's dataset number. The writer can only re-emit that number when the
    supplier row the link names – the (activity, product) pair – is itself being
    exported (present in 'supplierNumberIndex'). A linked input naming a pair
    absent from the database would otherwise force a positional index the parser
    would misread as a different supplier.

  * __Reference inputs.__ EcoSpold1 has no marker for a reference /input/, so
    the writer would emit @outputGroup 0@ and the parser would read it back as
    a reference product – a direction flip.

  * __Waste outputs naming a treatment.__ The format names a supplier only
    from an input's @number@ attribute, so the link of a waste /output/ cannot
    be written. Emitting the row anyway would re-import it as waste nothing
    treats, silently deleting the treatment it named.

  * __Waste-marker collision.__ A biosphere flow whose compartment name is
    @"Final waste flows"@ would re-import under compartment @"waste"@, because
    the parser reads that category as the marker of a final waste flow – a
    silent change of the compartment a method characterizes it under. Rejected.

  * __Missing flows / units.__ An exchange whose flow or unit is absent from
    the tables would be written with a blank name and re-parse as a different
    (or @UNKNOWN@) entity.

  * __Non-finite amounts.__ @NaN@/@Infinity@ have no parseable literal.

  * __Non-round-tripping amounts.__ A defensive check that the written decimal
    re-parses to the same 'Double' through 'Amount.readAmount' (the importer's
    correctly-rounded reader). Every finite amount round-trips, so this guards
    the formatter↔reader contract against future drift.

  * __Suppliers in a database it depends on.__ Such an input is written under
    its supplier's name, place and unit, for a reader holding that database
    beside the file to link it there. It cannot be when the supplier states no
    place, shares its activity name and place with another product of its database,
    or makes its product in a unit the line is not in; nor when a dataset of
    the file has its name, since readers link an input inside the file first.
    A waste sent to a treatment of that database has no line naming it.

  * __Datasets of several products the format cannot tell apart.__ One with
    no reference or two, or making one product on two lines; one written with
    keys where two lines carry one number once repeated lines are merged
    ('Written1'), since an allocation key names a line by its number, a number
    names a flow, and a product's key leaves out the line carrying its own
    number; and one whose coproduct a dataset of the file makes under the
    same activity, since the two would take one number.

  * __Coproducts nothing answers once read back.__ An input buying a coproduct
    of a block kept whole quotes the number of the coproduct's line; a block
    written without allocation keys reads back stating no share, kept whole
    by nothing, and answers no such input.

Databases free of all of these pass unchanged.
-}
checkEcoSpold1Exportable :: WriterOptions -> SimpleDatabase -> Either Text ()
checkEcoSpold1Exportable opts db =
    case lefts [checkLinks, checkDependencies, checkSupplierNames, checkRefInputs, checkLinkedWasteOutputs, checkFlows, checkUnits, checkAmounts, checkAmountRoundTrip, checkProducts, checkNumbers, checkSuppliers] of
        [] -> Right ()
        violations -> Left (T.intercalate "\n\n" violations)
  where
    deps = woDependencies opts
    Prepared res ordered = prepared opts db
    written = zipWith (written1 res) [1 ..] ordered
    checkProducts =
        case [(activityName act, why) | (_, act) <- ordered, makesCoproducts act, Just why <- [productsUntold act]] of
            [] -> Right ()
            ((producer, why) : _) ->
                Left $
                    "EcoSpold1 export cannot write the products of \""
                        <> producer
                        <> "\": "
                        <> why
                        <> ", which the format cannot tell apart."
    productsUntold act
        | references /= 1 = Just (T.pack (show references) <> " of them are its reference")
        | length (nubOrd (map exchangeFlowId products)) < length products = Just "it makes one product on two lines"
        | otherwise = Nothing
      where
        products = filter exchangeIsProductOutput (nonPlainExchanges act)
        references = length (filter exchangeIsReference products)
    checkNumbers =
        case [(activityName (w1Activity w), n, names) | w <- written, not (null (w1Keys w)), (n, names@(_ :| _ : _)) <- M.toList (numberedNames res w)] of
            [] -> Right ()
            ((producer, n, names) : _) ->
                Left $
                    "EcoSpold1 export cannot write the allocation keys of \""
                        <> producer
                        <> "\": the lines "
                        <> T.intercalate " and " (map (\name -> "\"" <> name <> "\"") (NE.toList names))
                        <> " carry one number, "
                        <> T.pack (show n)
                        <> ", which the format reads as one flow, so a key cannot tell them apart."
    checkSuppliers =
        case [(activityName act, writtenName res key ex) | (key@(activity, _), act) <- ordered, ex <- exchanges act, isCoproduct ex, M.member (activity, exchangeFlowId ex) datasets] of
            [] -> Right ()
            ((producer, made) : _) ->
                Left $
                    "EcoSpold1 export cannot number the product \""
                        <> made
                        <> "\" of \""
                        <> producer
                        <> "\": a dataset of the file makes it under the same activity, and one number would name both."
    datasets = M.fromList ordered
    checkDependencies =
        case [(activityName (blActivity l), why) | l <- dependencyLines deps db, Just why <- [unwritable (blExchange l) (blSupplier l)]] of
            [] -> Right ()
            ((consumer, why) : _) ->
                Left $
                    "EcoSpold1 export cannot name the supplier of an input in \""
                        <> consumer
                        <> "\": "
                        <> why
                        <> ". EcoSpold 2 and openLCA point at the supplier itself."
    -- One supplier row written under two names would be one dataset for a reader and two for us.
    checkSupplierNames =
        case [supplier | (supplier, names) <- M.toList (M.fromListWith S.union [(supplier, S.singleton name) | (supplier, name) <- supplierNames deps db]), S.size names > 1] of
            [] -> Right ()
            ((act, _) : _) ->
                Left $
                    "EcoSpold1 export cannot name the supplier "
                        <> UUID.toText act
                        <> ": the databases it depends on give it more than one activity name."
    -- A reader links an input inside the file by the name its buyers say, or by the dataset's own.
    ownNames = S.fromList (map normalizeText (M.elems (datasetNames (sdbTechFlows db) ordered) <> [activityName act | (_, act) <- ordered, makesCoproducts act]))
    unwritable ex e = case ex of
        TechnosphereExchange{techUnitId = unit}
            | T.null (T.strip (elLocation e)) -> Just (supplier <> " states no location")
            | other : _ <- elNamesakes e -> Just (elDatabase e <> " also makes \"" <> other <> "\" at " <> elLocation e <> " under the name \"" <> elActivity e <> "\"")
            | S.member (normalizeText (elActivity e)) ownNames -> Just (supplier <> " has the name of a dataset of the file, which a reader links it to instead")
            | T.null (elUnit e) -> Just ("the unit " <> supplier <> " makes it in is not known")
            | unitNameFor (sdbUnits db) unit /= elUnit e -> Just ("it is in " <> unitNameFor (sdbUnits db) unit <> ", which does not convert to the " <> elUnit e <> " " <> supplier <> " makes it in")
            | otherwise -> Nothing
          where
            supplier = "its supplier \"" <> elActivity e <> "\" in " <> elDatabase e
        WasteExchange{} -> Just ("it sends a waste to \"" <> elActivity e <> "\" in " <> elDatabase e <> ", and the format names a treatment only among the datasets of its own file")
        BiosphereExchange{} -> Nothing
    checkLinks =
        case danglingLinks of
            [] -> Right ()
            ((consumer, why) : _) ->
                Left $
                    "EcoSpold1 export cannot encode the supplier link of an input in \""
                        <> consumer
                        <> "\": "
                        <> why
                        <> "."
    checkRefInputs =
        case refInputOffenders of
            [] -> Right ()
            (consumer : _) ->
                Left $
                    "EcoSpold1 export cannot encode a reference input (treatment process) in \""
                        <> consumer
                        <> "\": the format has no marker for it, so the writer would emit"
                        <> " outputGroup 0 and the parser would read it back as a reference"
                        <> " product – a direction flip from input to output."
    checkLinkedWasteOutputs =
        case linkedWasteOutputs of
            [] -> Right ()
            (producer : _) ->
                Left $
                    "EcoSpold1 export cannot encode the treatment named by a waste output in \""
                        <> producer
                        <> "\": the format names a supplier only from an input's number"
                        <> " attribute, so the writer would have to drop the link and the"
                        <> " parser would read the row back as waste nothing treats."
    checkFlows =
        case flowOffenders of
            [] -> Right ()
            (consumer : _) ->
                Left $
                    "EcoSpold1 export cannot represent activity \""
                        <> consumer
                        <> "\": an exchange references a flow absent from the database,"
                        <> " which would be written with a blank name."
    checkUnits =
        case unitOffenders of
            [] -> Right ()
            ((consumer, uid) : _) ->
                Left $
                    "EcoSpold1 export cannot represent activity \""
                        <> consumer
                        <> "\": an exchange references unit "
                        <> UUID.toText uid
                        <> ", absent from the registry (it would be written with a blank unit)."
    checkAmounts =
        case amountOffenders of
            [] -> Right ()
            ((consumer, amt) : _) ->
                Left $
                    "EcoSpold1 export cannot represent activity \""
                        <> consumer
                        <> "\": exchange amount "
                        <> T.pack (show amt)
                        <> " is not finite."
    checkAmountRoundTrip =
        case roundTripOffenders of
            [] -> Right ()
            ((consumer, amt) : _) ->
                Left $
                    "EcoSpold1 export cannot represent activity \""
                        <> consumer
                        <> "\": exchange amount "
                        <> T.pack (show amt)
                        <> " has no decimal form that re-parses to the same value."
    bought = S.fromList [(blRow l, blPosition l) | l <- dependencyLines deps db]
    danglingLinks =
        [ (activityName act, why)
        | (row, act) <- M.toList (sdbActivities db)
        , (position, ex) <- zip [0 :: Int ..] (exchanges act)
        , S.notMember (row, position) bought
        , Just supplier <- [suppliedBy ex]
        , Just why <- [unanswered supplier]
        ]
    unanswered :: (UUID, UUID) -> Maybe Text
    unanswered supplier@(link, flow) = case producerKeyOf (sdbActivities db) supplier of
        Nothing
            | (block : _) <- [act | ((a, _), act) <- M.toList (sdbActivities db), a == link, any (\ex -> isCoproduct ex && exchangeFlowId ex == flow) (exchanges act)] ->
                Just ("it buys a coproduct of \"" <> activityName block <> "\", which does not answer it, its products not all stating a share or another block of the activity making it too")
            | otherwise -> Just ("linked activity " <> UUID.toText link <> " is not among the exported datasets, so its dataset number is unknown")
        Just key
            | key /= supplier
            , Just block <- M.lookup key (sdbActivities db)
            , Unkeyed why <- divisionOf (woUnits opts) (sdbUnits db) block ->
                Just ("it buys a coproduct of \"" <> activityName block <> "\", which the file writes without allocation keys (" <> why <> "): read back, that block states no share and answers no input buying its coproduct")
            | otherwise -> Nothing
    linkedWasteOutputs =
        [ activityName act
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , linkedWaste ex && not (exchangeIsInput ex)
        ]
    amountOffenders =
        [ (activityName act, amt)
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , let amt = exchangeAmount ex
        , isNaN amt || isInfinite amt
        ]
    roundTripOffenders =
        [ (activityName act, amt)
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , let amt = exchangeAmount ex
        , not (isNaN amt || isInfinite amt) -- non-finite already reported by checkAmounts
        , not (amountRoundTrips amt)
        ]
    -- The written decimal must re-parse to the same Double through the importer's
    -- correctly-rounded reader ('Amount.readAmount'), or the value would change
    -- on re-import.
    amountRoundTrips amt = readAmount (formatAmount amt) == Just amt
    refInputOffenders =
        [ activityName act
        | act <- M.elems (sdbActivities db)
        , TechnosphereExchange{techRole = ReferenceInput} <- nonPlainExchanges act
        ]
    flowOffenders =
        [ activityName act
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , flowMissing ex
        ]
    flowMissing ex = case ex of
        TechnosphereExchange{techFlowId = fid} -> M.notMember fid (sdbTechFlows db)
        BiosphereExchange{bioFlowId = fid} -> M.notMember fid (sdbBioFlows db)
        WasteExchange{waFlowId = fid} -> M.notMember fid (sdbWasteFlows db)
    unitOffenders =
        [ (activityName act, exchangeUnitId ex)
        | act <- M.elems (sdbActivities db)
        , ex <- exchanges act
        , M.notMember (exchangeUnitId ex) (sdbUnits db)
        ]

-- | Bundle of lookup tables threaded through the per-exchange renderers.
data Resolvers = Resolvers
    { rTech :: !TechFlowDB
    , rBio :: !BioFlowDB
    , rWaste :: !WasteFlowDB
    , rUnits :: !UnitDB
    , rSupplierNumbers :: !(M.Map (UUID, UUID) Int)
    , rFlowNumbers :: !(M.Map UUID Int)
    , rDatasetNames :: !(M.Map (UUID, UUID) Text)
    -- ^ The name each supplier row is written under: a dataset of the file, or the activity of a dependency.
    , rCategories :: !(M.Map (UUID, UUID) Filing)
    -- ^ The category and sub-category of each activity of the file, which the lines of its products say too.
    , rUnitConfig :: !UnitConfig
    }

-- ----------------------------------------------------------------------------
-- A dataset as the file writes it
-- ----------------------------------------------------------------------------

{- | One dataset as the file writes it: its lines under the number each is
written with, and the allocation keys dividing them between its products.

The number of a line names its flow across the whole export ('exchangeNumber'),
and the parser hashes it into the flow's identity. Two lines of one dataset
carrying one number in one shape (same side, same flow, unit, place and
supplier) are therefore one flow to any reader, and are written as one line of their total:
a fresh number would split one substance into two flows on reading back, and
the format wants a line's number unique within its dataset. The first line's
comment is the one kept ('blockWarnings' names the datasets).
-}
data Written1 = Written1
    { w1Key :: !(UUID, UUID)
    , w1Name :: !Text
    -- ^ Its @referenceFunction@ name, which a reader tells it by with its place
    , w1Activity :: !Activity
    , w1Lines :: ![(Int, Exchange)]
    , w1SpreadsDropped :: !Bool
    -- ^ Lines of one flow merged into one, though their distributions differ, so the line states none
    , w1Division :: !Division1
    , w1Keys :: ![Allocation1]
    }

-- | Every dataset of the export as the file writes it, in the order they are numbered in.
writtenDatasets :: WriterOptions -> SimpleDatabase -> [Written1]
writtenDatasets opts sdb = zipWith (written1 res) [1 ..] ordered
  where
    Prepared res ordered = prepared opts sdb

written1 :: Resolvers -> Int -> ((UUID, UUID), Activity) -> Written1
written1 res num (key, act) =
    Written1
        { w1Key = key
        , w1Name = referenceFunctionName res key act
        , w1Activity = act
        , w1Lines = numbered
        , w1SpreadsDropped = mgSpreadsDropped merged
        , w1Division = division
        , w1Keys = case division of
            Keyed _ shares -> keysOf shares numbered
            SingleProduct -> []
            Unkeyed _ -> []
        }
  where
    numbered = mgLines merged
    merged = mergeRepeated [(exchangeNumber res key num ex, ex) | ex <- exchanges act]
    division = divisionOf (rUnitConfig res) (rUnits res) act

-- | Where a line goes among the lines of its dataset.
data Shape
    = -- | A product line, at its position: never merged.
      ProductAt !Int
    | -- | Any other line, merged with those it is one flow with.
      LineOf !LineShape
    deriving (Eq, Ord)

{- | What makes lines of a dataset one flow bought from one supplier, which a
reader could not tell apart: lines from two suppliers stay two, under their
two names, even when they carry one number.
-}
data LineShape = LineShape
    { lsNumber :: !Int
    , lsGroup :: !Text
    , lsRole :: !(Maybe TechRole)
    , lsFlow :: !UUID
    , lsUnit :: !UUID
    , lsLocation :: !Text
    , lsSupplier :: !(Maybe UUID)
    }
    deriving (Eq, Ord)

-- | The lines of a dataset once repeated lines are merged ('mergeRepeated').
data Merged = Merged
    { mgLines :: ![(Int, Exchange)]
    , mgSpreadsDropped :: !Bool
    -- ^ Whether lines of different distributions were merged, so their line states none
    }

{- | Lines of one number and one shape merged into the first of them, carrying
their total. A product line is never merged: two of them are refused. The
merged line keeps the distribution its lines share, in factors of the amount,
and states none when they differ, which 'mgSpreadsDropped' says.
-}
mergeRepeated :: [(Int, Exchange)] -> Merged
mergeRepeated numbered =
    Merged
        { mgLines = [(n, total shape ex) | (shape, (n, ex)) <- firsts]
        , mgSpreadsDropped = any (uneven . spreadsOf . fst) firsts
        }
  where
    firsts :: [(Shape, (Int, Exchange))]
    firsts = nubOrdOn fst shaped

    shaped :: [(Shape, (Int, Exchange))]
    shaped = [(shapeOf i line, line) | (i, line) <- zip [0 ..] numbered]

    shapeOf :: Int -> (Int, Exchange) -> Shape
    shapeOf i (n, ex)
        | exchangeIsProductOutput ex = ProductAt i
        | otherwise =
            LineOf
                LineShape
                    { lsNumber = n
                    , lsGroup = groupElement ex
                    , lsRole = roleOf ex
                    , lsFlow = exchangeFlowId ex
                    , lsUnit = exchangeUnitId ex
                    , lsLocation = exchangeLocation ex
                    , lsSupplier = supplierOf ex
                    }

    together :: M.Map Shape (NonEmpty Exchange)
    together = groupInOrder [(shape, ex) | (shape, (_, ex)) <- shaped]

    total :: Shape -> Exchange -> Exchange
    total shape ex = case M.lookup shape together of
        Just merged@(_ :| _ : _) -> withSpread (shared (spreadsOf shape)) (withAmount (sum (fmap exchangeAmount merged)) ex)
        _ -> ex

    spreadsOf :: Shape -> [Maybe Spread]
    spreadsOf shape = maybe [] (map exchangeSpread . NE.toList) (M.lookup shape together)

    shared :: [Maybe Spread] -> Maybe Spread
    shared spreads = case nubOrd spreads of
        [one] -> one
        _ -> Nothing

    uneven :: [Maybe Spread] -> Bool
    uneven spreads = length (nubOrd spreads) > 1

    roleOf :: Exchange -> Maybe TechRole
    roleOf = \case
        TechnosphereExchange{techRole = role} -> Just role
        BiosphereExchange{} -> Nothing
        WasteExchange{} -> Nothing

    supplierOf :: Exchange -> Maybe UUID
    supplierOf = \case
        TechnosphereExchange{techActivityLinkId = link} -> link
        BiosphereExchange{} -> Nothing
        WasteExchange{} -> Nothing

-- | How the products of one dataset are told apart in the file.
data Division1
    = -- | One product, which takes every line.
      SingleProduct
    | -- | Several, each taking this percentage of every line they share, the percentages adding up to 100.
      Keyed !KeyBasis ![Double]
    | -- | Several, written without keys, and why.
      Unkeyed !Text

{- | The keys of a dataset making several products, from what weighs them
('blockBasis'), scaled to add up to 100: a reader takes the fractions a line
receives to add up to that. A block with nothing to weigh by, every product at
0 %, or no line its products share is written without keys.
-}
divisionOf :: UnitConfig -> UnitDB -> Activity -> Division1
divisionOf cfg unitDB act
    | not (any isCoproduct products) = SingleProduct
    | all exchangeIsProductOutput (exchanges act) = Unkeyed "its products share no line"
    | otherwise = either Unkeyed (uncurry scaled) (blockBasis cfg unitDB products)
  where
    products :: [Exchange]
    products = filter exchangeIsProductOutput (exchanges act)

    scaled :: KeyBasis -> [Double] -> Division1
    scaled basis shares
        | total <= 0 = Unkeyed "every product declares 0 %"
        -- Shares once scaled add up to 100 only to the last digit, and scaling
        -- them again would move that digit at every export.
        | abs (total - 100) <= 1e-9 = Keyed basis shares
        | otherwise = Keyed basis [100 * share / total | share <- shares]
      where
        total :: Double
        total = sum shares

{- | The keys dividing a block's lines: one per product, at its percentage of
every line its products share, and one giving each product the whole of its
own line. A reader of this format leaves the second out, and EcoSpold 1 has
it valid; a reader such as Brightway's takes a product it finds no key for as
an error, which a product at 0 % would otherwise be.
-}
keysOf :: [Double] -> [(Int, Exchange)] -> [Allocation1]
keysOf shares numbered = concat [[Allocation1 p share sharedLines, Allocation1 p 100 [p]] | (p, share) <- zip productLines shares]
  where
    productLines = [n | (n, ex) <- numbered, exchangeIsProductOutput ex]
    sharedLines = [n | (n, ex) <- numbered, not (exchangeIsProductOutput ex)]

-- | The names of the lines of a dataset, by the number they are written with.
numberedNames :: Resolvers -> Written1 -> M.Map Int (NonEmpty Text)
numberedNames res w = groupInOrder [(n, writtenName res (w1Key w) ex) | (n, ex) <- w1Lines w]

-- ----------------------------------------------------------------------------
-- Per-dataset rendering
-- ----------------------------------------------------------------------------

{- | Render one @\<dataset\>@ block (already indented), as a list of lines.

Past the reference function and the place, the metadata is what a reader of
the format cannot do without: Brightway's dereferences the technology, the
period, the dataset information and the person who entered the data on every
dataset, and stops on the first one missing. Each says what the dataset stated,
and no more: the technology it described, its period and its date, and otherwise
the day of the export, said as such.
-}
datasetLines :: WriterOptions -> Resolvers -> Int -> ((UUID, UUID), Activity) -> [Text]
datasetLines opts res num (key, act) =
    [ indent 1 <> "<dataset number=" <> attr (T.pack (show num)) <> " generator=\"VoLCA\" timestamp=" <> attr stamp <> ">"
    , indent 2 <> "<metaInformation>"
    , indent 3 <> "<processInformation>"
    , indent 4 <> "<referenceFunction" <> refFunctionAttrs (referenceFunctionName res key act) act referenceAmount <> "/>"
    , indent 4 <> "<geography location=" <> attr (writtenLocation place) <> optAttr "text" (if placeCoded act then place else fieldText act geographyField) <> "/>"
    , indent 4 <> "<technology text=" <> attr (fieldText act technologyField) <> "/>"
    ]
        ++ periodLines dated act
        ++ [ indent 4 <> "<dataSetInformation type=" <> attr kind <> " impactAssessmentResult=\"false\" timestamp=" <> attr stamp <> " version=" <> attr version <> " internalVersion=" <> attr version <> " energyValues=\"0\"/>"
           , indent 3 <> "</processInformation>"
           , indent 3 <> "<modellingAndValidation>"
           ]
        ++ [indent 4 <> "<representativeness" <> representativeness <> "/>" | not (T.null representativeness)]
        ++ [ indent 4 <> "<source number=\"1\"" <> sourceAttrs opts <> "/>"
           , indent 3 <> "</modellingAndValidation>"
           , indent 3 <> "<administrativeInformation>"
           , indent 4 <> "<dataEntryBy person=\"1\"/>"
           , indent 4 <> "<dataGeneratorAndPublication person=\"1\" copyright=" <> attr (if underCopyright (woLicence opts) then "true" else "false") <> "/>"
           , indent 4 <> "<person number=\"1\" name=\"VoLCA\" address=" <> attr unstated <> " companyCode=\"VoLCA\" countryCode=\"FR\"/>"
           , indent 3 <> "</administrativeInformation>"
           , indent 2 <> "</metaInformation>"
           , indent 2 <> "<flowData>"
           ]
        ++ concatMap (exchangeLines res key) (w1Lines w)
        ++ concatMap allocationLines (w1Keys w)
        ++ [ indent 2 <> "</flowData>"
           , indent 1 <> "</dataset>"
           ]
  where
    place = activityLocation act
    dated = datedBy opts (activityDates act)
    representativeness = T.concat [optAttr name (fieldText act field) | (name, field) <- [("productionVolume", volumeField), ("samplingProcedure", samplingField), ("extrapolations", extrapolationsField)]]
    stamp = isoDateTime (datedDay dated)
    w = written1 res num (key, act)
    -- 'checkEcoSpold1Exportable' leaves every dataset exactly one reference.
    referenceAmount = sum [writtenAmount ex | (_, ex) <- w1Lines w, exchangeIsReference ex]
    -- 5 is the format's multi-output process, 1 its unit process.
    kind = if makesCoproducts act then "5" else "1"
    -- The dataset's own version; else the release's; else 0.0, which the schema accepts and the reader takes back as no version.
    version = maybe (maybe "0.0" (\r -> if isDatasetVersion (releaseVersion r) then releaseVersion r else "0.0") (woRelease opts)) ecoSpold1Version (edVersion (activityEdition act))

    allocationLines :: Allocation1 -> [Text]
    allocationLines k =
        (indent 3 <> "<allocation referenceToCoProduct=" <> attr (T.pack (show (alCoProduct k))) <> method <> " fraction=" <> attr (formatAmount (alFraction k)) <> ">")
            : [indent 4 <> "<referenceToInputOutput>" <> T.pack (show n) <> "</referenceToInputOutput>" | n <- alLines k]
                <> [indent 3 <> "</allocation>"]

    -- 1 is economic causality, which a price is; the format has no method for a declared share, and leaves it out.
    method :: Text
    method = case w1Division w of
        Keyed FromPrices _ -> " allocationMethod=\"1\""
        Keyed FromShares _ -> ""
        Keyed (SharesOverPrices _) _ -> ""
        SingleProduct -> ""
        Unkeyed _ -> ""

{- | A dataset version as the format writes it, a decimal number with no
trailing zero, as the reader takes it back: 02.20 is @2.2@, 02.01 is @2.01@,
01.00 is @1.0@. A decimal number has no place for the internal version
(02.01.003 is written @2.01@), so only that part is lost.
-}
ecoSpold1Version :: DatasetVersion -> Text
ecoSpold1Version v = T.pack (show (dvMajor v)) <> "." <> decimals
  where
    decimals :: Text
    decimals = case T.dropWhileEnd (== '0') (T.justifyRight 2 '0' (T.pack (show (dvMinor v)))) of
        "" -> "0"
        kept -> kept

{- | Whether a release's version reads as the format's dataset version: the
schema wants one or two digits, a dot and one or two digits (@2.2@, never
@2026 v1@), which the source's title keeps whole.
-}
isDatasetVersion :: Text -> Bool
isDatasetVersion v = case T.splitOn "." v of
    [major, minor] -> all (\part -> T.length part `elem` [1, 2] && T.all isDigit part) [major, minor]
    _ -> False

{- | The one source every dataset cites, the schema wanting one: the release
the database is, else none stated. A release names no author nor place, and
the year is the export's.
-}
sourceAttrs :: WriterOptions -> Text
sourceAttrs opts =
    " firstAuthor="
        <> attr unstated
        <> " year="
        <> attr (T.pack (show year))
        <> " title="
        <> attr (maybe unstated (\r -> releaseName r <> " " <> releaseVersion r) (woRelease opts))
        <> " placeOfPublications="
        <> attr unstated
  where
    (year, _, _) = toGregorian (woExportDay opts)

-- | Whether data under this licence is under copyright: all but data dedicated to the public domain.
underCopyright :: Licence -> Bool
underCopyright licence = licence /= LicenceStandard CC0

{- | The day a dataset is dated by: its creation, the one date the format
reads back, or the export's.
-}
data Dated
    = Created !Day
    | ExportedOn !Day

datedDay :: Dated -> Day
datedDay = \case
    Created day -> day
    ExportedOn day -> day

{- | The day the dataset was created, else the day of the export. A revision
or an unnamed date is not taken: the format reads back only the creation, and
the next export would date the dataset otherwise.
-}
datedBy :: WriterOptions -> DatasetDates -> Dated
datedBy opts = maybe (ExportedOn (woExportDay opts)) Created . datesCreated

{- | The period a dataset is valid for: the one it states, a lone year standing
for both its ends, which the schema wants; else the whole year of its date. Its
text says which dates the source does not state, then what the source says.
-}
periodLines :: Dated -> Activity -> [Text]
periodLines dated act =
    [ indent 4 <> "<timePeriod dataValidForEntirePeriod=\"true\" text=" <> attr (joinParts " " [foldMap madeUpText madeUp, pdText period]) <> ">"
    , indent 5 <> "<startDate>" <> T.pack (iso8601Show start) <> "</startDate>"
    , indent 5 <> "<endDate>" <> T.pack (iso8601Show end) <> "</endDate>"
    , indent 4 <> "</timePeriod>"
    ]
  where
    period :: Period
    period = statedPeriod (activityEdition act) (fieldText act periodField)

    start, end :: Day
    madeUp :: Maybe MadeUpDates
    (start, end, madeUp) = case (pdStart period, pdEnd period, dated) of
        (Nothing, Nothing, Created day) -> (yearStart day, yearEnd day, Just CreationYear)
        (Nothing, Nothing, ExportedOn day) -> (yearStart day, yearEnd day, Just ExportYear)
        (from, to, Created _) -> (opens from to, closes from to, Nothing)
        (from, to, ExportedOn _) -> (opens from to, closes from to, Just ExportDay)

    opens, closes :: Maybe Day -> Maybe Day -> Day
    opens from to = fromMaybe (maybe (datedDay dated) yearStart to) from
    closes from = fromMaybe (maybe (datedDay dated) yearEnd from)

    yearStart, yearEnd :: Day -> Day
    yearStart day = let (year, _, _) = toGregorian day in fromGregorian year 1 1
    yearEnd day = let (year, _, _) = toGregorian day in fromGregorian year 12 31

-- | The most characters the schema lets a free text hold.
textRoom :: Int
textRoom = 32000

-- | A free text of a dataset: the sections it takes, by their labels, and the characters it has room for.
data Field1 = Field1 {f1Labels :: ![Text], f1Room :: !Int}

includedField, geographyField, technologyField, periodField, samplingField, extrapolationsField, volumeField :: Field1
includedField = Field1 [includedProcessesLabel, includedActivitiesLabel] textRoom
geographyField = Field1 [geographyLabel] textRoom
technologyField = Field1 [technologyLabel] textRoom
-- Short of what the writer says ahead of it of the dates it makes up.
periodField = Field1 [timePeriodLabel] (textRoom - 100)
samplingField = Field1 [samplingLabel] textRoom
extrapolationsField = Field1 [extrapolationsLabel] textRoom
volumeField = Field1 [productionVolumeLabel] textRoom

-- | What a field says of a dataset: its sections, or nothing when they do not fit.
fieldText :: Activity -> Field1 -> Text
fieldText act field
    | T.length text <= f1Room field = text
    | otherwise = ""
  where
    text :: Text
    text = joinParts "\n" (map (`sectionText` act) (f1Labels field))

-- | Whether the place of a dataset is written as a code, its name then taking the text of its geography.
placeCoded :: Activity -> Bool
placeCoded act = writtenLocation (activityLocation act) /= activityLocation act

-- | The comment of a dataset, the sections of its documentation it holds, and those it has no room for.
data Comment1 = Comment1
    { c1Text :: !Text
    , c1Held :: ![DocSection]
    , c1LeftOut :: ![DocSection]
    }

{- | The comment of a dataset: its description, then the sections no field
takes, each whole or not at all.
-}
commentOf :: Activity -> Comment1
commentOf act = foldl' add (Comment1 (T.intercalate "\n" (activityDescription act)) [] []) (commented inField act)
  where
    add :: Comment1 -> DocSection -> Comment1
    add (Comment1 text held leftOut) section
        | T.length longer <= textRoom = Comment1 longer (held <> [section]) leftOut
        | otherwise = Comment1 text held (leftOut <> [section])
      where
        longer :: Text
        longer = T.intercalate "\n" ([text | not (T.null text)] <> [inComment section])

    inField :: DocSection -> Bool
    inField section = any (\field -> docLabel section `elem` f1Labels field && not (T.null (fieldText act field))) fields

    fields :: [Field1]
    fields = [includedField, technologyField, periodField, samplingField, extrapolationsField, volumeField] <> [geographyField | not (placeCoded act)]

{- | @\<referenceFunction\>@ attributes in a fixed order, each the schema
requires written, empty when the activity states nothing for it. @category@ /
@subCategory@ come from 'activityClassification' (the parser's @Category@ /
@SubCategory@ keys), and the local name and categories repeat them, the
database stating no second language; a non-empty comment ('commentOf') is
emitted as @generalComment@.

Note: @generalComment@ is a single ES1 attribute, so paragraph cardinality
does not round-trip – the joined text survives, but 'Parser1' reads it back
as a one-element 'activityDescription' regardless of how many paragraphs went in.
-}
refFunctionAttrs :: Text -> Activity -> Double -> Text
refFunctionAttrs name act amount =
    " datasetRelatesToProduct=\"true\" name="
        <> attr name
        <> " localName="
        <> attr name
        <> " infrastructureProcess="
        <> attr (if M.lookup infrastructureClassification (activityClassification act) == Just "true" then "true" else "false")
        <> " amount="
        <> attr (formatAmount amount)
        <> " category="
        <> attr category
        <> " subCategory="
        <> attr subCategory
        <> " localCategory="
        <> attr category
        <> " localSubCategory="
        <> attr subCategory
        <> " unit="
        <> attr (activityUnit act)
        <> optAttr "includedProcesses" (fieldText act includedField)
        <> optAttr "generalComment" (c1Text (commentOf act))
  where
    Filing category subCategory = filingOf act

-- | The category and sub-category a dataset is filed under, empty where it states none.
data Filing = Filing {filingCategory :: !Text, filingSubCategory :: !Text}

-- | What an activity's classification files it under.
filingOf :: Activity -> Filing
filingOf act = Filing (classif "Category") (classif "SubCategory")
  where
    classif k = M.findWithDefault "" k (activityClassification act)

-- ----------------------------------------------------------------------------
-- Exchange rendering
-- ----------------------------------------------------------------------------

{- | Render one @\<exchange\>@ as opening tag + group element + closing tag.
The group element (@inputGroup@ / @outputGroup@) is what the parser keys on
to classify the exchange, so it is derived from the exchange variant +
role/direction, never guessed.
-}
exchangeLines :: Resolvers -> (UUID, UUID) -> (Int, Exchange) -> [Text]
exchangeLines res key (number, ex) =
    [ indent 3 <> "<exchange" <> exchangeAttrs res number key ex <> ">"
    , indent 4 <> groupElement ex
    , indent 3 <> "</exchange>"
    ]

{- | The @number@ attribute to emit for an exchange, following the convention
the parser reads: a number names a flow across the whole export.

A reference product carries its own dataset's number, which is what every
EcoSpold1 export observed here does and what lets a consumer name its supplier.
A technosphere input the loader resolved carries its supplier's dataset number
('EcoSpold.Parser1.closeExchange' reads it back as the supplier link), so the
two agree on one number for one product; a resolved waste input does the same,
being written as a technosphere input. A coproduct of a block kept whole is a
supplier of its own ('supplierNumberIndex'): its line carries its number, and
so does an input buying it. Everything else – biosphere, waste outputs, and
unlinked inputs – carries the number its flow was given once for the whole
export ('flowNumberIndex').

'checkEcoSpold1Exportable' guarantees any resolved link's (activity, product)
pair is present in the supplier index before export, so that fallback is
taken only by an input bought from a database it depends on, on purpose: no
dataset of the file is its supplier. The flow index covers every non-reference
exchange by construction.

An input a dataset buys from itself carries its flow's number, not the
dataset's, which its reference already carries and the schema wants unique in
a dataset. A flow number is past every dataset number, so it names no
supplier, and the loader finds this one by its name and place.
-}
exchangeNumber :: Resolvers -> (UUID, UUID) -> Int -> Exchange -> Int
exchangeNumber res key@(activity, _) datasetNum ex
    | exchangeIsReference ex = datasetNum
    | isCoproduct ex = supplierNumber (activity, exchangeFlowId ex)
    | suppliedBy ex == Just key = flowNum
    | Just supplier <- suppliedBy ex = supplierNumber supplier
    | otherwise = flowNum
  where
    supplierNumber :: (UUID, UUID) -> Int
    supplierNumber supplier = M.findWithDefault flowNum supplier (rSupplierNumbers res)
    flowNum = M.findWithDefault datasetNum (exchangeFlowId ex) (rFlowNumbers res)

{- | The supplier row whose dataset number and name an exchange carries: a
technosphere input's, an avoided product's, which the format writes as an
input and reads back as one, and a waste input's, written as a technosphere
input so that it names its treatment the same way. An output names none, on
either axis.
-}
suppliedBy :: Exchange -> Maybe (UUID, UUID)
suppliedBy = \case
    TechnosphereExchange{techRole = role, techActivityLinkId = Just link, techFlowId = fid}
        | role == Input || role == AvoidedProduct -> Just (link, fid)
    TechnosphereExchange{} -> Nothing
    BiosphereExchange{} -> Nothing
    WasteExchange{waIsInput = True, waActivityLinkId = Just link, waFlowId = fid} -> Just (link, fid)
    WasteExchange{} -> Nothing

{- | Common exchange attributes in fixed order: number, name, category,
subCategory, location, unit, meanValue, then optional CAS / generalComment.
Number, name, category, subCategory and unit are the inputs the parser hashes
into the flow UUID, so they must be reproduced verbatim for a stable round-trip.

A reference product, and an input carrying the number of a dataset of the
file, say that dataset's name ('datasetNames'), the one name the format has for
it; an input bought from a database it depends on says its supplier's
activity, the name that database gives the dataset; every other exchange says
its flow's.

A product, and an input bought from a dataset of the file, also say the
category of the activity making it, as the source files of the format do: a
reader such as Brightway's links a line to the dataset of the same name,
category, unit and place, and links none without it.
-}
exchangeAttrs :: Resolvers -> Int -> (UUID, UUID) -> Exchange -> Text
exchangeAttrs res number key ex =
    " number="
        <> attr (T.pack (show number))
        <> " name="
        <> attr (writtenName res key ex)
        <> categoryAttrs
        <> optAttr "location" (writtenLocation (exchangeLocation ex))
        <> " unit="
        <> attr (unitNameFor (rUnits res) (exchangeUnitId ex))
        <> " meanValue="
        <> attr (formatAmount (writtenAmount ex))
        <> foldMap spreadAttrs (spreadAt (writtenAmount ex) (exchangeSpread ex))
        <> maybe "" (\c -> " CASNumber=" <> attr c) cas
        <> maybe "" (\c -> " generalComment=" <> attr c) (exchangeComment ex)
  where
    FlowFields _ flowCategory flowSubCategory cas = flowFields res ex
    -- A maker's pair is written whole, as its dataset writes it: Brightway
    -- compares the two, and a sub-category written without its category
    -- stops its importer.
    categoryAttrs = case maker >>= (`M.lookup` rCategories res) of
        Just filing -> " category=" <> attr (filingCategory filing) <> " subCategory=" <> attr (filingSubCategory filing)
        Nothing -> optAttr "category" flowCategory <> optAttr "subCategory" flowSubCategory
    maker
        | exchangeIsReference ex || isCoproduct ex = Just key
        | otherwise = suppliedBy ex

{- | A distribution in the attributes the reader reads: the lognormal's
@standardDeviation95@ the squared geometric deviation, the normal's twice the
deviation.
-}
spreadAttrs :: Uncertainty -> Text
spreadAttrs = \case
    Lognormal _ g -> typed "1" [("standardDeviation95", g * g)]
    Normal _ sd -> typed "2" [("standardDeviation95", 2 * sd)]
    Triangular lo likely hi -> typed "3" [("minValue", lo), ("maxValue", hi), ("mostLikelyValue", likely)]
    Uniform lo hi -> typed "4" [("minValue", lo), ("maxValue", hi)]
  where
    typed :: Text -> [(Text, Double)] -> Text
    typed kind numbers = " uncertaintyType=" <> attr kind <> T.concat [" " <> k <> "=" <> attr (formatAmount v) | (k, v) <- numbers]

{- | The name a line is written under: its dataset's for a reference exchange,
its supplier's for a bought input ('datasetNames'), its flow's otherwise. An
input buying a coproduct of a block finds no supplier row of its own, and says
its flow's, which is that product's name.
-}
writtenName :: Resolvers -> (UUID, UUID) -> Exchange -> Text
writtenName res key ex = fromMaybe flowName (dataset >>= (`M.lookup` rDatasetNames res))
  where
    FlowFields flowName _ _ _ = flowFields res ex
    dataset = if exchangeIsReference ex then Just key else suppliedBy ex

-- | The amount as the file states it: a substitution is a negative input.
writtenAmount :: Exchange -> Double
writtenAmount ex = case ex of
    TechnosphereExchange{techRole = AvoidedProduct, techAmount = amount} -> negate amount
    TechnosphereExchange{techAmount = amount} -> amount
    BiosphereExchange{} -> exchangeAmount ex
    WasteExchange{} -> exchangeAmount ex

-- | The @\<inputGroup\>@ / @\<outputGroup\>@ element for an exchange.
groupElement :: Exchange -> Text
groupElement ex = case ex of
    TechnosphereExchange{techRole = role} -> case role of
        ReferenceProduct -> wrapOut "0"
        ReferenceInput -> wrapOut "0"
        Coproduct -> wrapOut "2"
        AvoidedProduct -> wrapIn "5"
        Input -> wrapIn "5"
    BiosphereExchange{bioDirection = dir} -> case dir of
        Resource -> wrapIn "4"
        Emission -> wrapOut "4"
    -- An input is the only side of the format that can name a supplier, so a
    -- waste input goes where a technosphere input goes. An output cannot name
    -- one; the linked case is refused before it gets here, and the unlinked
    -- case is an elementary flow.
    WasteExchange{waIsInput = isInput} ->
        if isInput then wrapIn "5" else wrapOut "4"
  where
    wrapIn g = "<inputGroup>" <> g <> "</inputGroup>"
    wrapOut g = "<outputGroup>" <> g <> "</outputGroup>"

-- ----------------------------------------------------------------------------
-- Flow-field resolution (name / category / subCategory / CAS by UUID)
-- ----------------------------------------------------------------------------

{- | The four flow-derived attribute values the parser stored on a flow:
name, category, subCategory, CAS. Positional – always consumed as a whole.
-}
data FlowFields = FlowFields !Text !Text !Text !(Maybe Text)
    deriving (Eq, Ord)

{- | Resolve a flow's serialised fields from the matching table. A biosphere
flow's compartment becomes category/subCategory; a technosphere flow has no
category; a waste flow takes the shape of the row it is written in, blank for
an input (a technosphere row) and 'Waste' for an output (a biosphere
row, which is the compartment the parser reads back). A UUID absent from its
table yields empty/Nothing – never a crash.
-}
flowFields :: Resolvers -> Exchange -> FlowFields
flowFields res = flowFieldsIn (rTech res) (rBio res) (rWaste res)

-- | 'flowFields' against the three flow tables.
flowFieldsIn :: TechFlowDB -> BioFlowDB -> WasteFlowDB -> Exchange -> FlowFields
flowFieldsIn techs bios wastes ex = case ex of
    TechnosphereExchange{techFlowId = fid} ->
        case M.lookup fid techs of
            Just tf -> FlowFields (tfName tf) "" "" (casNumber =<< tfCAS tf)
            Nothing -> FlowFields "" "" "" Nothing
    BiosphereExchange{bioFlowId = fid} ->
        case M.lookup fid bios of
            Just bf ->
                FlowFields
                    (bfName bf)
                    (maybe "" (categoryText . compartmentName) (bfCompartment bf))
                    (fromMaybe "" (bfCompartmentSub bf))
                    (casNumber =<< bfCAS bf)
            Nothing -> FlowFields "" "" "" Nothing
    WasteExchange{waFlowId = fid, waIsInput = isInput} ->
        let category = if isInput then "" else mediumText Waste
         in case M.lookup fid wastes of
                Just wf -> FlowFields (wfName wf) category "" (casNumber =<< wfCAS wf)
                Nothing -> FlowFields "" category "" Nothing

{- | A CAS registry number as the schema spells one (two to seven digits, two,
one, joined by dashes), else none: some sources write @0@ for a substance that
has no number, which the schema refuses. Taken here, where the flow's fields
are, so that the flow numbers ordered by them do not move on reading back.
-}
casNumber :: Text -> Maybe Text
casNumber cas = case T.splitOn "-" cas of
    [a, b, c] | digits 2 7 a && digits 2 2 b && digits 1 1 c -> Just cas
    _ -> Nothing
  where
    digits :: Int -> Int -> Text -> Bool
    digits lo hi part = T.all isDigit part && T.length part >= lo && T.length part <= hi

{- | A medium as EcoSpold 1 spells it in @category@.

The format writes @resource@ where EcoSpold 2 and ILCD write @natural
resource@, and 'EcoSpold.Parser1' hashes this attribute into the flow's
identity. Emitting anything but the format's own word would give our export a
different identity from the file it came from, and make writing it twice
produce two different files.
-}
categoryText :: Medium -> Text
categoryText = \case
    NaturalResource -> "resource"
    Air -> mediumText Air
    Water -> mediumText Water
    Soil -> mediumText Soil
    InventoryIndicator -> mediumText InventoryIndicator
    Economic -> mediumText Economic
    Waste -> mediumText Waste
    Social -> mediumText Social
    Immaterial -> "non material emissions"

{- | Resolve a unit UUID to its name. The parser stored both unit name and
symbol as the source unit string, so the name field is the faithful echo.
-}
unitNameFor :: UnitDB -> UUID -> Text
unitNameFor units uid = maybe "" unitName (M.lookup uid units)

-- ----------------------------------------------------------------------------
-- Canonical encoding helpers
-- ----------------------------------------------------------------------------

-- | Two-space indentation, @n@ levels deep.
indent :: Int -> Text
indent n = T.replicate (n * 2) " "

-- | A double-quoted, XML-escaped attribute value.
attr :: Text -> Text
attr v = "\"" <> escapeXmlAttr v <> "\""

-- | Emit @ name="value"@ only when the value is non-empty; otherwise nothing.
optAttr :: Text -> Text -> Text
optAttr name v
    | T.null v = ""
    | otherwise = " " <> name <> "=" <> attr v

{- | Escape the five XML metacharacters plus the newline / carriage-return
control characters, matching the entity set 'EcoSpold.Common.decodeXmlEntities'
decodes on the way in. Order matters: @&@ is escaped first so we don't
double-escape the entities we introduce.
-}
escapeXmlAttr :: Text -> Text
escapeXmlAttr =
    T.replace "\r" "&#13;"
        . T.replace "\n" "&#10;"
        . T.replace "'" "&apos;"
        . T.replace "\"" "&quot;"
        . T.replace ">" "&gt;"
        . T.replace "<" "&lt;"
        . T.replace "&" "&amp;"

{- | Deterministic textual form for a @meanValue@. Uses the shared
'showFFloatTrim' (fixed-point, never scientific), the exact inverse of
'Amount.readAmount': every finite amount round-trips through that
correctly-rounded reader. 'checkEcoSpold1Exportable' rejects any amount that does
not re-parse, which now leaves only the non-finite.

A non-finite value renders as its (non-parseable) @"NaN"@/@"Infinity"@ form so
a bad re-import fails loudly rather than silently reading @0@; the export guard
rejects non-finite amounts before they reach here.
-}
formatAmount :: Double -> Text
formatAmount x
    | isNaN x || isInfinite x = T.pack (show x)
    | x == 0 = "0.0" -- normalise negative zero (showFFloat would emit "-0.0")
    | otherwise = T.pack (showFFloatTrim x)
