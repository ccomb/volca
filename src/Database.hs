{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Database where

import BioRows (namePlaces)
import Control.Monad (forM_)
import Data.Indexing (groupInOrder)
import qualified Data.IntSet as IS
import qualified Data.Map as M
import qualified Data.Map.Strict as MS
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import Database.CrossLinking (placelessLocations)
import Database.MatrixBuild
import Method.ChemSynonyms (ChemSynonyms, casOfName, emptyChemSynonyms)
import Method.Types (Location (..))
import Progress
import qualified Search.BM25.Types as BM25T
import qualified Search.Fuzzy as Fuzzy
import qualified Search.Normalize as Normalize
import SubstanceRegistry (Cas (..), CasDefect (..), casText, readCas)
import SynonymDB (getSynonyms, lookupSynonymGroup, normalizeName)
import SynonymDB.Types (SynonymDB)
import Types

{- | Build complete database with pre-computed sparse matrices

SIGN CONVENTION:
- Technosphere triplets are stored as POSITIVE values (input coefficients per unit output)
- Matrix.hs negates these when constructing (I-A) system matrix for solving
- The biosphere matrix stores ALL flows as POSITIVE (emissions AND resource extractions)
- Resource extractions represent "outputs" from nature into the technosphere (positive like emissions)
- This follows Ecoinvent convention where B matrix contains positive values for all environmental flows

Matrix Construction:
- Accepts a Map with (UUID, UUID) keys and converts to Vector internally
- Builds sparse triplets for technosphere (A) and biosphere (B) matrices
- Normalizes exchanges by NET reference product amounts (gross output - internal consumption)
- SELF-LOOPS (internal consumption) are EXCLUDED from matrix triplets but affect normalization
- Example: Electricity market with 1.0 kWh output and 0.012 kWh internal loss
  * Normalization factor: 1.0 - 0.012 = 0.988 kWh (net output)
  * All inputs divided by 0.988, giving ~1.2% increase in coefficients
  * Self-loop NOT exported as matrix entry (matches Ecoinvent convention)
- Solver constructs (I-A) by adding identity and negating technosphere triplets
-}
buildDatabaseWithMatrices :: BuildInputs -> SimpleDatabase -> IO (Either Text Database)
buildDatabaseWithMatrices inputs SimpleDatabase{sdbActivities = activityMap, sdbTechFlows = techFlowDB, sdbBioFlows = bioFlowDB, sdbWasteFlows = wasteFlowDB, sdbUnits = unitDB, sdbDocumentation = documentation, sdbParameters = parameters, sdbProductSystems = productSystems, sdbReferenceConvention = referenceConvention} = do
    reportMatrixOperation "Building database with pre-computed sparse matrices"
    let !tables = buildInterningTables activityMap
        !supplierRefUnits = buildSupplierRefUnits unitDB (itActivities tables)
        !indexes = buildIndexesWithProcessIds (itActivities tables) (itProcessIdTable tables)
        activityCount = itActivityCount tables

    reportMatrixOperation ("Activity index built: " ++ show activityCount ++ " activities")
    reportMatrixOperation "Building technosphere matrix triplets"
    case buildTechTriples (biUnitConfig inputs) unitDB tables supplierRefUnits of
        Left err -> pure (Left err)
        Right (techTriples, techWarnings) -> do
            mapM_ (reportProgress Warning) techWarnings
            reportMatrixOperation ("Technosphere matrix: " ++ show (VU.length techTriples) ++ " non-zero entries")

            reportMatrixOperation "Building biosphere matrix triplets"
            let named = namePlaces bioFlowDB
                !bioFlowUUIDs = collectBioFlowOrder named (itActivities tables)
                !bioTriples = buildBioTriples named bioFlowUUIDs tables
                bioFlowCount = fromIntegral (V.length bioFlowUUIDs)

            reportMatrixOperation ("Biosphere matrix: " ++ show (VU.length bioTriples) ++ " non-zero entries")
            reportMatrixOperation "Database with matrices built successfully"
            reportMatrixOperation
                ( "Final matrix stats: "
                    ++ show (VU.length techTriples)
                    ++ " tech entries, "
                    ++ show (VU.length bioTriples)
                    ++ " bio entries"
                )

            reportMatrixOperation "Building product index"
            let !productIndex = buildProductIndex (itActivities tables) (itProcessIdTable tables) techFlowDB
            reportMatrixOperation ("Product index: " ++ show (M.size (piByUUID productIndex)) ++ " products indexed")

            pure $
                Right
                    Database
                        { dbProcessIdTable = itProcessIdTable tables
                        , dbProcessIdLookup = itProcessIdLookup tables
                        , dbActivityUUIDIndex = itActivityUUIDIndex tables
                        , dbProductIndex = productIndex
                        , dbActivities = itActivities tables
                        , dbTechFlows = techFlowDB
                        , dbBioFlows = bioFlowDB
                        , dbWasteFlows = wasteFlowDB
                        , dbUnits = unitDB
                        , dbIndexes = indexes
                        , dbTechnosphereTriples = techTriples
                        , dbBiosphere = byColumn bioTriples
                        , dbActivityIndex = V.generate (fromIntegral activityCount) fromIntegral
                        , dbBiosphereOrder = bioFlowUUIDs
                        , dbActivityCount = activityCount
                        , dbBiosphereCount = bioFlowCount
                        , dbCrossDBLinks = []
                        , dbDependsOn = []
                        , dbLinkingStats = mempty
                        , dbBuiltWith = inputs
                        , dbDocumentation = documentation
                        , dbParameters = parameters
                        , dbProductSystems = productSystems
                        , dbReferenceConvention = referenceConvention
                        , dbSynonymDB = Nothing
                        , dbFlowsByName = FlowsByName M.empty
                        , dbFlowsByCAS = FlowsByCAS M.empty
                        , dbProductSearchIndex = M.empty
                        , dbBM25Index = Nothing
                        }

{- | Build activity-level indexes (name / location / flow / unit). Flow-side
taxonomy lives on activities or biosphere compartments and is queried via
the flow databases directly, so no separate flow index is built here.
-}
buildIndexesWithProcessIds :: V.Vector Activity -> V.Vector (UUID, UUID) -> Indexes
buildIndexesWithProcessIds activityVec processIdTable =
    let
        activityUUIDs = [actUUID | (actUUID, _) <- V.toList processIdTable]
        activities = V.toList activityVec
        activityPairs = zip activityUUIDs activities

        nameIdx =
            M.fromListWith
                (++)
                [(T.toLower (activityName activity), [uuid]) | (uuid, activity) <- activityPairs]

        locationIdx =
            M.fromListWith
                (++)
                [(activityLocation activity, [uuid]) | (uuid, activity) <- activityPairs]

        flowIdx = flowIndex activityVec

        unitIdx =
            M.fromListWith
                (++)
                [(activityUnit activity, [uuid]) | (uuid, activity) <- activityPairs]
     in
        Indexes
            { idxByName = nameIdx
            , idxByLocation = locationIdx
            , idxByFlow = flowIdx
            , idxByUnit = unitIdx
            }

{- | The rows using each flow, one entry per line. The activities come in row
order, so the row of each is its position.

The lines are counted first, then each row number is written at its place in
one array every flow has a slice of. Collecting a list per flow first would
hold forty bytes a line where the index keeps four, and a database of
aggregated inventories has tens of millions of lines.
-}
flowIndex :: V.Vector Activity -> FlowIndex
flowIndex activities = M.map (\(_, start, count) -> VU.slice start count filled) slices
  where
    -- The activities are walked twice, never a list of their lines: one
    -- shared by both walks would stay alive between them, whole.
    counts = V.foldl' (\seen -> foldl' (\seen' flow -> MS.insertWith (+) flow (1 :: Int) seen') seen . exchangeFlowIds) M.empty activities
    -- Each flow's rank, where its slice starts, and how many lines it holds.
    ((_, total), slices) = M.mapAccum (\(rank, start) count -> ((rank + 1, start + count), (rank :: Int, start, count))) (0, 0) counts
    filled = VU.create $ do
        rowsOf <- VUM.new total
        written <- VUM.replicate (M.size counts) 0
        V.iforM_ activities $ \row activity -> forM_ (exchangeFlowIds activity) $ \flow -> forM_ (M.lookup flow slices) $ \(rank, start, _) -> do
            done <- VUM.read written rank
            VUM.write rowsOf (start + done) (fromIntegral row)
            VUM.write written rank (done + 1)
        pure rowsOf

{- | Build ProductIndex for product-based lookups
Used for: (1) SimaPro upstream link resolution, (2) future product search
Maps product flow UUIDs and names to the activities that produce them
-}
buildProductIndex :: V.Vector Activity -> V.Vector (UUID, UUID) -> TechFlowDB -> ProductIndex
buildProductIndex activities processIdTable techFlowDb =
    let
        -- Build list of (ProcessId, productUUID, productName, location) for each activity
        entries =
            [ (pid, prodUUID, prodName, actLoc)
            | (pid, (_, prodUUID)) <- zip [0 ..] (V.toList processIdTable)
            , let act = activities V.! fromIntegral pid
            , let actLoc = activityLocation act
            , Just flow <- [M.lookup prodUUID techFlowDb]
            , let prodName = T.toLower (tfName flow)
            ]
     in
        ProductIndex
            { -- One flow, every row producing it: several is the ordinary shape of a
              -- product made in more than one geography, and 'M.fromList' would
              -- have kept whichever row came last.
              piByUUID = groupInOrder [(prodUUID, pid) | (pid, prodUUID, _, _) <- entries]
            , piByName = M.fromListWith (++) [(name, [pid]) | (pid, _, name, _) <- entries]
            , piByLocation = M.fromListWith (++) [(loc, [pid]) | (pid, _, _, loc) <- entries, not (T.null loc)]
            }

-- | Multi-word AND match: all words must appear in at least one of the given text fields (substring).
allWordsMatch :: Text -> (Activity -> [Text]) -> Activity -> Bool
allWordsMatch query getFields a =
    let searchWords = filter (not . T.null) $ T.words (T.toLower query)
        fields = map T.toLower (getFields a)
     in all (\w -> any (T.isInfixOf w) fields) searchWords

-- | Resolve a set of indices to (ProcessId, Activity) pairs against the activity vector.
resolveActivityIds :: V.Vector Activity -> IS.IntSet -> [(ProcessId, Activity)]
resolveActivityIds actVec ids =
    [(fromIntegral i, actVec V.! i) | i <- IS.toList ids, i < V.length actVec]

{- | Name-only candidate lookup. Does NOT touch geo/product/classification.
Non-exact path routes through the BM25 vocabulary + fuzzy expansion so
typos and stems still retrieve activities. Exact path is a linear scan
for case-insensitive full-name equality.
-}
findActivityNameCandidates :: Database -> Maybe Text -> Bool -> [(ProcessId, Activity)]
findActivityNameCandidates db Nothing _ = allActivities (dbActivities db)
-- A blank name names no activity in particular: it filters nothing, as a name left out.
findActivityNameCandidates db (Just name) exact | T.null (T.strip name) = findActivityNameCandidates db Nothing exact
findActivityNameCandidates db (Just name) True = exactNameMatches (dbActivities db) name
findActivityNameCandidates db (Just name) False =
    case dbBM25Index db of
        Just idx -> resolveActivityIds (dbActivities db) (bm25DocsMatchingName idx (Fuzzy.expandTokensGrouped idx (Normalize.tokenize name)))
        Nothing -> fullScanNameMatches (dbActivities db) name

allActivities :: V.Vector Activity -> [(ProcessId, Activity)]
allActivities actVec =
    [(fromIntegral i, a) | (i, a) <- zip [(0 :: Int) ..] (V.toList actVec)]

exactNameMatches :: V.Vector Activity -> Text -> [(ProcessId, Activity)]
exactNameMatches actVec name =
    [pair | pair@(_, a) <- allActivities actVec, T.toCaseFold (activityName a) == nameFold]
  where
    nameFold = T.toCaseFold name

fullScanNameMatches :: V.Vector Activity -> Text -> [(ProcessId, Activity)]
fullScanNameMatches actVec name =
    [pair | pair@(_, a) <- allActivities actVec, allWordsMatch name (\a' -> [activityName a']) a]

{- | How much of an identifier a query is allowed to be. A caller asking for an
exact name match asked for equality, so it gets the blocks its query is the
whole identifier of and no others; the ordinary caller also gets the ones it is
only a part of, because nobody types an identifier whole.
-}
data IdentifierReach = WholeIdentifier | WholeOrFragment
    deriving (Eq, Show)

{- | The rows of the source blocks a query names by their identifier, the ones
it names outright before the ones it only names part of. Which formats publish
an identifier, and which have nothing to publish because they name a dataset by
the activity UUID itself, is 'activityNativeId'.

An identifier is a key, not a word, so this is equality and containment and
never the fuzzy matching a word gets: the codes of one database differ by a
digit, and a matcher tolerant of a digit would answer with the neighbours of
the dataset that was asked for.

Nobody types one whole. Measured on the SimaPro export of ecoinvent 3.9.1, all
21 456 identifiers are 23 characters of which the first 18 are the same on
every one of them, and the last five are already unique across the export; the
WFLDB and Ginko exports have the same shape. So a fragment is what a reader has
in hand, and 'shortestFragment' is where a fragment starts to name something.

A fragment taken from the part every identifier shares (@MTE0@, @0000@) names
them all, which is the honest answer to a fragment that distinguishes nothing.
It costs the order of a page and not the answer, because a caller puts these
rows before an ordinary search rather than instead of it.

Every product of a block carries the block's identifier, so the answer is the
whole block, which is what someone holding a source file open is looking for.
-}
activitiesIdentifiedBy :: IdentifierReach -> V.Vector Activity -> Text -> [(ProcessId, Activity)]
activitiesIdentifiedBy reach actVec query
    | T.null wanted = []
    | otherwise = case reach of
        WholeIdentifier -> named (== wanted)
        WholeOrFragment
            | T.length wanted < shortestFragment -> named (== wanted)
            | otherwise -> named (== wanted) ++ named containsWanted
  where
    wanted :: Text
    wanted = T.toCaseFold (T.strip query)

    containsWanted :: Text -> Bool
    containsWanted nativeId = wanted `T.isInfixOf` nativeId && nativeId /= wanted

    named :: (Text -> Bool) -> [(ProcessId, Activity)]
    named matches = [pair | pair@(_, a) <- allActivities actVec, maybe False matches (identifierOf a)]

    identifierOf :: Activity -> Maybe Text
    identifierOf a = (\(NativeProcessId nativeId) -> T.toCaseFold nativeId) <$> activityNativeId a

{- | How many characters a query needs before it is read as a fragment of an
identifier rather than as a word.

Measured on the two SimaPro exports 'activitiesIdentifiedBy' cites: below four
characters nothing is ever selective, a three-character fragment naming 41
datasets at the median and never a single one. At four, nine fragments in ten
name exactly one dataset on one export and eight in ten name at most five on
the other.
-}
shortestFragment :: Int
shortestFragment = 4

{- | Docs whose BM25 postings cover every query token (AND), allowing any
fuzzy expansion of a token to satisfy that token (OR within a token). Takes
the expansion rather than the text, so a caller that also ranks expands once.
-}
bm25DocsMatchingName :: BM25T.BM25Index -> [[(Text, Double)]] -> IS.IntSet
bm25DocsMatchingName idx groups =
    intersectAll (map docsForGroup groups)
  where
    docsForGroup g = IS.unions [docsForToken t | (t, _) <- g]
    docsForToken t = case M.lookup t (BM25T.bm25Postings idx) of
        Nothing -> IS.empty
        Just postings -> IS.fromList [docId | (docId, _) <- VU.toList postings]
    intersectAll [] = IS.empty
    intersectAll (x : xs) = foldl IS.intersection x xs

{- | The location table as a filter reads it: every name folded once, and every
place carrying the wider places it was declared inside.

Folded once, because the alternative is folding the whole table again for every
activity a query walks. Held in its own type, because a table folded on one side
and not the other answers differently depending on which side was asked, and
there is no way to see that in a 'M.Map'.
-}
newtype Geographies = Geographies (M.Map Text (S.Set Text))
    deriving (Eq, Show)

{- | Read the declared location table, the one shipped as @data/geographies.csv@
and carried by the database manager.

An entry lists the wider places its data may fall back to, and it lists them all
the way up rather than one step at a time, so a filter is answered by a lookup
and never by a walk. Where a row stops short - @Canary Islands@ names @ES@ and
not @RER@ - the filter stops there too, which is the same reading
'Database.CrossLinking.isSubregionOf' has always taken of the same table.
-}
readGeographies :: M.Map Location [Location] -> Geographies
readGeographies = Geographies . M.fromListWith S.union . map entry . M.toList
  where
    entry :: (Location, [Location]) -> (Text, S.Set Text)
    entry (Location place, wider) = (asked place, S.fromList [asked w | Location w <- wider])

{- | Places that are a fallback rather than a container, as a filter reads them.
The table lists them among the parents of every country, so that a
characterization factor found only for the world can still answer for a country.
A filter asking for one of them is asking for the places written that way, not
for every place on earth.

The same three codes as 'placelessLocations', which is where they are decided;
folded here because that is how a filter compares them.
-}
placeless :: S.Set Text
placeless = S.fromList [asked l | Location l <- placelessLocations]

{- | Does a location answer a geography filter?

A location is a code from a controlled vocabulary rather than free text, and those
codes overlap as text: @GL@ (Greenland) opens @GLO@, @RO@ (Romania) opens @RoW@,
@NO@ (Norway) opens both @NORDEL@ and @Northern Cyprus@. Reading a place out of the
letters another one starts with answers all of those with somewhere nobody asked
for, and says nothing about having done so.

So containment is read from the declared table and from nowhere else: a location
answers when it is the geography asked for, or when the table puts it inside that
geography. @US@ answers for @US-WECC@ and @RER@ for @FR@ because those rows say so,
and a place the table does not know answers for itself alone.
-}
locationAnswers :: Geographies -> Text -> Text -> Bool
locationAnswers (Geographies table) wanted location
    | locationIs wanted location = True
    | S.member here placeless = False
    | otherwise = S.member here (M.findWithDefault S.empty (asked location) table)
  where
    here :: Text
    here = asked wanted

-- | The same question asked of one location only: 'locationAnswers' under @exact@.
locationIs :: Text -> Text -> Bool
locationIs wanted location = asked wanted == asked location

{- | A location as the question is about it: whitespace around a code is not part
of the place, and neither is the case it was typed in. Both filters read it the
same way, or the answer would depend on which of the two was asked.
-}
asked :: Text -> Text
asked = T.toCaseFold . T.strip

{- | Apply geo, product, and classification filters to a pre-built candidate list.
Does NOT touch the name query: callers (BM25 retrieval or name-candidate lookup)
produce the initial list.
-}
applyStructuredFilters ::
    -- | the declared location table, which is what a geography filter reads
    Geographies ->
    Database ->
    -- | geo
    Maybe Text ->
    -- | product
    Maybe Text ->
    -- | classification filters
    [ClassificationFilter] ->
    -- | exactMatch (geo and product filters become case-insensitive equality)
    Bool ->
    [(ProcessId, Activity)] ->
    [(ProcessId, Activity)]
applyStructuredFilters geographies db geoParam productParam classFilters exactMatch candidates =
    let actVec = dbActivities db
        pidx = dbProductSearchIndex db

        -- geography
        geoFiltered = case geoParam of
            Nothing -> candidates
            Just geo
                | exactMatch -> [(pid, a) | (pid, a) <- candidates, locationIs geo (activityLocation a)]
                | otherwise -> [(pid, a) | (pid, a) <- candidates, locationAnswers geographies geo (activityLocation a)]

        getProductNames = referenceProductNames db

        productFiltered = case productParam of
            Nothing -> geoFiltered
            Just prod
                | exactMatch ->
                    let prodFold = T.toCaseFold prod
                     in [(pid, a) | (pid, a) <- geoFiltered, any ((== prodFold) . T.toCaseFold) (getProductNames a)]
                | M.null pidx ->
                    [(pid, a) | (pid, a) <- geoFiltered, allWordsMatch prod getProductNames a]
                | otherwise ->
                    let searchWords = filter (not . T.null) $ T.words (T.toLower prod)
                        wordCandidates w = IS.unions [ids | (key, ids) <- M.toList pidx, T.isInfixOf w key]
                        candidateSet = case map wordCandidates searchWords of
                            [] -> IS.fromList (map (fromIntegral . fst) geoFiltered)
                            (first : rest) -> foldl IS.intersection first rest
                        geoSet = IS.fromList (map (fromIntegral . fst) geoFiltered)
                        hitSet = IS.intersection candidateSet geoSet
                        hitPairs = resolveActivityIds actVec hitSet
                        hitPids = IS.fromList (map (fromIntegral . fst) hitPairs)
                     in -- Preserve the original order of geoFiltered (BM25 score order when BM25-driven).
                        [ (pid, a)
                        | (pid, a) <- geoFiltered
                        , IS.member (fromIntegral pid) hitPids
                        , allWordsMatch prod getProductNames a
                        ]

        -- Filters on one system are alternatives, systems all apply.
        classFiltered =
            let groups = M.elems (M.fromListWith (++) [(clfSystem f, [f]) | f <- classFilters])
                applyGroup acc filters = [(pid, a) | (pid, a) <- acc, any (`classificationMatches` activityClassification a) filters]
             in foldl applyGroup productFiltered groups
     in classFiltered

{- | Search activities by multiple fields (name, geography, product, classification).
Non-BM25 path: name filter is substring AND-of-tokens on activity name only.
Returns (ProcessId, Activity) pairs so callers don't need to re-scan for ProcessId.
-}
findActivitiesByFields :: Geographies -> Database -> Maybe Text -> Maybe Text -> Maybe Text -> [ClassificationFilter] -> Bool -> [(ProcessId, Activity)]
findActivitiesByFields geographies db nameParam geoParam productParam classFilters exactMatch =
    applyStructuredFilters
        geographies
        db
        geoParam
        productParam
        classFilters
        exactMatch
        (findActivityNameCandidates db nameParam exactMatch)

{- | Search flows across the technosphere, biosphere, and waste maps, by the
rule of 'flowMatches'. Result tagged with the flow kind so consumers can
render the appropriate shape via the 'flowKind*' projections in "API.Types".
-}
findFlowsBySynonym :: Database -> FlowQuery -> [FlowKind]
findFlowsBySynonym db query =
    filter (flowMatches query . flowFieldsOf) (allFlows (dbTechFlows db) (dbBioFlows db) (dbWasteFlows db))

{- | What a flow query names, read once: the text as typed; the names the
registry holds for the same substance as the whole query; and the CAS the
query states, or the one a chemical name or formula gives (@N2O@ gives
10024-97-2). A database names nitrous oxide @Dinitrogen monoxide@ with no
synonym of its own, so the words alone find nothing for @N2O@.
-}
data FlowQuery = FlowQuery
    { fqText :: !Text
    , fqHoldsEveryWord :: [Text] -> Bool
    -- ^ 'Normalize.matchesEveryWord' applied to the query once, not once per flow
    , fqSameSubstance :: !(S.Set Text)
    -- ^ normalized as the registry stores its names
    , fqCas :: !(Maybe Text)
    -- ^ as 'casAsked' reads it
    }

{- | The query a text asks, read against a database's registry and the
chemical names. Only the whole query is looked up: the registry and the
chemical names hold whole names, so @N2O fossil@ finds by its words alone.
-}
flowQuery :: Maybe SynonymDB -> ChemSynonyms -> Text -> FlowQuery
flowQuery registry chemicals text =
    FlowQuery
        { fqText = text
        , fqHoldsEveryWord = Normalize.matchesEveryWord text
        , fqSameSubstance = maybe S.empty sameSubstance registry
        , fqCas = casAsked (readCas (fromMaybe text (casOfName chemicals text)))
        }
  where
    sameSubstance :: SynonymDB -> S.Set Text
    sameSubstance syn = maybe S.empty S.fromList (getSynonyms syn =<< lookupSynonymGroup syn text)

{- | What a search compares of a CAS field: the number, or the wrong text a
source wrote in its place, so a flow can be found by the error it carries.
-}
casAsked :: Cas -> Maybe Text
casAsked cas = case cas of
    CasValid number -> Just (casText number)
    CasInvalid raw NotACasShape -> Just (T.strip raw)
    CasInvalid _ (WrongCheckDigit asRead _) -> Just asRead
    CasAbsent -> Nothing

-- | The query a text asks of one database: its registry, and the chemical names the engine reads.
flowQueryIn :: ChemSynonyms -> Database -> Text -> FlowQuery
flowQueryIn chemicals db = flowQuery (dbSynonymDB db) chemicals

-- | A query read by its words alone: no registry, no chemical names, a CAS only as typed.
plainFlowQuery :: Text -> FlowQuery
plainFlowQuery = flowQuery Nothing emptyChemSynonyms

-- | What a flow is recognised by: its names (its own first) and its CAS.
data FlowFields = FlowFields
    { flowFieldNames :: ![Text]
    , flowFieldCas :: !Cas
    }

flowFieldsOf :: FlowKind -> FlowFields
flowFieldsOf flow = FlowFields (flowSearchFields flow) (flowKindCAS flow)

{- | A flow answers a query when every word of the query is in its names
(case-blind, any order, punctuation optional: 'Normalize.matchesEveryWord');
or when one of its names belongs to the registry's class of the whole query,
as a name, never word by word (@Methane, fossil@ and @Methane, biogenic@ stay
apart); or when its CAS is the query's.
-}
flowMatches :: FlowQuery -> FlowFields -> Bool
flowMatches query fields = fqHoldsEveryWord query (flowFieldNames fields) || isTheSubstance query fields

-- | Whether the registry or the CAS says the flow is the substance the query names.
isTheSubstance :: FlowQuery -> FlowFields -> Bool
isTheSubstance FlowQuery{fqSameSubstance = same, fqCas = cas} FlowFields{flowFieldNames = names, flowFieldCas = ownCas} =
    (not (S.null same) && any ((`S.member` same) . normalizeName) names)
        || (isJust cas && cas == casAsked ownCas)

{- | Where a search lists a flow, smallest first: the flow named exactly as
typed; then the flows that are the substance named, which on a real database
would otherwise sink below a dozen @LiMn2O4@ battery products holding @N2O@ in
their name, or the direct air capture plants holding @CO2@; then the names, by
'flowNameRelevance'.
-}
flowRelevance :: FlowQuery -> FlowFields -> Int
flowRelevance query fields
    | isNamedExactly query fields = 0
    | isTheSubstance query fields = 1
    | otherwise = 2 + flowNameRelevance (fqText query) (nameOf (flowFieldNames fields))

-- | Whether the flow's own name is the query as typed, case and surrounding space aside.
isNamedExactly :: FlowQuery -> FlowFields -> Bool
isNamedExactly query fields = folded (fqText query) == folded (nameOf (flowFieldNames fields))
  where
    folded = T.toCaseFold . T.strip

{- | Whether a flow is the substance a query names: by its own name, or as
'isTheSubstance' says. Never word by word, where @methane@ would take
@Methane, dichlorodifluoro-@, a refrigerant thousands of times as warming.
-}
isNamedSubstance :: FlowQuery -> FlowFields -> Bool
isNamedSubstance query fields = isNamedExactly query fields || isTheSubstance query fields

-- | A flow's own name, the first of its searchable fields.
nameOf :: [Text] -> Text
nameOf fs = case fs of
    [] -> ""
    name : _ -> name

-- | Every flow the three maps hold, each tagged with the kind it came from.
allFlows :: TechFlowDB -> BioFlowDB -> WasteFlowDB -> [FlowKind]
allFlows tech bio waste =
    map TechKind (M.elems tech)
        ++ map BioKind (M.elems bio)
        ++ map WasteKind (M.elems waste)

{- | The text a flow answers a search on: its name, then every synonym it
carries. Different words of one query may land in different fields, since a
chemical is often searched by its trade name and its compartment at once.
-}
flowSearchFields :: FlowKind -> [Text]
flowSearchFields flow =
    flowKindName flow : concatMap S.toList (M.elems (flowKindSynonyms flow))

{- | What a name filter keeps of the candidates it was given, each described
by its searchable fields, its own name first ('flowSearchFields' already
orders them that way).

A filter is not a search, and differs on two points. A query naming no word
at all (blank, or punctuation only) filters nothing, where a search for
nothing finds nothing: an argument that names nothing must not empty the
answer. And of everything the query matched, only the closest tier of names
is kept ('flowNameRelevance'): a search relegates a lookalike to a later page,
a filter has no later page, so keeping every tier would mix
@Carbon dioxide, fossil@ and @Carbon dioxide, non-fossil@ into one answer and
leave the caller to notice. Asking for the flow as it is written therefore
returns exactly it, and dropping its punctuation returns the tier that
carries all its words. A flow the registry or the CAS alone reaches holds
none of the words, so it is kept only when no name answers: @N2O@ keeps the
nitrous oxide of an inventory, @water@ still keeps every water flow, not the
few the registry calls plain water.
-}
filterByName :: FlowQuery -> (a -> FlowFields) -> [a] -> [a]
filterByName query fields xs
    | null (Normalize.queryWords (fqText query)) = xs
    | otherwise = [x | (x, tier) <- ranked, tier == closest]
  where
    ranked = [(x, flowNameRelevance (fqText query) (nameOf (flowFieldNames (fields x)))) | x <- xs, flowMatches query (fields x)]
    closest = case map snd ranked of
        [] -> 0 -- nothing matched, so the comprehension above is empty too
        tier : tiers -> foldr min tier tiers

{- | How closely a flow's name answers the query, smallest first: it carries
the query as it was typed, or it carries every word, or it does neither and
was reached some other way (through a synonym, or with the words scattered
over name and synonyms).

Matching word by word widens what comes back a lot, and the result list is
otherwise alphabetical, so on a real database @oil, crude@ pushed the flow
named @Oil, crude@ hundreds of rows down a list an assistant only ever sees
the first page of. Ranking is what keeps the width from costing the answer.
-}
flowNameRelevance :: Text -> Text -> Int
flowNameRelevance query name
    | T.toCaseFold (T.strip query) `T.isInfixOf` folded = 0
    | all ((`T.isInfixOf` folded) . T.toCaseFold) (Normalize.queryWords query) = 1
    | otherwise = 2
  where
    folded = T.toCaseFold name

{- | The names of an activity's reference products, as a filter on the product
reads them. 'exchangeIsReference' covers both a 'ReferenceProduct' (an output)
and a 'ReferenceInput' (what a treatment takes in): leaving the inputs out used
to hide waste treatments from product filters.
-}
referenceProductNames :: Database -> Activity -> [Text]
referenceProductNames db activity =
    [ tfName flow
    | ex <- nonPlainExchanges activity
    , exchangeIsReference ex
    , Just flow <- [M.lookup (exchangeFlowId ex) (dbTechFlows db)]
    ]
