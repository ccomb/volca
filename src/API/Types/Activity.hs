{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}

module API.Types.Activity where

import API.JsonOptions (Stripped (..), parseClosed)
import API.Types.Authoring (ExchangeSelectorAPI)
import API.Types.Common
import Control.DeepSeq (NFData (..))
import Control.Lens ((&), (.~), (?~))
import Data.Aeson
import qualified Data.HashMap.Strict.InsOrd as InsOrdHashMap
import qualified Data.Map as M
import Data.OpenApi (NamedSchema (..), OpenApiType (..), ToSchema (..), declareSchemaRef, properties, required, type_)
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics
import Types (
    BiosphereFlow (..),
    BlockKey,
    Compartment (..),
    DatasetDates (..),
    DocSection (..),
    Exchange,
    ExchangeKind (..),
    NativeActivityType (..),
    NativeProcessId (..),
    Pedigree,
    UUID,
    Uncertainty,
    Unit,
    WasteRole (..),
 )

-- | Where a unit sits in the unit table: its dimension, and how many of the dimension's reference unit one of it is.
data CatalogueMeasure = CatalogueMeasure
    { cmDimension :: [Int] -- exponent vector, in the table's dimension order
    , cmFactor :: Double
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CatalogueMeasure)

-- | One process as a client indexing the database needs it: what it is called, how it is classified, where, and in what unit.
data CatalogueEntry = CatalogueEntry
    { ceProcessId :: Text
    , ceActivityName :: Text
    , ceProductName :: Text -- empty when the reference exchange names a flow the database does not hold, as in a search result
    , ceLocation :: Text
    , ceUnit :: Text -- the reference product's unit as the database writes it
    , ceProductAmount :: Maybe Double -- the amount the source declares for its reference product, negative for a treatment taking in waste; Nothing without a reference
    , ceMeasure :: Maybe CatalogueMeasure -- Nothing when the unit table cannot settle 'ceUnit': unknown, or matching several spellings
    , ceClassification :: M.Map Text Text
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CatalogueEntry)

-- | One page of a catalogue. Every page names the catalogue it was cut from, so a client reading several notices when the database changed under it.
data CataloguePage = CataloguePage
    { cpFingerprint :: Text
    , cpTotal :: Int
    , cpOffset :: Int
    , cpEntries :: [CatalogueEntry]
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CataloguePage)

-- | The fingerprint alone, for a client that only wants to know whether its copy is still current.
newtype CatalogueFingerprint = CatalogueFingerprint {cfFingerprint :: Text}
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CatalogueFingerprint)

-- | Consumer result – ActivitySummary enriched with BFS depth from the queried supplier
data ConsumerResult = ConsumerResult
    { crProcessId :: Text
    , crActivityName :: Text
    , crLocation :: Text
    , crProductName :: Text
    , crProductAmount :: Double
    , crProductUnit :: Text
    , crDepth :: Int -- hops from the queried supplier (1 = direct consumer)
    , crClassifications :: M.Map Text Text -- Classifications (ISIC, CPC, Category, etc.), mirrors SupplyChainEntry
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ConsumerResult)

{- | Wrapper for /consumers responses. Mirrors 'SupplyChainResponse' so clients
have a uniform {entries, edges} shape in both traversal directions. Edges
are only populated when include-edges=true; callers can walk them to
reconstruct supplier-to-consumer paths without a second /path-to round trip.
-}
data ConsumersResponse = ConsumersResponse
    { crrResults :: !(SearchResults ConsumerResult)
    , crrEdges :: ![SupplyChainEdge]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ConsumersResponse)

{- | Enhanced flow information for search results (now includes synonyms).

'fsrKind' is what tells a product apart from a substance. Without it the two
are told apart only by an empty 'fsrCategory', which a waste flow has as well.
-}
data FlowSearchResult = FlowSearchResult
    { fsrId :: UUID
    , fsrName :: Text
    , fsrKind :: ExchangeKind
    , fsrCategory :: Text -- Medium only (e.g. "soil"), never the sub-compartment
    , fsrCompartment :: Maybe Text -- Sub-compartment (e.g. "agricultural")
    , fsrUnitName :: Text
    , fsrCas :: Maybe Text -- The CAS number the database states of it, or the text it has in its place when that is not one
    , fsrSynonyms :: M.Map Text [Text] -- Synonyms by language (converted from Set to List for JSON)
    , fsrProducerCount :: Maybe Int -- How many activities make this product; Nothing where not counted (an emission, whose emitters the flow's activities list; a waste), never 0 as a stand-in
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped FlowSearchResult)

{- | How many of each thing one query finds, for the three tabs of a search
box. Disjoint, and together they cover the database.
-}
data SearchCountsAPI = SearchCountsAPI
    { scaProcesses :: Int -- Activity rows, what you search, get and score
    , scaProducts :: Int -- Technosphere flows: what one activity makes and another consumes
    , scaFlows :: Int -- Biosphere and waste flows: what is exchanged with nature or discarded
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SearchCountsAPI)

-- | Inventory export data structures
data InventoryExport = InventoryExport
    { ieMetadata :: InventoryMetadata
    , ieFunctionalUnit :: FunctionalUnit -- What the flow quantities are for: one unit of the reference product
    , ieFlows :: [InventoryFlowDetail]
    , ieStatistics :: InventoryStatistics
    , ieCutoffInputs :: [CutoffInput] -- The cut-off inputs: the product inputs this calculation counted as zero, no loaded database supplying them
    , ieWithheldCutoffs :: [WithheldCutoffs] -- The cut-off inputs inside each database whose licence keeps its detail to itself, the one asked included, counted
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped InventoryExport)

data InventoryMetadata = InventoryMetadata
    { imRootActivity :: ActivitySummary
    , imTotalFlows :: Int
    , imMatchedFlows :: Int -- The flows a name filter kept, before a limit; the total without one
    , imEmissionFlows :: Int -- Biosphere outputs (negative environmental impact)
    , imResourceFlows :: Int -- Biosphere inputs (resource extraction)
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped InventoryMetadata)

data InventoryFlowDetail = InventoryFlowDetail
    { ifdFlow :: BiosphereFlow -- Inventory flows are always biosphere
    , ifdQuantity :: Double
    , ifdUnitName :: Text
    , ifdIsEmission :: Bool -- True for emissions, False for resource extraction
    , ifdCategory :: Text -- Flow category for grouping
    , ifdLocation :: Maybe Text -- The place its lines are read at, when they have one of their own: the place a line states, its process's included, else the one its flow's name ends in (an "Ammonia, FR" row says FR); a flow listed country by country is one line per country
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped InventoryFlowDetail)

data InventoryStatistics = InventoryStatistics
    { isTotalQuantity :: Double -- Sum of absolute values
    , isEmissionQuantity :: Double -- Sum of emissions (should be positive)
    , isResourceQuantity :: Double -- Sum of resource extraction (should be positive)
    , isTopCategories :: [(Text, Int)] -- Top flow categories by count
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped InventoryStatistics)

-- | Tree export data structures for visualization
data TreeExport = TreeExport
    { teTree :: TreeMetadata
    , teNodes :: M.Map Text ExportNode -- Changed to Text (ProcessId format)
    , teEdges :: [TreeEdge]
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped TreeExport)

data TreeMetadata = TreeMetadata
    { tmRootId :: Text -- Changed to Text (ProcessId format)
    , tmMaxDepth :: Int
    , tmTotalNodes :: Int
    , tmLoopNodes :: Int
    , tmLeafNodes :: Int
    , tmExpandableNodes :: Int -- Nodes that could expand further
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped TreeMetadata)

{- | One node of a tree export. Every node names the row it sits at, in
ProcessId format, save a 'MissingNode': it stands for a link no row satisfies,
so it has none to name and wears "missing:" and the activity identifier
instead. Anything reading an id as a process id has to allow for that one, here
and on the two ends of an edge.
-}
data ExportNode = ExportNode
    { enId :: Text -- ProcessId format, or "missing:<activityUUID>" on a MissingNode
    , enName :: Text
    , enDescription :: [Text]
    , enLocation :: Text
    , enUnit :: Text
    , enNodeType :: NodeType
    , enDepth :: Int
    , enLoopTarget :: Maybe Text -- ProcessId format; set on a LoopNode alone
    , enParentId :: Maybe Text -- Node id of the parent, for navigation back up
    , enChildrenCount :: Int -- Number of potential children for expandability
    , enCompartment :: Maybe Text -- Biosphere compartment (air/water/soil), only for BiosphereNodes
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ExportNode)

data NodeType = ActivityNode | LoopNode | MissingNode | BiosphereEmissionNode | BiosphereResourceNode
    deriving (Eq, Show, Generic)
    deriving anyclass (ToSchema)

data EdgeType = TechnosphereEdge | BiosphereEmissionEdge | BiosphereResourceEdge
    deriving (Eq, Show, Generic)
    deriving anyclass (ToSchema)

data TreeEdge = TreeEdge
    { teFrom :: Text -- Node id, as ExportNode carries it
    , teTo :: Text -- Node id, as ExportNode carries it
    , teFlow :: FlowInfo
    , teQuantity :: Double
    , teUnit :: Text
    , teEdgeType :: EdgeType -- Type of edge (technosphere or biosphere)
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped TreeEdge)

data FlowInfo = FlowInfo
    { fiId :: UUID
    , fiName :: Text
    , fiCategory :: Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped FlowInfo)

-- | Graph export data structures for network visualization
data GraphExport = GraphExport
    { geNodes :: [GraphNode]
    , geEdges :: [GraphEdge]
    , geUnitGroups :: M.Map Text Text -- Unit to unit group mapping
    , geFunctionalUnit :: FunctionalUnit -- What the cumulative amounts of the nodes are for
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped GraphExport)

data GraphNode = GraphNode
    { gnNodeId :: Int -- Numeric ID for efficient frontend processing
    , gnLabel :: Text -- Activity name
    , gnValue :: Double -- Cumulative amount from factorized matrix
    , gnUnit :: Text -- Unit (kg, MJ, etc.)
    , gnProcessId :: Text -- Original ProcessId for linking
    , gnLocation :: Text -- Geography
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped GraphNode)

data GraphEdge = GraphEdge
    { geSource :: Int -- Source node ID
    , geTarget :: Int -- Target node ID
    , geValue :: Double -- Direct flow amount from technosphere matrix
    , geUnit :: Text -- Flow unit
    , geFlowName :: Text -- Name of the flow
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped GraphEdge)

{- | Lightweight flow information for lists. Carries either a tech or a bio
flow; the @ApiFlow@ tag is the wire discriminator.
-}
data FlowSummary = FlowSummary
    { fsFlow :: ApiFlow
    , fsUnitName :: Text -- Unit name for the flow
    , fsUsageCount :: Int -- How many activities use this flow
    , fsRole :: FlowRole -- Role in this specific activity
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped FlowSummary)

-- | Role of a flow in a specific activity context
data FlowRole = InputFlow | OutputFlow | ReferenceProductFlow
    deriving (Show, Generic)
    deriving anyclass (ToSchema)

{- | Which side of a flow the caller is asking about: the activities that make
it, the ones that use it, or both.

The two questions have different answers and only one of them is "how is this
product made". 'EitherSide' is what the route answered before it could be
asked, and stays its default.
-}
data ProducerFilter = ProducersOnly | ConsumersOnly | EitherSide
    deriving (Eq, Show)

{- | Read the @role@ query parameter. An absent parameter is 'EitherSide'; an
unrecognised one is 'Nothing', so the route can refuse it rather than quietly
answer a different question.
-}
parseProducerFilter :: Maybe Text -> Maybe ProducerFilter
parseProducerFilter mRole = case mRole of
    Nothing -> Just EitherSide
    Just "producer" -> Just ProducersOnly
    Just "consumer" -> Just ConsumersOnly
    Just "any" -> Just EitherSide
    Just _ -> Nothing

{- | Supply chain response – all upstream activities with scaling factors, each
counted for one unit of the root's reference product, which
'scrFunctionalUnit' names. The root's declared amount stays on 'scrRoot' as
what the dataset says, and no quantity here is multiplied by it.
-}
data SupplyChainResponse = SupplyChainResponse
    { scrRoot :: ActivitySummary
    , scrFunctionalUnit :: FunctionalUnit -- What the quantities are for: one unit of the reference product
    , scrTotalActivities :: Int
    , scrFilteredActivities :: Int
    , scrSupplyChain :: [SupplyChainEntry]
    , scrEdges :: [SupplyChainEdge]
    , scrWithheldDatabases :: [WithheldProcesses] -- Not in the chain above nor in its counts but the total
    , scrWithheldInputs :: [WithheldInput]
    , scrCutoffInputs :: [CutoffInput] -- The cut-off inputs: the product inputs this calculation counted as zero, no loaded database supplying them, over the chain the walk reached
    , scrWithheldCutoffs :: [WithheldCutoffs] -- The cut-off inputs inside each database whose licence keeps its detail to itself, the one asked included, counted
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped SupplyChainResponse)

{- | A listed process that takes inputs from a database whose licence keeps the
amounts of its exchanges. Its edges to that database are not listed, so this
is what tells a reader drawing the chain that part of the process's weight
comes from there, and not from the process itself. Listed with the edges only.
-}
data WithheldInput = WithheldInput
    { wiConsumer :: Text -- processId, as an edge names it
    , wiDatabase :: Text
    }
    deriving (Eq, Ord, Generic)
    deriving (ToJSON, ToSchema) via (Stripped WithheldInput)

{- | A single entry in the supply chain. @sceProcessId@ is bare for entries
from the root DB and qualified (@"dbName::pid"@) for entries reached via
a cross-DB link. @sceDatabaseName@ carries the same information in a
dedicated field so the UI can render a Database column without parsing.
-}
data SupplyChainEntry = SupplyChainEntry
    { sceProcessId :: Text
    , sceDatabaseName :: Text -- database the entry lives in
    , sceActivityName :: Text
    , sceLocation :: Text
    , sceQuantityPerUnit :: Double -- cumulative output of this process for one unit of the root's reference product, in 'sceUnit'
    , sceUnit :: Text
    , sceScalingFactor :: Double -- raw value from scaling vector
    , sceClassifications :: M.Map Text Text -- Classifications (ISIC, CPC, Category, etc.)
    , sceDepth :: Int -- shortest path distance from root (BFS)
    , sceUpstreamCount :: Int -- number of direct consumers of this entry inside the chain
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped SupplyChainEntry)

-- | An edge in the upstream supply chain subgraph
data SupplyChainEdge = SupplyChainEdge
    { sceEdgeFrom :: Text -- supplier processId
    , sceEdgeFromDb :: Text -- supplier database name
    , sceEdgeTo :: Text -- consumer processId
    , sceEdgeToDb :: Text -- consumer database name
    , sceEdgeAmount :: Double -- technosphere coefficient
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplyChainEdge)

{- | The consumers, inside one root's upstream, of one process it lists: who
buys it, how much of its quantity each one accounts for, and on which lines.
-}
data ChainConsumers = ChainConsumers
    { chcProcess :: SupplyChainEntry -- the process asked about, as the upstream lists it
    , chcConsumers :: [ChainConsumer]
    , chcUnexplained :: Maybe Unexplained -- the part of the quantity no listed consumer accounts for, when there is one
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ChainConsumers)

data ChainConsumer = ChainConsumer
    { chnProcess :: SupplyChainEntry -- the consumer, as the upstream lists it; the root is listed at depth 0
    , chnAmount :: Double -- its part of the asked process's quantity, in that process's unit, for one unit of the root's product
    , chnLines :: [ExchangeWithUnit] -- its lines buying the asked process, as its own page shows them; none when no line names that supplier, and none for what a swap moved onto it, which the amount counts
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ChainConsumer)

{- | What the listed consumers leave of a quantity: consumers in databases
whose licence keeps their amounts are not listed, and links in different units
to one supplier can leave a small rest.
-}
data Unexplained = Unexplained
    { unxAmount :: Double
    , unxWithheld :: [Text] -- the databases of the upstream whose licence keeps their amounts
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped Unexplained)

{- | Request body for POST endpoints that accept substitutions and parameter
values. The parameters are set first, then the substitutions are made on the
database at those values.
-}
data SubstitutionRequest = SubstitutionRequest
    { srSubstitutions :: [Substitution]
    , srParameters :: [ParameterValue]
    }
    deriving (Generic)

-- | A list left unstated is a list of nothing: a request that only sets parameters substitutes nothing.
instance FromJSON SubstitutionRequest where
    parseJSON = withObject "SubstitutionRequest" $ \o ->
        SubstitutionRequest
            <$> o .:? "substitutions" .!= []
            <*> o .:? "parameters" .!= []

instance ToSchema SubstitutionRequest where
    declareNamedSchema _ = do
        substitutions <- declareSchemaRef (Proxy :: Proxy [Substitution])
        parameters <- declareSchemaRef (Proxy :: Proxy [ParameterValue])
        pure $
            NamedSchema (Just "SubstitutionRequest") $
                mempty
                    & type_ ?~ OpenApiObject
                    & properties .~ InsOrdHashMap.fromList [("substitutions", substitutions), ("parameters", parameters)]

{- | A value for one input parameter: without @process@, the database's
parameter; with it, that process's own. A field the type does not have is
refused, since a misspelt @process@ read as absent would set the database's.
-}
data ParameterValue = ParameterValue
    { pvProcess :: Maybe Text
    , pvName :: Text
    , pvValue :: Double
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ParameterValue)

instance FromJSON ParameterValue where
    parseJSON = parseClosed

{- | A scenario of a database: its name, its values, and why those no
longer apply when an edit of the database since made them stale.
-}
data ScenarioAPI = ScenarioAPI
    { saName :: Text
    , saParameters :: [ParameterValue]
    , saProblem :: Maybe Text
    , saShipped :: Bool
    -- ^ It ships with the database, which comes back with it at every load: it cannot be dropped or replaced.
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ScenarioAPI)

-- | The values a scenario saves.
newtype ScenarioSaveRequest = ScenarioSaveRequest
    { ssrParameters :: [ParameterValue]
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ScenarioSaveRequest)

instance FromJSON ScenarioSaveRequest where
    parseJSON = parseClosed

{- | Scope of a supplier substitution.

* 'OneEdge' carries the consumer 'ProcessId' ref and replaces the supplier
  on that single technosphere edge – the historical per-edge behaviour.
* 'AllConsumers' replaces @from@ by @to@ on __every__ consumer that sources
  from @from@, as one rank-1 update. @from@ must live in the root DB.

On the wire the scope is the optional @consumer@ field: present →
'OneEdge', absent → 'AllConsumers'. Making it a sum type keeps the
applicator's dispatch total (no "is the consumer empty?" guard).
-}
data SubstitutionScope
    = OneEdge Text
    | AllConsumers

{- | A single supplier substitution.

@subFrom@/@subTo@ are 'ProcessId' texts, either bare @"actUUID_prodUUID"@
(resolved in the URL's database, i.e. the root DB) or in the cross-DB
qualified form @"dbName::actUUID_prodUUID"@ (resolved against the named
dep DB). See 'parseSubRef'. The 'OneEdge' consumer ref follows the same
bare/qualified rule and may live in the root DB or any loaded, reachable
dep DB; the per-level applicator dispatches to the right database.
-}
data Substitution = Substitution
    { subFrom :: Text -- Original supplier ProcessId (bare or dbName::pid)
    , subTo :: Text -- Replacement supplier ProcessId (bare or dbName::pid)
    , subScope :: SubstitutionScope -- Per-edge consumer, or all consumers
    }

{- | The DB-qualified ref that decides which recursion level processes a
substitution: the consumer for 'OneEdge', the replaced supplier @from@ for
'AllConsumers' (whose consumers are enumerated where @from@ lives).
-}
subAnchorRef :: Substitution -> Text
subAnchorRef sub = case subScope sub of
    OneEdge cRef -> cRef
    AllConsumers -> subFrom sub

{- | @consumer@ present → 'OneEdge'; absent or @null@ → 'AllConsumers' (global
swap). An empty-string @consumer@ is taken literally as a 'OneEdge' ref and
fails to resolve, never silently promoted to a global swap.
-}
instance FromJSON Substitution where
    parseJSON = withObject "Substitution" $ \o ->
        Substitution
            <$> o .: "from"
            <*> o .: "to"
            <*> (maybe AllConsumers OneEdge <$> o .:? "consumer")

-- | As a request sends it: no @consumer@ for a global swap.
instance ToJSON Substitution where
    toJSON sub =
        object $
            ["from" .= subFrom sub, "to" .= subTo sub]
                <> case subScope sub of
                    OneEdge consumer -> ["consumer" .= consumer]
                    AllConsumers -> []

instance NFData Substitution where
    rnf (Substitution old new scope) = rnf old `seq` rnf new `seq` rnf scope

instance NFData SubstitutionScope where
    rnf (OneEdge consumer) = rnf consumer
    rnf AllConsumers = ()

instance NFData ParameterValue

-- | @from@/@to@ required; @consumer@ optional (omit for a global swap).
instance ToSchema Substitution where
    declareNamedSchema _ = do
        textRef <- declareSchemaRef (Proxy :: Proxy Text)
        pure $
            NamedSchema (Just "Substitution") $
                mempty
                    & type_ ?~ OpenApiObject
                    & properties
                        .~ InsOrdHashMap.fromList
                            [ ("from", textRef)
                            , ("to", textRef)
                            , ("consumer", textRef)
                            ]
                    & required .~ ["from", "to"]

{- | Name of the request-level "root" database – the DB extracted from the
URL path and the implicit target of any bare 'ProcessId' (one without the
@"dbName::"@ qualifier).

The newtype exists so that the recursive substitution walker cannot
accidentally confuse the *root* DB (where bare refs are resolved, per the
'Substitution' docstring) with the *current* DB being visited during the
descent – they are different concepts and were previously both plain
'Text', which caused a real bug where bare consumers were retried in
every dep DB.
-}
newtype RootDb = RootDb {unRootDb :: Text}
    deriving (Eq, Show)

{- | Name of the database currently being visited by the recursive
substitution walker – distinct from 'RootDb' precisely so that the
@thisDb@/@rootDb@ argument pair cannot be silently swapped.
-}
newtype ThisDb = ThisDb {unThisDb :: Text}
    deriving (Eq, Show)

{- | Parse a substitution reference into @(targetDB, bare pid)@. A bare
@"actUUID_prodUUID"@ resolves in the caller-supplied root DB; a qualified
@"dbName::actUUID_prodUUID"@ resolves in @dbName@. The @::@ separator is
unambiguous because UUIDs contain no colons.
-}
parseSubRef :: RootDb -> Text -> (Text, Text)
parseSubRef (RootDb rootDb) raw = case T.breakOn (T.pack "::") raw of
    (pid, rest)
        | T.null rest -> (rootDb, pid)
        | otherwise -> (pid, T.drop 2 rest)

{- | Exchange with unit and flow information for API responses.
Compartment is biosphere-only; technosphere exchanges have no taxonomy here
(their classification lives on the producing activity).
-}
data ExchangeWithUnit = ExchangeWithUnit
    { ewuPosition :: Int -- Position among the activity's exchanges, which names the line in what each line adds to a score
    , ewuExchange :: Exchange
    , ewuUnitName :: Text -- Unit name for the exchange
    , ewuFlowName :: Text -- Name of the flow being exchanged
    , ewuCompartment :: Maybe Compartment -- Biosphere compartment, Nothing for technosphere
    , ewuCas :: Maybe Text -- The flow's CAS number, or the text the database has in its place when that is not one
    , ewuTargetActivityName :: Maybe Text -- Supplier, or the treatment a waste goes to; Nothing on a biosphere line
    , ewuTargetLocation :: Maybe Text -- Location of that activity
    , ewuTargetProcessId :: Maybe Text -- ProcessId for navigation (activityUUID_productUUID)
    , ewuWasteRole :: Maybe WasteRole -- What a waste line does; Nothing on every other kind
    , ewuExComment :: Maybe Text -- Free-text per-exchange comment (mirrors exchangeComment)
    , ewuPedigree :: Maybe Pedigree -- LCA data-quality scores when available (mirrors exchangePedigree)
    , ewuSelector :: Maybe ExchangeSelectorAPI -- What an edit names this line by; Nothing on the product side, which no edit reaches
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExchangeWithUnit)

{- | An exchange named without its amount: what a reader sees of a dataset whose
licence keeps the amounts of its exchanges to itself. Enough to tell what the
process is made of, not to rebuild it.
-}
data ExchangeName = ExchangeName
    { xnFlowName :: Text
    , xnUnitName :: Text
    , xnKind :: ExchangeKind
    , xnIsInput :: Bool
    , xnCompartment :: Maybe Compartment -- Biosphere compartment, Nothing for technosphere
    , xnTargetActivityName :: Maybe Text -- Supplier, or the treatment a waste goes to
    , xnTargetLocation :: Maybe Text
    , xnTargetProcessId :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExchangeName)

-- | The exchanges of a dataset whose licence keeps their amounts, and why.
data WithheldExchanges = WithheldExchanges
    { weReason :: Text
    , weLines :: [ExchangeName]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped WithheldExchanges)

-- | When a dataset says its data holds, and which version of it this is.
data EditionAPI = EditionAPI
    { edaReferenceYear :: Maybe Int -- The year the data stands for, or the first of its period
    , edaValidUntil :: Maybe Int -- The last year it holds for
    , edaVersion :: Maybe Text -- As ILCD writes one, 01.02.003
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped EditionAPI)

-- | The process of several products, kept as it was written, that a process comes from or is itself.
data WholeProcessAPI = WholeProcessAPI
    { wpaProcessId :: Text -- What reads it: the bare identifier of its activity
    , wpaSharedBy :: BlockKey -- What its amounts are shared by between its products
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped WholeProcessAPI)

-- | One row of the table a recipe makes a process from.
data VariantAPI = VariantAPI
    { vraRecipe :: Text
    , vraVariant :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped VariantAPI)

-- | Activity information optimized for API responses
data ActivityForAPI = ActivityForAPI
    { pfaProcessId :: Text -- ProcessId format: "activityUUID_productUUID", or the bare activityUUID of a whole process
    , pfaActivityName :: Text
    , pfaDescription :: [Text] -- Description par paragraphes
    , pfaDocumentation :: [DocSection] -- Provenance the dataset states about itself (source, technology, review); empty when the format records none
    , pfaDates :: DatasetDates -- The days the dataset says it was created, last revised, or written without saying which
    , pfaEdition :: EditionAPI -- The years the dataset's data holds for, and its version
    , pfaQualityRating :: M.Map Text Text -- The criteria of its quality rating an expert rated, each by its name (inventoryValues.precision): "2.5", or "not applicable"
    , pfaSynonyms :: M.Map Text (S.Set Text) -- Synonymes par langue
    , pfaClassifications :: M.Map Text Text -- Classifications (ISIC, CPC, etc.)
    , pfaLocation :: Text
    , pfaUnit :: Text -- Unité de référence
    , pfaProductName :: Maybe Text -- Name of the reference product (output)
    , pfaProductAmount :: Maybe Double -- Amount of reference product
    , pfaProductUnit :: Maybe Text -- Unit of reference product
    , pfaAllProducts :: [ActivitySummary] -- All products from same activityUUID
    , pfaExchanges :: [ExchangeWithUnit] -- Exchanges with unit names
    , pfaNativeType :: Maybe NativeActivityType -- Source-native activity type
    , pfaWithheld :: Maybe WithheldExchanges -- Set when the licence keeps the amounts to itself: then the exchanges and both parameter lists are empty, and these name the exchanges
    , pfaParameters :: [ParameterAPI] -- The names its formulas read that the process defines itself
    , pfaDatabaseParameters :: [ParameterAPI] -- The names its formulas read from its database, those the process does not define
    , pfaNativeId :: Maybe NativeProcessId -- The identifier the source gave the dataset block this came out of (SimaPro's "Process identifier", EcoSpold 1's dataset number); Nothing when the format has none, and when the format's identifier is the activity UUID the process id already spells
    , pfaWholeProcess :: Maybe WholeProcessAPI -- Set on a whole process and on the process of each of its products; Nothing on any other
    , pfaMadeBy :: Maybe VariantAPI -- What the database's process model computes it from; Nothing on a process written or read from files
    , pfaWrittenHere :: Bool -- Written in Volca, whose name and place give it its identifier, rather than read from a file: only such a process can be given other products
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivityForAPI)

-- | A parameter: its value at the dataset's defaults, the formula giving it when it is calculated, how it may vary when it is an input.
data ParameterAPI = ParameterAPI
    { prmName :: Text
    , prmValue :: Maybe Double -- Nothing for a calculated parameter whose formula gives none
    , prmFormula :: Maybe Text -- In Volca's formula language; Nothing for an input parameter
    , prmUnit :: Maybe Text -- As the source spells it
    , prmDescription :: Text
    , prmUncertainty :: Maybe Uncertainty -- An input parameter's only: a calculated one varies with what it reads
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ParameterAPI)

-- | Streamlined activity information - core data only
data ActivityInfo = ActivityInfo
    { piActivity :: ActivityForAPI -- Enhanced activity with unit names
    , piMetadata :: ActivityMetadata -- Extended metadata
    , piStatistics :: ActivityStats -- Usage statistics
    , piLinks :: ActivityLinks -- Links to sub-resources
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivityInfo)

-- | Extended activity metadata
data ActivityMetadata = ActivityMetadata
    { pmTotalFlows :: Int -- Number of unique flows used
    , pmTechnosphereInputs :: Int -- Count of technosphere inputs
    , pmBiosphereExchanges :: Int -- Count of biosphere exchanges (strict: excludes waste)
    , pmWasteExchangesLinked :: Int -- Waste exchanges resolved to a treatment activity
    , pmWasteExchangesOrphan :: Int -- Cut-off waste exchanges (no modelled treatment)
    , pmHasReferenceProduct :: Bool -- Whether activity has reference product
    , pmReferenceProductFlow :: Maybe UUID -- Flow ID of reference product
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivityMetadata)

-- | Links to related resources
data ActivityLinks = ActivityLinks
    { plFlowsUrl :: Text -- URL to flows endpoint
    , plInputsUrl :: Text -- URL to inputs endpoint
    , plOutputsUrl :: Text -- URL to outputs endpoint
    , plReferenceProductUrl :: Maybe Text -- URL to reference product (if exists)
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivityLinks)

-- | Activity statistics
data ActivityStats = ActivityStats
    { psInputCount :: Int
    , psOutputCount :: Int
    , psTotalExchanges :: Int
    , psLocation :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivityStats)

-- | Flow with additional metadata. Carries either a tech or bio flow.
data FlowDetail = FlowDetail
    { fdFlow :: ApiFlow
    , fdUnitName :: Text -- Unit name for the flow
    , fdUsageCount :: Int -- How many activities use this flow
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped FlowDetail)

{- | Exchange with flow, unit, and target activity information.
The carried flow's variant lines up with the Exchange variant.
-}
data ExchangeDetail = ExchangeDetail
    { edExchange :: Exchange
    , edFlow :: ApiFlow
    , edFlowUnitName :: Text -- Unit name for the flow's default unit
    , edUnit :: Unit -- Unit information for the exchange
    , edExchangeUnitName :: Text -- Unit name for the exchange's specific unit
    , edTargetActivity :: Maybe ActivitySummary -- Target activity for technosphere inputs
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ExchangeDetail)

-- | A single filter entry returned in a preset
data ClassificationEntryInfo = ClassificationEntryInfo
    { ceiSystem :: !Text
    , ceiValue :: !Text
    , ceiMode :: !Text -- "exact" or "contains"
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped ClassificationEntryInfo)

-- | A named filter preset (from TOML config)
data ClassificationPresetInfo = ClassificationPresetInfo
    { cpiName :: !Text
    , cpiLabel :: !Text
    , cpiDescription :: !(Maybe Text)
    , cpiFilters :: ![ClassificationEntryInfo]
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped ClassificationPresetInfo)

-- | Classification system with its values for browsing/filtering
data ClassificationSystem = ClassificationSystem
    { csName :: Text -- e.g. "ISIC rev.4 ecoinvent", "CPC", "HS2017"
    , csValues :: [Text] -- Distinct values, sorted
    , csActivityCount :: Int -- How many activities have this system
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ClassificationSystem)

{- | Result of an /activity/{pid}/aggregate call.

A SQL-group-by-style aggregation over exchanges, supply chain entries, or
biosphere flows, depending on the requested scope. Every scope counts for one
unit of the activity's reference product, which 'aggFunctionalUnit' names.
-}
data Aggregation = Aggregation
    { aggScope :: Text -- echoed scope: "direct" | "supply_chain" | "biosphere" | "consumption"
    , aggFunctionalUnit :: FunctionalUnit -- what one unit of the amounts below is
    , aggFilteredTotalPerUnit :: Double -- total summed across all matching items (after filters)
    , aggFilteredUnit :: Maybe Text -- Nothing when matched items have heterogeneous units
    , aggFilteredCount :: Int -- count of items matching the filters
    , aggGroups :: [AggregationGroup] -- one entry per group_by bucket (empty when group_by omitted)
    , aggWithheldDatabases :: [WithheldProcesses] -- Not in the total, the count nor the groups
    , aggCutoffInputs :: [CutoffInput] -- The cut-off inputs: the product inputs this calculation counted as zero, no loaded database supplying them; empty for the direct scope, which solves nothing
    , aggWithheldCutoffs :: [WithheldCutoffs] -- The cut-off inputs inside each database whose licence keeps its detail to itself, the one asked included, counted
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped Aggregation)

-- | One bucket in an aggregation result.
data AggregationGroup = AggregationGroup
    { aggKey :: Text
    , aggQuantityPerUnit :: Double
    , aggUnit :: Maybe Text -- Nothing when group's items are heterogeneous
    , aggShare :: Maybe Double -- only set when aggregate=share
    , aggCount :: Int
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped AggregationGroup)

instance ToJSON NodeType
instance ToJSON EdgeType
instance ToJSON FlowRole
