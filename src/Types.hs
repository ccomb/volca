{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Types (
    module Types,
    UUID,
    module Matrix.Triples,
    module Matrix.Biosphere,
    module Spread,
    module QualityRating,
) where

import API.JsonOptions (Stripped (..), strippedSchemaOptions)
import Control.Applicative ((<|>))
import Control.DeepSeq (NFData)
import Control.Monad (mfilter, when, (<=<), (>=>))
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, withText, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, Parser)
import Data.Int (Int32)
import qualified Data.IntSet as IS
import qualified Data.Map as M
import qualified Data.Map.Strict as MS
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import Data.Store (Peek, Size (..), Store (..))
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime (..), getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Data.Time.LocalTime (TimeOfDay)
import Data.Typeable (Typeable)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Database.RecipeFile (RecipeBook, RecipeName, RowKey, SupplierHome (..), Variant (..), emptyBook)
import GHC.Generics (Generic, Rep)
import Matrix.Biosphere
import Matrix.Triples
import PackedLines (AtPosition, Packable (..), PackedLines, keptLines, keptLinesAt, pack, unpack, unpackWith)
import QualityRating
import Spread

import Control.Lens ((%~), (&), (.~), (?~))
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (fromRight, lefts)
import Data.Foldable (toList)
import Data.Functor (void)
import qualified Data.HashMap.Strict.InsOrd as InsOrdHashMap
import Data.List (find, nub, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.OpenApi (Definitions, NamedSchema (..), OpenApiType (..), Referenced (..), Schema, ToSchema (..), declareSchemaRef, enum_, genericDeclareNamedSchema, oneOf, properties, required, type_)
import Data.OpenApi.Declare (Declare)
import Data.OpenApi.Internal.Schema (GToSchema)
import Data.Ord (Down (..))
import qualified Expr
import Search.BM25.Types (BM25Index)
import SubstanceRegistry (CASNumber, Cas (..), NormName (..), validCas)
import SynonymDB (normalizeName)
import SynonymDB.Types (SynonymDB)
import UnitConversion (UnitConfig)

-- | Orphan Store instance for UUID (16 bytes, host-native word order)
instance Store UUID where
    size = ConstSize 16
    poke uuid =
        let (a, b, c, d) = UUID.toWords uuid
         in poke a >> poke b >> poke c >> poke d
    peek = UUID.fromWords <$> peek <*> peek <*> peek <*> peek

-- Note: UUID is now Data.UUID.UUID (16 bytes) instead of Text (~80+ bytes)
-- This saves ~2-3GB of RAM by reducing memory footprint from ~100,000+ UUID instances
-- NFData instance is provided by the uuid package; Store instance defined above

{- | Process identifier - compact Int32 index for efficient matrix operations
Maps to (activityUUID, productUUID) via Database.dbProcessIdTable
Based on EcoSpold filename pattern {activity_uuid}_{product_uuid}.spold
-}
type ProcessId = Int32

{- | The (activity, product) pair a process is. 'ProcessId' is the matrix row
index for that pair inside one database; a 'ProcessRef' is the pair itself,
which is what travels – over the wire, in a @.spold@ file name, in an ILCD
process identifier.

Named fields rather than a bare @(UUID, UUID)@ because the two halves are
indistinguishable to the compiler, and a swapped pair produces a reference
that is well-formed and wrong.
-}
data ProcessRef = ProcessRef
    { prActivity :: !UUID
    , prProduct :: !UUID
    }
    deriving (Eq, Ord, Show, Generic, NFData, Store)

{- | The medium a biosphere flow exchanges with.

Every format spells these differently and none of them spells more than these:
EcoSpold 2 writes @natural resource@ where SimaPro writes @Raw@ and EcoSpold 1
writes @resource@, and the whole vocabulary observed across EcoSpold 1 and 2,
SimaPro CSV and ILCD is the constructors below. Holding it as text meant
two databases loaded side by side described one physical flow with two strings,
and every reader and writer that needed them to agree carried its own list of
spellings. The medium is the closed part; the subcompartment underneath it
("high. pop.", "river water") is genuinely open and stays 'Text'.

'Economic', 'InventoryIndicator', 'Waste', 'Social' and 'Immaterial' are not media in the physical
sense. They are what the sources file those flows under, and a flow has to keep
saying which it is for the readers and writers that bucket by medium.
-}
data Medium
    = Air
    | Water
    | Soil
    | NaturalResource
    | InventoryIndicator
    | Economic
    | {- | Waste that leaves the system with no treatment modelled for it, so
      no activity produces or consumes it. SimaPro files these in their own
      section and a method characterizes them under this name, which is why
      they are elementary flows rather than a demand on the technosphere.
      Waste that IS sent to treatment keeps its producer and stays on the
      technosphere side.
      -}
      Waste
    | {- | What a consequential system model files the flows it tracks outside
      the physical environment under, such as residual wood or the venting of
      a gas.
      -}
      Social
    | {- | What the sources file the flows that carry no matter under, such as
      the noise of a lorry: EcoSpold 1 and SimaPro call them @non material
      emissions@, openLCA @Immaterial emission@.
      -}
      Immaterial
    deriving (Eq, Ord, Show, Enum, Bounded, Generic, NFData, Store)
    deriving anyclass (ToSchema)

{- | The one spelling the engine says out loud: on the wire, in an identity, and
wherever a medium is compared to itself. A file's own spelling belongs to the
writer that emits that format, not here.
-}
mediumText :: Medium -> Text
mediumText = \case
    Air -> "air"
    Water -> "water"
    Soil -> "soil"
    NaturalResource -> "natural resource"
    InventoryIndicator -> "inventory indicator"
    Economic -> "economic"
    Waste -> "waste"
    Social -> "social"
    Immaterial -> "immaterial emission"

{- | Read a medium as any format writes it. Case and surrounding space are
ignored; @raw@, @resource@ and @resources@ are the three ways the formats name
'NaturalResource', and a file that states the direction as well as the medium
(@emissions to air@, or @emission to air@ as openLCA writes it) names the same
three emission media as the bare words do. @final waste flows@ is SimaPro's
section for 'Waste', which openLCA keeps as a category.

'Left' names the string it could not place, so an unknown medium is reported
rather than turned into a flow that quietly belongs nowhere.
-}
parseMedium :: Text -> Either Text Medium
parseMedium raw = case T.toLower (T.strip raw) of
    "air" -> Right Air
    "emissions to air" -> Right Air
    "emission to air" -> Right Air
    "water" -> Right Water
    "emissions to water" -> Right Water
    "emission to water" -> Right Water
    "soil" -> Right Soil
    "emissions to soil" -> Right Soil
    "emission to soil" -> Right Soil
    "natural resource" -> Right NaturalResource
    "raw" -> Right NaturalResource
    "resource" -> Right NaturalResource
    "resources" -> Right NaturalResource
    "inventory indicator" -> Right InventoryIndicator
    "economic" -> Right Economic
    "waste" -> Right Waste
    "final waste flows" -> Right Waste
    "social" -> Right Social
    "immaterial emission" -> Right Immaterial
    "immaterial emissions" -> Right Immaterial
    "non material emission" -> Right Immaterial
    "non material emissions" -> Right Immaterial
    other -> Left other

-- | On the wire a medium is its canonical spelling, and reads back from any.
instance ToJSON Medium where
    toJSON = toJSON . mediumText

instance FromJSON Medium where
    parseJSON = parseJSON >=> either (fail . unknownMedium) pure . parseMedium

-- | What to say about a medium string that belongs to no known medium.
unknownMedium :: Text -> String
unknownMedium got =
    "unknown compartment medium "
        <> show got
        <> " (expected one of: "
        <> T.unpack (T.intercalate ", " (map mediumText [minBound .. maxBound]))
        <> ")"

{- | Biosphere compartment – the natural medium a biosphere flow exchanges
with. Present only on `BiosphereFlow`; technosphere flows have no
compartment (their taxonomy, when meaningful, lives on the producing
activity's `activityClassification`).
-}
data Compartment = Compartment
    { compartmentName :: !Medium
    , compartmentSub :: !(Maybe Text) -- "high. pop.", "river water", …
    }
    deriving (Eq, Ord, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Compartment)

{- | The biosphere flow's medium (air | water | soil | …), or @""@ when the
source dataset omitted the compartment. Use 'bfCompartment' directly when
you need to distinguish "absent" from "empty string".
-}
bfCompartmentName :: BiosphereFlow -> Text
bfCompartmentName = maybe "" (mediumText . compartmentName) . bfCompartment

{- | The biosphere flow's sub-compartment (e.g. "high. pop."), or @Nothing@
when neither the source nor the medium recorded one.
-}
bfCompartmentSub :: BiosphereFlow -> Maybe Text
bfCompartmentSub = compartmentSub <=< bfCompartment

{- | Direction of a biosphere exchange. Mirrors the @TechRole@ sum so the
biosphere side also gets named variants instead of a load-bearing 'Bool'.

* @Resource@ – extraction from the environment (e.g. crude oil, ore, water
  withdrawal). Acts as an input to the activity.
* @Emission@ – release into the environment (e.g. CO₂ to air, P to water).
  Acts as an output from the activity.
-}
data BioDirection = Resource | Emission
    deriving (Eq, Ord, Show, Generic, NFData, Store)
    deriving anyclass (ToSchema)

{- | The direction an elementary line takes from its flow's compartment: a
resource is taken, anything else emitted. A format that writes no direction
reads it back this way, so a writer puts a line on this side, with its amount:
the inventory adds amounts whatever their direction.
-}
directionOf :: Maybe Compartment -> BioDirection
directionOf comp = case compartmentName <$> comp of
    Just NaturalResource -> Resource
    Just Air -> Emission
    Just Water -> Emission
    Just Soil -> Emission
    Just InventoryIndicator -> Emission
    Just Economic -> Emission
    Just Waste -> Emission
    Just Social -> Emission
    Just Immaterial -> Emission
    Nothing -> Emission

{- | Role of a technosphere exchange within its host activity. `ReferenceInput`
is the treatment-process case where the activity is defined by the waste flow
it consumes (see `activityNormFactor`).

A 'Coproduct' is a product output the source left unallocated. No activity
still carrying one reaches the matrix: "Database.Allocation" either splits the
activity into one process per product, or refuses it and says why. An
'AvoidedProduct' is a substitution, the product this activity displaces; it
is a credit on that product's producer and behaves as a negative input.
-}
data TechRole
    = ReferenceProduct -- main output of a production process
    | Coproduct -- a product output the source did not allocate
    | AvoidedProduct -- substitution: a product this activity displaces
    | ReferenceInput -- main input of a treatment process
    | Input -- ordinary technosphere input
    deriving (Eq, Ord, Show, Generic, NFData, Store)
    deriving anyclass (ToSchema)

{- | What a source declares about one product output of a multi-output
activity: its share of the inventory in percent, as written, and the raw
expression when that share was a formula rather than a number (the SimaPro
allocation column). 'Database.Allocation.allocate' splits on it, the SimaPro
writer writes it back, and it stays on the reference exchange of a split
process as the record of what the source said.

'dsBy' is the property a child's system model divided the block by, when one
replaced what the source said; a page showing the share of a cheese dairy
divided by dry mass in a child priced everywhere else must not call it a price.
-}
data DeclaredShare = DeclaredShare
    { dsPercent :: !Double
    , dsFormula :: !(Maybe Text)
    , dsBy :: !(Maybe AllocationProperty)
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DeclaredShare)

{- | How a source divides the inventory of a block for one of its products.

Either a share of the whole inventory, or nothing that holds for the product
as a whole: the source divides each line on its own terms (EcoSpold 1 keys
giving each line its own fraction, openLCA causal allocation), and only the
pairs its reader hands 'Database.Allocation.allocateWith' carry the division.
Such a product has no percentage to price it by, write back or show, and the
type gives it none; it still says the source divided the block, which keeping
the block whole and linking to its coproducts rely on.
-}
data ProductShare
    = ShareDeclared !DeclaredShare
    | ShareByLine
    deriving (Eq, Show, Generic, NFData, Store)

{- | On the wire, a declared share as it always was,
@{"percent":80,"formula":null,"by":null}@, and a division by line as
@{"byLine":true}@.
-}
instance ToJSON ProductShare where
    toJSON share = case share of
        ShareDeclared declared -> toJSON declared
        ShareByLine -> object ["byLine" .= True]

instance FromJSON ProductShare where
    parseJSON value = byLine value <|> (ShareDeclared <$> parseJSON value)
      where
        byLine :: Value -> Parser ProductShare
        byLine = withObject "ProductShare" $ \o -> do
            marked <- o .: "byLine"
            if marked then pure ShareByLine else fail "byLine is false"

instance ToSchema ProductShare where
    declareNamedSchema _ = do
        declared <- declareSchemaRef (Proxy :: Proxy DeclaredShare)
        let byLine =
                mempty
                    & type_ ?~ OpenApiObject
                    & properties .~ InsOrdHashMap.singleton "byLine" (Inline (mempty & type_ ?~ OpenApiBoolean & enum_ ?~ [toJSON True]))
                    & required .~ ["byLine"]
        pure (NamedSchema (Just "ProductShare") (mempty & oneOf ?~ [declared, Inline byLine]))

{- | An amount together with the unit it is stated in.

Kept as written rather than converted: the conversion needs the unit table,
which the parsers do not carry, and a number whose unit has been forgotten
cannot be checked against the file it came from.
-}
data StatedAmount = StatedAmount
    { saUnit :: !Text
    , saAmount :: !Double
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped StatedAmount)

{- | The properties of one exchange (masses, price), as the source states them.

Each is stated /per unit of the exchange amount/, which is how EcoSpold 2
writes them: 614.4 kg of dry matter per m3 of board is recorded as 614.4 kg,
whether the line is 1 m3 or 2. The mass of the whole line is the product of
the two, taken where it is needed.

Per unit rather than per line on purpose. A property that referred to the
amount would have to be recomputed by every operation that touches an amount,
and the one that forgot would leave a line saying 2 m3 and 614.4 kg. Referring
to the unit instead, it cannot contradict the amount beside it.

'Nothing' is "the source states none", never a zero standing in for it: a
product of no mass and a product whose mass is unknown are different answers
to whether the mass can serve as a key.
-}
data ExchangeProperties = ExchangeProperties
    { epDryMass :: !(Maybe StatedAmount)
    , epWetMass :: !(Maybe StatedAmount)
    , epPrice :: !(Maybe Price)
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExchangeProperties)

-- | An exchange whose source states no property.
noProperties :: ExchangeProperties
noProperties = ExchangeProperties{epDryMass = Nothing, epWetMass = Nothing, epPrice = Nothing}

{- | What one unit of a product line sells for, the material a @price@ key
divides a block on.

A price the source states keeps its unit as written, currency and year
together (@EUR2005@): nothing here converts one currency into another, so two
prices compare only when their units are the same text. A price deduced from
a declared share has no currency at all. It is the share divided by the
line's amount, which says how the products of one block compare and nothing
about what any of them costs, so it is a constructor of its own rather than a
stated price in a made-up unit a reader could take for money.
-}
data Price
    = StatedPrice !StatedAmount
    | DeducedFromShare !Double
    deriving (Eq, Show, Generic, NFData, Store)

{- | On the wire, @{"origin":"stated","amount":0.151,"unit":"EUR2005"}@ or
@{"origin":"deduced from share","amount":51}@.
-}
instance ToJSON Price where
    toJSON price = object $ case price of
        StatedPrice stated -> ["origin" .= ("stated" :: Text), "amount" .= saAmount stated, "unit" .= saUnit stated]
        DeducedFromShare amount -> ["origin" .= ("deduced from share" :: Text), "amount" .= amount]

instance FromJSON Price where
    parseJSON = withObject "Price" $ \o -> do
        origin <- o .: "origin"
        case origin :: Text of
            "stated" -> (\amount unit -> StatedPrice StatedAmount{saUnit = unit, saAmount = amount}) <$> o .: "amount" <*> o .: "unit"
            "deduced from share" -> DeducedFromShare <$> o .: "amount"
            _ -> fail ("no price origin is called " <> T.unpack origin)

instance ToSchema Price where
    declareNamedSchema _ = do
        number <- declareSchemaRef (Proxy :: Proxy Double)
        text <- declareSchemaRef (Proxy :: Proxy Text)
        let origins = mempty & type_ ?~ OpenApiString & enum_ ?~ ["stated", "deduced from share"]
        pure $
            NamedSchema (Just "Price") $
                mempty
                    & type_ ?~ OpenApiObject
                    & properties .~ InsOrdHashMap.fromList [("origin", Inline origins), ("amount", number), ("unit", text)]
                    & required .~ ["origin", "amount"]

-- | Unit representation (kg, MJ, m³, etc.)
data Unit = Unit
    { unitId :: !UUID -- Unique unit identifier
    , unitName :: !Text -- Unit name (e.g. "kg", "kilogram")
    , unitSymbol :: !Text -- Symbol (e.g. "kg", "MJ")
    , unitComment :: !Text -- Description/comment
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Unit)

{- | A technosphere flow – an intermediate product that activities produce and
consume. Carries no compartment and no taxonomy: the product classification
(when meaningful) lives on the producing activity's `activityClassification`.
-}
data TechnosphereFlow = TechnosphereFlow
    { tfId :: !UUID
    , tfName :: !Text
    , tfUnitId :: !UUID
    , tfSynonyms :: !(M.Map Text (S.Set Text))
    , tfCAS :: !Cas
    , tfSubstanceId :: !(Maybe Int)
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON) via (Stripped TechnosphereFlow)

instance ToSchema TechnosphereFlow where
    declareNamedSchema = flowSchema

-- | The schema of a flow, whose @cAS@ is null when the flow states none.
flowSchema :: (Typeable flow, Generic flow, GToSchema (Rep flow)) => Proxy flow -> Declare (Definitions Schema) NamedSchema
flowSchema = schemaNullAt "cAS"

{- | The schema of a record one field of which can be null though it is no
'Maybe': only a 'Maybe' field is left out of the required ones on its own.
-}
schemaNullAt :: (Typeable a, Generic a, GToSchema (Rep a)) => Text -> Proxy a -> Declare (Definitions Schema) NamedSchema
schemaNullAt field = fmap (\(NamedSchema name s) -> NamedSchema name (s & required %~ filter (/= field))) . genericDeclareNamedSchema strippedSchemaOptions

{- | A biosphere flow – an environmental exchange (resource extraction or
emission). Always carries a `Compartment` identifying the medium.
-}
data BiosphereFlow = BiosphereFlow
    { bfId :: !UUID
    , bfName :: !Text
    , bfUnitId :: !UUID
    , bfSynonyms :: !(M.Map Text (S.Set Text))
    , bfCAS :: !Cas
    , bfSubstanceId :: !(Maybe Int)
    , bfCompartment :: !(Maybe Compartment)
    {- ^ The source dataset's compartment (medium + optional sub) for this
    flow, or @Nothing@ when the source omitted it. Distinguishing
    "no compartment recorded" from "the empty string" is required to
    avoid silently broadening LCIA matches in 'Method.Mapping'.
    -}
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON) via (Stripped BiosphereFlow)

instance ToSchema BiosphereFlow where
    declareNamedSchema = flowSchema

{- | A waste flow – a residual output that a process generates and which a
treatment activity may consume as its reference input. Sister type to
'TechnosphereFlow' and 'BiosphereFlow'. Distinct from product flows so the
UI and import logic can surface them separately, but routed to the same
technosphere matrix because the underlying calculation is identical to a
product link.

When no treatment activity is present in the loaded data, a waste output
flow stays orphan and contributes zero impact – same cut-off semantics
as an orphan product input.
-}
data WasteFlow = WasteFlow
    { wfId :: !UUID
    , wfName :: !Text
    , wfUnitId :: !UUID
    , wfSynonyms :: !(M.Map Text (S.Set Text))
    , wfCAS :: !Cas
    , wfSubstanceId :: !(Maybe Int)
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON) via (Stripped WasteFlow)

instance ToSchema WasteFlow where
    declareNamedSchema = flowSchema

{- | Pedigree matrix (Weidema & Wesnæs 1996) – five LCA data-quality scores
each in 1..5 (1 = best, 5 = worst). SimaPro CSV encodes it as a prefix in the
trailing comment column; ecoinvent/EcoSpold2 stores it as structured XML.
-}
data Pedigree = Pedigree
    { pedReliability :: !Int -- 1..5
    , pedCompleteness :: !Int -- 1..5
    , pedTemporal :: !Int -- 1..5
    , pedGeographical :: !Int -- 1..5
    , pedTechnological :: !Int -- 1..5
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Pedigree)

{- | Smart constructor: rejects out-of-range values (anything not in 1..5)
by returning Nothing. Callers should treat Nothing as "no pedigree
recorded" – never silently clamp.
-}
mkPedigree :: Int -> Int -> Int -> Int -> Int -> Maybe Pedigree
mkPedigree r c t g f
    | all inRange [r, c, t, g, f] = Just (Pedigree r c t g f)
    | otherwise = Nothing
  where
    inRange n = n >= 1 && n <= 5

{- | How a source designates the supplier of one exchange.

Every format says it differently, and until this type they all had to say it
through 'techActivityLinkId', which linking then overwrites with what it
resolved to: the question and the answer shared one field, so the question was
lost the moment it was answered. Here the claim is what the source said, and it
is never rewritten.

There is no constructor for "says nothing": a row that designates by its
product line still designates, through the flow and location it already
carries, which is what 'ClaimByProduct' means.
-}
data SupplierClaim
    = {- | The product row itself: its flow, and its location where it has one.
      SimaPro, ILCD, and a Brightway workbook whose row names no activity.
      -}
      ClaimByProduct
    | -- | The activity's own identifier, as EcoSpold 2 writes it.
      ClaimById !UUID
    | -- | The supplier activity by name, from a Brightway workbook's @name@ column.
      ClaimByName !Text
    | {- | The supplier activity by name, and no product: a workbook as Brightway
      exports it, whose @name@ column holds the activity and no column the product.
      -}
      ClaimByNameAlone !Text
    | -- | The number the supplier dataset is published under, as EcoSpold 1 writes it.
      ClaimByDatasetNumber !Int
    | {- | The supplier that was found and recorded, with the database it was
      found in. The line buys from that one or from nothing.
      -}
      ClaimRecorded !RecordedSupplier
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplierClaim)

-- | A supplier as it was recorded when it was found. The line that buys from it carries its product.
data RecordedSupplier = RecordedSupplier
    { rsDatabase :: !SupplierHome
    , rsActivity :: !UUID
    }
    deriving (Eq, Ord, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON) via (Stripped RecordedSupplier)

instance ToSchema RecordedSupplier where
    declareNamedSchema = schemaNullAt "database"

-- | The supplier activity a claim names, when it names one by name.
claimedName :: SupplierClaim -> Maybe Text
claimedName = \case
    ClaimByName name -> Just name
    ClaimByNameAlone name -> Just name
    ClaimByProduct -> Nothing
    ClaimById _ -> Nothing
    ClaimByDatasetNumber _ -> Nothing
    ClaimRecorded _ -> Nothing

{- | The supplier activity a claim names, when it names one by its identifier
alone. A supplier that was recorded is one of a database: 'claimedRecord'.
-}
claimedId :: SupplierClaim -> Maybe UUID
claimedId = \case
    ClaimById actId -> Just actId
    ClaimRecorded _ -> Nothing
    ClaimByProduct -> Nothing
    ClaimByName _ -> Nothing
    ClaimByNameAlone _ -> Nothing
    ClaimByDatasetNumber _ -> Nothing

-- | The supplier a claim recorded, when it is one that was found.
claimedRecord :: SupplierClaim -> Maybe RecordedSupplier
claimedRecord = \case
    ClaimRecorded supplier -> Just supplier
    ClaimByProduct -> Nothing
    ClaimById _ -> Nothing
    ClaimByName _ -> Nothing
    ClaimByNameAlone _ -> Nothing
    ClaimByDatasetNumber _ -> Nothing

{- | What one input asked a dependency for: the product, the activity it named
and the location it stated. The key a refused input is reported under, so two
inputs buying one product from two activities, or at two locations, read as two
requests a user can look up, not as one product name.
-}
data SupplierRequest = SupplierRequest
    { srProduct :: !Text
    , srActivity :: !(Maybe Text)
    -- ^ The supplier activity the input named, when it named one by name
    , srLocation :: !ExchangeLocation
    -- ^ The location the input stated
    , srRecorded :: !(Maybe RecordedSupplier)
    -- ^ The supplier recorded for the input, when it was
    }
    deriving (Eq, Ord, Show, Generic, NFData, Store)

-- | The request an input for this product makes, from what the input says.
supplierRequest :: Text -> SupplierClaim -> ExchangeLocation -> SupplierRequest
supplierRequest name claim loc =
    SupplierRequest
        { srProduct = name
        , srActivity = claimedName claim
        , srLocation = loc
        , srRecorded = claimedRecord claim
        }

-- | A request as a log line names it: @market for lime · lime (RoW)@.
describeRequest :: SupplierRequest -> Text
describeRequest SupplierRequest{srProduct = name, srActivity = activity, srLocation = loc} =
    maybe "" (<> " · ") activity <> name <> maybe "" (\code -> " (" <> code <> ")") (statedCode loc)

{- | What a source says about where an exchange happens.

A format either states a code on every exchange (ILCD, EcoSpold 1) or states
none at all and leaves the activity's own geography to answer (EcoSpold 2).
The two answers a source repeats are held without a field, so they cost no
heap at all: a database that writes @GLO@ on four exchanges in five holds one
shared value for all of them, when it is read and again when it is read back
from a cache.

Build one with 'readExchangeLocation' rather than with a constructor: it is
what gives @GLO@ a single representation, so two exchanges stating it hold
one value and compare equal.
-}
data ExchangeLocation
    = -- | the global geography, written @GLO@
      LocationGlobal
    | -- | the source states none, as an EcoSpold 2 exchange states none
      LocationNone
    | -- | the code stated for this line, by its source or by a delete
      LocationCode !Text
    deriving (Eq, Ord, Show, Generic, NFData, Store)

{- | The location a stated code names. The empty code is what a format
stating none has always been written as, here and on the wire.
-}
readExchangeLocation :: Text -> ExchangeLocation
readExchangeLocation "" = LocationNone
readExchangeLocation "GLO" = LocationGlobal
readExchangeLocation code = LocationCode code

-- | The code a location is written as, which every writer and the wire expect.
locationCode :: ExchangeLocation -> Text
locationCode LocationGlobal = "GLO"
locationCode LocationNone = ""
locationCode (LocationCode code) = code

-- | The code a location is written as, when the source states one.
statedCode :: ExchangeLocation -> Maybe Text
statedCode LocationNone = Nothing
statedCode loc@LocationGlobal = Just (locationCode loc)
statedCode loc@(LocationCode _) = Just (locationCode loc)

-- | So a literal code reads as one wherever an exchange is built.
instance IsString ExchangeLocation where
    fromString = readExchangeLocation . T.pack

instance ToJSON ExchangeLocation where
    toJSON = toJSON . locationCode

instance FromJSON ExchangeLocation where
    parseJSON = fmap readExchangeLocation . parseJSON

-- | A code on the wire, exactly as the 'Text' it replaced was.
instance ToSchema ExchangeLocation where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Text)

{- | What makes an exchange's amount follow the dataset's parameters: the
formula giving it, in Volca's language, and the name other formulas read the
amount by, when the source gives one. A named line whose amount the source
states as a plain number has that number as its formula.
-}
data ExchangeFormula = ExchangeFormula
    { efName :: !(Maybe Text)
    , efText :: !Text
    }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExchangeFormula)

-- | Exchange in an activity - Mirrors EcoSpold intermediateExchange/elementaryExchange structure
data Exchange
    = TechnosphereExchange
        { techFlowId :: {-# UNPACK #-} !UUID -- Flow being exchanged
        , techAmount :: !Double -- Quantity exchanged
        , techUnitId :: {-# UNPACK #-} !UUID -- Unit of measurement
        , techRole :: !TechRole -- Role within the activity
        , techActivityLinkId :: !(Maybe UUID) -- Supplier this exchange resolved to, Nothing until it does
        , techSupplierClaim :: !SupplierClaim
        {- ^ How the source designates its supplier. Written once, by a parser,
        and never rewritten by linking, unlike 'techActivityLinkId'.
        -}
        , techLocation :: !ExchangeLocation
        {- ^ What the source says about where the supply happens, and on a line
        whose source said nothing, where the supplier a delete removed supplied
        from ('Database.Rebuild.unlinkActivity'). Deleting the producers is how
        a foreground model is exported on its own, and the link was the whole
        of what said where its lines bought.
        -}
        , techComment :: !(Maybe Text) -- Free-text per-exchange comment from source
        , techPedigree :: !(Maybe Pedigree) -- LCA data-quality scores when available
        , techShare :: !(Maybe ProductShare) -- How the source divides the block for a product output; Nothing on inputs and where the source states nothing
        , techClassification :: !(M.Map Text Text) -- What the source says of this product row (SimaPro "Category", EcoSpold2 CPC); carried onto the process whose reference it is; empty on inputs
        , techProperties :: !ExchangeProperties -- Properties the source states of this line, the material an allocation key other than the declared one is computed from
        , techFormula :: !(Maybe ExchangeFormula) -- What makes the amount follow the dataset's parameters; Nothing where nothing does
        , techSpread :: !(Maybe Spread) -- How the amount may vary, as the source states it; Nothing where it states nothing
        }
    | BiosphereExchange
        { bioFlowId :: {-# UNPACK #-} !UUID -- Flow being exchanged
        , bioAmount :: !Double -- Quantity exchanged
        , bioUnitId :: {-# UNPACK #-} !UUID -- Unit of measurement
        , bioDirection :: !BioDirection -- 'Resource' for extraction, 'Emission' for release
        , bioLocation :: !ExchangeLocation -- What the source says about where the exchange happens
        , bioComment :: !(Maybe Text) -- Free-text per-exchange comment from source
        , bioPedigree :: !(Maybe Pedigree) -- LCA data-quality scores when available
        , bioFormula :: !(Maybe ExchangeFormula) -- As on a technosphere line
        , bioSpread :: !(Maybe Spread) -- As on a technosphere line
        }
    | WasteExchange
        { waFlowId :: {-# UNPACK #-} !UUID -- Flow being exchanged (points at a WasteFlow)
        , waAmount :: !Double -- Quantity exchanged
        , waUnitId :: {-# UNPACK #-} !UUID -- Unit of measurement
        , waIsInput :: !Bool
        {- ^ True when consumed by a treatment activity; False when generated
        by it. Waste with no treatment modelled at all is not on this axis:
        it is an elementary flow of medium 'Waste'.
        -}
        , waActivityLinkId :: !(Maybe UUID) -- Treatment this exchange resolved to (Nothing if orphan)
        , waSupplierClaim :: !SupplierClaim
        -- ^ How the source designates the treatment, as on a technosphere line.
        , waLocation :: !ExchangeLocation -- Where the treatment happens, as on a technosphere line
        , waComment :: !(Maybe Text) -- Free-text per-exchange comment from source
        , waPedigree :: !(Maybe Pedigree) -- LCA data-quality scores when available
        , waFormula :: !(Maybe ExchangeFormula) -- As on a technosphere line
        , waSpread :: !(Maybe Spread) -- As on a technosphere line
        }
    deriving (Eq, Show, Generic, NFData, Store)
    deriving (ToSchema) via (Stripped Exchange)

{- | What a biosphere line says beside its flow and its amount, when it says
no comment, no pedigree and no formula: its unit, its direction, its place and
how its amount may vary, which is a factor of the amount and so repeats from
line to line. The lines of one process share a handful of these.
-}
data BioShape = BioShape {-# UNPACK #-} !UUID !BioDirection !ExchangeLocation !(Maybe Spread)
    deriving (Eq, Ord, Show, Generic, NFData, Store)

{- | A plain line is a biosphere line with no comment, no pedigree and no
formula, which is nearly every line of an aggregated inventory.
-}
instance Packable Exchange where
    type Shape Exchange = BioShape
    toPlain = \case
        BiosphereExchange flow amount unit direction location Nothing Nothing Nothing spread -> Just (flow, amount, BioShape unit direction location spread)
        _ -> Nothing
    fromPlain flow amount (BioShape unit direction location spread) = BiosphereExchange flow amount unit direction location Nothing Nothing Nothing spread

-- | Helper functions for Exchange variants
exchangeFlowId :: Exchange -> UUID
exchangeFlowId TechnosphereExchange{techFlowId = fid} = fid
exchangeFlowId BiosphereExchange{bioFlowId = fid} = fid
exchangeFlowId WasteExchange{waFlowId = fid} = fid

exchangeAmount :: Exchange -> Double
exchangeAmount TechnosphereExchange{techAmount = amt} = amt
exchangeAmount BiosphereExchange{bioAmount = amt} = amt
exchangeAmount WasteExchange{waAmount = amt} = amt

exchangeFormula :: Exchange -> Maybe ExchangeFormula
exchangeFormula TechnosphereExchange{techFormula = f} = f
exchangeFormula BiosphereExchange{bioFormula = f} = f
exchangeFormula WasteExchange{waFormula = f} = f

exchangeSpread :: Exchange -> Maybe Spread
exchangeSpread TechnosphereExchange{techSpread = s} = s
exchangeSpread BiosphereExchange{bioSpread = s} = s
exchangeSpread WasteExchange{waSpread = s} = s

withSpread :: Maybe Spread -> Exchange -> Exchange
withSpread s ex = case ex of
    TechnosphereExchange{} -> ex{techSpread = s}
    BiosphereExchange{} -> ex{bioSpread = s}
    WasteExchange{} -> ex{waSpread = s}

withFormula :: Maybe ExchangeFormula -> Exchange -> Exchange
withFormula f ex = case ex of
    TechnosphereExchange{} -> ex{techFormula = f}
    BiosphereExchange{} -> ex{bioFormula = f}
    WasteExchange{} -> ex{waFormula = f}

{- | The same exchange, restated. The amount moves, and a formula that gave
the old one no longer does: a named line keeps its name, now on the stated
number, so the formulas that read it read the new amount.
-}
withAmount :: Double -> Exchange -> Exchange
withAmount amount ex = withFormula stated $ case ex of
    TechnosphereExchange{} -> ex{techAmount = amount}
    BiosphereExchange{} -> ex{bioAmount = amount}
    WasteExchange{} -> ex{waAmount = amount}
  where
    stated :: Maybe ExchangeFormula
    stated = do
        ExchangeFormula{efName = Just name} <- exchangeFormula ex
        Just (ExchangeFormula (Just name) (Expr.render (Expr.Literal amount)))

-- | Whether a line's formula is a plain number: a named line stated as such, or set since ('withAmount').
formulaIsNumber :: Exchange -> Bool
formulaIsNumber ex = case Expr.readFormula Expr.Volca . efText <$> exchangeFormula ex of
    Just (Right formula) -> case formula of
        Expr.Literal _ -> True
        Expr.Name _ -> False
        Expr.Unary{} -> False
        Expr.Binary{} -> False
        Expr.Variadic{} -> False
        Expr.If{} -> False
    Just (Left _) -> False
    Nothing -> False

-- | The same exchange, its amount multiplied by a factor, and its formula with it.
scaleExchange :: Double -> Exchange -> Exchange
scaleExchange factor ex = withFormula (scaled <$> exchangeFormula ex) $ case ex of
    TechnosphereExchange{} -> ex{techAmount = techAmount ex * factor}
    BiosphereExchange{} -> ex{bioAmount = bioAmount ex * factor}
    WasteExchange{} -> ex{waAmount = waAmount ex * factor}
  where
    scaled :: ExchangeFormula -> ExchangeFormula
    scaled f = f{efText = Expr.times factor (efText f)}

exchangeUnitId :: Exchange -> UUID
exchangeUnitId TechnosphereExchange{techUnitId = uid} = uid
exchangeUnitId BiosphereExchange{bioUnitId = uid} = uid
exchangeUnitId WasteExchange{waUnitId = uid} = uid

exchangeIsInput :: Exchange -> Bool
exchangeIsInput TechnosphereExchange{techRole = role} = case role of
    Input -> True
    ReferenceInput -> True
    ReferenceProduct -> False
    Coproduct -> False
    AvoidedProduct -> False
exchangeIsInput BiosphereExchange{bioDirection = dir} = case dir of
    Resource -> True
    Emission -> False
exchangeIsInput WasteExchange{waIsInput = b} = b

exchangeIsReference :: Exchange -> Bool
exchangeIsReference TechnosphereExchange{techRole = role} = case role of
    ReferenceProduct -> True
    ReferenceInput -> True
    Input -> False
    Coproduct -> False
    AvoidedProduct -> False
exchangeIsReference BiosphereExchange{} = False
exchangeIsReference WasteExchange{} = False

-- | A product the activity makes: its reference, or a coproduct not yet allocated.
exchangeIsProductOutput :: Exchange -> Bool
exchangeIsProductOutput TechnosphereExchange{techRole = role} = case role of
    ReferenceProduct -> True
    Coproduct -> True
    AvoidedProduct -> False
    ReferenceInput -> False
    Input -> False
exchangeIsProductOutput BiosphereExchange{} = False
exchangeIsProductOutput WasteExchange{} = False

-- | What the source states of a technosphere row beyond its amount (SimaPro "Category"); empty on the other axes.
exchangeClassification :: Exchange -> M.Map Text Text
exchangeClassification TechnosphereExchange{techClassification = cls} = cls
exchangeClassification BiosphereExchange{} = M.empty
exchangeClassification WasteExchange{} = M.empty

{- | The share of the whole inventory a technosphere exchange was declared
with; nothing on the other axes, and nothing for a product its source divides
line by line, which has none.
-}
exchangeDeclaredShare :: Exchange -> Maybe DeclaredShare
exchangeDeclaredShare ex = case ex of
    TechnosphereExchange{techShare = Just (ShareDeclared share)} -> Just share
    TechnosphereExchange{techShare = Just ShareByLine} -> Nothing
    TechnosphereExchange{techShare = Nothing} -> Nothing
    BiosphereExchange{} -> Nothing
    WasteExchange{} -> Nothing

-- | How the source divides its block for this product; nothing on the other axes.
exchangeProductShare :: Exchange -> Maybe ProductShare
exchangeProductShare ex = case ex of
    TechnosphereExchange{techShare = share} -> share
    BiosphereExchange{} -> Nothing
    WasteExchange{} -> Nothing

-- | Whether the source divides its block line by line for this product.
exchangeDividedByLine :: Exchange -> Bool
exchangeDividedByLine ex = exchangeProductShare ex == Just ShareByLine

-- | Whether the source says how to divide its block for this product, by a share or line by line.
exchangeShareStated :: Exchange -> Bool
exchangeShareStated = isJust . exchangeProductShare

-- | The physical properties the source states of a row; none on the other axes.
exchangeProperties :: Exchange -> ExchangeProperties
exchangeProperties TechnosphereExchange{techProperties = props} = props
exchangeProperties BiosphereExchange{} = noProperties
exchangeProperties WasteExchange{} = noProperties

{- | The share each product output was declared with, in source order;
'Nothing' where the source states none. One entry on a process split from
a block, as many as the block had products on one the gate refused.
-}
activityDeclaredShares :: Activity -> [Maybe DeclaredShare]
activityDeclaredShares act = [exchangeDeclaredShare ex | ex <- nonPlainExchanges act, exchangeIsProductOutput ex]

-- | The share the reference product was declared with, when the source stated one.
activityReferenceShare :: Activity -> Maybe DeclaredShare
activityReferenceShare act =
    listToMaybe [share | ex <- nonPlainExchanges act, exchangeIsReference ex, Just share <- [exchangeDeclaredShare ex]]

{- | How the source designates the supplier of an exchange, on the two axes
that have one. A biosphere line designates none: it has no supplier.
-}
exchangeSupplierClaim :: Exchange -> SupplierClaim
exchangeSupplierClaim TechnosphereExchange{techSupplierClaim = claim} = claim
exchangeSupplierClaim BiosphereExchange{} = ClaimByProduct
exchangeSupplierClaim WasteExchange{waSupplierClaim = claim} = claim

-- | The supplier an exchange resolved to, on the two axes that can have one.
exchangeActivityLinkId :: Exchange -> Maybe UUID
exchangeActivityLinkId TechnosphereExchange{techActivityLinkId = linkId} = linkId
exchangeActivityLinkId BiosphereExchange{} = Nothing
exchangeActivityLinkId WasteExchange{waActivityLinkId = linkId} = linkId

{- | The supplier a line names, for what shows or selects it: the one it is
linked to, or the one recorded for it that no database holds. What computes
reads the link alone.
-}
statedSupplier :: Exchange -> Maybe UUID
statedSupplier ex = case exchangeActivityLinkId ex of
    Just supplier -> Just supplier
    Nothing -> rsActivity <$> claimedRecord (exchangeSupplierClaim ex)

-- | What the source says about where an exchange happens.
exchangeStatedLocation :: Exchange -> ExchangeLocation
exchangeStatedLocation TechnosphereExchange{techLocation = loc} = loc
exchangeStatedLocation BiosphereExchange{bioLocation = loc} = loc
exchangeStatedLocation WasteExchange{waLocation = loc} = loc

-- | Get exchange location (for EcoSpold1 supplier lookup)
exchangeLocation :: Exchange -> Text
exchangeLocation = locationCode . exchangeStatedLocation

-- | Get free-text comment attached to the exchange by the source dataset
exchangeComment :: Exchange -> Maybe Text
exchangeComment TechnosphereExchange{techComment = c} = c
exchangeComment BiosphereExchange{bioComment = c} = c
exchangeComment WasteExchange{waComment = c} = c

-- | Get pedigree matrix attached to the exchange (when the source provides it)
exchangePedigree :: Exchange -> Maybe Pedigree
exchangePedigree TechnosphereExchange{techPedigree = p} = p
exchangePedigree BiosphereExchange{bioPedigree = p} = p
exchangePedigree WasteExchange{waPedigree = p} = p

-- | Check if exchange is technosphere
isTechnosphereExchange :: Exchange -> Bool
isTechnosphereExchange TechnosphereExchange{} = True
isTechnosphereExchange BiosphereExchange{} = False
isTechnosphereExchange WasteExchange{} = False

-- | Check if exchange is biosphere
isBiosphereExchange :: Exchange -> Bool
isBiosphereExchange TechnosphereExchange{} = False
isBiosphereExchange BiosphereExchange{} = True
isBiosphereExchange WasteExchange{} = False

-- | Check if exchange is waste
isWasteExchange :: Exchange -> Bool
isWasteExchange TechnosphereExchange{} = False
isWasteExchange BiosphereExchange{} = False
isWasteExchange WasteExchange{} = True

{- | A waste exchange that names the treatment it goes to. It is the question a
writer choosing where to put such a row has to answer: a named treatment makes
it technosphere, and with none nothing treats it, which is what a final waste
flow is.
-}
linkedWaste :: Exchange -> Bool
linkedWaste ex = isWasteExchange ex && isJust (exchangeActivityLinkId ex)

{- | The classification an EcoSpold 1 process is filed under when its file
states it an infrastructure process, as @true@.
-}
infrastructureClassification :: Text
infrastructureClassification = "Infrastructure process"

{- | Activity's reference-product amount used to normalize its matrix column.
Net output = sum of reference outputs minus self-loop consumption; falls back
to reference inputs (treatment processes) or 1.0 when nothing else applies.
-}
activityNormFactor :: Activity -> (UUID, UUID) -> Double
activityNormFactor act key
    | abs netOutput > epsilon = netOutput
    | refInputs > epsilon = refInputs
    | otherwise = 1.0
  where
    NormLines{nlOutputs = outputs, nlSelfLoops = selfLoops, nlInputs = inputs} = normLines act key

    -- Below this, an amount is read as absent rather than as a quantity.
    epsilon :: Double
    epsilon = 1e-15

    refOutputs :: Double
    refOutputs = sum (map exchangeAmount outputs)

    refInputs :: Double
    refInputs = sum (map (abs . exchangeAmount) inputs)

    internalConsumption :: Double
    internalConsumption = sum (map exchangeAmount selfLoops)

    -- Magnitude, not sign, decides whether a reference output is real: a
    -- waste-treatment / market-for-waste activity has a NEGATIVE reference
    -- output (e.g. -1 kg of the waste it treats). Its signed net output must
    -- flow through as the normalization factor; forcing a positive fallback
    -- here flips the sign of the activity's entire inventory contribution.
    netOutput :: Double
    netOutput
        | abs refOutputs > epsilon = refOutputs - internalConsumption
        | otherwise = 0.0

-- | The lines 'activityNormFactor' reads, in the three groups it reads them as.
data NormLines = NormLines
    { nlOutputs :: [Exchange]
    -- ^ The reference outputs.
    , nlSelfLoops :: [Exchange]
    {- ^ The inputs of the process's own product from itself. Both the activity
    and the product must match, so the input of another product of a
    multi-output process is not taken for one.
    -}
    , nlInputs :: [Exchange]
    -- ^ The reference inputs, which a treatment is normalized on.
    }

normLines :: Activity -> (UUID, UUID) -> NormLines
normLines act (actUUID, prodUUID) =
    NormLines
        { nlOutputs = [ex | ex <- nonPlainExchanges act, exchangeIsReference ex, not (exchangeIsInput ex)]
        , nlSelfLoops =
            [ ex
            | ex <- nonPlainExchanges act
            , isTechnosphereExchange ex
            , exchangeIsInput ex
            , not (exchangeIsReference ex)
            , exchangeActivityLinkId ex == Just actUUID
            , exchangeFlowId ex == prodUUID
            ]
        , nlInputs = [ex | ex <- nonPlainExchanges act, exchangeIsReference ex, exchangeIsInput ex]
        }

-- | Get unit information for an exchange
getUnitForExchange :: UnitDB -> Exchange -> Maybe Unit
getUnitForExchange unitDB exchange = M.lookup (exchangeUnitId exchange) unitDB

-- | Get unit name for an exchange (fallback to "unknown" if not found)
getUnitNameForExchange :: UnitDB -> Exchange -> Text
getUnitNameForExchange unitDB exchange =
    maybe "unknown" unitName (getUnitForExchange unitDB exchange)

{- | The placeholder a declaration with no name carries.

'EcoSpold.Parser2.mkUnit' writes it so that an exchange whose unit the file left
blank still has a unit; it is not a name the file gave, so it neither displaces
a real name nor counts as one.
-}
isPlaceholderUnit :: Unit -> Bool
isPlaceholderUnit u = unitName u == "UNKNOWN_UNIT"

-- | Get unit information for a technosphere flow
getUnitForTechFlow :: UnitDB -> TechnosphereFlow -> Maybe Unit
getUnitForTechFlow unitDB f = M.lookup (tfUnitId f) unitDB

-- | Get unit name for a technosphere flow (fallback to "unknown" if not found)
getUnitNameForTechFlow :: UnitDB -> TechnosphereFlow -> Text
getUnitNameForTechFlow unitDB f =
    maybe "unknown" unitName (getUnitForTechFlow unitDB f)

-- | Get unit information for a biosphere flow
getUnitForBioFlow :: UnitDB -> BiosphereFlow -> Maybe Unit
getUnitForBioFlow unitDB f = M.lookup (bfUnitId f) unitDB

-- | Get unit name for a biosphere flow (fallback to "unknown" if not found)
getUnitNameForBioFlow :: UnitDB -> BiosphereFlow -> Text
getUnitNameForBioFlow unitDB f =
    maybe "unknown" unitName (getUnitForBioFlow unitDB f)

-- | Get unit information for a waste flow
getUnitForWasteFlow :: UnitDB -> WasteFlow -> Maybe Unit
getUnitForWasteFlow unitDB f = M.lookup (wfUnitId f) unitDB

-- | Get unit name for a waste flow (fallback to "unknown" if not found)
getUnitNameForWasteFlow :: UnitDB -> WasteFlow -> Text
getUnitNameForWasteFlow unitDB f =
    maybe "unknown" unitName (getUnitForWasteFlow unitDB f)

{- | Native activity-type metadata captured verbatim from the source database.

Three variants matching the three supported source formats. Each variant carries
only the fields the source format actually provides – no cross-format
normalisation, no heuristic on names. The sum type makes it impossible to
attach (for example) an ecospold integer code to a SimaPro activity.

Wire-layer JSON flattens these three variants into a single unified record
\{source, label, code?, special_label?, special_code?\} for consumer simplicity
(see ToJSON instance in API.Types).
-}
data NativeActivityType
    = {- | ecospold 2 @\<activity@ @activityType@ attribute (1..8) and optional
      @specialActivityType@. Codes are the spec's enumeration; labels are
      the spec's documented strings.
      -}
      EcoSpoldActivityType
        { eatCode :: !Int
        , eatLabel :: !Text
        , eatSpecialCode :: !(Maybe Int)
        , eatSpecialLabel :: !(Maybe Text)
        }
    | -- | SimaPro CSV @Type@ header (\"Unit process\" / \"System\").
      SimaProProcessType
        { sptLabel :: !Text
        }
    | -- | ILCD @\<typeOfDataSet\>@ value.
      ILCDProcessType
        { iptLabel :: !Text
        }
    deriving (Show, Eq, Generic, NFData, Store)

{- | The identifier a source format gives the dataset block an activity was read
from: SimaPro's @Process identifier@ header, EcoSpold 1's @number@ attribute on
the dataset. It is what the SimaPro parser mints the activity UUID from, so it
is also what keeps two blocks apart where their name and location would not, and
it is what a reader copies to find the dataset back in its source file.

'Nothing' when the source format has no such field, and also when EcoSpold 2 or
ILCD name a dataset: there the identifier /is/ the activity UUID, already
spelled out in every process id, and repeating it here would give one fact two
homes.

Not a 'ProcessId': that one is a matrix row index, minted by 'buildInterningTables'.
This is the source's own string, opaque to us and stable only within one release
of a database.
-}
newtype NativeProcessId = NativeProcessId Text
    deriving (Show, Eq, Ord, Generic, NFData, Store)

{- | Per-dataset outcome of the mathematicalRelation consistency check,
computed at parse time (exchange formulas are discarded after parsing).
The stored amounts always stay authoritative; this only records how well the
dataset's formulas agree with them, for the database quality report.
-}
data FormulaCheck = FormulaCheck
    { fcEvaluated :: !Int
    -- ^ Formulas successfully evaluated
    , fcDivergent :: !Int
    -- ^ Evaluated to a value different from the stored amount (beyond float tolerance)
    , fcUnevaluable :: !Int
    -- ^ Not evaluable (unsupported functions, external references)
    , fcDivergentExample :: !(Maybe Text)
    -- ^ One divergent example, pre-rendered for display
    , fcUnevaluableExample :: !(Maybe Text)
    -- ^ One formula that could not be evaluated and why, pre-rendered for display
    }
    deriving (Generic, NFData, Store)

{- | Where an activity's 'activityLocation' came from. A format with a geography
field publishes one ('LocationDeclared'); when it is blank or says
@Unspecified@, the parser falls back to the code embedded in the dataset name
(@"… {FR}"@, @"…//[RER]"@, @"…/CN U"@), which is a reading of the name and not
a declaration ('LocationInferredFromName'). 'LocationUnspecified' when neither
yielded anything, and 'activityLocation' is empty.

Recorded at parse time because only the parser can still tell the two apart:
downstream, a declared @FR@ and a guessed @FR@ are the same text. The quality
report is what surfaces the difference.
-}
data LocationSource
    = LocationDeclared
    | LocationInferredFromName
    | LocationUnspecified
    deriving (Show, Eq, Generic, NFData, Store)

{- | The source of a geography a format declares directly: the field itself when
it carries something, nothing to infer from when it doesn't.
-}
declaredLocationSource :: Text -> LocationSource
declaredLocationSource loc
    | T.null (T.strip loc) = LocationUnspecified
    | otherwise = LocationDeclared

{- | One labelled section of the documentation a dataset carries about itself:
where it was published, the technology it describes, how it was sampled, who
reviewed it. The label is what the source format calls the section, so the
consumer renders whatever the database happened to record rather than a fixed
list this type would have to keep in step with five formats.

Kept as an ordered list rather than a map because the order is the source's
own reading order (what the dataset covers, then how, then who vouched for
it), which a map would sort away.
-}
data DocSection = DocSection
    { docLabel :: !Text -- What the source format calls this section ("Technology", "Published in")
    , docText :: !Text -- Its text, already assembled from whatever fields the format spreads it over
    }
    deriving (Show, Eq, Ord, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DocSection)

{- | The days a dataset says it was written on, each under the meaning its
format gives it. EcoSpold 2 records a creation and a last edit, EcoSpold 1 a
creation, ILCD the last time it was saved. SimaPro records one date without
saying what it marks, so it goes in 'datesStated' rather than being passed off
as either of the other two.
-}
data DatasetDates = DatasetDates
    { datesCreated :: !(Maybe Day)
    , datesLastRevised :: !(Maybe Day)
    , datesStated :: !(Maybe Day)
    }
    deriving (Show, Eq, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DatasetDates)

-- | A dataset that states no date at all.
noDates :: DatasetDates
noDates = DatasetDates Nothing Nothing Nothing

{- | A year a dataset states, from 1 to 9999: the four digits ILCD gives a
year. Built by 'mkYear' only.
-}
newtype Year = Year Int
    deriving (Show, Eq, Ord, Generic, NFData, Store)

-- | A year, when it has four digits at most and is not zero or negative.
mkYear :: Int -> Maybe Year
mkYear n
    | n >= 1 && n <= 9999 = Just (Year n)
    | otherwise = Nothing

yearNumber :: Year -> Int
yearNumber (Year n) = n

{- | The version of a dataset: major updates, minor revisions, and a count of
internal versions, as ILCD numbers them. Built by 'mkDatasetVersion' only,
which keeps each part to the digits ILCD writes it with.
-}
data DatasetVersion = DatasetVersion
    { dvMajor :: !Int
    , dvMinor :: !Int
    , dvInternal :: !Int
    }
    deriving (Show, Eq, Ord, Generic, NFData, Store)

-- | A version, when its parts are at most 99, 99 and 999, and none is negative.
mkDatasetVersion :: Int -> Int -> Int -> Maybe DatasetVersion
mkDatasetVersion major minor internal
    | within 99 major && within 99 minor && within 999 internal = Just (DatasetVersion major minor internal)
    | otherwise = Nothing
  where
    within :: Int -> Int -> Bool
    within top n = n >= 0 && n <= top

-- | The version as ILCD writes it, @MM.mm.iii@: @02.00.000@.
writtenDatasetVersion :: DatasetVersion -> Text
writtenDatasetVersion v = T.intercalate "." [padded 2 (dvMajor v), padded 2 (dvMinor v), padded 3 (dvInternal v)]
  where
    padded :: Int -> Int -> Text
    padded width = T.justifyRight width '0' . T.pack . show

{- | A version as ILCD writes it, @MM.mm@ or @MM.mm.iii@: two or three numbers
between dots, each within the digits ILCD gives it.
-}
dottedVersion :: Text -> Maybe DatasetVersion
dottedVersion stated = case traverse wholeNumber (T.splitOn "." stated) of
    Just [major, minor] -> mkDatasetVersion major minor 0
    Just [major, minor, internal] -> mkDatasetVersion major minor internal
    _ -> Nothing

{- | When a dataset says its data holds and which version of it this is. The
texts that describe the period and the technology stay in the documentation
sections ('timePeriodLabel', 'technologyLabel'); only what a reader computes
with or compares is typed here.
-}
data Edition = Edition
    { edReferenceYear :: !(Maybe Year)
    -- ^ The year the data stands for, or the first of its period
    , edValidUntil :: !(Maybe Year)
    -- ^ The last year it holds for, as the source says it, even before the first
    , edVersion :: !(Maybe DatasetVersion)
    }
    deriving (Show, Eq, Generic, NFData, Store)

-- | A dataset that states neither a period nor a version.
noEdition :: Edition
noEdition = Edition Nothing Nothing Nothing

{- | The year a date or a year states: the digits it starts with, before a dash
or the end. A blank value states none; anything else is refused with the value,
a year past 9999 too, rather than read as some other year.
-}
leadingYear :: Text -> Either Text (Maybe Year)
leadingYear = statedAs $ \stated -> case T.span isDigit stated of
    (digits, rest) | T.null rest || "-" `T.isPrefixOf` rest -> mkYear =<< wholeNumber digits
    _ -> Nothing

{- | A value a dataset states, read by the reader given: none when it is
blank, and refused with the value when it does not read.
-}
statedAs :: (Text -> Maybe a) -> Text -> Either Text (Maybe a)
statedAs readIt raw = case T.strip raw of
    "" -> Right Nothing
    stated -> maybe (Left stated) (Right . Just) (readIt stated)

{- | A number written in digits alone: no sign, no fraction, nothing after.
Read whole before it is made an 'Int', so a number too long for one is refused
rather than wrapped round to a small one.
-}
wholeNumber :: Text -> Maybe Int
wholeNumber t = case TR.decimal t :: Either String (Integer, Text) of
    Right (n, rest) | T.null rest && n <= toInteger (maxBound :: Int) -> Just (fromInteger n)
    _ -> Nothing

{- | An edition as a reader made it out of a dataset, and each value it left
out for not reading as a year or a version.
-}
data EditionReading = EditionReading
    { erEdition :: !Edition
    , erLeftOut :: ![Text]
    }

{- | The values a dataset states for its edition, as read: each a value, none,
or the text that does not read. Named, so a reader cannot give the last year
for the first.
-}
data StatedEdition = StatedEdition
    { seReferenceYear :: !(Either Text (Maybe Year))
    , seValidUntil :: !(Either Text (Maybe Year))
    , seVersion :: !(Either Text (Maybe DatasetVersion))
    }

-- | The edition the stated values make, each that does not read left out and named.
editionReading :: StatedEdition -> EditionReading
editionReading StatedEdition{seReferenceYear = reference, seValidUntil = validUntil, seVersion = version} =
    EditionReading
        { erEdition = Edition (fromRight Nothing reference) (fromRight Nothing validUntil) (fromRight Nothing version)
        , erLeftOut = lefts [void reference, void validUntil, void version]
        }

{- | The one warning a load gives for the years and versions its datasets state
and that do not read, given what each dataset left out: said once for the
database, with a few of the values, rather than once per dataset.
-}
editionWarning :: [[Text]] -> Maybe Text
editionWarning perDataset = case filter (not . null) perDataset of
    [] -> Nothing
    leftOut ->
        Just $
            T.pack (show (length leftOut))
                <> (if length leftOut == 1 then " dataset states" else " datasets state")
                <> " a year or a version that does not read as one (a year from 1 to 9999, a version up to 99.99.999), and it is left out: "
                <> T.intercalate ", " (map (\v -> "\"" <> v <> "\"") (take 5 values))
                <> (if length values > 5 then ", ..." else "")
      where
        values :: [Text]
        values = nubOrd (concat leftOut)

{- | A day written the ISO 8601 way, as the XML formats write their timestamps.
A @dateTime@ keeps its day: the hour a file was saved at says nothing a reader
of the dataset needs. A blank value states no date; anything else that does not
read as a day is refused with the value, for the parser to report.
-}
readIsoDate :: Text -> Either Text (Maybe Day)
readIsoDate raw = case T.strip raw of
    "" -> Right Nothing
    stated ->
        maybe (Left ("unreadable date \"" <> stated <> "\"")) (Right . Just) $
            iso8601ParseM (T.unpack (T.take 10 stated))

{- | A day as the XML formats' timestamps want it, an @xs:dateTime@ at midnight:
the inverse of 'readIsoDate', which only keeps the day.
-}
isoDateTime :: Day -> Text
isoDateTime day = T.pack (iso8601Show day) <> "T00:00:00"

{- | What a database says about itself as a whole, rather than about one of
its datasets. A SimaPro export states the header of the file, and the system
descriptions and literature references its processes name; an EcoSpold 1
database gathers the sources its datasets cite into its literature.
-}
data DatabaseDocumentation = DatabaseDocumentation
    { dbdocExport :: !(Maybe ExportStamp) -- The export the file is, when its header says so
    , dbdocSystems :: ![LibraryDocument] -- In the file's order
    , dbdocLiterature :: ![LibraryDocument] -- In the file's order, or by title when gathered from datasets
    }
    deriving (Show, Eq, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DatabaseDocumentation)

-- | A database that says nothing about itself.
noDocumentation :: DatabaseDocumentation
noDocumentation = DatabaseDocumentation Nothing [] []

{- | The export a file is: which tool wrote it, when, and from which project.
The plainest answer to "is this the latest version of the database".
-}
data ExportStamp = ExportStamp
    { exportTool :: !Text -- As the file names it, version included ("SimaPro 10.2.0.3")
    , exportFormatVersion :: !(Maybe Text) -- The version of the file format, when it says
    , exportDate :: !(Maybe Day)
    , exportTime :: !(Maybe TimeOfDay)
    , exportProject :: !(Maybe Text)
    }
    deriving (Show, Eq, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExportStamp)

{- | A document written once and named by each dataset that relies on it: a
system description (the modelling choices a group of datasets shares: cut-off
rules, energy and transport models, allocation) or a literature reference.
-}
data LibraryDocument = LibraryDocument
    { documentName :: !Text
    , documentCategory :: !Text
    , documentSections :: ![DocSection] -- In the source's order, blank ones left out
    , documentFiles :: ![Text]
    {- ^ The files the database ships with this document, by their path inside
    it ("external_docs/report.pdf"), which is what the files route serves them
    under. Only an ILCD package ships any.
    -}
    }
    deriving (Show, Eq, Ord, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped LibraryDocument)

-- | A named number a dataset's formulas read.
data Parameter = Parameter
    { parameterDefinition :: !ParameterDefinition
    , parameterUnit :: !(Maybe Text) -- As the source spells it; Nothing when it states none
    , parameterDescription :: !Text -- What the source says the parameter stands for; empty when it says nothing
    }
    deriving (Eq, Show, Generic, NFData, Store)

-- | The value a parameter states: its own, or its formula's at the dataset's defaults when that is known.
storedValue :: Parameter -> Maybe Double
storedValue p = case parameterDefinition p of
    InputParameter v _ -> Just v
    CalculatedParameter _ v -> v

-- | How a parameter gets its value.
data ParameterDefinition
    = -- | A value the dataset states, and how it may vary when the dataset says so.
      InputParameter !Double !(Maybe Uncertainty)
    | {- | A formula over other parameters, in Volca's language, and its
      value at the dataset's defaults when the source states it or it evaluates.
      -}
      CalculatedParameter !Text !(Maybe Double)
    deriving (Eq, Show, Generic, NFData, Store)

-- | The distribution a value is drawn from.
data Uncertainty
    = {- | Geometric mean and geometric standard deviation: a draw is the mean
      times the deviation raised to a standard normal draw, so a negative mean
      draws the opposite of a lognormal value.
      -}
      Lognormal !Double !Double
    | -- | Mean and standard deviation.
      Normal !Double !Double
    | -- | Minimum, most likely value and maximum.
      Triangular !Double !Double !Double
    | -- | Minimum and maximum.
      Uniform !Double !Double
    deriving (Eq, Show, Generic, NFData, Store)

{- | What an exchange's source states, as factors of its amount: none when its
numbers are what a source leaves in the cells of a spread nobody filled in (a
deviation of 0 or 1, bounds of 0), otherwise the spread, or why its numbers do
not spread the amount (bounds around a likeliest value they leave out), which
the reader then names.

A source may state a distribution for another amount than the line's: a line
split among several suppliers keeps on each part the distribution of the
whole, and an amount a formula recomputes keeps the distribution of the value
first written. One not 'statedFor' the amount is read through its own centre,
spreading the amount as far in proportion as it spread that centre: a
lognormal keeps its geometric deviation, a normal the ratio of its deviation
to its mean, a triangle's bounds are divided by its mean and a uniform's by
its middle, the centres an amount sits on when the distribution is stated for
it.
-}
statedAround :: Double -> Uncertainty -> Either Text (Maybe Spread)
statedAround amount stated
    | unfilled = Right Nothing
    | statedFor amount stated = Just <$> spreadAround amount stated
    | otherwise = Just <$> throughOwnCentre
  where
    unfilled = case stated of
        Lognormal _ g -> g == 0 || g == 1
        Normal _ s -> s == 0
        Triangular lo _ hi -> lo == 0 && hi == 0
        Uniform lo hi -> lo == 0 && hi == 0
    throughOwnCentre :: Either Text Spread
    throughOwnCentre = case stated of
        Lognormal _ deviation -> lognormalSpread deviation
        Normal mean deviation -> through mean (\c -> normalSpread (deviation / abs c))
        Triangular lowest likeliest highest -> through ((lowest + likeliest + highest) / 3) (\c -> triangularSpread (lowest / c) (likeliest / c) (highest / c))
        Uniform lowest highest -> through ((lowest + highest) / 2) (\c -> uniformSpread (lowest / c) (highest / c))
    through :: Double -> (Double -> Either Text Spread) -> Either Text Spread
    through centre factors
        | centre /= 0 = factors centre
        | otherwise = Left ("a distribution centred on 0, stated for another amount than " <> T.pack (show amount))

{- | Whether a distribution's numbers are stated for this amount: a lognormal
or a normal centred on it, the sign aside; a triangle whose likeliest value or
mean it is, formats differing on which of the two the amount gives; uniform
bounds that hold it.
-}
statedFor :: Double -> Uncertainty -> Bool
statedFor amount = \case
    Lognormal mean _ -> near (abs mean) (abs amount)
    Normal mean _ -> near (abs mean) (abs amount)
    Triangular lowest likeliest highest -> near likeliest amount || near ((lowest + likeliest + highest) / 3) amount
    Uniform lowest highest -> min lowest highest <= amount && amount <= max lowest highest
  where
    near :: Double -> Double -> Bool
    near x y = abs (x - y) <= 1e-6 * abs y

{- | The distribution, when its numbers spread a value: finite, a deviation
other than none, bounds on either side of the most likely value. A source
leaves zeros in the cells of a spread nobody filled in.
-}
spreading :: Uncertainty -> Maybe Uncertainty
spreading u
    | all (\x -> not (isNaN x || isInfinite x)) numbers && spreads = Just u
    | otherwise = Nothing
  where
    (numbers, spreads) = case u of
        Lognormal m g -> ([m, g], m /= 0 && g > 0 && g /= 1)
        Normal m s -> ([m, s], s > 0)
        Triangular lo mode hi -> ([lo, mode, hi], lo <= mode && mode <= hi && lo < hi)
        Uniform lo hi -> ([lo, hi], lo < hi)

{- | A distribution stated in absolute numbers for the amount ('statedFor'), as
factors of it. One stated for another amount is refused: an author states it
for the amount, and a reader reads a source's through its own centre
('statedAround'). An amount of zero keeps a lognormal, which multiplies it,
and no other: bounds stated in absolute numbers are no factor of zero.
-}
spreadAround :: Double -> Uncertainty -> Either Text Spread
spreadAround amount stated
    | not (statedFor amount stated) = Left ("a distribution stated for another amount than " <> T.pack (show amount))
    | otherwise = case stated of
        Lognormal _ deviation -> lognormalSpread deviation
        Normal _ deviation -> nonZero *> normalSpread (deviation / abs amount)
        Triangular lowest likeliest highest -> nonZero *> triangularSpread (lowest / amount) (likeliest / amount) (highest / amount)
        Uniform lowest highest -> nonZero *> uniformSpread (lowest / amount) (highest / amount)
  where
    nonZero :: Either Text ()
    nonZero
        | amount /= 0 = Right ()
        | otherwise = Left "bounds stated in numbers around an amount of zero"

{- | An exchange's spread as a writer writes it, in the numbers of the amount
it writes; none on an amount of 0, where every draw is 0 and the numbers
spread nothing.
-}
spreadAt :: Double -> Maybe Spread -> Maybe Uncertainty
spreadAt amount spread
    | amount == 0 = Nothing
    | otherwise = uncertaintyAt amount <$> spread

-- | The spread of an amount, in the absolute numbers of 'Uncertainty'.
uncertaintyAt :: Double -> Spread -> Uncertainty
uncertaintyAt amount = \case
    LognormalSpread deviation -> Lognormal amount deviation
    NormalSpread share -> Normal amount (share * abs amount)
    TriangularSpread lowest likeliest highest -> let (a, b) = ordered (lowest * amount) (highest * amount) in Triangular a (likeliest * amount) b
    UniformSpread lowest highest -> uncurry Uniform (ordered (lowest * amount) (highest * amount))
  where
    ordered :: Double -> Double -> (Double, Double)
    ordered a b = (min a b, max a b)

{- | On the wire, a distribution named in @distribution@ with its own numbers:
@geometricMean@ and @geometricSd@, @mean@ and @sd@, @minimum@, @mode@ and
@maximum@, or @minimum@ and @maximum@.
-}
instance ToJSON Uncertainty where
    toJSON u = object $ case u of
        Lognormal m g -> named "lognormal" ["geometricMean" .= m, "geometricSd" .= g]
        Normal m s -> named "normal" ["mean" .= m, "sd" .= s]
        Triangular lo mode hi -> named "triangular" ["minimum" .= lo, "mode" .= mode, "maximum" .= hi]
        Uniform lo hi -> named "uniform" ["minimum" .= lo, "maximum" .= hi]
      where
        named :: Text -> [Pair] -> [Pair]
        named kind = (("distribution" .= kind) :)

instance FromJSON Uncertainty where
    parseJSON = withObject "Uncertainty" $ \o -> do
        kind <- o .: "distribution"
        stated <- case kind :: Text of
            "lognormal" -> Lognormal <$> o .: "geometricMean" <*> o .: "geometricSd"
            "normal" -> Normal <$> o .: "mean" <*> o .: "sd"
            "triangular" -> Triangular <$> o .: "minimum" <*> o .: "mode" <*> o .: "maximum"
            "uniform" -> Uniform <$> o .: "minimum" <*> o .: "maximum"
            _ -> fail ("no distribution is called " <> T.unpack kind)
        maybe (fail "a distribution whose numbers spread nothing") pure (spreading stated)

instance ToSchema Uncertainty where
    declareNamedSchema _ = do
        number <- declareSchemaRef (Proxy :: Proxy Double)
        let kinds = mempty & type_ ?~ OpenApiString & enum_ ?~ ["lognormal", "normal", "triangular", "uniform"]
        pure $
            NamedSchema (Just "Uncertainty") $
                mempty
                    & type_ ?~ OpenApiObject
                    & properties
                        .~ InsOrdHashMap.fromList
                            (("distribution", Inline kinds) : [(field, number) | field <- ["geometricMean", "geometricSd", "mean", "sd", "minimum", "mode", "maximum"]])
                    & required .~ ["distribution"]

{- | On the wire, a spread is the 'Uncertainty' of an amount of 1: its numbers
are the factors a draw multiplies the amount by. One shape for every
distribution the API states, its own numbers or an exchange's.
-}

{- | A spread alone has no amount to be written around: an exchange, the only
thing that writes one, rewrites it around its own amount.
-}
instance ToJSON Spread where
    toJSON = toJSON . uncertaintyAt 1

instance FromJSON Spread where
    parseJSON = either (fail . T.unpack) pure . spreadAround 1 <=< parseJSON

instance ToSchema Spread where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Uncertainty)

{- | An exchange on the wire: its fields as 'Stripped' writes them, with its
spread in the numbers of its amount, as a parameter's uncertainty is. A
lognormal of deviation 1.5 on an amount of 4 says @geometricMean@ 4. On an
amount of 0 the spread has no numbers of its own (every draw is 0), so it is
written as none, though the exchange keeps it for a formula that moves the
amount off 0.
-}
instance ToJSON Exchange where
    toJSON ex = case toJSON (Stripped ex) of
        Object o -> Object (KM.insert "spread" (maybe Null toJSON (spreadAt (exchangeAmount ex) (exchangeSpread ex))) o)
        other -> other

instance FromJSON Exchange where
    parseJSON = withObject "Exchange" $ \o -> do
        Stripped ex <- parseJSON (Object (KM.delete "spread" o))
        stated <- o .:? "spread"
        spread <- traverse (either (fail . T.unpack) pure . spreadAround (exchangeAmount ex)) stated
        pure (withSpread spread ex)

{- | Base LCA activity
Note: ProcessId is the index in dbActivities vector, UUIDs stored in dbProcessIdTable
-}
data Activity = Activity
    { activityName :: !Text -- Name
    , activityDescription :: ![Text] -- General description (generalComment) by paragraphs
    , activityDocumentation :: ![DocSection] -- Provenance the dataset states about itself, in the source's own order; empty when the format records none
    , activitySynonyms :: !(M.Map Text (S.Set Text)) -- Synonyms by language, same structure as flows
    , activityClassification :: !(M.Map Text Text) -- Classifications (ISIC, CPC, etc.)
    , activityLocation :: !Text -- Location code (e.g. FR, RER)
    , activityLocationSource :: !LocationSource -- Whether the source declared that location or the parser read it off the dataset name
    , activityUnit :: !Text -- Reference unit
    , activityLines :: !(PackedLines Exchange) -- Its exchanges, packed; read them with 'exchanges', write them with 'pack'
    , activityParameters :: !(M.Map Text Parameter) -- The named numbers the dataset's formulas read, by name
    , activityNativeType :: !(Maybe NativeActivityType) -- Source-format-native activity type (ecospold @activityType, SimaPro Type, ILCD typeOfDataSet); Nothing when source format lacks the field
    , activityNativeId :: !(Maybe NativeProcessId) -- Source dataset block this activity was read from: what the SimaPro parser mints the activity UUID from, and what its writer writes back. Nothing when the source format lacks the field
    , activityFormulaCheck :: !(Maybe FormulaCheck) -- Outcome of the mathematicalRelation consistency check; Nothing when the dataset has no formulas or the format has none
    , activityDates :: !DatasetDates -- The days the dataset says it was written on
    , activityEdition :: !Edition -- The years its data holds for and its version, where the source states them
    , activityQuality :: !QualityRating -- The rating an expert gave its quality, criterion by criterion
    }
    deriving (Generic, NFData, Store)

{- | The exchanges of an activity, in the order its source gave them. The list
is built as it is read, from the packed lines, on every call: a reader that
looks for a product, an input or a waste wants 'nonPlainExchanges' instead.
-}
exchanges :: Activity -> [Exchange]
exchanges = unpack . activityLines

{- | The exchanges of an activity but its plain biosphere lines (see the
'Packable' instance of 'Exchange'), in order. Every technosphere and waste
line is here, and it costs nothing to read, where 'exchanges' rebuilds
thousands of lines of an aggregated inventory to find its one product.
-}
nonPlainExchanges :: Activity -> [Exchange]
nonPlainExchanges = keptLines . activityLines

-- | 'nonPlainExchanges', each with its position among all the exchanges of the activity.
nonPlainExchangesAt :: Activity -> [AtPosition Exchange]
nonPlainExchangesAt = keptLinesAt . activityLines

-- | The lines of an activity, packed for its 'activityLines'.
packExchanges :: [Exchange] -> PackedLines Exchange
packExchanges = pack

{- | The flow of every line of an activity, in order, with no plain biosphere
line built to read it.
-}
exchangeFlowIds :: Activity -> [UUID]
exchangeFlowIds = unpackWith exchangeFlowId (\flow _ _ -> flow) . activityLines

{- | What the given function makes of the flow and the place of every
biosphere line of an activity, with the line's amount, in order, with no
plain line built to read them. 'BioRows' makes each its row.
-}
elementaryLinesWith :: (UUID -> ExchangeLocation -> a) -> Activity -> [(a, Double)]
elementaryLinesWith rowOf act = catMaybes (unpackWith ofKept (\flow amount (BioShape _ _ place _) -> Just (rowOf flow place, amount)) (activityLines act))
  where
    ofKept = \case
        BiosphereExchange{bioFlowId = flow, bioAmount = amount, bioLocation = place} -> Just (rowOf flow place, amount)
        TechnosphereExchange{} -> Nothing
        WasteExchange{} -> Nothing

{- | A row of the biosphere matrix: a flow, and the place its line is read at
when that is not left to its process ('BioRows.bioRowAt'): the place the line
states, its process's included, unless it is the globe; else the place the
flow's name ends in. A process at @EU+EFTA+UK@ that lists its ammonia country by country has
one row per country, so a method that locates its factors reads each line where
it happens, as the published results of such data are computed; an
@"Ammonia, FR"@ line is read in France wherever its process is.
-}
data BioRow = BioRow
    { brFlow :: !UUID
    , brPlace :: !(Maybe Text)
    }
    deriving (Eq, Ord, Show, Generic, NFData, Store)

{- | The flows the biosphere rows hold, each once, in row order: a flow listed
at several places is still one flow to count or to list factors for.
-}
biosphereFlowIds :: Database -> [UUID]
biosphereFlowIds = map NE.head . NE.group . map brFlow . V.toList . dbBiosphereOrder

-- | A row as a table that has no column for a place names it: @ammonia (FR)@.
bioRowName :: BiosphereFlow -> BioRow -> Text
bioRowName flow row = bfName flow <> maybe "" (\place -> " (" <> place <> ")") (brPlace row)

-- | How a filter's value is compared with the one an activity carries, both lowercased.
data ClassificationMatch
    = -- | The whole value.
      MatchExact
    | -- | The value as a substring of the activity's.
      MatchContains
    | {- | The value as the start of the activity's: a code and the codes under
      it, @65@ for @6511: Road transport…@ but not for @2365: …@.
      -}
      MatchPrefix
    deriving (Eq, Show, Generic, NFData)

{- | Narrows a query to the activities whose 'activityClassification' under
'clfSystem' matches 'clfValue'. Never serialised: each surface reads its own
spelling of the mode into 'clfMatch'.
-}
data ClassificationFilter = ClassificationFilter
    { clfSystem :: !Text
    , clfValue :: !Text
    , clfMatch :: !ClassificationMatch
    }
    deriving (Eq, Show, Generic, NFData)

{- | What a query does with the activities a classification filter matches:
keep them, or leave them out. How a surface spells it is 'readClassificationMode'.
-}
data ClassificationMode
    = Including ClassificationMatch
    | Excluding ClassificationMatch
    deriving (Eq, Show)

{- | The one reading of a mode word, case-blind: @contains@, @exact@ (also
@equals@), @starts-with@, and their negations @not-contains@, @not-exact@ and
@not-starts-with@. A word that is
none of them is refused with the six, so a typo never turns an exclusion into
an inclusion.
-}
readClassificationMode :: Text -> Either Text ClassificationMode
readClassificationMode word = case T.toCaseFold word of
    "contains" -> Right (Including MatchContains)
    "exact" -> Right (Including MatchExact)
    "equals" -> Right (Including MatchExact)
    "not-contains" -> Right (Excluding MatchContains)
    "not-exact" -> Right (Excluding MatchExact)
    "starts-with" -> Right (Including MatchPrefix)
    "not-starts-with" -> Right (Excluding MatchPrefix)
    _ -> Left ("Unknown classification mode '" <> word <> "': use contains, exact, starts-with, not-contains, not-exact or not-starts-with.")

{- | Whether a delete keeps the matched processes the remaining ones still use.
Here and not beside the delete because the command line has to name it too, and
the modules that plan a delete depend on the command line's types.
-}
data SpareChoice = SpareSuppliers | CutSuppliers
    deriving (Eq, Show)

{- | A classification filter as a request states it: the system and value it
names, and the mode it is written with.
-}
data ModedFilter = ModedFilter
    { mfSystem :: !Text
    , mfValue :: !Text
    , mfMode :: !ClassificationMode
    }
    deriving (Eq, Show)

{- | Classification filters divided into those that keep what they match and
those that leave it out. Named fields, so a caller cannot take one for the
other: in a delete that would remove exactly what was to be kept.
-}
data ClassificationFilters = ClassificationFilters
    { cfKept :: [ClassificationFilter]
    , cfLeftOut :: [ClassificationFilter]
    }
    deriving (Eq, Show)

-- | Divide filters by the mode each is written with.
splitByMode :: [ModedFilter] -> ClassificationFilters
splitByMode entries =
    ClassificationFilters
        { cfKept = [filterBy match entry | entry@ModedFilter{mfMode = Including match} <- entries]
        , cfLeftOut = [filterBy match entry | entry@ModedFilter{mfMode = Excluding match} <- entries]
        }
  where
    filterBy :: ClassificationMatch -> ModedFilter -> ClassificationFilter
    filterBy match entry = ClassificationFilter{clfSystem = mfSystem entry, clfValue = mfValue entry, clfMatch = match}

-- | The word a positive match is written with, as 'readClassificationMode' reads it.
matchWord :: ClassificationMatch -> Text
matchWord = \case
    MatchExact -> "exact"
    MatchContains -> "contains"
    MatchPrefix -> "starts-with"

{- | Whether a classification holds the filter's value under its system, both
read case-blind. One filter; how several combine is the caller's.
-}
classificationMatches :: ClassificationFilter -> M.Map Text Text -> Bool
classificationMatches ClassificationFilter{clfSystem = sys, clfValue = want, clfMatch = match} classification =
    any (valueMatches match want) (valuesUnder sys classification)

{- | Whether a classification answers a set of filters: those on one system are
alternatives, and every system named has to answer. Given the filters alone it
groups them once, for a caller that asks of many processes.
-}
classificationsMatch :: [ClassificationFilter] -> M.Map Text Text -> Bool
classificationsMatch filters = \classification -> all (any (`classificationMatches` classification)) bySystem
  where
    bySystem :: [[ClassificationFilter]]
    bySystem = M.elems (M.fromListWith (<>) [(T.toCaseFold (clfSystem f), [f]) | f <- filters])

-- | What a classification states under a system, whose name is read case-blind.
valuesUnder :: Text -> M.Map Text Text -> [Text]
valuesUnder sys classification = [value | (name, value) <- M.toList classification, T.toCaseFold name == T.toCaseFold sys]

{- | A filter written @System=Value@, with an optional mode after a last colon,
@contains@ when there is none. Another word after a colon belongs to the value,
since many classification codes are written @01.1:Growing of crops@. A negation
is refused: these filters only keep.
-}
readSystemValue :: Text -> Either Text ClassificationFilter
readSystemValue raw = case T.breakOn "=" raw of
    (sys, rest) | T.null rest || T.null (T.strip sys) -> Left (written <> "got '" <> raw <> "'.")
    (sys, rest) -> do
        (value, match) <- moded (T.drop 1 rest)
        pure ClassificationFilter{clfSystem = T.strip sys, clfValue = T.strip value, clfMatch = match}
  where
    moded :: Text -> Either Text (Text, ClassificationMatch)
    moded stated = case T.breakOnEnd ":" stated of
        (before, word)
            | not (T.null before)
            , Right mode <- readClassificationMode (T.strip word) ->
                case mode of
                    Including match -> Right (T.dropEnd 1 before, match)
                    Excluding _ -> Left (written <> "'" <> word <> "' leaves out, which it cannot do.")
        _ -> Right (stated, MatchContains)

    written :: Text
    written = "Each filter_classification is System=Value, with :exact or :starts-with after it if need be: "

-- | Whether one classification value answers a filter's, case-blind.
valueMatches :: ClassificationMatch -> Text -> Text -> Bool
valueMatches match want have = case match of
    MatchExact -> T.toCaseFold want == T.toCaseFold have
    MatchContains -> T.toCaseFold want `T.isInfixOf` T.toCaseFold have
    MatchPrefix -> T.toCaseFold want `T.isPrefixOf` T.toCaseFold have

{- | The source block one process came out of, as a listing needs to know it.

'sbName' is for comparing, never for reading: every process of one block
carries the same one and nothing else does. It is the activity UUID, because
that is what a block is: a block is written as one row per product, and those
rows differ by their product, never by their activity.

'sbProducts' is how many products the block holds, and it is the second field
rather than something a reader could count for itself: a page showing the last
row of a block has no other way to know the block goes on.
-}
data SourceBlock = SourceBlock
    { sbName :: !Text
    , sbProducts :: !Int
    }
    deriving (Show, Eq)

{- | The block a process belongs to, read off the database that holds it.

A process no longer in the table is its own block of one, named the way
'processIdToText' names it: it is not grouped with anything, which is the
truth about a row nothing resolves.
-}
sourceBlockOf :: Database -> ProcessId -> SourceBlock
sourceBlockOf db pid = maybe orphan blockOfRef (processIdToRef db pid)
  where
    orphan :: SourceBlock
    orphan = SourceBlock{sbName = processIdToText db pid, sbProducts = 1}

    blockOfRef :: ProcessRef -> SourceBlock
    blockOfRef ref =
        SourceBlock
            { sbName = UUID.toText (prActivity ref)
            , -- An activity the index does not know is a block of one, which
              -- is what 'orphan' says of a row the table does not know.
              sbProducts = maybe 1 NE.length (M.lookup (prActivity ref) (dbActivityUUIDIndex db))
            }

{- | Is this dataset filed in its source's obsolete category?

A source that keeps a retired process in its export says so in its
classification, and the two conventions differ in where the word goes and which
cell carries it. A SimaPro CSV export gives it a segment of its own in the
category (@Others\\Obsolete@, or @Autres\\Obsolete@ in a French export). An
EcoSpold 1 export appends it to the words a segment is already made of, one
segment at a time, and writes it in whichever of the two cells describes the
retired thing: @category="material, obsolete"@, or a category that says nothing
beside @subCategory="transport, obsolete\\road, obsolete"@.

Both are the same statement, so both cells are read and cut the same way: into
segments, then each segment into its comma-separated words, and the dataset is
retired when one of those words is @obsolete@. Such a process still carries its
exchanges and still computes; what its author says is that a newer one has
replaced it. Formats with no such convention never say yes.
-}
activityIsObsolete :: Activity -> Bool
activityIsObsolete act =
    any (elem "obsolete" . classificationWords) (mapMaybe cell ["Category", "SubCategory"])
  where
    cell :: Text -> Maybe Text
    cell k = M.lookup k (activityClassification act)

    classificationWords :: Text -> [Text]
    classificationWords = map (T.toCaseFold . T.strip) . concatMap (T.splitOn ",") . T.splitOn "\\"

{- | Loop-aware tree for SVG export. Every node that exists names the row it
sits at, so an allocated activity written as several coproduct rows is several
nodes here rather than one. A declared link that no row satisfies is its own
constructor: it keeps the branch visible instead of dropping it, and it is the
only node with no row to name.
-}
data LoopAwareTree
    = TreeLeaf !ProcessId !Activity
    | TreeNode !ProcessId !Activity ![TreeChild] -- Row + activity + what it consumes
    | TreeLoop !ProcessId !Text !Int -- Already visited, or depth/budget spent: row + ActivityName + Depth
    | TreeMissing !UUID !Text !Int -- Declared link no row satisfies: activity UUID + name + Depth

{- | One branch under a 'TreeNode': how much the parent consumes, the product
flow the edge is labelled with, and the subtree that supplies it.
-}
data TreeChild = TreeChild
    { childAmount :: !Double
    , childFlow :: !TechnosphereFlow
    , childSubtree :: !LoopAwareTree
    }

-- | Technosphere flow database (deduplicated by UUID)
type TechFlowDB = M.Map UUID TechnosphereFlow

-- | Biosphere flow database (deduplicated by UUID)
type BioFlowDB = M.Map UUID BiosphereFlow

-- | Map from waste flow UUID to WasteFlow (Map for O(log n) lookups)
type WasteFlowDB = M.Map UUID WasteFlow

{- | A parsed flow tagged with its kind. Returned by parsers when an
@Exchange@ carries its corresponding @*Flow@ catalog entry. Distinct from
'ApiFlow' (which is wire-shape, with an 'ApiUnresolvedFlow' fallback) –
parsers never produce unresolved entries.
-}
data ParsedFlow
    = ParsedTech !TechnosphereFlow
    | ParsedBio !BiosphereFlow
    deriving (Generic, NFData)

{- | A resolved flow tagged with its kind. Returned by lookup/search code
(e.g. 'findFlowsBySynonym') so consumers can render the appropriate shape
via the 'flowKind*' projections below, or lift into the wire layer via
@API.Types.apiFlowOfKind@.
-}
data FlowKind
    = TechKind !TechnosphereFlow
    | BioKind !BiosphereFlow
    | WasteKind !WasteFlow

-- | UUID accessor. Total over the three flow kinds.
flowKindId :: FlowKind -> UUID
flowKindId (TechKind f) = tfId f
flowKindId (BioKind f) = bfId f
flowKindId (WasteKind f) = wfId f

-- | Display-name accessor. Total over the three flow kinds.
flowKindName :: FlowKind -> Text
flowKindName (TechKind f) = tfName f
flowKindName (BioKind f) = bfName f
flowKindName (WasteKind f) = wfName f

-- | The unit a flow is counted in. Total over the three flow kinds.
flowKindUnitId :: FlowKind -> UUID
flowKindUnitId (TechKind f) = tfUnitId f
flowKindUnitId (BioKind f) = bfUnitId f
flowKindUnitId (WasteKind f) = wfUnitId f

-- | Synonyms accessor (keyed by language code). Total.
flowKindSynonyms :: FlowKind -> M.Map Text (S.Set Text)
flowKindSynonyms (TechKind f) = tfSynonyms f
flowKindSynonyms (BioKind f) = bfSynonyms f
flowKindSynonyms (WasteKind f) = wfSynonyms f

{- | "Category" projection for flat list views. Biosphere flows carry a
compartment; technosphere and waste flows have none here (their taxonomy
lives on the producing/consuming activity).
-}
flowKindCategory :: FlowKind -> Text
flowKindCategory (TechKind _) = ""
flowKindCategory (BioKind f) = bfCompartmentName f
flowKindCategory (WasteKind _) = ""

{- | Sub-compartment projection, the companion of 'flowKindCategory'. Two
biosphere flows of the same name and medium are told apart by this alone
(e.g. @soil / agricultural@ vs @soil / forestry@), so a flat list view that
drops it shows what look like duplicate rows.
-}
flowKindCompartmentSub :: FlowKind -> Maybe Text
flowKindCompartmentSub (TechKind _) = Nothing
flowKindCompartmentSub (BioKind f) = bfCompartmentSub f
flowKindCompartmentSub (WasteKind _) = Nothing

{- | Unit-name accessor. Falls back to "unknown" when the unit UUID isn't in
the database, matching the per-flow @getUnitNameForXxxFlow@ helpers.
-}
flowKindUnitName :: UnitDB -> FlowKind -> Text
flowKindUnitName udb (TechKind f) = getUnitNameForTechFlow udb f
flowKindUnitName udb (BioKind f) = getUnitNameForBioFlow udb f
flowKindUnitName udb (WasteKind f) = getUnitNameForWasteFlow udb f

-- | The CAS a flow states, whatever its kind: ILCD products and wastes carry one too.
flowKindCAS :: FlowKind -> Cas
flowKindCAS (TechKind f) = tfCAS f
flowKindCAS (BioKind f) = bfCAS f
flowKindCAS (WasteKind f) = wfCAS f

-- | Biosphere compartment, if any. Tech/waste flows carry no compartment.
flowKindCompartment :: FlowKind -> Maybe Compartment
flowKindCompartment (TechKind _) = Nothing
flowKindCompartment (BioKind f) = bfCompartment f
flowKindCompartment (WasteKind _) = Nothing

{- | Which of the three an inventory line is, as a value rather than as the
line itself: a product taken from the technosphere, a substance exchanged with
nature, or a waste. An exchange has one and so does the flow it carries, which
is why one type answers for both, 'exchangeKindOf' reading it off a line and
'kindOfFlow' off a resolved flow.

It is what the @exchange_type@, @filter_exchange_type@ and @kind@ parameters
name, and 'exchangeKindName' is the one place their spelling lives.
-}
data ExchangeKind = KindTechnosphere | KindBiosphere | KindWaste
    deriving (Eq, Show, Enum, Bounded)

{- | Project an 'Exchange' onto its kind. Total, so a fourth variant would
surface as a compile error here.
-}
exchangeKindOf :: Exchange -> ExchangeKind
exchangeKindOf TechnosphereExchange{} = KindTechnosphere
exchangeKindOf BiosphereExchange{} = KindBiosphere
exchangeKindOf WasteExchange{} = KindWaste

-- | Project a resolved flow onto the same three. Total.
kindOfFlow :: FlowKind -> ExchangeKind
kindOfFlow (TechKind _) = KindTechnosphere
kindOfFlow (BioKind _) = KindBiosphere
kindOfFlow (WasteKind _) = KindWaste

-- | How a kind is spelled on every surface that names one.
exchangeKindName :: ExchangeKind -> Text
exchangeKindName KindTechnosphere = "technosphere"
exchangeKindName KindBiosphere = "biosphere"
exchangeKindName KindWaste = "waste"

{- | What a waste line does within its activity.

A consumer used to read this off the target being absent, which conflates two
opposite statements: a waste nothing treats, and a waste whose named treatment
is in no loaded database. The first is a complete description of an end-of-life
flow, the second is a gap in what was loaded, and calling the second final says
the burden is accounted for when it is missing. Only the engine holds both
facts, so the engine states the role instead of leaving it to be inferred.
-}
data WasteRole
    = -- | An input naming no treatment: this activity is the one treating the waste.
      TreatsWaste
    | -- | A line whose treatment resolved.
      SentToTreatment
    | -- | An output naming no treatment: nothing treats this waste.
      FinalWasteFlow
    | -- | A line naming a treatment no loaded database ships.
      TreatmentNotLoaded
    deriving (Eq, Show, Generic, NFData, Enum, Bounded)
    deriving anyclass (ToSchema)

{- | Read a kind a request asked for. 'Nothing' for anything else, so the
caller refuses with its own message rather than filtering on a guess.
-}
parseExchangeKind :: Text -> Maybe ExchangeKind
parseExchangeKind = codedBy exchangeKindName

{- | The kinds a request may name, for the message that refuses the others.
Read off the type, so a fourth kind cannot go unmentioned.
-}
exchangeKindChoices :: Text
exchangeKindChoices = T.intercalate " | " (map exchangeKindName [minBound .. maxBound])

{- | Which kinds of flow a search keeps.

Not a list, because an empty list would have to mean either "every kind" or
"no kind at all" and a caller could not tell which it had asked for. A search
box offering a tab per bucket needs more than one kind at a time: the third
bucket is what is exchanged with nature or discarded, which is two of them.
-}
data KindFilter = AnyKind | OnlyKinds (NonEmpty ExchangeKind)
    deriving (Eq, Show)

{- | Read the kinds a request named, comma-separated.

Every reading that names no kind is a refusal, an empty parameter included.
@kind=@ and @kind=,@ come from a caller that meant to name something, and
answering them with every kind would widen the search with no sign the filter
was dropped - the same mistake as reading a typo as "every kind". Only an
absent parameter means every kind, and that is its caller's own arm, not a
reading of the text.
-}
parseKindNames :: Text -> Either Text (NonEmpty ExchangeKind)
parseKindNames raw = case NE.nonEmpty (filter (not . T.null) (map T.strip (T.splitOn "," raw))) of
    Nothing -> Left ("kind names no kind: use " <> exchangeKindChoices <> ", separated by commas")
    Just named -> traverse readOne named
  where
    readOne :: Text -> Either Text ExchangeKind
    readOne name =
        maybe (Left ("kind must be one of: " <> exchangeKindChoices <> " (got " <> name <> ")")) Right $
            parseExchangeKind name

-- | Whether a search that asked for these kinds keeps this one.
kindFilterKeeps :: KindFilter -> ExchangeKind -> Bool
kindFilterKeeps kinds kind = case kinds of
    AnyKind -> True
    OnlyKinds named -> kind `elem` named

-- | Unit database (deduplicated)
type UnitDB = M.Map UUID Unit

{- | Temporary Map structure used during database loading phase
Maps from (activityUUID, productUUID) pairs extracted from .spold filenames
This is converted to ActivityDB Vector during database construction
-}
type ActivityMap = M.Map (UUID, UUID) Activity

{- | Activity database - Vector for direct indexing by ProcessId (Int32)
Each spold file (activity_uuid_product_uuid.spold) becomes a separate entry
-}
type ActivityDB = V.Vector Activity

-- | Index by activity name - case-insensitive name lookup
type NameIndex = M.Map Text [UUID] -- Name -> [ActivityUUID]

-- | Index by location - geographic search
type LocationIndex = M.Map Text [UUID] -- Location -> [ActivityUUID]

{- | Index by flow - find the rows that use a given flow. Keyed on the row and
not on the activity UUID, so an activity written as several coproduct rows is
listed once per row rather than once per activity.
-}
type FlowIndex = M.Map UUID (VU.Vector ProcessId) -- FlowID -> the rows, once per line using it

-- | Index by reference unit - unit-based activity search
type ActivityUnitIndex = M.Map Text [UUID] -- Unit -> [ActivityUUID]

{- | Complete index structure for efficient searches
Memory optimization: Removed unused exchange indexes that were duplicating 600K Exchange records
across 5 maps (idxExchangeByFlow, idxExchangeByActivity, idxReferenceProducts,
idxInputsByActivity, idxOutputsByActivity) - saves ~3-4GB RAM
-}
data Indexes = Indexes
    { -- Activity-level indexes
      idxByName :: !NameIndex -- Search activities by name
    , idxByLocation :: !LocationIndex -- Search activities by location
    , idxByFlow :: !FlowIndex -- Search activities using a flow
    , idxByUnit :: !ActivityUnitIndex -- Search activities by reference unit
    -- Note: Exchange-level indexes removed - exchanges can be accessed directly from Activity.exchanges
    }
    deriving (Generic, NFData, Store)

-- | Compute serialized size for a Store value
getSize :: (Store a) => a -> Int
getSize x = case size of
    ConstSize n -> n
    VarSize f -> f x

-- | The rows producing each product flow, for upstream link resolution and for counting a product's suppliers.
newtype ProductIndex = ProductIndex
    { piByUUID :: M.Map UUID (NonEmpty ProcessId)
    }
    deriving (Generic, NFData, Store)

-- | A product index with no product.
emptyProductIndex :: ProductIndex
emptyProductIndex = ProductIndex M.empty

{- | What a patch does to the value it matched. A sum, so a patch is either a
rescale or a hard override, never an ambiguous combination of both.
-}
data PatchOp
    = -- | Multiply the matched value (TOML: @scale = 0.6@).
      ScaleBy !Double
    | -- | Replace the matched value outright (TOML: @set-value = 0.0@).
      SetValueTo !Double
    deriving (Eq, Show, Generic, NFData, Store)

-- | Apply a patch operation to the value it matched.
applyPatchOp :: PatchOp -> Double -> Double
applyPatchOp (ScaleBy s) v = v * s
applyPatchOp (SetValueTo v) _ = v

-- | How a patch operation reads in a log line.
describePatchOp :: PatchOp -> Text
describePatchOp (ScaleBy s) = "(scale ×" <> T.pack (show s) <> ")"
describePatchOp (SetValueTo v) = "(set-value " <> T.pack (show v) <> ")"

{- | What a patch does to the distribution of the lines it matched: give them
one, as factors of their amount, or take theirs away.
-}
data SpreadPatch
    = -- | The same spread on every matched line (TOML: @spread = { distribution = "lognormal", geometric-sd = 1.2 }@).
      SetSpread !Spread
    | -- | No spread: the amount stays fixed (TOML: @spread = { distribution = "none" }@).
      DropSpread
    deriving (Eq, Show, Generic, NFData, Store)

{- | What an exchange patch changes: the amount, with its distribution left
as it is or changed too, or the distribution alone. A patch that changes
nothing has no value of this type. A distribution is kept relative to the
amount, so one left as it is follows a scaled or replaced amount.
-}
data PatchChange
    = ChangeAmount !PatchOp !(Maybe SpreadPatch)
    | ChangeSpread !SpreadPatch
    deriving (Eq, Show, Generic, NFData, Store)

-- | How a patch's change reads in a log line.
describePatchChange :: PatchChange -> Text
describePatchChange = \case
    ChangeAmount op spread -> describePatchOp op <> maybe "" ((" " <>) . describeSpreadPatch) spread
    ChangeSpread spread -> describeSpreadPatch spread
  where
    describeSpreadPatch :: SpreadPatch -> Text
    describeSpreadPatch = \case
        SetSpread spread -> "(spread " <> T.pack (show (uncertaintyAt 1 spread)) <> " of the amount)"
        DropSpread -> "(no spread)"

{- | Selector picking which exchanges an 'ExchangePatch' touches. Every field
set must match (conjunction); a selector with no field set is rejected by the
decoder, since a patch crossing every exchange of a database is a mistake
rather than an intent.

The two name fields read the two names a process carries: the activity that
transforms, and the product it is addressed by. A SimaPro export often leaves
the first empty and spells the whole designation in the second, so a selector
written against one format is not portable to another by itself.
-}
data ExchangePatchMatch = ExchangePatchMatch
    { xpmActivityNameContains :: !(Maybe Text)
    -- ^ Case-insensitive substring of the consuming activity's name (TOML: @activity-name-contains@).
    , xpmProductNameContains :: !(Maybe Text)
    -- ^ Case-insensitive substring of the reference product's name (TOML: @product-name-contains@).
    , xpmLocation :: !(Maybe Text)
    -- ^ The consuming activity's location, spelt as the source states it (TOML: @location@).
    , xpmFlowName :: !(Maybe Text)
    -- ^ Exact name of the flow exchanged (TOML: @flow-name@).
    , xpmFlowNameContains :: !(Maybe Text)
    -- ^ Case-insensitive substring of that flow name (TOML: @flow-name-contains@).
    }
    deriving (Eq, Show, Generic, NFData, Store)

{- | One declarative adjustment to the exchanges a database states, applied
as the database is read from its source files: the equivalent of a script
rewriting the inventory before it is used, expressed as data.

A patch reaches the inputs, the emissions, the waste sent to treatment and the
avoided products of a process, never the rows saying what that process makes
(its reference and its coproducts): those define the unit every other amount is
stated per, so rescaling one would restate the whole process rather than adjust
a line of it.

It meets an amount as the engine records it, which is not always as the source
wrote it: the SimaPro and Brightway Excel readers bring every row to the
reference unit of its dimension (a row written in grams is recorded in
kilograms), and a multi-output block is already divided into its processes. A
@scale@ reads the same either way; a @set-value@ is stated in the recorded
unit, and lands whole on every one of those processes. A @spread@ is stated
as factors of the amount, so it reads the same either way too.
-}
data ExchangePatch = ExchangePatch
    { xpDescription :: !(Maybe Text)
    -- ^ Free-text note on why this patch exists, surfaced in load logs.
    , xpMatch :: !ExchangePatchMatch
    , xpChange :: !PatchChange
    }
    deriving (Eq, Show, Generic, NFData, Store)

{- | What the loader read besides the source files, and what shapes a database
as much as they do. The unit table decides which exchanges convert, which of
them link, and the unit every amount is recorded in; the location aliases
decide which dataset an EcoSpold 1 exchange resolves to; the patches decide
which amounts are not the ones the source states. A database records what it
was built with in 'dbBuiltWith', and its matrix cache is trusted only while
that is what is in force.

Everything else the loader is handed (the synonym set, the geography
hierarchy and policy, the other databases) shapes the cross-database links
alone, and every cache hit derives those again. It is left out on purpose:
the synonym set grows after every load, so stamping it would rebuild every
database at the next start.
-}
data BuildInputs = BuildInputs
    { biUnitConfig :: !UnitConfig
    , biLocationAliases :: !(M.Map Text Text)
    -- ^ From the wrong location a source states to the right one.
    , biAllocation :: !FileReading
    -- ^ Whether a multi-output block is divided as declared, or kept whole.
    , biPatches :: ![ExchangePatch]
    }
    deriving (Eq, Show, Generic, NFData, Store)

{- | A value a scenario shipped with the database sets: of the database's
parameter without a process, else of that activity's own, which is the same
parameter on each product of its block.
-}
data ScenarioValue = ScenarioValue
    { svProcess :: !(Maybe UUID)
    , svName :: !Text
    , svValue :: !Double
    }
    deriving (Eq, Show, Generic, NFData, Store)

{- | A product system an openLCA package ships, or an ILCD package's life cycle
model: the row it is built around, how much of its product, and its parameter
sets as the file states them, which the engine lists as scenarios and an
openLCA export writes back.
-}
data ProductSystem = ProductSystem
    { systemId :: !UUID
    , systemName :: !Text
    , systemReference :: !(Maybe ProcessRef)
    -- ^ The row of its reference product, or none when the reader could not tell it.
    , systemTarget :: !Double
    -- ^ How much of the reference product, positive, in its flow's reference unit.
    , systemSets :: ![ParameterSet]
    }
    deriving (Eq, Show, Generic, NFData, Store)

-- | A named set of parameter values, a scenario of a product system.
data ParameterSet = ParameterSet
    { parameterSetName :: !Text
    , parameterSetValues :: ![Redefinition]
    }
    deriving (Eq, Show, Generic, NFData, Store)

-- | A value a set gives a parameter.
data Redefinition = Redefinition
    { redefinedName :: !Text
    , redefinedValue :: !Double
    , redefinedContext :: !RedefinitionContext
    }
    deriving (Eq, Show, Generic, NFData, Store)

-- | Whose parameter a redefinition sets: a kind of owner the schema does not name is kept as stated.
data RedefinitionContext = OfDatabase | OfProcess !UUID | OfImpactCategory !UUID | OfOtherContext !Text !(Maybe UUID)
    deriving (Eq, Show, Generic, NFData, Store)

-- | The entries of B, biosphere flows × activities, as the vector they are held in.
dbBiosphereTriples :: Database -> VU.Vector SparseTriple
dbBiosphereTriples = columnTriples . biosphereEntries . dbBiosphere

-- | What each row of B is: a flow, and each place a line of it is read at ('BioRows.bioRowAt').
dbBiosphereOrder :: Database -> V.Vector BioRow
dbBiosphereOrder = biosphereRows . dbBiosphere

dbBiosphereCount :: Database -> Int32
dbBiosphereCount = fromIntegral . V.length . dbBiosphereOrder

-- | The number of activities: the columns of B, and the rows and columns of A.
dbActivityCount :: Database -> Int32
dbActivityCount = biosphereColumnCount . dbBiosphere

-- | What a whole process is shared by between its products: the shares typed for them, or one of their properties.
data BlockKey = ByShares | By !AllocationProperty
    deriving (Eq, Show, Generic, NFData, Store)

{- | A process of several products as its author wrote it: every product, and
the amounts of all of them together. 'Database.Block.dividedProcesses' makes
the process of each product from it.
-}
data Block = Block
    { blWhole :: !Activity
    , blKey :: !BlockKey
    }
    deriving (Generic, NFData, Store)

{- | The process model of a database, and the variants of it that are made, each
with the process it was given. A variant is made because someone asked: one
whose cells are all filled is not, until then.
-}
data Recipes = Recipes
    { rsBook :: !RecipeBook
    , rsMade :: !(M.Map RecipeName (M.Map RowKey ProcessRef))
    }
    deriving (Eq, Show, Generic, NFData, Store)

noRecipes :: Recipes
noRecipes = Recipes{rsBook = emptyBook, rsMade = M.empty}

madeVariants :: Recipes -> [(Variant, ProcessRef)]
madeVariants recipes = [(Variant recipe row, ref) | (recipe, made) <- M.toList (rsMade recipes), (row, ref) <- M.toList made]

-- | Complete database with indexes for efficient searches
data Database = Database
    { -- UUID interning tables for ProcessId ↔ (UUID, UUID) conversion
      dbProcessIdTable :: !(V.Vector (UUID, UUID)) -- ProcessId (Int32) → (activityUUID, productUUID)
    , dbProcessIdLookup :: !(M.Map (UUID, UUID) ProcessId) -- reverse lookup
    , dbActivityUUIDIndex :: !(M.Map UUID (NonEmpty ProcessId)) -- Activity UUID → the rows that activity was written as, which is also the products of one source block
    , dbProductIndex :: !ProductIndex -- Product flow → ProcessId lookups (for SimaPro links)
    , dbActivities :: !ActivityDB -- Vector of activities indexed by ProcessId
    , dbTechFlows :: !TechFlowDB -- Technosphere flows by UUID
    , dbBioFlows :: !BioFlowDB -- Biosphere flows by UUID
    , dbWasteFlows :: !WasteFlowDB -- Waste flows by UUID
    , dbUnits :: !UnitDB
    , dbIndexes :: !Indexes
    , -- Pre-computed sparse matrices for efficient LCA calculations (unboxed for memory efficiency)
      dbTechnosphereTriples :: !(VU.Vector SparseTriple) -- A matrix: activities × activities (sparse, unboxed)
    , dbBiosphere :: !(Biosphere BioRow) -- B matrix: biosphere flows × activities, column after column
    , dbActivityIndex :: !(V.Vector Int32) -- ProcessId → matrix index mapping (direct vector indexing)
    -- Cross-database linking (serialized to cache)
    , dbCrossDBLinks :: ![CrossDBLink] -- Cross-database supplier links (for chained solving)
    , dbDependsOn :: ![Text] -- Names of databases this database depends on
    -- Linking statistics (serialized to cache for setup page)
    , dbLinkingStats :: !CrossDBLinkingStats -- Cross-DB linking statistics (completeness, fallbacks, etc.)
    -- What it was built with (serialized to cache, compared before a cache is trusted)
    , dbBuiltWith :: !BuildInputs
    , dbDocumentation :: !DatabaseDocumentation -- What the database says about itself (serialized to cache)
    , dbParameters :: !(M.Map Text Parameter) -- Parameters every process reads unless it defines its own of the same name
    , dbProductSystems :: ![ProductSystem] -- The product systems the source ships, with their parameter sets
    , dbReferenceConvention :: !ReferenceConvention -- How its inputs read a supplier whose reference is negative
    , dbBlocks :: !(M.Map UUID Block) -- Its whole processes, by activity: 'dbActivities' holds the process of each of their products
    , dbRecipes :: !Recipes -- Its process model: 'dbActivities' holds the process of each variant made
    , -- Runtime-only fields (not serialized to cache)
      dbSynonymDB :: !(Maybe SynonymDB) -- Embedded synonym database for flow matching
    , dbFlowsByName :: !FlowsByName -- Biosphere flow name index for LCIA matching
    , dbFlowsByCAS :: !FlowsByCAS -- CAS → biosphere flows for LCIA matching
    -- Product name search index: word token → ProcessId set (built at runtime)
    , dbProductSearchIndex :: !(M.Map Text IS.IntSet)
    , -- BM25 ranking index (built at runtime, not serialized)
      dbBM25Index :: !(Maybe BM25Index)
    }
    deriving (Generic, NFData)

{- | Custom Store instance for Database
Only serializes persistent fields (not runtime-only: factorization, synonymDB, flowsByName)
-}
instance Store Database where
    size = VarSize $ \db ->
        getSize (dbProcessIdTable db)
            + getSize (dbProcessIdLookup db)
            + getSize (dbActivityUUIDIndex db)
            + getSize (dbProductIndex db)
            + getSize (dbActivities db)
            + getSize (dbTechFlows db)
            + getSize (dbBioFlows db)
            + getSize (dbWasteFlows db)
            + getSize (dbUnits db)
            + getSize (dbIndexes db)
            + getSize (dbTechnosphereTriples db)
            + getSize (dbBiosphereTriples db)
            + getSize (dbActivityIndex db)
            + getSize (dbBiosphereOrder db)
            + getSize (dbActivityCount db)
            + getSize (dbBiosphereCount db)
            + getSize (dbCrossDBLinks db)
            + getSize (dbDependsOn db)
            + getSize (dbLinkingStats db)
            + getSize (dbBuiltWith db)
            + getSize (dbDocumentation db)
            + getSize (dbParameters db)
            + getSize (dbProductSystems db)
            + getSize (dbReferenceConvention db)
            + getSize (dbBlocks db)
            + getSize (dbRecipes db)

    poke db = do
        poke (dbProcessIdTable db)
        poke (dbProcessIdLookup db)
        poke (dbActivityUUIDIndex db)
        poke (dbProductIndex db)
        poke (dbActivities db)
        poke (dbTechFlows db)
        poke (dbBioFlows db)
        poke (dbWasteFlows db)
        poke (dbUnits db)
        poke (dbIndexes db)
        poke (dbTechnosphereTriples db)
        poke (dbBiosphereTriples db)
        poke (dbActivityIndex db)
        poke (dbBiosphereOrder db)
        poke (dbActivityCount db)
        poke (dbBiosphereCount db)
        -- Cross-database linking fields
        poke (dbCrossDBLinks db)
        poke (dbDependsOn db)
        poke (dbLinkingStats db)
        poke (dbBuiltWith db)
        poke (dbDocumentation db)
        poke (dbParameters db)
        poke (dbProductSystems db)
        poke (dbReferenceConvention db)
        poke (dbBlocks db)
        poke (dbRecipes db)

    -- Runtime-only fields are NOT serialized

    peek = do
        processIdTable <- peek
        processIdLookup <- peek
        activityUUIDIndex <- peek
        productIndex <- peek
        activities <- peek
        techFlows <- peek
        bioFlows <- peek
        wasteFlows <- peek
        units <- peek
        indexes <- peek
        techTriples <- peek
        bioTriples <- peek
        activityIndex <- peek
        biosphereOrder <- peek
        activityCount <- peek
        biosphereCount <- peek :: Peek Int32
        crossDBLinks <- peek
        dependsOn <- peek
        linkingStats <- peek
        builtWith <- peek
        documentation <- peek
        parameters <- peek
        productSystems <- peek
        referenceConvention <- peek
        blocks <- peek
        recipes <- peek
        when (fromIntegral biosphereCount /= V.length biosphereOrder) $ fail "the biosphere matrix does not have as many rows as the database says"
        bioMatrix <- either (fail . T.unpack) pure (biosphereMatrix biosphereOrder activityCount bioTriples)
        return
            Database
                { dbProcessIdTable = processIdTable
                , dbProcessIdLookup = processIdLookup
                , dbActivityUUIDIndex = activityUUIDIndex
                , dbProductIndex = productIndex
                , dbActivities = activities
                , dbTechFlows = techFlows
                , dbBioFlows = bioFlows
                , dbWasteFlows = wasteFlows
                , dbUnits = units
                , dbIndexes = indexes
                , dbTechnosphereTriples = techTriples
                , dbBiosphere = bioMatrix
                , dbActivityIndex = activityIndex
                , -- Cross-database linking fields
                  dbCrossDBLinks = crossDBLinks
                , dbDependsOn = dependsOn
                , dbLinkingStats = linkingStats
                , dbBuiltWith = builtWith
                , dbDocumentation = documentation
                , dbParameters = parameters
                , dbProductSystems = productSystems
                , dbReferenceConvention = referenceConvention
                , dbBlocks = blocks
                , dbRecipes = recipes
                , -- Runtime-only fields set to defaults
                  dbSynonymDB = Nothing
                , dbFlowsByName = FlowsByName M.empty
                , dbFlowsByCAS = FlowsByCAS M.empty
                , dbProductSearchIndex = M.empty
                , dbBM25Index = Nothing
                }

-- | Helper functions for ProcessId and Database operations

-- | Get activity by ProcessId (direct vector indexing)
getActivity :: Database -> ProcessId -> Maybe Activity
getActivity db pid = dbActivities db V.!? fromIntegral pid

-- | Find ProcessId from UUID pair
findProcessId :: Database -> UUID -> UUID -> Maybe ProcessId
findProcessId db actUUID prodUUID =
    M.lookup (actUUID, prodUUID) (dbProcessIdLookup db)

{- | The row an activity UUID names, when it names one.

An EcoSpold link and a bare activity UUID typed into the API both carry the
activity alone, while a row is a pair. An allocated activity is written as one
row per coproduct, so the UUID names several and there is no way to tell which
one the caller meant: answering with any of them is guesswork the caller cannot
see. Callers that hold the product too should use 'findProcessId'.
-}
findProcessIdByActivityUUID :: Database -> UUID -> Maybe ProcessId
findProcessIdByActivityUUID db searchUUID =
    M.lookup searchUUID (dbActivityUUIDIndex db) >>= sole

-- | The one element of a 'NonEmpty' that has exactly one.
sole :: NonEmpty a -> Maybe a
sole (x :| []) = Just x
sole (_ :| (_ : _)) = Nothing

{- | Find supplier ProcessId by product flow UUID.
ESSENTIAL for SimaPro data: exchanges have no techActivityLinkId, but techFlowId is valid.

Answers only when exactly one row produces the flow. A product made in several
geographies is produced by several rows, and naming one of them would answer a
question the caller never asked.
-}
findProcessIdByProductFlow :: Database -> UUID -> Maybe ProcessId
findProcessIdByProductFlow db flowUUID =
    M.lookup flowUUID (piByUUID $ dbProductIndex db) >>= sole

{- | Look up an exchange's flow on the appropriate side. Each exchange variant
has exactly one flow side by construction (tech, bio, or waste), so the
result is a single 'FlowKind' or 'Nothing' when the UUID is absent from the
database.
-}
lookupExchangeFlow :: Database -> Exchange -> Maybe FlowKind
lookupExchangeFlow db TechnosphereExchange{techFlowId = fid} =
    TechKind <$> M.lookup fid (dbTechFlows db)
lookupExchangeFlow db BiosphereExchange{bioFlowId = fid} =
    BioKind <$> M.lookup fid (dbBioFlows db)
lookupExchangeFlow db WasteExchange{waFlowId = fid} =
    WasteKind <$> M.lookup fid (dbWasteFlows db)

-- | The flow a UUID names, on whichever side the database holds it.
lookupFlow :: Database -> UUID -> Maybe FlowKind
lookupFlow db fid =
    (TechKind <$> M.lookup fid (dbTechFlows db))
        <|> (BioKind <$> M.lookup fid (dbBioFlows db))
        <|> (WasteKind <$> M.lookup fid (dbWasteFlows db))

{- | What a database says of the CAS number of a flow, once per side it holds
the flow on. Nothing when it holds no such flow.
-}
flowCasIn :: Database -> UUID -> [Cas]
flowCasIn db fid =
    catMaybes
        [ tfCAS <$> M.lookup fid (dbTechFlows db)
        , bfCAS <$> M.lookup fid (dbBioFlows db)
        , wfCAS <$> M.lookup fid (dbWasteFlows db)
        ]

{- | A subcompartment that names one. Blank, @unspecified@ as ILCD and
EcoSpold write it and @(unspecified)@ as SimaPro does name the whole medium,
so they have no 'NamedSubcompartment'. Two are the same whatever their case
('sameSubcompartment'); the text keeps the spelling it was written in.
-}
newtype NamedSubcompartment = NamedSubcompartment {subcompartmentText :: Text}
    deriving (Eq, Show)

-- | The subcompartment a text names, if it names one.
readSubcompartment :: Text -> Maybe NamedSubcompartment
readSubcompartment stated = NamedSubcompartment <$> mfilter (\sub -> T.toCaseFold sub `notElem` ["", "unspecified", "(unspecified)"]) (Just (T.strip stated))

-- | The subcompartment a flow states, if it states one.
flowSubcompartment :: BiosphereFlow -> Maybe NamedSubcompartment
flowSubcompartment = readSubcompartment <=< bfCompartmentSub

sameSubcompartment :: NamedSubcompartment -> NamedSubcompartment -> Bool
sameSubcompartment a b = T.toCaseFold (subcompartmentText a) == T.toCaseFold (subcompartmentText b)

-- | The database with a flow's CAS number set, on every side that holds it.
setFlowCas :: UUID -> Cas -> Database -> Database
setFlowCas fid cas db =
    db
        { dbTechFlows = M.adjust (\f -> f{tfCAS = cas}) fid (dbTechFlows db)
        , dbBioFlows = M.adjust (\f -> f{bfCAS = cas}) fid (dbBioFlows db)
        , dbWasteFlows = M.adjust (\f -> f{wfCAS = cas}) fid (dbWasteFlows db)
        }

-- | The pair a 'ProcessId' indexes, if the index is in range.
processIdToRef :: Database -> ProcessId -> Maybe ProcessRef
processIdToRef db pid = refOf <$> dbProcessIdTable db V.!? fromIntegral pid
  where
    refOf :: (UUID, UUID) -> ProcessRef
    refOf (act, prod) = ProcessRef{prActivity = act, prProduct = prod}

{- | The one spelling of a process reference: @activityUUID_productUUID@.
Everything that writes a reference – the wire, a @.spold@ file name, an ILCD
process identifier – goes through here, so there is one place the separator
is decided.
-}
processRefText :: ProcessRef -> Text
processRefText r = UUID.toText (prActivity r) <> refSeparator <> UUID.toText (prProduct r)

-- | The separator between the two halves. Inverse of 'parseProcessRef'.
refSeparator :: Text
refSeparator = "_"

{- | A process reference qualified by the database that holds it,
@db::activityUUID_productUUID@ – how a cross-database supplier is named on the
wire, and what a substitution endpoint accepts back. Its reader is
@API.Types.parseSubRef@.
-}
qualifyRef :: Text -> Text -> Text
qualifyRef dbName ref = dbName <> "::" <> ref

{- | How a cross-database supplier is named on the wire: the reference to the
supplying process, qualified by the database that holds it. One renderer, so
the several payloads carrying a link's identity cannot spell it three ways.
-}
supplierRefText :: CrossDBLink -> Text
supplierRefText link = qualifyRef (cdlSourceDatabase link) (processRefText (linkSupplier link))

-- | The process a cross-database link buys from, in the database that holds it.
linkSupplier :: CrossDBLink -> ProcessRef
linkSupplier link = ProcessRef{prActivity = cdlSupplierActUUID link, prProduct = cdlSupplierProdUUID link}

-- | Text form of the process a 'ProcessId' indexes, for display.
processIdToText :: Database -> ProcessId -> Text
processIdToText db pid =
    maybe ("invalid-process-id-" <> T.pack (show pid)) processRefText (processIdToRef db pid)

{- | Pure syntactic parse of a process reference. Returns the pair when the
text has the expected shape, regardless of whether it exists in any database.
'Nothing' is a genuine format error – callers treat a well-formed-but-absent
reference as not-found, not malformed.
-}
parseProcessRef :: Text -> Maybe ProcessRef
parseProcessRef t = case T.splitOn refSeparator t of
    [actText, prodText]
        | not (T.null actText)
        , not (T.null prodText) ->
            ProcessRef <$> UUID.fromText actText <*> UUID.fromText prodText
    _ -> Nothing

{- | The activity a reference names. Accepts a bare activity UUID as well as
the full @activityUUID_productUUID@ form, because callers that only need the
activity half are given both by the surfaces above them.
-}
refActivityUUID :: Text -> Maybe UUID
refActivityUUID t = case parseProcessRef t of
    Just r -> Just (prActivity r)
    Nothing -> UUID.fromText t

-- | Add SynonymDB to a Database (used after loading from cache)
addSynonymDBToDatabase :: Database -> SynonymDB -> Database
addSynonymDBToDatabase db synDB = db{dbSynonymDB = Just synDB}

{- | Biosphere flows under their normalized names ('normalizeName'), and under
the synonyms that name one substance only.
-}
newtype FlowsByName = FlowsByName {unFlowsByName :: M.Map Text [BiosphereFlow]}
    deriving (Generic, NFData)

-- | Biosphere flows under their CAS registry number.
newtype FlowsByCAS = FlowsByCAS {unFlowsByCAS :: M.Map CASNumber [BiosphereFlow]}
    deriving (Generic, NFData)

{- | Build the biosphere flow name index. Groups flows by normalized name for
LCIA lookup: every flow under its own name, and under each synonym it lists
when that synonym names one substance only.

A synonym several flows of different names list names none of them. EcoSpold 2
gives both Chromium III and Chromium VI the synonyms Chromium and Chromium ion,
the names a method gives chromium of unstated valence and characterizes as
hexavalent; indexed, those rows landed on whichever of the two flows came first
and charged trivalent chromium the hexavalent factors.
-}
buildFlowNameIndex :: BioFlowDB -> FlowsByName
buildFlowNameIndex = flowNameIndexOver . pure

{- | The name index over several flow sets, each set's flows ahead of the next
set's under every name. Whether a synonym is shared is judged over all the sets
together: two databases each holding one of the flows that list it would
otherwise both keep it.
-}
flowNameIndexOver :: [BioFlowDB] -> FlowsByName
flowNameIndexOver sets = FlowsByName $ M.unionsWith (++) (map indexOf sets)
  where
    shared :: S.Set Text
    shared = M.keysSet (sharedFlowSynonyms sets)
    indexOf :: BioFlowDB -> M.Map Text [BiosphereFlow]
    indexOf flows =
        M.unionWith
            (++)
            (keyedBy (pure . bioFlowNameKey) flows)
            (keyedBy bioFlowSynonymKeys flows `M.withoutKeys` shared)
    keyedBy :: (BiosphereFlow -> [Text]) -> BioFlowDB -> M.Map Text [BiosphereFlow]
    keyedBy keys flows = M.fromListWith (++) [(k, [f]) | f <- M.elems flows, k <- keys f]

{- | The synonyms that flows of different names list, each with the names of
the flows listing it, normalized as the name index keys them.
-}
sharedFlowSynonyms :: [BioFlowDB] -> M.Map Text (S.Set Text)
sharedFlowSynonyms sets =
    M.filter ((> 1) . S.size) $
        M.fromListWith
            S.union
            [ (k, S.singleton (bioFlowNameKey f))
            | flows <- sets
            , f <- M.elems flows
            , k <- bioFlowSynonymKeys f
            ]

-- | A flow's own name, normalized as the name index keys it.
bioFlowNameKey :: BiosphereFlow -> Text
bioFlowNameKey = normalizeName . bfName

-- | The keys a flow's synonyms normalize to, other than its own name's.
bioFlowSynonymKeys :: BiosphereFlow -> [Text]
bioFlowSynonymKeys f =
    nub
        [ k
        | syns <- M.elems (bfSynonyms f)
        , syn <- S.toList syns
        , let k = normalizeName syn
        , k /= bioFlowNameKey f
        ]

{- | Build CAS index from biosphere flows. A flow stating none, or a text that is
not one, is left out rather than indexed under a key unrelated substances would
share.
-}
buildFlowCASIndex :: BioFlowDB -> FlowsByCAS
buildFlowCASIndex bioDB =
    FlowsByCAS $
        M.fromListWith
            (++)
            [ (cas, [f])
            | f <- M.elems bioDB
            , Just cas <- [validCas (bfCAS f)]
            ]

-- | Add biosphere flow indexes (name + CAS) and search index to a Database
addFlowNameIndexToDatabase :: Database -> Database
addFlowNameIndexToDatabase db =
    db
        { dbFlowsByName = buildFlowNameIndex (dbBioFlows db)
        , dbFlowsByCAS = buildFlowCASIndex (dbBioFlows db)
        , dbProductSearchIndex = buildProductSearchIndex (dbActivities db) (dbTechFlows db)
        }

{- | The biosphere flows a database's characterization has to reach: its own,
plus those of every database it depends on.

A cross-database inventory carries the dependencies' flows, so a matcher
cascade built on the root's flows alone resolves nothing for them – the
synonym, proxy and regional bridges all need a flow to point at. The score
then loses whatever those bridges would have found, silently, because the
inventory is right and only the factors are missing.
-}
data FlowClosure = FlowClosure
    { clByUUID :: !BioFlowDB
    , clByName :: !FlowsByName
    , clByCAS :: !FlowsByCAS
    }

-- | The closure of a database that depends on nothing: its own prebuilt indexes.
ownFlowClosure :: Database -> FlowClosure
ownFlowClosure db =
    FlowClosure
        { clByUUID = dbBioFlows db
        , clByName = dbFlowsByName db
        , clByCAS = dbFlowsByCAS db
        }

{- | The closure of a database over its dependencies. The root comes first
everywhere: a UUID two databases both declare keeps the root's metadata, and a
name or CAS two of them declare under /different/ UUIDs still resolves to the
root's flow, since 'Method.Mapping.pickByCompartment' reads its candidates in
order. Adding a dependency therefore never moves a resolution the root already
had.
-}
flowClosure :: Database -> [Database] -> FlowClosure
flowClosure root [] = ownFlowClosure root
flowClosure root deps =
    let !depFlows = M.unions (map dbBioFlows deps) `M.difference` dbBioFlows root
        !merged = M.union (dbBioFlows root) depFlows
     in FlowClosure
            { clByUUID = merged
            , clByName = flowNameIndexOver [dbBioFlows root, depFlows]
            , clByCAS = FlowsByCAS (M.unionWith (++) (unFlowsByCAS (dbFlowsByCAS root)) (unFlowsByCAS (buildFlowCASIndex depFlows)))
            }

{- | Fill empty @bfCAS@ from registry name→CAS bindings, then rebuild the CAS
index so the native CAS bridge fires. Holes only – what the database itself
states is never overwritten, a text that is not a CAS number included, which bounds any risk from a
binding applying to a name another source uses differently. A no-op (the same
'Database') when there are no bindings, so this never touches databases the
registry doesn't speak to.
-}
enrichBioFlowCAS :: M.Map NormName Cas -> Database -> Database
enrichBioFlowCAS bindings db
    | M.null bindings = db
    | otherwise = addFlowNameIndexToDatabase db{dbBioFlows = fillBioFlowCAS bindings (dbBioFlows db)}

{- | Fill empty @bfCAS@ from name→CAS bindings (holes only) – the pure core of
'enrichBioFlowCAS', over the flow map alone so it is testable without a whole
'Database'. A flow that states a CAS, right or wrong, is left untouched.
-}
fillBioFlowCAS :: M.Map NormName Cas -> BioFlowDB -> BioFlowDB
fillBioFlowCAS bindings = M.map fill
  where
    fill :: BiosphereFlow -> BiosphereFlow
    fill f = case bfCAS f of
        CasAbsent -> f{bfCAS = M.findWithDefault CasAbsent (NormName (normalizeName (bfName f))) bindings}
        CasValid _ -> f
        CasInvalid _ _ -> f

{- | Build word-token product search index: lowercased word → IntSet of ProcessIds
Tokenizes reference product flow names so product search can use index intersection.
-}
buildProductSearchIndex :: V.Vector Activity -> TechFlowDB -> M.Map Text IS.IntSet
buildProductSearchIndex activities techDB =
    V.ifoldl' addActivity M.empty activities
  where
    addActivity !acc i a =
        let pid = fromIntegral i
            productWords =
                [ w
                | ex <- nonPlainExchanges a
                , exchangeIsReference ex
                , not (exchangeIsInput ex)
                , Just flow <- [M.lookup (exchangeFlowId ex) techDB]
                , w <- T.words (T.toLower (tfName flow))
                , not (T.null w)
                ]
         in foldl' (\m w -> MS.insertWith IS.union w (IS.singleton pid) m) acc productWords

{- | Add both SynonymDB and flow name index to a Database
Convenience function for post-load initialization
-}
initializeRuntimeFields :: Database -> SynonymDB -> Database
initializeRuntimeFields db synDB =
    let db' = addSynonymDBToDatabase db synDB
     in addFlowNameIndexToDatabase db'

{- | How a database's inputs read a supplier whose reference amount is
negative: a waste treatment written as taking in -1 kg of waste.

Two conventions meet when a database links its inputs to another one. Take
an input of +3 kg of used oil linked to a treatment whose reference is -1 kg:

* EcoSpold 2, openLCA (its reader turns a treatment's reference waste input
  into an output of -1) and Brightway write treatments that way, so in their
  files +3 kg is waste received back from the treatment, a credit. Sending
  3 kg of waste is written as a waste output, or as an input of -3 kg.
* SimaPro, ILCD and EcoSpold 1 write a treatment with a positive reference,
  so +3 kg is a demand that runs the treatment forward, a burden.

Within one file each reading is consistent; the convention only tells the
cross-database link how to read a line that reaches a dependency written the
other way. It leaves alone a -1 treatment inside a SimaPro file, which keeps
the reading of the file it sits in. A Brightway row of +3 kg written by hand
to an EcoSpold 2 treatment stays a credit, as Brightway itself computes it.
EcoSpold 1 has no such link today: its waste-to-treatment rows are read as
coproducts.
-}
data ReferenceConvention
    = -- | A treatment's reference may be negative; an input reaching it is read as written.
      SignedReferences
    | -- | A treatment's reference is positive; an input reaching a negative one is a demand, read with that reference's sign.
      PositiveReferences
    deriving (Eq, Show, Generic, Store, NFData)

-- | The sign of a supplier's reference amount, which a line reaching it may have to take.
data ReferenceSign
    = -- | A treatment written as giving out its waste, -1 kg
      NegativeReference
    | -- | A product, or a treatment written as taking in its waste
      PositiveReference
    deriving (Eq, Show)

-- | The sign as the factor a line is multiplied by.
signFactor :: ReferenceSign -> Double
signFactor NegativeReference = -1
signFactor PositiveReference = 1

{- | What a line of a database in this convention asks of a supplier of this
sign, per unit written: a positive-reference database's +3 kg sent to a -1
treatment is a demand of -3 on it, a signed database's line is read as written.
-}
readingSign :: ReferenceConvention -> ReferenceSign -> Double
readingSign PositiveReferences refSign = signFactor refSign
readingSign SignedReferences _ = 1

-- | The sign of a reference amount.
referenceSignOf :: Double -> ReferenceSign
referenceSignOf amount
    | amount < 0 = NegativeReference
    | otherwise = PositiveReference

{- | Simplified version without indexes (for loading compatibility)
Used during database loading, before conversion to final Vector structure
-}
data SimpleDatabase = SimpleDatabase
    { sdbActivities :: !ActivityMap -- Temporary Map structure
    , sdbTechFlows :: !TechFlowDB
    , sdbBioFlows :: !BioFlowDB
    , sdbWasteFlows :: !WasteFlowDB
    , sdbUnits :: !UnitDB
    , sdbDocumentation :: !DatabaseDocumentation
    , sdbParameters :: !(M.Map Text Parameter)
    , sdbProductSystems :: ![ProductSystem]
    , sdbReferenceConvention :: !ReferenceConvention
    }
    deriving (Generic, Store)

{- | Reconstruct SimpleDatabase from a fully-built Database
Used to skip re-parsing when a valid cache exists during staging
-}
toSimpleDatabase :: Database -> SimpleDatabase
toSimpleDatabase db = simpleDatabaseOf db [0 .. fromIntegral (V.length (dbActivities db)) - 1]

-- | The same, holding only the processes given.
simpleDatabaseOf :: Database -> [ProcessId] -> SimpleDatabase
simpleDatabaseOf db pids =
    SimpleDatabase
        { sdbActivities = M.fromList [(dbProcessIdTable db V.! i, dbActivities db V.! i) | pid <- pids, let i = fromIntegral pid]
        , sdbTechFlows = dbTechFlows db
        , sdbBioFlows = dbBioFlows db
        , sdbWasteFlows = dbWasteFlows db
        , sdbUnits = dbUnits db
        , sdbDocumentation = dbDocumentation db
        , sdbParameters = dbParameters db
        , sdbProductSystems = dbProductSystems db
        , sdbReferenceConvention = dbReferenceConvention db
        }

-- | Blocking reason for cross-database linking failure
data LinkBlocker
    = -- | Product not found at all
      NoNameMatch
    | -- | The supplier ships that product under a unit the demand cannot use.
      UnitIncompatible
        { uiQueryUnit :: !Text
        , uiSupplierUnit :: !Text
        }
    | -- | requestedLoc (no fallback found above threshold)
      LocationUnavailable !Text
    | -- | A match existed and the database's geography_policy rejected it.
      LocationRejectedByPolicy
        { lrRequested :: !Text
        , lrBestCandidate :: !Text
        , lrBestKind :: !LocationKind
        }
    | {- | targetName, targetLocation – a relink-mapping row designated a supplier
      that no pinned dependency ships ('Nothing' when the name matches nowhere,
      'Just' the pinned location when the name exists but not there). A curated
      designation must fail loudly, never fall back to the generic cascade.
      -}
      AliasTargetMissing !Text !(Maybe Text)
    | {- | The targets relink-mapping rows gave one demand's key, which disagree:
      the matcher reports them rather than choosing one.
      -}
      AliasConflict ![Text]
    | -- | A relink-mapping row named this demand and no supplier: the curator declined its link.
      AliasDeclined
    | {- | The databases that hold the identifier of a recorded supplier, where the
      one it was recorded in does not: linking to one of them would be a guess.
      -}
      RecordedInSeveral !(NonEmpty Text)
    deriving (Show, Eq, Ord, Generic, NFData, Store)

{- | A property of a product, which shares can be divided on.

Each names one quantity and nothing else. There is no plain @Mass@: EcoSpold 2
states dry and wet mass separately, and the Abondance cheese block divides
51 % on dry matter where its wet mass would give 12 %, so a key that did not
say which one it meant would be a key nobody could check. 'Price' divides on
what each product brings in, its amount times its price.

A new property goes last: the matrix cache stores the key by position.
-}
data AllocationProperty
    = DryMass
    | WetMass
    | Price
    deriving (Show, Eq, Generic, NFData, Store)

-- | On the wire a property is the word it is written as everywhere else.
instance ToJSON AllocationProperty where
    toJSON = toJSON . propertyName

instance FromJSON AllocationProperty where
    parseJSON raw = do
        word <- parseJSON raw
        maybe (fail ("expected dry mass, wet mass or price, got: " <> T.unpack word)) pure (lookup word [(propertyName p, p) | p <- [DryMass, WetMass, Price]])

instance ToSchema AllocationProperty where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Text)

instance ToJSON BlockKey where
    toJSON = toJSON . blockKeyText

instance FromJSON BlockKey where
    parseJSON raw = parseJSON raw >>= either (fail . T.unpack) pure . parseBlockKey

-- | Nameless, so that a client reads the four words where the field is.
instance ToSchema BlockKey where
    declareNamedSchema _ = pure (NamedSchema Nothing (mempty & type_ ?~ OpenApiString & enum_ ?~ map toJSON blockKeys))

{- | How the shares of a multi-output activity are decided. Maps to TOML field
@allocation@ on a database entry.

* 'Declared'   – the shares the source states, a number or an evaluated formula.
* 'ByProperty' – recomputed from a property of the products.
* 'Unallocated' – none: a block of several products is kept whole, the
  process of a parent database that a database derived from it under one of
  the other keys divides. Its declared shares become prices deduced from
  them, so that the @price@ key gives them back.

A database is loaded under one key, and the same source loaded twice under two
keys is two databases: the choice belongs to the load, because it decides the
inventory of every process the load produces.
-}
data AllocationKey
    = Declared
    | ByProperty !AllocationProperty
    | Unallocated
    deriving (Show, Eq, Generic, NFData, Store)

{- | The word a property is written as, wherever one is written: a warning, a
TOML file, a @meta.toml@, a query parameter.
-}
propertyName :: AllocationProperty -> Text
propertyName prop = case prop of
    DryMass -> "dry mass"
    WetMass -> "wet mass"
    Price -> "price"

-- | The word a key is written as. Inverse of 'parseAllocationKey'.
allocationKeyText :: AllocationKey -> Text
allocationKeyText key = case key of
    Declared -> "declared"
    ByProperty prop -> propertyName prop
    Unallocated -> "none"

{- | The key a word names, case-blind, with the words it could have been when
it names none.

One vocabulary for the config file, the upload metadata and the request that
asks for a key, so a word that works in one works in all three. An unknown
word is refused rather than read as 'Declared': a database loaded under a key
nobody asked for, carrying the name of the key they did ask for, is the silent
misbehaviour this returns 'Left' to avoid.
-}
parseAllocationKey :: Text -> Either Text AllocationKey
parseAllocationKey = parseWord [(allocationKeyText k, k) | k <- [Declared, ByProperty DryMass, ByProperty WetMass, ByProperty Price, Unallocated]]

-- | The word for what a whole process is shared by, wherever one is written. Inverse of 'parseBlockKey'.
blockKeyText :: BlockKey -> Text
blockKeyText key = case key of
    ByShares -> "shares"
    By prop -> propertyName prop

-- | What a word shares a whole process by, case-blind, with the words it could have been when it names nothing.
parseBlockKey :: Text -> Either Text BlockKey
parseBlockKey = parseWord [(blockKeyText k, k) | k <- blockKeys]

-- | Everything a whole process can be shared by, in the order a message offers them.
blockKeys :: [BlockKey]
blockKeys = [By Price, By WetMass, By DryMass, ByShares]

parseWord :: [(Text, a)] -> Text -> Either Text a
parseWord table raw = maybe (Left refusal) Right (lookup (T.toLower (T.strip raw)) table)
  where
    refusal :: Text
    refusal = "expected one of " <> T.intercalate " | " (map fst table) <> ", got: " <> raw

{- | How a database reads its own files: under the shares they declare, or
keeping each block of several products whole as a parent.

Never under a property. A database divided by a property is a child, divided
from a parent by a 'SystemModel', so the readers of every format allocate one
way and the rule for each block lives in one file.
-}
data FileReading
    = ReadDeclared
    | ReadWhole
    deriving (Show, Eq, Generic, NFData, Store)

-- | The key a reader of files applies.
fileReadingKey :: FileReading -> AllocationKey
fileReadingKey reading = case reading of
    ReadDeclared -> Declared
    ReadWhole -> Unallocated

{- | The reading a word names, with what to do instead when it names a
property: @declared@ and @none@ only, the words of 'parseAllocationKey'.
-}
parseFileReading :: Text -> Either Text FileReading
parseFileReading raw =
    parseAllocationKey raw >>= \case
        Declared -> Right ReadDeclared
        Unallocated -> Right ReadWhole
        ByProperty prop ->
            Left $
                propertyName prop
                    <> " is no longer read from the files: read the database under none, as a parent, and derive a child from it with a system model"

{- | How a child is divided from its parent: one property for every block of
several products, exceptions that give some of them another one, and
coproducts left out of the division for what they displace, each with the
reason it was made, and parameters of the parent's processes it sets, each
with its reason. The file it was written in is kept as written, since it is
what a child's delivery cites.
-}
data SystemModel = SystemModel
    { smName :: !Text
    , smVersion :: !Text
    , smDescription :: !(Maybe Text)
    , smDefault :: !AllocationProperty
    , smExceptions :: ![ModelException]
    , smSubstitutions :: ![ModelSubstitution]
    , smParameters :: ![ModelParameter]
    , smText :: !Text
    }
    deriving (Show, Eq, Generic, NFData)

{- | An input parameter of the parent's processes a child takes at another
value: a method choice the parent writes as data, such as how much of a
recycling credit a process claims. Every process that declares it takes the
value.
-}
data ModelParameter = ModelParameter
    { mpName :: !Text
    , mpValue :: !Double -- Finite: only the decoder builds one
    , mpReason :: !Reason
    }
    deriving (Show, Eq, Generic, NFData)

{- | A coproduct of a block of the parent that is not divided: the products
left carry the whole block, credited with what the coproduct displaces, a
process of the parent, 'subRatio' of its product per unit of the coproduct.
-}
data ModelSubstitution = ModelSubstitution
    { subCoproduct :: !ProcessRef
    , subReplaces :: !ProcessRef
    , subRatio :: !Ratio
    , subReason :: !Reason
    }
    deriving (Show, Eq, Generic, NFData)

-- | How much of a product one unit of another displaces. Finite and above zero: only the decoder builds one.
newtype Ratio = Ratio Double
    deriving (Show, Eq, Generic, NFData)

ratioValue :: Ratio -> Double
ratioValue (Ratio r) = r

-- | Some blocks of the parent divided under another property, and why.
data ModelException = ModelException
    { exKey :: !AllocationProperty
    , exReason :: !Reason
    , exSelects :: !Selector
    }
    deriving (Show, Eq, Generic, NFData)

-- | Why an exception was made. Never empty: only the decoder builds one.
newtype Reason = Reason Text
    deriving (Show, Eq, Generic, NFData)

reasonText :: Reason -> Text
reasonText (Reason t) = t

{- | Which blocks of the parent an exception takes: a rule on their
classification, so a block the parent gains later follows it, or named one by
one for a case that stands alone.
-}
data Selector
    = ByClassification !ClassificationFilter
    | ByProcesses !(NonEmpty UUID)
    deriving (Show, Eq, Generic, NFData)

{- | How a database is read: from its files, divided from its parent by a
model, or from nothing but its journal. The parent is the database's source,
which the delete guard, the licence and the patches already follow.

A database read from its journal was created empty for someone to write
into: it has no file, its processes are the ones its journal writes, and its
suppliers are in the databases it depends on. It is told apart from a file
that yields no process, which is refused: that one was meant to hold some.
-}
data Reading
    = FromFiles !FileReading
    | ByModel !SystemModel
    | FromJournal
    deriving (Show, Eq, Generic, NFData)

-- | The model a child was divided by, if it is one.
modelOf :: Reading -> Maybe SystemModel
modelOf reading = case reading of
    ByModel model -> Just model
    FromFiles _ -> Nothing
    FromJournal -> Nothing

-- | A model as a listing names it.
data ModelTitle = ModelTitle
    { mtName :: !Text
    , mtVersion :: !Text
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ModelTitle)

modelTitle :: SystemModel -> ModelTitle
modelTitle model = ModelTitle{mtName = smName model, mtVersion = smVersion model}

{- | The key a listing names for a database: a child's is its model's
default, the one most of its blocks were divided under.
-}
readingKey :: Reading -> AllocationKey
readingKey reading = case reading of
    FromFiles fr -> fileReadingKey fr
    ByModel model -> ByProperty (smDefault model)
    -- An authored process has one product: there is nothing to divide.
    FromJournal -> fileReadingKey ReadDeclared

{- | Per-database knob controlling how aggressively geography may be widened when
linking an exchange to a supplier. Maps to TOML field @geography_policy@.

* 'GeoExact'  – only accept candidates with the exact same location code.
* 'GeoParent' – also accept any ancestor that names a real region in
                location hierarchy (e.g. @Europe@, @RER@). Excludes @GLO@,
                @RoW@, @Unspecified@ and unrelated locations.
* 'GeoGlobal' – accept any candidate the linker can match (current behaviour).
-}
data GeographyPolicy
    = GeoExact
    | GeoParent
    | GeoGlobal
    deriving (Show, Eq, Generic, NFData, Store)

{- | One thing a licence allows or refuses. Attribution is not one of them:
it is what a licence requires, see 'Attribution'.
-}
data Permission
    = -- | Reading the inventory: exchanges, flows, supply chain
      ReadInventory
    | -- | Seeing scores broken down, beyond the single score
      SeeDetailedScores
    | -- | Taking the data out as a file: an export in any format, the files its literature ships
      Download
    | -- | Publishing results computed from the data
      PublishResults
    | -- | Reselling the data itself
      Resell
    | -- | Using the data in an application that is paid for
      PaidApplications
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

permissionCode :: Permission -> Text
permissionCode ReadInventory = "inventory"
permissionCode SeeDetailedScores = "scores"
permissionCode Download = "download"
permissionCode PublishResults = "results"
permissionCode Resell = "resell"
permissionCode PaidApplications = "paid-applications"

parsePermission :: Text -> Either Text Permission
parsePermission = parseCode "permission" permissionCode

instance ToJSON Permission where
    toJSON = toJSON . permissionCode

instance FromJSON Permission where
    parseJSON = withText "Permission" (either (fail . T.unpack) pure . parsePermission)

instance ToSchema Permission where
    declareNamedSchema _ = pure (codeSchema "Permission" permissionCode)

{- | Whether the engine itself refuses a permission a licence does not grant,
or can only show it to the reader as their undertaking. The engine holds back
what it serves: the files, the exchanges with their amounts, and what weighs
in a score. What is done with a result once it is out happens outside it.
-}
data Enforcement = Enforced | Commitment
    deriving (Show, Eq)

enforcement :: Permission -> Enforcement
enforcement Download = Enforced
enforcement ReadInventory = Enforced
enforcement SeeDetailedScores = Enforced
enforcement PublishResults = Commitment
enforcement Resell = Commitment
enforcement PaidApplications = Commitment

-- | Whether results built on the data must name its publisher.
data Attribution = AttributionRequired | AttributionNotRequired
    deriving (Show, Eq, Generic)

attributionRequired :: Attribution -> Bool
attributionRequired AttributionRequired = True
attributionRequired AttributionNotRequired = False

attributionFrom :: Bool -> Attribution
attributionFrom True = AttributionRequired
attributionFrom False = AttributionNotRequired

{- | A common licence, named by its SPDX identifier. Its permissions follow
from its text ('standardTerms'), and nobody adjusts them: CC BY-NC that also
refused downloads would no longer be CC BY-NC, and showing that name over it
would misstate it. Restricting anything a standard licence grants is writing
an 'OwnLicence'.
-}
data StandardLicence = CC0 | CCBY | CCBYSA | CCBYNC | ODbL | Etalab
    deriving (Show, Eq, Enum, Bounded, Generic)

spdxId :: StandardLicence -> Text
spdxId CC0 = "CC0-1.0"
spdxId CCBY = "CC-BY-4.0"
spdxId CCBYSA = "CC-BY-SA-4.0"
spdxId CCBYNC = "CC-BY-NC-4.0"
spdxId ODbL = "ODbL-1.0"
spdxId Etalab = "etalab-2.0"

parseSpdx :: Text -> Either Text StandardLicence
parseSpdx = parseCode "licence" spdxId

-- | What a standard licence says, read from its text.
data StandardTerms = StandardTerms
    { stName :: !Text
    , stUrl :: !Text
    , stRefused :: !(S.Set Permission)
    , stAttribution :: !Attribution
    , stConditions :: ![Text]
    -- ^ What the six permissions cannot say, such as sharing an adaptation under the same licence
    }

standardTerms :: StandardLicence -> StandardTerms
standardTerms CC0 = StandardTerms "CC0 1.0 Universal" "https://creativecommons.org/publicdomain/zero/1.0/" S.empty AttributionNotRequired []
standardTerms CCBY = StandardTerms "Creative Commons Attribution 4.0" "https://creativecommons.org/licenses/by/4.0/" S.empty AttributionRequired []
standardTerms CCBYSA =
    StandardTerms "Creative Commons Attribution-ShareAlike 4.0" "https://creativecommons.org/licenses/by-sa/4.0/" S.empty AttributionRequired [shareAlike]
standardTerms CCBYNC =
    StandardTerms
        "Creative Commons Attribution-NonCommercial 4.0"
        "https://creativecommons.org/licenses/by-nc/4.0/"
        (S.fromList [Resell, PaidApplications])
        AttributionRequired
        ["Any other use primarily intended for commercial advantage is refused too."]
standardTerms ODbL =
    StandardTerms "Open Data Commons Open Database License 1.0" "https://opendatacommons.org/licenses/odbl/1-0/" S.empty AttributionRequired [shareAlike]
standardTerms Etalab =
    StandardTerms "Licence Ouverte 2.0 (Etalab)" "https://www.etalab.gouv.fr/wp-content/uploads/2017/04/ETALAB-Licence-Ouverte-v2.0.pdf" S.empty AttributionRequired []

shareAlike :: Text
shareAlike = "A copy or an adaptation is shared under this same licence."

{- | Whether a reader accepts a licence's text before the engine opens its
database to them. Only an own licence asks it: a standard licence binds by its
text alone, and its publisher has nothing to add to it.
-}
data Acceptance = AcceptanceAsked !UsageCount | NoAcceptance
    deriving (Show, Eq, Generic)

{- | Whether the engine counts the computations made on a database for its
publisher. Only terms its readers accept can ask it, so it lives under
'AcceptanceAsked': a reader who never saw the clause is never counted.
-}
data UsageCount = NotCounted | Counted !Disclosure
    deriving (Show, Eq, Generic)

-- | What the publisher of a counted database sees of whoever computed on it.
data Disclosure
    = -- | Counts only; a process too few readers computed is not shown apart
      ReadersAnonymous
    | -- | Each reader's organization and email domain, never their address
      ReadersNamed
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

disclosureCode :: Disclosure -> Text
disclosureCode ReadersAnonymous = "anonymous"
disclosureCode ReadersNamed = "organizations"

-- | The counting clause as a reader reads it before accepting the terms.
disclosureSentence :: Disclosure -> Text
disclosureSentence ReadersAnonymous = "Its publisher sees how often each of its processes is computed with, without the readers' names."
disclosureSentence ReadersNamed = "Its publisher sees how often each of its processes is computed with, and the organization and email domain of each reader, never the address."

parseDisclosure :: Text -> Either Text Disclosure
parseDisclosure = parseCode "usage" disclosureCode

instance ToJSON Disclosure where
    toJSON = toJSON . disclosureCode

instance FromJSON Disclosure where
    parseJSON = withText "Disclosure" (either (fail . T.unpack) pure . parseDisclosure)

instance ToSchema Disclosure where
    declareNamedSchema _ = pure (codeSchema "Disclosure" disclosureCode)

acceptanceAsked :: Acceptance -> Bool
acceptanceAsked (AcceptanceAsked _) = True
acceptanceAsked NoAcceptance = False

-- | How a database's computations are counted for its publisher, if at all.
licenceUsage :: Licence -> UsageCount
licenceUsage (LicenceOwn OwnLicence{ownAcceptance = AcceptanceAsked usage}) = usage
licenceUsage _ = NotCounted

countedDisclosure :: UsageCount -> Maybe Disclosure
countedDisclosure (Counted d) = Just d
countedDisclosure NotCounted = Nothing

{- | Whether readers accept the terms first, and the counting those terms ask.
A count without acceptance is refused: it would count readers who never saw
the clause.
-}
acceptanceFrom :: Bool -> Maybe Disclosure -> Either Text Acceptance
acceptanceFrom True usage = Right (AcceptanceAsked (maybe NotCounted Counted usage))
acceptanceFrom False Nothing = Right NoAcceptance
acceptanceFrom False (Just _) = Left "usage counts the readers' computations, so they accept the terms first: write accept = true too"

{- | A licence its publisher writes: their text, what it refuses, whether it
requires attribution, and whether its readers accept it first.
-}
data OwnLicence = OwnLicence
    { ownText :: !Text
    , ownRefused :: !(S.Set Permission)
    , ownAttribution :: !Attribution
    , ownAcceptance :: !Acceptance
    }
    deriving (Show, Eq, Generic)

{- | An own licence has a text: one with none would claim terms nobody can read.

Its refusals nest, because each level rebuilds the one below it: the file holds
the inventory, and the inventory recomputes the contributions. Refusing one
while granting what rebuilds it refuses nothing, so it is not a licence anyone
can be held to, and it is refused with what it is missing.
-}
ownLicence :: Text -> S.Set Permission -> Attribution -> Acceptance -> Either Text OwnLicence
ownLicence text refused attribution acceptance
    | T.null (T.strip text) = Left "an own licence needs its text, and this one is empty"
    | (p, missing) : _ <- unnested refused = Left (nestingRefusal p missing)
    | otherwise = Right (OwnLicence text refused attribution acceptance)

{- | Each refused permission whose refusal is undone by another one granted,
with what has to be refused beside it.
-}
unnested :: S.Set Permission -> [(Permission, [Permission])]
unnested refused =
    [ (p, missing)
    | p <- S.toList refused
    , let missing = filter (`S.notMember` refused) (rebuiltBy p)
    , not (null missing)
    ]

-- | The permissions whose grant would rebuild what this one holds back.
rebuiltBy :: Permission -> [Permission]
rebuiltBy SeeDetailedScores = [ReadInventory, Download]
rebuiltBy ReadInventory = [Download]
rebuiltBy Download = []
rebuiltBy PublishResults = []
rebuiltBy Resell = []
rebuiltBy PaidApplications = []

nestingRefusal :: Permission -> [Permission] -> Text
nestingRefusal p missing =
    "refusing " <> permissionCode p <> " refuses " <> T.intercalate " and " (map permissionCode missing) <> " too, since they rebuild it"

{- | What the publisher of a database allows. Unstated is not CC0: nothing is
refused, and nothing is claimed either.
-}
data Licence = LicenceUnstated | LicenceStandard !StandardLicence | LicenceOwn !OwnLicence
    deriving (Show, Eq, Generic)

refusedBy :: Licence -> S.Set Permission
refusedBy LicenceUnstated = S.empty
refusedBy (LicenceStandard l) = stRefused (standardTerms l)
refusedBy (LicenceOwn own) = ownRefused own

granted :: Licence -> Permission -> Bool
granted licence = (`S.notMember` refusedBy licence)

{- | What a reader presents to show they accepted a licence, when it asks it:
a fingerprint of its text and of the counting it asks. A new text, or a new
clause, has a new one, so a reader who accepted the old terms is asked again.
Terms that count nothing hash their text alone, as before counting was a
clause, so the acceptances already given stay valid.
-}
licenceFingerprint :: Licence -> Maybe Text
licenceFingerprint (LicenceOwn OwnLicence{ownText = text, ownAcceptance = AcceptanceAsked usage}) =
    Just (T.take 16 (T.pack (show (hashWith SHA256 (TE.encodeUtf8 (text <> clause usage))))))
  where
    clause NotCounted = ""
    -- A NUL, which a written licence never holds: no text, however it ends, passes for a clause.
    clause (Counted d) = "\0usage: " <> disclosureCode d
licenceFingerprint _ = Nothing

-- | The terms a reader of a database accepts before it is opened to them.
data Terms = Terms
    { termsDatabase :: !Text
    , termsText :: !Text
    , termsFingerprint :: !Text
    , termsUsage :: !(Maybe Disclosure)
    -- ^ The counting the terms ask, accepted with their text; none when nothing is counted
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped Terms)

{- | The terms the licences of these databases ask a reader to accept, once per
text: a copy is served under its source's licence, and is accepted with it.
-}
termsAsked :: [(Text, Licence)] -> [Terms]
termsAsked licences =
    nubOrdOn
        termsFingerprint
        [ Terms name (ownText own) fingerprint (countedDisclosure (licenceUsage licence))
        | (name, licence@(LicenceOwn own)) <- licences
        , Just fingerprint <- [licenceFingerprint licence]
        ]

-- | The terms among these that the reader has not accepted.
missingTerms :: S.Set Text -> [Terms] -> [Terms]
missingTerms accepted = filter ((`S.notMember` accepted) . termsFingerprint)

{- | Which published database a database is: the name its publisher gives it,
the version, and the system model when the publisher ships several. Two
engines that each hold a database of the same release hold the same data, so
a model built on one can be computed on the other.

Its owner declares it. The files say only the system model: an EcoSpold 2
file's @majorRelease@ and @minorRelease@ name the release of the format, the
same "3.0" on every 3.x database.
-}
data Release = Release
    { releaseName :: !Text
    , releaseVersion :: !Text
    , releaseSystemModel :: !(Maybe Text)
    }
    deriving (Show, Eq, Generic, NFData)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Release)

{- | A release a computation read, on a database whose terms ask its
computations to be counted, with what its publisher sees of the reader. A
release that is not counted is never written down, so there is no such value
for one.
-}
data CountedRelease = CountedRelease
    { crRelease :: !Release
    , crDisclosure :: !Disclosure
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CountedRelease)

{- | The name a database is shown under, which its owner may change: never its
slug, which its links and the databases depending on it keep. Never blank,
the same rule an upload's name meets.
-}
newtype DisplayName = DisplayName {displayNameText :: Text}
    deriving (Show, Eq)
    deriving (ToJSON, ToSchema) via Text

-- | The name with the spaces around it dropped, or nothing when only spaces are left.
mkDisplayName :: Text -> Maybe DisplayName
mkDisplayName = fmap DisplayName . nonBlankText

{- | A text without the spaces around it, or nothing when only spaces are left,
so that a blank value and none are one state.
-}
nonBlankText :: Text -> Maybe Text
nonBlankText = mfilter (not . T.null) . Just . T.strip

instance FromJSON DisplayName where
    parseJSON = withText "DisplayName" (maybe (fail "A database's name cannot be blank") pure . mkDisplayName)

{- | How a database's data came to differ from the files it was read from: its
own edits, kept in its journal, and a division of its multi-output blocks other
than its source's. The two are independent, and a database with neither is
unmodified. A copy inherits its source's edits, so it differs from the files
as much as its source does.

A modified database names, by its name, the original whose data it modifies,
which its modified data never leave without the report of their changes. A
database written in Volca from an empty one modifies no one's data, and names
none.
-}
data Modification = Modification
    { modificationEdited :: !Bool
    , modificationReallocated :: !Bool
    , modificationOriginal :: !(Maybe Text)
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Modification)

unmodified :: Modification
unmodified = Modification False False Nothing

isModified :: Modification -> Bool
isModified (Modification edited reallocated _) = edited || reallocated

{- | The moment the engine made a database, a method collection or a reference
table, to the second. Written as text it sorts in the order of time, which is
what lets a reader order a list by it without parsing. Kept only for what the
engine made: what a configuration file declares, and what was made before the
engine kept it, has no such moment, and it is not guessed from the age of a
file, which every edit renews.
-}
newtype AddedAt = AddedAt UTCTime
    deriving (Show, Eq, Ord)

addedFormat :: String
addedFormat = "%Y-%m-%dT%H:%M:%SZ"

addedAt :: UTCTime -> AddedAt
addedAt (UTCTime day time) = AddedAt (UTCTime day (fromInteger (floor time)))

addedNow :: IO AddedAt
addedNow = addedAt <$> getCurrentTime

addedText :: AddedAt -> Text
addedText (AddedAt time) = T.pack (formatTime defaultTimeLocale addedFormat time)

parseAdded :: Text -> Maybe AddedAt
parseAdded = fmap AddedAt . parseTimeM False defaultTimeLocale addedFormat . T.unpack

instance ToJSON AddedAt where
    toJSON = toJSON . addedText

instance FromJSON AddedAt where
    parseJSON = withText "AddedAt" (maybe (fail "not a moment written as 2026-10-28T13:30:59Z") pure . parseAdded)

{- | Whether two releases are the same, read the way people write them: case
and the run of spaces between words aside, but "3.12" is not "3.12.1".
-}
sameRelease :: Release -> Release -> Bool
sameRelease a b = key a == key b
  where
    key :: Release -> (Text, Text, Maybe Text)
    key r = (releaseSpelling (releaseName r), releaseSpelling (releaseVersion r), releaseSpelling <$> releaseSystemModel r)

-- | Whether two releases are of the same published database, whatever their version.
sameReleaseName :: Release -> Release -> Bool
sameReleaseName a b = releaseSpelling (releaseName a) == releaseSpelling (releaseName b)

-- | A release's field as it is compared: case and the run of spaces between words aside.
releaseSpelling :: Text -> Text
releaseSpelling = T.toCaseFold . T.unwords . T.words

{- | A release a packaged database was built on, and the database its reader
accepted in its place, if they did. Without one, its inputs link only to a
database of that release: a model is not computed on other data than its
author's unless its reader says so.
-}
data Requirement = Requirement
    { reqRelease :: !Release
    , reqSubstitute :: !(Maybe Text)
    }
    deriving (Show, Eq)

{- | The label an EcoSpold 2 activity's documentation files its system model
under, written by the parser and read by 'systemModelsRead'.
-}
systemModelLabel :: Text
systemModelLabel = "System model"

{- | The labels of the documentation sections the writers read by label, and
which the readers file the texts under: the technology a dataset describes,
the period its data stands for, what an EcoSpold 1 process or an EcoSpold 2
activity includes, the place it stands for, how it was sampled and
extrapolated, and the volume produced.
-}
technologyLabel, timePeriodLabel, includedProcessesLabel, includedActivitiesLabel, geographyLabel, samplingLabel, extrapolationsLabel, productionVolumeLabel :: Text
technologyLabel = "Technology"
timePeriodLabel = "Time period"
includedProcessesLabel = "Included processes"
includedActivitiesLabel = "Included activities"
geographyLabel = "Geography"
samplingLabel = "Sampling procedure"
extrapolationsLabel = "Extrapolations"
productionVolumeLabel = "Production volume"

-- | The text of the documentation section a dataset states under this label, or nothing.
sectionText :: Text -> Activity -> Text
sectionText label act = T.intercalate "\n" [docText s | s <- activityDocumentation act, docLabel s == label]

{- | The system models the activities of a database state, each once. One is
the proposal its owner confirms; several, the owner is shown them all rather
than one picked for them.
-}
systemModelsRead :: (Foldable f) => f Activity -> [Text]
systemModelsRead activities =
    S.toList
        ( S.fromList
            [ docText section
            | activity <- toList activities
            , section <- activityDocumentation activity
            , docLabel section == systemModelLabel
            , not (T.null (docText section))
            ]
        )

{- | What a reader is told in place of what the licence of a database holds
back. Said of the database rather than quoted from the licence: an own
licence's text is the publisher's, of any length.
-}
withheldSentence :: Text -> Permission -> Text
withheldSentence dbName p = "The licence of " <> dbName <> " " <> withheld p <> "."
  where
    withheld :: Permission -> Text
    withheld SeeDetailedScores = "keeps to itself what weighs in its scores"
    withheld ReadInventory = "keeps the amounts of its exchanges to itself"
    withheld Download = "does not allow downloading it"
    withheld PublishResults = "does not allow publishing results computed from it"
    withheld Resell = "does not allow reselling it"
    withheld PaidApplications = "does not allow using it in a paid application"

{- | Why the aggregated inventory of a database is refused: it sums a
dependency's exchanges, whose amounts that dependency's licence keeps.
-}
includedSentence :: Text -> Text -> Text
includedSentence dbName dependency =
    "The inventory of " <> dbName <> " includes " <> dependency <> "'s, whose licence keeps the amounts of its exchanges to itself."

{- | The keys a database states its licence with, in the engine's config and in
an upload's metadata alike: @licence@ names a standard one, @licence_text@,
@refuses@, @attribution@, @accept@ and @usage@ write an own one.
-}
data LicenceKeys = LicenceKeys
    { lkId :: !(Maybe Text)
    , lkText :: !(Maybe Text)
    , lkRefuses :: !(Maybe [Text])
    , lkAttribution :: !(Maybe Bool)
    , lkAccept :: !(Maybe Bool)
    , lkUsage :: !(Maybe Text)
    }

{- | Read the keys as exactly one licence, or refuse: a permission nobody can
read, or both forms at once, has more than one reading, and reading it as
granted would hand out what its publisher refused. An own licence that says
nothing of attribution requires it, the cautious reading; one that says
nothing of acceptance does not ask it, since only its publisher can.
-}
licenceFromKeys :: LicenceKeys -> Either Text Licence
licenceFromKeys (LicenceKeys Nothing Nothing Nothing Nothing Nothing Nothing) = Right LicenceUnstated
licenceFromKeys (LicenceKeys (Just spdx) Nothing Nothing Nothing Nothing Nothing) = LicenceStandard <$> parseSpdx spdx
licenceFromKeys (LicenceKeys Nothing (Just text) refuses attribution accept usage) = do
    refused <- traverse parsePermission (concat refuses)
    acceptance <- acceptanceFrom (fromMaybe False accept) =<< traverse parseDisclosure usage
    LicenceOwn <$> ownLicence text (S.fromList refused) (maybe AttributionRequired attributionFrom attribution) acceptance
licenceFromKeys (LicenceKeys (Just _) _ _ _ _ _) =
    Left "licence names a standard licence, which is not adjusted: drop licence_text, refuses, attribution, accept and usage, or drop licence to write an own one"
licenceFromKeys (LicenceKeys Nothing Nothing _ _ _ _) = Left "refuses, attribution, accept and usage belong to an own licence: write its licence_text too"

-- | The keys a licence is written back with, the inverse of 'licenceFromKeys'.
licenceKeys :: Licence -> LicenceKeys
licenceKeys LicenceUnstated = LicenceKeys Nothing Nothing Nothing Nothing Nothing Nothing
licenceKeys (LicenceStandard l) = LicenceKeys (Just (spdxId l)) Nothing Nothing Nothing Nothing Nothing
licenceKeys licence@(LicenceOwn own) =
    LicenceKeys
        Nothing
        (Just (ownText own))
        (Just (map permissionCode (S.toList (ownRefused own))))
        (Just (attributionRequired (ownAttribution own)))
        (Just (acceptanceAsked (ownAcceptance own)))
        (disclosureCode <$> countedDisclosure (licenceUsage licence))

data LicenceKind = KindUnstated | KindStandard | KindOwn
    deriving (Show, Eq, Enum, Bounded)

licenceKindCode :: LicenceKind -> Text
licenceKindCode KindUnstated = "unstated"
licenceKindCode KindStandard = "standard"
licenceKindCode KindOwn = "own"

instance ToJSON LicenceKind where
    toJSON = toJSON . licenceKindCode

instance ToSchema LicenceKind where
    declareNamedSchema _ = pure (codeSchema "LicenceKind" licenceKindCode)

-- | One permission as a licence settles it, and whether the engine holds it back.
data PermissionState = PermissionState
    { psPermission :: !Permission
    , psGranted :: !Bool
    , psEnforced :: !Bool
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped PermissionState)

{- | A licence on the wire. A request names one with @kind@ and the fields
that kind takes (@id@; or @text@, @refused@, @attribution@, @accept@ and @usage@); the answer is
the same object completed with what the engine derives from it, so a client
has one shape to read and write.
-}
data LicenceView = LicenceView
    { lvKind :: !LicenceKind
    , lvId :: !(Maybe Text)
    , lvName :: !(Maybe Text)
    , lvUrl :: !(Maybe Text)
    , lvText :: !(Maybe Text)
    , lvRefused :: ![Permission]
    , lvAttribution :: !Bool
    , lvConditions :: ![Text]
    , lvPermissions :: ![PermissionState]
    , lvAccept :: !Bool
    , lvUsage :: !(Maybe Disclosure)
    -- ^ The counting the licence asks for its publisher; none when nothing is counted
    , lvAcceptance :: !(Maybe Text)
    -- ^ The fingerprint a reader presents to show they accepted the text, when the licence asks it
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped LicenceView)

licenceView :: Licence -> LicenceView
licenceView licence = case licence of
    LicenceUnstated -> base KindUnstated
    LicenceStandard l ->
        let terms = standardTerms l
         in (base KindStandard)
                { lvId = Just (spdxId l)
                , lvName = Just (stName terms)
                , lvUrl = Just (stUrl terms)
                , lvAttribution = attributionRequired (stAttribution terms)
                , lvConditions = stConditions terms
                }
    LicenceOwn own ->
        (base KindOwn)
            { lvText = Just (ownText own)
            , lvAttribution = attributionRequired (ownAttribution own)
            , lvAccept = acceptanceAsked (ownAcceptance own)
            , lvUsage = countedDisclosure (licenceUsage licence)
            }
  where
    base :: LicenceKind -> LicenceView
    base kind =
        LicenceView
            { lvKind = kind
            , lvId = Nothing
            , lvName = Nothing
            , lvUrl = Nothing
            , lvText = Nothing
            , lvRefused = S.toList (refusedBy licence)
            , lvAttribution = False
            , lvConditions = []
            , lvPermissions = [PermissionState p (granted licence p) (enforcement p == Enforced) | p <- [minBound .. maxBound]]
            , lvAccept = False
            , lvUsage = Nothing
            , lvAcceptance = licenceFingerprint licence
            }

instance ToJSON Licence where
    toJSON = toJSON . licenceView

-- | Reads only what a request names; the derived fields an answer carries are ignored, so an answer can be sent back as it came.
instance FromJSON Licence where
    parseJSON = withObject "Licence" $ \o ->
        o .: "kind" >>= \case
            "unstated" -> pure LicenceUnstated
            "standard" -> do
                licence <- o .: "id" >>= either (fail . T.unpack) (pure . LicenceStandard) . parseSpdx
                -- An answer sent back carries what its licence derives; anything else would adjust it.
                refused <- o .:? "refused"
                attribution <- o .:? "attribution"
                text <- o .:? "text" :: Parser (Maybe Text)
                accept <- o .:? "accept"
                usage <- o .:? "usage" :: Parser (Maybe Disclosure)
                let view = licenceView licence
                    adjusted =
                        maybe False ((/= S.fromList (lvRefused view)) . S.fromList) refused
                            || maybe False (/= lvAttribution view) attribution
                            || isJust text
                            || accept == Just True
                            || isJust usage
                if adjusted
                    then fail "a standard licence is not adjusted: send an own licence to say more than its text does"
                    else pure licence
            "own" -> do
                text <- o .: "text"
                refused <- o .:? "refused" .!= []
                attribution <- o .: "attribution"
                accept <- o .:? "accept" .!= False
                usage <- o .:? "usage"
                either (fail . T.unpack) (pure . LicenceOwn) (ownLicence text (S.fromList refused) (attributionFrom attribution) =<< acceptanceFrom accept usage)
            other -> fail ("kind: expected unstated, standard or own, got " <> T.unpack other)

instance ToSchema Licence where
    declareNamedSchema _ = (\(NamedSchema _ schema) -> NamedSchema (Just "Licence") schema) <$> declareNamedSchema (Proxy :: Proxy LicenceView)

-- | Every standard licence, as the engine describes it.
standardLicences :: [Licence]
standardLicences = map LicenceStandard [minBound .. maxBound]

-- | Read a code back through the function that writes it, naming every admitted one when it is not.
parseCode :: (Enum a, Bounded a) => Text -> (a -> Text) -> Text -> Either Text a
parseCode what code raw =
    -- Case does not tell two codes apart, so a code in another case has one reading.
    maybe (Left refusal) Right (lookup (T.toCaseFold raw) [(T.toCaseFold (code a), a) | a <- [minBound .. maxBound]])
  where
    refusal :: Text
    refusal = what <> ": expected one of " <> T.intercalate ", " (map code [minBound .. maxBound]) <> ", got \"" <> raw <> "\""

{- | Classification of how a candidate's location relates to the requested one.
Produced by 'Database.CrossLinking.acceptableLocation' and surfaced alongside
fallback warnings so the UI can distinguish gentle widening (parent region)
from hard widening (global / unrelated).
-}
data LocationKind
    = -- | Exact code match
      ExactLoc
    | -- | Ancestor region in the hierarchy (e.g. FR → Europe / RER)
      ParentLoc
    | -- | @GLO@, @RoW@ or @Unspecified@
      GlobalLoc
    | -- | Different but not in the hierarchy (e.g. SimaPro "Mixed data")
      UnrelatedLoc
    deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData, Store)

{- | Stable lowercase wire code for a 'LocationKind'. Single source of truth
shared by the JSON encoder and the human-readable rejection reason, so the UI
never sees raw Haskell constructor names like @"ParentLoc"@.
-}
locationKindCode :: LocationKind -> Text
locationKindCode ExactLoc = "exact"
locationKindCode ParentLoc = "parent"
locationKindCode GlobalLoc = "global"
locationKindCode UnrelatedLoc = "unrelated"

{- | Lowercase-wire-code ToJSON for 'LocationKind'. Stays in lock-step with
'locationKindCode' so the JSON output and the rejection-reason text can
never drift apart.
-}
instance ToJSON LocationKind where
    toJSON = toJSON . locationKindCode

-- | How a 'LinkBlocker' is spelled on the wire: a stable code, and what it was about.
data BlockerReason = BlockerReason
    { brReason :: !Text
    , brDetail :: !(Maybe Text)
    }
    deriving (Show, Eq, Ord, Generic, NFData)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped BlockerReason)

{- | The wire spelling of a 'LinkBlocker' – single source of truth shared by the
setup page's missing-supplier list and the supplier-gap report, so the two
surfaces can never name the same blocker differently.
-}
blockerReason :: LinkBlocker -> BlockerReason
blockerReason blocker = case blocker of
    NoNameMatch -> BlockerReason "no_name_match" Nothing
    UnitIncompatible{uiQueryUnit = q, uiSupplierUnit = s} ->
        BlockerReason "unit_incompatible" (Just (q <> " vs " <> s))
    LocationUnavailable loc -> BlockerReason "location_unavailable" (Just loc)
    LocationRejectedByPolicy{lrRequested = req, lrBestCandidate = act, lrBestKind = kind} ->
        BlockerReason "location_rejected" (Just (req <> " ↛ " <> act <> " (" <> locationKindCode kind <> ")"))
    AliasTargetMissing name mLoc ->
        BlockerReason "alias_target_missing" (Just (name <> maybe "" (" @ " <>) mLoc))
    AliasConflict targets ->
        BlockerReason "alias_conflict" (Just (T.intercalate " | " targets))
    AliasDeclined -> BlockerReason "alias_declined" Nothing
    RecordedInSeveral databases -> BlockerReason "recorded_in_several" (Just (T.intercalate " | " (NE.toList databases)))

-- | The demands a request left unsupplied, by the reason each was refused for.
reasonCounts :: UnresolvedProduct -> M.Map BlockerReason Int
reasonCounts = M.mapKeysWith (+) blockerReason . upBlockers

{- | What a tally of refusals amounts to: one reason per wire code, each
carrying the demands it refused, biggest first.

Two demands refused at two different locations are one reason counted twice,
not two reasons - a product demanded at forty locations no dependency serves
would otherwise be forty lines on a page that shows ten products, and the
locations themselves are already listed by 'cdlLocationUnresolved'. A code's
detail survives when every refusal under it states the same one, and is left
out when they differ, no single one of them describing the group.
-}
reasonsOf :: M.Map BlockerReason Int -> [(BlockerReason, Int)]
reasonsOf =
    sortOn (Down . snd) . map row . M.toList . M.fromListWith (M.unionWith (+)) . map coded . M.toList
  where
    coded :: (BlockerReason, Int) -> (Text, M.Map (Maybe Text) Int)
    coded (reason, n) = (brReason reason, M.singleton (brDetail reason) n)

    row :: (Text, M.Map (Maybe Text) Int) -> (BlockerReason, Int)
    row (code, details) = (BlockerReason code (soleDetail details), sum (M.elems details))

    soleDetail :: M.Map (Maybe Text) Int -> Maybe Text
    soleDetail details = case M.keys details of
        [detail] -> detail
        _ -> Nothing

instance FromJSON LocationKind where
    parseJSON v = do
        s <- parseJSON v
        maybe (fail $ "Invalid LocationKind: " <> T.unpack s) pure (codedBy locationKindCode s)

{- | The value a wire code names, read off the code function itself so a decoder
cannot fall behind the encoder. Inverse of the @*Code@ functions.
-}
codedBy :: (Enum a, Bounded a) => (a -> Text) -> Text -> Maybe a
codedBy code s = find ((== s) . code) [minBound .. maxBound]

{- | OpenAPI schema for an enum spelled on the wire as lowercase codes. The
generic schema would expose the raw Haskell constructor names; taking the codes
from the same function the encoder uses keeps the spec in sync with the ToJSON.
-}
codeSchema :: (Enum a, Bounded a) => Text -> (a -> Text) -> NamedSchema
codeSchema name code =
    NamedSchema (Just name) $
        mempty
            & type_ ?~ OpenApiString
            & enum_ ?~ map (toJSON . code) [minBound .. maxBound]

instance ToSchema LocationKind where
    declareNamedSchema _ = pure (codeSchema "LocationKind" locationKindCode)

{- | How serious a dataset-soundness finding is. Declaration order is the
severity order, so 'Ord' sorts the worst findings first.

The constructors carry a @Sev@ suffix for the same reason 'LocationKind' has
@Loc@: this module is re-exported wholesale, and bare @Warning@ / @Info@ would
collide with 'Progress.ProgressLevel' wherever both are imported.
-}
data Severity
    = -- | Breaks scoring or a faithful round-trip
      DangerSev
    | -- | Suspicious: legal data, but likely a mistake
      WarningSev
    | -- | Incomplete rather than wrong
      InfoSev
    deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData)

{- | Stable lowercase wire code for a 'Severity'. Single source of truth shared
by the JSON encoder and the schema, so consumers never see raw Haskell
constructor names like @"DangerSev"@.
-}
severityCode :: Severity -> Text
severityCode DangerSev = "danger"
severityCode WarningSev = "warning"
severityCode InfoSev = "info"

instance ToJSON Severity where
    toJSON = toJSON . severityCode

instance FromJSON Severity where
    parseJSON v = do
        s <- parseJSON v
        maybe (fail $ "Invalid Severity: " <> T.unpack s) pure (codedBy severityCode s)

instance ToSchema Severity where
    declareNamedSchema _ = pure (codeSchema "Severity" severityCode)

-- | A product whose supplier was found at a wider geography than requested.
data LocationFallback = LocationFallback
    { lfProduct :: !Text
    , lfRequested :: !Text
    , lfActual :: !Text
    , lfKind :: !LocationKind
    }
    deriving (Show, Eq, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped LocationFallback)

{- | A product whose supplier could not be linked – either because no candidate
matched the name/unit, or because every geographic candidate was rejected by
the database's 'GeographyPolicy'.
-}
data LocationUnresolved = LocationUnresolved
    { luProduct :: !Text
    , luRequested :: !Text
    , luReason :: !Text
    }
    deriving (Show, Eq, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped LocationUnresolved)

{- | An input that named a specific source supplier by @activityLinkId@ which no
loaded dependency provides, so it was resolved by attribute matching (name /
location / unit) instead of exact identity.

This is the cross-version signal: a partial EcoSpold2 import carries the
activity UUIDs of the exact ecoinvent release it was cut from. Linking it
against a *different* release leaves those UUIDs unmatched, and the attribute
matcher stitches an approximate supplier in their place. Surfacing these lets a
consumer verify the dependency is the intended release rather than trust an
approximate match as exact. Distinct from nil-link inputs (SimaPro), which never
had a source identity and whose attribute match is expected, not a caveat.
-}
data AttributeFallback = AttributeFallback
    { afProduct :: !Text
    -- ^ Consumer-side product name that was matched
    , afRequested :: !Text
    -- ^ Location requested by the consumer input
    , afMatched :: !Text
    -- ^ Location of the supplier actually linked
    , afSourceDatabase :: !Text
    -- ^ Dependency that supplied the attribute match
    }
    deriving (Show, Eq, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped AttributeFallback)

{- | One input several activities of the same dependency answer equally well.

Their scores tie, so the ranking's winner is a choice nothing in the data made:
in a released background database, @electricity, medium voltage@ in GLO is the reference
product of 27 activities, and most of them are cut-off co-outputs carrying no
burden – linking to one of those rather than the market group is off by orders
of magnitude, in the quiet direction. Reported so the consumer can name the
supplier it meant, by the activity name its source states or a relink mapping.
-}
data SupplierAmbiguity = SupplierAmbiguity
    { saProduct :: !Text
    -- ^ Consumer-side product name that was matched
    , saRequested :: !Text
    -- ^ Location requested by the consumer input
    , saChosen :: !Text
    -- ^ Activity the ranking returned
    , saCandidates :: !Int
    -- ^ How many activities of that database tied for it
    , saSourceDatabase :: !Text
    -- ^ Dependency the tie is inside
    }
    deriving (Show, Eq, Generic, NFData, Store)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplierAmbiguity)

{- | One request no dependency answers: every reason a demand making it was
refused, and how many demands each reason refused.

The reasons are counted separately because one request can be blocked for
several, the unit being no part of it: two activities asking in a unit the
supplier does not ship, three more asking in one it ships and refused for
another reason. A single blocker plus a total
could not tell that apart from five demands refused for one reason, so every
surface reading this has to say what it does with several.
-}
newtype UnresolvedProduct = UnresolvedProduct
    { upBlockers :: M.Map LinkBlocker Int
    -- ^ How many demands each reason refused
    }
    deriving (Show, Eq, Generic, NFData, Store)

-- | Demands from every reason: what a product costs, whatever refused it.
upDemands :: UnresolvedProduct -> Int
upDemands = sum . M.elems . upBlockers

instance Semigroup UnresolvedProduct where
    UnresolvedProduct a <> UnresolvedProduct b = UnresolvedProduct (M.unionWith (+) a b)

{- | Statistics from cross-database linking
Only essential state is stored; counts are derived via accessor functions.
-}
data CrossDBLinkingStats = CrossDBLinkingStats
    { cdlLinks :: ![CrossDBLink]
    -- ^ Resolved cross-DB links (technosphere + waste)
    , cdlUnresolvedRequests :: !(M.Map SupplierRequest UnresolvedProduct)
    -- ^ What each refused request asked for -> the demands it left unsupplied
    , cdlUnknownUnits :: !(S.Set Text)
    -- ^ Unknown units from sdbUnits
    , cdlLocationFallbacks :: ![LocationFallback]
    -- ^ Accepted links with widened geography, tagged with 'LocationKind'
    , cdlLocationUnresolved :: ![LocationUnresolved]
    -- ^ Inputs rejected by policy or with no candidate
    , cdlAttributeFallbacks :: ![AttributeFallback]
    -- ^ Source-identity inputs matched by attributes instead (cross-version)
    , cdlSupplierAmbiguities :: ![SupplierAmbiguity]
    -- ^ Inputs several activities of one dependency answered equally well
    , cdlTotalInputs :: !Int
    -- ^ Total technosphere inputs at time of linking
    , cdlWasteExactLinks :: !Int
    -- ^ Orphan waste exchanges resolved by exact UUID / canonical-name match
    , cdlWasteAmbiguous :: !Int
    -- ^ Orphan waste exchanges with matches in 2+ databases (stayed orphan)
    , cdlCutoffWasteCount :: !Int
    -- ^ Orphan waste exchanges with no match in any DB (true cut-offs)
    }
    deriving (Generic, NFData, Store)

{- | Field-wise '<>'. On unresolved-request collision the two reason tallies are
added reason by reason, so nothing a run recorded is lost to the run it merges
with. Hand-written: bare 'Int' has no canonical 'Monoid'.
-}
instance Semigroup CrossDBLinkingStats where
    s1 <> s2 =
        CrossDBLinkingStats
            { cdlLinks = cdlLinks s1 <> cdlLinks s2
            , cdlUnresolvedRequests = M.unionWith (<>) (cdlUnresolvedRequests s1) (cdlUnresolvedRequests s2)
            , cdlUnknownUnits = cdlUnknownUnits s1 <> cdlUnknownUnits s2
            , cdlLocationFallbacks = cdlLocationFallbacks s1 <> cdlLocationFallbacks s2
            , cdlLocationUnresolved = cdlLocationUnresolved s1 <> cdlLocationUnresolved s2
            , cdlAttributeFallbacks = cdlAttributeFallbacks s1 <> cdlAttributeFallbacks s2
            , cdlSupplierAmbiguities = cdlSupplierAmbiguities s1 <> cdlSupplierAmbiguities s2
            , cdlTotalInputs = cdlTotalInputs s1 + cdlTotalInputs s2
            , cdlWasteExactLinks = cdlWasteExactLinks s1 + cdlWasteExactLinks s2
            , cdlWasteAmbiguous = cdlWasteAmbiguous s1 + cdlWasteAmbiguous s2
            , cdlCutoffWasteCount = cdlCutoffWasteCount s1 + cdlCutoffWasteCount s2
            }

instance Monoid CrossDBLinkingStats where
    mempty =
        CrossDBLinkingStats
            { cdlLinks = []
            , cdlUnresolvedRequests = M.empty
            , cdlUnknownUnits = S.empty
            , cdlLocationFallbacks = []
            , cdlLocationUnresolved = []
            , cdlAttributeFallbacks = []
            , cdlSupplierAmbiguities = []
            , cdlTotalInputs = 0
            , cdlWasteExactLinks = 0
            , cdlWasteAmbiguous = 0
            , cdlCutoffWasteCount = 0
            }

{- | One row per key, the first one seen, ordered by the key.

A report list holds one row per occurrence, and the same case is met once per
input that runs into it: a reader wants the case, not the tally. Which of the
rows survives has to be said rather than left to the argument order of
'M.fromListWith', and the key order is what groups a product's rows together on
the page that shows them.
-}
oncePerKey :: (Ord k) => (a -> k) -> [a] -> [a]
oncePerKey key = sortOn key . nubOrdOn key

-- | One location fallback per (product, requested location).
deduplicateFallbacks :: [LocationFallback] -> [LocationFallback]
deduplicateFallbacks = oncePerKey (\f -> (lfProduct f, lfRequested f))

-- | One unresolved entry per (product, requested location).
deduplicateUnresolved :: [LocationUnresolved] -> [LocationUnresolved]
deduplicateUnresolved = oncePerKey (\u -> (luProduct u, luRequested u))

-- | One attribute fallback per (product, requested location).
deduplicateAttributeFallbacks :: [AttributeFallback] -> [AttributeFallback]
deduplicateAttributeFallbacks = oncePerKey (\a -> (afProduct a, afRequested a))

-- | One supplier ambiguity per (product, requested location).
deduplicateSupplierAmbiguities :: [SupplierAmbiguity] -> [SupplierAmbiguity]
deduplicateSupplierAmbiguities = oncePerKey (\a -> (saProduct a, saRequested a))

-- | Number of resolved cross-DB links
crossDBLinksCount :: CrossDBLinkingStats -> Int
crossDBLinksCount = length . cdlLinks

-- | Number of unresolved inputs
unresolvedCount :: CrossDBLinkingStats -> Int
unresolvedCount = sum . map upDemands . M.elems . cdlUnresolvedRequests

{- | The links that carry an amount. The solve leaves a link of zero out
('Matrix.accumulateDepDemandsWith'), so it is no reason to depend on the
database of its supplier: an EcoSpold 2 dataset keeps its inputs of zero, and
linked, a complete database would depend on every other one loaded beside it.
-}
carryingLinks :: [CrossDBLink] -> [CrossDBLink]
carryingLinks = filter ((/= 0) . cdlCoefficient)

-- | Links carrying an amount, grouped by source database ('carryingLinks').
crossDBBySource :: CrossDBLinkingStats -> M.Map Text Int
crossDBBySource = M.fromListWith (+) . map (\l -> (cdlSourceDatabase l, 1)) . carryingLinks . cdlLinks

{- | The links into these databases only, and what linking said of the
suppliers it found there. A link into any other one would outlive it:
unloading, relinking and the export follow a database's dependencies, never
its links.
-}
linksInto :: [Text] -> CrossDBLinkingStats -> CrossDBLinkingStats
linksInto names stats =
    stats
        { cdlLinks = filter (kept . cdlSourceDatabase) (cdlLinks stats)
        , cdlAttributeFallbacks = filter (kept . afSourceDatabase) (cdlAttributeFallbacks stats)
        , cdlSupplierAmbiguities = filter (kept . saSourceDatabase) (cdlSupplierAmbiguities stats)
        }
  where
    kept = (`S.member` S.fromList names)

{- | Minimal set of source databases needed to preserve the best supplier
choice of every link carrying an amount ('carryingLinks'). A DB is included iff at least one link cannot be supplied
by any already-included DB at the same score (its tied set is disjoint
from the running selection). Ties between equally-valid DBs are broken
alphabetically for determinism.

This is the canonical pre-selection rule: any DB that wins links only
"by tie-break" against an already-needed DB is dropped as redundant.
-}
computeMinimalSelectedDeps :: [CrossDBLink] -> [Text]
computeMinimalSelectedDeps links =
    let tiedSets = [S.insert (cdlSourceDatabase l) (S.fromList (cdlTiedAlternatives l)) | l <- carryingLinks links]
        essential = S.unions [s | s <- tiedSets, S.size s == 1]
        uncovered = filter (S.null . S.intersection essential) tiedSets
     in S.toAscList (greedyCover essential uncovered)
  where
    greedyCover :: S.Set Text -> [S.Set Text] -> S.Set Text
    greedyCover covered [] = covered
    greedyCover covered uncov =
        let pick = S.findMin (S.unions uncov)
            covered' = S.insert pick covered
            uncov' = filter (S.notMember pick) uncov
         in greedyCover covered' uncov'

{- | Databases that contributed at least one link carrying an amount but are redundant
under 'computeMinimalSelectedDeps'. Useful to surface in the setup UI as
"available but not needed".
-}
crossDBRedundantSources :: [CrossDBLink] -> [Text] -> [Text]
crossDBRedundantSources links selected =
    let winners = S.fromList (map cdlSourceDatabase (carryingLinks links))
     in S.toAscList (winners `S.difference` S.fromList selected)

{- | Cross-database link: records that an exchange in this database
sources from a supplier in another database.

At solve time, these links are used to compute demand for the
dependency database and chain the inventory calculations.

Note: We store both consumer and supplier as UUIDs for flexibility.
Consumer UUIDs are resolved to ProcessIds at solve time via dbProcessIdLookup.
Supplier UUIDs are looked up across loaded databases at solve time.
-}
data CrossDBLink = CrossDBLink
    { cdlConsumerActUUID :: !UUID
    -- ^ Consumer activity UUID (in this database)
    , cdlConsumerProdUUID :: !UUID
    -- ^ Consumer product UUID (in this database)
    , cdlConsumerFlowId :: !UUID
    {- ^ Consumer-side flow UUID that this link resolves. For technosphere
    inputs this is the tech-flow UUID; for orphan waste outputs it is the
    waste-flow UUID. Used as the keying discriminator on the API surface so
    a tech "X" link and a waste "X" link on the same activity cannot
    collide. 'UUID.nil' for synthetic substitution links built by
    'mkVirtualLink', which never enter 'dbCrossDBLinks'.
    -}
    , cdlSupplierActUUID :: !UUID
    -- ^ Supplier activity UUID (in another database)
    , cdlSupplierProdUUID :: !UUID
    -- ^ Supplier product UUID (in another database)
    , cdlCoefficient :: !Double
    -- ^ Amount consumed per unit output of consumer
    , cdlExchangeUnit :: !Text
    {- ^ Unit of the coefficient: the consumer's exchange unit, or the target
    unit of the relink-mapping row whose conversion bridged two measures.
    Converted to the supplier's refUnit at matrix-build time.
    -}
    , cdlFlowName :: !Text
    -- ^ Product name (for display/debugging)
    , cdlLocation :: !Text
    -- ^ Supplier location (for display)
    , cdlSourceDatabase :: !Text
    -- ^ Source database name
    , cdlTiedAlternatives :: ![Text]
    {- ^ Other source databases whose best candidate matched the winner's score.
    A non-empty list means this link could equivalently be supplied from
    another database – used to compute the minimal dependency pre-selection.
    -}
    , cdlAnswers :: !(Maybe AnsweredExchange)
    {- ^ The consumer's exchange this link supplies, so the link follows its
    amount when the database is read at other parameter values. Two exchanges
    of one consumer may name the same flow, each with a supplier of its own,
    so the exchange is named by its position. 'Nothing' on a substitution's
    virtual link, which supplies no exchange of the database.
    -}
    }
    deriving (Generic, NFData, Store, Show, Eq, Ord)

{- | The exchange a link supplies: its position among the consumer's exchanges,
and what the link asks of its supplier per unit of that exchange's amount (one,
a unit bridge, a treatment's reference sign).
-}
data AnsweredExchange = AnsweredExchange
    { aePosition :: !Int
    , aeFactor :: !Double
    }
    deriving (Generic, NFData, Store, Show, Eq, Ord)

-- ToJSON/FromJSON for the records above are produced via `deriving via (Stripped X)`
-- attached to each `data` declaration. The two enums TechRole and BioDirection use
-- the default Generic encoding (constructor name as JSON string).
instance ToJSON TechRole
instance FromJSON TechRole

instance ToJSON WasteRole
instance FromJSON WasteRole

instance ToJSON BioDirection
instance FromJSON BioDirection
