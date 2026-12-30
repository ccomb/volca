{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.Author
Description : Turning authored activity descriptions into database rows

Importing a database is tolerant: a supplier link that resolves to nothing is
warned about and dropped ('Database.MatrixBuild.findProducer'), because the
alternative – refusing a 20 000-dataset file over one bad row – helps nobody.
Authoring is the opposite situation. The author is present, the batch is small,
and every defect is fixable on the spot, so this module refuses instead of
repairing: an unresolvable supplier, an impossible unit conversion, a
non-finite amount and an empty name are all 'Left'. Nothing is guessed, and
nothing is silently dropped.

Identity is deterministic. An authored activity is addressed by
@(activityUUID, productUUID)@ like every other process, and both halves are
UUID5-minted from what the author wrote (see 'authoredNamespace'), never from
a counter or a clock. Authoring the same description twice therefore yields
the same key – which is what makes "write this activity again with one number
changed" a replace rather than a silent duplicate. The unit half is minted from
the name of the unit row the product unit resolves to, which the dependencies
of the moment decide, so a process that already has an identity keeps it under
any spelling of its unit ('validateRecorded').

The product UUID keys on name *and* unit. Two activities that both produce
@milk@ in @kg@ share one product flow, exactly as a database with several
producers of the same product does; @milk@ in @kg@ and @milk@ in @l@ are two
flows, because they are. That makes "one flow UUID carrying two different
units" unrepresentable rather than merely unlikely.

Scope: an authored activity makes one product, or several together with what
shares it between them ('AuthoredProducts'). Several products are written as one
whole process, which the rebuild alone divides ("Database.Block"): what is
refused here is what it could not divide.

Editing an imported activity is the other half ('applyExchangeEdits'). A row
that came in from a database file cannot be re-authored: its identity was
minted by whichever parser read it, so re-describing it addresses a different
row. And even if it could be addressed, a description cannot carry back what
it never expressed – synonyms, parameters, pedigree, coproducts. So adjusting an imported inventory names the lines to change and
leaves everything else exactly as it was. Its name, location and description,
and what it states about itself ("Database.ActivityEntry"), can be restated
the same way: an imported row's identity is the one its parser minted, which
none of them enters.
-}
module Database.Author (
    -- * What an author writes
    AuthoredActivity (..),
    AuthoredProducts (..),
    AuthoredProduct (..),
    AuthoredPrice (..),
    SharedProduct (..),
    StatedProduct (..),
    AtLeastTwo (..),
    oneProduct,
    authoredProducts,
    readProducts,
    productsOf,
    statedProducts,
    mapProducts,
    sharedBy,
    AuthoredLine (..),
    AuthoredExchange (..),
    FlowRef (..),
    AuthorContext (..),
    editingContext,

    -- * The flow a line names
    NewFlow (..),
    NamedFlow (..),
    FoundBioFlow (..),
    flowNamed,

    -- * What the database can take
    ResolvedInsert (..),
    validateAuthored,
    validateRecorded,
    WithIdentity (..),
    Minted (..),
    withStatedUnits,
    unitsStated,
    unitsAdded,

    -- * Giving a process other products
    NewProducts (..),
    withProducts,

    -- * Editing an inventory in place
    ExchangeSelector (..),
    ExchangeEdit (..),
    FlowEdit (..),
    AmountFrom (..),
    SpreadEdit (..),
    ActivityText (..),
    EditedActivity (..),
    RestatedLine (..),
    applyExchangeEdits,
    amountsBeforeEach,
    retextsAuthoredIdentity,
    editTarget,
    writtenHere,
    describeSelector,
    nameAdded,
    ChosenLines (..),
    nameChosen,
    isUsableAmount,
    lineSelector,
    treatsWaste,
    inputSelector,
    selectorPredicate,

    -- * Deterministic identity
    authoredNamespace,
    authoredActivityUUID,
    authoredProductUUID,
    authoredBioFlowUUID,
    isAuthoredBioFlow,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, unless, when, (<=<))
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Either (fromLeft, fromRight, lefts, partitionEithers)
import Data.Foldable (toList)
import Data.Indexing (collisions, repeated)
import Data.List (find, nub)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUID5
import qualified Data.Vector as V
import Numeric (showFFloat)

import Database.ActivityEntry (ActivityEntry, absentEntry, applyEntries, applyEntry)
import Database.Block (Row (..), blockProducts, listed, listedWith, mapRow, processName, productKey, productName, productsNamed, resolveRow, rowActivity, rowActivityId, rowProducts, rowsOf, undividable, writtenOf)
import qualified Expr
import Parametric (Before (..), describeParameterRefusal, formulaProblems, parameterProblems, restated, shareFormulas)
import SubstanceRegistry (CASNumber, Cas (..))
import Types (
    Activity (..),
    AllocationProperty (..),
    BioDirection (..),
    BiosphereFlow (..),
    Block (..),
    BlockKey (..),
    Compartment (..),
    Database (..),
    DeclaredShare (..),
    Exchange (..),
    ExchangeFormula (..),
    ExchangeLocation (..),
    ExchangeProperties (..),
    Medium (..),
    NamedSubcompartment,
    Parameter (..),
    ParameterDefinition (..),
    Price (..),
    ProcessId,
    ProcessRef (..),
    ProductShare (..),
    ReferenceSign (..),
    Spread,
    StatedAmount (..),
    SupplierClaim (..),
    TechRole (..),
    TechnosphereFlow (..),
    UUID,
    Uncertainty (..),
    Unit (..),
    UnitDB,
    WasteFlow (..),
    activityReferenceShare,
    blockKeyText,
    blockKeys,
    declaredLocationSource,
    exchangeActivityLinkId,
    exchangeAmount,
    exchangeComment,
    exchangeDeclaredShare,
    exchangeFlowId,
    exchangeFormula,
    exchangeIsInput,
    exchangeIsProductOutput,
    exchangeIsReference,
    exchangeProperties,
    exchangeSpread,
    exchanges,
    findProcessIdByActivityUUID,
    formulaIsNumber,
    getUnitForExchange,
    getUnitNameForExchange,
    isPlaceholderUnit,
    locationCode,
    mediumText,
    noDates,
    noEdition,
    noProperties,
    noQualityRating,
    nonBlankText,
    nonPlainExchanges,
    packExchanges,
    parseProcessRef,
    processRefText,
    propertyName,
    referenceSignOf,
    spreadAround,
    withAmount,
    withFormula,
    withSpread,
 )
import UnitConversion (UnitConfig (ucUnits), UnitReading (..), convertUnit, isKnownUnit, readUnit, unitKey)

-- ---------------------------------------------------------------------------
-- Deterministic identity
-- ---------------------------------------------------------------------------

{- | UUID5 namespace for everything an author creates, alongside the
per-format namespaces each parser owns ('SimaPro.Parser.simaproNamespace',
@ecospold1Namespace@). A separate namespace is what keeps an authored
@wheat, at farm/FR@ from colliding with an imported one of the same name: the
two are different datasets and must stay different rows.
-}
authoredNamespace :: UUID
authoredNamespace = UUID5.generateNamed UUID5.namespaceURL (BS.unpack $ TE.encodeUtf8 "volca:authored")

{- | Fields are joined with NUL before hashing: an author may write any
printable character in a name, so a printable separator would let two
different descriptions mint one key ("wheat @farm" in "FR" versus "wheat"
in "farm@FR").
-}
mintAuthored :: [Text] -> UUID
mintAuthored = UUID5.generateNamed authoredNamespace . BS.unpack . TE.encodeUtf8 . T.intercalate "\0"

-- | Activity half of the process key: what the activity does, and where.
authoredActivityUUID :: Text -> Text -> UUID
authoredActivityUUID name location = mintAuthored ["activity", name, location]

{- | Product half of the process key. Keyed on unit as well as name – see the
module header on why @milk@ in @kg@ and @milk@ in @l@ are two flows.
-}
authoredProductUUID :: Text -> Text -> UUID
authoredProductUUID name unit = mintAuthored ["product", name, unit]

{- | Identity of a biosphere flow an author introduces: name, compartment and
unit, so re-declaring the same flow in a second activity reuses the first one
instead of forking it. An imported flow is identified by what its file says
instead, which for SimaPro is the name and the compartment alone.
-}
authoredBioFlowUUID :: Text -> Compartment -> Text -> UUID
authoredBioFlowUUID name comp unit =
    mintAuthored ["flow", name, mediumText (compartmentName comp), fromMaybe "" (compartmentSub comp), unit]

{- | Whether an author introduced this flow, read off its identifier: it is the
one 'authoredBioFlowUUID' gives what the flow states.
-}
isAuthoredBioFlow :: UnitDB -> BiosphereFlow -> Bool
isAuthoredBioFlow units flow = case (bfCompartment flow, M.lookup (bfUnitId flow) units) of
    (Just comp, Just unit) -> bfId flow == authoredBioFlowUUID (bfName flow) comp (unitName unit)
    _ -> False

-- ---------------------------------------------------------------------------
-- What an author writes
-- ---------------------------------------------------------------------------

{- | The flow a biosphere exchange names: by identifier, or in words.

Words reach the flow the database already declares under that name and
compartment, and introduce one only when nothing answers to them. An author
reading an inventory writes the names it shows, so the alternative would have
them mint a twin of a curated flow, uncharacterized and scoring as zero.

There is deliberately no technosphere counterpart. A technosphere input always
names a *supplier* – a product that something in scope produces – so the flow
is whatever that supplier's process key already says it is. Authoring therefore
never mints a technosphere flow from words: the activity's own product is
minted from the activity, and a supplier living in a dependency has its product
flow copied out of that dependency ('adoptTechFlow'), never invented.
-}
data FlowRef
    = FlowById UUID
    | -- | name, compartment, unit: an existing flow when one carries them, a new one otherwise
      FlowByName Text Compartment Text
    deriving (Eq, Show)

{- | One line of an authored activity's inventory.

@ati*@ / @aw*@ carry a @process_id@ in the same currency the API and the UI
speak (@activityUUID_productUUID@, or a bare activity UUID when the activity
has a single product), never a matrix index – those renumber on every edit.

'AuthoredWasteOutput' is a waste this activity generates and hands to a
treatment process: the provider is the treatment activity, exactly as a
technosphere input's provider is the producer. The two resolve identically;
only the direction differs.
-}
data AuthoredExchange
    = AuthoredTechInput
        { atiProvider :: Text
        , atiAmount :: Double
        , atiUnit :: Maybe Text
        , atiComment :: Maybe Text
        , atiSpread :: Maybe Uncertainty
        -- ^ The distribution of its amount, in the numbers of the amount as stated
        }
    | AuthoredBio
        { abFlow :: FlowRef
        , abDirection :: BioDirection
        , abAmount :: Double
        , abUnit :: Maybe Text
        , abComment :: Maybe Text
        , abSpread :: Maybe Uncertainty
        }
    | AuthoredWasteOutput
        { awProvider :: Text
        , awAmount :: Double
        , awUnit :: Maybe Text
        , awComment :: Maybe Text
        , awSpread :: Maybe Uncertainty
        }
    deriving (Eq, Show)

-- | A complete activity as an author states it: what it is, and what it exchanges.
data AuthoredActivity = AuthoredActivity
    { aaName :: Text
    , aaLocation :: Text
    , aaDescription :: [Text]
    , aaProducts :: AuthoredProducts
    , aaExchanges :: [AuthoredLine]
    , aaEntries :: [ActivityEntry]
    -- ^ What it states about itself, which its inventory does not need.
    }
    deriving (Eq, Show)

-- | At least two of them: what a process has to be shared between.
data AtLeastTwo a = AtLeastTwo !a !a ![a]
    deriving (Eq, Show, Functor, Foldable, Traversable)

-- | A price as an author reads it: per tonne on a product counted in kilograms, or per unit of the product when it says nothing.
data AuthoredPrice = AuthoredPrice
    { aqAmount :: !Double
    , aqCurrency :: !Text
    , aqPer :: !(Maybe Text)
    }
    deriving (Eq, Show)

-- | A product as an author states it, its masses per unit of the product as 'ExchangeProperties' holds them.
data AuthoredProduct = AuthoredProduct
    { apName :: !Text
    , apAmount :: !Double
    , apUnit :: !Text
    , apPrice :: !(Maybe AuthoredPrice)
    , apWetMass :: !(Maybe StatedAmount)
    , apDryMass :: !(Maybe StatedAmount)
    }
    deriving (Eq, Show)

-- | A product, and the part of the whole process it takes, in percent.
data SharedProduct = SharedProduct
    { shProduct :: !AuthoredProduct
    , shPercent :: !Double
    }
    deriving (Eq, Show)

{- | What a process makes: one product, or several with what shares the process
between them. A share exists only where the shares decide.
-}
data AuthoredProducts
    = OneProduct !AuthoredProduct
    | SharedByShares !(AtLeastTwo SharedProduct)
    | SharedByProperty !AllocationProperty !(AtLeastTwo AuthoredProduct)
    deriving (Eq, Show)

-- | A product and the share stated for it, if any, before what the process is shared by says whether a share counts.
data StatedProduct = StatedProduct
    { spProduct :: !AuthoredProduct
    , spShare :: !(Maybe Double)
    }
    deriving (Eq, Show)

-- | One product, its name, amount and unit, with neither price nor mass.
oneProduct :: Text -> Double -> Text -> AuthoredProducts
oneProduct name amount unit =
    OneProduct AuthoredProduct{apName = name, apAmount = amount, apUnit = unit, apPrice = Nothing, apWetMass = Nothing, apDryMass = Nothing}

{- | The products of a process from a list of them, each with the share stated
for it, and what the process is shared by. Whatever would have to be left out or
guessed is refused.
-}
authoredProducts :: Maybe BlockKey -> [StatedProduct] -> Either Text AuthoredProducts
authoredProducts key = first (T.intercalate "; ") . readProducts key

-- | 'authoredProducts', each product that lacks something in its own sentence.
readProducts :: Maybe BlockKey -> [StatedProduct] -> Either [Text] AuthoredProducts
readProducts key stated = case (zip [1 ..] stated, key) of
    ([], _) -> Left ["a process makes at least one product"]
    ([only], Nothing) -> first pure (OneProduct <$> unshared only)
    ([_], Just _) -> Left ["sharedBy is for two products or more"]
    (_ : _ : _, Nothing) -> Left ["say how the process is shared between its products: " <> listedWith "or" (map blockKeyText blockKeys)]
    (a : b : rest, Just ByShares) -> SharedByShares <$> every shared (AtLeastTwo a b rest)
    (a : b : rest, Just (By prop)) -> SharedByProperty prop <$> every unshared (AtLeastTwo a b rest)
  where
    shared :: (Int, StatedProduct) -> Either Text SharedProduct
    shared (n, StatedProduct product' share) = maybe (Left (productCalled n product' <> " has no share")) (Right . SharedProduct product') share

    unshared :: (Int, StatedProduct) -> Either Text AuthoredProduct
    unshared (n, StatedProduct product' share) = maybe (Right product') (const (Left (idleShare n product'))) share

    idleShare :: Int -> AuthoredProduct -> Text
    idleShare n product' = productCalled n product' <> " has a share, which counts only when the process is shared by shares"

    every :: (Traversable t) => (a -> Either Text b) -> t a -> Either [Text] (t b)
    every judge products = first (const (lefts (map judge (toList products)))) (traverse judge products)

-- | A product by its name, or by its place in the list when it has none.
productCalled :: Int -> AuthoredProduct -> Text
productCalled n product'
    | T.null (T.strip (apName product')) = "product " <> T.pack (show n)
    | otherwise = apName product'

productsOf :: AuthoredProducts -> NonEmpty AuthoredProduct
productsOf = fmap spProduct . statedProducts

-- | Every product, in the order stated, with the share typed for it where the shares decide.
statedProducts :: AuthoredProducts -> NonEmpty StatedProduct
statedProducts = \case
    OneProduct only -> StatedProduct only Nothing :| []
    SharedByShares (AtLeastTwo a b rest) -> (\shared -> StatedProduct (shProduct shared) (Just (shPercent shared))) <$> a :| b : rest
    SharedByProperty _ (AtLeastTwo a b rest) -> (`StatedProduct` Nothing) <$> a :| b : rest

mapProducts :: (AuthoredProduct -> AuthoredProduct) -> AuthoredProducts -> AuthoredProducts
mapProducts change = \case
    OneProduct only -> OneProduct (change only)
    SharedByShares products -> SharedByShares ((\shared -> shared{shProduct = change (shProduct shared)}) <$> products)
    SharedByProperty prop products -> SharedByProperty prop (change <$> products)

-- | What a process of several products is shared by, nothing for a process of one.
sharedBy :: AuthoredProducts -> Maybe BlockKey
sharedBy = \case
    OneProduct _ -> Nothing
    SharedByShares _ -> Just ByShares
    SharedByProperty prop _ -> Just (By prop)

-- | A line of a stated activity, with who gave its amount: a created line is an added line.
data AuthoredLine = AuthoredLine
    { alExchange :: AuthoredExchange
    , alFrom :: AmountFrom
    }
    deriving (Eq, Show)

{- | Everything resolution needs to read: the database being edited, the
databases it may draw suppliers from, and the unit table conversions are
judged against.
-}
data AuthorContext = AuthorContext
    { acDb :: Database
    , acDeps :: [Database]
    , acUnitConfig :: UnitConfig
    }

{- | The context an edit of @db@ is judged in, @db@ taking along every unit of
its dependencies it has no row for.

An amount to a supplier in a dependency is stated in that supplier's own unit,
and the exchange names that unit by a row of the edited database. A database
read from SimaPro records each amount in the base unit of its dimension, so it
has no row for a kWh or a t*km, and writing it a link to an EcoSpold 2
supplier sold by the kWh would be refused for want of one. The dependency's
row is adopted instead, as its product flow already is. A unit the edited
database names itself, under any of its spellings, keeps its own row, and of
two dependencies naming one unit the first one's row is adopted, so every
spelling keeps one row.
-}
editingContext :: UnitConfig -> Database -> [Database] -> AuthorContext
editingContext cfg db deps =
    AuthorContext{acDb = db{dbUnits = foldl' adopt (dbUnits db) offered}, acDeps = deps, acUnitConfig = cfg}
  where
    offered :: [Unit]
    offered = [u | dep <- deps, u <- M.elems (dbUnits dep), not (isPlaceholderUnit u)]

    adopt :: UnitDB -> Unit -> UnitDB
    adopt units u
        | any (`M.member` unitIndex cfg units) (spellings u) = units
        | otherwise = M.insert (unitId u) u units

    spellings :: Unit -> [Text]
    spellings u = [unitKey cfg key | key <- [unitSymbol u, unitName u], not (T.null (T.strip key))]

{- | An authored activity that the database can accept, with the vocabulary it
brings along. The caller inserts the flows and the activity together –
'Database.Edit.insertActivities' does – so the activity never lands referring
to a flow nothing declares.
-}
data ResolvedInsert = ResolvedInsert
    { riRow :: Row
    , riNewTechFlows :: [TechnosphereFlow]
    , riNewWasteFlows :: [WasteFlow]
    , riNewBioFlows :: [BiosphereFlow]
    }

-- ---------------------------------------------------------------------------
-- Validation
-- ---------------------------------------------------------------------------

{- | Resolve a batch of authored activities, or report everything wrong with it.

Errors accumulate across the whole batch and across every exchange of every
activity: an author fixing a ten-line inventory sees ten complaints once, not
one complaint ten times. Each message names the activity it belongs to.

Warnings ('snd' of the success case) never block. One is a biosphere flow new
to the database: a misspelt name makes one too, so it is said, and a flow nobody
listed is a fair thing to write, so it is not refused. The others are a price of
0 and shares that do not quite add up, taken as typed.

Whether the key may already exist is not decided here: this function does not
know if the caller means to insert or to replace.
'Database.Edit.insertActivities' and 'Database.Edit.replaceActivities' own
that check, each in the direction it means. What *is* checked here is that the
batch does not mint one key twice, since no intent makes that coherent.
-}
validateAuthored :: AuthorContext -> [AuthoredActivity] -> Either [Text] ([ResolvedInsert], [Text])
validateAuthored given = fmap (first (map miInsert)) . validateRecorded given . map (`WithIdentity` Nothing)

-- | An authored activity, and the identity it already has, if any.
data WithIdentity = WithIdentity
    { wiActivity :: AuthoredActivity
    , wiIdentity :: Maybe (NonEmpty ProcessRef)
    -- ^ The one a journal recorded for each product when it wrote the activity, or the process a replace addresses.
    }

-- | A validated activity: the identity of each of its products, in the order stated, and what the database takes.
data Minted = Minted
    { miProducts :: NonEmpty ProcessRef
    , miInsert :: ResolvedInsert
    }

{- | 'validateAuthored' for activities that may already have an identity: the
one a journal recorded when it wrote them, or the process a replace addresses.

An identity is minted from the name of the unit row the product unit resolves
to, and which row answers depends on the dependencies of the moment: a product
written in @t@ when no row said @t@ got a row of its own, and once a dependency
bringing a @tonne@ row is added, that row answers instead. The recorded
identity is kept whenever a spelling of the same unit mints it, so the process
keeps its identity, and a replay still stops on an identity no spelling mints,
which only a change in minting itself produces.
-}
validateRecorded :: AuthorContext -> [WithIdentity] -> Either [Text] ([Minted], [Text])
validateRecorded given activities =
    case partitionEithers (map (validateOne ctx) activities) of
        ([], oks) -> case writtenTwice (map fst oks) of
            [] -> Right (map fst oks, concatMap snd oks)
            twice -> Left twice
        (errs, _) -> Left (concat errs)
  where
    ctx :: AuthorContext
    ctx = withStatedUnits (concatMap (unitsStated . wiActivity) activities) given

    writtenTwice :: [Minted] -> [Text]
    writtenTwice minted =
        map duplicateMessage (repeated (mapMaybe (soleProduct . riRow . miInsert) minted))
            <> [ processName (rowActivity row) <> " is in this batch more than once, and makes several products: write it once, with all of them"
               | (_, rows) <- collisions [(prActivity (NE.head (miProducts m)), riRow (miInsert m)) | m <- minted]
               , Just row <- [find (isNothing . soleProduct) rows]
               ]

    soleProduct :: Row -> Maybe ProcessRef
    soleProduct = \case
        ProcessRow ref _ -> Just ref
        WholeRow _ _ -> Nothing

    duplicateMessage :: ProcessRef -> Text
    duplicateMessage key =
        "Two processes in this batch mint the same identity ("
            <> processRefText key
            <> "): same name, location, product and unit."

-- | A product whose unit is a row of the database, and the identity it has there.
data Produced = Produced
    { pdStated :: AuthoredProduct
    , pdShare :: Maybe Double
    , pdRef :: ProcessRef
    , pdUnit :: UUID
    , pdUnitName :: Text
    }

validateOne :: AuthorContext -> WithIdentity -> Either [Text] (Minted, [Text])
validateOne ctx (WithIdentity a recorded) =
    case (processChecks, sharing, partitionEithers (map (resolveExchange . alExchange) (aaExchanges a)), traverse priced stated) of
        ([], Right notes, ([], resolved), Just made) ->
            Right
                ( Minted
                    { miProducts = pdRef <$> made
                    , miInsert =
                        ResolvedInsert
                            { riRow = rowOf made (map reExchange resolved)
                            , riNewTechFlows =
                                filter (\flow -> M.notMember (tfId flow) (dbTechFlows (acDb ctx))) (map productFlow (toList made))
                                    <> mapMaybe (adoptedProduct . reAdoption) resolved
                            , riNewWasteFlows = mapMaybe (adoptedWaste . reAdoption) resolved
                            , riNewBioFlows = mapMaybe (adoptedBio . reAdoption) resolved
                            }
                    }
                , map here (notes <> concatMap reWarnings resolved)
                )
        (errs, shared, (exchangeErrs, _), _) -> Left (map here (errs <> fromLeft [] shared <> concat exchangeErrs))
  where
    here :: Text -> Text
    here msg = aaName a <> " {" <> aaLocation a <> "}: " <> msg

    cfg :: UnitConfig
    cfg = acUnitConfig ctx

    stated :: NonEmpty StatedProduct
    stated = statedProducts (aaProducts a)

    produced :: StatedProduct -> Maybe Produced
    produced (StatedProduct p share) = do
        (unit, label) <- lookupUnit ctx (apUnit p)
        pure Produced{pdStated = p, pdShare = share, pdRef = identityOf ctx a recorded p label, pdUnit = unit, pdUnitName = label}

    priced :: StatedProduct -> Maybe Produced
    priced one = either (const Nothing) (\perUnit -> produced one{spProduct = perUnit}) (pricedPerUnit cfg (spProduct one))

    own :: [Produced]
    own = catMaybes (toList (produced <$> stated))

    rowOf :: NonEmpty Produced -> [Exchange] -> Row
    rowOf made@(p :| _) inventory = case sharedBy (aaProducts a) of
        Nothing -> ProcessRow (pdRef p) whole
        Just key -> WholeRow (prActivity (pdRef p)) Block{blWhole = whole, blKey = key}
      where
        whole :: Activity
        whole = buildActivity a (pdUnitName p) (productRows made <> inventory)

    processChecks :: [Text]
    processChecks =
        ["the activity name is empty" | T.null (T.strip (aaName a))]
            <> concat (zipWith productChecks [1 ..] (toList (productsOf (aaProducts a))))
            <> [ "two products are named " <> apName p <> " (" <> apUnit p <> ")"
               | (_, Produced{pdStated = p} :| _) <- collisions [(prProduct (pdRef made), made) | made <- own]
               , not (T.null (T.strip (apName p)))
               ]

    productChecks :: Int -> AuthoredProduct -> [Text]
    productChecks n p =
        case sharedBy (aaProducts a) of
            Nothing ->
                ["the product name is empty" | unnamed]
                    <> ["the product amount is " <> T.pack (show (apAmount p)) <> "; it must be a finite non-zero number" | not (isUsableAmount (apAmount p))]
                    <> [unitRefusal ctx (apUnit p) <> " for the product" | unknownUnit]
                    <> unpriced
                    <> propertyChecks
            Just _ ->
                ["the name of " <> called <> " is empty" | unnamed]
                    <> ["the amount of " <> called <> " is " <> T.pack (show (apAmount p)) <> "; it must be above 0" | not (isUsableAmount (apAmount p) && apAmount p > 0)]
                    <> [unitRefusal ctx (apUnit p) <> " for " <> called | unknownUnit]
                    <> unpriced
                    <> map ((called <> ": ") <>) propertyChecks
      where
        unnamed :: Bool
        unnamed = T.null (T.strip (apName p))

        called :: Text
        called = productCalled n p

        unknownUnit :: Bool
        unknownUnit = isNothing (lookupUnit ctx (apUnit p))

        unpriced :: [Text]
        unpriced = if unknownUnit then [] else fromLeft [] (first pure (pricedPerUnit cfg p))

        -- What the process is shared by is judged with every product at once, unless nothing can be read of it.
        propertyChecks :: [Text]
        propertyChecks =
            concat
                [ propertyCheck cfg prop value
                | (prop, value) <- propertiesStated p
                , sharedBy (aaProducts a) /= Just (By prop) || not (readableProperty prop value)
                ]

    sharing :: Either [Text] [Text]
    sharing = case aaProducts a of
        OneProduct _ -> Right []
        SharedByShares shared -> judgeShares shared
        SharedByProperty prop products -> case lackingFor prop products of
            [] -> Right [apName p <> " has a price of 0: it carries nothing of the process" | prop == Price, p <- toList products, Just price <- [apPrice p], aqAmount price == 0]
            reasons@(_ : _) -> Left reasons

    lackingFor :: AllocationProperty -> AtLeastTwo AuthoredProduct -> [Text]
    lackingFor prop products = fromMaybe [] $ do
        guard (and [readableProperty prop value | p <- toList products, (key, value) <- propertiesStated p, key == prop])
        made <- traverse (\one -> produced one{spProduct = refusedAside (spProduct one)}) stated
        let flows = M.fromList [(prProduct (pdRef p), productFlow p) | p <- toList made]
        pure (undividable cfg (dbUnits (acDb ctx)) flows Block{blWhole = buildActivity a "" (productRows made), blKey = By prop})

    -- An amount or a price per unit already refused stands for one that reads, so nothing is said twice.
    refusedAside :: AuthoredProduct -> AuthoredProduct
    refusedAside p = (fromRight p (pricedPerUnit cfg p)){apAmount = if isUsableAmount (apAmount p) && apAmount p > 0 then apAmount p else 1}

    resolveExchange :: AuthoredExchange -> Either [Text] ResolvedExchange
    resolveExchange ex = case misnamedSupplier =<< providerOf ex of
        Just why -> Left [why]
        Nothing -> mapLeft (map ((describeExchange ex <> ": ") <>)) (resolveOne ctx ex)

    misnamedSupplier :: Text -> Maybe Text
    misnamedSupplier provider = ownProduct provider <|> wholeSupplier ctx provider

    -- The process is not in the database yet, so its own products would only be unknown suppliers.
    ownProduct :: Text -> Maybe Text
    ownProduct provider = do
        _ <- sharedBy (aaProducts a)
        ref <- parseProcessRef provider
        p <- find ((== ref) . pdRef) own
        pure (consumesOwn (apName (pdStated p)))

-- | Why a line cannot take this product of the process it belongs to.
consumesOwn :: Text -> Text
consumesOwn product' = "a line consumes " <> product' <> ", which this process makes"

providerOf :: AuthoredExchange -> Maybe Text
providerOf = \case
    AuthoredTechInput{atiProvider = provider} -> Just provider
    AuthoredWasteOutput{awProvider = provider} -> Just provider
    AuthoredBio{} -> Nothing

{- | The lines of what a process makes: the first product is its reference, and
the price of each is per unit of the product already.
-}
productRows :: NonEmpty Produced -> [Exchange]
productRows (p :| others) = productRow ReferenceProduct p : map (productRow Coproduct) others

productRow :: TechRole -> Produced -> Exchange
productRow role made =
    TechnosphereExchange
        { techFlowId = prProduct (pdRef made)
        , techAmount = apAmount p
        , techUnitId = pdUnit made
        , techRole = role
        , -- Self-link, as every loaded database records its
          -- reference products.
          techActivityLinkId = Just (prActivity (pdRef made))
        , techSupplierClaim = ClaimByProduct
        , techLocation = ""
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = (\percent -> ShareDeclared DeclaredShare{dsPercent = percent, dsFormula = Nothing, dsBy = Nothing}) <$> pdShare made
        , techClassification = M.empty
        , techProperties =
            ExchangeProperties
                { epDryMass = apDryMass p
                , epWetMass = apWetMass p
                , epPrice = (\price -> StatedPrice (StatedAmount (aqCurrency price) (aqAmount price))) <$> apPrice p
                }
        , techSpread = Nothing
        }
  where
    p :: AuthoredProduct
    p = pdStated made

productFlow :: Produced -> TechnosphereFlow
productFlow made =
    TechnosphereFlow
        { tfId = prProduct (pdRef made)
        , tfName = apName (pdStated made)
        , tfUnitId = pdUnit made
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

-- | The product with its price per unit of the product: 595 EUR per tonne is 0.595 EUR on a product in kilograms.
pricedPerUnit :: UnitConfig -> AuthoredProduct -> Either Text AuthoredProduct
pricedPerUnit cfg p = case apPrice p of
    Nothing -> Right p
    Just price -> case aqPer price of
        Nothing -> Right p
        Just per
            | sameUnit cfg per (apUnit p) -> Right p{apPrice = Just price{aqPer = Nothing}}
            | otherwise -> case convertUnit cfg per (apUnit p) 1 of
                Just units -> Right p{apPrice = Just price{aqAmount = aqAmount price / units, aqPer = Nothing}}
                Nothing -> Left ("the price of " <> apName p <> " is per " <> per <> ", which does not convert to " <> apUnit p)

propertiesStated :: AuthoredProduct -> [(AllocationProperty, StatedAmount)]
propertiesStated p =
    [(Price, StatedAmount (aqCurrency price) (aqAmount price)) | Just price <- [apPrice p]]
        <> [(WetMass, mass) | Just mass <- [apWetMass p]]
        <> [(DryMass, mass) | Just mass <- [apDryMass p]]

-- | Whether a stated property can be compared with another at all: a number, and for a price a currency.
readableProperty :: AllocationProperty -> StatedAmount -> Bool
readableProperty prop (StatedAmount unit amount) = not (isNaN amount || isInfinite amount) && (prop /= Price || not (T.null (T.strip unit)))

-- | The shares typed for the products: why they cannot be taken, or else what to know of them as typed.
judgeShares :: AtLeastTwo SharedProduct -> Either [Text] [Text]
judgeShares shared = case outside of
    _ : _ -> Left outside
    []
        | abs gap > 0.5 + 1e-9 -> Left [total <> "; they must add up to 100 %"]
        | oneDecimal (abs gap) == "0.0" -> Right []
        | gap > 0 -> Right [total <> ": " <> oneDecimal gap <> " % of the process goes to no product"]
        | otherwise -> Right [total <> ": " <> oneDecimal (abs gap) <> " % of the process is counted twice"]
  where
    outside :: [Text]
    outside =
        [ "the share of " <> apName (shProduct s) <> " is " <> T.pack (show (shPercent s)) <> " %; it must be between 0 and 100"
        | s <- toList shared
        , not (shPercent s >= 0 && shPercent s <= 100)
        ]

    gap :: Double
    gap = 100 - sum (fmap shPercent shared)

    total :: Text
    total = "the shares add up to " <> oneDecimal (sum (fmap shPercent shared)) <> " %"

oneDecimal :: Double -> Text
oneDecimal x = T.pack (showFFloat (Just 1) x "")

buildActivity :: AuthoredActivity -> Text -> [Exchange] -> Activity
buildActivity a unitLabel exchangeList =
    applyEntries (aaEntries a) $
        Activity
            { activityName = aaName a
            , activityDescription = aaDescription a
            , activityDocumentation = []
            , activitySynonyms = M.empty
            , activityClassification = M.empty
            , activityLocation = aaLocation a
            , activityLocationSource = declaredLocationSource (aaLocation a)
            , activityUnit = unitLabel
            , activityLines = packExchanges exchangeList
            , activityParameters = M.empty
            , activityNativeType = Nothing
            , activityNativeId = Nothing
            , activityFormulaCheck = Nothing
            , activityDates = noDates
            , activityEdition = noEdition
            , activityQuality = noQualityRating
            }

-- ---------------------------------------------------------------------------
-- Giving a process other products
-- ---------------------------------------------------------------------------

-- | A process given other products, and what it made before.
data NewProducts = NewProducts
    { npInsert :: !ResolvedInsert
    , npWritten :: !(NonEmpty ProcessRef)
    -- ^ The identity of each product, in the order stated.
    , npStated :: !AuthoredProducts
    -- ^ What it makes now, with the prices and the masses it held where none was stated: a replay needs no other.
    , npBefore :: !AuthoredProducts
    , npWarnings :: ![Text]
    }

{- | Give a process written here other products, or another way to share it: its
lines and its texts stay. A price or a mass left out stays as the process holds
it, a share left out is refused. The identities are the ones a journal recorded
for these products, if any. Prices come out per unit of the product.
-}
withProducts :: AuthorContext -> Maybe (NonEmpty ProcessRef) -> Row -> AuthoredProducts -> Either [Text] NewProducts
withProducts given recorded named stated = do
    row <- first pure (editTarget (acDb given) named [])
    first pure (takesProducts (acDb given) row stated)
    before <- first pure (productsMade (acDb given) row)
    let act = rowActivity row
        authored =
            AuthoredActivity
                { aaName = activityName act
                , aaLocation = activityLocation act
                , aaDescription = []
                , aaProducts = stated
                , aaExchanges = []
                , aaEntries = []
                }
        ctx = withStatedUnits (unitsStated authored) given
        completed = authored{aaProducts = mapProducts (heldBy ctx authored act) stated}
    (minted, warnings) <- validateOne ctx (WithIdentity completed recorded)
    let insert = miInsert minted
        made = mapRow (\new -> act{activityUnit = activityUnit new, activityLines = packExchanges (productLines new <> filter (not . exchangeIsProductOutput) (exchanges act))}) (riRow insert)
        flows = M.fromList [(tfId flow, flow) | flow <- riNewTechFlows insert]
    case stillConsumed (acDb given) row made of
        [] -> pure ()
        reasons@(_ : _) -> Left reasons
    now <- first pure (productsMade (acDb ctx){dbTechFlows = M.union flows (dbTechFlows (acDb ctx))} made)
    pure NewProducts{npInsert = insert{riRow = made}, npWritten = miProducts minted, npStated = now, npBefore = before, npWarnings = warnings}
  where
    -- A product is the one the process makes when it is the same flow, whatever spelling of its unit is stated.
    heldBy :: AuthorContext -> AuthoredActivity -> Activity -> AuthoredProduct -> AuthoredProduct
    heldBy ctx authored act p = fromMaybe p $ do
        (_, label) <- lookupUnit ctx (apUnit p)
        line <- find ((== prProduct (identityOf ctx authored recorded p label)) . exchangeFlowId) (productLines act)
        let held = productOnLine (acDb ctx) line
        pure p{apPrice = apPrice p <|> apPrice held, apWetMass = apWetMass p <|> apWetMass held, apDryMass = apDryMass p <|> apDryMass held}

-- | Whether a process can be given these products at all, whatever they are.
takesProducts :: Database -> Row -> AuthoredProducts -> Either Text ()
takesProducts db row stated = do
    unless (any (`writtenHere` act) (rowProducts row)) $
        Left (activityName act <> " comes from a file: only a process written here can be given other products.")
    case (row, sharedBy stated) of
        (ProcessRow _ _, Nothing) -> Left (activityName act <> " makes one product, whose name, amount and unit are final.")
        (ProcessRow _ _, Just _) -> pure ()
        (WholeRow _ _, _) -> pure ()
    when (alike > 1) $
        Left (processName act <> " is written as " <> T.pack (show alike) <> " processes, each with its own lines: " <> leavingOne)
    when (not (M.null (activityParameters act)) || any (isJust . exchangeFormula) (nonPlainExchanges act)) $
        Left (activityName act <> " has formulas or parameters, which a process of several products does not take: remove them first.")
    case [exchangeFlowId ex | ex <- nonPlainExchanges act, consumes (rowActivityId row) ex] of
        [] -> pure ()
        own : _ -> Left (consumesOwn (productName (dbTechFlows db) own))
  where
    act :: Activity
    act = rowActivity row

    alike :: Int
    alike = length (filter ((== rowActivityId row) . rowActivityId) (rowsOf (writtenOf db)))

    leavingOne :: Text
    leavingOne
        | alike == 2 = "delete one before giving the other several products."
        | otherwise = "delete all but one before giving it several products."

{- | Why the products a process no longer makes cannot go: something consumes
them. One whose amount changes sign goes too, since what a treatment took would
become what a process supplies.
-}
stillConsumed :: Database -> Row -> Row -> [Text]
stillConsumed db before after =
    [ told consumers (productName (dbTechFlows db) gone)
    | gone <- map exchangeFlowId (filter (not . stays) (productLines (rowActivity before)))
    , consumers@(_ : _) <- [nub (map (processName . rowActivity) (filter (any (takes gone) . nonPlainExchanges . rowActivity) others))]
    ]
  where
    stays :: Exchange -> Bool
    stays line = or [exchangeFlowId new == exchangeFlowId line && signum (exchangeAmount new) == signum (exchangeAmount line) | new <- productLines (rowActivity after)]

    others :: [Row]
    others = filter ((/= rowActivityId before) . rowActivityId) (rowsOf (writtenOf db))

    takes :: UUID -> Exchange -> Bool
    takes product' ex = exchangeFlowId ex == product' && consumes (rowActivityId before) ex

    told :: [Text] -> Text -> Text
    told consumers product' =
        listed consumers <> case consumers of
            [_] -> " still consumes " <> product' <> ": give it another supplier first."
            _ -> " still consume " <> product' <> ": give them another supplier first."

-- | Whether a line names this process as what supplies it, or treats it.
consumes :: UUID -> Exchange -> Bool
consumes activity ex = not (exchangeIsProductOutput ex) && exchangeActivityLinkId ex == Just activity

-- | What a process makes and what shares it, as its author would state it, prices per unit of the product.
productsMade :: Database -> Row -> Either Text AuthoredProducts
productsMade db row = case row of
    ProcessRow _ act -> authoredProducts Nothing (map unshared (productLines act))
    WholeRow _ Block{blWhole = act, blKey = key} -> authoredProducts (Just key) $ case key of
        ByShares -> [StatedProduct (productOnLine db line) (dsPercent <$> exchangeDeclaredShare line) | line <- productLines act]
        By _ -> map unshared (productLines act)
  where
    unshared :: Exchange -> StatedProduct
    unshared line = StatedProduct (productOnLine db line) Nothing

productOnLine :: Database -> Exchange -> AuthoredProduct
productOnLine db line =
    AuthoredProduct
        { apName = productName (dbTechFlows db) (exchangeFlowId line)
        , apAmount = exchangeAmount line
        , apUnit = getUnitNameForExchange (dbUnits db) line
        , apPrice = case epPrice properties of
            Just (StatedPrice (StatedAmount currency amount)) -> Just (AuthoredPrice amount currency Nothing)
            Just (DeducedFromShare _) -> Nothing
            Nothing -> Nothing
        , apWetMass = epWetMass properties
        , apDryMass = epDryMass properties
        }
  where
    properties :: ExchangeProperties
    properties = exchangeProperties line

productLines :: Activity -> [Exchange]
productLines = filter exchangeIsProductOutput . nonPlainExchanges

{- | How a complaint names the line it is about. What an author can act on is
which supplier or which flow, not a position in a list – an API caller may not
even have sent the exchanges as one list.
-}
describeExchange :: AuthoredExchange -> Text
describeExchange ex = case ex of
    AuthoredTechInput{atiProvider = provider} -> "input from \"" <> provider <> "\""
    AuthoredWasteOutput{awProvider = provider} -> "waste output to \"" <> provider <> "\""
    AuthoredBio{abFlow = FlowById flowId} -> "emission or resource flow " <> UUID.toText flowId
    AuthoredBio{abFlow = FlowByName name _ _} -> "emission or resource flow \"" <> name <> "\""

{- | An added line as a person reads it, for a form with no assistant beside
it: the supplier's process or the flow, then the unit its amount is stated in.
What cannot be found keeps the words of the request, since judging the edit
is what refuses it.
-}
nameAdded :: AuthorContext -> AuthoredExchange -> Text
nameAdded ctx = \case
    AuthoredTechInput{atiProvider = provider, atiUnit = unit} -> supplied provider unit
    AuthoredWasteOutput{awProvider = provider, awUnit = unit} -> supplied provider unit
    AuthoredBio{abFlow = FlowById flowId, abUnit = unit} -> case findBioFlow ctx flowId of
        Just found -> labelled (bioFlowName (fbFlow found)) (fromMaybe (fbUnit found) unit)
        Nothing -> UUID.toText flowId
    AuthoredBio{abFlow = FlowByName name compartment unit} -> labelled (name <> " (" <> renderCompartment compartment <> ")") unit
  where
    supplied :: Text -> Maybe Text -> Text
    supplied provider unit = case supplierNamed ctx provider of
        Just named -> labelled named (fromMaybe (either (const "") defaultUnit (resolveSupplier ctx provider)) unit)
        Nothing -> provider

-- | The lines a selector chooses in a process, as a person reads them before typing their new amount.
data ChosenLines = ChosenLines
    { clLabel :: Text
    -- ^ the supplier's process or the flow, then the unit or units the lines are stated in
    , clAmounts :: [Double]
    -- ^ what each line holds now
    , clFromFormula :: Bool
    -- ^ a formula computes one of them, and a typed amount replaces it
    }
    deriving (Eq, Show)

{- | The lines of a process a selector chooses, named from the lines
themselves, or nothing when it chooses none, which judging the edit refuses.
One amount set restates every line chosen, so the label lists each unit.
-}
nameChosen :: AuthorContext -> Activity -> ExchangeSelector -> Maybe ChosenLines
nameChosen ctx act sel = do
    isSelected <- either (const Nothing) Just (selectorPredicate sel)
    case filter isSelected (exchanges act) of
        [] -> Nothing
        chosen ->
            Just
                ChosenLines
                    { clLabel = labelled what (T.intercalate ", " (nub (map unitOf chosen)))
                    , clAmounts = map exchangeAmount chosen
                    , clFromFormula = any (\ex -> isJust (exchangeFormula ex) && not (formulaIsNumber ex)) chosen
                    }
  where
    what :: Text
    what = case sel of
        SelectInput provider -> fromMaybe provider (supplierNamed ctx provider)
        SelectWaste provider -> fromMaybe provider (supplierNamed ctx provider)
        SelectBiosphere flowId -> nameOfFlow flowId
        SelectUnlinkedInput flowId location -> nameOfFlow flowId <> maybe "" locatedAt location
        SelectUnlinkedWaste flowId location -> nameOfFlow flowId <> maybe "" locatedAt location
    nameOfFlow :: UUID -> Text
    nameOfFlow flowId =
        fromMaybe (UUID.toText flowId) $
            listToMaybe $
                concat
                    [ maybeToList (bioFlowName <$> M.lookup flowId (dbBioFlows db))
                        <> maybeToList (tfName <$> M.lookup flowId (dbTechFlows db))
                        <> maybeToList (wfName <$> M.lookup flowId (dbWasteFlows db))
                    | db <- contextDbs ctx
                    ]
    -- Two lines of one flow differ only by where they are bought or sent.
    locatedAt :: ExchangeLocation -> Text
    locatedAt = \case
        LocationNone -> " (no location)"
        stated -> " (" <> locationCode stated <> ")"
    unitOf :: Exchange -> Text
    unitOf ex = fromMaybe "" (listToMaybe [unitName u | db <- contextDbs ctx, Just u <- [getUnitForExchange (dbUnits db) ex]])

-- | The edited database first, then its dependencies: where a name or a unit is looked for.
contextDbs :: AuthorContext -> [Database]
contextDbs ctx = acDb ctx : acDeps ctx

-- | A supplier's process as a person reads it, its name and its location, if any database of the context holds it.
supplierNamed :: AuthorContext -> Text -> Maybe Text
supplierNamed ctx provider =
    listToMaybe
        [ activityName act <> " (" <> activityLocation act <> ")"
        | db <- contextDbs ctx
        , Just pid <- [resolveProcess db provider]
        , Just act <- [dbActivities db V.!? fromIntegral pid]
        ]

bioFlowName :: BiosphereFlow -> Text
bioFlowName flow = bfName flow <> maybe "" (\c -> " (" <> renderCompartment c <> ")") (bfCompartment flow)

-- | What a line is, then the unit its amount is stated in, when there is one.
labelled :: Text -> Text -> Text
labelled what unit
    | T.null unit = what
    | otherwise = what <> ", " <> unit

{- | An amount that can carry information: finite, and not zero. A zero
exchange is not a measurement of nothing, it is a line that should not have
been written – and it would divide into a zero normalization factor.
-}
isUsableAmount :: Double -> Bool
isUsableAmount x = not (isNaN x) && not (isInfinite x) && x /= 0

-- | The complaint an unusable amount earns, in the one wording every surface shows.
amountCheck :: Double -> [Text]
amountCheck amount =
    [ "the amount is " <> T.pack (show amount) <> "; it must be a finite non-zero number"
    | not (isUsableAmount amount)
    ]

-- ---------------------------------------------------------------------------
-- Editing an inventory in place
-- ---------------------------------------------------------------------------

{- | Which line of an inventory an edit is about.

A technosphere input names its provider, a waste output names the treatment it
hands the waste to, a biosphere exchange names its flow – the same currency an
author writes in ('AuthoredExchange'). A line that names no provider is named
by its flow and its location instead, which is what the loader finds its
supplier by: the supplier found depends on the databases loaded, the line does
not, so an edit replays whatever is loaded. What is missing is missing on purpose:
the reference product and any coproduct carry the activity's identity and its
allocation, and a reference input belongs to the treatment that consumes it.
Those lines match no selector, so an edit cannot reach them by accident.
-}
data ExchangeSelector
    = -- | Technosphere input, by its provider's process id.
      SelectInput Text
    | -- | Biosphere exchange, by flow identity.
      SelectBiosphere UUID
    | -- | Waste output, by its treatment provider's process id.
      SelectWaste Text
    | -- | Technosphere input naming no provider, by its flow, and its location unless any will do.
      SelectUnlinkedInput UUID (Maybe ExchangeLocation)
    | -- | Waste output naming no treatment, by its flow, and its location unless any will do.
      SelectUnlinkedWaste UUID (Maybe ExchangeLocation)
    deriving (Eq, Show)

{- | Who gave the amount of an added line, or the new amount of a line that
exists: the call that made the change, or the person, typed in a form their
client showed. The engine marks the second
itself, from the client's answer to its form: no field of a request carries it.
Like the acceptance of terms, it trusts the client to answer only what the
person typed.
-}
data AmountFrom = FromCall | TypedByPerson
    deriving (Eq, Show)

{- | What an amount set does to the distribution of the lines it sets. Kept, a
distribution spreads the new amount by the factors it spread the old one; a
replacing one is stated in the numbers of the new amount.
-}
data SpreadEdit = KeepSpread | ReplaceSpread Uncertainty | RemoveSpread
    deriving (Eq, Show)

-- | One correction of a flow, as the domain takes it.
data FlowEdit
    = -- | Give the flow this CAS number.
      SetCas UUID.UUID CASNumber
    | {- | File the flow's exchanges at this subcompartment: hand them to the flow the
      database files there under the same name, medium and unit.
      -}
      SetSubcompartment UUID.UUID NamedSubcompartment

{- | One change to an activity: a line of its inventory, one of its texts, or
one of its parameters. Edits apply in the order given, so removing a line and
then setting its amount is refused – by then it matches nothing – rather than
quietly reordered into something that works.
-}
data ExchangeEdit
    = RemoveExchange ExchangeSelector
    | SetAmount ExchangeSelector Double AmountFrom SpreadEdit
    | AddExchange AuthoredExchange AmountFrom
    | SetText ActivityText
    | -- | A line's formula in Volca's language, or none; a named line keeps its name either way.
      SetFormula ExchangeSelector (Maybe Text)
    | {- | A property of one unit of a product output, named by its flow, or
      none: its price, its dry mass or its wet mass. It is the one edit that
      reaches the product side: a property weighs a product against the others
      of its block under that key, and leaves what the activity is untouched.
      A source that keeps a dry matter or a density in a parameter rather than
      in a property table has it copied here; the wet mass of one litre is the
      product's density.
      -}
      SetProperty AllocationProperty UUID (Maybe StatedAmount)
    | -- | A parameter of the activity, added, or replaced under the same spelling.
      SetParameter Text Parameter
    | RemoveParameter Text
    | {- | The supplier of an input, linked or not, given by process id as an
      added input names it. The line keeps everything else it carries: its
      amount and unit, its formula and name, its comment, its pedigree and its
      place in the inventory.
      -}
      SetSupplier ExchangeSelector Text
    | {- | The comment of a line, or none; a blank text is none. Refused when
      the lines selected have different comments: one text for all of them would
      erase what the others say.
      -}
      SetComment ExchangeSelector (Maybe Text)
    deriving (Eq, Show)

-- | A text of an activity, as an edit restates it.
data ActivityText
    = ActivityName Text
    | ActivityLocation Text
    | -- | By paragraphs; none at all clears it.
      ActivityDescription [Text]
    | -- | A documentation section, a classification, a date or a year.
      ActivityStates ActivityEntry
    deriving (Eq, Show)

{- | Whether a process was written by an author here rather than read from a
file or divided from a parent: its activity half is the one its name and
location mint ('authoredActivityUUID'). An authored activity cannot be renamed
in place ('retextsAuthoredIdentity'), so the two never drift apart.

Two processes pass for written here without being so, since both keep an
identifier minted here: one written in a parent, which its child inherits, and
one read back from a file that kept its identifiers. Changing either leaves the
parent or the file as it is.
-}
writtenHere :: ProcessRef -> Activity -> Bool
writtenHere key act = prActivity key == authoredActivityUUID (activityName act) (activityLocation act)

{- | Why an edit cannot restate this activity's texts, when it cannot. An
authored activity's identity is minted from its name and location
('authoredActivityUUID'), so restating either would leave it under a key its
own description no longer mints, and the next rewrite of it would be refused
as addressing another activity. Such an activity is rewritten instead, which
moves it to the identity its new name mints.
-}
retextsAuthoredIdentity :: ProcessRef -> Activity -> [ExchangeEdit] -> Maybe Text
retextsAuthoredIdentity key act edits
    | writtenHere key act
    , any entersIdentity edits =
        Just "This process was written here and its name and location make its identity: rewrite it to rename or relocate it."
    | otherwise = Nothing
  where
    entersIdentity :: ExchangeEdit -> Bool
    entersIdentity = \case
        SetText (ActivityName _) -> True
        SetText (ActivityLocation _) -> True
        _ -> False

-- | What of a process an edit corrects, as a process of several products tells them apart.
data Corrects
    = -- | A line or a product, with the supplier the edit names.
      ItsLines (Maybe Text)
    | ItsFormulas
    | ItsIdentity
    | ItsTexts

corrects :: ExchangeEdit -> Corrects
corrects = \case
    RemoveExchange _ -> ItsLines Nothing
    SetAmount{} -> ItsLines Nothing
    AddExchange line _ -> ItsLines (providerOf line)
    SetProperty{} -> ItsLines Nothing
    SetSupplier _ provider -> ItsLines (Just provider)
    SetComment _ _ -> ItsLines Nothing
    SetFormula _ _ -> ItsFormulas
    SetParameter _ _ -> ItsFormulas
    RemoveParameter _ -> ItsFormulas
    SetText (ActivityName _) -> ItsIdentity
    SetText (ActivityLocation _) -> ItsIdentity
    SetText (ActivityDescription _) -> ItsTexts
    SetText (ActivityStates _) -> ItsTexts

{- | The process these edits act on, or why they cannot be made. The processes
of the products are divided from the whole process, so only the whole is
corrected: a text sent to one product is a text of the whole, an amount sent to
one is refused. The live edit and its replay both ask this, so they cannot
disagree.
-}
editTarget :: Database -> Row -> [ExchangeEdit] -> Either Text Row
editTarget db named edits = maybe (Right named) ofWhole (M.lookup activity (dbBlocks db))
  where
    activity :: UUID
    activity = rowActivityId named

    ofWhole :: Block -> Either Text Row
    ofWhole block = maybe (Right (WholeRow activity block)) Left (oneProductOf block <|> formulaIn block <|> renamed block <|> ownSupplier block)

    oneProductOf :: Block -> Maybe Text
    oneProductOf block = case named of
        WholeRow _ _ -> Nothing
        ProcessRow ref divided -> listToMaybe [onlyWhole block ref divided | ItsLines _ <- map corrects edits]

    onlyWhole :: Block -> ProcessRef -> Activity -> Text
    onlyWhole block ref divided =
        capitalised (productName (dbTechFlows db) (prProduct ref))
            <> " is one of the "
            <> howMany block
            <> " products of "
            <> activityName (blWhole block)
            <> ". Its amounts are "
            <> maybe "a part" (\share -> oneDecimal (dsPercent share) <> " %") (activityReferenceShare divided)
            <> " of the whole process: correct the whole process, "
            <> UUID.toText activity
            <> "."

    formulaIn, renamed, ownSupplier :: Block -> Maybe Text
    formulaIn block =
        listToMaybe
            [ activityName (blWhole block) <> " makes " <> howMany block <> " products: a process of several products takes no formula and no parameter, write its amounts."
            | ItsFormulas <- map corrects edits
            ]
    renamed block = listToMaybe ["The name and the place of " <> activityName (blWhole block) <> " are final: they make its identity." | ItsIdentity <- map corrects edits]
    ownSupplier block =
        listToMaybe
            [ consumesOwn (productName (dbTechFlows db) (prProduct ref))
            | ItsLines (Just provider) <- map corrects edits
            , Just ref <- [parseProcessRef provider]
            , ref `elem` blockProducts activity block
            ]

    howMany :: Block -> Text
    howMany = T.pack . show . length . blockProducts activity

capitalised :: Text -> Text
capitalised t = T.toUpper (T.take 1 t) <> T.drop 1 t

{- | An edited activity, and what it took to get there.

'eaMatched' holds one count per edit, in the order the edits were given: a
selector that named three lines says three, so a caller can tell "removed the
one I meant" from "removed three". 'Database.Journal' records those counts and
compares them when replaying the edit, which is what stops a recorded edit
from landing on a different number of lines than it did the first time.
-}
data EditedActivity = EditedActivity
    { eaActivity :: Activity
    , eaMatched :: [Int]
    , eaNewBioFlows :: [BiosphereFlow]
    , eaNewTechFlows :: [TechnosphereFlow]
    , eaNewWasteFlows :: [WasteFlow]
    , eaWarnings :: [Text]
    , eaRestated :: [RestatedLine]
    }

-- | A line whose formula no longer gave its amount once the edits were made, and the amount it took.
data RestatedLine = RestatedLine
    { rlPosition :: Int
    , rlFrom :: Double
    , rlTo :: Double
    }
    deriving (Eq, Show)

{- | Apply edits to one activity's inventory, or report everything wrong with
them.

Only 'exchanges' and the texts and parameters an edit names change.
Classification, synonyms, allocation, native type, pedigree on the lines left
alone – all carried through as they were, which is the whole point: an
imported activity can be adjusted without being re-described as something a
description can express.

A kept formula gives its line's amount at the defaults, and an edit can break
that: a new default, a new formula, a named line set to another amount that
other formulas read. So the edited activity is restated ('Parametric.restated')
once every edit is in, and the lines it moved are reported.

A selector matching nothing is refused rather than passed off as done. One
matching several lines applies to all of them and reports how many, except a
comment, refused when theirs differ: one text would erase the others. Complaints
accumulate across the whole list, as they do for a written batch.
-}
applyExchangeEdits :: AuthorContext -> [ExchangeEdit] -> Activity -> Either [Text] EditedActivity
applyExchangeEdits given edits act = case accErrors final of
    [] -> case restated (Before (acDb ctx) act) (acDb ctx) (accActivity final) of
        Left refusal -> Left [describeParameterRefusal refusal]
        Right stated ->
            Right
                EditedActivity
                    { eaActivity = stated
                    , eaMatched = accMatched final
                    , eaNewBioFlows = accNewFlows final
                    , eaNewTechFlows = accNewTechFlows final
                    , eaNewWasteFlows = accNewWasteFlows final
                    , eaWarnings = accWarnings final <> besideDeduced edits (exchanges (accActivity final))
                    , eaRestated =
                        [ RestatedLine{rlPosition = position, rlFrom = exchangeAmount before, rlTo = exchangeAmount after}
                        | (position, before, after) <- zip3 [0 ..] (exchanges (accActivity final)) (exchanges stated)
                        , exchangeAmount before /= exchangeAmount after
                        ]
                    }
    errs -> Left errs
  where
    ctx = withStatedUnits (unitsAdded edits) given
    final = foldl' (applyStep ctx) (startingFrom act) edits

startingFrom :: Activity -> EditAcc
startingFrom act =
    EditAcc
        { accActivity = act
        , accMatched = []
        , accNewFlows = []
        , accNewTechFlows = []
        , accNewWasteFlows = []
        , accWarnings = []
        , accErrors = []
        }

{- | The amounts of the lines each edit names, just before it: what the history
shows a reader beside the value that replaced them. Each edit is read against
the lines the edits before it in the batch left, as 'applyExchangeEdits' applies
it. An edit naming no line has none.
-}
amountsBeforeEach :: AuthorContext -> Activity -> [ExchangeEdit] -> [[Double]]
amountsBeforeEach given act edits = zipWith (amountsBefore . accActivity) (scanl (applyStep ctx) (startingFrom act) edits) edits
  where
    ctx = withStatedUnits (unitsAdded edits) given

amountsBefore :: Activity -> ExchangeEdit -> [Double]
amountsBefore activity = \case
    SetAmount selector _ _ _ -> named selector
    RemoveExchange selector -> named selector
    SetFormula selector _ -> named selector
    SetSupplier selector _ -> named selector
    SetComment selector _ -> named selector
    SetProperty{} -> []
    AddExchange _ _ -> []
    SetText _ -> []
    SetParameter _ _ -> []
    RemoveParameter _ -> []
  where
    named selector = either (const []) (\selected -> map exchangeAmount (filter selected (exchanges activity))) (selectorPredicate selector)

-- | The activity as edited so far, and what there is to report about it.
data EditAcc = EditAcc
    { accActivity :: Activity
    , accMatched :: [Int]
    , accNewFlows :: [BiosphereFlow]
    , accNewTechFlows :: [TechnosphereFlow]
    , accNewWasteFlows :: [WasteFlow]
    , accWarnings :: [Text]
    , accErrors :: [Text]
    }

{- | Fold one edit in. A refused edit leaves the inventory as it was, so the
edits after it are still judged against something coherent and the author sees
every complaint in one pass.
-}
applyStep :: AuthorContext -> EditAcc -> ExchangeEdit -> EditAcc
applyStep ctx acc edit = case applyOneEdit ctx (accActivity acc) edit of
    Left errs -> acc{accErrors = accErrors acc <> errs}
    Right step ->
        acc
            { accActivity = esActivity step
            , accMatched = accMatched acc <> [esMatched step]
            , accNewFlows = accNewFlows acc <> maybeToList (adoptedBio (esAdoption step))
            , accNewTechFlows = accNewTechFlows acc <> maybeToList (adoptedProduct (esAdoption step))
            , accNewWasteFlows = accNewWasteFlows acc <> maybeToList (adoptedWaste (esAdoption step))
            , accWarnings = accWarnings acc <> esWarnings step
            }

-- | What one applied edit leaves behind.
data EditStep = EditStep
    { esActivity :: Activity
    , esMatched :: Int
    , esAdoption :: Adoption
    , esWarnings :: [Text]
    }

applyOneEdit :: AuthorContext -> Activity -> ExchangeEdit -> Either [Text] EditStep
applyOneEdit ctx act edit = case edit of
    RemoveExchange sel -> case selectFrom sel current of
        Left err -> Left [err]
        Right (matched, isSelected) -> Right (changed (filter (not . isSelected) current) matched)
    SetAmount sel amount _ spreadEdit -> case respread amount spreadEdit of
        Left why -> onSelected (amountCheck amount <> [describeSelector sel <> ": " <> why]) (selectFrom sel current) id
        Right spreadOf -> onSelected (amountCheck amount) (selectFrom sel current) (\ex -> withSpread (spreadOf (exchangeSpread ex)) (withAmount amount ex))
    SetFormula sel formula -> onSelected (foldMap formulaProblems formula) (selectFrom sel current) (reformulated formula)
    SetProperty prop flow value -> onSelected (foldMap (propertyCheck (acUnitConfig ctx) prop) value) (selectProduct flow current) (withProperty prop value)
    -- An added line resolves exactly as a written one does: same provider
    -- lookup, same unit rules, same new-flow warning.
    AddExchange authored _ -> case resolveOne ctx authored of
        Left errs -> Left (map ((describeExchange authored <> ": ") <>) errs)
        Right resolved ->
            Right
                EditStep
                    { esActivity = act{activityLines = packExchanges (current <> [reExchange resolved])}
                    , esMatched = 1
                    , esAdoption = reAdoption resolved
                    , esWarnings = reWarnings resolved
                    }
    SetText text -> case textCheck text of
        [] -> Right (stepTo (restateText text act) 1){esWarnings = textWarnings text act}
        errs -> Left errs
    SetParameter name parameter -> case parameterProblems "this process" (activityParameters act) (lineNames act) name parameter of
        [] -> Right (stepTo act{activityParameters = M.insert name parameter (activityParameters act)} 1)
        errs -> Left errs
    RemoveParameter name -> case removalCheck (acDb ctx) act name of
        Left errs -> Left errs
        Right spelt -> Right (stepTo act{activityParameters = M.delete spelt (activityParameters act)} 1)
    SetSupplier sel provider -> do
        (matched, isSelected) <- mapLeft (: []) (inputSelector sel *> selectFrom sel current)
        relinked <- traverse (\ex -> if isSelected ex then resupplied ctx provider ex else Right (ex, NothingToAdopt)) current
        pure
            EditStep
                { esActivity = act{activityLines = packExchanges (map fst relinked)}
                , esMatched = matched
                , -- One provider, so every line it moves to adopts the same flow.
                  esAdoption = fromMaybe NothingToAdopt (listToMaybe [a | (_, a@(AdoptProduct _)) <- relinked])
                , esWarnings = []
                }
    SetComment sel comment -> onSelected [] (selectFrom sel current >>= sayingOneThing sel current) (withComment (nonBlankText =<< comment))
  where
    current :: [Exchange]
    current = exchanges act
    changed :: [Exchange] -> Int -> EditStep
    changed exchangeList = stepTo act{activityLines = packExchanges exchangeList}
    stepTo :: Activity -> Int -> EditStep
    stepTo edited matched =
        EditStep
            { esActivity = edited
            , esMatched = matched
            , esAdoption = NothingToAdopt
            , esWarnings = []
            }
    onSelected :: [Text] -> Either Text (Int, Exchange -> Bool) -> (Exchange -> Exchange) -> Either [Text] EditStep
    onSelected complaints selection change = case (complaints, selection) of
        ([], Right (matched, isSelected)) ->
            Right (changed (map (\ex -> if isSelected ex then change ex else ex) current) matched)
        (errs, Right _) -> Left errs
        (errs, Left err) -> Left (errs <> [err])

{- | The lines selected, refused when their comments differ, a line without one
included: nothing tells which of them a new comment is about.
-}
sayingOneThing :: ExchangeSelector -> [Exchange] -> (Int, Exchange -> Bool) -> Either Text (Int, Exchange -> Bool)
sayingOneThing sel current selection@(matched, isSelected) = case nub (map (nonBlankText <=< exchangeComment) (filter isSelected current)) of
    [] -> Right selection
    [_] -> Right selection
    different ->
        Left
            ( describeSelector sel
                <> ": its "
                <> T.pack (show matched)
                <> " lines have different comments: "
                <> T.intercalate ", " (map (maybe "none" (\said -> "\"" <> said <> "\"")) different)
                <> ". Writing one would erase the other. Remove these lines, which takes their formulas and distributions along, and add each again with its own."
            )

withComment :: Maybe Text -> Exchange -> Exchange
withComment comment ex = case ex of
    TechnosphereExchange{} -> ex{techComment = comment}
    BiosphereExchange{} -> ex{bioComment = comment}
    WasteExchange{} -> ex{waComment = comment}

{- | Only an input takes a supplier: a waste output names its treatment and a
flow of nature has none.
-}
inputSelector :: ExchangeSelector -> Either Text ()
inputSelector sel = case sel of
    SelectInput _ -> Right ()
    SelectUnlinkedInput _ _ -> Right ()
    SelectWaste _ -> refused
    SelectUnlinkedWaste _ _ -> refused
    SelectBiosphere _ -> refused
  where
    refused :: Either Text ()
    refused = Left (describeSelector sel <> " takes no supplier: only an input does")

{- | An input moved to another supplier, and the product flow that supplier
brings in when it lives in a dependency. The supplier is judged as for an added
input, in the line's own unit; the line keeps its amount, so only the supplier
is checked here, against an amount of one. The claim becomes the new
supplier's id, as a substitution does: the name the source wrote described the
supply it replaced.
-}
resupplied :: AuthorContext -> Text -> Exchange -> Either [Text] (Exchange, Adoption)
resupplied ctx provider line = case line of
    TechnosphereExchange{} ->
        let moved :: Supplier -> UUID -> Exchange
            moved sup _ =
                line
                    { techFlowId = prProduct (supKey sup)
                    , techActivityLinkId = Just (prActivity (supKey sup))
                    , techSupplierClaim = ClaimById (prActivity (supKey sup))
                    , techLocation = ""
                    }
         in mapLeft (map ((describeSelector (SelectInput provider) <> ": ") <>)) $ do
                unit <- maybe (Left ["the line's unit is not one this database declares"]) (Right . unitName) (getUnitForExchange (dbUnits (acDb ctx)) line)
                (\resolved -> (reExchange resolved, reAdoption resolved))
                    <$> resolveLinked ctx provider 1 (Just unit) (fmap (maybe NothingToAdopt AdoptProduct) . adoptTechFlow ctx) moved
    WasteExchange{} -> Left ["a waste output takes no supplier: only an input does"]
    BiosphereExchange{} -> Left ["an emission or resource takes no supplier: only an input does"]

-- | The product outputs of this flow, or why there are none.
selectProduct :: UUID -> [Exchange] -> Either Text (Int, Exchange -> Bool)
selectProduct flow current = case length (filter isProduct current) of
    0 -> Left ("the flow " <> UUID.toText flow <> " is no product output of this process")
    matched -> Right (matched, isProduct)
  where
    isProduct :: Exchange -> Bool
    isProduct ex = exchangeIsProductOutput ex && exchangeFlowId ex == flow

{- | A property stated by hand. A price is a finite amount, zero or more, in a
currency it names. A mass is more than nothing, in a unit of mass: both are
what a mass key refuses a block for when it divides, and an edit that would
only be refused there, under another name, is refused here instead.
-}
propertyCheck :: UnitConfig -> AllocationProperty -> StatedAmount -> [Text]
propertyCheck cfg prop (StatedAmount unit amount) = case prop of
    Price ->
        ["the price is " <> T.pack (show amount) <> "; it must be a finite number, zero or more" | not finite || amount < 0]
            <> ["a price names its currency" | T.null (T.strip unit)]
    DryMass -> mass
    WetMass -> mass
  where
    mass :: [Text]
    mass =
        ["the " <> name <> " is " <> T.pack (show amount) <> "; it must be a finite number above zero" | not finite || amount <= 0]
            <> ["a " <> name <> " is a mass, and " <> unit <> " is not one" | isNothing (convertUnit cfg unit "kg" 1)]
    name :: Text
    name = propertyName prop
    finite :: Bool
    finite = not (isNaN amount || isInfinite amount)

{- | A stated price left beside a price another product of the block deduced
from its share, by an edit that touched a price: the price key cannot compare
the two, so it would refuse the block until every product is priced by hand.
Judged once the whole batch is applied, so pricing every product in one edit
does not warn.
-}
besideDeduced :: [ExchangeEdit] -> [Exchange] -> [Text]
besideDeduced edits final =
    [ "some products of this process carry prices deduced from their declared shares and others stated prices, which the price key cannot compare: price each of them"
    | any pricing edits
    , any isStated prices
    , not (all isStated prices)
    ]
  where
    prices :: [Price]
    prices = mapMaybe (epPrice . exchangeProperties) (filter exchangeIsProductOutput final)
    pricing :: ExchangeEdit -> Bool
    pricing = \case
        SetProperty prop _ _ -> prop == Price
        RemoveExchange _ -> False
        SetAmount{} -> False
        AddExchange _ _ -> False
        SetText _ -> False
        SetFormula _ _ -> False
        SetParameter _ _ -> False
        RemoveParameter _ -> False
        SetSupplier _ _ -> False
        SetComment _ _ -> False
    isStated :: Price -> Bool
    isStated = \case
        StatedPrice{} -> True
        DeducedFromShare{} -> False

withProperty :: AllocationProperty -> Maybe StatedAmount -> Exchange -> Exchange
withProperty prop value ex = case ex of
    TechnosphereExchange{techProperties = props} -> ex{techProperties = stated props}
    _ -> ex
  where
    stated :: ExchangeProperties -> ExchangeProperties
    stated props = case prop of
        Price -> props{epPrice = StatedPrice <$> value}
        DryMass -> props{epDryMass = value}
        WetMass -> props{epWetMass = value}

{- | A line given a formula keeps its name, and its amount until the activity
is restated; a line given none keeps its amount, and a named line its name on
that number.
-}
reformulated :: Maybe Text -> Exchange -> Exchange
reformulated = \case
    Nothing -> \ex -> withAmount (exchangeAmount ex) ex
    Just formula -> \ex -> withFormula (Just ExchangeFormula{efName = efName =<< exchangeFormula ex, efText = T.strip formula}) ex

{- | The spelling of the parameter to remove, unless a formula of the activity
still reads it and its database has no parameter of that name to take over.
-}
removalCheck :: Database -> Activity -> Text -> Either [Text] Text
removalCheck db act name = case [other | other <- M.keys (activityParameters act), T.toLower other == key] of
    [] ->
        Left ["this process has no parameter '" <> name <> "'"]
    spelt : _
        | key `elem` map T.toLower (M.keys (dbParameters db)) -> Right spelt
        | otherwise -> case readers of
            [] -> Right spelt
            some -> Left ["the parameter '" <> name <> "' is still read by " <> T.intercalate ", " (map (\f -> "'" <> f <> "'") some)]
  where
    key :: Text
    key = T.toLower name
    readers :: [Text]
    readers =
        nub
            ( [f | f <- exchangeFormulas <> parameterFormulas, reads' Expr.Volca f]
                <> [f | f <- shareFormulas act, reads' Expr.SimaPro f]
            )
    reads' :: Expr.Dialect -> Text -> Bool
    reads' dialect formula = key `elem` map T.toLower (Expr.collectIdentifiers dialect formula)
    exchangeFormulas :: [Text]
    exchangeFormulas = [efText f | Just f <- map exchangeFormula (exchanges act)]
    parameterFormulas :: [Text]
    parameterFormulas = [f | (other, Parameter{parameterDefinition = CalculatedParameter f _}) <- M.toList (activityParameters act), T.toLower other /= key]

lineNames :: Activity -> [Text]
lineNames act = [T.toLower n | Just ExchangeFormula{efName = Just n} <- map exchangeFormula (exchanges act)]

-- | A name or a location left blank names nothing to find the activity by.
textCheck :: ActivityText -> [Text]
textCheck = \case
    ActivityName name -> ["an activity's name cannot be blank" | T.null (T.strip name)]
    ActivityLocation location -> ["an activity's location cannot be blank" | T.null (T.strip location)]
    ActivityDescription _ -> []
    ActivityStates _ -> []

-- | What an author is told of a text that changes nothing.
textWarnings :: ActivityText -> Activity -> [Text]
textWarnings = \case
    ActivityName _ -> const []
    ActivityLocation _ -> const []
    ActivityDescription _ -> const []
    ActivityStates entry -> maybeToList . absentEntry entry

restateText :: ActivityText -> Activity -> Activity
restateText = \case
    ActivityName name -> \act -> act{activityName = T.strip name}
    ActivityLocation location ->
        \act -> act{activityLocation = T.strip location, activityLocationSource = declaredLocationSource location}
    ActivityDescription paragraphs -> \act -> act{activityDescription = paragraphs}
    ActivityStates entry -> applyEntry entry

{- | The lines a selector names, and how many there are. Zero is a refusal: an
edit that matched nothing did not do what it was asked, and reporting success
would hide that from the only person who can fix it.
-}
selectFrom :: ExchangeSelector -> [Exchange] -> Either Text (Int, Exchange -> Bool)
selectFrom sel current = do
    isSelected <- selectorPredicate sel
    case length (filter isSelected current) of
        0 -> Left (describeSelector sel <> " matches no exchange of this process")
        matched -> Right (matched, isSelected)

{- | Turn a selector into the test it stands for, or say why it cannot be one.
The product side is out of reach by construction: no branch below answers
'True' for a reference product, a coproduct, a reference input or a waste
input.
-}
selectorPredicate :: ExchangeSelector -> Either Text (Exchange -> Bool)
selectorPredicate sel = case sel of
    SelectBiosphere flowId -> Right (isBiosphereFlow flowId)
    SelectInput provider -> byProvider provider isInputFrom
    SelectWaste provider -> byProvider provider isWasteOutputTo
    SelectUnlinkedInput flowId location -> Right (isUnlinkedInputOf flowId location)
    SelectUnlinkedWaste flowId location -> Right (isUnlinkedWasteOutputOf flowId location)
  where
    byProvider provider build = case parseProvider provider of
        Nothing ->
            Left
                ( describeSelector sel
                    <> " is not a process id: expected activityUUID_productUUID, or a bare activity UUID"
                )
        Just key -> Right (build key)

isBiosphereFlow :: UUID -> Exchange -> Bool
isBiosphereFlow flowId = \case
    BiosphereExchange{bioFlowId = f} -> f == flowId
    TechnosphereExchange{} -> False
    WasteExchange{} -> False

isInputFrom :: ProviderKey -> Exchange -> Bool
isInputFrom key = \case
    TechnosphereExchange{techRole = Input, techActivityLinkId = a, techFlowId = f} -> matchesProvider key a f
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

isWasteOutputTo :: ProviderKey -> Exchange -> Bool
isWasteOutputTo key = \case
    WasteExchange{waIsInput = False, waActivityLinkId = a, waFlowId = f} -> matchesProvider key a f
    WasteExchange{} -> False
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False

isUnlinkedInputOf :: UUID -> Maybe ExchangeLocation -> Exchange -> Bool
isUnlinkedInputOf flowId location = \case
    TechnosphereExchange{techRole = Input, techActivityLinkId = Nothing, techFlowId = f, techLocation = l} -> f == flowId && atLocation location l
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

isUnlinkedWasteOutputOf :: UUID -> Maybe ExchangeLocation -> Exchange -> Bool
isUnlinkedWasteOutputOf flowId location = \case
    WasteExchange{waIsInput = False, waActivityLinkId = Nothing, waFlowId = f, waLocation = l} -> f == flowId && atLocation location l
    WasteExchange{} -> False
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False

atLocation :: Maybe ExchangeLocation -> ExchangeLocation -> Bool
atLocation wanted stated = maybe True (== stated) wanted

{- | The selector that names this line from what the line itself stores, so it
names the same line at every replay; none for the product side, which no
selector reaches. Two lines it cannot tell apart get the same one, and an edit
by it changes both or is refused.
-}
lineSelector :: Exchange -> Maybe ExchangeSelector
lineSelector = \case
    TechnosphereExchange{techRole = Input, techActivityLinkId = link, techFlowId = f, techLocation = l} ->
        Just (maybe (SelectUnlinkedInput f (Just l)) (\a -> SelectInput (providerText a f)) link)
    TechnosphereExchange{} -> Nothing
    WasteExchange{waIsInput = False, waActivityLinkId = link, waFlowId = f, waLocation = l} ->
        Just (maybe (SelectUnlinkedWaste f (Just l)) (\a -> SelectWaste (providerText a f)) link)
    WasteExchange{} -> Nothing
    BiosphereExchange{bioFlowId = f} -> Just (SelectBiosphere f)
  where
    providerText :: UUID -> UUID -> Text
    providerText a f = processRefText (ProcessRef a f)

{- | A provider named either way the engine accepts one. Matched against the
link the exchange already carries rather than resolved in the database, so a
provider living in a dependency – or one that has gone missing since the
import – is still addressable.
-}
data ProviderKey = ProviderPair UUID UUID | ProviderActivity UUID

parseProvider :: Text -> Maybe ProviderKey
parseProvider provider = case parseProcessRef provider of
    Just ref -> Just (ProviderPair (prActivity ref) (prProduct ref))
    Nothing -> ProviderActivity <$> UUID.fromText provider

matchesProvider :: ProviderKey -> Maybe UUID -> UUID -> Bool
matchesProvider key linkedActivity linkedFlow = case key of
    ProviderPair activityId productId -> Just activityId == linkedActivity && productId == linkedFlow
    ProviderActivity activityId -> Just activityId == linkedActivity

{- | How a complaint names a selector, phrased like 'describeExchange': the
author who writes a line and the author who selects one are the same person.
-}
describeSelector :: ExchangeSelector -> Text
describeSelector sel = case sel of
    SelectInput provider -> "input from \"" <> provider <> "\""
    SelectWaste provider -> "waste output to \"" <> provider <> "\""
    SelectBiosphere flowId -> "emission or resource flow " <> UUID.toText flowId
    SelectUnlinkedInput flowId location -> "input of flow " <> UUID.toText flowId <> atText location <> " naming no supplier"
    SelectUnlinkedWaste flowId location -> "waste output of flow " <> UUID.toText flowId <> atText location <> " naming no treatment"
  where
    atText :: Maybe ExchangeLocation -> Text
    atText = \case
        Nothing -> ""
        Just LocationNone -> " with no location"
        Just stated -> " in " <> locationCode stated

-- ---------------------------------------------------------------------------
-- Exchange resolution
-- ---------------------------------------------------------------------------

-- | One resolved inventory line, plus whatever it drags into the vocabulary.
data ResolvedExchange = ResolvedExchange
    { reExchange :: Exchange
    , reAdoption :: Adoption
    , reWarnings :: [Text]
    }

-- | The flow a resolved line brings into the edited database: one of a kind, or none.
data Adoption = NothingToAdopt | AdoptProduct TechnosphereFlow | AdoptWaste WasteFlow | AdoptBio BiosphereFlow

adoptedProduct :: Adoption -> Maybe TechnosphereFlow
adoptedProduct adoption = case adoption of
    AdoptProduct flow -> Just flow
    AdoptWaste _ -> Nothing
    AdoptBio _ -> Nothing
    NothingToAdopt -> Nothing

adoptedWaste :: Adoption -> Maybe WasteFlow
adoptedWaste adoption = case adoption of
    AdoptWaste flow -> Just flow
    AdoptProduct _ -> Nothing
    AdoptBio _ -> Nothing
    NothingToAdopt -> Nothing

adoptedBio :: Adoption -> Maybe BiosphereFlow
adoptedBio adoption = case adoption of
    AdoptBio flow -> Just flow
    AdoptProduct _ -> Nothing
    AdoptWaste _ -> Nothing
    NothingToAdopt -> Nothing

resolveOne :: AuthorContext -> AuthoredExchange -> Either [Text] ResolvedExchange
resolveOne ctx ex = do
    resolved <- resolvedLine ctx ex
    spread <- mapLeft (\why -> ["its distribution does not spread its amount: " <> why]) (traverse (spreadAround amount) stated)
    pure resolved{reExchange = withSpread spread (reExchange resolved)}
  where
    (amount, stated) = case ex of
        AuthoredTechInput{atiAmount = a, atiSpread = s} -> (a, s)
        AuthoredBio{abAmount = a, abSpread = s} -> (a, s)
        AuthoredWasteOutput{awAmount = a, awSpread = s} -> (a, s)

{- | The distribution a line set to this amount carries, given the one it
carried; or why the one stated does not spread the amount.
-}
respread :: Double -> SpreadEdit -> Either Text (Maybe Spread -> Maybe Spread)
respread amount = \case
    KeepSpread -> Right id
    RemoveSpread -> Right (const Nothing)
    ReplaceSpread stated -> const . Just <$> mapLeft ("its distribution does not spread its amount: " <>) (spreadAround amount stated)

-- | An added line as the database holds it, before its distribution.
resolvedLine :: AuthorContext -> AuthoredExchange -> Either [Text] ResolvedExchange
resolvedLine ctx ex = case ex of
    AuthoredTechInput provider amount mUnit comment _ ->
        resolveLinked ctx provider amount mUnit (fmap (maybe NothingToAdopt AdoptProduct) . adoptTechFlow ctx) $ \sup unitRef ->
            TechnosphereExchange
                { techFlowId = prProduct (supKey sup)
                , techAmount = amount
                , techUnitId = unitRef
                , techRole = Input
                , techActivityLinkId = Just (prActivity (supKey sup))
                , techSupplierClaim = ClaimById (prActivity (supKey sup))
                , techLocation = ""
                , techComment = comment
                , techPedigree = Nothing
                , techFormula = Nothing
                , techShare = Nothing
                , techClassification = M.empty
                , techProperties = noProperties
                , techSpread = Nothing
                }
    AuthoredWasteOutput provider amount mUnit comment _ ->
        resolveLinked ctx provider amount mUnit (fmap (maybe NothingToAdopt AdoptWaste) . adoptWasteFlow ctx) $ \sup unitRef ->
            WasteExchange
                { waFlowId = prProduct (supKey sup)
                , waAmount = amount
                , waUnitId = unitRef
                , waIsInput = False
                , waActivityLinkId = Just (prActivity (supKey sup))
                , waSupplierClaim = ClaimById (prActivity (supKey sup))
                , waLocation = ""
                , waComment = comment
                , waPedigree = Nothing
                , waFormula = Nothing
                , waSpread = Nothing
                }
    AuthoredBio flowRef direction amount mUnit comment _ ->
        resolveBio ctx flowRef direction amount mUnit comment

{- | A technosphere input and a waste output differ only in the constructor
they build: both name a provider by process id, both take their flow from that
provider's process key, and both convert into that provider's reference unit.
What each must adopt differs: an input reads its flow from the product table, a
waste output from the waste table.
-}
resolveLinked ::
    AuthorContext ->
    Text ->
    Double ->
    Maybe Text ->
    (Supplier -> Either Text Adoption) ->
    (Supplier -> UUID -> Exchange) ->
    Either [Text] ResolvedExchange
resolveLinked ctx provider amount mUnit adopt build =
    case (amountCheck amount, resolveSupplier ctx provider) of
        ([], Right sup) -> mapLeft (: []) (resolved sup)
        (errs, Right _) -> Left errs
        (errs, Left err) -> Left (errs <> [err])
  where
    resolved :: Supplier -> Either Text ResolvedExchange
    resolved sup = do
        let stated = fromMaybe (defaultUnit sup) mUnit
        (unitRef, unitLabel) <-
            maybe (Left (unitRefusal ctx stated)) Right (lookupUnit ctx stated)
        maybe (Right ()) Left (unitError ctx sup unitLabel)
        adoption <- adopt sup
        maybe (Right ()) Left (dependencyUnitError ctx sup unitLabel)
        pure
            ResolvedExchange
                { reExchange = build sup unitRef
                , reAdoption = adoption
                , reWarnings = []
                }

-- | The unit a line from this supplier is stated in when it names none: what the supplier produces, or else its reference either way.
defaultUnit :: Supplier -> Text
defaultUnit sup = case supUnit sup of
    ProducedIn unit -> unit
    TreatedIn unit -> unit
    NoReferenceUnit -> ""

{- | Judge the unit an amount is stated in against what the matrix will do
with it. A provider with a produced reference output gets the conversion
check; a provider whose only reference is an input (a treatment process) gets
an exact-match rule instead, because 'Database.MatrixBuild.techTriple' never
converts into a reference input – a mismatched unit would land as a wrong raw
number, not as a conversion.
-}
unitError :: AuthorContext -> Supplier -> Text -> Maybe Text
unitError ctx sup stated = case supUnit sup of
    ProducedIn unit -> conversionError ctx stated unit
    TreatedIn unit
        | unitKey (acUnitConfig ctx) stated /= unitKey (acUnitConfig ctx) unit ->
            Just $
                "the supplier's reference is stated in \""
                    <> unit
                    <> "\" but the exchange states \""
                    <> stated
                    <> "\"; amounts to a supplier with no produced output are not converted, so restate it in \""
                    <> unit
                    <> "\""
        | otherwise -> Nothing
    NoReferenceUnit -> Nothing

{- | The unit a value must be stated in before it can enter the technosphere
matrix. Mirrors 'Database.MatrixBuild.techTriple' exactly – same emptiness
guards, same conversion table – so a batch that validates here cannot fail the
rebuild afterwards for a reason authoring could have named first.
-}
conversionError :: AuthorContext -> Text -> Text -> Maybe Text
conversionError ctx stated supplierUnit
    | not needsConversion = Nothing
    | otherwise = case convertUnit (acUnitConfig ctx) stated supplierUnit 1 of
        Just _ -> Nothing
        Nothing ->
            Just $
                "cannot convert \""
                    <> stated
                    <> "\" into the supplier's \""
                    <> supplierUnit
                    <> "\""
  where
    needsConversion :: Bool
    needsConversion =
        unitKey (acUnitConfig ctx) stated /= unitKey (acUnitConfig ctx) supplierUnit
            && not (T.null stated)
            && not (T.null supplierUnit)

-- | An emission or a resource in words, before any line holds it.
data NewFlow = NewFlow
    { nfName :: Text
    , nfCompartment :: Compartment
    , nfUnit :: Text
    , nfCas :: Maybe CASNumber
    }
    deriving (Eq, Show)

-- | The flow a name, a compartment and a unit address.
data NamedFlow
    = -- | One the database or a dependency already carries: a CAS number given beside it is not read.
      Held FoundBioFlow
    | -- | One the write would bring in.
      Introduced BiosphereFlow

{- | The flow a line naming one in words would exchange, or why the line would
be refused.

A name the database already carries addresses that flow, rather than minting a
second one under it: the twin would have another identifier and none of the
original's synonyms, so a factor that reaches the original could miss it.
-}
flowNamed :: AuthorContext -> NewFlow -> Either Text NamedFlow
flowNamed ctx NewFlow{nfName = name, nfCompartment = comp, nfUnit = stated, nfCas = cas} =
    case findBioFlowsByName ctx name comp of
        [] -> introduced
        [found] -> held found
        several -> case filter statedIn several of
            [found] -> held found
            [] -> Left (unitAmong several)
            ties -> Left (severalNamed ties)
  where
    held :: FoundBioFlow -> Either Text NamedFlow
    held found
        | statedIn found = Held found <$ unitOfHeld ctx found
        | otherwise = Left (unitMismatch stated (fbUnit found))
    -- The unit the author states and the one the flow carries must be the
    -- same unit, since the amount is carried through unconverted: @L@ passes
    -- for @l@, at factor 1, and case still keeps @mJ@ from passing for @MJ@.
    -- One name and compartment in two units (an energy carrier recorded in
    -- kg and in MJ) is told apart by that unit, which the author has already
    -- written. Nothing else is guessed at.
    statedIn :: FoundBioFlow -> Bool
    statedIn found = sameUnit (acUnitConfig ctx) stated (fbUnit found)
    introduced :: Either Text NamedFlow
    introduced = case lookupUnit ctx stated of
        Nothing -> Left (unitRefusal ctx stated <> " for flow \"" <> name <> "\"")
        Just (unitRef, unitLabel) ->
            let flowId = authoredBioFlowUUID name comp unitLabel
             in Right (Introduced (newBioFlow flowId name comp unitRef){bfCAS = maybe CasAbsent CasValid cas})
    -- Several flows carry the name and none is recorded in the unit stated.
    -- That is a unit to restate, not a choice to make: calling it ambiguous
    -- would send the author to identifiers that refuse for the same reason.
    unitAmong :: [FoundBioFlow] -> Text
    unitAmong cands =
        "the flows carrying this name are recorded in "
            <> T.intercalate " and " (map quoted (nub (map fbUnit cands)))
            <> " but the exchange states \""
            <> stated
            <> "\"; emission and resource amounts are not converted, so restate it in one of them"
    -- The refusal carries the identifiers, because an author who reaches it
    -- has to name one of them and has no other place to read them from.
    severalNamed :: [FoundBioFlow] -> Text
    severalNamed several =
        "more than one flow carries this name in "
            <> renderCompartment comp
            <> ": "
            <> T.intercalate ", " (map describeFlow several)
            <> "; name the one this exchange means by its identifier"
    describeFlow :: FoundBioFlow -> Text
    describeFlow found = UUID.toText (bfId (fbFlow found)) <> " (" <> fbUnit found <> ")"
    quoted :: Text -> Text
    quoted u = "\"" <> u <> "\""

{- | The row of the edited database a held flow's amounts are stated in. A flow
found in a dependency is copied into the edited database with its unit
remapped, which takes a row to remap it to.
-}
unitOfHeld :: AuthorContext -> FoundBioFlow -> Either Text UUID
unitOfHeld ctx FoundBioFlow{fbFlow = flow, fbUnit = flowUnit, fbHome = home} = case home of
    InEditedDatabase -> Right (bfUnitId flow)
    InDependency -> case lookupUnit ctx flowUnit of
        Just (unitRef, _) -> Right unitRef
        Nothing ->
            Left
                ( "emission or resource flow \""
                    <> bfName flow
                    <> "\" from a dependency is stated in \""
                    <> flowUnit
                    <> "\", a unit this database does not have"
                )

{- | The biosphere matrix carries amounts through unconverted, so a unit the
flow does not use would land as a wrong number rather than as a conversion.
Refuse and name both units.
-}
unitMismatch :: Text -> Text -> Text
unitMismatch stated flowUnit =
    "the flow is recorded in \""
        <> flowUnit
        <> "\" but the exchange states \""
        <> stated
        <> "\"; emission and resource amounts are not converted, so restate it in \""
        <> flowUnit
        <> "\""

resolveBio ::
    AuthorContext ->
    FlowRef ->
    BioDirection ->
    Double ->
    Maybe Text ->
    Maybe Text ->
    Either [Text] ResolvedExchange
resolveBio ctx flowRef direction amount mUnit comment
    | not (isUsableAmount amount) =
        Left ["the amount is " <> T.pack (show amount) <> "; it must be a finite non-zero number"]
    | otherwise = mapLeft (: []) $ case flowRef of
        FlowById flowId -> case findBioFlow ctx flowId of
            Nothing ->
                Left
                    ( "no emission or resource flow "
                        <> UUID.toText flowId
                        <> " in this database or its dependencies"
                    )
            Just found -> case mUnit of
                Just stated | not (sameUnit (acUnitConfig ctx) stated (fbUnit found)) -> Left (unitMismatch stated (fbUnit found))
                _ -> emitHeld found
        FlowByName name comp unit ->
            flowNamed ctx NewFlow{nfName = name, nfCompartment = comp, nfUnit = unit, nfCas = Nothing} >>= \case
                Held found -> emitHeld found
                Introduced flow ->
                    Right $
                        emit
                            flow
                            (AdoptBio flow)
                            [ "emission or resource flow \""
                                <> name
                                <> "\" is new to this database"
                            ]
  where
    -- A dependency's flow is copied in: characterization resolves flows
    -- through the edited database's own vocabulary ('dbBioFlows'), so an
    -- exchange must never reference a flow only a dependency declares.
    emitHeld :: FoundBioFlow -> Either Text ResolvedExchange
    emitHeld found = do
        unitRef <- unitOfHeld ctx found
        let flow = (fbFlow found){bfUnitId = unitRef}
        pure $ case fbHome found of
            InEditedDatabase -> emit flow NothingToAdopt []
            InDependency -> emit flow (AdoptBio flow) []
    emit :: BiosphereFlow -> Adoption -> [Text] -> ResolvedExchange
    emit flow =
        ResolvedExchange
            BiosphereExchange
                { bioFlowId = bfId flow
                , bioAmount = amount
                , bioUnitId = bfUnitId flow
                , bioDirection = direction
                , bioLocation = ""
                , bioComment = comment
                , bioPedigree = Nothing
                , bioFormula = Nothing
                , bioSpread = Nothing
                }

newBioFlow :: UUID -> Text -> Compartment -> UUID -> BiosphereFlow
newBioFlow flowId name comp unitRef =
    BiosphereFlow
        { bfId = flowId
        , bfName = name
        , bfUnitId = unitRef
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just comp
        }

-- ---------------------------------------------------------------------------
-- Lookups across the edited database and its dependencies
-- ---------------------------------------------------------------------------

{- | A resolved provider. Only its @(activityUUID, productUUID)@ key goes into
the exchange, never a 'ProcessId': process ids renumber on every rebuild, so
an embedded one would silently point at whichever row inherits the number.
'Database.MatrixBuild.findProducer' resolves the pair, and a provider living
in a dependency resolves the same way through cross-database relinking.
-}
data Supplier = Supplier
    { supKey :: ProcessRef
    , supUnit :: SupplierUnit
    -- ^ the unit a line from this provider meets in the matrix, if any.
    , supHome :: SupplierHome
    -- ^ which database the provider was found in, and what has to be copied out of it.
    }

{- | The unit a line from a provider meets in the matrix. Mirrors
'Database.MatrixBuild.buildSupplierRefUnits': the matrix converts an amount
into a produced reference output, and never into a reference input.
-}
data SupplierUnit
    = -- | the unit of the produced reference output, which a line is converted into
      ProducedIn Text
    | {- | the unit of a treatment's reference input, its only reference: a line
      must be stated in it, since nothing converts into it
      -}
      TreatedIn Text
    | -- | no reference with a named unit: nothing to default to or convert into
      NoReferenceUnit

{- | Read from the unit name of the provider's first produced reference, and
else that of its first reference either way: the produced one wins even when a
reference input is listed before it. An empty name counts as no unit, so a
producer whose unit row has an empty name reads as a reference input listed
before it, or else as none.
-}
supplierUnitOf :: Database -> Activity -> SupplierUnit
supplierUnitOf db act
    | not (T.null produced) = ProducedIn produced
    | not (T.null anyRef) = TreatedIn anyRef
    | otherwise = NoReferenceUnit
  where
    produced, anyRef :: Text
    produced = refUnitOf db act (\e -> exchangeIsReference e && not (exchangeIsInput e))
    anyRef = refUnitOf db act exchangeIsReference

{- | Whether a line naming this process as its supplier hands it a waste to
treat: it takes the waste in, or is written as giving out minus the waste.
-}
treatsWaste :: Database -> Activity -> Bool
treatsWaste db act = case supplierUnitOf db act of
    TreatedIn _ -> True
    ProducedIn _ -> any givenOutNegative (nonPlainExchanges act)
    NoReferenceUnit -> False
  where
    givenOutNegative :: Exchange -> Bool
    givenOutNegative ex = exchangeIsReference ex && not (exchangeIsInput ex) && referenceSignOf (exchangeAmount ex) == NegativeReference

{- | Where a resolved provider lives, and what a foreign one obliges the edited
database to adopt.

'Dependency' carries the product flow that database declares for the provider
and the name of the unit that flow is stated in over there – or nothing, when
that database names a process whose product flow it never declared. That is a
malformed database rather than an impossible one, so it is a state here and
'adoptTechFlow' says which of the two it is.
-}
data SupplierHome
    = OwnDatabase
    | Dependency (Maybe (TechnosphereFlow, Text))

resolveSupplier :: AuthorContext -> Text -> Either Text Supplier
resolveSupplier ctx provider =
    case mapMaybe inDatabase (zip (OwnDatabase : repeat foreign') (acDb ctx : acDeps ctx)) of
        [] -> Left (fromMaybe ("unknown supplier \"" <> provider <> "\"") (wholeSupplier ctx provider))
        (sup : _) -> Right sup
  where
    -- The first database in the list is the one being written, and the rest
    -- are its dependencies; only those oblige a flow to be copied in.
    foreign' :: SupplierHome
    foreign' = Dependency Nothing

    inDatabase :: (SupplierHome, Database) -> Maybe Supplier
    inDatabase (home, db) = do
        pid <- resolveProcess db provider
        key <- dbProcessIdTable db V.!? fromIntegral pid
        act <- dbActivities db V.!? fromIntegral pid
        pure
            Supplier
                { supKey = uncurry ProcessRef key
                , supUnit = supplierUnitOf db act
                , supHome = case home of
                    OwnDatabase -> OwnDatabase
                    Dependency _ -> Dependency (declaredFlow db (snd key))
                }

    declaredFlow :: Database -> UUID -> Maybe (TechnosphereFlow, Text)
    declaredFlow db flowId = do
        flow <- M.lookup flowId (dbTechFlows db)
        pure (flow, unitNameOf (dbUnits db) (tfUnitId flow))

-- | Why an identifier naming a whole process supplies nothing: a line consumes one of its products.
wholeSupplier :: AuthorContext -> Text -> Maybe Text
wholeSupplier ctx provider = case listToMaybe [(db, row) | db <- contextDbs ctx, Just row <- [resolveRow db provider]] of
    Nothing -> Nothing
    Just (_, ProcessRow _ _) -> Nothing
    Just (db, WholeRow activity block) ->
        let products = blockProducts activity block
         in Just $
                provider
                    <> " is "
                    <> activityName (blWhole block)
                    <> ", which makes "
                    <> T.pack (show (length products))
                    <> " products: name one as the supplier: "
                    <> productsNamed (dbTechFlows db) products

{- | The product flow the edited database has to gain before this exchange can
be linked, if any.

Cross-database relinking reads the *consumer's* flow table
('Database.Loader.findExchangeCrossDBLink' opens on @M.lookup fid techFlowDb@)
and drops in silence what it does not find there, so an exchange must never
reference a product flow only a dependency declares. The biosphere side already
copies for exactly this reason; this is the same rule on the technosphere side.
-}
adoptTechFlow :: AuthorContext -> Supplier -> Either Text (Maybe TechnosphereFlow)
adoptTechFlow ctx sup = case supHome sup of
    OwnDatabase -> Right Nothing
    Dependency Nothing -> Left undeclaredProduct
    Dependency (Just _)
        | M.member (prProduct (supKey sup)) (dbTechFlows (acDb ctx)) -> Right Nothing
        | otherwise -> Just <$> declaredHere ctx sup

{- | The waste flow the edited database has to gain before a waste output to
this provider can be written, if any.

Every reader of a waste line – the exporters, the activity view – looks its
flow up in the waste table, so the flow has to be there whichever database the
treatment lives in. A treatment read from EcoSpold 2 declares its flow as a
product only, its own database included; the waste copy carries the same id,
as the EcoSpold 2 and openLCA readers already file one flow in both tables.
-}
adoptWasteFlow :: AuthorContext -> Supplier -> Either Text (Maybe WasteFlow)
adoptWasteFlow ctx sup
    | M.member (prProduct (supKey sup)) (dbWasteFlows (acDb ctx)) = Right Nothing
    | otherwise = Just . asWaste <$> declaredHere ctx sup
  where
    asWaste flow =
        WasteFlow
            { wfId = tfId flow
            , wfName = tfName flow
            , wfUnitId = tfUnitId flow
            , wfSynonyms = tfSynonyms flow
            , wfCAS = tfCAS flow
            , wfSubstanceId = tfSubstanceId flow
            }

{- | The provider's product flow, its unit a row of the edited database.

The edited database's own row wins when it has one; a dependency's flow has its
unit remapped into the edited database's table, because the link carries the
flow's unit name and would otherwise read it out of the wrong one.
-}
declaredHere :: AuthorContext -> Supplier -> Either Text TechnosphereFlow
declaredHere ctx sup = case (M.lookup flowId (dbTechFlows (acDb ctx)), supHome sup) of
    (Just local, _) -> Right local
    (Nothing, OwnDatabase) -> Left undeclaredProduct
    (Nothing, Dependency Nothing) -> Left undeclaredProduct
    (Nothing, Dependency (Just (flow, flowUnit))) -> case lookupUnit ctx flowUnit of
        Nothing ->
            Left
                ( "the product \""
                    <> tfName flow
                    <> "\" of this supplier is stated in \""
                    <> flowUnit
                    <> "\", a unit this database does not have"
                )
        Just (unitRef, _) -> Right flow{tfUnitId = unitRef}
  where
    flowId = prProduct (supKey sup)

undeclaredProduct :: Text
undeclaredProduct = "the database declaring this supplier does not declare its product flow"

{- | Whether two unit names denote the same unit, spelling aside.

Two databases keep two unit tables, so one unit can be written @kg@ in one and
@kilogram@ in the other. What decides is the factor between them, not the
string.
-}
sameUnit :: UnitConfig -> Text -> Text -> Bool
sameUnit cfg stated other =
    unitKey cfg stated == unitKey cfg other
        || maybe False (\factor -> abs (factor - 1) < 1e-12) (convertUnit cfg stated other 1)

{- | Judge the unit an exchange to a dependency's supplier is stated in.

A link into a dependency carries the *flow's* unit, not the exchange's
('Database.Loader.findExchangeCrossDBLink' reads it off the flow), and
'Matrix.depDemandsToVector' then converts the raw amount from that unit. So an
exchange stated in anything else enters the matrix as a number in the wrong
unit – two tonnes of a product recorded in kilograms would be demanded as two
kilograms – where the same exchange to a local supplier is converted. Refuse
and name the unit to restate in, exactly as a biosphere amount is.
-}
dependencyUnitError :: AuthorContext -> Supplier -> Text -> Maybe Text
dependencyUnitError ctx sup stated = case supHome sup of
    OwnDatabase -> Nothing
    Dependency Nothing -> Nothing
    Dependency (Just (_, flowUnit))
        | T.null flowUnit -> Nothing
        | sameUnit (acUnitConfig ctx) stated flowUnit -> Nothing
        | otherwise ->
            Just
                ( "this supplier's product is recorded in \""
                    <> flowUnit
                    <> "\" but the exchange states \""
                    <> stated
                    <> "\"; an amount to a supplier in another database is not "
                    <> "converted, so restate it in \""
                    <> flowUnit
                    <> "\""
                )

{- | Resolve a process id string the same two ways the rest of the engine
does: the canonical @activityUUID_productUUID@ pair, or a bare activity UUID
when that activity has a single product.
-}
resolveProcess :: Database -> Text -> Maybe ProcessId
resolveProcess db queryText = case parseProcessRef queryText of
    Just ref -> M.lookup (prActivity ref, prProduct ref) (dbProcessIdLookup db)
    Nothing -> UUID.fromText queryText >>= findProcessIdByActivityUUID db

refUnitOf :: Database -> Activity -> (Exchange -> Bool) -> Text
refUnitOf db act keep = case filter keep (nonPlainExchanges act) of
    (ex : _) -> getUnitNameForExchange (dbUnits db) ex
    [] -> ""

{- | Every biosphere flow the edited database or a dependency declares under
this name and compartment, as 'findBioFlow' finds each.

Matched on the flow's own name, case and spacing aside, and never on a
synonym: an author writing a name in words means the flow that name belongs
to, while a synonym match would attach the exchange to a flow they never
wrote. A blank compartment matches nothing, as does a flow whose source
recorded no compartment, since neither says where the exchange happens.

Read from 'dbBioFlows' rather than from the name index a loaded database
carries, because that index is a runtime attachment a rebuild drops: replaying
a journal against a database that has lost it would resolve a name differently
than the write that recorded it did.
-}
findBioFlowsByName :: AuthorContext -> Text -> Compartment -> [FoundBioFlow]
findBioFlowsByName ctx name comp = case matchesIn InEditedDatabase (acDb ctx) of
    [] -> concatMap (matchesIn InDependency) (acDeps ctx)
    found -> found
  where
    wantedName = foldName name
    wantedCompartment = compartmentKey comp
    matchesIn :: FlowHome -> Database -> [FoundBioFlow]
    matchesIn home db =
        [ foundIn home db flow
        | flow <- M.elems (dbBioFlows db)
        , foldName (bfName flow) == wantedName
        , Just flowComp <- [bfCompartment flow]
        , compartmentKey flowComp == wantedCompartment
        ]

-- | Names, compartments and sub-compartments compare as written, case and spacing aside.
foldName :: Text -> Text
foldName = T.toLower . T.unwords . T.words

compartmentKey :: Compartment -> (Medium, Text)
compartmentKey comp = (compartmentName comp, foldName (fromMaybe "" (compartmentSub comp)))

renderCompartment :: Compartment -> Text
renderCompartment comp = mediumText (compartmentName comp) <> maybe "" ("/" <>) (compartmentSub comp)

-- | Find a biosphere flow by its identifier, and where it lives.
findBioFlow :: AuthorContext -> UUID -> Maybe FoundBioFlow
findBioFlow ctx flowId =
    case mapMaybe look (zip (InEditedDatabase : repeat InDependency) (acDb ctx : acDeps ctx)) of
        [] -> Nothing
        (found : _) -> Just found
  where
    look :: (FlowHome, Database) -> Maybe FoundBioFlow
    look (home, db) = foundIn home db <$> M.lookup flowId (dbBioFlows db)

-- | A biosphere flow an author names, the name of the unit it is recorded in, and where it lives.
data FoundBioFlow = FoundBioFlow
    { fbFlow :: BiosphereFlow
    , fbUnit :: Text
    , fbHome :: FlowHome
    }

{- | Whether a flow lives in the database being written or only in a
dependency, which obliges it to be copied in.
-}
data FlowHome = InEditedDatabase | InDependency

foundIn :: FlowHome -> Database -> BiosphereFlow -> FoundBioFlow
foundIn home db flow = FoundBioFlow{fbFlow = flow, fbUnit = unitNameOf (dbUnits db) (bfUnitId flow), fbHome = home}

{- | Resolve a unit the author names to the identifier an exchange carries,
plus the canonical name of that unit. Names and symbols both resolve, so
@kilogram@ and @kg@ reach the same row; a name wins over a symbol when a
database happens to use one string for both.
-}

{- | Why the unit an author named could not be resolved, in the reader's terms.

'lookupUnit' answers 'Nothing' for two different reasons, and calling both
"unknown" hides the one that can be acted on: a spelling the unit table cannot
settle has candidates, and naming them is the whole point of refusing it.
-}
unitRefusal :: AuthorContext -> Text -> Text
unitRefusal ctx stated = case readUnit (acUnitConfig ctx) stated of
    ReadAmbiguous a b rest -> couldBe (a : b : rest)
    ReadExact _ -> unrecorded
    ReadRespelt _ _ -> unrecorded
    ReadUnknown -> "unknown unit " <> quoted stated
  where
    -- The table knows the unit, so what is missing is a row of this database.
    unrecorded :: Text
    unrecorded = case map snd (unitsMeant ctx stated) of
        names@(_ : _ : _) -> couldBe names
        _ -> "this database records no unit " <> quoted stated <> " nor one equal to it"

    couldBe :: [Text] -> Text
    couldBe names = "unit " <> quoted stated <> " could be " <> T.intercalate " or " (map quoted names)

    quoted :: Text -> Text
    quoted u = "\"" <> u <> "\""

lookupUnit :: AuthorContext -> Text -> Maybe (UUID, Text)
lookupUnit ctx stated = case unitsMeant ctx stated of
    [found] -> Just found
    _ -> Nothing

{- | The units of this database a spelling names: the one filed under that
spelling, or else every one it equals at factor 1.

The second half is what lets an author write @L@ against a database that
records @l@, or @kg⋅km@ against one that records @kgkm@: the table holds each
spelling as a row of its own, so the spellings no longer meet on a key, but
they are one unit and nothing needs converting. Two units of the database
answering that way are two answers, and 'unitRefusal' names them.
-}
unitsMeant :: AuthorContext -> Text -> [(UUID, Text)]
unitsMeant ctx stated =
    maybe (nub [unit | (key, unit) <- M.toList index, sameUnit cfg stated key]) pure (M.lookup (unitKey cfg stated) index)
  where
    cfg :: UnitConfig
    cfg = acUnitConfig ctx

    index :: M.Map Text (UUID, Text)
    index = unitIndex cfg (dbUnits (acDb ctx))

unitIndex :: UnitConfig -> UnitDB -> M.Map Text (UUID, Text)
unitIndex cfg units =
    M.fromList
        [ (unitKey cfg key, (unitId u, unitName u))
        | u <- M.elems units
        , key <- [unitSymbol u, unitName u]
        , not (T.null (T.strip key))
        ]

{- | The context with a row for each stated unit that the unit table knows and
the edited database records under none of its spellings.

A database records only the units its files used: one read from EcoSpold 1
whose amounts are all in kilograms has no row for a tonne, and a product
stated per tonne would be refused although nothing about it is unclear. The
row is minted from the table's spelling, so a replay of the journal mints the
same one. The units are taken in the order stated, and each is looked up in
the rows the ones before it added: a batch writing @t@ and then @tonne@ adds
one row, the first, and the second finds it. A spelling the table cannot
settle, or one two rows of the database answer, adds nothing, and its line is
refused as before, naming why.
-}
withStatedUnits :: [Text] -> AuthorContext -> AuthorContext
withStatedUnits stated given = foldl' record given stated
  where
    cfg :: UnitConfig
    cfg = acUnitConfig given

    record :: AuthorContext -> Text -> AuthorContext
    record ctx unit
        | isKnownUnit cfg unit && null (unitsMeant ctx unit) =
            let minted = mintedUnit (unitKey cfg unit)
                db = acDb ctx
             in ctx{acDb = db{dbUnits = M.insert (unitId minted) minted (dbUnits db)}}
        | otherwise = ctx

{- | The identity of a product of an authored activity, its unit resolved to the
row named @label@.

Each spelling of that unit, in the table or among the database's rows, mints
an identity the product may already have: a recorded one when it is among
them, else one the database already holds, so a process restated under
another spelling of its unit is the process already there, else the one the
row's own name mints.
-}
identityOf :: AuthorContext -> AuthoredActivity -> Maybe (NonEmpty ProcessRef) -> AuthoredProduct -> Text -> ProcessRef
identityOf ctx a recorded p label =
    fromMaybe (keyFor label) (find (`elem` possible) (maybe [] toList recorded) <|> find held possible)
  where
    cfg :: UnitConfig
    cfg = acUnitConfig ctx

    keyFor :: Text -> ProcessRef
    keyFor unit = ProcessRef (authoredActivityUUID (aaName a) (aaLocation a)) (authoredProductUUID (apName p) unit)

    possible :: [ProcessRef]
    possible = map keyFor (nub (label : filter (sameUnit cfg label) spellings))

    spellings :: [Text]
    spellings = M.keys (ucUnits cfg) <> [key | u <- M.elems (dbUnits (acDb ctx)), key <- [unitName u, unitSymbol u], not (T.null (T.strip key))]

    held :: ProcessRef -> Bool
    held key = M.member (productKey key) (dbProcessIdLookup (acDb ctx))

-- | A unit row an author's statement brings in, keyed on the table's spelling of it.
mintedUnit :: Text -> Unit
mintedUnit spelling =
    Unit{unitId = mintAuthored ["unit", spelling], unitName = spelling, unitSymbol = spelling, unitComment = ""}

-- | Every unit a stated activity names: its products', then its lines'.
unitsStated :: AuthoredActivity -> [Text]
unitsStated a = map apUnit (toList (productsOf (aaProducts a))) <> mapMaybe (unitOfLine . alExchange) (aaExchanges a)

-- | Every unit the lines a batch of edits adds name, in order.
unitsAdded :: [ExchangeEdit] -> [Text]
unitsAdded edits = [unit | AddExchange line _ <- edits, Just unit <- [unitOfLine line]]

unitOfLine :: AuthoredExchange -> Maybe Text
unitOfLine = \case
    AuthoredTechInput{atiUnit = unit} -> unit
    AuthoredBio{abUnit = unit} -> unit
    AuthoredWasteOutput{awUnit = unit} -> unit

unitNameOf :: UnitDB -> UUID -> Text
unitNameOf units uid = maybe "" unitName (M.lookup uid units)

mapLeft :: (a -> b) -> Either a c -> Either b c
mapLeft f = either (Left . f) Right
