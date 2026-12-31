{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Who supplies each input of a database being exported, for the formats
that name a supplier rather than point at it.

EcoSpold 2 and an openLCA package write the supplier's identifier, which any
reader resolves. SimaPro CSV and a Brightway workbook name a product, with the
supplier's activity and location beside it; ILCD names a product and a
location only. EcoSpold 1 points at a supplier of its own file by number, and
names a product and a location for a reader that holds one dataset alone. What
they name has to be worked out: from the database's own links, and from the
links the engine made into the databases it depends on, which are kept beside
the database ('dbCrossDBLinks') rather than on its exchanges.
-}
module Database.ExportSupplier (
    Elsewhere (..),
    Dependencies (..),
    noDependencies,
    dependenciesOf,
    Maker (..),
    makerOf,
    producerOf,
    suppliedSign,
    takesIn,
    buys,
    inDependency,
    madeAt,
    Reader (..),
    Suppliers (..),
    keyGroups,
    productName,
    namedProducts,
    boughtShared,
    clashing,
    unnamedWarnings,
) where

import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.ExportNote (ExportNote, NoteLevel (..), itemized)

import Data.Indexing (groupInOrder)
import Database.Allocation (producerKeyOf, productsMade)
import Database.CrossLinking (IndexedDatabase (..), SupplierEntry (..), findSupplierByActivityProduct, holdersOf, normalizeText)
import OlcaSchema.ProductKey (OpenLcaProduct)
import Types

-- | A supplier in another database, as a writer names it.
data Elsewhere = Elsewhere
    { elDatabase :: !Text
    , elActivity :: !Text
    , elLocation :: !Text
    , elReferenceSign :: !ReferenceSign
    , elTwins :: ![Text]
    {- ^ The other activities of that database making the same product at the
    same place: a format that names a product and a place alone cannot tell
    the supplier from them.
    -}
    , elUnit :: !Text
    -- ^ The unit the supplier makes its product in, empty where it is not known.
    , elNamesakes :: ![Text]
    {- ^ The other products that database makes under the supplier's activity
    name at the same place, the coproducts of an allocated activity among
    them: a format that names an activity and a place alone cannot tell the
    supplier from them.
    -}
    , elOpenLcaProduct :: !(Maybe OpenLcaProduct)
    -- ^ The supplier's product as openLCA identifies it, for a database that came from openLCA.
    }
    deriving (Eq, Show)

-- | The supplier in another database of each input, by consumer and by the input's place among its exchanges.
newtype Dependencies = Dependencies (M.Map (UUID, UUID, Int) Elsewhere)
    deriving (Eq, Show)

-- | What an export of a database alone knows of its dependencies: nothing.
noDependencies :: Dependencies
noDependencies = Dependencies M.empty

{- | The suppliers a database's links into its dependencies name.

An input several suppliers answer, each for a share of it, has no single row to
write in a format that names one supplier per row, so it is refused here rather
than written as one of them. So is a link to a supplier no loaded dependency
holds any more.
-}
dependenciesOf :: M.Map Text IndexedDatabase -> Database -> Either Text Dependencies
dependenciesOf indexed db = do
    named <- traverse elsewhere answered
    case [key | (key, n) <- M.toList (M.fromListWith (+) [(key, 1 :: Int) | (key, _) <- named]), n > 1] of
        [] -> Right (Dependencies (M.fromList named))
        ((act, prod, _) : _) -> Left (refusal act prod "several processes of its dependencies supply it, each a share")
  where
    answered :: [((UUID, UUID, Int), CrossDBLink)]
    answered =
        [ ((cdlConsumerActUUID l, cdlConsumerProdUUID l, aePosition a), l)
        | l <- dbCrossDBLinks db
        , Just a <- [cdlAnswers l]
        ]

    elsewhere :: ((UUID, UUID, Int), CrossDBLink) -> Either Text ((UUID, UUID, Int), Elsewhere)
    elsewhere (key@(act, prod, _), l) =
        case map fst (findSupplierByActivityProduct there supplier) <> M.elems (holdersOf there supplier) of
            (e : _) -> Right (key, Elsewhere source (seActivityName e) (seLocation e) (seRefSign e) (twinsOf e) (seUnit e) (namesakesOf e) (M.lookup (seActivityUUID e, seProductUUID e) (maybe M.empty idbOpenLcaProducts (M.lookup source indexed))))
            [] -> Left (refusal act prod ("its supplier in " <> source <> " is not loaded"))
      where
        source = cdlSourceDatabase l
        supplier = linkSupplier l
        there = maybe [] pure (M.lookup source indexed)
        twinsOf e =
            [ seActivityName t
            | Just idb <- [M.lookup source indexed]
            , t <- M.findWithDefault [] (normalizeText (seProductName e)) (idbByProductName idb)
            , seLocation t == seLocation e
            , seActivityUUID t /= seActivityUUID e
            ]
        namesakesOf e =
            [ seProductName t
            | Just byName <- [M.lookup source namesakes]
            , t <- M.findWithDefault [] (normalizeText (seActivityName e), seLocation e) byName
            , (seActivityUUID t, seProductName t) /= (seActivityUUID e, seProductName e)
            ]

    -- Each source's processes by activity name and place, built only for the sources answering an input.
    namesakes :: M.Map Text (M.Map (Text, Text) [SupplierEntry])
    namesakes =
        M.fromList
            [ (source, M.fromListWith (<>) [((normalizeText (seActivityName t), seLocation t), [t]) | t <- M.elems (idbByActivityProduct idb)])
            | source <- S.toList (S.fromList (map (cdlSourceDatabase . snd) answered))
            , Just idb <- [M.lookup source indexed]
            ]

    refusal :: UUID -> UUID -> Text -> Text
    refusal act prod why =
        "This format names each input's supplier, and cannot for an input of "
            <> maybe (processRefText (ProcessRef act prod)) activityName (getActivity db =<< findProcessId db act prod)
            <> ": "
            <> why
            <> ". EcoSpold 2 and openLCA point at suppliers instead, and can."

-- | Who supplies one input, as far as the export can tell.
data Maker
    = -- | the one activity of the file making the product
      SoleMaker !Activity
    | -- | one of the activities of the file making a product it buys
      OneOfMakers !Activity
    | -- | an activity of a database it depends on
      InDependency !Elsewhere
    | -- | a link to nothing exported, nor to anything its dependencies were found to hold
      Dangling !UUID
    | -- | no link: the reader is left to find a supplier by the product alone
      NoLink

{- | How a format's reader finds the product a row names. EcoSpold 1, ILCD and
Brightway follow the row's flow. SimaPro takes the name, under the key its
reader gives it, for the product, so two products of one name are one to it.
-}
data Reader = FollowsFlows | ReadsNames (Text -> Text)

-- | A database being exported, the databases it depends on, and how the format's reader finds a supplier.
data Suppliers = Suppliers
    { suReader :: Reader
    , suDependencies :: Dependencies
    , suDatabase :: SimpleDatabase
    }

{- | The supplier of the exchange at this place of this consumer. An avoided
product names what it stands in for the same way an input names what it buys,
and a waste names the treatment it is sent to: one of the file, whichever way
the source wrote the waste, or one of a dependency, when the source wrote it
as an output. Applied to a database once, it works out the products several
activities make once.
-}
makerOf :: Suppliers -> (UUID, UUID) -> (Int, Exchange) -> Maker
makerOf Suppliers{suReader = reader, suDependencies = Dependencies deps, suDatabase = db} = \(act, prod) (position, ex) -> case ex of
    TechnosphereExchange{techRole = role, techActivityLinkId = link, techFlowId = flow}
        | buys role
        , Just supplier <- link
        , Just maker <- producerOf db supplier flow ->
            inFile flow maker
        | buys role, Just e <- M.lookup (act, prod, position) deps -> InDependency e
        | buys role, Just supplier <- link -> Dangling supplier
        | otherwise -> NoLink
    BiosphereExchange{} -> NoLink
    WasteExchange{waActivityLinkId = Just supplier, waFlowId = flow}
        | Just maker <- producerOf db supplier flow -> inFile flow maker
    WasteExchange{waIsInput = False}
        | Just e <- M.lookup (act, prod, position) deps -> InDependency e
    WasteExchange{} -> NoLink
  where
    -- The line asks for the product itself, so "asked" adds nothing to "made by several".
    shared :: S.Set UUID
    shared = sharedProducts reader db

    inFile :: UUID -> Activity -> Maker
    inFile flow maker = if S.member flow shared then OneOfMakers maker else SoleMaker maker

-- | Whether a dependency supplies the exchange.
inDependency :: Maker -> Bool
inDependency = \case
    InDependency _ -> True
    SoleMaker _ -> False
    OneOfMakers _ -> False
    Dangling _ -> False
    NoLink -> False

-- | The activity of the file a line linked to this supplier buys this product from.
producerOf :: SimpleDatabase -> UUID -> UUID -> Maybe Activity
producerOf db supplier flow = producerKeyOf (sdbActivities db) (supplier, flow) >>= (`M.lookup` sdbActivities db)

{- | The sign of what the process of the file a line is linked to counts this
product in, as the matrix reads it ('Database.MatrixBuild'): the one its column
is normalised by, or that of the product's own line in a block kept whole.
-}
suppliedSign :: SimpleDatabase -> UUID -> UUID -> Maybe ReferenceSign
suppliedSign db supplier flow = do
    key <- producerKeyOf (sdbActivities db) (supplier, flow)
    maker <- M.lookup key (sdbActivities db)
    if key == (supplier, flow)
        then Just (referenceSignOf (activityNormFactor maker key))
        else listToMaybe [referenceSignOf (exchangeAmount ex) | (made, ex) <- productsMade (snd key) maker, made == flow]

-- | Whether the process of the file a line is linked to counts this flow as one it takes in, not one it gives out.
takesIn :: SimpleDatabase -> UUID -> UUID -> Bool
takesIn db supplier flow = isJust $ do
    key <- producerKeyOf (sdbActivities db) (supplier, flow)
    maker <- M.lookup key (sdbActivities db)
    listToMaybe [() | (made, ex) <- productsMade (snd key) maker, made == flow, exchangeIsInput ex]

-- | The roles that stand for a product some supplier makes.
buys :: TechRole -> Bool
buys = \case
    Input -> True
    AvoidedProduct -> True
    ReferenceProduct -> False
    ReferenceInput -> False
    Coproduct -> False

{- | Where a maker of the file offers its product: the location its reference
states, else its own. It is what a name-linking reader compares an input's
location with.
-}
madeAt :: Activity -> Text
madeAt act =
    fromMaybe (activityLocation act) $
        listToMaybe [code | ex <- nonPlainExchanges act, exchangeIsReference ex, Just code <- [statedCode (exchangeStatedLocation ex)]]

-- | The name of a product, or of the waste a treatment takes as its reference.
productName :: SimpleDatabase -> UUID -> Maybe Text
productName db flow = maybe (wfName <$> M.lookup flow (sdbWasteFlows db)) (Just . tfName) (M.lookup flow (sdbTechFlows db))

-- | What the format's reader tells a product by.
productKey :: Reader -> SimpleDatabase -> UUID -> Either UUID Text
productKey reader db flow = case reader of
    FollowsFlows -> Left flow
    ReadsNames key -> maybe (Left flow) (Right . key) (productName db flow)

{- | The products the file makes under each key its reader tells them by, with
the activities making them.
-}
keyGroups :: Reader -> SimpleDatabase -> [(NE.NonEmpty UUID, S.Set UUID)]
keyGroups reader db = M.elems (M.fromListWith (<>) [(productKey reader db flow, (pure flow, makers)) | (flow, makers) <- M.toList (makersByProduct db)])

{- | The products two or more activities of the file make, as the format's
reader tells them, and some row asks for: the rows naming them have to say
which maker they mean. A product no row asks for keeps its plain name, unless
the reader would take it for another product of the file.
-}
namedProducts :: Reader -> SimpleDatabase -> S.Set UUID
namedProducts reader db = S.intersection (sharedProducts reader db) (S.union asked confused)
  where
    asked :: S.Set UUID
    asked =
        S.fromList $
            [ exchangeFlowId ex
            | activity <- M.elems (sdbActivities db)
            , ex <- nonPlainExchanges activity
            , asks ex
            ]

    -- A waste asks for the treatment it is sent to as a bought product asks for its maker.
    asks :: Exchange -> Bool
    asks = \case
        TechnosphereExchange{techRole = role} -> buys role
        WasteExchange{waActivityLinkId = link} -> isJust link
        BiosphereExchange{} -> False

    confused :: S.Set UUID
    confused = S.fromList [flow | (flows, _) <- keyGroups reader db, NE.length flows > 1, flow <- NE.toList flows]

{- | The products made under a key the format's reader tells them by, when two
or more activities of the file make products under that key.
-}
sharedProducts :: Reader -> SimpleDatabase -> S.Set UUID
sharedProducts reader db = S.fromList [flow | (flows, makers) <- keyGroups reader db, S.size makers > 1, flow <- NE.toList flows]

makersByProduct :: SimpleDatabase -> M.Map UUID (S.Set UUID)
makersByProduct db =
    M.fromListWith
        S.union
        [ (exchangeFlowId ex, S.singleton act)
        | ((act, prod), activity) <- M.toList (sdbActivities db)
        , (_, ex) <- productsMade prod activity
        ]

{- | The products named by their maker, the products of one key together, with
their makers. A format that tells makers apart by what it can write of them has
to find something different to write for each.
-}
boughtShared :: Reader -> SimpleDatabase -> [(NE.NonEmpty UUID, NE.NonEmpty Activity)]
boughtShared reader db =
    [ (flows, makers)
    | (flows, _) <- keyGroups reader db
    , any (`S.member` named) flows
    , Just makers <- [NE.nonEmpty (concatMap (\f -> foldMap NE.toList (M.lookup f makersOf)) flows)]
    ]
  where
    named :: S.Set UUID
    named = namedProducts reader db

    makersOf :: M.Map UUID (NE.NonEmpty Activity)
    makersOf = groupInOrder [(p, a) | ((_, p), a) <- M.toList (sdbActivities db)]

-- | The makers that write the same thing under a key, in groups of two or more.
clashing :: (Ord k) => (Activity -> k) -> NE.NonEmpty Activity -> [NE.NonEmpty Activity]
clashing key makers = filter ((> 1) . NE.length) (NE.groupAllWith key (NE.toList makers))

{- | What a format naming suppliers says of the rows it could name none for:
inputs linked to a supplier nothing loaded holds, inputs of a shared product
linked to no maker, which no longer meet a product row named by its maker, and
wastes sent to a treatment it cannot name.
-}
unnamedWarnings :: Suppliers -> [ExportNote]
unnamedWarnings suppliers@Suppliers{suReader = reader, suDatabase = db} =
    [ itemized Changed (T.pack (show (length dangling)) <> " inputs link to a supplier neither the database nor its dependencies hold, so a re-import looks for one by the product alone:") dangling
    | not (null dangling)
    ]
        <> [ itemized Changed (T.pack (show (length unlinked)) <> " inputs consume a product several processes make and link to none of them, so a re-import links them to none:") unlinked
           | not (null unlinked)
           ]
        <> [ itemized Changed (T.pack (show (length unsent)) <> " wastes are sent to a treatment the file does not hold and the export cannot name, so a re-import looks for one by the waste alone:") unsent
           | not (null unsent)
           ]
  where
    inputs :: [(Text, Maker, UUID)]
    inputs =
        [ (activityName act <> " · " <> maybe "?" tfName (M.lookup (techFlowId ex) (sdbTechFlows db)), maker key (i, ex), techFlowId ex)
        | (key, act) <- M.toList (sdbActivities db)
        , (i, ex@TechnosphereExchange{techRole = Input}) <- zip [0 ..] (exchanges act)
        ]

    maker :: (UUID, UUID) -> (Int, Exchange) -> Maker
    maker = makerOf suppliers

    shared :: S.Set UUID
    shared = sharedProducts reader db

    dangling, unlinked, unsent :: [Text]
    dangling = [line | (line, Dangling _, _) <- inputs]
    unlinked = [line | (line, NoLink, flow) <- inputs, S.member flow shared]
    -- A waste naming a treatment the file and its dependencies answer for is written with it.
    unsent =
        [ activityName act <> " · " <> maybe "?" wfName (M.lookup (waFlowId ex) (sdbWasteFlows db))
        | (key, act) <- M.toList (sdbActivities db)
        , (i, ex@WasteExchange{waActivityLinkId = Just _}) <- zip [0 ..] (exchanges act)
        , NoLink <- [maker key (i, ex)]
        ]
