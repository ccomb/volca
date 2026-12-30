{-# LANGUAGE OverloadedStrings #-}

{- | The processes of a database as they were written.

A whole process of several products is kept with the amounts of all its
products together. The process of each product is computed from it by
'dividedProcesses' and by nothing else, so that an amount corrected on the
whole cannot stay as it was on one of its products. What rebuilds a database
takes a 'Written', and has to say what it does of the whole processes.
-}
module Database.Block (
    Written (..),
    writtenOf,
    rowsOf,
    Row (..),
    rowProducts,
    rowActivity,
    rowActivityId,
    rowText,
    mapRow,
    resolveRow,
    processesAlone,
    blockProducts,
    writtenRows,
    undividable,
    dividedProcesses,
    partOfWhole,
    productKey,
    productName,
    productsNamed,
    processName,
    listed,
    listedWith,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.Indexing (groupInOrder)
import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V

import Database.Allocation (Allocating (..), allocate, describePropertyRefusal, piecesByKey, productProperty, propertyKeyRefusals)
import Database.Loader (getReferenceProductUUID)
import Types
import UnitConversion (UnitConfig, convertUnit)

-- | What a database is rebuilt from.
data Written = Written
    { wrProcesses :: !(M.Map (UUID, UUID) Activity)
    -- ^ The processes no whole process makes.
    , wrBlocks :: !(M.Map UUID Block)
    }

writtenOf :: Database -> Written
writtenOf db =
    Written
        { wrProcesses = M.filterWithKey (\(activity, _) _ -> M.notMember activity (dbBlocks db)) rows
        , wrBlocks = dbBlocks db
        }
  where
    rows :: M.Map (UUID, UUID) Activity
    rows = M.fromList (zip (V.toList (dbProcessIdTable db)) (V.toList (dbActivities db)))

processesAlone :: M.Map (UUID, UUID) Activity -> Written
processesAlone processes = Written{wrProcesses = processes, wrBlocks = M.empty}

-- | What one statement writes, and what one identifier names: the process of one product, or a whole process.
data Row
    = ProcessRow !ProcessRef !Activity
    | WholeRow !UUID !Block

rowProducts :: Row -> [ProcessRef]
rowProducts row = case row of
    ProcessRow ref _ -> [ref]
    WholeRow activity block -> blockProducts activity block

rowActivity :: Row -> Activity
rowActivity row = case row of
    ProcessRow _ act -> act
    WholeRow _ block -> blWhole block

rowActivityId :: Row -> UUID
rowActivityId row = case row of
    ProcessRow ref _ -> prActivity ref
    WholeRow activity _ -> activity

-- | The identifier a journal records: the bare one of its activity for a whole process.
rowText :: Row -> Text
rowText row = case row of
    ProcessRow ref _ -> processRefText ref
    WholeRow activity _ -> UUID.toText activity

-- | Every process as written, a whole process once and none of its products.
rowsOf :: Written -> [Row]
rowsOf written =
    [ProcessRow ProcessRef{prActivity = activity, prProduct = product'} act | ((activity, product'), act) <- M.toList (wrProcesses written)]
        <> map (uncurry WholeRow) (M.toList (wrBlocks written))

mapRow :: (Activity -> Activity) -> Row -> Row
mapRow change row = case row of
    ProcessRow ref act -> ProcessRow ref (change act)
    WholeRow activity block -> WholeRow activity block{blWhole = change (blWhole block)}

{- | What a process identifier names: the process of one product, or by its bare
activity identifier a whole process, which has no product of its own to name it by.
-}
resolveRow :: Database -> Text -> Maybe Row
resolveRow db query = case parseProcessRef query of
    Just ref -> processRow =<< M.lookup (productKey ref) (dbProcessIdLookup db)
    Nothing -> UUID.fromText query >>= named
  where
    named :: UUID -> Maybe Row
    named activity = case M.lookup activity (dbBlocks db) of
        Just block -> Just (WholeRow activity block)
        Nothing -> processRow =<< findProcessIdByActivityUUID db activity

    processRow :: ProcessId -> Maybe Row
    processRow pid = ProcessRow <$> processIdToRef db pid <*> getActivity db pid

-- | The products of a whole process, in the order written.
blockProducts :: UUID -> Block -> [ProcessRef]
blockProducts activity block = [ProcessRef{prActivity = activity, prProduct = exchangeFlowId row} | row <- productRows block]

productRows :: Block -> [Exchange]
productRows = filter exchangeIsProductOutput . nonPlainExchanges . blWhole

{- | Every key the rebuilt database holds, a product of a whole process
standing for the whole: what a link is checked against before the division.
-}
writtenRows :: Written -> M.Map (UUID, UUID) Activity
writtenRows written =
    M.union (wrProcesses written) $
        M.fromList
            [ (productKey ref, blWhole block)
            | (activity, block) <- M.toList (wrBlocks written)
            , ref <- blockProducts activity block
            ]

{- | Every reason a whole process cannot be shared between its products, none
when it can. How many products it has is 'dividedProcesses' to check.
-}
undividable :: UnitConfig -> UnitDB -> TechFlowDB -> Block -> [Text]
undividable unitConfig unitDB flows block = case lacking of
    [] -> beyond
    reasons@(_ : _) -> reasons
  where
    products :: [Exchange]
    products = productRows block

    named :: Exchange -> Text
    named = productName flows . exchangeFlowId

    lacking :: [Text]
    lacking = case blKey block of
        ByShares -> [named p <> " has no share" | p <- products, isNothing (exchangeDeclaredShare p)] <> amountless
        By Price ->
            [named p <> " has no price" | p <- products, isNothing (epPrice (exchangeProperties p))]
                <> ["the price of " <> named p <> " is below 0" | p <- products, Just price <- [statedPrice p], saAmount price < 0]
                <> incomparable
                <> amountless
        By DryMass -> [named p <> " has no dry mass" | p <- products, isNothing (epDryMass (exchangeProperties p))] <> notInMass DryMass epDryMass <> weightless DryMass
        By WetMass ->
            [ named p <> " is in " <> unitOf p <> ", which is not a mass, and has no wet mass"
            | p <- products
            , isNothing (epWetMass (exchangeProperties p))
            , not (isMass (unitOf p))
            ]
                <> notInMass WetMass epWetMass
                <> weightless WetMass

    unitOf :: Exchange -> Text
    unitOf = getUnitNameForExchange unitDB

    isMass :: Text -> Bool
    isMass unit = isJust (convertUnit unitConfig unit "kg" 1)

    notInMass :: AllocationProperty -> (ExchangeProperties -> Maybe StatedAmount) -> [Text]
    notInMass prop stated =
        [ "the " <> propertyName prop <> " of " <> named p <> " is in " <> saUnit mass <> ", which is not a mass"
        | p <- products
        , Just mass <- [stated (exchangeProperties p)]
        , not (isMass (saUnit mass))
        ]

    -- The division leaves such a product out, or counts a run of the whole as one unit of it.
    amountless :: [Text]
    amountless = [named p <> " has an amount of 0" | p <- products, exchangeAmount p == 0]

    weightless :: AllocationProperty -> [Text]
    weightless prop =
        [ named p <> (if weight == 0 then " weighs 0 kg" else " weighs less than 0 kg")
        | p <- products
        , Just weight <- [saAmount <$> productProperty prop unitDB p]
        , weight <= 0
        ]

    incomparable :: [Text]
    incomparable =
        ["the prices are in " <> T.intercalate " and " currencies | length currencies > 1]
            <> ["every price is 0" | all ((== Just 0) . fmap saAmount . statedPrice) products]

    currencies :: [Text]
    currencies = nubOrd [saUnit price | Just price <- map statedPrice products]

    statedPrice :: Exchange -> Maybe StatedAmount
    statedPrice p = case epPrice (exchangeProperties p) of
        Just (StatedPrice price) -> Just price
        Just (DeducedFromShare _) -> Nothing
        Nothing -> Nothing

    beyond :: [Text]
    beyond = case blKey block of
        ByShares -> []
        By prop -> [describePropertyRefusal prop refusal | (_, refusal) <- propertyKeyRefusals (sharedBy unitConfig unitDB block) [blWhole block]]

productName :: TechFlowDB -> UUID -> Text
productName flows product' = maybe (UUID.toText product') tfName (M.lookup product' flows)

-- | Products a message offers to choose from, each with the identifier of its process.
productsNamed :: TechFlowDB -> [ProcessRef] -> Text
productsNamed flows products = T.intercalate ", " [productName flows (prProduct ref) <> " (" <> processRefText ref <> ")" | ref <- products]

sharedBy :: UnitConfig -> UnitDB -> Block -> Allocating
sharedBy unitConfig unitDB block = Allocating{alKey = key, alUnitConfig = unitConfig, alUnitDB = unitDB}
  where
    key :: AllocationKey
    key = case blKey block of
        ByShares -> Declared
        By prop -> ByProperty prop

{- | The processes a database computes with: those written alone, and one per
product of each whole process. Refused, with every reason at once, when a whole
process cannot be divided or does not stand alone under its activity.
-}
dividedProcesses :: UnitConfig -> UnitDB -> TechFlowDB -> Written -> Either Text (M.Map (UUID, UUID) Activity)
dividedProcesses unitConfig unitDB flows written = case beside <> refused of
    [] -> M.union (wrProcesses written) <$> piecesByKey (concat pieces)
    reasons@(_ : _) -> Left (T.intercalate "; " reasons)
  where
    refused :: [Text]
    pieces :: [[((UUID, UUID), Activity)]]
    (refused, pieces) = partitionEithers (map piecesOf (M.toList (wrBlocks written)))

    beside :: [Text]
    beside = M.elems (M.intersectionWith besideOne (wrBlocks written) (groupInOrder (M.keys (wrProcesses written))))

    besideOne :: Block -> NonEmpty UUID -> Text
    besideOne block alone =
        wholeProcessName block <> " is a whole process: " <> listed (map (productName flows) (NE.toList alone)) <> case alone of
            _ :| [] -> " cannot have a process of its own beside it"
            _ :| _ : _ -> " cannot have a process of their own beside it"

    piecesOf :: (UUID, Block) -> Either Text [((UUID, UUID), Activity)]
    piecesOf (activity, block) = case productRows block of
        [] -> Left (wholeProcessName block <> " is a whole process that makes no product" <> atLeastTwo)
        [only] -> Left (wholeProcessName block <> " is a whole process that makes " <> productName flows (exchangeFlowId only) <> " alone" <> atLeastTwo)
        _ : _ : _ -> case undividable unitConfig unitDB flows block of
            reasons@(_ : _) -> Left (wholeProcessName block <> " cannot be shared by " <> blockKeyText (blKey block) <> ": " <> T.intercalate "; " reasons)
            []
                -- 'allocate' hands back whole what it cannot divide: a reason 'undividable' missed would lose the coproducts.
                | S.fromList (map fst divisions) == S.fromList (map productKey (blockProducts activity block)) -> Right divisions
                | otherwise -> Left (wholeProcessName block <> " cannot be divided into one process for each of its products")
      where
        divisions :: [((UUID, UUID), Activity)]
        divisions = [((activity, getReferenceProductUUID piece), piece) | piece <- NE.toList (divided block)]

    atLeastTwo :: Text
    atLeastTwo = ": it takes two products or more to share one"

    divided :: Block -> NonEmpty Activity
    divided block = allocate (sharedBy unitConfig unitDB block) $ case blKey block of
        ByShares -> blWhole block
        By _ -> withoutShares (blWhole block)

    -- 'allocate' holds a product declared at 0 % there under any key, where the key alone decides here.
    withoutShares :: Activity -> Activity
    withoutShares act = act{activityLines = packExchanges (map unshared (exchanges act))}

    unshared :: Exchange -> Exchange
    unshared ex = case ex of
        TechnosphereExchange{} -> ex{techShare = Nothing}
        BiosphereExchange{} -> ex
        WasteExchange{} -> ex

{- | One refusal for each whole process that loses some of its products, not all,
when these processes are deleted.
-}
partOfWhole :: TechFlowDB -> Written -> S.Set (UUID, UUID) -> [Text]
partOfWhole flows written deleted =
    [ activityName (blWhole block) <> " makes " <> listed (map (productName flows . snd) keys) <> ": delete " <> allOf keys <> ", or change its products."
    | (activity, block) <- M.toList (wrBlocks written)
    , let keys = map productKey (blockProducts activity block)
    , any (`S.member` deleted) keys
    , not (all (`S.member` deleted) keys)
    ]
  where
    allOf :: [(UUID, UUID)] -> Text
    allOf keys = case length keys of
        2 -> "both"
        3 -> "the three"
        count -> "the " <> T.pack (show count)

-- | A process's key in a 'Written', which the loaders' builders share.
productKey :: ProcessRef -> (UUID, UUID)
productKey ref = (prActivity ref, prProduct ref)

-- | Names as a sentence lists them: "white sugar, molasses and dried pulp".
listed :: [Text] -> Text
listed = listedWith "and"

-- | The same, this word before the last name.
listedWith :: Text -> [Text] -> Text
listedWith word names = case unsnoc names of
    Nothing -> ""
    Just ([], only) -> only
    Just (others@(_ : _), final) -> T.intercalate ", " others <> " " <> word <> " " <> final

wholeProcessName :: Block -> Text
wholeProcessName = processName . blWhole

-- | A process as a person reads it, its name and its place.
processName :: Activity -> Text
processName act = activityName act <> " (" <> activityLocation act <> ")"
