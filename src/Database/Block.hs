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
    processesAlone,
    blockProducts,
    writtenRows,
    undividable,
    dividedProcesses,
    wholeProcessName,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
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
            [ ((prActivity ref, prProduct ref), blWhole block)
            | (activity, block) <- M.toList (wrBlocks written)
            , ref <- blockProducts activity block
            ]

{- | Every reason a whole process cannot be shared between its products, none
when it can.
-}
undividable :: UnitConfig -> UnitDB -> TechFlowDB -> Block -> [Text]
undividable unitConfig unitDB flows block = case lacking of
    [] -> beyond
    listed@(_ : _) -> listed
  where
    products :: [Exchange]
    products = productRows block

    named :: Exchange -> Text
    named = productName flows . exchangeFlowId

    lacking :: [Text]
    lacking = case blKey block of
        ByShares -> [named p <> " has no share" | p <- products, isNothing (exchangeDeclaredShare p)] <> amountless
        By Price -> [named p <> " has no price" | p <- products, isNothing (epPrice (exchangeProperties p))] <> incomparable <> amountless
        By DryMass -> [named p <> " has no dry mass" | p <- products, isNothing (epDryMass (exchangeProperties p))] <> weightless DryMass
        By WetMass ->
            [ named p <> " is in " <> unitOf p <> ", which is not a mass, and has no wet mass"
            | p <- products
            , isNothing (epWetMass (exchangeProperties p))
            , isNothing (convertUnit unitConfig (unitOf p) "kg" 1)
            ]
                <> weightless WetMass

    unitOf :: Exchange -> Text
    unitOf = getUnitNameForExchange unitDB

    -- The division leaves such a product out, or counts a run of the whole as one unit of it.
    amountless :: [Text]
    amountless = [named p <> " has an amount of 0" | p <- products, exchangeAmount p == 0]

    weightless :: AllocationProperty -> [Text]
    weightless prop = [named p <> " weighs 0 kg" | p <- products, (saAmount <$> productProperty prop unitDB p) == Just 0]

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
dividedProcesses unitConfig unitDB flows written = case beside <> concatMap refusals (M.elems (wrBlocks written)) of
    [] -> M.union (wrProcesses written) <$> piecesByKey (concatMap pieces (M.toList (wrBlocks written)))
    reasons@(_ : _) -> Left (T.intercalate "; " reasons)
  where
    beside :: [Text]
    beside =
        [ wholeProcessName block <> " is a whole process: no other process of the same activity can stand beside it, and one makes " <> productName flows product'
        | (activity, product') <- M.keys (wrProcesses written)
        , Just block <- [M.lookup activity (wrBlocks written)]
        ]

    refusals :: Block -> [Text]
    refusals block = case productRows block of
        [] -> [wholeProcessName block <> " is a whole process that makes no product" <> atLeastTwo]
        [only] -> [wholeProcessName block <> " is a whole process that makes " <> productName flows (exchangeFlowId only) <> " alone" <> atLeastTwo]
        _ : _ : _ -> [wholeProcessName block <> " cannot be shared by " <> keyName (blKey block) <> ": " <> T.intercalate "; " reasons | reasons@(_ : _) <- [undividable unitConfig unitDB flows block]]

    atLeastTwo :: Text
    atLeastTwo = ": it takes two products or more to share one"

    pieces :: (UUID, Block) -> [((UUID, UUID), Activity)]
    pieces (activity, block) = [((activity, getReferenceProductUUID piece), piece) | piece <- NE.toList (divided block)]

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

-- | A whole process as a person reads it, its name and its place.
wholeProcessName :: Block -> Text
wholeProcessName block = activityName (blWhole block) <> " (" <> activityLocation (blWhole block) <> ")"

keyName :: BlockKey -> Text
keyName key = case key of
    ByShares -> "shares"
    By prop -> propertyName prop
