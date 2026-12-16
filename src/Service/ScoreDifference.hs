{-# LANGUAGE LambdaCase #-}

{- | Why two processes' scores differ, line by line, for one impact category.

The gap between two scores is split onto the lines the two processes pair. A
line drawn in one unit on both sides splits at the midpoint: with amounts
@q0@, @q1@, contributions @c0@, @c1@ and weights @w = c / q@, its amount part
is @(q1 - q0)(w0 + w1)/2@ and its supplier part @(q0 + q1)/2 (w1 - w0)@. The
two add up to @c1 - c0@ exactly, and both change sign when the sides swap.
Everything here is pure: the route reads the lines and their contributions,
this says what they make of the gap.
-}
module Service.ScoreDifference (
    -- * The two sides
    ProcessAt (..),
    SideLines (..),
    Drawn (..),
    LinkOnlyLine (..),
    Side (..),

    -- * The parts of the gap
    Part (..),
    LineName (..),
    PartBody (..),
    Split (..),
    Core,
    Measures (..),
    Weighing (..),
    Opening (..),
    UnsplitReason (..),
    core,
    coreUnit,
    coreAmounts,
    coreContributions,
    amountPart,
    supplierPart,
    explain,
    partDelta,

    -- * The summary
    Ends (..),
    Summary (..),
    Others (..),
    summarise,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, unless)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.List as L
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)

import API.Types (LineMatch, LineRole (..))
import Service.Compare (Cascade (..), LineGroup (..), Sides (..), pairLines)
import Types (Compartment)

-- | A process of a loaded database.
data ProcessAt = ProcessAt {paDatabase :: !Text, paProcessId :: !Text}
    deriving (Eq, Ord, Show)

{- | One side, one method, its amounts and contributions per one unit of the
base's reference product. A position 'slContributionAt' does not hold adds
nothing, as a line whose supplier no loaded database holds.
-}
data SideLines = SideLines
    { slGroups :: [LineGroup]
    , slContributionAt :: M.Map Int Double
    , slSupplierAt :: M.Map Int Drawn
    -- ^ The supplier a technosphere line draws on
    , slFactorAt :: M.Map Int Double
    -- ^ What one unit of an emission line adds to the score, as the method weighs it
    , slLinkOnly :: M.Map ProcessAt LinkOnlyLine
    , slPerUnit :: Double
    {- ^ The reference sign over the normalization of the level's process; the
    other side's is already times the scale.
    -}
    }

{- | A link to another database that answers no line of the process. Two
sides pair such links by their supplier, the same on both, so none opens onto
a pair of suppliers and its conversion is not read.
-}
data LinkOnlyLine = LinkOnlyLine {llName :: Text, llUnit :: Text, llStored :: Double, llContribution :: Double}
    deriving (Eq, Show)

{- | A supplier a line draws on, and its conversion: what one unit of the line
is worth in the supplier's score per one unit of its reference product.
-}
data Drawn = Drawn {dnSupplier :: ProcessAt, dnConversion :: Double}
    deriving (Eq, Ord, Show)

-- | A side whose lines are shown, or whose licence withholds them: the database, and the side's end.
data Side = Shown SideLines | Withheld Text Double

-- | One share of the gap, on a line.
data Part = Part {ptLine :: LineName, ptBody :: PartBody}
    deriving (Eq, Show)

{- | A line named as the base side has it, or as the other side has it when
only the other holds it; or a whole side, by the database whose licence
withholds its lines.
-}
data LineName = OnLine Text (Maybe Compartment) LineRole | OnLink Text | WholeSide Text
    deriving (Eq, Show)

data PartBody
    = -- | Amounts by unit, contribution.
      Added (M.Map Text Double) Double
    | Removed (M.Map Text Double) Double
    | SplitPart Split
    | -- | The amounts by unit and the contributions on each side, and why they are not split.
      Unsplit (Sides (M.Map Text Double)) (Sides Double) UnsplitReason
    | -- | The database, and the contributions on each side: the end of a side it withholds, 0 on a side it does not.
      WithheldPart Text (Sides Double)
    deriving (Eq, Show)

-- | A consumed product's split may open onto its two suppliers; an emission has none.
data Split = TechSplit Core (Maybe Opening) | EmissionSplit Core
    deriving (Eq, Show)

-- | A line drawn in one unit on both sides, with a nonzero amount on each.
data Core = Core Text Weighing Measures
    deriving (Eq, Show)

{- | Whether the two sides weigh one unit of the line the same, known from what
weighs it rather than read back from the contributions, which floats would not
divide back to one weight: the same supplier at the same conversion, or an
emission at the same factor.
-}
data Weighing = SameWeight | OwnWeights
    deriving (Eq, Show)

-- | A line's amounts and its contributions, on each side.
data Measures = Measures {meAmounts :: Sides Double, meContributions :: Sides Double}
    deriving (Eq, Show)

{- | The two suppliers whose own gap the supplier part comes from, and the
factor that turns their gap into it.
-}
data Opening = Opening {opPair :: Sides ProcessAt, opFactor :: Double}
    deriving (Eq, Show)

data UnsplitReason = SeveralSuppliers | SeveralUnits [Text] [Text] | DifferentUnits Text Text | ZeroAmount
    deriving (Eq, Show)

-- | A unit, the amounts and the contributions; nothing when an amount is 0, which has no weight.
core :: Text -> Weighing -> Measures -> Maybe Core
core unit weighing measures = Core unit weighing measures <$ guard (0 `notElem` meAmounts measures)

coreUnit :: Core -> Text
coreUnit (Core unit _ _) = unit

coreAmounts, coreContributions :: Core -> Sides Double
coreAmounts (Core _ _ measures) = meAmounts measures
coreContributions (Core _ _ measures) = meContributions measures

-- | What the change of amount makes, at the mean weight.
amountPart :: Core -> Double
amountPart (Core _ SameWeight (Measures _ (Sides c0 c1))) = c1 - c0
amountPart (Core _ OwnWeights (Measures (Sides q0 q1) (Sides c0 c1))) = (q1 - q0) * (c0 / q0 + c1 / q1) / 2

-- | What the change of weight makes, at the mean amount.
supplierPart :: Core -> Double
supplierPart (Core _ SameWeight _) = 0
supplierPart (Core _ OwnWeights (Measures (Sides q0 q1) (Sides c0 c1))) = (q0 + q1) / 2 * (c1 / q1 - c0 / q0)

-- | What a part adds to the gap, the other's score minus the base's.
partDelta :: Part -> Double
partDelta part = case ptBody part of
    Added _ c -> c
    Removed _ c -> negate c
    SplitPart split -> difference (coreContributions (splitCore split))
    Unsplit _ contributions _ -> difference contributions
    WithheldPart _ contributions -> difference contributions
  where
    difference :: Sides Double -> Double
    difference (Sides c0 c1) = c1 - c0

splitCore :: Split -> Core
splitCore (TechSplit k _) = k
splitCore (EmissionSplit k) = k

{- | The parts of the gap between two sides. The scale is what a score per one
unit of the other supplier's product is multiplied by to be per one unit of
the base supplier's, when the two have a common basis.
-}
explain :: (Sides ProcessAt -> Maybe Double) -> Sides Side -> [Part]
explain scaleOf sides = filter (not . addsNothing . ptBody) $ case sides of
    Sides (Shown base) (Shown other) -> paired scaleOf (Sides base other)
    Sides (Withheld base end0) (Withheld other end1) | base == other -> [Part (WholeSide base) (WithheldPart base (Sides end0 end1))]
    Sides base other -> alone Removed (`Sides` 0) base ++ alone Added (Sides 0) other

-- | A side read alone: its lines all gone or all new, or its withheld end on its own side.
alone :: (M.Map Text Double -> Double -> PartBody) -> (Double -> Sides Double) -> Side -> [Part]
alone _ onSide (Withheld database end) = [Part (WholeSide database) (WithheldPart database (onSide end))]
alone kind _ (Shown lines') = map (oneSided kind) (map (groupReading lines') (slGroups lines') ++ M.elems (linkReadings lines'))

-- | A line as the split reads it, from a group of lines or from a link that answers none.
data Reading = Reading
    { rdName :: LineName
    , rdKind :: Kind
    , rdAmounts :: M.Map Text Double
    , rdContribution :: Double
    , rdDraws :: [Drawn] -- the distinct suppliers drawn on
    , rdWeight :: Maybe Weight -- what weighs every line of the group, when one thing weighs them all
    }

-- | What weighs one unit of a line: the supplier it draws on, or the factor on an emission.
data Weight = ByDraw Drawn | ByFactor Double
    deriving (Eq, Ord)

data Kind = Consumed | Emitted

groupReading :: SideLines -> LineGroup -> Reading
groupReading lines' g =
    Reading
        { rdName = OnLine (lgFlowName g) (lgCompartment g) (lgRole g)
        , rdKind = kindOf (lgRole g)
        , rdAmounts = M.map (* slPerUnit lines') (lgAmounts g)
        , rdContribution = sum [M.findWithDefault 0 n (slContributionAt lines') | n <- lgPositions g]
        , rdDraws = nubOrd (mapMaybe (`M.lookup` slSupplierAt lines') (lgPositions g))
        , rdWeight = traverse weightAt (lgPositions g) >>= sole . nubOrd
        }
  where
    weightAt :: Int -> Maybe Weight
    weightAt n = ByDraw <$> M.lookup n (slSupplierAt lines') <|> ByFactor <$> M.lookup n (slFactorAt lines')
    sole :: [Weight] -> Maybe Weight
    sole = \case
        [w] -> Just w
        _ -> Nothing

kindOf :: LineRole -> Kind
kindOf (TechLine _) = Consumed
kindOf (WasteLine _) = Consumed
kindOf (BioLine _) = Emitted

linkReadings :: SideLines -> M.Map ProcessAt Reading
linkReadings lines' = M.map reading (slLinkOnly lines')
  where
    reading :: LinkOnlyLine -> Reading
    reading l =
        Reading
            { rdName = OnLink (llName l)
            , rdKind = Consumed
            , rdAmounts = M.singleton (llUnit l) (llStored l * slPerUnit lines')
            , rdContribution = llContribution l
            , rdDraws = []
            , rdWeight = Nothing
            }

oneSided :: (M.Map Text Double -> Double -> PartBody) -> Reading -> Part
oneSided kind r = Part (rdName r) (kind (rdAmounts r) (rdContribution r))

-- | Two shown sides: their lines paired, then the ambiguous and the unpaired, then the links that answer no line.
paired :: (Sides ProcessAt -> Maybe Double) -> Sides SideLines -> [Part]
paired scaleOf lines' =
    [judge scaleOf (readEach pair) | (_, pair) <- cPairs cascade]
        ++ concat [removed (NE.toList b) ++ added (NE.toList o) | (_, Sides b o) <- cAmbiguous cascade]
        ++ removed (baseSide (cUnpaired cascade))
        ++ added (otherSide (cUnpaired cascade))
        ++ M.elems (M.intersectionWith (\b o -> judge scaleOf (Sides b o)) baseLinks otherLinks)
        ++ map (oneSided Removed) (M.elems (baseLinks `M.difference` otherLinks))
        ++ map (oneSided Added) (M.elems (otherLinks `M.difference` baseLinks))
  where
    cascade :: Cascade LineMatch LineGroup
    cascade = pairLines (fmap slGroups lines')
    readEach :: Sides LineGroup -> Sides Reading
    readEach (Sides b o) = Sides (groupReading (baseSide lines') b) (groupReading (otherSide lines') o)
    removed, added :: [LineGroup] -> [Part]
    removed = map (oneSided Removed . groupReading (baseSide lines'))
    added = map (oneSided Added . groupReading (otherSide lines'))
    baseLinks, otherLinks :: M.Map ProcessAt Reading
    baseLinks = linkReadings (baseSide lines')
    otherLinks = linkReadings (otherSide lines')

-- | A pair of lines, split when it can be, otherwise with the first reason it cannot.
judge :: (Sides ProcessAt -> Maybe Double) -> Sides Reading -> Part
judge scaleOf readings =
    Part (rdName (baseSide readings)) (either (Unsplit (fmap rdAmounts readings) (fmap rdContribution readings)) SplitPart (splitOf scaleOf readings))

splitOf :: (Sides ProcessAt -> Maybe Double) -> Sides Reading -> Either UnsplitReason Split
splitOf scaleOf readings = do
    unless (all ((<= 1) . length . nubOrd . map dnSupplier . rdDraws) readings) (Left SeveralSuppliers)
    Sides (u0, q0) (u1, q1) <- maybe (Left (SeveralUnits (units (baseSide readings)) (units (otherSide readings)))) Right (traverse soleUnit readings)
    unless (u0 == u1) (Left (DifferentUnits u0 u1))
    k <- maybe (Left ZeroAmount) Right (core u0 weighing Measures{meAmounts = Sides q0 q1, meContributions = fmap rdContribution readings})
    pure $ case rdKind (baseSide readings) of
        Consumed -> TechSplit k (opening scaleOf k readings)
        Emitted -> EmissionSplit k
  where
    weighing :: Weighing
    weighing = case fmap rdWeight readings of
        Sides (Just w0) (Just w1) | w0 == w1 -> SameWeight
        _ -> OwnWeights
    units :: Reading -> [Text]
    units = M.keys . rdAmounts
    soleUnit :: Reading -> Maybe (Text, Double)
    soleUnit r = case M.toList (rdAmounts r) of
        [amount] -> Just amount
        _ -> Nothing

{- | The two suppliers' own gap, when it is what the supplier part comes from:
each side draws every line on one supplier, the two differ, they have a common
basis, and their conversions agree at that scale.
-}
opening :: (Sides ProcessAt -> Maybe Double) -> Core -> Sides Reading -> Maybe Opening
opening scaleOf k readings = do
    Sides (Drawn p0 k0) (Drawn p1 k1) <- traverse soleDraw readings
    guard (p0 /= p1)
    scale <- scaleOf (Sides p0 p1)
    guard (abs (k1 - k0 * scale) <= 1e-12 * abs k1)
    pure (Opening (Sides p0 p1) (sum (coreAmounts k) / 2 * k0))
  where
    soleDraw :: Reading -> Maybe Drawn
    soleDraw r = case rdWeight r of
        Just (ByDraw draw) -> Just draw
        _ -> Nothing

{- | A part that moves nothing: no contribution on any side it has, or a split
whose two halves are both zero, as a line the two sides share unchanged.
-}

-- Exact equality is safe: a part dropped here moves the gap by 0 or an ulp, far inside the 1e-9 budget.
addsNothing :: PartBody -> Bool
addsNothing = \case
    Added _ c -> c == 0
    Removed _ c -> c == 0
    SplitPart split -> amountPart (splitCore split) == 0 && supplierPart (splitCore split) == 0
    Unsplit _ (Sides c0 c1) _ -> c0 == c1
    WithheldPart _ (Sides c0 c1) -> c0 == c1

-- | The two ends of a level, the other's already scaled, and that scale.
data Ends = Ends {enBase :: Double, enOther :: Double, enScale :: Double}
    deriving (Eq, Show)

data Summary = Summary
    { suEnds :: Ends
    , suGap :: Double
    , suSum :: Double
    , suRest :: Double
    , suParts :: [Part]
    , suOthers :: Maybe Others
    }
    deriving (Eq, Show)

-- | The parts beyond the limit: how many, and what they add together.
data Others = Others {otCount :: Int, otContribution :: Double}
    deriving (Eq, Show)

-- | The largest parts up to a limit, the others summed, and what no part accounts for.
summarise :: Int -> Ends -> [Part] -> Summary
summarise limit ends parts =
    Summary
        { suEnds = ends
        , suGap = gap
        , suSum = total
        , suRest = gap - total
        , suParts = kept
        , suOthers = (\rest -> Others{otCount = length rest, otContribution = sum (fmap partDelta rest)}) <$> NE.nonEmpty beyond
        }
  where
    gap, total :: Double
    gap = enOther ends - enBase ends
    total = sum (map partDelta parts)
    kept, beyond :: [Part]
    (kept, beyond) = splitAt limit (L.sortOn (Down . partSize) parts)

-- | How much a part moves: a split by its larger half too, since its two halves may cancel in the gap.
partSize :: Part -> Double
partSize part = case ptBody part of
    SplitPart split -> abs (partDelta part) `max` abs (amountPart (splitCore split)) `max` abs (supplierPart (splitCore split))
    _ -> abs (partDelta part)
