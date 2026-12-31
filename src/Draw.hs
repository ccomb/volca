{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

{- | A draw of an exchange's amount, as a pure function of what names it.

A Monte Carlo iteration multiplies the amount of each exchange that states a
distribution by a factor drawn from its 'Spread'. The factor depends on the
seed, the iteration and the line alone: the activity's UUID, the line's flow
and supplier, and which of the activity's lines of both it is. So the shares of one
exchange allocated between coproducts draw together, one database's edit
leaves the draws of every other line as they were, and a background database
shared by several requests draws the same in all of them.

The generator is written here rather than taken from a library, so that the
same seed draws the same numbers whatever the version of a dependency. Each
part is hashed with SplitMix64's finalizer: the line once, into a 'LineHash'
an index keeps, and the seed with the iteration once per iteration; a draw
mixes the two. A uniform takes its 53 high bits, and a standard normal comes
from two uniforms by Box and Muller.
-}
module Draw (
    Seed (..),
    Iteration (..),
    DrawKey,
    LineKey (..),
    DrawnLine,
    drawnLine,
    drawnLineKey,
    drawnLineAt,
    IterationHash,
    iterationHash,
    drawKey,
    uniformAt,
    standardNormal,
    Factor (..),
    drawFactor,
    factorValue,
) where

import Data.Bits (shiftR, xor)
import Data.Char (ord)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Data.Word (Word64)
import Spread (Spread, pattern LognormalSpread, pattern NormalSpread, pattern TriangularSpread, pattern UniformSpread)
import Types (Exchange (..), RecordedSupplier (..), SupplierClaim (..), UUID, exchangeFlowId, exchangeIsProductOutput, locationCode)

-- | What a run is drawn from: two runs of one seed draw the same numbers.
newtype Seed = Seed Word64
    deriving (Eq, Show)

-- | An iteration of a run, counted from 0.
newtype Iteration = Iteration Word64
    deriving (Eq, Show)

-- | The hash of one line's draw in one iteration: what its uniforms are read from.
newtype DrawKey = DrawKey Word64
    deriving (Eq, Show)

{- | A line as a draw names it: its activity, its flow, its supplier as the
source wrote it (empty for an emission), and which of the activity's lines of
that flow and supplier it is, counted from 0. Not its position: an activity
read one file per product lists, in each file, its own product and lines the
others do not always list, so a line's place moves from one coproduct's
process to the next where what it buys from whom does not. The supplier is
the one the source names, not the one linking chose, which a relink changes.
-}
data LineKey = LineKey
    { lkActivity :: !UUID
    , lkFlow :: !UUID
    , lkSupplier :: !Text
    , lkRank :: !Int
    }
    deriving (Eq, Ord, Show)

-- | The supplier a line names, as its source wrote it, in one text.
supplierOf :: Exchange -> Text
supplierOf = \case
    TechnosphereExchange{techSupplierClaim = claim, techLocation = location} -> claimed claim <> "@" <> locationCode location
    WasteExchange{waSupplierClaim = claim, waLocation = location} -> claimed claim <> "@" <> locationCode location
    BiosphereExchange{} -> ""
  where
    claimed :: SupplierClaim -> Text
    claimed = \case
        ClaimByProduct -> "product"
        ClaimById supplier -> "id:" <> UUID.toText supplier
        ClaimByName name -> "name:" <> name
        ClaimByNameAlone name -> "alone:" <> name
        ClaimByDatasetNumber number -> "number:" <> T.pack (show number)
        ClaimRecorded supplier -> "id:" <> UUID.toText (rsActivity supplier)

{- | A line a run draws: its key, with the key's part of every hash computed
once. Built from the key alone, so the two cannot disagree.
-}
data DrawnLine = DrawnLine
    { drawnLineKey :: !LineKey
    , lineHash :: !Word64
    }
    deriving (Eq, Show)

drawnLine :: LineKey -> DrawnLine
drawnLine key@(LineKey activity flow supplier rank) =
    let (activityHi, activityLo) = UUID.toWords64 activity
        (flowHi, flowLo) = UUID.toWords64 flow
        supplierHash = T.foldl' (\h c -> mix64 (h `xor` fromIntegral (ord c))) 0 supplier
     in DrawnLine key (foldl (\h w -> mix64 (h `xor` w)) 0 [activityHi, activityLo, flowHi, flowLo, supplierHash, fromIntegral rank])

-- | The line at this position among a process's exchanges, none for a product, which is not drawn.
drawnLineAt :: UUID -> [Exchange] -> Int -> Maybe DrawnLine
drawnLineAt activity rows position = case drop position rows of
    line : _
        | not (exchangeIsProductOutput line) ->
            let same other = exchangeFlowId other == exchangeFlowId line && supplierOf other == supplierOf line && not (exchangeIsProductOutput other)
             in Just (drawnLine (LineKey activity (exchangeFlowId line) (supplierOf line) (length (filter same (take position rows)))))
    _ -> Nothing

-- | An iteration's part of every key it draws, hashed once.
newtype IterationHash = IterationHash Word64
    deriving (Eq, Show)

-- | SplitMix64's finalizer: every bit of the input moves about half the bits of the output.
mix64 :: Word64 -> Word64
mix64 z0 =
    let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
     in z2 `xor` (z2 `shiftR` 31)

iterationHash :: Seed -> Iteration -> IterationHash
iterationHash (Seed seed) (Iteration iteration) = IterationHash (mix64 (mix64 seed `xor` iteration))

-- | The key of one line's draw in one iteration of a run.
drawKey :: IterationHash -> DrawnLine -> DrawKey
drawKey (IterationHash iteration) line = DrawKey (mix64 (iteration `xor` lineHash line))

-- | The n-th uniform of a key, strictly between 0 and 1.
uniformAt :: DrawKey -> Word64 -> Double
uniformAt (DrawKey key) n = (fromIntegral (mix64 (key `xor` mix64 (n + 0x9e3779b97f4a7c15)) `shiftR` 11) + 0.5) / 9007199254740992

-- | A standard normal draw of a key.
standardNormal :: DrawKey -> Double
standardNormal key = sqrt (-2 * log (uniformAt key 0)) * cos (2 * pi * uniformAt key 1)

{- | What a draw multiplies an amount by. A factor below zero would turn the
exchange round, an input into an output; it is cut at zero, and said, so a run
can count how often its distributions cross zero.
-}
data Factor = Factor !Double | CutAtZero
    deriving (Eq, Show)

factorValue :: Factor -> Double
factorValue = \case
    Factor f -> f
    CutAtZero -> 0

-- | The factor a key draws from a spread.
drawFactor :: DrawKey -> Spread -> Factor
drawFactor key spread
    | raw < 0 = CutAtZero
    | otherwise = Factor raw
  where
    u :: Double
    u = uniformAt key 0
    raw :: Double
    raw = case spread of
        LognormalSpread deviation -> deviation ** standardNormal key
        NormalSpread share -> 1 + share * standardNormal key
        UniformSpread lowest highest -> lowest + u * (highest - lowest)
        TriangularSpread lowest likeliest highest
            | u < (likeliest - lowest) / (highest - lowest) -> lowest + sqrt (u * (highest - lowest) * (likeliest - lowest))
            | otherwise -> highest - sqrt ((1 - u) * (highest - lowest) * (highest - likeliest))
