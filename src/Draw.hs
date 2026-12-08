{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}

{- | A draw of an exchange's amount, as a pure function of what names it.

A Monte Carlo iteration multiplies the amount of each exchange that states a
distribution by a factor drawn from its 'Spread'. The factor depends on the
seed, the iteration and the line alone: the activity's UUID, the line's flow,
and which of the activity's lines of that flow it is. So the shares of one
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
    lineKeyAt,
    LineHash,
    lineHash,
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
import qualified Data.UUID as UUID
import Data.Word (Word64)
import Spread (Spread, pattern LognormalSpread, pattern NormalSpread, pattern TriangularSpread, pattern UniformSpread)
import Types (Exchange, UUID, exchangeFlowId, exchangeIsProductOutput)

-- | What a run is drawn from: two runs of one seed draw the same numbers.
newtype Seed = Seed Word64
    deriving (Eq, Show)

-- | An iteration of a run, counted from 0.
newtype Iteration = Iteration Word64
    deriving (Eq, Show)

-- | The hash of one line's draw in one iteration: what its uniforms are read from.
newtype DrawKey = DrawKey Word64
    deriving (Eq, Show)

{- | A line as a draw names it: its activity, its flow, and which of the
activity's lines of that flow it is, counted from 0. Not its position: an
activity read one file per product lists, in each file, its own product and
lines the others do not always list, so a line's place moves from one
coproduct's process to the next where its flow and its rank among the lines
of that flow do not.
-}
data LineKey = LineKey
    { lkActivity :: !UUID
    , lkFlow :: !UUID
    , lkRank :: !Int
    }
    deriving (Eq, Ord, Show)

-- | The key of the line at this position among a process's exchanges, none for a product, which is not drawn.
lineKeyAt :: UUID -> [Exchange] -> Int -> Maybe LineKey
lineKeyAt activity rows position = case drop position rows of
    line : _
        | not (exchangeIsProductOutput line) ->
            let sameFlow other = exchangeFlowId other == exchangeFlowId line && not (exchangeIsProductOutput other)
             in Just (LineKey activity (exchangeFlowId line) (length (filter sameFlow (take position rows))))
    _ -> Nothing

-- | A line's part of every key it draws from, hashed once.
newtype LineHash = LineHash Word64
    deriving (Eq, Show)

-- | An iteration's part of every key it draws, hashed once.
newtype IterationHash = IterationHash Word64
    deriving (Eq, Show)

-- | SplitMix64's finalizer: every bit of the input moves about half the bits of the output.
mix64 :: Word64 -> Word64
mix64 z0 =
    let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
     in z2 `xor` (z2 `shiftR` 31)

lineHash :: LineKey -> LineHash
lineHash (LineKey activity flow rank) =
    let (activityHi, activityLo) = UUID.toWords64 activity
        (flowHi, flowLo) = UUID.toWords64 flow
     in LineHash (foldl (\h w -> mix64 (h `xor` w)) 0 [activityHi, activityLo, flowHi, flowLo, fromIntegral rank])

iterationHash :: Seed -> Iteration -> IterationHash
iterationHash (Seed seed) (Iteration iteration) = IterationHash (mix64 (mix64 seed `xor` iteration))

-- | The key of one line's draw in one iteration of a run.
drawKey :: IterationHash -> LineHash -> DrawKey
drawKey (IterationHash iteration) (LineHash line) = DrawKey (mix64 (iteration `xor` line))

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
