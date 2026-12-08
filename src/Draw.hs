{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}

{- | A draw of an exchange's amount, as a pure function of what names it.

A Monte Carlo iteration multiplies the amount of each exchange that states a
distribution by a factor drawn from its 'Spread'. The factor depends on the
seed, the iteration and the line alone: the activity's UUID and the line's
position among its exchanges. So the shares of one exchange allocated between
coproducts draw together, one database's edit leaves the draws of every other
line as they were, and a background database shared by several requests draws
the same in all of them.

The generator is written here rather than taken from a library, so that the
same seed draws the same numbers whatever the version of a dependency: the
key is hashed with SplitMix64's finalizer, a uniform takes its 53 high bits,
and a standard normal comes from two uniforms by Box and Muller.
-}
module Draw (
    LineKey (..),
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
import Types (UUID)

-- | A line as a draw names it: its activity, and its position among that activity's exchanges.
data LineKey = LineKey
    { lkActivity :: !UUID
    , lkPosition :: !Int
    }
    deriving (Eq, Ord, Show)

-- | SplitMix64's finalizer: every bit of the input moves about half the bits of the output.
mix64 :: Word64 -> Word64
mix64 z0 =
    let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
     in z2 `xor` (z2 `shiftR` 31)

-- | The key of one line's draw in one iteration of a run.
drawKey :: Word64 -> Word64 -> LineKey -> Word64
drawKey seed iteration (LineKey activity position) =
    let (hi, lo) = UUID.toWords64 activity
     in foldl (\h w -> mix64 (h `xor` w)) (mix64 seed) [iteration, hi, lo, fromIntegral position]

-- | The n-th uniform of a key, strictly between 0 and 1.
uniformAt :: Word64 -> Word64 -> Double
uniformAt key n = (fromIntegral (mix64 (key `xor` mix64 (n + 0x9e3779b97f4a7c15)) `shiftR` 11) + 0.5) / 9007199254740992

-- | A standard normal draw of a key.
standardNormal :: Word64 -> Double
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
drawFactor :: Word64 -> Spread -> Factor
drawFactor key spread
    | raw < 0 = CutAtZero
    | otherwise = Factor raw
  where
    u = uniformAt key 0
    raw = case spread of
        LognormalSpread deviation -> deviation ** standardNormal key
        NormalSpread share -> 1 + share * standardNormal key
        UniformSpread lowest highest -> lowest + u * (highest - lowest)
        TriangularSpread lowest likeliest highest
            | u < (likeliest - lowest) / (highest - lowest) -> lowest + sqrt (u * (highest - lowest) * (likeliest - lowest))
            | otherwise -> highest - sqrt ((1 - u) * (highest - lowest) * (highest - likeliest))
