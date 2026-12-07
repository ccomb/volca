{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

{- | How the amount of an exchange may vary, counted from the amount itself.

A source states a distribution in absolute numbers: a mean, bounds, a
deviation. Kept so, it would part from the amount at the first allocation,
unit conversion or edit, which move the amount and not the numbers beside it.
Counted as factors of the amount, it follows the amount through all of them:
a draw is the amount times a factor drawn from the spread.

A spread is only built through the functions below, which refuse numbers that
spread nothing or contradict each other; the patterns read one and cannot build
one.
-}
module Spread (
    Spread,
    pattern LognormalSpread,
    pattern NormalSpread,
    pattern TriangularSpread,
    pattern UniformSpread,
    lognormalSpread,
    normalSpread,
    triangularSpread,
    uniformSpread,
) where

import Control.DeepSeq (NFData)
import Data.Store (Store)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

data Spread
    = Lognormal !Double
    | Normal !Double
    | Triangular !Double !Double !Double
    | Uniform !Double !Double
    deriving (Eq, Ord, Show, Generic, NFData, Store)

{-# COMPLETE LognormalSpread, NormalSpread, TriangularSpread, UniformSpread #-}

-- | The geometric standard deviation, above 1: the factor is it raised to a standard normal draw.
pattern LognormalSpread :: Double -> Spread
pattern LognormalSpread deviation <- Lognormal deviation

-- | The standard deviation as a share of the amount: the factor is 1 plus it times a standard normal draw.
pattern NormalSpread :: Double -> Spread
pattern NormalSpread share <- Normal share

-- | The lowest, likeliest and highest factor.
pattern TriangularSpread :: Double -> Double -> Double -> Spread
pattern TriangularSpread lowest likeliest highest <- Triangular lowest likeliest highest

-- | The lowest and highest factor.
pattern UniformSpread :: Double -> Double -> Spread
pattern UniformSpread lowest highest <- Uniform lowest highest

lognormalSpread :: Double -> Either Text Spread
lognormalSpread deviation
    | not (finite deviation) = Left ("a geometric standard deviation of " <> shown deviation)
    | deviation <= 1 = Left ("a geometric standard deviation of " <> shown deviation <> ", where one above 1 spreads the amount")
    | otherwise = Right (Lognormal deviation)

normalSpread :: Double -> Either Text Spread
normalSpread share
    | not (finite share) || share <= 0 = Left ("a standard deviation of " <> shown share <> " times the amount")
    | otherwise = Right (Normal share)

-- | Factors in any order: the likeliest must lie between the other two, which must differ.
triangularSpread :: Double -> Double -> Double -> Either Text Spread
triangularSpread a likeliest b
    | not (all finite [a, likeliest, b]) = Left ("bounds " <> shown lowest <> ", " <> shown likeliest <> " and " <> shown highest <> " times the amount")
    | lowest >= highest = Left ("a lowest and a highest value both " <> shown lowest <> " times the amount")
    | likeliest < lowest || likeliest > highest = Left ("a likeliest value " <> shown likeliest <> " times the amount, outside " <> shown lowest <> " to " <> shown highest)
    | otherwise = Right (Triangular lowest likeliest highest)
  where
    lowest = min a b
    highest = max a b

-- | Factors in any order, which must differ.
uniformSpread :: Double -> Double -> Either Text Spread
uniformSpread a b
    | not (all finite [a, b]) = Left ("bounds " <> shown a <> " and " <> shown b <> " times the amount")
    | a == b = Left ("a lowest and a highest value both " <> shown a <> " times the amount")
    | otherwise = Right (Uniform (min a b) (max a b))

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

shown :: Double -> Text
shown = T.pack . show
