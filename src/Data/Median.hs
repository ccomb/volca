-- | The middle of some numbers.
module Data.Median (median) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE

-- | The middle one, or the mean of the two in the middle.
median :: NonEmpty Double -> Double
median numbers = middle sorted (NE.tail sorted)
  where
    sorted :: NonEmpty Double
    sorted = NE.sort numbers

    -- The second list loses two numbers whenever the first loses one, so the first is halfway when the second ends.
    middle :: NonEmpty Double -> [Double] -> Double
    middle (low :| high : _) [_] = (low + high) / 2
    middle (_ :| next : more) (_ : _ : ahead) = middle (next :| more) ahead
    middle (here :| _) _ = here
