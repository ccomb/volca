{-# LANGUAGE OverloadedStrings #-}

{- | The biosphere matrix, B: what each process, a column, exchanges with
nature, a row.

A matrix is only made here, and only once each of its entries is known to name
a row and a column it has. The walks over it, which run for every score, then
read and write at those places without checking them again: an entry outside
would reach a neighbour's memory without a word.
-}
module Matrix.Biosphere (
    Biosphere,
    biosphereMatrix,
    withEntries,
    keepingEntries,
    biosphereRows,
    biosphereColumnCount,
    biosphereEntries,
) where

import Control.DeepSeq (NFData (..))
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Matrix.Triples (ByColumn, SparseTriple (..), byColumn, columnTriples)

{- | No 'GHC.Generics.Generic' instance, whose @to@ would make a matrix nobody
checked. The rows and the entries are handed back as the very objects they came
as: what is computed from a matrix is kept for as long as they are the same.
-}
data Biosphere row = Biosphere
    { rows :: !(V.Vector row)
    , columnCount :: !Int32
    , entries :: !ByColumn
    }

instance (NFData row) => NFData (Biosphere row) where
    rnf (Biosphere r c e) = rnf r `seq` rnf c `seq` rnf e

-- | A matrix of these rows and that many columns, or the first entry that is outside it.
biosphereMatrix :: V.Vector row -> Int32 -> VU.Vector SparseTriple -> Either Text (Biosphere row)
biosphereMatrix named columns triples = case VU.find outside triples of
    Just (SparseTriple i j _) ->
        Left $
            "the biosphere matrix has an entry at row "
                <> shown i
                <> ", column "
                <> shown j
                <> ", outside its "
                <> shown rowCount
                <> " rows and "
                <> shown columns
                <> " columns"
    -- Ordered only now: the sort sizes a table from the largest column it meets.
    Nothing -> Right (Biosphere named columns (byColumn triples))
  where
    rowCount :: Int32
    rowCount = fromIntegral (V.length named)

    outside :: SparseTriple -> Bool
    outside (SparseTriple i j _) = i < 0 || i >= rowCount || j < 0 || j >= columns

    shown :: Int32 -> Text
    shown = T.pack . show

-- | The same rows and columns holding these entries.
withEntries :: VU.Vector SparseTriple -> Biosphere row -> Either Text (Biosphere row)
withEntries triples matrix = biosphereMatrix (rows matrix) (columnCount matrix) triples

-- | The matrix without the entries that fail the test; the matrix itself when none does.
keepingEntries :: (SparseTriple -> Bool) -> Biosphere row -> Biosphere row
keepingEntries keep matrix
    | VU.length kept == VU.length held = matrix
    | otherwise = matrix{entries = byColumn kept}
  where
    held, kept :: VU.Vector SparseTriple
    held = columnTriples (entries matrix)
    kept = VU.filter keep held

-- | What each row stands for, in order.
biosphereRows :: Biosphere row -> V.Vector row
biosphereRows = rows

biosphereColumnCount :: Biosphere row -> Int32
biosphereColumnCount = columnCount

biosphereEntries :: Biosphere row -> ByColumn
biosphereEntries = entries
