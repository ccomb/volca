{-# LANGUAGE OverloadedStrings #-}

{- | A biosphere matrix is only made of entries that name a row and a column it
has, whether it is built or read back from a cache: the scores read it without
checking again.
-}
module BiosphereMatrixSpec (spec) where

import Control.Exception (evaluate)
import qualified Data.ByteString as BS
import Data.Either (fromLeft, isLeft)
import Data.Int (Int32)
import qualified Data.Store as Store
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import System.Mem.StableName (makeStableName)
import Test.Hspec

import CrossDBRegionalLCIAFixture (mkDB)
import Types

-- | Two rows and three columns holding these entries.
holding :: [SparseTriple] -> Either Text (Biosphere Text)
holding = biosphereMatrix (V.fromList ["carbon dioxide", "methane"]) 3 . U.fromList

corners :: [SparseTriple]
corners = [SparseTriple 0 0 1, SparseTriple 1 0 2, SparseTriple 0 2 3, SparseTriple 1 2 4]

held :: Biosphere row -> [SparseTriple]
held = U.toList . columnTriples . biosphereEntries

{- | Whether two values are one object in memory, which is how a score knows
that what it kept still serves. The evaluated value goes straight on: bound to
a name first, coverage would wrap that name in a computation new at each use.
-}
sameObject :: a -> a -> IO Bool
sameObject a b = (==) <$> (makeStableName =<< evaluate a) <*> (makeStableName =<< evaluate b)

spec :: Spec
spec = describe "Biosphere matrix" $ do
    it "takes entries up to its last row and column" $
        held <$> holding corners `shouldBe` Right corners

    it "refuses an entry past its rows or its columns, or before the first, and says where" $ do
        let refused :: Int32 -> Int32 -> Text
            refused i j = fromLeft "accepted" (holding (corners <> [SparseTriple i j 5]))
        refused 2 0 `shouldBe` "the biosphere matrix has an entry at row 2, column 0, outside its 2 rows and 3 columns"
        refused 0 3 `shouldSatisfy` T.isInfixOf "row 0, column 3"
        refused (-1) 0 `shouldSatisfy` T.isInfixOf "row -1, column 0"
        refused 0 (-1) `shouldSatisfy` T.isInfixOf "row 0, column -1"
        -- Sorting by column first would ask for a table of that many columns.
        refused 0 maxBound `shouldSatisfy` T.isInfixOf "outside its 2 rows and 3 columns"

    it "refuses new entries as it refuses the first ones" $
        (holding corners >>= fmap held . withEntries (U.singleton (SparseTriple 2 0 1))) `shouldSatisfy` isLeft

    it "hands back the same rows and entries when nothing changes" $ do
        let Right matrix = holding corners
            Right again = withEntries (columnTriples (biosphereEntries matrix)) matrix
            entriesOf = columnTriples . biosphereEntries
        sameObject (entriesOf again) (entriesOf matrix) `shouldReturn` True
        sameObject (biosphereRows again) (biosphereRows matrix) `shouldReturn` True
        sameObject (entriesOf (keepingEntries (const True) matrix)) (entriesOf matrix) `shouldReturn` True
        let withoutMethane = keepingEntries (\(SparseTriple i _ _) -> i == 0) matrix
        held withoutMethane `shouldBe` [SparseTriple 0 0 1, SparseTriple 0 2 3]
        sameObject (biosphereRows withoutMethane) (biosphereRows matrix) `shouldReturn` True

    it "refuses a cache holding an entry outside, and reads the same cache without it" $ do
        let db = mkDB 0 ["FR", "DE"] [(1, 12345.678)]
            written = Store.encode db
            (before, from) = BS.breakSubstring (Store.encode (dbBiosphereTriples db)) written
            tampered = before <> Store.encode (U.singleton (SparseTriple 7 1 12345.678)) <> BS.drop (BS.length (Store.encode (dbBiosphereTriples db))) from
        BS.length tampered `shouldBe` BS.length written
        tampered `shouldNotBe` written
        dbBiosphereTriples <$> Store.decode written `shouldBe` Right (dbBiosphereTriples db)
        either (T.unpack . Store.peekExMessage) (const "accepted") (Store.decode tampered :: Either Store.PeekException Database)
            `shouldContain` "row 7, column 1"
