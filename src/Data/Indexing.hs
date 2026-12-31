{-# LANGUAGE ScopedTypeVariables #-}

{- | Building an index asserts that the key determines the value. This module
holds the three things there are to do when a key turns out not to.

'Data.Map.fromList' keeps the last row of a repeated key and says nothing, so a
list read out of a file - where nothing guarantees the key is a primary key -
needs one of these instead:

* 'uniqueIndex' refuses, naming the keys that repeat. For a table where two rows
  give two answers and nothing can choose between them.
* 'collisions' hands back every row a key carried, so the caller can say what
  they disagreed on. For a message that has to name both.
* 'repeated' answers the yes-or-no version: which keys appear more than once.

Keeping all the rows instead of refusing is 'groupInOrder'. Not
@'Data.Map.fromListWith' (flip (<>))@: that appends each row at the end of its
key's list, copying the list every time, and a key carrying half a million rows
then takes a minute to group.

'paired' is for two versions of a list, whose rows no key tells for certain.
-}
module Data.Indexing (
    repeated,
    collisions,
    uniqueIndex,
    groupInOrder,
    paired,
) where

import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- | The keys a list carries more than once, ascending, each named once.
repeated :: (Ord k) => [k] -> [k]
repeated ks = M.keys (M.filter (> (1 :: Int)) (M.fromListWith (+) [(k, 1) | k <- ks]))

{- | The keys carried by more than one row, each with every row it carried, in
the order the rows were given.
-}
collisions :: (Ord k) => [(k, v)] -> [(k, NonEmpty v)]
collisions kvs =
    [ (k, vs)
    | (k, vs) <- M.toList (groupInOrder kvs)
    , NE.length vs > 1
    ]

{- | Index rows on a key that must not repeat, or refuse and name the keys that
did. The caller owns the wording: a unit table and a method archive fail for the
same reason and do not say it the same way.
-}
uniqueIndex :: (Ord k) => [(k, v)] -> Either (NonEmpty k) (M.Map k v)
uniqueIndex kvs = case repeated (map fst kvs) of
    [] -> Right (M.fromList kvs)
    (k : ks) -> Left (k :| ks)

{- | Every row each key carries, in the order the rows were given. Each row is
put at the head of its key's list and each list reversed once.
-}
groupInOrder :: (Ord k) => [(k, v)] -> M.Map k (NonEmpty v)
groupInOrder kvs = M.map NE.reverse (M.fromListWith (<>) [(k, v :| []) | (k, v) <- kvs])

{- | For each row, the one it was in another version of the list, each of those
taken once. @told@ says an old row as a new one. The ways of being alike are
tried in turn over all the rows, so that a row that is the same is not taken by
one that only looks like it. Two rows are alike in a way that gives both the
same key.
-}
paired :: forall a b k. (Ord k) => (b -> a) -> [a -> Maybe k] -> [a] -> [b] -> [Maybe b]
paired told ways rows before = map (fmap snd . snd) (foldl' settle [(row, Nothing) | row <- rows] ways)
  where
    settle :: [(a, Maybe (Int, b))] -> (a -> Maybe k) -> [(a, Maybe (Int, b))]
    settle held way = snd (mapAccumL take' waiting held)
      where
        taken :: S.Set Int
        taken = S.fromList [at | (_, Just (at, _)) <- held]

        waiting :: M.Map k [(Int, b)]
        waiting = M.map NE.toList (groupInOrder [(key, (at, one)) | (at, one) <- zip [0 ..] before, at `S.notMember` taken, Just key <- [way (told one)]])

        take' :: M.Map k [(Int, b)] -> (a, Maybe (Int, b)) -> (M.Map k [(Int, b)], (a, Maybe (Int, b)))
        take' left (row, found)
            | Nothing <- found, Just key <- way row, Just (one : others) <- M.lookup key left = (M.insert key others left, (row, Just one))
            | otherwise = (left, (row, found))
