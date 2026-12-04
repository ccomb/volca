{-# LANGUAGE BangPatterns #-}

{- | Pure BM25 ranker.

The index is built once at database load time and queried per-request. A
document is an Int (0..N-1): its position in the vector the tokens were
drawn from, which the caller resolves it back through. The one corpus built
today is the activities, so those Ints are ProcessId-equivalent, matching
the activity vector layout the rest of the engine uses.
-}
module Search.BM25 (
    BM25Index,
    indexActivities,
    addBM25Index,
    score,
    ranked,
) where

import Control.Monad (forM_)
import Control.Monad.ST (runST)
import Data.Int (Int32)
import qualified Data.IntMap.Strict as IM
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM

import Search.BM25.Types (BM25Index (..))
import Search.Normalize (tokenize)
import Types (Activity, Database (..), TechFlowDB, activityName, exchangeFlowId, exchangeIsReference, nonPlainExchanges, tfName)

{- | Populate the BM25 index field on a Database. Called after
initializeRuntimeFields during database load. Idempotent.
-}
addBM25Index :: Database -> Database
addBM25Index db = db{dbBM25Index = Just (indexActivities (dbActivities db) (dbTechFlows db))}

{- | Index the activity corpus: a document is an activity, and its doc id is
its position in the activity vector the rest of the engine already uses.
-}
indexActivities :: V.Vector Activity -> TechFlowDB -> BM25Index
indexActivities activities flowDb = buildIndex (V.map (documentTokens flowDb) activities)

-- BM25 hyperparameters. Defaults from the canonical Okapi BM25 paper.
k1 :: Double
k1 = 1.2

b :: Double
b = 0.75

{- | Build the BM25 index from one token list per document.

A document is its position in the vector and nothing else, so any corpus
can be indexed here as long as the caller keeps the vector it drew the
tokens from: activity documents resolve back through the activity vector,
and a second corpus would resolve through its own. Kept module-private
until such a corpus exists, so nothing can build an index whose documents
the activity-shaped consumers would misread.
-}
buildIndex :: V.Vector [Text] -> BM25Index
buildIndex tokensByDoc =
    let n = V.length tokensByDoc

        docLengths :: VU.Vector Int
        docLengths = VU.generate n (\i -> length (tokensByDoc V.! i))

        totalLen = VU.sum docLengths
        avgDL = if n == 0 then 0 else fromIntegral totalLen / fromIntegral n

        -- Accumulate (docId, tf) entries per term, keeping the list sorted by docId
        -- by construction (we walk docs in order).
        postingsMap :: Map Text [(Int, Int)]
        postingsMap = V.ifoldl' addDoc M.empty tokensByDoc
          where
            addDoc !acc i toks =
                let tfs = termFreqs toks
                 in M.foldlWithKey'
                        (\m t f -> M.insertWith prepend t [(i, f)] m)
                        acc
                        tfs
            -- new entry comes first; final toVector reverses to ascending docId order
            prepend new old = new ++ old

        toVector = VU.fromList . reverse
        postings = M.map toVector postingsMap

        -- Vocabulary: ordered vector of distinct tokens. Token IDs = positions.
        vocabulary :: V.Vector Text
        vocabulary = V.fromList (M.keys postings)

        -- Trigram inverted index: 3-char substring → sorted vector of token IDs.
        trigramPairs :: [(Text, Int32)]
        trigramPairs =
            [ (tg, tid)
            | (tid, tok) <- zip [0 ..] (V.toList vocabulary)
            , tg <- tokenTrigrams tok
            ]

        trigramMap :: Map Text [Int32]
        trigramMap = foldl' (\m (tg, tid) -> M.insertWith (++) tg [tid] m) M.empty trigramPairs

        trigrams :: Map Text (VU.Vector Int32)
        trigrams = M.map (VU.fromList . reverse) trigramMap
     in BM25Index
            { bm25Postings = postings
            , bm25DocLengths = docLengths
            , bm25AvgDL = avgDL
            , bm25DocCount = n
            , bm25Vocabulary = vocabulary
            , bm25Trigrams = trigrams
            }

-- | Extract the set of 3-char substrings of a token. Empty for tokens < 3 chars.
tokenTrigrams :: Text -> [Text]
tokenTrigrams t
    | T.length t < 3 = []
    | otherwise =
        let go s
                | T.length s < 3 = []
                | otherwise = T.take 3 s : go (T.drop 1 s)
            raw = go t
         in S.toAscList (S.fromList raw)

{- | Extract searchable tokens for one activity: name + reference product
name(s). Location is deliberately excluded: it's a structured filter
(geoParam), not a ranking signal.
-}
documentTokens :: TechFlowDB -> Activity -> [Text]
documentTokens flowDb a =
    tokenize (activityName a)
        ++ concatMap productTokens (nonPlainExchanges a)
  where
    -- Index both ReferenceProduct (regular output) and ReferenceInput
    -- (treatment-process input) – both are the activity's product for
    -- BM25 search purposes.
    productTokens ex
        | exchangeIsReference ex
        , Just flow <- M.lookup (exchangeFlowId ex) flowDb =
            tokenize (tfName flow)
        | otherwise = []

-- | Count term frequencies in a document.
termFreqs :: [Text] -> Map Text Int
termFreqs = foldl' (\m t -> M.insertWith (+) t 1 m) M.empty

{- | Score all documents against a weighted list of query terms. Each term's
IDF contribution is multiplied by the supplied weight. Terms appearing more
than once keep the maximum weight (exact > fuzzy).
Returns a dense vector of scores indexed by docId. Documents not matching
any query term score 0.
-}
score :: BM25Index -> [(Text, Double)] -> VU.Vector Double
score idx weightedTerms = runST $ do
    acc <- VUM.replicate (bm25DocCount idx) 0.0
    let termWeights = M.fromListWith max weightedTerms
        avgdl = bm25AvgDL idx
        dlFor i = fromIntegral (bm25DocLengths idx VU.! i) :: Double
    forM_ (M.toList termWeights) $ \(t, w) ->
        case M.lookup t (bm25Postings idx) of
            Nothing -> pure ()
            Just postings -> do
                let weight = w * idf idx t
                VU.forM_ postings $ \(docId, tf) -> do
                    let tfd = fromIntegral tf :: Double
                        dl = dlFor docId
                        denom = tfd + k1 * (1 - b + b * dl / avgdl)
                        contrib = weight * tfd * (k1 + 1) / denom
                    VUM.modify acc (+ contrib) docId
    VU.freeze acc

{- | The documents matching a query, best first, with their scores. The query
is one entry per word typed: the word, and the weighted terms it expands to
(itself among them when the vocabulary has it).

Documents are ordered first by how much of the query their names hold: for
each word typed, its rarity times the weight of the best of its terms a name
holds, summed over the words. The rarity is the word's own, or, for a word
the vocabulary lacks, that of its most common term: which variant a name
holds says how close it comes to the word, not how much the word matters.
So "glasswort" holds less of "glass" than "glass" does, and "elec" ranks
its completions by score rather than by how rare each one is. The score
only orders names holding as much of the query as each other, since it
favours short names: score alone let a short name holding only a variant
("Glasswort, consumption mix") beat every long name holding "glass".
Rarity keeps a rare word ahead of common ones: "bread production" holds
more of "market for bread" than any "market for coffee".
-}
ranked :: BM25Index -> [(Text, [(Text, Double)])] -> [(Int, Double)]
ranked idx query =
    sortOn key [(d, s) | (d, s) <- zip [0 ..] (VU.toList scores), s > 0]
  where
    scores :: VU.Vector Double
    scores = score idx (concatMap snd query)
    held :: IM.IntMap Double
    held = IM.unionsWith (+) (map heldOf query)
    heldOf :: (Text, [(Text, Double)]) -> IM.IntMap Double
    heldOf (_, []) = IM.empty
    heldOf (typed, terms@((t0, _) : rest)) =
        IM.fromListWith max [(d, w * rarity) | (t, w) <- terms, d <- docsOf t]
      where
        rarity :: Double
        rarity
            | M.member typed (bm25Postings idx) = idf idx typed
            | otherwise = foldr (min . idf idx . fst) (idf idx t0) rest
    docsOf :: Text -> [Int]
    docsOf t = maybe [] (map fst . VU.toList) (M.lookup t (bm25Postings idx))
    key :: (Int, Double) -> (Down Double, Down Double)
    key (d, s) = (Down (IM.findWithDefault 0 d held), Down s)

{- | How much a term tells documents apart: high for a rare term, near zero
for one in almost every document.
-}
idf :: BM25Index -> Text -> Double
idf idx t = log ((nDocs - df + 0.5) / (df + 0.5) + 1)
  where
    nDocs :: Double
    nDocs = fromIntegral (bm25DocCount idx)
    df :: Double
    df = maybe 0 (fromIntegral . VU.length) (M.lookup t (bm25Postings idx))
