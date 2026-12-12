{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Canonical flow registry – foundation.

This module owns the entity-resolution core of the canonical flow registry:
given undirected @SameAs@ assertions between flow identities, it computes the
equivalence classes (connected components / transitive closure) – the "set of
sets" that unifies a substance's many names across nomenclatures (ILCD,
ecoinvent, SimaPro, BAFU).

Identity is currently resolved by name pairs (see "SynonymDB"). The typed,
provenanced edge layer (Subsumes / ProxyFor split-ratios, and CAS/UUID anchor
nodes that fuse a substance's names across sources) builds on top of this
closure primitive – none of which changes the primitive itself.
-}
module SubstanceRegistry (
    -- * Closure primitive
    equivalenceClasses,

    -- * Typed-edge model (the registry's substance layer)
    CASNumber,
    FlowUUID (..),
    NormName (..),
    SourceId (..),
    SplitWeight (..),
    ConversionFactor (..),
    ClassId (..),
    SubstanceKey (..),
    Relation (..),
    SubstanceEdge (..),
    ClassResult (..),
    classesFromEdges,

    -- * Reading a CAS field
    Cas (..),
    CasDefect (..),
    readCas,
    validCas,
    statedCas,
    casText,
    casDefectText,

    -- * CAS enrichment
    casBindings,
    casBindingsFromEdges,

    -- * On-disk format
    parseSubstanceEdges,
) where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.ByteString.Lazy as BL
import Data.Char (digitToInt, intToDigit, isDigit, isSpace)
import Data.Csv (HasHeader (..), decode)
import qualified Data.Graph as G
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.OpenApi (ToSchema (..))
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import Data.Store (Store)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Tree as Tree
import Data.UUID (UUID, fromText)
import qualified Data.Vector as V
import GHC.Generics (Generic)
import Text.Read (readMaybe)

{- | Connected components of the undirected graph whose edges are the given
@SameAs@ pairs. Each component is the transitive closure of the identities
reachable through those pairs: @A↔B@ and @B↔C@ ⟹ one class @{A,B,C}@.

Only identities that appear in at least one pair are returned; an isolated
identity has no class here. Order within and across classes is unspecified.

Computed via 'Data.Graph' connected components – linear in vertices + edges, so
it scales to the hundreds of thousands of pairs a method's auto-extracted
synonyms produce. (A hand-rolled persistent-'Map' union-find without path
compression did not: it went quadratic on long chains and stalled method load
for minutes.)
-}
equivalenceClasses :: forall a. (Ord a) => [(a, a)] -> [[a]]
equivalenceClasses pairs =
    map (map nodeOf . Tree.flatten) (G.components graph)
  where
    elems :: [a]
    elems = S.toList $ S.fromList $ concatMap (\(a, b) -> [a, b]) pairs

    adjacency :: Map a [a]
    adjacency = M.fromListWith (++) $ concatMap (\(a, b) -> [(a, [b]), (b, [a])]) pairs

    (graph, fromVertex, _) =
        G.graphFromEdges [(x, x, M.findWithDefault [] x adjacency) | x <- elems]

    nodeOf :: G.Vertex -> a
    nodeOf v = let (n, _, _) = fromVertex v in n

{- | A CAS registry number (e.g. @50-00-0@), a global substance anchor. Always in
canonical spelling, with the check digit its other digits call for: its
constructor stays in here, so 'readCas' is the only way to one.
-}
newtype CASNumber = CASNumber Text
    deriving (Eq, Ord, Show, Generic, NFData, Store)

-- | An elementary-flow UUID. Globally unique, so also a global anchor.
newtype FlowUUID = FlowUUID UUID
    deriving (Eq, Ord, Show)

{- | A normalized flow name (the output of @SynonymDB.normalizeName@). A bare
name is only meaningful within the source that uses it, hence 'ByName' scopes it
by 'SourceId'.
-}
newtype NormName = NormName Text
    deriving (Eq, Ord, Show)

-- | A flow-definition source/version, e.g. @ecoinvent-3.11@, @ef-3.1-jrc@.
newtype SourceId = SourceId Text
    deriving (Eq, Ord, Show)

-- | A derived class identity (a representative member is chosen for display).
newtype ClassId = ClassId Int
    deriving (Eq, Ord, Show)

{- | How a source identifies a substance occurrence. CAS and UUID are /global/
anchors – the same value from any source is the same node, which is exactly what
makes the CAS bridge fall out of closure for free (two flows sharing a CAS share
the node, no edge needed). A bare name collides across sources, so 'ByName' is
scoped by its 'SourceId'.
-}
data SubstanceKey
    = ByCAS !CASNumber
    | ByUUID !FlowUUID
    | ByName !SourceId !NormName
    deriving (Eq, Ord, Show)

{- | A narrower flow's share of a broader one in a 'Subsumes' fan-out; the
siblings under one parent are expected to sum to ~1.
-}
newtype SplitWeight = SplitWeight Double
    deriving (Eq, Show)

-- | A unit/scale factor carried by a 'ProxyFor' stand-in.
newtype ConversionFactor = ConversionFactor Double
    deriving (Eq, Show)

{- | A typed relation between two substance anchors. Only 'SameAs' forms
equivalence classes; 'Subsumes' (broader ⊃ narrower, weighted) and 'ProxyFor'
(approximate, scaled) are a separate directional layer consumed at score time;
'DistinctFrom' is recorded negative evidence that blocks accidental closure.

The weight lives inside 'Subsumes' and the factor inside 'ProxyFor', so a
'SameAs' can never carry a scale – that would contradict "identical".
-}
data Relation
    = SameAs
    | Subsumes !SplitWeight
    | ProxyFor !ConversionFactor
    | DistinctFrom
    deriving (Eq, Show)

-- | One typed assertion relating two substance anchors.
data SubstanceEdge = SubstanceEdge
    { seFrom :: !SubstanceKey
    , seTo :: !SubstanceKey
    , seRelation :: !Relation
    }
    deriving (Eq, Show)

{- | Resolving a set of edges yields the @SameAs@-closure classes plus any
'DistinctFrom' the closure /violated/ (two keys declared distinct that some
@SameAs@ chain nonetheless merged). A contradicting edge set is a data bug to
fix, so conflicts are surfaced here, never silently resolved.
-}
data ClassResult = ClassResult
    { crClasses :: ![[SubstanceKey]]
    , crConflicts :: ![(SubstanceKey, SubstanceKey)]
    }
    deriving (Eq, Show)

{- | Resolve typed edges into substance classes. Classes are the transitive
closure of the @SameAs@ edges /only/; 'Subsumes' and 'ProxyFor' connect distinct
classes and are ignored here (a later score-time layer applies them). Each
'DistinctFrom' whose endpoints the @SameAs@ closure placed in one class is
reported in 'crConflicts'.
-}
classesFromEdges :: [SubstanceEdge] -> ClassResult
classesFromEdges edges = ClassResult classes conflicts
  where
    classes = equivalenceClasses [(seFrom e, seTo e) | e <- edges, seRelation e == SameAs]
    classOf = M.fromList [(k, i) | (i, ks) <- zip [0 :: Int ..] classes, k <- ks]
    conflicts =
        [ (a, b)
        | e <- edges
        , seRelation e == DistinctFrom
        , let a = seFrom e
        , let b = seTo e
        , Just ia <- [M.lookup a classOf]
        , Just ib <- [M.lookup b classOf]
        , ia == ib
        ]

{- | Name→CAS identities asserted by @SameAs@ edges that link a name anchor to
a CAS anchor (in either direction). CAS is a /global/ anchor, so the binding
applies to a flow of that name in any source – the edge's 'SourceId' is
provenance, not a gate (mirroring how the @ProxyFor@ fan-out matches names
globally). A name bound to two distinct CAS is a data conflict, returned in the
second component rather than silently resolved (the first wins, but the caller
is told).
-}
casBindingsFromEdges :: [SubstanceEdge] -> (Map NormName CASNumber, [(NormName, (CASNumber, CASNumber))])
casBindingsFromEdges edges = casBindings pairs
  where
    pairs =
        [ nc
        | e <- edges
        , seRelation e == SameAs
        , nc <- nameCasPair (seFrom e) (seTo e)
        ]
    nameCasPair (ByName _ n) (ByCAS c) = [(n, c)]
    nameCasPair (ByCAS c) (ByName _ n) = [(n, c)]
    nameCasPair _ _ = []

{- | What a CAS field says: nothing, a CAS registry number, or text that is not
one. A field is read once into this, so that a consumer says what it does with
each of the three rather than checking a string again.

@0@ is not "no CAS": a source with nothing to say leaves the field out, so a
written @0@ is an error of the source, and stays visible as one.
-}
data Cas
    = CasAbsent
    | -- | Always in canonical spelling: 'readCas' is what makes one.
      CasValid !CASNumber
    | -- | The text as the source wrote it, and what is wrong with it.
      CasInvalid !Text !CasDefect
    deriving (Eq, Show, Generic, NFData, Store)

{- | What several statements of one flow's CAS come to: a number before a text
that is not one, and either before nothing; between two of a kind, the left
one. A source that errs on one line and is right on another is right.
-}
instance Semigroup Cas where
    a@(CasValid _) <> _ = a
    a@(CasInvalid _ _) <> b = case b of
        CasValid _ -> b
        CasInvalid _ _ -> a
        CasAbsent -> a
    CasAbsent <> b = b

instance Monoid Cas where
    mempty = CasAbsent

-- | The text a flow states ('statedCas'), or null.
instance ToJSON Cas where
    toJSON = toJSON . statedCas
    toEncoding = toEncoding . statedCas

instance FromJSON Cas where
    parseJSON = fmap (maybe CasAbsent readCas) . parseJSON
    omittedField = Just CasAbsent

instance ToSchema Cas where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy (Maybe Text))

-- | Why a text is not a CAS registry number.
data CasDefect
    = -- | Not @registry-group-check@ with a two to seven digit registry, even read tolerantly.
      NotACasShape
    | -- | The shape of one, as read, whose check digit is not the one its other digits call for.
      WrongCheckDigit !Text !Int
    deriving (Eq, Show, Generic, NFData, Store)

{- | Read a CAS field, tolerant of the ways sources spell a correct number:
blanks, typographic dashes and a zero-padded registry (@007446-09-5@). Each of
these has one reading, and the check digit confirms it, so the number is taken
in its canonical spelling. Nothing else is guessed at. A number whose check
digit disagrees is invalid, however close it looks. So is one without hyphens:
one integer in ten passes the check digit by chance, so a stray number would be
taken for a substance.
-}
readCas :: Text -> Cas
readCas raw
    | T.null cleaned = CasAbsent
    | otherwise = case T.splitOn "-" cleaned of
        [registry, group, check] -> fromParts registry group check
        _ -> CasInvalid raw NotACasShape
  where
    cleaned :: Text
    cleaned = T.map dash (T.filter (not . isSpace) raw)
    dash :: Char -> Char
    dash c = if c `elem` ("\x2010\x2011\x2012\x2013\x2014\x2212" :: String) then '-' else c
    unpadded :: Text -> Text
    unpadded = T.dropWhile (== '0')
    fromParts :: Text -> Text -> Text -> Cas
    fromParts registry group check
        | registryLength >= 2
        , registryLength <= 7
        , T.length group == 2
        , T.length check == 1
        , T.all isDigit (registry <> group <> check) =
            let canonical = unpadded registry <> "-" <> group <> "-" <> check
                expected = sum (zipWith (*) [1 ..] (reverse (map digitToInt (T.unpack (unpadded registry <> group))))) `mod` 10
             in if T.singleton (intToDigit expected) == check
                    then CasValid (CASNumber canonical)
                    else CasInvalid raw (WrongCheckDigit canonical expected)
        | otherwise = CasInvalid raw NotACasShape
      where
        registryLength = T.length (unpadded registry)

-- | The CAS registry number, when the field holds one: what identifies a substance, and what an export writes.
validCas :: Cas -> Maybe CASNumber
validCas = \case
    CasValid number -> Just number
    CasInvalid _ _ -> Nothing
    CasAbsent -> Nothing

-- | What the field says, right or wrong, as a reader is shown it: a number in canonical spelling, or the source's own text.
statedCas :: Cas -> Maybe Text
statedCas = \case
    CasValid number -> Just (casText number)
    CasInvalid raw _ -> Just raw
    CasAbsent -> Nothing

-- | A CAS registry number as it is written: canonical spelling.
casText :: CASNumber -> Text
casText (CASNumber cas) = cas

-- | Why a text is not a CAS registry number, as a reader is told.
casDefectText :: Text -> CasDefect -> Text
casDefectText raw = \case
    NotACasShape -> quoted raw <> " is not a CAS registry number: one is written digits-two digits-check digit, as 7446-09-5"
    WrongCheckDigit asRead expected
        | asRead == T.strip raw -> quoted raw <> " is not a CAS registry number: its check digit should be " <> T.pack (show expected)
        | otherwise -> quoted raw <> " is not a CAS registry number: read as " <> asRead <> ", its check digit should be " <> T.pack (show expected)
  where
    quoted :: Text -> Text
    quoted t = "\"" <> t <> "\""

{- | Fold name→CAS pairs into bindings under the registry's conflict rule: the
first binding of a name wins, and a later pair binding the same name to a
/different/ CAS comes back as a conflict for the caller to report – never
resolved silently.
-}
casBindings :: (Eq cas) => [(NormName, cas)] -> (Map NormName cas, [(NormName, (cas, cas))])
casBindings = foldl' (flip insert) (M.empty, [])
  where
    insert (n, c) (m, conflicts) =
        case M.lookup n m of
            Nothing -> (M.insert n c m, conflicts)
            Just c'
                | c' == c -> (m, conflicts)
                | otherwise -> (m, (n, (c', c)) : conflicts)

{- | Parse @substance_edges.csv@ into typed edges. Eight columns, with a header:

@
from_keytype,from_source,from_key,to_keytype,to_source,to_key,relation,scale
@

* @keytype@ ∈ @cas@ | @uuid@ | @name@. @cas@/@uuid@ are global anchors, so their
  @source@ column is an optional annotation (ignored); @name@ collides across
  sources, so its @source@ is required.
* @relation@ ∈ @sameas@ | @subsumes@ | @proxyfor@ | @distinctfrom@. @scale@ holds
  the 'Subsumes' split weight in @(0,1]@ or the non-zero 'ProxyFor' conversion
  factor, and must be empty for @sameas@/@distinctfrom@ – a scale on an identity
  would contradict it.

A name passes through the normalizer given, which lives in a module this one
would otherwise have to import. A CAS key must be a CAS registry number: an edge
on a text that is not one would reach no flow. Every malformed row is surfaced as a @Left@ carrying its
line number – nothing is dropped.
-}
parseSubstanceEdges :: (Text -> NormName) -> BL.ByteString -> Either Text [SubstanceEdge]
parseSubstanceEdges normalized csvData =
    case decode HasHeader csvData of
        Left err -> Left (T.pack ("substance_edges.csv parse error: " <> err))
        Right rows ->
            traverse parseRow $
                zip [2 :: Int ..] (map V.toList (V.toList (rows :: V.Vector (V.Vector Text))))
  where
    parseRow (n, [fkt, fsrc, fkey, tkt, tsrc, tkey, rel, scale]) =
        SubstanceEdge
            <$> parseKey n fkt fsrc fkey
            <*> parseKey n tkt tsrc tkey
            <*> parseRelation n rel scale
    parseRow (n, fields) =
        Left (rowErr n ("expected 8 fields, got " <> T.pack (show (length fields))))

    parseKey n kt src key =
        case T.toLower (T.strip kt) of
            "cas" -> case readCas key of
                CasValid number -> Right (ByCAS number)
                CasInvalid raw defect -> Left (rowErr n (casDefectText raw defect))
                CasAbsent -> Left (rowErr n "cas key is empty")
            "uuid" -> case fromText (T.strip key) of
                Just u -> Right (ByUUID (FlowUUID u))
                Nothing -> Left (rowErr n ("invalid UUID '" <> T.strip key <> "'"))
            "name"
                | T.null (T.strip src) -> Left (rowErr n "name key needs a source")
                | otherwise -> Right (ByName (SourceId (T.strip src)) (normalized key))
            other -> Left (rowErr n ("unknown key type '" <> other <> "' (cas|uuid|name)"))

    parseRelation n rel scale =
        case (T.toLower (T.strip rel), T.strip scale) of
            ("sameas", "") -> Right SameAs
            ("sameas", _) -> Left (rowErr n "sameas takes no scale")
            ("distinctfrom", "") -> Right DistinctFrom
            ("distinctfrom", _) -> Left (rowErr n "distinctfrom takes no scale")
            ("subsumes", s) -> Subsumes . SplitWeight <$> parseWeight n s
            ("proxyfor", s) -> ProxyFor . ConversionFactor <$> parseFactor n s
            (other, _) -> Left (rowErr n ("unknown relation '" <> other <> "' (sameas|subsumes|proxyfor|distinctfrom)"))

    parseWeight n s = do
        w <- parseScale n "subsumes weight" s
        if w > 0 && w <= 1 then Right w else Left (rowErr n "subsumes weight must be in (0,1]")

    parseFactor n s = do
        f <- parseScale n "proxyfor factor" s
        if f /= 0 then Right f else Left (rowErr n "proxyfor factor must be non-zero")

    parseScale :: Int -> Text -> Text -> Either Text Double
    parseScale n what s
        | T.null s = Left (rowErr n (what <> " is required"))
        | otherwise = maybe (Left (rowErr n ("invalid " <> what <> " '" <> s <> "'"))) Right (readMaybe (T.unpack s))

    rowErr n msg = T.pack ("substance_edges.csv row " <> show n <> ": ") <> msg
