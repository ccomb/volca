{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The identifier openLCA gives the product of an EcoSpold 1 process it
imported.

openLCA identifies what it reads from EcoSpold 1 by a version 3 UUID of the
fields that name it, joined by @/@: the product by its category, subcategory,
name, unit, location and whether it is infrastructure, the process by the same
fields followed by @U@ (unit process) or @S@ (system). A database built in
openLCA and written back as EcoSpold 1 keeps those identifiers as its file
names, so its processes give the fields back: a process whose identifier is
its own key says how openLCA spelled its name and its infrastructure flag.
Some builders name a process after its location (@… at grid {NG}@), the key
hashing that name.

A database none of whose processes is its own key did not come from openLCA,
and gets no key: a product key there would name nothing. The caller hands only
processes read from EcoSpold 1.
-}
module OlcaSchema.ProductKey (
    OpenLcaProduct (..),
    openLcaId,
    openLcaKey,
    productKeys,
) where

import Crypto.Hash (Digest, MD5, hash)
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Data.Word (Word8)
import EcoSpold.Common (writtenLocation)
import Numeric (readHex)
import Types (Activity (..), infrastructureClassification)

{- | openLCA's identifier for what these fields name: a version 3 UUID of their
bytes, each trimmed, joined by @/@ and lowercased, with no namespace.
-}
openLcaKey :: [Text] -> UUID
openLcaKey values = fromMaybe UUID.nil (UUID.fromByteString (BL.fromStrict (BS.pack (zipWith versioned [0 :: Int ..] (hexBytes (show digest))))))
  where
    digest :: Digest MD5
    digest = hash (TE.encodeUtf8 (T.toLower (T.intercalate "/" (map T.strip values))))
    hexBytes :: String -> [Word8]
    hexBytes hex = case hex of
        a : b : rest -> [v | (v, "") <- readHex [a, b]] <> hexBytes rest
        _ -> []
    versioned :: Int -> Word8 -> Word8
    versioned i b
        | i == 6 = (b .&. 0x0f) .|. 0x30
        | i == 8 = (b .&. 0x3f) .|. 0x80
        | otherwise = b

-- | How a process's name enters its key: as it reads, or followed by its location in braces.
data NameForm = Plain | Suffixed
    deriving (Eq, Ord, Show)

-- | The infrastructure flag a key hashes, which openLCA reads true only as @true@ or @1@.
data Infrastructure = NotInfrastructure | IsInfrastructure
    deriving (Eq, Ord, Show)

{- | How a process's location enters its key: as the reader made it, or as the
code that place stands for (@RER-CH@ for « Europe without Switzerland »). The
reader turns either spelling of the file into the place, so only the process's
identifier tells which one openLCA hashed.
-}
data Place = AsRead | AsCode
    deriving (Eq, Ord, Show)

-- | How openLCA spelled a process when it keyed it.
data Spelling = Spelling !NameForm !Infrastructure !Place
    deriving (Eq, Ord, Show)

{- | Whether a database came from openLCA, and then how its processes name
themselves: one way, or both ways as many times each, which leaves a process
its identifier does not prove with no spelling to take.
-}
data Lineage = NotFromOpenLca | FromOpenLca !NameForm | SpelledBothWays

-- | The product of a process of a database that came from openLCA, as openLCA identifies it.
data OpenLcaProduct
    = -- | under the spelling the process's own identifier proves
      Proven !UUID
    | {- | under the name and place its database's processes prove most, and the
      infrastructure flag its file states, the process's identifier proving none
      -}
      Assumed !UUID
    | -- | none: a file of several products, whose identifier openLCA keyed for one of them
      Unkeyed
    deriving (Eq, Ord, Show)

-- | The identifier openLCA gives the product, if it gives one this side can work out.
openLcaId :: OpenLcaProduct -> Maybe UUID
openLcaId = \case
    Proven key -> Just key
    Assumed key -> Just key
    Unkeyed -> Nothing

{- | The openLCA product of each process of a database, by @(activity,
product)@. None for a database that did not come from openLCA.
-}
productKeys :: [((UUID, UUID), Activity)] -> M.Map (UUID, UUID) OpenLcaProduct
productKeys processes = case lineage of
    NotFromOpenLca -> M.empty
    FromOpenLca form -> M.fromList [(key, keyed (Just form) key activity) | (key, activity) <- processes]
    SpelledBothWays -> M.fromList [(key, keyed Nothing key activity) | (key, activity) <- processes]
  where
    keyed :: Maybe NameForm -> (UUID, UUID) -> Activity -> OpenLcaProduct
    keyed form key@(act, _) activity
        | M.lookup act products /= Just 1 = Unkeyed
        | Just s <- M.lookup key proven = Proven (productKey s activity)
        | Just f <- form = Assumed (productKey (Spelling f (statedInfrastructure activity) place) activity)
        | otherwise = Unkeyed
    products :: M.Map UUID Int
    products = M.fromListWith (+) [(act, 1) | ((act, _), _) <- processes]
    proven :: M.Map (UUID, UUID) Spelling
    proven =
        M.fromList
            [ (key, s)
            | (key@(act, _), activity) <- processes
            , M.lookup act products == Just 1
            , Just s <- [provenSpelling act activity]
            ]
    lineage :: Lineage
    lineage = case (count Plain, count Suffixed) of
        (0, 0) -> NotFromOpenLca
        (plain, suffixed) -> case compare plain suffixed of
            GT -> FromOpenLca Plain
            LT -> FromOpenLca Suffixed
            EQ -> SpelledBothWays
    count :: NameForm -> Int
    count form = length [() | Spelling f _ _ <- M.elems proven, f == form]
    {- How the database's processes at a place that has a code prove it hashed:
    elsewhere both spellings are one. With no such process, or as many each
    way, the place as read, which is how a file that writes no code spells it. -}
    place :: Place
    place
        | told AsCode > told AsRead = AsCode
        | otherwise = AsRead
    told :: Place -> Int
    told p =
        length
            [ ()
            | (key, Spelling _ _ q) <- M.toList proven
            , q == p
            , Just activity <- [lookup key processes]
            , writtenLocation (activityLocation activity) /= activityLocation activity
            ]

-- | The spelling under which a process's identifier is its own key, if any.
provenSpelling :: UUID -> Activity -> Maybe Spelling
provenSpelling act activity =
    find
        (\s -> any (\kind -> openLcaKey (fields s activity <> [kind]) == act) ["U", "S"])
        [Spelling form infra place | form <- [Suffixed, Plain], infra <- [NotInfrastructure, IsInfrastructure], place <- [AsRead, AsCode]]

-- | The infrastructure flag the process's file states.
statedInfrastructure :: Activity -> Infrastructure
statedInfrastructure activity
    | M.lookup infrastructureClassification (activityClassification activity) == Just "true" = IsInfrastructure
    | otherwise = NotInfrastructure

productKey :: Spelling -> Activity -> UUID
productKey s activity = openLcaKey (fields s activity)

-- | The fields openLCA keys a product by: category, subcategory, name, unit, location, infrastructure.
fields :: Spelling -> Activity -> [Text]
fields (Spelling form infra place) activity =
    [ M.findWithDefault "" "Category" (activityClassification activity)
    , M.findWithDefault "" "SubCategory" (activityClassification activity)
    , named form
    , activityUnit activity
    , location
    , case infra of
        NotInfrastructure -> "false"
        IsInfrastructure -> "true"
    ]
  where
    location = case place of
        AsRead -> activityLocation activity
        AsCode -> writtenLocation (activityLocation activity)
    named :: NameForm -> Text
    named Plain = activityName activity
    named Suffixed = activityName activity <> " {" <> location <> "}"
