{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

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
and gets no key: a product key there would name nothing.
-}
module OlcaSchema.ProductKey (
    OpenLcaProduct (..),
    openLcaKey,
    productKeys,
) where

import Crypto.Hash (Digest, MD5, hash)
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Data.Word (Word8)
import Numeric (readHex)
import Types (Activity (..))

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

-- | How openLCA spelled a process when it keyed it.
data Spelling = Spelling !NameForm !Infrastructure
    deriving (Eq, Ord, Show)

{- | Whether a database came from openLCA, and then how its processes name
themselves. The product key exists only under 'FromOpenLca'.
-}
data Lineage = NotFromOpenLca | FromOpenLca !NameForm

-- | The product of a process of a database that came from openLCA, as openLCA identifies it.
data OpenLcaProduct
    = -- | under the spelling the process's own identifier proves
      Proven !UUID
    | -- | under the database's spelling, the process's identifier proving none
      Assumed !UUID
    | -- | none: a file of several products, whose identifier openLCA keyed for one of them
      Unkeyed
    deriving (Eq, Ord, Show)

{- | The openLCA product of each process of a database, by @(activity,
product)@. None for a database that did not come from openLCA.
-}
productKeys :: [((UUID, UUID), Activity)] -> M.Map (UUID, UUID) OpenLcaProduct
productKeys processes = case lineage of
    NotFromOpenLca -> M.empty
    FromOpenLca form ->
        M.fromList
            [ (key, made)
            | (key@(act, _), activity) <- processes
            , let made
                    | M.lookup act products /= Just 1 = Unkeyed
                    | Just s <- M.lookup act proven = Proven (productKey s activity)
                    | otherwise = Assumed (productKey (Spelling form NotInfrastructure) activity)
            ]
  where
    products :: M.Map UUID Int
    products = M.fromListWith (+) [(act, 1) | ((act, _), _) <- processes]
    proven :: M.Map UUID Spelling
    proven = M.fromList (mapMaybe (\((act, _), activity) -> (act,) <$> provenSpelling act activity) processes)
    lineage :: Lineage
    lineage = case M.toList (M.fromListWith (+) [(form, 1 :: Int) | Spelling form _ <- M.elems proven]) of
        [] -> NotFromOpenLca
        counted -> FromOpenLca (fst (foldr1 (\a b -> if snd a >= snd b then a else b) counted))

-- | The spelling under which a process's identifier is its own key, if any.
provenSpelling :: UUID -> Activity -> Maybe Spelling
provenSpelling act activity
    -- Only EcoSpold 1 states a category: the processes of other formats are spared the hashing.
    | M.notMember "Category" (activityClassification activity) = Nothing
    | otherwise =
        find
            (\s -> any (\kind -> openLcaKey (fields s activity <> [kind]) == act) ["U", "S"])
            [Spelling form infra | form <- [Suffixed, Plain], infra <- [NotInfrastructure, IsInfrastructure]]

productKey :: Spelling -> Activity -> UUID
productKey s activity = openLcaKey (fields s activity)

-- | The fields openLCA keys a product by: category, subcategory, name, unit, location, infrastructure.
fields :: Spelling -> Activity -> [Text]
fields (Spelling form infra) activity =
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
    location = activityLocation activity
    named :: NameForm -> Text
    named Plain = activityName activity
    named Suffixed = activityName activity <> " {" <> location <> "}"
