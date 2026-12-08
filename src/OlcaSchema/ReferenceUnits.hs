{-# LANGUAGE OverloadedStrings #-}

{- | openLCA's reference unit groups, flow properties and units, under the
identifiers every openLCA database holds them by.

A package that writes its own groups writes units no openLCA database knows: a
line it imports beside a flow the database already holds then reads in no unit
of that flow. Written under these identifiers, the line's unit is one of the
flow's, whatever property the database gave it.
-}
module OlcaSchema.ReferenceUnits (
    ReferenceGroup (..),
    ReferenceUnit (..),
    parseReferenceUnits,
    shippedReferenceUnits,
    referenceUnitFor,
) where

import Builtin (builtinOpenLcaUnits)
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromRight)
import Data.Indexing (groupInOrder)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Text.Read (readMaybe)
import UnitConversion (UnitConfig, UnitDef (..), lookupUnitDef)

-- | A unit group, the flow property it serves by default, and its units, the reference first.
data ReferenceGroup = ReferenceGroup
    { rgId :: !UUID
    , rgName :: !Text
    , rgProperty :: !UUID
    , rgPropertyName :: !Text
    , rgReference :: !ReferenceUnit
    , rgOthers :: ![ReferenceUnit]
    }
    deriving (Eq, Show)

-- | A unit, and how many of its group's reference unit one of it is.
data ReferenceUnit = ReferenceUnit
    { ruId :: !UUID
    , ruName :: !Text
    , ruFactor :: !Double
    }
    deriving (Eq, Show)

data Row = Row
    { rowGroup :: !(UUID, Text, UUID, Text)
    , rowUnit :: !ReferenceUnit
    , rowReference :: !Bool
    }

{- | One row per unit: group id and name, property id and name, unit id and
name, factor, and whether the unit is its group's reference. A group with no
reference unit, or with two, is refused.
-}
parseReferenceUnits :: BL.ByteString -> Either Text [ReferenceGroup]
parseReferenceUnits raw = traverse row (drop 1 (filter (not . T.null) (map T.strip (T.lines (TE.decodeUtf8With TEE.lenientDecode (BL.toStrict raw)))))) >>= traverse group . M.toList . groupInOrder . map (\r -> (rowGroup r, r))
  where
    row line = case map T.strip (T.splitOn "," line) of
        [gid, gname, pid, pname, uid, uname, factor, isRef] -> do
            g <- uuid gid
            p <- uuid pid
            u <- uuid uid
            f <- maybe (Left ("openLCA unit " <> uname <> ": factor " <> factor <> " is not a number")) Right (readMaybe (T.unpack factor))
            pure Row{rowGroup = (g, gname, p, pname), rowUnit = ReferenceUnit u uname f, rowReference = isRef == "true"}
        cells -> Left ("a row of openLCA's units holds " <> T.pack (show (length cells)) <> " columns, not 8: " <> line)
    uuid t = maybe (Left ("not an identifier: " <> t)) Right (UUID.fromText t)
    group ((g, gname, p, pname), rows) = case NE.partition rowReference rows of
        ([r], others) -> Right (ReferenceGroup g gname p pname (rowUnit r) (map rowUnit others))
        (refs, _) -> Left ("openLCA's group " <> gname <> " has " <> T.pack (show (length refs)) <> " reference units, not 1")

{- | The table the binary carries. 'ReferenceUnitsSpec' reads it, so a broken
row fails a test rather than leave every unit minted.
-}
shippedReferenceUnits :: [ReferenceGroup]
shippedReferenceUnits = fromRight [] (parseReferenceUnits builtinOpenLcaUnits)

{- | The openLCA unit a unit of the engine is written as, with its group: the
unit of the same name, else the unit measuring the same quantity by the same
factor, a group's reference unit before any other. Nothing where no unit
matches, or where two do and none is a reference.
-}
referenceUnitFor :: UnitConfig -> [ReferenceGroup] -> Text -> Maybe (ReferenceGroup, ReferenceUnit)
referenceUnitFor cfg groups name = case [m | m@(_, u) <- members, ruName u == name] of
    [m] -> Just m
    _ -> do
        UnitDef dim factor <- lookupUnitDef cfg name
        let same = [(g, u, isRef) | (g, u, isRef) <- flagged, Just (UnitDef d f) <- [lookupUnitDef cfg (ruName u)], d == dim, close f factor]
        case ([(g, u) | (g, u, True) <- same], same) of
            ([m], _) -> Just m
            ([], [(g, u, _)]) -> Just (g, u)
            _ -> Nothing
  where
    flagged = [(g, u, isRef) | g <- groups, (u, isRef) <- (rgReference g, True) : [(o, False) | o <- rgOthers g]]
    members = [(g, u) | (g, u, _) <- flagged]
    close a b = abs (a - b) <= 1e-9 * max (abs a) (abs b)
