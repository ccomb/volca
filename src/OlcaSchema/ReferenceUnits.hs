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
    PropertyKind (..),
    WrittenUnit (..),
    parseReferenceUnits,
    shippedReferenceUnits,
    referenceUnitFor,
) where

import Builtin (builtinOpenLcaUnits)
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromRight)
import Data.Indexing (groupInOrder)
import Data.List (nub)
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
    , rgPropertyKind :: !PropertyKind
    , rgReference :: !ReferenceUnit
    , rgOthers :: ![ReferenceUnit]
    }
    deriving (Eq, Show)

-- | What a flow property measures: a physical quantity, or a value in money.
data PropertyKind = PhysicalQuantity | EconomicQuantity
    deriving (Eq, Ord, Show)

-- | A unit, and how many of its group's reference unit one of it is.
data ReferenceUnit = ReferenceUnit
    { ruId :: !UUID
    , ruName :: !Text
    , ruFactor :: !Double
    }
    deriving (Eq, Show)

-- | A unit of the engine as a package writes it: an openLCA unit, and the group holding it.
data WrittenUnit = WrittenUnit
    { wuGroup :: !ReferenceGroup
    , wuUnit :: !ReferenceUnit
    }
    deriving (Eq, Show)

-- | A group as each of its rows repeats it.
data GroupHead = GroupHead
    { ghId :: !UUID
    , ghName :: !Text
    , ghProperty :: !UUID
    , ghPropertyName :: !Text
    , ghPropertyKind :: !PropertyKind
    }
    deriving (Eq, Ord)

-- | Whether a unit is its group's reference.
data Role = Reference | Other
    deriving (Eq)

data Row = Row
    { rowGroup :: !GroupHead
    , rowUnit :: !ReferenceUnit
    , rowRole :: !Role
    }

{- | One row per unit: group id and name, property id, name and kind, unit id
and name, factor, and whether the unit is its group's reference. A group with
no reference unit, or with two, is refused.
-}
parseReferenceUnits :: BL.ByteString -> Either Text [ReferenceGroup]
parseReferenceUnits raw = do
    rows <- traverse row (drop 1 dataLines)
    traverse group (M.toList (groupInOrder [(rowGroup r, r) | r <- rows]))
  where
    dataLines :: [Text]
    dataLines = filter (not . T.null) (map T.strip (T.lines (TE.decodeUtf8With TEE.lenientDecode (BL.toStrict raw))))
    row :: Text -> Either Text Row
    row line = case map T.strip (T.splitOn "," line) of
        [gid, gname, pid, pname, pkind, uid, uname, factor, isRef] -> do
            g <- uuid gid
            p <- uuid pid
            u <- uuid uid
            kind <- case pkind of
                "physical" -> Right PhysicalQuantity
                "economic" -> Right EconomicQuantity
                other -> Left ("openLCA property " <> pname <> ": kind " <> other <> " is neither physical nor economic")
            f <- maybe (Left ("openLCA unit " <> uname <> ": factor " <> factor <> " is not a number")) Right (readMaybe (T.unpack factor))
            pure Row{rowGroup = GroupHead g gname p pname kind, rowUnit = ReferenceUnit u uname f, rowRole = if isRef == "true" then Reference else Other}
        cells -> Left ("a row of openLCA's units holds " <> T.pack (show (length cells)) <> " columns, not 9: " <> line)
    uuid :: Text -> Either Text UUID
    uuid t = maybe (Left ("not an identifier: " <> t)) Right (UUID.fromText t)
    group :: (GroupHead, NE.NonEmpty Row) -> Either Text ReferenceGroup
    group (h, rows) = case NE.partition ((== Reference) . rowRole) rows of
        ([r], others) -> Right (ReferenceGroup (ghId h) (ghName h) (ghProperty h) (ghPropertyName h) (ghPropertyKind h) (rowUnit r) (map rowUnit others))
        (refs, _) -> Left ("openLCA's group " <> ghName h <> " has " <> T.pack (show (length refs)) <> " reference units, not 1")

{- | The table the binary carries. 'ReferenceUnitsSpec' reads it, so a broken
row fails a test rather than leave every unit minted.
-}
shippedReferenceUnits :: [ReferenceGroup]
shippedReferenceUnits = fromRight [] (parseReferenceUnits builtinOpenLcaUnits)

{- | The openLCA unit a unit of the engine is written as: the unit of the same
name, else a unit measuring the same quantity by the same factor. Two such
units of one group are one unit under two spellings (@l@ and @dm3@), and the
group's first is taken; across groups, a group's reference unit is, and
Nothing where none or two are.
-}
referenceUnitFor :: UnitConfig -> [ReferenceGroup] -> Text -> Maybe WrittenUnit
referenceUnitFor cfg groups name = case [m | m@(WrittenUnit _ u, _) <- members, ruName u == name] of
    [(m, _)] -> Just m
    _ -> do
        UnitDef dim factor <- lookupUnitDef cfg name
        let same = [(m, role) | (m@(WrittenUnit _ u), role) <- members, Just (UnitDef d f) <- [lookupUnitDef cfg (ruName u)], d == dim, close f factor]
        case (nub [rgId (wuGroup m) | (m, _) <- same], [m | (m, Reference) <- same], same) of
            ([_], _, (m, _) : _) -> Just m
            (_, [m], _) -> Just m
            _ -> Nothing
  where
    members :: [(WrittenUnit, Role)]
    members = [(WrittenUnit g u, role) | g <- groups, (u, role) <- (rgReference g, Reference) : [(o, Other) | o <- rgOthers g]]
    close :: Double -> Double -> Bool
    close a b = abs (a - b) <= 1e-9 * max (abs a) (abs b)
