{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.Line
Description : The lines of a process written here, and the units they are stated in

What a line to a supplier, a waste to a treatment, an emission or a product
looks like once everything about it is known: which product, which supplier,
how much, in which unit row. Finding those out, and refusing what cannot be
found, is the work of who writes the line ("Database.Author").
-}
module Database.Line (
    -- * The units a database records
    UnitTable,
    unitTable,
    unitConfigOf,
    unitRowsOf,
    recordsSpelling,
    unitsMeant,
    lookupUnit,
    unitRefusal,
    sameUnit,

    -- * The lines of a process
    isUsableAmount,
    Bought (..),
    boughtFrom,
    recorded,
    Quantity (..),
    supplierLine,
    treatmentLine,
    flowLine,
    productLine,
    productFlowOf,

    -- * The process they make
    ProcessTexts (..),
    buildActivity,
) where

import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

import Database.ActivityEntry (ActivityEntry, applyEntries)
import Database.RecipeFile (SupplierHome (..))
import SubstanceRegistry (Cas (..))
import Types (
    Activity (..),
    BioDirection,
    BiosphereFlow (..),
    Exchange (..),
    ProcessRef (..),
    RecordedSupplier (..),
    SupplierClaim (..),
    TechRole (..),
    TechnosphereFlow (..),
    UUID,
    Unit (..),
    UnitDB,
    declaredLocationSource,
    noDates,
    noEdition,
    noProperties,
    noQualityRating,
    packExchanges,
 )
import UnitConversion (UnitConfig, UnitReading (..), convertUnit, readUnit, unitKey)

-- ---------------------------------------------------------------------------
-- The units a database records
-- ---------------------------------------------------------------------------

-- | The unit rows of a database under the conversion table, indexed once for every line that reads them.
data UnitTable = UnitTable
    { utConfig :: !UnitConfig
    , utRows :: !UnitDB
    , utIndex :: M.Map Text (UUID, Text)
    -- ^ Each row by the key of its name and of its symbol. Left lazy: most tables are built for one question.
    }

{- | Names and symbols both resolve, so @kilogram@ and @kg@ reach the same row;
a name wins over a symbol when a database happens to use one string for both.
-}
unitTable :: UnitConfig -> UnitDB -> UnitTable
unitTable cfg units =
    UnitTable
        { utConfig = cfg
        , utRows = units
        , utIndex =
            M.fromList
                [ (unitKey cfg key, (unitId u, unitName u))
                | u <- M.elems units
                , key <- [unitSymbol u, unitName u]
                , not (T.null (T.strip key))
                ]
        }

unitConfigOf :: UnitTable -> UnitConfig
unitConfigOf = utConfig

unitRowsOf :: UnitTable -> UnitDB
unitRowsOf = utRows

-- | Whether a row is filed under this very spelling, equal units aside.
recordsSpelling :: UnitTable -> Text -> Bool
recordsSpelling table spelling = M.member (unitKey (utConfig table) spelling) (utIndex table)

{- | The units of this database a spelling names: the one filed under that
spelling, or else every one it equals at factor 1.

The second half is what lets an author write @L@ against a database that
records @l@, or @kg⋅km@ against one that records @kgkm@: the table holds each
spelling as a row of its own, so the spellings no longer meet on a key, but
they are one unit and nothing needs converting. Two units of the database
answering that way are two answers, and 'unitRefusal' names them.
-}
unitsMeant :: UnitTable -> Text -> [(UUID, Text)]
unitsMeant (UnitTable cfg _ index) stated =
    maybe (nub [unit | (key, unit) <- M.toList index, sameUnit cfg stated key]) pure (M.lookup (unitKey cfg stated) index)

-- | Resolve a unit the author names to the identifier an exchange carries, plus the canonical name of that unit.
lookupUnit :: UnitTable -> Text -> Maybe (UUID, Text)
lookupUnit table stated = case unitsMeant table stated of
    [found] -> Just found
    _ -> Nothing

{- | Why the unit an author named could not be resolved, in the reader's terms.

'lookupUnit' answers 'Nothing' for two different reasons, and calling both
"unknown" hides the one that can be acted on: a spelling the unit table cannot
settle has candidates, and naming them is the whole point of refusing it.
-}
unitRefusal :: UnitTable -> Text -> Text
unitRefusal table stated = case readUnit (utConfig table) stated of
    ReadAmbiguous a b rest -> couldBe (a : b : rest)
    ReadExact _ -> unrecorded
    ReadRespelt _ _ -> unrecorded
    ReadUnknown -> "unknown unit " <> quoted stated
  where
    -- The table knows the unit, so what is missing is a row of this database.
    unrecorded :: Text
    unrecorded = case map snd (unitsMeant table stated) of
        names@(_ : _ : _) -> couldBe names
        _ -> "this database records no unit " <> quoted stated <> " nor one equal to it"

    couldBe :: [Text] -> Text
    couldBe names = "unit " <> quoted stated <> " could be " <> T.intercalate " or " (map quoted names)

    quoted :: Text -> Text
    quoted u = "\"" <> u <> "\""

{- | Whether two unit names denote the same unit, spelling aside.

Two databases keep two unit tables, so one unit can be written @kg@ in one and
@kilogram@ in the other. What decides is the factor between them, not the
string.
-}
sameUnit :: UnitConfig -> Text -> Text -> Bool
sameUnit cfg stated other =
    unitKey cfg stated == unitKey cfg other
        || maybe False (\factor -> abs (factor - 1) < 1e-12) (convertUnit cfg stated other 1)

-- ---------------------------------------------------------------------------
-- The lines of a process
-- ---------------------------------------------------------------------------

{- | An amount that can carry information: finite, and not zero. A zero
exchange is not a measurement of nothing, it is a line that should not have
been written – and it would divide into a zero normalization factor.
-}
isUsableAmount :: Double -> Bool
isUsableAmount x = not (isNaN x) && not (isInfinite x) && x /= 0

-- | What a line takes from a supplier, and how it says which one.
data Bought = Bought
    { boProduct :: !UUID
    , boLink :: !(Maybe UUID)
    , boClaim :: !SupplierClaim
    }

-- | What a line naming its supplier by process states.
boughtFrom :: ProcessRef -> Bought
boughtFrom supplier =
    Bought
        { boProduct = prProduct supplier
        , boLink = Just (prActivity supplier)
        , boClaim = ClaimById (prActivity supplier)
        }

{- | What a line buying from a supplier that was found and recorded states. One
of this database is linked at once; one of another database is linked when that
database is, or left without a link.
-}
recorded :: SupplierHome -> ProcessRef -> Bought
recorded home supplier =
    Bought
        { boProduct = prProduct supplier
        , boLink = case home of
            Here -> Just (prActivity supplier)
            In _ -> Nothing
        , boClaim = ClaimRecorded RecordedSupplier{rsDatabase = home, rsActivity = prActivity supplier}
        }

-- | How much a line states, in which unit row, and the note beside it.
data Quantity = Quantity
    { quAmount :: !Double
    , quUnit :: !UUID
    , quComment :: !(Maybe Text)
    }
    deriving (Eq, Show)

supplierLine :: Bought -> Quantity -> Exchange
supplierLine bought quantity =
    TechnosphereExchange
        { techFlowId = boProduct bought
        , techAmount = quAmount quantity
        , techUnitId = quUnit quantity
        , techRole = Input
        , techActivityLinkId = boLink bought
        , techSupplierClaim = boClaim bought
        , techLocation = ""
        , techComment = quComment quantity
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

-- | A waste handed to its treatment.
treatmentLine :: Bought -> Quantity -> Exchange
treatmentLine bought quantity =
    WasteExchange
        { waFlowId = boProduct bought
        , waAmount = quAmount quantity
        , waUnitId = quUnit quantity
        , waIsInput = False
        , waActivityLinkId = boLink bought
        , waSupplierClaim = boClaim bought
        , waLocation = ""
        , waComment = quComment quantity
        , waPedigree = Nothing
        , waFormula = Nothing
        , waSpread = Nothing
        }

-- | An emission or a resource, in the unit its flow is recorded in: nothing converts such an amount.
flowLine :: BiosphereFlow -> BioDirection -> Double -> Maybe Text -> Exchange
flowLine flow direction amount comment =
    BiosphereExchange
        { bioFlowId = bfId flow
        , bioAmount = amount
        , bioUnitId = bfUnitId flow
        , bioDirection = direction
        , bioLocation = ""
        , bioComment = comment
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }

-- | The line of a product the process makes, which names the process itself.
productLine :: TechRole -> ProcessRef -> Quantity -> Exchange
productLine role made quantity =
    TechnosphereExchange
        { techFlowId = prProduct made
        , techAmount = quAmount quantity
        , techUnitId = quUnit quantity
        , techRole = role
        , -- Self-link, as every loaded database records its
          -- reference products.
          techActivityLinkId = Just (prActivity made)
        , techSupplierClaim = ClaimByProduct
        , techLocation = ""
        , techComment = quComment quantity
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

-- | The flow of a product, under its name and in its unit row.
productFlowOf :: ProcessRef -> Text -> UUID -> TechnosphereFlow
productFlowOf made name unit =
    TechnosphereFlow
        { tfId = prProduct made
        , tfName = name
        , tfUnitId = unit
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

-- ---------------------------------------------------------------------------
-- The process they make
-- ---------------------------------------------------------------------------

-- | What a process says of itself, its lines aside.
data ProcessTexts = ProcessTexts
    { ptName :: !Text
    , ptPlace :: !Text
    , ptDescription :: ![Text]
    , ptEntries :: ![ActivityEntry]
    }
    deriving (Eq, Show)

-- | A process from its texts, the unit of its reference product and its lines.
buildActivity :: ProcessTexts -> Text -> [Exchange] -> Activity
buildActivity texts unitLabel exchangeList =
    applyEntries (ptEntries texts) $
        Activity
            { activityName = ptName texts
            , activityDescription = ptDescription texts
            , activityDocumentation = []
            , activitySynonyms = M.empty
            , activityClassification = M.empty
            , activityLocation = ptPlace texts
            , activityLocationSource = declaredLocationSource (ptPlace texts)
            , activityUnit = unitLabel
            , activityLines = packExchanges exchangeList
            , activityParameters = M.empty
            , activityNativeType = Nothing
            , activityNativeId = Nothing
            , activityFormulaCheck = Nothing
            , activityDates = noDates
            , activityEdition = noEdition
            , activityQuality = noQualityRating
            }
