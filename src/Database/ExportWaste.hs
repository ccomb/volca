{-# LANGUAGE LambdaCase #-}

{- | A waste sent to a treatment of its own database, as the formats that name
a supplier on a bought line alone write it.

A factory gives out 3 kg of waste, and names its treatment. EcoSpold 2 and
openLCA write that output as it is. SimaPro, EcoSpold 1, Brightway and ILCD
write the factory buying the treatment of 3 kg instead, in what the treatment
is counted in: 3 kg of one making +1 kg, -3 kg of one making -1 kg, the way
EcoSpold 2 and openLCA write a treatment. The sign is the one the matrix reads
such an output with, so the inventory is the same.
-}
module Database.ExportWaste (
    wastesAsInputs,
    wastesAsPurchases,
    takenInAsOutputs,
) where

import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Text (Text)
import Database.ExportFormulas (namedLinesAsParameters, namesReadByDatabase)
import Database.ExportSupplier (suppliedSign, takesIn)
import Types

{- | The database with each waste output sent to a treatment of the file made
an input of it. A line whose amount turns takes its formula with it, and gives
its name up to a parameter of the process, so the formulas reading that name
keep the amount given out. Every line keeps its place.
-}
wastesAsInputs :: SimpleDatabase -> SimpleDatabase
wastesAsInputs db = db{sdbActivities = M.map turned (sdbActivities db)}
  where
    turned :: Activity -> Activity
    turned act
        | any (isJust . sent) (exchanges act) =
            let freed = namedLinesAsParameters ((== Just NegativeReference) . sent) databaseReads act
             in freed{activityLines = packExchanges (map asInput (exchanges freed))}
        | otherwise = act

    databaseReads :: [Text]
    databaseReads = namesReadByDatabase db

    asInput :: Exchange -> Exchange
    asInput ex = maybe ex (\sign -> bought (if sign == NegativeReference then scaleExchange (-1) ex else ex)) (sent ex)

    bought :: Exchange -> Exchange
    bought = \case
        ex@WasteExchange{} -> ex{waIsInput = True}
        ex@TechnosphereExchange{} -> ex
        ex@BiosphereExchange{} -> ex

    -- The sign of the treatment a waste output is sent to.
    sent :: Exchange -> Maybe ReferenceSign
    sent = \case
        WasteExchange{waIsInput = False, waActivityLinkId = Just treatment, waFlowId = waste} -> suppliedSign db treatment waste
        WasteExchange{} -> Nothing
        TechnosphereExchange{} -> Nothing
        BiosphereExchange{} -> Nothing

{- | 'wastesAsInputs', each waste bought from a treatment of the file made the
purchase of a product, for a format with no waste type.
-}
wastesAsPurchases :: SimpleDatabase -> SimpleDatabase
wastesAsPurchases given = db{sdbActivities = M.map purchasing (sdbActivities db)}
  where
    db = wastesAsInputs given

    purchasing :: Activity -> Activity
    purchasing act
        | any isWasteExchange (exchanges act) = act{activityLines = packExchanges (map purchase (exchanges act))}
        | otherwise = act

    purchase :: Exchange -> Exchange
    purchase = \case
        WasteExchange{waFlowId = waste, waAmount = amount, waUnitId = unit, waIsInput = True, waActivityLinkId = Just treatment, waSupplierClaim = claim, waLocation = location, waComment = comment, waPedigree = pedigree, waFormula = formula, waSpread = spread}
            | isJust (suppliedSign db treatment waste) ->
                TechnosphereExchange
                    { techFlowId = waste
                    , techAmount = amount
                    , techUnitId = unit
                    , techRole = Input
                    , techActivityLinkId = Just treatment
                    , techSupplierClaim = claim
                    , techLocation = location
                    , techComment = comment
                    , techPedigree = pedigree
                    , techFormula = formula
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = spread
                    }
        ex@WasteExchange{} -> ex
        ex@TechnosphereExchange{} -> ex
        ex@BiosphereExchange{} -> ex

{- | Each waste bought from a process of the file that takes it in as its
reference made an output, for a format naming no supplier: its reader finds one
by the flow and the side it is on, and sends a waste given out to the process
taking it in ('ILCD.Parser').
-}
takenInAsOutputs :: SimpleDatabase -> SimpleDatabase
takenInAsOutputs db = db{sdbActivities = M.map sending (sdbActivities db)}
  where
    sending :: Activity -> Activity
    sending act
        | any goesIn (exchanges act) = act{activityLines = packExchanges (map (\ex -> if goesIn ex then given ex else ex) (exchanges act))}
        | otherwise = act

    goesIn :: Exchange -> Bool
    goesIn = \case
        WasteExchange{waIsInput = True, waActivityLinkId = Just treatment, waFlowId = waste} -> takesIn db treatment waste
        WasteExchange{} -> False
        TechnosphereExchange{techRole = Input, techActivityLinkId = Just treatment, techFlowId = flow} -> M.member flow (sdbWasteFlows db) && takesIn db treatment flow
        TechnosphereExchange{} -> False
        BiosphereExchange{} -> False

    given :: Exchange -> Exchange
    given = \case
        ex@WasteExchange{} -> ex{waIsInput = False}
        TechnosphereExchange{techFlowId = waste, techAmount = amount, techUnitId = unit, techActivityLinkId = treatment, techSupplierClaim = claim, techLocation = location, techComment = comment, techPedigree = pedigree, techFormula = formula, techSpread = spread} ->
            WasteExchange
                { waFlowId = waste
                , waAmount = amount
                , waUnitId = unit
                , waIsInput = False
                , waActivityLinkId = treatment
                , waSupplierClaim = claim
                , waLocation = location
                , waComment = comment
                , waPedigree = pedigree
                , waFormula = formula
                , waSpread = spread
                }
        ex@BiosphereExchange{} -> ex
