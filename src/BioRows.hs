{-# LANGUAGE LambdaCase #-}

{- | The row of the biosphere matrix each elementary line takes. Every place
that builds rows (the load, a rebuild after an edit, the lines of one process)
goes through 'biosphereAmounts', so that a line is never looked for under a row
the matrix does not hold.
-}
module BioRows (
    NamePlaces,
    namePlaces,
    bioRowAt,
    biosphereAmounts,
) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import Data.UUID (UUID)

import Geographies (placeInName)
import Types (Activity (..), BioRow (..), BiosphereFlow (..), ExchangeLocation (..), elementaryLinesOf)

{- | The place each flow's name ends in, for the flows whose name ends in one
('placeInName'). Built only from a flow table, once per database.
-}
newtype NamePlaces = NamePlaces (M.Map UUID Text)

namePlaces :: M.Map UUID BiosphereFlow -> NamePlaces
namePlaces = NamePlaces . M.mapMaybe (placeInName . bfName)

{- | The row a biosphere line of a process at the given place takes. A place
the line states wins, unless it is the globe; a line stating none, or the
globe, is read at the place its flow's name ends in, if it ends in one; else
at its process's place, which the row leaves out.
-}
bioRowAt :: NamePlaces -> Text -> UUID -> ExchangeLocation -> BioRow
bioRowAt (NamePlaces named) home flow = \case
    LocationCode place | place /= home -> BioRow flow (Just place)
    LocationCode _ -> BioRow flow Nothing
    LocationGlobal -> BioRow flow namePlace
    LocationNone -> BioRow flow namePlace
  where
    namePlace :: Maybe Text
    namePlace = M.lookup flow named

-- | The row and the amount of every biosphere line of an activity, in order.
biosphereAmounts :: NamePlaces -> Activity -> [(BioRow, Double)]
biosphereAmounts named act = [(bioRowAt named (activityLocation act) flow place, amount) | (flow, place, amount) <- elementaryLinesOf act]
