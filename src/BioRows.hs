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
    placeStatedByLine,
    statedRowPlaces,
    flowsStatingPlace,
) where

import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Text (Text)
import Data.UUID (UUID)
import qualified Data.Vector as V

import Geographies (placeInName)
import Types (Activity, BioRow (..), BiosphereFlow (..), Database (..), ExchangeLocation (..), dbBiosphereOrder, elementaryLinesWith)

{- | The place each flow's name ends in, for the flows whose name ends in one
('placeInName'). Built only from a flow table, once per database.
-}
newtype NamePlaces = NamePlaces (M.Map UUID Text)

namePlaces :: M.Map UUID BiosphereFlow -> NamePlaces
namePlaces = NamePlaces . M.mapMaybe (placeInName . bfName)

{- | The row a biosphere line takes. A place the line states wins, unless it is
the globe, even when it is its process's: a method that names its places
(@Ammonia, FR@) is read by a line that states the place and not by one that
leaves it to its process ('placeStatedByLine'). A line stating none, or the
globe, is read at the place its flow's name ends in, if it ends in one; else at
its process's place, which the row leaves out.
-}
bioRowAt :: NamePlaces -> UUID -> ExchangeLocation -> BioRow
bioRowAt (NamePlaces named) flow = \case
    LocationCode place -> BioRow flow (Just place)
    LocationGlobal -> BioRow flow namePlace
    LocationNone -> BioRow flow namePlace
  where
    namePlace :: Maybe Text
    namePlace = M.lookup flow named

{- | The place a row's line stated, when it stated one: the row's place, unless
its flow's name ends in a place, which is where the row's place may come from.
-}
placeStatedByLine :: NamePlaces -> BioRow -> Maybe Text
placeStatedByLine (NamePlaces named) (BioRow flow place)
    | M.member flow named = Nothing
    | otherwise = place

-- | For each row of a database's biosphere, in order, the place its line stated ('placeStatedByLine').
statedRowPlaces :: Database -> V.Vector (Maybe Text)
statedRowPlaces db = V.map (placeStatedByLine (namePlaces (dbBioFlows db))) (dbBiosphereOrder db)

-- | The flows of a database some line of which states a place.
flowsStatingPlace :: Database -> S.Set UUID
flowsStatingPlace db =
    S.fromList [brFlow row | (row, place) <- V.toList (V.zip (dbBiosphereOrder db) (statedRowPlaces db)), isJust place]

-- | The row and the amount of every biosphere line of an activity, in order.
biosphereAmounts :: NamePlaces -> Activity -> [(BioRow, Double)]
biosphereAmounts named = elementaryLinesWith (bioRowAt named)
