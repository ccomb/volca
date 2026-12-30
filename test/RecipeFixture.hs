{-# LANGUAGE OverloadedStrings #-}

{- | A process model small enough to be computed by hand: seed cotton grown in
two chains, and its fibre ginned from it. Every number is invented.
-}
module RecipeFixture (
    sentFiles,
    chainFiles,
    changed,
    compostRef,
    ureaRef,
    gridInRef,
    gridTrRef,
    lorryRef,
    heatRef,
    farmRef,
    farmTrRef,
    ginningRef,
    n2oId,
    shouldBeNear,
) where

import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Test.Hspec (Expectation, expectationFailure)

import CrossDBRegionalLCIAFixture (mkUUID)
import Database.RecipeFile (FileName (..))
import Types (ProcessRef (..), processRefText)

compostRef, ureaRef, gridInRef, gridTrRef, lorryRef, heatRef, farmRef, farmTrRef, ginningRef :: ProcessRef
compostRef = ProcessRef (mkUUID 1) (mkUUID 101)
ureaRef = ProcessRef (mkUUID 2) (mkUUID 102)
gridInRef = ProcessRef (mkUUID 3) (mkUUID 103)
gridTrRef = ProcessRef (mkUUID 4) (mkUUID 103)
lorryRef = ProcessRef (mkUUID 5) (mkUUID 105)
heatRef = ProcessRef (mkUUID 6) (mkUUID 106)
farmRef = ProcessRef (mkUUID 11) (mkUUID 111)
farmTrRef = ProcessRef (mkUUID 12) (mkUUID 111)
ginningRef = ProcessRef (mkUUID 13) (mkUUID 113)

n2oId :: UUID
n2oId = mkUUID 201

-- | The model as a person sends it, no supplier and no flow looked for yet.
sentFiles :: M.Map FileName Text
sentFiles =
    M.fromList
        [
            ( "chain.csv"
            , T.unlines
                [ "chain,place,yield,ef_n2o,fibre,seed,price_fibre,price_seed,elec_ginning,lpg_ginning,haul_ginning"
                , "IN organic,IN,1700,0.01,340,560,1.60,0.25,180,0,30"
                , "TR conventional,TR,3800,0.01,400,550,1.70,0.30,210,,25"
                ]
            )
        , ("place.csv", T.unlines ["place,electricity", "IN,grid_in", "TR,grid_tr"])
        , ("fertiliser.csv", T.unlines ["fertiliser,supplier,n_content", "compost,compost,0.015", "urea,urea,0.46"])
        , ("fertiliser_use.csv", T.unlines ["row,chain,fertiliser,quantity", "1,IN organic,compost,5000", "2,TR conventional,urea,150"])
        , ("common.csv", T.unlines ["lorry,lpg_heat,n2o", "lorry,lpg_heat,n2o"])
        ,
            ( "suppliers.csv"
            , T.unlines
                [ "suppliers,database,process,place,product,unit,id,recipe,variant"
                , "compost,background,compost production,IN,compost,kg,,,"
                , "urea,background,urea production,GLO,urea,kg,,,"
                , "grid_in,background,electricity supply,IN,electricity,kWh,,,"
                , "grid_tr,background,electricity supply,TR,electricity,kWh,,,"
                , "lorry,background,lorry transport,GLO,lorry transport,t*km,,,"
                , "lpg_heat,background,heat from liquefied gas,GLO,heat,MJ,,,"
                ]
            )
        , ("flows.csv", T.unlines ["flows,name,compartment,subcompartment,unit,cas,id,new", "n2o,Dinitrogen monoxide,air,,kg,,,"])
        ,
            ( "farm.toml"
            , T.unlines
                [ "name     = \"Seed cotton, at farm\""
                , "variants = \"chain\""
                , "process  = \"seed cotton production, {chain}\""
                , "place    = \"{place}\""
                , "product  = { name = \"seed cotton\", amount = 1, unit = \"kg\" }"
                , ""
                , "[[inputs]]"
                , "line     = \"fertilisers\""
                , "for_each = \"fertiliser_use\""
                , "supplier = \"fertiliser.supplier\""
                , "amount   = \"quantity / yield\""
                , "unit     = \"kg\""
                , ""
                , "[[emissions]]"
                , "line   = \"n2o\""
                , "flow   = \"common.n2o\""
                , "amount = \"total(fertiliser_use; quantity * fertiliser.n_content * ef_n2o) * 44/28 / yield\""
                , "unit   = \"kg\""
                ]
            )
        ,
            ( "ginning.toml"
            , T.unlines
                [ "name     = \"Cotton fibre, ginning\""
                , "variants = \"chain\""
                , "process  = \"cotton fibre production, ginning, {chain}\""
                , "place    = \"{place}\""
                , "product  = { name = \"cotton fibre\", amount = 1, unit = \"kg\" }"
                , ""
                , "[computed]"
                , "fibre_share = \"fibre * price_fibre / (fibre * price_fibre + seed * price_seed)\""
                , ""
                , "[[inputs]]"
                , "line   = \"seed_cotton\""
                , "recipe = \"farm\""
                , "amount = \"1000 / fibre * fibre_share\""
                , "unit   = \"kg\""
                , ""
                , "[[inputs]]"
                , "line     = \"electricity\""
                , "supplier = \"place.electricity\""
                , "amount   = \"elec_ginning * fibre_share / fibre / 3.6\""
                , "unit     = \"kWh\""
                , ""
                , "[[inputs]]"
                , "line     = \"lpg\""
                , "supplier = \"common.lpg_heat\""
                , "amount   = \"lpg_ginning * fibre_share / fibre\""
                , "unit     = \"MJ\""
                , ""
                , "[[inputs]]"
                , "line     = \"lorry\""
                , "supplier = \"common.lorry\""
                , "amount   = \"haul_ginning * fibre_share / fibre\""
                , "unit     = \"t*km\""
                ]
            )
        ]

-- | The same model once every supplier and flow has been found.
chainFiles :: M.Map FileName Text
chainFiles = foldr identified (changed "flows.csv" "kg,,," ("kg,," <> UUID.toText n2oId <> ",") sentFiles) suppliers
  where
    identified :: (Text, ProcessRef) -> M.Map FileName Text -> M.Map FileName Text
    identified (words', ref) = changed "suppliers.csv" (words' <> ",,,") (words' <> "," <> processRefText ref <> ",,")

    suppliers :: [(Text, ProcessRef)]
    suppliers =
        [ ("compost,kg", compostRef)
        , ("urea,kg", ureaRef)
        , ("IN,electricity,kWh", gridInRef)
        , ("TR,electricity,kWh", gridTrRef)
        , ("t*km", lorryRef)
        , ("heat,MJ", heatRef)
        ]

-- | The files with one text of one of them in the place of another. A text that is not there is a mistake of the test.
changed :: FileName -> Text -> Text -> M.Map FileName Text -> M.Map FileName Text
changed file old new files = case M.lookup file files of
    Just text | old `T.isInfixOf` text -> M.insert file (T.replace old new text) files
    _ -> error (show file <> " does not hold " <> show old)

-- | The same keys, whatever their order, and amounts within a relative 1e-9 of the ones expected.
shouldBeNear :: (Ord key, Show key) => [(key, Double)] -> [(key, Double)] -> Expectation
shouldBeNear got wanted
    | map fst sorted == map fst expected && and (zipWith near (map snd sorted) (map snd expected)) = pure ()
    | otherwise = expectationFailure ("expected " <> show wanted <> "\nbut got  " <> show got)
  where
    sorted = sort got
    expected = sort wanted

    near :: Double -> Double -> Bool
    near x y = abs (x - y) <= 1e-9 * max (abs x) (abs y)
