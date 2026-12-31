{-# LANGUAGE OverloadedStrings #-}

-- | The answer to a trial of a process model.
module API.RecipeTrial (trialToAPI) where

import qualified Data.List.NonEmpty as NE
import Data.Text (Text)

import API.DatabaseHandlers (recipesToAPI)
import API.Types (RecipesTrialAPI (..), TrialBuyerAPI (..), TrialMethodAPI (..), TriedProcessAPI (..), TriedScoreAPI (..), TriedStateAPI (..))
import Database.Block (rowActivity, rowText)
import Database.Recipe (Blocking (..))
import Database.RecipeFile (RecipeName (..), RowKey (..), Variant (..))
import Method.Types (Method (..))
import RecipeTrial
import Types (Activity (..), processRefText)

-- | A trial as it is answered, its scores under these methods.
trialToAPI :: [Method] -> Trial -> RecipesTrialAPI
trialToAPI methods trial =
    RecipesTrialAPI
        { rtaWrite = recipesToAPI (tlReport trial)
        , rtaRefusals = tlRefusals trial
        , rtaMethods = [TrialMethodAPI{tmaId = methodId m, tmaName = methodName m, tmaUnit = methodUnit m} | m <- methods]
        , rtaProcesses = map triedOf (tlProcesses trial)
        , rtaUnchanged = tlUnchanged trial
        , rtaBuyers = map buyerOf (tlBuyers trial)
        }
  where
    triedOf :: TriedProcess -> TriedProcessAPI
    triedOf one =
        let Variant (RecipeName recipe) (RowKey key) = tpVariant one
            told :: Text -> [Blocking] -> Maybe Computed -> Maybe Computed -> TriedProcessAPI
            told fate reasons before after =
                TriedProcessAPI
                    { tpaRecipe = recipe
                    , tpaVariant = key
                    , tpaProcessId = processRefText (tpProcess one)
                    , tpaFate = fate
                    , tpaReasons = map blockingText reasons
                    , tpaHeldBack = map blockingText (tpHeldBack one)
                    , tpaBefore = stateOf <$> before
                    , tpaAfter = stateOf <$> after
                    }
         in case tpFate one of
                Appears after -> told "appears" [] Nothing (Just after)
                Leaves before -> told "leaves" [] (Just before) Nothing
                Changes before after -> told "changes" [] (Just before) (Just after)
                Stops before why -> told "stops" (NE.toList why) (Just before) Nothing

    stateOf :: Computed -> TriedStateAPI
    stateOf computed =
        TriedStateAPI
            { tsaExchanges = cpLines computed
            , tsaScores = either (const []) (map scoreOf) (cpScores computed)
            , tsaNotScored = either Just (const Nothing) (cpScores computed)
            }

    scoreOf :: TriedScore -> TriedScoreAPI
    scoreOf one = case tsScore one of
        Left why -> TriedScoreAPI{toaMethodId = tsMethod one, toaScore = Nothing, toaWithoutSign = Nothing, toaNotScored = Just why}
        Right value -> TriedScoreAPI{toaMethodId = tsMethod one, toaScore = Just (tvScore value), toaWithoutSign = Just (tvUnsigned value), toaNotScored = Nothing}

    buyerOf :: Buyer -> TrialBuyerAPI
    buyerOf one =
        TrialBuyerAPI
            { tbaProcessId = rowText (byProcess one)
            , tbaName = activityName (rowActivity (byProcess one))
            , tbaLocation = activityLocation (rowActivity (byProcess one))
            , tbaBuysFrom = processRefText (byBuysFrom one)
            }
