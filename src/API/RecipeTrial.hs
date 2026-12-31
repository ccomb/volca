-- | The answer to a trial of a process model.
module API.RecipeTrial (trialToAPI) where

import qualified Data.List.NonEmpty as NE

import API.DatabaseHandlers (recipesToAPI)
import API.Types (RecipesTrialAPI (..), TrialConsumerAPI (..), TrialMethodAPI (..), TriedFate (..), TriedProcessAPI (..), TriedScoreAPI (..), TriedStateAPI (..))
import Database.Block (rowActivity, rowText)
import Database.Recipe (Blocking (..))
import Database.RecipeFile (RecipeName (..), RowKey (..), Variant (..))
import Method.Types (Method (..))
import RecipeTrial hiding (Fate (..))
import qualified RecipeTrial as Trial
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
        , rtaConsumers = map consumerOf (tlConsumers trial)
        }
  where
    triedOf :: TriedProcess -> TriedProcessAPI
    triedOf one =
        let Variant (RecipeName recipe) (RowKey key) = tpVariant one
            told :: TriedFate -> [Blocking] -> Maybe Computed -> Maybe Computed -> TriedProcessAPI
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
                Trial.Appears after -> told Appears [] Nothing (Just after)
                Trial.Leaves before -> told Leaves [] (Just before) Nothing
                Trial.Changes before after -> told Changes [] (Just before) (Just after)
                Trial.Stops before why -> told Stops (NE.toList why) (Just before) Nothing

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

    consumerOf :: Consumer -> TrialConsumerAPI
    consumerOf one =
        TrialConsumerAPI
            { tcaProcessId = rowText (cnProcess one)
            , tcaName = activityName (rowActivity (cnProcess one))
            , tcaLocation = activityLocation (rowActivity (cnProcess one))
            , tcaBuysFrom = processRefText (cnBuysFrom one)
            }
