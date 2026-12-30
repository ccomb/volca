{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

{- | 'AppM' is @'ReaderT' 'AppEnv' 'Handler'@; 'runApp' is the @AppM ~> Handler@
mapping passed to Servant's 'hoistServer'.
-}
module App.Env (
    AppEnv (..),
    AppM (..),
    runApp,
    counted,
    countedEach,
    usageLookup,
    httpOrigin,
    withScoringSlot,
) where

import qualified Config
import Control.Concurrent.QSem (signalQSem, waitQSem)
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow, bracket_)
import Control.Monad.Except (MonadError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT (..), asks)
import Data.Foldable (for_)
import Data.JournalFile (Author, Channel (..), Origin (..))
import Data.Text (Text)
import Database.Block (ResolvedRow (..), Row (..), resolveRow, resolvedActivity)
import Database.Manager (DatabaseManager (..), LoadedDatabase (..), getDatabase, releasesRead)
import Servant (Handler, ServerError)
import qualified Service
import Types (Activity (..), Database (..))
import Usage (Lookup (..), ProcessKey (..), ProcessNaming (..), UsageKind, UsageLog, Use (..), recordUse)

-- | Read-only application environment threaded through every request.
data AppEnv = AppEnv
    { aeDbManager :: !DatabaseManager
    , aeMaxTreeDepth :: !Int
    , aePassword :: !(Maybe String)
    , aeHostingConfig :: !(Maybe Config.HostingConfig)
    , aeClassificationPresets :: ![Config.ClassificationPreset]
    , aeDataVersion :: !(Maybe Config.DataVersion)
    , aeUsageLog :: !(Maybe UsageLog)
    -- ^ Where computations are noted, when the configuration keeps a usage log
    , aeReader :: !(Maybe Text)
    -- ^ Whoever the request in hand was made for, as the server in front of the engine named them
    , aeAuthor :: !(Maybe Author)
    -- ^ Who signs the changes the request in hand makes, as the same server named them
    }

newtype AppM a = AppM {unAppM :: ReaderT AppEnv Handler a}
    deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv, MonadError ServerError, MonadThrow, MonadCatch, MonadMask)

runApp :: AppEnv -> AppM a -> Handler a
runApp env (AppM m) = runReaderT m env

-- | Where a change made by the request in hand comes from.
httpOrigin :: AppM Origin
httpOrigin = asks (\env -> Origin (aeAuthor env) (Just ThroughHttp))

-- | What a usage line is told of the database and the process it counts.
usageLookup :: DatabaseManager -> Lookup
usageLookup manager = Lookup{releasesOf = releasesRead manager, namingOf = naming}
  where
    naming :: Text -> ProcessKey -> IO (Maybe ProcessNaming)
    naming dbName (ProcessKey pid) = (>>= namedIn . ldDatabase) <$> getDatabase manager dbName
      where
        namedIn :: Database -> Maybe ProcessNaming
        namedIn db = describe <$> resolveRow db pid
          where
            describe :: ResolvedRow -> ProcessNaming
            describe row =
                let a = resolvedActivity row
                 in ProcessNaming (activityName a) (productOf row) (activityLocation a)

            productOf :: ResolvedRow -> Maybe Text
            productOf row = case row of
                WrittenRow (WholeRow _ _) -> Nothing
                WrittenRow (ProcessRow _ _) -> Service.getReferenceProductName (dbTechFlows db) (resolvedActivity row)
                MadeRow _ -> Service.getReferenceProductName (dbTechFlows db) (resolvedActivity row)

{- | Run a computation on a process, and note it in the usage log once it has
answered: a refused or failed one read nothing.
-}
counted :: UsageKind -> Text -> ProcessKey -> AppM a -> AppM a
counted kind dbName processId = countedEach kind dbName (const [processId])

-- | 'counted' for a computation on several processes, read from its answer: only those it answered for.
countedEach :: UsageKind -> Text -> (a -> [ProcessKey]) -> AppM a -> AppM a
countedEach kind dbName answered action = do
    result <- action
    env <- asks id
    for_ (aeUsageLog env) $ \lg ->
        for_ (answered result) $ \processId ->
            liftIO (recordUse lg (usageLookup (aeDbManager env)) (aeReader env) (Use kind dbName processId))
    pure result

{- | Run a scoring computation once one of the instance's slots is free.

Every request in flight holds its solutions in memory, and past the number of
processor cores more of them finish no sooner. Enough of them at once exhaust the heap
and take the process down for every caller, where a request that waits its
turn loses nothing. Waiting rather than refusing, because the request is
legitimate and the answer would be the same a few seconds later.
-}
withScoringSlot :: DatabaseManager -> AppM a -> AppM a
withScoringSlot dm = maybe id (\slots -> bracket_ (liftIO (waitQSem slots)) (liftIO (signalQSem slots))) (dmScoringSlots dm)
