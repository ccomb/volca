{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}

{- | The request and the answer of a Monte Carlo run.

One request runs the iterations @firstIteration@ to @firstIteration +
iterations - 1@ of one seed. An iteration's draws depend on the seed, its
number and the line alone, so a run asked in slices gives, slice after slice,
the draws of the run asked at once, and two requests with one seed are paired
iteration by iteration. Whether an iteration is valid is judged over every
process of its request: a reproduction asks the same processes.
-}
module API.Types.MonteCarlo (
    MonteCarloRequest (..),
    MonteCarloResponse (..),
    MonteCarloMethod (..),
    InvalidIteration (..),
    InvalidCode (..),
    CutsAtZero (..),
    MonteCarloProcess (..),
    DatabaseCoverage (..),
    SampleSummary (..),
) where

import API.JsonOptions (Stripped (..), parseClosed)
import API.Types.Impacts (RefusedEntry, ScoreBasis, UnsolvableEntry)
import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), defaultOptions, genericToJSON)
import Data.Char (toLower)
import Data.OpenApi (ToSchema (..), defaultSchemaOptions, genericDeclareNamedSchema)
import qualified Data.OpenApi as OpenApi
import Data.Text (Text)
import Data.UUID (UUID)
import Data.Word (Word64)
import GHC.Generics (Generic)

-- | What a run asks: processes of one database, a seed, and which of its iterations.
data MonteCarloRequest = MonteCarloRequest
    { mcqProcessIds :: [Text]
    , mcqSeed :: Word64
    -- ^ At most 2^53 - 1, the largest integer a browser reads exactly
    , mcqFirstIteration :: Maybe Word64
    -- ^ 0 when left out
    , mcqIterations :: Int
    -- ^ 0 gives the deterministic scores and the coverage, without a run
    , mcqDraws :: Maybe Bool
    -- ^ Whether each valid iteration's scores come back; false when left out
    }
    deriving (Generic)
    deriving (ToSchema) via (Stripped MonteCarloRequest)

-- | A misspelt field is refused rather than read as left out.
instance FromJSON MonteCarloRequest where
    parseJSON = parseClosed

data MonteCarloResponse = MonteCarloResponse
    { mcrSeed :: Word64
    , mcrFirstIteration :: Word64
    , mcrIterations :: Int
    , mcrBasis :: ScoreBasis
    , mcrMethods :: [MonteCarloMethod]
    -- ^ The order of every list of scores
    , mcrInvalidIterations :: [InvalidIteration]
    , mcrCutsAtZero :: CutsAtZero
    , mcrProcesses :: [MonteCarloProcess]
    , mcrNotFound :: [Text]
    , mcrInvalid :: [Text]
    -- ^ Process ids unusable as sent, as in a batch score
    , mcrUnscorable :: [Text]
    , mcrUnsolvable :: [UnsolvableEntry]
    , mcrRefused :: [RefusedEntry]
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped MonteCarloResponse)

instance NFData MonteCarloResponse

data MonteCarloMethod = MonteCarloMethod
    { mmMethodId :: UUID
    , mmName :: Text
    , mmUnit :: Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped MonteCarloMethod)

instance NFData MonteCarloMethod

-- | An iteration left out of the statistics, for every process of the request.
data InvalidIteration = InvalidIteration
    { iiIteration :: Word64
    , iiCode :: InvalidCode
    , iiDetail :: Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped InvalidIteration)

instance NFData InvalidIteration

data InvalidCode
    = -- | A drawn factorisation divided by a pivot that lost more than six digits
      NearlySingular
    | -- | A drawn score is not a finite number
      NotFinite
    | -- | The drawn chain of a process has no solution
      Unanswered
    | -- | The drawn chain of a process reaches what its deterministic chain did not, and a score refuses it
      Refused
    deriving (Eq, Show, Generic)

instance NFData InvalidCode

codeOptions :: Options
codeOptions = defaultOptions{constructorTagModifier = \case c : rest -> toLower c : rest; [] -> []}

instance ToJSON InvalidCode where
    toJSON = genericToJSON codeOptions

instance ToSchema InvalidCode where
    declareNamedSchema = genericDeclareNamedSchema (defaultSchemaOptions{OpenApi.constructorTagModifier = constructorTagModifier codeOptions})

{- | Lines of the processes the chains use whose draw would have changed the
sign of their amount, set to zero instead: counts that add up from slice to
slice, invalid iterations included.
-}
data CutsAtZero = CutsAtZero
    { czIterationsWithCut :: Int
    , czCuts :: Int
    -- ^ Over the iterations, each line counted once per iteration that cut it
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped CutsAtZero)

instance NFData CutsAtZero

data MonteCarloProcess = MonteCarloProcess
    { mpProcessId :: Text
    -- ^ As the request wrote it
    , mpActivityName :: Text
    , mpProductName :: Text
    , mpDeterministic :: [Double]
    -- ^ The score of each method at the loaded amounts
    , mpCoverage :: [DatabaseCoverage]
    -- ^ One per database the deterministic chain reaches, the process's own first
    , mpSummary :: Maybe [SampleSummary]
    -- ^ One per method, none when no iteration is valid
    , mpDraws :: Maybe [[Double]]
    -- ^ When asked: one row per valid iteration, in their order, one score per method
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped MonteCarloProcess)

instance NFData MonteCarloProcess

{- | The exchanges of the processes a process's deterministic chain uses in one
database, technosphere (bought from another database included) and biosphere
apart, and how many of them state a distribution.
-}
data DatabaseCoverage = DatabaseCoverage
    { dcDatabase :: Text
    , dcTechnosphereDrawn :: Int
    , dcTechnosphereEntries :: Int
    , dcBiosphereDrawn :: Int
    , dcBiosphereEntries :: Int
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped DatabaseCoverage)

instance NFData DatabaseCoverage

{- | The statistics of the valid iterations' scores, as numpy, pandas and R
compute them by default: percentiles interpolated linearly (R's type 7), and
the deviation of a sample, divided by n - 1.
-}
data SampleSummary = SampleSummary
    { ssMean :: Double
    , ssSd :: Maybe Double
    -- ^ None with a single valid iteration
    , ssMedian :: Double
    , ssPercentile2_5 :: Double
    , ssPercentile97_5 :: Double
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped SampleSummary)

instance NFData SampleSummary
