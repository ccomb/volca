{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}

{- | Why two processes' scores differ for one impact category, as the route
answers it: the gap, the parts it splits into, line by line, and what no part
accounts for. Every score is per one unit of the base's reference product.
-}
module API.Types.ScoreDifference (
    ScoreDifference (..),
    DifferenceMethod (..),
    DifferenceEnd (..),
    DifferencePart (..),
    PartContributions (..),
    PartAmounts (..),
    PartLine (..),
    PartKind (..),
    PartOpening (..),
    OpenedProcess (..),
    OtherParts (..),
) where

import API.JsonOptions (Stripped (..))
import API.Types.Comparison (LineRole, Quantity)
import Data.Aeson (Options (..), ToJSON (..), defaultOptions, genericToJSON)
import Data.Char (toLower)
import Data.OpenApi (ToSchema (..), defaultSchemaOptions, genericDeclareNamedSchema)
import qualified Data.OpenApi as OpenApi
import Data.Text (Text)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Types (Compartment)

data ScoreDifference = ScoreDifference
    { sdMethod :: DifferenceMethod
    , sdCollection :: Text
    -- ^ The method collection the category is read from: the one asked for, else the only loaded one that carries it
    , sdBase :: DifferenceEnd
    , sdOther :: DifferenceEnd
    -- ^ Its score already times the scale
    , sdScale :: Double
    -- ^ What a score per one unit of the other's reference product is multiplied by to be per one unit of the base's
    , sdGap :: Double
    -- ^ The other's score minus the base's
    , sdSum :: Double
    -- ^ Of every part, those beyond the limit included
    , sdRest :: Double
    -- ^ The gap minus the sum
    , sdParts :: [DifferencePart]
    -- ^ The largest first, up to the limit
    , sdOthers :: Maybe OtherParts
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ScoreDifference)

data DifferenceMethod = DifferenceMethod
    { dmId :: UUID
    , dmName :: Text
    , dmUnit :: Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped DifferenceMethod)

-- | One side of a level: the process whose lines are split, the root's or the opened one.
data DifferenceEnd = DifferenceEnd
    { deDatabase :: Text
    , deProcessId :: Text
    , deName :: Text
    , deUnit :: Text
    -- ^ Its own reference unit
    , deScore :: Double
    -- ^ Per one unit of the base's reference product: the other's is already times the scale
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped DifferenceEnd)

-- | The parts beyond the limit, summed.
data OtherParts = OtherParts
    { orCount :: Int
    , orContribution :: Double
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped OtherParts)

data DifferencePart = DifferencePart
    { dpLine :: PartLine
    , dpKind :: PartKind
    , dpContributions :: PartContributions
    , dpAmounts :: PartAmounts
    , dpAmountPart :: Maybe Double
    -- ^ On a split only
    , dpSupplierPart :: Maybe Double
    -- ^ On a split only
    , dpReason :: Maybe Text
    -- ^ Why it is not split, on an unsplit part only
    , dpOpen :: Maybe PartOpening
    -- ^ On a split of a consumed product only, when its two suppliers' gap is what its supplier part comes from
    , dpDatabase :: Maybe Text
    -- ^ On a withheld part only: the database whose licence keeps the lines, of one side or of both
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped DifferencePart)

-- | What the line adds to each side's score.
data PartContributions = PartContributions
    { pcBase :: Double
    , pcOther :: Double
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped PartContributions)

{- | The line's amount on each side, per one unit of the base's reference
product; none on a side that lacks the line, writes it in several units, or
withholds its lines.
-}
data PartAmounts = PartAmounts
    { paBase :: Maybe Quantity
    , paOther :: Maybe Quantity
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped PartAmounts)

-- | A line of a process, a link to another database that answers no line, or a whole side.
data PartLine
    = OnFlow {ofFlowName :: Text, ofCompartment :: Maybe Compartment, ofRole :: LineRole}
    | OnSupplier {osSupplier :: Text}
    | OnSide {odDatabase :: Text}
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped PartLine)

data PartKind = Added | Removed | Split | Unsplit | Withheld
    deriving (Eq, Show, Generic)

kindOptions :: Options
kindOptions = defaultOptions{constructorTagModifier = \case c : rest -> toLower c : rest; [] -> []}

instance ToJSON PartKind where
    toJSON = genericToJSON kindOptions

instance ToSchema PartKind where
    declareNamedSchema = genericDeclareNamedSchema (defaultSchemaOptions{OpenApi.constructorTagModifier = constructorTagModifier kindOptions})

{- | The two suppliers to open, and what their gap is multiplied by to give
back the part's supplier part.
-}
data PartOpening = PartOpening
    { poBase :: OpenedProcess
    , poOther :: OpenedProcess
    , poFactor :: Double
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped PartOpening)

data OpenedProcess = OpenedProcess
    { oprDatabase :: Text
    , oprProcessId :: Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped OpenedProcess)
