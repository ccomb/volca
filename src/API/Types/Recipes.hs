{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}

-- | A process model as it is sent, and what a write or a reading of it answers.
module API.Types.Recipes where

import API.JsonOptions (Stripped (..), parseClosed)
import API.Types.Database (SupplierElsewhere, SupplierInSeveral)
import Data.Aeson (FromJSON (..), ToJSON)
import Data.JournalFile (Source)
import Data.Map.Strict (Map)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

{- | Files of a process model to write, by name: a text replaces the file of that
name, null removes it, and the others stay as they are. No file at all makes the
processes that nothing blocks any more.
-}
data RecipesWriteRequest = RecipesWriteRequest
    { rwqFiles :: Map Text (Maybe Text)
    , rwqNote :: Maybe Text
    -- ^ Why the change was made, kept in the database's history
    , rwqSource :: Maybe Source
    -- ^ Where its figures come from, kept beside the reason
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped RecipesWriteRequest)

-- | A misspelt @files@ would make what is waiting, which nobody asked: it is refused.
instance FromJSON RecipesWriteRequest where
    parseJSON = parseClosed

-- | A process model as the database keeps it, and what a write did or would do. Each list is there, empty when it has nothing to say.
data RecipesAPI = RecipesAPI
    { rcaFiles :: Map Text Text
    -- ^ Every file by its name, the identifiers of the suppliers and of the flows filled in
    , rcaMade :: [MadeVariantAPI]
    -- ^ The processes this write added
    , rcaRemoved :: [MadeVariantAPI]
    -- ^ The processes this write took out, their files no longer describing them
    , rcaReady :: [VariantAPI]
    -- ^ In a reading, the processes a write would add
    , rcaBlocked :: [BlockedAPI]
    , rcaUncounted :: [UncountedAPI]
    , rcaLost :: [Text]
    -- ^ The rows of @suppliers.csv@ whose process no database holds any more
    , rcaElsewhere :: [SupplierElsewhere]
    -- ^ Those found in another database than the one recorded, whose amounts may differ
    , rcaSeveral :: [SupplierInSeveral]
    -- ^ Those that several databases hold and the one recorded does not: none supplies them
    , rcaChanged :: [ChangedRowAPI]
    , rcaWarnings :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RecipesAPI)

-- | One row of the table a recipe makes a process from.
data VariantAPI = VariantAPI
    { vraRecipe :: Text
    , vraVariant :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped VariantAPI)

data MadeVariantAPI = MadeVariantAPI
    { mvaRecipe :: Text
    , mvaVariant :: Text
    , mvaProcessId :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped MadeVariantAPI)

-- | What keeps these variants from being processes, said once for all of them.
data BlockedAPI = BlockedAPI
    { bkaReason :: Text
    , bkaVariants :: [VariantAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped BlockedAPI)

-- | A line that gives nothing to its process, with the amount and the unit its recipe states.
data UncountedAPI = UncountedAPI
    { ucaRecipe :: Text
    , ucaVariant :: Text
    , ucaLine :: Text
    , ucaReason :: Text
    , ucaAmount :: Double
    , ucaUnit :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped UncountedAPI)

-- | A row of @suppliers.csv@ or of @flows.csv@ that does not name what it named before.
data ChangedRowAPI = ChangedRowAPI
    { craSupplier :: Maybe Text
    -- ^ The row of @suppliers.csv@; null for a row of @flows.csv@
    , craFlow :: Maybe Text
    -- ^ The row of @flows.csv@; null for a row of @suppliers.csv@
    , craBefore :: Maybe Text
    , craAfter :: Maybe Text
    , craDatabase :: Maybe Text
    -- ^ The database its supplier is now bought from; null when that is the one that holds the model
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ChangedRowAPI)
