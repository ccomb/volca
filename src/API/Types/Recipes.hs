{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}

-- | A process model as it is sent, and what a write or a reading of it answers.
module API.Types.Recipes where

import API.JsonOptions (Stripped (..), parseClosed)
import API.Types.Activity (ExchangeWithUnit, VariantAPI)
import API.Types.Database (SupplierElsewhere, SupplierInSeveral)
import Data.Aeson (FromJSON (..), Object, Options (..), ToJSON (..), defaultOptions, genericParseJSON, genericToJSON)
import Data.Char (toLower)
import Data.JournalFile (Source)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.OpenApi (ToSchema (..), fromAesonOptions, genericDeclareNamedSchema)
import Data.Text (Text)
import Data.UUID (UUID)
import Database.RecipeSaid (FileSent)
import GHC.Generics (Generic)

{- | Files of a process model to write, by name: a text replaces the file of that
name, an object makes it say that and leaves the rest of its text, null removes it, and the others stay as they are. No file at all makes the
processes that nothing blocks any more.
-}
data RecipesWriteRequest = RecipesWriteRequest
    { rwqFiles :: Map Text (Maybe FileSent)
    , rwqTakeOver :: Maybe [Text]
    -- ^ The identifiers of processes written by hand that a variant is to make from now on; each keeps its identifier and what buys it
    , rwqKeep :: Maybe [Text]
    -- ^ The identifiers of processes of the model whose variant leaves with this write, to stay as processes written by hand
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

-- | Files of a process model to try, as a write would send them, and the method collection to score with.
data RecipesTryRequest = RecipesTryRequest
    { rtqFiles :: Map Text (Maybe FileSent)
    , rtqTakeOver :: Maybe [Text]
    , rtqKeep :: Maybe [Text]
    , rtqCollection :: Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped RecipesTryRequest)

-- | Closed as the write is, so that what is tried is what would be written.
instance FromJSON RecipesTryRequest where
    parseJSON = parseClosed

-- | What a write of these files would change. Nothing is written.
data RecipesTrialAPI = RecipesTrialAPI
    { rtaWrite :: RecipesAPI
    -- ^ What the write would answer
    , rtaRefusals :: [Text]
    -- ^ What would refuse a write that changes something
    , rtaMethods :: [TrialMethodAPI]
    -- ^ The impact categories of the scores
    , rtaProcesses :: [TriedProcessAPI]
    -- ^ The processes of the model that would appear, leave or change, and those that buy from them however far
    , rtaUnchanged :: Int
    -- ^ How many processes of the model neither change nor buy from one that does
    , rtaConsumers :: [TrialConsumerAPI]
    -- ^ The processes written by hand that buy from one of these, whose scores are not given
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RecipesTrialAPI)

data TrialMethodAPI = TrialMethodAPI
    { tmaId :: UUID
    , tmaName :: Text
    , tmaUnit :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped TrialMethodAPI)

data TriedProcessAPI = TriedProcessAPI
    { tpaRecipe :: Text
    , tpaVariant :: Text
    , tpaProcessId :: Text
    , tpaFate :: TriedFate
    , tpaReasons :: [Text]
    -- ^ Why it stops
    , tpaHeldBack :: [Text]
    -- ^ The checks that keep the write from making it, its scores being those it would have
    , tpaBefore :: Maybe TriedStateAPI
    , tpaAfter :: Maybe TriedStateAPI
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped TriedProcessAPI)

-- | What a write would do to a process of the model, on the wire as its word in lower case.
data TriedFate
    = Appears
    | -- | Its files would no longer describe it.
      Leaves
    | Changes
    | -- | It is made today, and could not be any more.
      Stops
    deriving (Eq, Show, Generic)

fateOptions :: Options
fateOptions = defaultOptions{constructorTagModifier = map toLower}

instance ToJSON TriedFate where
    toJSON = genericToJSON fateOptions

instance FromJSON TriedFate where
    parseJSON = genericParseJSON fateOptions

instance ToSchema TriedFate where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions fateOptions)

data TriedStateAPI = TriedStateAPI
    { tsaExchanges :: [ExchangeWithUnit]
    , tsaScores :: [TriedScoreAPI]
    -- ^ One per impact category; none when its chain cannot be computed
    , tsaNotScored :: Maybe Text
    -- ^ Why its chain cannot be computed
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped TriedStateAPI)

data TriedScoreAPI = TriedScoreAPI
    { toaMethodId :: UUID
    , toaScore :: Maybe Double
    -- ^ Per unit of its product; null when this category gives none
    , toaWithoutSign :: Maybe Double
    -- ^ What each process of the chain adds, summed without its sign: a score near zero can hide large parts that cancel. A database whose detail this engine does not show counts as one process
    , toaNotScored :: Maybe Text
    -- ^ Why this category gives no score
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped TriedScoreAPI)

data TrialConsumerAPI = TrialConsumerAPI
    { tcaProcessId :: Text
    , tcaName :: Text
    , tcaLocation :: Text
    , tcaBuysFrom :: Text
    -- ^ The process of the model it buys from
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped TrialConsumerAPI)

-- | A process model as the database keeps it, and what a write did or would do. Each list is there, empty when it has nothing to say.
data RecipesAPI = RecipesAPI
    { rcaFiles :: Map Text Text
    -- ^ Every file by its name, the identifiers of the suppliers and of the flows filled in
    , rcaMade :: [MadeVariantAPI]
    -- ^ The processes this write added
    , rcaRemoved :: [MadeVariantAPI]
    -- ^ The processes this write took out, their files no longer describing them
    , rcaTakenOver :: [MadeVariantAPI]
    -- ^ The processes written by hand that the model makes from now on
    , rcaKept :: [MadeVariantAPI]
    -- ^ The processes the model made that stay as if written by hand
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

-- | The lines of the recipe that a process of the model is computed from.
data RecipeLinesAPI = RecipeLinesAPI
    { rlaRecipe :: Text
    , rlaVariant :: Text
    , rlaLines :: [RecipeLineAPI]
    -- ^ In the order of the recipe, a line repeated over a table once per row of it, and none for a line that an exception takes out. Two that reach the same supplier or flow are one line of the process, whose amount is their sum
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RecipeLinesAPI)

data RecipeLineAPI = RecipeLineAPI
    { liaLine :: Text
    , liaFormula :: Maybe Text
    -- ^ As the recipe writes it; null where it writes a number
    , liaValue :: Double
    , liaUnit :: Text
    , liaCells :: [RecipeCellAPI]
    -- ^ Every cell that the formula and the choice of the supplier or of the flow read, through the computed values too
    , liaException :: Maybe LineExceptionAPI
    -- ^ The exception that makes this line what it is for this process
    , liaReaches :: Maybe LineReachesAPI
    -- ^ What the line reaches, though its amount be zero; null when it is not counted
    , liaNotCounted :: Maybe Text
    -- ^ Why it is not counted
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RecipeLineAPI)

data RecipeCellAPI = RecipeCellAPI
    { ceaTable :: Text
    -- ^ As a recipe names it, without the @.csv@ of its file
    , ceaRow :: Maybe Text
    -- ^ Its name, or its number in a table whose rows have none; null in a table of one row
    , ceaColumn :: Text
    , ceaValue :: Text
    , ceaSources :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RecipeCellAPI)

data LineExceptionAPI = LineExceptionAPI
    { leaReason :: Text
    , leaAdded :: Bool
    -- ^ True when the recipe has no such line, false when the exception changes one of it
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped LineExceptionAPI)

-- | What a line gives to its process.
data LineReachesAPI = LineReachesAPI
    { lraKind :: ReachedKind
    , lraName :: Text
    -- ^ The row of @suppliers.csv@ or of @flows.csv@, or the recipe that makes the supplier
    , lraProcessId :: Maybe Text
    -- ^ The supplier; null for an emission or a resource, and where a line of amount zero reaches a variant that no process is made of
    , lraDatabase :: Maybe Text
    -- ^ The database that holds the supplier; null for the one that holds the model
    , lraFlowId :: Maybe UUID
    -- ^ The flow; null for an input or a waste
    , lraAmount :: Double
    -- ^ In the unit of what it reaches, as the process counts it
    , lraUnit :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped LineReachesAPI)

-- | The kind of a line, on the wire as a recipe names it: @input@, @waste@, @emission@ or @resource@.
data ReachedKind = ReachedInput | ReachedWaste | ReachedEmission | ReachedResource
    deriving (Eq, Show, Generic)

kindOptions :: Options
kindOptions = defaultOptions{constructorTagModifier = map toLower . drop (length ("Reached" :: String))}

instance ToJSON ReachedKind where
    toJSON = genericToJSON kindOptions

instance FromJSON ReachedKind where
    parseJSON = genericParseJSON kindOptions

instance ToSchema ReachedKind where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions kindOptions)

{- | Files of a process model to compute line by line, as a write would send them. No
file at all gives the model the database holds.
-}
data RecipesSheetRequest = RecipesSheetRequest
    { rsqFiles :: Map Text (Maybe FileSent)
    , rsqTakeOver :: Maybe [Text]
    , rsqKeep :: Maybe [Text]
    , rsqRecipe :: Maybe Text
    -- ^ The variants of this recipe alone, all when it is left out
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped RecipesSheetRequest)

instance FromJSON RecipesSheetRequest where
    parseJSON = parseClosed

-- | Processes already written, to make into variants.
data RecipesFromRequest = RecipesFromRequest
    { rfqProcessIds :: NonEmpty Text
    , rfqOtherDatabase :: Maybe Text
    -- ^ The database they are in, when it is not the one to write the variants in
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped RecipesFromRequest)

instance FromJSON RecipesFromRequest where
    parseJSON = parseClosed

-- | The files of a process model that makes processes already written. Nothing is written.
data RecipesFromAPI = RecipesFromAPI
    { rfrFiles :: Map Text FileSent
    -- ^ Each file as what it says, for a sheet, a trial or a write to take as it is
    , rfrTakeOver :: [Text]
    -- ^ The processes for the write to take over: those asked that a person wrote in this database
    , rfrUnstated :: Map Text (NonEmpty Text)
    -- ^ By process, what it states that the files do not
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RecipesFromAPI)

-- | A process model line by line, as these files would make it. Nothing is written.
data RecipesSheetAPI = RecipesSheetAPI
    { rshSays :: Map Text Object
    -- ^ What each file says, with what the engine found of its suppliers and its flows: a table as its @columns@ and its @rows@, a recipe as its keys and values. A write takes it back in this form
    , rshVariants :: [SheetVariantAPI]
    , rshChoices :: [SupplierChoiceAPI]
    -- ^ The suppliers to choose: no process answers their row, or several do
    , rshRefusals :: [Text]
    -- ^ What would refuse a write that changes something
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RecipesSheetAPI)

data SheetVariantAPI = SheetVariantAPI
    { shvRecipe :: Text
    , shvVariant :: Text
    , shvProcess :: Maybe SheetProcessAPI
    -- ^ Null while its name or its place cannot be written
    , shvMade :: Bool
    -- ^ Whether the database has this process today
    , shvWaits :: [Text]
    -- ^ What keeps the process from being made; empty when a write would make it
    , shvLines :: [SheetLineAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SheetVariantAPI)

data SheetProcessAPI = SheetProcessAPI
    { shpProcessId :: Text
    , shpName :: Text
    , shpPlace :: Text
    , shpProduct :: Text
    , shpUnit :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SheetProcessAPI)

data SheetLineAPI = SheetLineAPI
    { shlLine :: Text
    , shlWaits :: [Text]
    -- ^ What keeps it from being computed, empty when it is
    , shlGiven :: Maybe RecipeLineAPI
    -- ^ Null while it waits
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SheetLineAPI)

data SupplierChoiceAPI = SupplierChoiceAPI
    { schSupplier :: Text
    -- ^ The row of @suppliers.csv@
    , schMatching :: Bool
    -- ^ True when each of these answers the row, by its words or by its identifier, false when none does and these come nearest
    , schCandidates :: [SupplierCandidateAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplierChoiceAPI)

data SupplierCandidateAPI = SupplierCandidateAPI
    { scdProcessId :: Text
    , scdName :: Text
    , scdPlace :: Text
    , scdProduct :: Text
    , scdUnit :: Text
    , scdDatabase :: Maybe Text
    -- ^ Null for the database that holds the model
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplierCandidateAPI)
