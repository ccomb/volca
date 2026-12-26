{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Where a work package's database lands: which of this engine's databases
stand for the ones it was written on. Each is found by its release, then by
its name where it was packaged; one found by name alone may be another
release, and the database says which it was written on and which it is
replayed on. A package that carries its original's files lands on them when
this engine holds no database of the original's release, and never looks for
the original by name: a database of that name here need not be the one the
journal was written on. A package carrying the files its own database was
uploaded with lands on those, and asks for no original. A package whose database cannot be found is refused whole, with
everything missing named once: a database made again on less than it was
written on would link elsewhere, or nowhere, without a word.

The journal names processes by their ids, never their database, so a
dependency held here under another name replays all the same.
-}
module Database.Arrival (
    Asked (..),
    Retained (..),
    OriginRetained (..),
    Arrival (..),
    Landing (..),
    LandsOn (..),
    Landed (..),
    FilesFrom (..),
    arrivalOf,
    replacements,
    arrivalFile,
    readArrival,
    writeArrival,
) where

import Data.Aeson (FromJSON (..), ToJSON, (.!=), (.:), (.:?))
import qualified Data.Aeson as A
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.Either (partitionEithers)
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import API.JsonOptions (Stripped (..))
import Config (DatabaseConfig (..))
import Database.Crate (CarriedOriginal, Dependency (..), ReplaysOn (..), Required (..), Work (..), WorkOrigin (..))
import Database.Requirements (releaseLabel)
import Types (FileReading, Reading (..), Release (..), sameRelease)

-- | A database as a package asks for it: its name where it was packaged, and its release when it declares one.
data Asked = Asked
    { askName :: !Text
    , askRelease :: !(Maybe Release)
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Asked)

-- | A database a package asked for, and the one of this engine that stands for it.
data Retained = Retained
    { rtAsked :: !Asked
    , rtHere :: !Text
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Retained)

{- | The original a work package asked for, the database of this engine that
stands for it, and whether that database was made of the files the package
carried.
-}
data OriginRetained = OriginRetained
    { orAsked :: !Asked
    , orHere :: !Text
    , orCarried :: !Bool
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped OriginRetained)

-- | An origin recorded before packages carried their original's files came from none.
instance FromJSON OriginRetained where
    parseJSON = A.withObject "OriginRetained" $ \o -> OriginRetained <$> o .: "asked" <*> o .: "here" <*> o .:? "carried" .!= False

-- | Every database a work package was written on, as it asked for it and as it is found here: its original, if it has one, and its dependencies, in their order.
data Arrival = Arrival
    { arOrigin :: !(Maybe OriginRetained)
    , arDepends :: ![Retained]
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Arrival)

-- | Where a work package lands: the databases of this engine that stand for its dependencies, and what its journal replays on here.
data Landing = Landing
    { lnDepends :: ![Retained]
    , lnOrigin :: !LandsOn
    }

{- | What a work package's journal replays on here: no files, those of its own
database, which the package carries and which need no other database, or an
original's.
-}
data LandsOn = OnNoFiles | OnItsOwn !CarriedOriginal | OnLanded !Landed

-- | The original a work package's journal replays on, as it asked for it, how the package reads its files, and where they are.
data Landed = Landed
    { lgAsked :: !Asked
    , lgReading :: !FileReading
    , lgFiles :: !FilesFrom
    }

-- | The files a work package's journal replays on: those of a database this engine holds, or those the package carries.
data FilesFrom = HeldHere !DatabaseConfig | InPackage !CarriedOriginal

{- | The databases of this engine a work package lands on, or one refusal
naming everything it lacks. The original must be read from files: the journal
replays on them.
-}
arrivalOf :: M.Map Text DatabaseConfig -> Work -> Either Text Landing
arrivalOf configs work = case (landsOn (wkOrigin work), partitionEithers (map (\d -> retainedAs d <$> here d) (wkDepends work))) of
    (Right origin, ([], depends)) -> Landing depends <$> origin
    (origin, (missing, _)) -> Left (refusal (either pure (const []) origin <> missing))
  where
    retainedAs :: Dependency -> DatabaseConfig -> Retained
    retainedAs dependency config = Retained (askedFor dependency) (dcName config)

    landsOn :: WorkOrigin -> Either Missing (Either Text LandsOn)
    landsOn = \case
        NoOrigin -> Right (Right OnNoFiles)
        ItsOwnFiles carried -> Right (Right (OnItsOwn carried))
        AnOriginal on -> fmap OnLanded <$> landed on

    -- The files the package carries serve unless one database here, read from files, is of the original's release.
    landed :: ReplaysOn -> Either Missing (Either Text Landed)
    landed on = case (roCarried on, byRelease (roDatabase on)) of
        (Just _, Just config) | FromFiles _ <- dcReading config -> Right (Right (landing (HeldHere config)))
        (Just carried, _) -> Right (Right (landing (InPackage carried)))
        (Nothing, _) -> onFiles on <$> here (roDatabase on)
      where
        landing :: FilesFrom -> Landed
        landing = Landed (askedFor (roDatabase on)) (roReading on)

    heldBy :: Required -> [DatabaseConfig]
    heldBy required = [c | Declared release <- [required], c <- M.elems configs, maybe False (sameRelease release) (dcRelease c)]

    -- The one database of its release, the one of the same name among several.
    byRelease :: Dependency -> Maybe DatabaseConfig
    byRelease (Dependency name required) = case heldBy required of
        found
            | Just same <- find ((== name) . dcName) found -> Just same
        [one] -> Just one
        _ -> Nothing

    here :: Dependency -> Either Missing DatabaseConfig
    here dependency@(Dependency name required) = case (byRelease dependency, heldBy required) of
        (Just config, _) -> Right config
        (Nothing, found@(_ : _)) -> Left (Ambiguous (either id releaseLabel (asRelease required)) (map dcName found))
        (Nothing, []) -> maybe (Left (Absent (labelOf name required))) Right (M.lookup name configs)

    onFiles :: ReplaysOn -> DatabaseConfig -> Either Text Landed
    onFiles on config = case dcReading config of
        FromFiles _ -> Right (Landed (askedFor (roDatabase on)) (roReading on) (HeldHere config))
        FromJournal -> Left (dcName config <> " is written from its journal, and holds no files for this package's journal to replay on: " <> uploadFiles)
        ByModel _ -> Left (dcName config <> " is divided from its parent by a system model, and this package's journal replays on files read as it says, not on a division: " <> uploadFiles)
      where
        uploadFiles :: Text
        uploadFiles = "upload the files of " <> askName (askedFor (roDatabase on)) <> ", then import the package again."

    refusal :: [Missing] -> Text
    refusal missing =
        T.unwords $
            [ "This package needs " <> T.intercalate "; " absent <> ", which this engine does not hold: upload " <> (if length absent == 1 then "it" else "them") <> ", then import the package again."
            | let absent = [label | Absent label <- missing]
            , not (null absent)
            ]
                <> [label <> " is held here by " <> T.intercalate " and " names <> ", which the import cannot choose between: take all but one away (delete it, or remove it from the configuration), then import the package again." | Ambiguous label names <- missing]

-- | Why a database a package asks for is not found here.
data Missing = Absent !Text | Ambiguous !Text ![Text]

askedFor :: Dependency -> Asked
askedFor (Dependency name required) = Asked name (case required of Declared release -> Just release; Undeclared _ -> Nothing)

-- | A database as the refusal names it: by its release, under any name, or by the name it must be uploaded under.
labelOf :: Text -> Required -> Text
labelOf name = \case
    Declared release -> releaseLabel release <> ", under any name"
    Undeclared shown -> shown <> ", under the name " <> name

-- | A database's release, or the name it is shown by when it declares none.
asRelease :: Required -> Either Text Release
asRelease = \case
    Declared release -> Right release
    Undeclared shown -> Left shown

-- | Kept beside the database's @meta.toml@: what the package asked for is said nowhere else.
arrivalFile :: FilePath
arrivalFile = "arrival.json"

writeArrival :: FilePath -> Arrival -> IO ()
writeArrival home = BL.writeFile (home </> arrivalFile) . A.encode

-- | What a database's package asked for, when it came in one: 'Left' with the reason when its record does not read.
readArrival :: FilePath -> IO (Either Text (Maybe Arrival))
readArrival home = do
    let path = home </> arrivalFile
    present <- doesFileExist path
    if present
        then first (\err -> T.pack path <> " does not read: " <> T.pack err) . fmap Just . A.eitherDecode <$> BL.readFile path
        else pure (Right Nothing)

{- | One sentence per database the package asked for in a release this engine
does not hold, found by its name in another: the database was written on
one, and is replayed on the other.
-}
replacements :: M.Map Text DatabaseConfig -> Arrival -> [Text]
replacements configs arrival =
    [ "Written on " <> releaseLabel asked <> ", it is replayed on " <> rtHere r <> foldMap ((" (" <>) . (<> ")") . releaseLabel) held <> "."
    | r <- maybe id ((:) . (\o -> Retained (orAsked o) (orHere o))) (arOrigin arrival) (arDepends arrival)
    , let held = dcRelease =<< M.lookup (rtHere r) configs
    , Just asked <- [askRelease (rtAsked r)]
    , not (maybe False (sameRelease asked) held)
    ]
