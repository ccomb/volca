{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Where a work package's database lands: which of this engine's databases
stand for the ones it was written on. Each is found by its release, then by
its name where it was packaged; one found by name alone may be another
release, and the database says which it was written on and which it is
replayed on. A package whose database cannot be found is refused whole, with
everything missing named once: a database made again on less than it was
written on would link elsewhere, or nowhere, without a word.

The journal names processes by their ids, never their database, so a
dependency held here under another name replays all the same.
-}
module Database.Arrival (
    Asked (..),
    Retained (..),
    Arrival (..),
    arrivalOf,
    replacements,
    arrivalFile,
    readArrival,
    writeArrival,
) where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as A
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.Either (partitionEithers)
import qualified Data.Map.Strict as M
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import API.JsonOptions (Stripped (..))
import Config (DatabaseConfig (..))
import Database.Crate (Dependency (..), ReplaysOn (..), Required (..), Work (..))
import Database.Requirements (releaseLabel)
import Types (Reading (..), Release (..), sameRelease)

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

-- | Every database a work package was written on, as it asked for it and as it is found here: its original, if it has one, and its dependencies, in their order.
data Arrival = Arrival
    { arOrigin :: !(Maybe Retained)
    , arDepends :: ![Retained]
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped Arrival)

{- | The databases of this engine a work package lands on, or one refusal
naming everything it lacks. The original must be read from files: the journal
replays on them.
-}
arrivalOf :: M.Map Text DatabaseConfig -> Work -> Either Text Arrival
arrivalOf configs work = case (traverse (retained . roDatabase) (wkOrigin work), partitionEithers (map retained (wkDepends work))) of
    (Right origin, ([], depends)) -> Arrival origin depends <$ mapM_ readsFiles origin
    (origin, (missing, _)) -> Left (refusal (either pure (const []) origin <> missing))
  where
    retained :: Dependency -> Either Missing Retained
    retained dependency = Retained (askedFor dependency) <$> here dependency

    here :: Dependency -> Either Missing Text
    here (Dependency name required) = case [dcName c | Declared release <- [required], c <- M.elems configs, maybe False (sameRelease release) (dcRelease c)] of
        holders
            | name `elem` holders -> Right name
        [one] -> Right one
        holders@(_ : _) -> Left (Ambiguous (either id releaseLabel (asRelease required)) holders)
        []
            | M.member name configs -> Right name
            | otherwise -> Left (Absent (labelOf name required))

    readsFiles :: Retained -> Either Text ()
    readsFiles r = case dcReading <$> M.lookup (rtHere r) configs of
        Just FromJournal -> Left (rtHere r <> " is written from its journal, and holds no files for this package's journal to replay on: upload the files of " <> askName (rtAsked r) <> ", then import the package again.")
        _ -> Right ()

    refusal :: [Missing] -> Text
    refusal missing =
        T.unwords $
            [ "This package needs " <> T.intercalate "; " absent <> ", which this engine does not hold: upload " <> (if length absent == 1 then "it" else "them") <> ", then import the package again."
            | let absent = [label | Absent label <- missing]
            , not (null absent)
            ]
                <> [label <> " is held here by " <> T.intercalate " and " holders <> ", which the import cannot choose between: delete all but one, then import the package again." | Ambiguous label holders <- missing]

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
    | r <- maybe id (:) (arOrigin arrival) (arDepends arrival)
    , let held = dcRelease =<< M.lookup (rtHere r) configs
    , Just asked <- [askRelease (rtAsked r)]
    , not (maybe False (sameRelease asked) held)
    ]
