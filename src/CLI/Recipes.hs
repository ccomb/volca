{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | The files of a process model in a folder of the computer, where a person
corrects them, and what differs between them and those the engine keeps.
-}
module CLI.Recipes (
    readModelFolder,
    fillModelFolder,
    SinceSent (..),
    sinceSent,
) where

import CLI.Types (Differing (..))
import Control.Exception (IOException, displayException, try)
import Control.Monad (filterM)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Either (partitionEithers)
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.RecipeFile (FileName (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath (takeExtension, takeFileName, (</>))

-- | The tables and the recipes at the top of a folder, each by its name. Other files are not the model's.
readModelFolder :: FilePath -> IO (Either Text (M.Map FileName Text))
readModelFolder folder = attempting $ do
    found <- modelFilesIn folder
    texts <- mapM (\name -> fmap (FileName (T.pack name),) <$> readText (folder </> name)) found
    pure $ case partitionEithers texts of
        (fault : others, _) -> Left (T.intercalate "\n" (fault : others))
        ([], []) -> Left ("there is no .csv or .toml file in " <> T.pack folder)
        ([], files) -> Right (M.fromList files)

-- | The names of the tables and recipes at the top of a folder.
modelFilesIn :: FilePath -> IO [FilePath]
modelFilesIn folder = filterM (doesFileExist . (folder </>)) . filter modelFile =<< listDirectory folder

modelFile :: FilePath -> Bool
modelFile name = takeExtension name `elem` [".csv", ".toml"]

-- | A file's text, without the mark a spreadsheet may put first.
readText :: FilePath -> IO (Either Text Text)
readText path = first (const (T.pack path <> " is not written in UTF-8")) . fmap (\text -> fromMaybe text (T.stripPrefix "\xFEFF" text)) . TE.decodeUtf8' <$> BS.readFile path

{- | Write the files of a model in a folder, made if need be. A file there that
says something else may hold corrections not sent yet, so all of them are named
and nothing is written, unless the caller chose to replace them. The names come
from the engine, and one that leads out of the folder is refused. The answer is
the files of the folder that the model does not hold: they stay, and the next
write from this folder would send them.
-}
fillModelFolder :: Differing -> FilePath -> M.Map FileName Text -> IO (Either Text [FileName])
fillModelFolder differing folder files
    | not (null astray) = pure (Left ("not the name of a file of a model: " <> T.intercalate ", " astray))
    | otherwise = attempting $ do
        others <- case differing of
            ReplaceDiffering -> pure []
            KeepDiffering -> catMaybes <$> mapM saysElse (M.toList files)
        if null others
            then Right <$> (createDirectoryIfMissing True folder >> mapM_ write (M.toList files) >> notHeld)
            else pure (Left (T.intercalate ", " others <> " in " <> T.pack folder <> " would be lost: add --force to replace, or name another folder"))
  where
    astray :: [Text]
    astray = [name | FileName name <- M.keys files, takeFileName (T.unpack name) /= T.unpack name || not (modelFile (T.unpack name))]

    notHeld :: IO [FileName]
    notHeld = sort . filter (`M.notMember` files) . map (FileName . T.pack) <$> modelFilesIn folder

    path :: FileName -> FilePath
    path (FileName name) = folder </> T.unpack name

    saysElse :: (FileName, Text) -> IO (Maybe Text)
    saysElse (file@(FileName name), text) = do
        there <- doesFileExist (path file)
        said <- if there then Just <$> readText (path file) else pure Nothing
        pure (if maybe True (== Right text) said then Nothing else Just name)

    write :: (FileName, Text) -> IO ()
    write (file, text) = BS.writeFile (path file) (TE.encodeUtf8 text)

-- | What the engine keeps, beside what a folder sent it.
data SinceSent = SinceSent
    { ssLeftAlone :: [FileName]
    -- ^ The files of the model that the folder does not hold: they stay as they were
    , ssCompleted :: [FileName]
    -- ^ The files the engine keeps with more than was sent, an identifier found or a row numbered
    }
    deriving (Eq, Show)

sinceSent :: M.Map FileName Text -> M.Map FileName Text -> SinceSent
sinceSent sent kept =
    SinceSent
        { ssLeftAlone = M.keys (kept `M.difference` sent)
        , ssCompleted = [file | (file, True) <- M.toList (M.intersectionWith (/=) sent kept)]
        }

-- | The system's own words name the file.
attempting :: IO (Either Text a) -> IO (Either Text a)
attempting act = either (Left . refused) id <$> try act
  where
    refused :: IOException -> Text
    refused = T.pack . displayException
