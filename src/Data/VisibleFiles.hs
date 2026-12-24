{- | The files of a folder that may be data.

An archive made on macOS holds a hidden @._name@ for each file, with the
file's extension and none of its content, beside it or under a @__MACOSX@
folder mirroring the others. Whatever looks in a folder for data lists it here.
-}
module Data.VisibleFiles (visibleEntries, visibleFiles, listDirectoryRecursive) where

import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

-- | What a folder holds, hidden entries and the mirror macOS makes aside.
visibleEntries :: FilePath -> IO [FilePath]
visibleEntries dir = filter (\name -> take 1 name /= "." && name /= "__MACOSX") <$> listDirectory dir

-- | Every file under a folder that 'visibleEntries' reaches.
visibleFiles :: FilePath -> IO [FilePath]
visibleFiles = filesBy visibleEntries

-- | Every file under a folder, the hidden ones included.
listDirectoryRecursive :: FilePath -> IO [FilePath]
listDirectoryRecursive = filesBy listDirectory

-- | Every file under a folder, each folder listed by the function given.
filesBy :: (FilePath -> IO [FilePath]) -> FilePath -> IO [FilePath]
filesBy entriesOf dir = fmap concat . traverse (at . (dir </>)) =<< entriesOf dir
  where
    at :: FilePath -> IO [FilePath]
    at path = doesDirectoryExist path >>= \isFolder -> if isFolder then filesBy entriesOf path else pure [path]
