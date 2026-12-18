{-# LANGUAGE TypeApplications #-}

{- | A cache kept on disk as compressed 'Store' bytes, beside the source it was
read from. Reading it says why there is nothing to use, and writing it says why
it failed, so the caller can log the reason; an interrupt is not taken for
either and still stops the engine.
-}
module Data.CacheFile (
    ReadFrom (..),
    readCacheFile,
    writeCacheFile,
) where

import qualified Codec.Compression.Zstd as Zstd
import Control.Exception (IOException, displayException, try)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Store (Store, decode, encode)
import System.Directory (getModificationTime, renameFile)

-- | The file or directory a cache was read from: a cache older than it is not used.
newtype ReadFrom = ReadFrom FilePath

{- | What the cache file keeps, when it is no older than what it was read from;
otherwise ('Left') why there is nothing in it to use.
-}
readCacheFile :: (Store a) => FilePath -> ReadFrom -> IO (Either String a)
readCacheFile file (ReadFrom source) = do
    times <- try @IOException ((,) <$> getModificationTime file <*> getModificationTime source)
    case times of
        Left err -> pure (Left (displayException err))
        Right (cached, edited)
            | cached < edited -> pure (Left "it is older than what it was read from")
            | otherwise -> either (Left . displayException) kept <$> try @IOException (BS.readFile file)
  where
    kept :: (Store a) => BS.ByteString -> Either String a
    kept bytes = case Zstd.decompress bytes of
        Zstd.Decompress raw -> first displayException (decode raw)
        Zstd.Error why -> Left ("it does not decompress: " <> why)
        -- Bytes zstd does not take for a frame land here too, not under Error.
        Zstd.Skip -> Left "it holds no frame this engine writes"

{- | Keep a value in the cache file; 'Left' says why it could not be written.
Written under another name and renamed: a stop in the middle leaves no half
file, and a cache file the engine may not write over is still replaced.
-}
writeCacheFile :: (Store a) => FilePath -> a -> IO (Either String ())
writeCacheFile file value =
    first (displayException @IOException) <$> try (BS.writeFile partial (Zstd.compress 1 (encode value)) >> renameFile partial file)
  where
    partial :: FilePath
    partial = file <> ".part"
