{-# LANGUAGE TypeApplications #-}

{- | A cache kept on disk as compressed 'Store' bytes, beside the source it was
read from. Reading it says why there is nothing to use, and writing it says why
it failed, so the caller can log the reason; an interrupt is not taken for
either and still stops the engine.
-}
module Data.CacheFile (
    readCacheFile,
    writeCacheFile,
) where

import qualified Codec.Compression.Zstd as Zstd
import Control.Exception (IOException, try)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Store (Store, decode, encode)
import System.Directory (getModificationTime)

{- | What the cache file keeps, when it is no older than its source; otherwise
('Left') why there is nothing in it to use.
-}
readCacheFile :: (Store a) => FilePath -> FilePath -> IO (Either String a)
readCacheFile source file = do
    times <- try @IOException ((,) <$> getModificationTime file <*> getModificationTime source)
    case times of
        Left err -> pure (Left (show err))
        Right (cached, edited)
            | cached < edited -> pure (Left "it is older than what it was read from")
            | otherwise -> either (Left . show) kept <$> try @IOException (BS.readFile file)
  where
    kept bytes = case Zstd.decompress bytes of
        Zstd.Decompress raw -> first show (decode raw)
        Zstd.Error why -> Left ("it does not decompress: " <> why)
        -- Bytes zstd does not take for a frame land here too, not under Error.
        Zstd.Skip -> Left "it holds no frame this engine writes"

-- | Keep a value in the cache file; 'Left' says why it could not be written.
writeCacheFile :: (Store a) => FilePath -> a -> IO (Either String ())
writeCacheFile file value = first (show @IOException) <$> try (BS.writeFile file (Zstd.compress 1 (encode value)))
