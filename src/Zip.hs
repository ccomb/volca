{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Zip archives the engine writes, in the classic format whenever it suffices
and in ZIP64 past its limits.

The classic format counts entries on 16 bits and sizes and offsets on 32: an
archive of more than 65 535 entries, or of an entry or an offset past 4 GB,
needs the ZIP64 extension, which every current reader opens and some older ones
do not. "Codec.Archive.Zip.Conduit.Zip" switches to it by itself for the entry
count, the offsets and an entry whose size it knows. The one decision it cannot
take is for an entry it compresses as it is read, whose size it learns only once
the entry is written: whether its header carries the ZIP64 fields has to be said
before. 'Extent' says what is known of it, and 'needsZip64' decides from that.

Paths use forward slashes on every OS, as the zip format mandates; callers are
responsible for that and for uniqueness.
-}
module Zip (Extent (..), zipFiles, zipStreamed, entryNameFits, needsZip64, deflateBound) where

import Codec.Archive.Zip.Conduit.Zip (ZipData (..), ZipEntry (..), ZipOptions (..), defaultZipOptions, zipStream)
import Conduit (ConduitT, MonadThrow, PrimMonad, mapC, runConduit, sinkLazy, yieldMany, (.|))
import Control.Monad (void)
import Control.Monad.ST (runST)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.LocalTime (LocalTime (..), midnight)

-- | What is known of the size of an entry compressed as it is read.
data Extent
    = -- | Its bytes are in memory, and this many.
      Measured !Int64
    | -- | Its bytes are written as they are read: the size is known at the end only.
      Unmeasured
    deriving (Eq, Show)

{- | Whether an entry of this extent needs the ZIP64 fields in its header.

Compressing can make an entry larger than it was, by little: deflate never
writes more than 'deflateBound' bytes, so an entry whose bound stays within
32 bits is written in the classic format, and only one past it takes ZIP64.
An entry of unknown size takes it, since nothing bounds it.
-}
needsZip64 :: Extent -> Bool
needsZip64 = \case
    Measured size -> deflateBound size > 0xFFFFFFFF
    Unmeasured -> True

{- | The most bytes deflate writes for this many, as zlib's @deflateBound@ gives
it. It holds for one stream compressed without a flush between chunks, which is
how "Data.Conduit.Zlib.compress" compresses an entry.
-}
deflateBound :: Int64 -> Int64
deflateBound size = size + size `div` 4096 + size `div` 16384 + size `div` 33554432 + 13

{- | A path the zip format can carry: its name is counted on 16 bits, in UTF-8
bytes. The one failure the writing could meet, so it is checked before.
-}
entryNameFits :: FilePath -> Either Text FilePath
entryNameFits path
    | BS.length (TE.encodeUtf8 (T.pack path)) <= 0xFFFF = Right path
    | otherwise = Left ("A file name of more than 65 535 bytes cannot be written in a zip: " <> T.take 80 (T.pack path) <> "…")

{- | Pack @(path, bytes)@ entries into a zip archive, in the order given.

Every entry's size is known, so the archive is classic unless it holds more than
65 535 entries or passes 4 GB somewhere. Entries are dated 1 January 1980, the
earliest date the format holds, so the bytes are the same from run to run.
Linear in the number of entries.
-}
zipFiles :: [(FilePath, BS.ByteString)] -> Either Text BL.ByteString
zipFiles files = do
    mapM_ (entryNameFits . fst) files
    pure (runST (runConduit (yieldMany [(entryOn earliest path, ZipDataByteString (BL.fromStrict bytes)) | (path, bytes) <- files] .| void (zipStream defaultZipOptions) .| sinkLazy)))
  where
    earliest = fromGregorian 1980 1 1

{- | A zip written as it is sent, entry after entry, so a large entry is never
held whole in memory. Entries are dated the given day. Every entry compressed as
it is read takes the ZIP64 fields when the extent given says it may need them;
the archive is classic otherwise.
-}
zipStreamed :: (MonadThrow m, PrimMonad m) => Day -> Extent -> ConduitT () (FilePath, ZipData m) m () -> ConduitT () BS.ByteString m ()
zipStreamed day extent entries = entries .| mapC (first (entryOn day)) .| void (zipStream defaultZipOptions{zipOpt64 = needsZip64 extent})

entryOn :: Day -> FilePath -> ZipEntry
entryOn day path = ZipEntry{zipEntryName = Left (T.pack path), zipEntryTime = LocalTime day midnight, zipEntrySize = Nothing, zipEntryExternalAttributes = Nothing}
