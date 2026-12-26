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

Reading is left to "Codec.Archive.Zip", once 'directoryFits' has checked that
the file does not make it allocate more than the file holds.
-}
module Zip (Extent (..), zipFiles, zipStreamed, entryNameFits, needsZip64, deflateBound, directoryFits) where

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
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withBinaryFile)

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
    earliest :: Day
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

{- | Whether every central directory a zip file's end records declare lies
within the file.

"Codec.Archive.Zip" allocates the size of directory an end record declares
before it reads a byte of it, and a ZIP64 record declares it on 64 bits: an
upload of a hundred bytes declaring a terabyte would end the process for want
of memory, which no exception handler catches. This finds the end records as
that library does, every record ending the file with its comment, whether
the library would settle on it or on another, and refuses the file when one
declares a directory past its end, or points to a ZIP64 record that is not
there: the library would look for it elsewhere. A file with no end record
passes: it is no zip, and opening it says so.
-}
directoryFits :: FilePath -> IO (Either Text ())
directoryFits path = withBinaryFile path ReadMode $ \h -> do
    size <- hFileSize h
    let start = max 0 (size - 0xFFFF - 22)
    tailBytes <- readAt h start (fromIntegral (size - start))
    sequence_ <$> traverse (recordFits h size . (start +)) (endRecords tailBytes)
  where
    -- An end record ends the file: its comment, whose length it gives, runs to the last byte.
    endRecords :: BS.ByteString -> [Integer]
    endRecords bytes =
        [ fromIntegral at
        | at <- [0 .. BS.length bytes - 22]
        , littleEndian 4 bytes at == 0x06054b50
        , littleEndian 2 bytes (at + 20) + 22 == fromIntegral (BS.length bytes - at)
        ]

    -- A ZIP64 locator just before the end record sends the reading to the record it names.
    recordFits :: Handle -> Integer -> Integer -> IO (Either Text ())
    recordFits h size end = do
        locator <- if end >= 20 then readAt h (end - 20) 20 else pure BS.empty
        case zip64Place locator of
            Nothing -> (\record -> within size (littleEndian 4 record 12) (littleEndian 4 record 16)) <$> readAt h end 22
            Just place -> zip64Fits size <$> if place < size then readAt h place 56 else pure BS.empty

-- | Where a ZIP64 locator says its record is, when these bytes are one.
zip64Place :: BS.ByteString -> Maybe Integer
zip64Place bytes
    | BS.length bytes == 20 && littleEndian 4 bytes 0 == 0x07064b50 = Just (littleEndian 8 bytes 8)
    | otherwise = Nothing

-- | Whether the directory a ZIP64 record declares lies within a file of this many bytes, given what is found where the locator points.
zip64Fits :: Integer -> BS.ByteString -> Either Text ()
zip64Fits size record
    | BS.length record == 56 && littleEndian 4 record 0 == 0x06064b50 = within size (littleEndian 8 record 40) (littleEndian 8 record 48)
    | otherwise = Left "The zip holds no ZIP64 record where it says: the file is damaged or forged, and is not opened."

-- | Whether, in a file of this many bytes, a directory of this size lies within it at this offset.
within :: Integer -> Integer -> Integer -> Either Text ()
within size directory offset
    | offset + directory <= size = Right ()
    | otherwise = Left ("The zip's end record places its central directory past the end of its " <> T.pack (show size) <> " bytes: the file is damaged or forged, and is not opened.")

-- | The unsigned number these bytes give from this index, least significant byte first.
littleEndian :: Int -> BS.ByteString -> Int -> Integer
littleEndian width bytes at = foldr (\k number -> number * 256 + fromIntegral (BS.index bytes (at + k))) 0 [0 .. width - 1]

readAt :: Handle -> Integer -> Int -> IO BS.ByteString
readAt h offset count = hSeek h AbsoluteSeek offset >> BS.hGet h count
