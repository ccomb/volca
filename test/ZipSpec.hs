{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Contract for "Zip": pack every entry, in linear time, in the classic format
whenever it suffices and in ZIP64 past its limits.

The size guard dates from an O(n²) packing: on a real ILCD package (53 508
files) it turned an export into a ten-minute timeout. The guard counts what
packing allocates rather than how long it takes: doubling the entries doubles
the allocation of a linear packing and quadruples that of a quadratic one, on
any machine and under any load.

The format tests read the archive's end records: a ZIP64 archive carries the
ZIP64 end of central directory record, signed @PK\\6\\6@, which a classic one
never holds. zip-archive reads the classic format only, so an archive it reads
whole is classic indeed.
-}
module ZipSpec (spec) where

import Codec.Archive.Zip (Entry (..), filesInArchive, findEntryByPath, fromEntry, toArchive, zEntries)
import Codec.Archive.Zip.Conduit.UnZip (unZipStream)
import Codec.Archive.Zip.Conduit.Zip (ZipData (..))
import Conduit (lengthIfC, runConduit, sinkLazy, sourceLazy, yield, (.|))
import Control.Exception (evaluate)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (toLazyByteString, word16LE, word32LE, word64LE)
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.List (sort)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Word (Word32)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (getAllocationCounter)
import Test.Hspec

import Zip (Extent (..), directoryFits, entryNameFits, needsZip64, zipFiles, zipStreamed)

-- | Small entries, the shape an ILCD package has (many tiny XML files).
filesOf :: Int -> [(FilePath, BS.ByteString)]
filesOf n =
    [ ("processes/" ++ show i ++ ".xml", BS.replicate 64 65)
    | i <- [1 .. n]
    ]

manyFiles :: [(FilePath, BS.ByteString)]
manyFiles = filesOf 30_000

-- | The zip of these entries, whose names all fit.
zipped :: [(FilePath, BS.ByteString)] -> BL.ByteString
zipped = either (error . T.unpack) id . zipFiles

-- | Whether the archive carries the ZIP64 end of central directory record.
isZip64 :: BL.ByteString -> Bool
isZip64 = BS.isInfixOf "PK\x06\x06" . BL.toStrict

-- | The entries a streaming reader finds, which reads ZIP64 too.
entriesRead :: BL.ByteString -> IO Int
entriesRead bytes = runConduit (sourceLazy bytes .| void unZipStream .| lengthIfC isLeft)

-- | Bytes this thread allocates packing @n@ entries.
allocatedPacking :: Int -> IO Int64
allocatedPacking n = do
    before <- getAllocationCounter
    _ <- evaluate (BL.length (zipped (filesOf n)))
    after <- getAllocationCounter
    pure (before - after)

spec :: Spec
spec = do
    describe "Zip.zipFiles" $ do
        it "packs twice the entries for about twice the allocation, not four times" $ do
            once <- allocatedPacking 10_000
            twice <- allocatedPacking 20_000
            fromIntegral twice / fromIntegral once `shouldSatisfy` (< (3 :: Double))

        it "keeps every entry it was given" $ do
            let archive = toArchive (zipped manyFiles)
            sort (filesInArchive archive) `shouldBe` sort (map fst manyFiles)

        it "round-trips the entry bytes" $ do
            let archive = toArchive (zipped [("a/one.xml", "hello"), ("b/two.xml", "world")])
                contents p = fromEntry <$> findEntryByPath p archive
            contents "a/one.xml" `shouldBe` Just "hello"
            contents "b/two.xml" `shouldBe` Just "world"

        it "dates every entry 1 January 1980, so the bytes are the same from run to run" $ do
            map eLastModified (zEntries (toArchive (zipped [("a.xml", "a"), ("b.xml", "b")]))) `shouldBe` [315_532_800, 315_532_800]
            zipped [("a.xml", "a")] `shouldBe` zipped [("a.xml", "a")]

        it "writes 65 535 entries in the classic format" $ do
            let bytes = zipped (filesOf 65_535)
            isZip64 bytes `shouldBe` False
            length (filesInArchive (toArchive bytes)) `shouldBe` 65_535

        it "writes 65 536 entries in ZIP64, every one of them read back" $ do
            let bytes = zipped (filesOf 65_536)
            isZip64 bytes `shouldBe` True
            entriesRead bytes `shouldReturn` 65_536

        it "refuses a name of more than 65 535 bytes, counted in UTF-8" $ do
            zipFiles [(replicate 65_536 'a', "")] `shouldSatisfy` isLeft
            zipFiles [(concat (replicate 32_768 "\233"), "")] `shouldSatisfy` isLeft
            void (zipFiles [(replicate 65_535 'a', "")]) `shouldBe` Right ()

    describe "Zip.entryNameFits" $
        it "takes 65 535 bytes of name and no more" $ do
            entryNameFits (replicate 65_535 'a') `shouldBe` Right (replicate 65_535 'a')
            entryNameFits (replicate 65_536 'a') `shouldSatisfy` isLeft

    describe "Zip.needsZip64" $ do
        -- Deflate writes at most 4 294 967 295 bytes, the most 32 bits count, for 4 293 656 835.
        it "keeps the classic format for an entry deflate keeps within 32 bits" $
            needsZip64 (Measured 4_293_656_835) `shouldBe` False
        it "takes ZIP64 for an entry deflate may write past 32 bits" $
            needsZip64 (Measured 4_293_656_836) `shouldBe` True
        it "takes ZIP64 for an entry of unknown size" $
            needsZip64 Unmeasured `shouldBe` True

    describe "Zip.zipStreamed" $ do
        let streamed extent = runConduit (zipStreamed (fromGregorian 2_026 12 2) extent (yield ("bread.xml", ZipDataByteString "bread")) .| sinkLazy)
        it "writes a small export, whose size it knows, in the classic format" $ do
            bytes <- streamed (Measured 5)
            isZip64 bytes `shouldBe` False
            fmap fromEntry (findEntryByPath "bread.xml" (toArchive bytes)) `shouldBe` Just "bread"
        it "writes an export of unknown size in ZIP64" $ do
            bytes <- streamed Unmeasured
            isZip64 bytes `shouldBe` True
            entriesRead bytes `shouldReturn` 1

    describe "Zip.directoryFits" $ do
        let checked bytes = withSystemTempDirectory "zip" $ \dir -> BL.writeFile (dir </> "upload") bytes >> directoryFits (dir </> "upload")
        it "refuses a ZIP64 record declaring a directory of a terabyte in a file of 98 bytes" $
            (isLeft <$> checked forgedZip64) `shouldReturn` True
        it "refuses a ZIP64 record that is not where its locator says, which the library finds elsewhere" $ do
            (isLeft <$> checked ("x" <> forgedZip64)) `shouldReturn` True
            -- A classic record at the place stated does not stand for it.
            (isLeft <$> checked (classicEnd 0 0 <> BL.replicate 34 0 <> forgedZip64)) `shouldReturn` True
        it "refuses a classic record declaring a directory past the end of the file" $
            (isLeft <$> checked (classicEnd 0xFFFF 0)) `shouldReturn` True
        it "takes the archives the engine writes, classic and ZIP64" $ do
            classic <- either (fail . T.unpack) pure (zipFiles (filesOf 3))
            zip64 <- runConduit (zipStreamed (fromGregorian 2_026 12 2) Unmeasured (yield ("bread.xml", ZipDataByteString "bread")) .| sinkLazy)
            mapM checked [classic, zip64] `shouldReturn` [Right (), Right ()]
        it "takes a file that is no zip, which opening it then says" $
            checked "name,amount\nflour,1\n" `shouldReturn` Right ()

{- | The end records of a ZIP64 archive and nothing else: a directory of 2^40
bytes declared at offset 0, the locator, and the classic record that defers to
them.
-}
forgedZip64 :: BL.ByteString
forgedZip64 =
    toLazyByteString (word32LE 0x0606_4b50 <> word64LE 44 <> word16LE 45 <> word16LE 45 <> word32LE 0 <> word32LE 0 <> word64LE 0 <> word64LE 0 <> word64LE (2 ^ (40 :: Int)) <> word64LE 0)
        <> toLazyByteString (word32LE 0x0706_4b50 <> word32LE 0 <> word64LE 0 <> word32LE 1)
        <> classicEnd 0xFFFF_FFFF 0xFFFF_FFFF

-- | A classic end record with no entry, declaring a directory of this size at this offset.
classicEnd :: Word32 -> Word32 -> BL.ByteString
classicEnd directory offset = toLazyByteString (word32LE 0x0605_4b50 <> word16LE 0 <> word16LE 0 <> word16LE 0 <> word16LE 0 <> word32LE directory <> word32LE offset <> word16LE 0)
