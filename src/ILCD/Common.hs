{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | What an ILCD file declares about itself, and what a directory of them adds
up to.

An ILCD package holds one XML file per dataset, and a dataset is named by the
UUID inside the file, not by the file's name. Two files can therefore claim one
UUID - which is how the format publishes a revision, the superseded file often
staying beside the new one - and a directory listing says nothing about which
is which. The version each file declares does, and that is what 'latestByUUID'
reads.
-}
module ILCD.Common (
    listXMLFiles,
    DataSetVersion,
    readDataSetVersion,
    showDataSetVersion,
    declaredVersion,
    Claimed (..),
    Indexed (..),
    latestByUUID,
    unreadLine,
    tightCloseTags,
    readILCDFile,
    CommentParts (..),
    commentParts,
    extensionNamespace,
    schemaPercent,
) where

import Control.Monad (mfilter)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isSpace, toLower)
import Data.Either (partitionEithers)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import EcoSpold.Common (bsToText, isElement)
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))
import qualified Xeno.SAX as X

-- | A line's comment as ILCD can hold it ('commentParts').
data CommentParts
    = -- | Written as it is.
      Whole !Text
    | -- | Written cut, the whole text kept beside it.
      Cut {cpShown :: !Text, cpWhole :: !Text}
    deriving (Eq, Show)

{- | A line's comment as ILCD can hold it: the comment itself up to 500
characters, the most the schema allows; past that, its first 499 characters
and an ellipsis, with the whole text to keep beside them. The schema takes
one comment per language, so a long one cannot be written in parts. A reader
strips a comment's edges, so a long one is cut once stripped: otherwise the
part shown, stripped, would no longer begin the whole text.
-}
commentParts :: Text -> CommentParts
commentParts c
    | T.length c <= 500 = Whole c
    | T.length stripped <= 500 = Whole stripped
    | otherwise = Cut{cpShown = T.take 499 stripped <> "\x2026", cpWhole = stripped}
  where
    stripped = T.strip c

{- | The namespace of what the engine writes in an ILCD extension slot
(@common:other@), which other tools leave aside. Published files carry it:
it never changes.
-}
extensionNamespace :: Text
extensionNamespace = "https://volca.run/ilcd"

{- | A percentage as the schema's @common:Perc@ holds it: five digits at most,
three of them after the point. 33.333333 is 33.333, 123.4567 is 123.46. A
number of more than five digits before the point has no form the schema
takes, and is given back whole.
-}
schemaPercent :: Double -> Double
schemaPercent p
    | isNaN p || isInfinite p || before > 5 = p
    | otherwise = fromIntegral (round (p * scale) :: Integer) / scale
  where
    before :: Int
    before = length (show (truncate (abs p) :: Integer))

    scale :: Double
    scale = 10 ^ min 3 (5 - before)

{- | The file with the space some packages write before a closing tag's bracket
(@</referenceToX >@) removed.

The SAX parser takes such a tag for an opening one, so everything it closes
stays open: a citation seen through it would never end. Only whitespace is legal
there, so removing it changes nothing a conforming reader would see in the
markup. A @</@ inside a CDATA section or a comment is rewritten all the same,
losing at most the spaces before its @>@.
-}
tightCloseTags :: BS.ByteString -> BS.ByteString
tightCloseTags = BS.concat . go
  where
    go :: BS.ByteString -> [BS.ByteString]
    go s = case BS.breakSubstring "</" s of
        (before, rest)
            | BS.null rest -> [before]
            | otherwise ->
                let (name, after) = BS8.break (\c -> isSpace c || c == '>') (BS.drop 2 rest)
                 in before : "</" : name : go (BS8.dropWhile isSpace after)

{- | An ILCD file's bytes, ready for the SAX parser, or nothing for a file cut
short: every reader goes through here, so none depends on its caller having
tightened the closing tags or looked for the end.
-}
readILCDFile :: FilePath -> IO (Maybe BS.ByteString)
readILCDFile = fmap (mfilter closesItsRoot . Just . tightCloseTags) . BS.readFile

{- | Whether the last closing tag is the root element's.

The SAX parser does not ask: a file cut in its text reads up to there, and a
process would be taken with the exchanges written before the cut.
-}
closesItsRoot :: BS.ByteString -> Bool
closesItsRoot bytes = lastClosed bytes == rootOpened bytes
  where
    -- The declaration and the comments before the root are passed over whole.
    rootOpened :: BS.ByteString -> BS.ByteString
    rootOpened s
        | "?" `BS.isPrefixOf` tag = rootOpened (snd (BS.breakSubstring "?>" tag))
        | "!--" `BS.isPrefixOf` tag = rootOpened (snd (BS.breakSubstring "-->" tag))
        | "!" `BS.isPrefixOf` tag = rootOpened tag
        | otherwise = BS8.takeWhile (\c -> not (isSpace c || c == '>')) tag
      where
        tag :: BS.ByteString
        tag = BS.drop 1 (BS8.dropWhile (/= '<') s)

    lastClosed :: BS.ByteString -> BS.ByteString
    lastClosed s = case BS8.breakEnd (== '<') s of
        (before, tag)
            | BS.null before -> ""
            | "/" `BS.isPrefixOf` tag -> BS8.takeWhile (/= '>') (BS.drop 1 tag)
            | otherwise -> lastClosed (BS.dropEnd 1 before)

{- | The XML files of a directory, in one order. A hidden one is no dataset:
some systems keep one beside each file they copy.

Sorted, because 'listDirectory' answers in whatever order the file system holds
them: an unsorted listing makes a database depend on the machine it was read on
before anything else has a chance to.
-}
listXMLFiles :: FilePath -> IO [FilePath]
listXMLFiles d = do
    fs <- listDirectory d
    return (sort [d </> f | f <- fs, map toLower (takeExtension f) == ".xml", take 1 f /= "."])

{- | The version an ILCD dataset declares, as the numbers it is compared on.

@\<common:dataSetVersion\>@ is written @03.00.000@, three groups counting major,
minor and patch. The comparison is on the numbers and not on the text, where
@10.00.000@ would sort below @09.00.000@.
-}
newtype DataSetVersion = DataSetVersion (NonEmpty Int)
    deriving (Eq, Ord, Show)

-- | Read a declared version, or nothing when it is not a run of dotted numbers.
readDataSetVersion :: Text -> Maybe DataSetVersion
readDataSetVersion t = DataSetVersion <$> (NE.nonEmpty =<< traverse group (T.splitOn "." (T.strip t)))
  where
    group :: Text -> Maybe Int
    group g = case TR.decimal g of
        Right (n, rest) | T.null rest -> Just n
        _ -> Nothing

-- | The version as a message names it: the numbers, without the source padding.
showDataSetVersion :: DataSetVersion -> Text
showDataSetVersion (DataSetVersion ns) = T.intercalate "." (map (T.pack . show) (NE.toList ns))

{- | The version an ILCD file declares, read on its own.

Every kind of ILCD dataset carries @\<common:dataSetVersion\>@ in the same place
and nothing else does, so one reader serves the four the engine opens and none
of their parsers has to grow a field for a value they only need when two files
collide. The first one wins, since a file that names another dataset names it
by reference and not by repeating the element.
-}
declaredVersion :: BS.ByteString -> Maybe DataSetVersion
declaredVersion bytes = case X.fold openTag attr endOpen txt closeTag cdata (VState Nothing []) bytes of
    Left _ -> Nothing
    Right s -> vsVersion s
  where
    openTag s _ = s{vsAccum = []}
    attr s _ _ = s
    endOpen s _ = s
    txt s content = s{vsAccum = content : vsAccum s}
    cdata = txt
    closeTag s tag
        | isElement tag "dataSetVersion" && isNothing (vsVersion s) =
            s{vsVersion = readDataSetVersion (T.concat (reverse (map bsToText (vsAccum s)))), vsAccum = []}
        | otherwise = s{vsAccum = []}

data VState = VState
    { vsVersion :: !(Maybe DataSetVersion)
    , vsAccum :: ![BS.ByteString]
    }

-- | One file, the UUID it claimed, and what was read out of it.
data Claimed a = Claimed
    { claimFile :: !FilePath
    , claimUUID :: !UUID
    , claimContent :: !a
    }

{- | A directory read into one dataset per UUID, and the files that lost.

'ixSuperseded' carries one line per file a newer version replaced, for the
caller to report: a file dropped without a word is a dataset the user believes
they loaded. 'ixUnread' names, for the same reason, the files that hold no
dataset this reader can read.
-}
data Indexed a = Indexed
    { ixByUUID :: !(M.Map UUID a)
    , ixSuperseded :: ![Text]
    , ixUnread :: ![FilePath]
    }

{- | The line naming the files that do not read, or nothing when every file
reads. The first ten are named: a package with one such file often has
thousands.
-}
unreadLine :: [FilePath] -> Maybe Text
unreadLine [] = Nothing
unreadLine files = Just (T.pack (show (length files)) <> " file(s) malformed, cut short, or without what an ILCD dataset must state (identifier, name, reference unit): " <> T.intercalate ", " (map T.pack (take 10 files)) <> more)
  where
    more :: Text
    more = if length files > 10 then ", and " <> T.pack (show (length files - 10)) <> " more" else ""

{- | One dataset per UUID: the file declaring the highest version, and a word
about each file it replaces. A file that does not read is given by its path
(Left), and comes back in 'ixUnread'.

Two files at the same highest version name no winner, and neither do two that
both leave the version out. Either way the read stops instead of keeping
whichever the listing reached first, because the answer is supposed to be in
the files and a listing would decide it by file name.

Only the files of a UUID that two of them claim are read again for their
version: where every UUID appears once there is nothing to arbitrate, which is
every directory that is in order.
-}
latestByUUID :: forall a. [Either FilePath (Claimed a)] -> IO (Either Text (Indexed a))
latestByUUID offered = decided <$> traverse rank grouped
  where
    unread :: [FilePath]
    claimed :: [Claimed a]
    (unread, claimed) = partitionEithers offered

    grouped :: [(UUID, NonEmpty (Claimed a))]
    grouped = M.toList (M.fromListWith (<>) [(claimUUID c, c :| []) | c <- claimed])

    -- The claims on one UUID, highest version first. One claim answers alone.
    rank :: (UUID, NonEmpty (Claimed a)) -> IO (NonEmpty (Declared a))
    rank (_, only :| []) = return (Declared only Nothing :| [])
    rank (_, claims) = NE.sortBy (comparing (Down . declVersion)) <$> traverse declaring claims

    declaring :: Claimed a -> IO (Declared a)
    declaring c = Declared c . (declaredVersion =<<) <$> readILCDFile (claimFile c)

    decided :: [NonEmpty (Declared a)] -> Either Text (Indexed a)
    decided ranked = case concatMap tied ranked of
        (t : ts) -> Left (refusal (t :| ts))
        [] ->
            Right
                Indexed
                    { ixByUUID = M.fromList [(claimUUID (declClaim best), claimContent (declClaim best)) | best :| _ <- ranked]
                    , ixSuperseded = concatMap superseded ranked
                    , ixUnread = sort unread
                    }

    -- The files sharing the highest version, when more than one does.
    tied :: NonEmpty (Declared a) -> [NonEmpty FilePath]
    tied (best :| rest) = case filter ((== declVersion best) . declVersion) rest of
        [] -> []
        others -> [NE.sort (fileOf best :| map fileOf others)]

    superseded :: NonEmpty (Declared a) -> [Text]
    superseded (best :| rest) =
        [ T.pack (fileOf beaten)
            <> " is superseded: "
            <> UUID.toText (claimUUID (declClaim best))
            <> " is also declared by "
            <> T.pack (fileOf best)
            <> maybe "" (\v -> ", at version " <> showDataSetVersion v) (declVersion best)
        | beaten <- sortOn fileOf rest
        ]

    fileOf :: Declared a -> FilePath
    fileOf = claimFile . declClaim

    refusal :: NonEmpty (NonEmpty FilePath) -> Text
    refusal clashes =
        "two files declare one dataset at the same version, and nothing says which is meant: "
            <> T.intercalate "; " (map named (NE.toList clashes))

    named :: NonEmpty FilePath -> Text
    named files = T.intercalate ", " (map T.pack (NE.toList files))

-- | A claim, once the version behind it had to be read.
data Declared a = Declared
    { declClaim :: !(Claimed a)
    , declVersion :: !(Maybe DataSetVersion)
    }
