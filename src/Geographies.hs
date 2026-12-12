{-# LANGUAGE OverloadedStrings #-}

-- | The geographies table: each place code, its display name and the wider places its data falls back to.
module Geographies (
    parseGeographies,
    shippedTable,
    shippedPlaces,
    shippedPlacesFingerprint,
    extractLocationSuffix,
    placeInName,
    dashParent,
) where

import Builtin (builtinGeographies)
import Data.Bifunctor (first)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isAsciiUpper, ord)
import qualified Data.Csv as Csv
import Data.Indexing (uniqueIndex)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Data.Word (Word64)

{- | The hierarchy a geographies table describes. The label names the source in
messages: a path, or the built-in table. Decodes the bytes as UTF-8 itself:
the table carries non-ASCII display names, and a locale-driven read would
give mojibake or a crash on a non-UTF-8 system.
-}
parseGeographies :: Text -> BS.ByteString -> Either Text (Map Text (Text, [Text]))
parseGeographies label bytes = do
    content <- first (\decodeErr -> label <> ": not valid UTF-8 (" <> T.pack (show decodeErr) <> ")") (TE.decodeUtf8' bytes)
    rows <- first (\err -> label <> ": " <> T.pack err) (Csv.decode Csv.NoHeader (BL.fromStrict (TE.encodeUtf8 (T.unlines (filter meaningful (T.lines content))))))
    -- A duplicated code would silently shadow the earlier row in the map;
    -- refuse the table instead.
    first duplicateCodes (uniqueIndex (map entry (V.toList rows)))
  where
    duplicateCodes :: NonEmpty Text -> Text
    duplicateCodes codes = label <> ": duplicate codes: " <> T.intercalate ", " (NE.toList codes)

    meaningful :: Text -> Bool
    meaningful line =
        let stripped = T.strip line
         in not (T.null stripped)
                && not ("#" `T.isPrefixOf` stripped)
                && not ("code," `T.isPrefixOf` stripped)
    entry :: (Text, Text, Text) -> (Text, (Text, [Text]))
    entry (codeRaw, displayRaw, parentsRaw) =
        let code = T.strip codeRaw
            display = T.strip displayRaw
            parents = T.strip parentsRaw
         in ( code
            ,
                ( if T.null display then code else display
                , if T.null parents then [] else T.splitOn "|" parents
                )
            )

{- | The table the binary carries. It cannot fail to parse unless the build did
(BuiltinSpec compares it with its file); the engine says so when it starts.
-}
shippedTable :: Either Text (Map Text (Text, [Text]))
shippedTable = parseGeographies "the built-in geographies" (BL.toStrict builtinGeographies)

-- | The place codes of the table the binary carries: none when it does not parse, which the engine reports as it starts.
shippedPlaces :: S.Set Text
shippedPlaces = either (const S.empty) M.keysSet shippedTable

{- | A number that changes with the codes of 'shippedPlaces'. A cached
database placed each flow named with a place on that place's row, so a cache
built against other codes must be rebuilt: read against today's codes, a line
would look for a row the cache does not hold.
-}
shippedPlacesFingerprint :: Word64
shippedPlacesFingerprint = T.foldl' step 14695981039346656037 (T.intercalate "\n" (S.toAscList shippedPlaces))
  where
    step h c = (h `xor` fromIntegral (ord c)) * 1099511628211

{- | SimaPro encodes regional variants of a flow as a suffix on the flow name:
@"Nitrogen dioxide, FR"@. Split that suffix off, returning the base name and
the region code. Two layers use it: the CF parser, to index a CF by
@(flow, location)@ instead of an opaque concatenated name; and the read-side
score lookup, to fall a region-suffixed database flow back to the base
substance's CF when the method doesn't tag that region.

Heuristic: the trailing token must start with an uppercase ASCII letter,
contain only letters or hyphens, and be 2–6 characters long. This catches:

  * ISO-2 country codes: @FR@, @DE@, @AD@
  * Regional aggregates: @RER@, @GLO@
  * @RoW@ (rest of world; mixed case)
  * Sub-national codes: @FR-IDF@ (if a database adopts them)

But not @"change"@ (lowercase first), @"indoor"@, @"fossil"@, @"ion"@, which
are legitimate parts of compound flow names. If nothing matches, the original
name is returned unchanged with no location.
-}
extractLocationSuffix :: Text -> (Text, Maybe Text)
extractLocationSuffix name =
    case T.breakOnEnd (T.pack ", ") name of
        (prefixWithSep, candidate)
            | T.null prefixWithSep -> (name, Nothing) -- no ", " separator
            | isLocationCode candidate
            , let cleaned = T.dropEnd 2 prefixWithSep -- drop trailing ", "
            , not (T.null cleaned) ->
                (cleaned, Just candidate)
            | otherwise -> (name, Nothing)
  where
    isLocationCode t = case T.uncons t of
        Nothing -> False
        Just (firstC, rest) ->
            T.length t >= 2
                && T.length t <= 6
                && isAsciiUpper firstC
                && T.all (\c -> isAsciiUpper c || isAsciiLower c || c == '-') rest

{- | The place a flow's name ends in, when it is one: a code of the table the
binary carries (@"Ammonia, FR"@, @"Water, river, GLO"@), or a code whose part
before its hyphen is (@"Ammonia, ES-CN"@). @"Nickel, Ni"@ and
@"Particulates, SPM"@ name no place. The score reads an elementary line that
states no place of its own at this one, whichever way its factor was found.
-}
placeInName :: Text -> Maybe Text
placeInName name = case extractLocationSuffix name of
    (_, Just code) | S.member code shippedPlaces || maybe False (`S.member` shippedPlaces) (dashParent code) -> Just code
    _ -> Nothing

-- | @"CN-SC"@ → @"CN"@; a code without a hyphen has no parent this way.
dashParent :: Text -> Maybe Text
dashParent code = case T.breakOn "-" code of
    (parent, rest) | not (T.null rest), not (T.null parent) -> Just parent
    _ -> Nothing
