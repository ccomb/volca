{-# LANGUAGE OverloadedStrings #-}

-- | The geographies table: each place code, its display name and the wider places its data falls back to.
module Geographies (
    parseGeographies,
    shippedTable,
    shippedPlaces,
) where

import Builtin (builtinGeographies)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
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
