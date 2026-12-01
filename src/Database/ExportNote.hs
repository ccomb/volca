{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What an export says about itself: each message a level, a sentence, the
items it concerns and how many it concerns in all. A client sorts by the
level, rather than reading the sentence: whether a reader may refuse the file,
whether the reading software will link every flow, or what the file says less
or differently than the source.
-}
module Database.ExportNote (
    NoteLevel (..),
    ExportNote (..),
    ExportReport (..),
    changed,
    itemized,
    noteLines,
    summary,
    reportPointer,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.=))
import Data.Text (Text)
import qualified Data.Text as T

-- | The levels a client sorts the notes by. Published: the set only grows.
data NoteLevel
    = -- | A reader that checks the format may refuse the whole file.
      Refused
    | -- | Flows the reading software will not link, kept under their source names.
      Unlinked
    | -- | The file is read, but says less or differently than the source.
      Changed
    deriving (Eq, Ord, Show, Enum, Bounded)

instance ToJSON NoteLevel where
    toJSON = \case
        Refused -> toJSON ("refused" :: Text)
        Unlinked -> toJSON ("unlinked" :: Text)
        Changed -> toJSON ("changed" :: Text)

-- | A level this client does not know, from a newer engine, reads as a change: the note still shows.
instance FromJSON NoteLevel where
    parseJSON = withText "NoteLevel" $ \case
        "refused" -> pure Refused
        "unlinked" -> pure Unlinked
        _ -> pure Changed

data ExportNote = ExportNote
    { enLevel :: !NoteLevel
    , enSentence :: !Text
    , enItems :: ![Text]
    -- ^ The items the note concerns: all of them, unless a header kept only the first, or none for a package's report to name.
    , enCount :: !Int
    -- ^ How many items it concerns in all; 0 for a note naming none.
    }
    deriving (Eq, Show)

instance ToJSON ExportNote where
    toJSON n = object ["level" .= enLevel n, "sentence" .= enSentence n, "items" .= enItems n, "count" .= enCount n]

instance FromJSON ExportNote where
    parseJSON = withObject "ExportNote" $ \o -> ExportNote <$> o .: "level" <*> o .: "sentence" <*> o .: "items" <*> o .: "count"

-- | The notes an export answers with, and how many more did not fit in the answer.
data ExportReport = ExportReport
    { erNotes :: ![ExportNote]
    , erOmitted :: !Int
    }
    deriving (Eq, Show)

instance ToJSON ExportReport where
    toJSON r = object ["notes" .= erNotes r, "omitted" .= erOmitted r]

instance FromJSON ExportReport where
    parseJSON = withObject "ExportReport" $ \o -> ExportReport <$> o .: "notes" <*> o .: "omitted"

-- | A note of one sentence, naming nothing.
changed :: Text -> ExportNote
changed sentence = ExportNote Changed sentence [] 0

-- | A note naming every item it concerns, and counting them.
itemized :: NoteLevel -> Text -> [Text] -> ExportNote
itemized level sentence named = ExportNote level sentence named (length named)

-- | The note as a line of text: its sentence, then each item on a line of its own, indented by two spaces.
noteLines :: ExportNote -> Text
noteLines n = enSentence n <> foldMap ("\n  " <>) (enItems n)

{- | The note without its items, as a package's headers say it: the sentence
the items would have followed closes on a full stop, and the count stays.
-}
summary :: ExportNote -> ExportNote
summary n = n{enSentence = maybe (enSentence n) (<> ".") (T.stripSuffix ":" (enSentence n)), enItems = []}

-- | The line that sends the reader of a package's headers to the report inside it.
reportPointer :: Text
reportPointer = "Read EXPORT-REPORT.json in the zip for every note, with its items."
