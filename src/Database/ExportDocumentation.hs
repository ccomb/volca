{-# LANGUAGE OverloadedStrings #-}

{- | Where an export writes what a process documents about itself. A section is
written once: in the field its format has for it, or else in the comment of the
process, under its own title. Written in both, it would be read back twice, and
grow at each export.
-}
module Database.ExportDocumentation (
    commented,
    inComment,
    commentParagraphs,
    commentedNote,
) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Database.ExportNote (ExportNote, NoteLevel (..), itemized)
import Types

{- | The sections of a process that go in its comment, given those its format
has a field for: the others, but one its description already says word for word
on lines of its own, as an earlier export left it there.
-}
commented :: (DocSection -> Bool) -> Activity -> [DocSection]
commented hasField act = [section | section <- activityDocumentation act, not (hasField section), not (onLines [inComment section] `T.isInfixOf` onLines (activityDescription act))]
  where
    onLines :: [Text] -> Text
    onLines texts = "\n" <> T.unlines texts

-- | A section as a comment says it.
inComment :: DocSection -> Text
inComment section = docLabel section <> ": " <> docText section

-- | The comment of a process: its description, then the sections that go there.
commentParagraphs :: (DocSection -> Bool) -> Activity -> [Text]
commentParagraphs hasField act = activityDescription act <> map inComment (commented hasField act)

{- | The note naming the sections an export writes in a comment, given those of
each process: each title once, since the processes of a database mostly state
the same ones.
-}
commentedNote :: (Activity -> [DocSection]) -> SimpleDatabase -> [ExportNote]
commentedNote inCommentOf db =
    [ itemized Changed "The documentation sections this format has no field for are written in the comment of their process, each under its title:" [title <> " (processes: " <> T.show n <> ")" | (title, n) <- M.toAscList stated]
    | not (M.null stated)
    ]
  where
    stated :: M.Map Text Int
    stated = M.fromListWith (+) [(docLabel section, 1) | act <- M.elems (sdbActivities db), section <- inCommentOf act]
