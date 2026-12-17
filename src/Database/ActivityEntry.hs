{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.ActivityEntry
Description : What a process states about itself, one value at a time

A process carries documentation sections, classifications, dates, an edition
and a quality rating beside its inventory. None of them moves a score, and
each is set or erased alone, by its name, so correcting one never loses the
others.

An entry is built from the words a request, a journal or a file states it in, by
'readEntry' or 'readStatedEntry', or from a process that states it already: one
that names nothing, or whose value does not read, does not exist.
-}
module Database.ActivityEntry (
    ActivityEntry,
    EntryKind (..),
    EntryText (..),
    readEntry,
    readStatedEntry,
    entryText,
    entryKey,
    readEntryKey,
    kindName,
    parseKind,
    applyEntry,
    applyEntries,
    absentEntry,
    dateEntries,
    statedEntries,
    qualityEntries,
    withoutEntries,
    keepEntries,
) where

import Control.Monad ((>=>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)

import QualityRating (Applicable (..), Grade, InventoryCriterion, LinkedCriterion, QualityRating, applicableText, gradeText, inventoryCriterionName, inventoryGrade, linkedCriterionName, linkedGrade, noQualityRating, rateInventory, rateLinked, readApplicable, readGrade)
import Types (
    Activity (..),
    DatasetDates (..),
    DatasetVersion,
    DocSection (..),
    Edition (..),
    Year,
    dottedVersion,
    mkYear,
    noDates,
    noEdition,
    sectionText,
    systemModelLabel,
    wholeNumber,
    writtenDatasetVersion,
    yearNumber,
 )

-- | One value a process states about itself, or that it states none.
data ActivityEntry
    = Section Text (Maybe Text)
    | ClassifiedIn Text (Maybe Text)
    | Dated DateField (Maybe Day)
    | ReferenceYear (Maybe Year)
    | ValidUntil (Maybe Year)
    | Version (Maybe DatasetVersion)
    | RatedInventory InventoryCriterion (Maybe Grade)
    | RatedLinked LinkedCriterion (Maybe Applicable)
    deriving (Eq, Show)

data DateField = Created | LastRevised | Stated
    deriving (Eq, Show, Enum, Bounded)

-- | Which list of a process an entry belongs to.
data EntryKind = Documentation | Classification | Dates | Editions | QualityRatings
    deriving (Eq, Show, Enum, Bounded)

-- | The word a journal and an answer name the kind by.
kindName :: EntryKind -> Text
kindName = \case
    Documentation -> "documentation"
    Classification -> "classification"
    Dates -> "date"
    Editions -> "edition"
    QualityRatings -> "qualityRating"

parseKind :: Text -> Maybe EntryKind
parseKind word = find ((== word) . kindName) [minBound .. maxBound]

-- | An entry in words: its list, its name there, and its value, or none to erase it.
data EntryText = EntryText
    { etKind :: EntryKind
    , etName :: Text
    , etValue :: Maybe Text
    }
    deriving (Eq, Show)

-- | An entry as a request or a journal states it.
readEntry :: EntryText -> Either Text ActivityEntry
readEntry stated
    | etKind stated == Documentation && T.strip (etName stated) == systemModelLabel = Left "the system model belongs to the whole database, and its settings state it"
    | otherwise = readStatedEntry stated

-- | An entry as a file states it, the system model its source read among them.
readStatedEntry :: EntryText -> Either Text ActivityEntry
readStatedEntry (EntryText kind rawName rawValue)
    | T.null name = Left ("a " <> kindName kind <> " entry needs a name")
    | value == Just "" = Left (named <> " has a blank value: null erases it")
    | otherwise = case kind of
        Documentation -> Right (Section name value)
        Classification -> Right (ClassifiedIn name value)
        Dates -> case find ((== name) . dateName) [minBound .. maxBound] of
            Just field -> Dated field <$> reading "a day, such as 2025-11-02" (iso8601ParseM . T.unpack)
            Nothing -> Left (named <> " is not one of " <> T.intercalate ", " (map dateName [minBound .. maxBound]))
        Editions -> case name of
            "referenceYear" -> ReferenceYear <$> reading aYear (wholeNumber >=> mkYear)
            "validUntil" -> ValidUntil <$> reading aYear (wholeNumber >=> mkYear)
            "version" -> Version <$> reading "a version, such as 01.00.000" dottedVersion
            _ -> Left (named <> " is not one of referenceYear, validUntil, version")
        QualityRatings
            | Just c <- find ((== name) . inventoryCriterionName) [minBound .. maxBound] ->
                if value == Just (applicableText NotApplicable)
                    then Left (named <> " cannot be not applicable: inventory values are always rated")
                    else RatedInventory c <$> reading aGrade readGrade
            | Just c <- find ((== name) . linkedCriterionName) [minBound .. maxBound] -> RatedLinked c <$> reading (aGrade <> ", or not applicable") readApplicable
            | otherwise -> Left (named <> " is not one of " <> T.intercalate ", " (map inventoryCriterionName [minBound .. maxBound] <> map linkedCriterionName [minBound .. maxBound]))
  where
    name, named, aYear, aGrade :: Text
    aGrade = "a rating from 1.0 to 4.0 by halves, or 5.0"
    name = T.strip rawName
    named = "the " <> kindName kind <> " entry \"" <> name <> "\""
    aYear = "a year, such as 2025"
    value :: Maybe Text
    value = T.strip <$> rawValue
    reading :: Text -> (Text -> Maybe a) -> Either Text (Maybe a)
    reading expected parse = traverse (\stated -> maybe (Left (named <> " is not " <> expected <> ": " <> stated)) Right (parse stated)) value

{- | The list and the name of an entry as one key, for a format that keeps a
value under a key: @documentation: Technology@. The list keeps it apart from
any key the format has a meaning for.
-}
entryKey :: EntryText -> Text
entryKey stated = kindName (etKind stated) <> ": " <> etName stated

-- | The entry a key names, its value yet to be read, when it names one.
readEntryKey :: Text -> Maybe EntryText
readEntryKey key = do
    let (list, rest) = T.breakOn ":" key
    kind <- find ((== T.toLower (T.strip list)) . T.toLower . kindName) [minBound .. maxBound]
    name <- T.stripPrefix ":" rest
    pure EntryText{etKind = kind, etName = T.strip name, etValue = Nothing}

-- | The words 'readStatedEntry' reads the entry back from.
entryText :: ActivityEntry -> EntryText
entryText = \case
    Section label value -> EntryText Documentation label value
    ClassifiedIn system value -> EntryText Classification system value
    Dated field day -> EntryText Dates (dateName field) (T.pack . iso8601Show <$> day)
    ReferenceYear year -> EntryText Editions "referenceYear" (shownYear <$> year)
    ValidUntil year -> EntryText Editions "validUntil" (shownYear <$> year)
    Version version -> EntryText Editions "version" (writtenDatasetVersion <$> version)
    RatedInventory c grade -> EntryText QualityRatings (inventoryCriterionName c) (gradeText <$> grade)
    RatedLinked c rating -> EntryText QualityRatings (linkedCriterionName c) (applicableText <$> rating)
  where
    shownYear :: Year -> Text
    shownYear = T.pack . show . yearNumber

dateName :: DateField -> Text
dateName = \case
    Created -> "created"
    LastRevised -> "lastRevised"
    Stated -> "stated"

dateOf :: DateField -> DatasetDates -> Maybe Day
dateOf = \case
    Created -> datesCreated
    LastRevised -> datesLastRevised
    Stated -> datesStated

-- | A section set takes the place of the first of its label, and the others of that label go.
applyEntry :: ActivityEntry -> Activity -> Activity
applyEntry entry act = case entry of
    Section label Nothing -> act{activityDocumentation = filter (not . labelled label) (activityDocumentation act)}
    Section label (Just text) -> act{activityDocumentation = setSection (DocSection label text) (activityDocumentation act)}
    ClassifiedIn system value -> act{activityClassification = M.alter (const value) system (activityClassification act)}
    Dated Created day -> act{activityDates = (activityDates act){datesCreated = day}}
    Dated LastRevised day -> act{activityDates = (activityDates act){datesLastRevised = day}}
    Dated Stated day -> act{activityDates = (activityDates act){datesStated = day}}
    ReferenceYear year -> act{activityEdition = (activityEdition act){edReferenceYear = year}}
    ValidUntil year -> act{activityEdition = (activityEdition act){edValidUntil = year}}
    Version version -> act{activityEdition = (activityEdition act){edVersion = version}}
    RatedInventory c grade -> act{activityQuality = rateInventory c grade (activityQuality act)}
    RatedLinked c rating -> act{activityQuality = rateLinked c rating (activityQuality act)}

applyEntries :: [ActivityEntry] -> Activity -> Activity
applyEntries entries act = foldl' (flip applyEntry) act entries

setSection :: DocSection -> [DocSection] -> [DocSection]
setSection section sections = before <> (section : filter (not . labelled (docLabel section)) after)
  where
    (before, after) = break (labelled (docLabel section)) sections

labelled :: Text -> DocSection -> Bool
labelled label = (== label) . docLabel

-- | Why erasing this entry changes nothing: the process states no such value.
absentEntry :: ActivityEntry -> Activity -> Maybe Text
absentEntry entry act
    | isNothing (etValue words') && not held = Just ("this process has no " <> kindName (etKind words') <> " \"" <> etName words' <> "\" to erase")
    | otherwise = Nothing
  where
    words' :: EntryText
    words' = entryText entry
    held :: Bool
    held = case entry of
        Section label _ -> any (labelled label) (activityDocumentation act)
        ClassifiedIn system _ -> M.member system (activityClassification act)
        Dated field _ -> isJust (dateOf field (activityDates act))
        ReferenceYear _ -> isJust (edReferenceYear (activityEdition act))
        ValidUntil _ -> isJust (edValidUntil (activityEdition act))
        Version _ -> isJust (edVersion (activityEdition act))
        RatedInventory c _ -> isJust (inventoryGrade c (activityQuality act))
        RatedLinked c _ -> isJust (linkedGrade c (activityQuality act))

-- | The entries that take the first dates to the second, one per date that differs.
dateEntries :: DatasetDates -> DatasetDates -> [ActivityEntry]
dateEntries before after = [Dated field (dateOf field after) | field <- [minBound .. maxBound], dateOf field before /= dateOf field after]

-- | All a process states about itself, the sections of one title as one.
statedEntries :: Activity -> [ActivityEntry]
statedEntries act =
    [Section label (Just (sectionText label act)) | label <- nubOrd (map docLabel (activityDocumentation act))]
        <> [ClassifiedIn system (Just value) | (system, value) <- M.toAscList (activityClassification act)]
        <> dateEntries noDates (activityDates act)
        <> [ReferenceYear (Just year) | Just year <- [edReferenceYear (activityEdition act)]]
        <> [ValidUntil (Just year) | Just year <- [edValidUntil (activityEdition act)]]
        <> [Version (Just version) | Just version <- [edVersion (activityEdition act)]]
        <> qualityEntries (activityQuality act)

-- | The criteria a rating states, each an entry.
qualityEntries :: QualityRating -> [ActivityEntry]
qualityEntries q =
    [RatedInventory c (Just grade) | c <- [minBound .. maxBound], Just grade <- [inventoryGrade c q]]
        <> [RatedLinked c (Just rating) | c <- [minBound .. maxBound], Just rating <- [linkedGrade c q]]

-- | A process that states nothing about itself.
withoutEntries :: Activity -> Activity
withoutEntries act = act{activityDocumentation = [], activityClassification = M.empty, activityDates = noDates, activityEdition = noEdition, activityQuality = noQualityRating}

-- | A process rewritten, with what the one it replaces states about itself.
keepEntries :: Activity -> Activity -> Activity
keepEntries replaced act =
    act
        { activityDocumentation = activityDocumentation replaced
        , activityClassification = activityClassification replaced
        , activityDates = activityDates replaced
        , activityEdition = activityEdition replaced
        , activityQuality = activityQuality replaced
        }
