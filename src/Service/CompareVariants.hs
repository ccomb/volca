{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- | Several processes of one database side by side, and the lines that do not
follow the others.

A furnace of 300 kW buys 2 m³ of concrete and throws away 48 tonnes of it.
Nothing on its own page is odd. Beside four other furnaces, which each throw
away 2.4 tonnes per cubic metre bought, it is the one to look at.

One process is set aside, and the others are searched for lines that keep one
proportion in all of them. When these do not keep it in the process set aside,
that is a question, never an error: the numbers alone do not say.

* The product counts as a line, worth one in every process. A line that is the
  same everywhere keeps its proportion with it.
* A line joins the first of the groups before it that it keeps its proportion
  with, and is measured against the first line of that group. Names give the
  order, so the order of the processes changes nothing. The names can: of
  three lines each 0.8 % above the one before, the first two are together
  and the third is not.
* Two processes that each differ from the others hide one another: with either
  set aside, the other still breaks the proportion.
* A line is found again by its name, without the place that ends it. A place
  written in the middle stays: @Power {FR}| market@ and @Power {CH}| market@
  are two lines, each absent from the other country.
* A process that lacks every line of a group is asked nothing about them: none
  of them is there to measure the others against.
* The amount of the product may itself be the one that is off: then the lines
  that keep their proportion with it elsewhere all leave it here, by one same
  factor. The question still gives what the others have per unit of product.
* An amount is per one unit of the product as its source writes it, not as the
  process would be scored: a process that uses some of its own product is not
  corrected for it.
-}
module Service.CompareVariants (compareVariants, variantsRefusal, maxVariants, askedFrom, answeredFor) where

import Control.Monad (mfilter)
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T

import API.Types (
    ApartReason (..),
    LineAmounts (..),
    LineOfVariants (..),
    LineOff (..),
    LineProportion (..),
    LineRole (..),
    MeasuredAgainst (..),
    PairRefusal,
    ProcessApart (..),
    Quantity (..),
    QuestionsAsked (..),
    VariantsComparison (..),
    VariantsFinding (..),
    VariantsLine (..),
    VariantsProcess (..),
    VariantsQuestion (..),
    VariantsTable (..),
 )
import Data.Median (median)
import Service (ReferenceProductInfo (rpName), ServiceError, referenceProductOf)
import Service.Compare (LineGroup (..), LineKey, ProcessIn (..), Sides (..), linesOf, namesNothing, onto, referenceProduct, resolveProcess, sameNameKey, stripGeoSuffix, unitDefinition)
import Types (Activity (..), Database (..), TechRole (..))
import UnitConversion (Dimension, UnitConfig, UnitDef (..), convertUnit, unitKey)

-- | A process under the id it was asked by, with what it makes as written.
data Found = Found
    { fdProcessId :: Text
    , fdProcess :: ProcessIn
    }

-- | One that makes something: the amount is not zero.
data Making = Making
    { maFound :: Found
    , maProduct :: Quantity
    }

-- | A process of the table, its lines per one unit of its product.
data Member = Member
    { mbProcess :: VariantsProcess
    , mbLines :: M.Map LineKey Written
    }

-- | The lines of a process that one line of the table adds up, under each name they go by.
data Written = Written
    { wrSum :: LineGroup
    , wrNames :: NonEmpty Text
    }

{- | The most processes put side by side. The lines and the questions both grow
with their number: several hundred unlike processes keep the engine busy for
seconds, and nobody reads that many columns.
-}
maxVariants :: Int
maxVariants = 200

-- | The fewest processes a question is asked from.
askedFrom :: Int
askedFrom = 5

-- | Why these processes cannot be put side by side, for a caller that names them under this key.
variantsRefusal :: Text -> [Text] -> Maybe Text
variantsRefusal key processIds
    | null processIds = Just ("Name at least one process in '" <> key <> "'")
    | asked > maxVariants = Just (T.pack (show asked) <> " processes in '" <> key <> "': at most " <> T.pack (show maxVariants) <> " are put side by side")
    | otherwise = Nothing
  where
    asked :: Int
    asked = length processIds

-- | The ids that named a process, whether it is in the table or not.
answeredFor :: VariantsComparison -> [Text]
answeredFor VariantsComparison{..} = foldMap (map vprProcessId . toList . vtbProcesses) vcmTable ++ map papProcessId vcmSetApart ++ vcmRepeated

{- | The asked processes of a database side by side, per one unit of product:
the given one, or else the measure that most of them share, the first on a tie.
-}
compareVariants :: UnitConfig -> Maybe Text -> Database -> [Text] -> VariantsComparison
compareVariants units wanted db processIds =
    VariantsComparison
        { vcmTable = table
        , vcmSetApart = makingNothing ++ ofAnotherMeasure
        , vcmRepeated = concatMap (map fdProcessId . NE.tail) found
        , vcmNotFound = [processId | (processId, Left err) <- attempts, namesNothing err]
        , vcmInvalid = [processId | (processId, Left err) <- attempts, not (namesNothing err)]
        }
  where
    attempts :: [(Text, Either ServiceError ProcessIn)]
    attempts = [(processId, resolveProcess db processId) | processId <- processIds]

    found :: [NonEmpty Found]
    found = gathered (\one other -> inProcessId (fdProcess one) == inProcessId (fdProcess other)) [Found processId p | (processId, Right p) <- attempts]

    makingNothing, ofAnotherMeasure :: [ProcessApart]
    making :: [Making]
    (makingNothing, making) = partitionEithers (map (makingOf . NE.head) found)

    table :: Maybe VariantsTable
    (ofAnotherMeasure, table) = case NE.nonEmpty making of
        Nothing -> ([], Nothing)
        Just some ->
            let productUnit = maybe (mostShared units some) (unitKey units) wanted
             in fmap (tableOf units productUnit) . NE.nonEmpty <$> partitionEithers (map (memberPer units productUnit) making)

makingOf :: Found -> Either ProcessApart Making
makingOf one = case referenceProduct (fdProcess one) of
    Left why -> Left (apart one (NotPerOneUnit why))
    Right made
        | qtyAmount made == 0 -> Left (apart one ProductIsZero)
        | otherwise -> Right (Making one made)

apart :: Found -> ApartReason -> ProcessApart
apart Found{..} = ProcessApart fdProcessId (activityName (inActivity fdProcess)) (activityLocation (inActivity fdProcess))

-- | The unit of the measure that most of these products are in, as the first of them writes it.
mostShared :: UnitConfig -> NonEmpty Making -> Text
mostShared units = unitKey units . NE.head . NE.head . NE.sortWith (Down . NE.length) . gathered1 (\one other -> measure one == measure other) . fmap (qtyUnit . maProduct)
  where
    -- A unit the table does not know measures the same as itself alone.
    measure :: Text -> Either Text Dimension
    measure unit = first (const (unitKey units unit)) (udDimension <$> unitDefinition units unit)

memberPer :: UnitConfig -> Text -> Making -> Either ProcessApart Member
memberPer units productUnit Making{maFound = one@Found{..}, maProduct = made} = first (apart one . NotPerOneUnit) (member <$> scale)
  where
    scale :: Either PairRefusal Double
    scale
        | unitKey units (qtyUnit made) == productUnit = Right 1
        | otherwise = onto units (Sides productUnit (qtyUnit made))

    member :: Double -> Member
    member factor =
        Member
            { mbProcess = VariantsProcess fdProcessId (activityName (inActivity fdProcess)) (activityLocation (inActivity fdProcess)) productName made
            , mbLines = M.fromListWith (flip added) [(sameNameKey line, Written line{lgAmounts = M.map perOne (lgAmounts line)} (NE.singleton (lgFlowName line))) | line <- linesOf fdProcess, not (isProduct (lgRole line))]
            }
      where
        -- A treatment writes its product with a minus sign, and its inputs without.
        perOne :: Double -> Double
        perOne amount = amount * factor / abs (qtyAmount made)

    productName :: Maybe Text
    productName = mfilter (not . T.null) (rpName <$> referenceProductOf (dbTechFlows (inDatabase fdProcess)) (dbUnits (inDatabase fdProcess)) (inActivity fdProcess))

    added :: Written -> Written -> Written
    added (Written earlier names) (Written later more) = Written earlier{lgAmounts = M.unionWith (+) (lgAmounts earlier) (lgAmounts later)} (names <> more)

isProduct :: LineRole -> Bool
isProduct = \case
    TechLine ReferenceProduct -> True
    TechLine ReferenceInput -> True
    TechLine Input -> False
    TechLine Coproduct -> False
    TechLine AvoidedProduct -> False
    BioLine _ -> False
    WasteLine _ -> False

-- ---------------------------------------------------------------------------
-- The table
-- ---------------------------------------------------------------------------

tableOf :: UnitConfig -> Text -> NonEmpty Member -> VariantsTable
tableOf units productUnit members =
    VariantsTable
        { vtbProductUnit = productUnit
        , vtbProcesses = mbProcess <$> members
        , vtbLines = map rwLine rows
        , vtbAsked = if NE.length members < askedFrom then TooFewToAsk askedFrom else Asked (concat (zipWith (questionsOn rows) [0 ..] (toList members)))
        }
  where
    rows :: [Row]
    rows = rowsOf units members

-- | A line of the table, with its rank there and what finds it in each process.
data Row = Row
    { rwRank :: Int
    , rwKey :: LineKey
    , rwLine :: VariantsLine
    }

-- | By role, then by name.
rowsOf :: UnitConfig -> NonEmpty Member -> [Row]
rowsOf units members = zipWith (\rank (key, line) -> Row rank key line) [0 ..] (L.sortOn (vlnRole . snd) (M.toList (M.mapWithKey lineOf (wrSum <$> M.unions (mbLines <$> members)))))
  where
    lineOf :: LineKey -> LineGroup -> VariantsLine
    lineOf key line =
        VariantsLine
            { vlnFlowName = stripGeoSuffix (lgFlowName line)
            , vlnCompartment = lgCompartment line
            , vlnRole = lgRole line
            , vlnAmounts = amountsOf units [lgAmounts . wrSum <$> M.lookup key (mbLines member) | member <- toList members]
            }

-- | In the first unit met, when every amount converts into it.
amountsOf :: UnitConfig -> [Maybe (M.Map Text Double)] -> LineAmounts
amountsOf units cells = case listToMaybe (concatMap M.keys (catMaybes cells)) of
    Just unit | Just amounts <- traverse (traverse (summedIn unit)) cells -> InOneUnit unit amounts
    _ -> UnitsApart [[Quantity amount unit | (unit, amount) <- maybe [] M.toList cell] | cell <- cells]
  where
    summedIn :: Text -> M.Map Text Double -> Maybe Double
    summedIn unit = fmap sum . M.traverseWithKey (\written amount -> if written == unit then Just amount else convertUnit units written unit amount)

-- ---------------------------------------------------------------------------
-- The questions
-- ---------------------------------------------------------------------------

-- | A line that every process has but perhaps the one set aside, where a line that is absent is zero.
data Followed = Followed
    { foLine :: LineOfVariants
    , foHere :: Double
    , foElsewhere :: NonEmpty Double
    }

-- | What to ask about the process at this rank, set aside from the others.
questionsOn :: [Row] -> Int -> Member -> [VariantsQuestion]
questionsOn rows rank member = mapMaybe asks (offProduct withProduct : map offAnother (gathered keepProportion others))
  where
    beside :: [Followed]
    beside = [Followed (named row) here elsewhere | row <- rows, InOneUnit _ amounts <- [vlnAmounts (rwLine row)], (before, here : after) <- [splitAt rank (map (fromMaybe 0) amounts)], Just elsewhere <- [NE.nonEmpty (before ++ after)]]

    named :: Row -> LineOfVariants
    named Row{..} = LineOfVariants rwRank (vlnFlowName rwLine) (foldMap (nubOrd . toList . wrNames) (M.lookup rwKey (mbLines member)))

    withProduct, others :: [Followed]
    (withProduct, others) = L.partition (isSteady . foElsewhere) [line | line <- beside, 0 `notElem` foElsewhere line]

    asks :: Maybe Departure -> Maybe VariantsQuestion
    asks = fmap $ \Departure{..} ->
        VariantsQuestion
            { vqnProcess = rank
            , vqnInStep = dpInStep
            , vqnFinding = dpFinding
            , vqnOnlyHere = if dpLacksOne then [foLine line | line <- beside, foHere line /= 0, all (== 0) (foElsewhere line)] else []
            }

-- | Lines that keep one proportion elsewhere and not here.
data Departure = Departure
    { dpInStep :: Int
    , dpFinding :: VariantsFinding
    , dpLacksOne :: Bool
    }

-- | Among the lines that keep their proportion with the product elsewhere, those that do not here.
offProduct :: [Followed] -> Maybe Departure
offProduct lines' = departure <$> NE.nonEmpty off
  where
    off :: [Followed]
    off = [line | line <- lines', not (isSteady (1 :| [foHere line / expected line]))]

    expected :: Followed -> Double
    expected = median . foElsewhere

    departure :: NonEmpty Followed -> Departure
    departure some = Departure (length lines' - NE.length some) (LinesOff TheProduct (fmap (\line -> LineOff (foLine line) (foHere line) (expected line)) some)) (any ((== 0) . foHere) some)

{- | The same among lines that move together and not with the product. The
largest group of those still in proportion is the usual one. When none is
larger than the others, or when the largest is of lines this process does not
have, the numbers do not say which line is off.
-}
offAnother :: NonEmpty Followed -> Maybe Departure
offAnother lines'@(anchor :| _) = case L.sortOn (Down . NE.length) groups of
    largest : next : _ | NE.length largest > NE.length next, isHere largest -> departure LinesOffIt largest
    _ -> L.find isHere groups >>= departure NoTelling
  where
    groups :: [NonEmpty Followed]
    groups = toList (gathered1 (\one other -> isSteady (level one :| [level other])) lines')

    -- What the anchor would be here, were this line the one in proportion.
    level :: Followed -> Double
    level line = foHere line / proportion line anchor

    isHere :: NonEmpty Followed -> Bool
    isHere = (/= 0) . foHere . NE.head

    departure :: Telling -> NonEmpty Followed -> Maybe Departure
    departure telling usual@(reference :| _) = found <$> NE.nonEmpty [line | line <- toList lines', foLine line `notElem` fmap foLine usual]
      where
        found :: NonEmpty Followed -> Departure
        found off = Departure (NE.length usual - 1) (finding off) (any ((== 0) . foHere) off)

        finding :: NonEmpty Followed -> VariantsFinding
        finding off = case telling of
            LinesOffIt -> LinesOff (AnotherLine (foLine reference)) (fmap (\line -> LineOff (foLine line) (foHere line) (foHere reference * proportion line reference)) off)
            NoTelling -> CannotTell (foLine reference) (fmap (\line -> LineProportion (foLine line) (foHere line / foHere reference) (proportion line reference)) off)

-- | Whether the numbers say which lines are off.
data Telling = LinesOffIt | NoTelling

-- | What the other processes have of a line for one of another.
proportion :: Followed -> Followed -> Double
proportion line = median . proportions line

proportions :: Followed -> Followed -> NonEmpty Double
proportions line other = NE.zipWith (/) (foElsewhere line) (foElsewhere other)

keepProportion :: Followed -> Followed -> Bool
keepProportion one other = isSteady (proportions other one)

-- | Of one sign, the largest within one percent of the smallest. Zeros are steady among themselves.
isSteady :: NonEmpty Double -> Bool
isSteady (one :| others) = go (abs one) (abs one) others
  where
    go :: Double -> Double -> [Double] -> Bool
    go _ _ [] = True
    go least most (next : more) = signum next == signum one && most' <= 1.01 * least' && go least' most' more
      where
        least', most' :: Double
        least' = min least (abs next)
        most' = max most (abs next)

-- | Each with the first before it that it goes with, in the order given.
gathered :: (a -> a -> Bool) -> [a] -> [NonEmpty a]
gathered goTogether = maybe [] (toList . gathered1 goTogether) . NE.nonEmpty

gathered1 :: (a -> a -> Bool) -> NonEmpty a -> NonEmpty (NonEmpty a)
gathered1 goTogether (one :| others) = (one :| with) :| gathered goTogether without
  where
    (with, without) = L.partition (goTogether one) others
