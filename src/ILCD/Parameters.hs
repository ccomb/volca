{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A database's parameters and formulas in the shape an ILCD process holds
them, and a spread as its fields write it.

An ILCD process has parameters of its own and nothing above them, so the
database's parameters each process reads become its own. A line names no
formula: it refers to one parameter, its amount being that parameter's value
times its @meanAmount@ (1 here). So every line computing its amount from
anything but one of its process's parameters gets a parameter of its own,
which it then refers to. Last, a name ILCD cannot hold ('Expr.ilcdName') takes
one it can, in every formula of its process.
-}
module ILCD.Parameters (
    ownParameters,
    ilcdShaped,
    linesAsParameters,
    ilcdNames,
    Spread (..),
    spreadOf,
    roundedSpreadOf,
    uncertaintyOf,
    statedUncertainty,
) where

import Amount (readAmount)
import Control.Monad ((<=<))
import Data.Char (isDigit)
import Data.Either (fromRight)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.ExportFormulas (carryingDatabaseParameters, namedLinesAsParameters)
import Database.ExportNote (ExportNote, NoteLevel (..), itemized)
import qualified Expr
import Numeric (showFFloat)
import Types hiding (Spread)

{- | The database with each process holding the database's parameters it
reads as its own, and each named line others read made a parameter: ILCD has
no parameter above a process's, and no line others read by name. What of the
database's is read by no process is said.
-}
ownParameters :: SimpleDatabase -> (SimpleDatabase, [ExportNote])
ownParameters sdb = (carrying{sdbActivities = M.map own (sdbActivities carrying)}, unreadNote)
  where
    carrying :: SimpleDatabase
    unreadNote :: [ExportNote]
    (carrying, unreadNote) = carryingDatabaseParameters sdb

    own :: Activity -> Activity
    own act = if computesLines act then namedLinesAsParameters (const True) [] act else act

{- | The database as ILCD processes hold its formulas, once 'ownParameters'
made them each process's own: a parameter for each line whose amount is
computed otherwise than as one of them, and names ILCD can hold; and the
renamings, said.
-}
ilcdShaped :: SimpleDatabase -> (SimpleDatabase, [ExportNote])
ilcdShaped sdb = (sdb{sdbActivities = M.map fst shaped}, renamedNote)
  where
    shaped :: M.Map (UUID, UUID) (Activity, [(Text, Text)])
    shaped = M.map (legalNames . linesAsParameters) (sdbActivities sdb)

    renamed :: [Text]
    renamed = [activityName act <> " · " <> old <> " → " <> new | (act, pairs) <- M.elems shaped, (old, new) <- pairs]

    renamedNote :: [ExportNote]
    renamedNote = [itemized Changed (tshow (length renamed) <> " parameters take a name ILCD can hold, at most 15 letters, digits or underscores and a letter first:") renamed | not (null renamed)]

{- | The activity with a parameter for every line whose formula is anything
but a number or the name of one of its parameters, the line then reading that
parameter. The parameter is named @line@ and the line's position, made
unique, and valued at the line's amount.
-}
linesAsParameters :: Activity -> Activity
linesAsParameters act
    | not (computesLines act) = act
    | otherwise = act{activityLines = packExchanges lines', activityParameters = M.union (activityParameters act) (M.fromList made)}
  where
    own :: S.Set Text
    own = S.map T.toLower (M.keysSet (activityParameters act))

    (lines', made) = go own (zip [0 :: Int ..] (exchanges act))

    go :: S.Set Text -> [(Int, Exchange)] -> ([Exchange], [(Text, Parameter)])
    go _ [] = ([], [])
    go taken ((i, ex) : rest) = case exchangeFormula ex of
        Just f
            | not (formulaIsNumber ex)
            , not (readsOwn (efText f)) ->
                let name = fresh taken ("line" <> tshow i)
                    parameter = Parameter{parameterDefinition = CalculatedParameter (efText f) (Just (exchangeAmount ex)), parameterUnit = Nothing, parameterDescription = ""}
                    (more, params) = go (S.insert (T.toLower name) taken) rest
                 in (withFormula (Just (ExchangeFormula Nothing name)) ex : more, (name, parameter) : params)
        _ -> let (more, params) = go taken rest in (ex : more, params)

    -- A formula that is one of the process's parameters, read as it is.
    readsOwn :: Text -> Bool
    readsOwn text = case Expr.readFormula Expr.Volca text of
        Right (Expr.Name name) -> S.member (T.toLower name) own
        _ -> False

-- | Whether any line computes its amount; read without rebuilding the plain lines of an aggregated inventory, which never do.
computesLines :: Activity -> Bool
computesLines = any (isJust . exchangeFormula) . nonPlainExchanges

{- | The activity with each of its parameters ILCD cannot name renamed, in its
formulas and its lines' too, and each renaming made.
-}
legalNames :: Activity -> (Activity, [(Text, Text)])
legalNames act
    | M.null renaming = (act, [])
    | otherwise =
        ( act
            { activityParameters = M.fromList [(rename name, respell p) | (name, p) <- M.toList (activityParameters act)]
            , activityLines = packExchanges (map respellLine (exchanges act))
            }
        , M.toList renaming
        )
  where
    renaming :: M.Map Text Text
    renaming = ilcdNames (M.keys (activityParameters act))

    spellings :: M.Map Text Text
    spellings = M.mapKeys T.toLower renaming

    rename :: Text -> Text
    rename name = M.findWithDefault name name renaming

    respell :: Parameter -> Parameter
    respell p = case parameterDefinition p of
        CalculatedParameter f v -> p{parameterDefinition = CalculatedParameter (Expr.respelt spellings f) v}
        InputParameter{} -> p

    respellLine :: Exchange -> Exchange
    respellLine ex = withFormula ((\f -> f{efText = Expr.respelt spellings (efText f)}) <$> exchangeFormula ex) ex

{- | A name ILCD can hold for each of the given ones it cannot, unique among
all of them whatever their case: its letters, digits and underscores, after a
@p@ when it starts otherwise than with a letter, cut to 15 characters, and
numbered when that is taken. The same names give the same renaming.
-}
ilcdNames :: [Text] -> M.Map Text Text
ilcdNames names = snd (foldl step (S.fromList (map T.toLower kept), M.empty) (S.toAscList (S.fromList illegal)))
  where
    (kept, illegal) = (filter Expr.ilcdName names, filter (not . Expr.ilcdName) names)

    step :: (S.Set Text, M.Map Text Text) -> Text -> (S.Set Text, M.Map Text Text)
    step (taken, done) name = let new = fresh taken (stem name) in (S.insert (T.toLower new) taken, M.insert name new done)

    stem :: Text -> Text
    stem name = case T.filter (\c -> c == '_' || Expr.ilcdName (T.singleton c) || isDigit c) name of
        cleaned
            | Expr.ilcdName (T.take 1 cleaned) -> cleaned
            | otherwise -> "p" <> cleaned

{- | The first of @base@ cut to 15 characters, then of it followed by @_2@,
@_3@… cut to leave them room, that no taken name is, whatever the case.
-}
fresh :: S.Set Text -> Text -> Text
fresh taken base = case [name | name <- candidates, S.notMember (T.toLower name) taken] of
    name : _ -> name
    [] -> base
  where
    candidates :: [Text]
    candidates = T.take 15 base : [T.take (15 - T.length suffix) base <> suffix | k <- [2 :: Int ..], let suffix = "_" <> tshow k]

-- | A value's spread as ILCD's fields write it: the distribution, its bounds, and its deviation at 95 %.
data Spread = Spread
    { spDistribution :: !Text
    , spMinimum :: !(Maybe Double)
    , spMaximum :: !(Maybe Double)
    , spDeviation :: !(Maybe Text)
    -- ^ As written: at most five digits, three after the point.
    }
    deriving (Eq, Show)

{- | A value's spread as ILCD's fields write it, when they can: uniform, a
triangle peaking halfway between its bounds as ILCD's does, or lognormal
around the value itself, when its geometric deviation squared holds in the
three decimals the field keeps. A normal spread is not written: the field
states twice its deviation, and whether relative to the value or not, the
schema leaves open.
-}
spreadOf :: Double -> Uncertainty -> Maybe Spread
spreadOf value = \case
    Uniform lo hi -> Just (Spread "uniform" (Just lo) (Just hi) Nothing)
    Triangular lo mode hi
        | Expr.agrees mode ((lo + hi) / 2) -> Just (Spread "triangular" (Just lo) (Just hi) Nothing)
    Lognormal mean gsd
        | Expr.agrees mean value
        , gsd * gsd < 100
        , let written = threeDecimals (gsd * gsd)
        , fmap sqrt (readAmount written) `agreesWith` gsd ->
            Just (Spread "log-normal" Nothing Nothing (Just written))
    Triangular{} -> Nothing
    Lognormal{} -> Nothing
    Normal{} -> Nothing
  where
    agreesWith :: Maybe Double -> Double -> Bool
    agreesWith read' x = maybe False (`Expr.agrees` x) read'

{- | An exchange's spread as ILCD's fields write it: 'spreadOf', and a
lognormal whose squared deviation the field keeps only to three decimals
written rounded, which moves the deviation by less than 0.03 %.
-}
roundedSpreadOf :: Double -> Uncertainty -> Maybe Spread
roundedSpreadOf value u = case (spreadOf value u, u) of
    (Just exact, _) -> Just exact
    (Nothing, Lognormal mean gsd)
        | Expr.agrees mean value
        , gsd * gsd < 100
        , let written = threeDecimals (gsd * gsd)
        , maybe False (> 1) (readAmount written) ->
            Just (Spread "log-normal" Nothing Nothing (Just written))
    (Nothing, _) -> Nothing

-- | A number with at most three decimals, trailing zeros left out.
threeDecimals :: Double -> Text
threeDecimals x = T.dropWhileEnd (== '.') (T.dropWhileEnd (== '0') (T.pack (showFFloat (Just 3) x "")))

{- | The spread ILCD's fields give a value, as 'spreadOf' writes it. None for
a normal spread, a distribution the schema does not name, a field missing,
or numbers that spread nothing.
-}
uncertaintyOf :: Double -> Spread -> Maybe Uncertainty
uncertaintyOf value = spreading <=< fromRight Nothing . statedUncertainty value

{- | The distribution ILCD's fields state around a value, as written, none
for @undefined@, or why the engine reads none: a normal spread, whose
deviation the schema leaves open to be relative to the value or not, a
distribution the schema does not name, or a field missing.
-}
statedUncertainty :: Double -> Spread -> Either Text (Maybe Uncertainty)
statedUncertainty value s = case (spDistribution s, spMinimum s, spMaximum s, readAmount =<< spDeviation s) of
    ("", _, _, _) -> Right Nothing
    ("undefined", _, _, _) -> Right Nothing
    ("uniform", Just lo, Just hi, _) -> Right (Just (Uniform lo hi))
    ("triangular", Just lo, Just hi, _) -> Right (Just (Triangular lo ((lo + hi) / 2) hi))
    ("log-normal", _, _, Just d) -> Right (Just (Lognormal value (sqrt d)))
    ("normal", _, _, _) -> Left "a normal distribution, whose deviation ILCD does not say is relative to the amount or not"
    (kind, _, _, _)
        | kind `elem` ["uniform", "triangular", "log-normal"] -> Left ("a " <> kind <> " distribution short of one of its numbers")
        | otherwise -> Left ("a distribution of kind " <> kind <> ", which ILCD does not name")

tshow :: (Show a) => a -> Text
tshow = T.pack . show
