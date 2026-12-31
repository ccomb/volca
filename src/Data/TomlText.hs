{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Data.TomlText
Description : A TOML text made to say something else, the rest left as it was written

A person writes a file with comments, alignment and blank lines, and a page
changes one amount in it. Decoding the file and encoding it again would lose
all they wrote around the values. So only the entries and the blocks that say
something else are written again.

Where an entry ends is not worked out here: it is the fewest lines that the
TOML reader accepts by themselves. The text obtained is read back, and refused
when it does not say what was asked.
-}
module Data.TomlText (
    Layout (..),
    saidByToml,
    tomlSaying,
) where

import Data.Aeson (Object, Value (..))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Bifunctor (first)
import Data.Char (isAlphaNum, isAscii, isControl, isSpace, ord)
import Data.List (elemIndex, partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Numeric (showHex)
import qualified TOML

import Data.CsvText (withoutMark)
import EcoSpold.Common (formatPlain)

-- | What the author of a kind of file expects of it, which its text does not tell.
data Layout = Layout
    { loNamed :: ![Text]
    -- ^ The keys that tell one block of a list from another.
    , loOrder :: ![Text]
    -- ^ The keys in the order they are written in; any other comes after.
    }

-- | What a text says, or why it cannot be read or be said in JSON.
saidByToml :: Text -> Either Text Object
saidByToml text = first (T.strip . TOML.renderTOMLError) (TOML.decode (withoutMark text)) >>= objectOf

objectOf :: TOML.Table -> Either Text Object
objectOf table = KM.fromList . map (first K.fromText) . M.toList <$> traverse valueOf table

valueOf :: TOML.Value -> Either Text Value
valueOf = \case
    TOML.Table table -> Object <$> objectOf table
    TOML.Array values -> Array . V.fromList <$> traverse valueOf values
    TOML.String text -> Right (String text)
    TOML.Integer n -> numberOf (fromInteger n)
    TOML.Float x -> numberOf x
    TOML.Boolean b -> Right (Bool b)
    TOML.OffsetDateTime _ -> dated
    TOML.LocalDateTime _ -> dated
    TOML.LocalDate _ -> dated
    TOML.LocalTime _ -> dated
  where
    dated :: Either Text Value
    dated = Left "it holds a date or a time without quotes"

numberOf :: Double -> Either Text Value
numberOf x
    | isNaN x || isInfinite x = Left "it holds a number that is not finite"
    | otherwise = Right (Number (fromFloatDigits x))

-- | A value as a TOML text can say it, each number as it would read back.
sayable :: Value -> Either Text Value
sayable = \case
    Object fields -> Object <$> traverse sayable fields
    Array values -> Array <$> traverse sayable values
    Number n -> numberOf (toRealFloat n)
    String text -> Right (String text)
    Bool b -> Right (Bool b)
    Null -> Left "it holds an empty value (null)"

-- | The text that says this, as close as can be to the one given. An empty text gives a new one.
tomlSaying :: Layout -> Object -> Text -> Either Text Text
tomlSaying layout asked text = do
    said <- saidByToml text
    wanted <- traverse sayable asked
    let result = mark <> shown (foldl' (settle layout) (documentOf bare) (differences layout said wanted))
    if said == wanted
        then Right text
        else if saidByToml result == Right wanted then Right result else Left "it is written in a way that cannot be changed here: change its text"
  where
    bare, mark :: Text
    bare = withoutMark text
    mark = T.take (T.length text - T.length bare) text

    shown :: Document -> Text
    shown = T.concat . parted (lineEndOf bare) . documentTexts

-- | Every text but the last one ends its line.
parted :: Text -> [Text] -> [Text]
parted end = \case
    text : rest@(_ : _) -> (if "\n" `T.isSuffixOf` text then text else text <> end) : parted end rest
    rest -> rest

lineEndOf :: Text -> Text
lineEndOf text
    | "\r\n" `T.isInfixOf` text = "\r\n"
    | otherwise = "\n"

-- | The keys that do not say the same, with what they are to say, 'Nothing' for one to take out.
differences :: Layout -> Object -> Object -> [(Text, Maybe Value)]
differences layout said wanted = [(K.toText key, KM.lookup key wanted) | key <- inOrder layout (KM.keys (KM.union said wanted)), KM.lookup key said /= KM.lookup key wanted]

inOrder :: Layout -> [K.Key] -> [K.Key]
inOrder layout = sortOn (\key -> (fromMaybe (length (loOrder layout)) (elemIndex (K.toText key) (loOrder layout)), key))

-- ---------------------------------------------------------------------------
-- The text in its parts
-- ---------------------------------------------------------------------------

-- | The fewest lines that read by themselves, with their line ends.
data Statement = Statement
    { stText :: !Text
    , stKind :: !Kind
    }

data Kind
    = -- | A blank line, or a comment.
      Aside
    | Header !Way !(NonEmpty Text)
    | -- | A key and all that is written before its value.
      Entry !(NonEmpty Text) !Text

-- | Whether a header opens a table, or one more of a list.
data Way = OneTable | OneOfList
    deriving (Eq)

data Document = Document
    { dcRoot :: ![Statement]
    , dcPieces :: ![Piece]
    , dcLineEnd :: !Text
    }

data Piece
    = -- | Blank lines, and the comments that belong to no block.
      Loose ![Statement]
    | Held !Block

data Block = Block
    { bkWay :: !Way
    , bkKey :: !Text
    , bkLead :: ![Statement]
    -- ^ The comment right above its header.
    , bkHeader :: !Statement
    , bkBody :: ![Statement]
    , bkForm :: !Form
    }

-- | Whether the entries of a block are all it says, or some are in tables of their own.
data Form = Flat | Nested
    deriving (Eq)

documentTexts :: Document -> [Text]
documentTexts document = map stText (dcRoot document <> concatMap pieceStatements (dcPieces document))
  where
    pieceStatements :: Piece -> [Statement]
    pieceStatements = \case
        Loose asides -> asides
        Held block -> bkLead block <> (bkHeader block : bkBody block)

documentOf :: Text -> Document
documentOf text = Document{dcRoot = root, dcPieces = [Loose loose | not (null loose)] <> piecesOf lead rest, dcLineEnd = lineEndOf text}
  where
    (before, rest) = break (isHeader . stKind) (statementsOf text)
    (root, loose, lead) = dealt (null rest) before

    isHeader :: Kind -> Bool
    isHeader = \case
        Header _ _ -> True
        Entry _ _ -> False
        Aside -> False

    -- The statements that start with a header, and the comment above it.
    piecesOf :: [Statement] -> [Statement] -> [Piece]
    piecesOf above = \case
        [] -> []
        header : after ->
            let (body, next) = break (isHeader . stKind) after
                (own, apart, below) = dealt (null next) body
             in case stKind header of
                    Header way (key :| under) -> joined Block{bkWay = way, bkKey = key, bkLead = above, bkHeader = header, bkBody = own, bkForm = if null under then Flat else Nested} apart (piecesOf below next)
                    Entry _ _ -> Loose (above <> (header : body)) : piecesOf [] next
                    Aside -> Loose (above <> (header : body)) : piecesOf [] next

    -- A header like @[inputs.more]@ goes on with the block before it.
    joined :: Block -> [Statement] -> [Piece] -> [Piece]
    joined block apart = \case
        Held more : rest'
            | bkKey more == bkKey block && bkForm more == Nested && bkWay more == OneTable ->
                Held block{bkBody = bkBody block <> apart <> bkLead more <> (bkHeader more : bkBody more), bkForm = Nested} : rest'
        pieces -> Held block : [Loose apart | not (null apart)] <> pieces

{- | What follows a header, up to the next one: what belongs to its block, what
belongs to none, and the comment right above the next header.
-}
dealt :: Bool -> [Statement] -> ([Statement], [Statement], [Statement])
dealt isLast statements = (reverse entries <> comment, loose, reverse lead)
  where
    (asides, entries) = span (isAside . stKind) (reverse statements)
    (lead, others) = if isLast then ([], asides) else break isBlank asides
    (comment, loose) = break isBlank (reverse others)

    isAside :: Kind -> Bool
    isAside = \case
        Aside -> True
        Header _ _ -> False
        Entry _ _ -> False

isBlank :: Statement -> Bool
isBlank = T.all isSpace . stText

-- shortcut: a value over many lines is read again at each line that may end it, to be cut by a parser of its own if a file ever holds thousands of them.
statementsOf :: Text -> [Statement]
statementsOf = go "" . linesKept
  where
    go :: Text -> [Text] -> [Statement]
    go pending = \case
        [] -> [Statement pending Aside | not (T.null pending)]
        line : rest
            | (T.null pending || T.any (`elem` ("]\"'" :: String)) line), Just kind <- kindOf (pending <> line) -> Statement (pending <> line) kind : go "" rest
            | otherwise -> go (pending <> line) rest

    linesKept :: Text -> [Text]
    linesKept text = case T.breakOn "\n" text of
        ("", "") -> []
        (line, "") -> [line]
        (line, rest) -> (line <> "\n") : linesKept (T.drop 1 rest)

-- | What these lines are, once they read by themselves.
kindOf :: Text -> Maybe Kind
kindOf text = do
    table <- reads' text
    if M.null table
        then Just Aside
        else if "[" `T.isPrefixOf` T.stripStart text then headerIn table else entryIn
  where
    headerIn :: TOML.Table -> Maybe Kind
    headerIn table = (\(path, end) -> Header (case end of TOML.Array _ -> OneOfList; _other -> OneTable) path) <$> pathIn table

    -- The first sign @=@ that is not in a quoted key: what comes before it reads with any value.
    entryIn :: Maybe Kind
    entryIn = listToMaybe (mapMaybe opened (signs text))

    opened :: Int -> Maybe Kind
    opened at = do
        let before = T.take (at + 1) text
        (path, _) <- pathIn =<< reads' (before <> "0")
        Just (Entry path (before <> T.takeWhile (\c -> c == ' ' || c == '\t') (T.drop (at + 1) text)))

    signs :: Text -> [Int]
    signs = map T.length . prefixesAt "="

reads' :: Text -> Maybe TOML.Table
reads' = either (const Nothing) Just . TOML.decode

-- | What comes before each place this sign is at.
prefixesAt :: Text -> Text -> [Text]
prefixesAt sign text = [before | (before, _) <- T.breakOnAll sign text]

-- | The keys down to the value, in a table that holds one entry.
pathIn :: TOML.Table -> Maybe (NonEmpty Text, TOML.Value)
pathIn table = case M.toList table of
    [(key, TOML.Table under)] | Just (path, end) <- pathIn under -> Just (NE.cons key path, end)
    [(key, value)] -> Just (NE.singleton key, value)
    _none -> Nothing

-- ---------------------------------------------------------------------------
-- What is written again
-- ---------------------------------------------------------------------------

settle :: Layout -> Document -> (Text, Maybe Value) -> Document
settle layout document (key, wanted) = case (wanted, inRoot, blocks) of
    (Just (Object fields), [], [block]) | bkWay block == OneTable -> placed [again layout end fields block]
    (Just value, [], _ : _) | Just items <- tablesIn value, all ((== OneOfList) . bkWay) blocks -> placed (listed items)
    (Just value, _ : _, []) | isNothing (tablesIn value) || length inRoot == 1 -> rooted (Just value)
    (Just value, _, _) -> added value
    (Nothing, _, _) -> cleared
  where
    end :: Text
    end = dcLineEnd document

    inRoot :: [Statement]
    inRoot = filter (writes key) (dcRoot document)

    blocks :: [Block]
    blocks = [block | Held block <- dcPieces document, bkKey block == key]

    placed :: [Block] -> Document
    placed new = document{dcPieces = inPlaces end key new (length blocks) (dcPieces document)}

    listed :: [Object] -> [Block]
    listed items = zipWith (\item -> maybe (newBlock layout end OneOfList key item) (again layout end item)) items (matched layout items blocks)

    rooted :: Maybe Value -> Document
    rooted value = document{dcRoot = withEntry layout key value (dcRoot document)}

    cleared :: Document
    cleared = (rooted Nothing){dcPieces = inPlaces end key [] (length blocks) (dcPieces document)}

    added :: Value -> Document
    added value = case value of
        Object fields -> atEnd [newBlock layout end OneTable key fields]
        _other -> case tablesIn value of
            Just items -> atEnd (map (newBlock layout end OneOfList key) items)
            Nothing -> cleared{dcRoot = withEntry layout key (Just value) (dcRoot cleared)}

    atEnd :: [Block] -> Document
    atEnd new = cleared{dcPieces = dcPieces cleared <> (if null (dcRoot cleared) && null (dcPieces cleared) then drop 1 else id) (concatMap (apartFrom end) new)}

-- | The tables of a list that holds some, and nothing else.
tablesIn :: Value -> Maybe [Object]
tablesIn = \case
    Array values | not (V.null values) -> traverse (\case Object fields -> Just fields; _other -> Nothing) (V.toList values)
    _other -> Nothing

apartFrom :: Text -> Block -> [Piece]
apartFrom end block = [Loose [Statement end Aside], Held block]

-- | The blocks of a key where the old ones stood, the last place taking all that is left.
inPlaces :: Text -> Text -> [Block] -> Int -> [Piece] -> [Piece]
inPlaces end key = go
  where
    go :: [Block] -> Int -> [Piece] -> [Piece]
    go new left = \case
        Held block : rest | bkKey block == key -> case new of
            [] -> go [] (left - 1) (withoutBlanks rest)
            one : more
                | left == 1 -> Held one : concatMap (apartFrom end) more <> go [] 0 rest
                | otherwise -> Held one : go more (left - 1) rest
        piece : rest -> piece : go new left rest
        [] -> []

    withoutBlanks :: [Piece] -> [Piece]
    withoutBlanks = \case
        Loose asides : rest -> Loose (dropWhile isBlank asides) : rest
        pieces -> pieces

{- | The block each of these tables was, when it was one: the one that says the
same, else the one of the same name, else the one that differs by its name only.
-}
matched :: Layout -> [Object] -> [Block] -> [Maybe Block]
matched layout items blocks = [M.lookup place found | place <- [0 .. length items - 1]]
  where
    found :: M.Map Int Block
    found = fst (foldl' (flip pass) (M.empty, [(block, says) | block <- blocks, Just says <- [blockSays block]]) [(==), sameName, sameButName])

    pass :: (Object -> Object -> Bool) -> (M.Map Int Block, [(Block, Object)]) -> (M.Map Int Block, [(Block, Object)])
    pass alike start = foldl' take' start (zip [0 ..] items)
      where
        take' :: (M.Map Int Block, [(Block, Object)]) -> (Int, Object) -> (M.Map Int Block, [(Block, Object)])
        take' (held, left) (place, item)
            | place `M.member` held = (held, left)
            | otherwise = case break (alike item . snd) left of
                (before, (block, _) : after) -> (M.insert place block held, before <> after)
                (_, []) -> (held, left)

    sameName, sameButName :: Object -> Object -> Bool
    sameName a b = not (KM.null (fst (named a))) && fst (named a) == fst (named b)
    sameButName a b = not (KM.null (snd (named a))) && snd (named a) == snd (named b)

    named :: Object -> (Object, Object)
    named fields = (KM.filterWithKey (\key _ -> isName key) fields, KM.filterWithKey (\key _ -> not (isName key)) fields)

    isName :: K.Key -> Bool
    isName key = K.toText key `elem` loNamed layout

-- | What a block says by itself, when it can be told.
blockSays :: Block -> Maybe Object
blockSays block = do
    table <- reads' (T.concat (parted "\n" (map stText (bkHeader block : bkBody block))))
    said <- either (const Nothing) Just (objectOf table)
    case KM.elems said of
        [Object fields] -> Just fields
        [Array items] | [Object fields] <- V.toList items -> Just fields
        _other -> Nothing

-- | A block made to say this: as it is if it does, entry by entry if it can be.
again :: Layout -> Text -> Object -> Block -> Block
again layout end fields block = case blockSays block of
    Just says
        | says == fields -> block
        | bkForm block == Flat -> block{bkBody = foldl' (\body (key, value) -> withEntry layout key value body) (bkBody block) (differences layout says fields)}
    _other -> (newBlock layout end (bkWay block) (bkKey block) fields){bkLead = bkLead block}

newBlock :: Layout -> Text -> Way -> Text -> Object -> Block
newBlock layout end way key fields =
    Block
        { bkWay = way
        , bkKey = key
        , bkLead = []
        , bkHeader = Statement (header <> end) (Header way (NE.singleton key))
        , bkBody = [newEntry layout end (K.toText name) value | name <- inOrder layout (KM.keys fields), Just value <- [KM.lookup name fields]]
        , bkForm = Flat
        }
  where
    header :: Text
    header = case way of
        OneTable -> "[" <> keyText key <> "]"
        OneOfList -> "[[" <> keyText key <> "]]"

newEntry :: Layout -> Text -> Text -> Value -> Statement
newEntry layout end key value = Statement (before <> valueText layout value <> end) (Entry (NE.singleton key) before)
  where
    before :: Text
    before = keyText key <> " = "

writes :: Text -> Statement -> Bool
writes key statement = case stKind statement of
    Entry (written :| _) _ -> written == key
    Header _ _ -> False
    Aside -> False

-- | The entries with this key made to say this, or taken out. A new one goes after the last.
withEntry :: Layout -> Text -> Maybe Value -> [Statement] -> [Statement]
withEntry layout key wanted statements = case (wanted, partition (writes key) statements) of
    (Nothing, (_, others)) -> others
    (Just value, ([Statement{stKind = Entry (_ :| []) _}], _)) -> map (\one -> if writes key one then revalued value one else one) statements
    (Just value, (_, others)) -> afterLast value others
  where
    revalued :: Value -> Statement -> Statement
    revalued value statement = case stKind statement of
        Entry _ before -> statement{stText = before <> valueText layout value <> afterValue before (stText statement)}
        Header _ _ -> statement
        Aside -> statement

    afterLast :: Value -> [Statement] -> [Statement]
    afterLast value others =
        let (asides, entries) = break isEntry (reverse others)
            new = newEntry layout "" key value
         in if null entries then others <> [new] else reverse entries <> (new : reverse asides)

    isEntry :: Statement -> Bool
    isEntry statement = case stKind statement of
        Entry _ _ -> True
        Header _ _ -> False
        Aside -> False

-- | The spaces, the comment and the line end that follow the value of an entry.
afterValue :: Text -> Text -> Text
afterValue before text = T.takeWhileEnd isSpace value <> T.drop (T.length value) written
  where
    written, value :: Text
    written = T.drop (T.length before) text
    value = fromMaybe written (listToMaybe [upTo | upTo <- prefixesAt "#" written, Just _ <- [reads' (before <> upTo)]])

keyText :: Text -> Text
keyText key
    | not (T.null key) && T.all (\c -> isAscii c && isAlphaNum c || c == '-' || c == '_') key = key
    | otherwise = quoted key

valueText :: Layout -> Value -> Text
valueText layout = \case
    Object fields | KM.null fields -> "{}"
    Object fields -> "{ " <> T.intercalate ", " [keyText (K.toText key) <> " = " <> valueText layout value | key <- inOrder layout (KM.keys fields), Just value <- [KM.lookup key fields]] <> " }"
    Array values -> "[" <> T.intercalate ", " (map (valueText layout) (V.toList values)) <> "]"
    String text -> quoted text
    Number n -> numberText n
    Bool b -> if b then "true" else "false"
    Null -> quoted ""

numberText :: Scientific -> Text
numberText n
    | x /= 0 && (abs x >= 1e15 || abs x < 1e-9) = T.pack (show x)
    | otherwise = formatPlain x
  where
    x :: Double
    x = toRealFloat n

quoted :: Text -> Text
quoted text = "\"" <> T.concatMap escaped text <> "\""
  where
    escaped :: Char -> Text
    escaped = \case
        '"' -> "\\\""
        '\\' -> "\\\\"
        '\n' -> "\\n"
        '\t' -> "\\t"
        c
            | isControl c && isAscii c -> "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) ""))
            | otherwise -> T.singleton c
