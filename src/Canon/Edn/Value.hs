-- | EDN values, read from canon's own lossless tree. The text is parsed with the EDN grammar
-- through the interpreter every language uses, which gives the green tree of "Canon.IR.Green", and
-- the value is a fold of that tree, so a syntax error is a node of the tree with the place and the
-- message the parser's recovery gave it, and no second reader of EDN exists to disagree with the
-- grammar. Comments, whitespace and discarded forms are in the tree and are not in the value.
-- ref:dec/edn-grammar
--
-- The precedent is Clojure's tools.reader and clojure.edn, which read the same forms into values,
-- and rewrite-clj, which keeps the layout in a tree beside them; here the tree comes first and the
-- value is read from it.
module Canon.Edn.Value
  ( Value (..)
  , Problem (..)
  , renderProblem
  , readEdnValue
  , readEdnValues
  , readEdnValueWith
  , readEdnValuesWith
    -- * Located values
  , Loc (..)
  , Shape (..)
  , forget
  , readEdnLocated
  , readEdnLocatedWith
    -- * Decoding
  , asKeyword
  , asString
  , asInteger
  , asBool
  , asSequence
  , asMap
  , asKeywordMap
  , lookupKeyword
  , requireField
  , optionalField
  ) where

import Canon.Antlr4.Interpret (Interpreter)
import qualified Data.Vector.Unboxed as V
import Canon.Edn.Grammar (ednInterpreter, ednProfile)
import Canon.IR.Build (Built (..))
import Canon.IR.Green (Body (..), Green, Trivia (..), greenBody)
import Canon.IR.Load (greenOfText)
import Canon.Profile (Profile)
import Data.Char (chr, isDigit, isHexDigit)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (readHex)

-- | An EDN value. A map keeps its entries in the order written and a set its elements, because the
-- order is the writer's choice and a formatter, not the reader, decides whether to change it. An
-- integer with the N suffix and a decimal with the M suffix are kept apart from the plain ones,
-- since the suffix is part of what was written; a decimal keeps its digits exactly. A tagged
-- element is not interpreted: #inst and #uuid are tags like any other, for the caller to read.
data Value
  = ENil
  | EBool Bool
  | EInt Integer
  | EBigInt Integer
  | EFloat Double
  | EDecimal Text
  | EStr Text
  | EChar Char
  | ESymbol Text
  | EKeyword Text
  | EList [Value]
  | EVector [Value]
  | EMap [(Value, Value)]
  | ESet [Value]
  | ETagged Text Value
  deriving (Eq, Ord, Show)

-- | Where and why EDN text could not be read: a line and a column, both counted from one.
data Problem = Problem
  { problemLine :: Int
  , problemColumn :: Int
  , problemMessage :: Text
  }
  deriving (Eq, Show)

-- | A problem as one line, line and column first as a compiler prints them.
renderProblem :: Problem -> Text
renderProblem (Problem line column message) = T.concat [T.pack (show line), ":", T.pack (show column), ": ", message]

-- | The one value of a text, read with the embedded EDN grammar.
readEdnValue :: Text -> Either Problem Value
readEdnValue text = readEdnValues text >>= single
  where
    single [v] = Right v
    single [] = Left (Problem 1 1 "expected a value, found none")
    single _ = Left (Problem 1 1 "expected one value, found several")

-- | Every top-level value of a text, in order, as a stream of EDN is.
readEdnValues :: Text -> Either Problem [Value]
readEdnValues = fmap (map forget) . readEdnLocated

-- | A value with the line and column where it starts, both counted from one, so a decoder can say
-- where what it read is wrong. A collection starts at its opening bracket and a keyword at its
-- colon.
data Loc = Loc
  { locLine :: !Int
  , locColumn :: !Int
  , locShape :: Shape
  }
  deriving (Eq, Show)

-- | What a located value is: a scalar as the plain value, or a collection of located values.
data Shape
  = LAtom Value
  | LList [Loc]
  | LVector [Loc]
  | LSet [Loc]
  | LMap [(Loc, Loc)]
  | LTagged Text Loc
  deriving (Eq, Show)

-- | The value without its places.
forget :: Loc -> Value
forget (Loc _ _ shape) = case shape of
  LAtom v -> v
  LList vs -> EList (map forget vs)
  LVector vs -> EVector (map forget vs)
  LSet vs -> ESet (map forget vs)
  LMap ps -> EMap [(forget k, forget v) | (k, v) <- ps]
  LTagged tag v -> ETagged tag (forget v)

-- | Every top-level value of a text, in order, with where each starts.
readEdnLocated :: Text -> Either Problem [Loc]
readEdnLocated text = case ednInterpreter of
  Left message -> Left (Problem 1 1 message)
  Right interpreter -> readEdnLocatedWith interpreter ednProfile text

-- | The same, read with the grammar and profile a project declares.
readEdnLocatedWith :: Interpreter -> Profile -> Text -> Either Problem [Loc]
readEdnLocatedWith interpreter profile text = case greenOfText interpreter "edn" profile "<edn>" "<edn>" text of
  Left message -> Left (Problem 1 1 message)
  Right built -> foldTree text (builtGreen built)

-- | The one value of a text, read with the grammar and profile a project declares for edn.
readEdnValueWith :: Interpreter -> Profile -> Text -> Either Problem Value
readEdnValueWith interpreter profile text = readEdnValuesWith interpreter profile text >>= \vs -> case vs of
  [v] -> Right v
  [] -> Left (Problem 1 1 "expected a value, found none")
  _ -> Left (Problem 1 1 "expected one value, found several")

-- | Every top-level value of a text, read with the grammar and profile a project declares.
readEdnValuesWith :: Interpreter -> Profile -> Text -> Either Problem [Value]
readEdnValuesWith interpreter profile text = map forget <$> readEdnLocatedWith interpreter profile text

-- A node of the tree with where it starts, as a character offset, so a problem is reported where
-- the text is. The offset of a leaf is past its trivia, which is the text that precedes it.
data Node
  = Branch Text Int [Node]
  | Token Text Int Text
  | Failure Int Text

-- The nodes of a tree with their offsets, and the offset where the tree ends.
annotate :: Int -> Green -> (Node, Int)
annotate offset green = case greenBody green of
  Leaf ty text trivia _ ->
    let start = offset + sum [T.length (triviaText t) | t <- trivia]
     in (Token ty start text, start + T.length text)
  Node kind _ kids ->
    let (nodes, end) = annotateAll offset kids
     in (Branch kind offset nodes, end)
  Error message kids ->
    let (nodes, end) = annotateAll offset kids
     in (Failure (maybe offset id (firstToken nodes)) message, end)

annotateAll :: Int -> [Green] -> ([Node], Int)
annotateAll offset = foldl step ([], offset)
  where
    step (acc, o) g = let (n, o') = annotate o g in (acc ++ [n], o')

firstToken :: [Node] -> Maybe Int
firstToken nodes = case [at | n <- nodes, Just at <- [startOf n]] of
  (at : _) -> Just at
  [] -> Nothing
  where
    startOf n = case n of
      Token _ at text | not (T.null text) -> Just at
      Token {} -> Nothing
      Branch _ _ kids -> firstToken kids
      Failure at _ -> Just at

foldTree :: Text -> Green -> Either Problem [Loc]
foldTree source green = sequenceOf (positions source) source [fst (annotate 0 green)]

-- The line and column of every offset of a text, from a table of where its lines start.
positions :: Text -> Int -> (Int, Int)
positions source = \offset ->
  let line = search 0 (V.length starts - 1) offset
   in (line + 1, 1 + offset - starts V.! line)
  where
    starts = V.fromList (0 : [i + 1 | (i, c) <- zip [0 ..] (T.unpack source), c == '\n'])
    -- the last line that starts at or before the offset
    search low high offset
      | low >= high = low
      | otherwise =
          let middle = (low + high + 1) `div` 2
           in if starts V.! middle <= offset then search middle high offset else search low (middle - 1) offset

-- The place of an offset as a located value's.
locate :: (Int -> (Int, Int)) -> Int -> Shape -> Loc
locate at offset shape = let (line, column) = at offset in Loc line column shape

-- The line and column of an offset in the source, as a problem.
failAt :: Text -> Int -> Text -> Either Problem a
failAt source offset message = Left (Problem line column message)
  where
    (line, column) = positions source offset

-- Where a node starts, past the trivia before it, or where it would if it were empty.
startOf' :: Node -> Int
startOf' n = case n of
  Token _ at _ -> at
  Branch _ at kids -> maybe at id (firstToken kids)
  Failure at _ -> at

-- The first key a map writes a second time: where it was first written and where it is written
-- again. A key twice is two entries of which a reader could keep either, so it is refused at the
-- second, naming the key and the place of the first; the path is put before the message by whoever
-- reads the file. ref:dec/ledger-merge-driver
duplicateKey :: [(Loc, Loc)] -> Maybe (Loc, Loc)
duplicateKey = go []
  where
    go _ [] = Nothing
    go seen ((k, _) : rest) = case [first | (v, first) <- seen, v == forget k] of
      (first : _) -> Just (first, k)
      [] -> go ((forget k, k) : seen) rest

duplicateMessage :: Loc -> Loc -> Text
duplicateMessage first again = T.concat ["the key ", keyText (forget again), " is defined twice: first at line ", T.pack (show (locLine first)), ", column ", T.pack (show (locColumn first)), " of this file, and again here; remove one of the two"]
  where
    keyText v = case v of
      EKeyword k -> ":" <> k
      EStr t -> T.pack (show t)
      _ -> "of a map"

-- The values a run of sibling nodes stand for, in order. A keyword is a colon and its name, which
-- are siblings wherever the keyword stands, so they are read together.
sequenceOf :: (Int -> (Int, Int)) -> Text -> [Node] -> Either Problem [Loc]
sequenceOf at source nodes = case nodes of
  (Token "COLON" start _ : Token ty _ name : rest) | ty `elem` ["KEYWORD_NAME", "ANSWER_NAME"] -> (locate at start (LAtom (EKeyword name)) :) <$> sequenceOf at source rest
  (Token "COLON" start _ : Branch "keywordName" _ [Token _ _ name] : rest) -> (locate at start (LAtom (EKeyword name)) :) <$> sequenceOf at source rest
  (Token "COLON" start _ : _) -> failAt source start "a keyword needs a name after its colon"
  (n : rest) -> (++) <$> valuesOf at source n <*> sequenceOf at source rest
  [] -> Right []

-- The values a node stands for: a discarded form and a comment stand for none, a collection for
-- one, and a node that only groups, as a form or an entry does, for those of its children.
valuesOf :: (Int -> (Int, Int)) -> Text -> Node -> Either Problem [Loc]
valuesOf at source node = case node of
  Failure start message -> failAt source start (stripPosition message)
  Token ty start text
    | T.null text || ty `elem` punctuation -> Right []
    | otherwise -> (\v -> [locate at start (LAtom v)]) <$> atom source ty start text
  Branch kind _ kids -> case kind of
    "discard" -> Right []
    "canonicalComment" -> Right []
    "docPart" -> Right []
    "listForm" -> (\vs -> [locate at here (LList vs)]) <$> sequenceOf at source kids
    "vectorForm" -> (\vs -> [locate at here (LVector vs)]) <$> sequenceOf at source kids
    "setForm" -> sequenceOf at source kids >>= \vs -> if length (nub (map forget vs)) /= length vs then failAt source here "a set holds an element twice" else Right [locate at here (LSet vs)]
    "mapForm" -> pairs here kids
    "topMap" -> pairs here kids
    "answerMap" -> pairs here kids
    "tagged" -> case kids of
      (Token _ _ tag : rest) -> sequenceOf at source rest >>= \vs -> case vs of
        [v] -> Right [locate at here (LTagged (T.drop 1 tag) v)]
        _ -> failAt source here "a tag applies to one value"
      _ -> failAt source here "a tag applies to one value"
    _ -> sequenceOf at source kids
  where
    here = startOf' node
    pairs start kids = do
      vs <- sequenceOf at source kids
      case toPairs vs of
        Nothing -> failAt source start "a map needs a value for every key"
        Just ps
          | Just (first, again) <- duplicateKey ps -> Left (Problem (locLine again) (locColumn again) (duplicateMessage first again))
          | otherwise -> Right [locate at start (LMap ps)]
    toPairs vs = case vs of
      [] -> Just []
      (k : v : rest) -> ((k, v) :) <$> toPairs rest
      _ -> Nothing

punctuation :: [Text]
punctuation = ["LBRACE", "RBRACE", "LBRACK", "RBRACK", "LPAREN", "RPAREN", "SET_OPEN", "DISCARD", "EOF", "DOC_OPEN", "DOC_WORD", "DOC_PUNCT", "DOC_REF", "DOC_LICENSE"]

-- The value of a literal token.
atom :: Text -> Text -> Int -> Text -> Either Problem Value
atom source ty at text = case ty of
  "NIL" -> Right ENil
  "TRUE" -> Right (EBool True)
  "FALSE" -> Right (EBool False)
  "SYMBOL" -> Right (ESymbol text)
  "INTEGER" -> integer
  "FLOAT" -> float
  "STRING" -> EStr <$> unescape source at (T.init (T.drop 1 text))
  "CHARACTER" -> character
  _ -> failAt source at ("unexpected " <> text)
  where
    signed t = case T.uncons t of
      Just ('-', rest) -> (negate, rest)
      Just ('+', rest) -> (id, rest)
      _ -> (id, t)
    integer =
      let (sign, digits) = signed text
          big = "N" `T.isSuffixOf` digits
          n = sign (read (T.unpack (if big then T.init digits else digits)) :: Integer)
       in Right (if big then EBigInt n else EInt n)
    float =
      let (sign, body) = signed text
       in case T.stripSuffix "M" body of
            Just decimal -> Right (EDecimal (if "-" `T.isPrefixOf` text then "-" <> decimal else decimal))
            Nothing -> Right (EFloat (sign (readDouble body)))
    character = case T.unpack (T.drop 1 text) of
      "newline" -> Right (EChar '\n')
      "return" -> Right (EChar '\r')
      "space" -> Right (EChar ' ')
      "tab" -> Right (EChar '\t')
      ['u', a, b, c, d] | all isHexDigit [a, b, c, d] -> Right (EChar (chr (hexValue [a, b, c, d])))
      [c] -> Right (EChar c)
      _ -> failAt source at ("not a character: " <> text)

-- A double from the digits of a float, which Haskell reads as written, an exponent without a point
-- included.
readDouble :: Text -> Double
readDouble = read . T.unpack

hexValue :: String -> Int
hexValue digits = case readHex digits of
  [(n, "")] -> n
  _ -> 0

-- The characters of a string's text: the escapes EDN defines, which are \t, \r, \n, \\, \", and \u
-- and four hexadecimal digits, and every other character as it stands, a line break included.
unescape :: Text -> Int -> Text -> Either Problem Text
unescape source at inner = T.pack <$> go (T.unpack inner) 1
  where
    -- the offset of the character is that of the string plus the opening quote and what is behind
    go :: String -> Int -> Either Problem String
    go s consumed = case s of
      [] -> Right []
      ('\\' : c : rest) -> case c of
        't' -> ('\t' :) <$> go rest (consumed + 2)
        'r' -> ('\r' :) <$> go rest (consumed + 2)
        'n' -> ('\n' :) <$> go rest (consumed + 2)
        '\\' -> ('\\' :) <$> go rest (consumed + 2)
        '"' -> ('"' :) <$> go rest (consumed + 2)
        'u' | (digits, rest') <- splitAt 4 rest, length digits == 4, all isHexDigit digits -> (chr (hexValue digits) :) <$> go rest' (consumed + 6)
        _ -> failAt source (at + consumed) (T.pack ("the string has no escape \\" ++ [c]))
      ['\\'] -> failAt source (at + consumed) "the string ends in a backslash"
      (c : rest) -> (c :) <$> go rest (consumed + 1)

-- The message of a failure without the position it begins with, which is reported as the problem's.
stripPosition :: Text -> Text
stripPosition message = case T.splitOn ": " message of
  (p : rest@(_ : _)) | not (T.null p), T.all (\c -> isDigit c || c == ':') p -> T.intercalate ": " rest
  _ -> message

-- | The keyword's name, namespace included and colon left out, as :dec/x is dec/x.
asKeyword :: Value -> Either Text Text
asKeyword v = case v of
  EKeyword name -> Right name
  _ -> Left (expected "a keyword" v)

-- | The text of a string.
asString :: Value -> Either Text Text
asString v = case v of
  EStr t -> Right t
  _ -> Left (expected "a string" v)

-- | An integer, whether or not it was written with N.
asInteger :: Value -> Either Text Integer
asInteger v = case v of
  EInt n -> Right n
  EBigInt n -> Right n
  _ -> Left (expected "an integer" v)

-- | A boolean.
asBool :: Value -> Either Text Bool
asBool v = case v of
  EBool b -> Right b
  _ -> Left (expected "true or false" v)

-- | The elements of a vector, a list, or a set.
asSequence :: Value -> Either Text [Value]
asSequence v = case v of
  EVector vs -> Right vs
  EList vs -> Right vs
  ESet vs -> Right vs
  _ -> Left (expected "a vector, list, or set" v)

-- | The entries of a map, in the order written.
asMap :: Value -> Either Text [(Value, Value)]
asMap v = case v of
  EMap ps -> Right ps
  _ -> Left (expected "a map" v)

-- | The entries of a map whose keys are all keywords, each keyed by the keyword's name.
asKeywordMap :: Value -> Either Text [(Text, Value)]
asKeywordMap v = asMap v >>= mapM (\(k, x) -> (\name -> (name, x)) <$> either (const (Left (expected "a keyword key" k))) Right (asKeyword k))

-- | The value of a keyword key, if the map has it.
lookupKeyword :: Text -> [(Text, Value)] -> Maybe Value
lookupKeyword = lookup

-- | The value of a keyword key, which the map must have.
requireField :: Text -> [(Text, Value)] -> Either Text Value
requireField name fields = maybe (Left ("missing :" <> name)) Right (lookup name fields)

-- | The value of a keyword key as a decoder reads it, or the default when the map has none.
optionalField :: Text -> a -> (Value -> Either Text a) -> [(Text, Value)] -> Either Text a
optionalField name def decode fields = maybe (Right def) (either (Left . ((":" <> name <> ": ") <>)) Right . decode) (lookup name fields)

expected :: Text -> Value -> Text
expected what v = T.concat ["expected ", what, ", found ", describe v]
  where
    describe x = case x of
      ENil -> "nil"
      EBool _ -> "a boolean"
      EInt _ -> "an integer"
      EBigInt _ -> "an integer"
      EFloat _ -> "a float"
      EDecimal _ -> "a decimal"
      EStr _ -> "a string"
      EChar _ -> "a character"
      ESymbol _ -> "a symbol"
      EKeyword _ -> "a keyword"
      EList _ -> "a list"
      EVector _ -> "a vector"
      EMap _ -> "a map"
      ESet _ -> "a set"
      ETagged _ _ -> "a tagged element"
