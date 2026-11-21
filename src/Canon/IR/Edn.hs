-- | The EDN view of the lossless tree: a canonical text for a green tree that a person can read, a
-- tool can diff and a reader can load back, so the repository's one representation of a file has a
-- plain-text form that never lives in the repository. The text is a function of the tree alone, so
-- two equal trees print alike, and reading it rebuilds the tree, checks every stored hash against
-- the rebuilt one and fails if one disagrees. ref:DEC-ir-edn-encoding
--
-- The reader and the writer are hand-written over the small part of EDN the view uses (strings,
-- keywords, integers, vectors, maps and tagged elements), in plain Haskell with no dependency, so
-- they build wherever the rest of the tree does.
module Canon.IR.Edn
  ( Value (..)
  , printIr
  , readIr
  , irValue
  , irFromValue
  , printValue
  , readValue
  , formatVersion
  ) where

import Canon.IR.Green
import Canon.IR.Tree (View (..))
import qualified Canon.IR.Tree as Tree
import Data.Char (chr, isAlphaNum, isDigit, isHexDigit, ord)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.ByteString as B
import Data.Word (Word8)
import Numeric (showHex)

-- | The part of EDN the view uses. A tagged element is a tag name without its leading hash and the
-- value it applies to; a map keeps its pairs in the order written, because the order is part of
-- the canonical form.
data Value
  = VStr Text
  | VKw Text
  | VInt Int
  | VHash Hash
  | VVec [Value]
  | VMap [(Text, Value)]
  | VTag Text Value
  deriving (Eq, Show)

-- | The version of the view's shape, written into every document so that a reader can refuse a
-- shape it does not know.
formatVersion :: Int
formatVersion = 1

-- | A tree as canonical EDN: fixed key order, fixed indentation, canonical string escapes, and a
-- final newline. Whatever it prints, reading it gives the same tree back.
printIr :: Encoding -> Green -> Text
printIr encoding = printValue . irValue encoding

-- | Reads a document back into a tree. It fails, with the position or the node, if the text is not
-- EDN of the view's shape, or if a stored hash is not the one the rebuilt tree has.
readIr :: Text -> Either Text (Encoding, Green)
readIr text = readValue text >>= irFromValue

-- | The EDN value of a tree, wrapped as a document with the format version and the encoding that
-- turns the tree's text back into the file's bytes.
irValue :: Encoding -> Green -> Value
irValue encoding (Green t n) = VTag "canon/ir" (VMap [("version", VInt formatVersion), ("encoding", VKw (encodingName encoding)), ("root", nodeValue t (Tree.identifierCounts t n) True n)])

-- The value of a node, read through the tree's operations: a branch, an error or a token, with the
-- hashes where the format puts them.
nodeValue :: Tree.Tree s -> Map.Map (Text, Text) Int -> Bool -> Tree.NodeId s -> Value
nodeValue t counts isRoot n
  | Tree.isToken t n =
      VTag "canon/leaf" . VMap $
        labelsField
          ++ [("type", VStr (Tree.tokenTypeName (Tree.tokenType t n))), ("text", VStr (Tree.tokenText t n)), ("role", VKw (roleName (Tree.tokenRole t n)))]
          ++ [("trivia", VVec (map triviaValue trivia)) | not (null trivia)]
  | Tree.isError t n =
      VTag "canon/error" . VMap $
        [("message", VStr (fromMaybe "" (Tree.errorMessage t n)))] ++ labelsField ++ hashes ++ [("children", kids)]
  | otherwise =
      VTag "canon/node" . VMap $
        [("kind", VStr (Tree.kindName (Tree.kind t n)))]
          ++ labelsField
          ++ maybe [] (\u -> [("unit", VMap [("kind", VStr (unitKind u)), ("name", VStr (unitName u))])]) unit
          ++ [h | isRoot || isJust unit, h <- hashes]
          ++ maybe [] (const [("shape", VHash (Tree.shapeHash counts t n))]) unit
          ++ [("children", kids)]
  where
    trivia = Tree.trivia t n
    unit = Tree.nodeUnit t n
    ls = map Tree.nameText (Tree.labels t n)
    labelsField = [("labels", VVec (map VStr ls)) | not (null ls)]
    hashes = [("sem", VHash (Tree.semanticHash t n)), ("pres", VHash (Tree.presentationHash t n))]
    kids = VVec (map (nodeValue t counts False) (Tree.children t n))

triviaValue :: Trivia -> Value
triviaValue (Trivia kind text) = VTag "canon/trivia" (VMap [("kind", VKw (triviaName kind)), ("text", VStr text)])

encodingName :: Encoding -> Text
encodingName encoding = case encoding of
  Utf8 -> "utf-8"
  Latin1 -> "latin-1"

roleName :: Role -> Text
roleName role = case role of
  Code -> "code"
  Identifier -> "identifier"
  Comment -> "comment"
  Directive -> "directive"

triviaName :: TriviaKind -> Text
triviaName kind = case kind of
  Whitespace -> "whitespace"
  Skipped -> "skipped"

-- | Rebuilds a tree from a document's value, then prints the rebuilt tree again and compares it
-- with the value, so every hash and every field the reader did not use must be the one the tree
-- has. The first difference is reported by its path.
irFromValue :: Value -> Either Text (Encoding, Green)
irFromValue value = do
  fields <- tagged "canon/ir" value >>= mapOf >>= exactly ["version", "encoding", "root"]
  case lookup "version" fields of
    Just (VInt v) | v == formatVersion -> pure ()
    other -> Left ("unsupported format version " <> maybe "missing" (T.pack . show) other)
  encoding <- case lookup "encoding" fields of
    Just (VKw "utf-8") -> Right Utf8
    Just (VKw "latin-1") -> Right Latin1
    _ -> Left "unknown :encoding"
  green <- greenOfView <$> maybe (Left "missing :root") decodeNode (lookup "root" fields)
  case mismatch "root" (fromMaybe (VStr "") (lookup "root" fields)) (irNode green) of
    Nothing
      | encoding == Latin1 && T.any (> '\xff') (render green) -> Left "a Latin-1 document holds a character above U+00FF"
      | otherwise -> Right (encoding, green)
    Just why -> Left why

decodeNode :: Value -> Either Text View
decodeNode value = case value of
  VTag "canon/node" body -> do
    fields <- mapOf body >>= allowing ["kind", "labels", "unit", "sem", "pres", "shape", "children"]
    kind <- need "kind" fields >>= textOf
    labels <- labelsOf fields
    unit <- case lookup "unit" fields of
      Nothing -> pure Nothing
      Just u -> do
        uf <- mapOf u >>= exactly ["kind", "name"]
        k <- need "kind" uf >>= textOf
        n <- need "name" uf >>= textOf
        pure (Just (Unit k n))
    kids <- need "children" fields >>= vecOf >>= mapM decodeNode
    pure (VBranch labels kind unit kids)
  VTag "canon/error" body -> do
    fields <- mapOf body >>= allowing ["message", "labels", "sem", "pres", "children"]
    message <- need "message" fields >>= textOf
    labels <- labelsOf fields
    kids <- need "children" fields >>= vecOf >>= mapM decodeNode
    pure (VError labels message kids)
  VTag "canon/leaf" body -> do
    fields <- mapOf body >>= allowing ["labels", "type", "text", "role", "trivia"]
    labels <- labelsOf fields
    ty <- need "type" fields >>= textOf
    text <- need "text" fields >>= textOf
    role <- need "role" fields >>= roleOf
    trivia <- maybe (pure []) (\t -> vecOf t >>= mapM decodeTrivia) (lookup "trivia" fields)
    pure (VToken labels ty text trivia role)
  VTag tag _ -> Left ("unexpected tag #" <> tag <> " where a node was expected")
  _ -> Left "a node was expected"
  where
    labelsOf fields = maybe (pure []) (\l -> vecOf l >>= mapM textOf) (lookup "labels" fields)
    roleOf v = case v of
      VKw "code" -> Right Code
      VKw "identifier" -> Right Identifier
      VKw "comment" -> Right Comment
      VKw "directive" -> Right Directive
      _ -> Left "unknown :role"

decodeTrivia :: Value -> Either Text Trivia
decodeTrivia value = do
  fields <- tagged "canon/trivia" value >>= mapOf >>= exactly ["kind", "text"]
  kind <- case lookup "kind" fields of
    Just (VKw "whitespace") -> Right Whitespace
    Just (VKw "skipped") -> Right Skipped
    _ -> Left "unknown trivia :kind"
  text <- need "text" fields >>= textOf
  pure (Trivia kind text)

tagged :: Text -> Value -> Either Text Value
tagged name value = case value of
  VTag tag body | tag == name -> Right body
  _ -> Left ("expected #" <> name)

mapOf :: Value -> Either Text [(Text, Value)]
mapOf value = case value of
  VMap pairs
    | length (Map.fromList pairs) == length pairs -> Right pairs
    | otherwise -> Left "a map repeats a key"
  _ -> Left "a map was expected"

vecOf :: Value -> Either Text [Value]
vecOf value = case value of
  VVec xs -> Right xs
  _ -> Left "a vector was expected"

textOf :: Value -> Either Text Text
textOf value = case value of
  VStr t -> Right t
  _ -> Left "a string was expected"

need :: Text -> [(Text, Value)] -> Either Text Value
need key fields = maybe (Left ("missing :" <> key)) Right (lookup key fields)

allowing :: [Text] -> [(Text, Value)] -> Either Text [(Text, Value)]
allowing keys fields = case [k | (k, _) <- fields, k `notElem` keys] of
  [] -> Right fields
  k : _ -> Left ("unknown key :" <> k)

exactly :: [Text] -> [(Text, Value)] -> Either Text [(Text, Value)]
exactly keys fields = allowing keys fields >>= \f -> if length f == length keys then Right f else Left ("expected exactly the keys " <> T.unwords keys)

-- | The first place two values differ, named by the path of keys and indexes from the root.
mismatch :: Text -> Value -> Value -> Maybe Text
mismatch path stored expected = case (stored, expected) of
  (VTag a x, VTag b y) | a == b -> mismatch path x y
  (VMap xs, VMap ys)
    | map fst xs == map fst ys -> firstJust [mismatch (path <> " :" <> k) x y | ((k, x), (_, y)) <- zip xs ys]
  (VVec xs, VVec ys)
    | length xs == length ys -> firstJust [mismatch (path <> "[" <> T.pack (show i) <> "]") x y | (i, x, y) <- zip3 [0 :: Int ..] xs ys]
  _
    | stored == expected -> Nothing
    | otherwise -> Just (path <> ": the stored value is " <> brief stored <> " but the tree has " <> brief expected)
  where
    firstJust xs = case [x | Just x <- xs] of
      [] -> Nothing
      x : _ -> Just x
    brief v = case v of
      VHash h -> T.pack (hashHex h)
      VStr s -> T.pack (show (T.take 40 s))
      VMap pairs -> "a map with keys " <> T.unwords (map fst pairs)
      _ -> T.take 60 (T.pack (show v))

-- | A value as canonical text. A value that holds a node, an error or a document is laid out over
-- several lines, a key's block on the line after it and a sequence's elements one to a line, each
-- indented one column past its opener, and a node's children are always one to a line; any other
-- value, a leaf and its trivia included, is on one line. The text ends with a newline.
printValue :: Value -> Text
printValue v = TL.toStrict (TB.toLazyText (block 0 v <> "\n"))

isBlock :: Value -> Bool
isBlock value = case value of
  VTag tag body -> tag `elem` ["canon/node", "canon/error", "canon/ir"] || isBlock body
  VVec xs -> any isBlock xs
  VMap pairs -> any (isBlock . snd) pairs
  _ -> False

spaces :: Int -> TB.Builder
spaces n = TB.fromText (T.replicate n " ")

newline :: Int -> TB.Builder
newline n = "\n" <> spaces n

block :: Int -> Value -> TB.Builder
block col value
  | isBlock value = multiline col value
  | otherwise = inline value

-- | A value over several lines whatever it holds: a map with a pair to a line and a sequence with
-- an element to a line.
multiline :: Int -> Value -> TB.Builder
multiline col value = case value of
  VTag tag body -> "#" <> TB.fromText tag <> newline col <> multiline col body
  VMap pairs -> "{" <> joined (newline (col + 1)) (map pair pairs) <> "}"
  VVec xs -> "[" <> joined (newline (col + 1)) (map (block (col + 1)) xs) <> "]"
  _ -> inline value
  where
    pair (k, v)
      | isBlock v || (k == "children" && v /= VVec []) = ":" <> TB.fromText k <> newline (col + 1) <> multiline (col + 1) v
      | otherwise = ":" <> TB.fromText k <> " " <> inline v

joined :: TB.Builder -> [TB.Builder] -> TB.Builder
joined _ [] = mempty
joined sep (x : xs) = x <> foldMap (sep <>) xs

inline :: Value -> TB.Builder
inline value = case value of
  VStr t -> quoted t
  VKw k -> ":" <> TB.fromText k
  VInt n -> TB.fromString (show n)
  VHash h -> "#blake3 \"" <> TB.fromString (hashHex h) <> "\""
  VVec xs -> "[" <> joined " " (map inline xs) <> "]"
  VMap pairs -> "{" <> joined " " [":" <> TB.fromText k <> " " <> inline v | (k, v) <- pairs] <> "}"
  VTag tag body -> "#" <> TB.fromText tag <> " " <> inline body

-- | A string with the escapes that make it canonical: a quote, a backslash, newline, carriage
-- return and tab by their names, and every other control character, DEL, the C1 controls, the line
-- and paragraph separators and the byte order mark as four-digit hexadecimal escapes. Everything
-- else is written as itself, so source text stays readable.
quoted :: Text -> TB.Builder
quoted t = "\"" <> T.foldr (\c rest -> escape c <> rest) mempty t <> "\""
  where
    escape c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _
        | needsEscape c -> "\\u" <> TB.fromString (pad (showHex (ord c) ""))
        | otherwise -> TB.singleton c
    needsEscape c = ord c < 0x20 || (ord c >= 0x7f && ord c <= 0x9f) || c `elem` ("\x2028\x2029\xfeff" :: String) || (ord c >= 0xd800 && ord c <= 0xdfff)
    pad s = replicate (4 - length s) '0' ++ s

-- | Reads the EDN of the view's subset into a value, with the offset of the failure on error. White
-- space, commas and line comments between elements are skipped, so a hand-edited document reads
-- even though only the printer's layout is canonical.
readValue :: Text -> Either Text Value
readValue input = case element input of
  Left (rest, why) -> Left (position rest <> why)
  Right (v, rest) -> case skipSpace rest of
    done | T.null done -> Right v
    other -> Left (position other <> "text after the document")
  where
    position rest =
      let consumed = T.take (T.length input - T.length rest) input
       in "line " <> T.pack (show (1 + T.count "\n" consumed)) <> ", column " <> T.pack (show (1 + T.length (snd (T.breakOnEnd "\n" consumed)))) <> ": "

type Parse a = Either (Text, Text) (a, Text)

skipSpace :: Text -> Text
skipSpace t = case T.uncons t of
  Just (c, rest)
    | c `elem` (" \t\r\n," :: String) -> skipSpace rest
    | c == ';' -> skipSpace (T.dropWhile (/= '\n') rest)
  _ -> t

element :: Text -> Parse Value
element raw = case T.uncons text of
  Nothing -> Left (text, "an element was expected")
  Just (c, rest)
    | c == '"' -> stringBody rest mempty >>= \(s, r) -> Right (VStr s, r)
    | c == ':' -> let (k, r) = T.span isNameChar rest in if T.null k then Left (text, "an empty keyword") else Right (VKw k, r)
    | c == '[' -> sequenceOf ']' rest >>= \(xs, r) -> Right (VVec xs, r)
    | c == '{' -> sequenceOf '}' rest >>= \(xs, r) -> mapFrom text xs >>= \m -> Right (m, r)
    | c == '#' -> tag rest
    | isDigit c || (c == '-' && maybe False (isDigit . fst) (T.uncons rest)) ->
        let (digits, r) = T.span isDigit rest in Right (VInt (read (T.unpack (T.cons c digits))), r)
    | otherwise -> Left (text, "unexpected character " <> T.pack (show c))
  where
    text = skipSpace raw
    tag rest =
      let (name, afterName) = T.span isNameChar rest
       in if T.null name
            then Left (text, "a tag name was expected after #")
            else do
              (body, r) <- element afterName
              if name == "blake3"
                then case body of
                  VStr hex | Just bytes <- unhex hex -> Right (VHash (Hash bytes), r)
                  _ -> Left (text, "#blake3 takes 64 lower-case hexadecimal digits")
                else Right (VTag name body, r)
    mapFrom at xs = pairUp xs
      where
        pairUp items = VMap <$> go items
        go [] = Right []
        go (VKw k : v : more) = ((k, v) :) <$> go more
        go _ = Left (at, "a map takes keyword keys and a value for each")

isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c `elem` ("-_/.*+!?<>=" :: String)

sequenceOf :: Char -> Text -> Parse [Value]
sequenceOf close = go []
  where
    go acc t = case T.uncons (skipSpace t) of
      Nothing -> Left (t, "unclosed " <> T.singleton close)
      Just (c, rest) | c == close -> Right (reverse acc, rest)
      _ -> element t >>= \(v, r) -> go (v : acc) r

stringBody :: Text -> TB.Builder -> Either (Text, Text) (Text, Text)
stringBody t acc = case T.uncons t of
  Nothing -> Left (t, "unterminated string")
  Just ('"', rest) -> Right (TL.toStrict (TB.toLazyText acc), rest)
  Just ('\\', rest) -> case T.uncons rest of
    Just ('"', r) -> stringBody r (acc <> "\"")
    Just ('\\', r) -> stringBody r (acc <> "\\")
    Just ('n', r) -> stringBody r (acc <> "\n")
    Just ('r', r) -> stringBody r (acc <> "\r")
    Just ('t', r) -> stringBody r (acc <> "\t")
    Just ('u', r)
      | (hex, r') <- T.splitAt 4 r, T.length hex == 4, T.all isHexDigit hex, code <- read ("0x" ++ T.unpack hex) :: Int, code < 0xd800 || code > 0xdfff ->
          stringBody r' (acc <> TB.singleton (chr code))
    _ -> Left (rest, "unknown escape")
  Just (c, rest) -> stringBody rest (acc <> TB.singleton c)

-- | Sixty-four lower-case hexadecimal digits as the 32 bytes they spell.
unhex :: Text -> Maybe B.ByteString
unhex hex
  | T.length hex == 64, T.all (\c -> isDigit c || (c >= 'a' && c <= 'f')) hex = Just (B.pack (pairs (map digit (T.unpack hex))))
  | otherwise = Nothing
  where
    digit c = fromIntegral (if isDigit c then ord c - ord '0' else ord c - ord 'a' + 10) :: Word8
    pairs (a : b : rest) = (a * 16 + b) : pairs rest
    pairs _ = []

-- The value of a handle's subtree as a root node, which the reader compares with the stored one.
irNode :: Green -> Value
irNode (Green t n) = nodeValue t (Tree.identifierCounts t n) True n
