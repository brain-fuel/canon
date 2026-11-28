-- | The canonical text of an EDN value, which is what a generator writes when a person is to read
-- the file, in the Allman layout the owner prefers with short collections inline (decided
-- 2026-11-28). A collection that fits on one line, within seventy-two characters, is written inline:
-- @:ignore ["a" "b"]@, @:mutant {:unreviewed :open}@. One that does not fit has its key on a line of
-- its own, its opening brace or bracket on the next line at the key's indent, its entries or items
-- two spaces further in, one to a line, and its closer on a line of its own at the key's indent.
-- The map at the top of a file always has its braces on their own lines. A string is written as it
-- is read: a line break stands for itself, so prose is a literal multi-line string, and only the
-- quote, the backslash, and the control characters are escaped. The text has no trailing whitespace
-- of its own and ends in one line break. ref:dec/edn-grammar
module Canon.Edn.Print
  ( PrintOptions (..)
  , defaultPrintOptions
  , printEdn
  , printEdnWith
  , printMapWithComments
  ) where

import Canon.Edn.Value (Value (..))
import Data.Char (isControl, ord)
import Data.List (sort, sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

-- | How the printer lays a value out. Maps keep the order they were built in unless the caller
-- asks for the keys, and the elements of a set, to be sorted: the order of a ledger's entries is
-- the formatter's decision, not the printer's.
newtype PrintOptions = PrintOptions
  { sortKeys :: Bool
  }
  deriving (Eq, Show)

-- | Insertion order.
defaultPrintOptions :: PrintOptions
defaultPrintOptions = PrintOptions False

-- | The canonical text of a value, in insertion order.
printEdn :: Value -> Text
printEdn = printEdnWith defaultPrintOptions

-- | The canonical text of a value.
printEdnWith :: PrintOptions -> Value -> Text
printEdnWith options value = top (arranged options value) <> "\n"
  where
    top v = case v of
      EMap (_ : _) -> block 0 v
      _ -> valueAt 0 v

-- | The canonical text of a map whose entries may carry comment lines, each written as a comment
-- above its entry, as the dialect of canon's EDN grammar reads the comment above an entry of the map
-- at the top of a file as that entry's Why. A map with no comments prints as printEdn prints it.
printMapWithComments :: [([Text], Value, Value)] -> Text
printMapWithComments entries
  | null entries = "{}\n"
  | otherwise = T.concat ["{\n", T.concat [T.concat [T.stripEnd ("  ;; " <> c) <> "\n" | c <- comments] <> entryAt 2 k v | (comments, k, v) <- entries], "}\n"]

-- The value with its maps and sets in the order the options ask for.
arranged :: PrintOptions -> Value -> Value
arranged options = go
  where
    go v = case v of
      EList vs -> EList (map go vs)
      EVector vs -> EVector (map go vs)
      ESet vs -> ESet (map go (if sortKeys options then sort vs else vs))
      EMap ps -> EMap [(go k, go x) | (k, x) <- if sortKeys options then sortOn fst ps else ps]
      ETagged tag x -> ETagged tag (go x)
      _ -> v

pad :: Int -> Text
pad n = T.replicate n " "

-- The longest a collection may be and stay on its line.
limit :: Int
limit = 72

-- The text of a value on one line, if it has one that fits: a scalar on one line, or a collection of
-- such scalars within the limit. A collection that holds another is a block, as the owner's example
-- has it, so a map of maps is never one line however short.
inline :: Value -> Maybe Text
inline value = case value of
  EList vs -> collection "(" ")" =<< mapM flat vs
  EVector vs -> collection "[" "]" =<< mapM flat vs
  ESet vs -> collection "#{" "}" =<< mapM flat vs
  EMap ps -> collection "{" "}" =<< mapM (\(k, v) -> (\a b -> a <> " " <> b) <$> flat k <*> flat v) ps
  ETagged tag v -> (\t -> "#" <> tag <> " " <> t) <$> flat v
  _ -> flat value
  where
    collection open close parts =
      let line = open <> T.unwords parts <> close
       in if T.length line <= limit then Just line else Nothing
    flat v
      | isCollection v = Nothing
      | otherwise = let t = scalar v in if T.any (== '\n') t then Nothing else Just t

-- The text of a value whose first line the caller has placed at an indent: inline where it fits,
-- else a literal string, else an Allman block.
valueAt :: Int -> Value -> Text
valueAt indent value = fromMaybe fallback (inline value)
  where
    fallback = if isCollection value then block indent value else scalar value

isCollection :: Value -> Bool
isCollection v = case v of
  EList _ -> True
  EVector _ -> True
  ESet _ -> True
  EMap _ -> True
  ETagged _ _ -> True
  _ -> False

-- A collection that does not fit on a line: its opener, its entries two spaces in, one to a line,
-- and its closer on a line of its own at the indent. The opener is where the caller has put it.
block :: Int -> Value -> Text
block indent value = case value of
  EList vs -> wrapped "(" ")" (map (item . valueAt inner) vs)
  EVector vs -> wrapped "[" "]" (map (item . valueAt inner) vs)
  ESet vs -> wrapped "#{" "}" (map (item . valueAt inner) vs)
  EMap ps -> wrapped "{" "}" [entryAt inner k v | (k, v) <- ps]
  ETagged tag v -> "#" <> tag <> "\n" <> pad indent <> valueAt indent v
  _ -> scalar value
  where
    inner = indent + 2
    item t = pad inner <> t <> "\n"
    wrapped open close parts = T.concat ([open, "\n"] ++ parts ++ [pad indent, close])

-- One entry of a map at an indent, with its line break: the key and the value on one line, or when
-- the value is a collection that does not fit, the key alone and the value's block under it.
entryAt :: Int -> Value -> Value -> Text
entryAt indent k v = case inline v of
  Just t -> pad indent <> keyText <> " " <> t <> "\n"
  Nothing
    | isCollection v -> pad indent <> keyText <> "\n" <> pad indent <> block indent v <> "\n"
    | otherwise -> pad indent <> keyText <> " " <> scalar v <> "\n"
  where
    keyText = valueAt indent k

-- The text of a scalar.
scalar :: Value -> Text
scalar value = case value of
  ENil -> "nil"
  EBool b -> if b then "true" else "false"
  EInt n -> T.pack (show n)
  EBigInt n -> T.pack (show n) <> "N"
  EFloat d -> T.pack (show d)
  EDecimal t -> t <> "M"
  EStr t -> string t
  EChar c -> character c
  ESymbol t -> t
  EKeyword t -> ":" <> t
  _ -> ""

-- A string with a quote and a backslash escaped, and control characters other than a line break
-- written as an escape: the usual letter, or u and four hexadecimal digits.
string :: Text -> Text
string t = "\"" <> T.concatMap escape t <> "\""
  where
    escape c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\n"
      '\t' -> "\\t"
      '\r' -> "\\r"
      _ | isControl c -> unicode c
      _ -> T.singleton c

unicode :: Char -> Text
unicode c = "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) ""))

-- A character as the reader of EDN names it: by name where EDN has one, by code where it is a
-- control character, else a backslash and itself.
character :: Char -> Text
character c = case c of
  '\n' -> "\\newline"
  '\r' -> "\\return"
  ' ' -> "\\space"
  '\t' -> "\\tab"
  _ | isControl c -> unicode c
  _ -> T.pack ['\\', c]
