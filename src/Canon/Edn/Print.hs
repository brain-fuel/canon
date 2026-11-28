-- | The canonical text of an EDN value, which is what a generator writes when a person is to read
-- the file. A map has one entry to a line, a collection of short scalars stays on its line, and
-- anything else has one element to a line, indented two spaces, with the closing bracket on its
-- own line. A string is written as it is read: a line break stands for itself, so prose is a
-- literal multi-line string, and only the quote, the backslash, and the control characters are
-- escaped. The text has no trailing whitespace of its own and ends in one line break.
-- ref:DEC-edn-grammar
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
printEdnWith options value = render options 0 value <> "\n"

-- | The canonical text of a map whose entries may carry comment lines, each written as a comment
-- above its entry, as the dialect of canon's EDN grammar reads the comment above an entry of the map
-- at the top of a file as that entry's Why. A map with no comments prints as printEdn prints it.
printMapWithComments :: [([Text], Value, Value)] -> Text
printMapWithComments entries
  | null entries = "{}\n"
  | otherwise = T.concat ["{\n", T.concat (map entry entries), "}\n"]
  where
    options = defaultPrintOptions
    entry (comments, k, v) = T.concat ([T.stripEnd ("  ;; " <> c) <> "\n" | c <- comments] ++ ["  ", render options 2 k, " ", render options 2 v, "\n"])

-- The text of a value whose first line starts where the caller is; every later line starts with its
-- own indentation, so the caller does not indent it again. The indent is that of the line the value
-- starts on.
render :: PrintOptions -> Int -> Value -> Text
render options indent value = case value of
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
  EList vs -> sequential "(" ")" vs
  EVector vs -> sequential "[" "]" vs
  ESet vs -> sequential "#{" "}" (if sortKeys options then sort vs else vs)
  EMap ps -> mapped (if sortKeys options then sortOnKey ps else ps)
  ETagged tag v -> "#" <> tag <> " " <> render options indent v
  where
    inner = indent + 2
    pad n = T.replicate n " "
    sequential open close vs
      | null vs = open <> close
      | Just line <- short vs = open <> line <> close
      | otherwise = T.concat [open, "\n", T.concat [pad inner <> render options inner v <> "\n" | v <- vs], pad indent, close]
    mapped ps
      | null ps = "{}"
      | otherwise = T.concat ["{\n", T.concat [pad inner <> render options inner k <> " " <> render options inner v <> "\n" | (k, v) <- ps], pad indent, "}"]
    -- The elements of a collection that stay on its line: scalars that fit on one line, within
    -- seventy-two characters of text together with their brackets.
    short vs
      | all scalar vs, T.length line <= 72, not (T.any (== '\n') line) = Just line
      | otherwise = Nothing
      where
        line = T.unwords (map (render options 0) vs)
    sortOnKey = sortOn fst

scalar :: Value -> Bool
scalar v = case v of
  EList _ -> False
  EVector _ -> False
  EMap _ -> False
  ESet _ -> False
  ETagged _ _ -> False
  _ -> True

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
