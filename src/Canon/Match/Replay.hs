-- | The matcher as the replay harness runs it. The harness holds the units of a commit's changed
-- files as text with a line span, not as green trees, so this module reads each unit's text into a
-- tree of lines, bracket groups and tokens, nests units by their spans, and gives the files to the
-- matcher. The tree is coarser than the green tree, which knows the grammar, so the numbers the
-- harness reports are a floor for what the matcher does on green trees. ref:DEC-matcher-node-passes
module Canon.Match.Replay
  ( matcher
  , matcherAt
  , rawOfUnits
  , tokenise
  , Token (..)
  ) where

import Canon.Match (Named (..), Result (..), matchTrees)
import Canon.Match.Gum (Thresholds (..), defaultThresholds)
import Canon.Match.Tree
import Canon.Replay.Match (Edge (..), Matcher, Matching (..), Origin (..), Unit (..))
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | The matcher with the owner's thresholds, T of one half and epsilon of five hundredths.
matcher :: Matcher
matcher = matcherAt (thresholdSimilarity defaultThresholds) (thresholdMargin defaultThresholds)

-- | The matcher with chosen thresholds, as the sweep uses it.
matcherAt :: Double -> Double -> Matcher
matcherAt t margin olds news = Matching continued ended fresh ambiguous edges
  where
    result = matchTrees (Thresholds t margin) Map.empty (trees olds) (trees news)
    trees us = [(path, treeOfRaw raw) | (path, raw) <- rawOfUnits us]
    continued = resContinued result
    ended = resEnded result
    fresh = resNew result
    ambiguous = resAmbiguous result
    edges = [Edge (namedFrom e) (namedTo e) (namedName e) Derived | e <- resEdges result]

-- | A token of source text: its kind, one of id, num, str, sym, open, close and punct, and its text.
data Token = Token Text Text
  deriving (Eq, Show)

-- The comment syntax of a path's language, by its extension: line comments start with this.
commentStart :: FilePath -> String
commentStart path
  | any (`isSuffixOf` path) [".hs", ".lawspec", ".sql", ".lua", ".elm", ".idr"] = "--"
  | any (`isSuffixOf` path) [".md", ".markdown"] = ""
  | any (`isSuffixOf` path) [".yaml", ".yml", ".py", ".sh", ".toml", ".rb", ".ex", ".exs", ".mk", ".hcl", "Makefile"] = "#"
  | otherwise = "//"

-- | Reads source text into tokens, dropping comments by the path's comment syntax, so a comment
-- never changes what a unit is. Strings and numbers are one token each, a run of symbol characters
-- is one token, and brackets are tokens of their own kind.
tokenise :: FilePath -> Text -> [Token]
tokenise path = go . T.unpack
  where
    marker = commentStart path
    go s = case s of
      [] -> []
      (c : rest)
        | isSpace c -> go rest
        | not (null marker), marker `isPrefixOf` s, commentHere -> go (dropWhile (/= '\n') s)
        | "/*" `isPrefixOf` s, marker == "//" -> go (afterBlock (drop 2 s))
        | c == '"' -> let (body, after) = string rest in Token "str" (T.pack body) : go after
        | isDigit c -> let (body, after) = span numberChar s in Token "num" (T.pack body) : go after
        | isAlpha c || c == '_' -> let (body, after) = span wordChar s in Token "id" (T.pack body) : go after
        | c `elem` ("([{" :: String) -> Token "open" (T.singleton c) : go rest
        | c `elem` (")]}" :: String) -> Token "close" (T.singleton c) : go rest
        | symbolChar c -> let (body, after) = span symbolChar s in Token "sym" (T.pack body) : go after
        | otherwise -> Token "punct" (T.singleton c) : go rest
        where
          commentHere = case marker of
            "--" -> not (any symbolChar (take 1 (drop 2 s)))
            _ -> True
    wordChar c = isAlphaNum c || c == '_' || c == '\''
    numberChar c = isAlphaNum c || c == '_' || c == '.'
    symbolChar c = c `elem` ("!#$%&*+/<=>?@\\^|-~:" :: String)
    string s = case s of
      ('\\' : c : rest) -> let (b, a) = string rest in ('\\' : c : b, a)
      ('"' : rest) -> ([], rest)
      ('\n' : _) -> ([], s)
      (c : rest) -> let (b, a) = string rest in (c : b, a)
      [] -> ([], [])
    afterBlock s = case s of
      ('*' : '/' : rest) -> rest
      (_ : rest) -> afterBlock rest
      [] -> []

-- Groups a flat token list into leaves and bracket groups. A bracket that is never closed, or a
-- close with no open, stays a leaf.
treeOfTokens :: [Token] -> [Raw]
treeOfTokens toks = case sequenceOf toks of
  (raws, []) -> raws
  (raws, close : rest) -> raws ++ [leafOf close] ++ treeOfTokens rest
  where
    leafOf (Token kind text) = leafRaw kind text (kind == "id")
    sequenceOf ts = case ts of
      [] -> ([], [])
      (Token "close" _ : _) -> ([], ts)
      (open@(Token "open" _) : rest) ->
        let (inner, after) = sequenceOf rest
         in case after of
              (close@(Token "close" _) : after') ->
                let (more, remaining) = sequenceOf after'
                 in (branchRaw "group" ([leafOf open] ++ inner ++ [leafOf close]) : more, remaining)
              _ -> let (more, remaining) = sequenceOf after in (leafOf open : inner ++ more, remaining)
      (t : rest) -> let (more, remaining) = sequenceOf rest in (leafOf t : more, remaining)

data Item = ItemLine Int [Token] | ItemUnit Int Raw

itemIndent :: Item -> Int
itemIndent (ItemLine n _) = n
itemIndent (ItemUnit n _) = n

-- Lines indented deeper than a line, up to the next line that is not, are its children.
nestItems :: [Item] -> [Raw]
nestItems items = case items of
  [] -> []
  (ItemUnit _ raw : rest) -> raw : nestItems rest
  (ItemLine n toks : rest) ->
    let (deeper, others) = span (\x -> itemIndent x > n) rest
     in branchRaw "line" (treeOfTokens toks ++ nestItems deeper) : nestItems others

data Nested = Nested Int Unit [Nested]

-- Units nested by their spans: one holds the next when it covers it and is not the same span.
nestUnits :: [(Int, Unit)] -> [Nested]
nestUnits us = case sortOn (\(i, u) -> (fst (unitSpan u), negate (snd (unitSpan u)), unitKind u, unitName u, i)) us of
  [] -> []
  sorted -> build sorted
  where
    build [] = []
    build ((i, u) : rest) =
      let (inside, outside) = span (\(_, v) -> covers u v) rest
       in Nested i u (build inside) : build outside
    covers u v = fst (unitSpan u) <= fst (unitSpan v) && snd (unitSpan v) <= snd (unitSpan u) && unitSpan u /= unitSpan v

rawOfNested :: Nested -> Raw
rawOfNested (Nested i u kids) = (branchRaw "unit" body) {rawUnit = Just (unitKind u, unitName u), rawTag = i}
  where
    path = unitPath u
    from = fst (unitSpan u)
    ls = zip [from ..] (T.lines (unitText u))
    body = nestItems (masked (items ls (sortOn (\(Nested _ k _) -> fst (unitSpan' k)) kids)))
    unitSpan' = unitSpan
    items [] _ = []
    items ((n, l) : rest) ks = case ks of
      (Nested j k sub : more) | fst (unitSpan k) == n -> ItemUnit (indentOf l) (rawOfNested (Nested j k sub)) : items (dropWhile ((<= snd (unitSpan k)) . fst) rest) more
      _ -> case tokenise path l of
        [] -> items rest ks
        toks -> ItemLine (indentOf l) toks : items rest ks
    -- The unit's own name is one token of its first line, or several as a section title is: those
    -- tokens are replaced by a marker, as a unit's own name is in the green tree's semantic form.
    masked is = case is of
      (ItemLine n toks : rest) -> ItemLine n (maskName' toks) : rest
      _ -> is
    maskName' toks = case tokenise path (unitName u) of
      [] -> toks
      name -> replaceRun name toks
    replaceRun name toks = case toks of
      [] -> []
      _ | name `isPrefixOf'` toks -> Token "self" T.empty : drop (length name) toks
      (t : rest) -> t : replaceRun name rest
    isPrefixOf' a b = take (length a) b == a
    indentOf l = T.foldl' (\a c -> a + (if c == '\t' then 4 else 1)) 0 (T.takeWhile (\c -> c == ' ' || c == '\t') l)

-- | The raw trees of the files that a list of units lie in, one per path, each unit tagged with its
-- index in the list, so a result can name the units it was given. The first line's own name is masked.
rawOfUnits :: [Unit] -> [(FilePath, Raw)]
rawOfUnits us =
  [ (path, maskOwnNames (branchRaw "file" (map rawOfNested (nestUnits group))))
  | (path, group) <- Map.toList byPath
  ]
  where
    byPath = Map.fromListWith (flip (++)) [(unitPath u, [(i, u)]) | (i, u) <- zip [0 ..] us]
