-- | The matcher as the replay harness runs it. The harness holds the units of a commit's changed
-- files as text with a line span, not as green trees, so this module reads each unit's text into a
-- tree of lines, bracket groups and tokens, nests units by their spans, and gives the files to the
-- matcher. The tree is coarser than the green tree, which knows the grammar, so the numbers the
-- harness reports are a floor for what the matcher does on green trees. ref:DEC-matcher-node-passes
module Canon.Match.Replay
  ( matcher
  , matcherAt
  , greenMatcherAt
  , greenMatchersAt
  , greenSides
  , nodeBudget
  , greenResultAt
  , withTextIdentity
  , resultMatching
  , rawOfIndexed
  , tagGreen
  , rawOfUnits
  , tokenise
  , Token (..)
  ) where

import Canon.Match (Named (..), Result (..), matchForests, matchTrees)
import qualified Canon.Match.Forest as F
import Canon.Match.Gum (Thresholds (..), defaultThresholds)
import Canon.Match.Refactor (Change (..), Direction (..), Step (..), refactorName)
import Canon.Match.Tree
import Canon.Replay.Match (Edge (..), Matcher, Matching (..), Origin (..), Unit (..), emptyMatching, maskName)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | The matcher with the owner's thresholds, T of one half and epsilon of five hundredths.
matcher :: Matcher
matcher = matcherAt (thresholdSimilarity defaultThresholds) (thresholdMargin defaultThresholds)

-- | The matcher with chosen thresholds, as the sweep uses it, on trees read from each unit's text.
matcherAt :: Double -> Double -> Matcher
matcherAt t margin olds news = withTextIdentity olds news (matchSides t margin (rawOfUnits olds) (rawOfUnits news))

-- | The most nodes, in the old and new trees of a commit together, that the green trees are used for.
-- It is a size, so what a commit is read from never depends on time or on the machine. It is the
-- largest round number at which the replay report stays under 2 GB of resident memory with a margin:
-- at 4,100,000 the largest held-out commit (7.2 million nodes) exhausts the report's heap of 1,700 MB.
-- ref:DEC-matcher-determinism
nodeBudget :: Int
nodeBudget = 3500000

-- | The matcher on the lossless tree. Each side has the raw tree of every changed file the green
-- tree could be built for, from 'Canon.Match.Tree.rawOfGreen', and the replay's units. A green unit
-- node is tagged with the replay unit of the same kind and name that comes next in the file; a
-- unit the green tree has no node for, such as a file's own unit, or any unit of a file with no
-- tree, is read from its text as 'matcherAt' does. ref:DEC-matcher-node-passes
greenMatcherAt :: Double -> Double -> [(FilePath, Raw)] -> [(FilePath, Raw)] -> Matcher
greenMatcherAt t margin oldTrees newTrees olds news = head' (greenMatchersAt [(t, margin)] oldTrees newTrees olds news)
  where
    head' ms = case ms of
      (m : _) -> m
      [] -> emptyMatching (length olds) (length news)

-- | The same at several thresholds, building the trees and their hashes once, which is where most of
-- the time goes, so that a sweep over thresholds costs little more than one run.
greenMatchersAt :: [(Double, Double)] -> [(FilePath, Raw)] -> [(FilePath, Raw)] -> [Unit] -> [Unit] -> [Matching]
greenMatchersAt points oldTrees newTrees olds news = [withTextIdentity olds news (matchForestsAt t margin oldForest newForest) | (t, margin) <- points]
  where
    (oldRaws, newRaws) = greenSides oldTrees newTrees olds news
    (oldForest, newForest) = F.fromRaws oldRaws newRaws

-- | What the matcher derived for a commit, before it is reduced to a matching: every score, decider
-- and ambiguity, in the indices of the units given. It is what the replay's explain command prints.
greenResultAt :: Double -> Double -> [(FilePath, Raw)] -> [(FilePath, Raw)] -> [Unit] -> [Unit] -> Result
greenResultAt t margin oldTrees newTrees olds news = matchTrees (Thresholds t margin) Map.empty oldRaws newRaws
  where
    (oldRaws, newRaws) = greenSides oldTrees newTrees olds news

-- | The raw trees the matcher reads for the two sides of a commit, one per path, each unit tagged
-- with its index in the list it came from. The files are taken in path order, the same ones on both
-- sides so that a move still matches, until the two sides together reach the budget of nodes; the
-- green tree of each is used, and the text of the units of every file after them, and of every file
-- that has no tree because it does not parse or is longer than the limit on the size of a tree.
-- ref:DEC-matcher-node-passes ref:DEC-matcher-determinism
greenSides :: [(FilePath, Raw)] -> [(FilePath, Raw)] -> [Unit] -> [Unit] -> ([(FilePath, Raw)], [(FilePath, Raw)])
greenSides oldTrees newTrees olds news = (side oldTrees olds, side newTrees news)
  where
    side greens us = sideRaws [g | g@(path, _) <- greens, Set.member path kept] us
    sizes = Map.fromListWith (+) [(path, rawSize raw) | (path, raw) <- oldTrees ++ newTrees]
    kept = Set.fromList (takeWhileTotal nodeBudget (Map.toList sizes))
    takeWhileTotal budget entries = case entries of
      ((path, size) : rest) | size <= budget -> path : takeWhileTotal (budget - size) rest
      _ -> []

-- | Pairs the units the trees left unmatched whose text is the same once whitespace is collapsed and
-- each unit's own name is masked, when exactly one old and one new unit have it. The trees of the
-- files of one commit are not all of one kind: a file too large or too slow for the green tree is
-- read from the text of its units, and a unit that moved from such a file into one with a green tree,
-- or the other way round, has two forms that no hash relates. Its text is the same on both sides
-- whatever tree it was read into, so a bulk move between a large file and a new one is still a move.
-- Only units no pass matched, or called ambiguous, are looked at, and only a text that one unit on
-- each side has. ref:DEC-matcher-text-identity
withTextIdentity :: [Unit] -> [Unit] -> Matching -> Matching
withTextIdentity olds news m
  | null pairs = m
  | otherwise =
      m
        { matchContinued = matchContinued m ++ [(o, n) | (o, n, _) <- pairs]
        , matchEnded = [o | o <- matchEnded m, Set.notMember o pairedOld]
        , matchNew = [n | n <- matchNew m, Set.notMember n pairedNew]
        , matchNames = matchNames m ++ [triple | triple@(_, _, name) <- pairs, not (T.null name)]
        }
  where
    oldAt = Map.fromList (zip [0 ..] olds)
    newAt = Map.fromList (zip [0 ..] news)
    formOf u = (unitKind u, T.unwords (T.words (maskName (unitName u) (unitText u))))
    index units ids = Map.fromListWith (++) [(formOf u, [i]) | i <- ids, Just u <- [Map.lookup i units]]
    oldForms = index oldAt (matchEnded m)
    newForms = index newAt (matchNew m)
    pairs =
      [ (o, n, refactorName Map.empty (unitKind u) Neutral (Change (unitName u /= unitName v) (unitPath u /= unitPath v)) [Rehome | unitPath u /= unitPath v])
      | (form, [o]) <- Map.toList oldForms
      , not (T.null (snd form))
      , Just [n] <- [Map.lookup form newForms]
      , Just u <- [Map.lookup o oldAt]
      , Just v <- [Map.lookup n newAt]
      ]
    pairedOld = Set.fromList [o | (o, _, _) <- pairs]
    pairedNew = Set.fromList [n | (_, n, _) <- pairs]

matchSides :: Double -> Double -> [(FilePath, Raw)] -> [(FilePath, Raw)] -> Matching
matchSides t margin oldRaws newRaws = resultMatching (matchTrees (Thresholds t margin) Map.empty oldRaws newRaws)

matchForestsAt :: Double -> Double -> F.Forest -> F.Forest -> Matching
matchForestsAt t margin oldForest newForest = resultMatching (matchForests (Thresholds t margin) Map.empty oldForest newForest)

-- | A result as the replay harness's matching: asserted edges carry that origin and derived ones
-- theirs.
resultMatching :: Result -> Matching
resultMatching result = Matching continued ended fresh ambiguous edges names
  where
    continued = resContinued result
    ended = resEnded result
    fresh = resNew result
    ambiguous = resAmbiguous result
    edges = [Edge (namedFrom e) (namedTo e) (namedName e) Derived | e <- resEdges result] ++ [Edge (namedFrom e) (namedTo e) (namedName e) Asserted | e <- resPinnedEdges result]
    names = [(namedFrom e, namedTo e, namedName e) | e <- resNamed result]

-- The raw trees of one side: for each path, the green tree with its units tagged, and the text of the
-- units it could not tag.
sideRaws :: [(FilePath, Raw)] -> [Unit] -> [(FilePath, Raw)]
sideRaws greens us = concatMap part (Map.toList byPath)
  where
    byPath = Map.fromListWith (flip (++)) [(unitPath u, [(i, u)]) | (i, u) <- zip [0 ..] us]
    greenOf = Map.fromList greens
    part (path, group) = case Map.lookup path greenOf of
      Nothing -> rawOfIndexed group
      Just raw ->
        let (tagged, leftover) = tagGreen raw group
         in (path, maskOwnNames tagged) : rawOfIndexed leftover

-- | Tags the unit nodes of a green raw tree, in source order, with the indices of the units of the
-- same kind and name, in source order, and returns the units no node took.
tagGreen :: Raw -> [(Int, Unit)] -> (Raw, [(Int, Unit)])
tagGreen raw group = (tagged, [(i, u) | (i, u) <- group, not (Set.member i used)])
  where
    ordered = sortOn (\(i, u) -> (fst (unitSpan u), negate (snd (unitSpan u)), i)) group
    queues = Map.fromListWith (flip (++)) [((unitKind u, unitName u), [i]) | (i, u) <- ordered]
    (tagged, remaining) = walk raw queues
    used = Set.fromList [i | (i, _) <- group] `Set.difference` Set.fromList (concat (Map.elems remaining))
    walk r qs =
      let (r', qs') = case rawUnit r of
            Just key | Just (i : rest) <- Map.lookup key qs -> (r {rawTag = i}, Map.insert key rest qs)
            _ -> (r, qs)
       in case rawKids r' of
            [] -> (r', qs')
            ks -> let (reversedKids, qs'') = foldl' walkKid ([], qs') ks in (r' {rawKids = reverse reversedKids}, qs'')
    -- Each child is tagged as soon as it is reached, so that no node of a large tree waits as a thunk.
    walkKid (acc, q) k = case walk k q of
      (k', q') -> k' `seq` q' `seq` (k' : acc, q')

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
    -- A nested unit is placed where its first line stands. One that no line starts, which a span that
    -- starts on a blank line or shares its start with a sibling would give, is placed beside the
    -- others rather than dropped, so that every unit is in the tree.
    items [] ks = [ItemUnit 0 (rawOfNested k) | k <- ks]
    items ((n, l) : rest) ks = case span (\(Nested _ k _) -> fst (unitSpan k) < n) ks of
      (stale, ks') ->
        [ItemUnit 0 (rawOfNested k) | k <- stale] ++ case ks' of
          (Nested j k sub : more) | fst (unitSpan k) == n -> ItemUnit (indentOf l) (rawOfNested (Nested j k sub)) : items (dropWhile ((<= snd (unitSpan k)) . fst) rest) more
          _ -> case tokenise path l of
            [] -> items rest ks'
            toks -> ItemLine (indentOf l) toks : items rest ks'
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
rawOfUnits = rawOfIndexed . zip [0 ..]

-- | The same for units that already have the indices they are to be tagged with.
rawOfIndexed :: [(Int, Unit)] -> [(FilePath, Raw)]
rawOfIndexed us =
  [ (path, maskOwnNames (branchRaw "file" (map rawOfNested (nestUnits group))))
  | (path, group) <- Map.toList byPath
  ]
  where
    byPath = Map.fromListWith (flip (++)) [(unitPath u, [(i, u)]) | (i, u) <- us]
