{-# OPTIONS_GHC -fno-full-laziness #-}
-- | The matcher as the replay harness runs it. The harness holds the units of a commit's changed
-- files as text with a line span, not as green trees, so this module reads each unit's text into a
-- tree of lines, bracket groups and tokens, nests units by their spans, and gives the files to the
-- matcher. The tree is coarser than the green tree, which knows the grammar, so the numbers the
-- harness reports are a floor for what the matcher does on green trees. ref:dec/matcher-node-passes
module Canon.Match.Replay
  ( matcher
  , matcherAt
  , greenMatcherAt
  , greenMatchersAt
  , greenSides
  , greenResultAt
  , withTextIdentity
  , resultMatching
  , rawOfIndexed
  , tagPiece
  , tagRows
  , greenSidesWith
  , collapseHashes
  , rawOfUnits
  , tokenise
  , Token (..)
  ) where

import Canon.Match (Named (..), Result (..), matchForests, matchForestsWith, matchTrees, noPins, pieceArities)
import qualified Canon.Match.Forest as F
import Canon.Match.Gum (Thresholds (..), defaultThresholds)
import Canon.Match.Refactor (Change (..), Direction (..), Step (..), refactorName)
import Canon.Match.Tree
import Canon.Replay.Match (Edge (..), Matcher, Matching (..), Origin (..), Unit (..), emptyMatching, maskName)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (isPrefixOf, isSuffixOf, mapAccumL, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as UV
import Data.Word (Word64)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performMajorGC)
import Data.Text (Text)
import qualified Data.Text as T

-- | The matcher with the owner's thresholds, T of one half and epsilon of five hundredths.
matcher :: Matcher
matcher = matcherAt (thresholdSimilarity defaultThresholds) (thresholdMargin defaultThresholds)

-- | The matcher with chosen thresholds, as the sweep uses it, on trees read from each unit's text.
matcherAt :: Double -> Double -> Matcher
matcherAt t margin olds news = withTextIdentity olds news (matchSides t margin (rawOfUnits olds) (rawOfUnits news))

-- | The matcher on the lossless tree. Each side has the raw tree of every changed file the green
-- tree could be built for, from 'Canon.Match.Tree.rawOfGreen', and the replay's units. A green unit
-- node is tagged with the replay unit of the same kind and name that comes next in the file; a
-- unit the green tree has no node for, such as a file's own unit, or any unit of a file with no
-- tree, is read from its text as 'matcherAt' does. ref:dec/matcher-node-passes
greenMatcherAt :: Double -> Double -> Bool -> [(FilePath, F.Piece)] -> [(FilePath, F.Piece)] -> [(FilePath, F.Unchanged)] -> Matcher
greenMatcherAt t margin collapsing oldTrees newTrees unchanged olds news = head' (greenMatchersAt [(t, margin)] collapsing oldTrees newTrees unchanged olds news)
  where
    head' ms = case ms of
      (m : _) -> m
      [] -> emptyMatching (length olds) (length news)

-- | The same at several thresholds, building the trees and their hashes once, which is where most of
-- the time goes, so that a sweep over thresholds costs little more than one run.
greenMatchersAt :: [(Double, Double)] -> Bool -> [(FilePath, F.Piece)] -> [(FilePath, F.Piece)] -> [(FilePath, F.Unchanged)] -> [Unit] -> [Unit] -> [Matching]
greenMatchersAt points collapsing oldTrees newTrees unchanged olds news = [withTextIdentity olds news (withUnchanged pairs (matchForestsAt t margin names oldForest newForest)) | (t, margin) <- points]
  where
    (oldForest, newForest) = greenForests collapsing oldTrees newTrees unchanged olds news
    (names, pairs) = leftOut unchanged olds news

-- | What the matcher derived for a commit, before it is reduced to a matching: every score, decider
-- and ambiguity, in the indices of the units given. It is what the replay's explain command prints.
greenResultAt :: Double -> Double -> [(FilePath, F.Piece)] -> [(FilePath, F.Piece)] -> [Unit] -> [Unit] -> Result
greenResultAt t margin oldTrees newTrees olds news = matchForests (Thresholds t margin) Map.empty oldForest newForest
  where
    (oldForest, newForest) = greenForests False oldTrees newTrees [] olds news

-- | The pieces the matcher reads for the two sides of a commit, one per file, each unit tagged with
-- its index in the list it came from: the green tree of every file that has one, and the text of the
-- units of the files that have none because they do not parse or are longer than the limit on the
-- size of a tree. There is no limit on how many nodes a commit has, so no file is read from text
-- for being one of many. ref:dec/matcher-node-passes ref:dec/matcher-determinism
greenSides :: [(FilePath, F.Piece)] -> [(FilePath, F.Piece)] -> [Unit] -> [Unit] -> ([(FilePath, F.Piece)], [(FilePath, F.Piece)])
greenSides = greenSidesWith False

-- | The forests of the two sides of a commit built from its pieces. Each side's pieces are read once, in
-- turn, and not held by anything else, so each is collected as its rows are copied. The subtrees that are the same on both
-- sides, and that no other node of the commit that is not collapsed with them has the hash of, are collapsed to a node each,
-- as 'Canon.Match.Forest.collapsePiece' makes them: they are found by reading every piece of the two sides once, keeping the
-- hashes of its large subtrees and nothing else, and are collapsed as the green trees are taken, which are then let go
-- whole, and the text of the units is read a second time, since a piece that was held for the second reading would be what
-- the collapse is for. ref:dec/memory-target
greenForests :: Bool -> [(FilePath, F.Piece)] -> [(FilePath, F.Piece)] -> [(FilePath, F.Unchanged)] -> [Unit] -> [Unit] -> (F.Forest, F.Forest)
greenForests False oldTrees newTrees unchanged olds news = F.fromPieces (sidePieces False skipped oldTrees olds) (sidePieces False skipped newTrees news)
  where
    skipped = Set.fromList (map fst unchanged)
greenForests True oldTrees newTrees unchanged olds news = F.fromPieces (collapsedPieces (stagesOf skipped oldTrees olds)) (collapsedPieces (stagesOf skipped newTrees news))
  where
    skipped = Set.fromList (map fst unchanged)
    -- A file left out has the subtrees it has on both sides, which no collapsed subtree may be the same as.
    censusOfUnchanged = [F.unchangedBig u | (_, u) <- unchanged]
    -- The green trees were collapsed as they were read (Canon.Replay), so the text of the units is what is read twice.
    wanted = collapseHashes F.collapseMinimum censusOfUnchanged (textPieces (stagesOf skipped oldTrees olds)) (textPieces (stagesOf skipped newTrees news))
    textPieces stages = concat [[((p, 1), F.pieceOfRaw False raw) | (p, raw) <- rawOfIndexed units] | Stage _ _ units <- stages]
    collapsedPieces stages = collectOften (concat [[(path, g) | Just g <- [green]] ++ [(p, F.collapsePiece pieceArities wanted (F.pieceOfRaw False raw)) | (p, raw) <- rawOfIndexed units] | Stage path green units <- stages])

-- The pieces of a list, with a major collection asked for as often as two million nodes of the pieces before have been made, since the
-- arrays of a piece that has been copied are large objects that only a major collection frees. ref:dec/data-oriented-tree
collectOften :: [(FilePath, F.Piece)] -> [(FilePath, F.Piece)]
collectOften = go 0
  where
    go _ [] = []
    go sofar ((path, piece) : more) =
      let sofar' = sofar + F.pieceSize piece
          limit = 2000000 :: Int
       in if sofar' `div` limit /= sofar `div` limit
            then unsafePerformIO (performMajorGC >> pure ((path, piece) : go sofar' more))
            else (path, piece) : go sofar' more

-- What is known of one path of a side: its green tree with the units tagged, if it has one, and the units the tree has no node for,
-- which are read from their text.
data Stage = Stage FilePath (Maybe F.Piece) [(Int, Unit)]

-- The stages of a side, in path order.
stagesOf :: Set.Set FilePath -> [(FilePath, F.Piece)] -> [Unit] -> [Stage]
stagesOf skipped greens us = merge (sortOn fst greens) (Map.toAscList byPath)
  where
    -- The units of a file that is left out are numbered with the rest and not read.
    byPath = Map.fromListWith (flip (++)) [(unitPath u, [(i, u)]) | (i, u) <- zip [0 ..] us, Set.notMember (unitPath u) skipped]
    -- The two lists are read in path order together, so that no piece is held for later than its turn.
    -- A tree of a path no unit is in is not used.
    merge gs ps = case (gs, ps) of
      (_, []) -> []
      ([], (pp, group) : more) -> Stage pp Nothing group : merge [] more
      ((gp, piece) : gs', (pp, group) : more) -> case compare gp pp of
        LT -> merge gs' ps
        EQ -> let (tagged, leftover) = tagPiece piece group in Stage gp (Just tagged) leftover : merge gs' more
        GT -> Stage pp Nothing group : merge gs more

-- | The hashes of the subtrees that may be collapsed in the pieces of two sides, which a piece is then given to
-- 'Canon.Match.Forest.collapsePiece' with. A hash qualifies when the old side and the new side have as many nodes of it, each
-- a subtree of a number of nodes or more with no unit in it but possibly itself, and no file left out has a node of it: the
-- nodes of the hash are then all collapsed on both sides, and the exact pass pairs them with each other as it pairs the
-- nodes they stand for, whatever stage of it pairs them, since a collapsed node is asked what the subtree is asked. The
-- hashes the files left out have are given. The pieces are tagged with their file and their place in it and read in that
-- order, each only once, so that none is held. ref:dec/memory-target
collapseHashes :: Int -> [UV.Vector Word64] -> [((FilePath, Int), F.Piece)] -> [((FilePath, Int), F.Piece)] -> UV.Vector Word64
collapseHashes minimum' unchangedEntries olds news = F.collapsibleHashes freeOld freeNew (unchangedEntries ++ otherOld ++ otherNew)
  where
    (freeOld, otherOld) = censusOf minimum' olds
    (freeNew, otherNew) = censusOf minimum' news

-- The hashes of the large subtrees of the pieces of one side, those that may be collapsed and those that may not, one column
-- of each for every piece, read in turn, each piece let go once it has given its columns.
censusOf :: Int -> [((FilePath, Int), F.Piece)] -> ([UV.Vector Word64], [UV.Vector Word64])
censusOf minimum' = go [] []
  where
    go free other pieces = case pieces of
      [] -> (free, other)
      (_, piece) : more ->
        let (f, o) = F.pieceBigHashes minimum' piece
         in UV.length f `seq` UV.length o `seq` go (f : free) (o : other) more

-- | The same, with the address of every unit read from text when asked, which `canon lineage` prints.
greenSidesWith :: Bool -> [(FilePath, F.Piece)] -> [(FilePath, F.Piece)] -> [Unit] -> [Unit] -> ([(FilePath, F.Piece)], [(FilePath, F.Piece)])
greenSidesWith addresses oldTrees newTrees olds news = (sidePieces addresses Set.empty oldTrees olds, sidePieces addresses Set.empty newTrees news)

-- | Pairs the units the trees left unmatched whose text is the same once whitespace is collapsed and
-- each unit's own name is masked, when exactly one old and one new unit have it. The trees of the
-- files of one commit are not all of one kind: a file too large or too slow for the green tree is
-- read from the text of its units, and a unit that moved from such a file into one with a green tree,
-- or the other way round, has two forms that no hash relates. Its text is the same on both sides
-- whatever tree it was read into, so a bulk move between a large file and a new one is still a move.
-- Only units no pass matched, or called ambiguous, are looked at, and only a text that one unit on
-- each side has. ref:dec/matcher-text-identity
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

matchForestsAt :: Double -> Double -> ([Text], [Text]) -> F.Forest -> F.Forest -> Matching
matchForestsAt t margin names oldForest newForest = resultMatching (matchForestsWith (Thresholds t margin) Map.empty noPins names oldForest newForest)

-- | What the derivation reads of the files left out of the forests because their tree is the same on both sides: the plain
-- names of their units, as the old side and the new side have them, which are the same, and the pairs of units that
-- continue, each a unit and the unit at its place on the other side. Every unit of such a file is a row of its tree or of
-- the text piece of the units the tree has no node for, which the forests hold as they hold every file, and each side's rows
-- are tagged as the forests' are, so the unit of a row is paired with the unit of the same row. ref:dec/memory-target
leftOut :: [(FilePath, F.Unchanged)] -> [Unit] -> [Unit] -> (([Text], [Text]), [(Int, Int)])
leftOut unchanged olds news = ((names, names), pairs)
  where
    paths = Set.fromList (map fst unchanged)
    byPath units = Map.fromListWith (flip (++)) [(unitPath u, [(i, u)]) | (i, u) <- zip [0 ..] units, Set.member (unitPath u) paths]
    oldBy = byPath olds
    newBy = byPath news
    side by path u = leftOutSide (F.unchangedRows u) (Map.findWithDefault [] path by)
    sides = [(side oldBy path u, side newBy path u, u) | (path, u) <- unchanged]
    names = concat [map (plainName . snd) (F.unchangedRows u) ++ [plainName n | (_, _, n) <- textOld] | ((_, textOld), _, u) <- sides]
    pairs = concat [[(a, b) | (a, b) <- zip greenOld greenNew, a >= 0, b >= 0] ++ [(a, b) | ((a, _, _), (b, _, _)) <- zip textOld textNew, a >= 0, b >= 0] | ((greenOld, textOld), (greenNew, textNew), _) <- sides]

-- The tags of the rows of a tree's units on one side, and the rows, with their tags, of the text piece of the units
-- no row took, as the forests are made from them.
leftOutSide :: [(Text, Text)] -> [(Int, Unit)] -> ([Int], [(Int, Text, Text)])
leftOutSide rows group = (tags, textRows)
  where
    (tags, leftover) = tagRows [(-1, row) | row <- rows] group
    textRows = [(t, k, n) | (_, raw) <- rawOfIndexed leftover, (t, k, n, _) <- F.pieceUnits (F.pieceOfRaw False raw)]

-- | The units of files left out continue as the unit at their place in the other side's file.
withUnchanged :: [(Int, Int)] -> Matching -> Matching
withUnchanged pairs m
  | null pairs = m
  | otherwise = m {matchContinued = matchContinued m ++ pairs}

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

-- The pieces of one side: for each path, the green tree with its units tagged, and the text of the
-- units it could not tag.
sidePieces :: Bool -> Set.Set FilePath -> [(FilePath, F.Piece)] -> [Unit] -> [(FilePath, F.Piece)]
sidePieces addresses skipped greens us = concat [[(path, g) | Just g <- [green]] ++ [(p, F.pieceOfRaw addresses raw) | (p, raw) <- rawOfIndexed units] | Stage path green units <- stagesOf skipped greens us]

-- | Tags the unit nodes of a green piece, in source order, with the indices of the units of the same
-- kind and name, in source order, and returns the units no node took. A unit node no unit takes is
-- left untagged.
tagPiece :: F.Piece -> [(Int, Unit)] -> (F.Piece, [(Int, Unit)])
tagPiece piece group = (F.retagPiece tags piece, leftover)
  where
    (tags, leftover) = tagRows [(tagBefore, (kind, name)) | (tagBefore, kind, name, _) <- F.pieceUnits piece] group

-- | The tags of the unit rows of a tree, each the row's tag before or the index of the unit of its kind and name that
-- comes next in the file, and the units no row took. 'tagPiece' tags a piece's rows by this, and a file left out of the
-- forests, whose rows are all that is kept of it, is tagged by it as the piece would be.
tagRows :: [(Int, (Text, Text))] -> [(Int, Unit)] -> ([Int], [(Int, Unit)])
tagRows rows group = (tags, [(i, u) | (i, u) <- group, Set.notMember i used])
  where
    ordered = sortOn (\(i, u) -> (fst (unitSpan u), negate (snd (unitSpan u)), i)) group
    queues = Map.fromListWith (flip (++)) [((unitKind u, unitName u), [i]) | (i, u) <- ordered]
    (remaining, tags) = mapAccumL pop queues rows
    pop qs (before, key) = case Map.lookup key qs of
      Just (i : rest) -> (Map.insert key rest qs, i)
      _ -> (qs, before)
    used = Set.fromList [i | (i, _) <- group] `Set.difference` Set.fromList (concat (Map.elems remaining))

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
