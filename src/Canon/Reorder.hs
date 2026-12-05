{-# LANGUAGE OverloadedStrings #-}
-- | The reorder engine: where a file's lossless tree has a set of siblings its fidelity table
-- declares reorderable, it finds the runs of movable siblings, ranks each run, and writes the run
-- again in the new order. It moves bytes and nothing else, so what a sibling says is untouched:
-- the engine knows the tree and the table, never a language. ref:dec/fmt-reorder
--
-- A sibling is a unit of the run: the sibling with the nodes the table attaches to it, from the
-- comment above it that is its Why to the end of its text. A comment that is separated from the
-- sibling by a blank line is not its Why, and stays where it is with the blank lines. The text
-- between two units, the gap, stays in its place, so that the first gap of a run is still the first
-- and the spacing of the file is the file's own: units are permuted among the slots the run's units
-- stood in. A sibling that does not move ends the run around it (ref:dec/fidelity-tables).
module Canon.Reorder
  ( Item (..)
  , Run (..)
  , Ranker
  , Marks
  , findRuns
  , newspaperRanker
  , applyRuns
  , Separators (..)
  , selectRuns
  , runOrder
  , reorderWith
  , syntaxErrorsMessage
  ) where

import Canon.Fidelity.Types (Items (..), Reorderable (..), Step (..), atText, reorderableNameText, reorderableRule, reorderableWithinText)
import Canon.IR.Green (Green (..), render)
import Canon.IR.Tree (NodeId, Role (..), Tree, Unit (..))
import qualified Canon.IR.Tree as T
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Canon.Blake3 (blake3Hex)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Tx
import qualified Data.Text.Encoding as TE

-- | One unit of a run: where its bytes are, and what a ranker may know of it.
data Item = Item
  { itemStart :: !Int
  -- ^ The byte where the unit starts: its Why comment, or else its own first byte.
  , itemEnd :: !Int
  , itemRealEnd :: !Int
  -- ^ The byte after the last token of the sibling, before a comment that trails it on its line.
  , itemName :: Text
  -- ^ The name of the first unit the sibling holds, empty when it holds none.
  , itemOwn :: Text
  -- ^ The name the rest of the file calls the unit by, which is its name without a qualifier or arity.
  , itemColumn :: !Int
  -- ^ The column of the first token of the sibling, counted in characters.
  , itemFirst :: Text
  -- ^ The text of the first token of the sibling, which names an entry that is not a unit.
  , itemKind :: Text
  , itemText :: Text
  -- ^ The tokens of the sibling outside comments, one space apart, which tells apart siblings that
  -- have no name, as imports have not.
  , itemRefs :: [Text]
  -- ^ The identifiers the sibling mentions outside comments, in the order it mentions them.
  , itemExport :: Maybe Int
  -- ^ The place of the sibling in the exports of the file, when it is exported.
  , itemSemantic :: Text
  -- ^ The semantic hash of the sibling, in hexadecimal.
  }
  deriving (Eq, Show)

-- | A run of units that may be put in any order: the set it belongs to, the byte range it covers, and
-- its units in the order they are written. A run that cannot be reordered safely is held, with why.
data Run = Run
  { runSet :: Text
  , runFrom :: !Int
  , runTo :: !Int
  , runItems :: [Item]
  , runHeld :: Maybe Text
  }
  deriving (Eq, Show)

-- | How a language marks a comment: its line comment, and the opening and closing of its block comment.
type Marks = (Maybe Text, Maybe (Text, Text))

-- | Ranks the units of a run: the indexes of its units in the order they are to be written.
type Ranker = [Item] -> [Int]

-- | The order of a run as the ranker gives it, or its own order when it is held.
runOrder :: Ranker -> Run -> [Int]
runOrder ranker run = case runHeld run of
  Just _ -> [0 .. length (runItems run) - 1]
  Nothing -> ranker (runItems run)

-- What a child of a set is to the formatter.
data Class = Moves | Stays | Attaches
  deriving (Eq, Show)

-- | The runs of every set the table declares, in a tree, given the comment syntax of the language
-- (the opening and closing of a block comment) so that a blank line inside a comment is not taken for
-- one between units. The text is the file's bytes.
findRuns :: Marks -> [Reorderable] -> ByteString -> Green -> [Run]
findRuns marks sets bytes (Green t root) = concat [setRuns marks bytes t root set | set <- sets]

setRuns :: Marks -> ByteString -> Tree s -> NodeId s -> Reorderable -> [Run]
setRuns marks bytes t root set = concatMap runsOf instances
  where
    rule = reorderableRule set
    instances = [n | n <- T.preorder t root, T.kindName (T.kind t n) == rule, withinOk n]
    withinOk n = case reorderableWithinText set of
      Nothing -> True
      Just w -> maybe False (\p -> T.kindName (T.kind t p) == w) (T.parent t n)
    note n = T.isComment t n || commentToken marks t n
    exportsOf = exportPositions note t root
    realStarts = Set.fromList [T.textStart t tok | tok <- realTokens note t root]
    runsOf n =
      let kids = concatMap expand (T.children t n)
          members = attach (zip kids (map classify kids))
       in map mkRun (runsOfMembers members)
    -- A unit that spans several siblings, as the package of a Java file spans its imports, is a node of
    -- its own kind that holds them. When the set does not move it as a whole, its children are the
    -- siblings the set is about.
    expand k
      | isWrapper k && classify k == Stays = concatMap expand (T.children t k)
      | otherwise = [k]
    isWrapper k = T.kindName (T.kind t k) == "unit" && isJust (T.nodeUnit t k)
    classify k
      | T.isToken t k || T.isError t k = Stays
      | null (realTokens note t k) = Attaches
      | any (matchPath t k) (reorderableAttached set) = Attaches
      | otherwise = case reorderableItems set of
          AllItems -> Moves
          Movable ms -> if any (matchPath t k) ms then Moves else Stays
          Fixed fs -> if any (matchPath t k) fs then Stays else Moves
          MovableExcept ms fs -> if any (matchPath t k) ms && not (any (matchPath t k) fs) then Moves else Stays
    -- A child that attaches belongs to the child before it, so the two are one unit; one that has no
    -- child before it stays where it is.
    attach [] = []
    attach ((k, c) : rest) = case c of
      Attaches -> (k, Stays, []) : attach rest
      _ ->
        let (as, after) = span ((== Attaches) . snd) rest
         in (k, c, map fst as) : attach after
    moves (_, c, _) = c == Moves
    runsOfMembers ms = case dropWhile (not . moves) ms of
      [] -> []
      rest -> let (run, after) = span moves rest in [(k, as) | (k, _, as) <- run] : runsOfMembers after
    mkRun members =
      let items = limitEnds (map item members)
          from = maybe 0 itemStart (listToMaybe items)
          to = maybe 0 itemEnd (listToMaybe (reverse items))
          merged = mergeClauses items
       in case merged of
            Left why -> Run (reorderableNameText set) from to items (Just why)
            Right items'
              | length (nubInts (map itemColumn items')) > 1 -> Run (reorderableNameText set) from to items' (Just "its units do not start in one column, so where one stands is a meaning of its layout")
              | otherwise -> Run (reorderableNameText set) from to items' Nothing
    -- An end that was extended over a comment stops where the next unit starts.
    limitEnds is = [if itemEnd a > itemStart b then a {itemEnd = itemRealEnd a} else a | (a, b) <- zip is (drop 1 is)] ++ drop (length is - 1) is
    mergeClauses items
      | not (reorderableClauses set) = Right items
      | otherwise = clauseGroups items
    item (k, as) =
      let lastKid = if null as then k else last as
          reals = concatMap (realTokens note t) (k : as)
          firstReal = maybe (T.textStart t k) (T.textStart t) (listToMaybe reals)
          start = coreStart (snd marks) bytes (fst (T.span t k)) firstReal
          end0 = maybe (snd (T.span t lastKid)) (snd . T.span t) (listToMaybe (reverse reals))
          end = trailingEnd realStarts bytes end0
          unitOf = listToMaybe (T.units t k)
          name = maybe "" (unitName . fst) unitOf
          kindOfUnit = maybe "" (unitKind . fst) unitOf
          own = unitOf >>= \(_, un) -> snd <$> T.ownName t un
          nodes = k : as
          idents = concatMap (identifiers note t) nodes
          toks = map (T.tokenText t) reals
          plain = fromMaybe (plainName name) own
          exported = case exportsOf of
            Just m -> Map.lookup plain m
            Nothing -> if hasVisibility note t plain nodes then Just 0 else Nothing
          semantic = Tx.pack (T.hashHex (T.semanticHash t k))
          column = maybe 0 (snd . T.position t) (listToMaybe reals)
       in Item start end end0 name (if Tx.null name then "" else plain) column (headOr toks) kindOfUnit (Tx.unwords toks) idents exported semantic

nubInts :: [Int] -> [Int]
nubInts = Set.toList . Set.fromList

headOr :: [Text] -> Text
headOr ts = case ts of
  (x : _) -> x
  [] -> ""

-- A set of clauses of the same name is one unit wherever it stands; a name whose clauses are not
-- written together cannot be gathered without moving other units, so the run is held.
clauseGroups :: [Item] -> Either Text [Item]
clauseGroups items = go items Set.empty
  where
    go [] _ = Right []
    go (i : rest) seen
      | Tx.null (itemName i) = (i :) <$> go rest seen
      | otherwise =
          let (same, after) = span (\j -> itemName j == itemName i) rest
              merged = foldl' joinItems i same
           in if Set.member (itemName i) seen
                then Left ("the clauses of " <> itemName i <> " are not written together")
                else (merged :) <$> go after (Set.insert (itemName i) seen)
    joinItems a b =
      a
        { itemEnd = itemEnd b
        , itemRealEnd = itemRealEnd b
        , itemText = itemText a <> " " <> itemText b
        , itemRefs = itemRefs a ++ itemRefs b
        , itemSemantic = itemSemantic a <> itemSemantic b
        }

plainName :: Text -> Text
plainName = Tx.takeWhile (\c -> c `notElem` ("/#" :: String)) . Tx.takeWhileEnd (/= '.')

-- Whether a path of steps reaches a node from a child: the child is the first step, and each next
-- step is a child of the node before it.
matchPath :: Tree s -> NodeId s -> [Step] -> Bool
matchPath t n path = case path of
  [] -> False
  [s] -> matchStep t n s
  (s : rest) -> matchStep t n s && any (\c -> matchPath t c rest) (T.children t n)

matchStep :: Tree s -> NodeId s -> Step -> Bool
matchStep t n s =
  not (T.isToken t n)
    && T.kindName (T.kind t n) == atText (stepRuleAt s)
    && maybe True (\tok -> any (\c -> T.isToken t c && T.tokenText t c == atText tok) (T.children t n)) (stepToken s)
    && maybe True (\path -> any (\c -> matchPath t c path) (T.children t n)) (stepHas s)

-- Whether a token is a comment by how the language writes comments: a language whose profile declares
-- no comment syntax reads its comments as tokens the tree keeps, as it keeps a pragma, so what a
-- token starts with is what tells them apart. A Haskell pragma, {-# ... #-}, is not a comment.
commentToken :: Marks -> Tree s -> NodeId s -> Bool
commentToken (line, block) t n = T.isToken t n && any (`Tx.isPrefixOf` text) openers && not ("{-#" `Tx.isPrefixOf` text)
  where
    text = T.tokenText t n
    openers = maybe [] pure line ++ maybe [] (pure . fst) block

-- The tokens of a node that say something: not a comment, and not blank, which a language that reads
-- its whitespace as tokens, or its layout as virtual ones, has between its declarations.
realTokens :: (NodeId s -> Bool) -> Tree s -> NodeId s -> [NodeId s]
realTokens note t n
  | note n = []
  | T.isToken t n = [n | not (Tx.all isSpace (T.tokenText t n))]
  | otherwise = concatMap (realTokens note t) (T.children t n)

-- The identifiers of a node outside comments, in the order written.
identifiers :: (NodeId s -> Bool) -> Tree s -> NodeId s -> [Text]
identifiers note t n
  | note n = []
  | T.isToken t n = [T.tokenText t n | T.tokenRole t n == Identifier]
  | otherwise = concatMap (identifiers note t) (T.children t n)

-- Whether a unit is marked public in the way most languages do: a visibility word among the tokens
-- before its own name.
hasVisibility :: (NodeId s -> Bool) -> Tree s -> Text -> [NodeId s] -> Bool
hasVisibility note t own nodes = any (`elem` ["pub", "public", "export", "exported"]) (takeWhile (/= own) (map (T.tokenText t) (concatMap (realTokens note t) nodes)))

-- The names a file's grammar labels as exports, with the place each stands at, or none when the
-- grammar labels none (and a visibility word is read instead).
exportPositions :: (NodeId s -> Bool) -> Tree s -> NodeId s -> Maybe (Map.Map Text Int)
exportPositions note t root =
  let labelled = [n | n <- T.preorder t root, any ((== "export") . T.nameText) (T.labels t n)]
      names = mapMaybe (listToMaybe . identifiers note t) labelled
   in if null labelled then Nothing else Just (Map.fromListWith min (zip names [0 ..]))

-- Where a unit's own bytes end: a comment that follows its last token on the same line, before the
-- next token of the file, is the unit's, and goes with it.
trailingEnd :: Set.Set Int -> ByteString -> Int -> Int
trailingEnd starts bytes end = if BS.null (BC.dropWhile (`elem` (" \t\r" :: String)) segment) then end else end + BS.length (BC.dropWhileEnd (`elem` (" \t\r" :: String)) segment)
  where
    toNewline = BS.length (BS.takeWhile (/= 10) (BS.drop end bytes))
    toNext = maybe toNewline (\n -> n - end) (Set.lookupGT end starts)
    segment = BS.take (min toNewline toNext) (BS.drop end bytes)

-- Where a unit's own bytes start, given the start of the gap before its first token and the start of
-- that token. A comment directly above the unit, with no blank line between, is its Why and goes
-- with it; the indentation of its line does not, since it is the indentation of the place the unit
-- stands in. Whatever lies before that, a comment on the line of
-- the sibling before or one set apart by a blank line, stays in the gap.
coreStart :: Maybe (Text, Text) -> ByteString -> Int -> Int -> Int
coreStart block bytes from to = case BS.elemIndex 10 gap of
  Nothing -> to
  Just first ->
    let afterFirst = from + first + 1
        lineStarts = afterFirst : [from + i + 1 | i <- BS.elemIndices 10 gap, from + i + 1 > afterFirst]
        -- the complete lines after the first break, each with whether it is blank and outside a block comment
        marks = classifyLines lineStarts
        blanks = [s | (s, True) <- marks]
     in skipIndent (if null blanks then afterFirst else lastBlankEnd blanks)
  where
    -- The indentation of the unit's first line belongs to the place the unit stands in, not to the unit.
    skipIndent line = min to (line + BS.length (BS.takeWhile (`elem` [32, 9]) (BS.drop line bytes)))
    gap = BS.take (to - from) (BS.drop from bytes)
    lastBlankEnd blanks = nextLine (last blanks)
    nextLine s = case BS.elemIndex 10 (BS.drop s bytes) of
      Just i | s + i + 1 <= to -> s + i + 1
      _ -> to
    openClose = fmap (\(o, c) -> (TE.encodeUtf8 o, TE.encodeUtf8 c)) block
    -- Each line start before the unit's own line, marked blank when the line is whitespace only and is not inside a block comment.
    classifyLines starts = go False (takeWhile (< lastLineStart) starts)
      where
        lastLineStart = case BS.elemIndexEnd 10 gap of
          Just i -> from + i + 1
          Nothing -> to
        go _ [] = []
        go inBlock (s : rest) =
          let lineEnd = fromMaybe to (fmap (\i -> s + i) (BS.elemIndex 10 (BS.drop s bytes)))
              line = BS.take (lineEnd - s) (BS.drop s bytes)
              blank = not inBlock && BC.all (`elem` (" \t\r" :: String)) line
              inBlock' = scan inBlock line
           in (s, blank) : go inBlock' rest
    scan inBlock line = case openClose of
      Nothing -> False
      Just (o, c) -> blockState o c inBlock line
    blockState o c inBlock line
      | inBlock = case BS.breakSubstring c line of
          (_, rest) | BS.null rest -> True
          (_, rest) -> blockState o c False (BS.drop (BS.length c) rest)
      | otherwise = case BS.breakSubstring o line of
          (_, rest) | BS.null rest -> False
          (_, rest) -> blockState o c True (BS.drop (BS.length o) rest)

-- | The runs that are applied in one pass: those whose order changes, skipping any that lies in or
-- over one already chosen, since the bytes of a run that moves carry the runs inside it, which the
-- next pass finds again in their new place.
selectRuns :: Ranker -> [Run] -> [(Run, [Int])]
selectRuns ranker runs = go [] (sortOn (\r -> (runFrom r, negate (runTo r))) runs)
  where
    go chosen [] = reverse chosen
    go chosen (r : rest) =
      let order = runOrder ranker r
          changes = order /= [0 .. length order - 1]
          overlaps = any (\(c, _) -> runFrom r < runTo c && runFrom c < runTo r) chosen
       in if changes && not overlaps then go ((r, order) : chosen) rest else go chosen rest

-- | What is written between the units of a run that was reordered: separators made afresh from the
-- units on either side, as source files have them, or the separators the run had, as a ledger's
-- entries have them, one to a line with no blank line.
data Separators = Tidy | Keep
  deriving (Eq, Show)

-- | The bytes with each run written again in its new order. The separators of a run whose units are
-- all set apart by whitespace and line breaks are written afresh from the units on either side:
-- one line break between two units that each fit on one line, and a blank line where either is more
-- than one line, with the line break the run had, so a reordered block is as tidy as the block that
-- was written, and the same wherever its units stood. A run that is separated by anything else, a
-- comment set apart by a blank line or a unit written on the line of another, keeps the separators
-- where they were. ref:dec/fmt-reorder
applyRuns :: Separators -> ByteString -> [(Run, [Int])] -> ByteString
applyRuns style bytes chosen = BS.concat (go 0 (sortOn (runFrom . fst) chosen))
  where
    go pos [] = [BS.drop pos bytes]
    go pos ((run, order) : rest) =
      let items = runItems run
          pieces = [slice (itemStart i) (itemEnd i) | i <- items]
          gaps = [slice (itemEnd a) (itemStart b) | (a, b) <- zip items (drop 1 items)]
          ordered = [pieces !! i | i <- order]
          indents = [BS.takeWhileEnd (`elem` [32, 9]) g | g <- gaps]
          tidy = style == Tidy && all (\g -> BS.all (`elem` [32, 9, 10, 13]) g && BS.elem 10 g) gaps && length (Set.toList (Set.fromList indents)) <= 1
          nl = if any (BS.isInfixOf "\r\n") gaps then "\r\n" else "\n"
          indent = case indents of
            (i : _) -> i
            [] -> ""
          separator a b = (if BS.elem 10 a || BS.elem 10 b then nl <> nl else nl) <> indent
          gaps' = if tidy then zipWith separator ordered (drop 1 ordered) else gaps
          body = BS.concat (interleave ordered gaps')
       in BS.take (runFrom run - pos) (BS.drop pos bytes) : body : go (runTo run) rest
    slice a b = BS.take (b - a) (BS.drop a bytes)
    interleave (p : ps) (g : gs) = p : g : interleave ps gs
    interleave ps _ = ps

-- | The newspaper order of a run (section 5 of the repository IR, ref:dec/fmt-reorder): the entry point and what it
-- calls, in the order the calls are written; then the exports in the order the file exports them,
-- each with what it calls; then everything else, a unit nothing calls before one something calls, each
-- with what it calls. A unit stands once, where it is first reached, and units that nothing orders are
-- ranked by name, then by the text of the unit, then by its semantic hash, which are the same
-- wherever the unit is written.
newspaperRanker :: Ranker
newspaperRanker items = reverse (snd (foldl' visit (Set.empty, []) (entries ++ exports ++ roots ++ everything)))
  where
    indexed = zip [0 :: Int ..] items
    byName = Map.fromListWith (flip (++)) [(itemOwn i, [n]) | (n, i) <- indexed, not (Tx.null (itemOwn i))]
    calls n = unique [m | r <- itemRefs (items !! n), m <- Map.findWithDefault [] r byName, m /= n]
    callTable = Map.fromList [(n, calls n) | (n, _) <- indexed]
    calledBy = Set.fromList (concat (Map.elems callTable))
    key n = let i = items !! n in (itemName i, itemKind i, itemText i, itemSemantic i, n)
    entries = [n | (n, i) <- indexed, itemOwn i == "main"]
    exported = [(e, n) | (n, i) <- indexed, Just e <- [itemExport i]]
    exportedSet = Set.fromList (map snd exported)
    calledByExport = Set.fromList (concat [Map.findWithDefault [] n callTable | n <- Set.toList exportedSet])
    -- the exports nothing else exported calls come first, each ahead of what it calls
    exports = map snd (sortOn (\(e, n) -> (Set.member n calledByExport, e, key n)) exported)
    roots = sortOn key [n | (n, _) <- indexed, not (Set.member n calledBy)]
    everything = sortOn key (map fst indexed)
    visit (seen, acc) n
      | Set.member n seen = (seen, acc)
      | otherwise = foldl' visit (Set.insert n seen, n : acc) (Map.findWithDefault [] n callTable)
    unique = go Set.empty
      where
        go _ [] = []
        go s (x : xs) = if Set.member x s then go s xs else x : go (Set.insert x s) xs

-- | What a refusal says of a file that does not parse, which the extraction reports where it is.
syntaxErrorsMessage :: Text
syntaxErrorsMessage = "the file has syntax errors"

-- | Writes a file in the order a table and a ranker give: the runs of its sets found in the tree the
-- text parses to, those whose order changes written again, and the text read once more, until a pass
-- changes nothing. Nothing is written that is doubtful: the result is refused unless it parses
-- again with no syntax error, prints back as the bytes it is, holds the same units with the same
-- semantic hashes and the same bytes as the original, and a further pass changes nothing, which is
-- idempotence. A refusal says why and leaves the original as it was. ref:dec/fmt-reorder
reorderWith :: Separators -> Marks -> [Reorderable] -> Ranker -> (Text -> Either Text (Green, Int)) -> Text -> Either Text Text
reorderWith style marks sets ranker parse original = do
  start <- parse original
  if snd start > 0 then Left syntaxErrorsMessage else Right ()
  final <- passes (64 :: Int) original start
  if histogram (TE.encodeUtf8 original) /= histogram (TE.encodeUtf8 final)
    then Left "the reordered file does not hold the same characters"
    else Right final
  where
    passes 0 text (green, _) = Left ("the order does not settle after 64 passes" <> unsettled (selectRuns ranker (findRuns marks sets (TE.encodeUtf8 text) green)))
    passes n text (green, _) = do
      let bytes = TE.encodeUtf8 text
          chosen = selectRuns ranker (findRuns marks sets bytes green)
      if null chosen
        then Right text
        else do
          let text' = TE.decodeUtf8 (applyRuns style bytes chosen)
          next@(after, errors) <- parse text'
          check green (map fst chosen) after errors text'
          passes (n - 1) text' next
    check before runs after errors text'
      | errors > 0 = Left "the reordered file does not parse"
      | render after /= text' = Left "the reordered file does not print back as it is"
      | otherwise = units' marks before runs after
    histogram bs = Map.toList (Map.fromListWith (+) [(w, 1 :: Int) | w <- BS.unpack bs, w `notElem` [32, 9, 10, 13]])

-- The set and the units of the first run that still moves, to say what does not settle.
unsettled :: [(Run, [Int])] -> Text
unsettled chosen = case chosen of
  ((run, order) : _) -> " (the set " <> runSet run <> ": " <> Tx.intercalate ", " [name (runItems run !! i) | i <- order] <> ")"
  [] -> ""
  where
    name i = if Tx.null (itemName i) then Tx.take 20 (itemText i) else itemName i

-- The units of the file after a pass are the units of the file before it. A unit that holds none of
-- the runs that moved keeps its semantic hash; where the language keeps its comments as tokens the
-- semantic hash includes the comment that stands just before a unit, and a comment that stays where
-- it is, as one set apart by a blank line does, is then the next unit's whatever that is, so such a
-- unit is held to the tokens it has, apart from comments, in the order it has them. A unit that holds a
-- run keeps the tokens it has, in any order. No unit is gained or lost.
units' :: Marks -> Green -> [Run] -> Green -> Either Text ()
units' marks (Green tb nb) runs (Green ta na) = case (length unitsBefore == length unitsAfter, missing) of
  (False, _) -> Left ("the reordered file does not hold the same units (" <> Tx.pack (show (length unitsBefore)) <> " before and " <> Tx.pack (show (length unitsAfter)) <> " after" <> countDifference <> ")")
  (_, []) -> Right ()
  (_, (k, n) : _) -> Left ("the reordered file does not hold the same units with the same semantic hashes (" <> k <> " " <> n <> " does not stand in the result as it was)")
  where
    plain = Tx.takeWhile (/= '#')
    namesOf = map (\((k, n, _, _, _), _) -> k <> " " <> n)
    countDifference = case (filter (`notElem` map (\(k, n, _, _, _) -> k <> " " <> n) unitsAfter) (namesOf unitsBefore), filter (`notElem` namesOf unitsBefore) (map (\(k, n, _, _, _) -> k <> " " <> n) unitsAfter)) of
      (gone : _, _) -> "; " <> gone <> " is gone"
      (_, new : _) -> "; " <> new <> " is new"
      _ -> ""
    note t n = T.isComment t n || commentToken marks t n
    tokensOf t m = [T.tokenText t tok | tok <- realTokens (note t) t m]
    digest = Tx.pack . blake3Hex . TE.encodeUtf8 . Tx.intercalate "\0"
    describe t (u, m) = (unitKind u, plain (unitName u), Tx.pack (T.hashHex (T.semanticHash t m)), digest (tokensOf t m), digest (sort (tokensOf t m)))
    holdsRun t m = let (a, b) = T.span t m in any (\r -> a <= runFrom r && runTo r <= b) runs
    unitsBefore = [(describe tb x, holdsRun tb (snd x)) | x <- T.units tb nb]
    unitsAfter = map (describe ta) (T.units ta na)
    -- each unit before takes a unit after that is the same, the exact hash first
    missing = go [(d, c) | (d, c) <- unitsBefore] unitsAfter
    go [] _ = []
    go (((k, n, h, o, m), container) : rest) afters =
      let exact (k', n', h', _, _) = not container && (k', n', h') == (k, n, h)
          ordered (k', n', _, o', _) = not container && (k', n') == (k, n) && o' == o
          multiset (k', n', _, _, m') = container && (k', n') == (k, n) && m' == m
          pick f = case break f afters of
            (_, []) -> Nothing
            (pre, _ : post) -> Just (pre ++ post)
       in case pick exact of
            Just left -> go rest left
            Nothing -> case pick ordered of
              Just left -> go rest left
              Nothing -> case pick multiset of
                Just left -> go rest left
                Nothing -> (k, n) : go rest afters
