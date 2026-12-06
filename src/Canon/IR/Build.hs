{-# LANGUAGE BangPatterns #-}

-- | Building the tree of a file from a parse recovers what the parser never saw. The lexer skips
-- whitespace and comments and the parser keeps only the tokens it reads, but every token has its
-- offsets, so the bytes between two tokens are known: each gap is the trivia of the token that
-- follows it, and the rest of the file goes to the end-of-file token. No lexer change is needed,
-- and printing the tree gives the source back whatever the grammar did. ref:dec/lossless-green-tree
--
-- The tree is built from the parser's events, which already are a flat pre-order stream, and no
-- pointer tree is made on the way. The first pass lays every token over the source, the hidden ones
-- the parser never read among them, into the token arrays. The second walks the events and writes
-- the flat form: a node's kind and where it ends, and a token node for each token. The third finds
-- where the units go, as edits to the flat form: a unit is set on the innermost node that holds
-- exactly its tokens, or a wrapper is made over the run of siblings it covers. Last, the stored
-- form is written from the flat form and the edits, collapsing the chains. ref:dec/data-oriented-tree
module Canon.IR.Build
  ( UnitSpan (..)
  , BuildOptions (..)
  , Built (..)
  , buildGreen
  , identifierTokenTypes
  , identifierShaped
  , splitTrivia
  ) where

import Canon.Antlr4.Parse (EventNode, EventTree, EventView (..), errorTokenName, eventRoot, eventTokenNodes, eventView)
import Canon.Antlr4.Syntax (EbnfSuffix (..), Grammar (..), LexerAlternative (..), LexerAtom (..), LexerElement (..), LexerRule (..), Mode (..), Name (..), Quantifier (..), Rule (..), Terminal (..))
import Canon.Antlr4.Token (Token (..), defaultChannelName, eofTokenName, isEofToken)
import Canon.Antlr4.TokenStream (TokenStream, streamLength, streamTokens)
import Canon.IR.Green (Green, greenOfTree)
import Canon.IR.Layout
import Canon.IR.Tree (commentLabels, fromFlat)
import Control.Monad (when)
import Control.Monad.ST (ST, runST)
import Control.Monad.State.Strict (State, gets, modify', runState)
import Data.Char (isAlpha, isAlphaNum, isSpace)
import qualified Data.IntMap.Strict as IntMap
import Data.Int (Int32)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Internal (Text (..))
import qualified Data.Text.Unsafe as TU
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)

-- | Where a unit lies in the source, as character offsets, with the kind and name extraction gave
-- it, so that tagging needs no knowledge of any language. ref:dec/lossless-green-tree
data UnitSpan = UnitSpan
  { unitSpanUnit :: Unit
  , unitSpanStart :: Int
  , unitSpanEnd :: Int
  }
  deriving (Eq, Show)

-- | What the builder needs beyond the parse: the units extraction found, and how the grammar tells
-- a name from a keyword or a literal.
--
-- A token on the hidden channel is a comment only when the language's comment syntax says so, as
-- the character ranges in buildComments, which come from the scan canon already uses to find
-- comments; any other hidden token, such as a pragma, is meaningful. The parser never reads hidden
-- tokens, so buildHidden lists the meaningful ones the tree lacks, and they are placed as leaves
-- where they occur. ref:dec/ir-hash-encoding
data BuildOptions = BuildOptions
  { buildIsIdentifier :: Name -> Text -> Bool
  , buildUnits :: [UnitSpan]
  , buildComments :: [(Int, Int)]
  , buildHidden :: TokenStream
  , buildErrorMessage :: Int -> Text
  }

-- | A tree and the unit spans that matched no node, which are reported rather than hidden because a
-- unit the tree cannot tag is a unit the matcher cannot pair.
data Built = Built
  { builtGreen :: !Green
  , builtUntagged :: ![UnitSpan]
  }

-- A unit span with what it becomes in the cold table.
type Placed = (UnitSpan, Aux)

-- | Builds the tree of a parse over its source. Units are tagged where a node's tokens are exactly
-- the unit's; a unit that spans several siblings, as a function's signature and clauses do, is
-- wrapped in a node of kind unit. A tree without an end-of-file token is given one, so that the last
-- bytes of the file always have a leaf to belong to. ref:dec/lossless-green-tree
buildGreen :: BuildOptions -> Text -> EventTree -> Built
buildGreen options source et = length lost `seq` Built (greenOfTree (fromFlat flat edits top)) (map fst lost)
  where
    (flat, placed, starts, ends, top) = runST (lay options source et)
    ((_, lost), final) = runState (tag (Ctx flat starts ends) placed top) (TS IntMap.empty IntMap.empty IntMap.empty 0)
    edits = Edits (tsTags final) (tsKids final) (tsWraps final)

-- | The passes that write mutable arrays: the tokens over the source, then the events as the flat
-- form. It returns the flat form, the unit spans moved onto real tokens, each token's extent in
-- characters, and the node the stored tree starts at.
lay :: BuildOptions -> Text -> EventTree -> ST s (Flat, [Placed], U.Vector Int32, U.Vector Int32, H)
lay options source et = do
  -- The units are asked for first, so that what extraction held is freed before the arrays are made.
  let spans0 = buildUnits options
  length spans0 `seq` pure ()
  let visibleCount = length (visibleTokens et)
      hiddenCount = streamLength (buildHidden options)
      tokenCapacity = visibleCount + hiddenCount + 1
  fb <- newFB (countRules et eventRoot + tokenCapacity + 2) tokenCapacity
  hiddenG <- newGrow tokenCapacity
  startG <- newGrow tokenCapacity
  endG <- newGrow tokenCapacity
  readTokens options source fb hiddenG startG endG (mergeHidden (streamTokens (buildHidden options)) (visibleTokens et))
  kept <- sizeGrow startG
  starts <- sliceGrow startG
  ends <- sliceGrow endG
  frame <- openBranch fb rootKindId []
  let nameIds = mapM (intern (fbNames fb))
      -- The hidden tokens before the next token of the tree become leaves beside it.
      takeHidden = do
        p <- nextLeaf fb
        when (p < kept) $ do
          h <- readGrow hiddenG p
          when (h /= 0) (leafNode fb p [] >> takeHidden)
      walk ls node = case eventView et node of
        ViewLabeled l inner -> do
          when (l `elem` commentLabels) takeHidden
          walk (ls ++ [l]) inner
        ViewRule name alternative kids
          | name == errorTokenName -> do
              i <- openError fb (buildErrorMessage options alternative) []
              mapM_ (walk []) kids
              closeNode fb i
          | otherwise -> do
              k <- intern (fbKinds fb) (nameText name)
              lids <- nameIds ls
              i <- openBranch fb k lids
              mapM_ (walk []) kids
              closeNode fb i
        ViewToken _ -> do
          takeHidden
          p <- nextLeaf fb
          lids <- nameIds ls
          leafNode fb p lids
  walk [] eventRoot
  afterWalk <- sizeGrow (fbKind fb)
  single <-
    if afterWalk < 2
      then pure Nothing
      else do
        w <- readGrow (fbKind fb) (frame + 1)
        e <- readGrow (fbEnd fb) (frame + 1)
        pure (if not (isLeafWord w) && fromIntegral e == afterWalk then Just (frame + 1) else Nothing)
  -- Hidden tokens after the last token of the tree, then the end of file, are the last children of
  -- the top node, which is the tree's only top-level node when it has one, else the wrapper.
  let rest = do
        p <- nextLeaf fb
        when (p < kept) (leafNode fb p [] >> rest)
  rest
  total <- sizeGrow (fbKind fb)
  top <- case single of
    Just r -> writeGrow (fbEnd fb) r (fromIntegral total) >> pure (HN r)
    Nothing -> closeNode fb frame >> pure (HN frame)
  let unitKinds = Set.toList (Set.fromList [unitKind (unitSpanUnit u) | u <- buildUnits options])
  kindIds <- Map.fromList <$> mapM (\k -> (,) k <$> intern (fbNames fb) k) unitKinds
  flat <- finishFlat fb source
  let realStarts = U.filter (>= 0) starts
      realEnds = U.filter (>= 0) ends
      placed =
        sortOn (\(u, _) -> (unitSpanStart u, negate (unitSpanEnd u))) $
          mapMaybe (\u -> (\n -> (n, AUnit (kindIds Map.! unitKind (unitSpanUnit u)) (unitName (unitSpanUnit u)))) <$> normalise realStarts realEnds u) (buildUnits options)
  pure (flat, placed, starts, ends, top)

-- The tokens the tree reads, in order. Not shared, so that the list is freed as it is consumed.
visibleTokens :: EventTree -> [Token]
visibleTokens et = map snd (eventTokenNodes et eventRoot)
{-# NOINLINE visibleTokens #-}

-- The number of rule nodes in the events.
countRules :: EventTree -> EventNode -> Int
countRules et = go 0
  where
    go !acc node = case eventView et node of
      ViewLabeled _ inner -> go acc inner
      ViewToken _ -> acc
      ViewRule _ _ kids -> foldl go (acc + 1) kids

-- | Puts the hidden tokens the tree lacks among the tree's tokens by offset, each before the first
-- real token that starts at or after it, so a hidden token takes the place it has in the source.
-- The flag marks a hidden token.
mergeHidden :: [Token] -> [Token] -> [(Bool, Token)]
mergeHidden extras ts = case (extras, ts) of
  ([], _) -> map (False,) ts
  (_, []) -> map (True,) extras
  (e : es, t : more)
    | (realToken t || isEofToken t) && (isEofToken t || tokenStart t >= tokenStart e) -> (True, e) : mergeHidden es ts
    | otherwise -> (False, t) : mergeHidden extras more

-- | A token that holds source text and not only whitespace: virtual tokens a layout hook inserts
-- hold none, and the newline and space tokens a layout grammar reads are whitespace wherever the
-- layout puts them, so neither takes part in where a unit starts and ends.
realToken :: Token -> Bool
realToken t = not (isEofToken t) && tokenEnd t > tokenStart t && not (T.all isSpace (tokenText t))

-- | The role of a token: a hidden token inside a comment range is a comment, any other hidden token
-- with text is a directive, and the rest are names or ordinary code.
roleFor :: BuildOptions -> Token -> Text -> Role
roleFor options t text
  | hidden && T.all isSpace text = Code
  | hidden && any (\(s, e) -> s <= tokenStart t && tokenEnd t <= e) (buildComments options) = Comment
  | hidden && namedComment = Comment
  | hidden = Directive
  | buildIsIdentifier options (tokenType t) text = Identifier
  | otherwise = Code
  where
    hidden = tokenChannel t /= defaultChannelName
    -- A dialect profile declares no comment syntax, so its comments are the hidden tokens its lexer
    -- names as comments (LINE_COMMENT, BLOCK_COMMENT, MultiLineComment). Such a token is a comment
    -- whatever the profile says, so it stays out of the semantic hash of the unit it stands before.
    Name typeName = tokenType t
    namedComment = "comment" `T.isInfixOf` T.toLower typeName

-- Moves a byte cursor on by some characters, returning the new cursor and the characters it passed.
advance :: Bool -> Text -> Int -> Int -> (Int, Int)
advance ascii src b n
  | ascii = let b' = min total (b + n) in (b', b' - b)
  | otherwise = loop b 0
  where
    total = TU.lengthWord8 src
    loop !i !k
      | k >= n || i >= total = (i, k)
      | otherwise = let TU.Iter _ d = TU.iter src i in loop (i + d) (k + 1)

-- | Lays every token over the source, one after another, into the token arrays, with whether the
-- parser read it (a hidden token it did not) and where its text lies in characters, which is
-- nothing for a token that is whitespace, hidden or virtual, so that a pragma beside a unit never
-- moves the unit's extent. A token's gap is its trivia, and it is not written: it is what lies
-- between the end of the token before and the start of the token. A token that starts before the
-- cursor, or holds nothing, is virtual and takes no bytes, so the gap stays for the real token
-- after it. The end-of-file token takes everything that is left, and one is added when the tree
-- has none. A hidden token with no text is left out. ref:dec/lossless-green-tree
readTokens :: BuildOptions -> Text -> FB s -> Grow s Word8 -> Grow s Int32 -> Grow s Int32 -> [(Bool, Token)] -> ST s ()
readTokens options source fb hiddenG startG endG = go 0 0 False
  where
    ascii = T.length source == TU.lengthWord8 source
    total = TU.lengthWord8 source
    sliceOf from to = let Text arr off _ = source in Text arr (off + from) (to - from)
    push extra ty role from len cs ce = do
      tid <- intern (fbTypes fb) (nameText ty)
      _ <- pushToken fb from len tid role Nothing
      _ <- pushGrow hiddenG (if extra then 1 else 0)
      _ <- pushGrow startG cs
      _ <- pushGrow endG ce
      pure ()
    go !cc !cb !seenEof ts = case ts of
      [] -> when (not seenEof) (push False eofTokenName Code total 0 (-1) (-1))
      ((extra, t) : more)
        | isEofToken t -> do
            push extra (tokenType t) Code total 0 (-1) (-1)
            go (cc + (T.length source - cc)) total (seenEof || not extra) more
        | tokenStart t >= cc && tokenEnd t > tokenStart t -> do
            let (b1, g) = advance ascii source cb (tokenStart t - cc)
                (b2, w) = advance ascii source b1 (tokenEnd t - tokenStart t)
                text = sliceOf b1 b2
                hiddenOrSpace = extra || tokenChannel t /= defaultChannelName || T.all isSpace text
                (cs, ce) = if hiddenOrSpace then (-1, -1) else (fromIntegral (tokenStart t), fromIntegral (tokenEnd t))
            when (not (extra && b2 == b1)) (push extra (tokenType t) (roleFor options t text) b1 (b2 - b1) cs ce)
            go (cc + g + w) b2 seenEof more
        | otherwise -> do
            when (not extra) (push extra (tokenType t) Code cb 0 (-1) (-1))
            go cc cb seenEof more

-- | A unit span moved onto real tokens: a span extraction took may end at a virtual token or start
-- before one, so it starts at the first real token at or after it and ends at the last real token's
-- end at or before it.
normalise :: U.Vector Int32 -> U.Vector Int32 -> UnitSpan -> Maybe UnitSpan
normalise starts ends u = do
  s <- firstAtLeast starts (unitSpanStart u)
  e <- lastAtMost ends (unitSpanEnd u)
  if s < e then Just u {unitSpanStart = s, unitSpanEnd = e} else Nothing

-- The first element at or after a value of an ascending vector.
firstAtLeast :: U.Vector Int32 -> Int -> Maybe Int
firstAtLeast v x = let i = lower 0 (U.length v) in if i < U.length v then Just (fromIntegral (U.unsafeIndex v i)) else Nothing
  where
    lower !lo !hi
      | lo >= hi = lo
      | otherwise = let mid = (lo + hi) `div` 2 in if fromIntegral (U.unsafeIndex v mid) < x then lower (mid + 1) hi else lower lo mid

-- The last element at or before a value of an ascending vector.
lastAtMost :: U.Vector Int32 -> Int -> Maybe Int
lastAtMost v x = let i = upper 0 (U.length v) in if i > 0 then Just (fromIntegral (U.unsafeIndex v (i - 1))) else Nothing
  where
    upper !lo !hi
      | lo >= hi = lo
      | otherwise = let mid = (lo + hi) `div` 2 in if fromIntegral (U.unsafeIndex v mid) <= x then upper (mid + 1) hi else upper lo mid

-- What tagging reads: the flat form and where each token's text lies.
data Ctx = Ctx
  { ctxFlat :: !Flat
  , ctxStarts :: !(U.Vector Int32)
  , ctxEnds :: !(U.Vector Int32)
  }

-- What tagging has decided so far.
data TS = TS
  { tsTags :: !(IntMap.IntMap Aux)
  , tsKids :: !(IntMap.IntMap [H])
  , tsWraps :: !(IntMap.IntMap (Aux, [H]))
  , tsNext :: !Int
  }

type M = State TS

kidsOf :: Ctx -> H -> M [H]
kidsOf c h = case h of
  HN i -> gets (fromMaybe (flatKids (ctxFlat c) i) . IntMap.lookup i . tsKids)
  HW w -> gets (maybe [] snd . IntMap.lookup w . tsWraps)

setKids :: Ctx -> H -> [H] -> M ()
setKids c h ks = case h of
  HN i -> when (ks /= flatKids (ctxFlat c) i) (modify' (\s -> s {tsKids = IntMap.insert i ks (tsKids s)}))
  HW w -> modify' (\s -> s {tsWraps = IntMap.adjust (\(a, _) -> (a, ks)) w (tsWraps s)})

wrapper :: Aux -> [H] -> M H
wrapper aux ks = do
  w <- gets tsNext
  modify' (\s -> s {tsNext = w + 1, tsWraps = IntMap.insert w (aux, ks) (tsWraps s)})
  pure (HW w)

isLeafH :: Ctx -> H -> Bool
isLeafH c h = case h of
  HN i -> isLeafAt (ctxFlat c) i
  HW _ -> False

kindOfH :: Ctx -> H -> Int
kindOfH c h = case h of
  HN i -> fromIntegral (U.unsafeIndex (fKind (ctxFlat c)) i)
  HW _ -> fromIntegral unitKindId

hasUnit :: H -> M Bool
hasUnit h = case h of
  HN i -> gets (IntMap.member i . tsTags)
  HW _ -> pure True

-- Where a node's tokens lie in characters: from the start of its first real token to the end of its
-- last. A node with no real token has none.
extentOf :: Ctx -> H -> M (Maybe (Int, Int))
extentOf c h = case h of
  HN i ->
    let fl = ctxFlat c
        lo = fromIntegral (U.unsafeIndex (fLeafLo fl) i) :: Int
        hi = fromIntegral (U.unsafeIndex (fLeafLo fl) (fromIntegral (U.unsafeIndex (fEnd fl) i))) :: Int
        firstReal k = if k >= hi then Nothing else if U.unsafeIndex (ctxStarts c) k >= 0 then Just k else firstReal (k + 1)
        lastReal k = if k < lo then Nothing else if U.unsafeIndex (ctxStarts c) k >= 0 then Just k else lastReal (k - 1)
     in pure $ case (firstReal lo, lastReal (hi - 1)) of
          (Just f, Just l) -> Just (fromIntegral (U.unsafeIndex (ctxStarts c) f), fromIntegral (U.unsafeIndex (ctxEnds c) l))
          _ -> Nothing
  HW _ -> do
    ks <- kidsOf c h
    es <- mapM (extentOf c) ks
    pure $ case [e | Just e <- es] of
      [] -> Nothing
      found@((s, _) : _) -> Just (s, snd (last found))

-- | Tags units onto the flat form, outermost first. A unit whose span is exactly a node's tokens tags
-- the innermost such node, going down while one child holds the whole span; a unit inside one child
-- goes down into it; a unit over several whole children wraps them, and a unit that cuts across a
-- child's boundary is returned untagged.
tag :: Ctx -> [Placed] -> H -> M (H, [Placed])
tag _ [] r = pure (r, [])
tag c us r = do
  ext <- extentOf c r
  let exactly = filter (\(u, _) -> Just (unitSpanStart u, unitSpanEnd u) == ext) us
  if isLeafH c r
    then case exactly of
      (u : _) -> do
        w <- wrapper (snd u) [r]
        pure (w, filter (/= u) us)
      [] -> pure (r, us)
    else do
      existing <- hasUnit r
      kids <- kidsOf c r
      kidExts <- mapM (extentOf c) kids
      -- A node whose children include two nodes of one kind, as a list of declarations does, holds a
      -- sequence and is never a unit itself: a unit over those children is wrapped, so that a
      -- declaration of several nodes, such as a signature and its equations, is the same wrapper
      -- whether it stands alone in a file, where the list's extent is its own, or among others.
      let kinds = [kindOfH c k | (k, Just _) <- zip kids kidExts, not (isLeafH c k)]
          listLike = length kinds /= Set.size (Set.fromList kinds)
          -- A unit goes to the innermost node that holds it: while one child holds all of its tokens it
          -- goes down into that child, even when the node's own extent is the same, as it is for a file
          -- that is one unit and the chain of nodes above it.
          inOneChild (u, _) = any (\e -> maybe False (\(s, t) -> s <= unitSpanStart u && unitSpanEnd u <= t) e) kidExts
          candidates = filter (\v -> not (inOneChild v || listLike)) exactly
      case (existing, candidates) of
        (False, u : _) -> do
          modify' (\s -> s {tsTags = IntMap.insert (nodeOf r) (snd u) (tsTags s)})
          settle c r (filter (/= u) us)
        _ -> settle c r us
  where
    nodeOf h = case h of
      HN i -> i
      HW w -> w

-- | Places the units a node does not own into its children, wrapping runs of children where one
-- unit covers several.
settle :: Ctx -> H -> [Placed] -> M (H, [Placed])
settle c r us
  | isLeafH c r = pure (r, us)
  | otherwise = do
      ks0 <- kidsOf c r
      loop ks0 us []
  where
    loop ks pending lost = case pending of
      [] -> setKids c r ks >> pure (r, lost)
      (v@(u, aux) : more) -> do
        exts <- mapM (extentOf c) ks
        let hits = [(i, kid, e) | (i, kid, Just e@(s, t)) <- zip3 [0 :: Int ..] ks exts, s < unitSpanEnd u, t > unitSpanStart u]
            contains (s, t) x = s <= unitSpanStart x && unitSpanEnd x <= t
            insideOf (s, t) = unitSpanStart u <= s && t <= unitSpanEnd u
            spanWithin x = unitSpanStart u <= unitSpanStart x && unitSpanEnd x <= unitSpanEnd u
        case hits of
          [] -> loop ks more (v : lost)
          [(i, kid, e)]
            | contains e u -> do
                let inside = v : [w | w@(x, _) <- more, contains e x]
                    outside = [w | w@(x, _) <- more, not (contains e x)]
                (kid', lost') <- tag c inside kid
                loop (replace i kid' ks) outside (lost' ++ lost)
          (i, _, _) : _
            | all (\(_, _, e) -> insideOf e) hits -> do
                let (j, _, _) = last hits
                    run = take (j - i + 1) (drop i ks)
                    inside = [w | w@(x, _) <- more, spanWithin x]
                    outside = [w | w@(x, _) <- more, not (spanWithin x)]
                w <- wrapper aux run
                (w', lost') <- settle c w inside
                loop (take i ks ++ [w'] ++ drop (j + 1) ks) outside (lost' ++ lost)
          _ -> loop ks more (v : lost)
    replace i x ks = take i ks ++ [x] ++ drop (i + 1) ks

-- | The token types a grammar treats as names. A lexer rule is a name when it can match
-- unboundedly many strings, which is when its pattern repeats, directly or through a fragment or
-- rule it refers to; keywords, punctuation and other fixed spellings, written as literals or as a
-- fixed run of characters or sets, never repeat. A token is then a name when its type is one of
-- these and its text is shaped like a name (identifierShaped), which tells a name from the strings
-- and numbers that repeat too. ref:dec/ir-hash-encoding
identifierTokenTypes :: Grammar ann -> Set.Set Name
identifierTokenTypes grammar = Set.fromList [lexerRuleName r | r <- lexerRules, not (lexerRuleIsFragment r), unbounded Set.empty r]
  where
    lexerRules = [r | RuleLexer r <- grammarRules grammar] ++ concatMap modeRules (grammarModes grammar)
    byName = Map.fromList [(lexerRuleName r, r) | r <- lexerRules]
    unbounded seen r
      | Set.member (lexerRuleName r) seen = False
      | otherwise = any (alternative (Set.insert (lexerRuleName r) seen)) (lexerRuleAlternatives r)
    alternative seen a = any (element seen) (lexerAlternativeElements a)
    element seen e = case e of
      LexerElementAtom _ atom suffix -> repeats suffix || atomRefs seen atom
      LexerElementBlock _ alts suffix -> repeats suffix || any (alternative seen) alts
      LexerElementAction {} -> False
    repeats suffix = case suffix of
      Just (EbnfSuffix q _) -> q /= Optional
      Nothing -> False
    atomRefs seen atom = case atom of
      LexerAtomTerminal (TerminalToken n _) -> maybe False (unbounded seen) (Map.lookup n byName)
      _ -> False

-- | Whether a token's text is shaped like a name: it starts with a letter or an underscore and
-- continues with letters, digits and the punctuation names commonly hold. This tells a name from a
-- string, a number or an operator among the tokens of a repeating lexer rule.
identifierShaped :: Text -> Bool
identifierShaped text = case T.uncons text of
  Just (c, rest) -> (isAlpha c || c == '_') && T.all (\x -> isAlphaNum x || x `elem` ("_'$?!-" :: String)) rest
  Nothing -> False
