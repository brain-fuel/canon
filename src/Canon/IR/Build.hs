{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | Building the green tree from a parse recovers what the parser never saw. The lexer skips
-- whitespace and comments and the parser keeps only the tokens it reads, but every token has its
-- offsets, so the bytes between two tokens are known: each gap becomes trivia on the token that
-- follows it, and the rest of the file goes to the end-of-file token. No lexer change is needed,
-- and printing the tree gives the source back whatever the grammar did. ref:DEC-lossless-green-tree
module Canon.IR.Build
  ( UnitSpan (..)
  , BuildOptions (..)
  , Built (..)
  , buildGreen
  , identifierTokenTypes
  , identifierShaped
  , splitTrivia
  ) where

import Canon.Antlr4.Parse (ParseTree (..), errorTokenName, treeTokens)
import Canon.Antlr4.Syntax (EbnfSuffix (..), Grammar (..), LexerAlternative (..), LexerAtom (..), LexerElement (..), LexerRule (..), Mode (..), Name (..), Quantifier (..), Rule (..), Terminal (..))
import Canon.Antlr4.Token (Token (..), defaultChannelName, eofTokenName, isEofToken)
import Canon.IR.Green
import Control.Monad.State.Strict (State, get, put, runState)
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.List (foldl', sortOn)
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Where a unit lies in the source, as character offsets, with the kind and name extraction gave
-- it, so that tagging needs no knowledge of any language. ref:DEC-lossless-green-tree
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
-- where they occur. ref:DEC-ir-hash-encoding
data BuildOptions = BuildOptions
  { buildIsIdentifier :: Name -> Text -> Bool
  , buildUnits :: [UnitSpan]
  , buildComments :: [(Int, Int)]
  , buildHidden :: [Token]
  , buildErrorMessage :: Int -> Text
  }

-- | A tree and the unit spans that matched no node, which are reported rather than hidden because a
-- unit the tree cannot tag is a unit the matcher cannot pair.
data Built = Built
  { builtGreen :: Green
  , builtUntagged :: [UnitSpan]
  }

-- | A leaf as read from the source before it is tied into a tree: its token type, its role, its
-- trivia, the source text it covers, and where its token lay, which is nothing for the end of file
-- and for a hidden token, so that a pragma beside a unit never moves the unit's extent.
--
-- A spec is strict and holds its extent as two integers, with a start of minus one for none, as a
-- builder of a million nodes holds a million of them and a boxed pair of boxed integers in a
-- maybe is nine words. The flag marks a hidden token the parser never read. ref:DEC-parser-memory
data Spec = Spec !Bool !Name !Role [Trivia] !Text !Int !Int

specExtent :: Spec -> Maybe (Int, Int)
specExtent (Spec _ _ _ _ _ s e) = if s < 0 then Nothing else Just (s, e)

specText :: Spec -> Text
specText (Spec _ _ _ _ text _ _) = text

-- | A tree under construction: it still knows where its tokens lie, which tagging needs and the
-- finished green tree must not hold.
--
-- A branch with one child, which is most of them, holds it without a list, as a ParseTree's does:
-- the two forms are the same tree, and RBranch reads and makes either. ref:DEC-event-parser
data Raw
  = RBranchN [Text] !Text !(Maybe Unit) [Raw] !Int !Int
  | RBranch1 [Text] !Text !(Maybe Unit) !Raw !Int !Int
  | RLeaf [Text] !Spec

-- | A branch with its labels, kind, unit, children and extent, whichever form holds it.
pattern RBranch :: [Text] -> Text -> Maybe Unit -> [Raw] -> Int -> Int -> Raw
pattern RBranch ls k u kids s e <- (branchView -> Just (ls, k, u, kids, s, e))
  where
    RBranch ls k u [kid] s e = RBranch1 ls k u kid s e
    RBranch ls k u kids s e = RBranchN ls k u kids s e

{-# COMPLETE RBranch, RLeaf #-}

branchView :: Raw -> Maybe ([Text], Text, Maybe Unit, [Raw], Int, Int)
branchView r = case r of
  RBranchN ls k u kids s e -> Just (ls, k, u, kids, s, e)
  RBranch1 ls k u kid s e -> Just (ls, k, u, [kid], s, e)
  RLeaf {} -> Nothing

-- | Builds the green tree of a parse over its source. Units are tagged where a node's tokens are
-- exactly the unit's; a unit that spans several siblings, as a function's signature and clauses do,
-- is wrapped in a node of kind unit. A tree without an end-of-file token is given one, so that the
-- last bytes of the file always have a leaf to belong to. ref:DEC-lossless-green-tree
buildGreen :: BuildOptions -> Text -> ParseTree -> Built
buildGreen options source tree = hasEof `seq` unitList `seq` extentsKnown `seq` Built (finish (addEof wrapped)) untagged
  where
    -- The units, which are read off the parse tree, and where the tokens lie are asked for before the
    -- tree is walked, so that nothing holds the tree once it has been converted and its nodes are
    -- freed as it goes. ref:DEC-parser-memory
    unitList = let us = buildUnits options in length us `seq` us
    extentsKnown = IntSet.size starts `seq` IntSet.size ends
    tokens = treeTokens tree
    -- Asked first and once, so that the end of the parse tree is not held by a thunk that asks later.
    hasEof = any isEofToken tokens
    merged = mergeHidden (buildHidden options) tokens
    (rest, specs) = readTokens (roleOf options) (0, source) merged
    (rawNodes, leftover) = runState (convert (buildErrorMessage options) tree) specs
    raw = case rawNodes of
      [single] -> single
      many -> branch [] "root" Nothing many
    -- Where units may start and end is read off the text the tokens cover, not off their types: a
    -- layout grammar's virtual tokens can be laid over the whitespace after the last real token.
    (starts, ends) = foldl' extentsOf (IntSet.empty, IntSet.empty) specs
    extentsOf (!ss, !es) spec = case spec of
      Spec False _ _ _ _ s e | s >= 0 -> (IntSet.insert s ss, IntSet.insert e es)
      _ -> (ss, es)
    spans = sortOn (\u -> (unitSpanStart u, negate (unitSpanEnd u))) (mapMaybe (normalise starts ends) unitList)
    (wrapped, untagged) = tag spans (appendLeft raw leftover)
    addEof r
      | hasEof = r
      | otherwise = case r of
          RBranch ls k u kids s e -> RBranch ls k u (kids ++ [eofLeaf]) s e
          RLeaf {} -> branch [] "root" Nothing [r, eofLeaf]
    eofLeaf = RLeaf [] (Spec False eofTokenName Code (splitTrivia (snd rest)) T.empty (-1) (-1))
    finish r = case r of
      RBranch ls k u kids _ _
        | k == nameText errorTokenName -> errorNode [] (T.concat ls) (map finish kids)
        | otherwise -> node ls k u (map finish kids)
      RLeaf ls (Spec _ ty role trivia text _ _) -> leaf ls (nameText ty) text trivia role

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

-- | The role of a token: a hidden token inside a comment range is a comment, any other hidden token
-- with text is a directive, and the rest are names or ordinary code.
roleOf :: BuildOptions -> Token -> Text -> Role
roleOf options t text
  | hidden && T.all isSpace text = Code
  | hidden && any (\(s, e) -> s <= tokenStart t && tokenEnd t <= e) (buildComments options) = Comment
  | hidden = Directive
  | buildIsIdentifier options (tokenType t) text = Identifier
  | otherwise = Code
  where
    hidden = tokenChannel t /= defaultChannelName

-- | Adds the specs the tree did not consume, which are hidden tokens after the last token, before
-- the end of file the builder adds.
appendLeft :: Raw -> [Spec] -> Raw
appendLeft r left = case [RLeaf [] spec | spec <- left, not (T.null (specText spec))] of
  [] -> r
  extras -> case r of
    RBranch ls k u kids s e -> RBranch ls k u (kids ++ extras) s e
    RLeaf {} -> RBranch [] "root" Nothing (r : extras) (-1) (-1)

-- | A token that holds source text and not only whitespace: virtual tokens a layout hook inserts
-- hold none, and the newline and space tokens a layout grammar reads are whitespace wherever the
-- layout puts them, so neither takes part in where a unit starts and ends.
realToken :: Token -> Bool
realToken t = not (isEofToken t) && tokenEnd t > tokenStart t && not (T.all isSpace (tokenText t))

-- | Lays every token over the source, one after another, returning the cursor at the end and a spec
-- for each token. The loop is strict in the cursor and the spec, so no thunk holds the text that
-- is left.
readTokens :: (Token -> Text -> Role) -> (Int, Text) -> [(Bool, Token)] -> ((Int, Text), [Spec])
readTokens roleFor start tokens = go start tokens []
  where
    go !st ts acc = case ts of
      [] -> (st, reverse acc)
      (t : more) -> case readToken roleFor st t of
        (!st', !spec) -> go st' more (spec : acc)

-- | Lays a token over the source: the gap before it becomes its trivia and its own bytes its text.
-- A token that starts before the cursor, or holds nothing, is a virtual token and takes no bytes, so
-- the gap stays for the real token after it. The end-of-file token takes everything that is left.
readToken :: (Token -> Text -> Role) -> (Int, Text) -> (Bool, Token) -> ((Int, Text), Spec)
readToken roleFor (cursor, remaining) (extra, t)
  | isEofToken t = ((cursor + T.length remaining, T.empty), Spec extra ty Code (splitTrivia remaining) T.empty (-1) (-1))
  | tokenStart t >= cursor && tokenEnd t > tokenStart t =
      let (gap, afterGap) = T.splitAt (tokenStart t - cursor) remaining
          (text, afterText) = T.splitAt (tokenEnd t - tokenStart t) afterGap
          hiddenOrSpace = extra || tokenChannel t /= defaultChannelName || T.all isSpace text
          (from, to) = if hiddenOrSpace then (-1, -1) else (tokenStart t, tokenEnd t)
       in ((cursor + T.length gap + T.length text, afterText), Spec extra ty (roleFor t text) (splitTrivia gap) text from to)
  | otherwise = ((cursor, remaining), Spec extra ty Code [] T.empty (-1) (-1))
  where
    ty = tokenType t

-- | Cuts a gap into its leading whitespace, its core and its trailing whitespace.
splitTrivia :: Text -> [Trivia]
splitTrivia gap
  | T.null gap = []
  | T.null core = [Trivia Whitespace gap]
  | otherwise = [Trivia Whitespace leading | not (T.null leading)] ++ [Trivia Skipped core] ++ [Trivia Whitespace trailing | not (T.null trailing)]
  where
    (leading, afterLeading) = T.span isSpace gap
    core = T.dropWhileEnd isSpace afterLeading
    trailing = T.drop (T.length core) afterLeading

-- | Turns a parse tree into a raw tree, consuming one spec per token in source order. An error node
-- of the resilient parse (Canon.Antlr4.Resilient) becomes a raw branch that finish turns into an
-- error node of the green tree, with its message. ref:DEC-resilient-recovery
convert :: (Int -> Text) -> ParseTree -> State [Spec] [Raw]
convert errorMessage = go []
  where
    go labels t = case t of
      Labeled l inner
        | l `elem` commentLabels -> do
            extras <- hiddenBefore
            rest <- go (labels ++ [l]) inner
            pure (extras ++ rest)
        | otherwise -> go (labels ++ [l]) inner
      -- An error node keeps its message in the labels of its raw branch, where finish reads it.
      RuleNode name i kids | name == errorTokenName -> do
        children <- concat <$> mapM (go []) kids
        let !b = branch [errorMessage i] (nameText name) Nothing children
        pure [b]
      RuleNode name _ kids -> do
        children <- concat <$> mapM (go []) kids
        let !b = branch labels (nameText name) Nothing children
        pure [b]
      TokenNode _ -> do
        extras <- hiddenBefore
        specs <- get
        case specs of
          (spec : more) -> put more >> (let !l = RLeaf labels spec in pure $! (if null extras then [l] else extras ++ [l]))
          [] -> error "convert: fewer specs than tokens"
    -- The hidden tokens that stand before the next token of the tree become leaves beside it.
    hiddenBefore = do
      specs <- get
      case specs of
        (spec@(Spec True _ _ _ text _ _) : more) -> do
          put more
          rest <- hiddenBefore
          pure ([RLeaf [] spec | not (T.null text)] ++ rest)
        _ -> pure []

-- | A branch with the extent of its children, the first start and the last end of those that have
-- tokens.
branch :: [Text] -> Text -> Maybe Unit -> [Raw] -> Raw
branch ls k u kids = case [e | kid <- kids, Just e <- [extent kid]] of
  [] -> RBranch ls k u kids (-1) (-1)
  es@((s, _) : _) -> RBranch ls k u kids s (snd (last es))

extent :: Raw -> Maybe (Int, Int)
extent r = case r of
  RBranch _ _ _ _ s e -> if s < 0 then Nothing else Just (s, e)
  RLeaf _ spec -> specExtent spec

-- | Moves a unit's span onto real tokens: a span extraction took may end at a virtual token or
-- start before one, so it starts at the first real token at or after it and ends at the last real
-- token's end at or before it.
normalise :: IntSet.IntSet -> IntSet.IntSet -> UnitSpan -> Maybe UnitSpan
normalise starts ends u = do
  s <- IntSet.lookupGE (unitSpanStart u) starts
  e <- IntSet.lookupLE (unitSpanEnd u) ends
  if s < e then Just u {unitSpanStart = s, unitSpanEnd = e} else Nothing

-- | Tags units onto a raw tree, outermost first. A unit whose span is exactly a node's tokens tags
-- the innermost such node, going down while one child holds the whole span; a unit inside one child goes down into it; a unit over several whole children wraps
-- them, and a unit that cuts across a child's boundary is returned untagged.
tag :: [UnitSpan] -> Raw -> (Raw, [UnitSpan])
tag [] r = (r, [])
tag us r = case r of
  RLeaf _ _
    | (u : _) <- exactly us -> (branch [] "unit" (Just (unitSpanUnit u)) [r], filter (/= u) us)
    | otherwise -> (r, us)
  RBranch ls k existing kids s e ->
    let (own, others) = case existing of
          Nothing | (u : _) <- filter (\v -> not (inOneChild v || listLike)) (exactly us) -> (Just u, filter (/= u) us)
          _ -> (Nothing, us)
     in settle (RBranch ls k (maybe existing (Just . unitSpanUnit) own) kids s e) others
  where
    exactly = filter (\u -> Just (unitSpanStart u, unitSpanEnd u) == extent r)
    -- A unit goes to the innermost node that holds it: while one child holds all of its tokens it
    -- goes down into that child, even when the node's own extent is the same, as it is for a file
    -- that is one unit and the chain of nodes above it.
    --
    -- A node whose children include two nodes of one kind, as a list of declarations does, holds a
    -- sequence and is never a unit itself: a unit over those children is wrapped, so that a
    -- declaration of several nodes, such as a signature and its equations, is the same wrapper
    -- whether it stands alone in a file, where the list's extent is its own, or among others.
    listLike = case r of
      RBranch _ _ _ kids _ _ ->
        let kinds = [k | RBranch _ k _ _ s _ <- kids, s >= 0]
         in length kinds /= length (Set.fromList kinds)
      RLeaf {} -> False
    inOneChild u = case r of
      RBranch _ _ _ kids _ _ -> any (\kid -> maybe False (\(s, e) -> s <= unitSpanStart u && unitSpanEnd u <= e) (extent kid)) kids
      RLeaf {} -> False

-- | Places the units a node does not own into its children, wrapping runs of children where one
-- unit covers several.
settle :: Raw -> [UnitSpan] -> (Raw, [UnitSpan])
settle r us = case r of
  RLeaf _ _ -> (r, us)
  RBranch ls k existing kids s0 e0 -> loop kids us []
    where
      loop ks pending lost = case pending of
        [] -> (RBranch ls k existing ks s0 e0, lost)
        (u : more) -> case overlapping u ks of
          [] -> loop ks more (u : lost)
          [(i, kid)]
            | contains kid u ->
                let inside = u : [v | v <- more, contains kid v]
                    outside = [v | v <- more, not (contains kid v)]
                    (kid', lost') = tag inside kid
                 in loop (replace i kid' ks) outside (lost' ++ lost)
          hits@((i, _) : _)
            | all (\(_, kid) -> insideOf u kid) hits ->
                let j = fst (last hits)
                    run = take (j - i + 1) (drop i ks)
                    inside = [v | v <- more, spanWithin v u]
                    outside = [v | v <- more, not (spanWithin v u)]
                    wrapper = branch [] "unit" (Just (unitSpanUnit u)) run
                    (wrapper', lost') = settle wrapper inside
                 in loop (take i ks ++ [wrapper'] ++ drop (j + 1) ks) outside (lost' ++ lost)
          _ -> loop ks more (u : lost)
      overlapping u ks = [(i, kid) | (i, kid) <- zip [0 :: Int ..] ks, Just (s, e) <- [extent kid], s < unitSpanEnd u, e > unitSpanStart u]
      contains kid u = case extent kid of
        Just (s, e) -> s <= unitSpanStart u && unitSpanEnd u <= e
        Nothing -> False
      insideOf u kid = case extent kid of
        Just (s, e) -> unitSpanStart u <= s && e <= unitSpanEnd u
        Nothing -> True
      spanWithin v u = unitSpanStart u <= unitSpanStart v && unitSpanEnd v <= unitSpanEnd u
      replace i x ks = take i ks ++ [x] ++ drop (i + 1) ks

-- | The token types a grammar treats as names. A lexer rule is a name when it can match
-- unboundedly many strings, which is when its pattern repeats, directly or through a fragment or
-- rule it refers to; keywords, punctuation and other fixed spellings, written as literals or as a
-- fixed run of characters or sets, never repeat. A token is then a name when its type is one of
-- these and its text is shaped like a name (identifierShaped), which tells a name from the strings
-- and numbers that repeat too. ref:DEC-ir-hash-encoding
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
