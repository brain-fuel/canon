-- | A parse that survives syntax errors, after matklad's resilient LL parsing: where the grammar
-- cannot read a file, the tokens it cannot read are wrapped in an error node and the parse goes on
-- after them, so a broken file still has a tree, every error has a place and a statement of what the
-- grammar expected there, and the tree holds every token, so the file's bytes are all in it.
--
-- The interpreter is a memoising recognizer rather than a hand-written descent, so the recovery is
-- made with the recognizer as the judge. When a parse fails at a token, a diagnosis names the rules
-- that had started there, from the innermost out, and the tokens that may follow each of them (its
-- follow set, which is what a recovery set is). A repair puts an error token in place of a span
-- of tokens, from where an active rule started to a token that may follow it, or in place of nothing
-- at the failing token, which is how a missing token or construct is read; the error token is
-- accepted wherever the grammar takes one terminal or rule. The smallest repair after which the
-- parse gets well beyond the failure is kept, and the parse goes on from it, so every repair moves
-- the failure forward by tokens and the loop ends: a repair always consumes the failing token or
-- reads past it. A file no repair reads becomes one error node. ref:dec/resilient-recovery
module Canon.Antlr4.Resilient
  ( SyntaxError (..)
  , parseResilient
  , renderSyntaxError
  ) where

import Canon.Antlr4.Parse
import Canon.Antlr4.Syntax (Grammar, Name (..), Position (..))
import Canon.Antlr4.Token
import Data.Char (isSpace)
import Data.List (nub, partition, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.IntMap.Strict as IntMap
import Data.Text (Text)
import qualified Data.Text as T

-- | One syntax error: where the parse failed and what it found and expected there, and the
-- tokens its repair skipped, with the span of source they cover.
data SyntaxError = SyntaxError
  { syntaxPosition :: Position
  , syntaxFound :: Maybe Token
  , syntaxExpected :: [Text]
  , syntaxSkipped :: Int
  , syntaxStart :: Int
  , syntaxEnd :: Int
  , syntaxReason :: Maybe Text
  -- ^ What stopped the lexer, for an error that is source no token could be made of.
  }
  deriving (Eq, Show)

-- | A syntax error as a line: the file, the line and column of the token the parse failed at, what
-- was found and expected there, and what the repair skipped.
renderSyntaxError :: FilePath -> SyntaxError -> Text
renderSyntaxError path e = case syntaxReason e of
  Just reason ->
    T.concat
      [ located
      , ": lexical error: "
      , reason
      , case syntaxEnd e - syntaxStart e of
          1 -> "; set aside 1 character"
          k -> "; set aside " <> T.pack (show k) <> " characters"
      ]
  Nothing ->
    T.concat
      [ located
      , ": syntax error at "
      , maybe "the end of the tokens" describeFound (syntaxFound e)
      , expectedPhrase (syntaxExpected e)
      , case syntaxSkipped e of
          0 -> "; nothing skipped"
          1 -> "; skipped 1 token"
          k -> "; skipped " <> T.pack (show k) <> " tokens"
      ]
  where
    located = T.concat [T.pack path, ":", T.pack (show (positionLine (syntaxPosition e))), ":", T.pack (show (positionColumn (syntaxPosition e)))]

-- | What a repair is built from while the loop runs.
data Progress = Progress
  { progressTokens :: Tokens
  , progressSkipped :: IntMap.IntMap [Token]
  , progressErrors :: [SyntaxError]
  }

-- | Parses the tokens, repairing where it must. A grammar that cannot parse the file and cannot be
-- repaired, or whose start rule is unknown, is the failure it always was. The named rules are the
-- grammar's declarations (the rules of a profile's units): a repair does not take a span across a
-- point where one of them starts, which is a token that can start one, is the first of its line and
-- is no deeper into the line than the span's own start, unless no repair that keeps the declarations
-- apart reads the file; and it does not take a span that holds a brace and not the brace's partner.
-- A token of unlexableTokenName, which the lexer sets aside for source it could not read, is an
-- error already, with the reason the lexer gives for it at its offset.
-- ref:dec/resilient-recovery
parseResilient :: PredicateHook -> Grammar ann -> Name -> [Name] -> Map.Map Int Text -> [Token] -> Either ParseError (ParseTree, [SyntaxError])
parseResilient hook grammar start declarations reasons allTokens = case preparedTokens prepared visible of
  Nothing -> error "canon: a token list has a token its own preparation did not classify"
  Just tokens -> case runPreparedDiagnosing prepared Nothing tokens of
    (Right tree, _, _) -> Right (restore lexicalSkipped tree, lexicalErrors)
    (Left (ParseNoParse failure), table, diagnose) -> Right (repair (Progress tokens lexicalSkipped lexicalErrors) failure table diagnose (maxRepairs tokens))
    (Left other, _, _) -> Left other
  where
    seen = filter ((== defaultChannelName) . tokenChannel) allTokens
    -- Each unlexable token becomes an error token, numbered in order, that holds the token.
    (visible, lexicalSkipped, lexicalErrors) = withLexicalErrors seen
    prepared = prepareParser hook grammar start visible
    maxRepairs tokens = 200 + tokenCount tokens `div` 50

    withLexicalErrors toks =
      let marked = [t | t <- toks, tokenType t == unlexableTokenName]
          numbered = zip [0 :: Int ..] marked
          replace t = case lookup t (map (\(i, m) -> (m, i)) numbered) of
            Just i -> t {tokenType = errorTokenName, tokenText = T.pack (show i)}
            Nothing -> t
          errors =
            [ SyntaxError (tokenPosition t) (Just t) [] (T.length (tokenText t)) (tokenStart t) (tokenEnd t) (Just (Map.findWithDefault "no lexer rule matches" (tokenStart t) reasons))
            | (_, t) <- numbered
            ]
       in (map replace toks, IntMap.fromList [(i, [t]) | (i, t) <- numbered], errors)

    -- Where declarations start: the first token of a line that can start one of them, with its
    -- column, by its offset in the source, which a repair does not change.
    starts = declarationStart prepared declarations
    declarationColumns :: IntMap.IntMap Int
    declarationColumns = IntMap.fromList (go 0 visible)
      where
        go :: Int -> [Token] -> [(Int, Int)]
        go previousLine toks = case toks of
          [] -> []
          (t : rest)
            | T.all isSpace (tokenText t) -> go previousLine rest
            | otherwise ->
                let line = positionLine (tokenPosition t)
                    endLine = line + T.count "\n" (tokenText t)
                    here = [(tokenStart t, positionColumn (tokenPosition t)) | line > previousLine, not (isErrorToken t), not (isEofToken t), starts t]
                 in here ++ go endLine rest
    -- Where each brace has its partner, by offset: a closing brace with the nearest opening one
    -- before it. A brace with none is not in the map.
    partners :: IntMap.IntMap Int
    partners = IntMap.fromList (go [] visible)
      where
        go stack toks = case toks of
          [] -> []
          (t : rest)
            | tokenText t == "{" -> go (tokenStart t : stack) rest
            | tokenText t == "}", (open : below) <- stack -> (open, tokenStart t) : (tokenStart t, open) : go below rest
            | otherwise -> go stack rest
    -- A span may not hold a declaration's start no deeper into its line than the span's own start,
    -- nor a brace without its partner.
    admissible tokens (a, b)
      | a == b = True
      | otherwise = case (tokenAt tokens a, tokenAt tokens b) of
          (Just first, Just after) ->
            let low = tokenStart first
                high = tokenStart after
                column = positionColumn (tokenPosition first)
                between map' = fst (IntMap.split high (snd (IntMap.split low map')))
                including map' = fst (IntMap.split high (snd (IntMap.split (low - 1) map')))
                declarationInside = any (<= column) (IntMap.elems (between declarationColumns))
                braceOutside = any (\partner -> partner < low || partner >= high) (IntMap.elems (including partners))
             in not declarationInside && not braceOutside
          _ -> True

    -- One round: the parse failed at a token. Record the error, try the repairs smallest first, and
    -- go on from the first that reads well past the failure.
    repair progress failure table diagnose budget =
      let tokens = progressTokens progress
          f = failureIndex failure
          diagnosis = diagnose f
          frames = take 10 (nub' (diagnosisFrames diagnosis))
          errorId = IntMap.size (progressSkipped progress)
          found = tokenAt tokens f
          basic = SyntaxError (maybe (Position 1 1) tokenPosition found) found (failureExpected failure) 0 0 0 Nothing
          n = tokenCount tokens
          eof = n - 1
          follows frame = take 2 [c | c <- [f .. eof], Just tok <- [tokenAt tokens c], frameFollows frame tok]
          -- Smallest first, and those that keep the declarations apart before those that do not.
          sorted =
            sortOn
              (\(a, b) -> (b - a, negate a))
              (nub ((f, f) : [(frameStart frame, b) | frame <- frames, b <- follows frame ++ [eof], b > frameStart frame]))
          (kept, apart) = partition (admissible tokens) sorted
          candidates = take limit kept ++ take limit apart
          limit = if n > 20000 then 6 else 14
       in -- The diagnosis is read in full before any attempt takes over the table it was made from.
          length (diagnosisExpected diagnosis) `seq` length (diagnosisFrames diagnosis) `seq` length (failureExpected failure) `seq`
            if budget <= 0
              then giveUp progress basic
              else attempt progress basic errorId f table True candidates

    attempt progress basic errorId f table seeded candidates = case candidates of
      [] -> giveUp progress basic
      ((a, b) : rest) ->
        let tokens = progressTokens progress
            skipped = concat [expand (progressSkipped progress) t | i <- [a .. b - 1], Just t <- [tokenAt tokens i]]
            anchor = tokenAt tokens (if a == b then f else a)
            offsetStart = maybe 0 tokenStart anchor
            offsetEnd = if a == b then offsetStart else maybe offsetStart tokenEnd (tokenAt tokens (b - 1))
            marker = Token errorTokenName (T.pack (show errorId)) offsetStart offsetEnd defaultChannelName (maybe (Position 1 1) tokenPosition anchor)
         in case spliceTokens prepared a b marker tokens of
              Nothing -> attempt progress basic errorId f table seeded rest
              Just spliced ->
                let (result, table', diagnose') = runPreparedDiagnosing prepared (if seeded then Just (table, a) else Nothing) spliced
                    progress' =
                      Progress
                        spliced
                        (IntMap.insert errorId skipped (progressSkipped progress))
                        (progressErrors progress ++ [basic {syntaxSkipped = length skipped, syntaxStart = offsetStart, syntaxEnd = offsetEnd}])
                 in case result of
                      Right tree -> finish progress' tree
                      Left (ParseNoParse failure')
                        | before failure' a b >= min (b + margin) (tokenCount tokens - 1) -> repair progress' failure' table' diagnose' (budgetAfter progress')
                      _ -> attempt progress basic errorId f table False rest
    budgetAfter progress = maxRepairs (progressTokens progress) - (length (progressErrors progress) - length lexicalErrors)
    -- A failure's index in the tokens before the repair: those after the error token are shifted by
    -- the tokens it replaced.
    before failure' a b = let f' = failureIndex failure' in if f' <= a then f' else f' + (b - a - 1)
    margin = 3

    expand skippedMap t
      | isErrorToken t = IntMap.findWithDefault [] (read (T.unpack (tokenText t))) skippedMap
      | otherwise = [t]

    nub' frames = [frame | (i, frame) <- zip [0 :: Int ..] frames, i == 0 || frameStart frame `notElem` map frameStart (take i frames)]

    -- The tree of a repaired parse: each error token becomes an error node holding the tokens it
    -- replaced, so every token of the file is in the tree.
    finish progress tree = (restore (progressSkipped progress) tree, progressErrors progress)

    -- No repair reads the rest: the whole file is one error, under the start rule.
    giveUp progress basic =
      let tokens = progressTokens progress
          everything = concat [expand (progressSkipped progress) t | i <- [0 .. tokenCount tokens - 2], Just t <- [tokenAt tokens i]]
          eofToken = [TokenNode t | Just t <- [tokenAt tokens (tokenCount tokens - 1)]]
          errorId = IntMap.size (progressSkipped progress)
          startOf = maybe 0 tokenStart (case everything of (t : _) -> Just t; [] -> Nothing)
          endOf = maybe 0 tokenEnd (case reverse everything of (t : _) -> Just t; [] -> Nothing)
          tree = RuleNode start (-1) (RuleNode errorTokenName errorId (map TokenNode everything) : eofToken)
       in (tree, progressErrors progress ++ [basic {syntaxSkipped = length everything, syntaxStart = startOf, syntaxEnd = endOf}])

    restore skippedMap tree = case tree of
      TokenNode t
        | isErrorToken t -> let i = read (T.unpack (tokenText t)) in RuleNode errorTokenName i (map TokenNode (IntMap.findWithDefault [] i skippedMap))
        | otherwise -> tree
      Labeled l inner -> Labeled l (restore skippedMap inner)
      RuleNode name alternative children -> RuleNode name alternative (map (restore skippedMap) children)
