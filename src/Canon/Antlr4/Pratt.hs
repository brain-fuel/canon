-- | Operator tables a grammar declares for a rule, which the parser runs as a Pratt loop. A
-- grammar file declares a table in a comment block, which ANTLR ignores, so the file stays valid
-- for ANTLR and for every other tool. The block starts with a line that names the rule and goes on
-- through the comment lines that follow it and are indented by two spaces:
--
-- > // canon-pratt: infixexp
-- > //   operands exp10
-- > //   operators qop
-- > //   negation 6 -
-- > //   infixr 0 $ $!
-- > //   infixl 7 * / `div`
-- > //   infixl 9 default
-- > //   declarations infixl infixr infix
--
-- @operands@ names the rules whose nodes, or the token types whose tokens, are operands and @operators@ the rules whose nodes are
-- operators, or the word @tokens@ where the operators are tokens read directly in the rule. A
-- fixity line is @infixl@, @infixr@, @infix@ (not associative), @prefix@, @postfix@ or @negation@, a
-- level, and the operators written as the tokens spell them, with no space between them, in single
-- quotes when they contain one; a higher level binds tighter. A @negation@ is a prefix operator
-- that, as Haskell's minus does by the Report, may stand only where the operator before it binds
-- looser than its level. The word @default@ in place of the operators gives the fixity of every
-- infix operator an operator rule matches that no line names. @declarations@ names the keywords
-- with which a program declares fixities of its own, @infixl@, @infixr@ and @infix@, each followed
-- by an optional level and the operators it governs, and those declarations, anywhere in the file,
-- add to or replace the table's fixities for that file.
--
-- The table is the grammar of the rule: the rule's recognizer is a Pratt loop, not the rule's own
-- alternatives, which stay in the grammar file as documentation and for the first set the parser
-- uses to skip the rule where it cannot start. ref:dec/pratt-tables
module Canon.Antlr4.Pratt
  ( Assoc (..)
  , PrattTable (..)
  , PrattOps (..)
  , ScopeSyntax (..)
  , Declared (..)
  , withScopes
  , prattNamedAction
  , prattFixitiesAction
  , prattTablesOf
  , prattDeclarations
  , grammarWithPratt
  , grammarWithFixities
  , importedFixitiesOf
  , renderFixities
  , readFixities
  , declaredFixities
  , withFixities
  , infixPower
  , prefixPower
  , postfixPower
  , spellingOf
  , PrattConflict (..)
  , prattContexts
  , prattExpression
  , prattConflicts
  , prattExplain
  ) where

import Canon.Antlr4.Syntax
import Data.Char (isAlphaNum, isDigit, isSpace, isUpper)
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | How operators of one level group.
data Assoc = LeftAssoc | RightAssoc | NonAssoc
  deriving (Eq, Show, Read)

-- | The operator table of one rule: what its operands and operators are, and the fixity of each
-- operator by its spelling.
data PrattTable = PrattTable
  { prattRule :: Name
  , prattOperands :: [Name]
  , prattOperators :: Maybe [Name]
  , prattInfix :: Map.Map Text (Assoc, Int)
  , prattPrefix :: Map.Map Text Int
  , prattPostfix :: Map.Map Text Int
  , prattDefault :: Maybe (Assoc, Int)
  , prattNegation :: Set.Set Text
  , prattDeclared :: [(Text, Assoc)]
  , prattScopeSyntax :: Maybe ScopeSyntax
  , prattScopes :: [((Int, Int), Map.Map Text (Assoc, Int))]
  -- ^ Fixities a file declares inside a block, by the source offsets the block spans, innermost first.
  }
  deriving (Eq, Show)

-- | The tokens that make blocks, for a table whose language scopes a fixity declaration to its
-- block: the texts that open and close one, those that separate declarations in it, and the keywords
-- whose block belongs to the whole module, as a class's does, since a fixity declared in a class is
-- the fixity of a method defined at the top. A declaration in a block opened by one of the lets
-- keywords that is a statement of a block opened by one of the statements keywords, as a @let@ in a
-- @do@, holds over the statements after it too.
data ScopeSyntax = ScopeSyntax
  { scopeOpen :: [Text]
  , scopeClose :: [Text]
  , scopeSeparate :: [Text]
  , scopeGlobal :: [Text]
  , scopeStatements :: [Text]
  , scopeLets :: [Text]
  }
  deriving (Eq, Show)

-- | The name the reader gives the synthetic named action that carries a declared table, so a
-- grammar value holds its tables without a new field.
prattNamedAction :: Name
prattNamedAction = Name "pratt"

-- | The tables a grammar holds, read back from the synthetic named actions.
prattTablesOf :: Grammar ann -> [PrattTable]
prattTablesOf grammar =
  [ table
  | PrequelAction (Just (Name "canon")) (NamedAction name (ActionText body)) <- grammarPrequel grammar
  , name == prattNamedAction
  , Right table <- [parseTable (T.lines body)]
  ]

-- | The declarations in a grammar's text, each as the synthetic prequel that carries it, or the
-- line and message of one that is malformed.
prattDeclarations :: Text -> Either (Int, Text) [Prequel]
prattDeclarations source = mapM declared (blocks (zip [1 :: Int ..] (T.lines source)))
  where
    declared (line, body) = case parseTable body of
      Left message -> Left (line, message)
      Right _ -> Right (PrequelAction (Just (Name "canon")) (NamedAction prattNamedAction (ActionText (T.unlines body))))
    blocks ls = case ls of
      [] -> []
      ((n, l) : rest) -> case comment l >>= T.stripPrefix "canon-pratt:" of
        Just header ->
          let (body, remaining) = span (indented . snd) rest
           in (n, T.strip header : map (T.strip . T.drop 2 . T.stripStart . snd) body) : blocks remaining
        Nothing -> blocks rest
    comment l = T.strip <$> T.stripPrefix "//" (T.stripStart l)
    -- A line of the block is a comment indented by two or more spaces, so the prose after a table
    -- is not read as part of it.
    indented l = maybe False (T.isPrefixOf "  ") (T.stripPrefix "//" (T.stripStart l))

-- | A grammar with the tables its source text declares, or the line and message of a malformed one.
grammarWithPratt :: Text -> Grammar ann -> Either (Int, Text) (Grammar ann)
grammarWithPratt source grammar = (\tables -> grammar {grammarPrequel = grammarPrequel grammar ++ tables}) <$> prattDeclarations source

parseTable :: [Text] -> Either Text PrattTable
parseTable ls = case ls of
  [] -> Left "a canon-pratt declaration names no rule"
  (header : _) | T.null header -> Left "a canon-pratt declaration names no rule"
  (header : body) -> foldl step (Right (PrattTable (Name header) [] (Just []) Map.empty Map.empty Map.empty Nothing Set.empty [] Nothing [])) body
  where
    step acc l = acc >>= \t -> line t (fields l)
    line t ws = case ws of
      [] -> Right t
      ("operands" : names) -> Right t {prattOperands = map Name names}
      ["operators", "tokens"] -> Right t {prattOperators = Nothing}
      ("operators" : names) -> Right t {prattOperators = Just (map Name names)}
      ("scopes" : words') | Just syntax <- scopeLine words' -> Right t {prattScopeSyntax = Just syntax}
      ("declarations" : keywords)
        | not (null keywords), Just declared <- mapM keywordAssoc keywords -> Right t {prattDeclared = declared}
      (kind : level : spellings)
        | kind `elem` ["infixl", "infixr", "infix", "prefix", "postfix", "negation"], [(n, "")] <- reads (T.unpack level) -> fixity t kind n spellings
      _ -> Left ("cannot read the line: " <> T.unwords ws)
    fixity t kind n spellings
      | null spellings = Left ("a " <> kind <> " line lists no operator")
      | otherwise = Right (foldl (add kind n) t spellings)
    -- A scopes line is groups of words, each led by open, close, separate or global.
    scopeLine ws =
      let groups = go Nothing ws
          go key rest = case rest of
            [] -> []
            (w : more)
              | w `elem` ["open", "close", "separate", "global", "statements", "lets"] -> go (Just w) more
              | otherwise -> [(k, w) | Just k <- [key]] ++ go key more
          of' k = [w | (k', w) <- groups, k' == k]
       in if null (of' "open") || null (of' "close") then Nothing else Just (ScopeSyntax (of' "open") (of' "close") (of' "separate") (of' "global") (of' "statements") (of' "lets"))
    keywordAssoc keyword = case keyword of
      "infixl" -> Just (keyword, LeftAssoc)
      "infixr" -> Just (keyword, RightAssoc)
      "infix" -> Just (keyword, NonAssoc)
      _ -> Nothing
    add kind n t spelling = case kind of
      "negation" -> t {prattPrefix = Map.insert spelling n (prattPrefix t), prattNegation = Set.insert spelling (prattNegation t)}
      "prefix" -> t {prattPrefix = Map.insert spelling n (prattPrefix t)}
      "postfix" -> t {prattPostfix = Map.insert spelling n (prattPostfix t)}
      _ ->
        let assoc = case kind of
              "infixl" -> LeftAssoc
              "infixr" -> RightAssoc
              _ -> NonAssoc
         in if spelling == "default"
              then t {prattDefault = Just (assoc, n)}
              else t {prattInfix = Map.insert spelling (assoc, n) (prattInfix t)}

-- | The words of a line, a quoted word kept whole with its quotes dropped.
fields :: Text -> [Text]
fields t = case T.dropWhile isSpace t of
  s | T.null s -> []
  s -> case T.uncons s of
    Just ('\'', rest) -> let (w, more) = T.break (== '\'') rest in w : fields (T.drop 1 more)
    _ -> let (w, more) = T.break isSpace s in w : fields more

-- | The binding powers of an infix operator, for the left and the right side: a left-associative
-- operator binds the right side tighter than the left, so a chain nests to the left, and a
-- right-associative one the reverse. An operator of no line takes the default, or none.
infixPower :: PrattTable -> Text -> Maybe (Int, Int)
infixPower table spelling = case Map.lookup spelling (prattInfix table) of
  Just fixity -> Just (powers fixity)
  Nothing -> powers <$> prattDefault table
  where
    powers (assoc, level) = case assoc of
      RightAssoc -> (2 * level + 1, 2 * level)
      _ -> (2 * level, 2 * level + 1)

-- | The power with which a prefix operator reads its operand.
prefixPower :: PrattTable -> Text -> Maybe Int
prefixPower table spelling = (\n -> 2 * n + 1) <$> Map.lookup spelling (prattPrefix table)

-- | The power at which a postfix operator takes what is before it.
postfixPower :: PrattTable -> Text -> Maybe Int
postfixPower table spelling = (* 2) <$> Map.lookup spelling (prattPostfix table)

-- | The spelling an operator's tokens give it: the tokens' texts joined, with the module qualifier
-- Haskell lets a name carry, as in @Map.!@ or a backquoted @M.lookup@, which the fixity lookup
-- resolves through the file's imports and then without it.
spellingOf :: [Text] -> Text
spellingOf = T.concat

unqualify :: Text -> Text
unqualify t = case T.uncons t of
  Just ('`', rest) -> "`" <> unqualify rest
  _ -> go t
  where
    go s =
      let (qualifier, after) = T.break (== '.') s
       in if not (T.null qualifier) && not (T.null (T.drop 1 after)) && isModuleName qualifier then go (T.drop 1 after) else s
    isModuleName q = isUpper (T.head q) && T.all (\c -> isAlphaNum c || c == '_' || c == '\'') q

-- | The fixity of an infix operator at a source offset by its spelling, and whether a line or a
-- declaration names it: the innermost block that declares it there, then the table's, which holds the
-- file's top-level declarations and its imports', where a qualified spelling is looked up whole and
-- then without its qualifier, and then the default.
fixityAt :: PrattTable -> Int -> Text -> Maybe ((Assoc, Int), Bool)
fixityAt table offset spelling = case [fixity | ((from, to), declared) <- prattScopes table, offset >= from, offset < to, Just fixity <- [Map.lookup spelling declared]] of
  (fixity : _) -> Just (fixity, True)
  [] -> case Map.lookup spelling (prattInfix table) of
    Just fixity -> Just (fixity, True)
    Nothing -> case Map.lookup (unqualify spelling) (prattInfix table) of
      Just fixity -> Just (fixity, True)
      Nothing -> (\fixity -> (fixity, False)) <$> prattDefault table

-- | The table with the fixities declared inside blocks.
withScopes :: [((Int, Int), Map.Map Text (Assoc, Int))] -> PrattTable -> PrattTable
withScopes scopes table
  | null scopes || null (prattDeclared table) = table
  | otherwise = table {prattScopes = scopes}

-- | The table with the fixities a program declares, which replace the table's own for an operator
-- they name. The fixities come as the spelling of each operator with its associativity and level.
-- A level a program writes above the highest the table knows, or nine, which is the Haskell Report's
-- highest, is taken as that. ref:dec/pratt-tables
withFixities :: Map.Map Text (Assoc, Int) -> PrattTable -> PrattTable
withFixities declared table
  | Map.null declared || null (prattDeclared table) = table
  | otherwise = table {prattInfix = Map.union (Map.map clamp declared) (prattInfix table)}
  where
    ceiling' = maximum (9 : levels table)
    clamp (assoc, level) = (assoc, max 0 (min ceiling' level))

-- | Every level a table names.
levels :: PrattTable -> [Int]
levels table = map snd (Map.elems (prattInfix table)) ++ Map.elems (prattPrefix table) ++ Map.elems (prattPostfix table) ++ maybe [] (pure . snd) (prattDefault table)

-- | What a file declares: fixities at the top, which hold wherever the file is read, and fixities in
-- blocks, each with the offsets of the block it is in.
data Declared = Declared
  { declaredTop :: Map.Map Text (Assoc, Int)
  , declaredScoped :: [((Int, Int), Map.Map Text (Assoc, Int))]
  }

-- | The fixities a program declares in its own text, read from its tokens' texts and the offsets
-- they start at: each of the table's declaration keywords, an optional level, which is nine where a
-- declaration has none, as in the Haskell Report, and the operators it governs, written as a symbol
-- or as a name in backquotes, separated by commas. A declaration at the top of the module, or in the
-- body of a class (whose methods are top-level), counts for the whole file, wherever it stands, since
-- the Report resolves fixity after parsing, so one after the use counts; a declaration in a @where@
-- or @let@ block counts for that block and what is nested in it, by the offsets the block spans,
-- where the table says what makes a block. Where the table declares no keywords the file declares
-- none. ref:dec/pratt-tables
declaredFixities :: PrattTable -> [(Text, Int)] -> Declared
declaredFixities table tokens
  | null (prattDeclared table) = Declared Map.empty []
  | otherwise = Declared (Map.fromList topDeclarations) (scoped (concat blockDeclarations))
  where
    indexed = zip [0 :: Int ..] tokens
    syntax = prattScopeSyntax table
    -- Each declaration with the block it is in: nothing at the top, or the index of the opening token.
    found = declarations (map fst tokens) 0 []
    declarations ts i stack = case ts of
      [] -> []
      (t : rest)
        | Just s <- syntax, t `elem` scopeOpen s -> declarations rest (i + 1) (i : stack)
        | Just s <- syntax, t `elem` scopeClose s -> declarations rest (i + 1) (drop 1 stack)
        | Just assoc <- lookup t (prattDeclared table) ->
            let (level, afterLevel) = case rest of
                  (l : more) | not (T.null l), T.all isDigit l, T.length l < 6 -> (read (T.unpack l), more)
                  _ -> (9, rest)
                (operators, remaining) = operatorList afterLevel
                used = length rest - length remaining
             in [(stack, operator, (assoc, level)) | operator <- operators] ++ declarations remaining (i + 1 + used) stack
        | otherwise -> declarations rest (i + 1) stack
    -- A block is module-wide when it is the outermost, or when the keyword that starts its declaration
    -- says so, as a class does.
    classBlock open = case syntax of
      Just s -> any (`elem` scopeGlobal s) (takeWhile (\x -> x `notElem` (scopeSeparate s ++ scopeOpen s ++ scopeClose s)) (reverse (map (fst . snd) (take open indexed))))
      Nothing -> False
    topDeclarations = [(o, f) | (stack, o, f) <- found, null (drop 1 (reverse stack)) || any classBlock (take 1 stack)]
    blockDeclarations = [[(head' stack, o, f)] | (stack, o, f) <- found, not (null (drop 1 (reverse stack))), not (any classBlock (take 1 stack))]
    head' stack = take 1 stack
    -- The offsets each block spans: from its opening token to its closing one, or the end.
    spans = blockSpans indexed
    scoped entries =
      let byBlock = Map.fromListWith (++) [(b, [(o, f)]) | (stack, o, f) <- entries, b <- stack]
       in sortOn' [(Map.findWithDefault (0, maxBound) b spans, Map.fromList ds) | (b, ds) <- Map.toList byBlock]
    sortOn' = map snd . Map.toAscList . Map.fromListWith (\_ a -> a) . map (\x@((from, to), _) -> ((to - from, from), x))
    -- The offsets a block's declarations hold over: from the start of the declaration that holds the
    -- block, since a @where@ scopes over the right-hand side of its binding and a @let@ over its body,
    -- to the end of that declaration, which is where the next declaration of the enclosing block
    -- starts or the enclosing block ends. A frame is an open block with where its current declaration
    -- began, where the declaration that holds it began, and the blocks it has closed in that
    -- declaration, which are waiting for its end.
    blockSpans toks = Map.fromList (go "" toks [(-1, 0, 0, [], [])] [])
      where
        go previous ts stack done = case ts of
          [] -> done ++ concat [[(i, (from, maxBound)) | (i, from) <- pending ++ lasting] | (_, _, _, pending, lasting) <- stack] ++ [(i, (from, maxBound)) | (i, _, from, _, _) <- stack, i >= 0]
          ((i, (t, o)) : rest)
            | Just s <- syntax, t `elem` scopeOpen s, ((_, decl, _, _, _) : _) <- stack -> go t rest ((i, o, decl, [], []) : stack) done
            | Just s <- syntax, t `elem` scopeClose s, ((fid, _, from, pending, lasting) : (pid, pdecl, pfrom, ppending, plasting) : below) <- stack ->
                let flushed = [(c, (cf, o)) | (c, cf) <- pending ++ lasting]
                    -- A block of a @let@ that is a statement of its block, with no @in@ after it, scopes
                    -- over the statements after it too, to the end of the block they are in.
                    statement = maybe False (\sx -> lookupOpenerKeyword fid `elem` scopeLets sx && lookupOpenerKeyword pid `elem` scopeStatements sx) syntax && pdecl == from && next /= "in"
                    next = case rest of
                      ((_, (nt, _)) : _) -> nt
                      [] -> ""
                 in if statement
                      then go t rest ((pid, pdecl, pfrom, ppending, (fid, from) : plasting) : below) (done ++ flushed)
                      else go t rest ((pid, pdecl, pfrom, (fid, from) : ppending, plasting) : below) (done ++ flushed)
            | Just s <- syntax, t `elem` scopeSeparate s, ((fid, _, from, pending, lasting) : below) <- stack ->
                go t rest ((fid, o, from, [], lasting) : below) (done ++ [(c, (cf, o)) | (c, cf) <- pending])
            | otherwise -> go t rest stack done
    -- The token before the opening token of the block with an index, which is the keyword that made it.
    lookupOpenerKeyword block = case drop (block - 1) indexed of
      ((_, (t, _)) : _) | block > 0 -> t
      _ -> ""
    operatorList ts = case operatorOf ts of
      Just (operator, rest) -> case rest of
        ("," : more) -> let (operators, remaining) = operatorList more in (operator : operators, remaining)
        _ -> ([operator], rest)
      Nothing -> ([], ts)
    operatorOf ts = case ts of
      ("`" : name : "`" : rest) | not (T.null name) -> Just ("`" <> name <> "`", rest)
      (t : rest) | isSymbolic t -> Just (t, rest)
      _ -> Nothing
    isSymbolic t = case T.uncons t of
      Just (c, _) -> not (isAlphaNum c) && c `notElem` ("_(){}[];,`'\"" :: String) && not (isSpace c)
      Nothing -> False

-- | The name of the synthetic named action that carries fixities a caller supplies for a file, the
-- ones its imports bring, beside the tables.
prattFixitiesAction :: Name
prattFixitiesAction = Name "pratt-fixities"

-- | A grammar with the fixities a file's imports bring, which every table that declares program
-- fixities takes under the file's own declarations and over its own base fixities.
grammarWithFixities :: Map.Map Text (Assoc, Int) -> Grammar ann -> Grammar ann
grammarWithFixities fixities grammar
  | Map.null fixities = grammar
  | otherwise = grammar {grammarPrequel = grammarPrequel grammar ++ [PrequelAction (Just (Name "canon")) (NamedAction prattFixitiesAction (ActionText (renderFixities fixities)))]}

-- | The fixities a grammar value carries for its file.
importedFixitiesOf :: Grammar ann -> Map.Map Text (Assoc, Int)
importedFixitiesOf grammar = Map.unions [readFixities body | PrequelAction (Just (Name "canon")) (NamedAction name (ActionText body)) <- grammarPrequel grammar, name == prattFixitiesAction]

-- | Fixities as lines of tab-separated associativity, level and spelling.
renderFixities :: Map.Map Text (Assoc, Int) -> Text
renderFixities fixities = T.unlines [T.intercalate "\t" [word assoc, T.pack (show level), spelling] | (spelling, (assoc, level)) <- Map.toList fixities]
  where
    word assoc = case assoc of
      LeftAssoc -> "infixl"
      RightAssoc -> "infixr"
      NonAssoc -> "infix"

-- | The fixities of lines made by renderFixities; a line that cannot be read is dropped.
readFixities :: Text -> Map.Map Text (Assoc, Int)
readFixities body = Map.fromList [(spelling, (assoc, level)) | l <- T.lines body, [kind, n, spelling] <- [T.splitOn "\t" l], Just assoc <- [assocOf kind], [(level, "")] <- [reads (T.unpack n)]]
  where
    assocOf kind = case kind of
      "infixl" -> Just LeftAssoc
      "infixr" -> Just RightAssoc
      "infix" -> Just NonAssoc
      _ -> Nothing

-- | What the Pratt loop asks of the parser around it, for results of any type, so that the one loop
-- serves the recognizer, whose results are only where they end, and the tree builder, whose
-- results are trees. Each answer lists what was read with the position it ended at, in order of
-- preference, and the furthest index looked at, which is where a failure is reported.
data PrattOps a = PrattOps
  { opsOperands :: Int -> ([(a, Int)], Int)
  -- ^ The operands that start at a position.
  , opsOperators :: Int -> ([(a, Int, Text)], Int)
  -- ^ The operators that start at a position, each with its spelling.
  , opsRecurse :: Int -> Int -> ([(a, Int)], Int, [PrattConflict])
  -- ^ The expression that starts at a position, read in a context, the code of the operator before
  -- it, with the conflicts found inside it, which a recognizer that reads it from a memo table
  -- does not know and a diagnosis finds by reading it again.
  , opsJoin :: [a] -> a
  -- ^ The node of the rule that joins what it is given.
  , opsOffset :: Int -> Int
  -- ^ The source offset of the token at a position, which says which blocks an operator is in.
  }

-- | How many codes a context takes: none, and for each level four kinds of operator, one for each
-- associativity and one for an operator the table does not name, which has the default fixity.
prattContexts :: PrattTable -> Int
prattContexts table = 1 + 4 * (maximum (0 : levels table) + 1)

-- | The code of the context an operator gives the expression after it. An operator the table does
-- not name has a fixity only by default, which is a guess, so it is a kind of its own: it is never
-- found to disagree with another operator, and a negation may follow it.
contextCode :: Assoc -> Int -> Bool -> Int
contextCode assoc level explicit = 1 + 4 * level + if explicit then kind else 3
  where
    kind = case assoc of
      LeftAssoc -> 0
      RightAssoc -> 1
      NonAssoc -> 2

-- | The associativity and level of the operator a context stands for, and whether the table names
-- it; none for the top.
contextOf :: Int -> Maybe (Assoc, Int, Bool)
contextOf code
  | code <= 0 = Nothing
  | otherwise = Just ([LeftAssoc, RightAssoc, NonAssoc, LeftAssoc] !! ((code - 1) `mod` 4), (code - 1) `div` 4, (code - 1) `mod` 4 /= 3)

-- | The power an expression after an operator in a context must at least bind with: the operator's
-- right power.
contextPower :: Int -> Int
contextPower code = case contextOf code of
  Nothing -> 0
  Just (RightAssoc, level, _) -> 2 * level
  Just (_, level, _) -> 2 * level + 1

-- | The expression that starts at a position, read as a Pratt loop in a context. It reads an
-- operand, or a prefix operator and the expression after it at the operator's power, and then, while
-- the next operator's left power is at least the context's, reads the operator and the expression
-- after it at the operator's right power and joins the three, so that a chain of left-associative
-- operators nests to the left and one of right-associative operators to the right. An operator that
-- cannot take an operand after it ends the chain before it, as a section needs. Two operators of
-- one level that disagree in associativity, or two non-associative ones, are an error, as the
-- Haskell Report makes them: no result at all is given for the expression that holds the second, so
-- the failure is reported at it. A negation, as Haskell's prefix minus, is read only where the
-- operator before it is of a lower level. At the top an operand with no operator is wrapped in a
-- node of the rule, so a rule's node always stands for the rule. ref:dec/pratt-tables
prattExpression :: forall a. PrattTable -> PrattOps a -> Int -> Int -> ([(a, Int)], Int)
prattExpression table ops context position = case prattRun table ops context position of
  (results, furthest, _) -> (results, furthest)

-- | The conflicts the loop found in an expression: where an operator or a prefix minus was refused
-- because of the one before it, and what the grammar would have taken there. A diagnosis uses them
-- to say what a failure at such a token expected. ref:dec/pratt-tables
prattConflicts :: PrattTable -> PrattOps a -> Int -> Int -> [PrattConflict]
prattConflicts table ops context position = case prattRun table ops context position of
  (_, _, conflicts) -> conflicts

-- | The same loop with the conflicts it found, for a recursion that reads the expression after an
-- operator again, as a diagnosis does, rather than from a table.
prattExplain :: PrattTable -> PrattOps a -> Int -> Int -> ([(a, Int)], Int, [PrattConflict])
prattExplain = prattRun

-- | A refusal: the index of the token and what the grammar would have taken there.
data PrattConflict = PrattConflict
  { conflictAt :: Int
  , conflictExpected :: Text
  }
  deriving (Eq, Show)

prattRun :: forall a. PrattTable -> PrattOps a -> Int -> Int -> ([(a, Int)], Int, [PrattConflict])
prattRun table ops context0 position0 =
  let (results, furthest, conflicts) = expression context0 position0
   in ([(if joined || context0 /= 0 then tree else opsJoin ops [tree], end) | (tree, joined, end) <- results], furthest, conflicts)
  where
    expression :: Int -> Int -> Chain a
    expression context p =
      let (operands, furthestOperands) = opsOperands ops p
          (matches, furthestOperators) = opsOperators ops p
          prefixes = [(tree, end, level, spelling) | (tree, end, spelling) <- matches, Just level <- [Map.lookup spelling (prattPrefix table)]]
          usable = [(tree, end, level) | (tree, end, level, spelling) <- prefixes, allowed context spelling level]
          refused = [PrattConflict p (refusedNegation spelling level) | (_, _, level, spelling) <- prefixes, not (allowed context spelling level)]
          viaOperand = gather [climb context (tree, False, end) | (tree, end) <- operands]
          viaPrefix =
            gather
              [ (fst3 chain, max furthestAfter (snd3 chain), conflictsAfter ++ thd3 chain)
              | (tree, end, level) <- usable
              , let (operandResults, furthestAfter, conflictsAfter) = opsRecurse ops (contextCode LeftAssoc level True) end
              , let chain = gather [climb context (opsJoin ops [tree, operand], True, e) | (operand, e) <- operandResults]
              ]
          (results, furthest, conflicts) = gather [viaOperand, viaPrefix]
       in (results, maximum [p, furthestOperands, furthest, if null matches then furthestOperators else p], refused ++ conflicts)

    -- A negation is read only where the operator before it binds looser than it.
    allowed context spelling level
      | Set.member spelling (prattNegation table) = maybe True (\(_, l, explicit) -> l < level || not explicit) (contextOf context)
      | otherwise = True

    -- What follows a result that ends at a position: an operator that continues the chain, or the
    -- result itself where none does.
    climb :: Int -> (a, Bool, Int) -> Chain a
    climb context result@(_, _, q) =
      let (matches, furthestOperators) = opsOperators ops q
          outcomes = map (attempt context result) matches
          continuing = [chain | Continues chain <- outcomes]
          stops = [f | Ends f _ <- outcomes]
          errors = [f | Fails f _ <- outcomes]
          notes = concat ([c | Ends _ c <- outcomes] ++ [c | Fails _ c <- outcomes])
       in if null matches
            then ([result], max q furthestOperators, [])
            else case gather continuing of
              ([], _, found)
                | not (null errors) && null stops -> ([], maximum (q : errors), notes ++ found)
                | otherwise -> ([result], maximum (q : stops), notes ++ found)
              chain -> chain

    attempt :: Int -> (a, Bool, Int) -> (a, Int, Text) -> Outcome a
    attempt context (tree, _, q) (operator, end, spelling) = case fixityAt table (opsOffset ops q) spelling of
      Just ((assoc, level), explicit)
        | conflicts context assoc level explicit -> Fails q [PrattConflict q (refusedOperator spelling assoc level context)]
        | leftPower assoc level >= contextPower context ->
            let (operandResults, furthest, conflictsInside) = opsRecurse ops (contextCode assoc level explicit) end
                (continued, furthestContinued, conflictsAfter) = gather [climb context (opsJoin ops [tree, operator, operand], True, e) | (operand, e) <- operandResults]
                found = conflictsInside ++ conflictsAfter
             in if null operandResults
                  then Ends furthest found
                  else
                    -- An operand was read, so a chain that cannot go on after it is an error in it.
                    if null continued then Fails (max furthest furthestContinued) found else Continues (continued, max furthest furthestContinued, found)
        | otherwise -> postfix
      Nothing -> postfix
      where
        postfix = case Map.lookup spelling (prattPostfix table) of
          Just level | 2 * level >= contextPower context -> Continues (climb context (opsJoin ops [tree, operator], True, end))
          _ -> Ends q []

    -- Operators the table names, of one level, disagree when their associativities differ or neither
    -- is associative; one it does not name is only a guess and disagrees with none.
    conflicts context assoc level explicit = case contextOf context of
      Just (contextAssoc, contextLevel, contextExplicit) -> explicit && contextExplicit && contextLevel == level && (contextAssoc /= assoc || assoc == NonAssoc)
      Nothing -> False

    refusedOperator spelling assoc level context =
      let word a = case a of
            LeftAssoc -> "infixl"
            RightAssoc -> "infixr"
            NonAssoc -> "infix"
          fixity a l = word a <> " " <> T.pack (show l)
       in case contextOf context of
            Just (contextAssoc, _, _)
              | contextAssoc == assoc -> "an operator of another level, as " <> spelling <> " (" <> fixity assoc level <> ") is not associative"
              | otherwise -> "an operator of another level, as " <> spelling <> " (" <> fixity assoc level <> ") may not follow an operator of " <> fixity contextAssoc level
            Nothing -> "an operator of another level"

    refusedNegation spelling level = "an operand, as a prefix " <> spelling <> " (level " <> T.pack (show level) <> ") may follow only an operator that binds looser than it"

    leftPower assoc level = case assoc of
      RightAssoc -> 2 * level + 1
      _ -> 2 * level

    gather :: [Chain a] -> Chain a
    gather chains = (oneEnd (concatMap fst3 chains), maximum (0 : map snd3 chains), concatMap thd3 chains)

    fst3 (x, _, _) = x
    snd3 (_, y, _) = y
    thd3 (_, _, z) = z

    oneEnd = go IntSet.empty
      where
        go seen rs = case rs of
          [] -> []
          (r@(_, _, end) : more)
            | IntSet.member end seen -> go seen more
            | otherwise -> r : go (IntSet.insert end seen) more

-- | Trees with whether a join made each and where each ends, in order of preference, and the
-- furthest index looked at.
type Chain a = ([(a, Bool, Int)], Int, [PrattConflict])

-- | What one operator after an operand did: it continued the chain, it ended it, or it made the
-- chain an error.
data Outcome a = Continues (Chain a) | Ends Int [PrattConflict] | Fails Int [PrattConflict]
