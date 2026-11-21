-- | Operator tables a grammar declares for a rule, which the parser reads as a Pratt loop. A
-- grammar file declares a table in a comment block, which ANTLR ignores, so the file stays valid
-- for ANTLR and for every other tool. The block starts with a line that names the rule and goes on
-- through the comment lines that follow it and are indented by two spaces:
--
-- > // canon-pratt: infixexp
-- > //   operands exp10 exp10p
-- > //   operators qop
-- > //   infixr 0 $ $!
-- > //   infixl 7 * / `div`
-- > //   infixl 9 default
--
-- @operands@ names the rules whose nodes, or the token types whose tokens, are operands and @operators@ the rules whose nodes are
-- operators, or the word @tokens@ where the operators are tokens read directly in the rule. A
-- fixity line is @infixl@, @infixr@, @infix@ (not associative), @prefix@ or @postfix@, a level, and
-- the operators written as the tokens spell them, with no space between them, in single quotes
-- when they contain one; a higher level binds tighter. The word @default@ in place of the
-- operators gives the fixity of every infix operator no line names. ref:DEC-pratt-tables
module Canon.Antlr4.Pratt
  ( Assoc (..)
  , PrattTable (..)
  , prattNamedAction
  , prattTablesOf
  , prattDeclarations
  , grammarWithPratt
  , infixPower
  , prefixPower
  , postfixPower
  , spellingOf
  ) where

import Canon.Antlr4.Syntax
import Data.Char (isAlphaNum, isSpace, isUpper)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | How operators of one level group.
data Assoc = LeftAssoc | RightAssoc | NonAssoc
  deriving (Eq, Show)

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
  (header : body) -> foldl step (Right (PrattTable (Name header) [] (Just []) Map.empty Map.empty Map.empty Nothing)) body
  where
    step acc l = acc >>= \t -> line t (fields l)
    line t ws = case ws of
      [] -> Right t
      ("operands" : names) -> Right t {prattOperands = map Name names}
      ["operators", "tokens"] -> Right t {prattOperators = Nothing}
      ("operators" : names) -> Right t {prattOperators = Just (map Name names)}
      (kind : level : spellings)
        | kind `elem` ["infixl", "infixr", "infix", "prefix", "postfix"], [(n, "")] <- reads (T.unpack level) -> fixity t kind n spellings
      _ -> Left ("cannot read the line: " <> T.unwords ws)
    fixity t kind n spellings
      | null spellings = Left ("a " <> kind <> " line lists no operator")
      | otherwise = Right (foldl (add kind n) t spellings)
    add kind n t spelling = case kind of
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

-- | The spelling an operator's tokens give it, written as the table names it: the tokens' texts
-- joined, without the module qualifier Haskell lets a name carry, as in @Map.!@ or a backquoted
-- @M.lookup@.
spellingOf :: [Text] -> Text
spellingOf tokens = unqualify (T.concat tokens)

unqualify :: Text -> Text
unqualify t = case T.uncons t of
  Just ('`', rest) -> "`" <> unqualify rest
  _ -> go t
  where
    go s =
      let (qualifier, after) = T.break (== '.') s
       in if not (T.null qualifier) && not (T.null (T.drop 1 after)) && isModuleName qualifier then go (T.drop 1 after) else s
    isModuleName q = isUpper (T.head q) && T.all (\c -> isAlphaNum c || c == '_' || c == '\'') q
