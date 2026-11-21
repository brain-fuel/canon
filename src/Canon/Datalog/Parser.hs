-- | Reads the text of a fenced datalog block into a program, reporting the line and column of the
-- first thing that does not fit and what would have. It is hand-written because the grammar is
-- tiny and a parser-combinator dependency would have to build to WebAssembly too.
-- ref:DEC-datalog-syntax
module Canon.Datalog.Parser
  ( parseProgram
  , parseAtom
  ) where

import Canon.Datalog.Syntax
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

data Token
  = TLower Text
  | TUpper Text
  | TUnderscore
  | TString Text
  | TQuoted Text
  | TNumber Integer
  | TNot
  | TDeclKw
  | TLParen
  | TRParen
  | TComma
  | TDot
  | TColon
  | TImplies
  | TQuery
  | TCmp CmpOp
  | TEnd
  deriving (Eq, Show)

data Tok = Tok Pos Token

syntaxError :: Pos -> Text -> DatalogError
syntaxError pos = DatalogError SyntaxError (Just pos)

isIdentChar :: Char -> Bool
isIdentChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_'

-- | Splits the text into tokens with positions, dropping whitespace and both comment forms.
tokenize :: Text -> Either DatalogError [Tok]
tokenize = go (Pos 1 1) . T.unpack
  where
    go :: Pos -> String -> Either DatalogError [Tok]
    go pos [] = Right [Tok pos TEnd]
    go pos@(Pos l c) s@(ch : rest)
      | ch == '\n' = go (Pos (l + 1) 1) rest
      | isSpace ch = go (Pos l (c + 1)) rest
      | ch == '%' = go pos (skipLine s)
      | ch == '/', ('/' : _) <- rest = go pos (skipLine s)
      | ch == '"' = quoted pos '"' TString rest
      | ch == '\'' = quoted pos '\'' TQuoted rest
      | isDigit ch = number pos s
      | ch == '-', (d : _) <- rest, isDigit d = number pos s
      | isAsciiLower ch || isAsciiUpper ch || ch == '_' = ident pos s
      | ch == '.', Just after <- stripKeyword "decl" rest = emit pos TDeclKw (5 :: Int) after
      | ch == '.' = emit pos TDot 1 rest
      | ch == '(' = emit pos TLParen 1 rest
      | ch == ')' = emit pos TRParen 1 rest
      | ch == ',' = emit pos TComma 1 rest
      | ch == ':', ('-' : r) <- rest = emit pos TImplies 2 r
      | ch == ':' = emit pos TColon 1 rest
      | ch == '?', ('-' : r) <- rest = emit pos TQuery 2 r
      | ch == '!', ('=' : r) <- rest = emit pos (TCmp OpNe) 2 r
      | ch == '<', ('=' : r) <- rest = emit pos (TCmp OpLe) 2 r
      | ch == '>', ('=' : r) <- rest = emit pos (TCmp OpGe) 2 r
      | ch == '<' = emit pos (TCmp OpLt) 1 rest
      | ch == '>' = emit pos (TCmp OpGt) 1 rest
      | ch == '=' = emit pos (TCmp OpEq) 1 rest
      | otherwise = Left (syntaxError pos ("unexpected character " <> T.pack (show ch)))

    emit pos@(Pos l c) tok width rest = (Tok pos tok :) <$> go (Pos l (c + width)) rest

    skipLine = dropWhile (/= '\n')

    stripKeyword kw s =
      case splitAt (length kw) s of
        (w, after) | w == kw, all isSpaceOrEnd (take 1 after) -> Just after
        _ -> Nothing
    isSpaceOrEnd = isSpace

    number pos@(Pos l c) s =
      let (sign, digitsStart) = case s of ('-' : r) -> (-1, r); _ -> (1, s)
          (ds, rest) = span isDigit digitsStart
          width = length s - length rest
       in (Tok pos (TNumber (sign * read ds)) :) <$> go (Pos l (c + width)) rest

    ident pos@(Pos l c) s =
      let (name, rest) = span isIdentChar s
          txt = T.pack name
          tok
            | name == "_" = TUnderscore
            | name == "not" = TNot
            | all (not . isAsciiUpper) (take 1 name) && take 1 name /= "_" = TLower txt
            | otherwise = TUpper txt
       in (Tok pos tok :) <$> go (Pos l (c + length name)) rest

    quoted start@(Pos l c) q mk = scan (c + 1) []
      where
        scan col acc cs = case cs of
          [] -> Left (syntaxError start ("unterminated literal, expected closing " <> T.pack (show q)))
          (x : xs)
            | x == q -> (Tok start (mk (T.pack (reverse acc))) :) <$> go (Pos l (col + 1)) xs
            | x == '\n' -> Left (syntaxError start ("unterminated literal, expected closing " <> T.pack (show q)))
            | x == '\\', (e : xs') <- xs -> case e of
                'n' -> scan (col + 2) ('\n' : acc) xs'
                't' -> scan (col + 2) ('\t' : acc) xs'
                '\\' -> scan (col + 2) ('\\' : acc) xs'
                '"' -> scan (col + 2) ('"' : acc) xs'
                '\'' -> scan (col + 2) ('\'' : acc) xs'
                _ -> Left (syntaxError (Pos l col) "unknown escape, expected one of \\n \\t \\\\ \\\" \\'")
            | otherwise -> scan (col + 1) (x : acc) xs

describe :: Token -> Text
describe = \case
  TLower t -> "identifier " <> t
  TUpper t -> "variable " <> t
  TUnderscore -> "\"_\""
  TString t -> "string " <> T.pack (show (T.unpack t))
  TQuoted t -> "symbol '" <> t <> "'"
  TNumber n -> "number " <> T.pack (show n)
  TNot -> "\"not\""
  TDeclKw -> "\".decl\""
  TLParen -> "\"(\""
  TRParen -> "\")\""
  TComma -> "\",\""
  TDot -> "\".\""
  TColon -> "\":\""
  TImplies -> "\":-\""
  TQuery -> "\"?-\""
  TCmp op -> "\"" <> cmpText op <> "\""
  TEnd -> "end of input"

cmpText :: CmpOp -> Text
cmpText = \case
  OpEq -> "="
  OpNe -> "!="
  OpLt -> "<"
  OpLe -> "<="
  OpGt -> ">"
  OpGe -> ">="

type Parser a = [Tok] -> Either DatalogError (a, [Tok])

failExpected :: Text -> [Tok] -> Either DatalogError a
failExpected what toks = case toks of
  (Tok pos t : _) -> Left (syntaxError pos ("expected " <> what <> ", found " <> describe t))
  [] -> Left (syntaxError noPos ("expected " <> what))

expect :: Token -> Text -> [Tok] -> Either DatalogError [Tok]
expect t what toks = case toks of
  (Tok _ t' : rest) | t == t' -> Right rest
  _ -> failExpected what toks

peek :: [Tok] -> Token
peek (Tok _ t : _) = t
peek [] = TEnd

peekPos :: [Tok] -> Pos
peekPos (Tok p _ : _) = p
peekPos [] = noPos

-- | Reads a whole program, where a clause is a declaration, a query, a rule, or a fact. The error
-- names the line and column and the token that was expected, so a rules block can be fixed from the
-- message alone.
parseProgram :: Text -> Either DatalogError Program
parseProgram src = tokenize src >>= clauses emptyProgram
  where
    clauses (Program ds rs qs) toks = case peek toks of
      TEnd -> Right (Program (reverse ds) (reverse rs) (reverse qs))
      TDeclKw -> do
        (d, rest) <- declaration toks
        clauses (Program (d : ds) rs qs) rest
      TQuery -> do
        (a, rest) <- atom (drop 1 toks)
        rest' <- expect TDot "\".\" after the query" rest
        clauses (Program ds rs (a : qs)) rest'
      _ -> do
        (r, rest) <- rule toks
        clauses (Program ds (r : rs) qs) rest

-- | Reads one atom with nothing after it, which lets a caller turn a query typed on a command line
-- into an 'Atom' without wrapping it in a program.
parseAtom :: Text -> Either DatalogError Atom
parseAtom src = do
  toks <- tokenize src
  (a, rest) <- atom toks
  case peek rest of
    TEnd -> Right a
    TDot | TEnd <- peek (drop 1 rest) -> Right a
    _ -> failExpected "end of input" rest

declaration :: Parser Decl
declaration toks = do
  let pos = peekPos toks
  (name, afterName) <- case drop 1 toks of
    (Tok _ (TLower n) : r) -> Right (n, r)
    r -> failExpected "a predicate name after \".decl\"" r
  afterOpen <- expect TLParen "\"(\"" afterName
  (cols, rest) <- parenList column afterOpen
  Right (Decl pos name cols, rest)
  where
    column toks' = do
      (n, r) <- case toks' of
        (Tok _ (TLower n) : r) -> Right (n, r)
        (Tok _ (TUpper n) : r) -> Right (n, r)
        _ -> failExpected "a column name" toks'
      r' <- expect TColon "\":\" and a type" r
      case r' of
        (Tok _ (TLower "symbol") : r'') -> Right ((n, TypeSymbol), r'')
        (Tok _ (TLower "string") : r'') -> Right ((n, TypeString), r'')
        (Tok _ (TLower "number") : r'') -> Right ((n, TypeNumber), r'')
        _ -> failExpected "a type, one of symbol, string, number" r'

-- Reads items separated by commas up to the closing parenthesis, after the opening one.
parenList :: Parser a -> Parser [a]
parenList item toks = case peek toks of
  TRParen -> Right ([], drop 1 toks)
  _ -> item toks >>= uncurry more
  where
    more x r = case peek r of
      TComma -> do
        (y, r') <- item (drop 1 r)
        (ys, r'') <- more y r'
        Right (x : ys, r'')
      TRParen -> Right ([x], drop 1 r)
      _ -> failExpected "\",\" or \")\"" r

rule :: Parser Rule
rule toks = do
  (h, afterHead) <- atom toks
  case peek afterHead of
    TDot -> Right (Rule h [], drop 1 afterHead)
    TImplies -> do
      (body, rest) <- literals (drop 1 afterHead)
      Right (Rule h body, rest)
    _ -> failExpected "\":-\" or \".\"" afterHead
  where
    literals toks' = do
      (l, r) <- literal toks'
      case peek r of
        TComma -> do
          (ls, r') <- literals (drop 1 r)
          Right (l : ls, r')
        TDot -> Right ([l], drop 1 r)
        _ -> failExpected "\",\" or \".\"" r

literal :: Parser Literal
literal toks = case toks of
  (Tok _ TNot : rest) -> do
    (a, r) <- atom rest
    Right (LitNeg a, r)
  (Tok _ (TLower _) : Tok _ TLParen : _) -> do
    (a, r) <- atom toks
    Right (LitPos a, r)
  _ -> do
    let pos = peekPos toks
    (lhs, r) <- term toks
    case r of
      (Tok _ (TCmp op) : r') -> do
        (rhs, r'') <- term r'
        Right (LitCmp pos op lhs rhs, r'')
      _ -> case (lhs, toks) of
        (TConst (VSymbol name), Tok _ (TLower _) : _) -> Right (LitPos (Atom pos name []), r)
        _ -> failExpected "a comparison operator" r

atom :: Parser Atom
atom toks = case toks of
  (Tok pos (TLower name) : Tok _ TLParen : rest) -> do
    (args, r) <- parenList term rest
    Right (Atom pos name args, r)
  (Tok pos (TLower name) : rest) -> Right (Atom pos name [], rest)
  _ -> failExpected "a predicate name" toks

term :: Parser Term
term toks = case toks of
  (Tok _ (TUpper v) : r) -> Right (TVar v, r)
  (Tok _ TUnderscore : r) -> Right (TWild, r)
  (Tok _ (TLower s) : r) -> Right (TConst (VSymbol s), r)
  (Tok _ (TQuoted s) : r) -> Right (TConst (VSymbol s), r)
  (Tok _ (TString s) : r) -> Right (TConst (VString s), r)
  (Tok _ (TNumber n) : r) -> Right (TConst (VNumber n), r)
  _ -> failExpected "a variable, a constant, or \"_\"" toks
