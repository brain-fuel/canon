-- | Writes programs, atoms, and facts back as source text in one fixed layout, so printed output is
-- sorted and deterministic and a program survives a print-then-parse round trip.
-- ref:dec/datalog-syntax
module Canon.Datalog.Print
  ( renderValue
  , renderTerm
  , renderAtom
  , renderLiteral
  , renderRule
  , renderProgram
  , renderFacts
  , renderBinding
  ) where

import Canon.Datalog.Syntax
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | A constant in the form the parser reads back: a bare symbol when it is a plain identifier,
-- otherwise a single-quoted one.
renderValue :: Value -> Text
renderValue = \case
  VSymbol s
    | plainSymbol s -> s
    | otherwise -> "'" <> escape '\'' s <> "'"
  VString s -> "\"" <> escape '"' s <> "\""
  VNumber n -> T.pack (show n)

plainSymbol :: Text -> Bool
plainSymbol s = case T.unpack s of
  [] -> False
  (c : cs) -> isAsciiLower c && all identChar cs && s /= "not"
  where
    identChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_'

escape :: Char -> Text -> Text
escape q = T.concatMap $ \c -> case c of
  '\\' -> "\\\\"
  '\n' -> "\\n"
  '\t' -> "\\t"
  _ | c == q -> T.pack ['\\', c]
  _ -> T.singleton c

-- | A term as source.
renderTerm :: Term -> Text
renderTerm = \case
  TVar v -> v
  TWild -> "_"
  TConst c -> renderValue c

-- | An atom as source, with no parentheses when it has no arguments.
renderAtom :: Atom -> Text
renderAtom (Atom _ p args)
  | null args = p
  | otherwise = p <> "(" <> T.intercalate ", " (map renderTerm args) <> ")"

-- | A body literal as source.
renderLiteral :: Literal -> Text
renderLiteral = \case
  LitPos a -> renderAtom a
  LitNeg a -> "not " <> renderAtom a
  LitCmp _ op l r -> renderTerm l <> " " <> cmpSymbol op <> " " <> renderTerm r

cmpSymbol :: CmpOp -> Text
cmpSymbol = \case
  OpEq -> "="
  OpNe -> "!="
  OpLt -> "<"
  OpLe -> "<="
  OpGt -> ">"
  OpGe -> ">="

-- | A rule or fact as one source line.
renderRule :: Rule -> Text
renderRule (Rule h body)
  | null body = renderAtom h <> "."
  | otherwise = renderAtom h <> " :- " <> T.intercalate ", " (map renderLiteral body) <> "."

-- | A program as source: declarations, then rules in order, then queries.
renderProgram :: Program -> Text
renderProgram (Program ds rs qs) =
  T.unlines (map decl ds ++ map renderRule rs ++ [ "?- " <> renderAtom q <> "." | q <- qs ])
  where
    decl (Decl _ n cols) =
      ".decl " <> n <> "(" <> T.intercalate ", " [c <> ": " <> typeName t | (c, t) <- cols] <> ")"

-- | Facts as source lines sorted by predicate and then tuple, the stable output form of canon's
-- queries.
renderFacts :: Facts -> Text
renderFacts facts =
  T.unlines
    [ renderRule (Rule (Atom noPos p (map TConst t)) [])
    | (p, ts) <- Map.toAscList facts
    , t <- Set.toAscList ts
    ]

-- | One query answer as @X = a, Y = 3@, sorted by variable.
renderBinding :: Binding -> Text
renderBinding b = T.intercalate ", " [v <> " = " <> renderValue x | (v, x) <- Map.toAscList b]
