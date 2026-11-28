-- | The shared vocabulary of canon's rules engine: terms, atoms, rules, programs, facts, and the one
-- error type every stage reports, so the parser, the checks, and the evaluator agree on what they
-- pass to each other. ref:dec/datalog-syntax
module Canon.Datalog.Syntax
  ( Pos (..)
  , noPos
  , Predicate
  , Variable
  , Value (..)
  , ValueType (..)
  , typeOfValue
  , typeName
  , Term (..)
  , Atom (..)
  , CmpOp (..)
  , Literal (..)
  , literalPos
  , Rule (..)
  , Decl (..)
  , Program (..)
  , emptyProgram
  , Tuple
  , Facts
  , Binding
  , ErrorKind (..)
  , DatalogError (..)
  , renderError
  , atomVariables
  , termVariables
  , eraseLocations
  ) where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T

-- | A line and column, both counted from one, so every error can say where the source went wrong.
data Pos = Pos {posLine :: !Int, posColumn :: !Int}
  deriving (Eq, Ord, Show)

-- | The position of a program built in code rather than parsed, which has no source to point at.
noPos :: Pos
noPos = Pos 0 0

-- | A predicate name, a lowercase identifier in the source.
type Predicate = Text

-- | A variable name, an identifier that starts with an uppercase letter.
type Variable = Text

-- | A ground value. Symbols, strings, and numbers are distinct kinds, so a declared type can say
-- which a column holds and a symbol never equals the string with the same letters.
-- ref:dec/datalog-syntax
data Value
  = VSymbol !Text
  | VString !Text
  | VNumber !Integer
  deriving (Eq, Ord, Show)

-- | The three column types a declaration may name, matching Soufflé's symbol, string, and number
-- split of its text and integer types. ref:dec/datalog-syntax
data ValueType = TypeSymbol | TypeString | TypeNumber
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The type a value has, which the type check compares against declarations.
typeOfValue :: Value -> ValueType
typeOfValue = \case
  VSymbol _ -> TypeSymbol
  VString _ -> TypeString
  VNumber _ -> TypeNumber

-- | The source spelling of a type, shared by the parser, the printer, and error messages.
typeName :: ValueType -> Text
typeName = \case
  TypeSymbol -> "symbol"
  TypeString -> "string"
  TypeNumber -> "number"

-- | An argument of an atom: a variable, a constant, or the wildcard that matches anything and binds
-- nothing.
data Term = TVar Variable | TConst Value | TWild
  deriving (Eq, Ord, Show)

-- | A predicate applied to terms, with the position it was written at for error messages.
data Atom = Atom {atomPos :: Pos, atomPredicate :: Predicate, atomArgs :: [Term]}
  deriving (Eq, Show)

-- | The comparison built-ins, which filter bindings and never bind.
data CmpOp = OpEq | OpNe | OpLt | OpLe | OpGt | OpGe
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A body element: a positive atom, a negated atom, or a comparison.
data Literal
  = LitPos Atom
  | LitNeg Atom
  | LitCmp Pos CmpOp Term Term
  deriving (Eq, Show)

-- | Where a body literal starts, for errors about it.
literalPos :: Literal -> Pos
literalPos = \case
  LitPos a -> atomPos a
  LitNeg a -> atomPos a
  LitCmp p _ _ _ -> p

-- | A head and a body. A rule with no body is a fact.
data Rule = Rule {ruleHead :: Atom, ruleBody :: [Literal]}
  deriving (Eq, Show)

-- | An optional declaration of a predicate's column names and types.
data Decl = Decl {declPos :: Pos, declName :: Predicate, declColumns :: [(Text, ValueType)]}
  deriving (Eq, Show)

-- | Declarations, rules (facts included), and queries, each in source order.
data Program = Program
  { programDecls :: [Decl]
  , programRules :: [Rule]
  , programQueries :: [Atom]
  }
  deriving (Eq, Show)

-- | The program with nothing in it, the unit of combining programs.
emptyProgram :: Program
emptyProgram = Program [] [] []

-- | One row of a relation.
type Tuple = [Value]

-- | Every relation as a set of tuples, so results are sets and never depend on derivation order.
type Facts = Map Predicate (Set Tuple)

-- | A query answer: each variable of the queried atom with the value it took.
type Binding = Map Variable Value

-- | Which stage rejected the program, so a caller can tell a typo from a design error.
data ErrorKind
  = SyntaxError
  | ArityError
  | SafetyError
  | TypeError
  | StratificationError
  | FactError
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A rejection with its kind, its position when the source has one, and a message that says what
-- was expected.
data DatalogError = DatalogError
  { errorKind :: ErrorKind
  , errorPos :: Maybe Pos
  , errorMessage :: Text
  }
  deriving (Eq, Show)

-- | The message as one line, @line:column: kind: message@, which is the form a person reads.
renderError :: DatalogError -> Text
renderError (DatalogError kind pos msg) =
  maybe "" (\(Pos l c) -> T.pack (show l) <> ":" <> T.pack (show c) <> ": ") pos
    <> kindName kind
    <> ": "
    <> msg
  where
    kindName = \case
      SyntaxError -> "syntax"
      ArityError -> "arity"
      SafetyError -> "safety"
      TypeError -> "type"
      StratificationError -> "stratification"
      FactError -> "fact"

-- | The variables of one term, which the safety check collects.
termVariables :: Term -> [Variable]
termVariables = \case
  TVar v -> [v]
  _ -> []

-- | The variables of an atom, in argument order.
atomVariables :: Atom -> [Variable]
atomVariables = concatMap termVariables . atomArgs

-- | The program with every position cleared, so two programs compare by meaning, which the
-- print-then-parse round trip needs.
eraseLocations :: Program -> Program
eraseLocations (Program ds rs qs) =
  Program
    [d {declPos = noPos} | d <- ds]
    [Rule (atom (ruleHead r)) (map lit (ruleBody r)) | r <- rs]
    (map atom qs)
  where
    atom a = a {atomPos = noPos}
    lit = \case
      LitPos a -> LitPos (atom a)
      LitNeg a -> LitNeg (atom a)
      LitCmp _ o l r -> LitCmp noPos o l r
