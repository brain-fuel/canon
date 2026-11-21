-- | A rule with a declared operator table groups its flat chain of operands and operators by the
-- table's binding powers, and a grammar without one reads as before. ref:DEC-pratt-tables
module Canon.Antlr4.PrattTest (tests) where

import Canon.Antlr4.Grammar (parseGrammarText)
import Canon.Antlr4.Lex (renderLexError, tokenize)
import Canon.Antlr4.Parse
import Canon.Antlr4.Pratt (grammarWithPratt, prattDeclarations)
import Canon.Antlr4.Syntax (Grammar, Name (..))
import Canon.Antlr4.Token (Token (..))
import Canon.Span (Span)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Property, PropertyT, annotate, evalEither, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "pratt"
    [ testProperty "a left-associative chain nests to the left and a higher level binds tighter" leftAndLevels
    , testProperty "a right-associative operator nests to the right" rightAssociative
    , testProperty "prefix and postfix operators take their operand by their powers" prefixAndPostfix
    , testProperty "an operator the table does not name takes the default" defaultFixity
    , testProperty "a rule without a table is read flat as before" noTable
    , testProperty "a malformed declaration is refused with its line" malformed
    ]

-- | The grammar the chain cases read: one chain rule with a table, and a copy with none.
calc :: Text
calc =
  T.unlines
    [ "grammar Calc;"
    , "// canon-pratt: expr"
    , "//   operands atom"
    , "//   operators op"
    , "//   infixl 1 + -"
    , "//   infixl 2 * /"
    , "//   infixr 3 ^"
    , "//   infixl 0 default"
    , "// prose that follows a table is not part of it"
    , "expr : atom (op atom)* ;"
    , "flat : atom (op atom)* ;"
    , "atom : NUM ;"
    , "op : PLUS | MINUS | STAR | SLASH | CARET | OTHER ;"
    , "start : expr EOF ;"
    , "flatStart : flat EOF ;"
    , "PLUS : '+' ;"
    , "MINUS : '-' ;"
    , "STAR : '*' ;"
    , "SLASH : '/' ;"
    , "CARET : '^' ;"
    , "OTHER : '%' ;"
    , "NUM : [0-9]+ ;"
    , "WS : [ ]+ -> skip ;"
    ]

-- | A chain whose prefix and postfix operators are tokens of the rule.
affix :: Text
affix =
  T.unlines
    [ "grammar Affix;"
    , "// canon-pratt: expr"
    , "//   operands NUM"
    , "//   operators tokens"
    , "//   infixl 1 +"
    , "//   infixl 6 *"
    , "//   prefix 4 ~"
    , "//   postfix 5 !"
    , "expr : '~'* NUM '!'* (('+' | '*') '~'* NUM '!'*)* ;"
    , "start : expr EOF ;"
    , "NUM : [0-9]+ ;"
    , "WS : [ ]+ -> skip ;"
    ]

-- | A chain with no default fixity, so an operator it does not name is not groupable.
strict :: Text
strict =
  T.unlines
    [ "grammar Strict;"
    , "// canon-pratt: expr"
    , "//   operands atom"
    , "//   operators op"
    , "//   infixl 1 +"
    , "expr : atom (op atom)* ;"
    , "atom : NUM ;"
    , "op : PLUS | OTHER ;"
    , "start : expr EOF ;"
    , "PLUS : '+' ;"
    , "OTHER : '%' ;"
    , "NUM : [0-9]+ ;"
    , "WS : [ ]+ -> skip ;"
    ]

parseWith :: Text -> Text -> Text -> PropertyT IO ParseTree
parseWith grammarText start input = do
  plain <- case parseGrammarText grammarText of
    Left err -> annotate (show err) >> failure
    Right g -> pure (g :: Grammar Span)
  g <- evalEither (either (Left . show) Right (grammarWithPratt grammarText plain))
  tokens <- case tokenize g input of
    Left err -> annotate (T.unpack (renderLexError err)) >> failure
    Right ts -> pure ts
  case parseTokens g (Name start) tokens of
    Left err -> annotate (T.unpack (renderParseError err)) >> failure
    Right tree -> pure tree

-- | A tree as brackets: a node of a chain rule is a pair of parentheses round its children, so
-- the grouping reads at a glance, and anything else is its tokens' text.
shape :: ParseTree -> Text
shape tree = case tree of
  RuleNode (Name n) _ kids | n `elem` ["expr", "flat"] -> "(" <> T.unwords (map shape kids) <> ")"
  RuleNode (Name n) _ (child : _) | n `elem` ["start", "flatStart"] -> shape child
  TokenNode t -> tokenText t
  _ -> T.concat (map tokenText (treeTokens tree))

leftAndLevels :: Property
leftAndLevels = withTests 1 $ property $ do
  tree <- parseWith calc "start" "1 + 2 * 3 - 4"
  shape tree === "((1 + (2 * 3)) - 4)"
  chain <- parseWith calc "start" "1 - 2 - 3 - 4"
  shape chain === "(((1 - 2) - 3) - 4)"
  single <- parseWith calc "start" "7"
  shape single === "(7)"

rightAssociative :: Property
rightAssociative = withTests 1 $ property $ do
  tree <- parseWith calc "start" "2 ^ 3 ^ 4 * 5"
  shape tree === "((2 ^ (3 ^ 4)) * 5)"

prefixAndPostfix :: Property
prefixAndPostfix = withTests 1 $ property $ do
  tree <- parseWith affix "start" "~ 1 ! + 2 * 3 !"
  -- The postfix level 5 binds tighter than the prefix level 4 but looser than the infix level 6.
  shape tree === "((~ (1 !)) + ((2 * 3) !))"

defaultFixity :: Property
defaultFixity = withTests 1 $ property $ do
  tree <- parseWith calc "start" "1 % 2 % 3"
  shape tree === "((1 % 2) % 3)"
  -- A chain with an operator the table cannot place stays as the grammar read it.
  flatTree <- parseWith strict "start" "1 + 2 % 3"
  shape flatTree === "(1 + 2 % 3)"

noTable :: Property
noTable = withTests 1 $ property $ do
  tree <- parseWith calc "flatStart" "1 + 2 * 3 - 4"
  shape tree === "(1 + 2 * 3 - 4)"

malformed :: Property
malformed = withTests 1 $ property $ do
  let bad = T.unlines ["grammar G;", "x : A ;", "// canon-pratt: x", "//   infixl high +", "A : 'a' ;"]
  isLeft (prattDeclarations bad) === True
  either fst (const 0) (prattDeclarations bad) === 3
