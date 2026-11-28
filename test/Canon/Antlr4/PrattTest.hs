-- | A rule with a declared operator table is read as a Pratt loop over the table's binding powers,
-- with associativity and non-associativity checked as the Haskell Report checks them, with
-- fixities a program declares for itself, and a grammar without a table reads as before.
-- ref:dec/pratt-tables
module Canon.Antlr4.PrattTest (tests) where

import Canon.Antlr4.Grammar (parseGrammarText)
import Canon.Antlr4.Lex (renderLexError, tokenize)
import Canon.Antlr4.Parse
import Canon.Antlr4.Pratt (grammarWithPratt, prattDeclarations)
import Canon.Antlr4.Syntax (Grammar, Name (..), Position (..))
import Canon.Antlr4.Token (Token (..))
import Canon.Span (Span)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Property, PropertyT, annotate, assert, evalEither, failure, property, withTests, (===))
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
    , testProperty "an operator the table does not name takes the default, and without one is a syntax error" defaultFixity
    , testProperty "operators of a non-associative level chained without parentheses are a located error" nonAssociative
    , testProperty "operators of one level that disagree in associativity are a located error" mixedAssociativity
    , testProperty "a tree turned into events and back is the same tree, labels and alternatives included" eventsRoundTrip
    , testProperty "events keep the names and alternatives a rule's word cannot hold" eventsKeepLargeFields
    , testProperty "a refusal says what it refused" refusalMessages
    , testProperty "a prefix minus has the level of the Report's negation" negation
    , testProperty "a section's operator ends the chain before it" sectionEnd
    , testProperty "the fixities a program declares replace the table's, wherever they stand" programFixities
    , testProperty "a fixity declared for a backquoted operator and a level above the table's are read" backquotedFixity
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

-- | A chain with no default fixity, so an operator it does not name cannot be placed.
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
  RuleNode (Name "atom") _ kids | any isNode kids -> T.concat (map shape kids)
  RuleNode (Name "section") _ kids -> T.unwords (map shape kids)
  TokenNode t -> tokenText t
  _ -> T.concat (map tokenText (treeTokens tree))

-- | Whether a tree is a rule node.
isNode :: ParseTree -> Bool
isNode t = case t of
  RuleNode {} -> True
  _ -> False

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
  -- An operator the table cannot place is a syntax error at it, as the grammar's loop is the table.
  failed <- failureOf strict "start" "1 + 2 % 3"
  failed === Just (3, 7, "%")

noTable :: Property
noTable = withTests 1 $ property $ do
  tree <- parseWith calc "flatStart" "1 + 2 * 3 - 4"
  shape tree === "(1 + 2 * 3 - 4)"

malformed :: Property
malformed = withTests 1 $ property $ do
  let bad = T.unlines ["grammar G;", "x : A ;", "// canon-pratt: x", "//   infixl high +", "A : 'a' ;"]
  isLeft (prattDeclarations bad) === True
  either fst (const 0) (prattDeclarations bad) === 3

-- | A chain with a negation, a non-associative level, a level of the right and one of the left
-- that disagree, and a place for a program's own fixities.
ordered :: Text
ordered =
  T.unlines
    [ "grammar Ordered;"
    , "// canon-pratt: expr"
    , "//   operands atom"
    , "//   operators op"
    , "//   negation 6 -"
    , "//   infixl 6 + -"
    , "//   infixr 6 <>"
    , "//   infixl 7 *"
    , "//   infix 4 == <"
    , "//   declarations infixl infixr infix"
    , "//   infixl 9 default"
    , "expr : '-'? atom (op '-'? atom)* ;"
    , "atom : NUM | ID | '(' expr ')' ;"
    , "op : '+' | '-' | '*' | '==' | '<' | '<>' | SYM | '`' ID '`' ;"
    , "fixity : ('infixl' | 'infixr' | 'infix') NUM? opname (',' opname)* ;"
    , "opname : SYM | '`' ID '`' ;"
    , "item : fixity ';' | expr ';' ;"
    , "start : expr EOF ;"
    , "program : item* EOF ;"
    , "NUM : [0-9]+ ;"
    , "ID : [a-z]+ ;"
    , "SYM : [+*<>=]+ ;"
    , "WS : [ ]+ -> skip ;"
    ]

-- | Where a text fails to parse: the index, the column and the text of the token it fails at.
failureOf :: Text -> Text -> Text -> PropertyT IO (Maybe (Int, Int, Text))
failureOf grammarText start input = do
  plain <- case parseGrammarText grammarText of
    Left err -> annotate (show err) >> failure
    Right g -> pure (g :: Grammar Span)
  g <- evalEither (either (Left . show) Right (grammarWithPratt grammarText plain))
  tokens <- case tokenize g input of
    Left err -> annotate (T.unpack (renderLexError err)) >> failure
    Right ts -> pure ts
  pure $ case parseTokens g (Name start) tokens of
    Left (ParseNoParse (ParseFailure i (Just tok) _)) -> Just (i, positionColumn (tokenPosition tok), tokenText tok)
    _ -> Nothing

nonAssociative :: Property
nonAssociative = withTests 1 $ property $ do
  fine <- parseWith ordered "start" "1 + 2 == 3 + 4"
  shape fine === "((1 + 2) == (3 + 4))"
  -- The second comparison is the error, at its own token, not at the end of the input.
  failureOf ordered "start" "1 == 2 == 3" >>= (=== Just (3, 8, "=="))
  failureOf ordered "start" "1 == 2 < 3" >>= (=== Just (3, 8, "<"))
  failureOf ordered "start" "1 < 2 + 3 == 4 < 5" >>= (=== Just (5, 11, "=="))

-- | The message of a text's failure to parse.
messageOf :: Text -> Text -> Text -> PropertyT IO Text
messageOf grammarText start input = do
  plain <- case parseGrammarText grammarText of
    Left err -> annotate (show err) >> failure
    Right g -> pure (g :: Grammar Span)
  g <- evalEither (either (Left . show) Right (grammarWithPratt grammarText plain))
  tokens <- case tokenize g input of
    Left err -> annotate (T.unpack (renderLexError err)) >> failure
    Right ts -> pure ts
  case parseTokens g (Name start) tokens of
    Left err -> pure (renderParseError err)
    Right _ -> annotate "parsed" >> failure

-- | A refusal says what it refused, not the operands the enclosing rules would have taken.
refusalMessages :: Property
refusalMessages = withTests 1 $ property $ do
  nonAssoc <- messageOf ordered "start" "1 == 2 == 3"
  assert ("1:8: syntax error at " `T.isPrefixOf` nonAssoc)
  assert (": expected an operator of another level, as == (infix 4) is not associative" `T.isSuffixOf` nonAssoc)
  mixed <- messageOf ordered "start" "1 + 2 <> 3"
  assert (": expected an operator of another level, as <> (infixr 6) may not follow an operator of infixl 6" `T.isSuffixOf` mixed)
  minus <- messageOf ordered "start" "1 * - 2"
  assert (": expected an operand, as a prefix - (level 6) may follow only an operator that binds looser than it" `T.isSuffixOf` minus)

mixedAssociativity :: Property
mixedAssociativity = withTests 1 $ property $ do
  -- infixl 6 and infixr 6 may not meet in one chain, in either order.
  failureOf ordered "start" "1 + 2 <> 3" >>= (=== Just (3, 7, "<>"))
  failureOf ordered "start" "1 <> 2 + 3" >>= (=== Just (3, 8, "+"))
  right <- parseWith ordered "start" "1 <> 2 <> 3"
  shape right === "(1 <> (2 <> 3))"
  left <- parseWith ordered "start" "1 + 2 - 3"
  shape left === "((1 + 2) - 3)"

negation :: Property
negation = withTests 1 $ property $ do
  -- The minus is at level 6: it takes a tighter operator's chain, and leaves a looser or equal one.
  tighter <- parseWith ordered "start" "- 1 * 2"
  shape tighter === "(- (1 * 2))"
  equal <- parseWith ordered "start" "- 1 + 2"
  shape equal === "((- 1) + 2)"
  looser <- parseWith ordered "start" "1 == - 2"
  shape looser === "(1 == (- 2))"
  -- An operator of level 6 or more before a minus is an error, as in Haskell 2010.
  failureOf ordered "start" "1 * - 2" >>= (=== Just (2, 5, "-"))
  failureOf ordered "start" "1 + - 2" >>= (=== Just (2, 5, "-"))
  -- Where the minus follows a parenthesis, the operator inside is another expression.
  paren <- parseWith ordered "start" "1 * ( - 2 )"
  shape paren === "(1 * ((- 2)))"

sectionEnd :: Property
sectionEnd = withTests 1 $ property $ do
  -- An operator that has no operand after it is not part of the chain: a rule that takes a
  -- trailing operator, as a section does, reads it.
  tree <- parseWith sections "start" "( 1 + 2 + )"
  shape tree === "( (1 + 2) + )"

-- | A chain inside a section, which takes a trailing operator.
sections :: Text
sections =
  T.unlines
    [ "grammar Sections;"
    , "// canon-pratt: expr"
    , "//   operands atom"
    , "//   operators op"
    , "//   infixl 6 +"
    , "expr : atom (op atom)* ;"
    , "atom : NUM ;"
    , "op : '+' ;"
    , "section : '(' expr op ')' ;"
    , "start : section EOF ;"
    , "NUM : [0-9]+ ;"
    , "WS : [ ]+ -> skip ;"
    ]

programFixities :: Property
programFixities = withTests 1 $ property $ do
  -- Without a declaration an operator of no line takes the default, infixl 9.
  plain <- parseWith ordered "start" "1 +++ 2 +++ 3"
  shape plain === "((1 +++ 2) +++ 3)"
  -- A declaration after the use makes it right-associative, and at level 5 it binds looser than
  -- the plus, so the chain around it reads by the program's fixity, not by position.
  declared <- parseWith ordered "program" "1 +++ 2 +++ 3 ; infixr 5 +++ ;"
  programShapes declared === ["(1 +++ (2 +++ 3))"]
  tighter <- parseWith ordered "program" "infixr 8 +++ ; 1 * 2 +++ 3 +++ 4 ;"
  programShapes tighter === ["(1 * (2 +++ (3 +++ 4)))"]
  -- A declaration of a non-associative operator makes its chain an error.
  failureOf ordered "program" "infix 4 +++ ; 1 +++ 2 +++ 3 ;" >>= (=== Just (7, 23, "+++"))
  -- Several operators in one declaration, with and without a level.
  several <- parseWith ordered "program" "infixr 3 +++, >>> ; 1 +++ 2 >>> 3 ;"
  programShapes several === ["(1 +++ (2 >>> 3))"]

backquotedFixity :: Property
backquotedFixity = withTests 1 $ property $ do
  declared <- parseWith ordered "program" "infixr 7 `div` ; 8 `div` 4 `div` 2 ; infixl 1 `plus` ; 1 `plus` 2 ;"
  programShapes declared === ["(8 `div` (4 `div` 2))", "(1 `plus` 2)"]
  -- A level above nine is read as nine, the Report's highest, so the chain still nests.
  big <- parseWith ordered "program" "infixr 99 `big` ; 1 `big` 2 `big` 3 ;"
  programShapes big === ["(1 `big` (2 `big` 3))"]

-- | The shapes of the expressions of a program's items.
programShapes :: ParseTree -> [Text]
programShapes tree = [shape e | RuleNode _ _ (e@(RuleNode (Name "expr") _ _) : _) <- treeRuleNodes (Name "item") tree]

-- | The events of a tree, which the green tree's builder reads instead of the tree, give back the
-- tree they were made from. ref:dec/event-parser
eventsRoundTrip :: Property
eventsRoundTrip = withTests 1 $ property $ do
  tree <- parseWith ordered "program" "infixr 5 +++ ; 1 +++ 2 * ( 3 ) ; - 4 == 5 ;"
  eventsTreeOfTokens (treeEvents tree) (treeTokens tree) === tree
  flat <- parseWith calc "flatStart" "1 + 2 * 3 - 4"
  eventsTreeOfTokens (treeEvents flat) (treeTokens flat) === flat
  -- A label is an element of its own, and a lone token is an event.
  let labelled = RuleNode (Name "r") 2 [Labeled "why" (RuleNode (Name "a") 0 []), TokenNode (head (treeTokens tree))]
  eventsTreeOfTokens (treeEvents labelled) (treeTokens labelled) === labelled

-- | A rule whose name's number or alternative does not fit the one word a rule's events begin with,
-- as an error node's alternative, which is its number, may not, and the alternative of minus one a
-- repair makes, come back as they went in. ref:dec/event-parser
eventsKeepLargeFields :: Property
eventsKeepLargeFields = withTests 1 $ property $ do
  let token = Token (Name "T") "x" 0 1 (Name "DEFAULT_TOKEN_CHANNEL") (Position 1 1)
      alternatives = cycle [-1, 0, 65533, 65534, 65535, 70000, 1073741824]
      rules = [RuleNode (Name (T.pack ("n" ++ show i))) a [Labeled "why" (RuleNode (Name "leaf") a [TokenNode token])] | (i, a) <- zip [0 :: Int .. 20000] alternatives]
      tree = RuleNode (Name "root") (-1) (rules ++ [TokenNode token])
  eventsTreeOfTokens (treeEvents tree) (treeTokens tree) === tree
