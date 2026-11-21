-- | A Haskell program's own fixities, from its declarations and from the modules it imports,
-- decide how its operator chains group, and where a module cannot be resolved the grammar's
-- default is used. ref:DEC-pratt-tables
module Canon.FixityTest (tests) where

import Canon.Antlr4.Interpret (Interpreter, InterpretError (..), interpretText, loadInterpreter, withImportedFixities)
import Canon.Antlr4.Parse (ParseError (..), ParseFailure (..), ParseTree (..), treeRuleNodes, treeTokens)
import Canon.Antlr4.Pratt (Assoc (..))
import Canon.Antlr4.Syntax (Name (..))
import Canon.Antlr4.Token (Token (..))
import Canon.Fixity (ModuleFacts (..), importedFixities, moduleFacts)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Property, PropertyT, annotate, evalIO, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "program fixities"
    [ testProperty "the base table groups a chain and a prefix minus as the Report does" baseTable
    , testProperty "chains the Report rejects are located syntax errors" rejected
    , testProperty "a fixity declared after its use, and one for a backquoted name, regroup the chain" declaredHere
    , testProperty "a module's facts are read from its text, not from its comments or strings" factsFromText
    , testProperty "fixities pass through export lists, imports lists, hiding and re-exports" passThrough
    , testProperty "an imported fixity regroups the importing module and an unresolved import falls back to infixl 9" importedChain
    ]

haskell :: PropertyT IO Interpreter
haskell = do
  loaded <- evalIO (loadInterpreter "grammars/haskell/canonically_commented/HaskellLexer.g4" "grammars/haskell/canonically_commented/HaskellParser.g4")
  either (\e -> annotate (show e) >> failure) pure loaded

-- | The grouping of the first infix expression after an equals sign, as brackets.
rhsShape :: Interpreter -> FilePath -> Text -> PropertyT IO Text
rhsShape interpreter path source = case interpretText interpreter (Name "module") path source of
  Left err -> annotate (show err) >> failure
  Right tree -> case [e | r <- treeRuleNodes (Name "rhs") tree, e <- take 1 (treeRuleNodes (Name "infixexp") r)] of
    (e : _) -> pure (bracket e)
    [] -> annotate "no right-hand side" >> failure

bracket :: ParseTree -> Text
bracket tree = case tree of
  RuleNode (Name "infixexp") _ kids -> "(" <> T.unwords (map bracket kids) <> ")"
  RuleNode (Name "qop") _ _ -> T.concat (map tokenText (treeTokens tree))
  _ -> T.unwords (map tokenText (treeTokens tree))

-- | The index, line and column and text of the token a file fails at.
failureAt :: Interpreter -> Text -> PropertyT IO (Maybe (Int, Text))
failureAt interpreter source = pure $ case interpretText interpreter (Name "module") "T.hs" source of
  Left (InterpretParseError _ (ParseNoParse (ParseFailure _ (Just tok) _))) -> Just (fromIntegral' (tokenStart tok), tokenText tok)
  _ -> Nothing
  where
    fromIntegral' = id

withBody :: Text -> Text
withBody body = T.unlines ["module T where", "", body]

baseTable :: Property
baseTable = withTests 1 . property $ do
  i <- haskell
  rhsShape i "T.hs" (withBody "x = a + b * c ^ d ^ e") >>= (=== "(a + (b * (c ^ (d ^ e))))")
  rhsShape i "T.hs" (withBody "x = - a ^ 2") >>= (=== "(- (a ^ 2))")
  rhsShape i "T.hs" (withBody "x = - a + b") >>= (=== "((- a) + b)")
  rhsShape i "T.hs" (withBody "x = - a * b") >>= (=== "(- (a * b))")
  rhsShape i "T.hs" (withBody "x = a == - b") >>= (=== "(a == (- b))")
  rhsShape i "T.hs" (withBody "x = a . b . c") >>= (=== "(a . (b . c))")
  rhsShape i "T.hs" (withBody "x = a ++ b : c * d") >>= (=== "(a ++ (b : (c * d)))")
  -- An operator the table does not name is infixl 9.
  rhsShape i "T.hs" (withBody "x = a <+> b <+> c") >>= (=== "((a <+> b) <+> c)")
  rhsShape i "T.hs" (withBody "x = a `foo` b `foo` c") >>= (=== "((a `foo` b) `foo` c)")
  -- The fixity of an operator no table or declaration names is a guess, so it is never found to
  -- disagree with another operator of its level, and a minus may follow it: the real fixity of an
  -- operator of a package may be anything.
  rhsShape i "T.hs" (withBody "x = a `foo` b . c") >>= (=== "(a `foo` (b . c))")
  rhsShape i "T.hs" (withBody "x = a <+> - b") >>= (=== "(a <+> (- b))")

rejected :: Property
rejected = withTests 1 . property $ do
  i <- haskell
  -- Haskell 2010: a prefix minus after an operator of level 6 or more, and a chain of operators of
  -- a non-associative level, or of one level with two associativities, are errors, at the second
  -- operator.
  let source body = withBody body
      offset body op = T.length (fst (T.breakOn op (source body)))
  failureAt i (source "x = a * - b") >>= (=== Just (offset "x = a * - b" "- b", "-"))
  failureAt i (source "x = a + - b") >>= (=== Just (offset "x = a + - b" "- b", "-"))
  failureAt i (source "x = a == b == c") >>= (=== Just (offset "x = a == b == c" "== c", "=="))
  failureAt i (source "x = a == b /= c") >>= (=== Just (offset "x = a == b /= c" "/= c", "/="))
  failureAt i (source "x = a + b <> c") >>= (=== Just (offset "x = a + b <> c" "<> c", "<>"))
  failureAt i (source "y = a == b\nx = a < b") >>= (=== Nothing)

declaredHere :: Property
declaredHere = withTests 1 . property $ do
  i <- haskell
  rhsShape i "T.hs" (withBody "x = a <+> b <+> c\ninfixr 5 <+>") >>= (=== "(a <+> (b <+> c))")
  rhsShape i "T.hs" (withBody "infixr 5 `plus`\nx = a `plus` b `plus` c") >>= (=== "(a `plus` (b `plus` c))")
  -- The declaration replaces a base fixity for that file.
  rhsShape i "T.hs" (withBody "infixr 7 *\nx = a * b * c") >>= (=== "(a * (b * c))")
  -- An operator in a class body counts, a declaration with no level is level 9, and a list of operators
  -- shares the level.
  rhsShape i "T.hs" (withBody "class C a where\n  infixr 4 <@>, <#>\n  (<@>) :: a -> a -> a\nx = a <@> b <#> c") >>= (=== "(a <@> (b <#> c))")
  rhsShape i "T.hs" (withBody "infixr <&&>\nx = a <&&> b <&&> c") >>= (=== "(a <&&> (b <&&> c))")
  -- A non-associative declaration makes the chain an error.
  failureAt i (withBody "infix 4 <~>\nx = a <~> b <~> c") >>= \r -> fmap snd r === Just "<~>"

factsFromText :: Property
factsFromText = withTests 1 . property $ do
  let facts =
        moduleFacts
          ( T.unlines
              [ "{-# LANGUAGE CPP #-}"
              , "-- infixl 1 fake"
              , "{- infixr 2 alsoFake {- nested -} -}"
              , "module Data.Thing (Thing (..), (<+>), module Other, helper) where"
              , "import qualified Data.Map as M"
              , "import Other hiding ((<->))"
              , "import Lib (Lib (..), (+++))"
              , "s = \"infixl 3 inString\""
              , "infixr 5 <+>, `helper`"
              , "infixl 6 +++"
              , "infix 4 ***"
              , "class K a where"
              , "  infixr 3 &&&"
              ]
          )
  factsName facts === Just "Data.Thing"
  factsDeclared facts
    === Map.fromList
      [ ("<+>", (RightAssoc, 5))
      , ("`helper`", (RightAssoc, 5))
      , ("+++", (LeftAssoc, 6))
      , ("***", (NonAssoc, 4))
      , ("&&&", (RightAssoc, 3))
      ]
  map (\_ -> ()) (factsImports facts) === [(), (), ()]

source :: Text -> Text -> Text
source name body = T.unlines ["module " <> name, body]

passThrough :: Property
passThrough = withTests 1 . property $ do
  let a = source "A (op1, (<+>)) where" "infixr 5 <+>\ninfixl 6 <->\ninfixr 4 `op1`"
      b = source "B (module A, (<*>>)) where" "import A\ninfixr 3 <*>>"
      c = source "C where" "import B\nimport qualified A as Q hiding (op1)\nx = 1"
      d = source "D where" "import A ((<->))\nimport B ((<+>))\nx = 1"
      e = source "E where" "import Missing\nimport A (op1)\nx = 1"
      project = [("src/A.hs", a), ("src/B.hs", b), ("src/C.hs", c), ("src/D.hs", d), ("src/E.hs", e)]
      env = importedFixities project
      look path = Map.findWithDefault Map.empty path env
  -- A lists only <+> and op1 in its export list: <-> is not exported, <+> and `op1` are.
  Map.keys (look "src/B.hs") === ["<+>", "`op1`"]
  -- C gets B's exports: what B re-exports of A, which is all of A's, and its own <*>>.
  Map.keys (look "src/C.hs") === ["<*>>", "<+>", "`op1`"]
  -- D's import of A lists <-> which A does not export, and its import of B lists one of A's.
  Map.keys (look "src/D.hs") === ["<+>"]
  -- E's unresolved import brings nothing and its import list picks `op1`.
  Map.keys (look "src/E.hs") === ["`op1`"]

importedChain :: Property
importedChain = withTests 1 . property $ do
  i <- haskell
  let a = T.unlines ["module A ((<+>)) where", "infixr 5 <+>", "(<+>) :: Int -> Int -> Int", "a <+> b = a"]
      b = T.unlines ["module B where", "import A", "x = a <+> b <+> c"]
      lone = T.unlines ["module B where", "import Missing", "x = a <+> b <+> c"]
      withProject = withImportedFixities (importedFixities [("A.hs", a), ("B.hs", b)]) i
  rhsShape withProject "B.hs" b >>= (=== "(a <+> (b <+> c))")
  -- Without the module among the project's, the chain takes the grammar's default.
  rhsShape withProject "Lone.hs" lone >>= (=== "((a <+> b) <+> c)")
  rhsShape i "B.hs" b >>= (=== "((a <+> b) <+> c)")
