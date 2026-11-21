-- | A file the grammar cannot read still has a tree: the tokens it could not read are error nodes,
-- each error says where it is and what was expected, the declarations after it are still units, and
-- the tree prints the file's bytes back. ref:DEC-resilient-recovery
module Canon.Antlr4.ResilientTest (tests) where

import Canon.Antlr4.Grammar (parseGrammarText)
import Canon.Antlr4.Interpret (Interpreter)
import Canon.Antlr4.Lex (LexError (..), LexRepair (..), buildLexerTable, noHooks, tokenizeResilientWith)
import Canon.Antlr4.Syntax (Grammar)
import Canon.Antlr4.Token (Token (..), unlexableTokenName)
import Canon.Span (Span)
import Canon.Config (Config (..))
import Canon.IR.Build (Built (..))
import Canon.IR.Green
import Canon.IR.Load (greenOfText)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), loadProject, projectInterpreters)
import Data.Char (isDigit)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Property, PropertyT, annotate, assert, evalIO, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "resilient parse"
    ( [testProperty ("a broken " ++ caseName c ++ " file keeps its bytes, locates the error and still has the units after it") (checkCase c) | c <- cases]
        ++ [testProperty ("the units that survive an error in " ++ caseName c ++ " keep the hashes they have without it") (survivorsKeepHashes c) | c <- cases]
        ++ [ testProperty "a file with two errors reports both and keeps the units between and after them" twoErrors
           , testProperty "a file that parses has no error node" noErrors
           , testProperty "an error names what the grammar expected in the order a reader needs" expectedSet
           , testProperty "the lexer sets aside the smallest span no rule reads and goes on" lexerSpans
           , testProperty "a repair does not take a span across the start of a declaration" repairsStayInsideDeclarations
           ]
    )

-- | A language, a file in one of the corpus projects, its text with deliberate errors, the same text
-- mended, the lines the errors may be reported at, the phrase every message holds, and the units that
-- must survive with the hashes they have in the mended text.
data Case = Case
  { caseName :: String
  , caseProject :: FilePath
  , caseFile :: FilePath
  , caseSource :: Text
  , caseMended :: Text
  , caseLines :: [Int]
  , caseMessage :: Text
  , caseUnits :: [Text]
  }

-- | A case whose text is mended by replacing a fragment.
mended :: String -> FilePath -> FilePath -> [Text] -> (Text, Text) -> [Int] -> Text -> [Text] -> Case
mended name project file ls (broken, fixed) = Case name project file source (T.replace broken fixed source)
  where
    source = T.unlines ls

syntax :: Text
syntax = "syntax error at"

lexical :: Text
lexical = "lexical error"

cases :: [Case]
cases =
  [ mended "Haskell" "." "Broken.hs" ["module Broken where", "", "alpha :: Int", "alpha = 1", "", "beta :: Int", "beta = 2 +", "", "gamma :: Int", "gamma = 3"] ("2 +", "2") [7, 8, 9] syntax ["alpha", "gamma"]
  , mended "Java" "lang_samples/java-gson" "Broken.java" ["public class Broken {", "    int alpha() { return 1; }", "    int beta() { return 2 + ; }", "    int gamma() { return 3; }", "}"] ("2 + ;", "2;") [3] syntax ["alpha", "gamma"]
  , mended "Python" "lang_samples/python-itsdangerous" "broken.py" ["def alpha():", "    return 1", "", "def beta():", "    return 2 +", "", "def gamma():", "    return 3"] ("2 +", "2") [5, 6] syntax ["alpha", "gamma"]
  , mended "Go" "lang_samples/go-uuid" "broken.go" ["package broken", "", "func alpha() int { return 1 }", "", "func beta() int { return 2 + }", "", "func gamma() int { return 3 }"] ("2 + }", "2 }") [5] syntax ["alpha", "gamma"]
  , mended "Rust" "lang_samples/rust-scopeguard" "broken.rs" ["fn alpha() -> i32 { 1 }", "", "fn beta() -> i32 { 2 + }", "", "fn gamma() -> i32 { 3 }"] ("2 + }", "2 }") [3] syntax ["alpha", "gamma"]
  , mended "JavaScript" "lang_samples/javascript-chalk" "broken.js" ["function alpha() { return 1; }", "function beta() { return 2 +; }", "function gamma() { return 3; }"] ("2 +;", "2;") [2] syntax ["alpha", "gamma"]
  , mended "C#" "lang_samples/csharp-guardclauses" "Broken.cs" ["class Broken", "{", "    int Alpha() { return 1; }", "    int Beta() { return 2 + ; }", "    int Gamma() { return 3; }", "}"] ("2 + ;", "2;") [4] syntax ["Alpha", "Gamma"]
  , -- Kotlin's newline rules once let the repair take the closing brace of the broken function, so the
    -- next function became a local one and gamma was lost.
    mended "Kotlin" "lang_samples/kotlin-turbine" "Broken.kt" ["fun alpha(): Int {", "    return 1", "}", "", "fun beta(): Int {", "    return (2 +", "}", "", "fun gamma(): Int {", "    return 3", "}"] ("(2 +\n", "(2)\n") [7] syntax ["alpha", "gamma"]
  , -- An error that spans lines, with several declarations after it.
    mended "Kotlin, several after" "lang_samples/kotlin-turbine" "Several.kt" ["fun alpha(): Int {", "    return foo(1,", "                2 +", "}", "", "fun beta(): Int {", "    return 2", "}", "", "fun gamma(): Int {", "    return 3", "}", "", "class Delta {", "    fun epsilon(): Int = 4", "}"] ("foo(1,\n                2 +\n", "foo(1,\n                2)\n") [4] syntax ["beta", "gamma", "Delta", "epsilon"]
  , mended "Java, several after" "lang_samples/java-gson" "Several.java" ["public class Several {", "    int alpha() { return 1; }", "    int beta() { return (2 +", "    }", "    int gamma() { return 3; }", "    int delta() { return 4; }", "    int epsilon() { return 5; }", "}"] ("(2 +\n", "(2);\n") [3, 4] syntax ["alpha", "gamma", "delta", "epsilon"]
  , mended "Python, several after" "lang_samples/python-itsdangerous" "several.py" ["def alpha():", "    return 1", "", "def beta():", "    return foo(1,", "                2 +)", "", "def gamma():", "    return 3", "", "class Delta:", "    def epsilon(self):", "        return 4"] ("2 +)", "2)") [6] syntax ["alpha", "gamma", "Delta", "epsilon"]
  , mended "Go, several after" "lang_samples/go-uuid" "several.go" ["package several", "", "func alpha() int { return 1 }", "", "func beta() int {", "\treturn foo(1,", "\t\t2 +", "}", "", "func gamma() int { return 3 }", "", "func delta() int { return 4 }"] ("foo(1,\n\t\t2 +\n", "foo(1,\n\t\t2)\n") [7, 8] syntax ["alpha", "gamma", "delta"]
  , -- A bracket or a template the lexer finds open at a line that starts a declaration at the left
    -- margin is closed there, as an error, and the declarations after it are read with their layout.
    mended "Python, an unclosed parenthesis" "lang_samples/python-itsdangerous" "unclosed.py" ["def alpha():", "    return 1", "", "def beta():", "    return foo(1,", "                2 +", "", "def gamma():", "    return 3", "", "@decorated", "def delta():", "    return 4", "", "class Epsilon:", "    def zeta(self):", "        return 6"] ("foo(1,\n                2 +\n", "foo(1,\n                2)\n") [5, 6, 7, 8] syntax ["alpha", "gamma", "delta", "Epsilon", "zeta"]
  , mended "JavaScript, an unterminated template" "lang_samples/javascript-chalk" "unclosed.js" ["function alpha() { return 1; }", "const text = `never closed", "function beta() { return 2; }", "function gamma() { return 3; }", "class Delta { epsilon() { return 5; } }"] ("`never closed", "`never closed`") [2, 3] lexical ["alpha", "beta", "gamma", "Delta"]
  , -- Source no lexer rule reads, and a closing parenthesis with nothing open, are set aside by
    -- themselves and the declarations around them are units.
    mended "Kotlin, a stray parenthesis" "lang_samples/kotlin-turbine" "Stray.kt" ["fun alpha(): Int {", "    return 1", "}", "", ")", "", "fun beta(): Int {", "    return 2", "}", "", "fun gamma(): Int {", "    return 3", "}"] (")\n\nfun beta", "\nfun beta") [5] lexical ["alpha", "beta", "gamma"]
  , mended "Java, unreadable characters" "lang_samples/java-gson" "Stray.java" ["public class Stray {", "    int alpha() { return 1; }", "    # ` ", "    int beta() { return 2; }", "    int gamma() { return 3; }", "}"] ("    # ` \n", "") [3] lexical ["alpha", "beta", "gamma"]
  , mended "Go, unreadable characters" "lang_samples/go-uuid" "stray.go" ["package stray", "", "func alpha() int { return 1 }", "", "# ` \183", "", "func beta() int { return 2 }", "", "func gamma() int { return 3 }"] ("# ` \183\n\n", "") [5] lexical ["alpha", "beta", "gamma"]
  , mended "Rust, unreadable characters" "lang_samples/rust-scopeguard" "stray.rs" ["fn alpha() -> i32 { 1 }", "", "` \183", "", "fn beta() -> i32 { 2 }", "", "fn gamma() -> i32 { 3 }"] ("` \183\n\n", "") [3] lexical ["alpha", "beta", "gamma"]
  , mended "C#, unreadable characters" "lang_samples/csharp-guardclauses" "Stray.cs" ["class Stray", "{", "    int Alpha() { return 1; }", "    ` \164 #", "    int Beta() { return 2; }", "    int Gamma() { return 3; }", "}"] ("    ` \164 #\n", "") [4] lexical ["Alpha", "Beta", "Gamma"]
  ]

-- | The interpreter and language of a file in a corpus project.
languageOf :: FilePath -> FilePath -> PropertyT IO (Interpreter, Text, FilePath)
languageOf project file = do
  loaded <- evalIO (loadProject project)
  p <- either (const failure) pure loaded
  interpreters <- evalIO (projectInterpreters p)
  case profileForPath (configLanguages (projectConfig p)) file of
    Just (lang, _) | Just (Right interpreter) <- Map.lookup lang interpreters -> pure (interpreter, lang, project)
    _ -> failure

-- | The tree of a text read as a file of the project, or the failure.
treeOf :: FilePath -> FilePath -> Text -> PropertyT IO Green
treeOf project file source = do
  loaded <- evalIO (loadProject project)
  p <- either (const failure) pure loaded
  (interpreter, lang, _) <- languageOf project file
  profile <- maybe failure (pure . snd) (profileForPath (configLanguages (projectConfig p)) file)
  case greenOfText interpreter lang profile file file source of
    Left err -> annotate (T.unpack err) >> failure
    Right built -> pure (builtGreen built)

-- | The messages of the error nodes of a tree, in order.
errorMessages :: Green -> [Text]
errorMessages g = case greenBody g of
  Error message kids -> message : concatMap errorMessages kids
  Node _ _ kids -> concatMap errorMessages kids
  Leaf {} -> []

-- | The line a message starts with, as "line:column: ...".
messageLine :: Text -> Maybe Int
messageLine message = case T.span isDigit message of
  (digits, rest) | not (T.null digits), ":" `T.isPrefixOf` rest -> Just (read (T.unpack digits))
  _ -> Nothing

unitNames :: Green -> [Text]
unitNames g = [unitName u | (u, _) <- units g]

checkCase :: Case -> Property
checkCase c = withTests 1 . property $ do
  g <- treeOf (caseProject c) (caseFile c) (caseSource c)
  render g === caseSource c
  let messages = errorMessages g
  annotate (show messages)
  assert (not (null messages))
  assert (all (\m -> caseMessage c `T.isInfixOf` m && (caseMessage c == lexical || "expected" `T.isInfixOf` m)) messages)
  assert (all (maybe False (`elem` caseLines c) . messageLine) messages)
  let names = unitNames g
  annotate (show names)
  assert (all (`elem` names) (caseUnits c))

-- | The units that survive an error have the hashes they have where the text has no error: the
-- recovery leaves each declaration after it, and each before it, as the grammar reads it alone.
survivorsKeepHashes :: Case -> Property
survivorsKeepHashes c = withTests 1 . property $ do
  broken <- treeOf (caseProject c) (caseFile c) (caseSource c)
  good <- treeOf (caseProject c) (caseFile c) (caseMended c)
  errorMessages good === []
  let hashes g = Map.fromList [(unitName u, hashHex (semanticHash h)) | (u, h) <- units g]
      brokenHashes = hashes broken
      goodHashes = hashes good
  annotate (show (Map.keys brokenHashes))
  mapM_ (\name -> (name, Map.lookup name brokenHashes) === (name, Map.lookup name goodHashes)) (caseUnits c)
  -- And nothing the error left is a unit the mended text lacks, except the broken declaration's own.
  assert (all (`Map.member` goodHashes) (Map.keys brokenHashes))

twoErrors :: Property
twoErrors = withTests 1 . property $ do
  let source = T.unlines ["public class Twice {", "    int alpha() { return 1; }", "    int beta() { return 2 + ; }", "    int gamma() { return 3; }", "    int delta() { return ( 4; }", "    int omega() { return 5; }", "}"]
  g <- treeOf "lang_samples/java-gson" "Twice.java" source
  render g === source
  let messages = errorMessages g
  annotate (show messages)
  fmap messageLine messages === [Just 3, Just 5]
  assert (all (`elem` unitNames g) ["alpha", "gamma", "omega"])

noErrors :: Property
noErrors = withTests 1 . property $ do
  let source = T.unlines ["public class Fine {", "    int alpha() { return 1; }", "}"]
  g <- treeOf "lang_samples/java-gson" "Fine.java" source
  errorMessages g === []

expectedSet :: Property
expectedSet = withTests 1 . property $ do
  g <- treeOf "lang_samples/java-gson" "Broken.java" (T.unlines ["public class Broken {", "    int beta() { return 2 + ; }", "}"])
  case errorMessages g of
    [message] -> do
      annotate (T.unpack message)
      -- The error is at the semicolon after the plus, and says what an operand could have been:
      -- token names first, as the grammar spells them, and a count of the rest.
      assert ("2:29: syntax error at \";\" (SEMI): expected one of BINARY_LITERAL, " `T.isPrefixOf` message)
      assert ("DECIMAL_LITERAL" `T.isInfixOf` message)
      assert (" more; nothing skipped" `T.isSuffixOf` message)
    other -> annotate (show other) >> failure

-- | A lexer whose parenthesis pops a mode and whose rules read letters, digits and parentheses.
lexerText :: Text
lexerText =
  T.unlines
    [ "lexer grammar Small;"
    , "OPEN : '(' -> pushMode(INNER) ;"
    , "CLOSE : ')' -> popMode ;"
    , "WORD : [a-z]+ ;"
    , "NUM : [0-9]+ ;"
    , "WS : [ \\n]+ -> skip ;"
    , "mode INNER ;"
    , "INNER_OPEN : '(' -> pushMode(INNER), type(OPEN) ;"
    , "INNER_CLOSE : ')' -> popMode, type(CLOSE) ;"
    , "INNER_WORD : [a-z]+ -> type(WORD) ;"
    , "INNER_WS : [ ]+ -> skip ;"
    ]

lexerSpans :: Property
lexerSpans = withTests 1 . property $ do
  grammar <- case parseGrammarText lexerText of
    Left err -> annotate (show err) >> failure
    Right g -> pure (g :: Grammar Span)
  table <- either (\e -> annotate (show e) >> failure) pure (buildLexerTable grammar)
  let lex' = tokenizeResilientWith noHooks table
      source = "abc ??? (de) ) 12 \183 f"
      (tokens, repairs) = lex' source
      pieces = [(T.unpack (tokenText t), tokenType t == unlexableTokenName) | t <- tokens, tokenText t /= ""]
  -- Each unreadable run is one span: the question marks, the closing parenthesis with nothing open
  -- (the popMode a rule could not carry out) and the middle dot.
  [text | (text, True) <- pieces] === ["???", ")", "\183"]
  [(lexRepairStart r, lexRepairEnd r) | r <- repairs] === [(4, 7), (13, 14), (18, 19)]
  assert (all (\r -> case lexRepairError r of LexNoMatch {} -> True; LexEmptyModeStack {} -> True; _ -> False) (repairs))
  -- Every character a token or a skipped space: the tokens and the spaces between them are the text.
  concat [text | (text, _) <- pieces] === T.unpack (T.filter (/= ' ') source)

-- | A repair that would take the span from a broken statement to the next declaration is not made
-- while one that stops at it is possible.
repairsStayInsideDeclarations :: Property
repairsStayInsideDeclarations = withTests 1 . property $ do
  let source = T.unlines ["class Stay {", "    int a() { return foo(1,", "", "    int b() { return 2; }", "    int c() { return 3; }", "}"]
  g <- treeOf "lang_samples/java-gson" "Stay.java" source
  render g === source
  annotate (show (errorMessages g))
  assert (all (`elem` unitNames g) ["b", "c"])
