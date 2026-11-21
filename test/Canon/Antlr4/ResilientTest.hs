-- | A file the grammar cannot read still has a tree: the tokens it could not read are error nodes,
-- each error says where it is and what was expected, the declarations after it are still units, and
-- the tree prints the file's bytes back. ref:DEC-resilient-recovery
module Canon.Antlr4.ResilientTest (tests) where

import Canon.Antlr4.Interpret (Interpreter)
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
        ++ [ testProperty "a file with two errors reports both and keeps the units between and after them" twoErrors
           , testProperty "a file that parses has no error node" noErrors
           , testProperty "an error names what the grammar expected in the order a reader needs" expectedSet
           ]
    )

-- | A language, a file in one of the corpus projects, its text with one deliberate error, the lines
-- the error may be reported at, and the units that must survive.
data Case = Case
  { caseName :: String
  , caseProject :: FilePath
  , caseFile :: FilePath
  , caseSource :: Text
  , caseLines :: [Int]
  , caseUnits :: [Text]
  }

cases :: [Case]
cases =
  [ Case "Haskell" "." "Broken.hs" (T.unlines ["module Broken where", "", "alpha :: Int", "alpha = 1", "", "beta :: Int", "beta = 2 +", "", "gamma :: Int", "gamma = 3"]) [7, 8, 9] ["alpha", "gamma"]
  , Case "Java" "lang_samples/java-gson" "Broken.java" (T.unlines ["public class Broken {", "    int alpha() { return 1; }", "    int beta() { return 2 + ; }", "    int gamma() { return 3; }", "}"]) [3] ["alpha", "gamma"]
  , Case "Python" "lang_samples/python-itsdangerous" "broken.py" (T.unlines ["def alpha():", "    return 1", "", "def beta():", "    return 2 +", "", "def gamma():", "    return 3"]) [5, 6] ["alpha", "gamma"]
  , Case "Go" "lang_samples/go-uuid" "broken.go" (T.unlines ["package broken", "", "func alpha() int { return 1 }", "", "func beta() int { return 2 + }", "", "func gamma() int { return 3 }"]) [5] ["alpha", "gamma"]
  , Case "Rust" "lang_samples/rust-scopeguard" "broken.rs" (T.unlines ["fn alpha() -> i32 { 1 }", "", "fn beta() -> i32 { 2 + }", "", "fn gamma() -> i32 { 3 }"]) [3] ["alpha", "gamma"]
  , Case "JavaScript" "lang_samples/javascript-chalk" "broken.js" (T.unlines ["function alpha() { return 1; }", "function beta() { return 2 +; }", "function gamma() { return 3; }"]) [2] ["alpha", "gamma"]
  , Case "C#" "lang_samples/csharp-guardclauses" "Broken.cs" (T.unlines ["class Broken", "{", "    int Alpha() { return 1; }", "    int Beta() { return 2 + ; }", "    int Gamma() { return 3; }", "}"]) [4] ["Alpha", "Gamma"]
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
  assert (all (\m -> "syntax error at" `T.isInfixOf` m && "expected" `T.isInfixOf` m) messages)
  assert (all (maybe False (`elem` caseLines c) . messageLine) messages)
  let names = unitNames g
  annotate (show names)
  assert (all (`elem` names) (caseUnits c))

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
