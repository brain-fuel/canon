-- | The suite is split into unit and property groups so either can be run alone.
module Main (main) where

import qualified Canon.Antlr4.CommentTest
import qualified Canon.Antlr4.EscapeTest
import qualified Canon.Antlr4.InterpretTest
import qualified Canon.Antlr4.PrattTest
import qualified Canon.Antlr4.TableTest
import qualified Canon.Antlr4.TokenStreamTest
import qualified Canon.Antlr4.ResilientTest
import qualified Canon.Antlr4.QueryTest
import qualified Canon.Antlr4.RuleGraphTest
import qualified Canon.Antlr4.RoundTripTest
import qualified Canon.Antlr4.VendoredTest
import qualified Canon.AttachTest
import qualified Canon.Blake3Test
import qualified Canon.Edn.ValueTest
import qualified Canon.IR.EdnTest
import qualified Canon.IR.GreenTest
import qualified Canon.IR.OpaqueTest
import qualified Canon.RoundTripTest
import qualified Canon.IR.TreeTest
import qualified Canon.CanonicalCommentTest
import qualified Canon.DatalogTest
import qualified Canon.DecisionsTest
import qualified Canon.ExemptionsTest
import qualified Canon.FixityTest
import qualified Canon.IgnoreTest
import qualified Canon.DiffTest
import qualified Canon.ProjectTest
import qualified Canon.FidelityTest
import qualified Canon.FormatTest
import qualified Canon.MigrateLedgersTest
import qualified Canon.MigrateTest
import qualified Canon.ParityTest
import qualified Canon.MatchTest
import qualified Canon.MemoryTest
import qualified Canon.LineageTest
import qualified Canon.ReplayTest
import qualified Canon.TangleTest
import qualified Canon.HighlightTest
import qualified Canon.Extract.GrammarTest
import qualified Canon.Extract.OracleTest
import qualified Canon.Extract.RustTest
import qualified Canon.Extract.CSharpTest
import qualified Canon.Extract.FSharpTest
import qualified Canon.Extract.GroovyTest
import qualified Canon.Extract.ElixirTest
import qualified Canon.Extract.GleamTest
import qualified Canon.Extract.ScalaTest
import qualified Canon.Extract.SwiftTest
import qualified Canon.Extract.KotlinTest
import qualified Canon.Extract.ClojureTest
import qualified Canon.Extract.PrologTest
import qualified Canon.Extract.FolioTest
import qualified Canon.Extract.JavaScriptTest
import qualified Canon.Extract.TypeScriptTest
import qualified Canon.Extract.CalmTest
import qualified Canon.Extract.GoTest
import qualified Canon.Extract.PythonTest
import qualified Canon.Extract.ErlangTest
import qualified Canon.Extract.HCLTest
import qualified Canon.Extract.PulumiTest
import qualified Canon.Model.CheckTest
import qualified Canon.Model.IdTest
import qualified Canon.Git.FactsTest
import qualified Canon.Git.ParseTest
import qualified Canon.Model.YamlTest
import qualified Canon.RegistryTest
import qualified Canon.VettingTest
import qualified Canon.TestingTest
import qualified CanonTest
import Canon (parseCommand, runCommand)
import System.Environment (getArgs)
import System.Exit (exitWith)
import Test.Tasty (defaultMain, testGroup)

-- | Runs the whole suite.
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--memory-probe", path] -> Canon.MemoryTest.probe path
    -- the test executable stands in for canon where a test runs git, which runs commands by name
    ("--as-canon" : rest) -> runCommand (parseCommand rest) >>= exitWith
    _ -> suite

-- The tests, run when the executable was not asked to measure a file.
suite :: IO ()
suite =
  defaultMain
    ( testGroup
        "canon"
        [ testGroup "unit" [CanonTest.tests, Canon.Antlr4.VendoredTest.tests, Canon.Extract.GrammarTest.tests, Canon.Extract.RustTest.tests, Canon.Extract.CSharpTest.tests, Canon.Extract.FSharpTest.tests, Canon.Extract.GroovyTest.tests, Canon.Extract.ElixirTest.tests, Canon.Extract.GleamTest.tests, Canon.Extract.HCLTest.tests, Canon.Extract.PulumiTest.tests, Canon.Extract.ErlangTest.tests, Canon.Extract.ScalaTest.tests, Canon.Extract.SwiftTest.tests, Canon.Extract.CalmTest.tests, Canon.Extract.KotlinTest.tests, Canon.Extract.ClojureTest.tests, Canon.Extract.PrologTest.tests, Canon.Extract.FolioTest.tests, Canon.Extract.JavaScriptTest.tests, Canon.Extract.TypeScriptTest.tests, Canon.Extract.GoTest.tests, Canon.Extract.PythonTest.tests]
        , testGroup
            "property"
            [ Canon.Antlr4.EscapeTest.tests
            , Canon.Antlr4.CommentTest.tests
            , Canon.Antlr4.RoundTripTest.tests
            , Canon.Antlr4.QueryTest.tests
            , Canon.FixityTest.tests
            , Canon.Antlr4.RuleGraphTest.tests
            , Canon.Model.YamlTest.tests
            , Canon.ExemptionsTest.tests
            , Canon.RegistryTest.tests, Canon.VettingTest.tests, Canon.TestingTest.tests
            , Canon.Git.ParseTest.tests
            , Canon.Git.FactsTest.tests
            , Canon.CanonicalCommentTest.tests
            , Canon.AttachTest.tests
            , Canon.Model.CheckTest.tests, Canon.Model.IdTest.tests
            , Canon.Antlr4.InterpretTest.tests
            , Canon.Antlr4.PrattTest.tests
            , Canon.Antlr4.TableTest.tests
            , Canon.Antlr4.TokenStreamTest.tests
            , Canon.Antlr4.ResilientTest.tests
            , Canon.DatalogTest.tests
            , Canon.DecisionsTest.tests
            , Canon.IgnoreTest.tests
            , Canon.ProjectTest.tests
            , Canon.MigrateTest.tests
            , Canon.MigrateLedgersTest.tests
            , Canon.FidelityTest.tests
            , Canon.FormatTest.tests
            , Canon.DiffTest.tests
            , Canon.ParityTest.tests
            , Canon.ReplayTest.tests
            , Canon.MatchTest.tests
            , Canon.MemoryTest.tests
            , Canon.LineageTest.tests
            , Canon.TangleTest.tests
            , Canon.HighlightTest.tests
            , Canon.Blake3Test.tests
            , Canon.IR.GreenTest.tests
            , Canon.IR.OpaqueTest.tests
            , Canon.RoundTripTest.tests
            , Canon.Extract.OracleTest.tests
            , Canon.IR.EdnTest.tests
            , Canon.Edn.ValueTest.tests
            , Canon.IR.TreeTest.tests
            ]
        ]
    )
