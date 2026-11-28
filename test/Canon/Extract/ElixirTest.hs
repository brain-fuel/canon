-- | Elixir is read through canon's own structural Elixir grammar and the profile the Elixir sample
-- ships, so these properties check both against what an Elixir author means by a definition and its
-- documentation. ref:dec/elixir-grammar ref:req/elixir-support
module Canon.Extract.ElixirTest (tests) where

import Canon.Antlr4.Interpret (Interpreter (..), interpretFile, interpretText, loadInterpreter, renderInterpretError)
import Canon.Antlr4.Lex (renderLexError)
import Canon.Antlr4.Parse (treeRuleNodes)
import Canon.Antlr4.Syntax (Name (..))
import Canon.Antlr4.Token (Token (..), hiddenChannelName, isEofToken)
import Canon.Config.Read (readConfigFile)
import Canon.Config (Config (..), defaultConfig, renderConfigError)
import Canon.Decisions (emptyLedger)
import Canon.Extract.Grammar
import Canon.Git.Provider (staticGitProvider)
import Canon.Model
import Canon.Model.Check (checkModel)
import Canon.Model.Finding
import Canon.Profile
import Canon.Registry (emptyRegistry)
import Canon.Span (Position (..), Span (..))
import Data.List (sort)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Property, PropertyT, annotate, evalIO, failure, property, withTests, (===))
import System.FilePath (normalise, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "elixir"
    [ testProperty "the Elixir grammar parses the Jason sample into its definitions and tests" prop_elixirGrammarParsesTheJasonSampleIntoItsDefinitionsAndTests
    , testProperty "the Elixir lexer keeps interpolations, heredocs, and sigils whole" prop_elixirLexerKeepsInterpolationsHeredocsAndSigilsWhole
    , testProperty "the Elixir profile binds doc attributes, merges clauses, and recognises tests" prop_elixirProfileBindsDocAttributesMergesClausesAndRecognisesTests
    , testProperty "the Elixir profile names operator, unquoted, and test definitions as Elixir does" prop_elixirProfileNamesOperatorUnquotedAndTestDefinitionsAsElixirDoes
    , testProperty "the Elixir profile binds a doc across blank lines and hides what @doc false hides" prop_elixirProfileBindsADocAcrossBlankLinesAndHidesWhatDocFalseHides
    , testProperty "the Elixir dialect reads @doc and @moduledoc as canonical comments as Elixir binds them" prop_elixirDialectReadsDocAndModuledocAsCanonicalCommentsAsElixirBindsThem
    , testProperty "an Elixir doc attribute anywhere in a file parses and one that documents nothing is an orphan" prop_anElixirDocAttributeAnywhereInAFileParsesAndOneThatDocumentsNothingIsAnOrphan
    , testProperty "the Elixir grammar and dialect read the corpus constructs of Elixir's own library" prop_theElixirGrammarAndDialectReadTheCorpusConstructsOfElixirsOwnLibrary
    ]

sampleDir :: FilePath
sampleDir = "lang_samples/elixir-jason"

interpreterOrFail :: PropertyT IO Interpreter
interpreterOrFail = do
  loaded <- evalIO (loadInterpreter "grammars/elixir/ElixirLexer.g4" "grammars/elixir/ElixirParser.g4")
  either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded

-- | The profile as the sample's canon.edn declares it, with its grammar paths made relative to the
-- repository root, so the test reads the profile an Elixir project would copy.
sampleProfile :: PropertyT IO Profile
sampleProfile = do
  loaded <- evalIO (readConfigFile (sampleDir </> "canon.edn"))
  config <- either (\e -> annotate (T.unpack (renderConfigError e)) >> failure) pure loaded
  profile <- maybe failure pure (Map.lookup "elixir" (configLanguages config))
  pure profile {profileGrammar = resolved (profileGrammar profile)}
  where
    resolve path = normalise (sampleDir </> path)
    resolved source = case source of
      SplitGrammarFiles lexer parser -> SplitGrammarFiles (resolve lexer) (resolve parser)
      CombinedGrammarFile path -> CombinedGrammarFile (resolve path)

-- | A real library must parse whole, with every def, defp, type, and test found where the Elixir
-- compiler finds them, or an Elixir project's check would report parse failures instead of
-- findings. ref:req/elixir-support ref:dec/elixir-grammar
prop_elixirGrammarParsesTheJasonSampleIntoItsDefinitionsAndTests :: Property
prop_elixirGrammarParsesTheJasonSampleIntoItsDefinitionsAndTests = withTests 1 $ property $ do
  interpreter <- interpreterOrFail
  library <- evalIO (interpretFile interpreter (Name "file") (sampleDir </> "source/lib/formatter.ex"))
  tree <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure library
  length (treeRuleNodes (Name "moduleDefinition") tree) === 1
  length (treeRuleNodes (Name "publicFunction") tree) === 4
  length (treeRuleNodes (Name "privateFunction") tree) === 23
  length (treeRuleNodes (Name "typeDefinition") tree) === 1
  suite <- evalIO (interpretFile interpreter (Name "file") (sampleDir </> "source/test/formatter_test.exs"))
  testTree <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure suite
  length (treeRuleNodes (Name "namedBlock") testTree) === 10

-- | Elixir nests code inside strings and quotes text inside sigils, so a closing brace inside an
-- interpolation, a quote inside a heredoc, or a parenthesis inside a sigil's interpolation must
-- not end the literal, or every statement after it would be misread. ref:req/elixir-support
-- ref:dec/elixir-grammar
prop_elixirLexerKeepsInterpolationsHeredocsAndSigilsWhole :: Property
prop_elixirLexerKeepsInterpolationsHeredocsAndSigilsWhole = withTests 1 $ property $ do
  interpreter <- interpreterOrFail
  let typesOf source = case interpreterTokenize interpreter source of
        Left err -> Left (renderLexError err)
        Right toks -> Right [(nameText (tokenType t), tokenText t) | t <- toks, not (isEofToken t), tokenChannel t /= hiddenChannelName]
  typesOf "\"a #{%{b: \"}\"}} c\""
    === Right
      [ ("STRING_OPEN", "\"")
      , ("STRING_TEXT", "a ")
      , ("STRING_INTERPOLATION", "#{")
      , ("OPEN_MAP", "%{")
      , ("KEYWORD", "b:")
      , ("STRING_OPEN", "\"")
      , ("STRING_TEXT", "}")
      , ("STRING_CLOSE", "\"")
      , ("CLOSE_BRACE", "}")
      , ("CLOSE_BRACE", "}")
      , ("STRING_TEXT", " c")
      , ("STRING_CLOSE", "\"")
      ]
  typesOf "\"\"\"\nsay \"hi\" # not a comment\n\"\"\"" === Right [("HEREDOC_OPEN", "\"\"\""), ("HEREDOC_TEXT", "\nsay \"hi\" # not a comment\n"), ("HEREDOC_CLOSE", "\"\"\"")]
  typesOf "~S(<a href=\"#{x}\">)" === Right [("SIGIL", "~S(<a href=\"#{x}\">)")]
  typesOf "~s(<a href=\"#{f(%{a: x})}\n\">)"
    === Right
      [ ("SIGIL_PAREN_OPEN", "~s(")
      , ("SIGIL_TEXT", "<a href=\"")
      , ("SIGIL_INTERPOLATION", "#{")
      , ("IDENTIFIER", "f")
      , ("OPEN_PAREN", "(")
      , ("OPEN_MAP", "%{")
      , ("KEYWORD", "a:")
      , ("IDENTIFIER", "x")
      , ("CLOSE_BRACE", "}")
      , ("CLOSE_PAREN", ")")
      , ("CLOSE_BRACE", "}")
      , ("SIGIL_TEXT", "\n\">")
      , ("SIGIL_CLOSE", ")")
      ]
  typesOf "~r/#{\n  x\n}/u" === Right [("SIGIL_SLASH_OPEN", "~r/"), ("SIGIL_INTERPOLATION", "#{"), ("NL", "\n"), ("IDENTIFIER", "x"), ("NL", "\n"), ("CLOSE_BRACE", "}"), ("SIGIL_CLOSE", "/u")]
  typesOf "valid? x" === Right [("IDENTIFIER", "valid?"), ("IDENTIFIER", "x")]
  typesOf "@doc false\n@docs_url 1" === Right [("DOC_ATTRIBUTE", "@doc"), ("FALSE", "false"), ("NL", "\n"), ("ATTRIBUTE", "@docs_url"), ("INTEGER", "1")]
  typesOf "@moduledoc false" === Right [("MODULEDOC_ATTRIBUTE", "@moduledoc"), ("FALSE", "false")]

fixture :: Text
fixture =
  T.unlines
    [ "defmodule Shapes do"
    , "  @moduledoc \"\"\""
    , "  Shapes exist to exercise the Elixir profile. ref:some-key"
    , "  \"\"\""
    , ""
    , "  # A plain comment is not documentation."
    , "  def helper, do: :ok"
    , ""
    , "  @typedoc \"A shape is a circle or a square.\""
    , "  @type shape :: {:circle, float} | {:square, float}"
    , ""
    , "  @doc ~S\"\"\""
    , "  Areas are what shapes are for."
    , "  \"\"\""
    , "  # The spec below is the area's contract."
    , "  @spec area(shape) :: float"
    , "  def area({:circle, r}), do: 3.0 * r * r"
    , "  def area({:square, w}), do: w * w"
    , ""
    , "  @doc \"The area of a shape scaled by a factor.\""
    , "  def area(shape, factor), do: area(shape) * factor"
    , ""
    , "  defp twice(x), do: x * 2"
    , ""
    , "  @doc \"Orphaned by the @doc false that overrides it.\""
    , ""
    , "  @doc false"
    , "  def hidden, do: twice(1)"
    , "end"
    , ""
    , "defmodule ShapesTest do"
    , "  @moduledoc false"
    , "  use ExUnit.Case"
    , ""
    , "  describe \"area\" do"
    , "    @doc \"Squares have the area of their side squared. ref:req/1\""
    , "    @tag :fast"
    , "    test \"of a square\" do"
    , "      assert Shapes.area({:square, 2.0}) == 4.0"
    , "    end"
    , "  end"
    , ""
    , "  test \"uncommented\", do: assert(true)"
    , "end"
    ]

-- | In Elixir the documentation of a definition is the @doc attribute above it and its @spec,
-- @moduledoc documents the module around it, a # comment documents nothing, the clauses of a
-- function are one function, and test makes a test, so the profile must bind, merge, and
-- recognise each that way for the Why of an Elixir definition to be its documentation.
-- ref:req/elixir-support ref:dec/elixir-grammar
prop_elixirProfileBindsDocAttributesMergesClausesAndRecognisesTests :: Property
prop_elixirProfileBindsDocAttributesMergesClausesAndRecognisesTests = withTests 1 $ property $ do
  profile <- sampleProfile
  loaded <- evalIO (loadProfileInterpreter profile)
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "elixir" profile interpreter "shapes.ex" "shapes.ex" fixture)
  Extraction model findings <- either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result
  let units = modelAllUnits model
      nameOf u = whatName (answerValue (unitWhat u))
      kindOf u = unitKindText (whatKind (answerValue (unitWhat u)))
      byName n = [u | u <- units, nameOf u == n]
      whyOf n = [whyText (answerValue (decisionWhy d)) | u <- byName n, d <- decisionsFor (unitId u) model]
      testsOf n = map unitTest (byName n)
  [(kindOf u, nameOf u) | u <- units, kindOf u /= "file"]
    === [ ("module", "Shapes")
        , ("function", "helper")
        , ("type", "shape")
        , ("function", "area")
        , ("function", "area")
        , ("function", "twice")
        , ("function", "hidden")
        , ("module", "ShapesTest")
        , ("describe", "area")
        , ("test", "of a square")
        , ("test", "uncommented")
        ]
  whyOf "Shapes" === ["Shapes exist to exercise the Elixir profile. ref:some-key"]
  whyOf "helper" === []
  whyOf "shape" === ["A shape is a circle or a square."]
  whyOf "area" === ["Areas are what shapes are for.", "The area of a shape scaled by a factor."]
  whyOf "hidden" === []
  whyOf "of a square" === ["Squares have the area of their side squared. ref:req/1"]
  length [() | OrphanDocComment _ _ <- findings] === 1
  map testsOf ["of a square", "uncommented", "twice"] === [[True], [True], [False]]
  [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger model]
    === [ "elixir/shapes.ex/module/Shapes/function/helper"
        , "elixir/shapes.ex/module/ShapesTest/test/uncommented"
        ]

-- | Extracts a fixture through the sample's profile, for the properties that read one.
extractFixture :: Text -> PropertyT IO Extraction
extractFixture source = do
  profile <- sampleProfile
  loaded <- evalIO (loadProfileInterpreter profile)
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "elixir" profile interpreter "fixture.ex" "fixture.ex" source)
  either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result

-- | An Elixir library defines operators with def a <~> b, generates functions with
-- def unquote(name)(args), and names tests with strings, in parentheses or not, so each must be a
-- unit named for what Elixir calls it, or its documentation would be reported as attached to
-- nothing and the unit as missing. ref:req/elixir-support ref:dec/elixir-grammar
prop_elixirProfileNamesOperatorUnquotedAndTestDefinitionsAsElixirDoes :: Property
prop_elixirProfileNamesOperatorUnquotedAndTestDefinitionsAsElixirDoes = withTests 1 $ property $ do
  Extraction model findings <-
    extractFixture $
      T.unlines
        [ "defmodule Ops do"
        , "  @doc \"Combines two values.\""
        , "  def left <~> right, do: {left, right}"
        , ""
        , "  @doc \"Negates.\""
        , "  def -value, do: value"
        , ""
        , "  for name <- [:first, :second] do"
        , "    @doc \"Generated for each name.\""
        , "    def unquote(name)(arg), do: ~s(#{arg}: #{inspect(%{name: unquote(name)})})"
        , "  end"
        , ""
        , "  test(\"in parentheses\", %{conn: conn}) do"
        , "    assert conn"
        , "  end"
        , ""
        , "  test \"pending\""
        , "end"
        ]
  let units = modelAllUnits model
      nameOf u = whatName (answerValue (unitWhat u))
      kindOf u = unitKindText (whatKind (answerValue (unitWhat u)))
      whyOf n = [whyText (answerValue (decisionWhy d)) | u <- units, nameOf u == n, d <- decisionsFor (unitId u) model]
  [(kindOf u, nameOf u) | u <- units, kindOf u /= "file"]
    === [ ("module", "Ops")
        , ("function", "<~>")
        , ("function", "-")
        , ("function", "unquote(name)")
        , ("test", "in parentheses")
        , ("test", "pending")
        ]
  map whyOf ["<~>", "-", "unquote(name)"] === [["Combines two values."], ["Negates."], ["Generated for each name."]]
  length [() | OrphanDocComment _ _ <- findings] === 0

-- | Elixir binds every @doc to the next definition whatever blank lines lie between, a later
-- @doc false overrides an earlier @doc, and @doc false and @moduledoc false hide what they mark from
-- the documentation, as ExDoc does, so canon must bind across blank lines, report the overridden
-- @doc, and mark the hidden units hidden rather than missing their comment, while a test in a hidden
-- module still needs its requirement. ref:req/elixir-support ref:dec/hidden-label
prop_elixirProfileBindsADocAcrossBlankLinesAndHidesWhatDocFalseHides :: Property
prop_elixirProfileBindsADocAcrossBlankLinesAndHidesWhatDocFalseHides = withTests 1 $ property $ do
  Extraction model findings <-
    extractFixture $
      T.unlines
        [ "defmodule Spaced do"
        , "  @moduledoc \"Spaced exists to test binding.\""
        , ""
        , "  @doc \"\"\""
        , "  Bound across the blank lines and the spec."
        , "  \"\"\""
        , ""
        , "  @spec spaced() :: :ok"
        , ""
        , "  def spaced, do: :ok"
        , ""
        , "  @doc \"Overridden.\""
        , "  @doc false"
        , "  def hidden, do: :ok"
        , ""
        , "  def generator do"
        , "    quote do"
        , "      @moduledoc false"
        , "    end"
        , "  end"
        , "end"
        , ""
        , "defmodule Internal do"
        , "  @moduledoc false"
        , "  def helper, do: :ok"
        , "  test \"still a test\", do: :ok"
        , "end"
        ]
  let units = modelAllUnits model
      nameOf u = whatName (answerValue (unitWhat u))
      requirementOf n = [unitRequirement u | u <- units, nameOf u == n]
      whyOf n = [whyText (answerValue (decisionWhy d)) | u <- units, nameOf u == n, d <- decisionsFor (unitId u) model]
  whyOf "spaced" === ["Bound across the blank lines and the spec."]
  whyOf "hidden" === []
  length [() | OrphanDocComment _ _ <- findings] === 1
  map requirementOf ["Spaced", "spaced", "hidden", "generator", "Internal", "helper", "still a test"]
    === [[Required], [Required], [Hidden], [Required], [Hidden], [Hidden], [Required]]
  [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger model]
    === ["elixir/fixture.ex/module/Spaced/function/generator", "elixir/fixture.ex/module/Internal/test/still a test"]

-- | The Elixir dialect, under grammars/elixir/canonically_commented, as a project names it.
dialectProfile :: Profile
dialectProfile = Profile [".ex", ".exs"] (SplitGrammarFiles "grammars/elixir/canonically_commented/ElixirLexer.g4" "grammars/elixir/canonically_commented/ElixirParser.g4") (Name "file") [] defaultCommentSyntax Map.empty Map.empty Map.empty [] Map.empty []

-- | A canonically commented grammar must say in grammar form what the Elixir profile says in
-- canon.edn, so a project can check Elixir through the dialect alone: @doc and @typedoc document the
-- definition below their attributes across blank lines, a @typedoc only a type, @moduledoc documents
-- the module wherever it
-- sits in the body, the last @doc wins and @doc false hides, the clauses of a function are one unit,
-- and the Jason sample parses whole. ref:req/elixir-support ref:dec/elixir-dialect
-- ref:dec/hidden-label
prop_elixirDialectReadsDocAndModuledocAsCanonicalCommentsAsElixirBindsThem :: Property
prop_elixirDialectReadsDocAndModuledocAsCanonicalCommentsAsElixirBindsThem = withTests 1 $ property $ do
  loaded <- evalIO (loadProfileInterpreter dialectProfile)
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  library <- evalIO (interpretFile interpreter (Name "file") (sampleDir </> "source/lib/formatter.ex"))
  _ <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure library
  suite <- evalIO (interpretFile interpreter (Name "file") (sampleDir </> "source/test/formatter_test.exs"))
  _ <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure suite
  let source =
        T.unlines
          [ "defmodule Shapes do"
          , "  use Something"
          , "  @moduledoc \"\"\""
          , "  Shapes exist to exercise the Elixir dialect. ref:some-key"
          , "  \"\"\""
          , ""
          , "  @typedoc \"A typedoc documents a type and nothing else.\""
          , "  def helper, do: :ok"
          , ""
          , "  @typedoc \"A shape is a circle or a square.\""
          , "  @type shape :: {:circle, float} | {:square, float}"
          , ""
          , "  @doc ~S\"\"\""
          , "  Areas are what shapes are for, #{verbatim}."
          , "  \"\"\""
          , "  # The spec below is the area's contract."
          , ""
          , "  @spec area(shape) :: float"
          , "  def area({:circle, r}), do: 3.0 * r * r"
          , "  def area({:square, w}), do: w * w"
          , ""
          , "  @doc \"The area scaled by #{inspect(%{by: \"}\"})}.\""
          , "  def area(shape, factor), do: area(shape) * factor"
          , ""
          , "  @doc \"Overridden.\""
          , "  @doc false"
          , "  def hidden, do: :ok"
          , ""
          , "  @doc \"Combines.\""
          , "  def left <~> right, do: {left, right}"
          , "end"
          , ""
          , "defmodule ShapesTest do"
          , "  @moduledoc false"
          , "  describe \"area\" do"
          , "    @doc \"Squares have the area of their side squared. ref:req/1\""
          , "    @tag :fast"
          , "    test \"of a square\", do: :ok"
          , "  end"
          , ""
          , "  test(\"uncommented\", %{}) do"
          , "    :ok"
          , "  end"
          , "end"
          ]
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "elixir" dialectProfile interpreter "shapes.ex" "shapes.ex" source)
  Extraction model findings <- either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result
  let units = modelAllUnits model
      nameOf u = whatName (answerValue (unitWhat u))
      kindOf u = unitKindText (whatKind (answerValue (unitWhat u)))
      whyOf n = [whyText (answerValue (decisionWhy d)) | u <- units, nameOf u == n, d <- decisionsFor (unitId u) model]
  [(kindOf u, nameOf u, unitRequirement u) | u <- units, kindOf u /= "file"]
    === [ ("module", "Shapes", Required)
        , ("function", "helper", Required)
        , ("type", "shape", Optional)
        , ("function", "area", Required)
        , ("function", "area", Required)
        , ("function", "hidden", Hidden)
        , ("function", "<~>", Required)
        , ("module", "ShapesTest", Hidden)
        , ("describe", "area", Hidden)
        , ("test", "of a square", Required)
        , ("test", "uncommented", Required)
        ]
  whyOf "Shapes" === ["Shapes exist to exercise the Elixir dialect. ref:some-key"]
  whyOf "shape" === ["A shape is a circle or a square."]
  whyOf "area" === ["Areas are what shapes are for, #{verbatim}.", "The area scaled by #{inspect(%{by: \"}\"})}."]
  whyOf "<~>" === ["Combines."]
  whyOf "of a square" === ["Squares have the area of their side squared. ref:req/1"]
  whyOf "helper" === []
  length [() | OrphanDocComment _ _ <- findings] === 2
  [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger model]
    === ["elixir/shapes.ex/module/Shapes/function/helper", "elixir/shapes.ex/module/ShapesTest/test/uncommented"]

-- | A @doc, @typedoc, or @moduledoc is an attribute, which Elixir reads as an expression wherever one
-- may stand, so canon must read a file with one inside an expression, among the arguments of a call,
-- before a case clause, or at the end of a block, keep the Whys of its definitions, among them a @doc
-- after a @spec, which Elixir binds, and report each one that documents nothing as an orphan.
-- ref:req/elixir-support ref:dec/elixir-dialect ref:dec/stray-comments
prop_anElixirDocAttributeAnywhereInAFileParsesAndOneThatDocumentsNothingIsAnOrphan :: Property
prop_anElixirDocAttributeAnywhereInAFileParsesAndOneThatDocumentsNothingIsAnOrphan = withTests 1 $ property $ do
  loaded <- evalIO (loadProfileInterpreter dialectProfile)
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  let source =
        T.unlines
          [ "defmodule Odd do"
          , "  @moduledoc \"A module.\""
          , ""
          , "  @spec f(term) :: term"
          , "  @doc \"After an attribute, so the function's.\""
          , "  def f(x) do"
          , "    y = x +"
          , "      @doc \"Inside an expression.\""
          , "    g(1,"
          , "      @typedoc \"Among the arguments.\","
          , "      y)"
          , "    case y do"
          , "      @doc \"Before a clause.\""
          , "      1 -> 2"
          , "      _ -> fn z ->"
          , "        z"
          , "        @moduledoc \"At the end of a block.\""
          , "      end"
          , "    end"
          , "  end"
          , "end"
          ]
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "elixir" dialectProfile interpreter "odd.ex" "odd.ex" source)
  Extraction model findings <- either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result
  [renderUnitId u | d <- modelDecisions model, u <- NonEmpty.toList (decisionUnits d)]
    === ["elixir/odd.ex/module/Odd", "elixir/odd.ex/module/Odd/function/f"]
  sort [positionLine (spanStart sp) | OrphanDocComment _ sp <- findings] === [8, 10, 13, 17]

-- | Elixir's own library, Ecto, and their tests write operators as keyword keys, structs named by an
-- expression, the full range alone, the type of a function of no arguments, atoms and names in any
-- script, and uppercase sigil heredocs whose lines end in an escaped quote, so the plain grammar and
-- the dialect must read each of them, or a file holding one would fail to parse. Each construct
-- stopped a file of the corpus in tools/corpus/elixir.sh. ref:req/elixir-support
-- ref:dec/elixir-grammar ref:dec/elixir-dialect
prop_theElixirGrammarAndDialectReadTheCorpusConstructsOfElixirsOwnLibrary :: Property
prop_theElixirGrammarAndDialectReadTheCorpusConstructsOfElixirsOwnLibrary = withTests 1 $ property $ do
  let source =
        T.unlines
          [ "defmodule Corpus do"
          , "  import Kernel, except: [==: 2, and: 2, >: 2]"
          , "  import Bitwise, only: [|||: 2, &&&: 2, >>>: 2]"
          , "  @operators [:|>, :~>>, :<<~, :<~>, :\"<|>\", :..//, :Ol\225, :\3610\3641\3617]"
          , "  @spec run((-> result), t | (-> t)) :: result when result: var"
          , "  def run(%unquote(type){a: 1}, %^module{}, %@for{map: set}, %:\"Elixir.User\"{age: 0}), do: Enum.slice(list, ..)"
          , "  @type uri :: %URI.t(){}"
          , "  def quoted, do: [quote(do: (-> x)), %: :%{}, [\211l\225: 0, ol@: 1]]"
          , "  def script, do: ~S\"\"\""
          , "  -args_file \"\"vm.args\\\"\"\""
          , "  \"\"\""
          , "end"
          ]
      parses lexer parser = do
        loaded <- evalIO (loadInterpreter lexer parser)
        interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
        tree <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure (interpretText interpreter (Name "file") "corpus.ex" source)
        length (treeRuleNodes (Name "moduleDefinition") tree) === 1
  parses "grammars/elixir/ElixirLexer.g4" "grammars/elixir/ElixirParser.g4"
  parses "grammars/elixir/canonically_commented/ElixirLexer.g4" "grammars/elixir/canonically_commented/ElixirParser.g4"
