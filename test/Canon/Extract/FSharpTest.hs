-- | F# is read through canon's own F# grammar, whose lexer hook turns the offside rule into layout
-- tokens, and the profile the F# sample ships, so these properties check both against what an F#
-- author means by a declaration and its documentation. ref:dec/fsharp-grammar ref:req/fsharp-support
module Canon.Extract.FSharpTest (tests) where

import Canon.Antlr4.Interpret (Interpreter (..), interpretFile, interpretText, loadInterpreter, renderInterpretError)
import Canon.Antlr4.Lex (renderLexError)
import Canon.Antlr4.Parse (ParseTree, treeRuleNodes)
import Canon.Antlr4.Syntax (Name (..))
import Canon.Antlr4.Token (Token (..), defaultChannelName, isEofToken)
import Canon.Config.Read (readConfigFile)
import Canon.Config (Config (..), defaultConfig, renderConfigError)
import Canon.Decisions (emptyLedger)
import Canon.Extract.Grammar
import Canon.Git.Provider (staticGitProvider)
import Canon.Model
import Canon.Model.Check (checkModel, checkTests)
import Canon.Model.Finding
import Canon.Profile
import Canon.Signature (linkSignatures)
import Canon.Registry (Reference (..), ReferenceKind (..), Registry (..), emptyRegistry)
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
    "fsharp"
    [ testProperty "the F# grammar parses the Giraffe.ViewEngine sample into its declarations" prop_fsharpGrammarParsesTheViewEngineSampleIntoItsDeclarations
    , testProperty "the F# lexer turns the offside rule into layout tokens outside brackets" prop_fsharpLexerTurnsTheOffsideRuleIntoLayoutTokensOutsideBrackets
    , testProperty "the F# profile binds doc comments, exempts private declarations, and recognises tests" prop_fsharpProfileBindsDocCommentsExemptsPrivateDeclarationsAndRecognisesTests
    , testProperty "F# type parameters span lines and may be quoted" prop_fsharpTypeParametersSpanLinesAndMayBeQuoted
    , testProperty "the members after a union case with an anonymous record are the union's" prop_theMembersAfterAUnionCaseWithAnAnonymousRecordAreTheUnions
    , testProperty "a doc comment on a local let binds to it" prop_aDocCommentOnALocalLetBindsToIt
    , testProperty "a signature file carries the comments of its implementation" prop_aSignatureFileCarriesTheCommentsOfItsImplementation
    , testProperty "the F# dialect reads the Giraffe.ViewEngine sample as the profile does" prop_theFSharpDialectReadsTheViewEngineSampleAsTheProfileDoes
    , testProperty "the F# dialect binds doc comments to declarations and reports misplaced ones" prop_theFSharpDialectBindsDocCommentsToDeclarationsAndReportsMisplacedOnes
    , testProperty "an F# doc comment anywhere in a file parses and one that documents nothing is an orphan" prop_anFSharpDocCommentAnywhereInAFileParsesAndOneThatDocumentsNothingIsAnOrphan
    , testProperty "the F# grammar reads the declaration layouts of the corpus as declarations" prop_theFSharpGrammarReadsTheDeclarationLayoutsOfTheCorpusAsDeclarations
    , testProperty "a byte order mark and an operator in a constraint leave the F# layout as written" prop_aByteOrderMarkAndAnOperatorInAConstraintLeaveTheFSharpLayoutAsWritten
    , testProperty "the F# grammar reads class and end bodies and the layouts Fantomas writes as declarations" prop_theFSharpGrammarReadsClassAndEndBodiesAndTheLayoutsFantomasWritesAsDeclarations
    ]

sampleDir :: FilePath
sampleDir = "lang_samples/fsharp-giraffe-viewengine"

interpreterOrFail :: PropertyT IO Interpreter
interpreterOrFail = do
  loaded <- evalIO (loadInterpreter "grammars/fsharp/FSharpLexer.g4" "grammars/fsharp/FSharpParser.g4")
  either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded

-- | The profile as the sample's canon.edn declares it, with its grammar paths made relative to the
-- repository root, so the test reads the profile an F# project would copy.
sampleProfile :: PropertyT IO Profile
sampleProfile = do
  loaded <- evalIO (readConfigFile (sampleDir </> "canon.edn"))
  config <- either (\e -> annotate (T.unpack (renderConfigError e)) >> failure) pure loaded
  profile <- maybe failure pure (Map.lookup "fsharp" (configLanguages config))
  pure profile {profileGrammar = resolved (profileGrammar profile)}
  where
    resolve path = normalise (sampleDir </> path)
    resolved source = case source of
      SplitGrammarFiles lexer parser -> SplitGrammarFiles (resolve lexer) (resolve parser)
      CombinedGrammarFile path -> CombinedGrammarFile (resolve path)

-- | Real F# must parse whole, with every module, binding, and type a file declares found where the
-- compiler finds it, or an F# project's check would report parse failures instead of findings.
-- ref:req/fsharp-support ref:dec/fsharp-grammar
prop_fsharpGrammarParsesTheViewEngineSampleIntoItsDeclarations :: Property
prop_fsharpGrammarParsesTheViewEngineSampleIntoItsDeclarations = withTests 1 $ property $ do
  interpreter <- interpreterOrFail
  let parse file = do
        result <- evalIO (interpretFile interpreter (Name "file") (sampleDir </> "source" </> file))
        either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure result
  engine <- parse "src/Giraffe.ViewEngine/Engine.fs"
  length (treeRuleNodes (Name "nestedModule") engine) === 8
  length (treeRuleNodes (Name "functionDefinition") engine) === 30
  length (treeRuleNodes (Name "valueDefinition") engine) === 369
  length (treeRuleNodes (Name "unionType") engine) === 2
  length (treeRuleNodes (Name "abbreviationType") engine) === 1
  pool <- parse "src/Giraffe.ViewEngine/StringBuilderPool.fs"
  length (treeRuleNodes (Name "classType") pool) === 1
  length (treeRuleNodes (Name "memberDefinition") pool) === 3
  unitTests <- parse "tests/Giraffe.ViewEngine.Tests/Tests.fs"
  length (treeRuleNodes (Name "functionDefinition") unitTests) === 7

-- | The parser finds where a declaration ends only through the layout tokens the hook emits, so the
-- hook must emit them as the offside rule reads the lines, suppress them inside brackets, keep
-- characters, type parameters, nested comments, and the (*) operator apart, and read one branch
-- of each #if. ref:req/fsharp-support ref:dec/fsharp-grammar
prop_fsharpLexerTurnsTheOffsideRuleIntoLayoutTokensOutsideBrackets :: Property
prop_fsharpLexerTurnsTheOffsideRuleIntoLayoutTokensOutsideBrackets = withTests 1 $ property $ do
  interpreter <- interpreterOrFail
  let typesOf source = case interpreterTokenize interpreter source of
        Left err -> Left (renderLexError err)
        Right toks -> Right [nameText (tokenType t) | t <- toks, not (isEofToken t), tokenChannel t == defaultChannelName]
  typesOf "let f x =\n    x\nlet y = [\n  1\n]\n"
    === Right ["LET", "IDENTIFIER", "IDENTIFIER", "EQUALS", "INDENT", "IDENTIFIER", "DEDENT", "NEWLINE", "LET", "IDENTIFIER", "EQUALS", "LBRACK", "BRNL", "NUMBER", "BRNL", "RBRACK"]
  typesOf "module M =\n    let a = 1\n        + 2\n    let b = 3\n"
    === Right ["MODULE", "IDENTIFIER", "EQUALS", "INDENT", "LET", "IDENTIFIER", "EQUALS", "NUMBER", "INDENT", "SYMBOLIC_OPERATOR", "NUMBER", "DEDENT", "NEWLINE", "LET", "IDENTIFIER", "EQUALS", "NUMBER", "DEDENT"]
  typesOf "f 'a' ('b -> (*) (* (* nested *) *) '''"
    === Right ["IDENTIFIER", "CHAR", "LPAREN", "TYPE_PARAMETER", "SYMBOLIC_OPERATOR", "MULTIPLY_NAME", "CHAR"]
  typesOf "#if DEBUG\nlet a = 1\n#else\nlet b = 2\n#endif\n" === Right ["LET", "IDENTIFIER", "EQUALS", "NUMBER"]

fixture :: Text
fixture =
  T.unlines
    [ "/// The drawing module draws shapes. ref:some-key"
    , "module Shapes.Drawing"
    , ""
    , "open System"
    , ""
    , "// A plain comment is not documentation."
    , "let helper x = x + 1"
    , ""
    , "/// Areas are what shapes are for."
    , "// A note between the doc comment and its function."
    , "[<CompiledName(\"Area\")>]"
    , "let area (shape: Shape) ="
    , "    match shape with"
    , "    | Circle r -> 3.0 * r * r"
    , "    | Square w -> w * w"
    , ""
    , "/// Private helpers need no comment, but may have one."
    , "let private scale k x = k * x"
    , ""
    , "let private unused = 0"
    , ""
    , "/// A shape is a circle or a square."
    , "type Shape ="
    , "    /// A circle by its radius."
    , "    | Circle of float"
    , "    | Square of float"
    , ""
    , "/// Points are records."
    , "type Point ="
    , "    { /// The horizontal coordinate."
    , "      X: float"
    , "      Y: float }"
    , ""
    , "/// A canvas draws shapes."
    , "type Canvas(width: int) ="
    , "    let mutable count = 0"
    , "    /// The canvas width."
    , "    member _.Width = width"
    , "    member this.Draw(shape: Shape) ="
    , "        count <- count + 1"
    , ""
    , "/// Drawing is an interface."
    , "type IDraw ="
    , "    abstract Draw : Shape -> unit"
    , ""
    , "type Alias = int list"
    , ""
    , "module Nested ="
    , "    /// Nested values may have a comment."
    , "    let limit = 10"
    , ""
    , "/// Orphaned by the blank line below."
    , ""
    , "let rec even n = if n = 0 then true else odd (n - 1)"
    , "and odd n = if n = 0 then false else even (n - 1)"
    , ""
    , "#if NEVER && !NEVER"
    , "/// A doc comment in a branch canon does not read."
    , "let never () = ()"
    , "#endif"
    , ""
    , "/// Squares have the area of their side squared. ref:req/1"
    , "[<Fact>]"
    , "let ``square area is side squared`` () ="
    , "    Assert.Equal(4.0, area (Square 2.0))"
    , ""
    , "[<Property>]"
    , "let ``uncommented property`` (x: int) = x = x"
    , ""
    , "[<Tests>]"
    , "let tests ="
    , "    testList \"shapes\" ["
    , "        testCase \"circle\" <| fun () -> ()"
    , "    ]"
    ]

-- | In F# a doc comment sits above a declaration's attributes and a plain comment between them does
-- not part them, a private or internal declaration is not what a module exports, and an xUnit,
-- NUnit, FsCheck, or Expecto attribute makes a binding a test, so the profile must bind, require,
-- and recognise each that way for the Why of an F# declaration to be its documentation.
-- ref:req/fsharp-support ref:dec/fsharp-grammar
prop_fsharpProfileBindsDocCommentsExemptsPrivateDeclarationsAndRecognisesTests :: Property
prop_fsharpProfileBindsDocCommentsExemptsPrivateDeclarationsAndRecognisesTests = withTests 1 $ property $ do
  profile <- sampleProfile
  loaded <- evalIO (loadProfileInterpreter profile)
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "fsharp" profile interpreter "Shapes.fs" "Shapes.fs" fixture)
  Extraction model findings <- either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result
  let units = modelAllUnits model
      nameOf u = whatName (answerValue (unitWhat u))
      kindOf u = unitKindText (whatKind (answerValue (unitWhat u)))
      byName n = [u | u <- units, nameOf u == n]
      whyOf n = [whyText (answerValue (decisionWhy d)) | u <- byName n, d <- decisionsFor (unitId u) model]
      testsOf n = map unitTest (byName n)
  [(kindOf u, nameOf u) | u <- units, kindOf u /= "file"]
    === [ ("module", "Shapes.Drawing")
        , ("function", "helper")
        , ("function", "area")
        , ("function", "scale")
        , ("value", "unused")
        , ("union", "Shape")
        , ("case", "Circle")
        , ("case", "Square")
        , ("record", "Point")
        , ("field", "X")
        , ("field", "Y")
        , ("class", "Canvas")
        , ("value", "count")
        , ("member", "Width")
        , ("member", "Draw")
        , ("interface", "IDraw")
        , ("member", "Draw")
        , ("abbreviation", "Alias")
        , ("module", "Nested")
        , ("value", "limit")
        , ("function", "even")
        , ("function", "odd")
        , ("function", "``square area is side squared``")
        , ("function", "``uncommented property``")
        , ("value", "tests")
        ]
  whyOf "Shapes.fs" === []
  whyOf "Shapes.Drawing" === ["The drawing module draws shapes. ref:some-key"]
  whyOf "helper" === []
  whyOf "area" === ["Areas are what shapes are for."]
  whyOf "scale" === ["Private helpers need no comment, but may have one."]
  whyOf "Circle" === ["A circle by its radius."]
  whyOf "X" === ["The horizontal coordinate."]
  whyOf "Width" === ["The canvas width."]
  whyOf "limit" === ["Nested values may have a comment."]
  length [() | OrphanDocComment _ _ <- findings] === 1
  map testsOf ["``square area is side squared``", "``uncommented property``", "tests", "helper"] === [[True], [True], [True], [False]]
  [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger model]
    === [ "fsharp/Shapes.fs/module/Shapes.Drawing/function/helper"
        , "fsharp/Shapes.fs/module/Shapes.Drawing/class/Canvas/member/Draw"
        , "fsharp/Shapes.fs/module/Shapes.Drawing/interface/IDraw/member/Draw"
        , "fsharp/Shapes.fs/module/Shapes.Drawing/function/even"
        , "fsharp/Shapes.fs/module/Shapes.Drawing/function/odd"
        , "fsharp/Shapes.fs/module/Shapes.Drawing/function/``uncommented property``"
        , "fsharp/Shapes.fs/module/Shapes.Drawing/value/tests"
        ]
  [renderUnitId u | TestWithoutRequirement u _ <- checkTests (Registry (Map.singleton (ReferenceKey "req/1") (Reference Requirement "squares" "here"))) model] === []

-- | An F# fixture extracted through the sample's profile under a path.
extractAt :: FilePath -> Text -> PropertyT IO Extraction
extractAt path source = do
  profile <- sampleProfile
  loaded <- evalIO (loadProfileInterpreter profile)
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "fsharp" profile interpreter path path source)
  either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result

-- | The units of a model with their requirement, below the file, as kind, name, and requirement.
unitsOf :: Model Evidence -> [(Text, Text, CommentRequirement)]
unitsOf model = [(unitKindText (whatKind (whatOf u)), whatName (whatOf u), unitRequirement u) | u <- modelAllUnits model, unitKindText (whatKind (whatOf u)) /= "file"]
  where
    whatOf = answerValue . unitWhat

-- | The Why bound to each unit, by name.
whysOf :: Model Evidence -> [(Text, Text)]
whysOf model = [(whatName (answerValue (unitWhat u)), whyText (answerValue (decisionWhy d))) | u <- modelAllUnits model, d <- decisionsFor (unitId u) model]

-- | A statically resolved type parameter list may span lines, as F# lets angle brackets do, and a
-- type parameter may be quoted in double backticks; a parser that refused either lost the
-- declaration and reported its documentation as attached to nothing, while a less-than sign that is
-- a comparison must still be read as one. ref:req/fsharp-support ref:dec/fsharp-grammar
prop_fsharpTypeParametersSpanLinesAndMayBeQuoted :: Property
prop_fsharpTypeParametersSpanLinesAndMayBeQuoted = withTests 1 $ property $ do
  Extraction model findings <-
    extractAt
      "Srtp.fs"
      ( T.unlines
          [ "module Srtp"
          , ""
          , "/// Adds anything with a static zero."
          , "let inline addZero< ^a"
          , "                    when ^a : (static member Zero : ^a)"
          , "                    and ^a : (static member (+) : ^a * ^a -> ^a)> (x: ^a) ="
          , "    x + (^a : (static member Zero : ^a) ())"
          , ""
          , "/// Boxes a value."
          , "type Box<'``T``> = { Value: '``T`` }"
          , ""
          , "/// Compares without spaces."
          , "let less a b = a<b"
          , ""
          , "/// Comes after."
          , "let after = 1"
          ]
      )
  [(k, n) | (k, n, _) <- unitsOf model] === [("module", "Srtp"), ("function", "addZero"), ("record", "Box"), ("field", "Value"), ("function", "less"), ("value", "after")]
  map fst (whysOf model) === ["addZero", "Box", "less", "after"]
  [() | OrphanDocComment _ _ <- findings] === []

-- | A union's members may follow a single case whose fields are a multi-line anonymous record, and
-- they are the union's members, documented as members, not part of the case's type.
-- ref:req/fsharp-support ref:dec/fsharp-grammar
prop_theMembersAfterAUnionCaseWithAnAnonymousRecordAreTheUnions :: Property
prop_theMembersAfterAUnionCaseWithAnAnonymousRecordAreTheUnions = withTests 1 $ property $ do
  Extraction model findings <-
    extractAt
      "Union.fs"
      ( T.unlines
          [ "module Union"
          , ""
          , "/// A wrapper."
          , "type Wrapper = Wrapper of {| A: int"
          , "                             B: int |}"
          , "               with"
          , "                   /// The A of the wrapper."
          , "                   member x.A = 1"
          ]
      )
  [(k, n) | (k, n, _) <- unitsOf model] === [("module", "Union"), ("union", "Wrapper"), ("case", "Wrapper"), ("member", "A")]
  lookup "A" (whysOf model) === Just "The A of the wrapper."
  [() | OrphanDocComment _ _ <- findings] === []

-- | A let inside a function is private to it but may carry a Why, and a doc comment on one is its
-- documentation rather than a comment attached to nothing; such a binding needs no comment.
-- ref:req/fsharp-support ref:dec/fsharp-grammar
prop_aDocCommentOnALocalLetBindsToIt :: Property
prop_aDocCommentOnALocalLetBindsToIt = withTests 1 $ property $ do
  Extraction model findings <-
    extractAt
      "Local.fs"
      ( T.unlines
          [ "module Local"
          , ""
          , "/// Adds the helpers' results."
          , "let outer x ="
          , "    /// Steps once."
          , "    let rec step y = if y > 0 then next (y - 1) else 0"
          , "    and next y = step y"
          , "    /// Two, always."
          , "    let two = 2"
          , "    step x + two"
          ]
      )
  unitsOf model
    === [ ("module", "Local", Optional)
        , ("function", "outer", Required)
        , ("function", "step", Optional)
        , ("function", "next", Optional)
        , ("value", "two", Optional)
        ]
  whysOf model === [("outer", "Adds the helpers' results."), ("step", "Steps once."), ("two", "Two, always.")]
  [() | OrphanDocComment _ _ <- findings] === []

-- | With a signature file, F# takes the documentation of what the signature declares from it and
-- hides what it leaves out, so the comment is required on the signature's val and type, the
-- implementation's binding is documented by it, and a binding the signature omits is private.
-- ref:req/fsharp-support ref:dec/fsharp-signatures
prop_aSignatureFileCarriesTheCommentsOfItsImplementation :: Property
prop_aSignatureFileCarriesTheCommentsOfItsImplementation = withTests 1 $ property $ do
  profile <- sampleProfile
  signature <-
    extractAt
      "Lib.fsi"
      ( T.unlines
          [ "module Lib"
          , ""
          , "/// Doubles a number."
          , "val double : int -> int"
          , ""
          , "val triple : int -> int"
          , ""
          , "/// A counter."
          , "type Counter ="
          , "    /// The count."
          , "    member Count : int"
          ]
      )
  implementation <-
    extractAt
      "Lib.fs"
      ( T.unlines
          [ "module Lib"
          , ""
          , "let double x = x * 2"
          , "let triple x = x * 3"
          , "let hidden x = x"
          , ""
          , "type Counter() ="
          , "    member _.Count = 0"
          ]
      )
  let linked = linkSignatures (Map.singleton "fsharp" profile) [("Lib.fsi", Right signature), ("Lib.fs", Right implementation) :: (FilePath, Either Text Extraction)]
  case linked of
    [("Lib.fsi", Right sig'), ("Lib.fs", Right impl')] -> do
      [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger (extractionModel sig')] === ["fsharp/Lib.fsi/module/Lib/val/triple"]
      [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger (extractionModel impl')] === []
      [(k, n, r) | (k, n, r) <- unitsOf (extractionModel sig'), r == Required] === [("val", "double", Required), ("val", "triple", Required), ("class", "Counter", Required), ("member", "Count", Required)]
    _ -> failure

-- | The canonically commented dialect of the F# grammar, with no units of a profile, so every unit
-- comes from the grammar's labels.
dialectProfile :: Profile
dialectProfile = Profile [".fs"] (SplitGrammarFiles "grammars/fsharp/canonically_commented/FSharpLexer.g4" "grammars/fsharp/canonically_commented/FSharpParser.g4") (Name "file") [] defaultCommentSyntax Map.empty Map.empty Map.empty [] Map.empty []

-- | An extraction through the F# dialect.
extractDialect :: FilePath -> Text -> PropertyT IO Extraction
extractDialect path source = do
  loaded <- evalIO (loadProfileInterpreter dialectProfile)
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "fsharp" dialectProfile interpreter path path source)
  either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result

-- | Doc comments are tokens of the dialect, and the lexer hook must place them so the offside rule
-- reads real F# as before: the dialect must find the units the profile finds, with the same
-- requirements and doc comments, on the sample; only the plain license comment the profile binds
-- to the file is no canonical comment in the dialect. ref:req/fsharp-support ref:dec/fsharp-dialect
prop_theFSharpDialectReadsTheViewEngineSampleAsTheProfileDoes :: Property
prop_theFSharpDialectReadsTheViewEngineSampleAsTheProfileDoes = withTests 1 $ property $ do
  let file = "src/Giraffe.ViewEngine/Engine.fs"
  source <- evalIO (T.pack <$> readFile (sampleDir </> "source" </> file))
  Extraction dialect _ <- extractDialect file source
  Extraction profiled _ <- extractAt file source
  let missing model = [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger model]
      unitDecisions model = [renderDecisionId (decisionId d) | d <- modelDecisions model, decisionId d /= decisionIdFor (UnitId ("fsharp" NonEmpty.:| ["src", "Giraffe.ViewEngine", "Engine.fs"]))]
  missing dialect === missing profiled
  unitDecisions dialect === unitDecisions profiled

-- | In the dialect the grammar says where a doc comment binds: above a declaration and its
-- attributes, a case with its bar, a field, a member, and a local let, while one after the
-- attributes or inside an expression binds to nothing and is reported; what is private needs none.
-- ref:req/fsharp-support ref:dec/fsharp-dialect
prop_theFSharpDialectBindsDocCommentsToDeclarationsAndReportsMisplacedOnes :: Property
prop_theFSharpDialectBindsDocCommentsToDeclarationsAndReportsMisplacedOnes = withTests 1 $ property $ do
  Extraction model findings <-
    extractDialect
      "Shapes.fs"
      ( T.unlines
          [ "/// Shapes and their areas. ref:some-key"
          , "module Shapes"
          , ""
          , "/// A shape."
          , "type Shape ="
          , "    /// A circle by its radius."
          , "    | Circle of float"
          , "    | Square of float"
          , ""
          , "/// A point."
          , "type Point ="
          , "    { /// Across."
          , "      X: float"
          , "      Y: float }"
          , ""
          , "[<CompiledName(\"Area\")>]"
          , "/// After the attributes, so an orphan."
          , "let area shape ="
          , "    /// Squares a number."
          , "    let sq x = x * x"
          , "    match shape with"
          , "    /// Inside an expression, so an orphan."
          , "    | Circle r -> 3.0 * sq r"
          , "    | Square w -> sq w"
          , ""
          , "let private hidden = 0"
          , ""
          , "//// Commented-out documentation."
          , "let shown x = x"
          ]
      )
  let whys = [(renderUnitId u, whyText (answerValue (decisionWhy d))) | d <- modelDecisions model, u <- decisionUnits' d]
      decisionUnits' d = case decisionUnits d of u NonEmpty.:| more -> u : more
  whys
    === [ ("fsharp/Shapes.fs/module/Shapes", "Shapes and their areas. ref:some-key")
        , ("fsharp/Shapes.fs/module/Shapes/union/Shape", "A shape.")
        , ("fsharp/Shapes.fs/module/Shapes/union/Shape/case/Circle", "A circle by its radius.")
        , ("fsharp/Shapes.fs/module/Shapes/record/Point", "A point.")
        , ("fsharp/Shapes.fs/module/Shapes/record/Point/field/X", "Across.")
        , ("fsharp/Shapes.fs/module/Shapes/function/area/function/sq", "Squares a number.")
        ]
  length [() | OrphanDocComment _ _ <- findings] === 2
  [renderUnitId u | MissingCanonicalComment u _ <- checkModel emptyRegistry emptyLedger model]
    === ["fsharp/Shapes.fs/module/Shapes/function/area", "fsharp/Shapes.fs/module/Shapes/function/shown"]

-- | The F# compiler warns of a doc comment that is on no valid element and compiles the file, so
-- canon must read a file with one inside an expression, among the arguments of a call, before a
-- match arm, after the attributes, or at the end of a body, keep the Whys of its declarations, and
-- report each such comment as an orphan. ref:req/fsharp-support ref:dec/fsharp-dialect
-- ref:dec/stray-comments
prop_anFSharpDocCommentAnywhereInAFileParsesAndOneThatDocumentsNothingIsAnOrphan :: Property
prop_anFSharpDocCommentAnywhereInAFileParsesAndOneThatDocumentsNothingIsAnOrphan = withTests 1 $ property $ do
  Extraction model findings <-
    extractDialect
      "Odd.fs"
      ( T.unlines
          [ "module Odd"
          , ""
          , "/// A function."
          , "[<Obsolete>]"
          , "/// After the attributes."
          , "let f x ="
          , "    let y ="
          , "        x +"
          , "        /// Inside an expression."
          , "        1"
          , "    let z = max (y,"
          , "                 /// Among the arguments."
          , "                 2)"
          , "    match z with"
          , "    /// Before a match arm."
          , "    | 1 -> 2"
          , "    | _ -> z"
          , "    /// At the end of a body."
          , ""
          , "/// A type."
          , "type T() ="
          , "    member _.M = 1"
          , "    /// At the end of a type."
          ]
      )
  [renderUnitId u | d <- modelDecisions model, u <- NonEmpty.toList (decisionUnits d)]
    === ["fsharp/Odd.fs/module/Odd/function/f", "fsharp/Odd.fs/module/Odd/class/T"]
  sort [positionLine (spanStart sp) | OrphanDocComment _ sp <- findings] === [5, 9, 12, 15, 18, 23]

-- | Parses F# text with the plain grammar, failing the property on a parse error.
parsedOrFail :: Interpreter -> Text -> PropertyT IO ParseTree
parsedOrFail interpreter source =
  either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure (interpretText interpreter (Name "file") "Corpus.fs" source)

-- | The grammar reads a line it cannot read as a declaration as an expression, so a layout it does
-- not know loses a declaration without failing the file. Each of these layouts is one FSharp.Core,
-- Paket, or FAKE uses, and each must be read as the declaration it is: a type's constraints after
-- its parameters, a primary constructor indented below the name with the members left of it, an
-- equals sign on a line of its own, access on each name of a tuple binding, a struct tuple
-- parameter, union cases at the column of type with members and no with, a return type on the
-- line below the parameters, a constraint whose member signature holds an equals sign, and an
-- abbreviation's name below and with its attributes. ref:req/fsharp-support ref:dec/fsharp-grammar
prop_theFSharpGrammarReadsTheDeclarationLayoutsOfTheCorpusAsDeclarations :: Property
prop_theFSharpGrammarReadsTheDeclarationLayoutsOfTheCorpusAsDeclarations = withTests 1 $ property $ do
  interpreter <- interpreterOrFail
  tree <-
    parsedOrFail interpreter $
      T.unlines
        [ "module M"
        , ""
        , "type SetIterator<'T> when 'T: comparison ="
        , "    { mutable stack: int list }"
        , ""
        , "type PrintfFormat<'Printer, 'State>"
        , "        [<DebuggerStepThrough>]"
        , "        (value: string) ="
        , ""
        , "    new (value) = PrintfFormat<'Printer, 'State>(value)"
        , ""
        , "    member x.Value = value"
        , ""
        , "type Config(generateClass: bool)"
        , "// a comment between the constructor and its equals sign"
        , " ="
        , "    member _.GenerateClass = generateClass"
        , ""
        , "let private getStarted, _, public setStarted = create ()"
        , ""
        , "let inline vFst struct (a, _) = a"
        , ""
        , "type Restrictions ="
        , "| Explicit of int"
        , "| AutoDetect"
        , "    override x.ToString() = \"r\""
        , ""
        , "let infer (name: string,"
        , "           group: string) :"
        , "           Result<_, _> ="
        , "    Ok name"
        , ""
        , "let inline NonStructural<'T when 'T: equality and 'T: (static member (=): 'T * 'T -> bool)> = 1"
        , ""
        , "type Lazy<'T> = System.Lazy<'T>"
        , "and"
        , "    [<System.Obsolete(\"obsolete\", true)>]"
        , "    'T ``lazy`` = System.Lazy<'T>"
        ]
  length (treeRuleNodes (Name "otherModuleElement") tree) === 0
  length (treeRuleNodes (Name "recordType") tree) === 1
  length (treeRuleNodes (Name "classType") tree) === 2
  length (treeRuleNodes (Name "unionType") tree) === 1
  length (treeRuleNodes (Name "abbreviationType") tree) === 2
  length (treeRuleNodes (Name "constructorDefinition") tree) === 1
  length (treeRuleNodes (Name "memberDefinition") tree) === 3
  length (treeRuleNodes (Name "functionDefinition") tree) === 2
  length (treeRuleNodes (Name "valueDefinition") tree) === 2

-- | The offside rule compares columns, so a byte order mark must not count as one, or an equals
-- sign one column right of a type at the start of a file is read as level with the namespace; and
-- a less-than or greater-than sign inside parentheses is an operator, as in a constraint's member
-- signature, so it must not open or close the type application the hook lays out as brackets.
-- ref:req/fsharp-support ref:dec/fsharp-grammar
prop_aByteOrderMarkAndAnOperatorInAConstraintLeaveTheFSharpLayoutAsWritten :: Property
prop_aByteOrderMarkAndAnOperatorInAConstraintLeaveTheFSharpLayoutAsWritten = withTests 1 $ property $ do
  interpreter <- interpreterOrFail
  marked <- parsedOrFail interpreter "\65279namespace N\n\ntype C(a: int)\n =\n    member _.A = a\n"
  length (treeRuleNodes (Name "otherModuleElement") marked) === 0
  length (treeRuleNodes (Name "classType") marked) === 1
  constrained <-
    parsedOrFail interpreter $
      T.unlines
        [ "let inline NonStructural<'T"
        , "    when 'T: (static member (<): 'T * 'T -> bool)> : IComparer<'T> = compare"
        , "let g = 2"
        ]
  length (treeRuleNodes (Name "otherModuleElement") constrained) === 0
  length (treeRuleNodes (Name "valueDefinition") constrained) === 2

-- | Fantomas lays out a long primary constructor on the lines below the name, with the equals sign
-- and the body at its column, and its snapshot cases show the other layouts these declarations take:
-- a class ... end body with members after it in a with, end at the column of the members, a
-- union's equals sign on the line below its name, default val, an attribute whose argument is a
-- name, a value named by an as pattern or bound to a struct tuple, and a value's equals sign below
-- its return type. Each must be read as the declaration it is, not as an expression.
-- ref:req/fsharp-support ref:dec/fsharp-grammar
prop_theFSharpGrammarReadsClassAndEndBodiesAndTheLayoutsFantomasWritesAsDeclarations :: Property
prop_theFSharpGrammarReadsClassAndEndBodiesAndTheLayoutsFantomasWritesAsDeclarations = withTests 1 $ property $ do
  interpreter <- interpreterOrFail
  tree <-
    parsedOrFail interpreter $
      T.unlines
        [ "module M"
        , ""
        , "type Long"
        , "    ("
        , "        first: int,"
        , "        second: int"
        , "    )"
        , "    ="
        , "    class"
        , "    end"
        , ""
        , "type C() ="
        , "  class"
        , "   member x.P = 1"
        , "  end"
        , "  with"
        , "    member _.Run() = 1"
        , ""
        , "type D() = class"
        , "    let mutable state = 0"
        , "    end"
        , ""
        , "type Shape"
        , "    = Circle of float"
        , "    | Square of float"
        , ""
        , "type Entity() ="
        , "    abstract Id: int with get, set"
        , "    default val Id = 0 with get, set"
        , "    [<DefaultValue false>]"
        , "    static val mutable private Graph: int"
        , ""
        , "let (first, second) as pair = (1, 2)"
        , ""
        , "let struct (a, b) = struct (1, 2)"
        , ""
        , "let count: int[]"
        , "    = [| 2 |]"
        ]
  length (treeRuleNodes (Name "otherModuleElement") tree) === 0
  length (treeRuleNodes (Name "otherClassMember") tree) === 0
  length (treeRuleNodes (Name "classType") tree) === 4
  length (treeRuleNodes (Name "unionType") tree) === 1
  length (treeRuleNodes (Name "memberDefinition") tree) === 3
  length (treeRuleNodes (Name "valDeclaration") tree) === 1
  length (treeRuleNodes (Name "valueDefinition") tree) === 3
