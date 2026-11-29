-- | Profiles, walking, caching, and project-wide findings must behave on real directories.
module Canon.ProjectTest (tests) where

import Canon.Antlr4.Comment (Comment (..), CommentKind (..))
import Canon.Antlr4.Interpret (loadCombinedInterpreter)
import Canon.Antlr4.Syntax (Name (..))
import Canon.CommentScan (scanCommentsWith)
import Canon.Config (Config (..), Tax (..), Taxes (..), defaultConfig)
import Canon.Extract.Grammar
import Canon.Git.Fill (fillGitFromBlame)
import Canon.Git.Provider (GitError (..), GitProvider (..), staticGitProvider)
import Canon.Git.Shell (runGit)
import Canon.Model
import Canon.Model.Finding (Finding (..), Severity (..), findingKey, findingPending, findingSeverity, renderFinding)
import Canon.Model.Gen (genFinding, genModel, genProfile)
import Canon.Cache
import Canon.Model.Yaml (decodeSorted, encodeSorted)
import Canon.Profile
import Canon.Project
import Canon.Span (Located (..), Position (..), Span (..))
import Canon.Scratch (withScratch)
import Canon.Version (Version (..), canonVersion, parseVersion, patchCompatible)
import Canon.Vetting (Material (..), VettingEntry (..), vettingEntries)
import Canon.Walk (Walked (..))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.ByteString.Lazy as LBS
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Hedgehog (Property, annotate, assert, evalIO, failure, forAll, property, withTests, (===))
import System.Directory (createDirectoryIfMissing, getCurrentDirectory)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "project"
    [ testProperty "an opted-out sign-off tax fails nothing pending and everything else" taxOptOut
    , testProperty "profile yaml round trip" profileRoundTrip
    , testProperty "an empty file is not blamed and raises no git finding" prop_anEmptyFileIsNotBlamedAndRaisesNoGitFinding
    , testProperty "comment scanning follows the profile's syntax" commentScanning
    , testProperty "a profile turns a parse tree into units and decisions" profileExtraction
    , testProperty "the walk stops at nested projects and the root is honoured" nestedProjects
    , testProperty "the walk skips what git ignores but not what it tracks" gitIgnoreHonoured
    , testProperty "findings survive a yaml round trip" findingRoundTrip
    , testProperty "an extraction stored in the cache is found again by its key" cacheRoundTrip
    , testProperty "a cache entry is shared by every side, with each side's paths" cacheSharedAcrossSides
    , testProperty "a requirement cited by a test in any file of the project is tested" requirementAcrossFiles
    , testProperty "ledger and registry entries are pending sign-off once a vetting file exists" materialPending
    , testProperty "a ref: in the prose of a ledger that resolves to nothing fails the check at its line and column, with the nearest key" prop_aRefInLedgerProseThatResolvesToNothingFailsTheCheck
    , testProperty "a ref: in the prose of a ledger counts as no citation, and a placeholder written <KEY> is no citation" prop_ledgerProseCitationsAreNotCounted
    , testProperty "a canon.edn naming another canon version fails the check, and naming this one does not" prop_aCanonEdnNamingAnotherCanonVersionFailsTheCheck
    , testProperty "a canon.edn naming any patch of this canon's minor passes the lockstep, and another minor fails it" prop_aCanonEdnNamingAnyPatchOfThisMinorPassesTheLockstep
    , testProperty "every row the check counts as pending is a material of the survey that ingest records under the same key and digest" prop_everyPendingRowIsASurveyMaterialIngestRecords
    ]

profileRoundTrip :: Property
profileRoundTrip = property $ do
  p <- forAll genProfile
  decodeSorted (encodeSorted p) === Right p

commentScanning :: Property
commentScanning = withTests 1 $ property $ do
  let syntax = CommentSyntax (Just "%") (Just "/*") (Just "*/") ["\""] [] [] [] [] Nothing False []
      source = "%% one\n%% two\nx = \"% not\".\n/* block */ y.\n\n% alone\n"
      found = scanCommentsWith syntax source
  map (commentKind . locatedValue) found === [LineComment, BlockComment, LineComment]
  map (commentText . locatedValue) found === ["%% one\n%% two", "/* block */", "% alone"]
  map (positionLine . spanStart . locatedSpan) found === [1, 4, 6]

tinyGrammar :: T.Text
tinyGrammar =
  T.unlines
    [ "grammar Tiny;"
    , "file_ : definition* EOF ;"
    , "definition : 'def' NAME '(' ')' body ;"
    , "body : '{' definition* '}' ;"
    , "NAME : [a-z]+ ;"
    , "COMMENT : '#' ~[\\r\\n]* -> skip ;"
    , "WS : [ \\t\\r\\n]+ -> skip ;"
    ]

profileExtraction :: Property
profileExtraction = withTests 1 $ property $ do
  interpreter <- evalIO $ withScratch "profile" $ \root -> do
    writeFile (root </> "Tiny.g4") (T.unpack tinyGrammar)
    loadCombinedInterpreter (root </> "Tiny.g4")
  case interpreter of
    Left err -> annotate (show err) >> failure
    Right loaded -> do
      let profile = Profile [".tiny"] (CombinedGrammarFile "Tiny.g4") (Name "file_") [UnitRule (Name "definition") "function" (NameFromToken (Name "NAME") 1) True Nothing False] (CommentSyntax (Just "#") Nothing Nothing ["\""] [] [] [] [] Nothing False []) Map.empty Map.empty Map.empty [] Map.empty []
          source = "# tiny module license:MIT\n\n# why alpha ref:req/1\ndef alpha() { def inner() {} }\n\ndef beta() {}\ndef beta() {}\n"
      result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "tiny" profile loaded "src/x.tiny" "src/x.tiny" source)
      case result of
        Left err -> annotate (T.unpack (renderGrammarExtractError err)) >> failure
        Right (Extraction model findings) -> do
          findings === []
          map (renderUnitId . unitId) (modelAllUnits model) === ["tiny/src/x.tiny", "tiny/src/x.tiny/function/alpha", "tiny/src/x.tiny/function/alpha/function/inner", "tiny/src/x.tiny/function/beta", "tiny/src/x.tiny/function/beta#2"]
          [whatName (answerValue (unitWhat u)) | u <- modelAllUnits model, renderUnitId (unitId u) == "tiny/src/x.tiny/function/beta#2"] === ["beta"]
          map (renderDecisionId . decisionId) (modelDecisions model) === ["decision/tiny/src/x.tiny", "decision/tiny/src/x.tiny/function/alpha"]
          map (whyReferences . answerValue . decisionWhy) (modelDecisions model) === [[], [ReferenceKey "req/1"]]
          map (whyLicenses . answerValue . decisionWhy) (modelDecisions model) === [[ReferenceKey "MIT"], []]
          map (whyText . answerValue . decisionWhy) (modelDecisions model) === ["tiny module license:MIT", "why alpha ref:req/1"]
          [howText u | u <- modelAllUnits model, renderUnitId (unitId u) == "tiny/src/x.tiny/function/beta"] === ["def beta() {}"]
  where
    howText u = case answerValue (unitHow u) of
      HowText t -> t
      HowAt _ -> ""

-- | git refuses to blame a file with no lines, so a file with no text, such as an empty Python
-- __init__.py, must not be blamed, or every such file is reported as git being unavailable.
-- ref:req/python-support ref:dec/git-runner
prop_anEmptyFileIsNotBlamedAndRaisesNoGitFinding :: Property
prop_anEmptyFileIsNotBlamedAndRaisesNoGitFinding = withTests 1 $ property $ do
  let refusing = (staticGitProvider []) {blameOf = \_ _ -> pure (Left (GitFailed 128 "fatal: file has only 0 lines"))}
      empty = Span (Position 1 1) (Position 1 1)
      evidence = DerivedFromParse "empty.py"
      root = CodeUnit (UnitId ("python" :| ["empty.py"])) (Answer (What "empty.py" (UnitKind "file") Nothing) evidence) (Answer (HowAt empty) evidence) (Answer (Where "empty.py" empty [] Nothing) evidence) Nothing Nothing Optional False []
  (_, findings) <- evalIO (fillGitFromBlame refusing "empty.py" root)
  findings === []

nestedProjects :: Property
nestedProjects = withTests 1 $ property $ do
  found <- evalIO $ withScratch "nested" $ \root -> do
    mapM_ (\d -> createDirectoryIfMissing True (root </> d)) ["a", "inner/src", "inner/source/deep"]
    writeFile (root </> "canon.edn") "{:ignore []}\n"
    writeFile (root </> "a/x.g4") "grammar X;\n"
    writeFile (root </> "inner/canon.edn") "{:root \"source\"}\n"
    writeFile (root </> "inner/src/y.g4") "grammar Y;\n"
    writeFile (root </> "inner/source/deep/z.g4") "grammar Z;\n"
    outer <- loadProject root
    innerProject <- loadProject (root </> "inner")
    case (outer, innerProject) of
      (Right o, Right i) -> do
        Walked files projects <- projectFiles o Nothing
        Walked innerFiles _ <- projectFiles i Nothing
        pure (map (drop (length root + 1)) (sort files), map (drop (length root + 1)) projects, map (drop (length root + 1)) innerFiles)
      _ -> pure ([], [], [])
  found === (["a/x.g4"], ["inner"], ["inner/source/deep/z.g4"])

-- | Paths git ignores are skipped wherever the .gitignore that ignores them sits, while an ignored
-- file git tracks is still the project's own. ref:dec/honour-gitignore
gitIgnoreHonoured :: Property
gitIgnoreHonoured = withTests 1 $ property $ do
  found <- evalIO $ withScratch "gitignore" $ \root -> do
    mapM_ (\d -> createDirectoryIfMissing True (root </> d)) ["generated", "src/out", "src/kept"]
    writeFile (root </> "canon.edn") "{:ignore []}\n"
    writeFile (root </> ".gitignore") "generated/\n*.gen.g4\n"
    writeFile (root </> "src/.gitignore") "out/\n"
    mapM_
      (\f -> writeFile (root </> f) "grammar G;\n")
      ["a.g4", "b.gen.g4", "forced.gen.g4", "generated/c.g4", "src/d.g4", "src/out/e.g4", "src/kept/f.gen.g4"]
    initialised <- runGit root ["init", "--quiet"]
    added <- runGit root ["add", "--force", "forced.gen.g4"]
    project <- loadProject root
    case (initialised, added, project) of
      (Right _, Right _, Right p) -> do
        Walked files _ <- projectFiles p Nothing
        pure (Just (sort (map (drop (length root + 1)) files)))
      _ -> pure Nothing
  found === Just ["a.g4", "forced.gen.g4", "src/d.g4"]

findingRoundTrip :: Property
findingRoundTrip = property $ do
  f <- forAll genFinding
  decodeSorted (encodeSorted f) === Right f

cacheRoundTrip :: Property
cacheRoundTrip = property $ do
  model <- forAll genModel
  findings <- forAll (Gen.list (Range.linear 0 3) genFinding)
  parts <- forAll (Gen.list (Range.linear 1 3) (Gen.bytes (Range.linear 0 20)))
  let extraction = Extraction model findings
      key = cacheKey (map LBS.fromStrict parts)
  found <- evalIO $ withScratch "cache" $ \root -> do
    storeCached "." root key (Right extraction)
    lookupCached "." root key
  found === Just (Right extraction)
  other <- forAll (Gen.bytes (Range.linear 21 30))
  assert (cacheKey [LBS.fromStrict other] /= key)

-- | An entry written while reading one side is read by another with that side's paths, so a
-- snapshot of a commit shares the working tree's entries.
cacheSharedAcrossSides :: Property
cacheSharedAcrossSides = withTests 1 $ property $ do
  -- Paths in the model itself are generated relative, never from a root.
  model <- forAll (Gen.filter (not . ("\"./" `isInfixOf`) . show) genModel)
  let at root = Extraction model [UncommittedFile (root </> "src/A.java"), UncommittedLines (root </> "src/B.java") 3]
      key = cacheKey ["shared"]
  found <- evalIO $ withScratch "cache-shared" $ \cache -> do
    storeCached "/snapshots/one" cache key (Right (at "/snapshots/one"))
    fromSnapshot <- lookupCached "/snapshots/two" cache key
    fromHere <- lookupCached "." cache key
    pure (fromSnapshot, fromHere)
  found === (Just (Right (at "/snapshots/two")), Just (Right (at ".")))
  sharedPath "/snapshots/one" "/snapshots/one/src/A.java" === sharedPath "." "./src/A.java"

requirementAcrossFiles :: Property
requirementAcrossFiles = withTests 1 $ property $ do
  here <- evalIO getCurrentDirectory
  let grammar name = here </> "grammars/java/canonically_commented" </> name
  found <- evalIO $ withScratch "requirement" $ \root -> do
    createDirectoryIfMissing True (root </> "src/test")
    writeFile (root </> "canon.edn") ("{:languages {:java {:extensions [\".java\"] :lexer \"" ++ grammar "JavaLexer.g4" ++ "\" :parser \"" ++ grammar "JavaParser.g4" ++ "\" :start \"compilationUnit\"}}}\n")
    writeFile (root </> "canonical_refs.edn") "{:req/1 {:kind :requirement :title \"one\" :locator \"here\"} :req/2 {:kind :requirement :title \"two\" :locator \"here\"}}\n"
    writeFile (root </> "src/test/A.java") (unlines ["package p;", "public class A {", "  /** Verifies one. ref:req/1 */", "  @Test void a() {}", "}"])
    writeFile (root </> "src/test/B.java") (unlines ["package p;", "public class B {", "  /** Verifies nothing in particular. */", "  @Test void b() {}", "}"])
    loaded <- loadProject root
    case loaded of
      Left _ -> pure []
      Right project -> checkProject project Nothing
  [k | RequirementUntested k <- found] === [ReferenceKey "req/2"]
  length [() | TestWithoutRequirement _ _ <- found] === 1

materialPending :: Property
materialPending = withTests 1 $ property $ do
  found <- evalIO $ withScratch "material" $ \root -> do
    writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    writeFile (root </> "canonical_refs.edn") "{:ref/paper-1 {:kind :paper :title \"A paper\" :locator \"here\"}}\n"
    writeFile (root </> "canonical_decisions.edn") "{:dec/x {:status :decided :question \"Why?\" :answer \"Because.\" :opened \"0.1.0\" :decided \"0.1.0\"}}\n"
    before <- either (const []) id <$> (loadProject root >>= either (const (pure (Right []))) (\p -> Right <$> checkProject p Nothing))
    ingested <- loadProject root >>= either (const (pure ("", 0, 0, [], [], ["load"]))) ingestProject
    afterIngest <- loadProject root >>= either (const (pure [])) (\p -> checkProject p Nothing)
    let sign path = do
          signedFile <- readFile path
          let signed = unlines (map (replaceVerdict ":verdict :pending" ":verdict :good") (lines signedFile))
          length signed `seq` writeFile path signed
    sign (root </> "canonical_vetting/ledger/canonical_decisions.edn")
    sign (root </> "canonical_vetting/registry/canonical_refs.edn")
    afterSigning <- loadProject root >>= either (const (pure [])) (\p -> checkProject p Nothing)
    pure ([k | MaterialPending k <- before], (\(_, _, _, fresh, _, _) -> fresh) ingested, [k | MaterialPending k <- afterIngest], [k | MaterialPending k <- afterSigning], [k | VerdictUncommitted k <- afterSigning])
  let (before, fresh, pending, signedPending, uncommitted) = found
  before === []
  Set.fromList fresh === Set.fromList [LedgerKey (ReferenceKey "dec/x"), RegistryKey (ReferenceKey "paper-1")]
  Set.fromList pending === Set.fromList [LedgerKey (ReferenceKey "dec/x"), RegistryKey (ReferenceKey "paper-1")]
  signedPending === []
  Set.fromList uncommitted === Set.fromList [LedgerKey (ReferenceKey "dec/x"), RegistryKey (ReferenceKey "paper-1")]

-- | A string of a ledger entry that cites a key no entry has fails the check, wherever the string
-- is: the answer, the question, an exemption's reason. The finding is at the line and column of the
-- citation in the file, the second line of a multi-line string counted from its own start, and it
-- names the nearest key. ref:dec/edn-ledgers
prop_aRefInLedgerProseThatResolvesToNothingFailsTheCheck :: Property
prop_aRefInLedgerProseThatResolvesToNothingFailsTheCheck = withTests 1 $ property $ do
  found <- evalIO $ withScratch "ledgerprose" $ \root -> do
    writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    writeFile (root </> "canonical_refs.edn") "{:ref/paper-1 {:kind :paper :title \"A paper\" :locator \"here\"}}\n"
    writeFile
      (root </> "canonical_decisions.edn")
      ( unlines
          [ "{"
          , "  :dec/x {:status :open :question \"Why? See ref:paper-2.\" :opened \"0.1.0\" :revisit \"0.2.0\"}"
          , "  :dec/y"
          , "  {"
          , "    :status :open"
          , "    :question \"Which of ref:dec/x and ref:dec/z?\""
          , "    :answer \"First line"
          , "  then ref:dec/q, and ref:paper-1 and <ref:dec/x> fine and ref:<KEY> is an example.\""
          , "    :opened \"0.1.0\""
          , "    :revisit \"0.2.0\""
          , "  }"
          , "}"
          ]
      )
    loaded <- loadProject root
    either (const (pure [])) (\p -> checkProject p Nothing) loaded
  let at fs = [(positionLine (spanStart sp), positionColumn (spanStart sp), k, near) | UnresolvedLedgerReference _ sp k near <- fs]
  at found
    === [ (2, 45, ReferenceKey "paper-2", Just (ReferenceKey "paper-1"))
        , (6, 39, ReferenceKey "dec/z", Just (ReferenceKey "dec/x"))
        , (8, 8, ReferenceKey "dec/q", Just (ReferenceKey "dec/x"))
        ]
  map findingSeverity [f | f@UnresolvedLedgerReference {} <- found] === [Failing, Failing, Failing]
  map (snd . T.breakOn "canonical_decisions" . renderFinding) [f | f@UnresolvedLedgerReference {} <- found]
    === [ "canonical_decisions.edn:2:45: unresolved reference paper-2 in the prose of a ledger; did you mean paper-1?"
        , "canonical_decisions.edn:6:39: unresolved reference dec/z in the prose of a ledger; did you mean dec/x?"
        , "canonical_decisions.edn:8:8: unresolved reference dec/q in the prose of a ledger; did you mean dec/x?"
        ]

-- | The citations of ledger prose resolve, but they do not cite: a decision that is decided and
-- cited by nothing but another entry's prose is still uncited. ref:dec/edn-ledgers
prop_ledgerProseCitationsAreNotCounted :: Property
prop_ledgerProseCitationsAreNotCounted = withTests 1 $ property $ do
  found <- evalIO $ withScratch "ledgercount" $ \root -> do
    writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    writeFile
      (root </> "canonical_decisions.edn")
      "{:dec/a {:status :decided :question \"Why?\" :answer \"Because of ref:dec/b.\" :opened \"0.1.0\" :decided \"0.1.0\"} :dec/b {:status :decided :question \"Why?\" :answer \"Because.\" :opened \"0.1.0\" :decided \"0.1.0\"}}\n"
    loaded <- loadProject root
    either (const (pure [])) (\p -> checkProject p Nothing) loaded
  [f | f@UnresolvedLedgerReference {} <- found] === []
  Set.fromList [k | DecisionUncited k <- found] === Set.fromList [ReferenceKey "dec/a", ReferenceKey "dec/b"]

-- | Ids and digests are only comparable within one canon version, so a project that names the
-- version its rows were written with fails the check under any other, and passes the lockstep
-- under its own or when it names none. ref:req/human-vetting ref:dec/canon-lockstep
prop_aCanonEdnNamingAnotherCanonVersionFailsTheCheck :: Property
prop_aCanonEdnNamingAnotherCanonVersionFailsTheCheck = withTests 1 $ property $ do
  found <- evalIO $ withScratch "lockstep" $ \root -> do
    let checkWith yaml = do
          writeFile (root </> "canon.edn") yaml
          loaded <- loadProject root
          either (const (pure [])) (\p -> checkProject p Nothing) loaded
    other <- checkWith "{:version \"0.1.0\" :canon \"0.0.1\"}\n"
    same <- checkWith ("{:version \"0.1.0\" :canon \"" ++ canonVersion ++ "\"}\n")
    none <- checkWith "{:version \"0.1.0\"}\n"
    pure (other, same, none)
  let (other, same, none) = found
      mismatches fs = [(d, r) | CanonVersionMismatch d r <- fs]
  mismatches other === [("0.0.1", T.pack canonVersion)]
  map findingSeverity [f | f@CanonVersionMismatch {} <- other] === [Failing]
  mismatches same === []
  mismatches none === []

-- | A canon patch never changes ids, digests, or vetting files, so a project naming any patch of the
-- running canon's minor, earlier or later, or the line as major.minor.x, passes the lockstep, while a
-- project naming another minor or major fails it. ref:req/human-vetting ref:dec/canon-lockstep
-- ref:dec/canon-patch-compatibility
prop_aCanonEdnNamingAnyPatchOfThisMinorPassesTheLockstep :: Property
prop_aCanonEdnNamingAnyPatchOfThisMinorPassesTheLockstep = withTests 1 $ property $ do
  running <- maybe failure pure (parseVersion (T.pack canonVersion))
  let render major minor patch = T.intercalate "." (map (T.pack . show) [major, minor, patch])
      sameMinor = [render (versionMajor running) (versionMinor running) p | p <- [0, versionPatch running, versionPatch running + 1, 41]]
      line = [T.pack (show (versionMajor running)) <> "." <> T.pack (show (versionMinor running)) <> ".x"]
      otherMinors = [render (versionMajor running) (versionMinor running + 1) 0, render (versionMajor running + 1) (versionMinor running) (versionPatch running), "0.0.1", "not a version"]
  found <- evalIO $ withScratch "patch" $ \root -> do
    let mismatchesWith named = do
          writeFile (root </> "canon.edn") ("{:version \"0.1.0\" :canon \"" ++ T.unpack named ++ "\"}\n")
          loaded <- loadProject root
          fs <- either (const (pure [])) (\p -> checkProject p Nothing) loaded
          pure [d | CanonVersionMismatch d _ <- fs]
    accepted <- mapM mismatchesWith (sameMinor ++ line)
    refused <- mapM mismatchesWith otherMinors
    pure (accepted, refused)
  let (accepted, refused) = found
  concat accepted === []
  refused === map (: []) otherMinors
  map (`patchCompatible` T.pack canonVersion) (sameMinor ++ line) === map (const True) (sameMinor ++ line)
  map (`patchCompatible` T.pack canonVersion) otherMinors === map (const False) otherMinors

-- | A tool built on canon shows the survey's materials and counts with findingPending, so every
-- pending finding of the check must name a material of the survey by the key ingest writes, with
-- the digest ingest records. ref:req/human-vetting ref:dec/canon-lockstep
prop_everyPendingRowIsASurveyMaterialIngestRecords :: Property
prop_everyPendingRowIsASurveyMaterialIngestRecords = withTests 1 $ property $ do
  here <- evalIO getCurrentDirectory
  let grammar name = here </> "grammars/java/canonically_commented" </> name
  found <- evalIO $ withScratch "survey" $ \root -> do
    createDirectoryIfMissing True (root </> "src")
    writeFile (root </> "canon.edn") ("{:version \"0.1.0\" :languages {:java {:extensions [\".java\"] :lexer \"" ++ grammar "JavaLexer.g4" ++ "\" :parser \"" ++ grammar "JavaParser.g4" ++ "\" :start \"compilationUnit\"}}}\n")
    writeFile (root </> "canonical_refs.edn") "{:ref/paper-1 {:kind :paper :title \"A paper\" :locator \"here\"}}\n"
    writeFile (root </> "canonical_decisions.edn") "{:dec/x {:status :decided :question \"Why?\" :answer \"Because.\" :opened \"0.1.0\" :decided \"0.1.0\" :refs [:ref/paper-1]}}\n"
    writeFile (root </> "src/A.java") (unlines ["package p;", "/** A holds one thing. ref:dec/x */", "public class A {", "  /** The thing, for callers. ref:paper-1 */", "  public int a() { return 1; }", "}"])
    _ <- loadProject root >>= either (const (pure ("", 0, 0, [], [], []))) ingestProject
    loaded <- loadProject root
    case loaded of
      Left _ -> pure ([], [], [])
      Right project -> do
        survey <- surveyProject project Nothing
        let rows = maybe [] (Map.toList . vettingEntries) (projectVetting project)
        pure (surveyMaterials survey, [f | f <- checkProjectOf project survey, findingPending f], rows)
  let (materials', pending, rows) = found
      byKey = Map.fromList [(materialKey m, materialDigest m) | m <- materials']
  annotate (show pending)
  assert (not (null pending))
  [k | Just k <- map findingKey pending, not (Map.member k byKey)] === []
  length [() | f <- pending, findingKey f == Nothing] === 0
  Set.fromList (map fst rows) === Map.keysSet byKey
  [k | (k, e) <- rows, Map.lookup k byKey /= Just (entryDigest e)] === []
  where
    checkProjectOf project survey = surveyReport project survey

-- Opting out of the sign-off tax leaves pending material counted but not failing, and changes
-- nothing else; paying it fails pending material as before. ref:dec/tax-opt-out
taxOptOut :: Property
taxOptOut = property $ do
  f <- forAll genFinding
  let failing = findingSeverity f == Failing
      with tax = defaultConfig {configTaxes = Taxes tax}
  findingFails (with TaxPaid) f === (findingPending f || failing)
  findingFails (with TaxOptedOut) f === (not (findingPending f) && failing)

-- A line with the first occurrence of a word of it replaced by another.
replaceVerdict :: String -> String -> String -> String
replaceVerdict from to line = case T.breakOn (T.pack from) (T.pack line) of
  (before, rest) | not (T.null rest) -> T.unpack (before <> T.pack to <> T.drop (length from) rest)
  _ -> line
