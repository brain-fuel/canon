-- | The round-trip gate of canon check: where two byte strings first differ, what an outcome says,
-- how a finding is written and read back, and the gate over a directory that holds a Haskell file,
-- one with a syntax error, a file no profile reads, and a binary one. ref:dec/round-trip-gate
module Canon.RoundTripTest (tests) where

import Canon.Model.Finding (Finding (..), findingLocation, findingSeverity, renderFinding, Severity (..))
import Canon.Config (Config (..))
import Canon.Project (Project (..), RoundTripSummary (..), Survey (..), checkProjectSummarised, extractAll, loadProject, projectFiles, surveyProject)
import Canon.RoundTrip
import Canon.Scratch (withScratch)
import Data.Aeson (decode, encode)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hedgehog (Property, evalIO, failure, forAll, property, withTests, (===), assert)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (createDirectoryIfMissing, getCurrentDirectory, listDirectory)
import Data.List (sort)
import System.FilePath (takeDirectory, (</>))
import System.Process (callProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "round-trip gate"
    [ testProperty "equal bytes do not differ and any edit is found at its first differing byte" prop_equalBytesDoNotDifferAndAnyEditIsFoundAtItsFirstDifferingByte
    , testProperty "a difference is located by line and byte column with an excerpt of each side" prop_aDifferenceIsLocatedByLineAndByteColumnWithAnExcerptOfEachSide
    , testProperty "an outcome becomes a failing finding at the file, and a finding is written and read back" prop_anOutcomeBecomesAFailingFindingAtTheFileAndAFindingIsWrittenAndReadBack
    , testProperty "a submodule is named by its path in .gitmodules" prop_aSubmoduleIsNamedByItsPathInGitmodules
    , testProperty "a submodule is found by its path from the repository's top level, and a project in a subdirectory finds its own" prop_aSubmoduleIsFoundByItsPathFromTheRepositorysTopLevel
    , testProperty "an include opts a file of vendor into the extraction and the gate alike" prop_anIncludeOptsAFileOfVendorIntoTheExtractionAndTheGateAlike
    , testProperty "the gate reads what the extraction left in the cache and says what a parse of its own does" prop_theGateReadsWhatTheExtractionLeftInTheCache
    , testProperty "the gate reads every text file, leaves a binary one out, and reports a syntax error once" prop_theGateReadsEveryTextFileLeavesABinaryOneOutAndReportsASyntaxErrorOnce
    ]

prop_equalBytesDoNotDifferAndAnyEditIsFoundAtItsFirstDifferingByte :: Property
prop_equalBytesDoNotDifferAndAnyEditIsFoundAtItsFirstDifferingByte = property $ do
  bytes <- forAll (Gen.bytes (Range.linear 0 40))
  firstDifference bytes bytes === Nothing
  at <- forAll (Gen.int (Range.linear 0 (B.length bytes)))
  let edited = B.take at bytes <> B.singleton 0xff <> B.drop (at + 1) bytes
  case firstDifference bytes edited of
    Nothing -> assert (edited == bytes)
    Just (line, column, _, _) -> do
      -- the line and column are those of the byte at `at` in the first string
      line === 1 + B.count 10 (B.take at bytes)
      column === 1 + at - maybe 0 (+ 1) (B.elemIndexEnd 10 (B.take at bytes))

prop_aDifferenceIsLocatedByLineAndByteColumnWithAnExcerptOfEachSide :: Property
prop_aDifferenceIsLocatedByLineAndByteColumnWithAnExcerptOfEachSide = withTests 1 . property $ do
  let bytes = TE.encodeUtf8
  firstDifference (bytes "ab\ncd\nef") (bytes "ab\ncX\nef") === Just (2, 2, "\"d\\nef\"", "\"X\\nef\"")
  -- a tree that prints less, or more, differs where the shorter ends
  firstDifference (bytes "ab\n") (bytes "ab") === Just (1, 3, "\"\\n\"", "<end of file>")
  firstDifference (bytes "ab") (bytes "ab\n\n") === Just (1, 3, "<end of file>", "\"\\n\\n\"")
  -- a multi-byte character cut by the difference is shown as what it can be
  firstDifference (bytes "é") (bytes "e") === Just (1, 1, "\"\\233\"", "\"e\"")
  judge (bytes "x = 1\n") (Right "x = 1\n") === RoundTrips
  judge (bytes "x = 1\n") (Right "x  = 1\n") === Differs 1 3 "\"= 1\\n\"" "\" = 1\\n\""
  judge (bytes "x") (Left "no lexer") === NoTree "no lexer"

prop_anOutcomeBecomesAFailingFindingAtTheFileAndAFindingIsWrittenAndReadBack :: Property
prop_anOutcomeBecomesAFailingFindingAtTheFileAndAFindingIsWrittenAndReadBack = withTests 1 . property $ do
  outcomeFinding "a.hs" RoundTrips === Nothing
  let differs = RoundTripDiffers "a.hs" 3 7 "\"x\"" "\"y\""
      none = RoundTripNoTree "b.hs" "no interpreter for haskell"
  outcomeFinding "a.hs" (Differs 3 7 "\"x\"" "\"y\"") === Just differs
  outcomeFinding "b.hs" (NoTree "no interpreter for haskell") === Just none
  renderFinding differs === "a.hs:3:7: round trip: the tree prints back differently, expected \"x\" but got \"y\""
  findingSeverity differs === Failing
  findingSeverity none === Failing
  -- a whole-file finding, so a diff keeps it when the file is touched
  findingLocation differs === Just ("a.hs", Nothing)
  decode (encode differs) === Just differs
  decode (encode none) === Just none
  decode (encode (Differs 3 7 "x" "y")) === Just (Differs 3 7 "x" "y")
  decode (encode RoundTrips) === Just RoundTrips

prop_aSubmoduleIsNamedByItsPathInGitmodules :: Property
prop_aSubmoduleIsNamedByItsPathInGitmodules = withTests 1 . property $ do
  submodulePaths "[submodule \"a\"]\n\tpath = lang_samples/go-uuid\n\turl = https://example.com/x.git\n[submodule \"b\"]\n\tpath = vendor/y\n\turl = z\n"
    === ["lang_samples/go-uuid", "vendor/y"]
  submodulePaths "" === []

prop_theGateReadsEveryTextFileLeavesABinaryOneOutAndReportsASyntaxErrorOnce :: Property
prop_theGateReadsEveryTextFileLeavesABinaryOneOutAndReportsASyntaxErrorOnce = withTests 1 . property $ do
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  (findings, summary, again) <- evalIO $ withScratch "round-trip-gate" $ \root -> do
    B.writeFile (root </> "Good.hs") (TE.encodeUtf8 "x :: Int\nx = 1\n")
    B.writeFile (root </> "Broken.hs") (TE.encodeUtf8 "x :: Int\nx = = =\n\ny = 2\n")
    B.writeFile (root </> "notes.zzz") (TE.encodeUtf8 "notes  \r\nwith crlf\r\n")
    B.writeFile (root </> "empty.zzz") B.empty
    B.writeFile (root </> "blob.zzz") (B.pack [0, 1, 2, 3])
    B.writeFile (root </> "latin.zzz") (B.pack [0x63, 0xe9])
    (fs, s) <- checkProjectSummarised project (Just root)
    -- the second run reads the outcomes the first kept, and says the same
    (fs', s') <- checkProjectSummarised project (Just root)
    pure (fs, s, (fs', s'))
  let gate = [f | f@(RoundTripDiffers {}) <- findings] ++ [f | f@(RoundTripNoTree {}) <- findings]
  gate === []
  -- Good.hs, Broken.hs, notes.zzz and empty.zzz are read; blob.zzz and latin.zzz are binary
  summary === RoundTripSummary 4 2
  -- the syntax error is the extraction's finding, once, and the gate adds none
  length [() | ExtractionFailed p _ <- findings, "Broken.hs" `T.isSuffixOf` T.pack p] === 1
  again === (findings, summary)

writeAll :: FilePath -> [(FilePath, String)] -> IO ()
writeAll root files = mapM_ (\(f, c) -> createDirectoryIfMissing True (takeDirectory (root </> f)) >> B.writeFile (root </> f) (TE.encodeUtf8 (T.pack c))) files

-- | A project in a directory that reads Java by the grammar canon ships, and what else its canon.edn says.
javaProject :: FilePath -> String -> IO Project
javaProject root extra = do
  here <- getCurrentDirectory
  let grammar name = here </> "grammars/java/canonically_commented" </> name
  writeAll root [("canon.edn", "{:languages {:java {:extensions [\".java\"] :lexer \"" ++ grammar "JavaLexer.g4" ++ "\" :parser \"" ++ grammar "JavaParser.g4" ++ "\" :start \"compilationUnit\"}} " ++ extra ++ "}\n")]
  loaded <- loadProject root
  either (const (fail "the project does not load")) pure loaded

prop_aSubmoduleIsFoundByItsPathFromTheRepositorysTopLevel :: Property
prop_aSubmoduleIsFoundByItsPathFromTheRepositorysTopLevel = withTests 1 . property $ do
  (inSubdirectory, atTop, outsideRepository) <- evalIO $ withScratch "gate-submodule" $ \top -> do
    callProcess "git" ["-C", top, "init", "-q"]
    -- .gitmodules is at the top of the repository and names the submodule from there
    writeAll top [(".gitmodules", "[submodule \"lib\"]\n\tpath = app/lib\n\turl = https://example.com/lib.git\n"), ("app/canon.edn", "{}\n"), ("app/own.zzz", "own\n"), ("app/lib/theirs.zzz", "theirs\n"), ("app/lib/more.zzz", "more\n")]
    app <- either (const (fail "app")) pure =<< loadProject (top </> "app")
    (_, below) <- checkProjectSummarised app Nothing
    -- a project at the top of its repository names its submodule as before
    writeAll top [("canon.edn", "{}\n"), ("lib/x.zzz", "x\n")]
    root <- either (const (fail "top")) pure =<< loadProject top
    -- app is a nested project here, so the walk stops at it
    (_, above) <- checkProjectSummarised root Nothing
    -- no repository: a .gitmodules beside the project is read
    outside <- withScratch "gate-submodule-bare" $ \bare -> do
      writeAll bare [("canon.edn", "{}\n"), (".gitmodules", "[submodule \"lib\"]\n\tpath = lib\n"), ("own.zzz", "own\n"), ("lib/theirs.zzz", "theirs\n")]
      bareProject <- either (const (fail "bare")) pure =<< loadProject bare
      snd <$> checkProjectSummarised bareProject Nothing
    pure (below, above, outside)
  -- app/canon.edn and app/own.zzz are read, and app/lib, the submodule, is not; the path from the
  -- project's directory (lib) names nothing there, so both of its files were read before
  inSubdirectory === RoundTripSummary 2 0
  -- canon.edn, .gitmodules and lib/x.zzz; app is a nested project and left to its own check
  atTop === RoundTripSummary 3 0
  -- canon.edn, .gitmodules and own.zzz; lib is the submodule
  outsideRepository === RoundTripSummary 3 0

prop_anIncludeOptsAFileOfVendorIntoTheExtractionAndTheGateAlike :: Property
prop_anIncludeOptsAFileOfVendorIntoTheExtractionAndTheGateAlike = withTests 1 . property $ do
  let source name = "package p;\npublic class " ++ name ++ " {}\n"
      readIn root extra = do
        project <- javaProject root extra
        survey <- surveyProject project Nothing
        pure (sort (map (drop (length root + 1) . fst) (surveyExtracted survey)), surveyRoundTrip survey)
  (without, single, subtree, ignoredStill) <- evalIO $ withScratch "gate-include" $ \root -> do
    writeAll root [("Own.java", source "Own"), ("vendor/a/A.java", source "A"), ("vendor/a/b.zzz", "b\n"), ("vendor/c/C.java", source "C"), ("vendor/ignored/I.java", source "I"), ("vendor/ignored/i.zzz", "i\n")]
    w <- readIn root ""
    one <- readIn root ":include [\"vendor/a/A.java\"]"
    tree' <- readIn root ":include [\"vendor/a/\" \"!vendor/a/b.zzz\"]"
    stillIgnored <- readIn root ":ignore [\"vendor/ignored/\"] :include [\"vendor/ignored/\" \"vendor/c/\"]"
    pure (w, one, tree', stillIgnored)
  -- the gate reads canon.edn and Own.java, with the extraction; nothing of vendor
  without === (["Own.java"], RoundTripSummary 2 0)
  -- one file deep in vendor: the extraction and the gate both read it, and nothing beside it
  single === (["Own.java", "vendor/a/A.java"], RoundTripSummary 3 0)
  -- a subtree with a part of it opted out again
  subtree === (["Own.java", "vendor/a/A.java"], RoundTripSummary 3 0)
  -- the project's :ignore is not undone by an include: the extraction leaves vendor/ignored out, and
  -- the gate, which :ignore does not apply to, reads the built-in skip alone, which the include of
  -- vendor/ignored/ reverses, so it reads its two files, vendor/c/C.java, Own.java and canon.edn
  ignoredStill === (["Own.java", "vendor/c/C.java"], RoundTripSummary 5 0)

prop_theGateReadsWhatTheExtractionLeftInTheCache :: Property
prop_theGateReadsWhatTheExtractionLeftInTheCache = withTests 1 . property $ do
  (afterExtraction, cold, warm) <- evalIO $ withScratch "gate-shared" $ \root -> do
    writeAll root [("Good.java", "package p;\npublic class Good {}\n"), ("Other.java", "package p;\npublic class Other {}\n"), ("Broken.java", "package p;\npublic class { = = }\n")]
    project <- javaProject root ""
    let outcomes = do
          names <- listDirectory (root </> ".canon-cache")
          texts <- mapM (\n -> B.readFile (root </> ".canon-cache" </> n)) names
          pure (length [() | t <- texts, "\"outcome\"" `B.isInfixOf` t])
    walked <- projectFiles project Nothing
    _ <- extractAll project walked
    kept <- outcomes
    first <- checkProjectSummarised project Nothing
    second <- checkProjectSummarised project Nothing
    pure (kept, first, second)
  -- the extraction alone kept the outcome of the two files that parse, parsing each once for both; the
  -- file with a syntax error is read by the gate, and the second check says what the first did
  afterExtraction === 2
  warm === cold
  assert (null [f | f@(RoundTripDiffers {}) <- fst cold])
