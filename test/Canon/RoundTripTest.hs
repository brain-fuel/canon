-- | The round-trip gate of canon check: where two byte strings first differ, what an outcome says,
-- how a finding is written and read back, and the gate over a directory that holds a Haskell file,
-- one with a syntax error, a file no profile reads, and a binary one. ref:dec/round-trip-gate
module Canon.RoundTripTest (tests) where

import Canon.Model.Finding (Finding (..), findingLocation, findingSeverity, renderFinding, Severity (..))
import Canon.Project (RoundTripSummary (..), checkProjectSummarised, loadProject)
import Canon.RoundTrip
import Canon.Scratch (withScratch)
import Data.Aeson (decode, encode)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hedgehog (Property, evalIO, failure, forAll, property, withTests, (===), assert)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.FilePath ((</>))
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
