-- | A unit id names a file by its path, and a path may hold a space, as a Swift package's
-- "Parsable Types" directory does, while an id segment may not, so the path's whitespace is
-- percent-encoded and nothing else changes: an id written for such a file reads back, and the id
-- of every other path is the path itself, as it always was. ref:DEC-path-id-segments
-- ref:REQ-path-ids
module Canon.Model.IdTest (tests) where

import Canon.Model.Id
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as T
import Hedgehog (Property, assert, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.FilePath (joinPath)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "ids"
    [ testProperty "a path without whitespace is its own id segments" prop_aPathWithoutWhitespaceIsItsOwnIdSegments
    , testProperty "a path with whitespace gives an id that reads back" prop_aPathWithWhitespaceGivesAnIdThatReadsBack
    , testProperty "an id of before canon 0.4.0 is the id it has now, and back" prop_anOldIdIsTheNewIdAndBack
    ]

-- | A decision is DEC-x in the ledgers and citations of before canon 0.4.0 and dec/x since, a
-- requirement REQ-x and req/x, and any other key is its own name; a key reads in either form and is
-- kept in the new one. ref:DEC-edn-ledgers
prop_anOldIdIsTheNewIdAndBack :: Property
prop_anOldIdIsTheNewIdAndBack = withTests 1 $ property $ do
  normalizeKey "DEC-lossless-green-tree" === "dec/lossless-green-tree"
  normalizeKey "REQ-x" === "req/x"
  normalizeKey "dec/x" === "dec/x"
  normalizeKey "BSD-3-Clause" === "BSD-3-Clause"
  normalizeKey "stardust-reference" === "stardust-reference"
  normalizeKey "DEC-" === "DEC-"
  legacyKey "dec/lossless-green-tree" === "DEC-lossless-green-tree"
  legacyKey "paper-1" === "paper-1"
  map isReferenceKey ["dec/x", "req/a.b-c", "x", "dec/", "/x", "foo/bar", "dec/x/y", "dec/-x"] === [True, True, True, False, False, False, False, False]
  referenceKeyword (ReferenceKey "dec/x") === "dec/x"
  referenceKeyword (ReferenceKey "paper-1") === "ref/paper-1"
  keywordReferenceKey "ref/paper-1" === Just (ReferenceKey "paper-1")
  keywordReferenceKey "req/x" === Just (ReferenceKey "req/x")
  keywordReferenceKey "paper-1" === Nothing
  legacyCitations "see dec/x, and a/dec/y and req/z." === "see DEC-x, and a/dec/y and REQ-z."
  parseVettingKey "ledger/DEC-x" === Just (LedgerKey (ReferenceKey "dec/x"))

-- | Every path canon has given an id so far holds no whitespace, and its segments must stay what
-- they were, the path's directories and file name, so no existing id or digest changes.
-- ref:REQ-path-ids ref:DEC-path-id-segments
prop_aPathWithoutWhitespaceIsItsOwnIdSegments :: Property
prop_aPathWithoutWhitespaceIsItsOwnIdSegments = property $ do
  parts <- forAll (Gen.list (Range.linear 1 5) (Gen.filter (`notElem` [".", ".."]) (Gen.string (Range.linear 1 8) (Gen.element ("aZ09._-%+()[]#@é" :: String)))))
  pathIdSegments (joinPath parts) === map T.pack parts
  pathIdSegments ("./" <> joinPath parts) === map T.pack parts

-- | A path holding a space, a tab, or another whitespace character gives segments that are valid
-- id segments, so the id written for its file parses when the vetting files are read back, and
-- different names stay different. ref:REQ-path-ids ref:DEC-path-id-segments
prop_aPathWithWhitespaceGivesAnIdThatReadsBack :: Property
prop_aPathWithWhitespaceGivesAnIdThatReadsBack = withTests 1 $ property $ do
  pathIdSegments "Sources/ArgumentParser/Parsable Types/ParsableCommand.swift"
    === ["Sources", "ArgumentParser", "Parsable%20Types", "ParsableCommand.swift"]
  pathIdSegments "a\tb/c\160d" === ["a%09b", "c%C2%A0d"]
  let uid = UnitId (NonEmpty.fromList ("swift" : pathIdSegments "Parsable Types/A.swift" ++ ["struct", "A"]))
  parseUnitId (renderUnitId uid) === Just uid
  parseDecisionId (renderDecisionId (decisionIdFor uid)) === Just (decisionIdFor uid)
  assert (pathIdSegments "a b" /= pathIdSegments "a  b")
