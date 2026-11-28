-- | The ledger must read and order as the specification says, and the repository's own ledger must
-- load. ref:DEC-decision-ledger
module Canon.DecisionsTest (tests) where

import Canon.Decisions
import Canon.Version
import Canon.Model.Gen (genLedger, genVersion)
import Canon.Model.Id (ReferenceKey (..))
import Canon.Edn.Print (printEdn)
import Canon.Model.Yaml (decodeSorted)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import Hedgehog (Property, assert, evalIO, forAll, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "decisions"
    [ testProperty "ledger edn round trip" ledgerRoundTrip
    , testProperty "a ledger of before canon 0.4.0 reads with its keys in the new form" legacyLedgerReads
    , testProperty "an error in a ledger is placed at its line and column" ledgerErrorsAreLocated
    , testProperty "version parse after render" versionRoundTrip
    , testProperty "an open decision without a revisit version is rejected" openNeedsRevisit
    , testProperty "the repository ledger loads with its open and decided entries" repositoryLedgerLoads
    , testProperty "precedence follows the semantic versioning specification" semverPrecedence
    , testProperty "build metadata does not affect precedence" buildMetadataIgnored
    , testProperty "leading zeros and empty identifiers are rejected" strictSyntax
    ]

ledgerRoundTrip :: Property
ledgerRoundTrip = property $ do
  ledger <- forAll genLedger
  parseLedger (printEdn (ledgerToValue ledger)) === Right ledger

legacyLedgerReads :: Property
legacyLedgerReads = withTests 1 $ property $ do
  let old = BS8.pack ("DEC-a:\n  status: decided\n  question: q\n  answer: see " <> "ref:" <> "DEC-b\n  opened: 0.1.0\n  decided: 0.1.0\n  refs: [REQ-c, paper-1]\n")
  fmap (Map.keys . ledgerEntries) (decodeSorted old) === Right [ReferenceKey "dec/a"]
  fmap (fmap entryRefs . Map.elems . ledgerEntries) (decodeSorted old) === Right [[ReferenceKey "req/c", ReferenceKey "paper-1"]]

ledgerErrorsAreLocated :: Property
ledgerErrorsAreLocated = withTests 1 $ property $ do
  parseLedger "{\n  :dec/a\n  {\n    :status :decided\n    :quesion \"q\"\n  }\n}\n" === Left "5:5: unknown key :quesion; did you mean :question?"
  parseLedger "{:a {:status :open}}" === Left "1:2: expected a keyword with a namespace, as :dec/name or :ref/name, found :a"

versionRoundTrip :: Property
versionRoundTrip = property $ do
  v <- forAll genVersion
  parseVersion (renderVersion v) === Just v

openNeedsRevisit :: Property
openNeedsRevisit = withTests 1 $ property $ do
  let bad = "{:dec/k {:status :open :question \"q\" :opened \"0.1.0\"}}"
      good = "{:dec/k {:status :open :question \"q\" :opened \"0.1.0\" :revisit \"0.2.0\"}}"
  assert (either (const True) (const False) (parseLedger bad))
  fmap (Map.keys . ledgerEntries) (parseLedger good) === Right [ReferenceKey "dec/k"]

repositoryLedgerLoads :: Property
repositoryLedgerLoads = withTests 1 $ property $ do
  result <- evalIO (readLedgerFile defaultLedgerFileName)
  case result of
    Left err -> fail (show err)
    Right ledger -> do
      fmap entryStatus (lookupDecision (ReferenceKey "dec/parser-foundation") ledger) === Just Decided
      fmap entryStatus (lookupDecision (ReferenceKey "dec/precedence-climbing") ledger) === Just Decided
      fmap entryStatus (lookupDecision (ReferenceKey "dec/comment-attachment") ledger) === Just Open
      assert (Map.size (ledgerEntries ledger) >= 8)

semverPrecedence :: Property
semverPrecedence = withTests 1 $ property $ do
  let ordered = ["1.0.0-alpha", "1.0.0-alpha.1", "1.0.0-alpha.beta", "1.0.0-beta", "1.0.0-beta.2", "1.0.0-beta.11", "1.0.0-rc.1", "1.0.0", "1.0.1", "1.1.0", "2.0.0"]
  parsed <- maybe (fail "unparsable") pure (traverse parseVersion ordered)
  assert (and (zipWith (<) parsed (drop 1 parsed)))
  map renderVersion parsed === ordered

buildMetadataIgnored :: Property
buildMetadataIgnored = property $ do
  v <- forAll genVersion
  let stripped = v {versionBuild = []}
      tagged = v {versionBuild = ["build", "7"]}
  compare stripped tagged === EQ
  parseVersion (renderVersion tagged) === Just tagged

strictSyntax :: Property
strictSyntax = withTests 1 $ property $ do
  parseVersion "01.0.0" === Nothing
  parseVersion "1.0" === Nothing
  parseVersion "1.0.0.0" === Nothing
  parseVersion "1.0.0-" === Nothing
  parseVersion "1.0.0-01" === Nothing
  fmap versionPreRelease (parseVersion "1.0.0-x.7.z-9") === Just [AlphanumericIdentifier "x", NumericIdentifier 7, AlphanumericIdentifier "z-9"]
