-- | Each vetting file must round-trip, and verdicts, digests, and assessors must behave as rule 7
-- says. ref:dec/comment-vetting ref:dec/vetting-layout
module Canon.VettingTest (tests) where

import Canon.Git.Commit
import Canon.Git.Provider (StaticGit (..), staticGitProvider, staticGitProviderWith)
import Canon.Model
import Canon.Model.Finding (Finding (..), Severity (..), findingSeverity)
import Canon.Config (Config (..), Disposition (..), defaultConfig)
import Canon.Decisions (DecisionEntry (entryQuestion), Ledger (..), emptyLedger)
import Canon.Model.Gen (genDecisionEntry, genDecisionId, genModel, genReference, genVetting, genVettingEntries, genVersion, genWhere, genWhy)
import Canon.Registry (Reference (..), ReferenceKind (..), Registry (..), emptyRegistry)
import Canon.Model.Yaml (decodeSorted, encodeSorted)
import Canon.Span (Position (..), Span (..))
import Canon.Version (parseVersion)
import Canon.Vetting
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Hedgehog (Property, assert, evalIO, failure, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "vetting"
    [ testProperty "the rendered vetting file reads back to the same entries" renderRoundTrip
    , testProperty "every entry's verdict line is found in the rendered file" verdictLineScan
    , testProperty "ingest records only unknown decisions as pending and is idempotent" ingestPending
    , testProperty "findings follow the verdict and the comment digest" verdictFindings
    , testProperty "the assessor is the author of the commit that wrote the verdict" assessorFromBlame
    , testProperty "an entry whose decision no longer exists is an orphan verdict" orphanVerdicts
    , testProperty "ledger and registry entries are material: pending until signed, stale when edited" materialSignOff
    , testProperty "the digest of a registry row reads the ids of its title and its locator in the old form" registryDigestKeepsLegacyIds
    , testProperty "the old comment-only key form still reads" legacyKeys
    , testProperty "rows of a declared kind are pending while open and reported when unknown" declaredKinds
    , testProperty "a pending row of vanished material is dropped and a signed one never is" prop_aPendingRowOfVanishedMaterialIsDroppedAndASignedOneNeverIs
    ]

declaredKinds :: Property
declaredKinds = withTests 1 $ property $ do
  let kinds = Map.singleton "mutant" (Map.fromList [("unreviewed", DispositionOpen), ("logical-equivalency", DispositionClosed), ("inadequate-testing", DispositionWork)])
      row w = (KindKey "mutant" w, VettingEntry (maybe Pending id (parseVerdict w)) "sha256:0123456789abcdef" Nothing Nothing Nothing)
      vetting = Vetting (Map.fromList [("mutant/a.hs.yaml", Map.fromList [row "unreviewed", row "logical-equivalency", row "inadequate-testing", row "nonsense"]), ("other/x.yaml", Map.singleton (KindKey "other" "1") (VettingEntry Pending "sha256:0123456789abcdef" Nothing Nothing Nothing))])
      found = kindFindings kinds vetting Map.empty
  [k | KindPending k <- found] === [KindKey "mutant" "unreviewed"]
  [k | VerdictUnknown k _ <- found] === [KindKey "mutant" "nonsense"]
  [k | KindUndeclared k <- found] === [KindKey "other" "1"]
  -- The name kind is known to every project without a declaration. ref:dec/name-kind
  let names = Vetting (Map.singleton "name/a.hs.yaml" (Map.singleton (KindKey "name" "haskell/a.hs/function/f") (VettingEntry Pending "sha256:0123456789abcdef" Nothing Nothing Nothing)))
      withBuiltin = kindFindings (configKinds defaultConfig) names Map.empty
  [k | KindPending k <- withBuiltin] === [KindKey "name" "haskell/a.hs/function/f"]
  [k | KindUndeclared k <- withBuiltin] === []
  [k | VerdictOrphan k <- orphanVerdictFindings vetting Set.empty] === []
  parseVerdict "logical-equivalency" === Just (Word "logical-equivalency")
  parseVerdict "Bad Word" === Nothing

materialSignOff :: Property
materialSignOff = property $ do
  entry <- forAll genDecisionEntry
  reference <- forAll genReference
  let key = ReferenceKey "dec/x"
      refKey = ReferenceKey "paper-x"
      ledger = Ledger (Map.singleton key entry)
      registry = Registry (Map.singleton refKey reference)
      items = materials "canonical_decisions.edn" "canonical_refs.edn" [] ledger registry
  map materialKey items === [LedgerKey key, RegistryKey refKey]
  map materialFile items === ["ledger/canonical_decisions.edn", "registry/canonical_refs.edn"]
  map materialText items === [entryQuestion entry, referenceTitle reference]
  let (ingested, fresh) = ingest emptyVetting items
  Set.fromList fresh === Set.fromList [LedgerKey key, RegistryKey refKey]
  [k | MaterialPending k <- materialFindings Nothing ingested Map.empty ledger registry] === [LedgerKey key, RegistryKey refKey]
  let signed = mapEntries (\e -> e {entryVerdict = Good}) ingested
  materialFindings Nothing signed Map.empty ledger registry === []
  let edited = Ledger (Map.singleton key entry {entryQuestion = entryQuestion entry <> "?"})
  [k | MaterialStale k <- materialFindings Nothing signed Map.empty edited registry] === [LedgerKey key]
  [k | VerdictOrphan k <- orphanVerdictFindings signed (Set.singleton (LedgerKey key))] === [RegistryKey refKey]

-- | A verdict signed over a registry row before its ids were rewritten still applies after: the
-- digest of a locator that says canonical_decisions.yaml#dec/a is the one of canonical_decisions.yaml#DEC-a.
-- ref:dec/edn-ledgers
registryDigestKeepsLegacyIds :: Property
registryDigestKeepsLegacyIds = withTests 1 $ property $ do
  let row title locator = Reference Requirement title locator
  registryDigest (row "One, see dec/a" "canonical_decisions.yaml#dec/a") === registryDigest (row "One, see DEC-a" "canonical_decisions.yaml#DEC-a")
  assert (registryDigest (row "One" "canonical_decisions.yaml#dec/a") /= registryDigest (row "One" "canonical_decisions.yaml#dec/b"))
  -- and so is the file part: the migrated locator has the digest of the one before the migration
  registryDigest (row "One" "canonical_decisions.edn#dec/a") === registryDigest (row "One" "canonical_decisions.yaml#DEC-a")
  registryDigest (row "One" "canonical_refs.edn#req/a") === registryDigest (row "One" "canonical_refs.yaml#REQ-a")
  -- a locator at another EDN file is not a ledger's and keeps its name
  assert (registryDigest (row "One" "notes.edn#section") /= registryDigest (row "One" "notes.yaml#section"))

legacyKeys :: Property
legacyKeys = withTests 1 $ property $ do
  let d = DecisionId (UnitId ("java" :| ["A.java", "class", "A"]))
  parseVettingKey "decision/java/A.java/class/A" === Just (CommentKey d)
  parseVettingKey "ledger/DEC-x" === Just (LedgerKey (ReferenceKey "dec/x"))
  parseVettingKey "registry/paper-1" === Just (RegistryKey (ReferenceKey "paper-1"))
  parseVettingKey "elsewhere/x" === Just (KindKey "elsewhere" "x")
  parseVettingKey "mutant/60dc5db9fbf6" === Just (KindKey "mutant" "60dc5db9fbf6")
  parseVettingKey "nokey" === Nothing
  parseVettingKey "Mutant/x" === Nothing
  renderVettingKey (LedgerKey (ReferenceKey "dec/x")) === "ledger/dec/x"
  parseVettingKey "ledger/dec/x" === Just (LedgerKey (ReferenceKey "dec/x"))
  renderVettingKey (KindKey "mutant" "abc") === "mutant/abc"

renderRoundTrip :: Property
renderRoundTrip = property $ do
  entries <- forAll genVettingEntries
  parseVetting (renderVetting entries) === Right entries
  -- The same verdicts as the YAML of before canon 0.4.0 wrote them read the same.
  decodeSorted (encodeSorted entries) === Right entries

verdictLineScan :: Property
verdictLineScan = property $ do
  entries <- forAll genVettingEntries
  let rendered = renderVetting entries
      found = verdictLines rendered
  Map.keysSet found === Map.keysSet entries
  assert (all (\n -> ":verdict" `T.isInfixOf` (T.lines rendered !! (n - 1))) (Map.elems found))

ingestPending :: Property
ingestPending = property $ do
  model <- forAll genModel
  existing <- forAll genVetting
  let items = materials "canonical_decisions.edn" "canonical_refs.edn" (modelDecisions model) emptyLedger emptyRegistry
      (once, fresh) = ingest existing items
      (twice, again) = ingest once items
  again === []
  twice === once
  Set.fromList fresh === Set.difference (Set.fromList (map (CommentKey . decisionId) (modelDecisions model))) (Map.keysSet (vettingEntries existing))
  assert (all (\d -> fmap entryVerdict (Map.lookup d (vettingEntries once)) == Just Pending) fresh)
  assert (all (\d -> Map.lookup d (vettingEntries once) == Map.lookup d (vettingEntries existing)) (Map.keys (vettingEntries existing)))
  assert (all (\m -> Map.member (materialKey m) (Map.findWithDefault Map.empty (materialFile m) (vettingFiles once))) [m | m <- items, materialKey m `elem` fresh])

decisionWith :: DecisionId -> Why -> Where -> Decision Evidence
decisionWith d why w = Decision d (UnitId ("x" :| []) :| []) (Answer why (Asserted (Assertion "f" (whereSpan w)))) w Nothing

modelOf :: [Decision Evidence] -> Model Evidence
modelOf ds = Model "lang" (Just "0.2.0") Nothing [] ds

verdictFindings :: Property
verdictFindings = property $ do
  d <- forAll genDecisionId
  why <- forAll genWhy
  w <- forAll genWhere
  revisit <- forAll genVersion
  let decision = decisionWith d why w
      model = modelOf [decision]
      digest = commentDigest why
      entry verdict = single (CommentKey d) (VettingEntry verdict digest Nothing Nothing Nothing)
      kinds vetting = map kindOf (vettingFindings (Just "0.2.0") vetting Map.empty model)
  kinds emptyVetting === ["pending"]
  kinds (entry Pending) === ["pending"]
  kinds (entry Good) === []
  kinds (entry Bad) === ["bad"]
  kinds (single (CommentKey d) (VettingEntry Good (T.reverse digest <> "x") Nothing Nothing Nothing)) === ["stale"]
  kinds (entry Deferred) === ["withoutRevisit"]
  let deferredUntil v = single (CommentKey d) (VettingEntry Deferred digest (Just v) Nothing Nothing)
      now = maybe (error "version") id (parseVersion "0.2.0")
  kinds (deferredUntil revisit) === [if revisit <= now then "pastRevisit" else "deferred"]
  map findingSeverity (vettingFindings (Just "0.2.0") (deferredUntil revisit) Map.empty model) === [if revisit <= now then Failing else Informational]
  where
    kindOf f = case f of
      CommentPending {} -> "pending" :: String
      CommentStale {} -> "stale"
      CommentBad {} -> "bad"
      CommentDeferred {} -> "deferred"
      CommentDeferredPastRevisit {} -> "pastRevisit"
      VerdictWithoutRevisit {} -> "withoutRevisit"
      _ -> "other"

assessorFromBlame :: Property
assessorFromBlame = withTests 1 $ property $ do
  let alice = Person "Alice" "alice@example"
      committed = Commit (CommitHash (T.replicate 40 "a")) alice (posixSecondsToUTCTime 1000) alice (posixSecondsToUTCTime 1000) "vet"
      uncommitted = Commit (CommitHash (T.replicate 40 "0")) (Person "Not Committed Yet" "not.committed.yet") (posixSecondsToUTCTime 0) alice (posixSecondsToUTCTime 0) ""
      d1 = DecisionId (UnitId ("a" :| ["one"]))
      d2 = DecisionId (UnitId ("a" :| ["two"]))
      entries = Map.fromList [(CommentKey d1, VettingEntry Good "0123456789abcdef" Nothing Nothing Nothing), (CommentKey d2, VettingEntry Bad "0123456789abcdef" Nothing (Just "wrong") Nothing)]
      vetting = Vetting (Map.singleton "comment/a.edn" entries)
      sources = Map.singleton "comment/a.edn" (renderVetting entries)
      helper = Person "Claude" "noreply@anthropic.com"
      withMessages = staticGitProviderWith (StaticGit [committed] Map.empty Nothing (Map.singleton (commitHash committed) "vet\n\nCo-Authored-By: Claude <noreply@anthropic.com>\n"))
  assessed <- evalIO (assess withMessages "canonical_vetting" sources vetting)
  case Map.lookup (CommentKey d1) assessed of
    Just (Answer a ev) -> do
      assessmentVerdict a === Good
      assessmentBy a === Just alice
      assessmentCommit a === Just (CommitHash (T.replicate 40 "a"))
      assessmentCoAuthors a === [helper]
      assert (isDerivedFromGit ev)
    Nothing -> failure
  unassessed <- evalIO (assess (staticGitProvider [uncommitted]) "canonical_vetting" sources vetting)
  case Map.lookup (CommentKey d2) unassessed of
    Just (Answer a ev) -> do
      assessmentVerdict a === Bad
      assessmentBy a === Nothing
      assert (isAsserted ev)
    Nothing -> failure
  let model = modelOf [decisionWith d2 (Why "" [] []) (Where "f" (Span (Position 1 1) (Position 1 1)) [] Nothing)]
      entry = single (CommentKey d2) (VettingEntry Bad (commentDigest (Why "" [] [])) Nothing (Just "wrong") Nothing)
  [k | VerdictUncommitted k <- vettingFindings Nothing entry unassessed model] === [CommentKey d2]
  [k | VerdictUncommitted k <- vettingFindings Nothing entry assessed model] === []

orphanVerdicts :: Property
orphanVerdicts = property $ do
  vetting <- forAll genVetting
  seen <- forAll (Gen.subsequence (Map.keys (vettingEntries vetting)))
  let orphans = [k | VerdictOrphan k <- orphanVerdictFindings vetting (Set.fromList seen)]
  Set.fromList orphans === Set.difference (Map.keysSet (vettingEntries vetting)) (Set.fromList seen)

single :: VettingKey -> VettingEntry -> Vetting
single k e = Vetting (Map.singleton "comment/f.edn" (Map.singleton k e))

isAsserted :: Evidence -> Bool
isAsserted ev = case ev of
  Asserted _ -> True
  _ -> False

-- | A pending row records no judgement, so once its material is renamed or removed it is dropped
-- rather than reported for ever; a row with a verdict is a signed record that only a human may
-- retire, and a row in a file whose source could not be read is unknown rather than gone.
-- ref:req/human-vetting ref:dec/comment-vetting ref:dec/human-sign-off
prop_aPendingRowOfVanishedMaterialIsDroppedAndASignedOneNeverIs :: Property
prop_aPendingRowOfVanishedMaterialIsDroppedAndASignedOneNeverIs = property $ do
  vetting <- forAll genVetting
  presentCount <- forAll (Gen.int (Range.linear 0 5))
  let keys = Map.keys (vettingEntries vetting)
      present = Set.fromList (take presentCount keys)
      unreadFile = case Map.keys (vettingFiles vetting) of
        (p : _) -> Just p
        [] -> Nothing
      readWhole p = Just p /= unreadFile
      (pruned, dropped) = pruneVanished readWhole present vetting
      inFile k = [p | (p, es) <- Map.toList (vettingFiles vetting), Map.member k es]
      expectedDropped =
        [ k
        | (p, es) <- Map.toList (vettingFiles vetting)
        , readWhole p
        , (k, e) <- Map.toList es
        , entryVerdict e == Pending
        , not (Set.member k present)
        , not (isKind k)
        ]
      isKind k = case k of
        KindKey _ _ -> True
        _ -> False
  Set.fromList dropped === Set.fromList expectedDropped
  assert (all (\k -> not (Map.member k (vettingEntries pruned))) dropped)
  assert (all (\(k, e) -> entryVerdict e == Pending || Map.lookup k (vettingEntries pruned) == Just e) (Map.toList (vettingEntries vetting)))
  assert (all (\k -> all readWhole (inFile k)) dropped)
  assert (not (any Map.null (Map.elems (vettingFiles pruned))))
  snd (pruneVanished readWhole present pruned) === []
