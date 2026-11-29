-- | canon migrate --ledgers must change how the ledgers are written and which ids name their
-- entries, and nothing else: the ledgers decode to the same values, the citations before and after
-- are as many, a second run changes nothing, and what it must not touch is untouched.
-- ref:dec/edn-ledgers
module Canon.MigrateLedgersTest (tests) where

import Canon.Git.Shell (GitSide (..))
import Canon.Project (Project (..), ProjectError (..), loadProject, loadProjectWith)
import Canon.Decisions (DecisionEntry (..), Ledger (..), legacyDecision, parseLedger, readLedgerFile)
import Canon.Exemptions (Exemption (..), Exemptions (..), parseExemptions)
import Canon.Migrate.Ledgers
import Canon.Model.Gen (genLedger, genRegistry)
import Canon.Model.Id (ReferenceKey (..), legacyCitations)
import Canon.Model.Yaml (encodeSorted)
import Canon.Registry (Reference (..), Registry (..), legacyReference, parseRegistry)
import Canon.Scratch (withScratch)
import Canon.Version (parseVersion)
import Canon.Vetting (VettingEntry (..), parseVetting, registryDigest, vettingEntries)
import Canon.Model (VettingKey (..), Verdict (..))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hedgehog (Property, annotate, assert, evalIO, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "migrate ledgers"
    [ testProperty "an id after ref: is rewritten, and elsewhere only an id of a ledger is" rewriteCases
    , testProperty "rewriting ids is undone by writing them the old way again, whatever the text" rewriteIsReversible
    , testProperty "a project's ledgers, verdicts, canon.edn and citations are migrated, and a second run changes nothing" migratesAProject
    , testProperty "the file part of a locator in an EDN registry is migrated once, in place, and no verdict's digest changes" locatorFilePartIsMigrated
    , testProperty "a working tree with a YAML ledger is told to migrate, and an earlier revision's is read as it was" legacyLedgersAreReadOnEarlierSides
    , testProperty "a check changes nothing and a ledger that is generated decodes to the same values" valuesArePreserved
    ]

-- A citation as the ids of before canon 0.4.0 wrote it, built apart so that this file's own
-- citations are not rewritten by the command it tests.
old :: Text -> Text
old key = "ref:" <> key

rewriteCases :: Property
rewriteCases = withTests 1 $ property $ do
  let known = Set.fromList ["DEC-known", "REQ-known"]
      go = fst . rewriteText known
  go ("see " <> old "DEC-a-b, and " <> old "REQ-c.") === "see ref:dec/a-b, and ref:req/c."
  go "DEC-known is a decision; DEC-unknown is not, and UNDEC-known and src/DEC-known are not ids" === "dec/known is a decision; DEC-unknown is not, and UNDEC-known and src/DEC-known are not ids"
  go "(REQ-known)" === "(req/known)"
  go (old "DEC-") === old "DEC-"
  go "no ids here" === "no ids here"
  go (old "paper-1 and " <> old "grammars-v4") === old "paper-1 and " <> old "grammars-v4"
  map (\r -> (rewriteCitation r, rewriteOld r)) (snd (rewriteText known ("DEC-known " <> old "REQ-x"))) === [(False, "DEC-known"), (True, "REQ-x")]

rewriteIsReversible :: Property
rewriteIsReversible = property $ do
  pieces <- forAll (Gen.list (Range.linear 0 12) (Gen.element ["DEC-known", old "DEC-a.b-c", old "REQ-x", " ", ", ", "\n", "word", "ref:", "DEC-", "(", ")", "/DEC-known", "paper-1", old "paper-1"]))
  let text = T.concat pieces
      known = Set.fromList ["DEC-known"]
  annotate (T.unpack text)
  legacyCitations (fst (rewriteText known text)) === legacyCitations text
  -- and every id is written the new way, so a second pass finds nothing
  snd (rewriteText known (fst (rewriteText known text))) === []

yamlDecisions :: Text
yamlDecisions =
  T.unlines
    [ "# The first of the decisions is listed second, as the file wrote it. See DEC-a."
    , "DEC-b:"
    , "  status: decided"
    , "  question: Why b?"
    , "  answer: |"
    , "    Because of " <> old "DEC-a" <> " and " <> old "REQ-1" <> ","
    , "    over two lines, and DEC-a again."
    , "  opened: 0.1.0"
    , "  decided: 0.1.0"
    , "  refs: [paper-1, REQ-1]"
    , "DEC-a:"
    , "  status: superseded"
    , "  by: DEC-b"
    , "  question: Why a?"
    , "  opened: 0.1.0"
    , "  decided: 0.2.0"
    ]

yamlRegistry :: Text
yamlRegistry =
  T.unlines
    [ "paper-1:"
    , "  kind: paper"
    , "  title: A paper"
    , "  locator: https://example.test/dec/x"
    , "# the requirement"
    , "REQ-1:"
    , "  kind: requirement"
    , "  title: One, see DEC-a"
    , "  locator: canonical_decisions.yaml#DEC-a"
    , "BSD-3-Clause:"
    , "  kind: license"
    , "  title: BSD"
    , "  locator: here"
    ]

yamlExemptions :: Text
yamlExemptions =
  T.unlines
    [ "/src/:"
    , "  kinds: [comment]"
    , "  reason: later"
    , "  revisit: 1.0.0"
    , "ledger/DEC-a:"
    , "  reason: not yet, see DEC-b"
    , "  revisit: 0.5.0"
    ]

yamlVetting :: Text
yamlVetting =
  T.unlines
    [ "ledger/DEC-a:"
    , "  digest: sha256:b0cf632ed0a4a605"
    , "  verdict: good"
    , "ledger/DEC-b:"
    , "  digest: sha256:b3765595a3f74bfb"
    , "  note: \"checked against DEC-a\""
    , "  verdict: pending"
    ]

migratesAProject :: Property
migratesAProject = withTests 1 $ property $ do
  found <- evalIO $ withScratch "migrate-ledgers" $ \root -> do
    createDirectoryIfMissing True (root </> "src")
    createDirectoryIfMissing True (root </> "skipped")
    createDirectoryIfMissing True (root </> "canonical_vetting/ledger")
    createDirectoryIfMissing True (root </> "nested/canonical_vetting/ledger")
    TIO.writeFile (root </> "canon.edn") "{\n  :version \"0.1.0\"\n  :runs \"canonical_runs.yaml\"\n  :registry \"canonical_refs.yaml\"\n  :decisions \"canonical_decisions.yaml\"\n  :exemptions \"canonical_exemptions.yaml\"\n}\n"
    TIO.writeFile (root </> "canonical_runs.edn") "{}\n"
    TIO.writeFile (root </> "canonical_decisions.yaml") yamlDecisions
    TIO.writeFile (root </> "canonical_refs.yaml") yamlRegistry
    TIO.writeFile (root </> "canonical_exemptions.yaml") yamlExemptions
    TIO.writeFile (root </> "canonical_vetting/ledger/canonical_decisions.yaml") yamlVetting
    TIO.writeFile (root </> "src/A.java") ("/** A holds one thing. " <> old "DEC-a" <> " and DEC-b. */\nclass A {}\n")
    TIO.writeFile (root </> "skipped/B.java") ("/** B. " <> old "DEC-a" <> " */\nclass B {}\n")
    BS.writeFile (root </> "src/blob.bin") (BS.pack (map (fromIntegral . fromEnum) (T.unpack (old "DEC-a")) ++ [0, 1, 2]))
    TIO.writeFile (root </> "nested/canon.edn") "{:version \"0.1.0\"}\n"
    TIO.writeFile (root </> "nested/canonical_decisions.yaml") (T.unlines ["DEC-n:", "  status: decided", "  question: n?", "  answer: " <> old "DEC-n", "  opened: 0.1.0", "  decided: 0.1.0"])
    before <- mapM (\p -> TIO.readFile (root </> p)) ["canonical_decisions.yaml", "src/A.java"]
    checked <- migrateLedgers True ["skipped/"] root
    during <- mapM (\p -> TIO.readFile (root </> p)) ["canonical_decisions.yaml", "src/A.java"]
    wroteByCheck <- doesFileExist (root </> "canonical_decisions.edn")
    done <- migrateLedgers False ["skipped/"] root
    decisions <- TIO.readFile (root </> "canonical_decisions.edn")
    registry <- TIO.readFile (root </> "canonical_refs.edn")
    exemptions <- TIO.readFile (root </> "canonical_exemptions.edn")
    verdicts <- TIO.readFile (root </> "canonical_vetting/ledger/canonical_decisions.edn")
    config <- TIO.readFile (root </> "canon.edn")
    source <- TIO.readFile (root </> "src/A.java")
    skipped <- TIO.readFile (root </> "skipped/B.java")
    blob <- BS.readFile (root </> "src/blob.bin")
    nested <- TIO.readFile (root </> "nested/canonical_decisions.edn")
    yamlGone <- mapM (fmap not . doesFileExist . (root </>)) ["canonical_decisions.yaml", "canonical_refs.yaml", "canonical_exemptions.yaml", "canonical_vetting/ledger/canonical_decisions.yaml", "nested/canonical_decisions.yaml"]
    again <- migrateLedgers False ["skipped/"] root
    checkedAgain <- migrateLedgers True ["skipped/"] root
    decisionsAgain <- TIO.readFile (root </> "canonical_decisions.edn")
    pure (before, checked, during, wroteByCheck, done, decisions, registry, exemptions, verdicts, config, source, skipped, blob, nested, yamlGone, again, checkedAgain, decisionsAgain)
  let (before, checked, during, wroteByCheck, done, decisions, registry, exemptions, verdicts, config, source, skipped, blob, nested, yamlGone, again, checkedAgain, decisionsAgain) = found
  annotate (T.unpack decisions)
  -- a check says what would change and changes nothing
  during === before
  assert (not wroteByCheck)
  migratedLedgers checked === migratedLedgers done
  migrationProblems done === []
  -- the ledgers decode to what the YAML held, with the ids written the new way
  let decoded = parseLedger decisions
  fmap (Map.keys . ledgerEntries) decoded === Right [ReferenceKey "dec/a", ReferenceKey "dec/b"]
  fmap (fmap entryAnswer . Map.lookup (ReferenceKey "dec/b") . ledgerEntries) decoded === Right (Just (Just ("Because of ref:dec/a and ref:req/1,\nover two lines, and dec/a again.\n")))
  fmap (fmap entryBy . Map.lookup (ReferenceKey "dec/a") . ledgerEntries) decoded === Right (Just (Just (ReferenceKey "dec/b")))
  -- in the order the YAML had, with the comment above its entry
  assert (T.isInfixOf "  ;; The first of the decisions is listed second, as the file wrote it. See dec/a.\n  :dec/b\n" decisions)
  assert (T.length (fst (T.breakOn "\n  :dec/b\n" decisions)) < T.length (fst (T.breakOn "\n  :dec/a\n" decisions)))
  fmap (Map.keys . registryEntries) (parseRegistry registry) === Right [ReferenceKey "BSD-3-Clause", ReferenceKey "paper-1", ReferenceKey "req/1"]
  assert ("\"One, see dec/a\"" `T.isInfixOf` registry && ":ref/BSD-3-Clause" `T.isInfixOf` registry && "https://example.test/dec/x" `T.isInfixOf` registry && "canonical_decisions.edn#dec/a" `T.isInfixOf` registry && not ("canonical_decisions.yaml#" `T.isInfixOf` registry))
  fmap (Map.keys . exemptionEntries) (parseExemptions exemptions) === Right ["/src/", "ledger/dec/a"]
  fmap (Map.map exemptionReason . exemptionEntries) (parseExemptions exemptions) === Right (Map.fromList [("/src/", "later"), ("ledger/dec/a", "not yet, see dec/b")])
  -- the verdicts keep their words and digests under keys that are written the new way
  case parseVetting verdicts of
    Left e -> annotate (T.unpack e) >> assert False
    Right entries -> do
      fmap entryVerdict (Map.lookup (LedgerKey (ReferenceKey "dec/a")) entries) === Just Good
      fmap entryDigest (Map.lookup (LedgerKey (ReferenceKey "dec/b")) entries) === Just "sha256:b3765595a3f74bfb"
      fmap entryNote (Map.lookup (LedgerKey (ReferenceKey "dec/b")) entries) === Just (Just "checked against dec/a")
  -- canon.edn names the EDN files, and the citations of a tracked text file are rewritten
  assert (T.isInfixOf "\"canonical_decisions.edn\"" config && T.isInfixOf "\"canonical_refs.edn\"" config && T.isInfixOf "\"canonical_exemptions.edn\"" config)
  -- the runs file, converted by the tool that records runs, is named by its EDN name too
  assert (T.isInfixOf ":runs \"canonical_runs.edn\"" config && not (T.isInfixOf "canonical_runs.yaml" config))
  source === "/** A holds one thing. ref:dec/a and dec/b. */\nclass A {}\n"
  -- but not a file a pattern skips, nor one that is binary
  skipped === "/** B. " <> old "DEC-a" <> " */\nclass B {}\n"
  BS.unpack blob === map (fromIntegral . fromEnum) (T.unpack (old "DEC-a")) ++ [0, 1, 2]
  -- a nested project answers for its own ledger
  assert (T.isInfixOf ":dec/n" nested && T.isInfixOf "ref:dec/n" nested)
  yamlGone === [True, True, True, True, True]
  -- a second run finds nothing, and a check of it passes
  again === LedgersMigration [] 0 False [] []
  checkedAgain === LedgersMigration [] 0 False [] []
  decisionsAgain === decisions

-- | A project whose ledgers are EDN already, with locators that name a YAML ledger: the file part is
-- rewritten in place, the rest of the registry file is as it was, a second run finds nothing, and the
-- digest of every row, which a verdict is signed over, is the same before and after.
locatorFilePartIsMigrated :: Property
locatorFilePartIsMigrated = withTests 1 $ property $ do
  let registry = "{\n  ;; kept as it is\n  :ref/a\n  {\n    :kind :requirement\n    :title \"A\"\n    :locator \"canonical_decisions.yaml#dec/a\"\n  }\n  :ref/b\n  {\n    :kind :paper\n    :title \"B\"\n    :locator \"https://example.test/notes.yaml#section\"\n  }\n}\n"
  found <- evalIO $ withScratch "migrate-locators" $ \root -> do
    TIO.writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    TIO.writeFile (root </> "canonical_refs.edn") registry
    let rows path = either (const Map.empty) registryEntries . parseRegistry <$> TIO.readFile path
    before <- rows (root </> "canonical_refs.edn")
    checked <- migrateLedgers True [] root
    untouched <- TIO.readFile (root </> "canonical_refs.edn")
    done <- migrateLedgers False [] root
    after <- rows (root </> "canonical_refs.edn")
    text <- TIO.readFile (root </> "canonical_refs.edn")
    again <- migrateLedgers False [] root
    pure (before, checked, untouched, done, after, text, again)
  let (before, checked, untouched, done, after, text, again) = found
  untouched === registry
  migratedFiles checked === migratedFiles done
  map fst (migratedFiles done) === ["canonical_refs.edn"]
  text === T.replace "canonical_decisions.yaml#dec/a" "canonical_decisions.edn#dec/a" registry
  again === LedgersMigration [] 0 False [] []
  -- the digest a verdict was signed over is the digest of the migrated row
  Map.map registryDigest after === Map.map registryDigest before
  Map.size after === 2

valuesArePreserved :: Property
valuesArePreserved = withTests 20 $ property $ do
  ledger <- forAll genLedger
  registry <- forAll genRegistry
  found <- evalIO $ withScratch "migrate-values" $ \root -> do
    BS.writeFile (root </> "canonical_decisions.yaml") (encodeSorted ledger)
    BS.writeFile (root </> "canonical_refs.yaml") (encodeSorted registry)
    _ <- migrateLedgers False [] root
    decisions <- readLedgerFile (root </> "canonical_decisions.edn")
    refs <- TIO.readFile (root </> "canonical_refs.edn")
    pure (decisions, parseRegistry refs)
  let (decisions, refs) = found
  fmap (Map.map legacyDecision . ledgerEntries) decisions === Right (Map.map legacyDecision (ledgerEntries ledger))
  fmap (Map.map legacyReference . registryEntries) refs === Right (Map.map legacyReference (registryEntries registry))
  where
    _ = (Reference, parseVersion)

-- | The working tree must hold EDN ledgers, and the revision a check since the last release compares
-- with may hold the YAML ones, which are read as they were written, with their ids as they are now.
legacyLedgersAreReadOnEarlierSides :: Property
legacyLedgersAreReadOnEarlierSides = withTests 1 $ property $ do
  found <- evalIO $ withScratch "legacy-sides" $ \root -> do
    createDirectoryIfMissing True (root </> "canonical_vetting/ledger")
    TIO.writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    TIO.writeFile (root </> "canonical_decisions.yaml") yamlDecisions
    TIO.writeFile (root </> "canonical_refs.yaml") yamlRegistry
    TIO.writeFile (root </> "canonical_vetting/ledger/canonical_decisions.yaml") yamlVetting
    workTree <- loadProject root
    earlier <- loadProjectWith (CommitSide "HEAD~1" root root) Nothing root
    pure (workTree, earlier)
  let (workTree, earlier) = found
  case workTree of
    Left (ProjectLedgerError err) -> annotate (show err) >> assert ("canon migrate --ledgers" `T.isInfixOf` T.pack (show err))
    Left (ProjectRegistryError err) -> annotate (show err) >> assert ("canon migrate --ledgers" `T.isInfixOf` T.pack (show err))
    other -> annotate (either show (const "loaded") other) >> assert False
  case earlier of
    Left err -> annotate (show err) >> assert False
    Right project -> do
      Map.keys (ledgerEntries (projectLedger project)) === [ReferenceKey "dec/a", ReferenceKey "dec/b"]
      Map.keys (registryEntries (projectRegistry project)) === [ReferenceKey "BSD-3-Clause", ReferenceKey "paper-1", ReferenceKey "req/1"]
      fmap (Map.keys . vettingEntries) (projectVetting project) === Just [LedgerKey (ReferenceKey "dec/a"), LedgerKey (ReferenceKey "dec/b")]
