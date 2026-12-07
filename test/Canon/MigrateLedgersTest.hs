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
import Canon.Migrate.Merge (Conflict (..), Merged (..), mergeLedgerText)
import Canon.Edn.Value (Value (..))
import Canon.Ledger.Merge (EntryConflict (..), LedgerMerge (..), mergeLedger)
import Control.Monad (void)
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
import Data.List (isInfixOf)
import System.Directory (createDirectoryIfMissing, doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getExecutablePath, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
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
    , testProperty "a converted ledger is merged into the EDN there: entries added, equal ones left, differing ones a conflict" mergeCases
    , testProperty "a YAML ledger beside its EDN is merged, the YAML is removed, and a second run finds nothing" mergesIntoExisting
    , testProperty "a verdict file is merged by the same rules, its entries added and its conflicts located" mergesVerdicts
    , testProperty "entries that differ are reported at both lines, nothing is written and the YAML stays" conflictsChangeNothing
    , testProperty "canon migrate --rebase replays a branch made before the migration onto a migrated main, in the new notation, and checks" branchRebase
    , testProperty "a rebase that conflicts on a decision both changed changes nothing, and a dirty tree or a branch already on main is not rebased" rebaseConflict
    , testProperty "the ledger merge driver merges two branches by entry, keeps comments, conflicts at one entry, and setup-git is idempotent" mergeDriver
    , testProperty "a ledger is merged three ways by entry: adds, deletes, one-sided changes, identical changes and conflicts" mergeLedgerCases
    , testProperty "a rebase moves the branch once, after the ordering commit exists: stopped just before, the branch and tree are unchanged" rebaseIsAtomic
    , testProperty "a grammar file that does not exist is a located message and a failure from fmt and check, never an uncaught exception" missingGrammar
    , testProperty "a key defined twice in a YAML or an EDN ledger is an error that names the key and both places" duplicateKeys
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
  again === LedgersMigration [] 0 False [] [] [] False
  checkedAgain === LedgersMigration [] 0 False [] [] [] False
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
  again === LedgersMigration [] 0 False [] [] [] False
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

-- The EDN of a ledger as main has it: entries in an order of its own, a comment above one, and its
-- fields not in the order the converter writes them.
mainLedger :: Text
mainLedger = "{\n  ;; kept above b\n  :dec/b\n  {\n    :answer \"b\"\n    :status :decided\n    :question \"b?\"\n  }\n  :dec/a\n  {\n    :status :decided\n    :question \"a?\"\n    :answer \"a\"\n  }\n}\n"

-- What a branch's YAML converts to: a and b as they are, and a new entry with a comment.
branchLedger :: Text
branchLedger = "{\n  :dec/a\n  {\n    :status :decided\n    :question \"a?\"\n    :answer \"a\"\n  }\n  :dec/b\n  {\n    :status :decided\n    :question \"b?\"\n    :answer \"b\"\n  }\n  ;; added on the branch\n  :dec/new\n  {\n    :status :decided\n    :question \"new?\"\n    :answer \"n\"\n  }\n}\n"

mergeCases :: Property
mergeCases = withTests 1 $ property $ do
  let newEntry = "  ;; added on the branch\n  :dec/new\n  {\n    :status :decided\n    :question \"new?\"\n    :answer \"n\"\n  }\n"
  -- the entry that is only on the branch is added after the last, its comment with it, and the
  -- existing text is not touched: its order, its comment and its field order stay
  case mergeLedgerText mainLedger branchLedger of
    Right (Right merged) -> do
      mergedText merged === T.dropEnd 2 mainLedger <> newEntry <> "}\n"
      mergedAdded merged === [EKeyword "dec/new"]
      mergedSame merged === 2
      assert (mainLedger `seq` T.isPrefixOf (T.dropEnd 2 mainLedger) (mergedText merged))
      -- a second merge of the same text adds nothing and changes nothing
      case mergeLedgerText (mergedText merged) branchLedger of
        Right (Right again) -> (mergedText again, mergedAdded again, mergedSame again) === (mergedText merged, [], 3)
        other -> annotate (show other) >> assert False
    other -> annotate (show other) >> assert False
  -- an entry in both with another value is a conflict, found at its line on both sides
  let changed = T.replace ":answer \"a\"" ":answer \"a, changed\"" branchLedger
  case mergeLedgerText mainLedger changed of
    Right (Left conflicts) -> conflicts === [Conflict (EKeyword "dec/a") 9 2]
    other -> annotate (show other) >> assert False
  -- a ledger with no entries takes them all
  case mergeLedgerText "{}\n" branchLedger of
    Right (Right merged) -> (mergedAdded merged, mergedSame merged) === ([EKeyword "dec/a", EKeyword "dec/b", EKeyword "dec/new"], 0)
    other -> annotate (show other) >> assert False

yamlWith :: [(Text, Text)] -> Text
yamlWith entries = T.concat [T.unlines [k <> ":", "  status: decided", "  question: " <> k <> "?", "  answer: " <> a, "  opened: 0.1.0", "  decided: 0.1.0"] | (k, a) <- entries]

-- A project whose decisions are EDN on one side and YAML on the other.
withBoth :: String -> Text -> Text -> (FilePath -> IO a) -> IO a
withBoth name yaml edn act = withScratch name $ \root -> do
  TIO.writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
  TIO.writeFile (root </> "canonical_decisions.yaml") yaml
  TIO.writeFile (root </> "canonical_decisions.edn") edn
  act root

mergesIntoExisting :: Property
mergesIntoExisting = withTests 1 $ property $ do
  let yaml = yamlWith [("DEC-a", "\"a\""), ("DEC-new", "\"see " <> old "DEC-a" <> "\"")]
      edn = "{\n  :dec/a\n  {\n    :status :decided\n    :question \"dec/a?\"\n    :answer \"a\"\n    :opened \"0.1.0\"\n    :decided \"0.1.0\"\n  }\n}\n"
  found <- evalIO $ withBoth "migrate-merge" yaml edn $ \root -> do
    checked <- migrateLedgers True [] root
    untouched <- (,) <$> TIO.readFile (root </> "canonical_decisions.edn") <*> doesFileExist (root </> "canonical_decisions.yaml")
    done <- migrateLedgers False [] root
    text <- TIO.readFile (root </> "canonical_decisions.edn")
    yamlLeft <- doesFileExist (root </> "canonical_decisions.yaml")
    again <- migrateLedgers False [] root
    after <- TIO.readFile (root </> "canonical_decisions.edn")
    pure (checked, untouched, done, text, yamlLeft, again, after)
  let (checked, untouched, done, text, yamlLeft, again, after) = found
  untouched === (edn, True)
  migrationProblems checked === []
  migratedMerges checked === [MergeSummary "canonical_decisions.yaml" "canonical_decisions.edn" 1 1 True]
  done === checked
  migrationProblems done === []
  assert (T.isPrefixOf (T.dropEnd 2 edn) text)
  fmap (Map.keys . ledgerEntries) (parseLedger text) === Right [ReferenceKey "dec/a", ReferenceKey "dec/new"]
  assert (T.isInfixOf "\"see ref:dec/a\"" text)
  assert (not yamlLeft)
  again === LedgersMigration [] 0 False [] [] [] False
  after === text
  assert (any (T.isInfixOf "1 entries added, 1 already there") (renderLedgersMigration False done))

conflictsChangeNothing :: Property
conflictsChangeNothing = withTests 1 $ property $ do
  let yaml = yamlWith [("DEC-a", "\"other\""), ("DEC-new", "\"n\"")]
      edn = "{\n  :dec/a\n  {\n    :status :decided\n    :question \"dec/a?\"\n    :answer \"a\"\n    :opened \"0.1.0\"\n    :decided \"0.1.0\"\n  }\n}\n"
  found <- evalIO $ withBoth "migrate-conflict" yaml edn $ \root -> do
    done <- migrateLedgers False [] root
    text <- TIO.readFile (root </> "canonical_decisions.edn")
    yamlLeft <- doesFileExist (root </> "canonical_decisions.yaml")
    pure (done, text, yamlLeft)
  let (done, text, yamlLeft) = found
  text === edn
  assert yamlLeft
  migrationProblems done === ["canonical_decisions.edn:2: :dec/a is not what canonical_decisions.yaml:1 converts to; nothing was changed. Edit the entry in canonical_decisions.edn to the one to keep, or delete it there to take the YAML's, then run the command again"]

-- A scratch directory with a canon on its PATH, the test executable standing for it, and a shell
-- that runs a command in a directory of it with git's identity and configuration fixed.
withSandbox :: String -> (FilePath -> (FilePath -> String -> IO (ExitCode, String)) -> IO a) -> IO a
withSandbox name act = withScratch name $ \scratch -> do
  let bin = scratch </> "bin"
  createDirectoryIfMissing True bin
  self <- getExecutablePath
  writeFile (bin </> "canon") ("#!/bin/sh\nexec '" ++ self ++ "' --as-canon \"$@\"\n")
  permissions <- getPermissions (bin </> "canon")
  setPermissions (bin </> "canon") (setOwnerExecutable True permissions)
  environment <- getEnvironment
  let sh dir script = do
        (code, out, err) <- readCreateProcessWithExitCode ((proc "sh" ["-c", script]) {cwd = Just dir, env = Just ([("PATH", bin ++ ":" ++ maybe "" id (lookup "PATH" environment)), ("GIT_CONFIG_NOSYSTEM", "1"), ("GIT_CONFIG_GLOBAL", "/dev/null"), ("HOME", scratch), ("GIT_AUTHOR_NAME", "T"), ("GIT_AUTHOR_EMAIL", "t@example.invalid"), ("GIT_COMMITTER_NAME", "T"), ("GIT_COMMITTER_EMAIL", "t@example.invalid"), ("GIT_CONFIG_COUNT", "1"), ("GIT_CONFIG_KEY_0", "commit.gpgsign"), ("GIT_CONFIG_VALUE_0", "false")] ++ [e | e@(k, _) <- environment, k `notElem` ["PATH", "HOME"], not (take 4 k == "GIT_")])}) ""
        pure (code, out ++ err)
  act scratch sh

-- A repository with a base that has YAML ledgers and citations, a branch `feat` of two commits that
-- adds a decision, a reference and a citation and edits a line that holds a citation, and a main that
-- edits DEC-a first when given, then adopts 0.4.0 (migrates, migrates the ledgers, formats). Its
-- root is returned with the shell.
buildRepo :: FilePath -> (FilePath -> String -> IO (ExitCode, String)) -> Maybe Text -> [(Text, Text)] -> IO (FilePath, ExitCode)
buildRepo scratch sh mainEdit branchEntries = do
  let root = scratch </> "repo"
      write p t = TIO.writeFile (root </> p) t
  createDirectoryIfMissing True (root </> "src")
  _ <- sh root "git init -q -b main && git commit -q --allow-empty -m root"
  write "canon.yaml" "version: 0.1.0\ndecisions: canonical_decisions.yaml\nregistry: canonical_refs.yaml\n"
  write "canonical_decisions.yaml" (yamlWith [("DEC-a", "\"a\""), ("DEC-b", "see " <> old "DEC-a")])
  write "canonical_refs.yaml" "paper-1:\n  kind: paper\n  title: One\n  locator: https://example.test/1\n"
  write "src/A.java" ("// Why: " <> old "DEC-a" <> "\nint f() { return 1; } // " <> old "DEC-b" <> "\nint g() { return 2; }\n")
  _ <- sh root "git add -A && git commit -q -m base && git checkout -q -b feat"
  write "canonical_decisions.yaml" (yamlWith ([("DEC-a", "\"a\""), ("DEC-b", "see " <> old "DEC-a")] ++ branchEntries))
  write "canonical_refs.yaml" "paper-1:\n  kind: paper\n  title: One\n  locator: https://example.test/1\npaper-2:\n  kind: paper\n  title: Two\n  locator: https://example.test/2\n"
  write "src/A.java" ("// Why: " <> old "DEC-a" <> "\nint f() { return 100; } // " <> old "DEC-b" <> "\nint g() { return 2; }\n// Why: " <> old "DEC-new" <> "\nint h() { return 3; }\n")
  _ <- sh root "git add -A && git commit -q -m 'branch one' --author='Branch Author <branch@example.invalid>' --date='2020-01-02T03:04:05+0100'"
  write "src/A.java" ("// Why: " <> old "DEC-a" <> "\nint f() { return 100; } // " <> old "DEC-b" <> "\nint g() { return 2; }\n// Why: " <> old "DEC-new" <> "\nint h() { return 3; }\n// two\n")
  _ <- sh root "git add -A && git commit -q -m 'branch two'"
  _ <- sh root "git checkout -q main"
  case mainEdit of
    Just edit -> write "canonical_decisions.yaml" edit >> void (sh root "git add -A && git commit -q -m 'main edits a'")
    Nothing -> pure ()
  adopted <- sh root "canon migrate && canon migrate --ledgers && canon fmt && git add -A && git commit -q -m adoption"
  ledger <- TIO.readFile (root </> "canonical_decisions.edn")
  write "canonical_decisions.edn" (T.dropEnd 2 ledger <> "  :dec/main-own\n  {\n    :status :decided\n    :question \"main?\"\n    :answer \"m\"\n    :opened \"0.1.0\"\n    :decided \"0.1.0\"\n  }\n}\n")
  _ <- sh root "git add -A && git commit -q -m 'main decision'"
  pure (root, fst adopted)

-- canon migrate --rebase main on a branch made before the migration: the branch's own changes are
-- replayed in the new notation, a decision of main's own is kept beside the branch's, the commits
-- keep their authors, dates and messages, and check and fmt pass afterwards.
branchRebase :: Property
branchRebase = withTests 1 $ property $ do
  found <- evalIO $ withSandbox "migrate-rebase" $ \scratch sh -> do
    (root, adopted) <- buildRepo scratch sh Nothing [("DEC-new", "see " <> old "DEC-b")]
    before <- sh root "git checkout -q feat && git rev-parse HEAD"
    ran <- sh root "canon migrate --rebase main"
    status <- sh root "git status --porcelain"
    files <- sh root "git ls-files"
    history <- sh root "git log --format='%an|%ae|%aI|%s' main..HEAD"
    ledgerAfter <- TIO.readFile (root </> "canonical_decisions.edn")
    refsAfter <- TIO.readFile (root </> "canonical_refs.edn")
    source <- TIO.readFile (root </> "src/A.java")
    attributes <- TIO.readFile (root </> ".gitattributes")
    again <- sh root "canon migrate --rebase main"
    checked <- sh root "canon check --all"
    formatted <- sh root "canon fmt --check"
    pure (adopted, before, ran, status, files, history, ledgerAfter, refsAfter, source, attributes, checked, formatted, again)
  let (adopted, before, ran, status, files, history, ledgerAfter, refsAfter, source, attributes, checked, formatted, again) = found
  annotate (snd ran)
  adopted === ExitSuccess
  fst ran === ExitSuccess
  assert (fst before == ExitSuccess)
  snd status === ""
  assert (not ("<<<<<<<" `isInfixOf` T.unpack source))
  -- the branch's entries are in the EDN beside main's own
  fmap (Map.keys . ledgerEntries) (parseLedger ledgerAfter) === Right (map ReferenceKey ["dec/a", "dec/b", "dec/main-own", "dec/new"])
  fmap (Map.keys . registryEntries) (parseRegistry refsAfter) === Right (map ReferenceKey ["paper-1", "paper-2"])
  -- every citation is in the new form, and the branch's edit of a cited line is kept
  source === "// Why: ref:dec/a\nint f() { return 100; } // ref:dec/b\nint g() { return 2; }\n// Why: ref:dec/new\nint h() { return 3; }\n// two\n"
  assert (not ("DEC-" `isInfixOf` T.unpack ledgerAfter))
  assert (not (any (\f -> ".yaml" `isInfixOf` f) (lines (snd files))))
  -- the commits keep their author, date and message, and the ledgers are given the driver
  assert (T.isInfixOf "Branch Author|branch@example.invalid|2020-01-02T03:04:05+01:00|branch one" (T.pack (snd history)))
  assert (T.isInfixOf "|branch two" (T.pack (snd history)))
  assert (T.isInfixOf "canonical_decisions.edn merge=canon-ledger" attributes)
  -- check and fmt pass, and a branch that has been moved is refused a second time
  fst checked === ExitSuccess
  fst formatted === ExitSuccess
  annotate (snd again)
  fst again === ExitFailure 1
  assert (T.isInfixOf "migrated already" (T.pack (snd again)))

-- Where main and the branch changed the same decision in different ways, the rebase stops and names
-- the commit and the decision, and nothing has moved: the branch and its working tree are as they
-- were. Where the working tree is not clean it refuses, and where the branch is already on main it
-- says there is nothing to replay.
rebaseConflict :: Property
rebaseConflict = withTests 1 $ property $ do
  found <- evalIO $ withSandbox "migrate-rebase-conflict" $ \scratch sh -> do
    (root, _) <- buildRepo scratch sh (Just (yamlWith [("DEC-a", "\"changed on main\""), ("DEC-b", "see " <> old "DEC-a")])) [("DEC-new", "see " <> old "DEC-b")]
    -- the branch edits DEC-a differently, in its second commit
    _ <- sh root "git checkout -q feat"
    TIO.writeFile (root </> "canonical_decisions.yaml") (yamlWith [("DEC-a", "\"changed on the branch\""), ("DEC-b", "see " <> old "DEC-a"), ("DEC-new", "see " <> old "DEC-b")])
    _ <- sh root "git add -A && git commit -q -m 'branch edits a'"
    tip <- sh root "git rev-parse HEAD"
    ran <- sh root "canon migrate --rebase main"
    after <- sh root "git rev-parse HEAD && git status --porcelain"
    TIO.writeFile (root </> "stray") "x"
    dirty <- sh root "canon migrate --rebase main"
    _ <- sh root "rm stray"
    noop <- sh root "git checkout -q main && canon migrate --rebase main"
    pure (tip, ran, after, dirty, noop)
  let (tip, ran, after, dirty, noop) = found
  fst ran === ExitFailure 1
  annotate (snd ran)
  assert (T.isInfixOf "branch edits a" (T.pack (snd ran)))
  assert (T.isInfixOf ":dec/a was changed differently on both sides" (T.pack (snd ran)))
  assert (T.isInfixOf "canonical_decisions.edn" (T.pack (snd ran)))
  snd after === snd tip ++ ""
  fst dirty === ExitFailure 1
  assert (T.isInfixOf "not clean" (T.pack (snd dirty)))
  fst noop === ExitSuccess

-- The merge driver, as git runs it: two branches that each add a decision to the EDN ledger merge
-- with no conflict and keep a comment above an entry; two that change one decision differently
-- conflict at that entry alone, with the rest merged; and canon check says to run canon setup-git
-- until the clone has the driver set, which setup-git does again without change.
mergeDriver :: Property
mergeDriver = withTests 1 $ property $ do
  found <- evalIO $ withSandbox "merge-driver" $ \scratch sh -> do
    let root = scratch </> "repo"
        entry k q = "  " <> k <> "\n  {\n    :status :decided\n    :question \"" <> q <> "\"\n    :answer \"x\"\n    :opened \"0.1.0\"\n    :decided \"0.1.0\"\n  }\n"
        ledger entries = "{\n" <> T.concat entries <> "}\n"
    createDirectoryIfMissing True root
    TIO.writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    TIO.writeFile (root </> "canonical_decisions.edn") (ledger [";; about a\n" <> entry ":dec/a" "a?", entry ":dec/b" "b?"])
    _ <- sh root "git init -q -b main && git commit -q --allow-empty -m root"
    hintBefore <- sh root "git add -A && git commit -q -m base && printf 'canonical_decisions.edn merge=canon-ledger\\n' > .gitattributes && canon check --all"
    hintAfterAdd <- sh root "canon check --all"
    setup <- sh root "canon setup-git && canon setup-git && git config --get merge.canon-ledger.driver"
    quiet <- sh root "canon check --all"
    attributes1 <- TIO.readFile (root </> ".gitattributes")
    _ <- sh root "canon setup-git"
    attributes2 <- TIO.readFile (root </> ".gitattributes")
    _ <- sh root "git add -A && git commit -q -m attrs && git checkout -q -b one && git checkout -q -b two"
    TIO.writeFile (root </> "canonical_decisions.edn") (ledger [";; about a\n" <> entry ":dec/a" "a?", entry ":dec/b" "b?", ";; from two\n" <> entry ":dec/two" "two?"])
    _ <- sh root "git commit -q -am two && git checkout -q one"
    TIO.writeFile (root </> "canonical_decisions.edn") (ledger [";; about a\n" <> entry ":dec/a" "a one?", entry ":dec/b" "b?", entry ":dec/one" "one?"])
    _ <- sh root "git commit -q -am one"
    merged <- sh root "git merge two -m merge"
    -- a decision both changed differently conflicts at its entry alone
    _ <- sh root "git checkout -q -b three main"
    TIO.writeFile (root </> "canonical_decisions.edn") (ledger [";; about a\n" <> entry ":dec/a" "a three?", entry ":dec/b" "b?", entry ":dec/three" "three?"])
    _ <- sh root "git commit -q -am three"
    conflicted <- sh root "git merge one -m merge"
    inConflict <- TIO.readFile (root </> "canonical_decisions.edn")
    onlyAdded <- sh root "git checkout -q -f one && git merge two -m again"
    mergedText <- TIO.readFile (root </> "canonical_decisions.edn")
    pure (hintBefore, hintAfterAdd, setup, quiet, attributes1, attributes2, merged, conflicted, inConflict, onlyAdded, mergedText)
  let (hintBefore, hintAfterAdd, setup, quiet, attributes1, attributes2, merged, conflicted, inConflict, _, mergedText) = found
  annotate (snd hintBefore)
  -- the lines are written by the migration, and canon check says the clone lacks the driver
  assert (T.isInfixOf "run `canon setup-git`" (T.pack (snd hintAfterAdd)))
  fst setup === ExitSuccess
  assert (not (T.isInfixOf "setup-git" (T.pack (snd quiet))))
  attributes2 === attributes1
  -- the merge by entry has the entries of both sides and the comments above them
  annotate (snd merged)
  fst merged === ExitSuccess
  fmap (Map.keys . ledgerEntries) (parseLedger mergedText) === Right (map ReferenceKey ["dec/a", "dec/b", "dec/one", "dec/two"])
  assert (T.isInfixOf ";; about a" mergedText && T.isInfixOf ";; from two" mergedText)
  -- the conflict is around dec/a alone and the other entries are merged
  fst conflicted === ExitFailure 1
  assert (T.isInfixOf "<<<<<<< ours" inConflict && T.isInfixOf ">>>>>>> theirs" inConflict)
  assert (T.count "<<<<<<<" inConflict == 1)
  assert (T.isInfixOf "a three?" inConflict && T.isInfixOf "a one?" inConflict && T.isInfixOf ":dec/two" inConflict && T.isInfixOf ":dec/one" inConflict && T.isInfixOf ":dec/three" inConflict)

-- The merge of a ledger by entry, on its text: what each rule gives, with comments and notes at the
-- end of a line kept, the order of our side kept and the entries only theirs has appended.
mergeLedgerCases :: Property
mergeLedgerCases = withTests 1 $ property $ do
  let entry k v = "  " <> k <> "\n  {:v " <> v <> "} ;; note " <> k <> "\n"
      ledger es = "{\n" <> T.concat es <> "}\n"
      base = ledger [entry ":dec/a" "1", entry ":dec/b" "1", entry ":dec/c" "1"]
      merge o t = fmap (\m -> (mergeText m, map conflictEntry (mergeConflicts m))) (mergeLedger base o t)
  -- added on one side, changed on one side, deleted on one side and unchanged on the other
  merge (ledger [entry ":dec/a" "2", entry ":dec/b" "1", entry ":dec/c" "1"]) (ledger [entry ":dec/a" "1", entry ":dec/b" "1", entry ":dec/c" "1", entry ":dec/d" "1"])
    === Right (ledger [entry ":dec/a" "2", entry ":dec/b" "1", entry ":dec/c" "1", entry ":dec/d" "1"], [])
  merge (ledger [entry ":dec/a" "2", entry ":dec/b" "1", entry ":dec/c" "1"]) (ledger [entry ":dec/a" "1", entry ":dec/c" "1"])
    === Right (ledger [entry ":dec/a" "2", entry ":dec/c" "1"], [])
  -- changed identically on both sides is taken; both sides added the same entry is one
  merge (ledger [entry ":dec/a" "2", entry ":dec/b" "1", entry ":dec/c" "1", entry ":dec/e" "5"]) (ledger [entry ":dec/a" "2", entry ":dec/b" "1", entry ":dec/c" "1", entry ":dec/e" "5"])
    === Right (ledger [entry ":dec/a" "2", entry ":dec/b" "1", entry ":dec/c" "1", entry ":dec/e" "5"], [])
  -- changed differently, and deleted against changed, conflict at that entry only, with a note kept
  let Right (text, conflicts) = merge (ledger [entry ":dec/a" "2", entry ":dec/b" "2", entry ":dec/c" "1"]) (ledger [entry ":dec/a" "3", entry ":dec/c" "1"])
  conflicts === [EKeyword "dec/a", EKeyword "dec/b"]
  assert (T.isInfixOf ("<<<<<<< ours\n" <> entry ":dec/a" "2" <> "=======\n" <> entry ":dec/a" "3" <> ">>>>>>> theirs\n") text)
  assert (T.isInfixOf ("<<<<<<< ours\n" <> entry ":dec/b" "2" <> "=======\n>>>>>>> theirs\n") text)
  assert (T.isInfixOf (entry ":dec/c" "1") text)
  -- nothing in the base: two sides that add different entries merge, an empty file standing for none
  fmap mergeText (mergeLedger "" (ledger [entry ":dec/a" "1"]) (ledger [entry ":dec/b" "1"])) === Right (ledger [entry ":dec/a" "1", entry ":dec/b" "1"])
  -- a file that is not in the layout is refused, so that the whole of it is the conflict
  assert (either (const True) (const False) (mergeLedger base "{:a 1 :b 2}\n" base))

-- A key defined twice is an error that names the key and both places, in a YAML ledger that
-- canon migrate --ledgers reads and in an EDN ledger every command reads.
duplicateKeys :: Property
duplicateKeys = withTests 1 $ property $ do
  let yaml = yamlWith [("DEC-a", "\"a\""), ("DEC-b", "\"b\""), ("DEC-a", "\"again\"")]
      edn = "{\n  :dec/a\n  {:status :open :question \"q\" :opened \"0.1.0\" :revisit \"1.0.0\"}\n  :dec/a\n  {:status :open :question \"q\" :opened \"0.1.0\" :revisit \"1.0.0\"}\n}\n"
  done <- evalIO $ withScratch "migrate-duplicates" $ \root -> do
    TIO.writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    TIO.writeFile (root </> "canonical_decisions.yaml") yaml
    migrateLedgers False [] root
  migrationProblems done === ["canonical_decisions.yaml:1: the key DEC-a is defined twice, at canonical_decisions.yaml:1 and canonical_decisions.yaml:13; remove one of the two entries and run the command again"]
  fmap (const ()) (parseLedger edn) === Left (T.pack "4:3: the key :dec/a is defined twice: first at line 2, column 3 of this file, and again here; remove one of the two")

-- Verdict files merge as ledgers do: a verdict only the YAML has is added, one both have is left,
-- and one that differs is a conflict at its line on both sides.
mergesVerdicts :: Property
mergesVerdicts = withTests 1 $ property $ do
  let edn = "{\n  \"ledger/dec/a\" {:digest \"sha256:b0cf632ed0a4a605\" :verdict :good}\n}\n"
      differing = T.replace "verdict: good" "verdict: bad" yamlVetting
  found <- evalIO $ withScratch "migrate-verdicts" $ \root -> do
    createDirectoryIfMissing True (root </> "canonical_vetting/ledger")
    TIO.writeFile (root </> "canon.edn") "{:version \"0.1.0\"}\n"
    TIO.writeFile (root </> "canonical_vetting/ledger/canonical_decisions.edn") edn
    TIO.writeFile (root </> "canonical_vetting/ledger/canonical_decisions.yaml") differing
    conflicted <- migrateLedgers False [] root
    untouched <- TIO.readFile (root </> "canonical_vetting/ledger/canonical_decisions.edn")
    TIO.writeFile (root </> "canonical_vetting/ledger/canonical_decisions.yaml") yamlVetting
    done <- migrateLedgers False [] root
    text <- TIO.readFile (root </> "canonical_vetting/ledger/canonical_decisions.edn")
    yamlLeft <- doesFileExist (root </> "canonical_vetting/ledger/canonical_decisions.yaml")
    pure (conflicted, untouched, done, text, yamlLeft)
  let (conflicted, untouched, done, text, yamlLeft) = found
  map (T.takeWhile (/= ';')) (migrationProblems conflicted) === ["canonical_vetting/ledger/canonical_decisions.edn:2: \"ledger/dec/a\" is not what canonical_vetting/ledger/canonical_decisions.yaml:1 converts to"]
  untouched === edn
  migrationProblems done === []
  migratedMerges done === [MergeSummary "canonical_vetting/ledger/canonical_decisions.yaml" "canonical_vetting/ledger/canonical_decisions.edn" 1 1 True]
  assert (T.isPrefixOf (T.dropEnd 2 edn) text && T.isInfixOf "\"ledger/dec/b\"" text)
  assert (not yamlLeft)

-- A language whose grammar is named under .canon, which is a checkout of canon the project has not
-- linked, is reported at the grammar's path with how to restore it, and fmt and check fail.
missingGrammar :: Property
missingGrammar = withTests 1 $ property $ do
  found <- evalIO $ withSandbox "missing-grammar" $ \scratch sh -> do
    let root = scratch </> "proj"
    createDirectoryIfMissing True root
    TIO.writeFile (root </> "canon.edn") "{:version \"0.1.0\" :adopt [\"haskell\"] :languages {:haskell {:extensions [\".hs\"] :lexer \".canon/grammars/haskell/HaskellLexer.g4\" :parser \".canon/grammars/haskell/HaskellParser.g4\" :start \"module\"}}}\n"
    TIO.writeFile (root </> "A.hs") "module A where\n"
    _ <- sh root "git init -q -b main && git add -A && git commit -q -m i"
    formatted <- sh root "canon fmt"
    checked <- sh root "canon check --all"
    pure (formatted, checked)
  let (formatted, checked) = found
  mapM_
    ( \(code, out) -> do
        annotate out
        assert (code /= ExitSuccess)
        assert (T.isInfixOf ".canon/grammars/haskell/HaskellLexer.g4:1:1: the grammar file cannot be read: the file does not exist" (T.pack out))
        assert (T.isInfixOf "ln -s /path/to/canon .canon" (T.pack out))
        assert (not (T.isInfixOf "Uncaught exception" (T.pack out)))
    )
    [formatted, checked]

-- The end of a rebase is atomic: with the test hook that stops it just before the branch ref moves,
-- which is after the commit that orders the ledgers is built, the branch, the working tree and the
-- worktree list are as they were; without it the ref moves once and the history ends with that commit.
rebaseIsAtomic :: Property
rebaseIsAtomic = withTests 1 $ property $ do
  found <- evalIO $ withSandbox "migrate-rebase-atomic" $ \scratch sh -> do
    (root, _) <- buildRepo scratch sh Nothing [("DEC-new", "see " <> old "DEC-b"), ("DEC-aaa", "\"uncited, so first of the uncited\"")]
    _ <- sh root "git checkout -q feat"
    before <- sh root "git rev-parse HEAD && git status --porcelain"
    stopped <- sh root "CANON_TEST_FAIL_BEFORE_UPDATE_REF=1 canon migrate --rebase main"
    after <- sh root "git rev-parse HEAD && git status --porcelain"
    worktrees <- sh root "git worktree list | wc -l"
    done <- sh root "canon migrate --rebase main"
    subjects <- sh root "git log --format=%s main..HEAD"
    clean <- sh root "git status --porcelain"
    pure (before, stopped, after, worktrees, done, subjects, clean)
  let (before, stopped, after, worktrees, done, subjects, clean) = found
  annotate (snd stopped)
  fst stopped === ExitFailure 1
  assert (T.isInfixOf "the branch is as it was" (T.pack (snd stopped)))
  after === before
  assert (T.strip (T.pack (snd worktrees)) == "1")
  fst done === ExitSuccess
  assert (T.isPrefixOf "Put the ledgers in canonical order" (T.pack (snd subjects)))
  snd clean === ""
