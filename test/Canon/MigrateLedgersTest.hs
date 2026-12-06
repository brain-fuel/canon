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
    , testProperty "the recipe for a branch rebased onto a migrated main leaves no conflict, carries its entries and citations, and checks" branchRecipe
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
  again === LedgersMigration [] 0 False [] [] []
  checkedAgain === LedgersMigration [] 0 False [] [] []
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
  again === LedgersMigration [] 0 False [] [] []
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
  again === LedgersMigration [] 0 False [] [] []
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

-- The recipe of docs/reference/ledgers.md for a branch that was made before main moved to EDN,
-- run in a repository of its own: a base with YAML ledgers and citations, an adoption commit made
-- by the migration, a decision of main's own, and a branch that adds a decision, a reference and a
-- citation and edits a line that holds a citation. The commands are the documented ones, with the
-- test executable standing for canon.
branchRecipe :: Property
branchRecipe = withTests 1 $ property $ do
  found <- evalIO $ withScratch "migrate-recipe" $ \scratch -> do
    let root = scratch </> "repo"
        bin = scratch </> "bin"
    createDirectoryIfMissing True bin
    createDirectoryIfMissing True (root </> "src")
    self <- getExecutablePath
    writeFile (bin </> "canon") ("#!/bin/sh\nexec '" ++ self ++ "' --as-canon \"$@\"\n")
    permissions <- getPermissions (bin </> "canon")
    setPermissions (bin </> "canon") (setOwnerExecutable True permissions)
    environment <- getEnvironment
    let sh dir script = do
          (code, out, err) <- readCreateProcessWithExitCode ((proc "sh" ["-e", "-c", script]) {cwd = Just dir, env = Just ([("PATH", bin ++ ":" ++ maybe "" id (lookup "PATH" environment)), ("FILTER_BRANCH_SQUELCH_WARNING", "1"), ("GIT_CONFIG_NOSYSTEM", "1"), ("GIT_CONFIG_GLOBAL", "/dev/null"), ("HOME", scratch), ("GIT_AUTHOR_NAME", "T"), ("GIT_AUTHOR_EMAIL", "t@example.invalid"), ("GIT_COMMITTER_NAME", "T"), ("GIT_COMMITTER_EMAIL", "t@example.invalid"), ("GIT_CONFIG_COUNT", "1"), ("GIT_CONFIG_KEY_0", "commit.gpgsign"), ("GIT_CONFIG_VALUE_0", "false")] ++ [e | e@(k, _) <- environment, k `notElem` ["PATH", "HOME"], not ("GIT_" `isPrefixOfS` k)])}) ""
          pure (code, out ++ err)
        isPrefixOfS p x = take (length p) x == p
        git' = "git "
        write p t = TIO.writeFile (root </> p) t
    _ <- sh root (git' ++ "init -q -b main && " ++ git' ++ "commit -q --allow-empty -m root")
    write "canon.yaml" "version: 0.1.0\ndecisions: canonical_decisions.yaml\nregistry: canonical_refs.yaml\n"
    write "canonical_decisions.yaml" (yamlWith [("DEC-a", "\"a\""), ("DEC-b", "see " <> old "DEC-a")])
    write "canonical_refs.yaml" "paper-1:\n  kind: paper\n  title: One\n  locator: https://example.test/1\n"
    write "src/A.java" ("// Why: " <> old "DEC-a" <> "\nint f() { return 1; } // " <> old "DEC-b" <> "\nint g() { return 2; }\n")
    _ <- sh root ("git add -A && " ++ git' ++ "commit -q -m base && git checkout -q -b feat")
    -- the branch
    write "canonical_decisions.yaml" (yamlWith [("DEC-a", "\"a\""), ("DEC-b", "see " <> old "DEC-a"), ("DEC-new", "see " <> old "DEC-b")])
    write "canonical_refs.yaml" "paper-1:\n  kind: paper\n  title: One\n  locator: https://example.test/1\npaper-2:\n  kind: paper\n  title: Two\n  locator: https://example.test/2\n"
    write "src/A.java" ("// Why: " <> old "DEC-a" <> "\nint f() { return 100; } // " <> old "DEC-b" <> "\nint g() { return 2; }\n// Why: " <> old "DEC-new" <> "\nint h() { return 3; }\n")
    _ <- sh root ("git add -A && " ++ git' ++ "commit -q -m 'branch one'")
    write "src/A.java" ("// Why: " <> old "DEC-a" <> "\nint f() { return 100; } // " <> old "DEC-b" <> "\nint g() { return 2; }\n// Why: " <> old "DEC-new" <> "\nint h() { return 3; }\n// two\n")
    _ <- sh root ("git add -A && " ++ git' ++ "commit -q -m 'branch two'")
    -- main: the adoption, then a decision of its own appended to the EDN ledger
    adopted <- sh root ("git checkout -q main && canon migrate && canon migrate --ledgers && git add -A && " ++ git' ++ "commit -q -m adoption")
    ledger <- TIO.readFile (root </> "canonical_decisions.edn")
    write "canonical_decisions.edn" (T.dropEnd 2 ledger <> "  :dec/main-own\n  {\n    :status :decided\n    :question \"main?\"\n    :answer \"m\"\n    :opened \"0.1.0\"\n    :decided \"0.1.0\"\n  }\n}\n")
    _ <- sh root ("git add -A && " ++ git' ++ "commit -q -m 'main decision'")
    -- the recipe, on the branch
    ran <- sh root ("git checkout -q feat && " ++ unlines' recipe)
    status <- sh root "git status --porcelain && git ls-files -u"
    files <- sh root "git ls-files"
    ledgerAfter <- TIO.readFile (root </> "canonical_decisions.edn")
    refsAfter <- TIO.readFile (root </> "canonical_refs.edn")
    source <- TIO.readFile (root </> "src/A.java")
    yamlGone <- mapM (fmap not . doesFileExist . (root </>)) ["canonical_decisions.yaml", "canonical_refs.yaml", "canon.yaml"]
    checked <- sh root "canon check --all"
    again <- sh root "canon migrate --ledgers --from pre-migrate && canon migrate --ledgers --check"
    documented <- TIO.readFile "docs/reference/ledgers.md"
    changelog <- TIO.readFile "CHANGELOG.md"
    pure (adopted, ran, status, files, ledgerAfter, refsAfter, source, yamlGone, checked, again, documented, changelog)
  let (adopted, ran, status, files, ledgerAfter, refsAfter, source, yamlGone, checked, again, documented, changelog) = found
  annotate (snd ran)
  fst adopted === ExitSuccess
  fst ran === ExitSuccess
  -- no conflict is left, and nothing is unmerged or uncommitted
  snd status === ""
  assert (not ("<<<<<<<" `isInfixOf` T.unpack source))
  -- the branch's entries are in the EDN beside main's own
  fmap (Map.keys . ledgerEntries) (parseLedger ledgerAfter) === Right (map ReferenceKey ["dec/a", "dec/b", "dec/main-own", "dec/new"])
  fmap (Map.keys . registryEntries) (parseRegistry refsAfter) === Right (map ReferenceKey ["paper-1", "paper-2"])
  -- every citation is in the new form, and the branch's edit of a cited line is kept
  source === "// Why: ref:dec/a\nint f() { return 100; } // ref:dec/b\nint g() { return 2; }\n// Why: ref:dec/new\nint h() { return 3; }\n// two\n"
  assert (not ("DEC-" `isInfixOf` T.unpack ledgerAfter) && T.isInfixOf "see ref:dec/b" ledgerAfter)
  -- no YAML is left
  yamlGone === [True, True, True]
  assert (not (any (\f -> ".yaml" `isInfixOf` f) (lines (snd files))))
  -- canon check passes, and a second run of the commands finds nothing
  fst checked === ExitSuccess
  fst again === ExitSuccess
  -- the commands run are the ones the reference and the changelog give
  assert (T.isInfixOf (T.pack recipe) documented)
  assert (T.isInfixOf (T.unlines (map ("  " <>) (T.lines (T.pack recipe)))) changelog)
  where
    unlines' = foldr1 (\a b -> a ++ " && " ++ b) . lines

-- | The branch owner's commands, as docs/reference/ledgers.md gives them, one to a line. They run on
-- the branch, with main the branch that adopted 0.4.0.
recipe :: String
recipe =
  unlines
    [ "git tag pre-migrate"
    , "base=$(git merge-base main HEAD)"
    , "n=$(git rev-list --count $base..HEAD)"
    , "git filter-branch --tree-filter 'canon migrate && canon migrate --ledgers' $base^..HEAD"
    , "printf 'canonical_*.edn merge=ours\\ncanonical_vetting/** merge=ours\\n' > .git/canon-attrs"
    , "git -c core.attributesFile=$PWD/.git/canon-attrs -c merge.ours.driver=true rebase --onto main HEAD~$n"
    , "rm .git/canon-attrs"
    , "canon migrate --ledgers --from pre-migrate"
    , "git add -A && git commit -m \"Carry the branch's ledger entries\""
    ]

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
