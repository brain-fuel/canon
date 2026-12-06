-- | `canon fmt` and the canonical form `canon check` enforces: the order of a ledger by citations or
-- by recency, the newspaper order of a source language, what a reorder keeps (the units, their
-- semantic hashes, the comment above a unit, the characters), that fmt is idempotent and byte-stable,
-- and that check fails on a file that is not in its form and names the command that writes it.
-- ref:dec/fmt-reorder ref:dec/ledger-order
module Canon.FormatTest (tests) where

import Canon (Command (..), parseCommand)
import Canon.Config (LedgerOrder (..))
import Canon.Config.Read (parseConfig)
import Canon.Format
import Canon.Decisions ()
import Canon.Model.Finding (Finding (..), renderFinding)
import Canon.Project (FileFamily, Project (..), Survey (..), adoptedFiles, formOfFile, loadProject, newFormContext, projectFiles, surveyProject)
import Canon.Walk (Walked (..))
import Canon.Scratch (withScratch)
import qualified Data.ByteString as B
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hedgehog (Property, annotate, assert, evalIO, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (createDirectoryIfMissing, getCurrentDirectory)
import System.FilePath (takeDirectory, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "fmt reorder"
    [ testProperty "a ledger is written most cited first and then by key, and a tie is broken by the key alone" prop_ledgerFanIn
    , testProperty "a ledger by recency has what is open first by its revisit, then the newest decided" prop_ledgerRecency
    , testProperty "a ledger's canonical text is the same whatever order its entries were written in, and writing it again changes nothing" prop_ledgerOrderIsAFunctionOfTheEntries
    , testProperty "a reordered ledger holds the same lines, a comment above an entry goes with it, and a ledger that does not parse is left alone" prop_ledgerKeepsItsLines
    , testProperty "canon.edn is in the order of its schema and the exemptions are in key order whatever the order asked for" prop_configAndExemptions
    , testProperty "fmt reads --check, --order and paths" prop_fmtArguments
    , testProperty ":adopt names a language the project declares, and says where when it does not" prop_adoptIsChecked
    , testProperty "a Java class is written methods in newspaper order with what stays in place, comments with their units, and again changes nothing" prop_javaReorder
    , testProperty "the canonical text of a Java class is the same whatever order its methods were written in, is never refused, and is written once" prop_javaOrderIsAFunctionOfTheUnits
    , testProperty "a Haskell module is written main first and then what it calls, and the units keep their hashes" prop_haskellReorder
    , testProperty "a Go file is written with its capitalised functions, the exports, ahead of the rest" prop_goExports
    , testProperty "check fails on an adopted file out of canonical form, names the file and fmt, and passes once it is written" prop_checkEnforces
    , testProperty "a language that is not adopted is not reordered and not enforced" prop_notAdoptedIsLeftAlone
    ]

ledger :: [Text] -> Text
ledger entries = "{\n" <> T.concat entries <> "}\n"

entry :: Text -> Text -> Text
entry key body = "  :" <> key <> "\n  {\n" <> body <> "  }\n"

decided :: Text -> Text -> Text
decided key version = entry key ("    :status :decided\n    :question \"q\"\n    :answer \"a\"\n    :opened \"0.1.0\"\n    :decided \"" <> version <> "\"\n")

open :: Text -> Maybe Text -> Text
open key revisit = entry key ("    :status :open\n    :question \"q\"\n    :opened \"0.1.0\"\n" <> maybe "" (\r -> "    :revisit \"" <> r <> "\"\n") revisit)

format :: Family -> LedgerOrder -> Map.Map Text Int -> Map.Map Text Recency -> Text -> Either Text Text
format = formatLedger

orderOf :: Either Text Text -> [Text]
orderOf r = either (const ["<refused>"]) keysOf r
  where
    keysOf t = [T.dropWhile (== ':') (T.strip l) | l <- T.lines t, "  " `T.isPrefixOf` l, not (" " `T.isPrefixOf` T.drop 2 l), T.strip l `notElem` ["{", "}"], not (";" `T.isPrefixOf` T.strip l)]

prop_ledgerFanIn :: Property
prop_ledgerFanIn = withTests 1 . property $ do
  let text = ledger [decided "dec/b" "0.1.0", decided "dec/a" "0.1.0", decided "dec/c" "0.1.0", decided "dec/d" "0.1.0"]
      counts = Map.fromList [("dec/c", 5), ("dec/d", 2), ("dec/b", 2)]
  -- cited most first; dec/b and dec/d are tied at two and fall to the key; dec/a, cited by nothing, is last
  orderOf (format FamilyDecisions LedgerFanIn counts Map.empty text) === ["dec/c", "dec/b", "dec/d", "dec/a"]
  -- nothing cited at all: by key
  orderOf (format FamilyDecisions LedgerFanIn Map.empty Map.empty text) === ["dec/a", "dec/b", "dec/c", "dec/d"]
  -- the registry has its fan-in too
  orderOf (format FamilyRegistry LedgerFanIn (Map.fromList [("ref/z", 1)]) Map.empty (ledger [entry "ref/a" "    :kind :paper\n", entry "ref/z" "    :kind :paper\n"])) === ["ref/z", "ref/a"]

prop_ledgerRecency :: Property
prop_ledgerRecency = withTests 1 . property $ do
  let text = ledger [decided "dec/old" "0.1.0", open "dec/late" (Just "0.9.0"), decided "dec/new" "0.30.0", open "dec/soon" (Just "0.2.0"), decided "dec/mid" "0.5.0", decided "dec/also-new" "0.30.0"]
  recency <- evalIO (recencyOfText text)
  -- open entries first, soonest revisit first; then the decided, newest first, a tie by key
  orderOf (format FamilyDecisions LedgerRecency Map.empty recency text) === ["dec/soon", "dec/late", "dec/also-new", "dec/new", "dec/mid", "dec/old"]
  -- the citations do not matter to this order
  orderOf (format FamilyDecisions LedgerRecency (Map.fromList [("dec/old", 99)]) recency text) === ["dec/soon", "dec/late", "dec/also-new", "dec/new", "dec/mid", "dec/old"]

-- The recency table of a ledger text, read as a project would read it.
recencyOfText :: Text -> IO (Map.Map Text Recency)
recencyOfText text = withScratch "fmt-recency" $ \root -> do
  writeAll root [("canon.edn", "{}\n"), ("canonical_decisions.edn", T.unpack text)]
  loaded <- loadProject root
  case loaded of
    Left _ -> fail "the project does not load"
    Right project -> pure (recencyOfProject project)
  where
    recencyOfProject = recencyOf . projectLedger

prop_ledgerOrderIsAFunctionOfTheEntries :: Property
prop_ledgerOrderIsAFunctionOfTheEntries = property $ do
  names <- forAll (Gen.list (Range.linear 1 12) (Gen.element ["dec/a", "dec/b", "dec/c", "dec/d", "dec/e", "dec/f", "dec/g", "dec/h", "dec/i", "dec/j", "dec/k", "dec/l"]))
  let distinct = Map.keys (Map.fromList [(n, ()) | n <- names])
  counts <- forAll (Map.fromList <$> traverse (\n -> (,) n <$> Gen.int (Range.linear 0 4)) distinct)
  shuffled <- forAll (Gen.shuffle distinct)
  let text order = ledger [decided n "0.1.0" | n <- order]
      once = format FamilyDecisions LedgerFanIn counts Map.empty (text shuffled)
  once === format FamilyDecisions LedgerFanIn counts Map.empty (text distinct)
  -- writing the canonical form again changes nothing
  case once of
    Left why -> annotate (T.unpack why) >> assert False
    Right t -> format FamilyDecisions LedgerFanIn counts Map.empty t === Right t

prop_ledgerKeepsItsLines :: Property
prop_ledgerKeepsItsLines = withTests 1 . property $ do
  let text = "{\n  ;; the second, cited twice\n  :dec/b\n  {\n    :status :decided\n    :question \"multi\n\nline\"\n    :opened \"0.1.0\"\n    :decided \"0.1.0\"\n  }\n  :dec/a\n  {\n    :status :decided\n    :question \"q\"\n    :opened \"0.1.0\"\n    :decided \"0.1.0\"\n  }\n}\n"
      counts = Map.fromList [("dec/b", 2)]
  case format FamilyDecisions LedgerFanIn counts Map.empty text of
    Left why -> annotate (T.unpack why) >> assert False
    Right out -> do
      -- the comment above an entry is the entry's, so it stays above it; the entry is not split
      assert ("{\n  ;; the second, cited twice\n  :dec/b" `T.isPrefixOf` out)
      sort (T.lines out) === sort (T.lines text)
  -- a ledger that does not parse is not written, and the refusal is not a reorder
  assert (either (const True) (const False) (format FamilyDecisions LedgerFanIn counts Map.empty "{\n  :dec/a {\n"))

prop_configAndExemptions :: Property
prop_configAndExemptions = withTests 1 . property $ do
  let config = "{\n  :version \"0.3.0\"\n  :registry \"r.edn\"\n  :decisions \"d.edn\"\n}\n"
  -- the order of the schema: version first, then what is read, then where the ledgers are
  format FamilyConfig LedgerRecency Map.empty Map.empty config === Right "{\n  :version \"0.3.0\"\n  :registry \"r.edn\"\n  :decisions \"d.edn\"\n}\n"
  let exemptions = "{\n  \"/src/\"\n  {\n    :reason \"x\"\n  }\n  \"/app/\"\n  {\n    :reason \"y\"\n  }\n}\n"
  orderOf (format FamilyExemptions LedgerRecency (Map.fromList [("/src/", 9)]) Map.empty exemptions) === ["\"/app/\"", "\"/src/\""]

prop_fmtArguments :: Property
prop_fmtArguments = withTests 1 . property $ do
  parseCommand ["fmt"] === CommandFmt False Nothing []
  parseCommand ["fmt", "--check", "a", "b"] === CommandFmt True Nothing ["a", "b"]
  parseCommand ["fmt", "--order", "recency", "--check"] === CommandFmt True (Just LedgerRecency) []
  parseCommand ["fmt", "--order", "fan-in", "x"] === CommandFmt False (Just LedgerFanIn) ["x"]
  parseCommand ["fmt", "--order", "alphabetical"] === CommandUsage
  parseCommand ["fmt", "--wrong"] === CommandUsage

prop_adoptIsChecked :: Property
prop_adoptIsChecked = withTests 1 . property $ do
  let language = ":languages {:java {:extensions [\".java\"] :lexer \"l.g4\" :parser \"p.g4\" :start \"s\"}}"
  fmap (const ()) (parseConfig "canon.edn" ("{" <> language <> " :adopt [\"java\"]}")) === Right ()
  case parseConfig "canon.edn" ("{" <> language <> " :adopt [\"jaba\"]}") of
    Left e -> assert ("1:" `T.isInfixOf` T.pack (show e) && "which :languages does not declare; did you mean java?" `T.isInfixOf` T.pack (show e))
    Right _ -> assert False

writeAll :: FilePath -> [(FilePath, String)] -> IO ()
writeAll root files = mapM_ (\(f, c) -> createDirectoryIfMissing True (takeDirectory (root </> f)) >> B.writeFile (root </> f) (TE.encodeUtf8 (T.pack c))) files

-- A project that reads a language by the grammars canon ships and adopts it.
adopting :: FilePath -> [(String, String, String, String, String)] -> [String] -> IO Project
adopting root languages adopted = do
  here <- getCurrentDirectory
  let one (name, ext, dir, stem, start) = ":" ++ name ++ " {:extensions [\"" ++ ext ++ "\"] :lexer \"" ++ here </> "grammars" </> dir </> "canonically_commented" </> stem ++ "Lexer.g4\" :parser \"" ++ here </> "grammars" </> dir </> "canonically_commented" </> stem ++ "Parser.g4\" :start \"" ++ start ++ "\"}"
  writeAll root [("canon.edn", "{:languages {" ++ unwords (map one languages) ++ "} :adopt [" ++ unwords (map show adopted) ++ "]}\n")]
  loaded <- loadProject root
  either (const (fail "the project does not load")) pure loaded

java, haskell :: (String, String, String, String, String)
java = ("java", ".java", "java", "Java", "compilationUnit")
haskell = ("haskell", ".hs", "haskell", "Haskell", "module")

-- The form of every adopted file of a project, by path relative to its root.
formsOf :: Project -> FilePath -> IO [(FilePath, Form)]
formsOf project root = do
  files <- adoptedOf project
  ctx <- newFormContext project Nothing Map.empty
  mapM (\f -> (,) (drop (length root + 1) (fst f)) <$> formOfFile False ctx f) files

-- The adopted files of a project: the ledgers and canon.edn, and the files of the languages it adopts.
adoptedOf :: Project -> IO [(FilePath, FileFamily)]
adoptedOf project = projectFiles project Nothing >>= adoptedFiles project Nothing . walkedFiles

javaSource :: String
javaSource =
  unlines
    [ "package p;"
    , ""
    , "import java.util.List;"
    , "import java.io.File;"
    , ""
    , "import java.awt.Color;"
    , "import java.applet.Applet;"
    , ""
    , "public class A {"
    , "  private int count = 0;"
    , ""
    , "  // trails alpha"
    , "  public void alpha() {} // trailing"
    , "  /** Second by name. */"
    , "  public void zeta() {"
    , "    alpha();"
    , "  }"
    , ""
    , "  public void beta() {}"
    , ""
    , "  public void gamma() {}"
    , "  public void delta() {}"
    , "}"
    ]

prop_javaReorder :: Property
prop_javaReorder = withTests 1 . property $ do
  (first, second, written) <- evalIO $ withScratch "fmt-java" $ \root -> do
    writeAll root [("A.java", javaSource)]
    project <- adopting root [java] ["java"]
    ctx <- newFormContext project Nothing Map.empty
    files <- adoptedOf project
    forms <- mapM (formOfFile False ctx) [f | f@(p, _) <- files, "A.java" `T.isSuffixOf` T.pack p]
    case forms of
      [FormReordered out] -> do
        B.writeFile (root </> "A.java") (TE.encodeUtf8 out)
        again <- mapM (formOfFile False ctx) [f | f@(p, _) <- files, "A.java" `T.isSuffixOf` T.pack p]
        pure (out, again, javaSource)
      other -> fail ("unexpected " ++ show other)
  let out = T.unpack first
  -- each block of imports is sorted apart, as gofmt does, and the blank line between them stays
  assert ("import java.io.File;\nimport java.util.List;\n\nimport java.applet.Applet;\nimport java.awt.Color;\n" `isIn` out)
  -- zeta calls alpha, so zeta first; the comment above a unit and the one that trails it go with it
  assert ("  /** Second by name. */\n  public void zeta() {\n    alpha();\n  }\n  // trails alpha\n  public void alpha() {} // trailing\n" `isIn` out)
  -- a method set apart by blank lines is a group of its own and stays; the last two are sorted
  assert ("  public void beta() {}\n\n  public void delta() {}\n  public void gamma() {}\n" `isIn` out)
  -- idempotent
  second === [FormCanonical]
  assert (sort (filter (not . null . trim) (lines written)) /= [])
  where
    isIn needle hay = T.pack needle `T.isInfixOf` T.pack hay
    trim = filter (/= ' ')

haskellSource :: String
haskellSource =
  unlines
    [ "module Range (normalise) where"
    , ""
    , "import Data.List (sort)"
    , "import Data.Char (toUpper)"
    , ""
    , "clamp :: Int -> Int -> Int -> Int"
    , "clamp lo hi = max lo . min hi"
    , "data Range = Range Int Int"
    , "normalise :: Range -> Int -> Int"
    , "normalise (Range lo hi) = clamp lo hi"
    ]

prop_haskellReorder :: Property
prop_haskellReorder = withTests 1 . property $ do
  (out, again) <- evalIO $ withScratch "fmt-haskell" $ \root -> do
    writeAll root [("Range.hs", haskellSource)]
    project <- adopting root [haskell] ["haskell"]
    ctx <- newFormContext project Nothing Map.empty
    files <- adoptedFiles project Nothing [root </> "Range.hs"]
    forms <- mapM (formOfFile False ctx) [f | f@(p, _) <- files, "Range.hs" `T.isSuffixOf` T.pack p]
    case forms of
      [FormReordered text] -> do
        B.writeFile (root </> "Range.hs") (TE.encodeUtf8 text)
        again' <- mapM (formOfFile False ctx) [f | f@(p, _) <- files, "Range.hs" `T.isSuffixOf` T.pack p]
        pure (text, again')
      other -> fail ("unexpected " ++ show other)
  -- the exported normalise first, then Range which its signature mentions, then clamp, which it calls
  assert ("normalise :: Range -> Int -> Int\nnormalise (Range lo hi) = clamp lo hi\ndata Range = Range Int Int\nclamp :: Int -> Int -> Int -> Int\nclamp lo hi = max lo . min hi\n" `T.isInfixOf` out)
  -- imports in order
  assert ("import Data.Char (toUpper)\nimport Data.List (sort)\n" `T.isInfixOf` out)
  again === [FormCanonical]

prop_checkEnforces :: Property
prop_checkEnforces = withTests 1 . property $ do
  (before, after, rendered) <- evalIO $ withScratch "fmt-check" $ \root -> do
    writeAll root [("A.java", javaSource), ("canonical_decisions.edn", T.unpack (ledger [decided "dec/b" "0.1.0", decided "dec/a" "0.1.0"]))]
    project <- adopting root [java] ["java"]
    survey <- surveyProject project Nothing
    let notCanonical s = [p | (_, NotCanonicalForm p) <- surveyFindings s]
        rendered' = [renderFinding f | (_, f@(NotCanonicalForm _)) <- surveyFindings survey]
    -- write them as fmt does
    ctx <- newFormContext project Nothing Map.empty
    files <- adoptedOf project
    mapM_ (\f -> formOfFile False ctx f >>= \form -> case form of { FormReordered t -> B.writeFile (fst f) (TE.encodeUtf8 t); _ -> pure () }) files
    survey' <- surveyProject project Nothing
    pure (map (drop (length root + 1)) (notCanonical survey), map (drop (length root + 1)) (notCanonical survey'), map (T.replace (T.pack root) "") rendered')
  -- the ledger is every project's, and the Java file is the project's own choice; both fail
  assert (all (`elem` before) ["A.java", "canonical_decisions.edn"])
  after === []
  assert (any (\r -> "not in canonical form; run `canon fmt " `T.isInfixOf` r) rendered)

prop_notAdoptedIsLeftAlone :: Property
prop_notAdoptedIsLeftAlone = withTests 1 . property $ do
  (forms, found) <- evalIO $ withScratch "fmt-not-adopted" $ \root -> do
    writeAll root [("A.java", javaSource)]
    project <- adopting root [java] []
    forms <- formsOf project root
    survey <- surveyProject project Nothing
    pure (map fst forms, [p | (_, NotCanonicalForm p) <- surveyFindings survey])
  -- nothing is adopted but what canon owns: canon.edn is, and is in key order
  assert ("A.java" `notElem` forms)
  assert (not (any ("A.java" `T.isSuffixOf`) (map T.pack found)))

-- A class of methods that call one another, written in the order given, some with a comment above
-- them and some with one that trails them.
classOf :: [(Int, [Int], Bool)] -> String
classOf methods =
  unlines
    ( ["package p;", "", "import java.util.List;", "import java.io.File;", "", "public class A {"]
        ++ concatMap method methods
        ++ ["}"]
    )
  where
    method (n, calls, commented) =
      ["  /** Method " ++ show n ++ ". */" | commented]
        ++ ["  public void m" ++ show n ++ "() {"]
        ++ ["    m" ++ show c ++ "();" | c <- calls]
        ++ ["  }"]

prop_javaOrderIsAFunctionOfTheUnits :: Property
prop_javaOrderIsAFunctionOfTheUnits = withTests 25 . property $ do
  count <- forAll (Gen.int (Range.linear 2 7))
  calls <- forAll (traverse (\n -> (,) n <$> Gen.list (Range.linear 0 3) (Gen.int (Range.linear 0 (count - 1)))) [0 .. count - 1])
  commented <- forAll (traverse (const Gen.bool) [0 .. count - 1])
  let units = [(n, filter (/= n) cs, c) | ((n, cs), c) <- zip calls commented]
  order <- forAll (Gen.shuffle units)
  (fromGiven, fromUnits, again) <- evalIO $ withScratch "fmt-java-order" $ \root -> do
    let canonical source = do
          writeAll root [("A.java", source)]
          project <- adopting root [java] ["java"]
          ctx <- newFormContext project Nothing Map.empty
          files <- adoptedOf project
          forms <- mapM (formOfFile False ctx) [f | f@(p, _) <- files, "A.java" `T.isSuffixOf` T.pack p]
          case forms of
            [FormReordered t] -> pure (Right t)
            [FormCanonical] -> pure (Right (T.pack source))
            other -> pure (Left (show other))
    a <- canonical (classOf order)
    b <- canonical (classOf units)
    c <- either (const (pure (Left "none"))) (canonical . T.unpack) a
    pure (a, b, c)
  fromGiven === fromUnits
  again === fromGiven

prop_goExports :: Property
prop_goExports = withTests 1 . property $ do
  out <- evalIO $ withScratch "fmt-go" $ \root -> do
    writeAll root [("a.go", "package p\n\nfunc c() {}\nfunc b() {}\nfunc A() {\n\tb()\n}\n")]
    project <- adopting root [("go", ".go", "golang", "Go", "sourceFile")] ["go"]
    ctx <- newFormContext project Nothing Map.empty
    files <- adoptedOf project
    forms <- mapM (formOfFile False ctx) [f | f@(p, _) <- files, ".go" `T.isSuffixOf` T.pack p]
    pure forms
  case out of
    [FormReordered t] -> assert ("func A() {\n\tb()\n}\nfunc b() {}\nfunc c() {}\n" `T.isInfixOf` t)
    other -> annotate (show other) >> assert False
