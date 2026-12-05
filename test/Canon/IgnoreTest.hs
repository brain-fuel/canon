-- | Ignore patterns must behave as gitignore does.
module Canon.IgnoreTest (tests) where

import Canon.Ignore
import Canon.Config.Read (parseConfig)
import Canon.Config (renderConfigError, configInclude)
import Canon.Walk (Walked (..), WalkRules (..), findSupportedFiles, walkProjectWith)
import qualified Data.Set as Set
import Data.List (sort)
import qualified Data.Text as T
import Hedgehog (Gen, Property, assert, evalIO, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import qualified Canon.Scratch as Scratch
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "ignore"
    [ testProperty "a bare name matches at any depth" bareNameAnyDepth
    , testProperty "an anchored pattern matches only from the root" anchoredFromRoot
    , testProperty "an ignored directory ignores everything beneath it" directoryCovers
    , testProperty "a later negation re-includes a file" negationReincludes
    , testProperty "glob syntax behaves like gitignore" globExamples
    , testProperty "the default patterns cover vendor directories" defaultsCoverVendors
    , testProperty "the walk visits supported files and prunes ignored directories" walkTree
    , testProperty "an include opts a directory, a subtree, a file and a glob back in at any depth" includeOptsIn
    , testProperty "a negation inside an opted-in subtree opts a part out again, and the last match wins" includeNegation
    , testProperty "an include never reaches what git ignores or what the project's ignore names" includeLeavesGitAndIgnoreAlone
    , testProperty "a bad include pattern is a located configuration error" includeBadPatterns
    ]

genSegment :: Gen T.Text
genSegment = Gen.text (Range.linear 1 8) Gen.alphaNum

bareNameAnyDepth :: Property
bareNameAnyDepth = property $ do
  name <- forAll genSegment
  prefix <- forAll (Gen.list (Range.linear 0 4) genSegment)
  let patterns = parseIgnorePatterns [name]
  isIgnored patterns False (prefix ++ [name]) === True
  other <- forAll (Gen.filter (/= name) genSegment)
  isIgnored patterns False (prefix ++ [other]) === (name `elem` prefix)

anchoredFromRoot :: Property
anchoredFromRoot = property $ do
  name <- forAll genSegment
  inner <- forAll (Gen.filter (/= name) genSegment)
  let patterns = parseIgnorePatterns ["/" <> name]
  isIgnored patterns False [name] === True
  isIgnored patterns False [inner, name] === False

directoryCovers :: Property
directoryCovers = property $ do
  directory <- forAll genSegment
  below <- forAll (Gen.list (Range.linear 1 4) genSegment)
  let patterns = parseIgnorePatterns [directory <> "/"]
  isIgnored patterns False (directory : below) === True
  isIgnored patterns False [directory] === False

negationReincludes :: Property
negationReincludes = property $ do
  name <- forAll genSegment
  let patterns = parseIgnorePatterns ["*.g4", "!" <> name <> ".g4"]
  isIgnored patterns False [name <> ".g4"] === False
  isIgnored patterns False ["x" <> name <> ".g4"] === True

globExamples :: Property
globExamples = withTests 1 $ property $ do
  let ignored ps isDir path = isIgnored (parseIgnorePatterns ps) isDir (T.splitOn "/" path)
  ignored ["grammars/*/*.g4"] False "grammars/antlr4/ANTLRv4Lexer.g4" === True
  ignored ["grammars/*/*.g4"] False "grammars/antlr4/canonically_commented/ANTLRv4Lexer.g4" === False
  ignored ["grammars/**/*.g4"] False "grammars/antlr4/canonically_commented/ANTLRv4Lexer.g4" === True
  ignored ["**/generated/"] False "a/b/generated/x.g4" === True
  ignored ["doc?.g4"] False "docs.g4" === True
  ignored ["doc?.g4"] False "doc.g4" === False
  ignored ["[a-c]*.g4"] False "beta.g4" === True
  ignored ["[a-c]*.g4"] False "delta.g4" === False
  ignored ["build"] True "src/build" === True
  ignored ["build/"] False "src/build" === False
  assert (null (parseIgnorePatterns ["", "  ", "# comment"]))

defaultsCoverVendors :: Property
defaultsCoverVendors = withTests 1 $ property $ do
  let ignored path = isIgnored defaultIgnorePatterns False (T.splitOn "/" path)
  ignored "node_modules/x/y.g4" === True
  ignored ".terraform/modules/vpc/main.tf" === True
  ignored "a/vendor/y.g4" === True
  ignored ".stack-work/dist/y.g4" === True
  -- A mutation run keeps a copy of the sources for each mutant.
  ignored ".mut/runs/run-1/mutant-1/src/y.g4" === True
  ignored "grammars/antlr4/x.g4" === False

walkTree :: Property
walkTree = withTests 1 $ property $ do
  found <- evalIO $ withScratch $ \root -> do
    mapM_ (\d -> createDirectoryIfMissing True (root </> d)) ["src/deep", "node_modules/pkg", "vendor", "skipped", "build"]
    mapM_ (\f -> writeFile (root </> f) "grammar G;\n") ["a.g4", "src/b.g4", "src/deep/c.g4", "node_modules/pkg/d.g4", "vendor/e.g4", "skipped/f.g4", "build/g.g4", "src/notes.md"]
    let patterns = defaultIgnorePatterns ++ parseIgnorePatterns ["skipped/"]
    map (drop (length root + 1)) <$> findSupportedFiles patterns root
  sort found === ["a.g4", "src/b.g4", "src/deep/c.g4"]

withScratch :: (FilePath -> IO a) -> IO a
withScratch = Scratch.withScratch "walk"

-- | The files a walk finds under a scratch tree, as paths from its root, with the built-in patterns,
-- the project's ignore and include, and the paths git is said to ignore.
walkWith :: [String] -> [String] -> [String] -> [[T.Text]] -> [String] -> IO [FilePath]
walkWith ignore include files gitIgnored extraDirectories = Scratch.withScratch "include" $ \root -> do
  mapM_ (\d -> createDirectoryIfMissing True (root </> d)) extraDirectories
  mapM_ (\f -> createDirectoryIfMissing True (takeDirectory (root </> f)) >> writeFile (root </> f) "x\n") files
  let rules = WalkRules (Set.fromList gitIgnored) (defaultIgnorePatterns ++ parseIgnorePatterns (map T.pack ignore)) (parseIgnorePatterns (map T.pack ignore)) (parseIgnorePatterns (map T.pack include))
  walked <- walkProjectWith rules (const True) "canon.edn" root
  pure (sort (map (drop (length root + 1)) (walkedFiles walked)))

tree :: [String]
tree =
  [ "src/a.txt"
  , "vendor/acme/lib.txt"
  , "vendor/acme/gen/out.txt"
  , "vendor/acme/gen/keep.txt"
  , "vendor/other/lib.txt"
  , "vendor/deep/x/y/z.txt"
  , "node_modules/pkg/index.txt"
  , "third_party/t.txt"
  , "src/vendor/inner.txt"
  ]

includeOptsIn :: Property
includeOptsIn = withTests 1 . property $ do
  none <- evalIO (walkWith [] [] tree [] [])
  none === ["src/a.txt"]
  -- a subtree: its parent, which is skipped, is read for it and its neighbours stay out
  subtree <- evalIO (walkWith [] ["vendor/acme/"] tree [] [])
  subtree === ["src/a.txt", "vendor/acme/gen/keep.txt", "vendor/acme/gen/out.txt", "vendor/acme/lib.txt"]
  -- one file deep in a skipped directory
  single <- evalIO (walkWith [] ["vendor/deep/x/y/z.txt"] tree [] [])
  single === ["src/a.txt", "vendor/deep/x/y/z.txt"]
  -- a glob, at any depth, and a bare name that matches at any depth
  glob <- evalIO (walkWith [] ["vendor/**/lib.txt", "index.txt"] tree [] [])
  glob === ["node_modules/pkg/index.txt", "src/a.txt", "vendor/acme/lib.txt", "vendor/other/lib.txt"]
  -- a nested directory of the same name, which the built-in pattern also skips at any depth
  nested <- evalIO (walkWith [] ["src/vendor/"] tree [] [])
  nested === ["src/a.txt", "src/vendor/inner.txt"]
  -- the whole of a skipped directory
  whole <- evalIO (walkWith [] ["/third_party", "node_modules/"] tree [] [])
  whole === ["node_modules/pkg/index.txt", "src/a.txt", "third_party/t.txt"]

includeNegation :: Property
includeNegation = withTests 1 . property $ do
  out <- evalIO (walkWith [] ["vendor/", "!vendor/acme/gen/", "!vendor/other/"] tree [] [])
  out === ["src/a.txt", "src/vendor/inner.txt", "vendor/acme/lib.txt", "vendor/deep/x/y/z.txt"]
  -- the last match wins, so a later pattern returns one file of the part opted out
  back <- evalIO (walkWith [] ["vendor/", "!vendor/acme/gen/", "vendor/acme/gen/keep.txt"] tree [] [])
  back === ["src/a.txt", "src/vendor/inner.txt", "vendor/acme/gen/keep.txt", "vendor/acme/lib.txt", "vendor/deep/x/y/z.txt", "vendor/other/lib.txt"]
  -- a deeper pattern decides over a shallower one whichever is written first, and among patterns that name the same path the last decides
  order <- evalIO (walkWith [] ["!vendor/acme/", "vendor/"] tree [] [])
  order === ["src/a.txt", "src/vendor/inner.txt", "vendor/deep/x/y/z.txt", "vendor/other/lib.txt"]
  none <- evalIO (walkWith [] ["vendor/", "!vendor/"] tree [] [])
  none === ["src/a.txt"]
  -- a name with no slash matches at any depth, src/vendor too
  deeper <- evalIO (walkWith [] ["vendor/", "!/vendor/"] tree [] [])
  deeper === ["src/a.txt", "src/vendor/inner.txt"]

includeLeavesGitAndIgnoreAlone :: Property
includeLeavesGitAndIgnoreAlone = withTests 1 . property $ do
  -- git ignores vendor/acme/gen, as a whole directory, and still wins
  viaGit <- evalIO (walkWith [] ["vendor/"] tree [["vendor", "acme", "gen"]] [])
  viaGit === ["src/a.txt", "src/vendor/inner.txt", "vendor/acme/lib.txt", "vendor/deep/x/y/z.txt", "vendor/other/lib.txt"]
  -- the project's own ignore stays in force over an include, for a directory and for a file pattern
  viaIgnore <- evalIO (walkWith ["vendor/other/", "*.md"] ["vendor/"] (tree ++ ["vendor/acme/readme.md"]) [] [])
  viaIgnore === ["src/a.txt", "src/vendor/inner.txt", "vendor/acme/gen/keep.txt", "vendor/acme/gen/out.txt", "vendor/acme/lib.txt", "vendor/deep/x/y/z.txt"]
  -- an ignore that names a built-in directory's contents without opting them in changes nothing
  quiet <- evalIO (walkWith ["src/"] [] tree [] [])
  quiet === []

includeBadPatterns :: Property
includeBadPatterns = withTests 1 . property $ do
  let located text = either renderConfigError (const "ok") (parseConfig "canon.edn" text)
  located "{:include [\"vendor/\" \"!vendor/gen/\"]}" === "ok"
  fmap configInclude (either (const Nothing) Just (parseConfig "canon.edn" "{:include [\"a/\" \"!b\"]}")) === Just ["a/", "!b"]
  located "{:include [\"vendor/\"\n           \"\"]}" === "canon.edn:2:12: an empty pattern includes nothing"
  located "{:include [\"!\"]}" === "canon.edn:1:12: the pattern ! names no path"
  located "{:include [\"vendor/[ab\"]}" === "canon.edn:1:12: the pattern vendor/[ab opens a character class [ that is never closed"
  located "{:include [\"a\\\\\"]}" === "canon.edn:1:12: the pattern a\\ ends in a backslash with nothing to escape"
  located "{:include [\"# note\"]}" === "canon.edn:1:12: a pattern that starts with # is a comment in gitignore and includes nothing; write \\# for a path that starts with #"
  located "{:include \"vendor/\"}" === "canon.edn:1:11: expected a vector, found a string"
  located "{:include [3]}" === "canon.edn:1:12: expected a string, found an integer"
  located "{:ignore [\"dist/\" \"!dist/keep\"]}" === "ok"
  located "{:ignore [\"\"]}" === "canon.edn:1:11: an empty pattern ignores nothing"
  located "{:ignore [\"!\"]}" === "canon.edn:1:11: the pattern ! names no path"
  located "{:ignore [\"# note\"]}" === "canon.edn:1:11: a pattern that starts with # is a comment in gitignore and ignores nothing; write \\# for a path that starts with #"
  assert (isIncluded (parseIgnorePatterns ["vendor/", "!vendor/gen/"]) False (T.splitOn "/" "vendor/lib/a.txt"))
