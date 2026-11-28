-- | The replay harness must be right on a repository small enough to know the answer: the baselines
-- on hand-made units, and the whole path from git to candidates on a synthetic history with one
-- rename and one extraction. ref:DEC-replay-tuning
module Canon.ReplayTest (tests) where

import Canon.Antlr4.Interpret (Interpreter)
import Canon.Config (Config (..))
import Canon.Git.Shell (processRunner, runGit, setGitRunner)
import Canon.Match.Replay (greenMatcherAt)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (evaluate, finally)
import Control.Monad (forM)
import Canon.IR.Build (Built (..))
import Canon.IR.Green (hashHex, semanticHash, units)
import qualified Canon.IR.Green as G
import Canon.IR.Load (greenOfText)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), greenOfProjectFile, loadProject)
import qualified Data.Map.Strict as Map
import Data.List (sort)
import System.Directory (getCurrentDirectory)
import Canon.Replay.Cli (Options (..), defaultRepositories, parseOptions)
import Canon.Replay
import Canon.Replay.Corpus
import Canon.Replay.Extract
import Canon.Replay.Git
import Canon.Replay.Match
import Canon.Replay.Report
import Canon.Scratch (withScratch)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Hedgehog (Property, PropertyT, annotate, assert, evalIO, failure, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import qualified Data.ByteString as BS
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "replay"
    [ testProperty "path, kind, and name continue a unit whatever its text became" baselineKey
    , testProperty "exact text follows a move and refuses a tie it cannot break" baselineText
    , testProperty "the similarity probe pairs a renamed unit only when it leads the margin" probeMargin
    , testProperty "a negative entry is linked only when the matcher links a pair it must not" negativeJudging
    , testProperty "a candidates file and a truth file survive a round trip" fileRoundTrip
    , testProperty "any text survives the replay files' layout, which formatting leaves as it is" layoutRoundTrip
    , testProperty "every replay file committed under test/replay is in the layout its renderer writes" committedFilesInLayout
    , testProperty "a unit has one address through the replay's extraction and through canon spit on the same commit" oneAddress
    , testProperty "a synthetic history yields its rename, its extraction, and the outcome of each" syntheticHistory
    , testProperty "a file whose tree is the same on both sides is left out of the forests and the matching is the same as with it" unchangedFilesLeftOut
    , testProperty "a file with two units at one place is read though its tree did not change" twinsAtOnePlace
    , testProperty "no result depends on time: a slowed, loaded run of a history gives the same units, trees and matching" timeIndependent
    , testProperty "every language canon has a grammar for is read by default, and the flag restricts it" languagesRead
    , testProperty "a Haskell function unit holds its signature and every equation, whatever the patterns" haskellEquations
    , testProperty "only the files of a nested project are skipped, not what canon.edn ignores" ignoresApply
    , testProperty "the six repositories are known and a flag overrides one" defaultRepositoriesKnown
    ]

unit :: FilePath -> String -> String -> Unit
unit path name body = Unit path "function" (T.pack name) [] (T.pack body) (1, 1 + length (lines body))

baselineKey :: Property
baselineKey = withTests 1 $ property $ do
  let m = pathKindName [unit "a.hs" "f" "one", unit "a.hs" "g" "two"] [unit "a.hs" "f" "changed", unit "b.hs" "g" "two"]
  matchContinued m === [(0, 0)]
  matchEnded m === [1]
  matchNew m === [1]

baselineText :: Property
baselineText = withTests 1 $ property $ do
  let moved = exactText [unit "a.hs" "f" "x  =  1\n"] [unit "b.hs" "f" "x = 1"]
  matchContinued moved === [(0, 0)]
  let tied = exactText [unit "a.hs" "f" "x = 1", unit "a.hs" "g" "x = 1"] [unit "b.hs" "h" "x = 1", unit "b.hs" "i" "x = 1", unit "b.hs" "j" "x = 1"]
  matchContinued tied === []
  length (matchAmbiguous tied) === 2

probeMargin :: Property
probeMargin = withTests 1 $ property $ do
  let old = [unit "a.hs" "f" "alpha beta gamma delta epsilon"]
      near = unit "a.hs" "g" "alpha beta gamma delta epsilon"
      close = unit "a.hs" "h" "alpha beta gamma delta zeta"
  matchContinued (similarity defaultThresholds old [near]) === [(0, 0)]
  length (matchAmbiguous (similarity defaultThresholds old [near, close])) === 0
  length (matchAmbiguous (similarity (Thresholds 0.5 0.5) old [close, close {unitName = "i"}])) === 1

negativeJudging :: Property
negativeJudging = withTests 1 $ property $ do
  let old = unit "a.hs" "f" "alpha beta gamma delta epsilon"
      new = unit "a.hs" "g" "alpha beta gamma delta epsilon"
      entry relation = Truth (Candidate "n" "r" "c" "s" "negative" relation (refOf old) (refOf new) []) "harness-author" ""
      probe = similarity defaultThresholds [old] [new]
      unlinked = pathKindName [old] [new]
  judge probe [old] [new] (entry "distinct") === Linked
  judge unlinked [old] [new] (entry "distinct") === Rejected
  judge probe [old] [new] (entry "ambiguous") === Linked
  judge unlinked [old] [new] (entry "ambiguous") === Rejected
  judge (similarity (Thresholds 0.5 0.5) [old] [new, new {unitName = "h"}]) [old] [new] (entry "ambiguous") === Rejected
  judge probe [old] [new] ((entry "continues") {truthCandidate = (truthCandidate (entry "continues")) {candidateKind = "rename"}}) === Correct
  let tied = tally [Correct, Wrong, Rejected, Rejected, Linked]
  precision tied === 1 / 3
  rejection tied === 2 / 3
  recall tied === 1 / 2

fileRoundTrip :: Property
fileRoundTrip = withTests 1 $ property $ do
  let ref = Ref "a.hs" "function" "f" (3, 9)
      c = Candidate "abc" "r" "deadbeef" "s" "extract" "derives" ref ref {refName = "g"} ["e"]
  parseCandidates (renderCandidates [c]) === Right [c]
  let t = Truth c "harness-author" "n"
  parseTruths (renderTruths [t]) === Right [t]
  -- A file another YAML tool wrote, with every key and string quoted, is still recognised and
  -- brought back to the layout.
  let quoted = "\"truths\":\n- \"id\": \"abc\"\n  \"repo\": \"r\"\n  \"commit\": \"deadbeef\"\n  \"subject\": \"s\"\n  \"kind\": \"extract\"\n  \"relation\": \"derives\"\n  \"old\": {\"path\": \"a.hs\", \"kind\": \"function\", \"name\": \"f\", \"span\": [3, 9]}\n  \"new\": {\"path\": \"a.hs\", \"kind\": \"function\", \"name\": \"g\", \"span\": [3, 9]}\n  \"evidence\": [\"e\"]\n  \"confirmed-by\": \"harness-author\"\n  \"note\": \"n\"\n"
  formatReplayFile quoted === Right (renderTruths [t])

layoutRoundTrip :: Property
layoutRoundTrip = withTests 300 $ property $ do
  let awkward =
        Gen.choice
          [ Gen.text (Range.linear 0 40) Gen.unicode
          , Gen.text (Range.linear 0 40) Gen.ascii
          , T.concat <$> Gen.list (Range.linear 0 6) (Gen.element ["true", "null", "~", "1e5", "007", "0x1F", "-", "- x", ": ", " #", "#", "'", "\"", "\\", "\n", "\t", " ", "a:b", "[x]", "{y}", "&a", "*b", "!t", "|", ">", "%", "@", "`", "\x85", "\x2028", "\xFEFF", "\x7F", "feat: x", "é"])
          ]
      genRef = Ref <$> (T.unpack <$> awkward) <*> awkward <*> awkward <*> ((,) <$> Gen.int (Range.linear 0 99999) <*> Gen.int (Range.linear 0 99999))
      genCandidate = Candidate <$> awkward <*> awkward <*> awkward <*> awkward <*> awkward <*> awkward <*> genRef <*> genRef <*> Gen.list (Range.linear 0 4) awkward
  cs <- forAll (Gen.list (Range.linear 0 4) genCandidate)
  ts <- forAll (Gen.list (Range.linear 0 4) (Truth <$> genCandidate <*> awkward <*> awkward))
  parseCandidates (renderCandidates cs) === Right cs
  parseTruths (renderTruths ts) === Right ts
  formatReplayFile (renderCandidates cs) === Right (renderCandidates cs)
  formatReplayFile (renderTruths ts) === Right (renderTruths ts)

committedFilesInLayout :: Property
committedFilesInLayout = withTests 1 $ property $ do
  let files = ["test/replay/" ++ f ++ ".yaml" | f <- ["truth", "holdout", "holdout-2", "determinism", "candidates"]]
  mapM_
    ( \path -> do
        bytes <- evalIO (BS.readFile path)
        annotate (path ++ " is not in the layout: run canon-replay fmt " ++ path)
        formatReplayFile bytes === Right bytes
    )
    files

before :: String
before =
  unlines
    [ "-- | A module."
    , "module Foo (process, other) where"
    , ""
    , "-- | Why."
    , "process :: [Int] -> Int"
    , "process xs ="
    , "  let ys = map (* 2) xs"
    , "      zs = filter (> 3) ys"
    , "      total = sum zs"
    , "   in total + length zs"
    , ""
    , "-- | Why."
    , "other :: Int -> Int"
    , "other n = n + 1"
    ]

extracted :: String
extracted =
  unlines
    [ "-- | A module."
    , "module Foo (process, other) where"
    , ""
    , "-- | Why."
    , "process :: [Int] -> Int"
    , "process xs = scaled xs + 1"
    , ""
    , "-- | Why."
    , "scaled :: [Int] -> Int"
    , "scaled xs ="
    , "  let ys = map (* 2) xs"
    , "      zs = filter (> 3) ys"
    , "      total = sum zs"
    , "   in total + length zs"
    , ""
    , "-- | Why."
    , "other :: Int -> Int"
    , "other n = n + 1"
    ]

syntheticHistory :: Property
syntheticHistory = withTests 1 $ property $ do
  found <- evalIO $ withScratch "replay" $ \root -> do
    let git = runGit root . (["-c", "user.name=t", "-c", "user.email=t@example.com"] ++)
    _ <- runGit root ["init", "--quiet"]
    writeFile (root </> "Foo.hs") before
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "start"]
    writeFile (root </> "Foo.hs") extracted
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "extract scaled out of process"]
    _ <- git ["mv", "Foo.hs", "Bar.hs"]
    _ <- git ["commit", "--quiet", "-m", "rename Foo to Bar"]
    loaded <- loadExtractor "." Nothing
    commits <- commitsIn root "HEAD" 10
    case (loaded, commits) of
      (Right extractor, Right cs) -> do
        deltas <- mapM (replayCommit extractor root) cs
        pure (Just (length cs, [(mineCommit "synthetic" (deltaCommit d) (deltaChanges d) (deltaOld d) (deltaNew d)) | Right d <- deltas]))
      _ -> pure Nothing
  case found of
    Nothing -> assert False
    Just (count, mined) -> do
      count === 3
      let kinds = map (map candidateKind) mined
      assert ("extract" `elem` (kinds !! 1))
      assert ("file-rename" `elem` (kinds !! 2))
      case [c | c <- mined !! 1, candidateKind c == "extract"] of
        (c : _) -> candidateNew c === Ref "Foo.hs" "function" "scaled" (refSpan (candidateNew c))
        [] -> assert False
      assert (all ((== "synthetic") . candidateRepo) (concat mined))

-- A file with nothing in it that changes a tree.
keep :: String -> String
keep note =
  unlines
    [ "module Keep where"
    , ""
    , "double :: Int -> Int"
    , "double n = n * 2 -- " ++ note
    , ""
    , "name :: String"
    , "name = \"keep\""
    , ""
    , "twice :: Int -> Int"
    , "twice n = double (double n)"
    ]

-- | A commit that changes only a comment of one file and rewrites another leaves the first out of the forests, whose
-- units are continued without being read, and the matching is exactly the one that reads every tree, as the answer on the
-- units of both files. ref:DEC-memory-target
unchangedFilesLeftOut :: Property
unchangedFilesLeftOut = withTests 1 $ property $ do
  found <- evalIO $ withScratch "unchanged" $ \root -> do
    let git = runGit root . (["-c", "user.name=t", "-c", "user.email=t@example.com"] ++)
    _ <- runGit root ["init", "--quiet"]
    writeFile (root </> "Foo.hs") before
    writeFile (root </> "Keep.hs") (keep "one")
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "start"]
    writeFile (root </> "Foo.hs") extracted
    writeFile (root </> "Keep.hs") (keep "another")
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "extract, and a comment elsewhere"]
    -- A function of Keep.hs is copied into Foo.hs, under another name, which is a rival of the one that stays: Keep.hs
    -- is then read as a changed file is, though its comment is all that changed.
    writeFile (root </> "Foo.hs") (extracted ++ "\ndoubled :: Int -> Int\ndoubled n = n * 2 -- the same\n")
    writeFile (root </> "Keep.hs") (keep "a third")
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "a copy, and a comment elsewhere"]
    loaded <- loadExtractor "." Nothing
    commits <- commitsIn root "HEAD" 2
    case (loaded, commits) of
      (Right extractor, Right cs) -> fmap sequence . forM cs $ \c -> do
        skipped <- replayCommitTrees ChangedTrees extractor root c
        whole <- replayCommitTrees WholeTrees extractor root c
        case (skipped, whole) of
          (Right a, Right b) -> do
            let answer d = let m = greenMatcherAt 0.5 0.05 (deltaSkipping d) (deltaOldTrees d) (deltaNewTrees d) (deltaUnchanged d) (deltaOld d) (deltaNew d)
                            in (sort (matchContinued m), sort (matchEnded m), sort (matchNew m), sort (matchAmbiguous m), sort (matchEdges m), sort (matchNames m))
            pure (Just (map fst (deltaUnchanged a), map fst (deltaOldTrees a), answer a, answer b, length (deltaOld a)))
          _ -> pure Nothing
      _ -> pure Nothing
  case found of
    Just [(left, held, skippedAnswer, wholeAnswer, units), (copyLeft, copyHeld, copySkipped, copyWhole, _)] -> do
      left === ["Keep.hs"]
      held === ["Foo.hs"]
      skippedAnswer === wholeAnswer
      assert (units > 0)
      copyLeft === []
      copyHeld === ["Foo.hs", "Keep.hs"]
      copySkipped === copyWhole
    _ -> assert False

-- | Two units of one file that share a kind and a name are not each alone at their place, which the passes tell apart or
-- call ambiguous only with the file in the forests, so a file with such units is read though its tree did not change.
-- ref:DEC-memory-target
twinsAtOnePlace :: Property
twinsAtOnePlace = withTests 1 $ property $ do
  found <- evalIO $ withScratch "twins" $ \root -> do
    let git = runGit root . (["-c", "user.name=t", "-c", "user.email=t@example.com"] ++)
        twins note = unlines ["def helper(x):", "    return x + 1  # " ++ note, "", "def helper(x):", "    return x + 1", "", "def other(y):", "    return y"]
    _ <- runGit root ["init", "--quiet"]
    writeFile (root </> "twins.py") (twins "one")
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "start"]
    writeFile (root </> "twins.py") (twins "another")
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "a comment"]
    loaded <- loadExtractorWith AllLanguages "." Nothing
    commits <- commitsIn root "HEAD" 1
    case (loaded, commits) of
      (Right extractor, Right (c : _)) -> do
        skipped <- replayCommitTrees ChangedTrees extractor root c
        pure (either (const Nothing) (\d -> Just (map fst (deltaUnchanged d), map fst (deltaOldTrees d))) skipped)
      _ -> pure Nothing
  found === Just ([], ["twins.py"])

-- | The units, trees and matching of every commit of a small history, written out as text, read with
-- the machine as it is and again with every git call delayed and four threads spinning. Extraction
-- has no time limit and the matcher none, so the two readings are the same text.
-- ref:DEC-matcher-determinism
timeIndependent :: Property
timeIndependent = withTests 1 $ property $ do
  (plain, slowed) <- evalIO $ withScratch "time" $ \root -> do
    let git = runGit root . (["-c", "user.name=t", "-c", "user.email=t@example.com"] ++)
    _ <- runGit root ["init", "--quiet"]
    writeFile (root </> "Foo.hs") before
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "start"]
    writeFile (root </> "Foo.hs") extracted
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "extract"]
    _ <- git ["mv", "Foo.hs", "Bar.hs"]
    _ <- git ["commit", "--quiet", "-m", "rename"]
    Right commits <- commitsIn root "HEAD" 10
    let reading = do
          Right extractor <- loadExtractor "." Nothing
          rows <- mapM (replayCommitWith True extractor root) commits
          texts <- mapM (\row -> case row of
            Right d -> let m = greenMatcherAt 0.5 0.05 (deltaSkipping d) (deltaOldTrees d) (deltaNewTrees d) (deltaUnchanged d) (deltaOld d) (deltaNew d)
                        in evaluate (T.pack (show (deltaChanges d, deltaOld d, deltaNew d, deltaFailed d, deltaOldTrees d, deltaNewTrees d, m)))
            Left err -> pure err) rows
          pure (T.concat texts)
        spin = let go :: Int -> IO ()
                   go n = evaluate (length (show n)) >> go (n + 1)
                in go 0
    first <- reading
    setGitRunner (\directory arguments -> threadDelay 150000 >> processRunner directory arguments)
    burners <- mapM (const (forkIO spin)) [1 .. 4 :: Int]
    second <- reading `finally` (mapM_ killThread burners >> setGitRunner processRunner)
    pure (first, second)
  assert (not (T.null plain))
  plain === slowed

-- The extractor over a language selection, or the property fails.
extractorOver :: Languages -> PropertyT IO Extractor
extractorOver selection = do
  loaded <- evalIO (loadExtractorWith selection "." Nothing)
  either (const failure) pure loaded

languagesRead :: Property
languagesRead = withTests 1 $ property $ do
  everything <- extractorOver AllLanguages
  configured <- extractorOver ConfiguredLanguages
  few <- extractorOver (parseLanguages "rust, go")
  let paths = ["a.rs", "a.go", "a.py", "A.java", "A.kt", "a.ts", "A.cs", "a.hs", "x.md"]
      read' e = [p | p <- paths, supportedPath e p]
  read' everything === paths
  read' configured === ["a.hs", "x.md"]
  read' few === ["a.rs", "a.go"]
  parseLanguages "all" === AllLanguages
  parseLanguages "configured" === ConfiguredLanguages
  assert (Map.size (configLanguages (extractorConfig everything)) > Map.size (configLanguages (extractorConfig configured)))

ignoresApply :: Property
ignoresApply = withTests 1 $ property $ do
  everything <- extractorOver AllLanguages
  let nested = withNestedProjects ["samples/rust-one"] everything
  supportedPath nested "src/a.rs" === True
  supportedPath nested "samples/rust-one/src/a.rs" === False
  supportedPath nested "samples/rust-onex/a.rs" === True
  supportedPath nested "README.md" === True
  supportedPath nested "build/generated/a.rs" === True

defaultRepositoriesKnown :: Property
defaultRepositoriesKnown = withTests 1 $ property $ do
  map fst defaultRepositories === ["canon", "lawspec", "ricestax", "ironframe", "lawtwin", "your-word-is-truth-interactive-atlas"]
  case (parseOptions ["report"], parseOptions ["report", "--repo", "lawspec=/elsewhere", "--repo", "extra=/more", "--languages", "configured"]) of
    (Right plain, Right overridden) -> do
      optionRepositories plain === defaultRepositories
      lookup "lawspec" (optionRepositories overridden) === Just "/elsewhere"
      lookup "extra" (optionRepositories overridden) === Just "/more"
      length (optionRepositories overridden) === 7
      optionLanguages overridden === ConfiguredLanguages
      optionLanguages plain === AllLanguages
    _ -> failure

-- | The shapes of left-hand side a Haskell equation takes, each a signature and two equations, the second
-- the last line of its function: a unit that stopped at the first equation, or at the signature, would end
-- early. ref:DEC-binding-label
haskellEquations :: Property
haskellEquations = withTests 1 $ property $ do
  extractor <- extractorOver AllLanguages
  let shapes =
        [ ("plain", ["plain :: Int -> Int", "plain 0 = 1", "plain n = n"])
        , ("tuple", ["tuple :: (Int, Int) -> Int", "tuple (a, b) = a", "tuple _ = 0"])
        , ("asPattern", ["asPattern :: Maybe Int -> Int -> Int", "asPattern m@(Just _) x = x", "asPattern _ x = x"])
        , ("asTuple", ["asTuple :: (Int, Int) -> Int -> Int", "asTuple scope@(a, b) x = a + x", "asTuple _ x = x"])
        , ("wildcard", ["wildcard :: P -> Int", "wildcard P {..} = field", "wildcard _ = 0"])
        , ("namedWildcard", ["namedWildcard :: Int -> P -> Int", "namedWildcard n plan@P{..} = n", "namedWildcard _ _ = 0"])
        , ("bang", ["bang :: Int -> Int -> Int", "bang !x y = x", "bang x !y = y"])
        , ("lazy", ["lazy :: (Int, Int) -> Int", "lazy ~(a, _) = a", "lazy _ = 0"])
        , ("view", ["view :: [Int] -> Int", "view (length -> n) = n", "view _ = 0"])
        , ("negative", ["negative :: Int -> Int", "negative (-1) = 0", "negative n = n"])
        , ("guards", ["guards :: Int -> Int", "guards n | n > 0 = n", "         | otherwise = 0"])
        , ("whereBound", ["whereBound :: Int -> Int", "whereBound n = helper n", "  where helper k = k"])
        , ("(<+>)", ["(<+>) :: Int -> Int -> Int", "a <+> b = a", "_ <+> b = b"])
        , ("(.:)", ["(.:) :: Int -> Int -> Int", "(.:) a b = a", "(.:) _ b = b"])
        , ("backtick", ["backtick :: Int -> Int -> Int", "a `backtick` b = a", "_ `backtick` b = b"])
        , ("record", ["record :: P -> Int", "record P {field = f} = f", "record _ = 0"])
        ]
      source = T.unlines (["module T where", ""] ++ concat [ls ++ [""] | (_, ls) <- shapes])
      starts = scanl (\line (_, ls) -> line + length ls + 1) 3 shapes
  found <- evalIO (extractUnits extractor "T.hs" "blob" source)
  case found of
    Left _ -> failure
    Right units ->
      mapM_
        ( \((name, ls), from) -> do
            let mine = [unitSpan u | u <- units, unitKind u == "function", unitName u == T.pack name]
            mine === [(from, from + length ls - 1)]
        )
        (zip shapes starts)

-- | The units of a module as the replay reads it at a commit, with the fixities the commit's own
-- modules bring, and as `canon spit --view ir` reads the same checkout, have the same semantic
-- hashes, which name them; and both differ from the units read with no fixities.
oneAddress :: Property
oneAddress = withTests 1 $ property $ do
  found <- evalIO $ withScratch "address" $ \root -> do
    here <- getCurrentDirectory
    template <- readFile (here </> "lang_samples/haskell-tetris/canon.edn")
    let replace from to text = T.unpack (T.replace (T.pack from) (T.pack to) (T.pack text))
    writeFile (root </> "canon.edn") (replace ":root \"source\"" ":root \".\"" (replace "../../grammars" (here </> "grammars") template))
    let git = runGit root . (["-c", "user.name=t", "-c", "user.email=t@example.com"] ++)
        moduleA = unlines ["module A ((<+>)) where", "infixr 5 <+>", "(<+>) :: Int -> Int -> Int", "a <+> b = a"]
        moduleB = unlines ["module B where", "import A", "x :: Int", "x = 1 <+> 2 <+> 3"]
    _ <- runGit root ["init", "--quiet"]
    writeFile (root </> "A.hs") moduleA
    writeFile (root </> "B.hs") moduleB
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "two modules"]
    loaded <- loadExtractor root Nothing
    project <- loadProject root
    case (loaded, project) of
      (Right extractor, Right p) -> do
        revision <- withRevisionFixities extractor root "HEAD"
        spat <- greenOfProjectFile p (root </> "B.hs")
        let profile = profileForPath (configLanguages (projectConfig p)) "B.hs"
            viaReplay e = case (profileForPath (configLanguages (extractorConfig e)) "B.hs", Map.lookup "haskell" (extractorInterpreters e)) of
              (Just (lang, prof), Just (Right interpreter)) -> either (const Nothing) (Just . builtGreen) (greenOfText interpreter lang prof "B.hs" "B.hs" (T.pack moduleB))
              _ -> Nothing
            hashes g = [(G.unitName u, hashHex (semanticHash h)) | (u, h) <- units g]
        pure (fmap (hashes . snd) (either (const Nothing) Just spat), fmap hashes (viaReplay revision), fmap hashes (viaReplay extractor), profile /= Nothing)
      _ -> pure (Nothing, Nothing, Nothing, False)
  case found of
    (Just spit, Just replayed, Just plain, True) -> do
      replayed === spit
      assert (replayed /= plain)
    _ -> assert False
