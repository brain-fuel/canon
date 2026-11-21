-- | The replay harness must be right on a repository small enough to know the answer: the baselines
-- on hand-made units, and the whole path from git to candidates on a synthetic history with one
-- rename and one extraction. ref:DEC-replay-tuning
module Canon.ReplayTest (tests) where

import Canon.Antlr4.Interpret (Interpreter)
import Canon.Config (Config (..))
import Canon.Git.Shell (runGit)
import Canon.IR.Build (Built (..))
import Canon.IR.Green (hashHex, semanticHash, units)
import qualified Canon.IR.Green as G
import Canon.IR.Load (greenOfText)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), greenOfProjectFile, loadProject)
import qualified Data.Map.Strict as Map
import System.Directory (getCurrentDirectory)
import Canon.Replay
import Canon.Replay.Corpus
import Canon.Replay.Extract
import Canon.Replay.Git
import Canon.Replay.Match
import Canon.Replay.Report
import Canon.Scratch (withScratch)
import qualified Data.Text as T
import Hedgehog (Property, assert, evalIO, property, withTests, (===))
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
    , testProperty "a unit has one address through the replay's extraction and through canon spit on the same commit" oneAddress
    , testProperty "a synthetic history yields its rename, its extraction, and the outcome of each" syntheticHistory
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
    loaded <- loadExtractor "." Nothing 60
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

-- | The units of a module as the replay reads it at a commit, with the fixities the commit's own
-- modules bring, and as `canon spit --view ir` reads the same checkout, have the same semantic
-- hashes, which name them; and both differ from the units read with no fixities.
oneAddress :: Property
oneAddress = withTests 1 $ property $ do
  found <- evalIO $ withScratch "address" $ \root -> do
    here <- getCurrentDirectory
    template <- readFile (here </> "lang_samples/haskell-tetris/canon.yaml")
    let replace from to text = T.unpack (T.replace (T.pack from) (T.pack to) (T.pack text))
    writeFile (root </> "canon.yaml") (replace "root: source" "root: ." (replace "../../grammars" (here </> "grammars") template))
    let git = runGit root . (["-c", "user.name=t", "-c", "user.email=t@example.com"] ++)
        moduleA = unlines ["module A ((<+>)) where", "infixr 5 <+>", "(<+>) :: Int -> Int -> Int", "a <+> b = a"]
        moduleB = unlines ["module B where", "import A", "x :: Int", "x = 1 <+> 2 <+> 3"]
    _ <- runGit root ["init", "--quiet"]
    writeFile (root </> "A.hs") moduleA
    writeFile (root </> "B.hs") moduleB
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "two modules"]
    loaded <- loadExtractor root Nothing 60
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
