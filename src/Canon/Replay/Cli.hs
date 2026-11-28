-- | The commands of the replay executable: report, mine, and promote. They live in the library so
-- that the executable is a shim and the commands can be tested on a synthetic repository, and
-- the executable is separate so that the replay stays out of the default test run.
-- ref:dec/replay-tuning
module Canon.Replay.Cli
  ( runReplay
  , Options (..)
  , parseOptions
  , defaultRepositories
  ) where

import Canon.Match (Decider (..), Named (..), Result (..))
import Canon.Match.Forest (Unchanged (..), pieceSize)
import Canon.Match.Replay (greenMatcherAt, greenMatchersAt, greenResultAt)
import Canon.Replay
import Canon.Replay.Corpus
import Canon.Replay.Extract
import Canon.Replay.Git
import Canon.Replay.Match
import Canon.Git.Shell (runGit)
import Canon.Config (Config (..))
import Canon.Profile (profileForPath)
import Canon.Replay.Report
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Char (isSpace)
import System.Environment (getExecutablePath)
import System.Process.Typed (nullStream, proc, readProcess, readProcessStdout, setStdin)
import System.Process (getCurrentPid)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub, sort, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)

-- | What the command line says: the repositories as name and path, the range and how many commits
-- of it, where the project with the grammars is, and where files are read and written.
data Options = Options
  { optionCommand :: String
  , optionRepositories :: [(Text, FilePath)]
  , optionRange :: Text
  , optionLimit :: Int
  , optionProject :: FilePath
  , optionCache :: Maybe FilePath
  , optionCandidates :: FilePath
  , optionTruth :: FilePath
  , optionPerKind :: Int
  , optionTimings :: Bool
  , optionSweep :: Bool
  , optionHistory :: Bool
  , optionOut :: Maybe FilePath
  , optionPromote :: [(Text, Text)]
  , optionLanguages :: Languages
  , optionSample :: Int
  , optionCommit :: Maybe (Text, Text)
  , optionInProcess :: Bool
  , optionCheckSkipping :: Bool
  , optionPrepare :: Bool
  }

-- | The repositories the harness knows by name, read-only: the six that the truth and the holdout
-- name, so that the plain command scores them. A --repo flag points a name at another checkout, or
-- adds a repository. ref:dec/replay-report-default
defaultRepositories :: [(Text, FilePath)]
defaultRepositories =
  [ ("canon", "/Users/mattlaine/para/projects/canon")
  , ("lawspec", "/Users/mattlaine/para/projects/lawspec")
  , ("ricestax", "/Users/mattlaine/para/projects/ricestax")
  , ("ironframe", "/Users/mattlaine/para/projects/ironframe")
  , ("lawtwin", "/Users/mattlaine/para/projects/lawtwin")
  , ("your-word-is-truth-interactive-atlas", "/Users/mattlaine/para/projects/your-word-is-truth-interactive-atlas")
  ]

defaultOptions :: String -> Options
defaultOptions command =
  Options command [] "HEAD" 300 "." (Just (".canon-cache")) "test/replay/candidates.yaml" "test/replay/truth.yaml" 40 False False False Nothing [] AllLanguages 25 Nothing False False False

-- | Reads the command and its flags, or says what is wrong with them.
parseOptions :: [String] -> Either String Options
parseOptions args = case args of
  (command : rest) | command `elem` ["report", "mine", "promote", "units", "explain", "worker"] -> go (defaultOptions command) rest
  _ -> Left "usage: canon-replay fmt [--check] FILE... | canon-replay (report|mine|promote|units|explain) [--repo NAME=PATH]... [--range REV] [--limit N] [--project DIR] [--cache DIR] [--candidates FILE] [--truth FILE] [--per-kind N] [--timings] [--history] [--sweep] [--check-skipping] [--languages all|configured|NAME,NAME] [--sample N] [--out FILE] [ID=NOTE]..."
  where
    go o [] = Right o {optionRepositories = [(name, fromMaybe path (lookup name given)) | (name, path) <- defaultRepositories, let given = optionRepositories o] ++ [r | r@(name, _) <- optionRepositories o, name `notElem` map fst defaultRepositories]}
    go o (flag : rest) = case (flag, rest) of
      ("--repo", v : more) -> case break (== '=') v of
        (name, '=' : path) | not (null name) -> go o {optionRepositories = optionRepositories o ++ [(T.pack name, path)]} more
        _ -> Left "--repo takes NAME=PATH"
      ("--range", v : more) -> go o {optionRange = T.pack v} more
      ("--limit", v : more) -> number v >>= \n -> go o {optionLimit = n} more
      ("--project", v : more) -> go o {optionProject = v} more
      ("--cache", v : more) -> go o {optionCache = Just v} more
      ("--candidates", v : more) -> go o {optionCandidates = v} more
      ("--truth", v : more) -> go o {optionTruth = v} more
      ("--per-kind", v : more) -> number v >>= \n -> go o {optionPerKind = n} more
      ("--timings", _) -> go o {optionTimings = True} rest
      ("--sweep", _) -> go o {optionSweep = True} rest
      ("--history", _) -> go o {optionHistory = True} rest
      ("--sample", v : more) -> number v >>= \n -> go o {optionSample = n} more
      ("--languages", v : more) -> go o {optionLanguages = parseLanguages v} more
      ("--out", v : more) -> go o {optionOut = Just v} more
      ("--in-process", _) -> go o {optionInProcess = True} rest
      ("--check-skipping", _) -> go o {optionCheckSkipping = True} rest
      ("--prepare", _) -> go o {optionPrepare = True} rest
      ("--commit", v : more) -> case break (== '=') v of
        (name, '=' : hash) | not (null name), not (null hash) -> go o {optionCommit = Just (T.pack name, T.pack hash)} more
        _ -> Left "--commit takes REPO=HASH"
      (assignment, _)
        | optionCommand o == "promote", (cid, '=' : note) <- break (== '=') assignment -> go o {optionPromote = optionPromote o ++ [(T.pack cid, T.pack note)]} rest
      _ -> Left ("unrecognised argument " ++ flag)
    number v = case reads v of
      [(n, "")] -> Right n
      _ -> Left ("not a number: " ++ v)

-- A matcher as the harness runs it: on a commit's whole delta, so that one can use its green trees.
type DeltaMatcher = Delta -> Matching

onUnits :: Matcher -> DeltaMatcher
onUnits m d = m (deltaOld d) (deltaNew d)

-- | Runs a matcher on a delta without the files git reports as renamed with the same blob. Such a
-- file has the same units before and after, in the same order, so they are paired by position and
-- only the rest is matched; a rename of a directory of thousands of files would otherwise hold
-- every one of them in memory and match each against its own copy. A file whose two sides do not
-- have as many units is left to the matcher. Nothing that is still to be computed holds the delta, whose
-- trees are the rows of the commit and would otherwise be held for as long as the matcher runs, beside
-- the forests built from them. ref:dec/replay-report-default ref:dec/data-oriented-tree
withIdenticalRenames :: DeltaMatcher -> DeltaMatcher
withIdenticalRenames matcher d
  | null paired = matcher d
  | otherwise = oldKept `seq` newKept `seq` oldTrees `seq` newTrees `seq` reduced `seq`
      Matching
        { matchContinued = [(back oldBack o, back newBack n) | (o, n) <- matchContinued m] ++ pairs
        , matchEnded = [back oldBack o | o <- matchEnded m]
        , matchNew = [back newBack n | n <- matchNew m]
        , matchAmbiguous = [(back oldBack o, [back newBack n | n <- ns]) | (o, ns) <- matchAmbiguous m]
        , matchEdges = [e {edgeFrom = back oldBack (edgeFrom e), edgeTo = back newBack (edgeTo e)} | e <- matchEdges m]
        , matchNames = [(back oldBack o, back newBack n, name) | (o, n, name) <- matchNames m]
        }
  where
    renamed = [(changeOldPath c, changeNewPath c) | c <- deltaChanges d, changeStatus c == 'R', changeOldBlob c /= Nothing, changeOldBlob c == changeNewBlob c]
    byPath units = Map.fromListWith (flip (++)) [(unitPath u, [i]) | (i, u) <- zip [0 :: Int ..] units]
    oldIndex = byPath (deltaOld d)
    newIndex = byPath (deltaNew d)
    paired = [(op, np, o, n) | (op, np) <- renamed, Just o <- [Map.lookup op oldIndex], Just n <- [Map.lookup np newIndex], length o == length n]
    pairs = concat [zip o n | (_, _, o, n) <- paired]
    droppedOld = Set.fromList (concat [o | (_, _, o, _) <- paired])
    droppedNew = Set.fromList (concat [n | (_, _, _, n) <- paired])
    kept dropped units = [(i, u) | (i, u) <- zip [0 :: Int ..] units, Set.notMember i dropped]
    oldKept = kept droppedOld (deltaOld d)
    newKept = kept droppedNew (deltaNew d)
    oldBack = V.fromList (map fst oldKept)
    newBack = V.fromList (map fst newKept)
    back v i = v V.! i
    droppedOldPaths = Set.fromList [op | (op, _, _, _) <- paired]
    droppedNewPaths = Set.fromList [np | (_, np, _, _) <- paired]
    reduced =
      d
        { deltaOld = map snd oldKept
        , deltaNew = map snd newKept
        , deltaOldTrees = [t | t@(p, _) <- oldTrees, Set.notMember p droppedOldPaths]
        , deltaNewTrees = [t | t@(p, _) <- newTrees, Set.notMember p droppedNewPaths]
        }
    oldTrees = deltaOldTrees d
    newTrees = deltaNewTrees d
    m = matcher reduced

matchers :: [(Text, DeltaMatcher)]
matchers =
  [ ("path-kind-name", onUnits pathKindName)
  , ("exact-text", onUnits exactText)
  , ("similarity-probe", onUnits (similarity defaultThresholds))
  , ("node-passes", withIdenticalRenames (greenAt (thresholdSimilarity defaultThresholds) (thresholdMargin defaultThresholds)))
  ]

greenAt :: Double -> Double -> DeltaMatcher
greenAt t e d = greenMatcherAt t e (deltaSkipping d) (deltaOldTrees d) (deltaNewTrees d) (deltaUnchanged d) (deltaOld d) (deltaNew d)

-- | Runs a command line and returns the exit code, writing the report to standard output.
runReplay :: [String] -> IO ExitCode
runReplay ("fmt" : rest) = formatCommand rest
runReplay args = case parseOptions args of
  Left message -> hPutStrLn stderr message >> pure (ExitFailure 2)
  Right options -> do
    loaded <- loadExtractorWith (optionLanguages options) (optionProject options) (optionCache options)
    case loaded of
      Left err -> TIO.hPutStrLn stderr err >> pure (ExitFailure 1)
      Right extractor -> case optionCommand options of
        "report" -> report extractor options
        "mine" -> mine extractor options
        "units" -> unitsCommand extractor options
        "explain" -> explainCommand extractor options
        "worker" -> workerCommand extractor options
        _ -> promoteCommand options

-- | Writes each candidates or truth file in the one layout their renderers write
-- (Canon.Replay.Corpus.formatReplayFile); with --check, writes nothing and fails naming each file
-- that is not in it. ref:dec/replay-tuning
formatCommand :: [String] -> IO ExitCode
formatCommand args = case args of
  [] -> usage
  ["--check"] -> usage
  ("--check" : files) -> run True files
  files -> run False files
  where
    usage = hPutStrLn stderr "usage: canon-replay fmt [--check] FILE..." >> pure (ExitFailure 2)
    run check files = do
      results <- mapM (one check) files
      pure (if and results then ExitSuccess else ExitFailure 1)
    one check path = do
      bytes <- BS.readFile path
      case formatReplayFile bytes of
        Left err -> hPutStrLn stderr (path ++ ": " ++ err) >> pure False
        Right formatted
          | formatted == bytes -> pure True
          | check -> hPutStrLn stderr (path ++ ": not in the replay files' layout; run canon-replay fmt " ++ path) >> pure False
          | otherwise -> BS.writeFile path formatted >> pure True

-- One pass over a repository: each commit's delta is classified by every matcher, and mined for
-- candidates when asked, and then dropped.
data Pass = Pass
  { passStats :: !(Map.Map Text Stats)
  , passFiles :: !Int
  , passFailed :: !Int
  , passCandidates :: ![Candidate]
  }

replayRepository :: Extractor -> Options -> Bool -> (Text, FilePath) -> IO (RepoReport, [Candidate])
replayRepository extractor0 options wantCandidates (name, path) = do
  extractor <- extractorFor extractor0 path
  present <- doesDirectoryExist path
  if not present
    then pure (RepoReport name (optionRange options) 0 0 ["repository not found"] [], [])
    else do
      commits <- commitsIn path (optionRange options) (optionLimit options)
      case commits of
        Left err -> pure (RepoReport name (optionRange options) 0 0 [err] [], [])
        Right cs -> do
          pass <- newIORef (Pass Map.empty 0 0 [])
          (skipped, _) <- replayCommitsWith (not wantCandidates) extractor path cs $ \delta -> do
            timed <- forM matchers $ \(mname, matcher) -> do
              start <- getMonotonicTime
              let m = matcher delta
              _ <- evaluate (length (matchContinued m) + length (matchEnded m) + length (matchNew m) + length (matchAmbiguous m) + length (matchEdges m))
              end <- getMonotonicTime
              pure (mname, m, end - start)
            let mined = if wantCandidates then mineCommit name (deltaCommit delta) (deltaChanges delta) (deltaOld delta) (deltaNew delta) else []
            _ <- evaluate (length mined)
            modifyIORef' pass $ \p ->
              p
                { passStats = foldl (\acc (mname, m, secs) -> Map.insertWith (\_ old -> addMatching (deltaOld delta) (deltaNew delta) m secs old) mname (addMatching (deltaOld delta) (deltaNew delta) m secs emptyStats) acc) (passStats p) timed
                , passFiles = passFiles p + length (deltaChanges delta)
                , passFailed = passFailed p + length (deltaFailed delta)
                , passCandidates = passCandidates p ++ mined
                }
          p <- readIORef pass
          pure
            ( RepoReport name (optionRange options) (passFiles p) (passFailed p) skipped [(n, s) | (n, _) <- matchers, Just s <- [Map.lookup n (passStats p)]]
            , passCandidates p
            )

-- The extractor for one repository: the same languages, skipping its nested projects.
extractorFor :: Extractor -> FilePath -> IO Extractor
extractorFor extractor path = (`withNestedProjects` extractor) <$> nestedProjects path

-- | The repositories the truth names that the command line did not give, which the report cannot
-- score. They are said loudly in the report and on standard error, never skipped in silence.
missingRepositories :: Options -> [Truth] -> [Text]
missingRepositories options truths = nub [r | t <- truths, let r = candidateRepo (truthCandidate t), r `notElem` map fst (optionRepositories options)]

-- | The warning for a truth that names repositories nobody passed, empty when there are none.
renderMissing :: Int -> [Text] -> [Truth] -> Text
renderMissing _ [] _ = ""
renderMissing total missing truths =
  T.unlines $
    ["WARNING: " <> T.pack (show (length skipped)) <> " of " <> T.pack (show total) <> " truth entries are NOT SCORED because their repository was not passed (--repo NAME=PATH):"]
      ++ ["  " <> r <> " (" <> T.pack (show (length [() | t <- truths, candidateRepo (truthCandidate t) == r])) <> " entries)" | r <- missing]
      ++ [""]
  where
    skipped = [t | t <- truths, candidateRepo (truthCandidate t) `elem` missing]

report :: Extractor -> Options -> IO ExitCode
report extractor options = do
  reports <- if optionHistory options then mapM (fmap fst . replayRepository extractor options False) (optionRepositories options) else pure []
  truths <- readTruths (optionTruth options)
  let missing = missingRepositories options truths
  forM_ missing $ \r -> hPutStrLn stderr ("WARNING: the truth names repository " ++ T.unpack r ++ ", which was not passed; its entries are not scored")
  judgedFull <- judgeTruths extractor options truths
  let judged = [(candidateKind c, rs) | (c, rs, _, _) <- judgedFull]
      unresolved = [(c, o, as) | (c, rs, _, as) <- judgedFull, Just o <- [lookup "node-passes" rs], o `notElem` [Correct, Rejected]]
      labels = [(candidateKind c, l) | (c, _, l, _) <- judgedFull, candidateKind c /= "negative"]
  let sweepRows = if optionSweep options then Just () else Nothing
  sweep <- maybe (pure Nothing) (const (Just <$> sweepTruths extractor options truths)) sweepRows
  let text =
        T.concat
          [ renderMissing (length truths) missing truths
          , renderReport reports
          , "\n"
          , renderTruthReport (length truths) judged
          , renderLabels "node-passes" labels
          , renderUnresolved "node-passes" unresolved
          , maybe "" (\rows -> "\n" <> renderSweep rows) sweep
          , if optionTimings options then "\n" <> renderTimings reports else ""
          ]
  maybe (TIO.putStr text) (\f -> TIO.writeFile f text) (optionOut options)
  pure ExitSuccess

readTruths :: FilePath -> IO [Truth]
readTruths path = do
  present <- doesFileExist path
  if not present
    then pure []
    else do
      bytes <- BS.readFile path
      case parseTruths bytes of
        Right ts -> pure ts
        Left err -> hPutStrLn stderr (path ++ ": " ++ err) >> pure []

-- Each commit a truth names, read once and handed to a function with the truths in it, whose answer is
-- forced and kept while the delta is dropped, because the deltas hold the commits' green trees and
-- all of them together do not fit in memory.
withTruthDeltas :: Trees -> Extractor -> Options -> [Truth] -> (Delta -> [Truth] -> IO a) -> IO [a]
withTruthDeltas trees extractor options truths act = fmap concat . forM (truthGroups truths) $ \(key, ts) -> withTruthDelta trees extractor options key ts act

-- The truths of each commit they name, the commits in the order of their repository and hash, the truths
-- of a commit in the order of the file.
truthGroups :: [Truth] -> [((Text, Text), [Truth])]
truthGroups truths = Map.toList (Map.fromListWith (flip (++)) [((candidateRepo (truthCandidate t), candidateCommit (truthCandidate t)), [t]) | t <- truths])

-- One commit a truth names, read and handed to a function with the truths of it, or nothing when it cannot be read.
withTruthDelta :: Trees -> Extractor -> Options -> (Text, Text) -> [Truth] -> (Delta -> [Truth] -> IO a) -> IO [a]
withTruthDelta trees extractor options (repo, hash) ts act =
  case lookup repo (optionRepositories options) of
    Nothing -> pure []
    Just path -> do
      let commit = CommitInfo hash Nothing ""
      parent <- parentOf path hash
      forRepository <- extractorFor extractor path
      when (optionCheckSkipping options && trees == ChangedTrees) (checkSkipping forRepository path commit {commitParent = parent})
      delta <- replayCommitTrees trees forRepository path commit {commitParent = parent}
      case delta of
        Right d -> (: []) <$> act d ts
        Left err -> do
          hPutStrLn stderr ("WARNING: " ++ T.unpack repo ++ " " ++ T.unpack hash ++ " cannot be read, so its " ++ show (length ts) ++ " truth entries are not scored: " ++ T.unpack err)
          pure []

-- | Checks that leaving out the files whose tree did not change gives the matcher the same answer as reading every tree: the
-- commit is read both ways and the node passes' matchings are compared as sets, and a difference is an error that names the
-- commit. It is for whoever runs the report with --check-skipping, since it reads each commit twice. ref:dec/memory-target
checkSkipping :: Extractor -> FilePath -> CommitInfo -> IO ()
checkSkipping extractor path commit = do
  skipped <- answerWith ChangedTrees
  whole <- answerWith WholeTrees
  case (skipped, whole) of
    (Just (a, ua, va), Just (b, _, _))
      | a == b -> pure ()
      | otherwise -> do
          -- What differs, by the units' places, so that a difference can be read and not only counted.
          let name us i = case drop i us of
                (u : _) -> unitPath u ++ ":" ++ T.unpack (unitKind u) ++ ":" ++ T.unpack (unitName u) ++ "@" ++ show (fst (unitSpan u))
                [] -> "?" ++ show i
              (c1, e1, n1, a1, ed1, nm1) = a
              (c2, e2, n2, a2, ed2, nm2) = b
              describe label ps = mapM_ (\(o, n) -> hPutStrLn stderr ("  " ++ label ++ " " ++ name ua o ++ " -> " ++ name va n)) (take 12 ps)
              only xs ys = [x | x <- xs, x `notElem` ys]
          describe "continued only with files left out" (only c1 c2)
          describe "continued only reading every tree" (only c2 c1)
          hPutStrLn stderr ("  ended with files left out only " ++ show (map (name ua) (take 12 (only e1 e2))) ++ ", reading every tree only " ++ show (map (name ua) (take 12 (only e2 e1))))
          hPutStrLn stderr ("  new with files left out only " ++ show (map (name va) (take 12 (only n1 n2))) ++ ", reading every tree only " ++ show (map (name va) (take 12 (only n2 n1))))
          hPutStrLn stderr ("  ambiguous differ: " ++ show (length (only a1 a2), length (only a2 a1)) ++ ", edges " ++ show (length (only ed1 ed2), length (only ed2 ed1)) ++ ", names " ++ show (length (only nm1 nm2), length (only nm2 nm1)))
          ioError (userError ("skipping unchanged files changed the matching of " ++ T.unpack (commitHash commit)))
    _ -> pure ()
  where
    answerWith trees = do
      delta <- replayCommitTrees trees extractor path commit
      case (delta, lookup "node-passes" matchers) of
        (Right d, Just matcher) -> do
          let m = matcher d
              sorted = (sort (matchContinued m), sort (matchEnded m), sort (matchNew m), sort [(o, sort ns) | (o, ns) <- matchAmbiguous m], sort (matchEdges m), sort (matchNames m))
          _ <- evaluate (length (show sorted))
          hPutStrLn stderr (T.unpack (commitHash commit) ++ " " ++ show trees ++ ": " ++ show (length (deltaUnchanged d)) ++ " files left out, " ++ show (length (matchContinued m)) ++ " units continued")
          pure (Just (sorted, deltaOld d, deltaNew d))
        _ -> pure Nothing

parentOf :: FilePath -> Text -> IO (Maybe Text)
parentOf path hash = do
  found <- commitsIn path (hash <> "^!") 1
  pure $ case found of
    Right (c : _) -> commitParent c
    _ -> Nothing

-- What the matchers made of one truth: the outcome of each matcher, the refactor label and the names the
-- old unit continued as. It is what a worker sends back for each truth of a commit.
type Judged = ([(Text, Outcome)], Maybe Text, [Text])

-- | Judges every truth. Each commit is judged in a process of its own, a hidden @worker@ command of this
-- executable that is given the commit and the options and writes back what it judged, so that nothing a
-- commit held, whatever the heap kept of it, is carried to the next; the answers are put together in the
-- order of the commits, so the report is the same as when they are all judged in this process, which
-- 'optionInProcess' does. A worker that fails is an error. ref:dec/memory-target
judgeTruths :: Extractor -> Options -> [Truth] -> IO [(Candidate, [(Text, Outcome)], Maybe Text, [Text])]
judgeTruths extractor options truths
  | optionInProcess options = fmap concat . withTruthDeltas ChangedTrees extractor options truths $ \d ts -> do
      rows <- judgeDelta options d ts
      pure [(truthCandidate t, rs, l, as) | (t, (rs, l, as)) <- zip ts rows]
  | otherwise = fmap concat . forM (truthGroups truths) $ \(key@(repo, hash), ts) ->
      case lookup repo (optionRepositories options) of
        Nothing -> pure []
        Just _ -> do
          rows <- runWorker options key
          unless (null rows || length rows == length ts) $
            ioError (userError ("the worker for " ++ T.unpack repo ++ " " ++ T.unpack hash ++ " answered for " ++ show (length rows) ++ " of " ++ show (length ts) ++ " truths"))
          pure [(truthCandidate t, rs, l, as) | (t, (rs, l, as)) <- zip ts rows]

-- Runs the worker for one commit and reads its answer, one entry for each truth of the commit, or none when
-- the commit cannot be read.
runWorker :: Options -> (Text, Text) -> IO [Judged]
runWorker options (repo, hash) = do
  executable <- getExecutablePath
  -- The cache is filled by a process of its own that is left when it is done, so that the tables the grammars build as they
  -- parse, hundreds of megabytes of them for a commit of many languages, are not in the process that judges the commit, which
  -- then reads everything as a warm cache gives it. ref:dec/memory-target
  when (optionCache options /= Nothing) $ do
    (prepared, _) <- readProcessStdout (setStdin nullStream (proc executable (workerArguments options (repo, hash) ++ ["--prepare"])))
    case prepared of
      ExitSuccess -> pure ()
      ExitFailure n -> ioError (userError ("the preparation for " ++ T.unpack repo ++ " " ++ T.unpack hash ++ " failed with exit code " ++ show n))
  (code, out) <- readProcessStdout (setStdin nullStream (proc executable (workerArguments options (repo, hash))))
  case code of
    ExitSuccess -> case reads (TL.unpack (TLE.decodeUtf8 out)) of
      [(rows, rest)] | all isSpace rest -> pure rows
      _ -> ioError (userError ("the worker for " ++ T.unpack repo ++ " " ++ T.unpack hash ++ " wrote an answer that cannot be read"))
    ExitFailure n -> ioError (userError ("the worker for " ++ T.unpack repo ++ " " ++ T.unpack hash ++ " failed with exit code " ++ show n))

-- The command line of the worker of a commit: the options that decide what is read, the repositories as they
-- were resolved, and the commit.
workerArguments :: Options -> (Text, Text) -> [String]
workerArguments options (repo, hash) =
  ["worker", "--commit", T.unpack repo ++ "=" ++ T.unpack hash, "--truth", optionTruth options, "--project", optionProject options]
    ++ concat [["--repo", T.unpack name ++ "=" ++ path] | (name, path) <- optionRepositories options]
    ++ concat [["--cache", c] | Just c <- [optionCache options]]
    ++ ["--languages", languagesArgument (optionLanguages options)]
    ++ ["--timings" | optionTimings options]

languagesArgument :: Languages -> String
languagesArgument languages = case languages of
  AllLanguages -> "all"
  ConfiguredLanguages -> "configured"
  OnlyLanguages names -> T.unpack (T.intercalate "," names)

-- | The hidden command a worker runs: judges the truths of one commit and writes the answer, one entry for
-- each truth in the order of the file, as the text 'runWorker' reads. ref:dec/memory-target
workerCommand :: Extractor -> Options -> IO ExitCode
workerCommand extractor options = case optionCommit options of
  Nothing -> hPutStrLn stderr "worker: --commit REPO=HASH is required" >> pure (ExitFailure 2)
  Just key | optionPrepare options -> do
    present <- prepareCommit extractor options key
    pure (if present then ExitSuccess else ExitFailure 1)
  Just key -> do
    truths <- readTruths (optionTruth options)
    let ts = concat [group | (k, group) <- truthGroups truths, k == key]
    answers <- withTruthDelta ChangedTrees extractor options key ts (judgeDelta options)
    BS.putStr (TE.encodeUtf8 (T.pack (show (concat answers) ++ "\n")))
    when (optionTimings options) (reportMemory (snd key))
    pure ExitSuccess

-- A string with every character evaluated.
force' :: String -> String
force' s = foldr seq s s

-- Fills the cache with the units and trees of the files of one commit a truth names, and holds none of them. A commit that
-- cannot be read is for the worker that judges it to say.
prepareCommit :: Extractor -> Options -> (Text, Text) -> IO Bool
prepareCommit extractor options (repo, hash) = case lookup repo (optionRepositories options) of
  Nothing -> pure True
  Just path -> do
    parent <- parentOf path hash
    forRepository <- extractorFor extractor path
    delta <- replayCommitTrees PrepareTrees forRepository path (CommitInfo hash Nothing "") {commitParent = parent}
    case delta of
      Right d -> evaluate (length (deltaChanges d)) >> pure True
      Left _ -> pure True

-- Says on standard error what the commit cost in memory: the heap the run reached and the most it held live, as
-- the runtime counts them, and the process's resident size as the system reports it just before it exits. It is
-- for whoever reads the log and is never part of the report. ref:dec/memory-target
reportMemory :: Text -> IO ()
reportMemory hash = do
  enabled <- getRTSStatsEnabled
  stats <- if enabled then Just <$> getRTSStats else pure Nothing
  pid <- getCurrentPid
  resident <- try (readProcess (proc "ps" ["-o", "rss=", "-p", show pid])) :: IO (Either SomeException (ExitCode, BL.ByteString, BL.ByteString))
  let megabytes b = show (b `div` 1048576) ++ " MB"
      kilobytes = case resident of
        Right (ExitSuccess, out, _) -> case reads (BL8.unpack out) of
          [(k, _)] -> megabytes (k * 1024 :: Integer)
          _ -> "unknown"
        _ -> "unknown"
  hPutStrLn stderr $ T.unpack hash ++ " peak heap " ++ maybe "unknown" (megabytes . toInteger . max_mem_in_use_bytes) stats ++ ", most live " ++ maybe "unknown" (megabytes . toInteger . max_live_bytes) stats ++ " (large objects " ++ maybe "unknown" (megabytes . toInteger . max_large_objects_bytes) stats ++ ", compacted " ++ maybe "unknown" (megabytes . toInteger . max_compact_bytes) stats ++ ", slop " ++ maybe "unknown" (megabytes . toInteger . max_slop_bytes) stats ++ "), resident at exit " ++ kilobytes

judgeDelta :: Options -> Delta -> [Truth] -> IO [Judged]
judgeDelta options d ts = do
  -- What the commit's trees come to is said first and held as text, since a figure still to be computed would hold the
  -- delta, and its trees, until it was printed.
  treeLine <- evaluate (force' (show (length (deltaUnchanged d)) ++ " files of the same tree on both sides left out (" ++ show (sum [length (unchangedRows u) | (_, u) <- deltaUnchanged d]) ++ " units), " ++ show (length (deltaOldTrees d) + length (deltaNewTrees d)) ++ " trees held, " ++ show (sum [pieceSize t | (_, t) <- deltaOldTrees d]) ++ " old and " ++ show (sum [pieceSize t | (_, t) <- deltaNewTrees d]) ++ " new nodes"))
  -- The units and the hash are taken out of the delta first, the matcher on the trees runs before the
  -- others, which read only units, and nothing else holds the delta's trees, so that they are garbage
  -- as soon as that matcher has run and the commit never holds them beside the forests built from
  -- them. ref:dec/parser-memory
  olds <- evaluate (deltaOld d)
  news <- evaluate (deltaNew d)
  hash <- evaluate (commitHash (deltaCommit d))
  slim <- evaluate d {deltaOldTrees = [], deltaNewTrees = []}
  green <- case lookup "node-passes" matchers of
    Just matcher -> do
      let m = matcher d
      _ <- evaluate (length (matchContinued m) + length (matchEnded m) + length (matchNew m) + length (matchAmbiguous m) + length (matchEdges m) + length (matchNames m))
      pure m
    Nothing -> pure (emptyMatching (length olds) (length news))
  let matchings = [(name, if name == "node-passes" then green else matcher slim) | (name, matcher) <- matchers]
      rows = [([(name, judge m olds news t) | (name, m) <- matchings], lookup "node-passes" matchings >>= \m -> refactorLabel m olds news t, maybe [] (\m -> continuedAs m olds news t) (lookup "node-passes" matchings)) | t <- ts]
  start <- getMonotonicTime
  _ <- evaluate (length (show [(map snd rs, l, as) | (rs, l, as) <- rows]))
  end <- getMonotonicTime
  when (optionTimings options) $
    hPutStrLn stderr (T.unpack hash ++ " old units " ++ show (length olds) ++ " new units " ++ show (length news) ++ " matched in " ++ show (end - start) ++ " s; " ++ treeLine)
  pure rows

sweepTruths :: Extractor -> Options -> [Truth] -> IO [(Text, [((Double, Double), Tally)])]
sweepTruths extractor options truths = do
  let epsilon = thresholdMargin defaultThresholds
      probePoints = [(fromIntegral k / 100, epsilon) | k <- [30, 35 .. 90 :: Int]]
      -- The node passes build their trees once per commit and run each point on them; the biggest
      -- commits take minutes a point, so the grid is five points: T of 0.3, 0.5, 0.7 and 0.9, and a wide
      -- epsilon of 0.2 at the default T.
      passPoints = [(t, epsilon) | t <- [0.3, 0.5, 0.7, 0.9]] ++ [(0.5, 0.2)]
  perDelta <- withTruthDeltas WholeTrees extractor options truths $ \d ts -> do
    let probe = [[judge (similarity (Thresholds t e) (deltaOld d) (deltaNew d)) (deltaOld d) (deltaNew d) x | x <- ts] | (t, e) <- probePoints]
        passes = [[judge m (deltaOld d) (deltaNew d) x | x <- ts] | m <- greenMatchersAt passPoints False (deltaOldTrees d) (deltaNewTrees d) (deltaUnchanged d) (deltaOld d) (deltaNew d)]
    _ <- evaluate (length (show (probe, passes)))
    pure (probe, passes)
  pure
    [ ("similarity-probe", [(point, tally (concat [probe !! i | (probe, _) <- perDelta])) | (i, point) <- zip [0 ..] probePoints])
    , ("node-passes", [(point, tally (concat [passes !! i | (_, passes) <- perDelta])) | (i, point) <- zip [0 ..] passPoints])
    ]

-- | For each truth entry, what the matcher derived about its old unit: where it continues, what it is
-- ambiguous between, the edges from it, and the best scores of the candidates it was weighed against.
-- It is how a miss is traced to its cause. ref:dec/replay-tuning
explainCommand :: Extractor -> Options -> IO ExitCode
explainCommand extractor options = do
  truths <- readTruths (optionTruth options)
  blocks <- withTruthDeltas WholeTrees extractor options truths $ \d ts -> do
    let olds = deltaOld d
        news = deltaNew d
        result = greenResultAt (thresholdSimilarity defaultThresholds) (thresholdMargin defaultThresholds) (deltaOldTrees d) (deltaNewTrees d) olds news
        describe side units i = let u = units !! i in T.pack (show i) <> ":" <> unitName u <> "@" <> T.pack (unitPath u) <> ":" <> T.pack (show (fst (unitSpan u))) <> "(" <> side <> ")"
        old i = describe "old" olds i
        new i = describe "new" news i
        entry t =
          let c = truthCandidate t
              located r units = listToMaybe [i | (i, u) <- zip [0 ..] units, unitPath u == refPath r, unitKind u == refKind r, unitName u == refName r]
           in case (located (candidateOld c) olds, located (candidateNew c) news) of
                (Just o, Just n) ->
                  T.unlines $
                    [ "== " <> candidateKind c <> " " <> candidateRepo c <> " " <> T.take 10 (candidateCommit c) <> " " <> old o <> " -> " <> new n ]
                      ++ ["  continued to " <> new b | (a, b) <- resContinued result, a == o]
                      ++ ["  decider " <> T.pack (show how) | ((a, _), how) <- Map.toList (resDeciders result), a == o]
                      ++ ["  ambiguous " <> T.intercalate ", " (map new bs) | (a, bs) <- resAmbiguous result, a == o]
                      ++ ["  edge " <> namedName e <> " -> " <> new (namedTo e) | e <- resEdges result, namedFrom e == o]
                      ++ ["  continued from " <> old a | (a, b) <- resContinued result, b == n]
                      ++ ["  ended" | o `elem` resEnded result]
                      ++ ["  target is new" | n `elem` resNew result]
                      ++ ["  score " <> new b <> " " <> T.pack (show s) | ((a, b), s) <- take 12 (sortOn (negate . snd) [(k, v) | (k@(a', _), v) <- Map.toList (resScores result), a' == o, let a = a']), a == o]
                      ++ ["  score to target " <> T.pack (show s) | ((a, b), s) <- Map.toList (resScores result), a == o, b == n]
                _ -> "== " <> candidateKind c <> " unlocated\n"
    let paths = nub (map unitPath olds ++ map unitPath news)
        greens = map fst (deltaOldTrees d) ++ map fst (deltaNewTrees d)
        header = "old trees (nodes): " <> T.pack (show [(p, pieceSize r) | (p, r) <- deltaOldTrees d]) <> " new trees (nodes): " <> T.pack (show [(p, pieceSize r) | (p, r) <- deltaNewTrees d]) <> "\nfiles read from their green trees: " <> T.pack (show (length [p | p <- paths, p `elem` greens])) <> " of " <> T.pack (show (length paths)) <> "; read from text: " <> T.intercalate ", " (map T.pack [p | p <- paths, p `notElem` greens]) <> "\n"
        text = header <> T.concat (map entry ts)
    _ <- evaluate (T.length text)
    pure text
  TIO.putStr (T.concat blocks)
  pure ExitSuccess

-- | What the replay extracts at the head of each repository: for every language, how many of its files
-- were tried (the first N by path), how many parsed, how many units they gave and of which kinds. It
-- is how a language's extraction is checked on real code before its history is replayed.
unitsCommand :: Extractor -> Options -> IO ExitCode
unitsCommand extractor0 options = do
  rows <- forM (optionRepositories options) $ \(name, path) -> do
    present <- doesDirectoryExist path
    if not present
      then pure [name <> ": repository not found"]
      else do
        extractor <- extractorFor extractor0 path
        listed <- runGit path ["ls-tree", "-r", "HEAD"]
        case listed of
          Left _ -> pure [name <> ": cannot list HEAD"]
          Right out -> do
            let files = [(file, blob) | l <- T.lines out, (meta, tabbed) <- [T.breakOn "\t" l], [_, "blob", blob] <- [T.words meta], let file = T.unpack (T.drop 1 tabbed), supportedPath extractor file]
                byLanguage = Map.fromListWith (flip (++)) [(lang, [f]) | f@(p, _) <- files, Just (lang, _) <- [profileForPath (configLanguages (extractorConfig extractor)) p]]
            forM (Map.toList byLanguage) $ \(lang, fs) -> do
              let tried = take (optionSample options) fs
              results <- forM tried $ \(p, blob) -> do
                source <- blobText path blob
                extractUnitsLazy extractor p blob source
              let parsed = [us | Right us <- results]
                  failures = [e | Left e <- results]
                  kinds = Map.toList (Map.fromListWith (+) [(unitKind u, 1 :: Int) | us <- parsed, u <- us])
                  count = T.pack . show . length
              pure (T.intercalate " " [name, lang <> ":", count fs, "files,", count tried, "tried,", count parsed, "parsed,", T.pack (show (sum (map length parsed))), "units", T.pack (show kinds), maybe "" (\f -> "; first failure: " <> T.take 160 f) (listToMaybe failures)])
  let text = T.unlines (concat rows)
  maybe (TIO.putStr text) (\f -> TIO.writeFile f text) (optionOut options)
  pure ExitSuccess

mine :: Extractor -> Options -> IO ExitCode
mine extractor options = do
  results <- mapM (replayRepository extractor options True) (optionRepositories options)
  let candidates = concatMap snd results
      chosen = selectCandidates (optionPerKind options) candidates
      counts = countByKind candidates
      kept = countByKind chosen
  createDirectoryIfMissing True (takeDirectory (optionCandidates options))
  BS.writeFile (optionCandidates options) (renderCandidates chosen)
  TIO.putStr . T.unlines $
    "candidates mined (written, of found), by repository and kind"
      : [ "  " <> repo <> " " <> kind <> " " <> T.pack (show (Map.findWithDefault 0 key kept)) <> " of " <> T.pack (show n)
        | (key@(repo, kind), n) <- Map.toList counts
        ]
  pure ExitSuccess

promoteCommand :: Options -> IO ExitCode
promoteCommand options = do
  bytes <- BS.readFile (optionCandidates options)
  existing <- readTruths (optionTruth options)
  case parseCandidates bytes of
    Left err -> hPutStrLn stderr err >> pure (ExitFailure 1)
    Right candidates -> do
      let fresh = promote "harness-author" (optionPromote options) candidates
          known = map (candidateId . truthCandidate) existing
          added = [t | t <- fresh, candidateId (truthCandidate t) `notElem` known]
          missing = [cid | (cid, _) <- optionPromote options, cid `notElem` map (candidateId . truthCandidate) fresh]
      forM_ missing $ \cid -> TIO.hPutStrLn stderr ("no candidate " <> cid)
      when (null missing) $ BS.writeFile (optionTruth options) (renderTruths (sortOn (candidateId . truthCandidate) (existing ++ added)))
      pure (if null missing then ExitSuccess else ExitFailure 1)
