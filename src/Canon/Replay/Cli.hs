-- | The commands of the replay executable: report, mine, and promote. They live in the library so
-- that the executable is a shim and the commands can be tested on a synthetic repository, and
-- the executable is separate so that the replay stays out of the default test run.
-- ref:DEC-replay-tuning
module Canon.Replay.Cli
  ( runReplay
  , Options (..)
  , parseOptions
  , defaultRepositories
  ) where

import Canon.Match.Replay (greenMatcherAt, greenMatchersAt)
import Canon.Replay
import Canon.Replay.Corpus
import Canon.Replay.Extract
import Canon.Replay.Git
import Canon.Replay.Match
import Canon.Replay.Report
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sortOn)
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
  , optionSeconds :: Int
  , optionCandidates :: FilePath
  , optionTruth :: FilePath
  , optionPerKind :: Int
  , optionTimings :: Bool
  , optionSweep :: Bool
  , optionHistory :: Bool
  , optionOut :: Maybe FilePath
  , optionPromote :: [(Text, Text)]
  }

-- | The repositories the harness knows by name, read-only, the ones canon's 0.3 matcher is tuned on.
defaultRepositories :: [(Text, FilePath)]
defaultRepositories =
  [ ("canon", "/Users/mattlaine/para/projects/canon")
  , ("lawspec", "/Users/mattlaine/para/projects/lawspec")
  , ("ricestax", "/Users/mattlaine/para/projects/ricestax")
  ]

defaultOptions :: String -> Options
defaultOptions command =
  Options command [] "HEAD" 300 "." (Just (".canon-cache")) 120 "test/replay/candidates.yaml" "test/replay/truth.yaml" 40 False False False Nothing []

-- | Reads the command and its flags, or says what is wrong with them.
parseOptions :: [String] -> Either String Options
parseOptions args = case args of
  (command : rest) | command `elem` ["report", "mine", "promote"] -> go (defaultOptions command) rest
  _ -> Left "usage: canon-replay (report|mine|promote) [--repo NAME=PATH]... [--range REV] [--limit N] [--project DIR] [--cache DIR] [--seconds N] [--candidates FILE] [--truth FILE] [--per-kind N] [--timings] [--history] [--sweep] [--out FILE] [ID=NOTE]..."
  where
    go o [] = Right o {optionRepositories = if null (optionRepositories o) then defaultRepositories else optionRepositories o}
    go o (flag : rest) = case (flag, rest) of
      ("--repo", v : more) -> case break (== '=') v of
        (name, '=' : path) | not (null name) -> go o {optionRepositories = optionRepositories o ++ [(T.pack name, path)]} more
        _ -> Left "--repo takes NAME=PATH"
      ("--range", v : more) -> go o {optionRange = T.pack v} more
      ("--limit", v : more) -> number v >>= \n -> go o {optionLimit = n} more
      ("--project", v : more) -> go o {optionProject = v} more
      ("--cache", v : more) -> go o {optionCache = Just v} more
      ("--seconds", v : more) -> number v >>= \n -> go o {optionSeconds = n} more
      ("--candidates", v : more) -> go o {optionCandidates = v} more
      ("--truth", v : more) -> go o {optionTruth = v} more
      ("--per-kind", v : more) -> number v >>= \n -> go o {optionPerKind = n} more
      ("--timings", _) -> go o {optionTimings = True} rest
      ("--sweep", _) -> go o {optionSweep = True} rest
      ("--history", _) -> go o {optionHistory = True} rest
      ("--out", v : more) -> go o {optionOut = Just v} more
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
-- have as many units is left to the matcher. ref:DEC-replay-report-default
withIdenticalRenames :: DeltaMatcher -> DeltaMatcher
withIdenticalRenames matcher d
  | null paired = matcher d
  | otherwise =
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
        , deltaOldTrees = [t | t@(p, _) <- deltaOldTrees d, Set.notMember p droppedOldPaths]
        , deltaNewTrees = [t | t@(p, _) <- deltaNewTrees d, Set.notMember p droppedNewPaths]
        }
    m = matcher reduced

matchers :: [(Text, DeltaMatcher)]
matchers =
  [ ("path-kind-name", onUnits pathKindName)
  , ("exact-text", onUnits exactText)
  , ("similarity-probe", onUnits (similarity defaultThresholds))
  , ("node-passes", withIdenticalRenames (greenAt (thresholdSimilarity defaultThresholds) (thresholdMargin defaultThresholds)))
  ]

greenAt :: Double -> Double -> DeltaMatcher
greenAt t e d = greenMatcherAt t e (deltaOldTrees d) (deltaNewTrees d) (deltaOld d) (deltaNew d)

-- | Runs a command line and returns the exit code, writing the report to standard output.
runReplay :: [String] -> IO ExitCode
runReplay args = case parseOptions args of
  Left message -> hPutStrLn stderr message >> pure (ExitFailure 2)
  Right options -> do
    loaded <- loadExtractor (optionProject options) (optionCache options) (optionSeconds options)
    case loaded of
      Left err -> TIO.hPutStrLn stderr err >> pure (ExitFailure 1)
      Right extractor -> case optionCommand options of
        "report" -> report extractor options
        "mine" -> mine extractor options
        _ -> promoteCommand options

-- One pass over a repository: each commit's delta is classified by every matcher, and mined for
-- candidates when asked, and then dropped.
data Pass = Pass
  { passStats :: !(Map.Map Text Stats)
  , passFiles :: !Int
  , passFailed :: !Int
  , passCandidates :: ![Candidate]
  }

replayRepository :: Extractor -> Options -> Bool -> (Text, FilePath) -> IO (RepoReport, [Candidate])
replayRepository extractor options wantCandidates (name, path) = do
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

report :: Extractor -> Options -> IO ExitCode
report extractor options = do
  reports <- if optionHistory options then mapM (fmap fst . replayRepository extractor options False) (optionRepositories options) else pure []
  truths <- readTruths (optionTruth options)
  judgedFull <- judgeTruths extractor options truths
  let judged = [(candidateKind c, rs) | (c, rs, _, _) <- judgedFull]
      unresolved = [(c, o, as) | (c, rs, _, as) <- judgedFull, Just o <- [lookup "node-passes" rs], o `notElem` [Correct, Rejected]]
      labels = [(candidateKind c, l) | (c, _, l, _) <- judgedFull, candidateKind c /= "negative"]
  let sweepRows = if optionSweep options then Just () else Nothing
  sweep <- maybe (pure Nothing) (const (Just <$> sweepTruths extractor options truths)) sweepRows
  let text =
        T.concat
          [ renderReport reports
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
withTruthDeltas :: Extractor -> Options -> [Truth] -> (Delta -> [Truth] -> IO a) -> IO [a]
withTruthDeltas extractor options truths act = fmap concat . forM (Map.toList grouped) $ \((repo, hash), ts) ->
  case lookup repo (optionRepositories options) of
    Nothing -> pure []
    Just path -> do
      let commit = CommitInfo hash Nothing ""
      parent <- parentOf path hash
      delta <- replayCommitWith True extractor path commit {commitParent = parent}
      case delta of
        Right d -> (: []) <$> act d ts
        Left _ -> pure []
  where
    grouped = Map.fromListWith (flip (++)) [((candidateRepo (truthCandidate t), candidateCommit (truthCandidate t)), [t]) | t <- truths]

parentOf :: FilePath -> Text -> IO (Maybe Text)
parentOf path hash = do
  found <- commitsIn path (hash <> "^!") 1
  pure $ case found of
    Right (c : _) -> commitParent c
    _ -> Nothing

judgeTruths :: Extractor -> Options -> [Truth] -> IO [(Candidate, [(Text, Outcome)], Maybe Text, [Text])]
judgeTruths extractor options truths = fmap concat . withTruthDeltas extractor options truths $ \d ts -> do
  -- The units and the hash are taken out of the delta first, and only the matchers hold the delta
  -- after that, so that its trees are garbage as soon as the last matcher has run. ref:DEC-parser-memory
  let olds = deltaOld d
      news = deltaNew d
      hash = commitHash (deltaCommit d)
      matchings = [(name, matcher d) | (name, matcher) <- matchers]
      rows = [(truthCandidate t, [(name, judge m olds news t) | (name, m) <- matchings], lookup "node-passes" matchings >>= \m -> refactorLabel m olds news t, maybe [] (\m -> continuedAs m olds news t) (lookup "node-passes" matchings)) | t <- ts]
  start <- getMonotonicTime
  _ <- evaluate (length (show [(map snd rs, l, as) | (_, rs, l, as) <- rows]))
  end <- getMonotonicTime
  when (optionTimings options) $
    hPutStrLn stderr (T.unpack hash ++ " old units " ++ show (length olds) ++ " new units " ++ show (length news) ++ " matched in " ++ show (end - start) ++ " s")
  pure rows

sweepTruths :: Extractor -> Options -> [Truth] -> IO [(Text, [((Double, Double), Tally)])]
sweepTruths extractor options truths = do
  let epsilon = thresholdMargin defaultThresholds
      probePoints = [(fromIntegral k / 100, epsilon) | k <- [30, 35 .. 90 :: Int]]
      -- The node passes build their trees once per commit and run each point on them; the biggest
      -- commits take minutes a point, so the grid is five points: T of 0.3, 0.5, 0.7 and 0.9, and a wide
      -- epsilon of 0.2 at the default T.
      passPoints = [(t, epsilon) | t <- [0.3, 0.5, 0.7, 0.9]] ++ [(0.5, 0.2)]
  perDelta <- withTruthDeltas extractor options truths $ \d ts -> do
    let probe = [[judge (similarity (Thresholds t e) (deltaOld d) (deltaNew d)) (deltaOld d) (deltaNew d) x | x <- ts] | (t, e) <- probePoints]
        passes = [[judge m (deltaOld d) (deltaNew d) x | x <- ts] | m <- greenMatchersAt passPoints (deltaOldTrees d) (deltaNewTrees d) (deltaOld d) (deltaNew d)]
    _ <- evaluate (length (show (probe, passes)))
    pure (probe, passes)
  pure
    [ ("similarity-probe", [(point, tally (concat [probe !! i | (probe, _) <- perDelta])) | (i, point) <- zip [0 ..] probePoints])
    , ("node-passes", [(point, tally (concat [passes !! i | (_, passes) <- perDelta])) | (i, point) <- zip [0 ..] passPoints])
    ]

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
