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

import Canon.Match.Replay (matcherAt)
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
  Options command [] "HEAD" 300 "." (Just (".canon-cache")) 120 "test/replay/candidates.yaml" "test/replay/truth.yaml" 40 False False Nothing []

-- | Reads the command and its flags, or says what is wrong with them.
parseOptions :: [String] -> Either String Options
parseOptions args = case args of
  (command : rest) | command `elem` ["report", "mine", "promote"] -> go (defaultOptions command) rest
  _ -> Left "usage: canon-replay (report|mine|promote) [--repo NAME=PATH]... [--range REV] [--limit N] [--project DIR] [--cache DIR] [--seconds N] [--candidates FILE] [--truth FILE] [--per-kind N] [--timings] [--sweep] [--out FILE] [ID=NOTE]..."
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
      ("--out", v : more) -> go o {optionOut = Just v} more
      (assignment, _)
        | optionCommand o == "promote", (cid, '=' : note) <- break (== '=') assignment -> go o {optionPromote = optionPromote o ++ [(T.pack cid, T.pack note)]} rest
      _ -> Left ("unrecognised argument " ++ flag)
    number v = case reads v of
      [(n, "")] -> Right n
      _ -> Left ("not a number: " ++ v)

matchers :: [(Text, Matcher)]
matchers =
  [ ("path-kind-name", pathKindName)
  , ("exact-text", exactText)
  , ("similarity-probe", similarity defaultThresholds)
  , ("node-passes", matcherAt (thresholdSimilarity defaultThresholds) (thresholdMargin defaultThresholds))
  ]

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
          (skipped, _) <- replayCommits extractor path cs $ \delta -> do
            timed <- forM matchers $ \(mname, matcher) -> do
              start <- getMonotonicTime
              let m = matcher (deltaOld delta) (deltaNew delta)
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
  reports <- mapM (fmap fst . replayRepository extractor options False) (optionRepositories options)
  truths <- readTruths (optionTruth options)
  judged <- judgeTruths extractor options truths
  unresolved <- unresolvedTruths extractor options truths
  let sweepRows = if optionSweep options then Just () else Nothing
  sweep <- maybe (pure Nothing) (const (Just <$> sweepTruths extractor options truths)) sweepRows
  let text =
        T.concat
          [ renderReport reports
          , "\n"
          , renderTruthReport (length truths) judged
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

-- The delta of each commit a truth names, read once, with the truths in it.
truthDeltas :: Extractor -> Options -> [Truth] -> IO [(Delta, [Truth])]
truthDeltas extractor options truths = fmap concat . forM (Map.toList grouped) $ \((repo, hash), ts) ->
  case lookup repo (optionRepositories options) of
    Nothing -> pure []
    Just path -> do
      let commit = CommitInfo hash Nothing ""
      parent <- parentOf path hash
      delta <- replayCommit extractor path commit {commitParent = parent}
      pure [(d, ts) | Right d <- [delta]]
  where
    grouped = Map.fromListWith (flip (++)) [((candidateRepo (truthCandidate t), candidateCommit (truthCandidate t)), [t]) | t <- truths]

parentOf :: FilePath -> Text -> IO (Maybe Text)
parentOf path hash = do
  found <- commitsIn path (hash <> "^!") 1
  pure $ case found of
    Right (c : _) -> commitParent c
    _ -> Nothing

-- A truth's kind as the report groups it: a negative one, two units that must stay apart, is grouped
-- apart from the refactors so that it counts against precision and not towards recall.
kindLabel :: Candidate -> Text
kindLabel c = if candidateRelation c == "distinct" then "distinct/" <> candidateKind c else candidateKind c

judgeTruths :: Extractor -> Options -> [Truth] -> IO [(Text, [(Text, Outcome)])]
judgeTruths extractor options truths = do
  deltas <- truthDeltas extractor options truths
  pure
    [ (kindLabel (truthCandidate t), [(name, judge (matcher (deltaOld d) (deltaNew d)) (deltaOld d) (deltaNew d) t) | (name, matcher) <- matchers])
    | (d, ts) <- deltas
    , t <- ts
    ]

-- The truths a matcher did not get right, with what it did instead, so a report says what is missed
-- and not only how many.
unresolvedTruths :: Extractor -> Options -> [Truth] -> IO [(Candidate, Outcome)]
unresolvedTruths extractor options truths = do
  deltas <- truthDeltas extractor options truths
  pure
    [ (c, o)
    | (d, ts) <- deltas
    , t <- ts
    , let c = truthCandidate t
    , let o = judge (matcherAt 0.5 0.05 (deltaOld d) (deltaNew d)) (deltaOld d) (deltaNew d) t
    , o `notElem` [Correct, Kept]
    ]

sweepTruths :: Extractor -> Options -> [Truth] -> IO [(Text, [((Double, Double), Tally)])]
sweepTruths extractor options truths = do
  deltas <- truthDeltas extractor options truths
  let family name ts es make =
        ( name
        , [ ((t, e), tally [judge (make t e (deltaOld d) (deltaNew d)) (deltaOld d) (deltaNew d) x | (d, xs) <- deltas, x <- xs])
          | t <- ts
          , e <- es
          ]
        )
  -- The node passes cost seconds per commit, so their grid is coarser than the probe's.
  pure
    [ family "similarity-probe" [0.3, 0.4, 0.5, 0.6, 0.7, 0.8] [0, 0.05, 0.1, 0.2] (\t e -> similarity (Thresholds t e))
    , family "node-passes" [0.3, 0.5, 0.7] [0, 0.05, 0.2] matcherAt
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
