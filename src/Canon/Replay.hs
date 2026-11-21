-- | Replaying a repository's history turns each commit into the pair of unit lists a matcher is
-- given: the units of the files the commit changed, before and after. That pair is the matcher's
-- real input, so tuning it on anything else would tune it for a situation that never occurs.
-- ref:DEC-replay-tuning
module Canon.Replay
  ( Delta (..)
  , replayCommit
  , replayCommitWith
  , replayCommits
  , replayCommitsWith
  ) where

import Canon.Match.Tree (Raw)
import Canon.Replay.Extract
import Canon.Replay.Git
import Canon.Replay.Match (Unit)
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import Data.Either (partitionEithers)
import Data.Text (Text)

-- | One commit as a matcher sees it: the commit, the files it changed, the units of those files
-- before and after, and the files that could not be read, which are counted rather than hidden.
data Delta = Delta
  { deltaCommit :: CommitInfo
  , deltaChanges :: [Change]
  , deltaOld :: [Unit]
  , deltaNew :: [Unit]
  , deltaFailed :: [(FilePath, Text)]
  , deltaOldTrees :: [(FilePath, Raw)]
  , deltaNewTrees :: [(FilePath, Raw)]
  }

-- | The delta of one commit of a repository, read through git alone. Only files a profile reads
-- are extracted, each side from the blob git names, in parallel up to the cores available.
replayCommit :: Extractor -> FilePath -> CommitInfo -> IO (Either Text Delta)
replayCommit = replayCommitWith False

-- | The same, with the matcher's green trees of the files when asked, which parse every file again
-- unless the cache holds them.
replayCommitWith :: Bool -> Extractor -> FilePath -> CommitInfo -> IO (Either Text Delta)
replayCommitWith withTrees extractor repository commit = do
  changed <- changesOf repository commit
  case changed of
    Left err -> pure (Left err)
    Right changes -> do
      slots <- getNumCapabilities >>= newQSem
      let jobs =
            [ (changeOldPath c, blob, False) | c <- changes, changeStatus c `elem` ("MRD" :: String), supportedPath extractor (changeOldPath c), Just blob <- [changeOldBlob c]
            ]
              ++ [ (changeNewPath c, blob, True) | c <- changes, changeStatus c `elem` ("MRAC" :: String), supportedPath extractor (changeNewPath c), Just blob <- [changeNewBlob c]
                 ]
      full <- mapConcurrently (run slots) jobs
      let results = [(p, s, u) | (p, s, u, _) <- full]
          treeResults = [(p, s, t) | (p, s, _, t) <- full]
          failed = [(p, e) | (p, _, Left e) <- results]
          pick side = concat [us | (_, s, Right us) <- results, s == side]
          trees side = [(p, t) | (p, s, Just t) <- treeResults, s == side]
      pure (Right (Delta commit changes (pick False) (pick True) failed (trees False) (trees True)))
  where
    run :: QSem -> (FilePath, Text, Bool) -> IO (FilePath, Bool, Either Text [Unit], Maybe Raw)
    run slots (path, blob, side) = bracket_ (waitQSem slots) (signalQSem slots) $ do
      text <- blobText repository blob
      units <- either (pure . Left) (extractUnits extractor path blob) text
      tree <- case text of
        Right source | withTrees, Right _ <- units -> extractTree extractor path blob source
        _ -> pure Nothing
      pure (path, side, units, tree)

-- | Replays commits in order, handing each delta to a function and keeping only what it returns,
-- so a long history never sits in memory at once. A commit git cannot read is reported with its
-- hash and skipped.
replayCommits :: Extractor -> FilePath -> [CommitInfo] -> (Delta -> IO a) -> IO ([Text], [a])
replayCommits = replayCommitsWith False

-- | The same, with green trees in each delta when asked.
replayCommitsWith :: Bool -> Extractor -> FilePath -> [CommitInfo] -> (Delta -> IO a) -> IO ([Text], [a])
replayCommitsWith withTrees extractor repository commits handle = do
  results <- mapM one commits
  pure (partitionEithers results)
  where
    one commit = do
      delta <- replayCommitWith withTrees extractor repository commit
      case delta of
        Left err -> pure (Left (commitHash commit <> ": " <> err))
        Right d -> Right <$> handle d
