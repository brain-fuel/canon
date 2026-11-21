-- | Replaying a repository's history turns each commit into the pair of unit lists a matcher is
-- given: the units of the files the commit changed, before and after. That pair is the matcher's
-- real input, so tuning it on anything else would tune it for a situation that never occurs.
-- ref:DEC-replay-tuning
module Canon.Replay
  ( Delta (..)
  , replayCommit
  , replayCommits
  ) where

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
  }

-- | The delta of one commit of a repository, read through git alone. Only files a profile reads
-- are extracted, each side from the blob git names, in parallel up to the cores available.
replayCommit :: Extractor -> FilePath -> CommitInfo -> IO (Either Text Delta)
replayCommit extractor repository commit = do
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
      results <- mapConcurrently (run slots) jobs
      let failed = [(p, e) | (p, _, Left e) <- results]
          pick side = concat [us | (_, s, Right us) <- results, s == side]
      pure (Right (Delta commit changes (pick False) (pick True) failed))
  where
    run :: QSem -> (FilePath, Text, Bool) -> IO (FilePath, Bool, Either Text [Unit])
    run slots (path, blob, side) = bracket_ (waitQSem slots) (signalQSem slots) $ do
      text <- blobText repository blob
      units <- either (pure . Left) (extractUnits extractor path blob) text
      pure (path, side, units)

-- | Replays commits in order, handing each delta to a function and keeping only what it returns,
-- so a long history never sits in memory at once. A commit git cannot read is reported with its
-- hash and skipped.
replayCommits :: Extractor -> FilePath -> [CommitInfo] -> (Delta -> IO a) -> IO ([Text], [a])
replayCommits extractor repository commits handle = do
  results <- mapM one commits
  pure (partitionEithers results)
  where
    one commit = do
      delta <- replayCommit extractor repository commit
      case delta of
        Left err -> pure (Left (commitHash commit <> ": " <> err))
        Right d -> Right <$> handle d
