-- | The replay reads a repository's past through git alone, never its working tree, because other
-- sessions edit the repositories it replays and a checkout would both disturb them and read a
-- state no commit ever held. ref:DEC-replay-tuning
module Canon.Replay.Git
  ( CommitInfo (..)
  , Change (..)
  , commitsIn
  , changesOf
  , changesOfWorktree
  , blobText
  , emptyTree
  ) where

import Canon.Git.Provider (renderGitError)
import Canon.Git.Shell (runGit)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | A commit with its first parent, none for a root, and its whole message, which the corpus miner
-- reads for the words a refactor is announced in.
data CommitInfo = CommitInfo
  { commitHash :: Text
  , commitParent :: Maybe Text
  , commitMessage :: Text
  }
  deriving (Eq, Show)

-- | One file a commit changed, with the blobs on each side, absent on the side it does not exist.
-- A rename carries the similarity git scored it at.
data Change = Change
  { changeStatus :: Char
  , changeOldPath :: FilePath
  , changeNewPath :: FilePath
  , changeOldBlob :: Maybe Text
  , changeNewBlob :: Maybe Text
  , changeScore :: Int
  }
  deriving (Eq, Show)

-- | The hash of git's empty tree, the first parent of a root commit, so a root's every file reads
-- as added.
emptyTree :: Text
emptyTree = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"

-- | The commits of a revision range, oldest first, without merges, because a merge's changes
-- arrive as the commits it merges and a first-parent diff of it would repeat them. A limit keeps
-- the newest commits of the range.
commitsIn :: FilePath -> Text -> Int -> IO (Either Text [CommitInfo])
commitsIn repository range limit = do
  result <- runGit repository ["log", "--no-merges", "-n", show limit, "--format=%H%x1f%P%x1f%B%x1e", T.unpack range]
  pure $ case result of
    Left err -> Left (renderGitError err)
    Right out -> Right (reverse (concatMap record (T.splitOn "\x1e" out)))
  where
    record chunk = case T.splitOn "\x1f" (T.strip chunk) of
      [hash, parents, message] | not (T.null hash) -> [CommitInfo hash (listToMaybe (T.words parents)) message]
      _ -> []

-- | The files a commit changed against its first parent, renames detected, in git's order.
changesOf :: FilePath -> CommitInfo -> IO (Either Text [Change])
changesOf repository commit = do
  result <- runGit repository ["diff-tree", "-r", "-M", "-z", "--no-commit-id", T.unpack (fromMaybe emptyTree (commitParent commit)), T.unpack (commitHash commit)]
  pure $ case result of
    Left err -> Left (renderGitError err)
    Right out -> Right (parseChanges (filter (not . T.null) (T.splitOn "\0" out)))

-- | The files the working tree changed against the last commit, renames detected, the files git does
-- not track and does not ignore included as added. A file git reports with no new blob is read from
-- the working tree.
changesOfWorktree :: FilePath -> IO (Either Text [Change])
changesOfWorktree repository = do
  tracked <- runGit repository ["diff", "--raw", "-M", "-z", "--no-color", "HEAD"]
  untracked <- runGit repository ["ls-files", "--others", "--exclude-standard", "-z"]
  pure $ case (tracked, untracked) of
    (Left err, _) -> Left (renderGitError err)
    (_, Left err) -> Left (renderGitError err)
    (Right out, Right fresh) ->
      Right (parseChanges (filter (not . T.null) (T.splitOn "\0" out)) ++ [Change 'A' (T.unpack p) (T.unpack p) Nothing Nothing 0 | p <- filter (not . T.null) (T.splitOn "\0" fresh)])

parseChanges :: [Text] -> [Change]
parseChanges fields = case fields of
  (meta : rest) | Just (':', body) <- T.uncons meta -> case T.words body of
    [_, _, oldBlob, newBlob, status] ->
      let (letter, score) = (T.head status, readScore (T.drop 1 status))
       in if letter `elem` ['R', 'C']
            then case rest of
              (from : to : more) -> change letter from to oldBlob newBlob score : parseChanges more
              _ -> []
            else case rest of
              (path : more) -> change letter path path oldBlob newBlob score : parseChanges more
              _ -> []
    _ -> parseChanges rest
  (_ : rest) -> parseChanges rest
  [] -> []
  where
    readScore t = if T.null t then 0 else read (T.unpack t)
    change letter from to oldBlob newBlob score =
      Change letter (T.unpack from) (T.unpack to) (present oldBlob) (present newBlob) score
    present blob = if T.all (== '0') blob then Nothing else Just blob

-- | The text of a blob, read lossily so a stray byte never stops a replay.
blobText :: FilePath -> Text -> IO (Either Text Text)
blobText repository blob = do
  result <- runGit repository ["cat-file", "blob", T.unpack blob]
  pure $ case result of
    Left err -> Left (renderGitError err)
    Right out -> Right out
