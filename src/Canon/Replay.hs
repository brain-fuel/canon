-- | Replaying a repository's history turns each commit into the pair of unit lists a matcher is
-- given: the units of the files the commit changed, before and after. That pair is the matcher's
-- real input, so tuning it on anything else would tune it for a situation that never occurs.
-- ref:DEC-replay-tuning
module Canon.Replay
  ( Delta (..)
  , replayCommit
  , replayCommitWith
  , replayChanges
  , withRevisionFixities
  , replayCommits
  , replayCommitsWith
  ) where

import Canon.Git.Shell (runGit)
import Canon.Antlr4.Interpret (Interpreter, interpreterDeclaresFixities, withImportedFixities)
import Canon.Fixity (ModuleFacts, importedFixitiesFrom, moduleFacts)
import Canon.Match.Forest (Piece, pieceOfRaw, untagPiece)
import Canon.Match.Tree (Raw, maskOwnNames)
import Canon.Replay.Extract
import Canon.Profile (profileOwns)
import Canon.Config (Config (..))
import Canon.Replay.Git
import System.Directory (createDirectoryIfMissing, doesFileExist)
import Text.Read (readMaybe)
import Canon.Replay.Match (Unit (..))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, bracket_, evaluate, try)
import Crypto.Hash.SHA256 (hash)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import Data.Either (partitionEithers)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.FilePath (takeDirectory, (</>))
import System.IO.Unsafe (unsafeInterleaveIO)

-- | One commit as a matcher sees it: the commit, the files it changed, the units of those files
-- before and after, and the files that could not be read, which are counted rather than hidden.
data Delta = Delta
  { deltaCommit :: CommitInfo
  , deltaChanges :: [Change]
  , deltaOld :: [Unit]
  , deltaNew :: [Unit]
  , deltaFailed :: [(FilePath, Text)]
  , deltaOldTrees :: [(FilePath, Piece)]
  , deltaNewTrees :: [(FilePath, Piece)]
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
    Right changes -> Right <$> replayChanges withTrees extractor repository Nothing commit changes

-- | The delta of a list of changes. A side with a blob is read from git. A new side without one is
-- read from a working tree, the directory given, which is how a change not yet committed is read;
-- without a directory it has no text and is counted as a file that failed.
replayChanges :: Bool -> Extractor -> FilePath -> Maybe FilePath -> CommitInfo -> [Change] -> IO Delta
replayChanges withTrees extractor0 repository worktree commit changes = do
  slots <- getNumCapabilities >>= newQSem
  -- Each side reads its files with the fixities of its own revision, the commit's and its parent's,
  -- as `canon spit` reads the files of a checkout. ref:DEC-pratt-tables
  extractorBefore <- maybe (pure extractor0) (withRevisionFixities extractor0 repository) (commitParent commit)
  extractorAfter <- withRevisionFixities extractor0 repository (commitHash commit)
  let extractor = extractorAfter
      extractorOf side = if side then extractorAfter else extractorBefore
  let jobs =
        [ (changeOldPath c, False, fromGit blob, True) | c <- changes, changeStatus c `elem` ("MRD" :: String), not (identical c), supportedPath extractor (changeOldPath c), Just blob <- [changeOldBlob c]
        ]
          ++ [ (changeNewPath c, True, source c, not (identical c)) | c <- changes, changeStatus c `elem` ("MRAC" :: String), supportedPath extractor (changeNewPath c)
             ]
  full <- mapConcurrently (run slots extractorOf) jobs
  -- The trees are read after the units, in path order, and each is made into the rows of its forest
  -- as soon as it is read, so that no raw tree outlives its file and a commit that rewrites thousands
  -- of files holds no more than the rows. There is no limit on how many nodes a commit has.
  treeResults <- if withTrees then readTrees slots [(p, s, a) | (p, s, _, Just a) <- full] else pure []
  let results = [(p, s, u) | (p, s, u, _) <- full]
      failed = [(p, e) | (p, _, Left e) <- results]
      -- A file renamed with the same blob has the units it has after, under its old path: it is read
      -- once, and needs no tree, since its units pair by position.
      clones = [u {unitPath = changeOldPath c} | c <- changes, identical c, Just us <- [Map.lookup (changeNewPath c) newUnits], u <- us]
      newUnits = Map.fromList [(p, us) | (p, True, Right us) <- results]
      pick side = concat [us | (_, s, Right us) <- results, s == side] ++ (if side then [] else clones)
      trees side = [(p, t) | (p, s, t) <- treeResults, s == side]
  -- Each side's list of pieces is made whole here, so that nothing of the delta holds the list the
  -- two were taken from, and a side's pieces are collected as the matcher copies them.
  let oldTrees = trees False
      newTrees = trees True
  _ <- evaluate (length oldTrees + length newTrees)
  pure (Delta commit changes (pick False) (pick True) failed oldTrees newTrees)
  where
    -- The blob's text is read when something needs it, once, and a warm cache never does.
    fromGit blob = do
      text <- unsafeInterleaveIO (blobText repository blob)
      pure (Right (blob, text))
    source c = case (changeNewBlob c, worktree) of
      (Just blob, _) -> fromGit blob
      (Nothing, Just dir) -> do
        bytes <- try (BS.readFile (dir </> changeNewPath c))
        -- The key is the blob id git would give the file, so a file in the working tree finds what a
        -- commit holding the same bytes cached.
        hashed <- runGit repository ["hash-object", "--", changeNewPath c]
        pure $ case (bytes, hashed) of
          (Left (_ :: IOException), _) -> Left (T.pack (changeNewPath c) <> ": cannot be read")
          (Right content, Right ident) -> Right (T.strip ident, Right (TE.decodeUtf8With lenientDecode content))
          (Right content, Left _) -> Right ("disk:" <> TE.decodeUtf8 (Base16.encode (hash content)), Right (TE.decodeUtf8With lenientDecode content))
      (Nothing, Nothing) -> pure (Left (T.pack (changeNewPath c) <> ": no blob and no working tree"))
    identical c = changeStatus c == 'R' && changeOldBlob c /= Nothing && changeOldBlob c == changeNewBlob c
    run :: QSem -> (Bool -> Extractor) -> (FilePath, Bool, IO (Either Text (Text, Either Text Text)), Bool) -> IO (FilePath, Bool, Either Text [Unit], Maybe ((Maybe Raw -> IO (Maybe Piece)) -> IO (Maybe Piece)))
    run slots extractorOf (path, side, load, wantTree) = bracket_ (waitQSem slots) (signalQSem slots) $ do
      loaded <- load
      units <- either (pure . Left) (\(blob, source') -> extractUnitsLazy (extractorOf side) path blob source') loaded
      let tree = case loaded of
            Right (blob, source') | withTrees, wantTree, Right _ <- units -> Just (extractTreeWith (extractorOf side) path blob source')
            _ -> Nothing
      pure (path, side, units, tree)
    readTrees slots actions = concat <$> mapM batch (chunks 16 (Map.toAscList (Map.fromListWith (flip (++)) [(p, [(s, a)]) | (p, s, a) <- actions])))
      where
        batch files = do
          loaded <- mapConcurrently (\(p, sides) -> (,) p <$> mapConcurrently (\(s, a) -> (,) s <$> bracket_ (waitQSem slots) (signalQSem slots) (a piece)) sides) files
          pure [(p, s, t) | (p, sides) <- loaded, (s, Just t) <- sides]
        -- A green tree's units are tagged by the matcher, not by the tree, and the names units give
        -- themselves are masked, as the semantic hash of a unit leaves them out.
        piece = traverse (\raw -> evaluate (untagPiece (pieceOfRaw False (maskOwnNames raw))))
    chunks n xs = case splitAt n xs of
      (a, []) -> [a | not (null a)]
      (a, b) -> a : chunks n b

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

-- | The extractor reading the files of a revision with the fixities the revision's own modules bring
-- to the modules that import them: the fixity declarations of every module of a language that lets a
-- program declare them, read from the revision's tree, each module's facts kept in the cache by its
-- blob so a revision costs a listing and the blobs not seen before. Everything else is unchanged.
-- ref:DEC-pratt-tables
withRevisionFixities :: Extractor -> FilePath -> Text -> IO Extractor
withRevisionFixities extractor repository revision
  | null declaring = pure extractor
  | otherwise = do
      listed <- runGit repository ["ls-tree", "-r", T.unpack revision]
      case listed of
        Left _ -> pure extractor
        Right out -> do
          let entries = [(T.unpack (T.drop 1 path), T.words meta) | line <- T.lines out, let (meta, path) = T.breakOn "\t" line, not (T.null path)]
              modules = [(path, blob) | (path, [_, "blob", blob]) <- entries, any (\(_, profile) -> profileOwns profile path) declaringProfiles]
          facts <- mapM (\(path, blob) -> fmap ((,) path) <$> factsOf blob) modules
          let environment = importedFixitiesFrom [m | Just m <- facts]
          pure extractor {extractorInterpreters = Map.mapWithKey (\lang interpreter -> if lang `elem` map fst declaringProfiles then withImportedFixities environment <$> interpreter else interpreter) (extractorInterpreters extractor)}
  where
    declaring = [lang | (lang, Right interpreter) <- Map.toList (extractorInterpreters extractor), interpreterDeclaresFixities interpreter]
    declaringProfiles = [(lang, profile) | (lang, profile) <- Map.toList (configLanguages (extractorConfig extractor)), lang `elem` declaring]
    factsOf :: Text -> IO (Maybe ModuleFacts)
    factsOf blob = do
      let file = fmap (\dir -> dir </> "replay-fixity" </> T.unpack blob) (extractorCache extractor)
      cached <- case file of
        Just f -> do
          present <- doesFileExist f
          if present then readMaybe <$> readFile f else pure Nothing
        Nothing -> pure Nothing
      case cached of
        Just hit -> pure (Just hit)
        Nothing -> do
          text <- blobText repository blob
          case text of
            Left _ -> pure Nothing
            Right source -> do
              let facts = moduleFacts source
              maybe (pure ()) (\f -> createDirectoryIfMissing True (takeDirectory f) >> writeFile f (show facts)) file
              pure (Just facts)
