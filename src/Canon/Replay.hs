-- | Replaying a repository's history turns each commit into the pair of unit lists a matcher is
-- given: the units of the files the commit changed, before and after. That pair is the matcher's
-- real input, so tuning it on anything else would tune it for a situation that never occurs.
-- ref:dec/replay-tuning
module Canon.Replay
  ( Delta (..)
  , OpaqueOutcome (..)
  , Trees (..)
  , replayCommit
  , replayCommitWith
  , replayCommitTrees
  , replayChanges
  , replayChangesTrees
  , withRevisionFixities
  , replayCommits
  , replayCommitsWith
  ) where

import Canon.Git.Shell (runGit)
import Canon.Antlr4.Interpret (Interpreter, interpreterDeclaresFixities, withImportedFixities)
import Canon.Fixity (ModuleFacts, importedFixitiesFrom, moduleFacts)
import Canon.Match.Forest (Piece, Unchanged (..), collapseMinimum, collapsePiece, collapsibleHashes, pieceBigHashes, pieceOfRaw, pieceSize, unchangedOf, untagPiece)
import Canon.Match (pieceArities)
import Canon.Match.Replay (rawOfIndexed, tagRows)
import Canon.Match.Tree (Raw, maskOwnNames)
import Canon.Replay.Extract
import Canon.Profile (profileOwns)
import Canon.Config (Config (..))
import Canon.Replay.Git
import Canon.Replay.Opaque (OpaqueOutcome (..), opaqueDelta)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import Text.Read (readMaybe)
import Canon.Replay.Match (Unit (..))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, bracket_, evaluate, try)
import Control.Monad (void)
import System.Mem (performMajorGC)
import Crypto.Hash.SHA256 (hash)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import Data.Either (partitionEithers)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as UV
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word64)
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
  , deltaUnchanged :: [(FilePath, Unchanged)]
  -- ^ The files whose tree is the same on both sides, which have no piece in either list: only the kind and name of
  -- each unit is kept of them, in pre-order, with the kind and hash of each. ref:dec/memory-target
  , deltaOpaque :: [OpaqueOutcome]
  -- ^ How the opaque files, those no profile reads, map from before to after, by presentation hash alone. They have
  -- no units, so no matcher reads this; it is read when it is asked for. ref:dec/opaque-files
  , deltaSkipping :: Bool
  -- ^ Whether the delta was read to leave out what the matcher need not hold: the files whose tree did not change, and, when
  -- the matcher builds its forests, the subtrees of the others that did not. ref:dec/memory-target
  }

-- What is kept of a file that is held, once its pieces are read: the path, the side, the keys of its units, the hashes of its large
-- subtrees (those that may be collapsed, then the others) and its piece, if it is small enough to be kept.
data Kept = Kept !FilePath !Bool [(Text, Word64)] !(UV.Vector Word64) !(UV.Vector Word64) !(Maybe Piece)

-- The most nodes a piece may have to be kept while the others of the commit are read: a larger piece is read from the cache again when
-- the hashes that may be collapsed are known, since the pieces of a commit that changes every file are most of what it holds. A number of
-- nodes and not a time. ref:dec/memory-target
retainLimit :: Int
retainLimit = 20000

-- | Which trees of a commit's files a delta holds: none, the tree of every file that has one on either side, or only
-- of the files whose tree changed, a file whose two sides have the same tree being kept as its units' kinds, names and
-- hashes and nothing more (except a file that has a unit's hash that a changed file's unit has too, which a copy of
-- it is a rival of, and which is read as a changed file is). The last reads nothing: it fills the cache with what the
-- commit's files need, their units and their trees, and holds none of it, for a process that is left when it is done, so
-- that what parsing builds, the grammars' lazily made tables among it, is not in the process that reads. ref:dec/memory-target
data Trees = NoTrees | WholeTrees | ChangedTrees | PrepareTrees
  deriving (Eq, Show)

-- | The delta of one commit of a repository, read through git alone. Only files a profile reads
-- are extracted, each side from the blob git names, in parallel up to the cores available.
replayCommit :: Extractor -> FilePath -> CommitInfo -> IO (Either Text Delta)
replayCommit = replayCommitWith False

-- | The same, with the matcher's green trees of the files when asked, which parse every file again
-- unless the cache holds them.
replayCommitWith :: Bool -> Extractor -> FilePath -> CommitInfo -> IO (Either Text Delta)
replayCommitWith withTrees = replayCommitTrees (if withTrees then WholeTrees else NoTrees)

-- | The same with the trees chosen.
replayCommitTrees :: Trees -> Extractor -> FilePath -> CommitInfo -> IO (Either Text Delta)
replayCommitTrees trees extractor repository commit = do
  changed <- changesOf repository commit
  case changed of
    Left err -> pure (Left err)
    Right changes -> Right <$> replayChangesTrees trees extractor repository Nothing commit changes

-- | The delta of a list of changes. A side with a blob is read from git. A new side without one is
-- read from a working tree, the directory given, which is how a change not yet committed is read;
-- without a directory it has no text and is counted as a file that failed.
replayChanges :: Bool -> Extractor -> FilePath -> Maybe FilePath -> CommitInfo -> [Change] -> IO Delta
replayChanges withTrees = replayChangesTrees (if withTrees then WholeTrees else NoTrees)

-- | The same with the trees chosen.
replayChangesTrees :: Trees -> Extractor -> FilePath -> Maybe FilePath -> CommitInfo -> [Change] -> IO Delta
replayChangesTrees trees extractor0 repository worktree commit changes = do
  slots <- getNumCapabilities >>= newQSem
  -- Each side reads its files with the fixities of its own revision, the commit's and its parent's,
  -- as `canon spit` reads the files of a checkout. ref:dec/pratt-tables
  extractorBefore <- maybe (pure extractor0) (withRevisionFixities extractor0 repository) (commitParent commit)
  extractorAfter <- withRevisionFixities extractor0 repository (commitHash commit)
  let extractor = extractorAfter
      extractorOf side = if side then extractorAfter else extractorBefore
  let jobs =
        [ (changeOldPath c, False, fromGit blob, True) | c <- changes, changeStatus c `elem` ("MRD" :: String), not (identical c), supportedPath extractor (changeOldPath c), Just blob <- [changeOldBlob c]
        ]
          ++ [ (changeNewPath c, True, source c, not (identical c)) | c <- changes, changeStatus c `elem` ("MRAC" :: String), supportedPath extractor (changeNewPath c)
             ]
  -- A commit whose files the cache already holds has nothing to prepare, which is found without reading a file.
  ready <- if trees == PrepareTrees then and <$> mapM (\(path, side, load, wantTree) -> either (const (pure True)) (\(blob, _) -> cachedFor (extractorOf side) path blob wantTree) =<< load) jobs else pure False
  full <- if ready then pure [] else mapConcurrently (run slots extractorOf) jobs
  -- The trees are read after the units, in path order, and each is made into the rows of its forest
  -- as soon as it is read, so that no raw tree outlives its file and a commit that rewrites thousands
  -- of files holds no more than the rows. There is no limit on how many nodes a commit has.
  let results = [(p, s, u) | (p, s, u, _, _) <- full]
      failed = [(p, e) | (p, _, Left e) <- results]
      -- A file renamed with the same blob has the units it has after, under its old path: it is read
      -- once, and needs no tree, since its units pair by position.
      clones = [u {unitPath = changeOldPath c} | c <- changes, identical c, Just us <- [Map.lookup (changeNewPath c) newUnits], u <- us]
      newUnits = Map.fromList [(p, us) | (p, True, Right us) <- results]
      pick side = concat [us | (_, s, Right us) <- results, s == side] ++ (if side then [] else clones)
      -- The units of a file on one side, to see whether every one of them is a node of its tree.
      unitsOf = Map.fromListWith (flip (++)) [((p, s), [(i, u) | (i, u) <- zip [0 :: Int ..] us]) | (p, s, Right us) <- results]
  -- A tree that is not in the cache is parsed and stored first, holding nothing, and then every tree is read from the
  -- cache, so that a commit with a cold cache holds what one with a warm cache does. ref:dec/memory-target
  _ <- if withTrees then mapConcurrently (\ensure -> bracket_ (waitQSem slots) (signalQSem slots) ensure) [e | (_, _, _, _, Just e) <- full] else pure []
  (treeResults, unchanged) <- if withTrees && trees /= PrepareTrees then readTrees slots unitsOf [(p, s, a) | (p, s, _, Just a, _) <- full] else pure ([], [])
  let trees' side = [(p, t) | (p, s, t) <- treeResults, s == side]
  -- Each side's list of pieces is made whole here, so that nothing of the delta holds the list the
  -- two were taken from, and a side's pieces are collected as the matcher copies them.
  let oldTrees = trees' False
      newTrees = trees' True
  -- The units and what failed are made whole here as well, so that the delta holds none of what they were made from: a
  -- file's source text is read when the cache has no answer for it, and what reads it is kept by the actions that read
  -- the trees, which a delta that was still to be computed would keep, and the texts of every file of a commit with a
  -- cold cache are hundreds of megabytes that a warm cache never reads. ref:dec/memory-target
  let oldUnits = if trees == PrepareTrees then [] else pick False
      newUnits' = if trees == PrepareTrees then [] else pick True
  _ <- evaluate (length oldUnits + length newUnits' + length failed + length oldTrees + length newTrees + length unchanged)
  opaque <- unsafeInterleaveIO (opaqueDelta (opaquePath extractor) repository worktree changes)
  pure (Delta commit changes oldUnits newUnits' failed oldTrees newTrees unchanged opaque (trees == ChangedTrees))
  where
    withTrees = trees /= NoTrees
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
    run :: QSem -> (Bool -> Extractor) -> (FilePath, Bool, IO (Either Text (Text, Either Text Text)), Bool) -> IO (FilePath, Bool, Either Text [Unit], Maybe ((Maybe Raw -> IO (Maybe Piece)) -> IO (Maybe Piece)), Maybe (IO ()))
    run slots extractorOf (path, side, load, wantTree) = bracket_ (waitQSem slots) (signalQSem slots) $ do
      loaded <- load
      units <- either (pure . Left) (\(blob, source') -> extractUnitsLazy (extractorOf side) path blob source') loaded
      let tree = case loaded of
            Right (blob, source') | withTrees, wantTree, Right _ <- units -> Just (extractTreeWith (extractorOf side) path blob source')
            _ -> Nothing
          ensure = case loaded of
            Right (blob, source') | withTrees, wantTree, Right _ <- units -> Just (ensureTree (extractorOf side) path blob source')
            _ -> Nothing
      pure (path, side, units, tree, ensure)
    -- A file whose two sides have the same piece, and whose every unit is a node of it, is not held: its rows are kept
    -- and its pieces let go as soon as they are compared. The pieces of the others are made into the rows of their
    -- forests, and a file left out that has a unit whose hash a changed file's unit has is read again, as a changed
    -- file is, since a copy of a unit is a rival of it that the derivation counts. ref:dec/memory-target
    readTrees slots unitsOf actions = do
      let files = Map.toAscList (Map.fromListWith (flip (++)) [(p, [(s, a)]) | (p, s, a) <- actions])
          textKeys group = concat [unchangedKeys (unchangedOf (pieceOfRaw False raw)) | (_, raw) <- rawOfIndexed group]
          -- What is wanted of a file that is held, taken while its piece is at hand: the keys its units and the units its tree has no
          -- node for give, and the hashes of its large subtrees. Everything is made whole, so that it holds nothing of the piece, which
          -- is kept only if it is small and is otherwise read again when it is wanted. ref:dec/memory-target
          summarise (p, s, t) =
            let green = unchangedOf t
                keys = unchangedKeys green ++ textKeys (snd (tagRows [(-1, row) | row <- unchangedRows green] (Map.findWithDefault [] (p, s) unitsOf)))
                (free, other) = pieceBigHashes collapseMinimum t
                whole = foldr (\(k, h) r -> T.length k `seq` h `seq` r) () keys
             in whole `seq` Kept p s keys free other (if pieceSize t <= retainLimit then Just t else Nothing)
          settle chunk = do
            r <- batch slots unitsOf chunk
            let summary = map (fmap summarise) r
            mapM_ (either (const (pure ())) (void . evaluate)) summary
            -- The arrays of the pieces that were read are large objects that only a major collection frees.
            performMajorGC
            pure summary
      judged <- concat <$> mapM settle (chunks 16 files)
      let kept = [k | Right k <- judged]
          skipped = [(p, u) | Left (p, u) <- judged]
          -- The units of the files that are held, whether a node of a tree or a unit read from its text, and the units of the
          -- files that have no tree, which are all read from their text.
          held = Set.fromList [(p, s) | Kept p s _ _ _ _ <- kept] `Set.union` Set.fromList [(p, s) | (p, _) <- skipped, s <- [False, True]]
          wanted =
            Set.fromList
              ( concat [keys | Kept _ _ keys _ _ _ <- kept]
                  ++ concat [textKeys group | (key, group) <- Map.toList unitsOf, Set.notMember key held]
              )
          (hit, quiet) = partitionEithers [if any (`Set.member` wanted) (unchangedKeys u) then Left p else Right (p, u) | (p, u) <- skipped]
      again <- batchRead slots [(p, sides) | (p, sides) <- files, p `elem` hit]
      -- The subtrees that may be collapsed are those the old side and the new side have as many of, and no file left out has any
      -- of: found from the hashes of every held file, which are all that is kept of those that are read again.
      let againSummary = [(s, pieceBigHashes collapseMinimum t) | (_, s, t) <- again]
          freeOf side = [f | Kept _ s' _ f _ _ <- kept, s' == side] ++ [f | (s', (f, _)) <- againSummary, s' == side]
          otherOf = [o | Kept _ _ _ _ o _ <- kept] ++ [o | (_, (_, o)) <- againSummary] ++ [unchangedBig u | (_, u) <- quiet]
          wantedHashes = if trees == ChangedTrees then collapsibleHashes (freeOf False) (freeOf True) otherOf else UV.empty
      -- Every piece is collapsed in turn and made whole, so that nothing holds a piece that was read whole once it is collapsed: the small
      -- ones were kept, and the others are read again a few files at a time.
      _ <- evaluate (UV.length wantedHashes)
      let collapseNow (p, s, t) = do
            let c = collapsePiece pieceArities wantedHashes t
            _ <- evaluate (pieceSize c)
            pure (p, s, c)
          lets = Set.fromList [(p, s) | Kept p s _ _ _ Nothing <- kept]
          rereadFiles = [(p, [side | side@(s, _) <- sides, Set.member (p, s) lets]) | (p, sides) <- files, any (\(s, _) -> Set.member (p, s) lets) sides]
      reread <- concat <$> mapM (\chunk -> (batchRead slots chunk >>= mapM collapseNow) <* performMajorGC) (chunks 16 rereadFiles)
      retained <- mapM collapseNow [(p, s, t) | Kept p s _ _ _ (Just t) <- kept]
      againCollapsed <- mapM collapseNow again
      pure (retained ++ reread ++ againCollapsed, quiet)
    batch slots unitsOf fileChunk = do
      loaded <- mapConcurrently (\(p, sides) -> (,) p <$> mapConcurrently (\(s, a) -> (,) s <$> bracket_ (waitQSem slots) (signalQSem slots) (a piece)) sides) fileChunk
      pure (concat [classify unitsOf p sides | (p, sides) <- loaded])
    -- The files are read a few at a time, the pieces of a file once.
    batchRead slots files = do
      loaded <- mapConcurrently (\(p, sides) -> (,) p <$> mapConcurrently (\(s, a) -> (,) s <$> bracket_ (waitQSem slots) (signalQSem slots) (a piece)) sides) files
      pure [(p, s, t) | (p, sides) <- loaded, (s, Just t) <- sides]
    classify unitsOf p sides = case sides of
      [(False, Just o), (True, Just n)]
        | trees == ChangedTrees, o == n, textOld == textNew, alone -> [Left (p, Unchanged (unchangedRows green) (unchangedKeys green ++ concatMap (unchangedKeys . unchangedOf) textOld) (UV.concat (unchangedBig green : map (unchangedBig . unchangedOf) textOld)))]
        where
          green = unchangedOf o
          -- The units the tree has no node for are read from their text, a piece of their own, which has to be the same too.
          textOf side = [untagPiece (pieceOfRaw False raw) | (_, raw) <- rawOfIndexed (snd (tagRows [(-1, row) | row <- unchangedRows green] (Map.findWithDefault [] (p, side) unitsOf)))]
          textOld = textOf False
          textNew = textOf True
          -- A unit alone at its place, in its file with its kind and name, continues as the unit of its place; two that share one are
          -- told apart, or called ambiguous, by the passes, which only a forest that holds the file can do. ref:dec/matcher-rivals
          places = unchangedRows green ++ concatMap (unchangedRows . unchangedOf) textOld
          alone = Set.size (Set.fromList places) == length places
      _ -> [Right (p, s, t) | (s, Just t) <- sides]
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
-- ref:dec/pratt-tables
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
