-- | canon migrate --rebase <onto>: brings a branch made before the 0.4.0 migration onto a branch that
-- has migrated, with no history-rewriting tool. Each commit of the branch since it left <onto>'s
-- history is replayed, in order, as a three-way merge of trees in the new notation: the base is the
-- commit's parent migrated, the other side is the commit migrated, and ours is what the replay has
-- built so far, so what is replayed is the branch's own change written the new way, and the
-- adoption's rewrite of every cited line, which is already in <onto>, is in the base and the
-- commit alike and is not a change. The ledgers are merged by entry (Canon.Ledger.Merge), every
-- other file by git's own merge of text. A commit is made with the author, the date and the message
-- of the original and nothing else is touched; a change that conflicts stops the command before any
-- branch has moved, with every conflict listed, so that there is nothing to continue or abort. At the
-- end the ledgers are put in the order `canon fmt` gives, in a commit of their own when they were
-- not in it, so that `canon check` passes.
--
-- The trees are built with git's plumbing, in an index of their own and a scratch directory for the
-- migration, which is the one `canon migrate` and `canon migrate --ledgers` run: the branch is
-- checked out nowhere until the end, when it is moved to the new tip. A branch with a merge commit
-- is refused. ref:dec/migrate-rebase ref:dec/ledger-merge-driver
module Canon.Migrate.Rebase
  ( RebaseOutcome (..)
  , rebaseOnto
  , renderRebase
  ) where

import Canon.Config (Config (..), configFileName, defaultConfig)
import Canon.Config.Read (parseConfig)
import Canon.Edn.Value (Value (..))
import Canon.Ledger.Edn (isLegacyFile)
import Canon.Ledger.Merge (EntryConflict (..), LedgerMerge (..), mergeLedger)
import Canon.Migrate (Migration (..), migrateDirectory)
import Canon.Migrate.Ledgers (LedgersMigration (..), ledgersChanged, migrateLedgers, withTempDirectory)
import Control.Exception (IOException, try)
import Control.Monad (foldM, forM, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesPathExist, getCurrentDirectory, listDirectory, pathIsSymbolicLink)
import System.Directory (createFileLink)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (normalise, replaceExtension, takeExtension, (</>))
import System.Process.Typed (byteStringInput, proc, readProcess, setEnv, setStdin)

-- | How a rebase ended.
data RebaseOutcome
  = -- | the commits replayed, the commits dropped for having nothing left to change, the branch's
    -- tip before and after, and whether a commit that puts the ledgers in order was added
    Rebased Int Int Text Text Bool
  | NothingToRebase Text
  | Refused [Text]
  | Stopped [Text]
  deriving (Eq, Show)

-- | The lines the command prints for an outcome.
renderRebase :: RebaseOutcome -> [Text]
renderRebase outcome = case outcome of
  Rebased n dropped old new ordered ->
    [ T.concat ["replayed ", T.pack (show n), " commits onto the migrated branch", if dropped > 0 then ", dropping " <> T.pack (show dropped) <> " that had nothing left to change" else ""]
    , T.concat ["the branch was ", T.take 10 old, " and is now ", T.take 10 new, if ordered then ", the last of them putting the ledgers in canonical order" else ""]
    ]
  NothingToRebase why -> [why]
  Refused reasons -> reasons
  Stopped conflicts -> conflicts

-- One process of git, in a directory with the environment given on top of canon's own and the bytes
-- for its standard input: the output, or the reason it failed.
git :: FilePath -> [(String, String)] -> BS.ByteString -> [String] -> IO (Either Text BS.ByteString)
git directory extra input arguments = do
  environment <- getEnvironment
  let env = extra ++ [e | e@(k, _) <- environment, k `notElem` map fst extra]
  result <- try (readProcess (setEnv env (setStdin (byteStringInput (LBS.fromStrict input)) (proc "git" ("-C" : directory : arguments)))))
  pure $ case result of
    Left (e :: IOException) -> Left (T.pack (show e))
    Right (ExitSuccess, out, _) -> Right (LBS.toStrict out)
    Right (ExitFailure code, _, err) -> Left (T.concat ["git ", T.unwords (map T.pack (take 2 arguments)), " failed with ", T.pack (show code), ": ", T.strip (TE.decodeUtf8With lenientDecode (LBS.toStrict err))])

gitText :: FilePath -> [(String, String)] -> [String] -> IO (Either Text Text)
gitText directory env arguments = fmap (T.strip . TE.decodeUtf8With lenientDecode) <$> git directory env BS.empty arguments

-- | Replays the commits of the current branch that are not in <onto> onto it, each migrated, with
-- the format step run in the repository at the end, which returns whether it succeeded. The
-- repository is the directory, which must be its top. ref:dec/migrate-rebase
rebaseOnto :: [Text] -> (FilePath -> IO Bool) -> FilePath -> String -> IO RebaseOutcome
rebaseOnto skips format repo onto = do
  prefix <- gitText repo [] ["rev-parse", "--show-prefix"]
  dirty <- gitText repo [] ["status", "--porcelain"]
  branch <- gitText repo [] ["symbolic-ref", "-q", "HEAD"]
  ontoSha <- gitText repo [] ["rev-parse", "--verify", "--quiet", onto ++ "^{commit}"]
  headSha <- gitText repo [] ["rev-parse", "--verify", "HEAD"]
  case (prefix, dirty, branch, ontoSha, headSha) of
    (Left e, _, _, _, _) -> pure (Refused [T.concat ["not a git repository: ", e]])
    (Right p, _, _, _, _) | not (T.null p) -> pure (Refused ["run this at the top of the repository, which is not this directory"])
    (_, Left e, _, _, _) -> pure (Refused [e])
    (_, Right d, _, _, _) | not (T.null d) -> pure (Refused ["the working tree is not clean: commit or stash what is changed first, and the files listed by `git status` are why"])
    (_, _, Left _, _, _) -> pure (Refused ["HEAD is not on a branch: check the branch out first"])
    (_, _, _, Left _, _) -> pure (Refused [T.pack ("no such commit: " ++ onto)])
    (_, _, _, _, Left e) -> pure (Refused [e])
    (_, _, Right _, Right ontoCommit, Right headCommit) -> start ontoCommit headCommit
  where
    start ontoCommit headCommit = do
      base <- gitText repo [] ["merge-base", T.unpack ontoCommit, T.unpack headCommit]
      case base of
        Left _ -> pure (Refused [T.pack ("the branch and " ++ onto ++ " have no commit in common")])
        Right baseCommit
          | baseCommit == headCommit -> pure (NothingToRebase (T.pack ("the branch has no commit that " ++ onto ++ " lacks: nothing to replay")))
          | otherwise -> do
              ontoLegacy <- gitText repo [] ["ls-tree", "--name-only", T.unpack ontoCommit, "--", "canon.yaml"]
              commitsOut <- gitText repo [] ["rev-list", "--reverse", "--topo-order", "--parents", T.unpack baseCommit ++ ".." ++ T.unpack headCommit]
              case (ontoLegacy, commitsOut) of
                (Right legacy, _) | not (T.null legacy) -> pure (Refused [T.pack (onto ++ " still has a canon.yaml, so it has not migrated: run canon migrate and canon migrate --ledgers on it first")])
                (_, Left e) -> pure (Refused [e])
                (_, Right listing) -> do
                  let rows = map T.words (T.lines listing)
                  if any ((> 2) . length) rows
                    then pure (Refused ["the branch has a merge commit, which a replay cannot follow; rebase it with git first, or merge the migrated branch into it"])
                    else migrateAndReplay ontoCommit headCommit baseCommit [c | (c : _) <- rows]

    migrateAndReplay ontoCommit headCommit baseCommit commits = do
      let treeOf c = gitText repo [] ["rev-parse", "--verify", T.unpack c ++ "^{tree}"]
      trees <- forM (baseCommit : commits) treeOf
      case sequence trees of
        Left e -> pure (Refused [e])
        Right shas -> do
          migrated <- forM shas (migrateTree repo skips)
          case sequence migrated of
            Left problems -> pure (Refused problems)
            Right ms
              | not (snd (last ms)) -> pure (Refused [T.pack "the branch is migrated already, so it needs no migration: use `git rebase " <> T.pack onto <> "`, and `canon fmt` if its ledgers are not in canonical order"])
              | otherwise -> do
                  ontoTree <- treeOf ontoCommit
                  case ontoTree of
                    Left e -> pure (Refused [e])
                    Right ot -> replay ontoCommit headCommit ot (zip commits (map fst (drop 1 ms))) (maybe ot fst (listToMaybe ms))

    -- the replay: each commit with its migrated tree, from the migrated tree of the merge base
    replay ontoCommit headCommit ontoTree steps baseTree = do
      config <- ledgerConfig ontoTree
      result <- foldM (step config) (Right (ontoCommit, ontoTree, baseTree, 0 :: Int, 0 :: Int)) steps
      case result of
        Left stopped -> pure (Stopped stopped)
        Right (tip, _, _, n, dropped) -> finish headCommit tip n dropped

    step _ (Left stopped) _ = pure (Left stopped)
    step config (Right (tip, tipTree, parentTree, n, dropped)) (commit, theirsTree) = do
      merged <- mergeTrees repo config parentTree tipTree theirsTree
      case merged of
        Left conflicts -> do
          subject <- gitText repo [] ["log", "-1", "--format=%h %s", T.unpack commit]
          pure (Left (T.concat ["the commit ", either id id subject, " does not replay: it conflicts with ", T.pack onto, " in", T.pack (if length conflicts == 1 then " one place" else " these places"), ":"] : map ("  " <>) conflicts ++ ["nothing was changed: the branch is as it was. Resolve the conflict on whichever side is wrong, and run the command again"]))
        Right tree
          | tree == tipTree -> pure (Right (tip, tipTree, theirsTree, n, dropped + 1))
          | otherwise -> do
              made <- commitLike repo commit tree tip
              case made of
                Left e -> pure (Left [e])
                Right new -> pure (Right (new, tree, theirsTree, n + 1, dropped))

    -- The end is atomic: the ledgers are put in order in a scratch checkout of the new tip, the
    -- commit for that is built with plumbing, and only then does the branch move, once, by
    -- update-ref guarded by the old tip, before the working tree is reset to it. A kill before
    -- that leaves the branch and its working tree as they were; one after it leaves the branch
    -- done and the tree to be reset. ref:dec/migrate-rebase
    finish headCommit tip n dropped = do
      final <- orderedTip tip
      hook <- lookupEnv "CANON_TEST_FAIL_BEFORE_UPDATE_REF"
      branch <- gitText repo [] ["symbolic-ref", "-q", "HEAD"]
      case (final, branch) of
        (Left e, _) -> pure (Refused [e])
        (_, Left e) -> pure (Refused [e])
        (Right _, _) | isJust hook -> pure (Refused ["stopped before the branch moved, as CANON_TEST_FAIL_BEFORE_UPDATE_REF asks; the branch is as it was"])
        (Right new, Right ref) -> do
          moved <- git repo [] BS.empty ["update-ref", "-m", "canon migrate --rebase", T.unpack ref, T.unpack new, T.unpack headCommit]
          case moved of
            Left e -> pure (Refused [e])
            Right _ -> do
              reset <- git repo [] BS.empty ["reset", "-q", "--hard", T.unpack new]
              pure (either (\e -> Refused [T.concat ["the branch has moved to ", T.take 10 new, ", but its working tree could not be reset: ", e, "; run git reset --hard"]]) (const (Rebased n dropped headCommit new (new /= tip))) reset)

    -- the new tip, followed by a commit that puts the ledgers in canonical order when they are not
    orderedTip tip = withTempDirectory $ \scratch -> do
      here <- getCurrentDirectory >>= \d -> canonicalizePath (if repo == "." then d else repo)
      let work = scratch </> "tree"
      added <- git repo [] BS.empty ["worktree", "add", "-q", "--detach", work, T.unpack tip]
      case added of
        Left e -> pure (Left e)
        Right _ -> do
          -- what git ignores, the grammars of .canon for one, is not in a checkout but is read
          names <- listDirectory here
          mapM_ (\nm -> do
                   present <- doesPathExist (work </> nm)
                   unless (present || nm == ".git") (createFileLink (here </> nm) (work </> nm))) names
          _ <- format work
          changed <- git work [] BS.empty ["status", "--porcelain", "--untracked-files=no"]
          result <- case changed of
            Left e -> pure (Left e)
            Right d
              | BS.null d -> pure (Right tip)
              | otherwise -> do
                  staged <- git work [] BS.empty ["add", "-u"]
                  tree <- either (pure . Left) (const (git work [] BS.empty ["write-tree"])) staged
                  case tree of
                    Left e -> pure (Left e)
                    Right t -> fmap (T.strip . TE.decodeUtf8With lenientDecode) <$> git repo [] BS.empty ["commit-tree", T.unpack (T.strip (TE.decodeUtf8 t)), "-p", T.unpack tip, "-m", "Put the ledgers in canonical order"]
          _ <- git repo [] BS.empty ["worktree", "remove", "--force", work]
          _ <- git repo [] BS.empty ["worktree", "prune"]
          pure result

    -- the configuration of the branch that was migrated, for the ledgers' paths
    ledgerConfig tree = do
      got <- git repo [] BS.empty ["cat-file", "blob", T.unpack tree ++ ":" ++ configFileName]
      pure $ case got of
        Right bytes | Right text <- TE.decodeUtf8' bytes, Right c <- parseConfig configFileName text -> c
        _ -> defaultConfig

-- A commit with the tree, the parent, and the author, the date and the message of another.
commitLike :: FilePath -> Text -> Text -> Text -> IO (Either Text Text)
commitLike repo original tree parent = do
  raw <- git repo [] BS.empty ["cat-file", "commit", T.unpack original]
  case raw of
    Left e -> pure (Left e)
    Right bytes -> do
      let (headers, rest) = BC.breakSubstring "\n\n" bytes
          message = BS.drop 2 rest
          authorLine = [BC.drop 7 l | l <- BC.lines headers, "author " `BC.isPrefixOf` l]
      case authorLine of
        [l] | (nameEnd, afterName) <- BC.breakSubstring " <" l, (emailPart, afterEmail) <- BC.break (== '>') afterName -> do
          let env =
                [ ("GIT_AUTHOR_NAME", BC.unpack nameEnd)
                , ("GIT_AUTHOR_EMAIL", BC.unpack (BS.drop 2 emailPart))
                , ("GIT_AUTHOR_DATE", BC.unpack (BC.dropWhile isSpace (BS.drop 1 afterEmail)))
                ]
          out <- git repo env message ["commit-tree", T.unpack tree, "-p", T.unpack parent]
          pure (T.strip . TE.decodeUtf8With lenientDecode <$> out)
        _ -> pure (Left (T.concat ["the commit ", original, " has no author line"]))

-- The tree a tree comes to when it is migrated, and whether the migration converted anything. It is
-- made as `canon migrate` and `canon migrate --ledgers` would on a checkout of the tree: the tree
-- is read into an index of its own and checked out in a scratch directory with that index as its
-- own, the two commands run there, and what they changed, wrote or removed is put into the index,
-- which then gives the tree. ref:dec/migrate-rebase
migrateTree :: FilePath -> [Text] -> Text -> IO (Either [Text] (Text, Bool))
migrateTree repo skips tree = withTempDirectory $ \scratch -> do
  let index = scratch </> "index"
      work = scratch </> "work"
      env = [("GIT_INDEX_FILE", index)]
  createDirectoryIfMissing True work
  prepared <- sequence <$> sequence
    [ git repo env BS.empty ["read-tree", T.unpack tree]
    , git repo env BS.empty ["checkout-index", "-a", "-f", "--prefix=" ++ work ++ "/"]
    ]
  case prepared of
    Left e -> pure (Left [e])
    Right _ -> do
      listed <- git repo env BS.empty ["ls-files", "-s", "-z"]
      case listed of
        Left e -> pure (Left [e])
        Right bytes -> do
          let entries = [(mode, sha, path) | row <- T.splitOn "\0" (TE.decodeUtf8 bytes), not (T.null row), let (meta, tabbed) = T.breakOn "\t" row, (mode : sha : _) <- [T.words meta], let path = T.unpack (T.drop 1 tabbed)]
          -- the scratch directory is a repository of its own, so that the commands find the files
          -- git tracks as they would in the checkout, from the index of the tree
          _ <- git work [] BS.empty ["init", "-q"]
          index' <- BS.readFile index
          BS.writeFile (work </> ".git" </> "index") index'
          config <- migrateDirectory False work
          case config of
            Failed _ message -> pure (Left [message])
            _ -> do
              ledgers <- migrateLedgers False skips work
              case migrationProblemsOf ledgers of
                problems@(_ : _) -> pure (Left problems)
                [] -> do
                  let converted = configConverted config || ledgersChanged ledgers
                  result <- applyChanges repo env work entries
                  pure (fmap (\t -> (t, converted)) result)
  where
    migrationProblemsOf = migrationProblems
    configConverted m = case m of
      Converted {} -> True
      RemovedRedundant {} -> True
      _ -> False

-- The files of the scratch directory that are not what the index has, put into the index, and the
-- tree of the index.
applyChanges :: FilePath -> [(String, String)] -> FilePath -> [(Text, Text, FilePath)] -> IO (Either [Text] Text)
applyChanges repo env work entries = do
  files <- walkFiles work ""
  let tracked = Map.fromList [(p, (m, s)) | (m, s, p) <- entries, m `elem` ["100644", "100755"]]
      special = Map.fromList [(p, ()) | (m, _, p) <- entries, m `notElem` ["100644", "100755"]]
      candidates = [p | p <- files, not (Map.member p special)]
  hashed <- git repo [] (BC.pack (unlines [work </> p | p <- candidates])) ["hash-object", "--no-filters", "--stdin-paths"]
  case hashed of
    Left e -> pure (Left [e])
    Right out -> do
      let shas = map T.pack (lines (BC.unpack out))
          changed = [(p, sha) | (p, sha) <- zip candidates shas, fmap snd (Map.lookup p tracked) /= Just sha]
          present = Map.fromList [(p, ()) | p <- candidates]
          removed = [p | p <- Map.keys tracked, not (Map.member p present)]
      written <- git repo [] (BC.pack (unlines [work </> p | (p, _) <- changed])) ["hash-object", "-w", "--no-filters", "--stdin-paths"]
      case written of
        Left e -> pure (Left [e])
        Right _ -> do
          let modeOf p = maybe "100644" fst (Map.lookup p tracked)
              info = BC.concat ([TE.encodeUtf8 (T.concat [modeOf p, " ", sha, "\t", T.pack p]) <> "\0" | (p, sha) <- changed] ++ ["0 0000000000000000000000000000000000000000\t" <> BC.pack p <> "\0" | p <- removed])
          updated <- if BS.null info then pure (Right BS.empty) else git repo env info ["update-index", "--add", "-z", "--index-info"]
          case updated of
            Left e -> pure (Left [e])
            Right _ -> either (Left . pure) (Right . T.strip . TE.decodeUtf8) <$> git repo env BS.empty ["write-tree"]

-- The regular files under a directory, as paths from it, the repository's own directory and the
-- symbolic links left out.
walkFiles :: FilePath -> FilePath -> IO [FilePath]
walkFiles root rel = do
  names <- listDirectory (root </> rel)
  concat
    <$> forM
      [n | n <- names, n /= ".git" || not (null rel)]
      ( \n -> do
          let here = if null rel then n else rel </> n
              full = root </> here
          link <- pathIsSymbolicLink full
          if link
            then pure []
            else do
              isDirectory <- doesDirectoryExist full
              if isDirectory then walkFiles root here else pure [here]
      )

-- Whether a path is a ledger of the configuration: one of the three, as an EDN file, or a verdict
-- file under the vetting directory.
isLedgerPath :: Config -> FilePath -> Bool
isLedgerPath config path =
  normalise path `elem` map (normalise . edn) [configDecisions config, configRegistry config, configExemptions config]
    || ((normalise (configVetting config) ++ "/") `isPrefixOf` normalise path && takeExtension path == ".edn")
  where
    edn name = if isLegacyFile name then replaceExtension name ".edn" else name

-- The three-way merge of three trees, in an index of its own: the tree of the result, or the places
-- that conflict. A path the trees agree on, or that only one changed, is resolved by git's own
-- rules; the rest is resolved here, a ledger by its entries and any other file by git's merge of
-- text. ref:dec/ledger-merge-driver
mergeTrees :: FilePath -> Config -> Text -> Text -> Text -> IO (Either [Text] Text)
mergeTrees repo config base ours theirs = withTempDirectory $ \scratch -> do
  let env = [("GIT_INDEX_FILE", scratch </> "index")]
  read' <- git repo env BS.empty ["read-tree", "-i", "-m", "--aggressive", T.unpack base, T.unpack ours, T.unpack theirs]
  case read' of
    Left e -> pure (Left [e])
    Right _ -> do
      unmerged <- git repo env BS.empty ["ls-files", "-u", "-z"]
      case unmerged of
        Left e -> pure (Left [e])
        Right bytes -> do
          let rows = [(read (T.unpack stage) :: Int, (mode, sha), T.unpack (T.drop 1 tabbed)) | row <- T.splitOn "\0" (TE.decodeUtf8 bytes), not (T.null row), let (meta, tabbed) = T.breakOn "\t" row, [mode, sha, stage] <- [T.words meta]]
              paths = Map.toAscList (Map.fromListWith (++) [(p, [(st, ms)]) | (st, ms, p) <- rows])
          resolved <- forM paths $ \(path, stages) -> resolvePath repo scratch config path (Map.fromList stages)
          let conflicts = concat [c | Left c <- resolved]
              info = BS.concat [i | Right i <- resolved]
          if not (null conflicts)
            then pure (Left conflicts)
            else do
              updated <- if BS.null info then pure (Right BS.empty) else git repo env info ["update-index", "-z", "--index-info"]
              case updated of
                Left e -> pure (Left [e])
                Right _ -> either (Left . pure) (Right . T.strip . TE.decodeUtf8) <$> git repo env BS.empty ["write-tree"]

-- One path that git left unmerged: the index line that resolves it, or why it cannot be.
resolvePath :: FilePath -> FilePath -> Config -> FilePath -> Map.Map Int (Text, Text) -> IO (Either [Text] BS.ByteString)
resolvePath repo scratch config path stages = case (Map.lookup 2 stages, Map.lookup 3 stages) of
  (Just (m2, s2), Just (m3, s3))
    | m2 /= m3 && Map.lookup 1 stages /= Nothing && fmap fst (Map.lookup 1 stages) /= Just m2 && fmap fst (Map.lookup 1 stages) /= Just m3 -> pure (conflict "the two sides give it different modes")
    | otherwise -> do
        let mode = if Just m2 == fmap fst (Map.lookup 1 stages) then m3 else m2
        base <- maybe (pure (Right BS.empty)) (blob . snd) (Map.lookup 1 stages)
        o <- blob s2
        t <- blob s3
        case (base, o, t) of
          (Right b, Right oursBytes, Right theirsBytes)
            | isLedgerPath config path -> case (TE.decodeUtf8' b, TE.decodeUtf8' oursBytes, TE.decodeUtf8' theirsBytes) of
                (Right bt, Right ot, Right tt) -> case mergeLedger bt ot tt of
                  Left reason -> pure (conflict ("cannot be merged by entry: " <> reason))
                  Right merged
                    | null (mergeConflicts merged) -> write mode (TE.encodeUtf8 (mergeText merged))
                    | otherwise -> pure (Left [T.concat [T.pack path, ": ", describe c] | c <- mergeConflicts merged])
                _ -> pure (conflict "is not UTF-8 text")
            | otherwise -> do
                let files = [("ours", oursBytes), ("base", b), ("theirs", theirsBytes)]
                forM_' files $ \(n, content) -> createDirectoryIfMissing True (scratch </> "m") >> BS.writeFile (scratch </> "m" </> n) content
                merged <- try (readProcess (proc "git" ["-C", scratch, "merge-file", "-p", "m/ours", "m/base", "m/theirs"]))
                case merged of
                  Right (ExitSuccess, out, _) -> write mode (LBS.toStrict out)
                  Right _ -> pure (conflict "both sides changed it, in places that overlap")
                  Left (e :: IOException) -> pure (Left [T.pack (show e)])
          _ -> pure (Left [T.pack path <> ": cannot be read"])
  (Just _, Nothing) -> pure (conflict (if Map.member 1 stages then "one side changed it and the other deleted it" else "cannot be resolved"))
  (Nothing, Just _) -> pure (conflict (if Map.member 1 stages then "one side deleted it and the other changed it" else "cannot be resolved"))
  (Nothing, Nothing) -> pure (Right BS.empty)
  where
    conflict why = Left [T.pack path <> ": " <> why]
    blob sha = git repo [] BS.empty ["cat-file", "blob", T.unpack sha]
    write mode bytes = do
      made <- git repo [] bytes ["hash-object", "-w", "--no-filters", "--stdin"]
      pure $ case made of
        Left e -> Left [e]
        Right sha -> Right (TE.encodeUtf8 (T.concat [mode, " ", T.strip (TE.decodeUtf8 sha), "\t", T.pack path]) <> "\0")
    forM_' xs f = mapM_ f xs
    describe c = T.concat [keyText (conflictEntry c), if conflictOurs c && conflictTheirs c then " was changed differently on both sides" else " was deleted on one side and changed on the other"]
    keyText v = case v of
      EKeyword k -> ":" <> k
      EStr t -> T.pack (show t)
      _ -> "an entry"
