-- | The lineage commands as they run in a project: read the change from git and the working tree,
-- analyse it with the registry's assertions and names, and either list the decisions or write the
-- assertion a person asked for. Everything that touches git or the registry's files is here, so
-- Canon.Lineage stays pure. ref:DEC-lineage-assertions
module Canon.Lineage.Run
  ( runLineage
  , runNameRefactor
  , analyseSpec
  ) where

import Canon.Lineage
import Canon.Cache (cacheDirectoryName)
import Canon.Lineage.Registry
import Canon.Match (defaultThresholds)
import Canon.Replay
import Canon.Replay.Extract (Extractor, loadExtractor)
import Canon.Replay.Git
import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)

-- | The delta of a change, with the green trees the matcher reads.
loadDelta :: Extractor -> FilePath -> Spec -> IO (Either Text Delta)
loadDelta extractor root spec = case spec of
  Worktree -> do
    changes <- changesOfWorktree root
    case changes of
      Left err -> pure (Left err)
      Right cs -> Right <$> replayChanges True extractor root (Just root) (CommitInfo "worktree" (Just "HEAD") "") cs
  Revision r -> do
    parent <- commitsIn root (r <> "^!") 1
    case parent of
      Left err -> pure (Left err)
      Right (c : _) -> replayCommitWith True extractor root c
      Right [] -> pure (Left ("no commit " <> r))
  Range a b -> do
    let commit = CommitInfo b (Just a) ""
    replayCommitWith True extractor root commit

-- | Analyses a change in a project directory with its registry.
analyseSpec :: FilePath -> Spec -> IO (Either Text Analysis)
analyseSpec root spec = do
  loaded <- loadExtractor root (Just cacheDirectoryName) 120
  case loaded of
    Left err -> pure (Left err)
    Right extractor -> do
      delta <- loadDelta extractor root spec
      (assertions, broken) <- readAssertions root
      (names, namesBroken) <- readRefactorNames root
      forM_ broken $ \(file, why) -> hPutStrLn stderr ("warning: " ++ file ++ " is ignored: " ++ T.unpack why)
      forM_ namesBroken $ \why -> hPutStrLn stderr ("warning: " ++ T.unpack why)
      pure $ case delta of
        Left err -> Left err
        Right d -> Right (analyse (Params defaultThresholds names assertions) (deltaOldTrees d) (deltaNewTrees d) (deltaOld d) (deltaNew d))

-- | Runs a lineage command in the current project and returns its exit code.
runLineage :: LineageCommand -> IO ExitCode
runLineage command = case command of
  LineageList spec everything -> withAnalysis spec $ \analysis -> do
    TIO.putStr (renderAnalysis (specLabel spec) everything analysis)
    pure ExitSuccess
  LineageSet spec decision verb note -> withAnalysis spec $ \analysis ->
    case findDecision analysis decision >>= \d -> assertionFor analysis d verb note of
      Left err -> failWith err
      Right assertion -> record analysis assertion
  LineageMove spec from to note -> withAnalysis spec $ \analysis -> either failWith (record analysis) (moveAssertion analysis from to note)
  LineageSplit spec from tos note -> withAnalysis spec $ \analysis -> either failWith (record analysis) (splitAssertion analysis from tos note)
  LineageMerge spec froms to note -> withAnalysis spec $ \analysis -> either failWith (record analysis) (mergeAssertion analysis froms to note)
  LineageUnset spec ident -> do
    removed <- removeAssertions "." ident
    case removed of
      Left err -> failWith err
      Right (_ : _) -> do
        TIO.putStrLn ("withdrew " <> ident)
        pure ExitSuccess
      Right [] -> withAnalysis spec $ \analysis -> case findDecision analysis ident of
        Left _ -> failWith ("no assertion file or decision " <> ident)
        Right d
          | null (decisionAsserted d) -> failWith ("decision " <> decisionId d <> " is derived, not asserted; there is nothing to withdraw")
          | otherwise -> do
              results <- mapM (removeAssertions ".") (decisionAsserted d)
              case sequence results of
                Left err -> failWith err
                Right names -> TIO.putStrLn ("withdrew " <> T.intercalate ", " (map (T.take 12) (concat names))) >> pure ExitSuccess
  where
    record _ assertion = do
      hash <- writeAssertion "." assertion
      TIO.putStrLn ("wrote " <> T.pack (edgesDirectory "." ++ "/" ++ T.unpack hash ++ ".edn"))
      TIO.putStrLn ("withdraw it with: canon lineage unset " <> T.take 12 hash)
      pure ExitSuccess

withAnalysis :: Spec -> (Analysis -> IO ExitCode) -> IO ExitCode
withAnalysis spec continue = do
  analysed <- analyseSpec "." spec
  case analysed of
    Left err -> failWith err
    Right analysis -> continue analysis

failWith :: Text -> IO ExitCode
failWith err = TIO.hPutStrLn stderr err >> pure (ExitFailure 1)

-- | Records the author's name for a refactor signature in the registry.
runNameRefactor :: Text -> Text -> IO ExitCode
runNameRefactor signature name
  | T.null (T.strip name) = failWith "a refactor name is not empty"
  | otherwise = do
      writeRefactorName "." signature name
      TIO.putStrLn ("named " <> signature <> " as " <> name <> " in " <> T.pack (refactorNamesPath "."))
      pure ExitSuccess
