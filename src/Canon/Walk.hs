-- | The walk finds supported files and stops at nested projects and ignored directories, so a check
-- never reads what is not the project's own.
module Canon.Walk
  ( Walked (..)
  , findSupportedFiles
  , walkProject
  , walkProjectExcluding
  , WalkRules (..)
  , walkProjectWith
  , withoutBinary
  , splitBinary
  , grammarExtension
  ) where

import Canon.Config (configFileName)
import Canon.IR.Classify (isBinaryFile)
import Canon.Ignore (IgnorePattern, isIgnored, isIncluded, mayIncludeBelow)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import Data.List (sort)
import System.FilePath (splitDirectories, takeExtension, (</>))

-- | The files found and the nested projects skipped.
data Walked = Walked
  { walkedFiles :: [FilePath]
  , walkedProjects :: [FilePath]
  }
  deriving (Eq, Show)

-- | The extension of grammar files, which every project supports.
grammarExtension :: String
grammarExtension = ".g4"

-- | The walk without its binary files, which the repository IR leaves out whatever their names say:
-- a NUL byte in the first 8 KB, or bytes that are not UTF-8. ref:dec/opaque-files
withoutBinary :: Walked -> IO Walked
withoutBinary walked = fst <$> splitBinary walked

-- | The walk without its binary files, and those files apart, so that a caller can say that it
-- skipped them. ref:dec/opaque-files
splitBinary :: Walked -> IO (Walked, [FilePath])
splitBinary walked = do
  flags <- mapM isBinaryFile (walkedFiles walked)
  pure (walked {walkedFiles = [f | (f, False) <- zip (walkedFiles walked) flags]}, [f | (f, True) <- zip (walkedFiles walked) flags])

-- | Finds files by extension under a directory, honouring ignores.
findSupportedFiles :: [IgnorePattern] -> FilePath -> IO [FilePath]
findSupportedFiles patterns root = walkedFiles <$> walkProject patterns ((== grammarExtension) . takeExtension) configFileName root

-- | Walks a project root, keeping the files the predicate accepts by name and stopping at
-- directories that hold their own configuration.
walkProject :: [IgnorePattern] -> (FilePath -> Bool) -> FilePath -> FilePath -> IO Walked
walkProject = walkProjectExcluding Set.empty

-- | Walks a project root as walkProject does, also skipping the paths given, as segments from the
-- root: those git ignores, so a project's generated files need not be listed twice.
-- ref:dec/honour-gitignore
walkProjectExcluding :: Set [Text] -> [IgnorePattern] -> (FilePath -> Bool) -> FilePath -> FilePath -> IO Walked
walkProjectExcluding excluded patterns = walkProjectWith (WalkRules excluded patterns [] [])

-- | What a walk leaves out and what it takes back. A path is left out when git ignores it, when the
-- patterns of the walk ignore it (the built-in directories that never hold a project's own sources,
-- and the project's :ignore), unless the project's :include opts it back in, and an opt-in never
-- reaches a path the project's own :ignore names, nor one git ignores. ref:dec/include-opt-in
data WalkRules = WalkRules
  { rulesGitIgnored :: Set [Text]
  , rulesPatterns :: [IgnorePattern]
  , rulesIgnore :: [IgnorePattern]
  , rulesInclude :: [IgnorePattern]
  }

-- | Walks a project root under rules. A directory that the patterns skip is still read when an include
-- pattern could name something below it, and each file below is then judged on its own, so one file
-- deep in a skipped directory can be opted in and its neighbours stay out.
walkProjectWith :: WalkRules -> (FilePath -> Bool) -> FilePath -> FilePath -> IO Walked
walkProjectWith rules supported marker root = go []
  where
    excluded = rulesGitIgnored rules
    go relative = do
      let directory = joined relative
      entries <- sort <$> listDirectory directory
      results <- mapM (visit relative) entries
      pure (Walked (concatMap walkedFiles results) (concatMap walkedProjects results))
    skipped isDirectory segments =
      isIgnored (rulesPatterns rules) isDirectory segments
        && not (isIncluded (rulesInclude rules) isDirectory segments && not (isIgnored (rulesIgnore rules) isDirectory segments))
    visit relative entry = do
      let relative' = relative ++ [entry]
          segments = map T.pack (concatMap splitDirectories relative')
          path = joined relative'
      isDirectory <- doesDirectoryExist path
      if isDirectory
        then
          if Set.member segments excluded || (skipped True segments && not (readsBelow segments))
            then pure (Walked [] [])
            else do
              nested <- doesFileExist (path </> marker)
              if nested then pure (Walked [] [path]) else go relative'
        else
          pure
            ( Walked
                [ path
                | supported entry
                , not (skipped False segments)
                , not (Set.member segments excluded)
                ]
                []
            )
    -- A skipped directory is read only for what an include could name in it, never for what the
    -- project's own :ignore keeps out.
    readsBelow segments = mayIncludeBelow (rulesInclude rules) segments && not (isIgnored (rulesIgnore rules) True segments)
    joined relative = if null relative then root else root </> foldr1 (</>) relative
