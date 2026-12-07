-- | What a repository needs for git to merge the ledgers by entry: the lines of .gitattributes that
-- give each ledger path the merge driver `canon-ledger`, which the repository carries, and the git
-- configuration that says what the driver runs, which a repository cannot carry and each clone sets
-- once (`canon setup-git`). The lines are written by `canon migrate` and `canon migrate --ledgers`,
-- added to a .gitattributes that is there and never removing a line of it, and the hint of
-- `canon check` says when a clone has the lines and not the configuration. ref:dec/ledger-merge-driver
module Canon.Git.Attributes
  ( driverName
  , ledgerAttributeLines
  , extendAttributes
  , writeAttributes
  , driverConfigured
  , attributesNameDriver
  , setupGit
  , driverCommand
  ) where

import Canon.Config (Config (..))
import Canon.Git.Provider (renderGitError)
import Canon.Git.Shell (runGit)
import Canon.Ledger.Edn (isLegacyFile)
import Control.Monad (when)
import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist)
import System.FilePath (replaceExtension, (</>))

-- | The name of the merge driver, in .gitattributes and in git's configuration.
driverName :: Text
driverName = "canon-ledger"

-- | What git runs for the driver: the files of the merge, the ancestor, ours and theirs, and the
-- path being merged.
driverCommand :: Text
driverCommand = "canon merge-ledger %O %A %B %P"

-- | The lines of .gitattributes for the ledgers a configuration names, as EDN files: the three
-- ledgers by path and the vetting directory by pattern. A name that still ends in .yaml is the EDN
-- file it becomes. This is the pure renderer a tool that writes a project's first canon.edn calls
-- to write its .gitattributes. ref:dec/ledger-merge-driver
ledgerAttributeLines :: Config -> [Text]
ledgerAttributeLines config =
  [ T.pack path <> " merge=" <> driverName
  | path <- map edn [configDecisions config, configRegistry config, configExemptions config] ++ [dropSlash (configVetting config) </> "**" </> "*.edn"]
  ]
  where
    edn name = if isLegacyFile name then replaceExtension name ".edn" else name
    dropSlash = reverse . dropWhile (== '/') . reverse

-- | The text of a .gitattributes with the lines it lacks added at the end, or Nothing when it has
-- them all. A line is there when it has the same words, so the lines of the file are kept as they
-- are and the command can run again.
extendAttributes :: [Text] -> Text -> Maybe Text
extendAttributes wanted existing
  | null missing = Nothing
  | otherwise = Just (separated <> T.unlines missing)
  where
    have = map T.words (T.lines existing)
    missing = [l | l <- wanted, T.words l `notElem` have]
    separated
      | T.null existing || "\n" `T.isSuffixOf` existing = existing
      | otherwise = existing <> "\n"

-- | Adds the lines to the .gitattributes of a directory, creating it, and says whether it changed.
-- With a check nothing is written.
writeAttributes :: Bool -> FilePath -> [Text] -> IO Bool
writeAttributes check directory wanted = do
  let path = directory </> ".gitattributes"
  present <- doesFileExist path
  existing <- if present then TIO.readFile path else pure ""
  case extendAttributes wanted existing of
    Nothing -> pure False
    Just text -> do
      when (not check) (TIO.writeFile path text)
      pure True

-- | Whether the .gitattributes of a directory gives any path the driver.
attributesNameDriver :: FilePath -> IO Bool
attributesNameDriver directory = do
  let path = directory </> ".gitattributes"
  present <- doesFileExist path
  if present then any (("merge=" <> driverName) `elem`) . map T.words . T.lines <$> TIO.readFile path else pure False

-- | Whether git's configuration, for the repository of a directory, says what the driver runs.
driverConfigured :: FilePath -> IO Bool
driverConfigured directory = do
  got <- runGit directory ["config", "--get", "merge." <> T.unpack driverName <> ".driver"]
  pure (either (const False) (not . T.null . T.strip) got)

-- | Sets the driver in the configuration of the repository of a directory, which is local to it.
-- Running it again sets the same two values.
setupGit :: FilePath -> IO (Either Text ())
setupGit directory = do
  a <- runGit directory ["config", "merge." <> T.unpack driverName <> ".driver", T.unpack driverCommand]
  b <- runGit directory ["config", "merge." <> T.unpack driverName <> ".name", "canon ledger merge by entry"]
  pure $ case (a, b) of
    (Right _, Right _) -> Right ()
    (Left e, _) -> Left (renderGitError e)
    (_, Left e) -> Left (renderGitError e)
