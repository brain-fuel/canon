-- | The command line is the only surface a user touches, so every subcommand is named and dispatched
-- here and nowhere else. ref:dec/decision-ledger ref:dec/comment-vetting
module Canon
  ( Command (..)
  , Scope (..)
  , parseCommand
  , runCommand
  , runCanon
  , dispatch
  , usage
  , version
  , renderLedger
  , renderSite
  ) where

import Canon.Antlr4.Interpret
import Canon.Antlr4.Parse (hPutParseTree)
import Canon.Antlr4.Syntax (Name (..))
import Canon.Decisions
import Canon.Diff (Scoped (..), scopedSurvey)
import Canon.Snapshot (SideSpec (..), parseSide, resolveSideNamed)
import Canon.Extract.Grammar (Extraction (..))
import Canon.Config (Config (..), LedgerOrder (..), Tax (..), Taxes (..), configFileName, defaultConfig, parseLedgerOrder)
import Canon.Config.Read (readConfigFile)
import Canon.Edn.Value (Value (..))
import Canon.Git.Attributes (attributesNameDriver, driverConfigured, ledgerAttributeLines, setupGit, writeAttributes)
import Canon.Ledger.Merge (EntryConflict (..), LedgerMerge (..), mergeLedger, wholeFileConflict)
import Canon.Migrate.Rebase (RebaseOutcome (..), rebaseOnto, renderRebase)
import Control.Monad (when)
import System.Directory (withCurrentDirectory)
import Canon.Format (Form (..))
import Canon.Edn.Decode (renderDecodeError)
import Canon.Edn.Value (readEdnLocated)
import Canon.Fidelity (ReorderEntry (..), reorderableNameText)
import Canon.Fidelity.Defaults (Default (..), defaultTables)
import Canon.Fidelity.Describe (Effective (..), Source (..), effectiveEdn, effectiveJson, effectiveTable, parserRules, heldMessages, checkReorderable, applicableSet, switchOffErrors, renderEffective)
import Control.Exception (IOException, catch)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import qualified Data.Set as Set
import Canon.Git.Commit (CommitHash (..), Person (..))
import Canon.Model
import Canon.Vetting (applyAssessments, attention, materialFindings)
import Canon.Model.Finding (Finding (..), Severity (..), findingKey, findingPending, findingSeverity, renderFinding)
import Canon.Model.Yaml (encodeModel)
import Canon.Project
import Canon.Folio (Block (..), Document (..))
import Canon.Migrate (Migration (..), migrateDirectory, renderMigration)
import Canon.Migrate.Ledgers (LedgersMigration (..), migrateLedgersFrom, renderLedgersMigration)
import Canon.Registry (Reference (..), Registry (..))
import Canon.IR.Edn (printIr, readIr)
import Canon.Lineage (LineageCommand, parseLineage)
import Canon.Lineage.Run (runLineage, runNameRefactor)
import Canon.IR.Green (render)
import Canon.Highlight (classifierFor, highlightLines, plainLines)
import Canon.Profile (Embedding (..), GrammarSource (..), Profile (..))
import Canon.Weave (Highlight, pagePath, renderIndex, renderPage)
import Canon.Tangle (Tangled (..))
import Canon.Version (canonVersion, renderVersion)
import Canon.Walk (Walked (..))
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, sortOn)
import Data.Ord (Down (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.Directory (createDirectoryIfMissing, doesFileExist, getCurrentDirectory)
import System.FilePath (normalise, takeDirectory, takeFileName, (</>))
import System.IO (stderr, stdout)

-- | One constructor per subcommand so that parsing arguments and running them are separate steps
-- that tests can exercise without a process.
data Command
  = CommandVersion
  | CommandModel FilePath
  | CommandCheck (Maybe FilePath)
  | CommandCheckScoped Scope (Maybe FilePath)
  | CommandFiles (Maybe FilePath)
  | CommandParse FilePath FilePath Text FilePath
  | CommandParseCombined FilePath Text FilePath
  | CommandDecisions
  | CommandIngest
  | CommandVet
  | CommandVetScoped Scope
  | CommandTangle Bool Bool [FilePath]
  | CommandSite FilePath
  | CommandSpit FilePath
  | CommandSlurp FilePath
  | CommandLineage LineageCommand
  | CommandNameRefactor Text Text
  | CommandFmt Bool (Maybe LedgerOrder) [FilePath]
  | CommandMigrate Bool FilePath
  | CommandMigrateLedgers Bool [Text] (Maybe String) FilePath
  | CommandMigrateRebase [Text] String FilePath
  | CommandMergeLedger FilePath FilePath FilePath (Maybe FilePath)
  | CommandSetupGit
  | CommandDescribeFidelity Text FidelityFormat
  | CommandUsage
  deriving (Eq, Show)

-- | How `canon describe --fidelity` prints a table. ref:dec/fidelity-tables
data FidelityFormat = FidelityText | FidelityJson | FidelityEdn
  deriving (Eq, Show)

-- | The two sides a check or vet is scoped to: the earlier and the later. ref:dec/check-diff-scope
data Scope = Scope SideSpec SideSpec
  deriving (Eq, Show)

-- | The version string a user sees, derived from the one source of the version so it cannot drift.
-- ref:dec/version-duplication
version :: String
version = "canon " ++ canonVersion

-- | Pure argument parsing, so unknown or malformed arguments are a value rather than an exit.
parseCommand :: [String] -> Command
parseCommand arguments = case arguments of
  ["version"] -> CommandVersion
  ["model", path] -> CommandModel path
  ("check" : rest)
    | "--all" `elem` rest, [] <- filter isFlag (filter (/= "--all") rest), length (filter (/= "--all") rest) <= 1 ->
        CommandCheck (case filter (/= "--all") rest of { [path] -> Just path; _ -> Nothing })
    | Just (scope, paths) <- scoped rest, length paths <= 1 ->
        CommandCheckScoped scope (case paths of { [path] -> Just path; _ -> Nothing })
  ["files"] -> CommandFiles Nothing
  ["files", path] -> CommandFiles (Just path)
  ["parse", lexer, parser, start, path] -> CommandParse lexer parser (T.pack start) path
  ["parse", grammar, start, path] -> CommandParseCombined grammar (T.pack start) path
  ["decisions"] -> CommandDecisions
  ["ingest"] -> CommandIngest
  ["vet", "--all"] -> CommandVet
  ("vet" : rest) | Just (scope, []) <- scoped rest -> CommandVetScoped scope
  ("tangle" : rest) | all known (filter isFlag rest) -> CommandTangle ("--check" `elem` rest) ("--manifest" `elem` rest) (filter (not . isFlag) rest)
  ["site", out] -> CommandSite out
  ["spit", "--view", "ir", path] -> CommandSpit path
  ["slurp", "--view", "ir", path] -> CommandSlurp path
  ["name-refactor", signature, name] -> CommandNameRefactor (T.pack signature) (T.pack name)
  (word : _) | word `elem` ["lineage", "move", "split", "merge"], Just c <- parseLineage arguments -> CommandLineage c
  ("fmt" : rest) | Just (check, order, paths) <- fmtArguments rest -> CommandFmt check order paths
  ("migrate" : rest) | Just (onto, rest') <- rebaseArguments rest -> case migrateArguments rest' of
    Just (False, False, skips, Nothing, directory) -> CommandMigrateRebase (map T.pack skips) onto directory
    Just (True, False, skips, Nothing, directory) -> CommandMigrateRebase (map T.pack skips) onto directory
    _ -> CommandUsage
  ("migrate" : rest) | Just (ledgers, check, skips, revision, directory) <- migrateArguments rest -> if ledgers then CommandMigrateLedgers check (map T.pack skips) revision directory else CommandMigrate check directory
  [ "merge-ledger", ancestor, ours, theirs ] -> CommandMergeLedger ancestor ours theirs Nothing
  [ "merge-ledger", ancestor, ours, theirs, path ] -> CommandMergeLedger ancestor ours theirs (Just path)
  ["setup-git"] -> CommandSetupGit
  ["describe", "--fidelity", lang] -> CommandDescribeFidelity (T.pack lang) FidelityText
  ["describe", "--fidelity", lang, "--json"] -> CommandDescribeFidelity (T.pack lang) FidelityJson
  ["describe", "--fidelity", lang, "--edn"] -> CommandDescribeFidelity (T.pack lang) FidelityEdn
  _ -> CommandUsage
  where
    isFlag = ("--" `isPrefixOf`)
    -- fmt: --check, --order fan-in|recency, and files or directories
    fmtArguments = goFmt False Nothing []
      where
        goFmt check order paths arguments' = case arguments' of
          [] -> Just (check, order, reverse paths)
          ("--check" : more) -> goFmt True order paths more
          ("--order" : word : more) | Just o <- parseLedgerOrder (T.pack word) -> goFmt check (Just o) paths more
          (flag : _) | isFlag flag -> Nothing
          (path : more) -> goFmt check order (path : paths) more
    known f = f `elem` ["--check", "--manifest"]
    -- migrate --rebase <onto>: the revision, and the other arguments without it
    rebaseArguments arguments' = case break (== "--rebase") arguments' of
      (before, "--rebase" : onto : after) | not (isFlag onto) -> Just (onto, before ++ after)
      _ -> Nothing
    -- migrate: --ledgers, --check, any number of --skip patterns, and at most one directory
    migrateArguments = goMigrate False False [] Nothing []
      where
        goMigrate ledgers check skips revision directories arguments' = case arguments' of
          [] | not ledgers && (not (null skips) || revision /= Nothing) -> Nothing
          [] -> case directories of
            [] -> Just (ledgers, check, reverse skips, revision, ".")
            [directory] -> Just (ledgers, check, reverse skips, revision, directory)
            _ -> Nothing
          ("--ledgers" : more) -> goMigrate True check skips revision directories more
          ("--check" : more) -> goMigrate ledgers True skips revision directories more
          ("--skip" : pattern : more) -> goMigrate ledgers check (pattern : skips) revision directories more
          ("--from" : rev : more) | revision == Nothing -> goMigrate ledgers check skips (Just rev) directories more
          (flag : _) | isFlag flag -> Nothing
          (directory : more) -> goMigrate ledgers check skips revision (directory : directories) more
    -- --base and --head name the sides; --staged and --unstaged are the two everyday ones. With
    -- no --base the earlier side is the last release, and with no --head the later is the
    -- working tree. ref:dec/check-since-release
    scoped = go Nothing Nothing []
      where
        go base later paths arguments' = case arguments' of
          [] -> Just (Scope (maybe SpecRelease id base) (maybe SpecWorkTree id later), reverse paths)
          ("--base" : side : more) -> go (Just (parseSide (T.pack side))) later paths more
          ("--head" : side : more) -> go base (Just (parseSide (T.pack side))) paths more
          ("--staged" : more) -> go (Just (SpecRevision "HEAD")) (Just SpecIndex) paths more
          ("--unstaged" : more) -> go (Just SpecIndex) (Just SpecWorkTree) paths more
          (flag : _) | isFlag flag -> Nothing
          (path : more) -> go base later (path : paths) more

-- | The pure part of running a command, kept for the tests that check usage text without side
-- effects.
dispatch :: [String] -> String
dispatch arguments = case parseCommand arguments of
  CommandVersion -> version
  _ -> usage

-- | Usage text lives beside the parser so that a subcommand cannot exist without a line describing
-- it.
usage :: String
usage =
  unlines
    [ "canon - canonical project documentation"
    , ""
    , "Usage:"
    , "  canon version"
    , "  canon model <file>                                    emit the canonical model of a file as YAML"
    , "  canon check [<path>]                                  report the findings on what changed since the last release (the newest tag matching canon.edn's releases, v* by default, that HEAD holds), and fail if any is failing"
    , "  canon check --all [<file or directory>]               report the findings of every supported file under the directory or the current one"
    , "  canon check --base <side> [--head <side>] [<path>]   report the findings on what changed from one side to the other; a side is a revision, :release (the default --base), :index or :worktree (the default --head)"
    , "  canon check --staged | --unstaged [<path>]            the same from HEAD to the index, or from the index to the working tree"
    , "  canon files [<directory>]                             list the supported files check would visit"
    , "  canon parse <lexer.g4> <parser.g4> <rule> <file>      parse a file with an interpreted grammar pair"
    , "  canon parse <grammar.g4> <rule> <file>                parse a file with an interpreted combined grammar"
    , "  canon decisions                                       list the decision ledger, open decisions first"
    , "  canon ingest                                          record every canonical comment of the project as pending in the vetting file"
    , "  canon vet [--base <side> [--head <side>] | --staged | --unstaged | --all]   list the changed canonical material that needs a human verdict, with its text, since the last release by default, or all of it"
    , "  canon tangle [--check] [--manifest] [<page>...]       write every source the project's Folio pages tangle to, or with --check report the stale ones; --manifest lists the blocks"
    , "  canon spit --view ir <file>                           print the file's lossless tree as canonical EDN, to standard output only"
    , "  canon slurp --view ir <file.edn>                      read that EDN back, check its hashes, and print the file it holds"
    , "  canon lineage [<rev>|<rev>..<rev>|--worktree] [--all]  list the matcher's decisions for a change, each with an id and its evidence; a unit that did not change is left out unless --all"
    , "  canon lineage set <id> continues <unit>|new|ended|distinct [<unit>]|derives <unit>  assert the answer to a decision, in canonical_registry/edges (--in <change>, --note <why>)"
    , "  canon lineage unset <id>                              withdraw an assertion, named by its file or by the decision it settled; deleting the file does the same"
    , "  canon move <old-unit> <new-unit>                      assert that the old unit continues as the new one"
    , "  canon split <old-unit> <new-unit>...                  assert that the old unit ended and the new ones came from it"
    , "  canon merge <old-unit>... into <new-unit>             assert that the first old unit continues as the new one and the rest end into it"
    , "  canon name-refactor <signature> <name>                record your name for a refactor shape, such as inline·params, in canonical_registry/names/refactors.edn"
    , "  canon fmt [--check] [--order fan-in|recency] [<file or directory>...]  write each file of an adopted family in its canonical form: the ledgers and canon.edn always, and the languages canon.edn names under :adopt, reordering only the sets of siblings the language's fidelity table declares reorderable (newspaper order, section 5 of the repository IR). A ledger is ordered by most cited first and then by key (fan-in, the default), or open first and then newest decided (recency); --order overrides :ledger-order. A file whose canonical form cannot be written safely is refused and left as it is, and a file that does not parse is reported with its syntax errors. With --check nothing is written and the exit is non-zero if any file would change. canon check fails on an adopted file that is not in canonical form, naming the file and this command"
    , "  canon migrate [--check] [<directory>]                 convert the directory's canon.yaml to canon.edn, which canon 0.4.0 reads instead, and remove canon.yaml once canon.edn reads back as the same configuration; with --check report what would change and fail if anything would"
    , "  canon migrate --ledgers [--check] [--skip <pattern>]... [--from <rev>] [<directory>]  convert the YAML ledgers and verdict files to EDN, each key a keyword (dec/x, req/x, ref/x), remove the YAML, and write the ids that cite a decision or a requirement in the new form, DEC-name as dec/name, in every tracked text file, apart from those a pattern skips; where an EDN ledger is there already merge the YAML into it, and with --from read the YAML at a revision, which carries what a branch added after a rebase (docs/reference/ledgers.md)"
    , "  canon migrate --rebase <onto> [--skip <pattern>]... [<directory>]  bring the current branch, made before the migration, onto <onto>, which has migrated: each commit since they diverged is replayed with its tree and its parent's migrated the same way, the ledgers merged by entry, and the author, date and message kept; the ledgers are then put in canonical order. It refuses a working tree that is not clean, a branch that has migrated already and a merge commit, and on a conflict lists every one and changes nothing (docs/reference/ledgers.md)"
    , "  canon merge-ledger <ancestor> <ours> <theirs> [<path>]   git's merge driver for the ledgers, which merges by entry, writes the result to <ours> and exits 1 when an entry conflicts, with markers around it; `canon setup-git` sets it up in a clone (docs/reference/ledgers.md)"
    , "  canon setup-git                                       set the merge driver canon-ledger in this clone's git configuration, and add the lines that use it to .gitattributes, idempotently"
    , "  canon describe --fidelity <language> [--json|--edn]   print the fidelity table of a language: what each kind of value does in the format and which sets of siblings may be reordered, the default of its grammar merged with the project's own, and fail if a reorderable set names a rule the grammar does not have"
    , "  canon site <directory>                                render the project's Folio pages under docs/ to a static site in the directory"
    ]

-- | The process entry point: arguments in, exit code out, with every effect inside runCommand.
runCanon :: IO ()
runCanon = getArgs >>= runCommand . parseCommand >>= exitWith

-- | Runs one command and returns its exit code, so that failing findings and errors fail the process
-- the way a build step expects.
runCommand :: Command -> IO ExitCode
runCommand command = case command of
  CommandVersion -> putStrLn version >> pure ExitSuccess
  CommandUsage -> putStr usage >> pure ExitSuccess
  CommandModel path -> withProject $ \project -> do
    extracted <- extractFile project path
    case extracted of
      Left err -> report err >> pure (ExitFailure 1)
      Right extraction -> do
        assessments <- projectAssessments project
        mapM_ (report . renderFinding) (extractionFindings extraction)
        BS.putStr (encodeModel (applyAssessments assessments (extractionModel extraction)))
        pure ExitSuccess
  CommandCheck target -> withProject $ \project -> do
    skipped <- projectBinaryFiles project target
    mapM_ (TIO.putStrLn . renderSkippedBinary) skipped
    (findings, summary) <- checkProjectSummarised project target
    TIO.putStrLn (renderRoundTripSummary summary)
    exit <- reportFindings project findings
    (mistakes, infos) <- reorderableProblems project
    mapM_ report mistakes
    mapM_ report infos
    mapM_ report =<< mergeDriverHint
    pure (if null mistakes then exit else ExitFailure 1)
  CommandCheckScoped scope target -> withScope scope target $ \project scoped -> do
    skipped <- projectBinaryFiles project target
    mapM_ (TIO.putStrLn . renderSkippedBinary) skipped
    exit0 <- reportFindings project (scopedFindings scoped)
    (mistakes, infos) <- reorderableProblems project
    mapM_ report mistakes
    mapM_ report infos
    let exit = if null mistakes then exit0 else ExitFailure 1
    TIO.putStrLn (T.concat ["info: ", T.pack (show (scopedOutside scoped)), " findings outside the diff and ", T.pack (show (scopedResolved scoped)), " resolved by it; canon check --all reports every finding"])
    pure exit
  CommandIngest -> withProject $ \project -> do
    (path, total, files, fresh, dropped, failures) <- ingestProject project
    putStrLn (path ++ ": " ++ show (length fresh) ++ " pieces of canonical material recorded as pending, " ++ show (length dropped) ++ " pending rows of material that no longer exists dropped, " ++ show total ++ " entries in " ++ show files ++ " files")
    mapM_ (report . ("not read, so its comments are not recorded: " <>)) failures
    pure (if null failures then ExitSuccess else ExitFailure 1)
  CommandVetScoped scope -> withScope scope Nothing $ \_ scoped -> do
    let items = [(f, findingKey f >>= (`Map.lookup` scopedTexts scoped)) | f <- scopedFindings scoped, attention f]
    mapM_ (TIO.putStr . renderAttention) items
    TIO.putStrLn (T.pack (show (length items)) <> " pieces of changed canonical material need a verdict")
    pure (if null items then ExitSuccess else ExitFailure 1)
  CommandVet -> withProject $ \project -> do
    items <- vetProject project
    mapM_ (TIO.putStr . renderAttention) items
    TIO.putStrLn (T.pack (show (length items)) <> " pieces of canonical material need a verdict")
    pure (if null items then ExitSuccess else ExitFailure 1)
  CommandFiles target -> withProject $ \project -> do
    walked <- projectFiles project target
    mapM_ putStrLn (walkedFiles walked)
    mapM_ (\d -> putStrLn (d ++ "  (nested project)")) (walkedProjects walked)
    pure ExitSuccess
  CommandTangle check manifest paths -> withProject $ \project -> do
    result <- tangleProject project paths
    case result of
      Left err -> report err >> pure (ExitFailure 1)
      Right (_, tangled, findings) -> do
        mapM_ (TIO.putStrLn . renderFinding) findings
        if manifest
          then do
            mapM_ (\t -> mapM_ (\(b, (from, to)) -> TIO.putStrLn (T.concat ["- {doc: ", T.pack (blockSource b), ", line: ", T.pack (show (blockLine b)), ", name: ", blockName b, ", part: ", if blockIsPart b then "true" else "false", ", file: ", T.pack (tangledPath t), ", from: ", T.pack (show from), ", to: ", T.pack (show to), "}"])) (zip (tangledBlocks t) (tangledRanges t))) tangled
            pure (if null findings then ExitSuccess else ExitFailure 1)
          else do
            stale <- mapM (writeTangled project check) tangled
            pure (if null findings && not (or stale) then ExitSuccess else ExitFailure 1)
  CommandSpit path -> withProject $ \project -> do
    result <- greenOfProjectFile project path
    case result of
      Left err -> report err >> pure (ExitFailure 1)
      Right Nothing -> report (T.pack path <> ": binary file, not part of the IR") >> pure (ExitFailure 1)
      Right (Just green) -> BS.putStr (TE.encodeUtf8 (printIr green)) >> pure ExitSuccess
  CommandFmt check order targets -> withProject $ \project -> runFmt project check order targets
  CommandMigrateLedgers check skips revision directory -> do
    migration <- migrateLedgersFrom revision check skips directory
    case migrationProblems migration of
      [] -> do
        mapM_ TIO.putStrLn (renderLedgersMigration check migration)
        let changed = not (null (migratedLedgers migration) && null (migratedMerges migration) && migratedVerdictFiles migration == 0 && not (migratedConfig migration) && null (migratedFiles migration))
        pure (if check && changed then ExitFailure 1 else ExitSuccess)
      problems -> mapM_ report problems >> pure (ExitFailure 1)
  CommandMigrate check directory -> do
    migration <- migrateDirectory check directory
    case migration of
      Failed {} -> report (renderMigration check migration) >> pure (ExitFailure 1)
      NothingToMigrate -> TIO.putStrLn (renderMigration check migration) >> pure ExitSuccess
      _ -> do
        TIO.putStrLn (renderMigration check migration)
        -- the ledgers get the merge driver of git, which keeps them merged by entry
        written <- if check then pure False else addDriverLines directory
        when written (TIO.putStrLn "added the merge driver canon-ledger to .gitattributes for the ledgers; `canon setup-git` sets it in this clone's git configuration")
        pure (if check then ExitFailure 1 else ExitSuccess)
  CommandMigrateRebase skips onto directory -> do
    outcome <- withCurrentDirectory directory (rebaseOnto skips (\dir -> withCurrentDirectory dir (withProject (\project -> runFmt project False Nothing []) >>= \code -> pure (code == ExitSuccess))) "." onto)
    mapM_ (\l -> (case outcome of { Stopped _ -> report; Refused _ -> report; _ -> TIO.putStrLn }) l) (renderRebase outcome)
    pure (case outcome of { Rebased {} -> ExitSuccess; NothingToRebase _ -> ExitSuccess; _ -> ExitFailure 1 })
  CommandMergeLedger ancestor ours theirs _ -> runMergeLedger ancestor ours theirs
  CommandSetupGit -> do
    done <- setupGit "."
    case done of
      Left problem -> report problem >> pure (ExitFailure 1)
      Right () -> do
        written <- addDriverLines "."
        TIO.putStrLn "set merge.canon-ledger.driver and merge.canon-ledger.name in this repository's git configuration"
        when written (TIO.putStrLn "added the merge driver canon-ledger to .gitattributes for the ledgers")
        pure ExitSuccess
  CommandDescribeFidelity lang format -> runDescribeFidelity lang format
  CommandSlurp path -> do
    bytes <- BS.readFile path
    case TE.decodeUtf8' bytes of
      Left err -> report (T.pack (path ++ ": not UTF-8: " ++ show err)) >> pure (ExitFailure 1)
      Right text -> case readIr text of
        Left err -> report (T.pack path <> ": " <> err) >> pure (ExitFailure 1)
        Right green -> BS.putStr (TE.encodeUtf8 (render green)) >> pure ExitSuccess
  CommandLineage c -> runLineage c
  CommandNameRefactor signature name -> runNameRefactor signature name
  CommandSite out -> withProject $ \project -> do
    here <- getCurrentDirectory
    result <- renderSite project (T.pack (takeFileName here)) out
    case result of
      Left err -> report err >> pure (ExitFailure 1)
      Right pages -> putStrLn (show pages ++ " pages under " ++ out) >> pure ExitSuccess
  CommandParse lexer parser start path -> loadInterpreter lexer parser >>= runParse start path
  CommandParseCombined grammar start path -> loadCombinedInterpreter grammar >>= runParse start path
  CommandDecisions -> withProject $ \project -> do
    assessments <- projectAssessments project
    let config = projectConfig project
        states = case projectVetting project of
          Nothing -> Map.empty
          Just vetting -> Map.fromList (mapMaybe materialState (materialFindings (configVersion config) vetting assessments (projectLedger project) (projectRegistry project)))
        signed = Map.mapMaybe signOffText (Map.fromList [(k, a) | (LedgerKey k, a) <- Map.toList assessments])
    TIO.putStr (renderLedger (projectLedger project) (Map.union states signed))
    pure ExitSuccess

-- | The hint `canon check` gives when .gitattributes gives the ledgers the merge driver and this
-- clone's git configuration does not say what the driver runs, so that git would merge them as text.
-- ref:dec/ledger-merge-driver
mergeDriverHint :: IO [Text]
mergeDriverHint = do
  named <- attributesNameDriver "."
  configured <- if named then driverConfigured "." else pure True
  pure ["info: .gitattributes gives the ledgers the merge driver canon-ledger, and this clone's git configuration does not set it, so git merges them as text; run `canon setup-git`" | not configured]

-- | The lines of .gitattributes that give the ledgers of the directory's project the merge driver,
-- added to the file, and whether any was added. A directory with no configuration has the
-- defaults. ref:dec/ledger-merge-driver
addDriverLines :: FilePath -> IO Bool
addDriverLines directory = do
  present <- doesFileExist (directory </> configFileName)
  config <- if present then either (const defaultConfig) id <$> readConfigFile (directory </> configFileName) else pure defaultConfig
  writeAttributes False directory (ledgerAttributeLines config)

-- | git's merge driver for a ledger: the three files git gives, merged by entry into the second,
-- which is where git reads the result. Exit 0 when every entry merged, 1 when an entry conflicts or
-- a file cannot be merged by entry, in which case the second file holds the conflict as markers,
-- around the entries that conflict or, for a file that is not in the layout canon writes, around the
-- whole of both. ref:dec/ledger-merge-driver
runMergeLedger :: FilePath -> FilePath -> FilePath -> IO ExitCode
runMergeLedger ancestor ours theirs = do
  [b, o, t] <- mapM readText [ancestor, ours, theirs]
  case mergeLedger b o t of
    Right merged -> do
      TIO.writeFile ours (mergeText merged)
      case mergeConflicts merged of
        [] -> pure ExitSuccess
        cs -> do
          mapM_ (\c -> report (T.concat [T.pack ours, ": conflict in ", conflictName (conflictEntry c), if conflictOurs c && conflictTheirs c then ", changed differently on both sides" else ", deleted on one side and changed on the other"])) cs
          pure (ExitFailure 1)
    Left reason -> do
      TIO.writeFile ours (wholeFileConflict o t)
      report (T.concat [T.pack ours, ": cannot merge by entry (", reason, "); the whole file is a conflict"])
      pure (ExitFailure 1)
  where
    readText path = do
      bytes <- BS.readFile path
      pure (either (const T.empty) id (TE.decodeUtf8' bytes))
    conflictName v = case v of
      EKeyword k -> ":" <> k
      EStr s -> T.pack (show s)
      _ -> "an entry"

-- | Gives each file of an adopted family its canonical form. With --check nothing is written. An
-- adopted file that does not parse is reported with its syntax errors, and a file whose
-- canonical form cannot be written safely is refused and left as it is. The exit is non-zero when a
-- file has errors, is refused, or under --check would change. ref:dec/fmt-reorder
runFmt :: Project -> Bool -> Maybe LedgerOrder -> [FilePath] -> IO ExitCode
runFmt project check order targets = do
  files <- if null targets then walkedFiles <$> projectFiles project Nothing else concat <$> mapM (\t -> walkedFiles <$> projectFiles project (Just t)) targets
  skipped <- if null targets then projectBinaryFiles project Nothing else concat <$> mapM (projectBinaryFiles project . Just) targets
  mapM_ (TIO.hPutStrLn stderr . renderSkippedBinary) skipped
  adopted <- fmap concat (if null targets then (\a -> [a]) <$> adoptedFiles project Nothing files else mapM (\t -> adoptedFiles project (Just t) files) targets)
  let unique = Map.toList (Map.fromList [(normalise p, (p, f)) | (p, f) <- adopted])
  results <- mapM (syntaxErrorsOfProjectFile project . fst . snd) unique
  let problems = concat [either pure id r | r <- results]
  mapM_ (TIO.hPutStrLn stderr) problems
  counts <- if any (\(_, (_, f)) -> isLedgerFile f) unique then projectCitationCounts project else pure Map.empty
  context <- newFormContext project order counts
  forms <- mapM (\(_, (p, f)) -> (,) p <$> formOfFile False context (p, f)) unique
  outcomes <- mapM apply forms
  pure (if null problems && and outcomes then ExitSuccess else ExitFailure 1)
  where
    isLedgerFile f = case f of
      LedgerFile _ -> True
      _ -> False
    apply (path, form) = case form of
      FormCanonical -> pure True
      FormUnparsed -> pure True
      FormUnsupported why -> TIO.hPutStrLn stderr (T.concat ["info: ", T.pack path, ": not reordered: ", why]) >> pure True
      FormRefused why -> TIO.hPutStrLn stderr (T.concat [T.pack path, ": refused, left as it is: ", why]) >> pure False
      FormReordered text
        | check -> TIO.hPutStrLn stderr (T.concat [T.pack path, ": would be reordered"]) >> pure False
        | otherwise -> BS.writeFile path (TE.encodeUtf8 text) >> TIO.hPutStrLn stderr (T.concat ["info: ", T.pack path, ": reordered"]) >> pure True

-- | Prints the fidelity table of a language and checks that each set of siblings its configuration
-- declares reorderable names a rule of the language's grammar, reporting a name that is not one at its
-- line and column in canon.edn. ref:dec/fidelity-tables
runDescribeFidelity :: Text -> FidelityFormat -> IO ExitCode
runDescribeFidelity lang format = withProject $ \project -> case defaultTables of
  Left err -> report (renderDecodeError "defaults/fidelity.edn" err) >> pure (ExitFailure 1)
  Right defaults -> case effectiveTable defaults (projectConfig project) lang of
    Left err -> report err >> pure (ExitFailure 1)
    Right effective0 -> do
      (problems0, notes0, effective) <- fidelityProblems project (Just defaults) effective0
      let (heldErrors, heldInfos) = heldMessages effective
          problems = problems0 ++ [renderDecodeError configFileName e | e <- heldErrors]
          notes = notes0 ++ heldInfos
      mapM_ report problems
      mapM_ report notes
      case format of
        FidelityText -> TIO.putStr (renderEffective effective)
        FidelityEdn -> TIO.putStr (effectiveEdn effective)
        FidelityJson -> BL.putStr (Aeson.encode (effectiveJson effective) <> "\n")
      pure (if null problems then ExitSuccess else ExitFailure 1)

-- The mistakes in the reorderable sets of a language, each at its place in canon.edn: a rule the
-- grammar does not have, a child that is not a child, and a switch-off of a set that is not there. A
-- default set that names a rule the language's grammar does not have, as a grammar of another dialect
-- may not, does not apply to it; it is left out of the table and noted. A language whose grammar
-- cannot be loaded is not checked. ref:dec/fidelity-tables
fidelityProblems :: Project -> Maybe (Map.Map Text Default) -> Effective -> IO ([Text], [Text], Effective)
fidelityProblems project defaults effective = do
  interpreter <- case (effectiveProfile effective, defaults >>= \d -> effectiveDefault effective >>= (`Map.lookup` d) >>= defaultGrammar) of
    (Just profile, _) -> either (const Nothing) Just <$> loadProjectInterpreter project profile
    (Nothing, Just source) -> either (const Nothing) Just <$> (case source of { CombinedGrammarFile g -> loadCombinedInterpreter g; SplitGrammarFiles l p -> loadInterpreter l p })
    (Nothing, Nothing) -> pure Nothing
  pure $ case interpreter of
    Nothing -> ([], [], effective)
    Just i ->
      let grammar = parserRules i
          projectErrors = [renderDecodeError configFileName e | ReorderOn r <- effectiveEntries effective, e <- checkReorderable grammar r] ++ [renderDecodeError configFileName e | e <- switchOffErrors (effectiveDefaults effective) (effectiveEntries effective)]
          kept = [(r', s) | (r, s) <- effectiveReorderable effective, Just r' <- [if s == FromDefault then applicableSet grammar r else Just r]]
          inapplicable = [reorderableNameText r | (r, FromDefault) <- effectiveReorderable effective, Nothing <- [applicableSet grammar r]]
          notes = [T.concat ["info: the default set ", n, " of ", effectiveLanguage effective, " names a rule the grammar of the project does not have, so it does not apply"] | n <- inapplicable]
       in (projectErrors, notes, effective {effectiveReorderable = kept, effectiveHeld = Map.restrictKeys (effectiveHeld effective) (Set.fromList [reorderableNameText r | (r, _) <- kept])})

-- The reorderable sets of each language, checked for canon check: a located error for each mistake in
-- a set the project writes (against the grammar, loaded only for a language whose profile writes
-- sets) and for a set with :clauses true that the profile's units do not support, and an info line for
-- such a set that comes from the default. ref:dec/fidelity-tables
reorderableProblems :: Project -> IO ([Text], [Text])
reorderableProblems project = case defaultTables of
  Left err -> pure ([renderDecodeError "defaults/fidelity.edn" err], [])
  Right defaults -> do
    results <- mapM (check defaults) (Map.toList (configLanguages (projectConfig project)))
    pure (concatMap fst results, concatMap snd results)
  where
    check defaults (lang, profile) = case effectiveTable defaults (projectConfig project) lang of
      Left err -> pure ([err], [])
      Right effective -> do
        let (heldErrors, heldInfos) = heldMessages effective
            held = [renderDecodeError configFileName e | e <- heldErrors]
        grammarErrors <- if null (profileReorderable profile) then pure [] else (\(problems, _, _) -> problems) <$> fidelityProblems project Nothing effective
        pure (grammarErrors ++ held, heldInfos)

-- | Renders a project's pages to a directory: one page per document under its quadrant and an
-- index, with citations resolved against the registry and the ledger. Returns how many pages
-- were written. ref:dec/site-renderer
renderSite :: Project -> Text -> FilePath -> IO (Either Text Int)
renderSite project name out = do
  -- A project without the Folio has no pages, and an index that says so.
  result <- if null (folioProfiles project) then pure (Right ([], [], [])) else tangleProject project []
  case result of
    Left err -> pure (Left err)
    Right (docs, _, _) -> do
      highlight <- siteHighlighter project
      let resolve k = case Map.lookup k (registryEntries (projectRegistry project)) of
            Just r -> Just (referenceTitle r, referenceLocator r)
            Nothing -> (\e -> (entryQuestion e, T.pack (configDecisions (projectConfig project)) <> "#" <> referenceKeyText k)) <$> Map.lookup k (ledgerEntries (projectLedger project))
          pages = [(d, p) | d <- docs, Just p <- [pagePath (docPath d)]]
      mapM_ (\(d, p) -> createDirectoryIfMissing True (takeDirectory (out </> p)) >> TIO.writeFile (out </> p) (renderPage name resolve highlight d)) pages
      createDirectoryIfMissing True out
      TIO.writeFile (out </> "index.html") (renderIndex name pages)
      pure (Right (length pages))

-- | The highlighter of a project's fenced blocks: the fence word reaches a language through the
-- Folio profiles' embeddings, else a profile of that name, and the language's lexer classifies
-- the block; a word no profile owns is plain. ref:dec/highlight-by-lexer
siteHighlighter :: Project -> IO Highlight
siteHighlighter project = do
  interpreters <- projectInterpreters project
  let languages = configLanguages (projectConfig project)
      embedded = Map.unions [Map.map embeddingLanguage (profileEmbeds p) | (_, p) <- folioProfiles project]
      languageOf word = case Map.lookup word embedded of
        Just lang -> lang
        Nothing -> word
      classifiers = Map.fromList [(lang, (classifierFor (profileHighlight p) i, i)) | (lang, p) <- Map.toList languages, Just (Right i) <- [Map.lookup lang interpreters]]
  pure $ \word body -> case Map.lookup (languageOf word) classifiers of
    Just (classifier, i) -> take (length body) (highlightLines classifier i (T.unlines body) ++ repeat [])
    Nothing -> plainLines (T.unlines body)

-- | Writes one tangled file, or under check only reports it, saying for each whether it was
-- unchanged, written, or stale.
writeTangled :: Project -> Bool -> Tangled -> IO Bool
writeTangled project check t = do
  let path = resolvePath project (tangledPath t)
  exists <- doesFileExist path
  current <- if exists then Just <$> TIO.readFile path else pure Nothing
  if current == Just (tangledText t)
    then putStrLn ("  unchanged  " ++ tangledPath t) >> pure False
    else
      if check
        then putStrLn ("  STALE      " ++ tangledPath t) >> pure True
        else do
          createDirectoryIfMissing True (takeDirectory path)
          TIO.writeFile path (tangledText t)
          putStrLn ("  written    " ++ tangledPath t)
          pure False

materialState :: Finding -> Maybe (ReferenceKey, Text)
materialState f = case f of
  MaterialPending (LedgerKey k) -> Just (k, "pending")
  MaterialStale (LedgerKey k) -> Just (k, "stale")
  MaterialBad (LedgerKey k) _ -> Just (k, "bad")
  _ -> Nothing

signOffText :: Answer Assessment Evidence -> Maybe Text
signOffText (Answer a _) = case (assessmentVerdict a, assessmentBy a, assessmentCommit a) of
  (Pending, _, _) -> Just "pending"
  (verdict, Just person, Just (CommitHash hash)) ->
    Just (T.concat [verdictText verdict, " by ", personName person, " in ", T.take 7 hash, if null (assessmentCoAuthors a) then "" else " with " <> T.intercalate ", " (map personName (assessmentCoAuthors a))])
  (verdict, _, _) -> Just (verdictText verdict <> ", not committed")

renderAttention :: (Finding, Maybe Text) -> Text
renderAttention (f, text) =
  T.concat
    ( [renderFinding f, "\n"]
        ++ maybe [] (\t -> ["    " <> T.intercalate "\n    " (T.lines t), "\n"]) text
    )

renderWithSeverity :: Finding -> Text
renderWithSeverity f = case findingSeverity f of
  Failing -> renderFinding f
  Informational -> "info: " <> renderFinding f

-- | Renders the decision ledger open-first because open decisions are the ones a reader must act on.
-- ref:dec/decision-ledger
renderLedger :: Ledger -> Map.Map ReferenceKey Text -> Text
renderLedger ledger signOffs = T.concat (concatMap section [Open, Decided, Superseded])
  where
    entries status = [(k, e) | (k, e) <- Map.toList (ledgerEntries ledger), entryStatus e == status]
    ordered status = case status of
      Open -> sortOn (entryRevisit . snd) (entries status)
      _ -> sortOn (fmap Down . entryDecided . snd) (entries status)
    section status = case ordered status of
      [] -> []
      items -> (statusText status <> "\n") : map renderEntry items ++ ["\n"]
    renderEntry (ReferenceKey k, e) =
      T.concat
        [ "  ", k
        , maybe "" (\v -> "  revisit " <> renderVersion v) (entryRevisit e)
        , maybe "" (\v -> "  decided " <> renderVersion v) (entryDecided e)
        , maybe "" (\(ReferenceKey b) -> "  by " <> b) (entryBy e)
        , "  [", Map.findWithDefault "unsigned" (ReferenceKey k) signOffs, "]"
        , "\n    ", entryQuestion e, "\n"
        , maybe "" (\a -> "    " <> T.intercalate "\n    " (T.lines a) <> "\n") (entryAnswer e)
        , if null (entryUnits e) then "" else "    units: " <> T.intercalate ", " (map renderUnitId (entryUnits e)) <> "\n"
        ]

runParse :: Text -> FilePath -> Either InterpretError Interpreter -> IO ExitCode
runParse start path loaded = case loaded of
  Left err -> report (renderInterpretError err) >> pure (ExitFailure 1)
  Right interpreter -> do
    result <- interpretFile interpreter (Name start) path
    case result of
      Left err -> report (renderInterpretError err) >> pure (ExitFailure 1)
      Right tree -> hPutParseTree stdout tree >> pure ExitSuccess

-- | Prints a check's findings, with the sign-off count, and gives its exit code: failing when any
-- finding fails under the project's taxes. ref:dec/tax-opt-out
reportFindings :: Project -> [Finding] -> IO ExitCode
reportFindings project findings = do
  let optedOut = taxSignOff (configTaxes (projectConfig project)) == TaxOptedOut
      pending = length [() | f <- findings, findingPending f]
  mapM_ (TIO.putStrLn . renderWithSeverity) [f | f <- findings, not (optedOut && findingPending f)]
  if pending == 0
    then pure ()
    else
      if optedOut
        then TIO.putStrLn (T.concat ["info: ", T.pack (show pending), " pieces of canonical material pending sign-off; canon.edn opts out of the sign-off tax, so they do not fail the check (canon vet lists them)"])
        else TIO.putStrLn (T.concat ["report invalid: ", T.pack (show pending), " pieces of canonical material pending sign-off"])
  pure (if any (findingFails (projectConfig project)) findings then ExitFailure 1 else ExitSuccess)

-- | Resolves a scope's two sides and reads the diff between them, with the working tree's project
-- for its configuration. ref:dec/check-diff-scope
withScope :: Scope -> Maybe FilePath -> (Project -> Scoped -> IO ExitCode) -> IO ExitCode
withScope (Scope baseSpec headSpec) target continue = withProject $ \project -> do
  let releases = configReleases (projectConfig project)
  base <- resolveSideNamed releases "." baseSpec
  later <- resolveSideNamed releases "." headSpec
  case (base, later) of
    (Left err, _) -> report err >> pure (ExitFailure 1)
    (_, Left err) -> report err >> pure (ExitFailure 1)
    (Right (baseName, b), Right (headName, h)) -> do
      TIO.putStrLn (T.concat ["info: findings on what changed from ", baseName, " to ", headName])
      scoped <- scopedSurvey "." b h target
      case scoped of
        Left err -> report err >> pure (ExitFailure 1)
        Right s -> continue project s

-- | The line that says the round-trip gate ran, and over how many files. ref:dec/round-trip-gate
renderRoundTripSummary :: RoundTripSummary -> Text
renderRoundTripSummary (RoundTripSummary read' binary) = T.concat ["info: round trip: ", T.pack (show read'), " text files printed back byte for byte, ", T.pack (show binary), " binary files left out"]

withProject :: (Project -> IO ExitCode) -> IO ExitCode
withProject continue = do
  loaded <- loadProject "."
  case loaded of
    Left err -> report (renderProjectError err) >> pure (ExitFailure 1)
    Right project -> continue project

report :: Text -> IO ()
report = TIO.hPutStrLn stderr
