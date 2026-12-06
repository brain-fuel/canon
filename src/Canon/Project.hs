-- | A project is a directory with its configuration, registry, ledger, and vetting directory, and
-- the check stops at nested projects because each answers for itself. ref:dec/nested-root-check
-- ref:dec/extraction-cache ref:dec/vetting-layout
module Canon.Project
  ( Project (..)
  , ProjectError (..)
  , loadProject
  , loadProjectWith
  , projectFiles
  , projectBinaryFiles
  , renderSkippedBinary
  , checkProject
  , findingFails
  , Survey (..)
  , surveyProject
  , surveyReport
  , surveyRoundTrip
  , checkProjectSummarised
  , RoundTripSummary (..)
  , exemptFinding
  , lockstepFindings
  , extractFile
  , greenOfProjectFile
  , syntaxErrorsOfProjectFile
  , extractAll
  , projectAssessments
  , projectMaterials
  , applyExemptions
  , ingestProject
  , vetProject
  , renderProjectError
  , resolvePath
  , folioProfiles
  , tangleProject
  , projectInterpreters
  , loadProjectInterpreter
  , grammarFingerprint
  , FormContext (..)
  , FileFamily (..)
  , formContext
  , newFormContext
  , projectCitationCounts
  , adoptedFiles
  , formOfFile
  ) where

import Canon.Antlr4.Interpret
import Canon.Antlr4.Resilient (renderSyntaxError)
import Canon.Cache
import Canon.Config
import Canon.Config.Read (readConfigFile)
import Canon.Edn.Decode (renderDecodeError)
import Canon.Fidelity (Reorderable (..), reorderableNameText)
import Canon.Fidelity.Defaults (Default (..), defaultTables)
import Canon.Fidelity.Describe (Effective (..), Source (..), applicableSet, effectiveTable, parserRules)
import Canon.Format (Family (..), Form (..), Recency, citationCounts, formatLedger, formatSource, recencyOf)
import Canon.Reorder (syntaxErrorsMessage)
import Canon.Decisions
import Canon.Edn.Decode (nearestOf)
import Canon.Ledger.Edn (LedgerCitation (..), isLegacyFile, ledgerCitations)
import Canon.Exemptions
import Canon.Version (canonVersion, patchCompatible, renderVersion)
import Canon.Extract.Grammar
import Canon.Fixity (importedFixities)
import Canon.Antlr4.Pratt (renderFixities)
import Canon.Git.Facts (Facts, bareProvider, factsProvider, factsStamp, repositoryFacts, stampExtraction)
import Canon.Git.Provider (GitProvider)
import Canon.Git.Shell (GitSide (..), gitIgnoredPaths, runGit, sideGitProvider)
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Exception (IOException, bracket_, try)
import Control.Monad (filterM, forM_)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import System.FilePath (takeDirectory)
import Canon.Ignore (IgnorePattern, defaultIgnorePatterns, parseIgnorePatterns)
import Data.Maybe (fromMaybe, isJust)
import Canon.Model.Check (checkFile, checkProjectWide, requirementsCitedByTests)
import Canon.Model
import Canon.Model.Finding (Finding (..), Severity (..), findingKey, findingPending, findingSeverity, renderFinding)
import qualified Data.Set as Set
import Canon.Model.Yaml (encodeSorted)
import Canon.Extract.Folio (blockDefinitionFindings, duplicateIdFindings, frontMatterFindings, pageExtraction, relocate)
import Canon.Folio (Block (..), Document (..), scanDocument)
import Canon.IR.Build (Built (..))
import Canon.IR.Green (Green)
import Canon.IR.Classify (Classified (..), classifyBytes)
import Canon.IR.Load (greenAndUnits, greenOfFile, greenOfText, opaqueOfFile)
import Canon.Tangle (Tangled (..), assemble)
import Canon.Profile
import Canon.Signature (linkSignatures)
import Canon.Registry
import Canon.Vetting
import qualified Data.Text.IO as TIO
import Canon.Span (Located (..), Position (..), Span (..))
import Canon.CommentScan (scanCommentsWith)
import Canon.Walk
import Canon.Extract.Grammar (extractWithProfileTextFrom)
import Canon.RoundTrip (Outcome (..), judge, outcomeFinding, submodulePaths)
import Canon.IR.Green (render, opaqueGreen)
import qualified Data.ByteString as BS
import Control.Exception (evaluate)
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory, removeFile)
import System.FilePath (isAbsolute, makeRelative, normalise, replaceExtension, takeExtension, takeFileName, (</>))

-- | A project with its three canonical files and its vetting directory loaded, the git provider
-- that answers for the side of the repository it was read from, and, for a snapshot of the index
-- or a commit, the paths the working tree's git ignores, which the snapshot does not hold. The
-- cache is the working project's for every side: an entry's key holds all it depends on, the
-- side's own facts included, so the sides share every entry they agree on. ref:dec/check-sides
-- ref:dec/extraction-cache
data Project = Project
  { projectDirectory :: FilePath
  , projectConfig :: Config
  , projectRegistry :: Registry
  , projectLedger :: Ledger
  , projectVetting :: Maybe Vetting
  , projectExemptions :: Exemptions
  , projectGit :: GitProvider
  , projectSide :: GitSide
  , projectIgnored :: Maybe (Set.Set [Text])
  , projectCache :: FilePath
  }

-- | Any of the canonical files can be unreadable.
data ProjectError
  = ProjectConfigError ConfigError
  | ProjectRegistryError RegistryError
  | ProjectLedgerError LedgerError
  | ProjectVettingError VettingError
  | ProjectExemptionsError ExemptionsError
  deriving (Eq, Show)

-- | Renders a project error.
renderProjectError :: ProjectError -> Text
renderProjectError e = case e of
  ProjectConfigError err -> renderConfigError err
  ProjectRegistryError err -> renderRegistryError err
  ProjectLedgerError err -> renderLedgerError err
  ProjectVettingError err -> renderVettingError err
  ProjectExemptionsError err -> renderExemptionsError err

-- | Resolves a configured path against the project directory.
resolvePath :: Project -> FilePath -> FilePath
resolvePath project path = normalise (projectDirectory project </> path)

-- | Loads a project from a directory, defaulting each absent file when it has the default name.
loadProject :: FilePath -> IO (Either ProjectError Project)
loadProject = loadProjectWith WorkTreeSide Nothing

-- | Loads a project as one side of its repository holds it, with the paths to skip in place of
-- asking git what it ignores. ref:dec/check-sides
loadProjectWith :: GitSide -> Maybe (Set.Set [Text]) -> FilePath -> IO (Either ProjectError Project)
loadProjectWith side ignored directory = do
  let configPath = directory </> configFileName
      legacyPath = directory </> legacyConfigFileName
  present <- doesFileExist configPath
  legacy <- doesFileExist legacyPath
  -- A revision from before canon 0.4.0, which a check since the last release compares with, holds a
  -- canon.yaml, which is read as it was written; the working tree must hold canon.edn.
  -- ref:dec/canon-edn-config
  let earlier = side /= WorkTreeSide
  configResult <-
    if present
      then readConfigFile configPath
      else
        if legacy
          then if earlier then readLegacyConfigFile legacyPath else pure (Left (ConfigLegacy legacyPath))
          else pure (Right defaultConfig)
  case configResult of
    Left err -> pure (Left (ProjectConfigError err))
    Right config -> do
      -- The ledgers of a revision from before canon 0.4.0 are YAML, and are read as they were
      -- written; the working tree must hold EDN. ref:dec/edn-ledgers
      registry <- loadLedger earlier directory (configRegistry config) (configRegistry config == defaultRegistryFileName) emptyRegistry (readRegistryFile, readLegacyRegistryFile) ProjectRegistryError
      ledger <- loadLedger earlier directory (configDecisions config) (configDecisions config == defaultDecisionsFileName) emptyLedger (readLedgerFile, readLegacyLedgerFile) ProjectLedgerError
      vetting <- loadVetting earlier (directory </> configVetting config) (configVetting config == defaultVettingDirectory)
      exemptions <- loadLedger earlier directory (configExemptions config) (configExemptions config == defaultExemptionsFileName) emptyExemptions (readExemptionsFile, readLegacyExemptionsFile) ProjectExemptionsError
      pure ((\r l v e -> Project directory config r l v e (sideGitProvider side) side ignored directory) <$> registry <*> ledger <*> vetting <*> exemptions)

loadVetting :: Bool -> FilePath -> Bool -> IO (Either ProjectError (Maybe Vetting))
loadVetting earlier path isDefault = do
  isDirectory <- doesDirectoryExist path
  isFile <- doesFileExist path
  oldFile <- doesFileExist (path ++ ".yaml")
  if isFile || (isDefault && oldFile)
    then pure (Left (ProjectVettingError (VettingIsFile (if isFile then path else path ++ ".yaml"))))
    else
      if isDirectory
        then either (Left . ProjectVettingError) (Right . Just) <$> readVettingDirectory earlier path
        else pure (if isDefault then Right Nothing else Left (ProjectVettingError (VettingUnreadable path "directory not found")))

-- | The assessor of every verdict, read once per project from a blame of each vetting file.
-- ref:dec/comment-vetting ref:dec/vetting-layout
projectAssessments :: Project -> IO (Map.Map VettingKey (Answer Assessment Evidence))
projectAssessments project = case projectVetting project of
  Nothing -> pure Map.empty
  Just vetting -> do
    let dir = resolvePath project (configVetting (projectConfig project))
    sources <- Map.traverseWithKey (\p _ -> TIO.readFile (dir </> p)) (vettingFiles vetting)
    assess (projectGit project) dir sources vetting

-- | The file each material's verdict belongs in, named after the project's ledger and registry.
projectMaterials :: Project -> [Decision Evidence] -> [Material]
projectMaterials project decisions =
  materials (configDecisions config) (configRegistry config) decisions (projectLedger project) (projectRegistry project)
  where
    config = projectConfig project

-- A ledger as a revision holds it. A file that exists is read by its extension, EDN, or YAML where
-- the revision is from before canon 0.4.0; a ledger with its default name that is absent is the
-- YAML file of that name in such a revision, and an empty ledger otherwise.
loadLedger :: Bool -> FilePath -> FilePath -> Bool -> a -> (FilePath -> IO (Either e a), FilePath -> IO (Either e a)) -> (e -> ProjectError) -> IO (Either ProjectError a)
loadLedger earlier directory name isDefault empty (readEdn, readYaml) wrap = do
  let path = directory </> name
      yamlPath = directory </> replaceExtension name ".yaml"
  present <- doesFileExist path
  yamlPresent <- doesFileExist yamlPath
  let read' p = either (Left . wrap) Right <$> (if isLegacyFile p && earlier then readYaml p else readEdn p)
  if present
    then read' path
    else
      if isDefault && yamlPresent
        then read' yamlPath
        else if isDefault then pure (Right empty) else read' path

-- | The files a check visits, honouring git's ignores and canon's own patterns, and stopping at
-- nested projects. ref:dec/honour-gitignore
projectFiles :: Project -> Maybe FilePath -> IO Walked
projectFiles project target = fst <$> projectWalk project target

-- | The files a language profile owns that are binary, so left out of the walk, each with the name of
-- the profile's language, for the line that says each was skipped. A grammar file has no profile
-- and so is reported as antlr. ref:dec/opaque-files
projectBinaryFiles :: Project -> Maybe FilePath -> IO [(FilePath, Text)]
projectBinaryFiles project target = do
  (_, binary) <- projectWalk project target
  pure [(f, maybe "antlr" fst (profileForPath (configLanguages (projectConfig project)) f)) | f <- binary]

-- | The line that says a file was skipped as binary, for check and fmt, which exit as if the file
-- were not there. ref:dec/opaque-files
renderSkippedBinary :: (FilePath, Text) -> Text
renderSkippedBinary (path, lang) = T.concat ["info: ", T.pack path, ": skipped as binary (not UTF-8 / NUL in first 8 KB); its language profile ", lang, " does not apply"]

projectWalk :: Project -> Maybe FilePath -> IO (Walked, [FilePath])
projectWalk project target = do
  let config = projectConfig project
      supported entry = takeExtension entry == grammarExtension || any (`profileOwns` entry) (Map.elems (configLanguages config))
      ignore = parseIgnorePatterns (configIgnore config)
  walkedWith project target (\git -> WalkRules git (defaultIgnorePatterns ++ ignore) ignore (parseIgnorePatterns (configInclude config))) supported >>= splitBinary

-- | The files the round-trip gate reads: every file under the project that git does not ignore,
-- tracked or not, whatever its name and whatever the project's own :ignore says, which keeps files
-- out of the comment check and not out of the repository, apart from the directories canon never
-- reads (.git, node_modules, vendor and the like) unless :include opts them in, the nested
-- projects, which have a check of their own, and the submodules, which are other repositories.
-- A submodule is named by its path from the repository's top level, which is where .gitmodules is,
-- so a project in a subdirectory of its repository finds its own. ref:dec/round-trip-gate
-- ref:dec/include-opt-in
projectAllFiles :: Project -> Maybe FilePath -> IO Walked
projectAllFiles project target = do
  walked <- walkedWith project target (\git -> WalkRules git defaultIgnorePatterns [] (parseIgnorePatterns (configInclude (projectConfig project)))) (const True)
  (top, below) <- repositoryTop project
  modules <- either (const "") id <$> try' (TIO.readFile (top </> ".gitmodules"))
  let held = map normalise (submodulePaths modules)
      inSubmodule f = any (\m -> (m ++ "/") `isPrefixOf` normalise (below </> idPathOf project f)) held
  pure walked {walkedFiles = if null held then walkedFiles walked else filter (not . inSubmodule) (walkedFiles walked)}
  where
    try' :: IO a -> IO (Either IOException a)
    try' = try

-- | The top level of the repository a project lies in, and the project's directory below it. The
-- working tree's is the one git names for the directory; a snapshot of the index or of a commit is
-- the repository's top level in itself, which is where it holds .gitmodules. A project git does not
-- hold, or with no git, is taken as its own top level, so a .gitmodules beside canon.edn is read.
repositoryTop :: Project -> IO (FilePath, FilePath)
repositoryTop project = do
  let directory = projectDirectory project
  top <- case projectSide project of
    WorkTreeSide -> either (const directory) (T.unpack . T.strip) <$> runGit directory ["rev-parse", "--show-toplevel"]
    IndexSide _ snapshot -> pure snapshot
    CommitSide _ _ snapshot -> pure snapshot
  canonicalTop <- canonicalizePath top
  canonicalDirectory <- canonicalizePath directory
  let below = makeRelative canonicalTop canonicalDirectory
  pure (top, if below == "." || isAbsolute below then "" else below)

walkedWith :: Project -> Maybe FilePath -> (Set.Set [Text] -> WalkRules) -> (FilePath -> Bool) -> IO Walked
walkedWith project target rules supported = do
  let config = projectConfig project
      root = resolvePath project (maybe (configRoot config) id target)
  isDirectory <- doesDirectoryExist root
  if isDirectory
    then do
      gitIgnored <- maybe (gitIgnoredPaths root) pure (projectIgnored project)
      walkProjectWith (rules gitIgnored) supported configFileName root
    else pure (Walked [root] [])

-- | Checks a project, with project-wide findings decided after every file has been seen.
checkProject :: Project -> Maybe FilePath -> IO [Finding]
checkProject project target = surveyReport project <$> surveyProject project target

-- | A check as checkProject makes it, with what the round-trip gate read, for the line that says it
-- ran. ref:dec/round-trip-gate
checkProjectSummarised :: Project -> Maybe FilePath -> IO ([Finding], RoundTripSummary)
checkProjectSummarised project target = do
  survey <- surveyProject project target
  pure (surveyReport project survey, surveyRoundTrip survey)

-- | What the round-trip gate read: the text files it printed back and compared, and the binary files
-- it left out.
data RoundTripSummary = RoundTripSummary
  { roundTripRead :: Int
  , roundTripBinary :: Int
  }
  deriving (Eq, Show)

-- | One reading of a project: the files walked, each extraction with signatures linked, the
-- assessors from blame, the materials, and every finding before and after exemptions. check,
-- vet, and ingest are each a view of it, and a tool built on canon reads the same value, so a
-- row it shows as pending is one the check counts. ref:dec/canon-lockstep
data Survey = Survey
  { surveyWalked :: Walked
  , surveyExtracted :: [(FilePath, Either Text Extraction)]
  , surveyAssessments :: Map.Map VettingKey (Answer Assessment Evidence)
  , surveyMaterials :: [Material]
  , surveyFindings :: [(Finding, Finding)]
  , surveyRoundTrip :: RoundTripSummary
  }

-- | Reads a project once, in full or under a target. ref:dec/canon-lockstep
surveyProject :: Project -> Maybe FilePath -> IO Survey
surveyProject unread target = do
  (project, facts) <- withFacts unread
  walked <- projectFiles project target
  assessments <- projectAssessments project
  ledgerProse <- ledgerCitationFindings project target
  interpreters <- lazyInterpreters project
  grammarBytes <- Map.fromList <$> mapM (\(lang, profile) -> (,) lang <$> profileBytes project profile) (Map.toList (configLanguages (projectConfig project)))
  extracted <- map (quietLedger project) . linkSignatures (configLanguages (projectConfig project)) <$> extractAllShared facts project interpreters grammarBytes walked
  (roundTrip, roundSummary) <- roundTripFiles project target interpreters grammarBytes extracted
  canonical <- canonicalFormFindings project target walked extracted interpreters grammarBytes
  -- Each file is checked on its own, so the files are checked at once, each result forced where
  -- it is made rather than where it is read.
  checked <- mapConcurrently (forced . checkExtraction project assessments) extracted
  let config = projectConfig project
      citedSomewhere = Set.unions [c | (_, c, _, _) <- checked]
      seen = Set.unions [v | (_, _, v, _) <- checked]
      tested = Set.unions [t | (_, _, _, t) <- checked]
      known = Set.fromList [unitId u | (_, Right e) <- extracted, u <- modelAllUnits (extractionModel e)]
      -- Each file's own findings, then the project's, which are answered once from what every
      -- file cites, tests, and defines. ref:dec/decision-ledger
      own = distinct (concat [fs | (fs, _, _, _) <- checked]) ++ ledgerProse ++ roundTrip ++ canonical ++ checkProjectWide (configVersion config) (projectRegistry project) (projectLedger project) citedSomewhere tested known
      live = Set.unions [seen, Set.map LedgerKey (Map.keysSet (ledgerEntries (projectLedger project))), Set.map RegistryKey (Map.keysSet (registryEntries (projectRegistry project)))]
      signOff = case projectVetting project of
        Nothing -> []
        Just vetting -> materialFindings (configVersion (projectConfig project)) vetting assessments (projectLedger project) (projectRegistry project) ++ kindFindings (configKinds (projectConfig project)) vetting assessments ++ orphanVerdictFindings vetting live
      decisions = concat [modelDecisions (extractionModel e) | (_, Right e) <- extracted]
  pure
    Survey
      { surveyWalked = walked
      , surveyExtracted = extracted
      , surveyAssessments = assessments
      , surveyMaterials = projectMaterials project decisions
      , surveyFindings = [(f, exemptFinding project f) | f <- own ++ signOff]
      , surveyRoundTrip = roundSummary
      }

-- | A ledger file is an EDN file whose entries read as decisions, each :answer a Why, but its
-- entries are signed as ledger material under the key of each, once, and what a Why in them cites
-- was never counted: so the comments of the project's own ledger files are left out of the check,
-- the vetting and the citations, as they were while the ledgers were YAML. ref:dec/edn-ledgers
quietLedger :: Project -> (FilePath, Either Text Extraction) -> (FilePath, Either Text Extraction)
quietLedger project (path, extraction)
  | normalise path `elem` ledgerPaths = (path, fmap (\e -> e {extractionModel = (extractionModel e) {modelDecisions = []}}) extraction)
  | otherwise = (path, extraction)
  where
    config = projectConfig project
    ledgerPaths = map (resolvePath project) [configDecisions config, configRegistry config, configExemptions config]

-- | The paths of the project's own ledger files: the decisions, the registry and the exemptions.
ledgerFilePaths :: Project -> [FilePath]
ledgerFilePaths project = map (normalise . resolvePath project) [configDecisions config, configRegistry config, configExemptions config]
  where
    config = projectConfig project

-- | What the prose of the ledger files cites that is neither a decision nor a registry entry. The
-- comments of a ledger file are left out of the check as comments (quietLedger), but a ref: in any
-- string value of its entries must resolve, as one in a comment must, and is reported at its line
-- and column with the nearest known key when one is close. A ledger citation is not counted as
-- citing: a decision is cited by a comment in the project's files, not by another entry's prose,
-- so it does not answer a decision that is decided and cited by no comment. ref:dec/edn-ledgers
ledgerCitationFindings :: Project -> Maybe FilePath -> IO [Finding]
ledgerCitationFindings project target = do
  present <- filterM doesFileExist [p | p <- ledgerFilePaths project, inScope p]
  fmap concat (mapM one present)
  where
    -- a ledger is read whether or not a language profile reads EDN, and under a target only when it stands below it
    inScope p = case target of
      Nothing -> True
      Just t -> normalise (resolvePath project t) `isPrefixOf` p
    registry = projectRegistry project
    ledger = projectLedger project
    known = map fst (Map.toList (registryEntries registry)) ++ map fst (Map.toList (ledgerEntries ledger))
    resolves key = isJust (lookupReference key registry) || isJust (lookupDecision key ledger)
    one path = do
      text <- readSourceFile path
      pure $ case ledgerCitations text of
        Left _ -> []
        Right cites ->
          [ UnresolvedLedgerReference path (Span (Position line column) (Position line (column + width))) key near
          | LedgerCitation line column width key <- cites
          , not (resolves key)
          , let near = fmap ReferenceKey (nearestOf (referenceKeyText key) (map referenceKeyText known))
          ]

-- | A file's check with its findings and key sets evaluated.
forced :: ([Finding], Set.Set ReferenceKey, Set.Set VettingKey, Set.Set ReferenceKey) -> IO ([Finding], Set.Set ReferenceKey, Set.Set VettingKey, Set.Set ReferenceKey)
forced result@(findings, cited, seen, tested) = do
  _ <- evaluate (Set.size (Set.fromList findings))
  _ <- evaluate (Set.size cited + Set.size seen + Set.size tested)
  pure result

-- | The findings in their first order with repeats dropped, in one pass over a set, where `nub`
-- compared every finding with every earlier one.
distinct :: [Finding] -> [Finding]
distinct = go Set.empty
  where
    go _ [] = []
    go seen (f : rest)
      | Set.member f seen = go seen rest
      | otherwise = f : go (Set.insert f seen) rest

-- | What the check reports of a survey: every finding as exemptions leave it, each exemption past
-- its revisit, and a canon version other than the one canon.edn names. ref:dec/canon-lockstep
surveyReport :: Project -> Survey -> [Finding]
surveyReport project survey = map snd (surveyFindings survey) ++ exemptionFindings (configVersion config) (projectExemptions project) ++ lockstepFindings config
  where
    config = projectConfig project

-- | A project whose canon.edn names a canon version of another minor than this one was written with
-- other ids and digests, so reading it with this canon would show every row as changed or vanished;
-- any patch of this minor, or the line written as major.minor.x, reads alike.
-- ref:dec/canon-lockstep ref:dec/canon-patch-compatibility
lockstepFindings :: Config -> [Finding]
lockstepFindings config = case configCanon config of
  Just declared | not (patchCompatible declared (T.pack canonVersion)) -> [CanonVersionMismatch (T.strip declared) (T.pack canonVersion)]
  _ -> []

-- | A finding that a debt is unpaid becomes an exempt finding while an exemption covers its
-- subject for its kind, so the debt is counted and not yet due. ref:dec/exemptions
applyExemptions :: Project -> [Finding] -> [Finding]
applyExemptions project = map (exemptFinding project)

-- | One finding as the project's exemptions leave it. ref:dec/exemptions
exemptFinding :: Project -> Finding -> Finding
exemptFinding project = exempt
  where
    exemptions = projectExemptions project
    vetting = maybe emptyVetting id (projectVetting project)
    relative w = T.pack (makeRelative (normalise (projectDirectory project)) (normalise (wherePath w)))
    subjectOfKind k = case fileOf vetting k of
      Just shard -> T.pack (maybe shard id (stripVerdictSuffix (dropKind shard)))
      Nothing -> renderVettingKey k
    dropKind shard = drop 1 (dropWhile (/= '/') shard)
    stripSuffix suffix s = if suffix `isSuffixOf'` s then Just (take (length s - length suffix) s) else Nothing
    stripVerdictSuffix s = case stripSuffix ".edn" s of
      Just t -> Just t
      Nothing -> stripSuffix ".yaml" s
    isSuffixOf' suffix s = reverse suffix == take (length suffix) (reverse s)
    -- A page is exempted by its path, like a comment; the other materials by their key.
    subjectOfMaterial k = case k of
      DocKey path -> T.pack (makeRelative (normalise (projectDirectory project)) (normalise path))
      _ -> renderVettingKey k
    kindOfKey k = case k of
      CommentKey _ -> "comment"
      LedgerKey _ -> "ledger"
      RegistryKey _ -> "registry"
      KindKey kind _ -> kind
      DocKey _ -> "doc"
    covered what subject kind = case exemptionFor exemptions subject kind of
      Just (pat, e) -> Just (Exempt what pat (renderVersion (exemptionRevisit e)) (exemptionReason e))
      Nothing -> Nothing
    exempt f = maybe f id $ case f of
      CommentPending d w -> covered ("comment " <> renderDecisionId d) (relative w) "comment"
      CommentStale d w -> covered ("comment " <> renderDecisionId d) (relative w) "comment"
      MissingCanonicalComment u w -> covered ("missing comment on " <> renderUnitId u) (relative w) "comment"
      TestWithoutRequirement u w -> covered ("test " <> renderUnitId u) (relative w) "comment"
      MaterialPending k -> covered (renderVettingKey k) (subjectOfMaterial k) (kindOfKey k)
      MaterialStale k -> covered (renderVettingKey k) (subjectOfMaterial k) (kindOfKey k)
      KindPending k -> covered (renderVettingKey k) (subjectOfKind k) (kindOfKey k)
      _ -> Nothing

resolveProfile :: Project -> Profile -> Profile
resolveProfile project profile =
  profile
    { profileGrammar = case profileGrammar profile of
        CombinedGrammarFile path -> CombinedGrammarFile (resolvePath project path)
        SplitGrammarFiles lexer parser -> SplitGrammarFiles (resolvePath project lexer) (resolvePath project parser)
    }

-- | What a profile contributes to a cache key: the profile as its YAML encoding writes it, and the
-- grammar sources it resolves to. The resolved paths are left out, since a snapshot resolves a
-- project's own grammar under its own root and its entries are shared. ref:dec/extraction-cache
profileBytes :: Project -> Profile -> IO LBS.ByteString
profileBytes project written = do
  let profile = resolveProfile project written
      named = case profileGrammar profile of
        CombinedGrammarFile g -> [g]
        SplitGrammarFiles l r -> [l, r]
  -- Imported lexer fragments live beside their owner. Hash that directory's grammar
  -- inputs too, so editing an imported grammar cannot reuse stale extraction.
  siblings <- fmap concat $ mapM grammarSiblings (nub (map takeDirectory named))
  sources <- mapM readOrEmpty (sort (nub (named ++ siblings)))
  pure (LBS.concat (LBS.fromStrict (encodeSorted written) : sources))
  where
    grammarSiblings dir = do
      present <- doesDirectoryExist dir
      if present then map (dir </>) . filter (T.isSuffixOf ".g4" . T.pack) <$> listDirectory dir else pure []
    readOrEmpty path = do
      present <- doesFileExist path
      if present then LBS.readFile path else pure LBS.empty

-- | The bytes every language's grammar reads from: the profile and the lexer and parser files it
-- names, with the grammars beside them, as they are on disk now, in the order of the languages.
-- Whatever is derived from a parse can be keyed on a digest of them, so that a change to a grammar,
-- committed or not, invalidates it. ref:dec/extraction-cache
grammarFingerprint :: Project -> IO LBS.ByteString
grammarFingerprint project = LBS.concat <$> mapM (\(_, profile) -> profileBytes project profile) (Map.toList (configLanguages (projectConfig project)))

-- | What every cache key of a project holds: the canon that read it. Nothing project- or
-- repository-wide is in it: the version canon.edn names, the described version, and the
-- releases are stamped on after the cache, so a release, a commit, or a tag elsewhere leaves an
-- entry valid, and every side of the repository shares it. ref:dec/extraction-cache
-- ref:dec/repository-facts
projectCacheParts :: [LBS.ByteString]
projectCacheParts = [LBS.fromStrict (TE.encodeUtf8 (T.pack canonVersion))]

-- | The project with its side's repository facts read once, and a provider that answers from them
-- and keeps blames and messages in the cache. Outside a repository, or with no git, there are no
-- facts and the provider is the side's own, which reports git as unavailable per file as before.
-- ref:dec/repository-facts
withFacts :: Project -> IO (Project, Maybe Facts)
withFacts project = do
  read' <- repositoryFacts (projectDirectory project) (projectSide project)
  pure $ case read' of
    Right facts -> (project {projectGit = factsProvider (projectCache project) facts (projectGit project)}, Just facts)
    Left _ -> (project, Nothing)

-- | A file's extraction under a key, and its model as the side stands now: extracted without the
-- repository-wide answers, cached, and stamped with them and with the project's version, which a
-- release changes in canon.edn without changing the file. ref:dec/extraction-cache
throughCache :: Project -> Maybe Facts -> CacheKey -> (GitProvider -> IO (Either Text Extraction)) -> IO (Either Text Extraction)
throughCache project facts key extract = do
  cached <- lookupCached (projectDirectory project) (projectCache project) key
  fresh <- case cached of
    Just hit -> pure hit
    Nothing -> do
      made <- extract (bareProvider (projectGit project))
      storeCached (projectDirectory project) (projectCache project) key made
      pure made
  let version = configVersion (projectConfig project)
      versioned (Extraction model findings) = Extraction model {modelVersion = version} findings
  pure (maybe id (fmap . stampExtraction) facts (versioned <$> fresh))

-- | Extracts every walked file through the cache, so a review tool over the project sees the same
-- model the check does. ref:dec/extraction-cache
extractAll :: Project -> Walked -> IO [(FilePath, Either Text Extraction)]
extractAll unread walked = do
  (project, facts) <- withFacts unread
  extractAllWith facts project walked

extractAllWith :: Maybe Facts -> Project -> Walked -> IO [(FilePath, Either Text Extraction)]
extractAllWith facts project walked = do
  let config = projectConfig project
  interpreters <- lazyInterpreters project
  grammarBytes <- Map.fromList <$> mapM (\(lang, profile) -> (,) lang <$> profileBytes project profile) (Map.toList (configLanguages config))
  extractAllShared facts project interpreters grammarBytes walked

-- | Extraction with the interpreters and grammar bytes already made, which the round-trip gate
-- shares, so each interpreter is built once for both.
extractAllShared :: Maybe Facts -> Project -> Map.Map Text (IO (Either InterpretError Interpreter)) -> Map.Map Text LBS.ByteString -> Walked -> IO [(FilePath, Either Text Extraction)]
extractAllShared facts project interpreters grammarBytes walked = do
  let projectParts = projectCacheParts
  (folio, consumed) <- folioExtractions facts project walked interpreters grammarBytes projectParts
  let rest = [p | p <- walkedFiles walked, not (Set.member (idPathOf project p) consumed)]
  workers <- getNumCapabilities
  slots <- newQSem (max 1 workers)
  others <- mapConcurrently (\path -> (,) path <$> bracket_ (waitQSem slots) (signalQSem slots) (extractCached facts project interpreters grammarBytes projectParts path)) rest
  pure (folio ++ others)

-- | The extractions the Folio pages produce: one per page, its unit of kind doc with its findings,
-- and one per tangled file, parsed with the embedded language and relocated into the pages, so a
-- tangled file on disk is never extracted on its own. Returns the paths those extractions stand
-- for, pages and tangled files both. ref:dec/units-by-tangled-path
folioExtractions :: Maybe Facts -> Project -> Walked -> Map.Map Text (IO (Either InterpretError Interpreter)) -> Map.Map Text LBS.ByteString -> [LBS.ByteString] -> IO ([(FilePath, Either Text Extraction)], Set.Set FilePath)
folioExtractions facts project walked interpreters grammarBytes projectParts = case folioProfiles project of
  [] -> pure ([], Set.empty)
  profiles -> do
    result <- tangleWith project (Just walked) (\lang profile -> Map.findWithDefault (loadProjectInterpreter project profile) lang interpreters) []
    case result of
      Left err -> pure ([("folio", Left err)], Set.empty)
      Right (docs, tangled, findings) -> do
        let config = projectConfig project
            embeds = Map.unions [profileEmbeds p | (_, p) <- profiles]
            folioGrammar = LBS.concat [Map.findWithDefault LBS.empty lang grammarBytes | (lang, _) <- profiles]
        sources <- Map.fromList <$> mapM (\d -> (,) (docPath d) <$> LBS.readFile (resolvePath project (docPath d))) docs
        extracted <- mapM (extractTangled config embeds folioGrammar sources) tangled
        -- A block is checked for what it defines only when its tangled file was read; a file the
        -- grammar refuses is reported once, not once per block.
        let units = concat [modelAllUnits (extractionModel e) | (_, Right e, _) <- extracted]
            readBlocks = concat [tangledBlocks t | (_, Right _, t) <- extracted]
            definitions = blockDefinitionFindings readBlocks units
            duplicates = duplicateIdFindings docs
            pageOf d =
              let own = frontMatterFindings d ++ videoFindings d ++ [f | f <- findings ++ definitions, findingPath f == Just (docPath d)] ++ [f | f <- duplicates, docPath d == firstPathOf f]
                  Extraction m fs = pageExtraction config d
               in (docPath d, Right (Extraction m (fs ++ own)))
            failed = [(p, Left message) | ExtractionFailed p message <- findings]
            files = [(p, either Left Right e) | (p, e, _) <- extracted]
            consumed = Set.fromList (map docPath docs ++ map tangledPath tangled ++ map fst failed)
        pure (map pageOf docs ++ failed ++ files, consumed)
  where
    findingPath f = case f of
      BlockUndeclared p _ -> Just p
      BlockDoesNotDefine p _ _ -> Just p
      BlockCarriesComment p _ -> Just p
      BlockLanguageUnknown p _ _ -> Just p
      _ -> Nothing
    firstPathOf f = case f of
      DocIdDuplicate _ a _ -> a
      _ -> ""
    videoFindings d = case Map.lookup "video" (docFront d) of
      Just k | isReferenceKey k, Just r <- Map.lookup (ReferenceKey k) (registryEntries (projectRegistry project)), referenceKind r /= Video -> [VideoKeyNotVideo (docPath d) (ReferenceKey k)]
      _ -> []
    -- A tangled file is parsed as the language it embeds, cached by the pages that produce it,
    -- and reported stale when the file on disk differs from the assembly.
    extractTangled config embeds folioGrammar sources t = do
      let path = tangledPath t
          language = case tangledBlocks t of
            (b : _) -> blockLanguage b
            [] -> ""
          contributing = LBS.concat [Map.findWithDefault LBS.empty (blockSource b) sources | b <- tangledBlocks t]
          embedded = Map.lookup language embeds
          lang = maybe "" embeddingLanguage embedded
          grammar = Map.findWithDefault LBS.empty lang grammarBytes
      onDisk <- doesFileExist (resolvePath project path)
      current <- if onDisk then Just <$> TIO.readFile (resolvePath project path) else pure Nothing
      history <- if onDisk then maybe (pure LBS.empty) (`factsStamp` resolvePath project path) facts else pure LBS.empty
      let key = cacheKey (projectParts ++ [LBS.fromStrict (TE.encodeUtf8 (tangledText t)), contributing, folioGrammar, grammar, LBS.fromStrict (TE.encodeUtf8 (T.pack path)), history])
          stale = [TangledStale path | current /= Just (tangledText t)]
      fresh <- throughCache project facts key $ \provider -> do
        loaded <- maybe (pure Nothing) (fmap Just) (Map.lookup lang interpreters)
        case (embedded, Map.lookup lang (configLanguages config), loaded) of
          (Just _, Just profile, Just (Right interpreter)) ->
            either (Left . renderGrammarExtractError) (Right . relocate t) <$> extractWithProfileText provider config lang profile interpreter path path (tangledText t)
          (_, _, Just (Left err)) -> pure (Left (renderInterpretError err))
          _ -> pure (Left ("no language profile embeds " <> language))
      pure (path, fmap (\(Extraction m fs) -> Extraction m (fs ++ stale)) fresh, t)

-- | Records every piece of canonical material without a verdict as pending, each in the file of
-- its kind and subject, and drops the pending rows whose material no longer exists, removing a
-- file left with none. The files it could not read keep their rows, and name themselves, since
-- their comments are unknown rather than gone. ref:dec/comment-vetting ref:dec/human-sign-off
-- ref:dec/vetting-layout
ingestProject :: Project -> IO (FilePath, Int, Int, [VettingKey], [VettingKey], [Text])
ingestProject project = do
  survey <- surveyProject project Nothing
  let extracted = surveyExtracted survey
      unread = [failed | (failed, Left _) <- extracted]
      failures = [T.concat [T.pack failed, ": ", message] | (failed, Left message) <- extracted]
      existing = maybe emptyVetting id (projectVetting project)
      items = surveyMaterials survey
      (added, fresh) = ingest existing items
      unreadFiles = Set.fromList (concat [[commentFile f, docFile f] | f <- unread])
      (updated, dropped) = pruneVanished (`Set.notMember` unreadFiles) (Set.fromList (map materialKey items)) added
      dir = resolvePath project (configVetting (projectConfig project))
  writeVettingDirectory dir updated
  forM_ (Map.keys (vettingFiles existing)) $ \p ->
    if Map.member p (vettingFiles updated) then pure () else removeFile (dir </> p)
  pure (dir, Map.size (vettingEntries updated), Map.size (vettingFiles updated), fresh, dropped, failures)

-- | The canonical material that needs a human verdict, each finding with the text to read.
vetProject :: Project -> IO [(Finding, Maybe Text)]
vetProject project = do
  survey <- surveyProject project Nothing
  let texts = Map.fromList [(materialKey m, materialText m) | m <- surveyMaterials survey]
  pure [(f, findingKey f >>= (`Map.lookup` texts)) | (_, f) <- surveyFindings survey, attention f]

idPathOf :: Project -> FilePath -> FilePath
idPathOf project path = makeRelative (normalise (projectDirectory project)) (normalise path)

-- | Extracts one file through the profile that owns it, for the model subcommand.
extractFile :: Project -> FilePath -> IO (Either Text Extraction)
extractFile project path = do
  let config = projectConfig project
  case profileForPath (configLanguages config) path of
    Nothing -> pure (Left (T.pack path <> ": no language profile matches this path"))
    Just (lang, profile) | lang == "folio" || not (Map.null (profileEmbeds profile)) -> do
      result <- tangleProject project [path]
      pure $ case result of
        Left err -> Left err
        Right (docs, _, findings) -> case docs of
          (d : _) -> Right (let Extraction m fs = pageExtraction config d in Extraction m (fs ++ frontMatterFindings d ++ findings))
          [] -> Left (T.pack path <> ": " <> T.intercalate "; " (map renderFinding findings))
    Just (lang, profile) -> do
      loaded <- loadProjectInterpreter project profile
      case loaded of
        Left err -> pure (Left (renderInterpretError err))
        Right interpreter -> either (Left . renderGrammarExtractError) Right <$> extractWithProfile (projectGit project) config lang profile interpreter (idPathOf project path) path

-- | Reads a file through the profile that owns it and builds its lossless tree, for the spit
-- subcommand. A file no profile owns is one opaque node holding its text, and a binary file has no
-- tree, which is none here: a caller leaves it out on purpose. A Folio page is read by its page
-- grammar, as the tree does not tangle. ref:dec/lossless-green-tree ref:dec/opaque-files
greenOfProjectFile :: Project -> FilePath -> IO (Either Text (Maybe Green))
greenOfProjectFile project path = case profileForPath (configLanguages (projectConfig project)) path of
  Nothing -> Right <$> opaqueOfFile path
  Just (lang, profile) -> do
    loaded <- loadProjectInterpreter project profile
    case loaded of
      Left err -> pure (Left (renderInterpretError err))
      Right interpreter -> fmap (fmap (fmap (builtGreen . snd))) (greenOfFile interpreter lang profile (idPathOf project path) path)

-- | The syntax errors of a file as the grammar of the profile that owns it reads it, each as a line
-- with the file, the line and column of the token the parse failed at, and the tokens it expected
-- there; none when the file parses. A Folio page is not read here, and a file no profile owns is
-- opaque and a binary file is left out, so neither has errors. ref:dec/resilient-recovery
-- ref:dec/opaque-files
syntaxErrorsOfProjectFile :: Project -> FilePath -> IO (Either Text [Text])
syntaxErrorsOfProjectFile project path = case profileForPath (configLanguages (projectConfig project)) path of
  Nothing -> pure (Right [])
  Just (lang, profile)
    | lang == "folio" || not (Map.null (profileEmbeds profile)) -> pure (Right [])
    | otherwise -> do
        loaded <- loadProjectInterpreter project profile
        case loaded of
          Left err -> pure (Left (renderInterpretError err))
          Right interpreter -> do
            bytes <- LBS.toStrict <$> LBS.readFile path
            pure $ case classifyBytes bytes of
              Binary -> Right []
              Textual source -> case interpretTextResilient Nothing interpreter (map unitRuleName (profileUnits profile)) (profileStart profile) path source of
                Left err -> Left (renderInterpretError err)
                Right (_, _, errors) -> Right (map (renderSyntaxError path) errors)

-- | One file through the cache. Its key is what reaches its model: the file's bytes and path, its
-- grammar, and the history its blame reads, which is whether the side's commit holds the file and
-- the commit that last changed it there; no git process runs for it on a hit. ref:dec/extraction-cache
-- ref:dec/repository-facts
extractCached :: Maybe Facts -> Project -> Map.Map Text (IO (Either InterpretError Interpreter)) -> Map.Map Text LBS.ByteString -> [LBS.ByteString] -> FilePath -> IO (Either Text Extraction)
extractCached facts project interpreters grammarBytes projectParts path = do
  let config = projectConfig project
      profileFor = profileForPath (configLanguages config) path
  content <- LBS.readFile path
  history <- maybe (pure LBS.empty) (`factsStamp` path) facts
  loadedFor <- sequence (profileFor >>= \(lang, _) -> Map.lookup lang interpreters)
  let fixities = case loadedFor of
        Just (Right i) -> renderFixities (interpreterFixities i path)
        _ -> ""
      key =
        cacheKey
          ( projectParts
              ++ [ content
                 , history
                 , maybe LBS.empty (\(lang, _) -> Map.findWithDefault LBS.empty lang grammarBytes) profileFor
                 , LBS.fromStrict (TE.encodeUtf8 (T.pack (sharedPath (projectDirectory project) path)))
                 , -- The fixities the file's imports bring change how its operators group.
                   LBS.fromStrict (TE.encodeUtf8 fixities)
                 ]
          )
  throughCache project facts key $ \provider -> case profileFor of
    Just (lang, profile) -> sequence (Map.lookup lang interpreters) >>= \loaded -> case loaded of
      Just (Right interpreter) ->
        either (Left . renderGrammarExtractError) Right
          <$> extractAndRoundTrip project provider config lang profile interpreter path (LBS.toStrict content) (roundTripKey project (Map.findWithDefault LBS.empty lang grammarBytes) path (LBS.toStrict content) fixities)
      Just (Left err) -> pure (Left (renderInterpretError err))
      Nothing -> pure (Left "no interpreter for language")
    Nothing -> pure (Left "no language profile matches this path")

checkExtraction :: Project -> Map.Map VettingKey (Answer Assessment Evidence) -> (FilePath, Either Text Extraction) -> ([Finding], Set.Set ReferenceKey, Set.Set VettingKey, Set.Set ReferenceKey)
checkExtraction project assessments (path, extraction) = case extraction of
  Left message -> ([ExtractionFailed path message], Set.empty, Set.empty, Set.empty)
  Right (Extraction model findings) ->
    ( findings
        ++ checkFile (projectRegistry project) (projectLedger project) model
        ++ maybe [] (\v -> vettingFindings (configVersion config) v assessments model) (projectVetting project)
    , Set.fromList (concatMap (whyReferences . answerValue . decisionWhy) (modelDecisions model))
    , Set.fromList (map decisionKey (modelDecisions model))
    , requirementsCitedByTests (projectRegistry project) model
    )
  where
    config = projectConfig project

-- | The interpreter of a profile, with the fixities the files of the project that the language's
-- grammar lets a program declare bring to the files that import them, found by reading the
-- project's modules of that language (Canon.Fixity). A grammar with no such tables has none, and
-- no file is read for it. ref:dec/pratt-tables
loadProjectInterpreter :: Project -> Profile -> IO (Either InterpretError Interpreter)
loadProjectInterpreter project profile = do
  loaded <- loadProfileInterpreter (resolveProfile project profile)
  case loaded of
    Right interpreter | interpreterDeclaresFixities interpreter -> do
      walked <- projectFiles project Nothing
      let mine = [p | p <- walkedFiles walked, any (`T.isSuffixOf` T.pack (takeFileName p)) (profileExtensions profile)]
      sources <- mapM (\p -> (,) p <$> readSourceFile p) mine
      pure (Right (withImportedFixities (importedFixities sources) interpreter))
    other -> pure other

-- | One interpreter per language of the project, keyed by the language's name, for extraction
-- and for highlighting alike. ref:dec/highlight-by-lexer
projectInterpreters :: Project -> IO (Map.Map Text (Either InterpretError Interpreter))
projectInterpreters project = Map.fromList <$> mapM (\(lang, profile) -> (,) lang <$> loadProjectInterpreter project profile) (Map.toList (configLanguages (projectConfig project)))

-- | One interpreter per language, each built the first time a file of the language misses the
-- cache, so a check whose every file is cached builds none. Each is a write-once cell: the first
-- caller builds it and every other waits for and shares that one, the only state the extraction
-- threads share. ref:dec/extraction-cache
lazyInterpreters :: Project -> IO (Map.Map Text (IO (Either InterpretError Interpreter)))
lazyInterpreters project = Map.fromList <$> mapM (\(lang, profile) -> (,) lang <$> once (loadProjectInterpreter project profile)) (Map.toList (configLanguages (projectConfig project)))

-- | An action run at most once, its result kept for every later call.
once :: IO a -> IO (IO a)
once action = do
  cell <- newMVar Nothing
  pure $ modifyMVar cell $ \held -> case held of
    Just value -> pure (held, value)
    Nothing -> do
      value <- action
      pure (Just value, value)

-- | The languages of the project that embed another: the Folio pages. ref:dec/folio-language
folioProfiles :: Project -> [(Text, Profile)]
folioProfiles project = [(lang, p) | (lang, p) <- Map.toList (configLanguages (projectConfig project)), lang == "folio" || not (Map.null (profileEmbeds p))]

-- | Scans every page of the project, or only the given ones, and assembles the files their
-- blocks tangle to, with the findings a block raises on its own: no declaration, a comment in
-- its body, or a language the page's profile does not embed. What a block defines is checked
-- where units are known. ref:dec/tangle-in-canon
tangleProject :: Project -> [FilePath] -> IO (Either Text ([Document], [Tangled], [Finding]))
tangleProject project = tangleWith project Nothing (\_ profile -> loadProjectInterpreter project profile)

-- | Tangles with the walk and the interpreters a check already has, so a check walks the project
-- and builds each grammar once; the pages are scanned at once.
tangleWith :: Project -> Maybe Walked -> (Text -> Profile -> IO (Either InterpretError Interpreter)) -> [FilePath] -> IO (Either Text ([Document], [Tangled], [Finding]))
tangleWith project known interpreterFor only = case folioProfiles project of
  [] -> pure (Left "no language in canon.edn embeds another, so there is nothing to tangle")
  profiles -> do
    walked <- maybe (projectFiles project Nothing) pure known
    let wanted = map (idPathOf project) only
    results <- mapM (scanLanguage walked wanted) profiles
    case sequence results of
      Left err -> pure (Left err)
      Right perLanguage ->
        let docs = concatMap fst perLanguage
            findings = concatMap snd perLanguage
            embeds = Map.unions [profileEmbeds p | (_, p) <- profiles]
            blocks = concatMap docBlocks docs
            byLanguage = Map.fromListWith (flip (++)) [(blockLanguage b, [b]) | b <- blocks]
            unknown = [BlockLanguageUnknown (blockSource b) (blockLine b) (blockLanguage b) | b <- blocks, not (Map.member (blockLanguage b) embeds)]
            tangled = concat [assemble e bs | (lang, bs) <- Map.toList byLanguage, Just e <- [Map.lookup lang embeds]]
            own = concat [blockFindings e b | b <- blocks, Just e <- [Map.lookup (blockLanguage b) embeds]]
         in pure (Right (docs, tangled, findings ++ unknown ++ own))
  where
    scanLanguage walked wanted (lang, profile) = do
      loaded <- interpreterFor lang profile
      case loaded of
        Left err -> pure (Left (renderInterpretError err))
        Right interpreter -> do
          let mine = [p | p <- walkedFiles walked, any (`T.isSuffixOf` T.pack (takeFileName p)) (profileExtensions profile), null wanted || idPathOf project p `elem` wanted]
          scanned <- mapConcurrently (scanOne interpreter profile) mine
          pure (Right ([d | Right d <- scanned], [f | Left f <- scanned]))
    scanOne interpreter profile path = do
      source <- readSourceFile path
      pure $ case interpretText interpreter (profileStart profile) path source of
        Left err -> Left (ExtractionFailed path (renderInterpretError err))
        Right tree -> Right (scanDocument (idPathOf project path) tree)
    blockFindings embedding b =
      [BlockUndeclared (blockSource b) (blockLine b) | not (blockDeclared b)]
        ++ [BlockCarriesComment (blockSource b) (blockLine b + line) | line <- commentLines embedding (blockBody b)]
    -- A comment is found by the embedded language's syntax; a pragma is not one, and dashes
    -- inside an operator are not one either.
    commentLines embedding body =
      [ positionLine (spanStart (locatedSpan c))
      | c <- scanCommentsWith (embeddingComments embedding) (T.unlines body)
      , let Position line column = spanStart (locatedSpan c)
      , let text = if line >= 1 && line <= length body then body !! (line - 1) else ""
      , let after = T.drop (column - 1) text
      , not ("{-#" `T.isPrefixOf` after)
      , not (T.take 2 after == "--" && column > 1 && T.index text (column - 2) `elem` ("!#$%&*+./<=>?@\\^|~-" :: String))
      ]

-- | Whether a finding fails the check under the project's taxes: material owed a verdict fails
-- only while the sign-off tax is paid; every other failing finding fails regardless.
-- ref:dec/tax-opt-out
findingFails :: Config -> Finding -> Bool
findingFails config f
  | findingPending f = taxSignOff (configTaxes config) == TaxPaid
  | otherwise = findingSeverity f == Failing

-- | The round-trip gate: each file of the project read through the profile that owns it, or as one
-- opaque node, printed back and compared byte for byte with the bytes read; a binary file is left
-- out and counted. An outcome is kept in the cache under the file's bytes, the grammar and the
-- canon that read it, so a file that has not changed is not parsed again. A file with no tree whose
-- extraction already failed is reported there and not here. ref:dec/round-trip-gate
roundTripFiles :: Project -> Maybe FilePath -> Map.Map Text (IO (Either InterpretError Interpreter)) -> Map.Map Text LBS.ByteString -> [(FilePath, Either Text Extraction)] -> IO ([Finding], RoundTripSummary)
roundTripFiles project target interpreters grammarBytes extracted = do
  walked <- projectAllFiles project target
  workers <- getNumCapabilities
  slots <- newQSem (max 1 workers)
  results <- mapConcurrently (\path -> bracket_ (waitQSem slots) (signalQSem slots) ((,) path <$> one path)) (walkedFiles walked)
  let failedExtraction = Set.fromList [normalise p | (p, Left _) <- extracted]
      keep (path, outcome) = case outcome of
        Just (NoTree _) | normalise path `Set.member` failedExtraction -> Nothing
        Just o -> outcomeFinding path o
        Nothing -> Nothing
  pure (concatMap (maybe [] pure . keep) results, RoundTripSummary (length [() | (_, Just _) <- results]) (length [() | (_, Nothing) <- results]))
  where
    config = projectConfig project
    one path = do
      bytes <- BS.readFile path
      case classifyBytes bytes of
        Binary -> pure Nothing
        Textual source -> Just <$> case profileForPath (configLanguages config) path of
          Nothing -> evaluated (judge bytes (Right (render (opaqueGreen source))))
          Just (lang, profile) -> do
            loaded <- sequence (Map.lookup lang interpreters)
            let fixities = case loaded of
                  Just (Right i) -> renderFixities (interpreterFixities i path)
                  _ -> ""
                key = roundTripKey project (Map.findWithDefault LBS.empty lang grammarBytes) path bytes fixities
            cached <- lookupEntry (projectDirectory project) key
            case cached of
              Just outcome -> pure outcome
              Nothing -> do
                outcome <- evaluated $ case loaded of
                  Just (Right interpreter) -> judge bytes (render . builtGreen <$> greenOfText interpreter lang profile (idPathOf project path) path source)
                  Just (Left err) -> NoTree (renderInterpretError err)
                  Nothing -> NoTree ("no interpreter for " <> lang)
                storeEntry (projectDirectory project) key outcome
                pure outcome
    evaluated outcome = outcome <$ evaluate (length (show outcome))

-- | Where a file's round-trip outcome is kept: under its bytes, its path, the grammar and the
-- fixities that read it, and the canon that read it. Extraction stores the outcome under this key
-- when it reads the file for the gate too, and the gate reads it from here. ref:dec/round-trip-gate
roundTripKey :: Project -> LBS.ByteString -> FilePath -> BS.ByteString -> Text -> CacheKey
roundTripKey project grammar path bytes fixities =
  cacheKey
    ( projectCacheParts
        ++ [ "roundtrip-1"
           , LBS.fromStrict bytes
           , grammar
           , LBS.fromStrict (TE.encodeUtf8 (T.pack (sharedPath (projectDirectory project) path)))
           , LBS.fromStrict (TE.encodeUtf8 fixities)
           ]
    )

-- | Extracts a file as extractWithProfile does and, where the file has one build and no syntax
-- error, from the same parse prints the tree back and keeps the round-trip gate's outcome for it,
-- so a check parses each file once for both. A file with an outcome kept already, with conditional
-- builds, that a page of a Folio embeds, or that has a syntax error is read as before, and the gate
-- reads it itself. ref:dec/round-trip-gate
extractAndRoundTrip :: Project -> GitProvider -> Config -> Text -> Profile -> Interpreter -> FilePath -> BS.ByteString -> CacheKey -> IO (Either GrammarExtractError Extraction)
extractAndRoundTrip project provider config lang profile interpreter path bytes key = do
  let idPath = idPathOf project path
      plain = extractWithProfileText provider config lang profile interpreter idPath path . TE.decodeUtf8With TEE.lenientDecode
      single = lang /= "folio" && Map.null (profileEmbeds profile) && not (interpreterPreprocesses interpreter)
  kept <- if single then lookupEntry (projectDirectory project) key else pure (Just RoundTrips)
  case (classifyBytes bytes, kept :: Maybe Outcome) of
    (Textual source, Nothing) -> case greenAndUnits interpreter lang profile idPath path source of
      Right (built, units, 0) -> do
        let outcome = judge bytes (Right (render (builtGreen built)))
        _ <- evaluate (length (show outcome))
        storeEntry (projectDirectory project) key outcome
        extractWithProfileTextFrom (Just units) provider config lang profile interpreter idPath path source
      _ -> plain bytes
    _ -> plain bytes

-- | Which family a file of the project belongs to for its canonical form: a ledger or canon.edn,
-- whose form canon owns and every project has, or a source file of a language the project adopts.
data FileFamily
  = LedgerFile Family
  | SourceFile Text Profile

-- | What giving files their canonical form needs: the project, the order of its ledgers, how often
-- each key is cited, how recent each decision is, and the interpreters the adopted languages are read
-- by. ref:dec/fmt-reorder
data FormContext = FormContext
  { formProject :: Project
  , formOrder :: LedgerOrder
  , formCounts :: Map.Map Text Int
  , formRecency :: Map.Map Text Recency
  , formInterpreters :: Map.Map Text (IO (Either InterpretError Interpreter))
  , formGrammarBytes :: Map.Map Text LBS.ByteString
  }

-- | A context, with the ledger order the command line asks for or else the project's.
formContext :: Project -> Maybe LedgerOrder -> Map.Map Text Int -> Map.Map Text (IO (Either InterpretError Interpreter)) -> Map.Map Text LBS.ByteString -> FormContext
formContext project override counts interpreters grammarBytes =
  FormContext project (fromMaybe (configLedgerOrder (projectConfig project)) override) counts (recencyOf (projectLedger project)) interpreters grammarBytes

-- | A context that makes its own interpreters, for fmt.
newFormContext :: Project -> Maybe LedgerOrder -> Map.Map Text Int -> IO FormContext
newFormContext project override counts = do
  interpreters <- lazyInterpreters project
  grammarBytes <- Map.fromList <$> mapM (\(lang, profile) -> (,) lang <$> profileBytes project profile) (Map.toList (configLanguages (projectConfig project)))
  pure (formContext project override counts interpreters grammarBytes)

-- | How often each key is cited by the comments of every file of the project, as the check counts
-- them, which the order of a ledger by citations needs whole. ref:dec/ledger-order
projectCitationCounts :: Project -> IO (Map.Map Text Int)
projectCitationCounts unread = do
  (project, facts) <- withFacts unread
  walked <- projectFiles project Nothing
  extracted <- map (quietLedger project) <$> extractAllWith facts project walked
  pure (citationCounts extracted)

-- | The files of the project that have a canonical form under a target: the ledgers and canon.edn
-- that exist, and the files of the languages the project adopts among those walked.
adoptedFiles :: Project -> Maybe FilePath -> [FilePath] -> IO [(FilePath, FileFamily)]
adoptedFiles project target walked = do
  let config = projectConfig project
      named = [(configDecisions config, FamilyDecisions), (configRegistry config, FamilyRegistry), (configExemptions config, FamilyExemptions), (configFileName, FamilyConfig)]
      inScope p = case target of
        Nothing -> True
        Just t -> normalise (resolvePath project t) `isPrefixOf` p
      ledgers = [(normalise (resolvePath project f), fam) | (f, fam) <- named]
  present <- filterM (doesFileExist . fst) [l | l@(p, _) <- ledgers, inScope p]
  let owned = Set.fromList (map (normalise . fst) ledgers)
      sources = [(p, SourceFile lang profile) | p <- walked, normalise p `Set.notMember` owned, Just (lang, profile) <- [profileForPath (configLanguages config) p], lang `elem` configAdopt config]
  pure ([(p, LedgerFile fam) | (p, fam) <- present] ++ sources)

-- | The form of one adopted file: its canonical text when it is not already in it, with the reason
-- when it cannot be written. A refusal leaves the file as it is. With a cache, the outcome of a
-- file is kept under its bytes, its grammar, the sets that apply, and for a ledger the counts and
-- recency that order it. ref:dec/fmt-reorder
formOfFile :: Bool -> FormContext -> (FilePath, FileFamily) -> IO Form
formOfFile cached ctx (path, family) = do
  bytes <- BS.readFile path
  case classifyBytes bytes of
    Binary -> pure (FormUnsupported "the file is binary")
    Textual text -> case family of
      LedgerFile fam -> do
        let key = formKey ctx Nothing ["ledger", T.pack (show fam), T.pack (show (formOrder ctx)), T.pack (show (Map.toList (formCounts ctx))), T.pack (show (Map.toList (fmap show (formRecency ctx))))] path bytes
        through key (pure (decide text (formatLedger fam (formOrder ctx) (formCounts ctx) (formRecency ctx) text)))
      SourceFile lang profile -> do
        let single = lang /= "folio" && Map.null (profileEmbeds profile)
        loaded <- sequence (Map.lookup lang (formInterpreters ctx))
        case loaded of
          _ | not single -> pure (FormUnsupported "the language embeds other languages, which fmt does not read yet")
          Just (Right interpreter)
            | interpreterPreprocesses interpreter, Just line <- directiveLine text -> pure (FormUnsupported ("line " <> T.pack (show line) <> " is a preprocessor directive, which can make the file several programs, so fmt does not reorder it"))
            | otherwise -> case setsOf project lang interpreter of
                Left why -> pure (FormRefused why)
                Right sets
                  | null sets -> pure FormCanonical
                  | otherwise -> do
                      let key = formKey ctx (Just lang) ["source", lang, T.pack (show sets), renderFixities (interpreterFixities interpreter path)] path bytes
                      through key (pure (decide text (formatSource interpreter lang profile (idPathOf project path) path sets text)))
          Just (Left err) -> pure (FormRefused (renderInterpretError err))
          Nothing -> pure (FormRefused ("no interpreter for " <> lang))
  where
    project = formProject ctx
    decide text result = case result of
      Left why | why == syntaxErrorsMessage -> FormUnparsed
      Left why -> FormRefused why
      Right out -> if out == text then FormCanonical else FormReordered out
    through key compute
      | not cached = compute
      | otherwise = do
          hit <- lookupEntry (projectDirectory project) key
          case hit of
            Just form -> pure form
            Nothing -> do
              form <- compute
              let kept = case form of
                    FormReordered _ -> FormReordered ""
                    other -> other
              _ <- evaluate (length (show form))
              storeEntry (projectDirectory project) key kept
              pure form

-- The first line of a text that is a preprocessor directive: a line that starts with a hash.
directiveLine :: Text -> Maybe Int
directiveLine text = case [n | (n, l) <- zip [1 :: Int ..] (T.lines text), "#" `T.isPrefixOf` T.stripStart l, not ("#!" `T.isPrefixOf` T.stripStart l)] of
  (n : _) -> Just n
  [] -> Nothing

-- The key a file's form is cached under: its bytes and path, what decides its order, and the canon
-- that read it.
formKey :: FormContext -> Maybe Text -> [Text] -> FilePath -> BS.ByteString -> CacheKey
formKey ctx lang parts path bytes =
  cacheKey
    ( projectCacheParts
        ++ ["fmt-1", LBS.fromStrict bytes, LBS.fromStrict (TE.encodeUtf8 (T.pack (sharedPath (projectDirectory (formProject ctx)) path)))]
        ++ [LBS.fromStrict (TE.encodeUtf8 p) | p <- parts]
        ++ [maybe LBS.empty (\l -> Map.findWithDefault LBS.empty l (formGrammarBytes ctx)) lang]
    )

-- The reorderable sets that apply to a language: its table's sets, the project's own over the
-- default, leaving out a default that names a rule the project's grammar lacks and a set that is
-- held. ref:dec/fidelity-tables
setsOf :: Project -> Text -> Interpreter -> Either Text [Reorderable]
setsOf project lang interpreter = case defaultTables of
  Left err -> Left (renderDecodeError "defaults/fidelity.edn" err)
  Right defaults -> do
    effective <- effectiveTable defaults (projectConfig project) lang
    let grammar = parserRules interpreter
        held = Map.keysSet (effectiveHeld effective)
    pure [r' | (r, source) <- effectiveReorderable effective, reorderableNameText r `Set.notMember` held, Just r' <- [if source == FromDefault then applicableSet grammar r else Just r]]

-- | The findings of the files of adopted families that are not in their canonical form, which fail the
-- check, and the files whose form cannot be written. The ledgers and canon.edn are every project's;
-- the source languages are the ones the project adopts. Under a target the citation counts that order
-- a ledger are still the whole project's. ref:dec/fmt-reorder
canonicalFormFindings :: Project -> Maybe FilePath -> Walked -> [(FilePath, Either Text Extraction)] -> Map.Map Text (IO (Either InterpretError Interpreter)) -> Map.Map Text LBS.ByteString -> IO [Finding]
canonicalFormFindings project target walked extracted interpreters grammarBytes = do
  files <- adoptedFiles project target (walkedFiles walked)
  counts <- case target of
    Nothing -> pure (citationCounts extracted)
    Just _ | any isLedger files -> projectCitationCounts project
    Just _ -> pure Map.empty
  let ctx = formContext project Nothing counts interpreters grammarBytes
  forms <- mapM (\f -> (,) (fst f) <$> formOfFile True ctx f) files
  pure (concat [finding p form | (p, form) <- forms])
  where
    isLedger (_, LedgerFile _) = True
    isLedger _ = False
    finding p form = case form of
      FormReordered _ -> [NotCanonicalForm p]
      FormRefused why -> [CanonicalFormRefused p why]
      _ -> []
