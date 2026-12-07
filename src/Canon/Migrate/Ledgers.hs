-- | canon migrate --ledgers converts the YAML ledgers of before canon 0.4.0 to EDN and rewrites
-- the ids that name their entries. Four things change, and the command does all of them or none:
--
-- * each ledger the configuration names, the decisions, the registry and the exemptions, is read as
--   canon read it and written as EDN, its entries in the order the YAML had them and the comments
--   above an entry kept above it, each key a keyword with a namespace (DEC-x is :dec/x, REQ-x is
--   :req/x, any other key :ref/x), each prose a literal multi-line string;
-- * each file of the vetting directory is written the same way, with the ids in its keys rewritten;
-- * canon.edn names the EDN files in place of the YAML ones, where it names any;
-- * every id that is cited in a tracked text file is rewritten, the old form of a decision's id
--   after ref: as the new, and the id of an entry of a ledger written without ref: where it
--   stands as a word.
--
-- Nothing is written until every file has been converted and has read back as the same ledger with
-- no more changed than its ids, which is what makes the conversion a change of how a ledger is
-- written and nothing it says; the YAML is removed last. A second run finds nothing to do, so a
-- branch that was rebased on a migrated one can run it again to carry what it added.
--
-- Where a ledger is YAML and its EDN is there too, which is a branch that added to the YAML while
-- main moved to EDN, the two are merged (ref:dec/migrate-rebase): the entries the EDN lacks are
-- appended to it as they stand, the entries in both that read the same are left, and entries in
-- both that differ are a conflict reported at their line on both sides, with nothing written.
-- With a revision, the YAML ledgers are read at that revision in place of the working tree, which
-- is how a branch's entries are carried onto a tree that has lost the YAML.
-- ref:dec/edn-ledgers
module Canon.Migrate.Ledgers
  ( LedgersMigration (..)
  , Rewrite (..)
  , MergeSummary (..)
  , migrateLedgers
  , migrateLedgersFrom
  , renderLedgersMigration
  , rewriteText
  , citationCounts
  , ledgersChanged
  , withTempDirectory
  , yamlDuplicates
  , convertDecisions
  , convertRegistry
  , convertExemptions
  ) where

import Canon.Config (Config (..), configFileName, defaultConfig, legacyConfigFileName, renderConfigError)
import Canon.Config.Read (readConfigFile)
import Canon.Decisions
import Canon.Edn.Print (printMapWithComments)
import Canon.Edn.Value (Value (..))
import Canon.Exemptions
import Canon.Git.Shell (runGit, runGitBytes)
import Canon.IR.Classify (Classified (..), classifyBytes)
import Canon.Ignore (isIgnored, parseIgnorePattern)
import Canon.Git.Attributes (extendAttributes, ledgerAttributeLines)
import Canon.Ledger.Edn (isLegacyFile, keyValue)
import Canon.Migrate (yamlComments)
import Canon.Migrate.Merge (Conflict (..), Merged (..), mergeLedgerText)
import Canon.Model.Id (ReferenceKey (..), ledgerPrefixes, legacyKey, normalizeKey)
import Canon.Registry
import Canon.Vetting (VettingEntry (..), parseVetting, readLegacyVettingFile, renderVetting)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isAscii)
import Data.List (isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Yaml.Parser (YamlValue (..), readYamlFile)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, listDirectory, pathIsSymbolicLink, removeDirectoryRecursive, removeFile)
import System.FilePath (takeDirectory)
import System.IO.Error (isAlreadyExistsError, tryIOError)
import System.FilePath (dropExtension, normalise, replaceExtension, takeExtension, (<.>), (</>))

-- | One id that was rewritten: whether it was a citation, written after ref:, and the id as it was.
data Rewrite = Rewrite
  { rewriteCitation :: Bool
  , rewriteOld :: Text
  }
  deriving (Eq, Show)

-- | What the migration of a directory did, or would do.
data LedgersMigration = LedgersMigration
  { migratedLedgers :: [(FilePath, FilePath)]
  , migratedVerdictFiles :: Int
  , migratedConfig :: Bool
  , migratedFiles :: [(FilePath, [Rewrite])]
  , migrationProblems :: [Text]
  , migratedMerges :: [MergeSummary]
  -- ^ the YAML ledgers and verdict files merged into an EDN file that was there
  , migratedAttributes :: Bool
  -- ^ whether the lines that give the ledgers the merge driver were added to .gitattributes
  }
  deriving (Eq, Show)

-- | One YAML file merged into the EDN file that was there: the entries added to it, the entries it
-- already had, and whether the YAML is removed, which it is not when it is read at a revision.
data MergeSummary = MergeSummary
  { mergeSource :: FilePath
  , mergeTarget :: FilePath
  , mergeAdded :: Int
  , mergeSame :: Int
  , mergeRemoves :: Bool
  }
  deriving (Eq, Show)

-- | Whether the migration changed the ledgers, the configuration or any id, apart from adding the
-- lines of the merge driver to .gitattributes.
ledgersChanged :: LedgersMigration -> Bool
ledgersChanged m = not (null (migratedLedgers m) && null (migratedMerges m) && migratedVerdictFiles m == 0 && not (migratedConfig m) && null (migratedFiles m))

-- | The citations rewritten, counted by the prefix of the id.
citationCounts :: LedgersMigration -> Map Text Int
citationCounts m = Map.fromListWith (+) [(T.takeWhile (/= '-') (rewriteOld r), 1) | (_, rs) <- migratedFiles m, r <- rs, rewriteCitation r]

-- | The lines the command prints. With a check they say what would change.
renderLedgersMigration :: Bool -> LedgersMigration -> [Text]
renderLedgersMigration check m
  | not (null (migrationProblems m)) = migrationProblems m
  | nothing = ["nothing to migrate: the ledgers are EDN and no id is written the old way"]
  | otherwise =
      [T.concat [verb "convert" "converted", " ", T.pack from, " to ", T.pack to] | (from, to) <- migratedLedgers m, to `notElem` map mergeTarget (migratedMerges m)]
        ++ [ T.concat [verb "merge" "merged", " ", T.pack (mergeSource g), " into ", T.pack (mergeTarget g), ": ", T.pack (show (mergeAdded g)), " entries added, ", T.pack (show (mergeSame g)), " already there", if mergeRemoves g then "; " <> T.pack (mergeSource g) <> (if check then " would be removed" else " removed") else ""]
           | g <- migratedMerges m
           ]
        ++ [T.concat [verb "convert" "converted", " ", T.pack (show (migratedVerdictFiles m)), " verdict files of the vetting directory"] | migratedVerdictFiles m > 0]
        ++ [T.concat [verb "update" "updated", " ", T.pack configFileName, " to name the EDN ledgers"] | migratedConfig m]
        ++ [T.concat [verb "add" "added", " the merge driver canon-ledger to .gitattributes for the ledgers; `canon setup-git` sets it in this clone's git configuration"] | migratedAttributes m]
        ++ [ T.concat [verb "rewrite" "rewrote", " ", T.pack (show (length rs)), " ids and locators in ", T.pack (show (length (migratedFiles m))), " files, ", T.intercalate ", " [T.pack (show n) <> " ref:" <> T.toLower p <> "/ citations" | (p, n) <- Map.toList (citationCounts m)]]
           | let rs = concatMap snd (migratedFiles m)
           , not (null rs)
           ]
  where
    verb future past = if check then "would " <> future else past
    nothing = null (migratedLedgers m) && null (migratedMerges m) && migratedVerdictFiles m == 0 && not (migratedConfig m) && null (migratedFiles m) && not (migratedAttributes m)

-- The characters an id is made of after its prefix and dash.
isKeyChar :: Char -> Bool
isKeyChar c = isAscii c && isAlphaNum c || c `elem` ("._-" :: String)

-- | A text with its ids written the new way, and the ids it rewrote. An id is DEC- or REQ- and a
-- name, standing as a word, not at the end of a longer name or path. After ref: every such id is
-- rewritten, whether or not a ledger has it, as DEC-x is dec/x; elsewhere only an id of the known
-- set is, so that an example in prose is left alone. ref:dec/edn-ledgers
rewriteText :: Set Text -> Text -> (Text, [Rewrite])
rewriteText known text
  | not (any (`T.isInfixOf` text) markers) = (text, [])
  | otherwise = let (pieces, rewrites) = go "" text in (T.concat pieces, rewrites)
  where
    markers = [p <> "-" | p <- ledgerPrefixes]
    -- the last four characters written so far, then what is left to read
    go :: Text -> Text -> ([Text], [Rewrite])
    go carried t = case next t of
      Nothing -> ([t], [])
      Just (before, marker, rest) ->
        let context = T.takeEnd 4 (carried <> before)
            previous = T.takeEnd 1 context
            name = T.dropWhileEnd (not . (\c -> isAscii c && isAlphaNum c)) (T.takeWhile isKeyChar rest)
            old = marker <> name
            citation = "ref:" `T.isSuffixOf` context
            boundary = T.null previous || not (T.all (\c -> isKeyChar c || c == '/') previous)
            replaced = T.toLower (T.dropEnd 1 marker) <> "/" <> name
         in if boundary && not (T.null name) && (citation || Set.member old known)
              then
                let (more, rewrites) = go (T.takeEnd 4 replaced) (T.drop (T.length name) rest)
                 in (before : replaced : more, Rewrite citation old : rewrites)
              else
                let (more, rewrites) = go (T.takeEnd 4 (before <> marker)) rest
                 in (before : marker : more, rewrites)
    -- the text before the nearest marker, the marker, and the text after it
    next t = case [(b, m, T.drop (T.length m) r) | m <- markers, let (b, r) = T.breakOn m t, not (T.null r)] of
      [] -> Nothing
      found -> Just (foldr1 (\a@(b1, _, _) c@(b2, _, _) -> if T.length b1 <= T.length b2 then a else c) found)

-- The keys of the top-level map of a YAML file, in the order written.
yamlOrder :: FilePath -> IO (Either Text [Text])
yamlOrder path = do
  r <- try (readYamlFile path) :: IO (Either SomeException YamlValue)
  pure $ case r of
    Right (Mapping entries _) -> Right (map fst entries)
    Right _ -> Left "the file is not a map"
    Left err -> Left (T.pack (show err))

-- | The EDN text of a YAML decision ledger: its entries in the order written, the comments above
-- an entry kept, the prose of each with its ids rewritten. It is only text if the text reads back
-- as the ledger the YAML holds, and differs from it in nothing but the ids.
convertDecisions :: Set Text -> FilePath -> IO (Either Text Text)
convertDecisions known path = do
  legacy <- readLegacyLedgerFile path
  order <- yamlOrder path
  comments <- yamlComments <$> TIO.readFile path
  pure $ case (legacy, order) of
    (Left err, _) -> Left (renderLedgerError err)
    (_, Left err) -> Left err
    (Right (Ledger old), Right keys) ->
      let rw = fst . rewriteText known
          new = Map.map (\e -> e {entryQuestion = rw (entryQuestion e), entryAnswer = rw <$> entryAnswer e}) old
          rows = [(map rw (Map.findWithDefault [] raw comments), keyValue key, entryToValue e) | raw <- keys, let key = ReferenceKey (normalizeKey raw), Just e <- [Map.lookup key new]]
          text = printMapWithComments rows
       in verified (length rows == Map.size new) (fmap (Map.map legacyDecision . ledgerEntries) (parseLedger text) == Right (Map.map legacyDecision old) && parseLedger text == Right (Ledger new)) text

-- | The EDN text of a YAML registry, on the same terms: the ids in a title and in a locator, which
-- points into a ledger as canonical_decisions.yaml#DEC-x does, are written the new way, so that a
-- second migration finds nothing left to rewrite.
convertRegistry :: Set Text -> FilePath -> IO (Either Text Text)
convertRegistry known path = do
  legacy <- readLegacyRegistryFile path
  order <- yamlOrder path
  comments <- yamlComments <$> TIO.readFile path
  pure $ case (legacy, order) of
    (Left err, _) -> Left (renderRegistryError err)
    (_, Left err) -> Left err
    (Right (Registry old), Right keys) ->
      let rw = fst . rewriteText known
          new = Map.map (\r -> r {referenceTitle = rw (referenceTitle r), referenceLocator = migratedLedgerFile (rw (referenceLocator r))}) old
          rows = [(map rw (Map.findWithDefault [] raw comments), keyValue key, referenceToValue r) | raw <- keys, let key = ReferenceKey (normalizeKey raw), Just r <- [Map.lookup key new]]
          text = printMapWithComments rows
       in verified (length rows == Map.size new) (fmap (Map.map legacyReference . registryEntries) (parseRegistry text) == Right (Map.map legacyReference old) && parseRegistry text == Right (Registry new)) text

-- | The EDN text of a YAML exemptions file, on the same terms. A subject that is a ledger or a
-- registry key written in full has its id rewritten like any other.
convertExemptions :: Set Text -> FilePath -> IO (Either Text Text)
convertExemptions known path = do
  legacy <- readLegacyExemptionsFile path
  order <- yamlOrder path
  comments <- yamlComments <$> TIO.readFile path
  pure $ case (legacy, order) of
    (Left err, _) -> Left (renderExemptionsError err)
    (_, Left err) -> Left err
    (Right (Exemptions old), Right keys) ->
      let rw = fst . rewriteText known
          subject s = case [(p, r) | p <- ["ledger/", "registry/"], Just r <- [T.stripPrefix p s]] of
            ((p, r) : _) -> p <> normalizeKey r
            [] -> s
          oldSubject s = case [(p, r) | p <- ["ledger/", "registry/"], Just r <- [T.stripPrefix p s]] of
            ((p, r) : _) -> p <> legacyKey r
            [] -> s
          new = Map.fromList [(subject k, e {exemptionReason = rw (exemptionReason e)}) | (k, e) <- Map.toList old]
          rows = [(map rw (Map.findWithDefault [] raw comments), EStr (subject raw), exemptionToValue e) | raw <- keys, Just e <- [Map.lookup (subject raw) new]]
          text = printMapWithComments rows
          back = Map.fromList [(oldSubject k, e) | (k, e) <- Map.toList (either (const Map.empty) exemptionEntries (parseExemptions text))]
          sameButReason a b = Map.map (\e -> e {exemptionReason = T.empty}) a == Map.map (\e -> e {exemptionReason = T.empty}) b
       in verified (length rows == Map.size new) (parseExemptions text == Right (Exemptions new) && sameButReason back old) text

verified :: Bool -> Bool -> Text -> Either Text Text
verified complete readsBack text
  | not complete = Left "an entry of the YAML was not converted"
  | not readsBack = Left "the converted file does not read back as the ledger the YAML holds, so nothing was written"
  | otherwise = Right text

-- A file the migration converts: where it was, where it goes, and what is written there.
data Conversion = Conversion
  { convertedFrom :: FilePath
  , convertedTo :: FilePath
  , convertedText :: Text
  , convertedLabel :: FilePath
  -- ^ how the YAML is named in a message: its path, or the revision and its path
  , convertedYaml :: FilePath
  -- ^ where the YAML is read from, which is a copy of it when it comes from a revision
  }

-- | Migrates the ledgers of a directory and of the projects nested below it, each of which has a
-- canon.edn or canon.yaml of its own and answers for its own ledgers and ids, skipping the files
-- that match a pattern when it rewrites ids. With a check, nothing is written or removed.
migrateLedgers :: Bool -> [Text] -> FilePath -> IO LedgersMigration
migrateLedgers = migrateLedgersFrom Nothing

-- | The same, with the YAML ledgers and verdict files read at a revision of the repository in place
-- of the working tree, and left where they are in it. A branch that has been rebased onto a migrated
-- main has no YAML left, and this carries what it added to the YAML at its earlier tip.
-- ref:dec/migrate-rebase
migrateLedgersFrom :: Maybe String -> Bool -> [Text] -> FilePath -> IO LedgersMigration
migrateLedgersFrom from check skips directory = do
  tracked <- trackedFilesOf directory
  let nested = sort [T.unpack (T.dropEnd (T.length name + 1) path) | path <- map T.pack tracked, name <- ["canon.edn", "canon.yaml"], ("/" <> name) `T.isSuffixOf` path]
      nestedDirs = Set.toAscList (Set.fromList nested)
  root <- migrateOne from check skips nestedDirs directory
  inner <- forM nestedDirs $ \d -> do
    m <- migrateOne from check skips [n | n <- nestedDirs, (d ++ "/") `isPrefixOf` n] (directory </> d)
    pure (relocate d m)
  pure (foldl combine root inner)
  where
    relocate d m =
      m
        { migratedLedgers = [(d </> a, d </> b) | (a, b) <- migratedLedgers m]
        , migratedFiles = [(d </> p, rs) | (p, rs) <- migratedFiles m]
        , migrationProblems = migrationProblems m
        , migratedMerges = [g {mergeSource = if mergeRemoves g then d </> mergeSource g else mergeSource g, mergeTarget = d </> mergeTarget g} | g <- migratedMerges m]
        }
    combine a b =
      LedgersMigration
        (migratedLedgers a ++ migratedLedgers b)
        (migratedVerdictFiles a + migratedVerdictFiles b)
        (migratedConfig a || migratedConfig b)
        (migratedFiles a ++ migratedFiles b)
        (migrationProblems a ++ migrationProblems b)
        (migratedMerges a ++ migratedMerges b)
        (migratedAttributes a || migratedAttributes b)

-- The ledgers of one directory, leaving the nested projects under the given directories alone.
migrateOne :: Maybe String -> Bool -> [Text] -> [FilePath] -> FilePath -> IO LedgersMigration
migrateOne from check skips excluded directory = do
  present <- doesFileExist ednPath
  legacy <- doesFileExist (directory </> legacyConfigFileName)
  config <-
    if present
      then either (Left . renderConfigError) Right <$> readConfigFile ednPath
      else
        pure $
          if legacy
            then Left (T.pack (directory </> legacyConfigFileName) <> " is not converted yet; run `canon migrate` first, then `canon migrate --ledgers`")
            else Right defaultConfig
  case config of
    Left problem -> pure (failed [problem])
    Right c -> run c
  where
    ednPath = directory </> configFileName
    failed problems = LedgersMigration [] 0 False [] problems [] False

    -- the YAML file a ledger name stands for and the EDN file that replaces it
    pair name
      | isLegacyFile name = (name, replaceExtension name ".edn")
      | otherwise = (replaceExtension name ".yaml", name)

    run config = case from of
      Nothing -> go directory config
      Just rev -> do
        valid <- runGit directory ["rev-parse", "--verify", "--quiet", rev ++ "^{commit}"]
        case valid of
          Left _ -> pure (failed [T.pack ("--from " ++ rev ++ ": no such commit in the repository of " ++ directory)])
          Right _ -> withTempDirectory $ \copy -> do
            fetchYaml rev copy config
            go copy config

    -- how a YAML file is named in a message
    labelOf name = maybe name (\rev -> rev ++ ":" ++ name) from

    -- copies the YAML ledgers and verdict files as a revision has them
    fetchYaml rev copy config = do
      let put name = do
            got <- runGitBytes directory ["show", rev ++ ":./" ++ name]
            case got of
              Right bytes -> createDirectoryIfMissing True (takeDirectory (copy </> name)) >> BS.writeFile (copy </> name) bytes
              Left _ -> pure ()
      mapM_ (put . fst . pair) [configDecisions config, configRegistry config, configExemptions config]
      listed <- runGitBytes directory ["ls-tree", "-r", "--name-only", "-z", rev, "--", configVetting config]
      case listed of
        Right bytes -> mapM_ put [p | p <- map T.unpack (T.splitOn "\0" (TE.decodeUtf8 bytes)), takeExtension p == ".yaml"]
        Left _ -> pure ()

    -- a YAML ledger that defines a key twice is refused, naming both places, before anything is converted
    go srcDir config = do
      duplicates <- fmap concat . forM [configDecisions config, configRegistry config, configExemptions config] $ \name -> do
        let (old, _) = pair name
        exists <- doesFileExist (srcDir </> old)
        if exists then yamlDuplicates (labelOf old) (srcDir </> old) else pure []
      if null duplicates then convertAll srcDir config else pure (failed duplicates)

    convertAll srcDir config = do
      let ledgers = [(configDecisions config, convertDecisions), (configRegistry config, convertRegistry), (configExemptions config, convertExemptions)]
      known <- knownIds srcDir config
      converted <- forM ledgers $ \(name, convert) -> do
        let (old, new) = pair name
        exists <- doesFileExist (srcDir </> old)
        if not exists
          then pure (Right Nothing)
          else do
            result <- convert known (srcDir </> old)
            pure (either (\e -> Left [T.pack (labelOf old) <> ": " <> e]) (Right . Just . (\t -> Conversion old new t (labelOf old) (srcDir </> old))) result)
      verdicts <- convertVetting srcDir config known
      let problems = concat [p | Left p <- converted] ++ either id (const []) verdicts
      if not (null problems)
        then pure (failed problems)
        else do
          let steps = catMaybes [s | Right s <- converted]
              verdictSteps = either (const []) id verdicts
              allSteps = steps ++ verdictSteps
          existing <- forM allSteps $ \s -> do
            here <- doesFileExist (directory </> convertedTo s)
            if here then Just <$> TIO.readFile (directory </> convertedTo s) else pure Nothing
          -- where the EDN is there already and is not what the YAML converts to, the YAML is merged into it
          outcomes <- forM (zip allSteps existing) $ \(s, there) -> case there of
            Just t | t /= convertedText s -> mergeStep s t
            Just _ | isJust from -> pure (Right (s, Nothing, True))
            _ -> pure (Right (s, Nothing, False))
          let clashes = concat [p | Left p <- outcomes]
          if not (null clashes)
            then pure (failed clashes)
            else do
              -- from a revision, a YAML that adds nothing to its EDN is nothing to do, so that a second run finds none
              let outcomes' = [(s, m) | Right (s, m, idle) <- outcomes, not (idle || maybe False (\x -> isJust from && null (mergedAdded x)) m)]
                  textOf (s, m) = maybe (convertedText s) mergedText m
                  active = map fst outcomes'
                  merges = [MergeSummary (convertedLabel s) (convertedTo s) (length (mergedAdded m)) (mergedSame m) (isNothing from) | (s, Just m) <- outcomes']
                  mergedTargets = Set.fromList [convertedTo s | (s, Just _) <- outcomes']
              -- the runs file is written by the tools that record runs, not by canon; once the file
              -- an explicit YAML name stands for has been converted by one, canon.edn names the EDN file
              let runsOld = configRuns config
                  runsNew = snd (pair runsOld)
              runsConverted <-
                if isLegacyFile runsOld
                  then (\oldHere newHere -> not oldHere && newHere) <$> doesFileExist (directory </> runsOld) <*> doesFileExist (directory </> runsNew)
                  else pure False
              configText <- configUpdate ([(n, snd (pair n)) | n <- [configDecisions config, configRegistry config, configExemptions config], isLegacyFile n] ++ [(runsOld, runsNew) | runsConverted])
              let doomed = if isJust from then Set.empty else Set.fromList (map (normalise . convertedFrom) allSteps)
                  overrides = Map.fromList ([(convertedTo s, textOf o) | o@(s, Just _) <- outcomes'] ++ [(configFileName, t) | Just t <- [configText]])
              rewrites <- citations (snd (pair (configRegistry config))) known overrides doomed
              -- a project that has converted ledgers gives them the merge driver, in a .gitattributes
              -- that keeps every line it had
              attributesHere <- doesFileExist (directory </> ".gitattributes")
              attributesOld <- if attributesHere then TIO.readFile (directory </> ".gitattributes") else pure ""
              let attributesNew = if null active || isJust from then Nothing else extendAttributes (ledgerAttributeLines config) attributesOld
                  writes =
                    Map.toList . Map.fromList $
                      [(convertedTo s, textOf o) | o@(s, _) <- outcomes']
                        ++ maybe [] (\t -> [(configFileName, t)]) configText
                        ++ [(p, t) | (p, t, _) <- rewrites]
                        ++ maybe [] (\t -> [(".gitattributes", t)]) attributesNew
                  deletes = if isJust from then [] else map convertedFrom active
                  summary =
                    LedgersMigration
                      [(convertedFrom s, convertedTo s) | s <- active, s `isIn` steps]
                      (length [() | s <- active, s `isIn` verdictSteps, convertedTo s `Set.notMember` mergedTargets])
                      (configText /= Nothing)
                      [(p, rs) | (p, _, rs) <- rewrites, not (null rs)]
                      []
                      merges
                      (isJust attributesNew)
              if check
                then pure summary
                else do
                  mapM_ (\(p, t) -> BS.writeFile (directory </> p) (TE.encodeUtf8 t)) writes
                  mapM_ (removeFile . (directory </>)) deletes
                  pure summary

    isIn s xs = convertedTo s `elem` map convertedTo xs

    -- the merge of one converted file into the EDN file that is there
    mergeStep s there = case mergeLedgerText there (convertedText s) of
      Left problem -> pure (Left [T.pack (convertedTo s) <> ": cannot merge " <> T.pack (convertedLabel s) <> " into it: " <> problem])
      Right (Right merged) -> pure (Right (s, Just merged, False))
      Right (Left conflicts) -> do
        yaml <- either (const "") id <$> try' (TIO.readFile (convertedYaml s))
        pure (Left (map (describeConflict s yaml) conflicts))

    try' :: IO a -> IO (Either SomeException a)
    try' = try

    describeConflict s yaml c =
      T.concat
        [ T.pack (convertedTo s)
        , ":"
        , T.pack (show (conflictExistingLine c))
        , ": "
        , keyName (conflictKey c)
        , " is not what "
        , T.pack (convertedLabel s)
        , maybe "" (\n -> ":" <> T.pack (show n)) (yamlLineOf yaml (conflictKey c))
        , " converts to; nothing was changed. Edit the entry in "
        , T.pack (convertedTo s)
        , " to the one to keep, or delete it there to take the YAML's, then run the command again"
        ]

    -- every id the ledgers have, in the old form, from the YAML ledgers and the EDN ones
    knownIds srcDir config = do
      lists <- forM [configDecisions config, configRegistry config] $ \name -> do
        let (old, new) = pair name
        fromOld <- keysOfYaml (srcDir </> old)
        fromNew <- keysOfEdn (directory </> new)
        pure (fromOld ++ fromNew)
      pure (Set.fromList [legacyKey k | k <- concat lists, k /= legacyKey k])
    keysOfYaml path = do
      present <- doesFileExist path
      if present then either (const []) (map normalizeKey) <$> yamlOrder path else pure []
    keysOfEdn path = do
      present <- doesFileExist path
      if not present
        then pure []
        else do
          text <- TIO.readFile path
          pure $ case (parseLedger text, parseRegistry text) of
            (Right l, _) -> [k | ReferenceKey k <- Map.keys (ledgerEntries l)]
            (_, Right r) -> [k | ReferenceKey k <- Map.keys (registryEntries r)]
            _ -> []

    -- the text of canon.edn with the names of the YAML ledgers replaced, if it names any
    configUpdate changes = do
      present <- doesFileExist ednPath
      if not present || null changes
        then pure Nothing
        else do
          text <- TIO.readFile ednPath
          let quoted n = "\"" <> T.pack n <> "\""
              updated = foldl (\t (old, new) -> T.replace (quoted old) (quoted new) t) text changes
          pure (if updated == text then Nothing else Just updated)

    -- every file of the vetting directory, converted
    convertVetting srcDir config known = do
      let root = configVetting config
      exists <- doesDirectoryExist (srcDir </> root)
      if not exists
        then pure (Right [])
        else do
          files <- yamlFilesUnder (srcDir </> root) ""
          results <- forM files $ \p -> do
            read' <- readLegacyVettingFile (srcDir </> root </> p)
            duplicated <- yamlDuplicates (labelOf (root </> p)) (srcDir </> root </> p)
            pure $ case read' of
              _ | (d : _) <- duplicated -> Left d
              Left err -> Left (T.pack (directory </> root </> p) <> ": cannot be read as the YAML it is: " <> T.pack (show err))
              Right entries ->
                let converted = Map.map (\e -> e {entryNote = (fst . rewriteText known) <$> entryNote e}) entries
                    text = renderVetting converted
                 in if parseVetting text == Right converted
                      then Right (Conversion (root </> p) (root </> dropExtension p <.> "edn") text (labelOf (root </> p)) (srcDir </> root </> p))
                      else Left (T.pack (directory </> root </> p) <> ": the converted file does not read back as the verdicts the YAML holds, so nothing was written")
          pure (if null [() | Left _ <- results] then Right [c | Right c <- results] else Left [e | Left e <- results])

    -- the tracked text files whose ids are rewritten, with the text they are to have
    citations registryEdn known overrides doomed = do
      listed <- trackedFiles
      let patterns = mapMaybe parseIgnorePattern skips
          skipped path = any (\p -> isIgnored [p] False (filter (not . T.null) (T.splitOn "/" (T.pack path)))) patterns
      results <- forM [p | p <- listed, not (Set.member (normalise p) doomed), not (skipped p), not (any (\d -> (d ++ "/") `isPrefixOf` p) excluded)] $ \p -> do
        let full = directory </> p
        exists <- doesFileExist full
        link <- if exists then pathIsSymbolicLink full else pure False
        if link || not exists
          then pure Nothing
          else do
            bytes <- BS.readFile full
            case classifyBytes bytes of
              Binary -> pure Nothing
              Textual original -> do
                let (ids, rs) = rewriteText known (fromMaybe original (Map.lookup p overrides))
                    -- the locators of the registry that point into a ledger name its EDN file
                    (new, files) = if normalise p == normalise registryEdn then (migratedLedgerFile ids, [Rewrite False ".yaml#" | _ <- [1 .. ledgerFileMentions ids]]) else (ids, [])
                pure (if new /= original then Just (p, new, rs ++ files) else Nothing)
      pure (catMaybes results)

    trackedFiles = trackedFilesOf directory

-- The files git tracks under a directory, as paths from it, a submodule and a symbolic link left
-- out; the files under it when it is not in a repository.
trackedFilesOf :: FilePath -> IO [FilePath]
trackedFilesOf directory = do
  listed <- runGitBytes directory ["ls-files", "-s", "-z"]
  case listed of
    Right bytes ->
      pure
        ( Set.toAscList . Set.fromList $
            [ T.unpack (T.drop 1 path)
            | entry <- T.splitOn "\0" (TE.decodeUtf8 bytes)
            , let (meta, path) = T.breakOn "\t" entry
            , not (T.null path)
            , take 1 (T.words meta) `notElem` [["160000"], ["120000"]]
            ]
        )
    Left _ -> walk ""
  where
    walk rel = do
      names <- sort <$> listDirectory (directory </> rel)
      concat
        <$> forM
          [n | n <- names, n `notElem` [".git", ".stack-work"]]
          ( \n -> do
              let here = if null rel then n else rel </> n
              isDir <- doesDirectoryExist (directory </> here)
              if isDir then walk here else pure [here]
          )

yamlFilesUnder :: FilePath -> FilePath -> IO [FilePath]
yamlFilesUnder dir rel = do
  names <- sort <$> listDirectory (dir </> rel)
  concat
    <$> forM
      names
      ( \name -> do
          let here = if null rel then name else rel </> name
          isDirectory <- doesDirectoryExist (dir </> here)
          if isDirectory then yamlFilesUnder dir here else pure [here | takeExtension name == ".yaml"]
      )

-- | The mistakes of a YAML file that defines a key twice at its top level, one for each key, naming
-- the key and every line it is defined at, as the file is named in a message. The YAML reader
-- keeps both and a conversion cannot tell which was meant, so the file is refused until one is
-- removed. ref:dec/ledger-merge-driver
yamlDuplicates :: FilePath -> FilePath -> IO [Text]
yamlDuplicates label path = do
  order <- yamlOrder path
  source <- TIO.readFile path
  pure $ case order of
    Left _ -> []
    Right keys ->
      [ T.concat [T.pack label, ":", T.pack (show first), ": the key ", key, " is defined twice, at ", T.intercalate " and " [T.pack label <> ":" <> T.pack (show n) | n <- found], "; remove one of the two entries and run the command again"]
      | key <- uniq [k | (i, k) <- zip [0 :: Int ..] keys, k `elem` take i keys]
      , let found = [n | (n, l) <- zip [1 :: Int ..] (T.lines source), isKeyLine key l]
      , first <- take 1 found
      ]
  where
    uniq = foldr (\x acc -> if x `elem` acc then acc else x : acc) [] . reverse
    isKeyLine key l = case T.uncons l of
      Just (c, _) | c /= ' ' && c /= '#' && c /= '-' -> case T.stripPrefix key (T.dropWhile (`elem` ("\"'" :: String)) l) of
        Just rest -> T.take 1 (T.dropWhile (`elem` ("\"'" :: String)) rest) == ":"
        Nothing -> False
      _ -> False

-- The line of the YAML at which the entry of a key begins, if it can be found: the key as the YAML
-- wrote it, a decision DEC-x for dec/x, at the start of a line, in quotes or not.
-- ref:dec/migrate-rebase
yamlLineOf :: Text -> Value -> Maybe Int
yamlLineOf yaml key = case [n | (n, l) <- zip [1 ..] (T.lines yaml), any (startsWithKey (T.dropWhile (`elem` ("\"'" :: String)) l)) names] of
  (n : _) -> Just n
  [] -> Nothing
  where
    names = case key of
      EKeyword k -> [legacyKey k, fromMaybe k (T.stripPrefix "ref/" k)]
      EStr t -> t : [p <> legacyKey r | p <- ["ledger/", "registry/"], Just r <- [T.stripPrefix p t]]
      _ -> []
    startsWithKey l name = case T.stripPrefix name l of
      Just rest -> case T.uncons rest of
        Just (c, _) -> c `elem` ("\"':" :: String)
        Nothing -> False
      Nothing -> False

-- A key as a message names it. ref:dec/migrate-rebase
keyName :: Value -> Text
keyName key = case key of
  EKeyword k -> ":" <> k
  EStr t -> "\"" <> t <> "\""
  _ -> "an entry"

-- A directory no other run holds, removed afterwards, for the copy of the YAML a revision had.
-- ref:dec/migrate-rebase
withTempDirectory :: (FilePath -> IO a) -> IO a
withTempDirectory = bracket make removeDirectoryRecursive
  where
    make = do
      base <- getTemporaryDirectory
      let attempt n = do
            let dir = base </> ("canon-migrate-from-" ++ show (n :: Int))
            made <- tryIOError (createDirectory dir)
            case made of
              Right () -> pure dir
              Left e | isAlreadyExistsError e -> attempt (n + 1)
              Left e -> throwIO e
      attempt 0
