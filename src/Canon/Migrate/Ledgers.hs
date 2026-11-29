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
-- ref:dec/edn-ledgers
module Canon.Migrate.Ledgers
  ( LedgersMigration (..)
  , Rewrite (..)
  , migrateLedgers
  , renderLedgersMigration
  , rewriteText
  , citationCounts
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
import Canon.Git.Shell (runGitBytes)
import Canon.IR.Classify (Classified (..), classifyBytes)
import Canon.Ignore (isIgnored, parseIgnorePattern)
import Canon.Ledger.Edn (isLegacyFile, keyValue)
import Canon.Migrate (yamlComments)
import Canon.Model.Id (ReferenceKey (..), ledgerPrefixes, legacyKey, normalizeKey)
import Canon.Registry
import Canon.Vetting (VettingEntry (..), parseVetting, readLegacyVettingFile, renderVetting)
import Control.Exception (SomeException, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isAscii)
import Data.List (isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Yaml.Parser (YamlValue (..), readYamlFile)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, pathIsSymbolicLink, removeFile)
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
  }
  deriving (Eq, Show)

-- | The citations rewritten, counted by the prefix of the id.
citationCounts :: LedgersMigration -> Map Text Int
citationCounts m = Map.fromListWith (+) [(T.takeWhile (/= '-') (rewriteOld r), 1) | (_, rs) <- migratedFiles m, r <- rs, rewriteCitation r]

-- | The lines the command prints. With a check they say what would change.
renderLedgersMigration :: Bool -> LedgersMigration -> [Text]
renderLedgersMigration check m
  | not (null (migrationProblems m)) = migrationProblems m
  | nothing = ["nothing to migrate: the ledgers are EDN and no id is written the old way"]
  | otherwise =
      [T.concat [verb "convert" "converted", " ", T.pack from, " to ", T.pack to] | (from, to) <- migratedLedgers m]
        ++ [T.concat [verb "convert" "converted", " ", T.pack (show (migratedVerdictFiles m)), " verdict files of the vetting directory"] | migratedVerdictFiles m > 0]
        ++ [T.concat [verb "update" "updated", " ", T.pack configFileName, " to name the EDN ledgers"] | migratedConfig m]
        ++ [ T.concat [verb "rewrite" "rewrote", " ", T.pack (show (length rs)), " ids and locators in ", T.pack (show (length (migratedFiles m))), " files, ", T.intercalate ", " [T.pack (show n) <> " ref:" <> T.toLower p <> "/ citations" | (p, n) <- Map.toList (citationCounts m)]]
           | let rs = concatMap snd (migratedFiles m)
           , not (null rs)
           ]
  where
    verb future past = if check then "would " <> future else past
    nothing = null (migratedLedgers m) && migratedVerdictFiles m == 0 && not (migratedConfig m) && null (migratedFiles m)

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
  }

-- | Migrates the ledgers of a directory and of the projects nested below it, each of which has a
-- canon.edn or canon.yaml of its own and answers for its own ledgers and ids, skipping the files
-- that match a pattern when it rewrites ids. With a check, nothing is written or removed.
migrateLedgers :: Bool -> [Text] -> FilePath -> IO LedgersMigration
migrateLedgers check skips directory = do
  tracked <- trackedFilesOf directory
  let nested = sort [T.unpack (T.dropEnd (T.length name + 1) path) | path <- map T.pack tracked, name <- ["canon.edn", "canon.yaml"], ("/" <> name) `T.isSuffixOf` path]
      nestedDirs = Set.toAscList (Set.fromList nested)
  root <- migrateOne check skips nestedDirs directory
  inner <- forM nestedDirs $ \d -> do
    m <- migrateOne check skips [n | n <- nestedDirs, (d ++ "/") `isPrefixOf` n] (directory </> d)
    pure (relocate d m)
  pure (foldl combine root inner)
  where
    relocate d m =
      m
        { migratedLedgers = [(d </> a, d </> b) | (a, b) <- migratedLedgers m]
        , migratedFiles = [(d </> p, rs) | (p, rs) <- migratedFiles m]
        , migrationProblems = migrationProblems m
        }
    combine a b =
      LedgersMigration
        (migratedLedgers a ++ migratedLedgers b)
        (migratedVerdictFiles a + migratedVerdictFiles b)
        (migratedConfig a || migratedConfig b)
        (migratedFiles a ++ migratedFiles b)
        (migrationProblems a ++ migrationProblems b)

-- The ledgers of one directory, leaving the nested projects under the given directories alone.
migrateOne :: Bool -> [Text] -> [FilePath] -> FilePath -> IO LedgersMigration
migrateOne check skips excluded directory = do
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
    failed problems = LedgersMigration [] 0 False [] problems

    -- the YAML file a ledger name stands for and the EDN file that replaces it
    pair name
      | isLegacyFile name = (name, replaceExtension name ".edn")
      | otherwise = (replaceExtension name ".yaml", name)

    run config = do
      let ledgers = [(configDecisions config, convertDecisions), (configRegistry config, convertRegistry), (configExemptions config, convertExemptions)]
      known <- knownIds config
      converted <- forM ledgers $ \(name, convert) -> do
        let (old, new) = pair name
        exists <- doesFileExist (directory </> old)
        if not exists
          then pure (Right Nothing)
          else do
            result <- convert known (directory </> old)
            pure (either (\e -> Left [T.pack (directory </> old) <> ": " <> e]) (Right . Just . Conversion old new) result)
      verdicts <- convertVetting config known
      let problems = concat [p | Left p <- converted] ++ either id (const []) verdicts
      if not (null problems)
        then pure (failed problems)
        else do
          let steps = catMaybes [s | Right s <- converted]
              verdictSteps = either (const []) id verdicts
              allSteps = steps ++ verdictSteps
          existing <- forM allSteps $ \s -> do
            here <- doesFileExist (directory </> convertedTo s)
            if here then Just . (,) s <$> TIO.readFile (directory </> convertedTo s) else pure Nothing
          let clashes = [T.pack (directory </> convertedTo s) <> " exists and is not what " <> T.pack (convertedFrom s) <> " converts to; remove one of them by hand" | Just (s, t) <- existing, t /= convertedText s]
          if not (null clashes)
            then pure (failed clashes)
            else do
              -- the runs file is written by the tools that record runs, not by canon; once the file
              -- an explicit YAML name stands for has been converted by one, canon.edn names the EDN file
              let runsOld = configRuns config
                  runsNew = snd (pair runsOld)
              runsConverted <-
                if isLegacyFile runsOld
                  then (\oldHere newHere -> not oldHere && newHere) <$> doesFileExist (directory </> runsOld) <*> doesFileExist (directory </> runsNew)
                  else pure False
              configText <- configUpdate ([(n, snd (pair n)) | n <- [configDecisions config, configRegistry config, configExemptions config], isLegacyFile n] ++ [(runsOld, runsNew) | runsConverted])
              let doomed = Set.fromList (map (normalise . convertedFrom) allSteps)
                  overrides = maybe Map.empty (Map.singleton configFileName) configText
              rewrites <- citations (snd (pair (configRegistry config))) known overrides doomed
              let writes =
                    Map.toList . Map.fromList $
                      [(convertedTo s, convertedText s) | s <- allSteps]
                        ++ maybe [] (\t -> [(configFileName, t)]) configText
                        ++ [(p, t) | (p, t, _) <- rewrites]
                  deletes = map convertedFrom allSteps
                  summary =
                    LedgersMigration
                      [(convertedFrom s, convertedTo s) | s <- steps]
                      (length verdictSteps)
                      (configText /= Nothing)
                      [(p, rs) | (p, _, rs) <- rewrites, not (null rs)]
                      []
              if check
                then pure summary
                else do
                  mapM_ (\(p, t) -> BS.writeFile (directory </> p) (TE.encodeUtf8 t)) writes
                  mapM_ (removeFile . (directory </>)) deletes
                  pure summary

    -- every id the ledgers have, in the old form, from the YAML ledgers and the EDN ones
    knownIds config = do
      lists <- forM [configDecisions config, configRegistry config] $ \name -> do
        let (old, new) = pair name
        fromOld <- keysOfYaml (directory </> old)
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
    convertVetting config known = do
      let root = configVetting config
      exists <- doesDirectoryExist (directory </> root)
      if not exists
        then pure (Right [])
        else do
          files <- yamlFilesUnder (directory </> root) ""
          results <- forM files $ \p -> do
            read' <- readLegacyVettingFile (directory </> root </> p)
            pure $ case read' of
              Left err -> Left (T.pack (directory </> root </> p) <> ": cannot be read as the YAML it is: " <> T.pack (show err))
              Right entries ->
                let converted = Map.map (\e -> e {entryNote = (fst . rewriteText known) <$> entryNote e}) entries
                    text = renderVetting converted
                 in if parseVetting text == Right converted
                      then Right (Conversion (root </> p) (root </> dropExtension p <.> "edn") text)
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
