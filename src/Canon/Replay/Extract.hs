-- | The replay needs the units of a file as a commit held it, from text git supplies, using the
-- extraction canon runs today so that what is replayed is what the check would have seen. Results
-- are cached by blob hash because history repeats blobs endlessly and the grammar interpreter is
-- the slow part. ref:DEC-replay-tuning ref:DEC-extraction-cache
module Canon.Replay.Extract
  ( Extractor (..)
  , Languages (..)
  , loadExtractor
  , loadExtractorWith
  , withNestedProjects
  , nestedProjects
  , parseLanguages
  , supportedPath
  , extractUnits
  , extractTree
  , extractUnitsLazy
  , extractTreeLazy
  , ledgerUnits
  , sectionUnits
  , replayExtractVersion
  ) where

import Canon.Antlr4.Interpret (Interpreter (..), InterpretError, interpretText, renderInterpretError)
import Canon.Antlr4.Pratt (renderFixities)
import Canon.Config (Config (..))
import Canon.Extract.Folio (pageExtraction)
import Canon.Extract.Grammar (Extraction (..), extractWithProfileText, renderGrammarExtractError)
import Canon.IR.Build (Built (..))
import Canon.IR.Load (greenOfText)
import Canon.Match.Tree (Raw, parseRaw, rawOfGreen, renderRaw)
import Canon.Folio (Document (..), Element (ElementHeading), scanDocument)
import Canon.Git.Shell (runGit)
import Canon.Git.Provider (GitError (..), GitProvider (..), staticGitProvider)
import Canon.Model
import Canon.Profile (Profile (..), profileForPath)
import Canon.Project (Project (..), grammarFingerprint, loadProject, projectInterpreters, renderProjectError)
import Canon.Replay.Match (Unit (..))
import Canon.Span (Position (..), Span (..))
import Canon.Version (canonVersion)
import Control.Concurrent.QSemN (QSemN, newQSemN, signalQSemN, waitQSemN)
import Control.Monad (when)
import Control.Exception (IOException, bracket_, evaluate, try)
import Crypto.Hash.SHA256 (hash, hashlazy)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Aeson.Key
import qualified Data.Aeson.KeyMap as Aeson.KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum)
import Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Yaml as Yaml
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.Timeout (timeout)

-- | What a replay extracts with: the project whose grammars and profiles are used, the interpreters
-- loaded once, where results are cached, and a digest of what the extraction depends on, so a
-- change to a grammar invalidates the cache and an unrelated commit does not.
data Extractor = Extractor
  { extractorConfig :: Config
  , extractorInterpreters :: Map.Map Text (Either InterpretError Interpreter)
  , extractorCache :: Maybe FilePath
  , extractorSalt :: Text
  , extractorSeconds :: Int
  , extractorNested :: [FilePath]
  , extractorMemory :: QSemN
  }

-- | Which languages a replay reads. Every language canon has a grammar for, with the languages the
-- project's own canon.yaml configures kept as configured (Folio's embeds are the project's), is
-- the default, because the repositories replayed hold code in languages the canon project does not
-- list. Only the configured ones, or a named few, restrict it. ref:DEC-replay-languages
data Languages
  = AllLanguages
  | ConfiguredLanguages
  | OnlyLanguages [Text]
  deriving (Eq, Show)

-- | Reads a flag's value: all, configured, or a comma-separated list of language names.
parseLanguages :: String -> Languages
parseLanguages v = case v of
  "all" -> AllLanguages
  "configured" -> ConfiguredLanguages
  _ -> OnlyLanguages (filter (not . T.null) (map T.strip (T.splitOn "," (T.pack v))))

-- | The same extractor, skipping the directories given, which are nested projects. canon.yaml's ignore
-- list scopes which comments the check vets, not what a unit is, and lineage covers every tracked file,
-- so the replay reads every file a grammar or the Folio and ledger readers can read, except what lies
-- in a nested project, which answers for itself, as it does for the check. ref:DEC-replay-languages
withNestedProjects :: [FilePath] -> Extractor -> Extractor
withNestedProjects directories extractor = extractor {extractorNested = directories}

-- | The directories of a repository, at its head, that hold a canon.yaml of their own below the root,
-- the nested projects. A repository that cannot be listed has none. ref:DEC-replay-languages
nestedProjects :: FilePath -> IO [FilePath]
nestedProjects repository = do
  listed <- runGit repository ["ls-tree", "-r", "--name-only", "HEAD"]
  pure $ case listed of
    Right out -> [takeDirectory f | l <- T.lines out, let f = T.unpack l, takeFileName f == "canon.yaml", takeDirectory f /= "."]
    Left _ -> []


-- | How many characters of source the replay parses at once. A parse costs about a quarter of a
-- kilobyte of resident memory for each character at its peak, so the limit holds the parses running
-- together to under a gigabyte however many cores there are; a file longer than the limit parses
-- alone. ref:DEC-parser-memory
parseCharacters :: Int
parseCharacters = 4000000

-- | Runs a parse that needs a file's source, after the memory it will use is free: the characters of
-- the source, up to the whole allowance, are taken from the allowance while it runs.
withParseMemory :: Extractor -> Text -> IO a -> IO a
withParseMemory extractor source = bracket_ (waitQSemN (extractorMemory extractor) weight) (signalQSemN (extractorMemory extractor) weight)
  where
    weight = max 1 (min parseCharacters (T.length source))

-- | Bumped whenever this module changes what it derives from a file, so an older cache is not
-- trusted. It is 2 since the parser groups declared operator chains (ref:DEC-pratt-tables), which
-- changes the trees and the semantic hashes of the files they hold, 4 since the tree cache holds
-- each unit's semantic hash, and 5 since the table is run as a Pratt loop with the Report's negation
-- and errors, and recovery keeps declarations apart (ref:DEC-resilient-recovery). The key also holds digests of the grammars and of the parser source as
-- they are on disk, which cover the parser's own changes. ref:DEC-replay-tuning
replayExtractVersion :: Int
replayExtractVersion = 5

-- | The fixities the imports of a file bring, as part of its cache key, since they decide how its
-- operators group. They are those of the revision the extractor was made for
-- (Canon.Replay.withRevisionFixities), and none for a language that lets no program declare them.
-- ref:DEC-pratt-tables
fixityKey :: Extractor -> FilePath -> Text
fixityKey extractor path = case profileForPath (configLanguages (extractorConfig extractor)) path of
  Just (lang, _) | Just (Right interpreter) <- Map.lookup lang (extractorInterpreters extractor) -> renderFixities (interpreterFixities interpreter path)
  _ -> ""

-- | Loads the grammars of a project directory, whose canon.yaml says which languages a replay
-- reads, whatever repository is replayed: a history is read with today's grammars so that every
-- revision is read the same way. The cache directory, when given, holds the extractions.
loadExtractor :: FilePath -> Maybe FilePath -> Int -> IO (Either Text Extractor)
loadExtractor = loadExtractorWith ConfiguredLanguages

-- | The same with the languages chosen: all of those canon has a grammar for (the table in
-- tools/replay-languages.yaml under the project directory, added to what its canon.yaml
-- configures), only the configured ones, or a named few. ref:DEC-replay-languages
loadExtractorWith :: Languages -> FilePath -> Maybe FilePath -> Int -> IO (Either Text Extractor)
loadExtractorWith selection directory cache seconds = do
  loaded <- loadProject directory
  table <- if selection == ConfiguredLanguages then pure (Right Map.empty) else readLanguageTable (directory </> "tools" </> "replay-languages.yaml")
  case (loaded, table) of
    (Left err, _) -> pure (Left (renderProjectError err))
    (_, Left err) -> pure (Left err)
    (Right project0, Right extra) -> do
      let configured = configLanguages (projectConfig project0)
          chosen = case selection of
            OnlyLanguages names -> Map.filterWithKey (\k _ -> k `elem` names) (Map.union configured extra)
            AllLanguages -> Map.union configured extra
            ConfiguredLanguages -> configured
          project = project0 {projectConfig = (projectConfig project0) {configLanguages = chosen}}
      interpreters <- projectInterpreters project
      grammars <- grammarFingerprint project
      engine <- engineFingerprint directory
      let digest = TE.decodeUtf8 . Base16.encode . hashlazy
          salt = T.intercalate ":" [T.pack canonVersion, T.pack (show replayExtractVersion), digest grammars, digest engine]
      memory <- newQSemN parseCharacters
      pure (Right (Extractor (projectConfig project) interpreters cache salt seconds [] memory))

readLanguageTable :: FilePath -> IO (Either Text (Map.Map Text Profile))
readLanguageTable path = do
  present <- doesFileExist path
  if not present
    then pure (Left (T.pack path <> ": the table of languages is missing"))
    else do
      bytes <- BS.readFile path
      pure $ case Yaml.decodeEither' bytes of
        Left err -> Left (T.pack path <> ": " <> T.pack (Yaml.prettyPrintParseException err))
        Right (Aeson.Object o) | Just v <- Aeson.KeyMap.lookup (Aeson.Key.fromText "languages") o -> case Aeson.fromJSON v of
          Aeson.Success m -> Right m
          Aeson.Error e -> Left (T.pack path <> ": " <> T.pack e)
        Right _ -> Left (T.pack path <> ": no languages")

-- | The source of what turns text into a tree, as it is on disk in the project directory when the
-- directory holds canon's own source: the interpreter, the green tree and the extraction. A change
-- to any of them can change a parse, so it is part of the cache key. A project without that source
-- has nothing to add, and the version of canon stands for it. ref:DEC-replay-tuning
engineFingerprint :: FilePath -> IO LBS.ByteString
engineFingerprint directory = LBS.concat <$> mapM sourcesUnder ["src/Canon/Antlr4", "src/Canon/IR", "src/Canon/Extract", "src/Canon/Match/Tree.hs", "src/Canon/Profile.hs"]
  where
    sourcesUnder relative = do
      let path = directory </> relative
      isDirectory <- doesDirectoryExist path
      isFile <- doesFileExist path
      if isFile
        then LBS.readFile path
        else
          if isDirectory
            then do
              names <- listDirectory path
              LBS.concat <$> mapM (\n -> sourcesUnder (relative </> n)) (sort names)
            else pure LBS.empty

-- | Whether a path is one the replay reads: a file a profile owns, a canonical ledger, or a page.
supportedPath :: Extractor -> FilePath -> Bool
supportedPath extractor path = kept && (isJust (profileForPath (configLanguages (extractorConfig extractor)) path) || isLedger path)
  where
    kept = not (any (`isPathPrefixOf` path) (extractorNested extractor))
    isPathPrefixOf directory file = (directory ++ "/") `isPrefixOf` file

isLedger :: FilePath -> Bool
isLedger path = "canonical_" `isPrefixOf` takeFileName path && ".yaml" `isSuffixOf` path

-- | The units of a file as its text reads, found in the cache by the blob's hash or extracted and
-- stored. A file that does not parse or takes longer than the limit is an error, cached too,
-- because the answer holds until the grammar changes.
extractUnits :: Extractor -> FilePath -> Text -> Text -> IO (Either Text [Unit])
extractUnits extractor path blob source = extractUnitsLazy extractor path blob (Right source)

-- | The same with the source as a value that is read only when the cache has no answer, so that a
-- warm cache never asks git for the blob. The value may be an error, which is then the result.
extractUnitsLazy :: Extractor -> FilePath -> Text -> Either Text Text -> IO (Either Text [Unit])
extractUnitsLazy extractor path blob sourceOrError = do
  let key = TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" [extractorSalt extractor, blob, T.pack path, fixityKey extractor path]))))
  cached <- maybe (pure Nothing) (`lookupUnits` key) (extractorCache extractor)
  case cached of
    Just hit -> pure hit
    Nothing -> do
      case sourceOrError of
        Left err -> pure (Left err)
        Right source -> do
          fresh <- withParseMemory extractor source (timeout (extractorSeconds extractor * 1000000) (extractFresh extractor path source >>= force))
          let result = fromMaybe (Left (T.pack path <> ": timed out")) fresh
          -- A timeout says how busy the machine was, not what the file is, so it is not kept.
          when (isJust fresh) (maybe (pure ()) (\dir -> storeUnits dir key result) (extractorCache extractor))
          pure result
  where
    force result = do
      _ <- evaluate (either T.length (sum . map (\u -> T.length (unitText u) + T.length (unitName u))) result)
      pure result

extractFresh :: Extractor -> FilePath -> Text -> IO (Either Text [Unit])
extractFresh extractor path source
  | isLedger path = pure (Right (ledgerUnits path source))
  | otherwise = case profileForPath (configLanguages config) path of
      Nothing -> pure (Left (T.pack path <> ": no language profile matches this path"))
      Just (lang, profile) -> case Map.lookup lang (extractorInterpreters extractor) of
        Just (Right interpreter)
          | lang == "folio" -> pure (folioUnits config profile interpreter path source)
          | otherwise -> do
              result <- extractWithProfileText noGit config lang profile interpreter path path source
              pure $ case result of
                Left err -> Left (renderGrammarExtractError err)
                Right (Extraction model _) -> Right (map (toUnit source) (modelAllUnits model))
        Just (Left err) -> pure (Left (renderInterpretError err))
        Nothing -> pure (Left (T.pack path <> ": language not loaded"))
  where
    config = extractorConfig extractor
    noGit = (staticGitProvider []) {blameOf = \_ _ -> pure (Left GitNotFound)}

folioUnits :: Config -> Profile -> Interpreter -> FilePath -> Text -> Either Text [Unit]
folioUnits config profile interpreter path source = case interpretText interpreter (profileStart profile) path source of
  Left err -> Left (renderInterpretError err)
  Right tree ->
    let doc = scanDocument path tree
        Extraction model _ = pageExtraction config doc
     in Right (map (toUnit source) (modelAllUnits model) ++ sectionUnits path source [(n, depth, title) | ElementHeading n depth title <- docElements doc])

toUnit :: Text -> CodeUnit ev -> Unit
toUnit source u =
  Unit
    { unitPath = wherePath w
    , unitKind = unitKindText (whatKind what)
    , unitName = whatName what
    , unitChain = whereChain w
    , unitText = slice source from to
    , unitSpan = (from, to)
    }
  where
    what = answerValue (unitWhat u)
    w = answerValue (unitWhere u)
    Span (Position from _) (Position lastLine lastColumn) = whereSpan w
    to = if lastColumn <= 1 && lastLine > from then lastLine - 1 else lastLine

slice :: Text -> Int -> Int -> Text
slice source from to = T.unlines (take (to - from + 1) (drop (from - 1) (T.lines source)))

-- | The sections of a page, one unit per heading, running to the next heading of the same or a
-- shallower depth and named by its title under the headings above it, so a section is a unit the
-- matcher can follow when it is renamed or moved. ref:DEC-replay-tuning
sectionUnits :: FilePath -> Text -> [(Int, Int, Text)] -> [Unit]
sectionUnits path source headings = go [] headings
  where
    total = length (T.lines source)
    go _ [] = []
    go trail ((line, depth, title) : rest) =
      let kept = filter ((< depth) . fst) trail
          end = case [n | (n, d, _) <- rest, d <= depth] of
            (n : _) -> n - 1
            [] -> total
       in Unit path "section" title (map snd kept) (slice source line end) (line, end) : go (kept ++ [(depth, title)]) rest

-- | The entries of a canonical ledger or registry, one unit per top-level key, running to the
-- next key, so a decision or reference is a unit that history can follow. ref:DEC-replay-tuning
ledgerUnits :: FilePath -> Text -> [Unit]
ledgerUnits path source = zipWith entry keyed (map Just (drop 1 (map fst keyed)) ++ [Nothing])
  where
    numbered = zip [1 :: Int ..] (T.lines source)
    keyed = [(n, key) | (n, l) <- numbered, Just key <- [topKey l]]
    topKey l = case T.uncons l of
      Just (c, _) | isAlphaNum c, (key, rest) <- T.break (== ':') l, not (T.null rest), T.all (\x -> isAlphaNum x || x `elem` ("-_." :: String)) key -> Just key
      _ -> Nothing
    entry (n, key) next =
      let end = maybe (length numbered) (subtract 1) next
       in Unit path "ledger" key [] (slice source n end) (n, end)

lookupUnits :: FilePath -> Text -> IO (Maybe (Either Text [Unit]))
lookupUnits directory key = do
  let path = cachePath directory key
  present <- doesFileExist path
  if not present
    then pure Nothing
    else do
      bytes <- try (BS.readFile path)
      pure $ case bytes of
        Left (_ :: IOException) -> Nothing
        Right content -> case Aeson.eitherDecodeStrict content of
          Right (Aeson.Object o) | Just (Aeson.String message) <- lookupKey "failed" o -> Just (Left message)
          Right v -> case Aeson.fromJSON v of
            Aeson.Success units -> Just (Right units)
            Aeson.Error _ -> Nothing
          Left _ -> Nothing
  where
    lookupKey k = Aeson.KeyMap.lookup (Aeson.Key.fromText k)

storeUnits :: FilePath -> Text -> Either Text [Unit] -> IO ()
storeUnits directory key result = do
  createDirectoryIfMissing True (directory </> "replay")
  outcome <- try (LBS.writeFile (cachePath directory key) (Aeson.encode (either (\m -> Aeson.object ["failed" Aeson..= m]) Aeson.toJSON result)))
  case outcome of
    Left (_ :: IOException) -> pure ()
    Right () -> pure ()

cachePath :: FilePath -> Text -> FilePath
cachePath directory key = directory </> "replay" </> (T.unpack key ++ ".json")

-- | The matcher's raw tree of a file as the green tree reads it, found in the cache by the blob's hash
-- or built and stored. A ledger, a Folio page and a file that does not parse have none, and the
-- matcher falls back to their units' text. ref:DEC-matcher-node-passes
extractTree :: Extractor -> FilePath -> Text -> Text -> IO (Maybe Raw)
extractTree extractor path blob source = extractTreeLazy extractor path blob (Right source)

-- | The same with the source read only when the cache has no answer.
extractTreeLazy :: Extractor -> FilePath -> Text -> Either Text Text -> IO (Maybe Raw)
extractTreeLazy extractor path blob sourceOrError
  | isLedger path = pure Nothing
  | otherwise = case profileForPath (configLanguages (extractorConfig extractor)) path of
      Just (lang, profile)
        | lang /= "folio", Just (Right interpreter) <- Map.lookup lang (extractorInterpreters extractor) -> do
            let key = TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" ["tree", extractorSalt extractor, blob, T.pack path, fixityKey extractor path]))))
                file = fmap (\dir -> dir </> "replay-tree" </> (T.unpack key ++ ".tree")) (extractorCache extractor)
            cached <- maybe (pure Nothing) readTree file
            case cached of
              Just hit -> pure hit
              Nothing -> case sourceOrError of
                Left _ -> pure Nothing
                Right source
                  | T.length source > treeSizeLimit -> pure Nothing
                  | otherwise -> do
                      fresh <- withParseMemory extractor source (timeout (extractorSeconds extractor * 1000000) (evaluate' (greenRaw interpreter lang profile source)))
                      let result = fromMaybe Nothing fresh
                      when (isJust fresh) (maybe (pure ()) (\f -> storeTree f result) file)
                      pure result
      _ -> pure Nothing
  where
    greenRaw interpreter lang profile source = case greenOfText interpreter lang profile path path source of
      Right built -> Just (fst (rawOfGreen 0 (builtGreen built)))
      Left _ -> Nothing
    evaluate' r = do
      _ <- evaluate (maybe 0 (T.length . renderRaw) r)
      pure r

-- | The longest file, in characters, whose green tree the replay builds. The parser's memory is
-- linear in the file, about a kilobyte of resident memory for each character at the green tree
-- and the matcher's tree together, so the limit bounds what one file costs: a file over it is
-- matched by the text of its units instead. It was 150,000 when the lexer kept every layout
-- state of a file alive and a 150,000-character file cost gigabytes. ref:DEC-parser-memory
treeSizeLimit :: Int
treeSizeLimit = 1000000

-- A stored tree is a header line, none for a file with no tree or tree for one with, then the tree.
readTree :: FilePath -> IO (Maybe (Maybe Raw))
readTree file = do
  present <- doesFileExist file
  if not present
    then pure Nothing
    else do
      bytes <- try (BS.readFile file)
      pure $ case bytes of
        Left (_ :: IOException) -> Nothing
        Right content -> case T.breakOn "\n" (TE.decodeUtf8 content) of
          ("none", _) -> Just Nothing
          ("tree", rest) -> Just <$> parseRaw (T.drop 1 rest)
          _ -> Nothing

storeTree :: FilePath -> Maybe Raw -> IO ()
storeTree file result = do
  createDirectoryIfMissing True (takeDirectory file)
  outcome <- try (BS.writeFile file (TE.encodeUtf8 (maybe "none\n" (\r -> "tree\n" <> renderRaw r) result)))
  case outcome of
    Left (_ :: IOException) -> pure ()
    Right () -> pure ()
