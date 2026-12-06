-- | The replay needs the units of a file as a commit held it, from text git supplies, using the
-- extraction canon runs today so that what is replayed is what the check would have seen. Results
-- are cached by blob hash because history repeats blobs endlessly and the grammar interpreter is
-- the slow part. ref:dec/replay-tuning ref:dec/extraction-cache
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
  , extractTreeWith
  , ensureTree
  , cachedFor
  , ledgerUnits
  , sectionUnits
  , replayExtractVersion
  , opaquePath
  ) where

import Canon.Antlr4.Interpret (Interpreter (..), InterpretError, interpretText, renderInterpretError)
import Canon.Antlr4.Pratt (renderFixities)
import Canon.Config (Config (..))
import Canon.Extract.Folio (pageExtraction)
import Canon.Extract.Grammar (Extraction (..), extractWithProfileText, renderGrammarExtractError)
import Canon.IR.Build (Built (..))
import Canon.IR.Load (greenOfText)
import Canon.Match.Tree (Raw, parseRaw, rawOfGreen, rawSize, renderRaw)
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
import Control.Exception (IOException, bracket_, evaluate, try)
import Crypto.Hash.SHA256 (hash, hashlazy)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Aeson.Key
import qualified Data.Aeson.KeyMap as Aeson.KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum)
import Data.List (isPrefixOf, isSuffixOf, mapAccumL, sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Yaml as Yaml
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Array as TextArray
import Data.Text.Internal (Text (..))
import Data.Ord (Down (..))
import qualified Data.Vector.Unboxed as UV
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, listDirectory)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (IOMode (WriteMode), withBinaryFile)
import Data.ByteString.Builder (hPutBuilder)

-- | What a replay extracts with: the project whose grammars and profiles are used, the interpreters
-- loaded once, where results are cached, and a digest of what the extraction depends on, so a
-- change to a grammar invalidates the cache and an unrelated commit does not.
data Extractor = Extractor
  { extractorConfig :: Config
  , extractorInterpreters :: Map.Map Text (Either InterpretError Interpreter)
  , extractorCache :: Maybe FilePath
  , extractorSalt :: Text
  , extractorNested :: [FilePath]
  , extractorMemory :: QSemN
  }

-- | Which languages a replay reads. Every language canon has a grammar for, with the languages the
-- project's own canon.edn configures kept as configured (Folio's embeds are the project's), is
-- the default, because the repositories replayed hold code in languages the canon project does not
-- list. Only the configured ones, or a named few, restrict it. ref:dec/replay-languages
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

-- | The same extractor, skipping the directories given, which are nested projects. canon.edn's ignore
-- list scopes which comments the check vets, not what a unit is, and lineage covers every tracked file,
-- so the replay reads every file a grammar or the Folio and ledger readers can read, except what lies
-- in a nested project, which answers for itself, as it does for the check. ref:dec/replay-languages
withNestedProjects :: [FilePath] -> Extractor -> Extractor
withNestedProjects directories extractor = extractor {extractorNested = directories}

-- | The directories of a repository, at its head, that hold a canon.edn of their own below the root,
-- the nested projects. The replay reads the history of other repositories, which may still hold the
-- canon.yaml canon read before 0.4.0, so a directory with either name is a nested project here, and
-- only here: the check itself reads canon.edn alone. A repository that cannot be listed has none.
-- ref:dec/replay-languages ref:dec/canon-edn-config
nestedProjects :: FilePath -> IO [FilePath]
nestedProjects repository = do
  listed <- runGit repository ["ls-tree", "-r", "--name-only", "HEAD"]
  pure $ case listed of
    Right out -> [takeDirectory f | l <- T.lines out, let f = T.unpack l, takeFileName f `elem` ["canon.edn", "canon.yaml"], takeDirectory f /= "."]
    Left _ -> []


-- | How many characters of source the replay parses at once. A parse costs about a quarter of a
-- kilobyte of resident memory for each character at its peak, so the limit holds the parses running
-- together to under a gigabyte however many cores there are; a file longer than the limit parses
-- alone. ref:dec/parser-memory
parseCharacters :: Int
parseCharacters = 4000000

-- | Runs a parse that needs a file's source, after the memory it will use is free: the characters of
-- the source, up to the whole allowance, are taken from the allowance while it runs.
withParseMemory :: Extractor -> Text -> IO a -> IO a
withParseMemory extractor source = withMemory extractor (T.length source)

-- | The same for the parse of a file's tree, which holds the file's raw tree and its text beside the parse, about
-- three hundred bytes a character at its peak where the parse of its units holds a hundred and fifty, so each character
-- counts twice against the allowance. ref:dec/memory-target
withTreeMemory :: Extractor -> Text -> IO a -> IO a
withTreeMemory extractor source = withMemory extractor (2 * T.length source)

-- | Runs something that holds memory in proportion to a number, taking that many of the allowance, at
-- least one and at most the whole of it, while it runs. Nothing depends on how long it waits: what
-- the something computes is the same however many run at once.
withMemory :: Extractor -> Int -> IO a -> IO a
withMemory extractor size = bracket_ (waitQSemN (extractorMemory extractor) weight) (signalQSemN (extractorMemory extractor) weight)
  where
    weight = max 1 (min parseCharacters size)

-- The bytes of a cache file, which is what reading it holds memory for, none if it cannot be asked.
cacheWeight :: FilePath -> IO Int
cacheWeight path = do
  sized <- try (getFileSize path)
  pure (either (\(_ :: IOException) -> 1) fromIntegral sized)

-- | Bumped whenever this module changes what it derives from a file, so an older cache is not
-- trusted. It is 2 since the parser groups declared operator chains (ref:dec/pratt-tables), which
-- changes the trees and the semantic hashes of the files they hold, 4 since the tree cache holds
-- each unit's semantic hash, and 5 since the table is run as a Pratt loop with the Report's negation
-- and errors, and recovery keeps declarations apart (ref:dec/resilient-recovery), and 6 since the
-- semantic hash is a Merkle hash in the domain canon-ir-semantic-2, which changes every address
-- (ref:dec/ir-hash-encoding), and 7 since the domain is canon-ir-semantic-3, in which a dialect
-- profile's comment tokens, which its lexer names as comments, are comments and leave the hash
-- (ref:dec/fmt-reorder). The key also holds digests of the grammars and of the parser source as
-- they are on disk, which cover the parser's own changes. ref:dec/replay-tuning
replayExtractVersion :: Int
replayExtractVersion = 7

-- | The fixities the imports of a file bring, as part of its cache key, since they decide how its
-- operators group. They are those of the revision the extractor was made for
-- (Canon.Replay.withRevisionFixities), and none for a language that lets no program declare them.
-- ref:dec/pratt-tables
fixityKey :: Extractor -> FilePath -> Text
fixityKey extractor path = case profileForPath (configLanguages (extractorConfig extractor)) path of
  Just (lang, _) | Just (Right interpreter) <- Map.lookup lang (extractorInterpreters extractor) -> renderFixities (interpreterFixities interpreter path)
  _ -> ""

-- | Loads the grammars of a project directory, whose canon.edn says which languages a replay
-- reads, whatever repository is replayed: a history is read with today's grammars so that every
-- revision is read the same way. The cache directory, when given, holds the extractions.
loadExtractor :: FilePath -> Maybe FilePath -> IO (Either Text Extractor)
loadExtractor = loadExtractorWith ConfiguredLanguages

-- | The same with the languages chosen: all of those canon has a grammar for (the table in
-- tools/replay-languages.yaml under the project directory, added to what its canon.edn
-- configures), only the configured ones, or a named few. ref:dec/replay-languages
loadExtractorWith :: Languages -> FilePath -> Maybe FilePath -> IO (Either Text Extractor)
loadExtractorWith selection directory cache = do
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
      pure (Right (Extractor (projectConfig project) interpreters cache salt [] memory))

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
-- has nothing to add, and the version of canon stands for it. ref:dec/replay-tuning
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

-- | Whether a path is an opaque file to the replay: no profile owns it and it is not a ledger, and it
-- lies in no nested project. ref:dec/opaque-files
opaquePath :: Extractor -> FilePath -> Bool
opaquePath extractor path = not (isJust (profileForPath (configLanguages (extractorConfig extractor)) path) || isLedger path) && not (any (`isPrefixOf` path) [d ++ "/" | d <- extractorNested extractor])

isLedger :: FilePath -> Bool
isLedger path = "canonical_" `isPrefixOf` takeFileName path && ".yaml" `isSuffixOf` path

-- | The units of a file as its text reads, found in the cache by the blob's hash or extracted and
-- stored. A file that does not parse is an error, cached too, because the answer holds until the
-- grammar changes. Nothing here depends on time: no extraction is cut short, so what a file gives is
-- a function of its text and the grammar, however busy the machine is. ref:dec/matcher-determinism
extractUnits :: Extractor -> FilePath -> Text -> Text -> IO (Either Text [Unit])
extractUnits extractor path blob source = extractUnitsLazy extractor path blob (Right source)

-- | The same with the source as a value that is read only when the cache has no answer, so that a
-- warm cache never asks git for the blob. The value may be an error, which is then the result.
extractUnitsLazy :: Extractor -> FilePath -> Text -> Either Text Text -> IO (Either Text [Unit])
extractUnitsLazy extractor path blob sourceOrError = do
  let key = TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" [extractorSalt extractor, blob, T.pack path, fixityKey extractor path]))))
  cached <- maybe (pure Nothing) (\dir -> lookupUnits extractor path dir key) (extractorCache extractor)
  case cached of
    Just hit -> pure hit
    Nothing -> do
      case sourceOrError of
        Left err -> pure (Left err)
        Right source -> do
          result <- withParseMemory extractor source (fmap (fmap (shareUnitText path . map detach)) (extractFresh extractor path source) >>= force)
          maybe (pure ()) (\dir -> storeUnits dir key result) (extractorCache extractor)
          pure result
  where
    force = forceUnits

-- A unit with the texts it names, its kind and its chain of enclosing names, copied: the extraction cuts them out of the
-- source, and a name that is a slice of it keeps the whole text of the file alive for as long as the unit is, which for
-- every file of a commit read for the first time is hundreds of megabytes that a unit read back from the cache does not
-- hold. ref:dec/memory-target
detach :: Unit -> Unit
detach u = u {unitName = T.copy (unitName u), unitKind = T.copy (unitKind u), unitChain = map T.copy (unitChain u)}

-- Evaluates what a file's units hold, so that nothing a result was read from is kept alive by a part of
-- it that is not yet read.
forceUnits :: Either Text [Unit] -> IO (Either Text [Unit])
forceUnits result = do
  _ <- evaluate (either T.length (sum . map (\u -> T.length (unitText u) + T.length (unitName u) + length (unitPath u) + sum (map T.length (unitChain u)) + T.length (unitKind u))) result)
  pure result

-- | The units of one file with each unit's text a slice of the text of the unit it lies inside, so that
-- a file's units hold its text once, in the largest of them, and not once for every unit that is nested
-- in others. A cache holds each unit's text on its own, and a unit's text is a copy of its lines, so a
-- file with a class that holds a hundred methods holds the lines of each method twice and of the class
-- as many times as it is nested deep. A unit's text is shared only when the slice of its parent's text
-- by the unit's lines is equal to it, so nothing a unit says is changed, only where it is kept.
-- ref:dec/data-oriented-tree
shareUnitText :: FilePath -> [Unit] -> [Unit]
shareUnitText path units0 = map snd (sortOn fst (go [] (sortOn order (zip [0 :: Int ..] units))))
  where
    -- The path of a file's units is one string, and a chain of enclosing names or a kind that several
    -- units have is one list or one text, where a unit read from a cache has a copy of each, and a path
    -- as a string is forty bytes a character.
    units = snd (mapAccumL internUnit (Map.empty, Map.empty) units0)
    internUnit (chains, kinds) u =
      let (chains', chain) = case Map.lookup (unitChain u) chains of
            Just known -> (chains, known)
            Nothing -> (Map.insert (unitChain u) (unitChain u) chains, unitChain u)
          (kinds', kind') = case Map.lookup (unitKind u) kinds of
            Just known -> (kinds, known)
            Nothing -> (Map.insert (unitKind u) (unitKind u) kinds, unitKind u)
       in ((chains', kinds'), u {unitPath = if unitPath u == path then path else unitPath u, unitChain = chain, unitKind = kind'})
    order (i, u) = (fst (unitSpan u), Down (snd (unitSpan u)), i)
    go _ [] = []
    go enclosing ((i, u) : rest) =
      let open = dropWhile (\(_, p) -> snd (unitSpan p) < fst (unitSpan u)) enclosing
          u' = case open of
            ((starts, p) : _)
              | Just t <- sliceByLines starts p u, t == unitText u -> u {unitText = t}
            _ -> u
       in (i, u') : go ((lineStarts (unitText u'), u') : open) rest

-- The byte places at which the lines of a text start, and the place its last line ends.
lineStarts :: Text -> UV.Vector Int
lineStarts (Text array offset len) = UV.fromList (0 : [i + 1 | i <- [0 .. len - 1], TextArray.unsafeIndex array (offset + i) == 10, i + 1 < len] ++ [len | len > 0])

-- The lines of a unit cut out of the text of a unit whose lines include them, sharing its array.
sliceByLines :: UV.Vector Int -> Unit -> Unit -> Maybe Text
sliceByLines starts parent child
  | from >= 0 && to < UV.length starts - 1 && snd (unitSpan child) <= snd (unitSpan parent) = Just (Text array (offset + UV.unsafeIndex starts from) (UV.unsafeIndex starts (to + 1) - UV.unsafeIndex starts from))
  | otherwise = Nothing
  where
    Text array offset _ = unitText parent
    from = fst (unitSpan child) - fst (unitSpan parent)
    to = snd (unitSpan child) - fst (unitSpan parent)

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
-- matcher can follow when it is renamed or moved. ref:dec/replay-tuning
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
-- next key, so a decision or reference is a unit that history can follow. ref:dec/replay-tuning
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

-- | What the cache holds for a file's units, read while the memory it takes to read it is held: a
-- file's units are stored as JSON, which is read into a value of a few dozen bytes for each byte, so
-- the files read at once are held to an allowance of bytes, and the units come out evaluated and
-- sharing their text, not holding the value they were read from. ref:dec/data-oriented-tree
lookupUnits :: Extractor -> FilePath -> FilePath -> Text -> IO (Maybe (Either Text [Unit]))
lookupUnits extractor sourcePath directory key = do
  let path = cachePath directory key
  present <- doesFileExist path
  if not present
    then pure Nothing
    else do
      weight <- cacheWeight path
      withMemory extractor weight $ do
        bytes <- try (BS.readFile path)
        case bytes of
          Left (_ :: IOException) -> pure Nothing
          Right content -> case Aeson.eitherDecodeStrict content of
            Right (Aeson.Object o) | Just (Aeson.String message) <- lookupKey "failed" o -> Just <$> forceUnits (Left message)
            Right v -> case Aeson.fromJSON v of
              Aeson.Success units -> Just <$> forceUnits (Right (shareUnitText sourcePath units))
              Aeson.Error _ -> pure Nothing
            Left _ -> pure Nothing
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
-- matcher falls back to their units' text. ref:dec/matcher-node-passes
extractTree :: Extractor -> FilePath -> Text -> Text -> IO (Maybe Raw)
extractTree extractor path blob source = extractTreeLazy extractor path blob (Right source)

-- | The same with the source read only when the cache has no answer.
extractTreeLazy :: Extractor -> FilePath -> Text -> Either Text Text -> IO (Maybe Raw)
extractTreeLazy extractor path blob sourceOrError = extractTreeWith extractor path blob sourceOrError pure

-- | The same handing the tree to a function that is run while the memory the tree takes is held, so that
-- the trees of the files a commit changes are never all in memory as trees: each is made into what the
-- caller keeps as soon as it is read, and the next is read when it is done. ref:dec/data-oriented-tree
extractTreeWith :: Extractor -> FilePath -> Text -> Either Text Text -> (Maybe Raw -> IO b) -> IO b
extractTreeWith extractor path blob sourceOrError consume
  | isLedger path = consume Nothing
  | otherwise = case profileForPath (configLanguages (extractorConfig extractor)) path of
      Just (lang, profile)
        | lang /= "folio", Just (Right interpreter) <- Map.lookup lang (extractorInterpreters extractor) -> do
            let key = TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" ["tree", extractorSalt extractor, blob, T.pack path, fixityKey extractor path]))))
                file = fmap (\dir -> dir </> "replay-tree" </> (T.unpack key ++ ".tree")) (extractorCache extractor)
            weight <- maybe (pure 1) cacheWeight file
            cached <- case file of
              Nothing -> pure Nothing
              Just f -> withMemory extractor weight $ do
                found <- readTree f
                case found of
                  -- A tree read back is evaluated whole now, since a tree not yet read holds the text it
                  -- is read from and a thunk for each node, and a commit holds the trees of every file.
                  Just hit -> evaluate (maybe 0 rawSize hit) >> Just <$> consume hit
                  Nothing -> pure Nothing
            case cached of
              Just done -> pure done
              Nothing -> case sourceOrError of
                Left _ -> consume Nothing
                Right source
                  | T.length source > treeSizeLimit -> consume Nothing
                  | otherwise -> withTreeMemory extractor source $ do
                      result <- evaluate' (greenRaw interpreter lang profile source)
                      maybe (pure ()) (\f -> storeTree f result) file
                      consume result
      _ -> consume Nothing
  where
    greenRaw interpreter lang profile source = case greenOfText interpreter lang profile path path source of
      Right built -> Just (fst (rawOfGreen 0 (builtGreen built)))
      Left _ -> Nothing
    evaluate' r = do
      _ <- evaluate (maybe 0 rawSize r)
      pure r

-- | Whether the cache holds what a commit's file needs to be read as a warm cache reads it: its units and, when its tree is
-- wanted and the language has one, its tree. A file too long for a tree has none stored, so it is never found, and the
-- answer for a commit that has one is no. Nothing without a cache needs preparing. ref:dec/memory-target
cachedFor :: Extractor -> FilePath -> Text -> Bool -> IO Bool
cachedFor extractor path blob wantTree = case extractorCache extractor of
  Nothing -> pure True
  Just dir -> do
    let key = TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" [extractorSalt extractor, blob, T.pack path, fixityKey extractor path]))))
    units <- doesFileExist (cachePath dir key)
    tree <- case (wantTree, treeFile extractor dir path blob) of
      (True, Just file) -> doesFileExist file
      _ -> pure True
    pure (units && tree)

-- The file a tree is cached in, for a path whose language has trees.
treeFile :: Extractor -> FilePath -> FilePath -> Text -> Maybe FilePath
treeFile extractor dir path blob = case profileForPath (configLanguages (extractorConfig extractor)) path of
  Just (lang, _)
    | not (isLedger path), lang /= "folio", Just (Right _) <- Map.lookup lang (extractorInterpreters extractor) ->
        Just (dir </> "replay-tree" </> (T.unpack (TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" ["tree", extractorSalt extractor, blob, T.pack path, fixityKey extractor path]))))) ++ ".tree"))
  _ -> Nothing

-- | Makes sure a file's tree is in the cache, parsing the file when it is not and letting the tree go as soon as it is
-- stored, so that nothing is held but the file's text while it is parsed. A commit whose trees are not cached reads them
-- through this first, and then through the cache as a warm run does, so that the raw trees of its files, which are
-- boxed and three hundred bytes a character at their peak, are never in memory beside the rows of the forests built from
-- the files read before them: a parse that did both took the largest commit past the default heap when the cache was
-- empty and not when it was full. ref:dec/memory-target
ensureTree :: Extractor -> FilePath -> Text -> Either Text Text -> IO ()
ensureTree extractor path blob sourceOrError = case (extractorCache extractor, profileForPath (configLanguages (extractorConfig extractor)) path) of
  (Just dir, Just (lang, profile))
    | not (isLedger path), lang /= "folio", Just (Right interpreter) <- Map.lookup lang (extractorInterpreters extractor) -> do
        let key = TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" ["tree", extractorSalt extractor, blob, T.pack path, fixityKey extractor path]))))
            file = dir </> "replay-tree" </> (T.unpack key ++ ".tree")
        present <- doesFileExist file
        case sourceOrError of
          Right source
            | not present, T.length source <= treeSizeLimit -> withTreeMemory extractor source $ do
                result <- case greenOfText interpreter lang profile path path source of
                  Right built -> pure (Just (fst (rawOfGreen 0 (builtGreen built))))
                  Left _ -> pure Nothing
                storeTree file result
          _ -> pure ()
  _ -> pure ()

-- | The longest file, in characters, whose green tree the replay builds. The parser's memory is
-- linear in the file, about a kilobyte of resident memory for each character at the green tree
-- and the matcher's tree together, so the limit bounds what one file costs: a file over it is
-- matched by the text of its units instead. It was 150,000 when the lexer kept every layout
-- state of a file alive and a 150,000-character file cost gigabytes. ref:dec/parser-memory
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
  -- The tree is rendered once, as text, and written as it is encoded, a chunk at a time, so that no second copy of it
  -- as bytes is made beside it.
  outcome <- try (withBinaryFile file WriteMode (\h -> hPutBuilder h (TE.encodeUtf8Builder (maybe "none\n" (\r -> "tree\n" <> renderRaw r) result))))
  case outcome of
    Left (_ :: IOException) -> pure ()
    Right () -> pure ()
