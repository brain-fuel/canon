-- | canon migrate converts the canon.yaml of before canon 0.4.0 to canon.edn. The YAML is read twice:
-- as the old reader read it, into a configuration, and in order, into a tree whose keys and values
-- are written as EDN, with the comments above an entry kept above it. The file is written, and the
-- YAML deleted, only once the written canon.edn has been read back, with the reader every canon
-- command uses, into the same configuration the old reader gave, so a migration changes how the
-- configuration is written and nothing it says. A second run finds no canon.yaml and changes
-- nothing. ref:dec/canon-edn-config
module Canon.Migrate
  ( Migration (..)
  , migrateDirectory
  , renderMigration
  , yamlToEdn
  , jsonConfigToEdn
  , yamlComments
  ) where

import Canon.Config (configFileName, legacyConfigFileName, readLegacyConfigFile, renderConfigError)
import Canon.Config.Read (parseConfig, readConfigFile)
import Canon.Edn.Print (printMapWithComments)
import Canon.Edn.Value (Value (..))
import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isAscii, isAlphaNum, isUpper, toLower)
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Yaml as Yaml
import Data.Yaml.Parser (YamlValue (..), readYamlFile)
import System.Directory (doesFileExist, removeFile)
import System.FilePath ((</>))

-- | What a migration of one directory did, or would do.
data Migration
  = NothingToMigrate
  | Converted FilePath FilePath
  | RemovedRedundant FilePath
  | Failed FilePath Text
  deriving (Eq, Show)

-- | A migration as the lines the command prints. With a check, they say what would change.
renderMigration :: Bool -> Migration -> Text
renderMigration check migration = case migration of
  NothingToMigrate -> "nothing to migrate: no canon.yaml here"
  Converted from to -> T.concat [if check then "would convert " else "converted ", T.pack from, " to ", T.pack to, if check then "" else ", and removed " <> T.pack from]
  RemovedRedundant from -> T.concat [if check then "would remove " else "removed ", T.pack from, ": canon.edn already holds the same configuration"]
  Failed path message -> T.concat [T.pack path, ": ", message]

-- | Migrates the configuration of one directory, and not of the nested projects below it, which
-- answer for themselves. With a check, nothing is written or removed.
migrateDirectory :: Bool -> FilePath -> IO Migration
migrateDirectory check directory = do
  yamlPresent <- doesFileExist yamlPath
  if not yamlPresent
    then pure NothingToMigrate
    else do
      old <- readLegacyConfigFile yamlPath
      case old of
        Left err -> pure (Failed yamlPath (renderConfigError err))
        Right oldConfig -> do
          ednPresent <- doesFileExist ednPath
          if ednPresent
            then do
              existing <- TIO.readFile ednPath
              if parseConfig ednPath existing == Right oldConfig
                then removeYaml (RemovedRedundant yamlPath)
                else pure (Failed ednPath "canon.edn exists and does not hold the configuration canon.yaml holds; remove one of them by hand")
            else do
              converted <- convert
              case converted of
                Left message -> pure (Failed yamlPath message)
                Right text
                  | parseConfig ednPath text /= Right oldConfig -> pure (Failed yamlPath "the converted canon.edn does not read back as the configuration canon.yaml holds, so nothing was written")
                  | check -> pure (Converted yamlPath ednPath)
                  | otherwise -> do
                      TIO.writeFile ednPath text
                      back <- readConfigFile ednPath
                      if back == Right oldConfig
                        then removeYaml (Converted yamlPath ednPath)
                        else do
                          removeFile ednPath
                          pure (Failed yamlPath "canon.edn did not read back as the configuration canon.yaml holds, so it was removed and canon.yaml kept")
  where
    yamlPath = directory </> legacyConfigFileName
    ednPath = directory </> configFileName
    convert = do
      raw <- try (readYamlFile yamlPath) :: IO (Either SomeException YamlValue)
      source <- TIO.readFile yamlPath
      pure (either (Left . T.pack . show) (\value -> yamlToEdn (yamlComments source) value) raw)
    removeYaml done
      | check = pure done
      | otherwise = removeFile yamlPath >> pure done

-- | The canon.edn text of a YAML configuration read in order, with the comments of each top-level
-- entry written above it.
yamlToEdn :: Map.Map Text [Text] -> YamlValue -> Either Text Text
yamlToEdn comments value = case value of
  Mapping entries _ -> do
    converted <- mapM entry entries
    pure (printMapWithComments converted)
  _ -> Left "canon.yaml is not a map of settings"
  where
    entry (key, v) = do
      v' <- convert [key] v
      pure (fromMaybe [] (Map.lookup key comments), EKeyword (kebab key), v')

-- | The canon.edn text of a configuration given as JSON, in the shape canon.yaml had: the keys in
-- camel case, the languages a map from a name to a profile. A new project's configuration is
-- written this way, by a tool that holds it as JSON, so that the keys, the names and the words
-- that are keywords are written as they are in a canon.edn that canon migrate wrote. The top-level
-- entries are in the order of the schema, the rest in key order. The text is only returned if
-- canon reads it back as a configuration.
jsonConfigToEdn :: Aeson.Value -> Either Text Text
jsonConfigToEdn value = case value of
  Aeson.Object o -> do
    let top = sortOn (\(k, _) -> (maybe (length schemaOrder) id (lookup (Key.toText k) (zip schemaOrder [0 ..])), Key.toText k)) (KeyMap.toList o)
    entries <- mapM (\(k, v) -> (,,) [] (EKeyword (kebab (Key.toText k))) <$> jsonValue [Key.toText k] v) top
    let text = printMapWithComments entries
    case parseConfig configFileName text of
      Right _ -> Right text
      Left err -> Left (T.concat ["the configuration does not read back as one: ", T.pack (show err)])
  _ -> Left "the configuration is not a map of settings"
  where
    schemaOrder = ["version", "registry", "decisions", "vetting", "exemptions", "runs", "ignore", "include", "root", "releases", "canon", "taxes", "languages", "runtime", "kinds", "parity"] :: [Text]

jsonValue :: [Text] -> Aeson.Value -> Either Text Value
jsonValue path node = case node of
  Aeson.Object o -> EMap <$> mapM (\(k, v) -> (,) (keyOf path (Key.toText k)) <$> jsonValue (path ++ [Key.toText k]) v) (KeyMap.toList o)
  Aeson.Array items -> EVector <$> mapM (jsonValue (path ++ ["*"])) (foldr (:) [] items)
  Aeson.String t -> Right (if enumeratedPath path then EKeyword t else EStr t)
  Aeson.Bool b -> Right (EBool b)
  Aeson.Null -> Right ENil
  Aeson.Number n -> let r = toRational n in Right (if denominator r == 1 then EInt (numerator r) else EFloat (fromRational r))

-- The value of a YAML node as EDN, the path being the keys above it as the YAML wrote them.
convert :: [Text] -> YamlValue -> Either Text Value
convert path node = case node of
  Mapping entries _ -> EMap <$> mapM (\(k, v) -> (,) (keyOf path k) <$> convert (path ++ [k]) v) entries
  Sequence items _ -> EVector <$> mapM (convert (path ++ ["*"])) items
  Alias _ -> Left (T.concat ["an alias at ", T.intercalate "." path, " is not converted; write the value out"])
  Scalar bytes _ style _ -> do
    text <- either (Left . T.pack . show) Right (TE.decodeUtf8' bytes)
    if show style `elem` ["Plain", "Any", "PlainNoTag"] then plain text else Right (EStr text)
  where
    plain text
      | text `elem` ["", "~", "null", "Null", "NULL"] = Right ENil
      | otherwise = case Yaml.decodeEither' (TE.encodeUtf8 text) of
          Right (Aeson.String t) -> Right (enumerated t)
          Right (Aeson.Bool b) -> Right (EBool b)
          Right (Aeson.Number n) -> let r = toRational n in Right (if denominator r == 1 then EInt (numerator r) else EFloat (fromRational r))
          Right Aeson.Null -> Right ENil
          Right _ -> Right (EStr text)
          Left _ -> Right (EStr text)
    -- the settings that are one of a few words are keywords
    enumerated t
      | enumeratedPath path = EKeyword t
      | otherwise = EStr t

-- Where a string is one of a few words: a verdict word's disposition, a tax setting, a ledger order.
enumeratedPath :: [Text] -> Bool
enumeratedPath path = case path of
  ["kinds", _, _] -> True
  ["taxes", "sign-off"] -> True
  ["ledger-order"] -> True
  _ -> False

-- The key of an entry of the map at a path: a name the project chose, as it was written, where the
-- map names things, else a schema key in kebab case.
keyOf :: [Text] -> Text -> Value
keyOf path key
  | signatures = EStr key
  | named path = nameValue key
  | otherwise = EKeyword (kebab key)
  where
    signatures = case path of
      ["languages", _, "signatures"] -> True
      _ -> False
    named p = case p of
      ["languages"] -> True
      ["kinds"] -> True
      ["kinds", _] -> True
      ["parity"] -> True
      ["languages", _, "embeds"] -> True
      ["languages", _, "highlight"] -> True
      ["languages", _, "fidelity"] -> True
      _ -> False

-- A name as a keyword when it can be one, and as a string otherwise.
nameValue :: Text -> Value
nameValue key
  | not (T.null key) && T.all keywordChar key && T.count "/" key <= 1 && not ("/" `T.isPrefixOf` key) && not ("/" `T.isSuffixOf` key) = EKeyword key
  | otherwise = EStr key
  where
    keywordChar c = isAscii c && (isAlphaNum c || c `elem` ("-_./" :: String))

-- A camel-case key as a kebab-case one: blockOpen is block-open.
kebab :: Text -> Text
kebab = T.concatMap (\c -> if isUpper c then T.pack ['-', toLower c] else T.singleton c)

-- | The comments of a YAML file, by the top-level key each belongs to: a comment on its own lines
-- belongs to the key below it, which for a comment above a nested key is the top-level key that
-- holds it, and one after a value belongs to the key that holds that. They are written above the
-- top-level entry, in the order they appeared. A comment before the first key belongs to it.
yamlComments :: Text -> Map.Map Text [Text]
yamlComments source = fst (foldl' step (Map.empty, (Nothing, [])) (T.lines source))
  where
    step (acc, (top, pending)) line
      | T.null stripped = (acc, (top, pending))
      | "#" `T.isPrefixOf` stripped = (acc, (top, pending ++ [commentText stripped]))
      | Just key <- topKey line =
          let held = pending ++ maybe [] pure (trailing line)
           in (Map.insertWith (flip (++)) key held acc, (Just key, []))
      | otherwise =
          let held = pending ++ maybe [] pure (trailing line)
           in case top of
                Just key -> (if null held then acc else Map.insertWith (flip (++)) key held acc, (top, []))
                Nothing -> (acc, (top, held))
      where
        stripped = T.strip line
    topKey line = case T.uncons line of
      Just (c, _) | c /= ' ' && c /= '#' && c /= '-' ->
        let key = T.takeWhile (/= ':') line
         in if ":" `T.isInfixOf` line && not (T.null key) && not (T.any (== ' ') key) then Just key else Nothing
      _ -> Nothing
    commentText c = T.strip (T.dropWhile (== '#') c)
    -- a comment after code: a hash outside quotes and preceded by a space
    trailing line = go (T.unpack line) (0 :: Int) Nothing ' '
      where
        go s i quote prev = case s of
          [] -> Nothing
          (c : rest)
            | Just q <- quote -> if c == q && prev /= '\\' then go rest (i + 1) Nothing c else go rest (i + 1) quote c
            | c == '"' || c == '\'' -> go rest (i + 1) (Just c) c
            | c == '#' && prev == ' ' && i > 0 -> Just (commentText (T.pack s))
            | otherwise -> go rest (i + 1) quote c

