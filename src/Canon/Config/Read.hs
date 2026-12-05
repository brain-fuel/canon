-- | Reads canon.edn: the located values of its lossless EDN tree decoded into the configuration,
-- each mistake at the line and column of the value at fault. This is apart from "Canon.Config" because
-- the EDN reader runs the grammar interpreter, which reads the configuration itself.
-- ref:dec/canon-edn-config
module Canon.Config.Read
  ( configKeys
  , decodeConfig
  , parseConfig
  , readConfigFile
  , loadConfig
  ) where

import Canon.Config
import Canon.Edn.Decode
import Canon.Ignore (validateIgnorePattern, validateIncludePattern)
import Canon.Edn.Value (Loc (..), Problem (..), readEdnLocated)
import Canon.Profile.Edn (decodeProfile)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist)

-- | The keys of the configuration.
configKeys :: [Text]
configKeys = ["version", "registry", "decisions", "vetting", "ignore", "include", "root", "languages", "kinds", "exemptions", "runs", "runtime", "canon", "taxes", "releases", "ledger-order", "parity", "adopt"]

-- | Reads and validates a configuration file.
readConfigFile :: FilePath -> IO (Either ConfigError Config)
readConfigFile path = do
  text <- TIO.readFile path
  pure (parseConfig path text)

-- | The configuration a text of canon.edn holds, or the place and the reason it cannot be read.
parseConfig :: FilePath -> Text -> Either ConfigError Config
parseConfig path text = case readEdnLocated text of
  Left (Problem line column message) -> Left (unreadable (DecodeError line column message))
  Right [] -> Right defaultConfig
  Right [loc] -> either (Left . unreadable) Right (decodeConfig loc)
  Right (_ : second : _) -> Left (unreadable (DecodeError (locLine second) (locColumn second) "a configuration is one map, but another value follows it"))
  where
    unreadable (DecodeError line column message) = ConfigUnreadable path (T.concat [T.pack (show line), ":", T.pack (show column), ": ", message])

-- | The configuration a located map stands for, each field as the YAML file had it, with the names
-- of languages and kinds as the project wrote them.
decodeConfig :: Loc -> Either DecodeError Config
decodeConfig loc = do
  r <- record configKeys loc
  version <- optional r "version" string
  registry <- optional r "registry" string
  decisions <- optional r "decisions" string
  vetting <- optional r "vetting" string
  ignore <- optional r "ignore" (sequenceOf ignorePattern)
  include <- optional r "include" (sequenceOf includePattern)
  root <- optional r "root" string
  languages <- optional r "languages" (named decodeProfile)
  kinds <- optional r "kinds" (named (named decodeDisposition))
  exemptions <- optional r "exemptions" string
  runs <- optional r "runs" string
  runtime <- optional r "runtime" decodeRuntime
  canon <- optional r "canon" string
  taxes <- optional r "taxes" decodeTaxes
  releases <- optional r "releases" string
  ledgerOrder <- optional r "ledger-order" decodeLedgerOrder
  parity <- optional r "parity" (named (sequenceOf name))
  adopt <- optional r "adopt" (sequenceOf (adoptedName (maybe [] (map fst) languages)))
  pure
    Config
      { configVersion = version
      , configRegistry = maybe defaultRegistryFileName T.unpack registry
      , configDecisions = maybe defaultDecisionsFileName T.unpack decisions
      , configVetting = maybe defaultVettingDirectory T.unpack vetting
      , configIgnore = fromMaybe [] ignore
      , configInclude = fromMaybe [] include
      , configRoot = maybe "." T.unpack root
      , configLanguages = maybe Map.empty Map.fromList languages
      , configKinds = Map.union (maybe Map.empty (Map.fromList . map (fmap Map.fromList)) kinds) builtinKinds
      , configExemptions = maybe defaultExemptionsFileName T.unpack exemptions
      , configRuns = maybe defaultRunsFileName T.unpack runs
      , configRuntime = runtime
      , configCanon = canon
      , configTaxes = fromMaybe defaultTaxes taxes
      , configReleases = fromMaybe defaultReleases releases
      , configLedgerOrder = fromMaybe LedgerFanIn ledgerOrder
      , configParity = maybe Map.empty Map.fromList parity
      , configAdopt = fromMaybe [] adopt
      }

-- | A language named under :adopt, which must be one the project declares.
adoptedName :: [Text] -> Loc -> Either DecodeError Text
adoptedName languages loc = do
  word <- name loc
  if word `elem` languages
    then Right word
    else failAt loc ("adopt names the language " <> word <> ", which :languages does not declare" <> maybe "" (\n -> "; did you mean " <> n <> "?") (nearestOf word languages))

-- | One pattern of :include, which says what is wrong with it at its own place. ref:dec/include-opt-in
includePattern :: Loc -> Either DecodeError Text
includePattern loc = do
  text <- string loc
  either (failAt loc) (const (Right text)) (validateIncludePattern text)

-- | One pattern of :ignore, checked as :include is. ref:dec/include-opt-in
ignorePattern :: Loc -> Either DecodeError Text
ignorePattern loc = do
  text <- string loc
  either (failAt loc) (const (Right text)) (validateIgnorePattern text)

decodeDisposition :: Loc -> Either DecodeError Disposition
decodeDisposition loc = do
  word <- name loc
  maybe (failAt loc ("unknown disposition :" <> word <> "; the dispositions are :open, :closed, :work, and :deferred")) Right (parseDisposition word)

decodeTaxes :: Loc -> Either DecodeError Taxes
decodeTaxes loc = do
  r <- record ["sign-off"] loc
  signOff <- optional r "sign-off" $ \l -> do
    word <- name l
    case word of
      "paid" -> Right TaxPaid
      "opted-out" -> Right TaxOptedOut
      _ -> failAt l ("unknown tax setting :" <> word <> "; the settings are :paid and :opted-out")
  pure (Taxes (fromMaybe TaxPaid signOff))

decodeRuntime :: Loc -> Either DecodeError Runtime
decodeRuntime loc = do
  r <- record ["name", "artefacts", "package", "tests", "command"] loc
  runtimeName' <- required r "name" string
  artefacts <- optional r "artefacts" string
  package <- optional r "package" string
  tests <- optional r "tests" string
  command <- optional r "command" string
  pure (Runtime runtimeName' (maybe ".mut" T.unpack artefacts) (maybe "." T.unpack package) (maybe "test" T.unpack tests) command)

decodeLedgerOrder :: Loc -> Either DecodeError LedgerOrder
decodeLedgerOrder loc = do
  word <- name loc
  case [o | o <- [minBound .. maxBound], ledgerOrderText o == word] of
    (o : _) -> Right o
    [] -> failAt loc ("unknown ledger order :" <> word <> "; the orders are :fan-in and :recency")

-- | Loads the configuration of the current directory, defaulting when the file is absent. A
-- directory with a canon.yaml and no canon.edn is an error that says how to convert it.
loadConfig :: IO (Either ConfigError Config)
loadConfig = do
  present <- doesFileExist configFileName
  legacy <- doesFileExist legacyConfigFileName
  if present then readConfigFile configFileName else if legacy then pure (Left (ConfigLegacy legacyConfigFileName)) else pure (Right defaultConfig)

