-- | canon.edn is the one configuration file of a project, so its shape and defaults are defined
-- here alone. It is EDN read with canon's own grammar: its keys are keywords in kebab case, and a
-- mistake in it is reported at the line and column of the value at fault. The YAML instances at the
-- end read the canon.yaml of before canon 0.4.0, for canon migrate alone. ref:dec/canon-edn-config
module Canon.Config
  ( Config (..)
  , Runtime (..)
  , Taxes (..)
  , Tax (..)
  , defaultTaxes
  , Disposition (..)
  , defaultExemptionsFileName
  , defaultRunsFileName
  , dispositionText
  , parseDisposition
  , LedgerOrder (..)
  , ledgerOrderText
  , parseLedgerOrder
  , configKeyOrder
  , ConfigError (..)
  , defaultConfig
  , defaultReleases
  , builtinKinds
  , configFileName
  , legacyConfigFileName
  , readLegacyConfigFile
  , defaultRegistryFileName
  , defaultDecisionsFileName
  , defaultVettingDirectory
  , renderConfigError
  ) where

import Canon.Profile (Profile)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Yaml as Yaml

-- | The configuration: version, the registry and ledger files, the vetting directory, ignore
-- patterns, root, language profiles, the kinds of vetting rows other tools raise, and the canon
-- version the project's vetting files were written with, since ids and digests are only
-- comparable within one. ref:dec/canon-lockstep
data Config = Config
  { configVersion :: Maybe Text
  , configRegistry :: FilePath
  , configDecisions :: FilePath
  , configVetting :: FilePath
  , configIgnore :: [Text]
  , configInclude :: [Text]
  , configRoot :: FilePath
  , configLanguages :: Map Text Profile
  , configKinds :: Map Text (Map Text Disposition)
  , configExemptions :: FilePath
  , configRuns :: FilePath
  , configRuntime :: Maybe Runtime
  , configCanon :: Maybe Text
  , configTaxes :: Taxes
  , configReleases :: Text
  , configLedgerOrder :: LedgerOrder
  , configParity :: Map Text [Text]
  , configAdopt :: [Text]
  }
  deriving (Eq, Show)

-- | The order a ledger is written in: most cited first, or open first and then newest decided. Only
-- the shape is read so far; the formatter that uses it is a later branch. ref:dec/canon-edn-config
data LedgerOrder = LedgerFanIn | LedgerRecency
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The text of a ledger order as written in canon.edn.
ledgerOrderText :: LedgerOrder -> Text
ledgerOrderText o = case o of
  LedgerFanIn -> "fan-in"
  LedgerRecency -> "recency"

-- | The keys of canon.edn in the order canon fmt writes them (dec/fmt-reorder): who the project is
-- (version, canon, root), what canon reads (languages, adopt, ignore, include), where its ledgers are
-- (registry, decisions, exemptions, runs, vetting), what it asks of the check (releases, taxes,
-- ledger-order, kinds), and what other tools carry (runtime, parity). A reader finds what the project
-- is, then what is read, then what is owed.
configKeyOrder :: [Text]
configKeyOrder = ["version", "canon", "root", "languages", "adopt", "ignore", "include", "registry", "decisions", "exemptions", "runs", "vetting", "releases", "taxes", "ledger-order", "kinds", "runtime", "parity"]

-- | Parses a ledger order from its text.
parseLedgerOrder :: Text -> Maybe LedgerOrder
parseLedgerOrder t = case [o | o <- [minBound .. maxBound], ledgerOrderText o == t] of
  (o : _) -> Just o
  [] -> Nothing

-- | Whether a project pays each tax: whether material still owed a human verdict fails the
-- check. A project opts out to adopt canon before its backlog is vetted; the opt-out is a line
-- of canon.edn, so git records who made it and when, and deleting the line opts back in.
-- ref:dec/tax-opt-out
newtype Taxes = Taxes {taxSignOff :: Tax}
  deriving (Eq, Show)

-- | A tax is paid, so what it owes fails the check, or opted out, so it is only counted.
data Tax = TaxPaid | TaxOptedOut
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every tax is paid unless canon.edn opts out of it.
defaultTaxes :: Taxes
defaultTaxes = Taxes TaxPaid

-- | The test and mutation runtime whose artefacts the tax tools read: its name, where its
-- artefacts are, the package directory whose sources its report names, and the tests directory
-- whose sources the page shows. canon carries it because canon.edn is every tool's file.
-- ref:dec/canon-is-the-format
data Runtime = Runtime
  { runtimeName :: Text
  , runtimeArtefacts :: FilePath
  , runtimePackage :: FilePath
  , runtimeTests :: FilePath
  , runtimeCommand :: Maybe Text
  }
  deriving (Eq, Show)

-- | The default exemptions file name. ref:dec/exemptions
defaultExemptionsFileName :: FilePath
defaultExemptionsFileName = "canonical_exemptions.edn"

-- | The default runs file name, where the tax tools record every run verdicts were decided
-- against. ref:dec/canon-is-the-format
defaultRunsFileName :: FilePath
defaultRunsFileName = "canonical_runs.edn"

-- | What a verdict word of a declared kind does to its row: open leaves the material pending,
-- closed retires it, work leaves something to do, and deferred parks it. canon knows a kind only
-- through this table, so it can count what is open without knowing what the kind is about.
-- ref:dec/vetting-kinds
data Disposition = DispositionOpen | DispositionClosed | DispositionWork | DispositionDeferred
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The text of a disposition as written in canon.edn.
dispositionText :: Disposition -> Text
dispositionText d = case d of
  DispositionOpen -> "open"
  DispositionClosed -> "closed"
  DispositionWork -> "work"
  DispositionDeferred -> "deferred"

-- | Parses a disposition from that text.
parseDisposition :: Text -> Maybe Disposition
parseDisposition t = case [d | d <- [minBound .. maxBound], dispositionText d == t] of
  (d : _) -> Just d
  [] -> Nothing

-- | An unreadable configuration is an error, not a default. The text of an unreadable one starts
-- with the line and column of what is wrong. A directory with only the canon.yaml of before canon
-- 0.4.0 is an error that names the command that converts it.
data ConfigError
  = ConfigUnreadable FilePath Text
  | ConfigLegacy FilePath
  deriving (Eq, Show)

-- | The fixed name of the configuration file.
configFileName :: FilePath
configFileName = "canon.edn"

-- | Reads a canon.yaml, as canon read it before 0.4.0. Only canon migrate and the reading of an
-- earlier revision of a repository, which a check since the last release compares with, use it; a
-- project's own configuration is canon.edn alone. ref:dec/canon-edn-config
readLegacyConfigFile :: FilePath -> IO (Either ConfigError Config)
readLegacyConfigFile path = do
  result <- Yaml.decodeFileEither path
  pure (either (Left . ConfigUnreadable path . T.pack . ("1:1: " ++) . Yaml.prettyPrintParseException) Right result)

-- | The name of the configuration file before canon 0.4.0, which canon no longer reads.
legacyConfigFileName :: FilePath
legacyConfigFileName = "canon.yaml"

-- | The default registry file name, used when the configuration names none.
defaultRegistryFileName :: FilePath
defaultRegistryFileName = "canonical_refs.edn"

-- | The default ledger file name.
defaultDecisionsFileName :: FilePath
defaultDecisionsFileName = "canonical_decisions.edn"

-- | The default vetting directory, which holds a file per kind and subject. ref:dec/vetting-layout
defaultVettingDirectory :: FilePath
defaultVettingDirectory = "canonical_vetting"

-- | The configuration of a directory without canon.edn.
defaultConfig :: Config
defaultConfig = Config Nothing defaultRegistryFileName defaultDecisionsFileName defaultVettingDirectory [] [] "." Map.empty builtinKinds defaultExemptionsFileName defaultRunsFileName Nothing Nothing defaultTaxes defaultReleases LedgerFanIn Map.empty []

-- | The tags a project's releases carry, as a git glob: a check with no --base is scoped to what
-- changed since the newest one HEAD holds. ref:dec/check-since-release
defaultReleases :: Text
defaultReleases = "v*"

-- | The kinds every project has without declaring them: name, the What queue of Rice's Tax, with
-- canon's four words. canon raises no row of it and judges none; knowing the kind only means an
-- undeclared row is never reported and an exemption can cover it. ref:dec/name-kind
builtinKinds :: Map Text (Map Text Disposition)
builtinKinds = Map.singleton "name" (Map.fromList [("pending", DispositionOpen), ("good", DispositionClosed), ("bad", DispositionWork), ("deferred", DispositionDeferred)])

-- | Renders a configuration error with its path.
renderConfigError :: ConfigError -> Text
renderConfigError (ConfigUnreadable path message) = T.concat [T.pack path, ":", message]
renderConfigError (ConfigLegacy path) = T.concat [T.pack path, " is no longer read: canon 0.4.0 reads canon.edn. Run `canon migrate` in its directory to convert it"]

instance ToJSON Config where
  toJSON (Config version registry decisions vetting ignore include root languages kinds exemptions runs runtime canon taxes releases _ parity adopt) =
    object
      [ "adopt" .= adopt
      , "canon" .= canon
      , "decisions" .= decisions
      , "exemptions" .= exemptions
      , "vetting" .= vetting
      , "ignore" .= ignore
      , "include" .= include
      , "kinds" .= kinds
      , "languages" .= languages
      , "parity" .= parity
      , "registry" .= registry
      , "releases" .= releases
      , "root" .= root
      , "runs" .= runs
      , "runtime" .= runtime
      , "taxes" .= taxes
      , "version" .= version
      ]

instance ToJSON Taxes where
  toJSON (Taxes signOff) = object ["sign-off" .= signOff]

instance FromJSON Taxes where
  parseJSON = withObject "Taxes" $ \o -> Taxes . fromMaybe TaxPaid <$> o .:? "sign-off"

instance ToJSON Tax where
  toJSON t = toJSON (case t of TaxPaid -> "paid" :: Text; TaxOptedOut -> "opted-out")

instance FromJSON Tax where
  parseJSON = Yaml.withText "Tax" $ \t -> case t of
    "paid" -> pure TaxPaid
    "opted-out" -> pure TaxOptedOut
    _ -> fail ("unknown tax setting: " ++ T.unpack t ++ " (paid or opted-out)")

instance ToJSON Runtime where
  toJSON (Runtime name artefacts package tests command) = object (["artefacts" .= artefacts, "name" .= name, "package" .= package, "tests" .= tests] ++ maybe [] (\c -> ["command" .= c]) command)

instance FromJSON Runtime where
  parseJSON = withObject "Runtime" $ \o -> Runtime <$> o .: "name" <*> (fromMaybe ".mut" <$> o .:? "artefacts") <*> (fromMaybe "." <$> o .:? "package") <*> (fromMaybe "test" <$> o .:? "tests") <*> o .:? "command"

instance ToJSON Disposition where
  toJSON = toJSON . dispositionText

instance FromJSON Disposition where
  parseJSON = Yaml.withText "Disposition" $ \t -> maybe (fail ("unknown disposition: " ++ T.unpack t)) pure (parseDisposition t)

instance FromJSON Config where
  parseJSON = withObject "Config" $ \o ->
    Config
      <$> o .:? "version"
      <*> (fromMaybe defaultRegistryFileName <$> o .:? "registry")
      <*> (fromMaybe defaultDecisionsFileName <$> o .:? "decisions")
      <*> (fromMaybe defaultVettingDirectory <$> o .:? "vetting")
      <*> (fromMaybe [] <$> o .:? "ignore")
      <*> (fromMaybe [] <$> o .:? "include")
      <*> (fromMaybe "." <$> o .:? "root")
      <*> (fromMaybe Map.empty <$> o .:? "languages")
      <*> (flip Map.union builtinKinds . fromMaybe Map.empty <$> o .:? "kinds")
      <*> (fromMaybe defaultExemptionsFileName <$> o .:? "exemptions")
      <*> (fromMaybe defaultRunsFileName <$> o .:? "runs")
      <*> o .:? "runtime"
      <*> o .:? "canon"
      <*> (fromMaybe defaultTaxes <$> o .:? "taxes")
      <*> (fromMaybe defaultReleases <$> o .:? "releases")
      <*> pure LedgerFanIn
      <*> (fromMaybe Map.empty <$> o .:? "parity")
      <*> pure []

