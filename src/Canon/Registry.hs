-- | The registry is the single canonical source for everything a comment cites, so a citation is a
-- key and nothing else.
module Canon.Registry
  ( ReferenceKind (..)
  , Reference (..)
  , Registry (..)
  , RegistryError (..)
  , emptyRegistry
  , lookupReference
  , readRegistryFile
  , readLegacyRegistryFile
  , parseRegistry
  , registryToValue
  , referenceToValue
  , legacyReference
  , migratedLedgerFile
  , ledgerFileMentions
  , renderRegistryError
  ) where

import Canon.Edn.Decode
import Canon.Edn.Value (Loc, Value (..))
import Canon.Ledger.Edn
import Canon.Model.Id (ReferenceKey, legacyCitations)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Yaml as Yaml

-- | The kinds of reference, including requirement and license, which checks treat specially.
data ReferenceKind = Article | Paper | Ticket | Requirement | Package | Discussion | License | Video | Code | Documentation
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A reference: kind, title, and locator.
data Reference = Reference
  { referenceKind :: ReferenceKind
  , referenceTitle :: Text
  , referenceLocator :: Text
  }
  deriving (Eq, Show)

-- | The registry keyed by reference key.
newtype Registry = Registry {registryEntries :: Map ReferenceKey Reference}
  deriving (Eq, Show)

-- | An unreadable registry is an error.
data RegistryError = RegistryUnreadable FilePath Text
  deriving (Eq, Show)

-- | The registry of a project without one.
emptyRegistry :: Registry
emptyRegistry = Registry Map.empty

-- | Finds a reference by key.
lookupReference :: ReferenceKey -> Registry -> Maybe Reference
lookupReference key = Map.lookup key . registryEntries

-- | Reads a registry file, which is EDN: a map whose keys are keywords, :ref/stardust-reference
-- for a source and :req/rust-support for a requirement, read from the lossless tree. A YAML
-- registry is an error that names the command that converts it. ref:dec/edn-ledgers
readRegistryFile :: FilePath -> IO (Either RegistryError Registry)
readRegistryFile path
  | isLegacyFile path = pure (Left (RegistryUnreadable path legacyMessage))
  | otherwise = do
      text <- TIO.readFile path
      pure (either (Left . RegistryUnreadable path) Right (parseRegistry text))

-- | Reads a YAML registry, as canon read it before 0.4.0, with its keys in the form they have now.
-- ref:dec/edn-ledgers
readLegacyRegistryFile :: FilePath -> IO (Either RegistryError Registry)
readLegacyRegistryFile path = do
  result <- Yaml.decodeFileEither path
  pure (either (Left . RegistryUnreadable path . T.pack . ("1:1: " ++) . Yaml.prettyPrintParseException) Right result)

-- | The registry a text of EDN holds, or the place and the reason it cannot be read.
parseRegistry :: Text -> Either Text Registry
parseRegistry text = Registry . Map.fromList <$> entriesOf keyAt decodeReference text

decodeReference :: Loc -> Either DecodeError Reference
decodeReference loc = do
  r <- record ["kind", "title", "locator"] loc
  kind <- required r "kind" decodeKind
  title <- required r "title" string
  locator <- required r "locator" string
  pure (Reference kind title locator)
  where
    decodeKind l = do
      word <- name l
      case [k | k <- [minBound .. maxBound], referenceKindText k == word] of
        (k : _) -> Right k
        [] -> failAt l ("unknown reference kind: " <> word <> "; the kinds are " <> T.intercalate ", " (map referenceKindText [minBound .. maxBound]))

-- | A reference as the EDN map of its record.
referenceToValue :: Reference -> Value
referenceToValue (Reference kind title locator) =
  EMap [(EKeyword "kind", EKeyword (referenceKindText kind)), (EKeyword "title", EStr title), (EKeyword "locator", EStr locator)]

-- | A reference as canon wrote it before 0.4.0: the ids its title and its locator cite in the old
-- form, so that a digest of it is the one a verdict was signed over.
-- ref:dec/edn-ledgers
legacyReference :: Reference -> Reference
legacyReference r = r {referenceTitle = legacyCitations (referenceTitle r), referenceLocator = legacyCitations (legacyLedgerFile (referenceLocator r))}

-- | A locator that points into a ledger with the file part written as EDN, canonical_decisions.edn#dec/x,
-- as it was written before the ledger was migrated: canonical_decisions.yaml#dec/x. Only a file
-- part followed by the id of a ledger entry is a ledger's, so another EDN file a locator names is
-- left alone. ref:dec/edn-ledgers
legacyLedgerFile :: Text -> Text
legacyLedgerFile = swapLedgerFile ".edn#" ".yaml#"

-- | A locator that points into a ledger with the file part written as YAML, as the file part of it
-- after migration: canonical_decisions.yaml#dec/x is canonical_decisions.edn#dec/x. Applying it
-- twice changes nothing. ref:dec/edn-ledgers
migratedLedgerFile :: Text -> Text
migratedLedgerFile = swapLedgerFile ".yaml#" ".edn#"

-- | How many locators in a text name a YAML ledger with the id of an entry, which
-- migratedLedgerFile would change.
ledgerFileMentions :: Text -> Int
ledgerFileMentions text = sum [T.count (".yaml#" <> p) text | p <- ledgerEntryPrefixes]

ledgerEntryPrefixes :: [Text]
ledgerEntryPrefixes = ["dec/", "req/", "DEC-", "REQ-"]

swapLedgerFile :: Text -> Text -> Text -> Text
swapLedgerFile from to text = foldl (\t p -> T.replace (from <> p) (to <> p) t) text ledgerEntryPrefixes


-- | A registry as the EDN map of its entries, in key order.
registryToValue :: Registry -> Value
registryToValue (Registry entries) = EMap [(keyValue k, referenceToValue r) | (k, r) <- Map.toList entries]

-- | Renders a registry error.
renderRegistryError :: RegistryError -> Text
renderRegistryError (RegistryUnreadable path message) = T.concat [T.pack path, ":", message]

referenceKindText :: ReferenceKind -> Text
referenceKindText k = case k of
  Article -> "article"
  Paper -> "paper"
  Ticket -> "ticket"
  Requirement -> "requirement"
  Package -> "package"
  Discussion -> "discussion"
  License -> "license"
  Video -> "video"
  Code -> "code"
  Documentation -> "documentation"

instance ToJSON ReferenceKind where
  toJSON = toJSON . referenceKindText

instance FromJSON ReferenceKind where
  parseJSON = withText "ReferenceKind" $ \t ->
    case [k | k <- [minBound .. maxBound], referenceKindText k == t] of
      (k : _) -> pure k
      [] -> fail ("unknown reference kind: " ++ T.unpack t)

instance ToJSON Reference where
  toJSON (Reference kind title locator) = object ["kind" .= kind, "locator" .= locator, "title" .= title]

instance FromJSON Reference where
  parseJSON = withObject "Reference" $ \o -> Reference <$> o .: "kind" <*> o .: "title" <*> o .: "locator"

instance ToJSON Registry where
  toJSON = toJSON . registryEntries

instance FromJSON Registry where
  parseJSON v = Registry <$> parseJSON v
