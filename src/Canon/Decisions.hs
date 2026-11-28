-- | The decision ledger keeps every decision, open or closed, with a version by which an open one
-- must be revisited, so the list of open decisions cannot go stale. ref:dec/decision-ledger
module Canon.Decisions
  ( DecisionStatus (..)
  , DecisionEntry (..)
  , Ledger (..)
  , LedgerError (..)
  , emptyLedger
  , lookupDecision
  , readLedgerFile
  , readLegacyLedgerFile
  , parseLedger
  , ledgerToValue
  , entryToValue
  , legacyDecision
  , renderLedgerError
  , defaultLedgerFileName
  , statusText
  ) where

import Canon.Edn.Decode
import Canon.Edn.Value (Loc (..), Value (..))
import Canon.Ledger.Edn
import Canon.Model.Id (ReferenceKey (..), UnitId, legacyCitations, legacyKey, parseUnitId, renderUnitId)
import Canon.Version (Version)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.:?), (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Yaml as Yaml

-- | Open, decided, or superseded: an entry moves forward and is never deleted.
data DecisionStatus = Open | Decided | Superseded
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One decision: its question, answer, versions, successor, references, and units.
data DecisionEntry = DecisionEntry
  { entryStatus :: DecisionStatus
  , entryQuestion :: Text
  , entryAnswer :: Maybe Text
  , entryOpened :: Version
  , entryRevisit :: Maybe Version
  , entryDecided :: Maybe Version
  , entryBy :: Maybe ReferenceKey
  , entryRefs :: [ReferenceKey]
  , entryUnits :: [UnitId]
  }
  deriving (Eq, Show)

-- | The ledger keyed like the registry, so a comment cites a decision with the same ref form.
newtype Ledger = Ledger {ledgerEntries :: Map ReferenceKey DecisionEntry}
  deriving (Eq, Show)

-- | An unreadable ledger is an error.
data LedgerError = LedgerUnreadable FilePath Text
  deriving (Eq, Show)

-- | The default ledger file name.
defaultLedgerFileName :: FilePath
defaultLedgerFileName = "canonical_decisions.edn"

-- | The ledger of a project without one.
emptyLedger :: Ledger
emptyLedger = Ledger Map.empty

-- | Finds a decision by key.
lookupDecision :: ReferenceKey -> Ledger -> Maybe DecisionEntry
lookupDecision key = Map.lookup key . ledgerEntries

-- | Reads a ledger file, which is EDN: a map whose keys are the keywords of the decisions, as
-- :dec/lossless-green-tree, read from the lossless tree, so a mistake is reported at its line and
-- column. A YAML ledger is an error that names the command that converts it.
-- ref:dec/edn-ledgers
readLedgerFile :: FilePath -> IO (Either LedgerError Ledger)
readLedgerFile path
  | isLegacyFile path = pure (Left (LedgerUnreadable path legacyMessage))
  | otherwise = do
      text <- TIO.readFile path
      pure (either (Left . LedgerUnreadable path) Right (parseLedger text))

-- | Reads a YAML ledger, as canon read it before 0.4.0, with its keys in the form they have now.
-- Only canon migrate and the reading of an earlier revision of a repository use it.
-- ref:dec/edn-ledgers
readLegacyLedgerFile :: FilePath -> IO (Either LedgerError Ledger)
readLegacyLedgerFile path = do
  result <- Yaml.decodeFileEither path
  pure (either (Left . LedgerUnreadable path . T.pack . ("1:1: " ++) . Yaml.prettyPrintParseException) Right result)

-- | The ledger a text of EDN holds, or the place and the reason it cannot be read.
parseLedger :: Text -> Either Text Ledger
parseLedger text = Ledger . Map.fromList <$> entriesOf keyAt decodeEntry text

-- | The keys of a decision's record, in the order they are written.
entryKeys :: [Text]
entryKeys = ["status", "by", "question", "answer", "opened", "revisit", "decided", "refs", "units"]

decodeEntry :: Loc -> Either DecodeError DecisionEntry
decodeEntry loc = do
  r <- record entryKeys loc
  status <- required r "status" decodeStatus
  question <- required r "question" string
  answer <- optional r "answer" string
  opened <- required r "opened" versionAt
  revisit <- optional r "revisit" versionAt
  decided <- optional r "decided" versionAt
  by <- optional r "by" keyAt
  refs <- maybe [] id <$> optional r "refs" (sequenceOf keyAt)
  units <- maybe [] id <$> optional r "units" (sequenceOf unitAt)
  case status of
    Open | revisit == Nothing -> failAt loc "an open decision needs a :revisit version"
    Decided | answer == Nothing -> failAt loc "a decided decision needs an :answer"
    Decided | decided == Nothing -> failAt loc "a decided decision needs the version it was :decided in"
    Superseded | by == Nothing -> failAt loc "a superseded decision needs the key that supersedes it, as :by"
    _ -> pure ()
  pure (DecisionEntry status question answer opened revisit decided by refs units)
  where
    decodeStatus l = do
      word <- name l
      case [s | s <- [minBound .. maxBound], statusText s == word] of
        (s : _) -> Right s
        [] -> failAt l ("unknown decision status: " <> word <> "; the statuses are open, decided and superseded")
    unitAt l = do
      text <- string l
      maybe (failAt l ("not a unit id: " <> text)) Right (parseUnitId text)

-- | A decision as the EDN map of its record: only the fields it has, in the fixed order.
entryToValue :: DecisionEntry -> Value
entryToValue e =
  EMap . concat $
    [ [(EKeyword "status", EKeyword (statusText (entryStatus e)))]
    , maybe [] (\k -> [(EKeyword "by", keyValue k)]) (entryBy e)
    , [(EKeyword "question", EStr (entryQuestion e))]
    , maybe [] (\a -> [(EKeyword "answer", EStr a)]) (entryAnswer e)
    , [(EKeyword "opened", versionValue (entryOpened e))]
    , maybe [] (\v -> [(EKeyword "revisit", versionValue v)]) (entryRevisit e)
    , maybe [] (\v -> [(EKeyword "decided", versionValue v)]) (entryDecided e)
    , [(EKeyword "refs", EVector (map keyValue (entryRefs e))) | not (null (entryRefs e))]
    , [(EKeyword "units", EVector (map (EStr . renderUnitId) (entryUnits e))) | not (null (entryUnits e))]
    ]

-- | A decision as canon wrote it before 0.4.0: its ids in the old form, DEC-x for dec/x, in its
-- keys and wherever its prose cites them. It is what a digest is taken of, so that a verdict signed
-- then still applies, and what a migration compares to be sure it changed no more than the ids.
-- ref:dec/edn-ledgers
legacyDecision :: DecisionEntry -> DecisionEntry
legacyDecision e =
  e
    { entryQuestion = legacyCitations (entryQuestion e)
    , entryAnswer = legacyCitations <$> entryAnswer e
    , entryBy = legacyRef <$> entryBy e
    , entryRefs = map legacyRef (entryRefs e)
    }
  where
    legacyRef (ReferenceKey k) = ReferenceKey (legacyKey k)

-- | A ledger as the EDN map of its entries, in key order.
ledgerToValue :: Ledger -> Value
ledgerToValue (Ledger entries) = EMap [(keyValue k, entryToValue e) | (k, e) <- Map.toList entries]

-- | Renders a ledger error with its path.
renderLedgerError :: LedgerError -> Text
renderLedgerError (LedgerUnreadable path message) = T.concat [T.pack path, ":", message]

-- | The text of a status as it appears in the file.
statusText :: DecisionStatus -> Text
statusText s = case s of
  Open -> "open"
  Decided -> "decided"
  Superseded -> "superseded"

instance ToJSON DecisionStatus where
  toJSON = toJSON . statusText

instance FromJSON DecisionStatus where
  parseJSON = withText "DecisionStatus" $ \t -> case [s | s <- [minBound .. maxBound], statusText s == t] of
    (s : _) -> pure s
    [] -> fail ("unknown decision status: " ++ T.unpack t)

instance ToJSON DecisionEntry where
  toJSON e =
    object
      [ "answer" .= entryAnswer e
      , "by" .= entryBy e
      , "decided" .= entryDecided e
      , "opened" .= entryOpened e
      , "question" .= entryQuestion e
      , "refs" .= entryRefs e
      , "revisit" .= entryRevisit e
      , "status" .= entryStatus e
      , "units" .= entryUnits e
      ]

instance FromJSON DecisionEntry where
  parseJSON = withObject "DecisionEntry" $ \o -> do
    status <- o .: "status"
    question <- o .: "question"
    answer <- o .:? "answer"
    opened <- o .: "opened"
    revisit <- o .:? "revisit"
    decided <- o .:? "decided"
    by <- o .:? "by"
    refs <- fromMaybe [] <$> o .:? "refs"
    units <- fromMaybe [] <$> o .:? "units"
    case status of
      Open | revisit == Nothing -> fail "an open decision needs a revisit version"
      Decided | answer == Nothing -> fail "a decided decision needs an answer"
      Decided | decided == Nothing -> fail "a decided decision needs the version it was decided in"
      Superseded | by == Nothing -> fail "a superseded decision needs the key that supersedes it"
      _ -> pure ()
    pure (DecisionEntry status question answer opened revisit decided by refs units)

instance ToJSON Ledger where
  toJSON = toJSON . ledgerEntries

instance FromJSON Ledger where
  parseJSON v = Ledger <$> parseJSON v
