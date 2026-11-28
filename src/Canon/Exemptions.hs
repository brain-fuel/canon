-- | A project just adopted owes more than anyone can pay at once, so a subject can be declared
-- not owed until a version, with a reason, in a file signed like every other ledger; the debt is
-- still raised and counted, only not yet due. ref:dec/exemptions
module Canon.Exemptions
  ( Exemption (..)
  , Exemptions (..)
  , ExemptionsError (..)
  , emptyExemptions
  , readExemptionsFile
  , readLegacyExemptionsFile
  , parseExemptions
  , exemptionsToValue
  , exemptionToValue
  , renderExemptionsError
  , exemptionFor
  , exemptionFindings
  , revisitLines
  ) where

import Canon.Edn.Decode
import Canon.Edn.Value (Loc (..), Value (..))
import Canon.Ignore (isIgnored, parseIgnorePattern)
import Canon.Ledger.Edn
import Canon.Model.Finding (Finding (..))
import Canon.Version (Version, parseVersion, renderVersion)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.!=), (.=))
import Data.Char (isSpace)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Yaml as Yaml

-- | What an exemption covers: the kinds it applies to, none meaning all, why, and the version
-- by which it must be revisited, after which the check fails as an open decision does.
-- ref:dec/exemptions
data Exemption = Exemption
  { exemptionKinds :: [Text]
  , exemptionReason :: Text
  , exemptionRevisit :: Version
  }
  deriving (Eq, Show)

-- | The exemptions file, keyed by subject: a path pattern in gitignore form, or a ledger,
-- registry, or vetting key written in full. ref:dec/exemptions
newtype Exemptions = Exemptions {exemptionEntries :: Map Text Exemption}
  deriving (Eq, Show)

-- | An unreadable exemptions file is an error.
data ExemptionsError = ExemptionsUnreadable FilePath Text
  deriving (Eq, Show)

-- | No exemptions.
emptyExemptions :: Exemptions
emptyExemptions = Exemptions Map.empty

-- | Reads the exemptions file, which is EDN: a map keyed by subject, each subject a string, read
-- from the lossless tree. A YAML file is an error that names the command that converts it.
-- ref:dec/edn-ledgers
readExemptionsFile :: FilePath -> IO (Either ExemptionsError Exemptions)
readExemptionsFile path
  | isLegacyFile path = pure (Left (ExemptionsUnreadable path legacyMessage))
  | otherwise = do
      text <- TIO.readFile path
      pure (either (Left . ExemptionsUnreadable path) Right (parseExemptions text))

-- | Reads a YAML exemptions file, as canon read it before 0.4.0. ref:dec/edn-ledgers
readLegacyExemptionsFile :: FilePath -> IO (Either ExemptionsError Exemptions)
readLegacyExemptionsFile path = do
  result <- Yaml.decodeFileEither path
  pure (either (Left . ExemptionsUnreadable path . T.pack . ("1:1: " ++) . Yaml.prettyPrintParseException) Right result)

-- | The exemptions a text of EDN holds, or the place and the reason it cannot be read.
parseExemptions :: Text -> Either Text Exemptions
parseExemptions text = Exemptions . Map.fromList <$> entriesOf string decodeExemption text

decodeExemption :: Loc -> Either DecodeError Exemption
decodeExemption loc = do
  r <- record ["kinds", "reason", "revisit"] loc
  kinds <- maybe [] id <$> optional r "kinds" (sequenceOf wordAt)
  reason <- required r "reason" string
  revisit <- required r "revisit" versionAt
  pure (Exemption kinds reason revisit)

-- | An exemption as the EDN map of its record.
exemptionToValue :: Exemption -> Value
exemptionToValue (Exemption kinds reason revisit) =
  EMap ([(EKeyword "kinds", EVector (map wordValue kinds)) | not (null kinds)] ++ [(EKeyword "reason", EStr reason), (EKeyword "revisit", versionValue revisit)])

-- | The exemptions as the EDN map of its entries, in subject order.
exemptionsToValue :: Exemptions -> Value
exemptionsToValue (Exemptions entries) = EMap [(EStr subject, exemptionToValue e) | (subject, e) <- Map.toList entries]

-- | Renders an exemptions error.
renderExemptionsError :: ExemptionsError -> Text
renderExemptionsError (ExemptionsUnreadable path message) = T.concat [T.pack path, ":", message]

-- | The exemption covering a subject for a kind, if any: a path is matched by pattern, a key by
-- equality, and the kind must be among the exemption's kinds when it names any.
-- ref:dec/exemptions
exemptionFor :: Exemptions -> Text -> Text -> Maybe (Text, Exemption)
exemptionFor (Exemptions entries) subject kind =
  case [(pat, e) | (pat, e) <- Map.toList entries, covers pat e] of
    (hit : _) -> Just hit
    [] -> Nothing
  where
    covers pat e = (pat == subject || matchesPath pat) && (null (exemptionKinds e) || kind `elem` exemptionKinds e)
    matchesPath pat = case parseIgnorePattern pat of
      Just p -> isIgnored [p] False (filter (not . T.null) (T.splitOn "/" subject))
      Nothing -> False

-- | An exemption at or past its revisit version fails the check, so the debt comes due on the
-- version that was named for it. ref:dec/exemptions
exemptionFindings :: Maybe Text -> Exemptions -> [Finding]
exemptionFindings version (Exemptions entries) = case version >>= parseVersion of
  Nothing -> []
  Just now -> [ExemptionExpired pat (renderVersion (exemptionRevisit e)) (renderVersion now) | (pat, e) <- Map.toList entries, exemptionRevisit e <= now]

-- | The line of each entry's revisit, which is what blame is asked about to name who exempted.
-- ref:dec/exemptions
revisitLines :: Text -> Map Text Int
revisitLines source = case parseEntries source of
  Left _ -> Map.empty
  Right entries -> Map.fromList [(subject, locLine at) | (k, v) <- entries, Right subject <- [string k], Right r <- [record ["kinds", "reason", "revisit"] v], Just at <- [fieldLoc r "revisit"]]

instance ToJSON Exemption where
  toJSON (Exemption kinds reason revisit) = object ["kinds" .= kinds, "reason" .= reason, "revisit" .= renderVersion revisit]

instance FromJSON Exemption where
  parseJSON = withObject "Exemption" $ \o -> do
    kinds <- o .:? "kinds" .!= []
    reason <- o .: "reason"
    revisitText <- o .: "revisit"
    revisit <- maybe (fail ("not a version: " ++ T.unpack revisitText)) pure (parseVersion revisitText)
    pure (Exemption kinds reason revisit)

instance ToJSON Exemptions where
  toJSON = toJSON . exemptionEntries

instance FromJSON Exemptions where
  parseJSON v = Exemptions <$> parseJSON v
