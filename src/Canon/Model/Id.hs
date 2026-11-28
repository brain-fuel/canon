-- | Ids are path-based and never index-based, so they survive reordering and reformatting.
module Canon.Model.Id
  ( UnitId (..)
  , DecisionId (..)
  , ReferenceKey (..)
  , VettingKey (..)
  , renderVettingKey
  , parseVettingKey
  , renderUnitId
  , parseUnitId
  , decisionIdFor
  , renderDecisionId
  , parseDecisionId
  , isKindWord
  , isIdSegment
  , pathIdSegments
  , isReferenceKey
  , ledgerPrefixes
  , normalizeKey
  , legacyKey
  , legacyCitations
  , referenceKeyword
  , keywordReferenceKey
  ) where

import Data.Aeson
  ( FromJSON (..)
  , FromJSONKey (..)
  , FromJSONKeyFunction (..)
  , ToJSON (..)
  , ToJSONKey (..)
  , withText
  )
import Data.Aeson.Types (toJSONKeyText)
import Data.Char (isAlphaNum, isAscii, isAsciiLower, isDigit, isSpace)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import Numeric (showHex)
import System.FilePath (splitDirectories)

-- | A unit id: language, file path segments, then kind and name at each nesting level.
newtype UnitId = UnitId {unitIdSegments :: NonEmpty Text}
  deriving (Eq, Ord, Show)

-- | A decision id is its unit id with a prefix.
newtype DecisionId = DecisionId {decisionIdUnit :: UnitId}
  deriving (Eq, Ord, Show)

-- | A registry or ledger key.
newtype ReferenceKey = ReferenceKey {referenceKeyText :: Text}
  deriving (Eq, Ord, Show)

-- | Renders an id with slashes.
renderUnitId :: UnitId -> Text
renderUnitId (UnitId segments) = T.intercalate "/" (NonEmpty.toList segments)

-- | Parses an id, rejecting bad segments.
parseUnitId :: Text -> Maybe UnitId
parseUnitId t =
  let segments = T.splitOn "/" t
   in if all isIdSegment segments then UnitId <$> NonEmpty.nonEmpty segments else Nothing

-- | A segment is non-empty and holds no slash or space, so operators like a parenthesised plus are
-- valid names.
isIdSegment :: Text -> Bool
isIdSegment s = not (T.null s) && not (T.any (\c -> c == '/' || isSpace c) s)

-- | The id segments of a file path, one per directory and the file name, the path's own "."
-- dropped. A segment holds no whitespace, so each whitespace character of a name, as in a Swift
-- package's "Parsable Types" directory, is percent-encoded as its UTF-8 bytes, %20 for a space; no
-- other character is touched, so the id of a path without whitespace is the path itself, as it
-- always was. ref:dec/path-id-segments
pathIdSegments :: FilePath -> [Text]
pathIdSegments path = [encode (T.pack d) | d <- splitDirectories path, d /= "."]
  where
    encode = T.concatMap (\c -> if isSpace c then percent c else T.singleton c)
    percent c = T.concat ["%" <> hex b | b <- BS.unpack (TE.encodeUtf8 (T.singleton c))]
    hex b = T.toUpper (T.pack (if b < 16 then '0' : showHex b "" else showHex b ""))

-- | The decision id of a unit.
decisionIdFor :: UnitId -> DecisionId
decisionIdFor = DecisionId

decisionPrefix :: Text
decisionPrefix = "decision/"

-- | Renders a decision id.
renderDecisionId :: DecisionId -> Text
renderDecisionId (DecisionId unit) = decisionPrefix <> renderUnitId unit

-- | Parses a decision id.
parseDecisionId :: Text -> Maybe DecisionId
parseDecisionId t = T.stripPrefix decisionPrefix t >>= fmap DecisionId . parseUnitId

-- | A key is a name, or the namespace of a ledger entry and a name with one slash between them:
-- dec/lossless-green-tree. A name starts and ends alphanumerically, so sentence punctuation
-- after a citation is not part of it. ref:dec/edn-ledgers
isReferenceKey :: Text -> Bool
isReferenceKey t = case T.splitOn "/" t of
  [name] -> isName name
  [namespace, name] -> namespace `elem` map T.toLower ledgerPrefixes && isName name
  _ -> False
  where
    isName n = case (T.uncons n, T.unsnoc n) of
      (Just (first, _), Just (_, final)) -> isKeyEnd first && isKeyEnd final && T.all isKeyChar n
      _ -> False
    isKeyEnd c = isAscii c && isAlphaNum c
    isKeyChar c = isKeyEnd c || c == '.' || c == '_' || c == '-'

-- | The prefixes of the ledger entries canon names: a decision is DEC-x in the ledgers and
-- citations of before canon 0.4.0 and dec/x since, a requirement REQ-x and req/x. Any other key,
-- such as a license or a paper, has no prefix and is its own name. ref:dec/edn-ledgers
ledgerPrefixes :: [Text]
ledgerPrefixes = ["DEC", "REQ"]

-- | A key as canon 0.4.0 writes it, whichever form it was read in: DEC-x is dec/x, and the keys
-- that are already in the new form or have no prefix are unchanged. ref:dec/edn-ledgers
normalizeKey :: Text -> Text
normalizeKey key = case T.breakOn "-" key of
  (prefix, rest)
    | prefix `elem` ledgerPrefixes, Just name <- T.stripPrefix "-" rest, not (T.null name) -> T.toLower prefix <> "/" <> name
  _ -> key

-- | A key as canon wrote it before 0.4.0: dec/x is DEC-x. ref:dec/edn-ledgers
legacyKey :: Text -> Text
legacyKey key = case T.breakOn "/" key of
  (prefix, rest)
    | prefix `elem` map T.toLower ledgerPrefixes, Just name <- T.stripPrefix "/" rest, not (T.null name) -> T.toUpper prefix <> "-" <> name
  _ -> key

-- | A text with every id of the new form in the old one, dec/x as DEC-x wherever it stands, which
-- is the text a digest is taken of, so that a verdict signed before the ids were rewritten still
-- applies to the material it was signed for. A word is an id when it is not the end of a longer
-- name or path. ref:dec/edn-ledgers
legacyCitations :: Text -> Text
legacyCitations = go ""
  where
    go before t = case T.uncons t of
      Nothing -> T.empty
      Just (c, rest)
        | startsPrefix before, Just (key, after) <- keyAt t -> legacyKey key <> go (T.takeEnd 1 key) after
        | otherwise -> T.singleton c <> go (T.singleton c) rest
    startsPrefix before = case T.uncons before of
      Nothing -> True
      Just (c, _) -> not (isAscii c && isAlphaNum c || c `elem` ("._-/" :: String))
    keyAt t = case [p | p <- map T.toLower ledgerPrefixes, (p <> "/") `T.isPrefixOf` t] of
      (p : _) ->
        let name = T.takeWhile (\c -> isAscii c && isAlphaNum c || c `elem` ("._-" :: String)) (T.drop (T.length p + 1) t)
            trimmed = T.dropWhileEnd (not . (\c -> isAscii c && isAlphaNum c)) name
         in if T.null trimmed then Nothing else Just (p <> "/" <> trimmed, T.drop (T.length p + 1 + T.length trimmed) t)
      [] -> Nothing

-- | The keyword a key is written as in a ledger: dec/x stays dec/x, and a key without a namespace
-- is in the ref namespace, as the registry's are. ref:dec/edn-ledgers
referenceKeyword :: ReferenceKey -> Text
referenceKeyword (ReferenceKey key)
  | "/" `T.isInfixOf` key = key
  | otherwise = "ref/" <> key

-- | The key a ledger's keyword names, without the colon: the inverse of referenceKeyword. A
-- keyword whose name is not a key is not one. ref:dec/edn-ledgers
keywordReferenceKey :: Text -> Maybe ReferenceKey
keywordReferenceKey keyword
  | Just name <- T.stripPrefix "ref/" keyword = if isReferenceKey name && not ("/" `T.isInfixOf` name) then Just (ReferenceKey name) else Nothing
  | isReferenceKey keyword && "/" `T.isInfixOf` keyword = Just (ReferenceKey keyword)
  | otherwise = Nothing

instance ToJSON UnitId where
  toJSON = toJSON . renderUnitId

instance FromJSON UnitId where
  parseJSON = withText "UnitId" $ \t -> maybe (fail ("invalid unit id: " ++ T.unpack t)) pure (parseUnitId t)

instance ToJSON DecisionId where
  toJSON = toJSON . renderDecisionId

instance FromJSON DecisionId where
  parseJSON = withText "DecisionId" $ \t -> maybe (fail ("invalid decision id: " ++ T.unpack t)) pure (parseDecisionId t)

instance ToJSON ReferenceKey where
  toJSON = toJSON . referenceKeyText

instance FromJSON ReferenceKey where
  parseJSON = withText "ReferenceKey" parseKey

-- | What a verdict is about: a canonical comment, a ledger entry, a registry entry, or a row of
-- a kind another tool raises, such as a surviving mutant, so one vetting directory signs off
-- every kind of canonical material. ref:dec/human-sign-off ref:dec/vetting-kinds
data VettingKey
  = CommentKey DecisionId
  | LedgerKey ReferenceKey
  | RegistryKey ReferenceKey
  | KindKey Text Text
  | DocKey FilePath
  deriving (Eq, Ord, Show)

-- | Renders a vetting key; a comment key is its decision id, the others carry their kind as a
-- prefix.
renderVettingKey :: VettingKey -> Text
renderVettingKey k = case k of
  CommentKey d -> renderDecisionId d
  LedgerKey (ReferenceKey r) -> "ledger/" <> r
  RegistryKey (ReferenceKey r) -> "registry/" <> r
  KindKey kind i -> kind <> "/" <> i
  DocKey path -> "doc/" <> T.pack path

-- | Parses a vetting key by its prefix; a prefix canon does not own names a declared kind.
parseVettingKey :: Text -> Maybe VettingKey
parseVettingKey t
  | Just r <- T.stripPrefix "ledger/" t, isReferenceKey r = Just (LedgerKey (ReferenceKey (normalizeKey r)))
  | Just r <- T.stripPrefix "registry/" t, isReferenceKey r = Just (RegistryKey (ReferenceKey (normalizeKey r)))
  | Just d <- T.stripPrefix "doc/" t, not (T.null d), not (T.any isSpace d) = Just (DocKey (T.unpack d))
  | decisionPrefix `T.isPrefixOf` t = CommentKey <$> parseDecisionId t
  | (kind, rest) <- T.breakOn "/" t, isKindWord kind, Just i <- T.stripPrefix "/" rest, not (T.null i), not (T.any isSpace i) = Just (KindKey kind i)
  | otherwise = Nothing

-- | A kind is named like a verdict word, and never by one of canon's own prefixes.
-- ref:dec/vetting-kinds
isKindWord :: Text -> Bool
isKindWord k = not (T.null k) && T.all (\c -> isAsciiLower c || isDigit c || c == '-') k && k `notElem` ["decision", "ledger", "registry", "doc"]

instance ToJSON VettingKey where
  toJSON = toJSON . renderVettingKey

instance FromJSON VettingKey where
  parseJSON = withText "VettingKey" $ \t -> maybe (fail ("invalid vetting key: " ++ T.unpack t)) pure (parseVettingKey t)

instance ToJSONKey VettingKey where
  toJSONKey = toJSONKeyText renderVettingKey

instance FromJSONKey VettingKey where
  fromJSONKey = FromJSONKeyTextParser (\t -> maybe (fail ("invalid vetting key: " ++ T.unpack t)) pure (parseVettingKey t))

instance ToJSONKey DecisionId where
  toJSONKey = toJSONKeyText renderDecisionId

instance FromJSONKey DecisionId where
  fromJSONKey = FromJSONKeyTextParser (\t -> maybe (fail ("invalid decision id: " ++ T.unpack t)) pure (parseDecisionId t))

instance ToJSONKey ReferenceKey where
  toJSONKey = toJSONKeyText referenceKeyText

instance FromJSONKey ReferenceKey where
  fromJSONKey = FromJSONKeyTextParser parseKey

parseKey :: MonadFail m => Text -> m ReferenceKey
parseKey t
  | isReferenceKey t = pure (ReferenceKey (normalizeKey t))
  | otherwise = fail ("invalid reference key: " ++ T.unpack t)
