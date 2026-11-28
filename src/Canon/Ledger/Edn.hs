-- | What the ledgers share in reading and writing EDN: the decisions, the registry, the exemptions
-- and the verdicts are each one map of entries, read from the located values of the lossless EDN
-- tree, with every mistake reported at the line and column of the value at fault, and written by
-- canon's printer. A ledger of before canon 0.4.0 is YAML, which only canon migrate and the
-- reading of an earlier revision still read. ref:dec/edn-ledgers
module Canon.Ledger.Edn
  ( entriesOf
  , parseEntries
  , unreadable
  , legacyMessage
  , isLegacyFile
  , keyAt
  , keyValue
  , versionAt
  , versionValue
  , wordAt
  , wordValue
  , LedgerCitation (..)
  , ledgerCitations
  , ledgerExtension
  , legacyExtension
  ) where

import Canon.Edn.Decode
import Canon.CanonicalComment (referenceTokens)
import Canon.Edn.Value (Loc (..), Problem (..), Shape (..), Value (..), readEdnLocated)
import Canon.Model.Id (ReferenceKey (..), keywordReferenceKey, referenceKeyword)
import Canon.Version (Version, parseVersion, renderVersion)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeExtension)

-- | The extension of a ledger, and of the YAML ledgers of before canon 0.4.0.
ledgerExtension, legacyExtension :: String
ledgerExtension = ".edn"
legacyExtension = ".yaml"

-- | Whether a path is a ledger of before canon 0.4.0.
isLegacyFile :: FilePath -> Bool
isLegacyFile path = takeExtension path `elem` [".yaml", ".yml"]

-- | What an unreadable ledger says: a line and a column, then the reason, which a renderer puts
-- after the path.
unreadable :: DecodeError -> Text
unreadable (DecodeError line column message) = T.concat [T.pack (show line), ":", T.pack (show column), ": ", message]

-- | What a working tree that holds a YAML ledger is told.
legacyMessage :: Text
legacyMessage = "1:1: this ledger is YAML, which canon 0.4.0 no longer reads. Run `canon migrate --ledgers` in the project's directory to convert it"

-- | The text of a ledger as the entries of its one map, in the order written: each key and each
-- value with where it is. A text with no value is no entries.
parseEntries :: Text -> Either Text [(Loc, Loc)]
parseEntries text = case readEdnLocated text of
  Left (Problem line column message) -> Left (unreadable (DecodeError line column message))
  Right [] -> Right []
  Right [loc] -> case locShape loc of
    LMap entries -> Right entries
    _ -> Left (unreadable (DecodeError (locLine loc) (locColumn loc) ("expected a map of entries, found " <> describe loc)))
  Right (_ : second : _) -> Left (unreadable (DecodeError (locLine second) (locColumn second) "a ledger is one map, but another value follows it"))

-- | The entries of a ledger text, each key and value decoded, the first mistake reported.
entriesOf :: (Loc -> Either DecodeError k) -> (Loc -> Either DecodeError a) -> Text -> Either Text [(k, a)]
entriesOf decodeKey decodeValue text = do
  entries <- parseEntries text
  either (Left . unreadable) Right (mapM (\(k, v) -> (,) <$> decodeKey k <*> decodeValue v) entries)

-- | A key written as a namespaced keyword: :dec/x, or :ref/x for a key with no prefix.
keyAt :: Loc -> Either DecodeError ReferenceKey
keyAt loc = case locShape loc of
  LAtom (EKeyword k) -> case keywordReferenceKey k of
    Just key -> Right key
    Nothing -> failAt loc ("expected a keyword with a namespace, as :dec/name or :ref/name, found :" <> k)
  _ -> failAt loc ("expected a keyword with a namespace, as :dec/name or :ref/name, found " <> describe loc)

-- | The keyword of a key.
keyValue :: ReferenceKey -> Value
keyValue = EKeyword . referenceKeyword

-- | A version, written as a string.
versionAt :: Loc -> Either DecodeError Version
versionAt loc = do
  text <- string loc
  maybe (failAt loc ("not a version: " <> text)) Right (parseVersion text)

-- | A version as a string.
versionValue :: Version -> Value
versionValue = EStr . renderVersion

-- | A word, written as a keyword or as a string, as a verdict or a kind of material is.
wordAt :: Loc -> Either DecodeError Text
wordAt = name

-- | A word as a keyword when it can be one, and as a string otherwise.
wordValue :: Text -> Value
wordValue w
  | not (T.null w) && T.all (\c -> c `elem` ("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_" :: String)) w && not (T.head w `elem` ("0123456789-" :: String)) = EKeyword w
  | otherwise = EStr w

-- | A citation in the prose of a ledger: the key a string value of the ledger cites after ref:,
-- and the line, the column and the length of what was written, which are those of the citation in
-- the file.
data LedgerCitation = LedgerCitation
  { citationLine :: Int
  , citationColumn :: Int
  , citationWidth :: Int
  , citationKey :: ReferenceKey
  }
  deriving (Eq, Show)

-- | The citations in every string value of a ledger text, in the order written: an answer, a
-- question, a reason, any string of an entry, at any depth, with the line and column of each in
-- the file. A string is a literal that may span lines, so a citation on a later line has the column
-- the line gives it; one after an escaped quote or backslash on its line is placed after the
-- escape, as written. Keys that are keywords are not prose and are not read. ref:dec/edn-ledgers
ledgerCitations :: Text -> Either Text [LedgerCitation]
ledgerCitations text = do
  top <- case readEdnLocated text of
    Left (Problem line column message) -> Left (unreadable (DecodeError line column message))
    Right values -> Right values
  pure (concatMap (citationsIn False) top)
  where
    citationsIn isKey loc = case locShape loc of
      LAtom (EStr s) | not isKey -> inString loc s
      LAtom _ -> []
      LList vs -> concatMap (citationsIn False) vs
      LVector vs -> concatMap (citationsIn False) vs
      LSet vs -> concatMap (citationsIn False) vs
      LMap entries -> concat [citationsIn True k ++ citationsIn False v | (k, v) <- entries]
      LTagged _ v -> citationsIn False v
    inString loc s =
      [ LedgerCitation line column (T.length token) key
      | (offset, token) <- tokensWith s
      , key <- take 1 (referenceTokens token)
      , let before = T.take offset s
            newlines = T.count "\n" before
            lineText = snd (T.breakOnEnd "\n" before)
            escapes = T.length (T.filter (`elem` ("\"\\" :: String)) lineText)
            line = locLine loc + newlines
            column = if newlines == 0 then locColumn loc + 1 + T.length lineText + escapes else 1 + T.length lineText + escapes
      ]
    -- Each token that begins with ref: at a word start, with where it starts in the string.
    tokensWith s = go 0 s
      where
        go _ t | T.null t = []
        go base t =
          let (spaces, rest) = T.span isSpaceChar t
              start = base + T.length spaces
              (word, after) = T.break isSpaceChar rest
           in [(start, word) | "ref:" `T.isPrefixOf` word] ++ go (start + T.length word) after
    isSpaceChar c = c `elem` (" \t\n\r" :: String)
