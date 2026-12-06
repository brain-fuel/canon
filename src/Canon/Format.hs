{-# LANGUAGE OverloadedStrings #-}
-- | The canonical form of a file `canon fmt` writes and `canon check` enforces for an adopted
-- family: the order of the siblings a fidelity table declares reorderable. A source family is in
-- the newspaper order of the repository IR (section 5); a ledger is in the order of its ledger
-- order, most cited first or open first and then newest decided; canon.edn is in key order. The
-- layout of a file is the generator's or the author's, and fmt moves units and nothing else.
-- ref:dec/fmt-reorder ref:dec/ledger-order
module Canon.Format
  ( Form (..)
  , Family (..)
  , Recency (..)
  , citationCounts
  , recencyOf
  , ledgerRanker
  , formatLedger
  , formatSource
  , ledgerSets
  , commentMarks
  ) where

import Canon.Antlr4.Interpret (Interpreter)
import Canon.Config (LedgerOrder (..), configKeyOrder)
import Canon.Decisions (DecisionEntry (..), DecisionStatus (..), Ledger (..))
import Canon.Edn.Grammar (ednInterpreter, ednProfile)
import Canon.Extract.Grammar (Extraction (..))
import Canon.Fidelity.Types (At (..), Items (..), Reorderable (..), bareReorderable, plainStep)
import Canon.IR.Build (Built (..))
import Canon.IR.Load (greenAndUnits)
import Canon.Model (Answer (..), Decision (..), Model (..), Why (..))
import Canon.Model.Id (ReferenceKey (..))
import Canon.Profile (CommentSyntax (..), Profile (..))
import Canon.Reorder
import Canon.Version (Version)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T

-- | What a file is to its canonical form: already in it, in another order (with the text in the
-- canonical one), not read because it does not parse, not handled by fmt for a reason it states, or
-- refused because writing it was doubtful. ref:dec/fmt-reorder
data Form
  = FormCanonical
  | FormReordered Text
  | FormUnparsed
  | FormUnsupported Text
  | FormRefused Text
  deriving (Eq, Show)

instance ToJSON Form where
  toJSON f = case f of
    FormCanonical -> object ["form" .= ("canonical" :: Text)]
    FormReordered t -> object ["form" .= ("reordered" :: Text), "text" .= t]
    FormUnparsed -> object ["form" .= ("unparsed" :: Text)]
    FormUnsupported m -> object ["form" .= ("unsupported" :: Text), "message" .= m]
    FormRefused m -> object ["form" .= ("refused" :: Text), "message" .= m]

instance FromJSON Form where
  parseJSON = withObject "Form" $ \o -> do
    kind <- o .: "form"
    case (kind :: Text) of
      "canonical" -> pure FormCanonical
      "reordered" -> FormReordered <$> o .: "text"
      "unparsed" -> pure FormUnparsed
      "unsupported" -> FormUnsupported <$> o .: "message"
      "refused" -> FormRefused <$> o .: "message"
      _ -> fail "form"

-- | The families whose files have a canonical form of canon's own: the ledgers canon writes, and
-- canon.edn. A source language is adopted by name and has the newspaper order.
data Family
  = FamilyDecisions
  | FamilyRegistry
  | FamilyExemptions
  | FamilyConfig
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What a decision says of how recent it is.
data Recency = Recency
  { recencyOpen :: Bool
  , recencyRevisit :: Maybe Version
  , recencyDecided :: Maybe Version
  }
  deriving (Eq, Show)

-- | How recent each decision of a ledger is, by the text of its key.
recencyOf :: Ledger -> Map Text Recency
recencyOf ledger = Map.fromList [(k, Recency (entryStatus e == Open) (entryRevisit e) (entryDecided e)) | (ReferenceKey k, e) <- Map.toList (ledgerEntries ledger)]

-- | How often each key is cited by the comments of the project's files, as canon counts citations:
-- once for each key in a Why, in every file but the project's own ledgers, whose prose is not counted.
citationCounts :: [(FilePath, Either Text Extraction)] -> Map Text Int
citationCounts extracted = Map.fromListWith (+) [(k, 1) | (_, Right e) <- extracted, d <- modelDecisions (extractionModel e), ReferenceKey k <- whyReferences (answerValue (decisionWhy d))]

-- | The ranker of a ledger file. Most cited first and then by key is the default order of a ledger
-- that records things a reader looks up, so the entries a project leans on come first; the recency
-- order puts what is open first, by the version it must be revisited by, and then the decisions by the
-- version they were decided in, newest first. A ledger entry that carries no such data, as a registry
-- reference or an exemption has not, is placed by its key. The key breaks every tie.
ledgerRanker :: LedgerOrder -> Map Text Int -> Map Text Recency -> Ranker
ledgerRanker order counts recency items = map snd (sortOn fst (zip (map key items) [0 :: Int ..]))
  where
    key i = case order of
      LedgerFanIn -> (0 :: Int, (False, Nothing), Down (Map.findWithDefault 0 (keyOf i) counts), Down Nothing, keyOf i)
      LedgerRecency -> case Map.lookup (keyOf i) recency of
        Just r | recencyOpen r -> (0, (isNothing (recencyRevisit r), recencyRevisit r), Down 0, Down Nothing, keyOf i)
        Just r -> (1, (False, Nothing), Down 0, Down (recencyDecided r), keyOf i)
        Nothing -> (2, (False, Nothing), Down 0, Down Nothing, keyOf i)
    keyOf i = if T.null (itemName i) then unquote (itemFirst i) else itemName i
    unquote t = fromMaybe t (T.stripPrefix "\"" t >>= T.stripSuffix "\"")

-- | The one set a ledger or canon.edn has: the entries of the map at the top of the file.
ledgerSets :: [Reorderable]
ledgerSets = [(bareReorderable "topMap") {reorderableItems = Movable [[plainStep (At "topEntry" 0 0)]]}]

-- | A ledger file's text in the canonical form of its family, or why that cannot be written.
formatLedger :: Family -> LedgerOrder -> Map Text Int -> Map Text Recency -> Text -> Either Text Text
formatLedger family order counts recency = reorderWith (Style False False) (Nothing, Nothing) ledgerSets ranker parse
  where
    ranker = case family of
      FamilyConfig -> \items -> map snd (sortOn fst [(configRank (keyOf i), n) | (n, i) <- zip [0 :: Int ..] items])
      FamilyExemptions -> ledgerRanker LedgerFanIn Map.empty Map.empty
      _ -> ledgerRanker order counts recency
    keyOf i = if T.null (itemName i) then itemFirst i else itemName i
    parse source = do
      interpreter <- ednInterpreter
      (built, _, errors) <- greenAndUnits interpreter "edn" ednProfile "<edn>" "<edn>" source
      pure (builtGreen built, errors)

-- A key of canon.edn by its place in the schema; a key the schema does not know goes after them, by key.
configRank :: Text -> (Int, Text)
configRank k = (length (takeWhile (/= k) configKeyOrder), k)

-- | The text of a source file in newspaper order for the sets its table declares.
formatSource :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> [Reorderable] -> Text -> Either Text Text
formatSource interpreter lang profile idPath path sets = reorderWith (Style True (lang `elem` ["go", "golang"])) (commentMarks lang profile) sets newspaperRanker parse
  where
    parse source = do
      (built, _, errors) <- greenAndUnits interpreter lang profile idPath path source
      pure (builtGreen built, errors)

-- | How a language marks a comment, which the reorder engine reads to tell a blank line inside a block
-- comment from one between units. A profile's own comment syntax wins; a profile of a dialect declares
-- none, since its comments are the grammar's, so canon's table for the grammars it ships stands in.
commentMarks :: Text -> Profile -> Marks
commentMarks lang profile = case (commentLine syntax, (,) <$> commentBlockOpen syntax <*> commentBlockClose syntax) of
  (Nothing, Nothing) -> fromMaybe (Nothing, Nothing) (lookup lang builtinMarks)
  declared -> declared
  where
    syntax = profileComments profile

builtinMarks :: [(Text, Marks)]
builtinMarks =
  [ (l, (Just "//", Just ("/*", "*/"))) | l <- ["java", "kotlin", "scala", "groovy", "csharp", "fsharp", "swift", "rust", "go", "golang", "javascript", "typescript", "tsx", "jsx", "hcl", "gleam", "antlr4"] ]
    ++ [ ("haskell", (Just "--", Just ("{-", "-}")))
       , ("erlang", (Just "%", Nothing))
       , ("prolog", (Just "%", Just ("/*", "*/")))
       , ("elixir", (Just "#", Nothing))
       , ("python", (Just "#", Nothing))
       , ("clojure", (Just ";", Nothing))
       , ("yaml", (Just "#", Nothing))
       , ("make", (Just "#", Nothing))
       , ("edn", (Just ";", Nothing))
       ]
