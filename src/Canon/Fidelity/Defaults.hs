-- | The fidelity tables canon ships, one for each grammar it ships and one for a file no grammar
-- reads, held as data in @defaults/fidelity.edn@ and embedded when canon is built, so a table is
-- found without a project or a file beside the binary. A project's own table, in canon.edn beside its
-- language profile, is merged over the default of the grammar the profile names. ref:dec/fidelity-tables
module Canon.Fidelity.Defaults
  ( Default (..)
  , defaultTables
  , defaultsSource
  , defaultKeyFor
  , defaultKeyAliases
  ) where

import Canon.Edn.Decode
import Canon.Edn.Value (Loc, Problem (..), readEdnLocated)
import Canon.Embed (embedText)
import Canon.Fidelity
import Canon.Profile (GrammarSource (..), Profile (..))
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | The text of the file the tables are read from.
defaultsSource :: Text
defaultsSource = $(embedText "defaults/fidelity.edn")

-- | The table of a grammar, with the grammar files it was written against, which the rules of its
-- reorderable sets are checked against.
data Default = Default
  { defaultGrammar :: Maybe GrammarSource
  , defaultTable :: FidelityTable
  }
  deriving (Eq, Show)

-- | The tables by grammar, or the place and reason the data cannot be read, which a canon built with
-- a mistake in its own data would report and a test would catch.
defaultTables :: Either DecodeError (Map Text Default)
defaultTables = case readEdnLocated defaultsSource of
  Left (Problem line column message) -> Left (DecodeError line column message)
  Right [loc] -> Map.fromList <$> named decodeDefault loc
  Right _ -> Left (DecodeError 1 1 "the defaults are one map")

decodeDefault :: Loc -> Either DecodeError Default
decodeDefault loc = do
  r <- record ["grammar", "lexer", "parser", "fidelity", "reorderable"] loc
  grammar <- optional r "grammar" string
  lexer <- optional r "lexer" string
  parser <- optional r "parser" string
  source <- case (grammar, lexer, parser) of
    (Just g, Nothing, Nothing) -> Right (Just (CombinedGrammarFile (T.unpack g)))
    (Nothing, Just l, Just p) -> Right (Just (SplitGrammarFiles (T.unpack l) (T.unpack p)))
    (Nothing, Nothing, Nothing) -> Right Nothing
    _ -> failAt (recordLoc r) "a default names either :grammar, or both :lexer and :parser, or neither"
  outcomes <- required r "fidelity" decodeFidelity
  entries <- optional r "reorderable" decodeReorderable
  sets <- mapM defaultSet (fromMaybe [] entries)
  pure (Default source (FidelityTable outcomes sets))
  where
    defaultSet entry = case entry of
      ReorderOn set -> Right set
      ReorderOff n -> Left (DecodeError (atLine n) (atColumn n) "a default table declares sets and does not switch one off")

-- | Names a project may give a language that are not the name of the grammar directory.
defaultKeyAliases :: [(Text, Text)]
defaultKeyAliases = [("go", "golang"), ("tsx", "typescript"), ("jsx", "javascript"), ("pulumi", "yaml")]

-- | The default a language's profile takes: the grammar its files name when they are under a grammar
-- directory canon ships, or else the language's own name, directly or as an alias.
defaultKeyFor :: Map Text Default -> Text -> Profile -> Maybe Text
defaultKeyFor defaults lang profile = case [k | k <- Map.keys defaults, ("grammars/" ++ T.unpack k ++ "/") `isInfixOf` files] of
  (k : _) -> Just k
  [] -> case [k | k <- [lang, fromMaybe lang (lookup lang defaultKeyAliases)], Map.member k defaults] of
    (k : _) -> Just k
    [] -> Nothing
  where
    files = case profileGrammar profile of
      CombinedGrammarFile g -> g
      SplitGrammarFiles l p -> l ++ " " ++ p
