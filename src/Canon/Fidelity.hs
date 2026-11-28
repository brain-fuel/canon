-- | The fidelity table of a format: for each kind of value, what happens to a value of that kind
-- when a view or a codec moves it into the format and back, and which sets of siblings a formatter
-- may reorder. The lossless tree of every format gives back its bytes; a table is about values, not
-- bytes, so it says where a value of a kind keeps its meaning (:round-trip), is changed by a rule
-- that is written down (@{:changed "rule"}@), or cannot be carried at all (:refused). The precedent
-- is the fidelity table of Stardust, whose conversion between formats declares per value what it
-- keeps and what it alters. ref:DEC-fidelity-tables
module Canon.Fidelity
  ( module Canon.Fidelity.Types
  , decodeFidelity
  , decodeReorderable
  , decodeValueKind
  , outcomeKeys
  ) where

import Canon.Edn.Decode
import Canon.Edn.Value (Loc (..), Shape (..), Value (..))
import Canon.Fidelity.Types
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | The keys an outcome written as a map has.
outcomeKeys :: [Text]
outcomeKeys = ["changed"]

-- | The kind a key of a table names. A keyword that is a core kind is that kind; a keyword that is
-- not one but is close to one is a mistake and says which core kind it may have meant, since a kind
-- spelled @:code_block@ would otherwise be a kind of its own that nothing reads. A kind a format adds
-- by name that is close to a core kind is written as a string, which is never taken for a core kind
-- unless it is spelled as one.
decodeValueKind :: Loc -> Either DecodeError ValueKind
decodeValueKind loc = case locShape loc of
  LAtom (EKeyword k) -> case parseCoreKind k of
    Just core -> Right (Core core)
    Nothing -> case nearestOf k (map coreKindName coreKinds) of
      Just near -> failAt loc ("unknown kind :" <> k <> "; did you mean :" <> near <> "? (a kind of the format's own that is spelled like a core kind is written as a string)")
      Nothing -> Right (Named k)
  LAtom (EStr s) -> Right (maybe (Named s) Core (parseCoreKind s))
  _ -> failAt loc ("expected a kind as a keyword or a string, found " <> describe loc)

-- | The outcome of a kind.
decodeOutcome :: Loc -> Either DecodeError Outcome
decodeOutcome loc = case locShape loc of
  LAtom (EKeyword "round-trip") -> Right RoundTrip
  LAtom (EKeyword "refused") -> Right Refused
  LAtom (EKeyword w) -> failAt loc ("unknown outcome :" <> w <> maybe "; the outcomes are :round-trip, :refused, and {:changed \"rule\"}" (\n -> "; did you mean :" <> n <> "?") (nearestOf w ["round-trip", "refused"]))
  LMap _ -> do
    r <- record outcomeKeys loc
    rule <- required r "changed" string
    if T.null (T.strip rule) then failAt loc "a change is declared with its rule, and the rule is empty" else Right (Changed rule)
  _ -> failAt loc ("expected :round-trip, :refused, or {:changed \"rule\"}, found " <> describe loc)

-- | The fidelity table of a language: for each kind of value, by name, whether the format keeps it as
-- it is (:round-trip), changes it by a rule written as a string ({:changed "rule"}), or refuses it
-- (:refused). A kind written twice, as :text and "text", is an error at the second.
decodeFidelity :: Loc -> Either DecodeError (Map ValueKind Outcome)
decodeFidelity loc = case locShape loc of
  LMap ps -> go Map.empty ps
  _ -> failAt loc ("expected a map, found " <> describe loc)
  where
    go acc [] = Right acc
    go acc ((k, v) : rest) = do
      kind <- decodeValueKind k
      outcome <- decodeOutcome v
      if Map.member kind acc then failAt k ("the kind " <> kindName kind <> " is written twice") else go (Map.insert kind outcome acc) rest

-- | The sets of siblings a language lets a formatter reorder, each named by the grammar rule of its
-- parent, as a keyword or a string.
decodeReorderable :: Loc -> Either DecodeError [Reorderable]
decodeReorderable loc = map Reorderable <$> sequenceOf name loc
