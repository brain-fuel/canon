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

-- | What a table says about sets of siblings a formatter may reorder. It is a vector of sets, each a
-- rule name or a map, or a map from the name of a set to @false@ (a default set of that name is
-- switched off), @true@ (every child of the rule is a set) or a map that describes the set:
--
-- > :reorderable ["imports" {:rule "classBody" :movable [["classBodyDeclaration" "memberDeclaration" "methodDeclaration"]]}]
-- > :reorderable {:topdecls false :imports true :members {:rule "classBody" :fixed [["classBodyDeclaration" "block"]]}}
--
-- A set is named by its rule unless it is given another name, which is how a rule with two sets is
-- told apart. The keys of the map of a set are @:rule@ (the grammar rule of the parent, written as the
-- name in the map form), @:name@ (the vector form only), @:within@ (a rule the parent must be a child
-- of), @:movable@ or @:fixed@ (paths of rules, a path of one rule written as the name alone),
-- @:clauses@ and @:why@.
decodeReorderable :: Loc -> Either DecodeError [ReorderEntry]
decodeReorderable loc = case locShape loc of
  LVector vs -> check =<< mapM vectorEntry vs
  LList vs -> check =<< mapM vectorEntry vs
  LMap ps -> check =<< mapM mapEntry ps
  _ -> failAt loc ("expected a vector or a map, found " <> describe loc)
  where
    vectorEntry v = case locShape v of
      LMap _ -> ReorderOn <$> decodeSet True Nothing v
      _ -> do
        rule <- name v
        pure (ReorderOn (bare (at v rule)))
    mapEntry (k, v) = do
      setName <- name k
      let nameAt = at k setName
      case locShape v of
        LAtom (EBool False) -> Right (ReorderOff nameAt)
        LAtom (EBool True) -> Right (ReorderOn (bare nameAt))
        LMap _ -> ReorderOn <$> decodeSet False (Just nameAt) v
        _ -> failAt v ("expected false, true, or a map that describes the set, found " <> describe v)
    bare n = Reorderable n n Nothing AllItems False Nothing
    -- A set named twice is a mistake at the second, whether it is declared or switched off.
    check entries = go [] entries
      where
        go _ [] = Right entries
        go seen (e : rest) =
          let n = entryName e
           in if n `elem` seen then Left (DecodeError (atLine n) (atColumn n) ("the set " <> atText n <> " is written twice")) else go (n : seen) rest
        entryName e = case e of
          ReorderOn r -> reorderableName r
          ReorderOff n -> n

at :: Loc -> Text -> At
at loc t = At t (locLine loc) (locColumn loc)

-- The map that describes a set. In the vector form it names its rule and may name the set; in the map
-- form the key names the set and the rule too unless the map names another.
decodeSet :: Bool -> Maybe At -> Loc -> Either DecodeError Reorderable
decodeSet inVector keyName loc = do
  r <- record (["rule", "within", "movable", "fixed", "clauses", "why"] ++ ["name" | inVector]) loc
  ruleAt <- case (fieldLoc r "rule", keyName) of
    (Just l, _) -> (\t -> at l t) <$> name l
    (Nothing, Just k) -> Right k
    (Nothing, Nothing) -> failAt loc "a set names the :rule of its parent"
  setName <- case (fieldLoc r "name", keyName) of
    (Just l, _) -> (\t -> at l t) <$> name l
    (Nothing, Just k) -> Right k
    (Nothing, Nothing) -> Right ruleAt
  within <- case fieldLoc r "within" of
    Just l -> Just . at l <$> name l
    Nothing -> Right Nothing
  movable <- optional r "movable" (sequenceOf decodePath)
  fixed <- optional r "fixed" (sequenceOf decodePath)
  items <- case (movable, fixed) of
    (Just _, Just _) -> failAt loc "a set names :movable or :fixed, not both"
    (Just ps, Nothing) -> Right (Movable ps)
    (Nothing, Just ps) -> Right (Fixed ps)
    (Nothing, Nothing) -> Right AllItems
  clauses <- optional r "clauses" bool
  why <- optional r "why" string
  pure (Reorderable setName ruleAt within items (maybe False id clauses) why)

-- A path of rules: one name, or a vector of names from the child down.
decodePath :: Loc -> Either DecodeError [At]
decodePath loc = case locShape loc of
  LVector [] -> failAt loc "a path names at least one rule"
  LVector vs -> mapM (\v -> at v <$> name v) vs
  LList vs | not (null vs) -> mapM (\v -> at v <$> name v) vs
  _ -> (\t -> [at loc t]) <$> name loc
