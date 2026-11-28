-- | What `canon describe --fidelity` prints: the table a language has once the default of its
-- grammar and the project's own table are merged, each line saying which of the two it came from,
-- and the check that every reorderable set names a rule of the language's grammar, reported at the
-- place of the name in canon.edn. ref:DEC-fidelity-tables
module Canon.Fidelity.Describe
  ( Effective (..)
  , Source (..)
  , effectiveTable
  , renderEffective
  , effectiveEdn
  , effectiveJson
  , parserRuleNames
  , parserRuleChildren
  , checkReorderable
  , applicableSet
  , deadPaths
  , switchOffErrors
  , missingRule
  ) where

import Canon.Antlr4.Interpret (Interpreter (..))
import Canon.Antlr4.Syntax (Alternative (..), Atom (..), Block (..), Element (..), Grammar (..), LabeledAlternative (..), Name (..), ParserRule (..), Rule (..))
import Canon.Config (Config (..))
import Canon.Edn.Decode (DecodeError (..), nearestOf)
import Canon.Edn.Print (printEdn)
import Canon.Edn.Value (Value (..))
import Canon.Fidelity
import Canon.Fidelity.Defaults (Default (..), defaultKeyAliases, defaultKeyFor)
import Canon.Profile (Profile (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import Data.List (nub)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Where a line of a table comes from.
data Source = FromDefault | FromProject | OverridesDefault
  deriving (Eq, Show)

-- | The table of a language with the sources of its parts.
data Effective = Effective
  { effectiveLanguage :: Text
  , effectiveDefault :: Maybe Text
  -- ^ The grammar whose default table is under the project's, when there is one.
  , effectiveProfile :: Maybe Profile
  , effectiveTable' :: FidelityTable
  , effectiveSources :: Map ValueKind Source
  , effectiveReorderable :: [(Reorderable, Source)]
  , effectiveDefaults :: [Reorderable]
  -- ^ The sets of the default table, before the project's entries are applied.
  , effectiveEntries :: [ReorderEntry]
  -- ^ What the project wrote about sets, which the check reads for the names it switches off.
  }
  deriving (Eq, Show)

-- | The table of a language: the project's profile of that name over the default of its grammar, or
-- the default alone where the project has no such language but canon ships a grammar of the name. An
-- unknown language is an error that names the nearest and lists the others.
effectiveTable :: Map Text Default -> Config -> Text -> Either Text Effective
effectiveTable defaults config lang = case Map.lookup lang (configLanguages config) of
  Just profile ->
    let key = defaultKeyFor defaults lang profile
        base = maybe emptyTable (defaultTable . (defaults Map.!)) key
     in Right (combine lang key (Just profile) base (profileFidelity profile) (profileReorderable profile))
  Nothing -> case [k | k <- [lang, maybe lang id (lookup lang defaultKeyAliases)], Map.member k defaults] of
    (k : _) -> Right (combine lang (Just k) Nothing (defaultTable (defaults Map.! k)) Map.empty [])
    [] ->
      let known = Map.keys (configLanguages config) ++ Map.keys defaults ++ map fst defaultKeyAliases
          near = maybe "" (\n -> "; did you mean " <> n <> "?") (nearestOf lang known)
       in Left (T.concat ["unknown language ", lang, near, "; the languages are ", T.intercalate ", " (Set.toList (Set.fromList known))])

combine :: Text -> Maybe Text -> Maybe Profile -> FidelityTable -> Map ValueKind Outcome -> [ReorderEntry] -> Effective
combine lang key profile base outcomes entries =
  Effective
    { effectiveLanguage = lang
    , effectiveDefault = key
    , effectiveProfile = profile
    , effectiveTable' = merged
    , effectiveSources = Map.mapWithKey source (tableOutcomes merged)
    , effectiveReorderable = [(r, reorderSource r) | r <- tableReorderable merged]
    , effectiveDefaults = tableReorderable base
    , effectiveEntries = entries
    }
  where
    merged = mergeTables base outcomes entries
    source k _
      | Map.member k outcomes && Map.member k (tableOutcomes base) = OverridesDefault
      | Map.member k outcomes = FromProject
      | otherwise = FromDefault
    reorderSource r = case [d | d <- tableReorderable base, reorderableName d == reorderableName r] of
      (d : _) | d == r -> FromDefault
      (_ : _) -> OverridesDefault
      [] -> FromProject

sourceName :: Source -> Text
sourceName s = case s of
  FromDefault -> "default"
  FromProject -> "project"
  OverridesDefault -> "project (overrides the default)"

-- The kinds in the order a table lists them: the core kinds, then the format's own by name.
ordered :: Map ValueKind a -> [(ValueKind, a)]
ordered m = [(Core k, v) | k <- coreKinds, Just v <- [Map.lookup (Core k) m]] ++ [(Named n, v) | (Named n, v) <- Map.toList m]

-- | The table as aligned text.
renderEffective :: Effective -> Text
renderEffective e = T.unlines (header : "" : map line rows ++ ["", reorder])
  where
    header = T.concat ["fidelity of ", effectiveLanguage e, maybe ", with no default table" (\k -> ", over the default of the " <> k <> " grammar") (effectiveDefault e)]
    rows = [(kindName k, outcomeWord o, outcomeRule o, sourceName (Map.findWithDefault FromDefault k (effectiveSources e))) | (k, o) <- ordered (tableOutcomes (effectiveTable' e))]
    outcomeWord o = case o of
      RoundTrip -> "round-trip"
      Refused -> "refused"
      Changed _ -> "changed"
    outcomeRule o = case o of
      Changed r -> r
      _ -> ""
    width f = maximum (0 : [T.length (f r) | r <- rows])
    pad n t = t <> T.replicate (n - T.length t) " "
    c1 (a, _, _, _) = a
    c2 (_, b, _, _) = b
    c3 (_, _, c, _) = c
    line (a, b, c, d) = T.stripEnd (T.intercalate "  " [pad (width c1) a, pad (width c2) b, pad (width c3) c, d])
    reorder
      | null (effectiveReorderable e) = "reorderable: none"
      | otherwise = T.intercalate "\n" ("reorderable:" : concatMap setLines (effectiveReorderable e))
    setLines (r, src) =
      T.concat ["  ", reorderableNameText r, " (", sourceName src, "): ", describeSet r]
        : maybe [] (\w -> ["    " <> w]) (reorderableWhy r)

-- | A set in a sentence: its rule, where the rule must be, what moves and what stays.
describeSet :: Reorderable -> Text
describeSet r =
  T.concat
    [ "the children of ", reorderableRule r
    , maybe "" (" within " <>) (reorderableWithinText r)
    , case reorderableItems r of
        AllItems -> ", all of them"
        Movable ps -> ", only " <> pathsText ps <> " move"
        Fixed ps -> ", all but " <> pathsText ps
    , if reorderableClauses r then "; the clauses of one name stay together, in order" else ""
    ]

pathsText :: [[At]] -> Text
pathsText ps = T.intercalate ", " (nub [atText (last p) | p <- ps, not (null p)])

-- | The table as an EDN value, printed in the layout canon writes.
effectiveEdn :: Effective -> Text
effectiveEdn e = printEdn (EMap [(EKeyword "language", EStr (effectiveLanguage e)), (EKeyword "fidelity", EMap [(EKeyword (kindName k), outcomeValue o) | (k, o) <- ordered (tableOutcomes (effectiveTable' e))]), (EKeyword "reorderable", EVector [setEdn r | (r, _) <- effectiveReorderable e])])
  where
    outcomeValue o = case o of
      RoundTrip -> EKeyword "round-trip"
      Refused -> EKeyword "refused"
      Changed r -> EMap [(EKeyword "changed", EStr r)]

-- A set as the map that declares it, in canon's key order.
setEdn :: Reorderable -> Value
setEdn r =
  EMap $
    [(EKeyword "name", EStr (reorderableNameText r)), (EKeyword "rule", EStr (reorderableRule r))]
      ++ [(EKeyword "within", EStr w) | Just w <- [reorderableWithinText r]]
      ++ case reorderableItems r of
        AllItems -> []
        Movable ps -> [(EKeyword "movable", EVector (map pathEdn ps))]
        Fixed ps -> [(EKeyword "fixed", EVector (map pathEdn ps))]
      ++ [(EKeyword "clauses", EBool True) | reorderableClauses r]
      ++ [(EKeyword "why", EStr w) | Just w <- [reorderableWhy r]]
  where
    pathEdn p = case p of
      [x] -> EStr (atText x)
      _ -> EVector (map (EStr . atText) p)

-- A set as JSON, with the same keys.
setJson :: Reorderable -> Aeson.Value
setJson r =
  Aeson.object $
    ["name" Aeson..= reorderableNameText r, "rule" Aeson..= reorderableRule r]
      ++ ["within" Aeson..= w | Just w <- [reorderableWithinText r]]
      ++ case reorderableItems r of
        AllItems -> []
        Movable ps -> ["movable" Aeson..= map (map atText) ps]
        Fixed ps -> ["fixed" Aeson..= map (map atText) ps]
      ++ ["clauses" Aeson..= True | reorderableClauses r]
      ++ ["why" Aeson..= w | Just w <- [reorderableWhy r]]

-- | The table as JSON, with the same shape.
effectiveJson :: Effective -> Aeson.Value
effectiveJson e =
  Aeson.object
    [ "language" Aeson..= effectiveLanguage e
    , "fidelity" Aeson..= Aeson.object [Key.fromText (kindName k) Aeson..= outcomeJson o | (k, o) <- ordered (tableOutcomes (effectiveTable' e))]
    , "reorderable" Aeson..= [setJson r | (r, _) <- effectiveReorderable e]
    ]
  where
    outcomeJson o = case o of
      RoundTrip -> Aeson.object ["outcome" Aeson..= ("round-trip" :: Text)]
      Refused -> Aeson.object ["outcome" Aeson..= ("refused" :: Text)]
      Changed r -> Aeson.object ["outcome" Aeson..= ("changed" :: Text), "rule" Aeson..= r]

-- | The names of the parser rules of an interpreter's grammar.
parserRuleNames :: Interpreter -> Set Text
parserRuleNames = Map.keysSet . parserRuleChildren

-- | The rules each parser rule of an interpreter's grammar refers to, which are the rules a node of
-- the rule can have as children.
parserRuleChildren :: Interpreter -> Map Text (Set Text)
parserRuleChildren i = Map.fromList [(nameText (parserRuleName r), refs r) | RuleParser r <- grammarRules (interpreterParser i)]
  where
    nameText (Name t) = t
    refs r = Set.fromList (concatMap (alternativeRefs . labeledAlternativeBody) (NonEmpty.toList (parserRuleAlternatives r)))
    alternativeRefs alt = concatMap elementRefs (alternativeElements alt)
    elementRefs e = case e of
      ElementAtom _ _ (AtomRuleRef (Name n) _ _) _ -> [n]
      ElementAtom {} -> []
      ElementBlock _ _ b _ -> concatMap alternativeRefs (NonEmpty.toList (blockAlternatives b))
      ElementAction {} -> []

-- | The message for a rule a grammar does not have, naming the nearest it has.
missingRule :: Text -> Set Text -> Text
missingRule rule rules =
  T.concat ["unknown rule ", rule, " in the grammar of the language", maybe "" (\n -> "; did you mean " <> n <> "?") (nearestOf rule (Set.toList rules))]

-- | The mistakes of a set against a grammar, each at the name it is about: a rule the grammar does not
-- have, a rule that is not a child of the one above it in a path, and a rule the parent cannot be
-- within. The rules and what each refers to come from 'parserRuleChildren'.
checkReorderable :: Map Text (Set Text) -> Reorderable -> [DecodeError]
checkReorderable grammar r = ruleErrors ++ withinErrors ++ concatMap pathErrors (reorderablePaths r)
  where
    rules = Map.keysSet grammar
    at' n m = DecodeError (atLine n) (atColumn n) m
    ruleErrors = [at' (reorderableRuleAt r) (missingRule (reorderableRule r) rules) | Set.notMember (reorderableRule r) rules]
    withinErrors = case reorderableWithin r of
      Nothing -> []
      Just w
        | Set.notMember (atText w) rules -> [at' w (missingRule (atText w) rules)]
        | reorderableRule r `Set.notMember` Map.findWithDefault Set.empty (atText w) grammar && Set.member (reorderableRule r) rules ->
            [at' w (T.concat ["a node of ", atText w, " has no child of the rule ", reorderableRule r, ", so no set of that rule is within it"])]
        | otherwise -> []
    pathErrors p = walk (reorderableRule r) (Set.member (reorderableRule r) rules) p
    walk _ _ [] = []
    walk parent known (n : rest)
      | Set.notMember (atText n) rules = [at' n (missingRule (atText n) rules)]
      | known && Set.notMember (atText n) children =
          [at' n (T.concat ["a node of ", parent, " has no child of the rule ", atText n, maybe "" (\x -> "; did you mean " <> x <> "?") (nearestOf (atText n) (Set.toList children))])]
      | otherwise = walk (atText n) True rest
      where
        children = Map.findWithDefault Set.empty parent grammar

-- | The set of a default table as it applies to a grammar, or nothing where it does not. A default
-- is written for the grammar it names and may carry the paths of another dialect of it, as the
-- plain grammar of a language has other rules than the canonically commented one, so a path that the
-- grammar does not have is left out, and a set whose rule is not in the grammar, or none of whose
-- paths is, does not apply. A set a project writes is not pruned: its mistakes are reported.
applicableSet :: Map Text (Set Text) -> Reorderable -> Maybe Reorderable
applicableSet grammar r
  | not (null (ruleOnly r)) = Nothing
  | otherwise = case reorderableItems r of
      AllItems -> Just r
      Movable ps -> prune Movable ps
      Fixed ps -> prune Fixed ps
  where
    ruleOnly s = checkReorderable grammar s {reorderableItems = AllItems}
    valid p = null (checkReorderable grammar r {reorderableItems = Movable [p]})
    prune make ps = case filter valid ps of
      [] -> Nothing
      ok -> Just r {reorderableItems = make ok}

-- | The paths of a set that a grammar does not have, for telling a path that no dialect has from one
-- that only another has.
deadPaths :: Map Text (Set Text) -> Reorderable -> [[At]]
deadPaths grammar r = [p | p <- reorderablePaths r, not (null (checkReorderable grammar r {reorderableItems = Movable [p]}))]

-- | The sets a project switches off that no default and no earlier entry declares, each at its name.
switchOffErrors :: [Reorderable] -> [ReorderEntry] -> [DecodeError]
switchOffErrors defaults = go (map reorderableName defaults)
  where
    go _ [] = []
    go known (e : rest) = case e of
      ReorderOn r -> go (known ++ [reorderableName r | reorderableName r `notElem` known]) rest
      ReorderOff n
        | n `elem` known -> go (filter (/= n) known) rest
        | otherwise ->
            DecodeError (atLine n) (atColumn n) (T.concat ["there is no set named ", atText n, " to switch off", if null known then "" else "; the sets are " <> T.intercalate ", " (map atText known)])
              : go known rest
