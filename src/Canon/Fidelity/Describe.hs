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
  , RuleInfo (..)
  , RuleTable
  , parserRuleNames
  , parserRules
  , heldSets
  , heldMessages
  , checkReorderable
  , applicableSet
  , deadPaths
  , switchOffErrors
  , missingRule
  ) where

import Canon.Antlr4.Interpret (Interpreter (..))
import Canon.Antlr4.Syntax (Alternative (..), Atom (..), Block (..), Element (..), Grammar (..), LabeledAlternative (..), LexerAlternative (..), LexerAtom (..), LexerElement (..), LexerRule (..), Name (..), ParserRule (..), Rule (..), StringLiteral (..), Terminal (..))
import Canon.Config (Config (..))
import Canon.Edn.Decode (DecodeError (..), nearestOf)
import Canon.Edn.Print (printEdn)
import Canon.Edn.Value (Value (..))
import Canon.Fidelity
import Canon.Fidelity.Defaults (Default (..), defaultKeyAliases, defaultKeyFor)
import Canon.Profile (Profile (..), UnitRule (..))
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
  , effectiveHeld :: Map Text Text
  -- ^ The sets, by name, that a formatter must not reorder yet, and why: a set with @:clauses true@
  -- whose children the profile does not name as units that merge their clauses.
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
    , effectiveHeld = maybe Map.empty (`heldSets` tableReorderable merged) profile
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
      NotApplicable -> "not-applicable"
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
        ++ [ "    held: " <> h | Just h <- [Map.lookup (reorderableNameText r) (effectiveHeld e)]]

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
        MovableExcept ms fs -> ", only " <> pathsText ms <> " move, but not " <> pathsText fs
    , if null (reorderableAttached r) then "" else "; " <> pathsText (reorderableAttached r) <> " stays with the child before it"
    , if reorderableClauses r then "; the clauses of one name stay together, in order" else ""
    ]

pathsText :: [[Step]] -> Text
pathsText ps = T.intercalate ", " (nub [stepText (last p) | p <- ps, not (null p)])

-- A step in a sentence: its rule, and the condition on its node.
stepText :: Step -> Text
stepText s =
  T.concat
    [ stepRule s
    , maybe "" (\t -> " with the token " <> T.pack (show (T.unpack (atText t)))) (stepToken s)
    , maybe "" (\h -> " that has " <> T.intercalate " > " (map stepText h)) (stepHas s)
    ]

-- | The table as an EDN value, printed in the layout canon writes.
effectiveEdn :: Effective -> Text
effectiveEdn e = printEdn (EMap [(EKeyword "language", EStr (effectiveLanguage e)), (EKeyword "fidelity", EMap [(EKeyword (kindName k), outcomeValue o) | (k, o) <- ordered (tableOutcomes (effectiveTable' e))]), (EKeyword "reorderable", EVector [setEdn (Map.lookup (reorderableNameText r) (effectiveHeld e)) r | (r, _) <- effectiveReorderable e])])
  where
    outcomeValue o = case o of
      RoundTrip -> EKeyword "round-trip"
      Refused -> EKeyword "refused"
      NotApplicable -> EKeyword "not-applicable"
      Changed r -> EMap [(EKeyword "changed", EStr r)]

-- A set as the map that declares it, in canon's key order.
setEdn :: Maybe Text -> Reorderable -> Value
setEdn held r =
  EMap $
    [(EKeyword "name", EStr (reorderableNameText r)), (EKeyword "rule", EStr (reorderableRule r))]
      ++ [(EKeyword "within", EStr w) | Just w <- [reorderableWithinText r]]
      ++ case reorderableItems r of
        AllItems -> []
        Movable ps -> [(EKeyword "movable", EVector (map pathEdn ps))]
        Fixed ps -> [(EKeyword "fixed", EVector (map pathEdn ps))]
        MovableExcept ms fs -> [(EKeyword "movable", EVector (map pathEdn ms)), (EKeyword "fixed", EVector (map pathEdn fs))]
      ++ [(EKeyword "attached", EVector (map pathEdn (reorderableAttached r))) | not (null (reorderableAttached r))]
      ++ [(EKeyword "clauses", EBool True) | reorderableClauses r]
      ++ [(EKeyword "held", EStr h) | Just h <- [held]]
      ++ [(EKeyword "why", EStr w) | Just w <- [reorderableWhy r]]

pathEdn :: [Step] -> Value
pathEdn p = case p of
  [x] -> stepEdn x
  _ -> EVector (map stepEdn p)

stepEdn :: Step -> Value
stepEdn s
  | stepConditional s = EMap ([(EKeyword "rule", EStr (stepRule s))] ++ [(EKeyword "token", EStr (atText t)) | Just t <- [stepToken s]] ++ [(EKeyword "has", pathEdn h) | Just h <- [stepHas s]])
  | otherwise = EStr (stepRule s)

-- A set as JSON, with the same keys.
setJson :: Maybe Text -> Reorderable -> Aeson.Value
setJson held r =
  Aeson.object $
    ["name" Aeson..= reorderableNameText r, "rule" Aeson..= reorderableRule r]
      ++ ["within" Aeson..= w | Just w <- [reorderableWithinText r]]
      ++ case reorderableItems r of
        AllItems -> []
        Movable ps -> ["movable" Aeson..= map (map stepJson) ps]
        Fixed ps -> ["fixed" Aeson..= map (map stepJson) ps]
        MovableExcept ms fs -> ["movable" Aeson..= map (map stepJson) ms, "fixed" Aeson..= map (map stepJson) fs]
      ++ ["attached" Aeson..= map (map stepJson) (reorderableAttached r) | not (null (reorderableAttached r))]
      ++ ["clauses" Aeson..= True | reorderableClauses r]
      ++ ["held" Aeson..= h | Just h <- [held]]
      ++ ["why" Aeson..= w | Just w <- [reorderableWhy r]]

-- A step as JSON: the rule's name, or an object with the rule and its condition.
stepJson :: Step -> Aeson.Value
stepJson s
  | stepConditional s = Aeson.object (["rule" Aeson..= stepRule s] ++ ["token" Aeson..= atText t | Just t <- [stepToken s]] ++ ["has" Aeson..= map stepJson h | Just h <- [stepHas s]])
  | otherwise = Aeson.toJSON (stepRule s)

-- | The table as JSON, with the same shape.
effectiveJson :: Effective -> Aeson.Value
effectiveJson e =
  Aeson.object
    [ "language" Aeson..= effectiveLanguage e
    , "fidelity" Aeson..= Aeson.object [Key.fromText (kindName k) Aeson..= outcomeJson o | (k, o) <- ordered (tableOutcomes (effectiveTable' e))]
    , "reorderable" Aeson..= [setJson (Map.lookup (reorderableNameText r) (effectiveHeld e)) r | (r, _) <- effectiveReorderable e]
    ]
  where
    outcomeJson o = case o of
      RoundTrip -> Aeson.object ["outcome" Aeson..= ("round-trip" :: Text)]
      Refused -> Aeson.object ["outcome" Aeson..= ("refused" :: Text)]
      NotApplicable -> Aeson.object ["outcome" Aeson..= ("not-applicable" :: Text)]
      Changed r -> Aeson.object ["outcome" Aeson..= ("changed" :: Text), "rule" Aeson..= r]

-- | What a parser rule refers to, which is what a node of the rule can have as children and as
-- tokens of its own.
data RuleInfo = RuleInfo
  { infoChildren :: Set Text
  -- ^ The parser rules the rule refers to.
  , infoLiterals :: Set Text
  -- ^ The texts of the literals the rule writes, as @'macro_export'@.
  , infoAnyToken :: Bool
  -- ^ Whether the rule refers to a lexer rule, a wildcard or a negated set, so that a token of it may
  -- have any text the lexer rule allows.
  }
  deriving (Eq, Show)

-- | The parser rules of a grammar by name.
type RuleTable = Map Text RuleInfo

-- | The names of the parser rules of an interpreter's grammar.
parserRuleNames :: Interpreter -> Set Text
parserRuleNames = Map.keysSet . parserRules

-- | The rules each parser rule of an interpreter's grammar refers to, which are the rules a node of
-- the rule can have as children, and the tokens it can have of its own.
parserRules :: Interpreter -> RuleTable
parserRules i = Map.fromList [(nameText (parserRuleName r), info r) | RuleParser r <- grammarRules (interpreterParser i)]
  where
    nameText (Name t) = t
    info r =
      let atoms = concatMap (alternativeAtoms . labeledAlternativeBody) (NonEmpty.toList (parserRuleAlternatives r))
          tokenTexts a = case a of
            AtomTerminal (TerminalLiteral l _) -> Just [stringLiteralRaw l]
            AtomTerminal (TerminalToken (Name n) _) -> Map.lookup n keywords
            AtomNotSet _ -> Nothing
            AtomWildcard _ -> Nothing
            AtomRuleRef {} -> Just []
       in RuleInfo
            (Set.fromList [n | AtomRuleRef (Name n) _ _ <- atoms])
            (Set.fromList (concat [ts | a <- atoms, Just ts <- [tokenTexts a]]))
            (or [True | a <- atoms, Nothing <- [tokenTexts a]])
    -- The lexer rules that are one literal, as @VAL : 'val';@, whose token has that text. A token of
    -- any other lexer rule may have any text the rule allows.
    keywords = Map.fromList [(nameText (lexerRuleName r), ts) | RuleLexer r <- grammarRules (interpreterLexer i), Just ts <- [literals r]]
    literals r = mapM single (NonEmpty.toList (lexerRuleAlternatives r))
    single alt = case lexerAlternativeElements alt of
      [LexerElementAtom _ (LexerAtomTerminal (TerminalLiteral l _)) Nothing] -> Just (stringLiteralRaw l)
      _ -> Nothing
    alternativeAtoms alt = concatMap elementAtoms (alternativeElements alt)
    elementAtoms e = case e of
      ElementAtom _ _ a _ -> [a]
      ElementBlock _ _ b _ -> concatMap alternativeAtoms (NonEmpty.toList (blockAlternatives b))
      ElementAction {} -> []

-- | The message for a rule a grammar does not have, naming the nearest it has.
missingRule :: Text -> Set Text -> Text
missingRule rule rules =
  T.concat ["unknown rule ", rule, " in the grammar of the language", maybe "" (\n -> "; did you mean " <> n <> "?") (nearestOf rule (Set.toList rules))]

-- | The mistakes of a set against a grammar, each at the name it is about: a rule the grammar does not
-- have, a rule that is not a child of the one above it in a path, a rule the parent cannot be
-- within, and a condition a node of the rule could not meet: a token that is not one of the tokens
-- the rule writes, or a rule below it by a path the grammar does not have. The rules and what each
-- refers to come from 'parserRules'.
checkReorderable :: RuleTable -> Reorderable -> [DecodeError]
checkReorderable grammar r = ruleErrors ++ withinErrors ++ concatMap pathErrors (reorderablePaths r)
  where
    rules = Map.keysSet grammar
    childrenOf n = maybe Set.empty infoChildren (Map.lookup n grammar)
    at' n m = DecodeError (atLine n) (atColumn n) m
    ruleErrors = [at' (reorderableRuleAt r) (missingRule (reorderableRule r) rules) | Set.notMember (reorderableRule r) rules]
    withinErrors = case reorderableWithin r of
      Nothing -> []
      Just w
        | Set.notMember (atText w) rules -> [at' w (missingRule (atText w) rules)]
        | reorderableRule r `Set.notMember` childrenOf (atText w) && Set.member (reorderableRule r) rules ->
            [at' w (T.concat ["a node of ", atText w, " has no child of the rule ", reorderableRule r, ", so no set of that rule is within it"])]
        | otherwise -> []
    pathErrors p = walk (reorderableRule r) (Set.member (reorderableRule r) rules) p
    walk _ _ [] = []
    walk parent known (s : rest)
      | Set.notMember (stepRule s) rules = [at' (stepRuleAt s) (missingRule (stepRule s) rules)]
      | known && Set.notMember (stepRule s) children =
          [at' (stepRuleAt s) (T.concat ["a node of ", parent, " has no child of the rule ", stepRule s, maybe "" (\x -> "; did you mean " <> x <> "?") (nearestOf (stepRule s) (Set.toList children))])]
      | otherwise = conditionErrors s ++ walk (stepRule s) True rest
      where
        children = childrenOf parent
    conditionErrors s = maybe [] (tokenErrors s) (stepToken s) ++ maybe [] (walk (stepRule s) True) (stepHas s)
    tokenErrors s t = case Map.lookup (stepRule s) grammar of
      Just info
        | infoAnyToken info || Set.member (atText t) (infoLiterals info) -> []
        | Set.null (infoLiterals info) -> [at' t (T.concat ["a node of ", stepRule s, " has no token of its own, so it has none of the text ", atText t, "; a condition on a token is on a rule that refers to one"])]
        | otherwise ->
            [at' t (T.concat ["a node of ", stepRule s, " has no token ", T.pack (show (T.unpack (atText t))), "; its tokens are ", T.intercalate ", " (map (T.pack . show . T.unpack) (Set.toList (infoLiterals info))), maybe "" (\x -> "; did you mean " <> T.pack (show (T.unpack x)) <> "?") (nearestOf (atText t) (Set.toList (infoLiterals info)))])]
      Nothing -> []

-- | The set of a default table as it applies to a grammar, or nothing where it does not. A default
-- is written for the grammar it names and may carry the paths of another dialect of it, as the
-- plain grammar of a language has other rules than the canonically commented one, so a path that the
-- grammar does not have is left out, and a set whose rule is not in the grammar, or none of whose
-- paths is, does not apply. A set a project writes is not pruned: its mistakes are reported.
applicableSet :: RuleTable -> Reorderable -> Maybe Reorderable
applicableSet grammar r
  | not (null (ruleOnly r)) = Nothing
  | any hiddenCondition (itemFixed (reorderableItems r)) = Nothing
  | otherwise = case reorderableItems r of
      AllItems -> Just r {reorderableAttached = filter valid (reorderableAttached r)}
      Movable ps -> prune (const (Movable (filter valid ps))) ps
      Fixed ps -> prune (const (Fixed (filter valid ps))) ps
      MovableExcept ms fs -> prune (const (MovableExcept (filter valid ms) (filter valid fs))) ms
  where
    ruleOnly s = checkReorderable grammar s {reorderableItems = AllItems, reorderableAttached = []}
    valid p = null (checkReorderable grammar r {reorderableItems = Movable [p], reorderableAttached = []})
    prune make ps = case filter valid ps of
      [] -> Nothing
      _ -> Just r {reorderableItems = make (), reorderableAttached = filter valid (reorderableAttached r)}
    itemFixed items = case items of
      Fixed ps -> ps
      MovableExcept _ fs -> fs
      _ -> []
    -- A fixed path whose rules are all in the grammar but whose condition is not met by it cannot be
    -- dropped: its child would be moved. Where the grammar has no such rules the child does not exist.
    hiddenCondition p = not (valid p) && valid (map plain p)
    plain s = s {stepToken = Nothing, stepHas = Nothing}

-- | The sets with @:clauses true@ that a profile does not support: the set is one of children whose
-- clauses of one name are a unit, and a formatter can keep the clauses together only if the profile
-- names the unit of the children with @:merge-clauses true@. A profile that names no units takes them
-- from its grammar and is not asked. The result is each such set's name with the reason.
heldSets :: Profile -> [Reorderable] -> Map Text Text
heldSets profile sets
  | null units = Map.empty
  | otherwise = Map.fromList [(reorderableNameText r, reason r (kids r)) | r <- sets, reorderableClauses r, not (supported (kids r))]
  where
    units = profileUnits profile
    mergingNames = [n | u <- units, unitRuleMergeClauses u, let Name n = unitRuleName u]
    kids r = nub [stepRule (last p) | p <- movablePaths (reorderableItems r), not (null p)]
    movablePaths items = case items of
      Movable ps -> ps
      MovableExcept ms _ -> ms
      _ -> []
    supported ks = if null ks then not (null mergingNames) else any (`elem` mergingNames) ks
    reason r ks =
      T.concat
        [ "the profile names units and none merges the clauses of "
        , if null ks then "the children of " <> reorderableRule r else T.intercalate ", " ks
        , " (a unit rule with :merge-clauses true), so a formatter must not reorder this set"
        ]

-- | What the held sets of a language say: an error at the name of a set the project writes, and an
-- info line for a set that comes from the default and has no place in canon.edn.
heldMessages :: Effective -> ([DecodeError], [Text])
heldMessages e = (errors, infos)
  where
    written = [(r, reorderableName r) | ReorderOn r <- effectiveEntries e]
    errors = [DecodeError (atLine n) (atColumn n) ("the set " <> atText n <> " has :clauses true and " <> why) | (r, n) <- written, Just why <- [Map.lookup (reorderableNameText r) (effectiveHeld e)]]
    infos = [T.concat ["info: the default set ", name, " of ", effectiveLanguage e, " has :clauses true and ", why] | (name, why) <- Map.toList (effectiveHeld e), name `notElem` map (reorderableNameText . fst) written]

-- | The paths of a set that a grammar does not have, for telling a path that no dialect has from one
-- that only another has.
deadPaths :: RuleTable -> Reorderable -> [[Step]]
deadPaths grammar r = [p | p <- reorderablePaths r, not (null (checkReorderable grammar r {reorderableItems = Movable [p], reorderableAttached = []}))]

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
