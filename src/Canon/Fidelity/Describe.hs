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
  , reorderableErrors
  , projectReorderableLocs
  , missingRule
  ) where

import Canon.Antlr4.Interpret (Interpreter (..))
import Canon.Antlr4.Syntax (Grammar (..), Name (..), ParserRule (..), Rule (..))
import Canon.Config (Config (..))
import Canon.Edn.Decode (DecodeError (..), failAt, nearestOf)
import Canon.Edn.Print (printEdn)
import Canon.Edn.Value (Loc (..), Shape (..), Value (..))
import Canon.Fidelity
import Canon.Fidelity.Defaults (Default (..), defaultKeyAliases, defaultKeyFor)
import Canon.Profile (Profile (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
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
        project = FidelityTable (profileFidelity profile) (profileReorderable profile)
     in Right (combine lang key (Just profile) base project)
  Nothing -> case [k | k <- [lang, maybe lang id (lookup lang defaultKeyAliases)], Map.member k defaults] of
    (k : _) -> Right (combine lang (Just k) Nothing (defaultTable (defaults Map.! k)) emptyTable)
    [] ->
      let known = Map.keys (configLanguages config) ++ Map.keys defaults ++ map fst defaultKeyAliases
          near = maybe "" (\n -> "; did you mean " <> n <> "?") (nearestOf lang known)
       in Left (T.concat ["unknown language ", lang, near, "; the languages are ", T.intercalate ", " (Set.toList (Set.fromList known))])

combine :: Text -> Maybe Text -> Maybe Profile -> FidelityTable -> FidelityTable -> Effective
combine lang key profile base project =
  Effective
    { effectiveLanguage = lang
    , effectiveDefault = key
    , effectiveProfile = profile
    , effectiveTable' = mergeTables base project
    , effectiveSources = Map.mapWithKey source (tableOutcomes (mergeTables base project))
    , effectiveReorderable = [(r, if r `elem` tableReorderable base then FromDefault else FromProject) | r <- tableReorderable (mergeTables base project)]
    }
  where
    source k _
      | Map.member k (tableOutcomes project) && Map.member k (tableOutcomes base) = OverridesDefault
      | Map.member k (tableOutcomes project) = FromProject
      | otherwise = FromDefault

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
      | otherwise = "reorderable: " <> T.intercalate ", " [T.concat [reorderableRule r, " (", sourceName s, ")"] | (r, s) <- effectiveReorderable e]

-- | The table as an EDN value, printed in the layout canon writes.
effectiveEdn :: Effective -> Text
effectiveEdn e = printEdn (EMap [(EKeyword "language", EStr (effectiveLanguage e)), (EKeyword "fidelity", EMap [(EKeyword (kindName k), outcomeValue o) | (k, o) <- ordered (tableOutcomes (effectiveTable' e))]), (EKeyword "reorderable", EVector [EStr (reorderableRule r) | (r, _) <- effectiveReorderable e])])
  where
    outcomeValue o = case o of
      RoundTrip -> EKeyword "round-trip"
      Refused -> EKeyword "refused"
      Changed r -> EMap [(EKeyword "changed", EStr r)]

-- | The table as JSON, with the same shape.
effectiveJson :: Effective -> Aeson.Value
effectiveJson e =
  Aeson.object
    [ "language" Aeson..= effectiveLanguage e
    , "fidelity" Aeson..= Aeson.object [Key.fromText (kindName k) Aeson..= outcomeJson o | (k, o) <- ordered (tableOutcomes (effectiveTable' e))]
    , "reorderable" Aeson..= [reorderableRule r | (r, _) <- effectiveReorderable e]
    ]
  where
    outcomeJson o = case o of
      RoundTrip -> Aeson.object ["outcome" Aeson..= ("round-trip" :: Text)]
      Refused -> Aeson.object ["outcome" Aeson..= ("refused" :: Text)]
      Changed r -> Aeson.object ["outcome" Aeson..= ("changed" :: Text), "rule" Aeson..= r]

-- | The names of the parser rules of an interpreter's grammar.
parserRuleNames :: Interpreter -> Set Text
parserRuleNames i = Set.fromList [nameText (parserRuleName r) | RuleParser r <- grammarRules (interpreterParser i)]
  where
    nameText (Name t) = t

-- | The message for a rule a grammar does not have, naming the nearest it has.
missingRule :: Text -> Set Text -> Text
missingRule rule rules =
  T.concat ["unknown rule ", rule, " in the grammar of the language", maybe "" (\n -> "; did you mean " <> n <> "?") (nearestOf rule (Set.toList rules))]

-- | The errors of the reorderable names that are not rules of the grammar, each at its name.
reorderableErrors :: Set Text -> [(Text, Loc)] -> [DecodeError]
reorderableErrors rules names = [e | (n, loc) <- names, not (Set.member n rules), Left e <- [failAt loc (missingRule n rules)]]

-- | The reorderable names a language of canon.edn writes, with where each is written: the located
-- tree of the configuration is searched for the language's :reorderable vector.
projectReorderableLocs :: Loc -> Text -> [(Text, Loc)]
projectReorderableLocs config lang =
  [ (n, item)
  | LMap top <- [locShape config]
  , (k, languages) <- top
  , isKey "languages" k
  , LMap ls <- [locShape languages]
  , (lk, profile) <- ls
  , keyText lk == Just lang
  , LMap fields <- [locShape profile]
  , (fk, v) <- fields
  , isKey "reorderable" fk
  , item <- items v
  , Just n <- [keyText item]
  ]
  where
    isKey name k = locShape k == LAtom (EKeyword name)
    items v = case locShape v of
      LVector vs -> vs
      LList vs -> vs
      _ -> []
    keyText l = case locShape l of
      LAtom (EKeyword t) -> Just t
      LAtom (EStr t) -> Just t
      _ -> Nothing
