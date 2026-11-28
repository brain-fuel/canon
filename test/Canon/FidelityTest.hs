-- | A fidelity table says, for each kind of value, what a format does to it, and which sets of
-- siblings may be reordered. The tables canon ships must cover every grammar it ships, in the layout
-- canon writes, naming only rules the grammars have; a table a project writes is checked where it is
-- written, and merged over the default. ref:dec/fidelity-tables
module Canon.FidelityTest (tests) where

import Canon.Antlr4.Interpret (loadCombinedInterpreter, loadInterpreter)
import Canon.Config (Config (..), defaultConfig, renderConfigError)
import Canon.Config.Read (parseConfig)
import Canon.Edn.Decode (renderDecodeError)
import Canon.Edn.Print (printEdn)
import Canon.Edn.Value (Problem (..), readEdnValue)
import Canon.Fidelity
import Canon.Fidelity.Defaults
import Canon.Fidelity.Describe
import Canon.Profile (GrammarSource (..), Profile (..))
import qualified Data.Aeson as Aeson
import Data.Either (isRight)
import Data.List (isInfixOf)
import System.Directory (doesFileExist)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Property, annotate, assert, evalIO, failure, property, withTests, (===))
import System.Directory (listDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "fidelity"
    [ testProperty "every grammar canon ships, and the opaque file, has a default table of all nine core kinds" prop_everyGrammarHasADefaultTable
    , testProperty "the defaults are in canon's layout, so printing what is read gives the file back" prop_theDefaultsAreInCanonsLayout
    , testProperty "every reorderable set of a default is a rule of the grammar it is written against" prop_theDefaultReorderableSetsAreRulesOfTheirGrammars
    , testProperty "an opaque file keeps its text and refuses every other kind, and a kind a format has no construct for is not applicable" prop_theClaimsThatMustHold
    , testProperty "a mistake in a table is reported where it is, with the nearest name where one is close" prop_aMistakeInATableIsReportedWhereItIs
    , testProperty "a project's table is merged over the default, kind by kind" prop_aProjectTableIsMergedOverTheDefault
    , testProperty "an unknown language is an error that suggests the nearest" prop_anUnknownLanguageIsAnError
    , testProperty "a mistake in a reorderable set is reported at its name in canon.edn" prop_aMistakeInAReorderableSetIsReportedWhereItIs
    , testProperty "a project switches a default set off, replaces it, or adds one, and a set that is not there cannot be switched off" prop_aProjectSwitchesSetsOffAndOn
    , testProperty "the shapes of the reorderable key are read and their mistakes are located" prop_theShapesOfReorderableAreRead
    , testProperty "the sets that keep an order are not declared, and the sets with a reason are" prop_theReorderableDeclarationsHold
    , testProperty "a step of a path may carry a token or a has condition, and the defaults use them where the rule cannot tell" prop_aStepMayCarryACondition
    , testProperty "a condition is checked against the grammar and a clause set the profile does not support is held" prop_conditionsAreCheckedAndUnsupportedClauseSetsAreHeld
    , testProperty "the table prints as aligned text, as EDN that reads back, and as JSON" prop_theTableIsPrinted
    ]

language :: Text -> Text
language extra = "{:languages {:x {:extensions [\".x\"] :grammar \"g\" :start \"s\" " <> extra <> "}}}"

prop_everyGrammarHasADefaultTable :: Property
prop_everyGrammarHasADefaultTable = withTests 1 . property $ do
  dirs <- evalIO (listDirectory "grammars")
  case defaultTables of
    Left e -> annotate (show e) >> failure
    Right tables -> do
      Set.fromList (Map.keys tables) === Set.fromList (map T.pack dirs ++ ["opaque"])
      let missing = [(k, coreKindName c) | (k, d) <- Map.toList tables, c <- coreKinds, Map.notMember (Core c) (tableOutcomes (defaultTable d))]
      missing === []

prop_theDefaultsAreInCanonsLayout :: Property
prop_theDefaultsAreInCanonsLayout = withTests 1 . property $ do
  case readEdnValue defaultsSource of
    Left (Problem l c m) -> annotate (show (l, c, T.unpack m)) >> failure
    Right v -> printEdn v === defaultsSource

prop_theDefaultReorderableSetsAreRulesOfTheirGrammars :: Property
prop_theDefaultReorderableSetsAreRulesOfTheirGrammars = withTests 1 . property $ do
  case defaultTables of
    Left e -> annotate (show e) >> failure
    Right tables -> do
      found <- evalIO (mapM check (Map.toList tables))
      concat found === []
  where
    check (key, d) = case (defaultGrammar d, tableReorderable (defaultTable d)) of
      (_, []) -> pure []
      (Nothing, rs) -> pure [T.unpack key ++ " has reorderable sets and no grammar to check them against" | not (null rs)]
      (Just source, rs) -> do
        -- The grammar the default is written against, and the plain grammar beside it where there is
        -- one with the same file names: a set must be valid for both, so a project that uses either
        -- gets the same sets.
        plain <- plainSource source
        loaded <- mapM load (source : plain)
        pure $ case sequence loaded of
          Left e -> [T.unpack key ++ ": " ++ e]
          Right [] -> []
          Right (canonical : others) ->
            -- Every set applies to the grammar the default is written for, and every path of it is a path
            -- of that grammar or of the plain one beside it, so none is dead in both.
            [T.unpack key ++ ": the set " ++ T.unpack (reorderableNameText r) ++ " applies to no grammar of its language" | r <- rs, all (\g -> applicableSet g r == Nothing) (canonical : others)]
              ++ [T.unpack key ++ ": a path of " ++ T.unpack (reorderableNameText r) ++ " is in no grammar: " ++ show (map stepRule p) | r <- rs, p <- reorderablePaths r, all (\g -> any (== p) (deadPaths g r)) (canonical : others)]
    plainSource source = case source of
      CombinedGrammarFile g -> pure [CombinedGrammarFile p | let p = unCommented g, p /= g]
      SplitGrammarFiles l p -> do
        let (l', p') = (unCommented l, unCommented p)
        ok <- if l' /= l then (&&) <$> doesFileExist l' <*> doesFileExist p' else pure False
        pure [SplitGrammarFiles l' p' | ok]
    unCommented path = case T.splitOn "canonically_commented/" (T.pack path) of
      [a, b] -> T.unpack (a <> b)
      _ -> path
    load source = do
      loaded <- case source of
        CombinedGrammarFile g -> loadCombinedInterpreter g
        SplitGrammarFiles l p -> loadInterpreter l p
      pure (either (Left . show) (Right . parserRules) loaded)

prop_theClaimsThatMustHold :: Property
prop_theClaimsThatMustHold = withTests 1 . property $ do
  case defaultTables of
    Left e -> annotate (show e) >> failure
    Right tables -> do
      let outcomes k = maybe Map.empty (tableOutcomes . defaultTable) (Map.lookup k tables)
      Map.lookup (Core KindText) (outcomes "opaque") === Just RoundTrip
      [k | (Core k, o) <- Map.toList (outcomes "opaque"), k /= KindText, o /= Refused] === []
      -- A kind a format has no construct for is not applicable there, which is not a refusal.
      mapM_ (\k -> Map.lookup (Core KindCodeBlock) (outcomes k) === Just NotApplicable) ["edn", "yaml", "hcl", "make", "antlr4"]
      Map.lookup (Core KindMap) (outcomes "make") === Just NotApplicable
      [k | (Core k, Refused) <- Map.toList (outcomes "yaml")] === []
      -- ANTLR parser rules are never reordered: the first is the start rule and lexer order is priority.
      fmap (tableReorderable . defaultTable) (Map.lookup "antlr4" tables) === Just []
      [r | (_, Changed r) <- Map.toList (outcomes "haskell"), T.null (T.strip r)] === []
      -- Statements, rules, and list items are ordered, so they are declared nowhere.
      fmap (tableReorderable . defaultTable) (Map.lookup "python" tables) === Just []
      fmap (tableReorderable . defaultTable) (Map.lookup "make" tables) === Just []

prop_aMistakeInATableIsReportedWhereItIs :: Property
prop_aMistakeInATableIsReportedWhereItIs = withTests 1 . property $ do
  let message t = either renderConfigError (const "accepted") (parseConfig "canon.edn" t)
  assert (isRight (parseConfig "canon.edn" (language ":fidelity {:text :round-trip :code-block :refused :version-constraint {:changed \"ranges are text\"}}")))
  assert ("unknown kind :code_block; did you mean :code-block?" `T.isInfixOf` message (language ":fidelity {:text :round-trip :code_block :refused}"))
  assert ("unknown kind :prse; did you mean :prose?" `T.isInfixOf` message (language ":fidelity {:prse :refused}"))
  assert (isRight (parseConfig "canon.edn" (language ":fidelity {\"prse\" :refused}")))
  assert ("unknown outcome :roundtrip; did you mean :round-trip?" `T.isInfixOf` message (language ":fidelity {:text :roundtrip}"))
  assert ("unknown outcome :maybe; the outcomes are" `T.isInfixOf` message (language ":fidelity {:text :maybe}"))
  assert ("unknown key :chnaged; did you mean :changed?" `T.isInfixOf` message (language ":fidelity {:text {:chnaged \"x\"}}"))
  assert ("the rule is empty" `T.isInfixOf` message (language ":fidelity {:text {:changed \" \"}}"))
  assert ("expected :round-trip, :refused, :not-applicable, or {:changed \"rule\"}, found a string" `T.isInfixOf` message (language ":fidelity {:text \"x\"}"))
  assert ("the kind text is written twice" `T.isInfixOf` message (language ":fidelity {:text :refused \"text\" :round-trip}"))
  assert ("expected a map, found a vector" `T.isInfixOf` message (language ":fidelity [:text]"))

prop_aProjectTableIsMergedOverTheDefault :: Property
prop_aProjectTableIsMergedOverTheDefault = withTests 1 . property $ do
  case (defaultTables, parseConfig "canon.edn" "{:languages {:haskell {:extensions [\".hs\"] :lexer \"grammars/haskell/canonically_commented/HaskellLexer.g4\" :parser \"grammars/haskell/canonically_commented/HaskellParser.g4\" :start \"module\" :fidelity {:link :refused :cabal-range {:changed \"a range is text\"}} :reorderable [\"imports\"]}}}") of
    (Right tables, Right config) -> case effectiveTable tables config "haskell" of
      Left e -> annotate (T.unpack e) >> failure
      Right e -> do
        let outcomes = tableOutcomes (effectiveTable' e)
        Map.lookup (Core KindLink) outcomes === Just Refused
        Map.lookup (Named "cabal-range") outcomes === Just (Changed "a range is text")
        Map.lookup (Core KindText) outcomes === Just RoundTrip
        Map.lookup (Core KindLink) (effectiveSources e) === Just OverridesDefault
        Map.lookup (Named "cabal-range") (effectiveSources e) === Just FromProject
        Map.lookup (Core KindText) (effectiveSources e) === Just FromDefault
        effectiveDefault e === Just "haskell"
        map (reorderableNameText . fst) (effectiveReorderable e) === ["topdecls", "impdecls", "decls", "decls_cls", "decls_inst", "imports"]
        map snd (effectiveReorderable e) === [FromDefault, FromDefault, FromDefault, FromDefault, FromDefault, FromProject]
    _ -> failure

prop_anUnknownLanguageIsAnError :: Property
prop_anUnknownLanguageIsAnError = withTests 1 . property $ do
  case defaultTables of
    Left _ -> failure
    Right tables -> do
      case effectiveTable tables defaultConfig "haskel" of
        Left e -> assert ("unknown language haskel; did you mean haskell?" `T.isPrefixOf` e)
        Right _ -> failure
      assert (isRight (effectiveTable tables defaultConfig "go"))
      assert (isRight (effectiveTable tables defaultConfig "opaque"))

haskellProfile :: Text -> Text
haskellProfile extra = "{:languages\n {:haskell\n  {:extensions [\".hs\"] :lexer \"grammars/haskell/canonically_commented/HaskellLexer.g4\" :parser \"grammars/haskell/canonically_commented/HaskellParser.g4\" :start \"module\"\n   " <> extra <> "}}}"

prop_aMistakeInAReorderableSetIsReportedWhereItIs :: Property
prop_aMistakeInAReorderableSetIsReportedWhereItIs = withTests 1 . property $ do
  loaded <- evalIO (loadInterpreter "grammars/haskell/canonically_commented/HaskellLexer.g4" "grammars/haskell/canonically_commented/HaskellParser.g4")
  let problems extra = case (loaded, parseConfig "canon.edn" (haskellProfile extra)) of
        (Right i, Right config) -> case Map.lookup "haskell" (configLanguages config) of
          Just profile -> [renderDecodeError "canon.edn" e | ReorderOn r <- profileReorderable profile, e <- checkReorderable (parserRules i) r]
          Nothing -> ["no profile"]
        (_, Left e) -> [renderConfigError e]
        (Left e, _) -> [T.pack (show e)]
  problems ":reorderable [\"topdecls\" \"topdeclz\"]" === ["canon.edn:4:29: unknown rule topdeclz in the grammar of the language; did you mean topdecl?"]
  problems ":reorderable {:imports {:rule \"impdecls\" :movable [[\"impdecl\" \"modidz\"]]}}" === ["canon.edn:4:66: unknown rule modidz in the grammar of the language; did you mean modid?"]
  problems ":reorderable {:imports {:rule \"impdecls\" :movable [[\"impdecl\" \"topdecl\"]]}}"
    === ["canon.edn:4:66: a node of impdecl has no child of the rule topdecl"]
  problems ":reorderable [{:rule \"topdecls\" :within \"module\"}]" === ["canon.edn:4:44: a node of module has no child of the rule topdecls, so no set of that rule is within it"]
  problems ":reorderable [{:rule \"topdecls\" :within \"body\" :movable [[\"topdecl\" \"infixexp\"]]}]" === []

prop_aProjectSwitchesSetsOffAndOn :: Property
prop_aProjectSwitchesSetsOffAndOn = withTests 1 . property $ do
  case defaultTables of
    Left _ -> failure
    Right tables -> do
      let names extra = case parseConfig "canon.edn" (haskellProfile extra) of
            Right config -> either (\e -> [e]) (map (reorderableNameText . fst) . effectiveReorderable) (effectiveTable tables config "haskell")
            Left e -> [renderConfigError e]
      names ":reorderable {:topdecls false}" === ["impdecls", "decls", "decls_cls", "decls_inst"]
      names ":reorderable {:topdecls false :decls false :decls_cls false :decls_inst false :impdecls false}" === []
      names ":reorderable {:impdecls true :extra {:rule \"decls\"}}" === ["topdecls", "impdecls", "decls", "decls_cls", "decls_inst", "extra"]
      names ":reorderable [\"decls\"]" === ["topdecls", "impdecls", "decls", "decls_cls", "decls_inst"]
      case parseConfig "canon.edn" (haskellProfile ":reorderable {:topdecls {:fixed [\"topdecl\"] :why \"mine\"}}") of
        Right config -> case effectiveTable tables config "haskell" of
          Right e -> do
            [(reorderableItems r, reorderableWhy r, s) | (r, s) <- effectiveReorderable e, reorderableNameText r == "topdecls"] === [(Fixed [[plainStep (At "topdecl" 0 0)]], Just "mine", OverridesDefault)]
            effectiveReorderable e `seq` pure ()
          Left _ -> failure
        Left _ -> failure
      -- A set that is not there is reported at its name.
      case parseConfig "canon.edn" (haskellProfile ":reorderable {:topdeclz false}") of
        Right config -> case Map.lookup "haskell" (configLanguages config) of
          Just profile -> do
            let defaultSets = maybe [] (tableReorderable . defaultTable) (Map.lookup "haskell" tables)
            map (renderDecodeError "canon.edn") (switchOffErrors defaultSets (profileReorderable profile))
              === ["canon.edn:4:18: there is no set named topdeclz to switch off; the sets are topdecls, impdecls, decls, decls_cls, decls_inst"]
          Nothing -> failure
        Left _ -> failure

prop_theShapesOfReorderableAreRead :: Property
prop_theShapesOfReorderableAreRead = withTests 1 . property $ do
  let message t = either renderConfigError (const "accepted") (parseConfig "canon.edn" t)
  assert (isRight (parseConfig "canon.edn" (language ":reorderable [\"a\" :b {:rule \"c\" :name \"d\" :within \"e\" :movable [\"f\" [\"g\" \"h\"]] :clauses true :why \"w\"}]")))
  assert (isRight (parseConfig "canon.edn" (language ":reorderable {:a false :b true :c {:rule \"r\" :fixed [\"f\"]}}")))
  assert ("expected a vector or a map, found an integer" `T.isInfixOf` message (language ":reorderable 3"))
  assert ("the set a is written twice" `T.isInfixOf` message (language ":reorderable [\"a\" :a]"))
  assert (isRight (parseConfig "canon.edn" (language ":reorderable [{:rule \"a\" :movable [\"b\"] :fixed [{:rule \"c\" :has [\"d\" {:rule \"e\" :token \"t\"}]}] :attached [\"f\"]}]")))
  assert ("unknown key :tokn; did you mean :token?" `T.isInfixOf` message (language ":reorderable [{:rule \"a\" :fixed [{:rule \"c\" :tokn \"t\"}]}]"))
  assert ("a token condition names the text of a token" `T.isInfixOf` message (language ":reorderable [{:rule \"a\" :fixed [{:rule \"c\" :token \"\"}]}]"))
  assert ("missing :rule" `T.isInfixOf` message (language ":reorderable [{:rule \"a\" :fixed [{:token \"t\"}]}]"))
  assert ("unknown key :movble; did you mean :movable?" `T.isInfixOf` message (language ":reorderable [{:rule \"a\" :movble [\"b\"]}]"))
  assert ("a set names the :rule of its parent" `T.isInfixOf` message (language ":reorderable [{:movable [\"b\"]}]"))
  assert ("a path names at least one rule" `T.isInfixOf` message (language ":reorderable [{:rule \"a\" :movable [[]]}]"))
  assert ("expected false, true, or a map that describes the set, found a string" `T.isInfixOf` message (language ":reorderable {:a \"x\"}"))
  assert ("unknown key :name" `T.isInfixOf` message (language ":reorderable {:a {:name \"x\"}}"))
  assert (isRight (parseConfig "canon.edn" (language ":reorderable {:a {:rule \"r\"}}")))

prop_theReorderableDeclarationsHold :: Property
prop_theReorderableDeclarationsHold = withTests 1 . property $ do
  case defaultTables of
    Left _ -> failure
    Right tables -> do
      let sets k = maybe [] (tableReorderable . defaultTable) (Map.lookup k tables)
          names k = map reorderableNameText (sets k)
      -- Languages whose statement order is a meaning declare nothing.
      mapM_ (\k -> names k === []) ["python", "make", "clojure", "folio", "opaque"]
      -- A set with a reason says it, and a set that keeps part of its children says which.
      assert (all (\k -> all (\r -> reorderableWhy r /= Nothing) (sets k)) (Map.keys tables))
      names "haskell" === ["topdecls", "impdecls", "decls", "decls_cls", "decls_inst"]
      names "java" === ["imports", "types", "classBody", "enumBodyDeclarations", "recordBody", "interfaceBody"]
      -- Fields with initialisers stay in place: no class body of Java, C#, Kotlin, Scala or Groovy names one.
      let movedNames k = [stepRule n | r <- sets k, p <- reorderablePaths r, n <- p]
      mapM_ (\k -> assert (not (any (`elem` ["fieldDeclaration", "field_declaration", "propertyDeclaration", "property_declaration", "valDefinition", "varDefinition"]) (movedNames k)))) ["java", "csharp", "kotlin", "scala", "groovy"]
      assert ("methodDeclaration" `elem` movedNames "java")
      -- Clauses of one function are one unit wherever a set holds functions of a language that has clauses.
      mapM_ (\k -> assert (any reorderableClauses (sets k))) ["haskell", "elixir", "prolog", "javascript", "typescript"]
      assert (not (any ("macro" `isInfixOf`) (map T.unpack (movedNames "elixir"))))

prop_theTableIsPrinted :: Property
prop_theTableIsPrinted = withTests 1 . property $ do
  case defaultTables of
    Left _ -> failure
    Right tables -> case effectiveTable tables defaultConfig "haskell" of
      Left _ -> failure
      Right e -> do
        let text = renderEffective e
        assert ("fidelity of haskell, over the default of the haskell grammar" `T.isPrefixOf` text)
        assert (any ("code-block  changed" `T.isPrefixOf`) (T.lines text))
        assert ("reorderable:\n  topdecls (default): the children of topdecls, all but infixexp" `T.isInfixOf` text)
        -- The columns are aligned: every row has its outcome at the same column.
        let rows = takeWhile (not . T.null) (drop 2 (T.lines text))
            outcomeColumns = Set.fromList [T.length (T.takeWhile (/= ' ') l) + T.length (T.takeWhile (== ' ') (T.dropWhile (/= ' ') l)) | l <- rows]
        Set.size outcomeColumns === 1
        assert (isRight (readEdnValue (effectiveEdn e)))
        Aeson.decode (Aeson.encode (effectiveJson e)) === Just (effectiveJson e)

prop_aStepMayCarryACondition :: Property
prop_aStepMayCarryACondition = withTests 1 . property $ do
  case defaultTables of
    Left e -> annotate (show e) >> failure
    Right tables -> do
      let sets k = maybe [] (tableReorderable . defaultTable) (Map.lookup k tables)
          conditions k = [s | r <- sets k, p <- reorderablePaths r, s <- p, stepConditional s]
          tokens k = [atText t | s <- conditions k, Just t <- [stepToken s]] ++ [atText t | s <- conditions k, Just h <- [stepHas s], x <- h, Just t <- [stepToken x]]
      -- Go: a function named init stays; Rust: a module marked macro_use stays; F#: member val stays.
      tokens "golang" === ["init"]
      tokens "rust" === ["macro_use", "macro_use"]
      tokens "fsharp" === ["val"]
      -- Scala: an end marker is attached to the definition before it, in all three sets.
      [map stepRule p | r <- sets "scala", p <- reorderableAttached r] === [["topStat", "endMarker"], ["topStat", "endMarker"], ["templateStat", "endMarker"]]
      -- A set may carry both: the member definitions move, except a member val.
      assert (any (\r -> case reorderableItems r of { MovableExcept _ _ -> True; _ -> False }) (sets "fsharp"))
      -- The condition is shown in the text, the EDN and the JSON of describe.
      case effectiveTable tables defaultConfig "go" of
        Right e -> do
          let text = renderEffective e
          assert ("functionDecl that has declaredName with the token \"init\"" `T.isInfixOf` text)
          assert (":token \"init\"" `T.isInfixOf` effectiveEdn e)
          assert (isRight (readEdnValue (effectiveEdn e)))
        Left _ -> failure
      case effectiveTable tables defaultConfig "scala" of
        Right e -> assert ("endMarker stays with the child before it" `T.isInfixOf` renderEffective e)
        Left _ -> failure

prop_conditionsAreCheckedAndUnsupportedClauseSetsAreHeld :: Property
prop_conditionsAreCheckedAndUnsupportedClauseSetsAreHeld = withTests 1 . property $ do
  loaded <- evalIO (loadInterpreter "grammars/rust/canonically_commented/RustLexer.g4" "grammars/rust/canonically_commented/RustParser.g4")
  let rustProfile extra = "{:languages\n {:rust\n  {:extensions [\".rs\"] :lexer \"grammars/rust/canonically_commented/RustLexer.g4\" :parser \"grammars/rust/canonically_commented/RustParser.g4\" :start \"crate\"\n   " <> extra <> "}}}"
      problems extra = case (loaded, parseConfig "canon.edn" (rustProfile extra)) of
        (Right i, Right config) -> case Map.lookup "rust" (configLanguages config) of
          Just profile -> [renderDecodeError "canon.edn" e | ReorderOn r <- profileReorderable profile, e <- checkReorderable (parserRules i) r]
          Nothing -> ["no profile"]
        (_, Left e) -> [renderConfigError e]
        (Left e, _) -> [T.pack (show e)]
  -- A token of a rule that writes literals is one of them, and the nearest is suggested.
  problems ":reorderable {:m {:rule \"module\" :fixed [[\"itemPrefix\" {:rule \"macroExportAttribute\" :token \"macro_exportt\"}]]}}"
    === ["canon.edn:4:96: a node of macroExportAttribute has no token \"macro_exportt\"; its tokens are \"#\", \"[\", \"]\", \"macro_export\"; did you mean \"macro_export\"?"]
  assert (null (problems ":reorderable {:m {:rule \"module\" :fixed [[\"itemPrefix\" {:rule \"macroExportAttribute\" :token \"macro_export\"}]]}}"))
  -- A rule that refers to no token has no token to name.
  assert (any ("has no token of its own" `T.isInfixOf`) (problems ":reorderable {:m {:rule \"module\" :fixed [{:rule \"item\" :token \"fn\"}]}}"))
  -- A has path is walked: each rule must be a child of the one before, and a condition inside it is checked.
  assert (any ("a node of module has no child of the rule visItem" `T.isInfixOf`) (problems ":reorderable {:m {:rule \"module\" :fixed [{:rule \"item\" :has [\"visItem\" \"module\" \"visItem\"]}]}}"))
  assert (any ("a node of item has no child of the rule itemPrefix" `T.isInfixOf`) (problems ":reorderable {:m {:rule \"module\" :fixed [{:rule \"item\" :has [\"itemPrefix\"]}]}}"))
  -- A clause set the profile does not support is held: the profile names units and none merges the clauses.
  case defaultTables of
    Left _ -> failure
    Right tables -> do
      let prolog units = "{:languages {:prolog {:extensions [\".pl\"] :grammar \"g\" :start \"p_text\" " <> units <> "}}}"
          held extra = case parseConfig "canon.edn" (prolog extra) of
            Right config -> either (const Map.empty) effectiveHeld (effectiveTable tables config "prolog")
            Left _ -> Map.fromList [("error", "parse")]
          unit merge = ":units [{:rule \"predicateClause\" :kind \"clause\" :name {:rule \"atom\"} :required true" <> merge <> "}]"
      held "" === Map.empty
      Map.keys (held (unit "")) === ["p_text"]
      held (unit " :merge-clauses true") === Map.empty
      -- The held set is said in describe, and a set the project writes is an error at its name.
      case parseConfig "canon.edn" (prolog (unit "" <> " :reorderable {:mine {:rule \"p_text\" :clauses true :movable [\"item\"]}}")) of
        Right config -> case effectiveTable tables config "prolog" of
          Right e -> do
            assert ("held: the profile names units and none merges the clauses of item" `T.isInfixOf` renderEffective e)
            map (renderDecodeError "canon.edn") (fst (heldMessages e)) === ["canon.edn:1:172: the set mine has :clauses true and the profile names units and none merges the clauses of item (a unit rule with :merge-clauses true), so a formatter must not reorder this set"]
            assert (any ("info: the default set p_text of prolog has :clauses true" `T.isPrefixOf`) (snd (heldMessages e)))
          Left _ -> failure
        Left _ -> failure
