-- | A fidelity table says, for each kind of value, what a format does to it, and which sets of
-- siblings may be reordered. The tables canon ships must cover every grammar it ships, in the layout
-- canon writes, naming only rules the grammars have; a table a project writes is checked where it is
-- written, and merged over the default. ref:DEC-fidelity-tables
module Canon.FidelityTest (tests) where

import Canon.Antlr4.Interpret (loadCombinedInterpreter, loadInterpreter)
import Canon.Config (defaultConfig, renderConfigError)
import Canon.Config.Read (parseConfig)
import Canon.Edn.Decode (renderDecodeError)
import Canon.Edn.Print (printEdn)
import Canon.Edn.Value (Problem (..), readEdnLocated, readEdnValue)
import Canon.Fidelity
import Canon.Fidelity.Defaults
import Canon.Fidelity.Describe
import Canon.Profile (GrammarSource (..))
import qualified Data.Aeson as Aeson
import Data.Either (isRight)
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
    , testProperty "an opaque file keeps its text and refuses every other kind, and edn refuses a code block" prop_theClaimsThatMustHold
    , testProperty "a mistake in a table is reported where it is, with the nearest name where one is close" prop_aMistakeInATableIsReportedWhereItIs
    , testProperty "a project's table is merged over the default, kind by kind" prop_aProjectTableIsMergedOverTheDefault
    , testProperty "an unknown language is an error that suggests the nearest" prop_anUnknownLanguageIsAnError
    , testProperty "an unknown reorderable rule is reported at its name in canon.edn" prop_anUnknownReorderableRuleIsReportedWhereItIs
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
        loaded <- case source of
          CombinedGrammarFile g -> loadCombinedInterpreter g
          SplitGrammarFiles l p -> loadInterpreter l p
        pure $ case loaded of
          Left e -> [T.unpack key ++ ": " ++ show e]
          Right i -> [T.unpack (key <> ": " <> reorderableRule r) | r <- rs, Set.notMember (reorderableRule r) (parserRuleNames i)]

prop_theClaimsThatMustHold :: Property
prop_theClaimsThatMustHold = withTests 1 . property $ do
  case defaultTables of
    Left e -> annotate (show e) >> failure
    Right tables -> do
      let outcomes k = maybe Map.empty (tableOutcomes . defaultTable) (Map.lookup k tables)
      Map.lookup (Core KindText) (outcomes "opaque") === Just RoundTrip
      [k | (Core k, o) <- Map.toList (outcomes "opaque"), k /= KindText, o /= Refused] === []
      Map.lookup (Core KindCodeBlock) (outcomes "edn") === Just Refused
      Map.lookup (Core KindCodeBlock) (outcomes "yaml") === Just Refused
      [r | (_, Changed r) <- Map.toList (outcomes "haskell"), T.null (T.strip r)] === []
      fmap (tableReorderable . defaultTable) (Map.lookup "haskell" tables) === Just [Reorderable "topdecls"]
      fmap (tableReorderable . defaultTable) (Map.lookup "edn" tables) === Just [Reorderable "mapForm"]
      fmap (tableReorderable . defaultTable) (Map.lookup "yaml" tables) === Just [Reorderable "blockMapping"]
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
  assert ("expected :round-trip, :refused, or {:changed \"rule\"}, found a string" `T.isInfixOf` message (language ":fidelity {:text \"x\"}"))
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
        map fst (effectiveReorderable e) === [Reorderable "topdecls", Reorderable "imports"]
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

prop_anUnknownReorderableRuleIsReportedWhereItIs :: Property
prop_anUnknownReorderableRuleIsReportedWhereItIs = withTests 1 . property $ do
  loaded <- evalIO (loadInterpreter "grammars/haskell/canonically_commented/HaskellLexer.g4" "grammars/haskell/canonically_commented/HaskellParser.g4")
  let text = "{:languages\n {:haskell\n  {:reorderable [\"topdecls\" \"topdecl\" :topdeclz]}}}"
  case (loaded, readEdnLocated text) of
    (Right i, Right [loc]) -> do
      let found = projectReorderableLocs loc "haskell"
          errors = reorderableErrors (parserRuleNames i) found
      map fst found === ["topdecls", "topdecl", "topdeclz"]
      map (renderDecodeError "canon.edn") errors === ["canon.edn:3:39: unknown rule topdeclz in the grammar of the language; did you mean topdecl?"]
    _ -> failure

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
        assert ("reorderable: topdecls (default)" `T.isInfixOf` text)
        -- The columns are aligned: every row has its outcome at the same column.
        let rows = takeWhile (not . T.null) (drop 2 (T.lines text))
            outcomeColumns = Set.fromList [T.length (T.takeWhile (/= ' ') l) + T.length (T.takeWhile (== ' ') (T.dropWhile (/= ' ') l)) | l <- rows]
        Set.size outcomeColumns === 1
        assert (isRight (readEdnValue (effectiveEdn e)))
        Aeson.decode (Aeson.encode (effectiveJson e)) === Just (effectiveJson e)
