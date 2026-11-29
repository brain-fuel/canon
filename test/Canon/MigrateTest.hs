-- | canon.edn is the one configuration file, and canon migrate converts the canon.yaml of before
-- canon 0.4.0 to it. A migration must say what the YAML said, in the YAML's order with its comments
-- above their entries, must remove canon.yaml only once the written file reads back as the same
-- configuration, and must change nothing the second time; a mistake in canon.edn must be reported
-- where it is. ref:dec/canon-edn-config
module Canon.MigrateTest (tests) where

import Canon.Config
import Canon.Config.Read (parseConfig, readConfigFile)
import Canon.Migrate
import Canon.Model.Gen (genProfile)
import Canon.Model.Yaml (encodeSorted)
import Canon.Fidelity (CoreKind (..), Outcome (..), ReorderEntry (..), ValueKind (..), bareReorderable)
import Canon.Profile (Profile (..))
import Canon.Project (Project (..), ProjectError (..), loadProject)
import Canon.Scratch (withScratch)
import Data.Aeson (object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hedgehog (Property, annotate, assert, evalIO, failure, forAll, property, withTests, (===))
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "migrate"
    [ testProperty "migrating a profile keeps every field of it" prop_migratingAProfileKeepsEveryFieldOfIt
    , testProperty "a migration keeps the order and the comments, removes canon.yaml, and changes nothing the second time" prop_aMigrationKeepsTheOrderAndTheCommentsAndIsIdempotent
    , testProperty "a check reports the change and makes none, and a canon.edn that differs is never overwritten" prop_aCheckMakesNoChangeAndADifferingCanonEdnIsNotOverwritten
    , testProperty "a directory with canon.yaml and no canon.edn fails, naming canon migrate" prop_aDirectoryWithOnlyCanonYamlFailsNamingMigrate
    , testProperty "a mistake in canon.edn is reported at its line and column, with a suggestion where one is close" prop_aMistakeInCanonEdnIsReportedWhereItIs
    , testProperty "a canon.yaml written as JSON, its words quoted, migrates, and canon.edn reads a word as a keyword or as a string" prop_aCanonYamlWrittenAsJsonMigrates
    , testProperty "a configuration held as JSON is written as a canon.edn that reads back as the profile it holds" prop_aConfigurationHeldAsJsonIsWrittenAsEdn
    , testProperty "the fidelity, reorderable, and ledger-order placeholders are read and their shape is checked" prop_thePlaceholdersAreReadAndTheirShapeIsChecked
    ]

yamlOf :: Text -> Profile -> BS.ByteString
yamlOf name profile = encodeSorted (object ["languages" .= object [Key.fromText name .= profile]])

prop_migratingAProfileKeepsEveryFieldOfIt :: Property
prop_migratingAProfileKeepsEveryFieldOfIt = property $ do
  profile <- forAll genProfile
  found <- evalIO $ withScratch "migrate-profile" $ \root -> do
    BS.writeFile (root </> "canon.yaml") (yamlOf "lang" profile)
    migrated <- migrateDirectory False root
    config <- readConfigFile (root </> "canon.edn")
    gone <- not <$> doesFileExist (root </> "canon.yaml")
    pure (migrated, config, gone)
  let (migrated, config, gone) = found
  annotate (show migrated)
  assert (case migrated of Converted {} -> True; _ -> False)
  assert gone
  fmap (Map.lookup "lang" . configLanguages) config === Right (Just profile)

prop_aConfigurationHeldAsJsonIsWrittenAsEdn :: Property
prop_aConfigurationHeldAsJsonIsWrittenAsEdn = property $ do
  profile <- forAll genProfile
  let json = object ["version" .= ("0.1.0" :: Text), "ignore" .= (["node_modules"] :: [Text]), "languages" .= object ["lang" .= profile], "kinds" .= object ["mutant" .= object ["unreviewed" .= ("open" :: Text)]]]
  case jsonConfigToEdn json of
    Left err -> annotate (T.unpack err) >> failure
    Right text -> do
      annotate (T.unpack text)
      fmap (Map.lookup "lang" . configLanguages) (located text) === Right (Just profile)
      fmap configIgnore (located text) === Right ["node_modules"]
      assert (T.isPrefixOf "{\n  :version \"0.1.0\"" text)

sampleYaml :: Text
sampleYaml =
  T.unlines
    [ "# The version this project was last assessed at."
    , "version: 0.3.0"
    , "registry: canonical_refs.yaml # the registry"
    , "ignore:"
    , "  - \"*.md\" # prose"
    , "  - \"!docs/**/*.md\""
    , "languages:"
    , "  # The Haskell profile."
    , "  haskell:"
    , "    extensions: [.hs]"
    , "    lexer: grammars/haskell/HaskellLexer.g4"
    , "    parser: grammars/haskell/HaskellParser.g4"
    , "    start: module"
    , "    comments: {line: \"--\", blockOpen: \"{-\", blockClose: \"-}\", directives: [\"#\"]}"
    , "kinds:"
    , "  test:"
    , "    pending: open"
    , "    good: closed"
    , "taxes:"
    , "  sign-off: opted-out"
    , "parity:"
    , "  current: [haskell]"
    ]

prop_aMigrationKeepsTheOrderAndTheCommentsAndIsIdempotent :: Property
prop_aMigrationKeepsTheOrderAndTheCommentsAndIsIdempotent = withTests 1 . property $ do
  found <- evalIO $ withScratch "migrate-sample" $ \root -> do
    TIO.writeFile (root </> "canon.yaml") sampleYaml
    first <- migrateDirectory False root
    text <- TIO.readFile (root </> "canon.edn")
    config <- readConfigFile (root </> "canon.edn")
    second <- migrateDirectory False root
    text' <- TIO.readFile (root </> "canon.edn")
    yamlLeft <- doesFileExist (root </> "canon.yaml")
    pure (first, text, config, second, text', yamlLeft)
  let (first, text, config, second, text', yamlLeft) = found
  annotate (T.unpack text)
  assert (case first of Converted {} -> True; _ -> False)
  second === NothingToMigrate
  text' === text
  assert (not yamlLeft)
  -- The keys are in the YAML's order, the comments are above their entries, and the names are kept.
  let keyLines = [T.takeWhile (/= ' ') (T.strip l) | l <- T.lines text, ":" `T.isPrefixOf` T.strip l, T.length l - T.length (T.stripStart l) == 2]
  take 7 keyLines === [":version", ":registry", ":ignore", ":languages", ":kinds", ":taxes", ":parity"]
  assert ("  ;; The version this project was last assessed at.\n  :version \"0.3.0\"" `T.isInfixOf` text)
  assert ("  ;; the registry\n  :registry" `T.isInfixOf` text && "  ;; prose\n  :ignore" `T.isInfixOf` text && "  ;; The Haskell profile.\n  :languages" `T.isInfixOf` text)
  assert (":block-open \"{-\"" `T.isInfixOf` text)
  case config of
    Left e -> annotate (show e) >> failure
    Right c -> do
      configTaxes c === Taxes TaxOptedOut
      Map.lookup "test" (configKinds c) === Just (Map.fromList [("pending", DispositionOpen), ("good", DispositionClosed)])
      Map.lookup "current" (configParity c) === Just ["haskell"]
      Map.keys (configLanguages c) === ["haskell"]

prop_aCheckMakesNoChangeAndADifferingCanonEdnIsNotOverwritten :: Property
prop_aCheckMakesNoChangeAndADifferingCanonEdnIsNotOverwritten = withTests 1 . property $ do
  found <- evalIO $ withScratch "migrate-check" $ \root -> do
    TIO.writeFile (root </> "canon.yaml") "version: 0.3.0\n"
    checked <- migrateDirectory True root
    wrote <- doesFileExist (root </> "canon.edn")
    TIO.writeFile (root </> "canon.edn") "{:version \"0.4.0\"}\n"
    differs <- migrateDirectory False root
    stillThere <- doesFileExist (root </> "canon.yaml")
    TIO.writeFile (root </> "canon.edn") "{:version \"0.3.0\"}\n"
    same <- migrateDirectory False root
    yamlGone <- not <$> doesFileExist (root </> "canon.yaml")
    pure (checked, wrote, differs, stillThere, same, yamlGone)
  let (checked, wrote, differs, stillThere, same, yamlGone) = found
  assert (case checked of Converted {} -> True; _ -> False)
  assert (not wrote)
  assert (case differs of Failed {} -> True; _ -> False)
  assert stillThere
  assert (case same of RemovedRedundant {} -> True; _ -> False)
  assert yamlGone

prop_aDirectoryWithOnlyCanonYamlFailsNamingMigrate :: Property
prop_aDirectoryWithOnlyCanonYamlFailsNamingMigrate = withTests 1 . property $ do
  loaded <- evalIO $ withScratch "migrate-legacy" $ \root -> do
    TIO.writeFile (root </> "canon.yaml") "version: 0.3.0\n"
    loadProject root
  case loaded of
    Left (ProjectConfigError err) -> do
      let message = renderConfigError err
      annotate (T.unpack message)
      assert ("canon migrate" `T.isInfixOf` message && "canon.yaml" `T.isInfixOf` message)
    Left other -> annotate (show other) >> failure
    Right project -> annotate (show (projectConfig project)) >> failure

-- | A canon.yaml written as one JSON object, as Rice's Tax's scaffolds are, quotes every word, so the
-- dispositions, the tax setting and the ledger order are strings after the conversion; canon.edn
-- reads them as it reads the keywords, and the migration of such a file succeeds.
-- ref:dec/canon-edn-config
prop_aCanonYamlWrittenAsJsonMigrates :: Property
prop_aCanonYamlWrittenAsJsonMigrates = withTests 1 . property $ do
  found <- evalIO $ withScratch "migrate-json" $ \root -> do
    TIO.writeFile (root </> "canon.yaml") "{\"version\": \"0.1.0\", \"kinds\": {\"mutant\": {\"unreviewed\": \"open\", \"needs-research\": \"deferred\"}}, \"taxes\": {\"sign-off\": \"opted-out\"}}\n"
    migrated <- migrateDirectory False root
    back <- readConfigFile (root </> "canon.edn")
    pure (migrated, back)
  let (migrated, back) = found
  assert (case migrated of Converted {} -> True; _ -> False)
  let kindsOf = either (const Nothing) (Map.lookup "mutant" . configKinds)
      keywordForm = either (const Nothing) Just (located "{:kinds {:mutant {:unreviewed :open :needs-research :deferred}}}")
  assert (kindsOf back /= Nothing)
  kindsOf back === maybe Nothing (Map.lookup "mutant" . configKinds) keywordForm
  either (const Nothing) (Just . taxSignOff . configTaxes) back === Just TaxOptedOut

located :: Text -> Either Text Config
located text = either (Left . renderConfigError) Right (parseConfig "canon.edn" text)

prop_aMistakeInCanonEdnIsReportedWhereItIs :: Property
prop_aMistakeInCanonEdnIsReportedWhereItIs = withTests 1 . property $ do
  located "{:version \"1\"\n :regsitry \"x\"}" === Left "canon.edn:2:2: unknown key :regsitry; did you mean :registry?"
  located "{:version \"1\"\n :ignore [\"a\" 3]}" === Left "canon.edn:2:15: expected a string, found an integer"
  located "{:kinds {:test {:pending :maybe}}}" === Left "canon.edn:1:26: unknown disposition :maybe; the dispositions are :open, :closed, :work, and :deferred"
  located "{:taxes {:sign-off :never}}" === Left "canon.edn:1:20: unknown tax setting :never; the settings are :paid and :opted-out"
  located "{:languages {:x {:extensions [\".x\"] :start \"s\" :lexer \"l\"}}}" === Left "canon.edn:1:17: a profile names either :grammar, or both :lexer and :parser"
  located "{:languages {:x {:extensions [\".x\"] :grammar \"g\" :start \"s\" :stat 1}}}" === Left "canon.edn:1:61: unknown key :stat; did you mean :start?"
  located "{:version \"1\"" `assertLocated` "canon.edn:1:"
  located "[1 2]" === Left "canon.edn:1:1: expected a map, found a vector"
  located "{:a 1} {:b 2}" === Left "canon.edn:1:8: a configuration is one map, but another value follows it"
  located "{:version nil}" === Right defaultConfig
  where
    assertLocated r prefix = either (\e -> assert (prefix `T.isPrefixOf` e)) (const failure) r

prop_thePlaceholdersAreReadAndTheirShapeIsChecked :: Property
prop_thePlaceholdersAreReadAndTheirShapeIsChecked = withTests 1 . property $ do
  let language extra = "{:languages {:x {:extensions [\".x\"] :grammar \"g\" :start \"s\" " <> extra <> "}}}"
  case located (language ":fidelity {:text :round-trip :prose {:changed \"wrapped\"} :link :refused} :reorderable [:imports \"fields\"]") of
    Right config -> case Map.lookup "x" (configLanguages config) of
      Just profile -> do
        profileFidelity profile === Map.fromList [(Core KindText, RoundTrip), (Core KindProse, Changed "wrapped"), (Core KindLink, Refused)]
        profileReorderable profile === [ReorderOn (bareReorderable "imports"), ReorderOn (bareReorderable "fields")]
      Nothing -> failure
    Left e -> annotate (T.unpack e) >> failure
  fmap configLedgerOrder (located "{:ledger-order :recency}") === Right LedgerRecency
  fmap configLedgerOrder (located "{}") === Right LedgerFanIn
  located "{:ledger-order :newest}" === Left "canon.edn:1:16: unknown ledger order :newest; the orders are :fan-in and :recency"
  located (language ":fidelity {:text :maybe}") === Left "canon.edn:1:78: unknown outcome :maybe; the outcomes are :round-trip, :refused, :not-applicable, and {:changed \"rule\"}"
  located (language ":reorderable 3") === Left "canon.edn:1:74: expected a vector or a map, found an integer"
