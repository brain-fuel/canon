-- | The registry must read and validate keys.
module Canon.RegistryTest (tests) where

import Canon.Config
import Canon.Config.Read (readConfigFile)
import Canon.Model.Gen (genConfig, genRegistry)
import Canon.Model.Id (ReferenceKey (..))
import Canon.Edn.Print (printEdn)
import Canon.Model.Yaml (decodeSorted, encodeSorted)
import Canon.Registry
import Canon.Version (canonVersion)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Hedgehog (Property, assert, evalIO, forAll, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "registry and config"
    [ testProperty "registry edn round trip" registryRoundTrip
    , testProperty "a registry of before canon 0.4.0 reads with its keys in the new form" legacyRegistryReads
    , testProperty "config yaml round trip" configRoundTrip
    , testProperty "every reference kind reads from its text" kindsRead
    , testProperty "the repository registry loads" repositoryRegistryLoads
    , testProperty "the repository config loads" repositoryConfigLoads
    ]

registryRoundTrip :: Property
registryRoundTrip = property $ do
  r <- forAll genRegistry
  parseRegistry (printEdn (registryToValue r)) === Right r

legacyRegistryReads :: Property
legacyRegistryReads = withTests 1 $ property $ do
  let old = "REQ-a:\n  kind: requirement\n  locator: l\n  title: t\nBSD-3-Clause:\n  kind: license\n  locator: l\n  title: t\n"
  fmap (Map.keys . registryEntries) (decodeSorted old) === Right [ReferenceKey "BSD-3-Clause", ReferenceKey "req/a"]

configRoundTrip :: Property
configRoundTrip = property $ do
  c <- forAll genConfig
  decodeSorted (encodeSorted c) === Right c

-- Projects cite code and documentation as well as papers and articles.
kindsRead :: Property
kindsRead = withTests 1 $ property $ do
  let words' = ["article", "paper", "ticket", "requirement", "package", "discussion", "license", "video", "code", "documentation"]
      entry w = "{:ref/k {:kind :" <> w <> " :locator \"l\" :title \"t\"}}"
      kindOf w = fmap (fmap referenceKind . lookupReference (ReferenceKey "k")) (parseRegistry (entry w))
  fmap kindOf words' === fmap (Right . Just) [minBound .. maxBound]

repositoryRegistryLoads :: Property
repositoryRegistryLoads = withTests 1 $ property $ do
  result <- evalIO (readRegistryFile defaultRegistryFileName)
  case result of
    Left err -> fail (show err)
    Right registry -> do
      assert (Map.size (registryEntries registry) >= 4)
      fmap referenceKind (lookupReference (ReferenceKey "warth-2008") registry) === Just Paper

repositoryConfigLoads :: Property
repositoryConfigLoads = withTests 1 $ property $ do
  result <- evalIO (readConfigFile configFileName)
  case result of
    Left err -> fail (show err)
    Right config -> do
      configRegistry config === defaultRegistryFileName
      -- canon assesses itself at its own version
      configVersion config === Just (T.pack canonVersion)
