-- | The extraction of units over events must find exactly the units the extraction over a parse
-- tree found: every file of the corpus, canon's own sources and the Haskell sources of LawSpec are
-- read both ways, and the unit tree, the decisions, the unbound spans and the hidden ids must be
-- equal. ref:DEC-event-parser
module Canon.Extract.OracleTest (tests) where

import Canon.Antlr4.Interpret (Interpreter (..), interpretEventsResilient, readSourceFile, treeOfSource, treeSourceEvents)
import Canon.Config (Config (..))
import Canon.Extract.Grammar (alternativePlans, exportLabelsDeclared, unitsFromEvents)
import qualified Canon.Extract.GrammarOracle as Oracle
import Canon.IR.GreenTest (corpusProjects)
import Canon.Profile (Profile (..), UnitRule (..), profileForPath)
import Canon.Project (Project (..), loadProject, projectFiles, projectInterpreters)
import Canon.Walk (Walked (..), findSupportedFiles)
import Control.Monad (forM)
import Data.List (isPrefixOf, nub)
import Data.Text (Text)
import qualified Data.Map.Strict as Map
import Hedgehog (Property, annotate, evalIO, failure, property, withTests, (===))
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, pathIsSymbolicLink)
import System.FilePath (makeRelative, normalise, takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "extraction over events"
    [testProperty "finds the units the extraction over a parse tree finds, on every file of the corpus" prop_findsTheUnitsTheExtractionOverAParseTreeFindsOnEveryFileOfTheCorpus]

-- | The LawSpec checkout whose Haskell sources are read, when it is there.
lawspecRoot :: FilePath
lawspecRoot = "../../lawspec"

prop_findsTheUnitsTheExtractionOverAParseTreeFindsOnEveryFileOfTheCorpus :: Property
prop_findsTheUnitsTheExtractionOverAParseTreeFindsOnEveryFileOfTheCorpus = withTests 1 . property $ do
  projects <- evalIO corpusProjects
  fromProjects <- evalIO (concat <$> mapM compareProject projects)
  fromLawspec <- evalIO compareLawspec
  let results = fromProjects ++ fromLawspec
      differing = [p | (p, False) <- results]
  evalIO (putStrLn ("unit extraction oracle: " ++ show (length results) ++ " files compared, " ++ show (length differing) ++ " differ"))
  annotate (unlines (take 20 differing))
  differing === []
  if length results > 100 then pure () else failure

-- | Compares the two extractions on every file of a project that a language profile owns.
compareProject :: FilePath -> IO [(FilePath, Bool)]
compareProject dir = do
  loaded <- loadProject dir
  case loaded of
    Left _ -> pure []
    Right project -> do
      interpreters <- projectInterpreters project
      walked <- projectFiles project Nothing
      grammars <- if dir == "." then findSupportedFiles [] "grammars" else pure []
      fmap concat . forM (nub (walkedFiles walked ++ grammars)) $ \path -> case profileForPath (configLanguages (projectConfig project)) path of
        Nothing -> pure []
        Just (lang, profile) -> case Map.lookup lang interpreters of
          Just (Right interpreter) -> compareFile interpreter lang profile (makeRelative (normalise dir) (normalise path)) path
          _ -> pure []

-- | LawSpec's Haskell sources, read through canon's own Haskell interpreter.
compareLawspec :: IO [(FilePath, Bool)]
compareLawspec = do
  present <- doesDirectoryExist lawspecRoot
  if not present
    then pure []
    else do
      loaded <- loadProject "."
      case loaded of
        Left _ -> pure []
        Right project -> do
          interpreters <- projectInterpreters project
          files <- haskellFiles lawspecRoot
          case (Map.lookup "haskell" interpreters, profileForPath (configLanguages (projectConfig project)) "x.hs") of
            (Just (Right interpreter), Just (lang, profile)) ->
              concat <$> forM files (\f -> compareFile interpreter lang profile (makeRelative lawspecRoot f) f)
            _ -> pure []

-- | Every .hs file below a directory, except the hidden and build directories and symbolic links.
haskellFiles :: FilePath -> IO [FilePath]
haskellFiles dir = do
  names <- listDirectory dir
  fmap concat . forM names $ \name -> do
    let path = dir </> name
    link <- pathIsSymbolicLink path
    isFile <- doesFileExist path
    if link || "." `isPrefixOf` name || name `elem` ["dist-newstyle", "node_modules", "_build"]
      then pure []
      else
        if isFile
          then pure [path | takeExtension name == ".hs"]
          else haskellFiles path

-- | Reads one file both ways and says whether the two extractions agree.
compareFile :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> IO [(FilePath, Bool)]
compareFile interpreter language profile idPath path = do
  source <- readSourceFile path
  pure $ case interpretEventsResilient Nothing interpreter (map unitRuleName (profileUnits profile)) (profileStart profile) path source of
    Left _ -> []
    Right (_, treeSource, _) ->
      let parser = interpreterParser interpreter
          plans = alternativePlans parser
          exports = exportLabelsDeclared parser
          tree = treeOfSource treeSource
          old = Oracle.unitsFromTree language profile plans exports idPath path source tree
          (events, toks) = treeSourceEvents treeSource
          new = unitsFromEvents language profile plans exports idPath path source events toks
       in [(path, old == new)]
