-- | The floor of DEC-memory-target for the parser: the highest live heap of a parse, above what is held
-- before it, may not exceed what the language's grammar costs and a hundred bytes for each character of the
-- file, which is that a character adds at most a hundred bytes to it: the test parses canon's own parser module (real code: 39 bytes a
-- character today) repeated twice and four times, each in a copy of the executable. The runtime keeps one maximum for a whole process and the other tests would set it, so the file is
-- measured by a copy of this executable that runs nothing else: 'probe' is what that copy runs, asked for on
-- the command line before the suite starts. The aims (24 bytes a character, a held tree of 8, a grammar of
-- 2 MB, a forest of 24 bytes a node) are reported by canon-memory and are not tested here. ref:DEC-memory-target
module Canon.MemoryTest (tests, probe) where

import Canon.Config (Config (..))
import Canon.Memory (peakOfParse)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), loadProject, projectInterpreters)
import Canon.Scratch (withScratch)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hedgehog (Property, assert, evalIO, property, withTests)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), die)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests = testGroup "memory" [testProperty "a character adds at most a hundred bytes to the peak of a parse" parseFloor]

-- Canon's own parser module with its body repeated, which is real code long enough that its peak is above everything
-- the process did before the parse (loading the grammars is what sets the runtime's maximum for a short file).
repeated :: Int -> T.Text -> T.Text
repeated count source = T.unlines (header ++ concat (replicate count ("" : body)))
  where
    ls = T.lines source
    (header, body) = splitAt (1 + last [i | (i, l) <- zip [0 :: Int ..] ls, "import " `T.isPrefixOf` l]) ls

-- What a copy of the executable says of one file: the peak of its parse above what was held, and the characters.
measured :: FilePath -> T.Text -> IO (Integer, Integer)
measured path source = do
  TIO.writeFile path source
  self <- getExecutablePath
  (code, out, err) <- readProcessWithExitCode self ["--memory-probe", path, "+RTS", "-T", "-F1.05", "-N1", "-I0", "-RTS"] ""
  case (code, map words (lines out)) of
    (ExitSuccess, [["peak", p, "baseline", _]]) -> pure (read p, fromIntegral (T.length source))
    _ -> fail (out ++ err)

-- The floor: from the half of a file to the whole, the peak of a parse grows by at most a hundred bytes for each
-- character added, which is the same as the peak being the grammar's cost and a hundred bytes a character.
parseFloor :: Property
parseFloor = withTests 1 $ property $ do
  (slope, whole, half) <- evalIO $ withScratch "memory" $ \dir -> do
    source <- TIO.readFile "src/Canon/Antlr4/Parse.hs"
    (small, smallChars) <- measured (dir </> "Two.hs") (repeated 2 source)
    (large, largeChars) <- measured (dir </> "Four.hs") (repeated 4 source)
    pure (fromIntegral (large - small) / fromIntegral (largeChars - smallChars) :: Double, large, small)
  evalIO (putStrLn (concat ["parse peak ", show half, " bytes for two copies of canon's parser, ", show whole, " for four: ", show slope, " bytes a character"]))
  assert (slope <= 100)

-- | What the copy of the executable runs: parses one file of the project in the working directory and writes the
-- highest live heap of the parse above what was held before it, and exits with failure when it cannot.
probe :: FilePath -> IO ()
probe path = do
  loaded <- loadProject "."
  project <- either (const (die "no project here")) pure loaded
  interpreters <- projectInterpreters project
  source <- TIO.readFile path
  (lang, profile) <- maybe (die "no language profile for this file") pure (profileForPath (configLanguages (projectConfig project)) path)
  interpreter <- case Map.lookup lang interpreters of
    Just (Right i) -> pure i
    _ -> die "language not loaded"
  result <- peakOfParse interpreter profile path source
  case result of
    Left err -> die (T.unpack err)
    Right (peak, baseline) -> putStrLn (unwords ["peak", show peak, "baseline", show baseline])
