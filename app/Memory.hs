-- | Measures what one file costs in memory: the lossless green tree, and the matcher's forest built
-- from it. Run it with @+RTS -T@ from a project directory that owns the file's language:
-- @canon-memory green|forest [PROJECT-DIR] FILE@. It prints the file's characters, the live heap in bytes while
-- the tree is held after a major collection, the bytes per character, and the run's peak residency.
-- ref:DEC-parser-memory
module Main (main) where

import Canon.Antlr4.Interpret (readSourceFile)
import Canon.Config (Config (..))
import Canon.IR.Build (Built (..))
import Canon.IR.Green (Green, hashHex, presentationHash, semanticHash)
import Canon.IR.Load (greenOfText)
import Canon.Match.Tree (Forest, forestOfRaw, forestSize, rawOfGreen)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), loadProject, projectInterpreters)
import Control.Exception (evaluate)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (die)
import System.Mem (performMajorGC)

-- | Reads the command line and measures the file it names, or says how to use it.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode, path] | mode `elem` ["green", "forest"] -> run mode "." path
    [mode, project, path] | mode `elem` ["green", "forest"] -> run mode project path
    _ -> die "usage: canon-memory (green|forest) [PROJECT-DIR] FILE +RTS -T"

-- | Builds the tree of a file in a project directory, in the mode given, and prints what it cost.
run :: String -> FilePath -> FilePath -> IO ()
run mode directory path = do
  loaded <- loadProject directory
  project <- either (const (die "no project here")) pure loaded
  interpreters <- projectInterpreters project
  source <- readSourceFile path
  (lang, profile) <- maybe (die "no language profile for this file") pure (profileForPath (configLanguages (projectConfig project)) path)
  interpreter <- case Map.lookup lang interpreters of
    Just (Right i) -> pure i
    _ -> die "language not loaded"
  start <- getCPUTime
  built <- either (die . T.unpack) pure (greenOfText interpreter lang profile path path source)
  let green = builtGreen built
  _ <- evaluate (length (builtUntagged built))
  size <- evaluate (T.length (T.pack (hashHex (presentationHash green))) + T.length (T.pack (hashHex (semanticHash green))))
  _ <- evaluate size
  held <- case mode of
    "green" -> do
      performMajorGC
      live <- liveBytes
      holdGreen green
      pure live
    _ -> do
      let forest = forestOfGreen path green
      n <- evaluate (forestSize forest)
      holdForest forest n
      performMajorGC
      live <- liveBytes
      holdForest forest n
      pure live
  end <- getCPUTime
  stats <- getRTSStats
  let chars = T.length source
  putStrLn
    ( unwords
        [ path
        , "chars", show chars
        , "live", show held
        , "bytes/char", show (held `div` fromIntegral (max 1 chars))
        , "max-live", show (max_live_bytes stats)
        , "max-mem", show (max_mem_in_use_bytes stats)
        , "cpu-s", show ((end - start) `div` 1000000000000)
        ]
    )

-- | The matcher's forest of a green tree, in a function of its own so that the raw tree it passes
-- through is garbage when it returns.
forestOfGreen :: FilePath -> Green -> Forest
forestOfGreen path green = forestOfRaw [(path, fst (rawOfGreen 0 green))]
{-# NOINLINE forestOfGreen #-}

-- | The live bytes after the last collection.
liveBytes :: IO Integer
liveBytes = toInteger . gcdetails_live_bytes . gc <$> getRTSStats

-- | Keeps a tree alive up to this point, so that a collection before it counts the tree.
holdGreen :: Green -> IO ()
holdGreen g = evaluate g >> pure ()

-- | Keeps a forest alive up to this point.
holdForest :: Forest -> Int -> IO ()
holdForest f n = evaluate (forestSize f + n) >> pure ()
