-- | Measures what one file costs in memory: the lossless tree, and the matcher's forest built from
-- it. Run it with @+RTS -T@ from a project directory that owns the file's language:
-- @canon-memory parse|green|forest|phases [PROJECT-DIR] FILE@. Mode parse stops once the parser has made
-- its events, so what the tree builder adds to the peak is the difference of two runs. It prints
-- the file's characters, the live heap in bytes while the tree is held after a major collection,
-- the bytes per character, the peak of live data, and the run's peak residency, and for the tree
-- the size of each array. Mode phases prints the cost of each phase of the file's tree, in bytes, bytes a
-- character and bytes a node, from lexing to the node mapping, with the floor and the aims of DEC-memory-target;
-- run it with @+RTS -T -F1.05@ so that the peak of the recognizer's table is seen. ref:DEC-parser-memory
-- ref:DEC-data-oriented-tree ref:DEC-memory-target
module Main (main) where

import Canon.Antlr4.Interpret (readSourceFile)
import Canon.Config (Config (..))
import Canon.Memory (measureBreakdown, renderBreakdown)
import Canon.IR.Build (Built (..))
import Canon.IR.Green (Green (..))
import qualified Canon.IR.Tree as Tree
import Canon.IR.Load (greenOfText)
import Canon.Match.Forest (Forest, bytesPerNode, fromRaws, size)
import Canon.Match.Tree (rawOfGreen)
import Canon.Antlr4.Interpret (Interpreter, interpretEventsResilient, renderInterpretError, treeSourceEvents)
import Canon.Profile (Profile (..), UnitRule (..), profileForPath)
import Control.Monad (when)
import Canon.Project (Project (..), loadProject, projectInterpreters)
import Control.Exception (evaluate)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (die, exitSuccess)
import System.Mem (performMajorGC)

-- | Reads the command line and measures the file it names, or says how to use it.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode, path] | mode `elem` modes -> run mode "." path
    [mode, project, path] | mode `elem` modes -> run mode project path
    _ -> die "usage: canon-memory (parse|green|forest|phases) [PROJECT-DIR] FILE +RTS -T -F1.05"
  where
    modes = ["parse", "green", "forest", "phases"]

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
  when (mode == "phases") $ do
    measured <- measureBreakdown interpreter lang profile path source
    either (die . T.unpack) (putStr . renderBreakdown) measured
    exitSuccess
  start <- getCPUTime
  when (mode == "parse") (measureParse interpreter profile path source)
  built <- either (die . T.unpack) pure (greenOfText interpreter lang profile path path source)
  let green = builtGreen built
  _ <- evaluate (length (builtUntagged built))
  _ <- evaluate (case green of Green t _ -> Tree.tokenCount t)
  held <- case mode of
    "green" -> do
      performMajorGC
      live <- liveBytes
      holdGreen green
      pure live
    _ -> do
      let forest = forestOfGreen path green
      n <- evaluate (size forest)
      holdForest forest n
      performMajorGC
      live <- liveBytes
      holdForest forest n
      putStrLn (unwords ["forest: nodes", show n, "column bytes a node", show bytesPerNode])
      pure live
  end <- getCPUTime
  stats <- getRTSStats
  case green of
    Green t _ ->
      putStrLn
        ( unwords
            [ "tree: nodes"
            , show (Tree.nodeCount t)
            , "tokens"
            , show (Tree.tokenCount t)
            , concat ["; " ++ name ++ " " ++ show n ++ " entries " ++ show bytes ++ " bytes" | (name, n, bytes) <- Tree.storageSizes t]
            ]
        )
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

-- | Parses a file and stops with its events held, for the peak of the parse alone.
measureParse :: Interpreter -> Profile -> FilePath -> T.Text -> IO ()
measureParse interpreter profile path source = do
  (_, treeSource, _) <- either (die . T.unpack . renderInterpretError) pure (interpretEventsResilient Nothing interpreter (map unitRuleName (profileUnits profile)) (profileStart profile) path source)
  let (_, toks) = treeSourceEvents treeSource
  _ <- evaluate (length toks)
  performMajorGC
  live <- liveBytes
  _ <- evaluate (length toks)
  stats <- getRTSStats
  putStrLn (unwords [path, "parse-only chars", show (T.length source), "live", show live, "max-live", show (max_live_bytes stats), "max-mem", show (max_mem_in_use_bytes stats)])
  exitSuccess

-- | The matcher's forest of a green tree, in a function of its own so that the raw tree it passes
-- through is garbage when it returns.
forestOfGreen :: FilePath -> Green -> Forest
forestOfGreen path green = fst (fromRaws [(path, fst (rawOfGreen 0 green))] [])
{-# NOINLINE forestOfGreen #-}

-- | The live bytes after the last collection.
liveBytes :: IO Integer
liveBytes = toInteger . gcdetails_live_bytes . gc <$> getRTSStats

-- | Keeps a tree alive up to this point, so that a collection before it counts the tree.
holdGreen :: Green -> IO ()
holdGreen g = evaluate g >> pure ()

-- | Keeps a forest alive up to this point.
holdForest :: Forest -> Int -> IO ()
holdForest f n = evaluate (size f + n) >> pure ()
