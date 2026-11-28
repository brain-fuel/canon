{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}
-- | What one file costs in memory, phase by phase, as `canon-memory phases` prints it and as the
-- floor test checks it. Every figure is the live heap in bytes after a major collection that
-- finds the phase's result held and the results of the phases before it released, so a phase is
-- measured by what it leaves, as dec/parser-memory measures; the one figure that is a peak, the
-- recognizer's table, is the highest live heap of the parse above what the parse leaves, and needs
-- the runtime to collect often, which is what @-F1.05@ asks of it (a collection each time the old
-- generation has grown by a twentieth). The run needs @+RTS -T@. The phases are the ones of the
-- plan of dec/memory-target: lexing, the recognizer's table, the events, the green columns, the
-- hashes, the matcher's forest and the node mapping. ref:dec/memory-target ref:dec/parser-memory
-- ref:dec/data-oriented-tree
module Canon.Memory
  ( Breakdown (..)
  , Row (..)
  , Aim (..)
  , measureBreakdown
  , peakOfParse
  , renderBreakdown
  , parsePeak
  , grammarCost
  , floorBytes
  , floorHolds
  , aims
  ) where

import Canon.Antlr4.Interpret (Interpreter (..), interpretEventsStream, renderInterpretError, treeSourceStream)
import Canon.Antlr4.Parse (Events)
import Canon.Antlr4.Token (Token (..))
import Canon.Antlr4.TokenStream (TokenStream, streamLength, streamOfTokens, streamTokens)
import Canon.IR.Build (Built (..))
import Canon.IR.Green (Green (..))
import Canon.IR.Load (greenOfText)
import qualified Canon.IR.Tree as Tree
import Canon.Match.Forest (Forest, fromRaws, size)
import Canon.Match.Gum (defaultThresholds, mapForests)
import Canon.Match.Mapping (mappedCount)
import Canon.Match.Tree (rawOfGreen)
import Canon.Profile (Profile (..), UnitRule (..))
import Control.Concurrent (forkIO, yield)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (evaluate, finally)
import Control.Monad (when)
import Data.List (foldl')
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import System.Mem (performMajorGC)

-- | One phase's cost: what it leaves held, and the counts it is divided by.
data Row = Row
  { rowName :: String
  , rowBytes :: Integer
  , rowPerNode :: Maybe (String, Int)
  -- ^ What the phase is divided by besides the characters: the kind of node it is counted in and how many.
  }

-- | What one file costs: its size and the cost of each phase, in the order the phases run.
data Breakdown = Breakdown
  { bdPath :: FilePath
  , bdChars :: Int
  , bdTokens :: Int
  , bdTreeNodes :: Int
  , bdForestNodes :: Int
  , bdLoaded :: Integer
  -- ^ The live heap before the file's language is first used: the source and every grammar loaded.
  , bdGrammarResident :: Integer
  -- ^ What the first use of the language leaves held, the grammar's text having become tables: it may be less than
  -- nothing, since the text is let go.
  , bdGrammarPeak :: Integer
  -- ^ What the language's grammar costs a parse, which is where the line through the peaks of the whole file and of its
  -- first half crosses the axis of no characters, and not less than the peak of a parse of an empty file.
  , bdSlope :: Double
  -- ^ The bytes a character adds to the peak of a parse, which is that line's slope: the k of the floor and the aim.
  , bdPeak :: Integer
  -- ^ The highest live heap of the parse, above the live heap held before it, which is the language's grammar built.
  , bdPeaks :: [(String, Integer)]
  -- ^ The same for the phases after it, each above what is held when it starts.
  , bdRows :: [Row]
  }

-- | A goal the plan sets that is reported and never enforced: a name, the figure measured and the figure aimed at,
-- in the unit named.
data Aim = Aim
  { aimName :: String
  , aimMeasured :: Double
  , aimGoal :: Double
  , aimUnit :: String
  }

-- | The live heap after a major collection.
settle :: IO Integer
settle = do
  performMajorGC
  toInteger . gcdetails_live_bytes . gc <$> getRTSStats

-- | Runs an action and says the highest live heap a major collection found while it ran. The runtime keeps only the
-- highest of the whole run, which the grammar's first use would set, so a thread of its own looks at each major
-- collection as it happens; with a collection each time the heap has grown a twentieth (@-F1.05@) it sees a peak to
-- within that. The heap before the action counts, so what the action adds is the peak less what was held.
peaking :: IO a -> IO (a, Integer)
peaking act = do
  top <- newIORef 0
  stop <- newIORef False
  done <- newEmptyMVar
  start <- getRTSStats
  _ <- forkIO (watch top stop (major_gcs start) `finally` putMVar done ())
  a <- act
  writeIORef stop True
  takeMVar done
  best <- readIORef top
  pure (a, best)

-- The watching thread: on each new major collection, the live heap it found, kept if it is the highest.
watch :: IORef Integer -> IORef Bool -> Word32 -> IO ()
watch top stop seen = do
  finished <- readIORef stop
  stats <- getRTSStats
  let now = major_gcs stats
      details = gc stats
  when (now /= seen && gcdetails_gen details == 1) (modifyIORef' top (max (toInteger (gcdetails_live_bytes details))))
  if finished then pure () else yield >> watch top stop now

-- | Makes a value, evaluates it with the function given, and measures the live heap with it held. The value is
-- returned so that a later phase can read it, and a caller that does not use it lets it go.
holding :: IO a -> (a -> IO Int) -> IO (a, Integer)
{-# NOINLINE holding #-}
holding make force = do
  a <- make
  before <- force a >>= evaluate
  live <- settle
  after <- force a >>= evaluate
  _ <- evaluate (before + after)
  pure (a, live)

-- | The highest live heap the runtime found while one file was parsed, above the live heap held when the parse began, and
-- the heap held then: for a process that does nothing else, which is how the floor test runs it, where the runtime's own
-- maximum is exactly the parse's (with @-F1.05@, @-N1@ and no idle collection the collections come at the same
-- allocations each run, so the figure does not depend on the load of the machine, as a watching thread's would).
peakOfParse :: Interpreter -> Profile -> FilePath -> Text -> IO (Either Text (Integer, Integer))
peakOfParse interpreter profile path source = do
  _ <- evaluate (T.length source)
  baseline <- settle
  (parsed, _) <- holding (pure (parsedOf interpreter profile path source)) forceParse
  stats <- getRTSStats
  _ <- evaluate (fromEnum (interpreterPreprocesses interpreter))
  pure (either Left (const (Right (toInteger (max_live_bytes stats) - baseline, baseline))) parsed)
  where
    forceParse r = case r of
      Left _ -> pure 0
      Right (events, allTokens, visible) -> evaluate events >> pure (streamLength allTokens + streamLength visible)

-- | The cost of each phase of one file, parsed with the interpreter, profile and path given. The file's language
-- is used once for nothing before the phases run, so that what its first use builds (the lexer's tables and the
-- parser's) is the grammar's cost and no phase's.
measureBreakdown :: Interpreter -> Text -> Profile -> FilePath -> Text -> IO (Either Text Breakdown)
measureBreakdown interpreter lang profile path source = do
  _ <- evaluate (T.length source)
  -- The interpreter and the profile are kept in a cell that is read at the end, so that no collection finds them garbage
  -- once the last phase that names them is done, which would make the phases after it look cheaper than they are.
  kept <- newIORef (interpreter, profile)
  loadedBefore <- settle
  -- The language is used once on a file of no characters, so that what its first use builds (the lexer's tables,
  -- the parser's, and what the grammar's text becomes) is the grammar's, and the highest the heap reached then
  -- above what it was before is what the grammar costs a parse. A grammar that does not take an empty file is
  -- warmed by the first line of the file instead.
  (_, emptyPeak) <- peaking (holding (pure (parsedOf interpreter profile path "")) forceParse)
  warmed <- case parsedOf interpreter profile path "" of
    Right _ -> pure True
    Left _ -> pure False
  _ <- if warmed then pure () else () <$ holding (pure (parsedOf interpreter profile path (T.unlines (take 1 (T.lines source))))) forceParse
  loaded <- settle
  let grammarPeak = max 0 (emptyPeak - loadedBefore)
  -- Lexing: the stream of every token, held.
  ((_, lexHeld), lexPeak) <- peaking (holding (pure (lexed interpreter source)) (pure . tokensRead))
  afterLex <- settle
  let lexBytes = lexHeld - afterLex
  -- The parse: its events and its visible tokens, held, and the highest the heap reached on the way.
  ((parsed, parseHeld), peak) <- peaking (holding (pure (parsedOf interpreter profile path source)) forceParse)
  case parsed of
    Left err -> pure (Left err)
    Right _ -> do
      afterParse <- settle
      -- The peak again for the first half of the file, cut at a blank line, which with the whole file's gives the line
      -- the peak follows: its slope is what a character costs and where it starts is what the grammar costs.
      let half = firstHalf source
      (_, halfPeak) <- peaking (holding (pure (parsedOf interpreter profile path half)) forceParse)
      let fullPeak = peak - loaded
          halfOver = halfPeak - loaded
          span' = T.length source - T.length half
          slope
            | span' < 2000 = fromIntegral fullPeak / fromIntegral (max 1 (T.length source))
            | otherwise = fromIntegral (fullPeak - halfOver) / fromIntegral span'
          intercept = max grammarPeak (round (fromIntegral fullPeak - slope * fromIntegral (T.length source)))
      let parseBytes = parseHeld - afterParse
          eventBytes = parseBytes - lexBytes
          tableBytes = max 0 (peak - loaded - parseBytes)
      -- The green tree: its columns first, and then the column of hashes, which is made when one is first asked for.
      ((built, greenHeld), greenPeak) <- peaking (holding (pure (greenOfText interpreter lang profile path path source)) forceBuilt)
      case built of
        Left err -> pure (Left err)
        Right b -> do
          let treeNodes = touch (builtGreen b)
              tokens = case builtGreen b of Green t _ -> Tree.tokenCount t
              greenBytes = greenHeld - afterParse
          _ <- evaluate (case builtGreen b of Green t n -> Tree.semanticPrefix t n)
          afterHash <- settle
          _ <- evaluate (touch (builtGreen b))
          let hashBytes = max 0 (afterHash - greenHeld)
          -- The matcher's forest of the tree: one side's, and then both sides of a change that is the file against
          -- itself, with the mapping of the two held beside them.
          ((one, oneHeld), forestPeak) <- peaking (holding (pure (forestOf path (builtGreen b))) (pure . size))
          forestNodes <- evaluate (size one)
          forestBytes <- evaluate (oneHeld - afterHash)
          _ <- evaluate (touch (builtGreen b))
          ((fo, fn), pairHeld) <- holding (pure (forestsOf path (builtGreen b))) (\(x, y) -> pure (size x + size y))
          ((mapping, mapHeld), mapPeak) <- peaking (holding (pure (mapForests defaultThresholds fo fn)) (pure . mappedCount))
          -- The interpreter is held to the end, so that no collection finds it garbage once the last phase that reads it is done.
          _ <- evaluate (size fo + size fn + mappedCount mapping + touch (builtGreen b) + 0)
          (heldInterpreter, heldProfile) <- readIORef kept
          _ <- evaluate (fromEnum (interpreterPreprocesses heldInterpreter) + length (profileUnits heldProfile))
          pure
            ( Right
                Breakdown
                  { bdPath = path
                  , bdChars = T.length source
                  , bdTokens = tokens
                  , bdTreeNodes = treeNodes
                  , bdForestNodes = forestNodes
                  , bdLoaded = loadedBefore
                  , bdGrammarResident = loaded - loadedBefore
                  , bdGrammarPeak = intercept
                  , bdSlope = slope
                  , bdPeak = peak - loaded
                  , bdPeaks = [("lexing (the lexer's tokens and the stream made of them)", lexPeak - loaded), ("tree builder (parse again, then the columns)", greenPeak - loaded), ("forest, one side", forestPeak - afterHash), ("mapping, both sides held", mapPeak - pairHeld)]
                  , bdRows =
                      [ Row "lexing (the stream of every token)" lexBytes (Just ("token", tokens))
                      , Row "recognizer table (peak above what the parse leaves)" tableBytes Nothing
                      , Row "events and visible tokens" eventBytes (Just ("token", tokens))
                      , Row "green columns" greenBytes (Just ("node", treeNodes))
                      , Row "hashes (the Merkle column)" hashBytes (Just ("node", treeNodes))
                      , Row "forest (one side)" forestBytes (Just ("forest node", forestNodes))
                      , Row "mapping (both sides)" (mapHeld - pairHeld) (Just ("forest node", forestNodes))
                      ]
                  }
            )
  where
    forceParse r = case r of
      Left _ -> pure 0
      Right (events, allTokens, visible) -> evaluate events >> pure (streamLength allTokens + streamLength visible)
    forceBuilt r = pure (either (const 0) (\b -> case builtGreen b of Green t _ -> Tree.nodeCount t + length (builtUntagged b)) r)

-- Every token of a stream read, which makes each one the stream keeps whole a value and not a thunk that holds the
-- list of all the tokens.
tokensRead :: TokenStream -> Int
tokensRead s = foldl' (\n t -> n + tokenEnd t - tokenStart t) (streamLength s) (streamTokens s)

-- The matcher's forest of a green tree, with the raw tree it passes through garbage when this returns, which is why it is a
-- function of its own and is not inlined.
forestOf :: FilePath -> Green -> Forest
forestOf path green = fst (fromRaws [(path, fst (rawOfGreen 0 green))] [])
{-# NOINLINE forestOf #-}

-- The forests of the two sides of a change that is the file against itself.
forestsOf :: FilePath -> Green -> (Forest, Forest)
forestsOf path green = fromRaws [(path, fst (rawOfGreen 0 green))] [(path, fst (rawOfGreen 0 green))]
{-# NOINLINE forestsOf #-}

-- The number of stored nodes of a green tree, which keeps the tree alive for as long as the caller reads it.
touch :: Green -> Int
touch g = case g of Green t _ -> Tree.nodeCount t

-- Every token of a source, on every channel, as a stream.
lexed :: Interpreter -> Text -> TokenStream
lexed interpreter source = streamOfTokens source (fst (interpreterTokenizeResilient interpreter Nothing source))
{-# NOINLINE lexed #-}

-- The events and the two token streams of a parse: every token's, and the visible ones the events index.
parsedOf :: Interpreter -> Profile -> FilePath -> Text -> Either Text (Events, TokenStream, TokenStream)
parsedOf interpreter profile path source = case interpretEventsStream Nothing interpreter (map unitRuleName (profileUnits profile)) (profileStart profile) path source of
  Left err -> Left (renderInterpretError err)
  Right (allTokens, treeSource, _) -> let (events, visible) = treeSourceStream treeSource in Right (events, allTokens, visible)
{-# NOINLINE parsedOf #-}

-- | The highest live heap of the parse, above the heap before it, and what it is to be compared with: the
-- grammar's own tables and a hundred bytes for each character, which is what the floor of dec/memory-target allows.
parsePeak :: Breakdown -> Integer
parsePeak = bdPeak

-- | What the language's grammar costs a parse: the highest live heap of a parse of an empty file above the heap before
-- it, the tables the first parse builds and the compiled grammar of the file.
grammarCost :: Breakdown -> Integer
grammarCost = bdGrammarPeak

-- | The floor: the parse peak may not exceed the grammar's cost and this many bytes for each character.
floorBytes :: Breakdown -> Integer
floorBytes b = grammarCost b + 100 * toInteger (bdChars b)

-- | The first half of a file's lines, cut at the last blank line before the middle when there is one.
firstHalf :: Text -> Text
firstHalf source = T.unlines (take cut ls)
  where
    ls = T.lines source
    middle = length ls `div` 2
    blanks = [i | (i, l) <- zip [0 ..] (take middle ls), T.null (T.strip l)]
    cut = if null blanks then middle else last blanks + 1

-- | Whether the floor holds: a character adds no more than a hundred bytes to the peak of a parse.
floorHolds :: Breakdown -> Bool
floorHolds b = bdSlope b <= 100

-- | The plan's aims, each measured against its goal: the parse peak in bytes a character, the held tree (its
-- columns and hashes) in bytes a character, the grammar in megabytes, and the forest in bytes a node.
aims :: Breakdown -> [Aim]
aims b =
  [ Aim "what a character adds to the parse peak (k), bytes per character" (bdSlope b) 24 "B/char"
  , Aim "held tree (green columns and hashes), bytes per character" (perChar (rowOf "green" + rowOf "hashes")) 8 "B/char"
  , Aim "grammar tables of this language, megabytes" (fromIntegral (grammarCost b) / 1048576) 2 "MB"
  , Aim "forest of one side, bytes per forest node" (perNode (rowOf "forest")) 24 "B/node"
  ]
  where
    perChar x = fromIntegral x / fromIntegral (max 1 (bdChars b))
    perNode x = fromIntegral x / fromIntegral (max 1 (bdForestNodes b))
    rowOf prefix = sum [rowBytes r | r <- bdRows b, take (length prefix) (rowName r) == prefix]

-- | The breakdown as text: a line for each phase with its bytes, bytes a character and bytes a node, then the
-- floor and the aims.
renderBreakdown :: Breakdown -> String
renderBreakdown b =
  unlines $
    [ concat [bdPath b, ": ", show (bdChars b), " chars, ", show (bdTokens b), " tokens, ", show (bdTreeNodes b), " tree nodes, ", show (bdForestNodes b), " forest nodes"]
    , concat ["live before the language is used (source and every loaded grammar): ", show (bdLoaded b), " bytes"]
    , concat ["the grammar: ", show (bdGrammarPeak b), " bytes at the highest of a parse of an empty file, ", show (bdGrammarResident b), " bytes left held by its first use"]
    , "phase                                                bytes   B/char     B/unit  (unit)"
    ]
      ++ map row (bdRows b)
      ++ [ concat ["highest live heap of ", name, ", above what is held when it starts: ", show bytes, " bytes, ", ratio bytes, " B/char"] | (name, bytes) <- bdPeaks b]
      ++ [ concat ["parse peak above the live heap held before it: ", show (bdPeak b), " bytes, ", ratio (bdPeak b), " B/char"]
         , concat ["parse peak follows ", fixed (bdSlope b), " B/char over a grammar cost of ", show (grammarCost b), " bytes"]
         , concat ["floor: a character adds at most 100 bytes to the parse peak (grammar + 100 B/char = ", show (floorBytes b), " bytes for this file): ", if floorHolds b then "holds" else "FAILS"]
         ]
      ++ [concat ["aim ", aimName a, ": ", fixed (aimMeasured a), " (aim ", fixed (aimGoal a), " ", aimUnit a, ")"] | a <- aims b]
  where
    ratio x = fixed (fromIntegral x / fromIntegral (max 1 (bdChars b)) :: Double)
    row r =
      concat
        [ pad 50 (rowName r)
        , padLeft 12 (show (rowBytes r))
        , padLeft 9 (ratio (rowBytes r))
        , case rowPerNode r of
            Just (unitName, n) -> padLeft 11 (fixed (fromIntegral (rowBytes r) / fromIntegral (max 1 n) :: Double)) ++ "  per " ++ unitName
            Nothing -> ""
        ]
    pad n s = take n (s ++ replicate n ' ')
    padLeft n s = replicate (n - length s) ' ' ++ s
    fixed :: Double -> String
    fixed x = let r = fromIntegral (round (x * 10) :: Integer) / 10 :: Double in show r
