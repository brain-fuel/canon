-- | The numbers a matcher is judged by: how it classified every unit of a replay, and how it fared
-- on the refactors a person confirmed. The text report is deterministic, so two runs over the same
-- history differ only if the matcher or the history did, and timings, which are not, are a separate
-- section. ref:DEC-replay-tuning
module Canon.Replay.Report
  ( Stats (..)
  , emptyStats
  , addMatching
  , Outcome (..)
  , judge
  , Tally (..)
  , tally
  , precision
  , recall
  , RepoReport (..)
  , renderReport
  , renderTruthReport
  , renderSweep
  , renderTimings
  ) where

import Canon.Replay.Corpus
import Canon.Replay.Match
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showFFloat)

-- | What one matcher did over a replay: units it was given and how it classified them, and the
-- seconds it took, which the deterministic report leaves out.
data Stats = Stats
  { statCommits :: !Int
  , statOld :: !Int
  , statNew :: !Int
  , statContinued :: !Int
  , statEnded :: !Int
  , statFresh :: !Int
  , statAmbiguous :: !Int
  , statEdges :: !Int
  , statSeconds :: !Double
  }
  deriving (Eq, Show)

-- | The stats of nothing replayed.
emptyStats :: Stats
emptyStats = Stats 0 0 0 0 0 0 0 0 0

-- | Adds one commit's matching, taking the seconds the matcher spent, to the running stats.
addMatching :: [Unit] -> [Unit] -> Matching -> Double -> Stats -> Stats
addMatching olds news m seconds s =
  s
    { statCommits = statCommits s + 1
    , statOld = statOld s + length olds
    , statNew = statNew s + length news
    , statContinued = statContinued s + length (matchContinued m)
    , statEnded = statEnded s + length (matchEnded m)
    , statFresh = statFresh s + length (matchNew m)
    , statAmbiguous = statAmbiguous s + length (matchAmbiguous m)
    , statEdges = statEdges s + length (matchEdges m)
    , statSeconds = statSeconds s + seconds
    }

-- | What a matcher did with one confirmed refactor.
data Outcome
  = Correct
  | Wrong
  | Refused
  | Missed
  | Unlocated
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Judges one truth against a matching: the old unit is found among the replayed units by path,
-- kind, and name, the nearest in span when several share them, and the matcher is right when it
-- links that unit, by continuation or edge, to the confirmed new unit; a descent such as an
-- extraction is judged by edges alone, because the function it left keeps continuing. A link to anything else is
-- wrong, a tie is a refusal, and no link at all is a miss. A truth whose units cannot be found,
-- because a file failed to parse, is unlocated and counts in neither precision nor recall.
judge :: Matching -> [Unit] -> [Unit] -> Truth -> Outcome
judge m olds news t = case (locate olds (candidateOld c), locate news (candidateNew c)) of
  (Just o, Just n) ->
    let links = if candidateRelation c == "derives" then [edgeTo e | e <- matchEdges m, edgeFrom e == o] else linksFrom m o
     in if n `elem` links
          then Correct
          else
            if not (null links)
              then Wrong
              else
                if any ((== o) . fst) (matchAmbiguous m) then Refused else Missed
  _ -> Unlocated
  where
    c = truthCandidate t

locate :: [Unit] -> Ref -> Maybe Int
locate units r =
  fmap fst . listToMaybe . sortOn (\(_, u) -> abs (fst (unitSpan u) - fst (refSpan r))) $
    [(i, u) | (i, u) <- zip [0 ..] units, unitPath u == refPath r, unitKind u == refKind r, unitName u == refName r]

-- | Outcomes counted.
newtype Tally = Tally (Map.Map Outcome Int)
  deriving (Eq, Show)

-- | Counts outcomes.
tally :: [Outcome] -> Tally
tally os = Tally (Map.fromListWith (+) [(o, 1) | o <- os])

count :: Outcome -> Tally -> Int
count o (Tally m) = Map.findWithDefault 0 o m

-- | Of the links a matcher made for confirmed refactors, the share that were right; one when it
-- made none, because a matcher that links nothing is wrong about nothing.
precision :: Tally -> Double
precision t = ratio (count Correct t) (count Correct t + count Wrong t)

-- | Of the confirmed refactors that could be located, the share the matcher linked correctly.
recall :: Tally -> Double
recall t = ratio (count Correct t) (sum (map (`count` t) [Correct, Wrong, Refused, Missed]))

ratio :: Int -> Int -> Double
ratio _ 0 = 1
ratio a b = fromIntegral a / fromIntegral b

fixed :: Double -> Text
fixed x = T.pack (showFFloat (Just 3) x "")

-- | One repository's replay: its name, the range, the files it could and could not read, the
-- commits git could not read, and each matcher's stats.
data RepoReport = RepoReport
  { reportRepo :: Text
  , reportRange :: Text
  , reportFiles :: Int
  , reportFailed :: Int
  , reportSkipped :: [Text]
  , reportStats :: [(Text, Stats)]
  }

-- | The deterministic report of unit classification, one block per repository.
renderReport :: [RepoReport] -> Text
renderReport reports = T.unlines ("canon replay report" : concatMap block reports)
  where
    block r =
      ""
        : ("repository " <> reportRepo r <> "  range " <> reportRange r)
        : ("  files changed " <> num (reportFiles r) <> "  files failed " <> num (reportFailed r) <> "  commits skipped " <> num (length (reportSkipped r)))
        : concat
          [ [ "  matcher " <> name
            , "    commits " <> num (statCommits s) <> "  old units " <> num (statOld s) <> "  new units " <> num (statNew s)
            , "    continued " <> num (statContinued s) <> "  ended " <> num (statEnded s) <> "  new " <> num (statFresh s) <> "  ambiguous " <> num (statAmbiguous s) <> "  edges " <> num (statEdges s)
            ]
          | (name, s) <- reportStats r
          ]

num :: Int -> Text
num = T.pack . show

-- | The section of seconds per matcher, apart because it is the one thing that varies between runs.
renderTimings :: [RepoReport] -> Text
renderTimings reports =
  T.unlines
    ( "timings (seconds, not deterministic)"
        : [ "  " <> reportRepo r <> " " <> name <> " " <> fixed (statSeconds s)
          | r <- reports
          , (name, s) <- reportStats r
          ]
    )

-- | Precision and recall of each matcher against the truth, overall and by refactor kind, with the
-- outcomes that make them, so a number is never shown without what it is made of.
renderTruthReport :: Int -> [(Text, [(Text, Outcome)])] -> Text
renderTruthReport total judged =
  T.unlines
    ( ("truth: " <> num total <> " confirmed refactors")
        : concatMap matcher (Map.toList byMatcher)
    )
  where
    byMatcher = Map.fromListWith (flip (++)) [(name, [(kind, o)]) | (kind, rs) <- judged, (name, o) <- rs]
    matcher (name, rs) =
      let overall = tally (map snd rs)
       in ("  matcher " <> name <> "  " <> summary overall)
            : [ "    " <> kind <> "  " <> summary (tally [o | (k, o) <- rs, k == kind])
              | kind <- Map.keys (Map.fromList [(k, ()) | (k, _) <- rs])
              ]
    summary t =
      "correct " <> num (count Correct t) <> "  wrong " <> num (count Wrong t) <> "  refused " <> num (count Refused t) <> "  missed " <> num (count Missed t) <> "  unlocated " <> num (count Unlocated t)
        <> "  precision " <> fixed (precision t) <> "  recall " <> fixed (recall t)

-- | The threshold sweep: for each similarity T and margin epsilon, the stand-in matcher's outcomes
-- on the truth, so the starting points can be moved to where precision holds and recall is best.
renderSweep :: [((Double, Double), Tally)] -> Text
renderSweep rows =
  T.unlines
    ( "threshold sweep of the similarity stand-in (T, epsilon)"
        : [ "  T " <> fixed t <> "  epsilon " <> fixed e <> "  correct " <> num (count Correct y) <> "  wrong " <> num (count Wrong y) <> "  refused " <> num (count Refused y) <> "  missed " <> num (count Missed y) <> "  precision " <> fixed (precision y) <> "  recall " <> fixed (recall y)
          | ((t, e), y) <- rows
          ]
    )
