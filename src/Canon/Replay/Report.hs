-- | The numbers a matcher is judged by: how it classified every unit of a replay, and how it fared
-- on the refactors a person confirmed. The text report is deterministic, so two runs over the same
-- history differ only if the matcher or the history did, and timings, which are not, are a separate
-- section. ref:dec/replay-tuning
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
  , rejection
  , RepoReport (..)
  , renderReport
  , renderTruthReport
  , renderSweep
  , renderUnresolved
  , refactorLabel
  , continuedAs
  , renderLabels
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
  , statRefactors :: !(Map.Map Text Int)
  , statSeconds :: !Double
  }
  deriving (Eq, Show)

-- | The stats of nothing replayed.
emptyStats :: Stats
emptyStats = Stats 0 0 0 0 0 0 0 0 Map.empty 0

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
    , statRefactors = Map.unionWith (+) (statRefactors s) (Map.fromListWith (+) ([(edgeLabel e, 1) | e <- matchEdges m] ++ [(name, 1) | (_, _, name) <- matchNames m]))
    , statSeconds = statSeconds s + seconds
    }

-- | What a matcher did with one truth entry. A confirmed refactor is 'Correct', 'Wrong', 'Refused'
-- or 'Missed'. A negative entry, whose relation is distinct or ambiguous, is 'Rejected' when the
-- matcher left the pair unlinked and 'Linked' when it linked what it should not have. A truth whose
-- units cannot be found is 'Unlocated'. ref:dec/replay-negatives
data Outcome
  = Correct
  | Wrong
  | Refused
  | Missed
  | Rejected
  | Linked
  | Unlocated
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Judges one truth against a matching: the old unit is found among the replayed units by path,
-- kind, and name, the nearest in span when several share them, and the matcher is right when it
-- links that unit, by continuation or edge, to the confirmed new unit; a descent such as an
-- extraction is judged by edges alone, because the function it left keeps continuing. A link to anything else is
-- wrong, a tie is a refusal, and no link at all is a miss. A truth whose units cannot be found,
-- because a file failed to parse, is unlocated and counts in neither precision nor recall.
--
-- A negative entry is judged the other way round, by continuation alone: an edge that says a unit
-- descends from another is not a claim that it continues it, so a copy may be derived from its
-- original without being it. A distinct pair is 'Linked' when the matcher continues the old unit as
-- the new one and 'Rejected' otherwise, including when it refuses on a tie. An ambiguous entry
-- names a unit that two or more candidates fit equally well, the new unit being one of them, so the
-- matcher is 'Linked' when it continues the old unit as anything and 'Rejected' when it refuses or
-- ends it. ref:dec/replay-negatives
judge :: Matching -> [Unit] -> [Unit] -> Truth -> Outcome
judge m olds news t = case (locate olds (candidateOld c), locate news (candidateNew c)) of
  (Just o, Just n)
    | candidateRelation c == "distinct" -> if (o, n) `elem` matchContinued m then Linked else Rejected
    | candidateRelation c == "ambiguous" -> if any ((== o) . fst) (matchContinued m) then Linked else Rejected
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

-- | Of the links a matcher made for the truth, the share that were right; one when it made none,
-- because a matcher that links nothing is wrong about nothing. A link to a negative entry's pair
-- is a wrong link, so a matcher that links everything that looks alike is penalised here.
precision :: Tally -> Double
precision t = ratio (count Correct t) (count Correct t + count Wrong t + count Linked t)

-- | Of the negative entries that could be located, the share the matcher left unlinked; one when
-- there are none.
rejection :: Tally -> Double
rejection t = ratio (count Rejected t) (count Rejected t + count Linked t)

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
              ++ [ "    refactors named: " <> T.intercalate ", " [label <> " " <> num n | (label, n) <- Map.toList (statRefactors s)]
                 | not (Map.null (statRefactors s))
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

-- | Precision, recall and rejection of each matcher against the truth, overall and by refactor
-- kind (negative entries are the kind negative), with the outcomes that make them, so a number is
-- never shown without what it is made of.
renderTruthReport :: Int -> [(Text, [(Text, Outcome)])] -> Text
renderTruthReport total judged =
  T.unlines
    ( ("truth: " <> num total <> " entries, " <> num negatives <> " of them negative")
        : concatMap matcher (Map.toList byMatcher)
    )
  where
    byMatcher = Map.fromListWith (flip (++)) [(name, [(kind, o)]) | (kind, rs) <- judged, (name, o) <- rs]
    negatives = length [() | (kind, _) <- judged, kind == "negative"]
    matcher (name, rs) =
      let overall = tally (map snd rs)
       in ("  matcher " <> name <> "  " <> summary overall)
            : [ "    " <> kind <> "  " <> summary (tally [o | (k, o) <- rs, k == kind])
              | kind <- Map.keys (Map.fromList [(k, ()) | (k, _) <- rs])
              ]
    summary t =
      "correct " <> num (count Correct t) <> "  wrong " <> num (count Wrong t) <> "  refused " <> num (count Refused t) <> "  missed " <> num (count Missed t) <> "  unlocated " <> num (count Unlocated t)
        <> "  rejected " <> num (count Rejected t) <> "  linked " <> num (count Linked t)
        <> "  precision " <> fixed (precision t) <> "  recall " <> fixed (recall t) <> "  rejection " <> fixed (rejection t)

-- | The threshold sweep: for each similarity T and margin epsilon, each matcher's outcomes
-- on the truth, positives and negatives, so the starting points can be moved to where precision
-- holds, recall is best and the negatives stay rejected. ref:dec/replay-negatives
renderSweep :: [(Text, [((Double, Double), Tally)])] -> Text
renderSweep families = T.concat [sweepRows name rows | (name, rows) <- families]

sweepRows :: Text -> [((Double, Double), Tally)] -> Text
sweepRows name rows =
  T.unlines
    ( ("threshold sweep of " <> name <> " (T, epsilon)")
        : [ "  T " <> fixed t <> "  epsilon " <> fixed e <> "  correct " <> num (count Correct y) <> "  wrong " <> num (count Wrong y) <> "  refused " <> num (count Refused y) <> "  missed " <> num (count Missed y) <> "  rejected " <> num (count Rejected y) <> "  linked " <> num (count Linked y) <> "  precision " <> fixed (precision y) <> "  recall " <> fixed (recall y) <> "  rejection " <> fixed (rejection y)
          | ((t, e), y) <- rows
          ]
    )

-- | The entries a matcher did not get right, one line each: the outcome, the kind, the repository, the
-- units before and after, in a stable order. Wrong and linked entries are the matcher's mistakes,
-- missed and refused ones its gaps.
renderUnresolved :: Text -> [(Candidate, Outcome, [Text])] -> Text
renderUnresolved name rows =
  T.unlines
    ( ("not resolved by " <> name <> " (" <> num (length rows) <> ")")
        : concat
          [ ("  " <> T.pack (show o) <> "  " <> candidateKind c <> "  " <> candidateRepo c <> "  " <> refName (candidateOld c) <> " (" <> T.pack (refPath (candidateOld c)) <> ") -> " <> refName (candidateNew c) <> " (" <> T.pack (refPath (candidateNew c)) <> ")")
              : ["      the matcher continued it as " <> T.intercalate ", " as | not (null as)]
          | (c, o, as) <- sortOn (\(c', o', _) -> (show o', candidateKind c', candidateId c')) rows
          ]
    )

-- | The name a matcher gave a confirmed refactor: the label of the edge from the old unit to the new
-- one for a descent, the classifier's name for a continuation, and nothing when it made no such link
-- or named none.
refactorLabel :: Matching -> [Unit] -> [Unit] -> Truth -> Maybe Text
refactorLabel m olds news t = do
  o <- locate olds (candidateOld c)
  n <- locate news (candidateNew c)
  listToMaybe $
    [edgeLabel e | e <- matchEdges m, edgeFrom e == o, edgeTo e == n]
      ++ [name | (a, b, name) <- matchNames m, a == o, b == n]
  where
    c = truthCandidate t

-- | The units, by name and path, the matcher continued a truth's old unit as, so that a report says
-- what it did when it linked what it should not have.
continuedAs :: Matching -> [Unit] -> [Unit] -> Truth -> [Text]
continuedAs m olds news t = case locate olds (candidateOld (truthCandidate t)) of
  Nothing -> []
  Just o -> [unitName u <> " (" <> T.pack (unitPath u) <> ")" | (a, b) <- matchContinued m, a == o, Just u <- [listToMaybe (drop b news)]]

-- | How often each kind of confirmed refactor was given each name, so that a report says what the
-- classifier called what it found.
renderLabels :: Text -> [(Text, Maybe Text)] -> Text
renderLabels name rows =
  T.unlines
    ( ("refactor names " <> name <> " gave to confirmed refactors")
        : [ "  " <> kind <> "  " <> label <> "  " <> num n
          | ((kind, label), n) <- Map.toList (Map.fromListWith (+) [((k, l), 1 :: Int) | (k, Just l) <- rows])
          ]
    )
