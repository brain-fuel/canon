-- | The matcher interface the refactor matcher of canon 0.3 will fill, and the baselines it must
-- beat. Fixing the interface first lets the replay harness measure the matcher the day it exists,
-- and lets the thresholds be tuned against real history rather than guessed. ref:dec/replay-tuning
module Canon.Replay.Match
  ( Unit (..)
  , Origin (..)
  , Edge (..)
  , Matching (..)
  , Matcher
  , Thresholds (..)
  , defaultThresholds
  , emptyMatching
  , linksFrom
  , normaliseText
  , maskName
  , tokensOf
  , jaccard
  , pathKindName
  , exactText
  , similarity
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Char (isAlphaNum)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | A unit as the matcher sees it, with the source text and span a matcher compares, whatever
-- language it came from, so one matcher serves every language canon reads.
data Unit = Unit
  { unitPath :: FilePath
  , unitKind :: Text
  , unitName :: Text
  , unitChain :: [Text]
  , unitText :: Text
  , unitSpan :: (Int, Int)
  }
  deriving (Eq, Show)

instance ToJSON Unit where
  toJSON u =
    object
      [ "chain" .= unitChain u
      , "kind" .= unitKind u
      , "name" .= unitName u
      , "path" .= unitPath u
      , "span" .= unitSpan u
      , "text" .= unitText u
      ]

instance FromJSON Unit where
  parseJSON = withObject "Unit" $ \o ->
    Unit <$> o .: "path" <*> o .: "kind" <*> o .: "name" <*> o .: "chain" <*> o .: "text" <*> o .: "span"

-- | Whether a person or the matcher said an edge holds, so a report can tell a derived edge from
-- one the author asserted. ref:dec/replay-tuning
data Origin = Asserted | Derived
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A relation that is not continuation, as when an extracted helper descends from the function
-- it was pulled out of while that function lives on, labelled with the refactor.
data Edge = Edge
  { edgeFrom :: Int
  , edgeTo :: Int
  , edgeLabel :: Text
  , edgeOrigin :: Origin
  }
  deriving (Eq, Ord, Show)

-- | What a matcher answers for one commit. Units are named by their index in the list the matcher
-- was given, so a matching is comparable across matchers without comparing text. A unit tied
-- between candidates is ambiguous: it is neither continued nor ended, because the matcher refuses
-- to guess. The names are the refactor a continued pair was classified as, for the pairs that changed
-- name or place or needed a step; a matcher that does not classify leaves them empty. ref:dec/replay-tuning
data Matching = Matching
  { matchContinued :: [(Int, Int)]
  , matchEnded :: [Int]
  , matchNew :: [Int]
  , matchAmbiguous :: [(Int, [Int])]
  , matchEdges :: [Edge]
  , matchNames :: [(Int, Int, Text)]
  }
  deriving (Eq, Show)

-- | A matcher pairs the old units of a commit's changed files with the new ones.
type Matcher = [Unit] -> [Unit] -> Matching

-- | The similarity threshold T and the ambiguity margin epsilon the matcher will use, the two
-- numbers this harness exists to tune. ref:dec/replay-tuning
data Thresholds = Thresholds
  { thresholdSimilarity :: Double
  , thresholdMargin :: Double
  }
  deriving (Eq, Show)

-- | The starting points of the decision: T of one half and epsilon of five hundredths.
defaultThresholds :: Thresholds
defaultThresholds = Thresholds 0.5 0.05

-- | Every old unit ended and every new unit new, the answer for a commit with nothing to pair.
emptyMatching :: Int -> Int -> Matching
emptyMatching olds news = Matching [] [0 .. olds - 1] [0 .. news - 1] [] [] []

-- | The new units an old unit is linked to, by continuation or by an edge, so a metric asks one
-- question whichever way a matcher expressed the link.
linksFrom :: Matching -> Int -> [Int]
linksFrom m old = [n | (o, n) <- matchContinued m, o == old] ++ [edgeTo e | e <- matchEdges m, edgeFrom e == old]

-- | Collapses every run of whitespace, so reformatting alone never separates two texts.
normaliseText :: Text -> Text
normaliseText = T.unwords . T.words

-- | Replaces a unit's own name with a placeholder, so a rename alone does not separate two texts.
maskName :: Text -> Text -> Text
maskName name text
  | T.null name = text
  | otherwise = T.replace name "\x2039name\x203a" text

-- | The identifier-like words of a text, the grain similarity is measured at.
tokensOf :: Text -> Set.Set Text
tokensOf = Set.fromList . T.split (not . isAlphaNum')
  where
    isAlphaNum' c = isAlphaNum c || c == '_' || c == '\x2039' || c == '\x203a'

-- | The overlap of two sets over their union, one when both are empty.
jaccard :: Ord a => Set.Set a -> Set.Set a -> Double
jaccard a b
  | Set.null a && Set.null b = 1
  | otherwise = fromIntegral (Set.size (Set.intersection a b)) / fromIntegral (Set.size (Set.union a b))

-- | Canon's behaviour today: the same path, kind, and name is the same unit, whatever its text
-- became. Several units under one key pair by position when both sides hold as many, and are
-- ambiguous otherwise.
pathKindName :: Matcher
pathKindName olds news = fromGroups olds news (\u -> (unitPath u, unitKind u, unitName u))

-- | Exact match on whitespace-normalised text of the same kind: what a pure move or reformat does
-- to a unit and nothing else. Ties between identical texts break by path and name before they are
-- called ambiguous.
exactText :: Matcher
exactText olds news = fromGroups olds news (\u -> (unitKind u, normaliseText (unitText u)))

fromGroups :: Ord k => [Unit] -> [Unit] -> (Unit -> k) -> Matching
fromGroups olds news keyOf = finish (concatMap resolve (Map.elems groups))
  where
    indexed = zip [0 :: Int ..]
    oldGroups = Map.fromListWith (flip (++)) [(keyOf u, [i]) | (i, u) <- indexed olds]
    newGroups = Map.fromListWith (flip (++)) [(keyOf u, [i]) | (i, u) <- indexed news]
    groups = Map.unionWith (\(a, _) (_, b) -> (a, b)) (Map.map (,[]) oldGroups) (Map.map ([],) newGroups)
    oldSeq = Seq.fromList olds
    newSeq = Seq.fromList news
    identityOf u = (unitPath u, unitName u)
    resolve (os, ns) = case (os, ns) of
      ([], _) -> [Fresh n | n <- ns]
      (_, []) -> [Gone o | o <- os]
      ([o], [n]) -> [Pair o n]
      _
        | length os == length ns -> zipWith Pair os ns
        | otherwise ->
            let oldBy = Map.fromListWith (flip (++)) [(identityOf (Seq.index oldSeq o), [o]) | o <- os]
                newBy = Map.fromListWith (flip (++)) [(identityOf (Seq.index newSeq n), [n]) | n <- ns]
                sole = [(o, n) | (identity, [o]) <- Map.toList oldBy, Just [n] <- [Map.lookup identity newBy]]
                pairedOld = Set.fromList (map fst sole)
                pairedNew = Set.fromList (map snd sole)
                restOld = [o | o <- os, Set.notMember o pairedOld]
                restNew = [n | n <- ns, Set.notMember n pairedNew]
             in [Pair o n | (o, n) <- sole]
                  ++ (if null restNew then [Gone o | o <- restOld] else [Doubt o restNew | o <- restOld])
                  ++ (if null restOld then [Fresh n | n <- restNew] else [])
    finish rs =
      Matching
        [(o, n) | Pair o n <- rs]
        [o | Gone o <- rs]
        [n | Fresh n <- rs]
        [(o, ns) | Doubt o ns <- rs]
        []
        []

data Verdict = Pair Int Int | Gone Int | Fresh Int | Doubt Int [Int]

-- | The most leftover pairs the probe will compare in one commit, because it is quadratic and the
-- real matcher will need an index to be anything else. ref:dec/replay-tuning
pairBudget :: Int
pairBudget = 250000

-- | A stand-in for the real matcher that exercises the thresholds: exact path, kind, and name
-- first, then the remaining units by the overlap of their words with the name masked, taking the
-- best candidate when it clears T and leads the second best by the margin, and calling the unit
-- ambiguous when it clears T without that lead. It is a probe for the harness, not the matcher.
-- ref:dec/replay-tuning
similarity :: Thresholds -> Matcher
similarity (Thresholds t margin) olds news = Matching continued ended fresh ambiguous [] []
  where
    base = pathKindName olds news
    oldSeq = Seq.fromList olds
    newSeq = Seq.fromList news
    leftOld = matchEnded base
    leftNew = matchNew base
    tokensOld = Map.fromList [(i, tokensOf (maskName (unitName u) (unitText u))) | i <- leftOld, let u = Seq.index oldSeq i]
    tokensNew = Map.fromList [(i, tokensOf (maskName (unitName u) (unitText u))) | i <- leftNew, let u = Seq.index newSeq i]
    scored =
      Map.fromList
        [ (o, sortOn (Down . snd) [(n, jaccard to tn) | (n, tn) <- Map.toList tokensNew, reachable to tn])
        | (o, to) <- Map.toList tokensOld
        , affordable
        ]
    -- The probe compares every leftover pair, so a commit that leaves too many is left unpaired,
    -- and a candidate whose size alone keeps it out of reach of T minus the margin is skipped.
    affordable = length leftOld * length leftNew <= pairBudget
    reachable a b = fromIntegral (min (Set.size a) (Set.size b)) >= (t - margin) * fromIntegral (max (Set.size a) (Set.size b))
    verdictOf o = case fromMaybe [] (Map.lookup o scored) of
      ((n, s1) : rest)
        | s1 >= t && all (\(_, s2) -> s1 - s2 >= margin) (take 1 rest) -> Pair o n
        | s1 >= t -> Doubt o [n' | (n', s') <- (n, s1) : rest, s1 - s' < margin]
      _ -> Gone o
    verdicts = map verdictOf leftOld
    claimed = Set.fromList ([n | Pair _ n <- verdicts] ++ concat [ns | Doubt _ ns <- verdicts])
    continued = matchContinued base ++ [(o, n) | Pair o n <- verdicts]
    ended = [o | Gone o <- verdicts]
    ambiguous = matchAmbiguous base ++ [(o, ns) | Doubt o ns <- verdicts]
    fresh = [n | n <- leftNew, Set.notMember n claimed]
