-- | A matcher can only be judged against refactors somebody has confirmed, and there are too many
-- commits to read, so candidates are mined automatically from the evidence history leaves: text that
-- survives a change of name or place, files git reports renamed, helpers whose body came out of a
-- function that still calls them, and commit messages that announce a refactor. A person confirms
-- a sample into the truth file, which is what precision and recall are measured against.
-- ref:DEC-replay-tuning
module Canon.Replay.Corpus
  ( Ref (..)
  , Candidate (..)
  , Truth (..)
  , refOf
  , mineCommit
  , messageKeywords
  , selectCandidates
  , countByKind
  , candidateIdOf
  , renderCandidates
  , parseCandidates
  , renderTruths
  , parseTruths
  , formatReplayFile
  , promote
  ) where

import Canon.Model.Yaml (decodeSorted)
import Canon.Replay.Git (Change (..), CommitInfo (..))
import Canon.Replay.Match
import Crypto.Hash.SHA256 (hash)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Aeson.Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isSpace, ord)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Yaml as Yaml
import Numeric (showHex)
import System.FilePath (takeDirectory, takeFileName)

-- | Where a unit sits, enough to find it again in the replayed units of a commit.
data Ref = Ref
  { refPath :: FilePath
  , refKind :: Text
  , refName :: Text
  , refSpan :: (Int, Int)
  }
  deriving (Eq, Ord, Show)

-- | The reference of a unit.
refOf :: Unit -> Ref
refOf u = Ref (unitPath u) (unitKind u) (unitName u) (unitSpan u)

-- | A suspected refactor: the unit before, the unit after, what kind of refactor, whether the new
-- unit continues the old one or only descends from it as an extracted helper does, and the
-- evidence a reviewer should read.
data Candidate = Candidate
  { candidateId :: Text
  , candidateRepo :: Text
  , candidateCommit :: Text
  , candidateSubject :: Text
  , candidateKind :: Text
  , candidateRelation :: Text
  , candidateOld :: Ref
  , candidateNew :: Ref
  , candidateEvidence :: [Text]
  }
  deriving (Eq, Show)

-- | A candidate a person confirmed, who confirmed it, and a note on why it is a refactor, so the
-- owner can check the author's reading. ref:DEC-replay-tuning
data Truth = Truth
  { truthCandidate :: Candidate
  , truthConfirmedBy :: Text
  , truthNote :: Text
  }
  deriving (Eq, Show)

instance ToJSON Ref where
  toJSON r = object ["kind" .= refKind r, "name" .= refName r, "path" .= refPath r, "span" .= refSpan r]

instance FromJSON Ref where
  parseJSON = withObject "Ref" $ \o -> Ref <$> o .: "path" <*> o .: "kind" <*> o .: "name" <*> o .: "span"

candidateFields :: Candidate -> [(Aeson.Key.Key, Aeson.Value)]
candidateFields c =
  [ "commit" .= candidateCommit c
  , "evidence" .= candidateEvidence c
  , "id" .= candidateId c
  , "kind" .= candidateKind c
  , "new" .= candidateNew c
  , "old" .= candidateOld c
  , "relation" .= candidateRelation c
  , "repo" .= candidateRepo c
  , "subject" .= candidateSubject c
  ]

instance ToJSON Candidate where
  toJSON = object . candidateFields

instance FromJSON Candidate where
  parseJSON = withObject "Candidate" $ \o ->
    Candidate <$> o .: "id" <*> o .: "repo" <*> o .: "commit" <*> o .:? "subject" .!= "" <*> o .: "kind" <*> o .: "relation" <*> o .: "old" <*> o .: "new" <*> o .:? "evidence" .!= []

instance ToJSON Truth where
  toJSON t = object (candidateFields (truthCandidate t) ++ ["confirmed-by" .= truthConfirmedBy t, "note" .= truthNote t])

instance FromJSON Truth where
  parseJSON v = withObject "Truth" (\o -> Truth <$> parseJSON v <*> o .: "confirmed-by" <*> o .:? "note" .!= "") v

-- | The candidates file: a list under one key, in the order given, in the layout of
-- 'renderEntries'.
renderCandidates :: [Candidate] -> BS.ByteString
renderCandidates cs = renderEntries "candidates" (map (\c -> candidateLines c []) cs)

-- | Reads a candidates file.
parseCandidates :: BS.ByteString -> Either String [Candidate]
parseCandidates bytes = do
  Candidates cs <- decodeSorted bytes
  pure cs

newtype Candidates = Candidates [Candidate]

instance FromJSON Candidates where
  parseJSON = withObject "file" $ \o -> Candidates <$> o .:? "candidates" .!= []

-- | The truth file: the confirmed refactors, in the order given, in the layout of
-- 'renderEntries'.
renderTruths :: [Truth] -> BS.ByteString
renderTruths ts = renderEntries "truths" (map truthLines ts)

-- | Rewrites a candidates or truth file in the layout its renderer writes, keeping the comment
-- lines it opens with, so a file edited by hand is brought back to the one form. A file that is
-- neither is refused. ref:DEC-replay-tuning
formatReplayFile :: BS.ByteString -> Either String BS.ByteString
formatReplayFile bytes = do
  let (header, _) = span (\l -> "#" `T.isPrefixOf` l || T.null (T.strip l)) (T.lines (TE.decodeUtf8 bytes))
      comments = reverse (dropWhile (T.null . T.strip) (reverse header))
      prefix = if null comments then "" else TE.encodeUtf8 (T.unlines comments)
  body <-
    if hasTopKey "truths:"
      then renderTruths <$> parseTruths bytes
      else
        if hasTopKey "candidates:"
          then renderCandidates <$> parseCandidates bytes
          else Left "neither a truths nor a candidates file"
  pure (prefix <> body)
  where
    topKeys = case Yaml.decodeEither' bytes :: Either Yaml.ParseException Aeson.Value of
      Right (Aeson.Object o) -> map Aeson.Key.toText (KeyMap.keys o)
      _ -> []
    hasTopKey k = T.dropEnd 1 k `elem` topKeys

-- | The layout of the replay's files, written by hand rather than by a YAML library so that it
-- reads as a list of claims. Each entry opens with what it claims (its id, kind and relation),
-- then where (repository, commit, subject), the unit before and the unit after, why (the note
-- and the evidence), and who confirmed it. A span is one line, prose is never wrapped, entries
-- are separated by a blank line, and a string is quoted only where YAML would read it as
-- something else. Prettier's YAML printer leaves the output as it is.
renderEntries :: Text -> [[Text]] -> BS.ByteString
renderEntries key entries =
  TE.encodeUtf8 $ case entries of
    [] -> key <> ": []\n"
    _ -> key <> ":\n" <> T.intercalate "\n" (map entry entries)
  where
    entry ls = T.unlines (zipWith (\i l -> (if i == (0 :: Int) then "  - " else "    ") <> l) [0 ..] ls)

candidateLines :: Candidate -> [Text] -> [Text]
candidateLines c why =
  [ "id: " <> scalar (candidateId c)
  , "kind: " <> scalar (candidateKind c)
  , "relation: " <> scalar (candidateRelation c)
  , "repo: " <> scalar (candidateRepo c)
  , "commit: " <> scalar (candidateCommit c)
  , "subject: " <> scalar (candidateSubject c)
  ]
    ++ refLines "old" (candidateOld c)
    ++ refLines "new" (candidateNew c)
    ++ why
    ++ evidenceLines (candidateEvidence c)

truthLines :: Truth -> [Text]
truthLines t =
  candidateLines (truthCandidate t) ["note: " <> scalar (truthNote t)]
    ++ ["confirmed-by: " <> scalar (truthConfirmedBy t)]

refLines :: Text -> Ref -> [Text]
refLines label r =
  [ label <> ":"
  , "  kind: " <> scalar (refKind r)
  , "  name: " <> scalar (refName r)
  , "  path: " <> scalar (T.pack (refPath r))
  , "  span: [" <> T.pack (show (fst (refSpan r))) <> ", " <> T.pack (show (snd (refSpan r))) <> "]"
  ]

evidenceLines :: [Text] -> [Text]
evidenceLines [] = ["evidence: []"]
evidenceLines es = "evidence:" : map (\e -> "  - " <> scalar e) es

-- | A string as a YAML scalar: plain when YAML reads the plain text back as the same string;
-- otherwise quoted as Prettier quotes it, in double quotes unless the text holds more double
-- quotes than single ones and nothing that needs an escape.
scalar :: Text -> Text
scalar t
  | plainReadsBack = t
  | T.count "\"" t > T.count "'" t && T.all printable t = "'" <> T.replace "'" "''" t <> "'"
  | otherwise = "\"" <> T.concatMap escape t <> "\""
  where
    plainReadsBack =
      not (T.null t)
        && not (isSpace (T.head t))
        && not (isSpace (T.last t))
        && T.all printable t
        && T.head t `notElem` ("-?:,[]{}#&*!|>'\"%@`" :: String)
        && not (": " `T.isInfixOf` t)
        && not (" #" `T.isInfixOf` t)
        && not (":" `T.isSuffixOf` t)
        && either (const False) (== Aeson.object ["k" .= t]) (Yaml.decodeEither' (TE.encodeUtf8 ("k: " <> t)) :: Either Yaml.ParseException Aeson.Value)
    escape ch = case ch of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      _ | printable ch -> T.singleton ch
      _ | ord ch < 0x100 -> "\\x" <> T.justifyRight 2 '0' (T.pack (showHex (ord ch) ""))
      _ | ord ch < 0x10000 -> "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord ch) ""))
      _ -> "\\U" <> T.justifyRight 8 '0' (T.pack (showHex (ord ch) ""))
    -- What YAML takes as it is inside a scalar on one line: not a control character, a line or
    -- paragraph separator, or a byte-order mark.
    printable ch =
      let c = ord ch
       in c >= 0x20 && c /= 0x7F && not (c >= 0x80 && c <= 0x9F) && c /= 0x2028 && c /= 0x2029 && c /= 0xFEFF && not (c >= 0xD800 && c <= 0xDFFF) && c /= 0xFFFE && c /= 0xFFFF

-- | Reads a truth file.
parseTruths :: BS.ByteString -> Either String [Truth]
parseTruths bytes = do
  WrappedTruths ts <- decodeSorted bytes
  pure ts

newtype WrappedTruths = WrappedTruths [Truth]

instance FromJSON WrappedTruths where
  parseJSON = withObject "file" $ \o -> WrappedTruths <$> o .:? "truths" .!= []

-- | Confirms candidates by id into truths, under the name of whoever checked them, so the file
-- records the checker and the owner can re-check.
promote :: Text -> [(Text, Text)] -> [Candidate] -> [Truth]
promote who notes cs = [Truth c who note | (cid, note) <- notes, c <- cs, candidateId c == cid]

-- | A short stable id for a candidate, from what makes it that one.
candidateIdOf :: Text -> Text -> Text -> Ref -> Ref -> Text
candidateIdOf repo commit kind old new =
  T.take 12 (TE.decodeUtf8 (Base16.encode (hash (TE.encodeUtf8 (T.intercalate "\0" [repo, commit, kind, T.pack (refPath old), refName old, T.pack (refPath new), refName new])))))

-- | The words a commit message uses to announce a refactor.
messageKeywords :: [Text]
messageKeywords = ["extract", "inline", "split", "rename", "move", "refactor"]

mentioned :: Text -> [Text]
mentioned message = [k | (k, stem) <- zip messageKeywords ["extract", "inline", "split", "renam", "mov", "refactor"], any (stem `T.isPrefixOf`) ws]
  where
    ws = map T.toLower (T.split (not . isAlphaNum) message)

structural :: Unit -> Bool
structural u = unitKind u `notElem` ["module", "doc"]

-- | The candidates of one commit, from the units of the files it changed: units the baseline
-- calls ended and new that read alike, renamed files, extractions and inlinings, and units
-- paired because the message says a refactor happened. Every candidate is a suspicion, not a
-- finding. ref:DEC-replay-tuning
mineCommit :: Text -> CommitInfo -> [Change] -> [Unit] -> [Unit] -> [Candidate]
mineCommit repo commit changes olds news = merge (concat [fileRenames, identical, extractions, inlinings, hints])
  where
    subject = T.strip (T.takeWhile (/= '\n') (T.strip (commitMessage commit)))
    mentions = mentioned (commitMessage commit)
    base = pathKindName olds news
    oldAt = Map.fromList (zip [0 :: Int ..] olds)
    newAt = Map.fromList (zip [0 :: Int ..] news)
    endedUnits = [(i, u) | i <- matchEnded base, Just u <- [Map.lookup i oldAt], structural u]
    freshUnits = [(i, u) | i <- matchNew base, Just u <- [Map.lookup i newAt], structural u]
    make kind relation old new evidence =
      Candidate (candidateIdOf repo (commitHash commit) kind old new) repo (commitHash commit) subject kind relation old new evidence
    refactorKind old new
      | unitPath old /= unitPath new && unitName old == unitName new = "move"
      | unitPath old == unitPath new = "rename"
      | otherwise = "rename-move"
    fileRenames =
      [ make kind "continues" (fileRef (changeOldPath c)) (fileRef (changeNewPath c)) ["git diff-tree -M reports the file renamed at similarity " <> T.pack (show (changeScore c))]
      | c <- changes
      , changeStatus c == 'R'
      , let kind = fileKind (changeOldPath c) (changeNewPath c)
      ]
    fileRef path = Ref path "file" (T.pack (takeFileName path)) (0, 0)
    fileKind a b
      | takeFileName a == takeFileName b = "file-move"
      | takeDirectory a == takeDirectory b = "file-rename"
      | otherwise = "file-rename-move"
    masked u = normaliseText (maskName (unitName u) (unitText u))
    oldMasked = Map.fromListWith (flip (++)) [(masked u, [u]) | (_, u) <- endedUnits, T.length (masked u) >= 40]
    newMasked = Map.fromListWith (flip (++)) [(masked u, [u]) | (_, u) <- freshUnits, T.length (masked u) >= 40]
    identical =
      [ make (refactorKind o n) "continues" (refOf o) (refOf n) ["text identical once the unit's own name is masked and whitespace collapsed (" <> T.pack (show (T.length text)) <> " characters)"]
      | (text, [o]) <- Map.toList oldMasked
      , Just [n] <- [Map.lookup text newMasked]
      ]
    continuedChanged =
      [ (o, n)
      | (oi, ni) <- matchContinued base
      , Just o <- [Map.lookup oi oldAt]
      , Just n <- [Map.lookup ni newAt]
      , structural o
      , normaliseText (unitText o) /= normaliseText (unitText n)
      ]
    extractions =
      [ make "extract" "derives" (refOf o) (refOf h) (extractEvidence "pulled out of" o n h cover remain)
      | (_, h) <- take 400 freshUnits
      , Just (o, n, cover, remain) <- [bestHost h]
      ]
    inlinings =
      [ make "inline" "derives" (refOf h) (refOf n) (extractEvidence "folded into" o n h cover remain)
      | (_, h) <- take 400 endedUnits
      , Just (o, n, cover, remain) <- [bestHostInline h]
      ]
    -- A helper's significant lines, the ones a body would carry and a signature would not.
    significant h = [l | l <- nub (map T.strip (T.lines (unitText h))), T.length l >= 10, not (any (`T.isPrefixOf` l) ["--", "#", "//", "/*", "*", "{-"]), not (unitName h `T.isInfixOf` l)]
    hasLines ls u = let set = Set.fromList (map T.strip (T.lines (unitText u))) in length (filter (`Set.member` set) ls)
    ratio k n = fromIntegral k / fromIntegral (max 1 n) :: Double
    callsName h u = nameIn (unitName h) (unitText u)
    bestHost h =
      let body = significant h
          scored =
            [ (cover, negate remain, (o, n, cover, remain))
            | length body >= 2
            , (o, n) <- continuedChanged
            , unitKind o == unitKind h
            , let cover = ratio (hasLines body o) (length body)
            , let remain = ratio (hasLines body n) (length body)
            , cover >= 0.8
            , remain <= 0.5
            , callsName h n
            , not (callsName h o)
            ]
       in case reverse (sortOn (\(a, b, _) -> (a, b)) scored) of
            ((_, _, best) : _) -> Just best
            [] -> Nothing
    bestHostInline h =
      let body = significant h
          scored =
            [ (cover, negate remain, (o, n, cover, remain))
            | length body >= 2
            , (o, n) <- continuedChanged
            , unitKind o == unitKind h
            , let cover = ratio (hasLines body n) (length body)
            , let remain = ratio (hasLines body o) (length body)
            , cover >= 0.8
            , remain <= 0.5
            , callsName h o
            , not (callsName h n)
            ]
       in case reverse (sortOn (\(a, b, _) -> (a, b)) scored) of
            ((_, _, best) : _) -> Just best
            [] -> Nothing
    extractEvidence verb o n h cover remain =
      [ unitName h <> " (" <> T.pack (unitPath h) <> ") is " <> verb <> " " <> unitName o <> " (" <> T.pack (unitPath o) <> ")"
      , "share of the helper's body lines found in " <> (if verb == "folded into" then "the new" else "the old") <> " function: " <> pct cover <> "; still in the " <> (if verb == "folded into" then "old" else "new") <> " function: " <> pct remain
      , unitName o <> " now " <> (if verb == "folded into" then "no longer calls " else "calls ") <> unitName h
      , "new " <> unitName n <> " spans lines " <> T.pack (show (fst (unitSpan n))) <> "-" <> T.pack (show (snd (unitSpan n)))
      ]
    pct x = T.pack (show (round (x * 100) :: Int)) <> "%"
    tokenSets = Map.fromList [(i, tokensOf (maskName (unitName u) (unitText u))) | (i, u) <- endedUnits ++ freshUnits]
    hints = case mentions of
      [] -> []
      (first : _) ->
          [ make ("hint-" <> first) "continues" (refOf o) (refOf n) ["commit message mentions " <> T.intercalate ", " mentions, "word overlap " <> T.pack (show (fromIntegral (round (s * 100) :: Int) / 100 :: Double)) <> " with the name masked"]
          | (oi, o) <- endedUnits
          , let ranked = reverse (sortOn snd [(ni, jaccard (tokenSets Map.! oi) (tokenSets Map.! ni)) | (ni, _) <- freshUnits])
          , ((ni, s) : rest) <- [ranked]
          , s >= 0.6
          , all ((< s) . snd) (take 1 rest)
          , Just n <- [Map.lookup ni newAt]
          ]
    merge cs = map annotate (mergeBy candidateId cs)
    annotate c
      | null mentions || any ("commit message mentions" `T.isPrefixOf`) (candidateEvidence c) = c
      | otherwise = c {candidateEvidence = candidateEvidence c ++ ["commit message mentions " <> T.intercalate ", " mentions]}

mergeBy :: Ord k => (a -> k) -> [a] -> [a]
mergeBy key = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member (key x) seen = go seen xs
      | otherwise = x : go (Set.insert (key x) seen) xs

nameIn :: Text -> Text -> Bool
nameIn name text
  | T.all (\c -> isAlphaNum c || c == '_') name = Set.member name (tokensOf text)
  | otherwise = name `T.isInfixOf` text

-- | The count of candidates under each repo and kind, before any cap.
countByKind :: [Candidate] -> Map.Map (Text, Text) Int
countByKind cs = Map.fromListWith (+) [((candidateRepo c, candidateKind c), 1) | c <- cs]

-- | At most a number of candidates per repo and kind, taken one from each commit in turn, so a
-- file renamed with forty functions does not fill the review list and every commit is seen.
selectCandidates :: Int -> [Candidate] -> [Candidate]
selectCandidates limit cs = concat [roundRobin limit (byCommit group) | group <- Map.elems groups]
  where
    groups = Map.fromListWith (flip (++)) [((candidateRepo c, candidateKind c), [c]) | c <- cs]
    byCommit group = Map.elems (Map.fromListWith (flip (++)) [(candidateCommit c, [c]) | c <- group])

roundRobin :: Int -> [[a]] -> [a]
roundRobin limit lists = take limit (go (filter (not . null) lists))
  where
    go [] = []
    go ls = [x | (x : _) <- ls] ++ go (filter (not . null) (map (drop 1) ls))
