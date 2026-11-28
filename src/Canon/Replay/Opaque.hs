-- | What a replay makes of the files no language profile reads. Such a file is an opaque node of the
-- repository IR, one token of text with no unit inside, so it has nothing for the unit matcher to
-- pair and cannot move a unit's result. It is mapped by its presentation hash alone: a file with
-- the same bytes at another path is the same file continued, and a file whose bytes changed has
-- ended and a new one has begun. A binary file is not in the IR and is left out here as there.
-- ref:DEC-opaque-files
module Canon.Replay.Opaque
  ( OpaqueOutcome (..)
  , opaqueOutcomes
  , opaqueDelta
  ) where

import Canon.Blake3 (blake3)
import Canon.Git.Shell (runGitBytes)
import Canon.IR.Classify (Classified (..), classifyBytes)
import Canon.Replay.Git (Change (..))
import Control.Exception (IOException, try)
import qualified Data.ByteString as B
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import System.FilePath ((</>))

-- | How an opaque file of a commit maps from before to after.
data OpaqueOutcome
  = OpaqueContinued FilePath FilePath
  | OpaqueEnded FilePath
  | OpaqueStarted FilePath
  deriving (Eq, Ord, Show)

-- | Maps the opaque files of the old side to those of the new, each given as its path and the
-- presentation hash of its bytes. A file keeps its identity while its bytes are the same: the same
-- path first, then the unmatched files of the other side with the same hash, in path order, so
-- that the answer is a function of the two lists and not of the order git listed them in.
opaqueOutcomes :: [(FilePath, B.ByteString)] -> [(FilePath, B.ByteString)] -> [OpaqueOutcome]
opaqueOutcomes olds news = continued ++ [OpaqueEnded p | (p, _) <- oldsLeft] ++ [OpaqueStarted p | (p, _) <- newsLeft]
  where
    sameTier = [(o, n) | o@(po, ho) <- sortOn fst olds, n@(pn, hn) <- news, po == pn, ho == hn]
    takenOld = map (fst . fst) sameTier
    takenNew = map (fst . snd) sameTier
    oldsRest = [o | o@(p, _) <- sortOn fst olds, p `notElem` takenOld]
    newsRest = [n | n@(p, _) <- sortOn fst news, p `notElem` takenNew]
    (moved, oldsLeft, newsLeft) = pairByHash oldsRest newsRest
    continued = [OpaqueContinued po pn | ((po, _), (pn, _)) <- sameTier] ++ [OpaqueContinued po pn | (po, pn) <- moved]

-- Pairs the files of the two sides that have the same hash, the first of each in path order.
pairByHash :: [(FilePath, B.ByteString)] -> [(FilePath, B.ByteString)] -> ([(FilePath, FilePath)], [(FilePath, B.ByteString)], [(FilePath, B.ByteString)])
pairByHash olds news = go olds (Map.fromListWith (flip (++)) [(h, [p]) | (p, h) <- news]) [] []
  where
    go [] avail moved left = (reverse moved, reverse left, [(p, h) | (h, ps) <- Map.toList avail, p <- ps])
    go ((p, h) : rest) avail moved left = case Map.lookup h avail of
      Just (q : qs) -> go rest (if null qs then Map.delete h avail else Map.insert h qs avail) ((p, q) : moved) left
      _ -> go rest avail moved ((p, h) : left)

-- | The outcomes for the changes of a commit, for the files the predicate calls opaque.
-- A side is read from its blob, or from the working tree when a new side has none; a file whose
-- bytes are binary, or that cannot be read, is not an opaque file. The presentation hash of an
-- opaque file is the BLAKE3 of its bytes, which is what its tree's presentation hash is.
opaqueDelta :: (FilePath -> Bool) -> FilePath -> Maybe FilePath -> [Change] -> IO [OpaqueOutcome]
opaqueDelta isOpaque repository worktree changes = do
  olds <- concat <$> mapM oldSide [c | c <- changes, changeStatus c `elem` ("MRD" :: String), isOpaque (changeOldPath c)]
  news <- concat <$> mapM newSide [c | c <- changes, changeStatus c `elem` ("MRAC" :: String), isOpaque (changeNewPath c)]
  pure (opaqueOutcomes olds news)
  where
    oldSide c = hashed (changeOldPath c) (maybe (pure Nothing) fromBlob (changeOldBlob c))
    newSide c = hashed (changeNewPath c) $ case (changeNewBlob c, worktree) of
      (Just blob, _) -> fromBlob blob
      (Nothing, Just dir) -> either (\(_ :: IOException) -> Nothing) Just <$> try (B.readFile (dir </> changeNewPath c))
      (Nothing, Nothing) -> pure Nothing
    fromBlob blob = either (const Nothing) Just <$> runGitBytes repository ["cat-file", "blob", T.unpack blob]
    hashed path load = do
      bytes <- load
      pure $ case fmap classifyBytes bytes of
        Just (Textual _) | Just b <- bytes -> [(path, blake3 b)]
        _ -> []
