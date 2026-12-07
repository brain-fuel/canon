-- | The three-way merge of a ledger by key, which is what `canon merge-ledger` does as git's merge
-- driver and what `canon migrate --rebase` does for each commit it replays. A ledger is one map of
-- entries, so two sides that changed it are merged entry by entry, not line by line: an entry only
-- one side added is added, one a side deleted that the other left is deleted, one only a side
-- changed takes that change, one both changed the same way is taken, and one both changed
-- differently, or one side deleted and the other changed, is a conflict, written between markers
-- around that entry alone while the rest is merged.
--
-- The text of the entries is the lossless text: an entry is the lines from the comment above its
-- key to the line before the next entry's, so a comment above an entry and a note at the end of a
-- line go with it and are never dropped, and an entry is told changed by its text, apart from
-- trailing blanks. The order of the result is the order of our side with the entries only the other
-- side added appended after the last: the fan-in order `canon fmt` writes needs the citations of
-- the whole project, which a driver run in the middle of a merge cannot count cheaply, so `canon fmt`
-- puts the entries in order afterwards and `canon check` names a file that is not. ref:dec/ledger-merge-driver
module Canon.Ledger.Merge
  ( LedgerMerge (..)
  , EntryConflict (..)
  , mergeLedger
  , wholeFileConflict
  ) where

import Canon.Edn.Value (Loc (..), Value (..), forget)
import Canon.Ledger.Edn (parseEntries)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T

-- | The text of the merge, and the entries that conflict in it, in the order they stand.
data LedgerMerge = LedgerMerge
  { mergeText :: Text
  , mergeConflicts :: [EntryConflict]
  }
  deriving (Eq, Show)

-- | An entry the two sides cannot agree on: its key, and whether each side has it, which tells a
-- change of both from a deletion against a change.
data EntryConflict = EntryConflict
  { conflictEntry :: Value
  , conflictOurs :: Bool
  , conflictTheirs :: Bool
  }
  deriving (Eq, Show)

-- One entry of a ledger text: its key, the lines of its text, and its value in a form that does
-- not depend on the order of the fields.
data Slice = Slice
  { sliceKey :: Value
  , sliceLines :: [Text]
  , sliceValue :: Value
  , sliceComments :: [Text]
  }

-- A ledger text cut into the lines before its first entry, its entries, and the lines from its
-- closing brace.
data Cut = Cut [Text] [Slice] [Text]

-- | Merges the two sides of a ledger, given what both started from. Each is the text of a ledger,
-- an empty one standing for no entries, as git gives for a file one side added. The Left is a text
-- that is not a ledger or not in the layout canon writes, an entry to a line and a closing brace on
-- a line of its own, for which the whole file is the conflict. ref:dec/ledger-merge-driver
mergeLedger :: Text -> Text -> Text -> Either Text LedgerMerge
mergeLedger base ours theirs = do
  Cut _ baseSlices _ <- cut base
  Cut before oursSlices after <- cut ours
  Cut _ theirsSlices _ <- cut theirs
  let byKey slices = Map.fromList [(sliceKey s, s) | s <- slices]
      baseMap = byKey baseSlices
      oursMap = byKey oursSlices
      theirsMap = byKey theirsSlices
      -- what each key comes to: Right a slice or its absence, Left a conflict
      verdict key = decide (Map.lookup key baseMap) (Map.lookup key oursMap) (Map.lookup key theirsMap)
      fromOurs = [(sliceKey s, verdict (sliceKey s)) | s <- oursSlices]
      added = [(sliceKey s, verdict (sliceKey s)) | s <- theirsSlices, not (Map.member (sliceKey s) oursMap)]
      pieces = fromOurs ++ added
      entryText (key, v) = case v of
        Right (Just slice) -> sliceLines slice
        Right Nothing -> []
        Left () ->
          concat
            [ ["<<<<<<< ours"]
            , maybe [] sliceLines (Map.lookup key oursMap)
            , ["======="]
            , maybe [] sliceLines (Map.lookup key theirsMap)
            , [">>>>>>> theirs"]
            ]
      conflicts = [EntryConflict key (Map.member key oursMap) (Map.member key theirsMap) | (key, Left ()) <- pieces]
      body = concatMap entryText pieces
      text
        | null oursSlices && null body = if T.null (T.strip ours) then "{}\n" else ours
        | null oursSlices = T.unlines (["{"] ++ body ++ ["}"])
        | otherwise = T.unlines (before ++ body ++ after)
  pure (LedgerMerge text conflicts)

-- What one key comes to in the merge. A slice is the same as another when its lines are the same
-- apart from trailing blanks, or when its value and the comments above it are, which is a change
-- of layout alone.
decide :: Maybe Slice -> Maybe Slice -> Maybe Slice -> Either () (Maybe Slice)
decide base ours theirs = case (ours, theirs) of
  (Nothing, Nothing) -> Right Nothing
  (Just o, Nothing) -> if isNothing base then Right (Just o) else if same base (Just o) then Right Nothing else Left ()
  (Nothing, Just t) -> if isNothing base then Right (Just t) else if same base (Just t) then Right Nothing else Left ()
  (Just o, Just t)
    | same (Just o) (Just t) -> Right (Just o)
    | same base (Just o) -> Right (Just t)
    | same base (Just t) -> Right (Just o)
    | otherwise -> Left ()
  where
    same a b = case (a, b) of
      (Nothing, Nothing) -> True
      (Just x, Just y) -> trimmed x == trimmed y || (sliceValue x == sliceValue y && sliceComments x == sliceComments y)
      _ -> False
    trimmed s = map T.stripEnd (sliceLines s)

-- A ledger text cut into its entries, or why it cannot be.
cut :: Text -> Either Text Cut
cut text
  | T.null (T.strip text) = Right (Cut [] [] [])
  | otherwise = do
      entries <- parseEntries text
      let ls = T.lines text
          keys = [(locLine k, forget k, forget v) | (k, v) <- entries]
          starts = [startOf ls n | (n, _, _) <- keys]
          end = case [n | (n, l) <- zip [1 :: Int ..] ls, T.stripEnd l == "}"] of
            [] -> length ls + 1
            ns -> last ns
      if null keys
        then Right (Cut [] [] [])
        else do
          let firstStart = minimum starts
              keyLines = [n | (n, _, _) <- keys]
          if length keyLines /= length (nub keyLines)
            then Left "two entries begin on one line, so they cannot be told apart by their lines"
            else Right ()
          if end <= last keyLines || T.stripEnd (ls !! (end - 1)) /= "}"
            then Left "the closing brace of the ledger is not on a line of its own after the last entry"
            else Right ()
          let prefix = take (firstStart - 1) ls
              opening = [l | l <- prefix, not (T.null (T.strip l)), not (";" `T.isPrefixOf` T.stripStart l)]
          if map T.strip (drop (length opening - 1) opening) /= ["{"]
            then Left "the first entry of the ledger begins on the line of the opening brace"
            else Right ()
          let slices = [Slice k (take (stop - start) (drop (start - 1) ls)) (canonical v) (commentsOf start n ls) | ((n, k, v), start, stop) <- zip3 keys starts (drop 1 starts ++ [end])]
          Right (Cut prefix slices (drop (end - 1) ls))
  where
    -- the first line of an entry: the comment lines above its key belong to it
    startOf ls n = let up m = if m > 1 && ";" `T.isPrefixOf` T.stripStart (ls !! (m - 2)) then up (m - 1) else m in up n
    commentsOf start n ls = map T.strip (take (n - start) (drop (start - 1) ls))

-- A value with the fields of every map in one order, so that two entries written with their fields
-- in a different order are the same entry.
canonical :: Value -> Value
canonical value = case value of
  EMap ps -> EMap (sortOn fst [(canonical k, canonical v) | (k, v) <- ps])
  EList vs -> EList (map canonical vs)
  EVector vs -> EVector (map canonical vs)
  ESet vs -> ESet (map canonical vs)
  ETagged t v -> ETagged t (canonical v)
  _ -> value

-- | A merge of a file that cannot be merged by entry: the whole of both sides between markers, as
-- git writes a conflict of text. ref:dec/ledger-merge-driver
wholeFileConflict :: Text -> Text -> Text
wholeFileConflict ours theirs = T.unlines ["<<<<<<< ours", T.dropWhileEnd (== '\n') ours, "=======", T.dropWhileEnd (== '\n') theirs, ">>>>>>> theirs"]
