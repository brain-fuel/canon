-- | The merge of a converted ledger into the EDN ledger that is already there, which is what
-- canon migrate --ledgers does when a branch has added entries to a YAML ledger that main has
-- already moved to EDN. Both texts are one map of entries; an entry is found by its key. The
-- entries the EDN lacks are appended after the last of its entries, written as the converter wrote
-- them with the comments above them, and the EDN's own text, its order, comments and layout, is
-- not touched, since the order of the entries is canon fmt's to decide. An entry in both that is
-- the same value after conversion is already there. One that is not is a conflict, reported where
-- it stands on both sides, and then nothing is merged. The ledgers' decoders do not enter into it:
-- keys and values are the located values of the lossless tree, so the verdict files, whose keys
-- are strings, merge by the same rule. ref:dec/migrate-rebase
module Canon.Migrate.Merge
  ( Merged (..)
  , Conflict (..)
  , mergeLedgerText
  ) where

import Canon.Edn.Value (Loc (..), Value (..), forget)
import Canon.Ledger.Edn (parseEntries)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | The text of the ledger after the merge, the keys of the entries it gained, and how many
-- entries were in both.
data Merged = Merged
  { mergedText :: Text
  , mergedAdded :: [Value]
  , mergedSame :: Int
  }
  deriving (Eq, Show)

-- | An entry in both ledgers whose two values differ: the key, and the line of the key in the
-- existing ledger and in the converted text.
data Conflict = Conflict
  { conflictKey :: Value
  , conflictExistingLine :: Int
  , conflictIncomingLine :: Int
  }
  deriving (Eq, Show)

-- A value with the entries of every map in one order, so that two entries written with their
-- fields in a different order are the same entry. ref:dec/migrate-rebase
canonical :: Value -> Value
canonical value = case value of
  EMap ps -> EMap (sortOn fst [(canonical k, canonical v) | (k, v) <- ps])
  EList vs -> EList (map canonical vs)
  EVector vs -> EVector (map canonical vs)
  ESet vs -> ESet (map canonical vs)
  ETagged t v -> ETagged t (canonical v)
  _ -> value

-- | Merges the converted text into the existing one. The outer Left is a text that cannot be
-- read or has no place to append to; the inner is the conflicts. ref:dec/migrate-rebase
mergeLedgerText :: Text -> Text -> Either Text (Either [Conflict] Merged)
mergeLedgerText existing incoming = do
  have <- parseEntries existing
  want <- parseEntries incoming
  let haveMap = Map.fromList [(canonical (forget k), (locLine k, canonical (forget v))) | (k, v) <- have]
      verdicts =
        [ case Map.lookup key haveMap of
            Nothing -> (k, Nothing)
            Just (line, value) -> (k, Just (line, value == canonical (forget v)))
        | (k, v) <- want
        , let key = canonical (forget k)
        ]
      conflicts = [Conflict (forget k) line (locLine k) | (k, Just (line, False)) <- verdicts]
      fresh = [(k, i) | (i, (k, Nothing)) <- zip [0 :: Int ..] verdicts]
      same = length [() | (_, Just (_, True)) <- verdicts]
  if not (null conflicts)
    then Right (Left conflicts)
    else do
      let incomingLines = T.lines incoming
          keyLines = [locLine k | (k, _) <- want]
          starts = map (startOf incomingLines) keyLines
          end = case [n | (n, l) <- zip [1 :: Int ..] incomingLines, T.stripEnd l == "}"] of
            [] -> length incomingLines + 1
            ns -> last ns
          slices = [(start, stop) | (start, stop) <- zip starts (drop 1 starts ++ [end])]
          taken = concat [take (stop - start) (drop (start - 1) incomingLines) | (i, (start, stop)) <- zip [0 :: Int ..] slices, i `elem` map snd fresh]
      text <- append existing taken
      pure (Right (Merged text [forget k | (k, _) <- fresh] same))
  where
    -- the first line of an entry: the comment lines above its key belong to it
    startOf ls n = let up m = if m > 1 && T.isPrefixOf ";;" (T.stripStart (ls !! (m - 2))) then up (m - 1) else m in up n

-- The lines of the new entries placed before the closing brace of the existing map.
-- ref:dec/migrate-rebase
append :: Text -> [Text] -> Either Text Text
append existing new
  | null new = Right existing
  | T.strip existing == "{}" = Right (T.unlines ("{" : new ++ ["}"]))
  | otherwise = case [n | (n, l) <- zip [0 :: Int ..] ls, T.stripEnd l == "}"] of
      [] -> Left "1:1: the ledger has no closing brace on a line of its own, so entries cannot be added to it"
      ns -> let (before, after) = splitAt (last ns) ls in Right (T.unlines (before ++ new ++ after))
  where
    ls = T.lines existing
