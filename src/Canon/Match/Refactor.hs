-- | The names of refactors. A match derived under a normal form records the steps it needed, in
-- order, as its normalisation signature, and a classifier turns the signature into a name: a
-- conventional one from a small table of Fowler's catalogue where the shape is known, otherwise one
-- composed from the signature, deterministically, and the author's own name where the project has
-- recorded one for that signature. ref:DEC-matcher-refactor-names
module Canon.Match.Refactor
  ( Step (..)
  , Direction (..)
  , Change (..)
  , stepWord
  , signatureOf
  , refactorName
  , kindLabel
  ) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | A rewrite the normal form applies, only to what the change introduced or removed: inline a
-- call to a helper, substitute a local binding, treat parameters as positions and free the added
-- or removed ones, allow a match across kinds and containers, and desugar clauses to a case.
data Step = Inline | Subst | Params | Rehome | Cases
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Whether the change introduced the units a step inlined, removed them, or neither.
data Direction = Added | Removed | Neutral
  deriving (Eq, Ord, Show)

-- | What differs between a unit and its continuation, beyond the steps: whether its name changed
-- and whether it changed file or container.
data Change = Change
  { changeRenamed :: Bool
  , changeMoved :: Bool
  }
  deriving (Eq, Show)

-- | The word a step is written as in a signature.
stepWord :: Step -> Text
stepWord s = case s of
  Inline -> "inline"
  Subst -> "subst"
  Params -> "params"
  Rehome -> "rehome"
  Cases -> "cases"

-- | The normalisation signature of a list of steps: their words joined by a middle dot, in the
-- order the steps ran.
signatureOf :: [Step] -> Text
signatureOf = T.intercalate "\x00b7" . map stepWord

-- | The name of the refactor a match records. The author's names, keyed by signature, come first.
-- Then the conventional name of a known shape, then a name composed from the signature. No steps
-- and no change is no refactor at all, which is the empty name.
refactorName :: Map.Map Text Text -> Text -> Direction -> Change -> [Step] -> Text
refactorName authored kind direction change steps = case Map.lookup (signatureOf steps) authored of
  Just own | not (null steps) -> own
  _ -> case (steps, direction) of
    ([], _) -> plain
    ([Inline], Added) -> "Extract Function"
    ([Inline], Removed) -> "Inline Function"
    ([Params], _) -> "Change Function Declaration"
    ([Inline, Params], _) -> "Change Function Declaration"
    ([Subst], Added) -> "Extract Variable"
    ([Subst], Removed) -> "Inline Variable"
    ([Rehome], _) -> "Move " <> label
    ([Cases], Added) -> "Replace Conditional with Polymorphism"
    ([Cases], Removed) -> "Replace Polymorphism with Conditional"
    _ -> composed
  where
    label = kindLabel kind
    plain = case (changeRenamed change, changeMoved change) of
      (True, True) -> "Rename and Move " <> label
      (True, False) -> "Rename " <> label
      (False, True) -> "Move " <> label
      (False, False) -> T.empty
    composed = T.intercalate " + " (map phrase (sort steps))
    phrase s = case s of
      Inline -> case direction of
        Removed -> "inline"
        _ -> "extract"
      Subst -> "substitute binding"
      Params -> "change parameters"
      Rehome -> "move"
      Cases -> "regroup cases"

-- | A unit kind as a word in a name: functions and methods are functions, anything else is its own
-- kind capitalised.
kindLabel :: Text -> Text
kindLabel kind
  | kind `elem` ["function", "method", "func", "fun", "def"] = "Function"
  | T.null kind = "Unit"
  | otherwise = T.toTitle kind
