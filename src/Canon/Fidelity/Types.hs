-- | The fidelity table of a format: for each kind of value, what happens to a value of that kind
-- when a view or a codec moves it into the format and back, and which sets of siblings a formatter
-- may reorder. The lossless tree of every format gives back its bytes; a table is about values, not
-- bytes, so it says where a value of a kind keeps its meaning (:round-trip), is changed by a rule
-- that is written down (@{:changed "rule"}@), or cannot be carried at all (:refused). The precedent
-- is the fidelity table of Stardust, whose conversion between formats declares per value what it
-- keeps and what it alters. ref:DEC-fidelity-tables
module Canon.Fidelity.Types
  ( CoreKind (..)
  , ValueKind (..)
  , Outcome (..)
  , Reorderable (..)
  , FidelityTable (..)
  , emptyTable
  , coreKinds
  , coreKindName
  , kindName
  , parseCoreKind
  , outcomeName
  , mergeTables
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | The kinds of value every table is written in: the same nine for every format, so a table of
-- one format can be read against another's.
data CoreKind
  = KindText
  | KindProse
  | KindComment
  | KindCodeBlock
  | KindLink
  | KindNumber
  | KindList
  | KindMap
  | KindUnit
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A kind of value: one of the core kinds, or a kind a format adds by name, such as a version
-- constraint in a Maven pom.
data ValueKind
  = Core CoreKind
  | Named Text
  deriving (Eq, Ord, Show)

-- | What a format does to a value of a kind it is given.
data Outcome
  = RoundTrip
  | Changed Text
  | Refused
  deriving (Eq, Show)

-- | A set of siblings a formatter may put in another order, named by the grammar rule of their
-- parent node: the children of a node of that rule are the set, as the children of @topdecls@ are
-- the top-level declarations of a Haskell module. Nothing is reordered where no rule is named.
newtype Reorderable = Reorderable {reorderableRule :: Text}
  deriving (Eq, Ord, Show)

-- | The outcomes by kind, and the sets that may be reordered.
data FidelityTable = FidelityTable
  { tableOutcomes :: Map ValueKind Outcome
  , tableReorderable :: [Reorderable]
  }
  deriving (Eq, Show)

-- | A table that says nothing.
emptyTable :: FidelityTable
emptyTable = FidelityTable Map.empty []

-- | The core kinds in the order a table lists them.
coreKinds :: [CoreKind]
coreKinds = [minBound .. maxBound]

-- | The name of a core kind as a table writes it.
coreKindName :: CoreKind -> Text
coreKindName k = case k of
  KindText -> "text"
  KindProse -> "prose"
  KindComment -> "comment"
  KindCodeBlock -> "code-block"
  KindLink -> "link"
  KindNumber -> "number"
  KindList -> "list"
  KindMap -> "map"
  KindUnit -> "unit"

-- | The name of a kind as a table writes it.
kindName :: ValueKind -> Text
kindName (Core k) = coreKindName k
kindName (Named n) = n

-- | The core kind a name is, exactly.
parseCoreKind :: Text -> Maybe CoreKind
parseCoreKind n = case [k | k <- coreKinds, coreKindName k == n] of
  (k : _) -> Just k
  [] -> Nothing

-- | An outcome as the table spells it, the rule of a change in quotes.
outcomeName :: Outcome -> Text
outcomeName o = case o of
  RoundTrip -> ":round-trip"
  Refused -> ":refused"
  Changed r -> ":changed " <> T.pack (show (T.unpack r))

-- | A project's table over a default one: its outcome wins for each kind it states, a kind it adds
-- is added, and its reorderable sets are added to the default's, so a project extends the sets and
-- cannot retract one.
mergeTables :: FidelityTable -> FidelityTable -> FidelityTable
mergeTables defaults project =
  FidelityTable
    (Map.union (tableOutcomes project) (tableOutcomes defaults))
    (tableReorderable defaults ++ [r | r <- tableReorderable project, r `notElem` tableReorderable defaults])

