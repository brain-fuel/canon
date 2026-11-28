-- | The fidelity table of a format: for each kind of value, what happens to a value of that kind
-- when a view or a codec moves it into the format and back, and which sets of siblings a formatter
-- may reorder. The lossless tree of every format gives back its bytes; a table is about values, not
-- bytes, so it says where a value of a kind keeps its meaning (:round-trip), is changed by a rule
-- that is written down (@{:changed "rule"}@), is declined by canon (:refused) or does not exist in the
-- format (:not-applicable). The precedent is the fidelity table of Stardust, whose conversion between
-- formats declares per value what it keeps and what it alters. ref:dec/fidelity-tables
module Canon.Fidelity.Types
  ( CoreKind (..)
  , ValueKind (..)
  , Outcome (..)
  , At (..)
  , Step (..)
  , plainStep
  , stepRule
  , stepConditional
  , Reorderable (..)
  , Items (..)
  , ReorderEntry (..)
  , bareReorderable
  , reorderableRule
  , reorderableNameText
  , reorderableWithinText
  , reorderablePaths
  , itemPaths
  , applyReorderEntries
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

-- | What a format does to a value of a kind it is given. 'Refused' is a value the format has a place
-- for and canon declines to convert; 'NotApplicable' is a kind that does not exist in the format
-- (Stardust's "Not applicable"), so there is nothing to convert.
data Outcome
  = RoundTrip
  | Changed Text
  | Refused
  | NotApplicable
  deriving (Eq, Show)

-- | A name written in a table with the line and column where it is written, so that a mistake in it is
-- reported there. Two names are equal when their text is, wherever each is written.
data At = At
  { atText :: Text
  , atLine :: Int
  , atColumn :: Int
  }
  deriving (Show)

instance Eq At where
  a == b = atText a == atText b

instance Ord At where
  compare a b = compare (atText a) (atText b)

-- | One step of a path: a grammar rule, and optionally a condition on the node of that rule. A
-- condition says what the rule's name cannot, as that a function is named @init@ or a module has an
-- attribute @macro_use@. @:token@ is a token among the node's own children whose text is this; @:has@
-- is a path of rules below the node, each of which may carry a condition itself, that must reach a
-- node. A step with no condition is written as the rule's name.
data Step = Step
  { stepRuleAt :: At
  , stepToken :: Maybe At
  , stepHas :: Maybe [Step]
  }
  deriving (Eq, Show)

-- | A step that is a rule and nothing more.
plainStep :: At -> Step
plainStep a = Step a Nothing Nothing

-- | The rule of a step as text.
stepRule :: Step -> Text
stepRule = atText . stepRuleAt

-- | Whether a step has a condition.
stepConditional :: Step -> Bool
stepConditional s = stepToken s /= Nothing || stepHas s /= Nothing

-- | Which children of a set may move. A path starts at the child itself and goes down through the
-- steps it is made of, each a child of the one before it, so that @["classBodyDeclaration",
-- "memberDeclaration", "methodDeclaration"]@ is a class member that is a method. A child that
-- matches no path of @Movable@ stays where it is, and so does a child that matches a path of @Fixed@;
-- @MovableExcept@ moves the children of its first paths except those of its second, so that a method
-- moves and a method named @init@ does not.
data Items
  = AllItems
  | Movable [[Step]]
  | Fixed [[Step]]
  | MovableExcept [[Step]] [[Step]]
  deriving (Eq, Show)

-- | A set of siblings a formatter may put in another order: the children of the nodes of a grammar
-- rule, which are all of them, or the ones that @Items@ picks out. Nothing is reordered where no set
-- is declared. A child that does not move keeps its place, and the children on either side of it are
-- reordered only among those on their own side.
data Reorderable = Reorderable
  { reorderableName :: At
  -- ^ What a project calls the set to switch it off, which is its rule unless the set says otherwise.
  , reorderableRuleAt :: At
  -- ^ The rule of the parent whose children are the set.
  , reorderableWithin :: Maybe At
  -- ^ The rule the parent must itself be a child of, for a rule that appears at more than one level.
  , reorderableItems :: Items
  , reorderableAttached :: [[Step]]
  -- ^ Children that stay with the sibling before them, as a Scala end marker stays with its
  -- definition: they move when it moves, and do not end a run.
  , reorderableClauses :: Bool
  -- ^ Whether children that define the same name, as clauses of one function, are one child wherever
  -- they stand, in the order they have (the clauses canon's units merge).
  , reorderableWhy :: Maybe Text
  -- ^ Why the order is not a meaning here, or what is kept in place and why.
  }
  deriving (Eq, Show)

-- | What a table says about a set: it is declared, or a default of the same name is switched off.
data ReorderEntry
  = ReorderOn Reorderable
  | ReorderOff At
  deriving (Eq, Show)

-- | A set of every child of the nodes of a rule.
bareReorderable :: Text -> Reorderable
bareReorderable rule = Reorderable (At rule 0 0) (At rule 0 0) Nothing AllItems [] False Nothing

-- | The rule of a set as text.
reorderableRule :: Reorderable -> Text
reorderableRule = atText . reorderableRuleAt

-- | The name of a set as text.
reorderableNameText :: Reorderable -> Text
reorderableNameText = atText . reorderableName

-- | The rule a set is within, as text.
reorderableWithinText :: Reorderable -> Maybe Text
reorderableWithinText = fmap atText . reorderableWithin

-- | The paths of the children a set names, whether as movable, as fixed or as attached.
reorderablePaths :: Reorderable -> [[Step]]
reorderablePaths r = itemPaths (reorderableItems r) ++ reorderableAttached r

-- | The paths of the movable and fixed children of a set.
itemPaths :: Items -> [[Step]]
itemPaths items = case items of
  AllItems -> []
  Movable ps -> ps
  Fixed ps -> ps
  MovableExcept ms fs -> ms ++ fs

-- | A project's entries over the default sets: a set of the same name replaces the default's in its
-- place, a new set is added at the end, and an entry that switches a set off removes it. An entry that
-- switches off a set no default or earlier entry has is left for the check to report.
applyReorderEntries :: [Reorderable] -> [ReorderEntry] -> [Reorderable]
applyReorderEntries = foldl step
  where
    step sets entry = case entry of
      ReorderOff n -> filter ((/= n) . reorderableName) sets
      ReorderOn r
        | any ((== reorderableName r) . reorderableName) sets -> [if reorderableName s == reorderableName r then r else s | s <- sets]
        | otherwise -> sets ++ [r]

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
  NotApplicable -> ":not-applicable"
  Changed r -> ":changed " <> T.pack (show (T.unpack r))

-- | A project's table over a default one: its outcome wins for each kind it states, a kind it adds
-- is added, and its reorderable entries are applied to the default's sets, replacing a set of the
-- same name, adding a new one, or switching one off.
mergeTables :: FidelityTable -> Map ValueKind Outcome -> [ReorderEntry] -> FidelityTable
mergeTables defaults outcomes entries =
  FidelityTable
    (Map.union outcomes (tableOutcomes defaults))
    (applyReorderEntries (tableReorderable defaults) entries)
