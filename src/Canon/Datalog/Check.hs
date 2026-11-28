-- | The static checks every program passes before it runs: consistent arity, range restriction,
-- declared and inferred column types, and stratification. They are separate from evaluation so a
-- rules block that cannot be evaluated is reported with a position instead of silently giving a
-- different answer. ref:dec/datalog-stratification
module Canon.Datalog.Check
  ( Analysis (..)
  , analyse
  , checkArity
  , checkSafety
  , inferTypes
  , stratify
  ) where

import Canon.Datalog.Syntax
import Control.Monad (foldM, forM_, zipWithM)
import Control.Monad.State.Strict (State, evalState, get, put)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | What the checks learn that the evaluator needs: each predicate's arity, each column's type when
-- known, and the predicates that have rules grouped into strata, lowest first.
data Analysis = Analysis
  { analysisArity :: Map Predicate Int
  , analysisTypes :: Map Predicate [Maybe ValueType]
  , analysisStrata :: [[Predicate]]
  }
  deriving (Eq, Show)

-- | Runs every check in the order a person would fix them, arity first, and returns what the
-- evaluator needs, so one call decides whether a program may run.
analyse :: Program -> Either DatalogError Analysis
analyse prog = do
  arities <- checkArity prog
  checkSafety prog
  types <- inferTypes prog arities
  strata <- stratify prog
  Right (Analysis arities types strata)

allAtoms :: Program -> [Atom]
allAtoms (Program _ rs qs) = concatMap ruleAtoms rs ++ qs
  where
    ruleAtoms (Rule h body) = h : [a | l <- body, Just a <- [litAtom l]]

litAtom :: Literal -> Maybe Atom
litAtom = \case
  LitPos a -> Just a
  LitNeg a -> Just a
  LitCmp {} -> Nothing

pos2text :: Pos -> Text
pos2text (Pos l c) = T.pack (show l) <> ":" <> T.pack (show c)

-- | Every predicate must have one arity wherever it appears, in declarations, heads, bodies, and
-- queries alike, since a relation of mixed width has no meaning. The error points at the later
-- occurrence and names the earlier.
checkArity :: Program -> Either DatalogError (Map Predicate Int)
checkArity prog = foldM step Map.empty occurrences
  where
    occurrences =
      sortOn
        (\(p, _, _) -> p)
        ( [(declPos d, declName d, length (declColumns d)) | d <- programDecls prog]
            ++ [(atomPos a, atomPredicate a, length (atomArgs a)) | a <- allAtoms prog]
        )
    step seen (pos, name, n) = case Map.lookup name seen of
      Nothing -> Right (Map.insert name n seen)
      Just m
        | m == n -> Right seen
        | otherwise ->
            Left
              ( DatalogError
                  ArityError
                  (Just pos)
                  ( "predicate "
                      <> name
                      <> " has "
                      <> T.pack (show n)
                      <> " arguments here but "
                      <> T.pack (show m)
                      <> " elsewhere"
                  )
              )

-- | Range restriction: every variable of a head, a negated atom, or a comparison must occur in a
-- positive body atom, as in Abiteboul, Hull and Vianu's safe rules, because otherwise the rule
-- ranges over values no relation holds and has no finite answer. ref:dec/datalog-stratification
checkSafety :: Program -> Either DatalogError ()
checkSafety prog = forM_ (programRules prog) $ \(Rule h body) -> do
  let bound =
        Set.fromList
          [v | LitPos a <- body, v <- atomVariables a]
      unsafe pos what t = case t of
        TWild -> Left (DatalogError SafetyError (Just pos) ("wildcard \"_\" is not allowed in " <> what))
        TVar v
          | v `Set.notMember` bound ->
              Left
                ( DatalogError
                    SafetyError
                    (Just pos)
                    ("variable " <> v <> " in " <> what <> " is not bound by a positive body atom")
                )
        _ -> Right ()
  mapM_ (unsafe (atomPos h) "the head") (atomArgs h)
  forM_ body $ \case
    LitPos _ -> Right ()
    LitNeg a -> mapM_ (unsafe (atomPos a) ("the negated atom " <> atomPredicate a)) (filter (/= TWild) (atomArgs a))
    LitCmp pos _ l r -> mapM_ (unsafe pos "a comparison") [l, r]

data Node = NCol Predicate Int | NVar Int Variable | NLit Int
  deriving (Eq, Ord, Show)

data Constraint = Constraint
  { cEdges :: [(Node, Node)]
  , cKnown :: [(Node, (Pos, ValueType))]
  }

-- | Infers each column's type by unifying columns, variables, and constants that must agree, and
-- rejects a program where two of them cannot. A declared type is a constraint like any other, so
-- undeclared predicates are typed from how they are used. ref:dec/datalog-syntax
inferTypes :: Program -> Map Predicate Int -> Either DatalogError (Map Predicate [Maybe ValueType])
inferTypes prog arities = do
  let Constraint edges known = evalState collect 0
      neighbours =
        Map.fromListWith
          (++)
          ( [(a, [b]) | (a, b) <- edges]
              ++ [(b, [a]) | (a, b) <- edges]
              ++ [(n, []) | (n, _) <- known]
              ++ [(NCol p i, []) | (p, n) <- Map.toList arities, i <- [0 .. n - 1]]
          )
      comps =
        stronglyConnComp
          [(n, n, sort ns) | (n, ns) <- Map.toList neighbours]
      members = \case AcyclicSCC n -> [n]; CyclicSCC ns -> ns
      knownMap = Map.fromListWith (++) [(n, [pt]) | (n, pt) <- known]
  colTypes <-
    fmap concat . mapM (resolve knownMap . members) $ comps
  let typeOf' p i = lookup (NCol p i) colTypes
  Right (Map.mapWithKey (\p n -> [typeOf' p i | i <- [0 .. n - 1]]) arities)
  where
    resolve knownMap nodes = do
      let facts' = sort [pt | n <- nodes, pt <- Map.findWithDefault [] n knownMap]
      ty <- case facts' of
        [] -> Right Nothing
        ((p0, t0) : rest) -> case [(p, t) | (p, t) <- rest, t /= t0] of
          [] -> Right (Just t0)
          ((p, t) : _) ->
            Left
              ( DatalogError
                  TypeError
                  (Just p)
                  ( "expected "
                      <> typeName t0
                      <> " (as at "
                      <> pos2text p0
                      <> ") but found "
                      <> typeName t
                  )
              )
      Right [(n, t) | n@(NCol _ _) <- nodes, Just t <- [ty]]

    collect :: State Int Constraint
    collect = do
      let decls =
            [ Constraint [] [(NCol (declName d) i, (declPos d, t))]
            | d <- programDecls prog
            , (i, (_, t)) <- zip [0 ..] (declColumns d)
            ]
          count = length (programRules prog)
      rules <- zipWithM ruleConstraint [0 ..] (programRules prog)
      queries <- zipWithM (\i a -> ruleConstraint (count + i) (Rule a [])) [0 ..] (programQueries prog)
      let cs = decls ++ rules ++ queries
      pure (Constraint (concatMap cEdges cs) (concatMap cKnown cs))

    ruleConstraint :: Int -> Rule -> State Int Constraint
    ruleConstraint ri (Rule h body) = do
      parts <- mapM atomConstraint (h : [a | l <- body, Just a <- [litAtom l]])
      cmps <- mapM cmpConstraint [(p, l, r) | LitCmp p _ l r <- body]
      let cs = parts ++ cmps
      pure (Constraint (concatMap cEdges cs) (concatMap cKnown cs))
      where
        termNode pos = \case
          TVar v -> pure (Just (NVar ri v), [])
          TConst c -> do
            n <- fresh
            pure (Just (NLit n), [(NLit n, (pos, typeOfValue c))])
          TWild -> pure (Nothing, [])
        atomConstraint (Atom pos p args) = do
          rs <- mapM (\(i, t) -> fmap (\(mn, ks) -> (i, mn, ks)) (termNode pos t)) (zip [0 ..] args)
          pure
            ( Constraint
                [(NCol p i, n) | (i, Just n, _) <- rs]
                (concat [ks | (_, _, ks) <- rs])
            )
        cmpConstraint (pos, l, r) = do
          (ln, lk) <- termNode pos l
          (rn, rk) <- termNode pos r
          pure (Constraint [(a, b) | Just a <- [ln], Just b <- [rn]] (lk ++ rk))

    fresh = do
      n <- get
      put (n + 1)
      pure n

-- | Splits the predicates that have rules into strata, lowest first, so each can be computed to
-- completion before anything that negates it reads it. A program with recursion through negation
-- has no stratification, as Apt, Blair and Walker showed it must not, and is rejected with the
-- cycle named. ref:dec/datalog-stratification
stratify :: Program -> Either DatalogError [[Predicate]]
stratify prog = do
  let deps =
        [ (atomPredicate h, atomPredicate a, isNeg, atomPos a)
        | Rule h body <- programRules prog
        , l <- body
        , (a, isNeg) <- case l of
            LitPos x -> [(x, False)]
            LitNeg x -> [(x, True)]
            LitCmp {} -> []
        ]
      heads = Set.fromList [atomPredicate (ruleHead r) | r <- programRules prog]
      preds = Set.toList (heads `Set.union` Set.fromList [b | (_, b, _, _) <- deps])
      adjacency = Map.fromListWith (++) [(a, [b]) | (a, b, _, _) <- deps]
      graph = [(p, p, sort (Map.findWithDefault [] p adjacency)) | p <- preds]
      sccs = stronglyConnComp graph
  forM_ sccs $ \case
    AcyclicSCC _ -> Right ()
    CyclicSCC ps -> do
      let inside = Set.fromList ps
          bad = sortOn (\(_, _, _, p) -> p) [d | d@(a, b, True, _) <- deps, a `Set.member` inside, b `Set.member` inside]
      case listToMaybe bad of
        Nothing -> Right ()
        Just (u, v, _, pos) ->
          let path = findPath inside adjacency v u
              cycleText =
                T.intercalate
                  " -> "
                  ([u, "not " <> v] ++ drop 1 path)
           in Left
                ( DatalogError
                    StratificationError
                    (Just pos)
                    ("recursion through negation: " <> cycleText)
                )
  Right
    [ filter (`Set.member` heads) (sort (flatten scc))
    | scc <- sccs
    , any (`Set.member` heads) (flatten scc)
    ]
  where
    flatten = \case AcyclicSCC p -> [p]; CyclicSCC ps -> ps

-- Breadth-first shortest path from one predicate to another along dependency edges inside a
-- component, neighbours in sorted order so the cycle named is the same every run.
findPath :: Set Predicate -> Map Predicate [Predicate] -> Predicate -> Predicate -> [Predicate]
findPath inside adjacency from to = go [[from]] (Set.singleton from)
  where
    go [] _ = [from, to]
    go ([] : queue) seen = go queue seen
    go (p@(cur : _) : queue) seen
      | cur == to = reverse p
      | otherwise =
          let next =
                [ n
                | n <- sort (Map.findWithDefault [] cur adjacency)
                , n `Set.member` inside
                , n `Set.notMember` seen
                ]
           in go (queue ++ [n : p | n <- next]) (foldr Set.insert seen next)
