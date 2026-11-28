-- | Runs a checked program over facts to its least model, stratum by stratum, and answers queries
-- against the result. Each stratum is computed semi-naively, so a round joins only the tuples new in
-- the previous round, with every relation a join reads indexed on the columns it is probed by.
-- A naive fixpoint is kept alongside as the oracle the semi-naive one is tested against.
-- ref:dec/datalog-evaluation
module Canon.Datalog.Eval
  ( evaluate
  , evaluateNaive
  , query
  ) where

import Canon.Datalog.Check
import Canon.Datalog.Syntax
import Control.Monad (foldM, unless)
import Data.List (minimumBy, partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T

type Env = Map Variable Value

rel :: Facts -> Predicate -> Set Tuple
rel facts p = Map.findWithDefault Set.empty p facts

-- Extends a binding by matching an atom's arguments against one tuple, failing when a constant or
-- an already bound variable disagrees.
matchArgs :: [Term] -> Tuple -> Env -> Maybe Env
matchArgs [] [] env = Just env
matchArgs (t : ts) (v : vs) env = case t of
  TWild -> matchArgs ts vs env
  TConst c -> if c == v then matchArgs ts vs env else Nothing
  TVar x -> case Map.lookup x env of
    Nothing -> matchArgs ts vs (Map.insert x v env)
    Just y -> if y == v then matchArgs ts vs env else Nothing
matchArgs _ _ _ = Nothing

compareValues :: CmpOp -> Value -> Value -> Bool
compareValues op a b = case op of
  OpEq -> a == b
  OpNe -> a /= b
  OpLt -> a < b
  OpLe -> a <= b
  OpGt -> a > b
  OpGe -> a >= b

resolveTerm :: Env -> Term -> Maybe Value
resolveTerm env = \case
  TConst c -> Just c
  TVar v -> Map.lookup v env
  TWild -> Nothing

instantiate :: Env -> [Term] -> Tuple
instantiate env = map $ \case
  TConst c -> c
  TVar v -> env Map.! v
  TWild -> error "wildcard in a rule head, which the safety check rejects"

-- | The answers to an atom over facts as bindings of its variables, deduplicated and sorted, the
-- form @canon query@ prints; a constant argument filters and a repeated variable must agree.
query :: Facts -> Atom -> [Binding]
query facts (Atom _ p args) =
  Set.toAscList (Set.fromList [b | t <- Set.toList (rel facts p), Just b <- [matchArgs args t Map.empty]])

-- | Checks the facts the caller supplies against what the program declares, so a wrongly shaped
-- relation is reported rather than quietly never matching.
checkFacts :: Analysis -> Facts -> Either DatalogError ()
checkFacts an facts = mapM_ check (Map.toList facts)
  where
    check (p, ts) = case Map.lookup p (analysisArity an) of
      Nothing -> Right ()
      Just n -> do
        let tys = Map.findWithDefault [] p (analysisTypes an)
        mapM_ (row p n tys) (Set.toList ts)
    row p n tys t = do
      unless (length t == n) $
        bad p ("has a fact with " <> T.pack (show (length t)) <> " arguments but the program uses " <> T.pack (show n))
      mapM_
        ( \(v, ty) -> case ty of
            Just ty' | typeOfValue v /= ty' -> bad p ("has a fact whose " <> typeName (typeOfValue v) <> " value is in a " <> typeName ty' <> " column")
            _ -> Right ()
        )
        (zip t (tys ++ repeat Nothing))
    bad p msg = Left (DatalogError FactError Nothing ("predicate " <> p <> " " <> msg))

-- | The least model of a program over the given facts, with the facts included. It checks the
-- program first, so only a checked program runs, and drops empty relations so the result is
-- canonical. ref:dec/datalog-evaluation
evaluate :: Program -> Facts -> Either DatalogError Facts
evaluate prog facts = do
  an <- analyse prog
  checkFacts an facts
  let (final, _) = foldl' runStratum (facts, Map.empty) (strataRules prog an)
  Right (normalise final)

-- | The same least model computed by re-running every rule over everything known until nothing
-- changes, with no indexes and no delta. It exists only as the independent reference the semi-naive
-- evaluator is tested against, since a fast evaluator needs something simple to be right against.
-- ref:dec/datalog-evaluation
evaluateNaive :: Program -> Facts -> Either DatalogError Facts
evaluateNaive prog facts = do
  an <- analyse prog
  checkFacts an facts
  Right (normalise (foldl' naiveStratum facts (map snd (strataRules prog an))))

strataRules :: Program -> Analysis -> [(Set Predicate, [Rule])]
strataRules prog an =
  [ (Set.fromList ps, [r | r <- programRules prog, atomPredicate (ruleHead r) `elem` ps])
  | ps <- analysisStrata an
  ]

normalise :: Facts -> Facts
normalise = Map.filter (not . Set.null)

naiveStratum :: Facts -> [Rule] -> Facts
naiveStratum facts rules =
  let new = Map.fromListWith Set.union [(atomPredicate h, Set.singleton (instantiate env (atomArgs h))) | Rule h body <- rules, env <- solveNaive facts body]
      facts' = Map.unionWith Set.union facts new
   in if facts' == facts then facts else naiveStratum facts' rules

solveNaive :: Facts -> [Literal] -> [Env]
solveNaive facts body = foldl' (\envs l -> concatMap (extend l) envs) [Map.empty] (positives ++ others)
  where
    (positives, others) = partition (\case LitPos _ -> True; _ -> False) body
    extend l env = case l of
      LitPos (Atom _ p args) -> [e | t <- Set.toList (rel facts p), Just e <- [matchArgs args t env]]
      LitNeg (Atom _ p args) -> [env | not (any (isJust . (\t -> matchArgs args t env)) (Set.toList (rel facts p)))]
      LitCmp _ op a b -> case (resolveTerm env a, resolveTerm env b) of
        (Just x, Just y) | compareValues op x y -> [env]
        _ -> []

-- Index keyed by predicate and the columns it is probed on, mapping each key to its tuples.
type Indexes = Map (Predicate, [Int]) (Map [Value] [Tuple])

data Source = Full | Delta

type KeyPart = Either Value Variable

data Step
  = Scan Source Predicate [Int] [KeyPart] [(Int, Variable)]
  | Absent Predicate [Int] [KeyPart]
  | Compare CmpOp Term Term

data Db = Db {dbFacts :: Facts, dbIndexes :: Indexes, dbDelta :: Facts}

projectKey :: [Int] -> Tuple -> [Value]
projectKey cols t = [t !! c | c <- cols]

buildIndex :: Set Tuple -> [Int] -> Map [Value] [Tuple]
buildIndex ts cols = Map.fromListWith (++) [(projectKey cols t, [t]) | t <- Set.toList ts]

-- Chooses an order for a rule body: the delta literal first when there is one, then greedily the
-- positive atom with the most columns already bound, avoiding cross products and preferring the
-- smaller relation, with each filter placed as soon as its variables are bound.
orderBody :: (Predicate -> Int) -> Maybe Int -> [Literal] -> [(Literal, Source)]
orderBody size delta body = go Set.empty positives filters
  where
    (positives, filters) = partition (isPos . snd) (zip [0 :: Int ..] body)
    isPos = \case LitPos _ -> True; _ -> False
    go bound ps fs =
      let (ready, waiting) = partition (all (`Set.member` bound) . litVars . snd) fs
          emitted = [(l, Full) | (_, l) <- ready]
       in case ps of
            [] -> emitted ++ [(l, Full) | (_, l) <- waiting]
            _ ->
              let (i, l) = case [x | x@(j, _) <- ps, Just j == delta] of
                    (x : _) -> x
                    [] -> minimumBy (comparing (score bound)) ps
                  src = if Just i == delta then Delta else Full
               in emitted
                    ++ [(l, src)]
                    ++ go (foldr Set.insert bound (litVars l)) (filter ((/= i) . fst) ps) waiting
    score bound (_, l) = case l of
      LitPos a ->
        let cols = length (filter (isBound bound) (atomArgs a))
         in (cols == 0 && not (Set.null bound), negate cols, size (atomPredicate a))
      _ -> (True, 0, 0)
    isBound bound = \case
      TConst _ -> True
      TVar v -> v `Set.member` bound
      TWild -> False
    litVars = \case
      LitPos a -> atomVariables a
      LitNeg a -> atomVariables a
      LitCmp _ _ l r -> termVariables l ++ termVariables r

keyPart :: Term -> Maybe KeyPart
keyPart = \case
  TConst c -> Just (Left c)
  TVar v -> Just (Right v)
  TWild -> Nothing

-- Turns an ordered body into steps, deciding for each atom which columns are probed through an index
-- and which bind or recheck variables.
compileSteps :: [(Literal, Source)] -> [Step]
compileSteps = go Set.empty
  where
    go _ [] = []
    go bound ((l, src) : rest) = case l of
      LitPos (Atom _ p args) ->
        let arg (ks, os, b) (i, t) = case t of
              TConst c -> (ks ++ [(i, Left c)], os, b)
              TVar v
                | v `Set.member` bound -> (ks ++ [(i, Right v)], os, b)
                | otherwise -> (ks, os ++ [(i, v)], Set.insert v b)
              TWild -> (ks, os, b)
            (keys, outs, bound') = foldl' arg ([], [], bound) (zip [0 ..] args)
         in Scan src p (map fst keys) (map snd keys) outs : go bound' rest
      LitNeg (Atom _ p args) ->
        let keys = [(i, k) | (i, t) <- zip [0 ..] args, Just k <- [keyPart t]]
         in Absent p (map fst keys) (map snd keys) : go bound rest
      LitCmp _ op a b -> Compare op a b : go bound rest

stepKeys :: [Step] -> [(Predicate, [Int])]
stepKeys steps =
  [(p, cols) | Scan Full p cols@(_ : _) _ _ <- steps]
    ++ [(p, cols) | Absent p cols@(_ : _) _ <- steps]

runSteps :: Db -> [Step] -> Env -> [Env]
runSteps _ [] env = [env]
runSteps db (step : steps) env = case step of
  Scan src p cols key outs ->
    let k = map (resolve env) key
        candidates = case src of
          Delta -> filter ((== k) . projectKey cols) (Set.toList (rel (dbDelta db) p))
          Full
            | null cols -> Set.toList (rel (dbFacts db) p)
            | otherwise -> Map.findWithDefault [] k (Map.findWithDefault Map.empty (p, cols) (dbIndexes db))
     in concatMap (\t -> maybe [] (runSteps db steps) (bindOuts outs t env)) candidates
  Absent p cols key
    | null cols -> if Set.null (rel (dbFacts db) p) then runSteps db steps env else []
    | otherwise ->
        let k = map (resolve env) key
         in if Map.member k (Map.findWithDefault Map.empty (p, cols) (dbIndexes db)) then [] else runSteps db steps env
  Compare op a b -> case (resolveTerm env a, resolveTerm env b) of
    (Just x, Just y) | compareValues op x y -> runSteps db steps env
    _ -> []
  where
    resolve e = either id (e Map.!)
    bindOuts outs t e = foldM (\acc (i, v) -> bind acc v (t !! i)) e outs
    bind e v x = case Map.lookup v e of
      Nothing -> Just (Map.insert v x e)
      Just y -> if y == x then Just e else Nothing

-- The tuples the plans derive that the facts do not already hold, by predicate.
derive :: Db -> [(Atom, [Step])] -> Facts
derive db plans =
  Map.filter (not . Set.null) $
    Map.mapWithKey (\p s -> s `Set.difference` rel (dbFacts db) p) $
      Map.fromListWith
        Set.union
        [ (atomPredicate h, Set.fromList [instantiate env (atomArgs h) | env <- runSteps db steps Map.empty])
        | (h, steps) <- plans
        ]

-- Adds new tuples to the facts and to every index over their predicates.
absorb :: (Facts, Indexes) -> Facts -> (Facts, Indexes)
absorb (facts, idx) new = (Map.unionWith Set.union facts new, Map.mapWithKey add idx)
  where
    add (p, cols) m = case Map.lookup p new of
      Nothing -> m
      Just ts -> foldl' (\acc t -> Map.insertWith (++) (projectKey cols t) [t] acc) m (Set.toList ts)

-- Computes one stratum to its fixpoint. The first round runs every rule over everything known; each
-- later round runs a rule once per recursive body atom, with that atom reading only the tuples new
-- in the previous round, until a round adds nothing.
runStratum :: (Facts, Indexes) -> (Set Predicate, [Rule]) -> (Facts, Indexes)
runStratum (facts, idx) (preds, rules) = loop (absorb (facts, idx1) round0) round0
  where
    size p = Set.size (rel facts p)
    initial = [(ruleHead r, compileSteps (orderBody size Nothing (ruleBody r))) | r <- rules]
    recursive =
      [ (ruleHead r, compileSteps (orderBody size (Just i) (ruleBody r)))
      | r <- rules
      , (i, LitPos a) <- zip [0 ..] (ruleBody r)
      , atomPredicate a `Set.member` preds
      ]
    needed = Set.fromList (concatMap (stepKeys . snd) (initial ++ recursive))
    idx1 = Set.foldl' ensure idx needed
    ensure ix k@(p, cols)
      | Map.member k ix = ix
      | otherwise = Map.insert k (buildIndex (rel facts p) cols) ix
    round0 = derive (Db facts idx1 Map.empty) initial
    loop st@(fs, ix) delta
      | Map.null delta = st
      | otherwise =
          let new = derive (Db fs ix delta) recursive
           in loop (absorb st new) new
