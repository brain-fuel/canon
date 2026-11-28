{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

-- | Compiles, with type errors deferred, the mistake the tree's type variable exists to prevent:
-- asking one tree about a node of another. Evaluating it throws the type error the compiler found,
-- so the module shows by a test that the mix is refused and is not only a comment. ref:dec/data-oriented-tree
module Canon.IR.TreeDeferred (crossingIsATypeError) where

import Canon.IR.Tree (SomeTree (..), Tree, children, root)
import Control.Exception (TypeError, evaluate, try)

-- | Whether giving a node of the second tree to the first is refused by the compiler.
crossingIsATypeError :: SomeTree -> SomeTree -> IO Bool
crossingIsATypeError (SomeTree a) (SomeTree b) = do
  result <- try (evaluate (mix a b))
  pure (case result of
    Left (_ :: TypeError) -> True
    Right _ -> False)

-- The mistake itself, in a function of its own so that the deferred error is raised when it is run.
mix :: Tree s -> Tree t -> Int
mix a b = length (children a (root b))
{-# NOINLINE mix #-}
