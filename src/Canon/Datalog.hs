-- | The entry point to canon's rules engine, a pure-Haskell Datalog with recursion and stratified
-- negation, so that rules written in documentation can run over facts derived from a repository.
-- It re-exports the parts a caller needs so it does not depend on how they are split.
-- ref:DEC-datalog-evaluation
module Canon.Datalog
  ( module Canon.Datalog.Syntax
  , module Canon.Datalog.Parser
  , module Canon.Datalog.Print
  , module Canon.Datalog.Check
  , module Canon.Datalog.Eval
  , module Canon.Datalog.Json
  ) where

import Canon.Datalog.Check
import Canon.Datalog.Eval
import Canon.Datalog.Json
import Canon.Datalog.Parser
import Canon.Datalog.Print
import Canon.Datalog.Syntax
