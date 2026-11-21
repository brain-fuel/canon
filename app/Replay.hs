-- | The replay executable is a shim over the library, kept apart from the canon executable and the
-- test suite so that replaying history never slows either.
module Main (main) where

import Canon.Replay.Cli (runReplay)
import System.Environment (getArgs)
import System.Exit (exitWith)

-- | Runs the command line it is given and exits with that command's code.
main :: IO ()
main = getArgs >>= runReplay >>= exitWith
