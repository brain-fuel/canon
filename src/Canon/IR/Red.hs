-- | The red view gives a node the position, parent and file it was read from. A tree node holds
-- none of them so that equal subtrees are one value; a tool that must say where something is, or
-- must walk upwards, asks for the red view, which is computed from the tree on demand and is never
-- stored. Offsets are characters, as editors count them. ref:dec/lossless-green-tree
module Canon.IR.Red
  ( Red (..)
  , redRoot
  , redChildren
  , redLeaves
  , redUnits
  , redStart
  , redEnd
  , redTextStart
  , redLineColumn
  ) where

import Canon.IR.Green (Green (..), Unit)
import qualified Canon.IR.Tree as T
import Data.Text (Text)
import qualified Data.Text as Text

-- | A node seen from a file: its green node, its offset in characters from the file's start, its
-- parent, the file's path and the file's text, which positions are counted in.
data Red = Red
  { redGreen :: Green
  , redOffset :: Int
  , redParent :: Maybe Red
  , redPath :: FilePath
  , redSource :: Text
  }

-- | The red view of a node, with its offset and its parents read from the tree.
at :: FilePath -> Green -> Red
at path g@(Green t n) = Red g (T.charOffset t (fst (T.span t n))) (fmap (\p -> at path (Green t p)) (T.parent t n)) path (T.source t)

-- | The red view of a whole file, from its green root and its path.
redRoot :: FilePath -> Green -> Red
redRoot = at

-- | The children of a node, each at its offset.
redChildren :: Red -> [Red]
redChildren r = case redGreen r of
  Green t n -> [at (redPath r) (Green t c) | c <- T.children t n]

-- | Every leaf under a node, in source order.
redLeaves :: Red -> [Red]
redLeaves r = case redGreen r of
  Green t n -> [at (redPath r) (Green t c) | c <- T.tokens t n]

-- | Every unit node under a node, outermost first.
redUnits :: Red -> [(Unit, Red)]
redUnits r = case redGreen r of
  Green t n -> [(u, at (redPath r) (Green t m)) | (u, m) <- T.units t n]

-- | Where a node's bytes start, leading trivia included.
redStart :: Red -> Int
redStart = redOffset

-- | Where a node's bytes end.
redEnd :: Red -> Int
redEnd r = case redGreen r of
  Green t n -> T.charOffset t (snd (T.span t n))

-- | Where a node's first token starts, after its leading trivia, which is where an editor would
-- put a cursor on it.
redTextStart :: Red -> Int
redTextStart r = case redGreen r of
  Green t n -> T.charOffset t (T.textStart t n)

-- | The one-based line and column of an offset in the file.
redLineColumn :: Red -> Int -> (Int, Int)
redLineColumn r offset = (1 + Text.count "\n" before, 1 + Text.length (snd (Text.breakOnEnd "\n" before)))
  where
    before = Text.take offset (redSource r)
