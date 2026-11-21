-- | The red view gives a green node the position, parent and file it was read from. The green tree
-- holds none of them so that equal subtrees are one value; a tool that must say where something is,
-- or must walk upwards, asks for the red view, which is computed from the green tree on demand and
-- is never stored. ref:DEC-lossless-green-tree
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

import Canon.IR.Green
import Data.Text (Text)
import qualified Data.Text as T

-- | A node seen from a file: its green node, its offset in characters from the file's start, its
-- parent, the file's path and the file's text, which positions are counted in.
data Red = Red
  { redGreen :: Green
  , redOffset :: Int
  , redParent :: Maybe Red
  , redPath :: FilePath
  , redSource :: Text
  }

-- | The red view of a whole file, from its green root and its path.
redRoot :: FilePath -> Green -> Red
redRoot path g = Red g 0 Nothing path (render g)

-- | The children of a node, each at its offset: the offset of the node plus the widths of the
-- children before it.
redChildren :: Red -> [Red]
redChildren r = case greenBody (redGreen r) of
  Node _ _ kids -> place kids
  Error _ kids -> place kids
  Leaf {} -> []
  where
    place kids = zipWith (\k o -> Red k o (Just r) (redPath r) (redSource r)) kids (scanl (+) (redOffset r) (map greenWidth kids))

-- | Every leaf under a node, in source order.
redLeaves :: Red -> [Red]
redLeaves r = case greenBody (redGreen r) of
  Leaf {} -> [r]
  _ -> concatMap redLeaves (redChildren r)

-- | Every unit node under a node, outermost first.
redUnits :: Red -> [(Unit, Red)]
redUnits r = [(u, r) | Node _ (Just u) _ <- [greenBody (redGreen r)]] ++ concatMap redUnits (redChildren r)

-- | Where a node's bytes start, leading trivia included.
redStart :: Red -> Int
redStart = redOffset

-- | Where a node's bytes end.
redEnd :: Red -> Int
redEnd r = redOffset r + greenWidth (redGreen r)

-- | Where a node's first token starts, after its leading trivia, which is where an editor would
-- put a cursor on it.
redTextStart :: Red -> Int
redTextStart r = case redLeaves r of
  (l : _) | Leaf _ _ trivia _ _ <- greenBody (redGreen l) -> redOffset l + sum (map (T.length . triviaText) trivia)
  _ -> redOffset r

-- | The one-based line and column of an offset in the file.
redLineColumn :: Red -> Int -> (Int, Int)
redLineColumn r offset = (1 + T.count "\n" before, 1 + T.length (snd (T.breakOnEnd "\n" before)))
  where
    before = T.take offset (redSource r)
