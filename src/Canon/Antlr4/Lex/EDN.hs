-- | EDN has no line breaks in its tokens, so which comments document an entry is a matter of
-- layout, and this hook, selected by the grammar's EDNLexerBase superClass, decides it. A comment
-- is the Why of the entry below it only when it stands on its own lines directly above an entry of
-- the map at the top of the file: it is hidden, so that the parser sees nothing of it, when it
-- follows a value on its line, when it sits inside a nested collection, when it is outside the top
-- map, when a blank line parts it from the next form, and when what follows it is the end of the map
-- or of the file. A hidden comment is a note on what is around it. The comment stays in the tree, as
-- every hidden token does. ref:dec/edn-grammar
module Canon.Antlr4.Lex.EDN
  ( EdnLexerState (..)
  , ednLexerHooks
  ) where

import Canon.Antlr4.Lex (LexerHooks (..))
import Canon.Antlr4.Syntax (Name (..))
import Canon.Antlr4.Token
import Canon.Span (Position (..))
import Data.Text (Text)
import qualified Data.Text as T

-- | The hook state: the open brackets, innermost first, by token type; the line on which the last
-- code token ends; the comment tokens held until the next code token shows whether they document
-- it, with the line of the last of them; and whether the comment being read is a note, which is
-- when it is hidden, or is held.
data EdnLexerState = EdnLexerState
  { brackets :: [Text]
  , lastLine :: Int
  , held :: [Token]
  , heldLine :: Int
  , noteOnly :: Bool
  }
  deriving (Eq, Show)

-- | The hooks for the canonically commented EDN grammar.
ednLexerHooks :: LexerHooks EdnLexerState
ednLexerHooks = LexerHooks (EdnLexerState [] 0 [] 0 True) (\_ _ _ _ s -> (s, [])) (\_ _ _ _ _ -> True) onEmit

onEmit :: Token -> EdnLexerState -> ([Token], EdnLexerState)
onEmit token s
  | tokenChannel token /= defaultChannelName = ([token], s)
  | ty == "DOC_OPEN" = opening token s
  | ty `elem` ["DOC_WORD", "DOC_PUNCT", "DOC_REF", "DOC_LICENSE"] = inside token s
  | otherwise = code token s
  where
    ty = nameText (tokenType token)

-- A comment is held when it is the first thing on its line, directly under no code, in the top map.
-- A held comment that a blank line parts from this one is a note.
opening :: Token -> EdnLexerState -> ([Token], EdnLexerState)
opening token s
  | not ownLine || brackets s /= ["LBRACE"] = ([hidden token], s {noteOnly = True})
  | null (held s) = ([], s {held = [token], heldLine = line token, noteOnly = False})
  | line token == heldLine s + 1 = ([], s {held = held s ++ [token], heldLine = line token, noteOnly = False})
  | otherwise = (map hidden (held s), s {held = [token], heldLine = line token, noteOnly = False})
  where
    ownLine = line token > lastLine s

inside :: Token -> EdnLexerState -> ([Token], EdnLexerState)
inside token s
  | noteOnly s = ([hidden token], s)
  | otherwise = ([], s {held = held s ++ [token]})

-- Code ends the comments held: they document it when it starts on the line below the last of them
-- and is a form, and are notes when a blank line parts them or the code only closes the map.
code :: Token -> EdnLexerState -> ([Token], EdnLexerState)
code token s = (released ++ [token], s {brackets = brackets', lastLine = endLine token, held = [], noteOnly = True})
  where
    ty = nameText (tokenType token)
    documents = not (isEofToken token) && ty /= "RBRACE" && line token == heldLine s + 1
    released = if documents then held s else map hidden (held s)
    brackets'
      | ty `elem` ["LPAREN", "LBRACK", "LBRACE", "SET_OPEN"] = ty : brackets s
      | ty `elem` ["RPAREN", "RBRACK", "RBRACE"] = drop 1 (brackets s)
      | otherwise = brackets s

hidden :: Token -> Token
hidden token = token {tokenChannel = hiddenChannelName}

line :: Token -> Int
line = positionLine . tokenPosition

endLine :: Token -> Int
endLine token = line token + T.count "\n" (T.dropEnd 1 (tokenText token))
