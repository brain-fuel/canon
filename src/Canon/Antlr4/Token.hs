-- | A token is the unit the lexer produces and the parser consumes, with its channel and position,
-- because ANTLR routes tokens by channel.
module Canon.Antlr4.Token
  ( Token (..)
  , eofTokenName
  , defaultChannelName
  , hiddenChannelName
  , unlexableTokenName
  , isEofToken
  , renderToken
  ) where

import Canon.Antlr4.Syntax (Name (..))
import Canon.Span (Position (..))
import Data.Text (Text)
import qualified Data.Text as T

-- | A token with its type, text, offsets, channel, and position. Every field is strict, so a token
-- never holds a thunk naming the lexer state that made it, which kept every state of a long file
-- alive. ref:DEC-parser-memory
data Token = Token
  { tokenType :: !Name
  , tokenText :: !Text
  , tokenStart :: !Int
  , tokenEnd :: !Int
  , tokenChannel :: !Name
  , tokenPosition :: {-# UNPACK #-} !Position
  }
  deriving (Eq, Ord, Show)

-- | The name of the end-of-input token, which grammars reference as EOF.
eofTokenName :: Name
eofTokenName = Name "EOF"

-- | The name of the channel parsers read.
defaultChannelName :: Name
defaultChannelName = Name "DEFAULT_TOKEN_CHANNEL"

-- | The name of the channel ANTLR calls HIDDEN.
hiddenChannelName :: Name
hiddenChannelName = Name "HIDDEN"

-- | The type of the token that stands for source the lexer could not read: the smallest span from
-- where no rule matched, or where a rule's command could not be carried out, to where lexing went
-- on. It is on the default channel and no terminal of any grammar names it, so the parser's
-- recovery sets it aside as an error. ref:DEC-resilient-recovery
unlexableTokenName :: Name
unlexableTokenName = Name "<unlexable>"

-- | Tells the end-of-input token, which spans and slices must exclude.
isEofToken :: Token -> Bool
isEofToken = (== eofTokenName) . tokenType

-- | Renders a token for messages and trees.
renderToken :: Token -> Text
renderToken t =
  T.concat
    [ nameText (tokenType t)
    , "@"
    , T.pack (show (positionLine (tokenPosition t)))
    , ":"
    , T.pack (show (positionColumn (tokenPosition t)))
    , " "
    , T.pack (show (tokenText t))
    ]
