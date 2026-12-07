-- | Reading a grammar file yields both its grammar and its comments, because the comments carry the
-- Why and ANTLR would throw them away. ref:dec/comment-reasons
module Canon.Antlr4.Read
  ( ReadResult (..)
  , ReadError (..)
  , readGrammar
  , readGrammarFile
  , renderReadError
  ) where

import Canon.Antlr4.Comment (Comment, scanComments)
import Canon.Antlr4.Grammar (ParseError (..), parseGrammarText)
import Canon.Antlr4.Syntax (Grammar, Located, Position (..), Span)
import Control.Exception (IOException, try)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.IO.Error (isDoesNotExistError, isPermissionError)

-- | The grammar and its comments together, since both come from one read.
data ReadResult = ReadResult
  { readResultGrammar :: Grammar Span
  , readResultComments :: [Located Comment]
  }
  deriving (Eq, Show)

-- | A read fails at a position, which is what a user needs to fix the file.
data ReadError
  = ReadParseError FilePath ParseError
  | ReadImportCycle FilePath
  | ReadFileUnreadable FilePath Text
  -- ^ the grammar file cannot be read, with the reason the system gave
  deriving (Eq, Show)

-- | Reads grammar text, with the path kept for messages.
readGrammar :: FilePath -> Text -> Either ReadError ReadResult
readGrammar path source = case parseGrammarText source of
  Left err -> Left (ReadParseError path err)
  Right grammar -> Right (ReadResult grammar (scanComments source))

-- | Reads a grammar file from disk.
readGrammarFile :: FilePath -> IO (Either ReadError ReadResult)
readGrammarFile path = do
  text <- try (TIO.readFile path)
  pure $ case text of
    Left (e :: IOException) -> Left (ReadFileUnreadable path (T.pack (ioeReason e)))
    Right source -> readGrammar path source
  where
    ioeReason e
      | isDoesNotExistError e = "the file does not exist"
      | isPermissionError e = "permission denied"
      | otherwise = show e

-- | Renders a read failure as path, line, and column.
renderReadError :: ReadError -> Text
renderReadError (ReadFileUnreadable path why) =
  T.concat
    [ T.pack path
    , ":1:1: the grammar file cannot be read: "
    , why
    , ". A grammar named under .canon/ belongs to a checkout of canon (https://github.com/brain-fuel/canon), whose grammars/ directory the path mirrors: clone it and link it as .canon (ln -s /path/to/canon .canon; a project that wires this itself, as lawspec-dev canon does with CANON_HOME, does it from its own setup), or name a grammar that exists under :languages in canon.edn"
    ]
renderReadError (ReadImportCycle path) = T.pack path <> ": imports itself, directly or through another grammar"
renderReadError (ReadParseError path err) =
  T.concat
    [ T.pack path
    , ":"
    , T.pack (show (positionLine (parseErrorPosition err)))
    , ":"
    , T.pack (show (positionColumn (parseErrorPosition err)))
    , ": "
    , parseErrorMessage err
    ]
