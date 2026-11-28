{-# LANGUAGE ScopedTypeVariables #-}
-- | What a tracked file is to the repository IR, decided from its bytes alone and in this one
-- place: text, which the IR holds, or binary, which it leaves out. A file is binary when a NUL byte
-- stands in its first 8 KB, as git decides it, or when its bytes are not valid UTF-8, so a Latin-1
-- file is binary and nothing is read as a guess. ref:DEC-opaque-files
module Canon.IR.Classify
  ( Classified (..)
  , classifyBytes
  , binaryProbe
  , isBinaryFile
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text.Encoding as TE

-- | A file's bytes as the IR sees them: the text of a text file, or binary.
data Classified
  = Binary
  | Textual Text
  deriving (Eq, Show)

-- | How many leading bytes are searched for a NUL byte.
binaryProbe :: Int
binaryProbe = 8192

-- | Classifies a file's bytes. The empty file is text. A byte order mark is valid UTF-8 and stays in
-- the text as U+FEFF, so the bytes come back exactly. Overlong forms, surrogates and code points
-- above U+10FFFF are not valid UTF-8, and neither is a sequence cut short at the end.
classifyBytes :: B.ByteString -> Classified
classifyBytes bytes
  | B.elem 0 (B.take binaryProbe bytes) = Binary
  | otherwise = either (const Binary) Textual (TE.decodeUtf8' bytes)

-- | Whether the file at a path is binary. A file that cannot be read is not, so that the failure to
-- read it is reported where it is read.
isBinaryFile :: FilePath -> IO Bool
isBinaryFile path = either (\(_ :: IOException) -> False) ((== Binary) . classifyBytes) <$> try (B.readFile path)
