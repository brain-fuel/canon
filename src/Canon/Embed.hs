-- | Text embedded in the executable when it is built, so a grammar canon reads itself needs no file
-- beside the binary and the build records which file it was made from. ref:dec/edn-grammar
module Canon.Embed
  ( embedText
  ) where

import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Haskell.TH (Exp, Q, litE, runIO, stringL)
import Language.Haskell.TH.Syntax (addDependentFile)

-- | The contents of a UTF-8 file, relative to the package root, as a Text expression. The file is a
-- dependency of the module that splices it in, so an edit rebuilds that module.
embedText :: FilePath -> Q Exp
embedText path = do
  addDependentFile path
  bytes <- runIO (B.readFile path)
  [|T.pack $(litE (stringL (T.unpack (TE.decodeUtf8 bytes))))|]
