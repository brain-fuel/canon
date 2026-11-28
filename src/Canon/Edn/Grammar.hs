-- | canon reads EDN with its own grammar, the canonically commented dialect under grammars/edn, so
-- the files it keeps its decisions and configuration in are parsed, hashed and printed back by the
-- same machinery as every other file and no second reading of EDN exists. The grammar is embedded
-- when canon is built, which lets the reader work without a project or a file beside the binary.
-- ref:dec/edn-grammar
module Canon.Edn.Grammar
  ( ednInterpreter
  , ednProfile
  , ednGreen
  ) where

import Canon.Antlr4.Interpret (Interpreter, interpreterFromSources, renderInterpretError)
import Canon.Antlr4.Syntax (Name (..))
import Canon.Embed (embedText)
import Canon.IR.Build (Built)
import Canon.IR.Load (greenOfText)
import Canon.Profile (GrammarSource (..), Profile (..), defaultCommentSyntax)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

lexerSource :: Text
lexerSource = $(embedText "grammars/edn/canonically_commented/EDNLexer.g4")

parserSource :: Text
parserSource = $(embedText "grammars/edn/canonically_commented/EDNParser.g4")

-- | The interpreter of the embedded grammar, or the reason it could not be built, which a canon
-- that was built from a grammar it cannot read would report for every file.
ednInterpreter :: Either Text Interpreter
ednInterpreter = either (Left . renderInterpretError) Right (interpreterFromSources ("EDNLexer.g4", lexerSource) ("EDNParser.g4", parserSource))

-- | The profile canon.edn declares for the language edn: the extension .edn, the two grammar
-- files, and the start rule, with the units the dialect's own labels give.
ednProfile :: Profile
ednProfile =
  Profile
    { profileExtensions = [".edn"]
    , profileGrammar = SplitGrammarFiles "grammars/edn/canonically_commented/EDNLexer.g4" "grammars/edn/canonically_commented/EDNParser.g4"
    , profileStart = Name "ednFile"
    , profileUnits = []
    , profileComments = defaultCommentSyntax
    , profileSignatures = Map.empty
    , profileEmbeds = Map.empty
    , profileHighlight = Map.empty
    , profileFiles = []
    , profileFidelity = Map.empty
    , profileReorderable = []
    }

-- | The lossless green tree of EDN text, under the embedded grammar.
ednGreen :: Text -> Either Text Built
ednGreen source = do
  interpreter <- ednInterpreter
  greenOfText interpreter "edn" ednProfile "<edn>" "<edn>" source
