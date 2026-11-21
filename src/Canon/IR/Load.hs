-- | Loading a file into the green tree reuses what canon already knows: the interpreter parses it,
-- and extraction finds its units from the grammar's own labels, so the tree is tagged with the
-- same kinds and names a check reports and no second reading of a language exists.
-- ref:DEC-lossless-green-tree
module Canon.IR.Load
  ( greenOfText
  , greenOfFile
  ) where

import Canon.Antlr4.Interpret (Interpreter (..), interpretText, readSourceFile, renderInterpretError)
import Canon.Antlr4.Lexical (lineTable, positionAt)
import Canon.Antlr4.Parse (ParseTree, treeTokens)
import Canon.Antlr4.Token (Token (..), isEofToken)
import Canon.Extract.Grammar (alternativePlans, exportLabelsDeclared, unitsFromTree)
import Canon.IR.Build
import Canon.IR.Green (Unit (..))
import Canon.Model
import Canon.Profile (Profile (..))
import Canon.Span (Span (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)

-- | Parses a source text through a language's interpreter and builds its green tree, tagged with
-- the units extraction finds. A Folio page, which embeds other languages, is left untagged because
-- its units are the blocks tangle reads, not the page grammar's. The language, the project-relative
-- path and the display path are the ones extraction takes.
greenOfText :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> Text -> Either Text Built
greenOfText interpreter language profile idPath path source = do
  tree <- either (Left . renderInterpretError) Right (interpretText interpreter (profileStart profile) path source)
  let identifiers = identifierTokenTypes (interpreterLexer interpreter)
      isIdentifier ty text = Set.member ty identifiers && identifierShaped text
  pure (buildGreen (BuildOptions isIdentifier (unitSpans interpreter language profile idPath path source tree)) source tree)

-- | Reads a file and builds its green tree, returning the source it was read as, since a file that
-- is not UTF-8 is read as Latin-1 and the tree prints that text.
greenOfFile :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> IO (Either Text (Text, Built))
greenOfFile interpreter language profile idPath path = do
  source <- readSourceFile path
  pure (fmap (source,) (greenOfText interpreter language profile idPath path source))

-- | The spans of a file's units, as offsets. Extraction reports a span as a line and column of a
-- token's start and of a token's end, so each is turned back into an offset through the tokens
-- the tree holds.
unitSpans :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> Text -> ParseTree -> [UnitSpan]
unitSpans interpreter language profile idPath path source tree
  | language == "folio" || not (Map.null (profileEmbeds profile)) = []
  | otherwise = case unitsFromTree language profile (alternativePlans parser) (exportLabelsDeclared parser) idPath path source tree of
      Left _ -> []
      Right (root, _, _, _) -> mapMaybe spanOf (drop 1 (allUnits root))
  where
    parser = interpreterParser interpreter
    table = lineTable source
    tokens = [t | t <- treeTokens tree, not (isEofToken t)]
    startOffsets = Map.fromList [(tokenPosition t, tokenStart t) | t <- reverse tokens]
    endOffsets = Map.fromList [(positionAt table (tokenEnd t), tokenEnd t) | t <- reverse tokens]
    spanOf u = do
      let Span from to = whereSpan (answerValue (unitWhere u))
          What name (UnitKind kind) _ = answerValue (unitWhat u)
      s <- Map.lookup from startOffsets
      e <- Map.lookup to endOffsets
      pure (UnitSpan (Unit kind name) s e)
