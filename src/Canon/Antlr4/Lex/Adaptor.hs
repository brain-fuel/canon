-- | ANTLR's own meta-grammar delegates its argument and action bookkeeping to a Java LexerAdaptor,
-- and this is that adaptor as a hook. ref:dec/parser-generation
module Canon.Antlr4.Lex.Adaptor
  ( AdaptorState (..)
  , antlrLexerHooks
  , hooksForGrammar
  , hooksForGrammarWith
  , retokenizerFor
  , preprocesses
  , directiveSyntax
  ) where

import Canon.Antlr4.Lex (HookEffect (..), LexerHooks (..), SomeHooks (..), noHooks)
import Canon.Antlr4.Lex.CSharp (csharpLexerHooks)
import Canon.Antlr4.Lex.EDN (ednLexerHooks)
import Canon.Antlr4.Lex.Erlang (erlangPreprocessorHooks)
import Canon.Antlr4.Lex.FSharp (fsharpLexerHooks)
import Canon.Antlr4.Lex.Groovy (groovyLexerHooks)
import Canon.Antlr4.Lex.Go (goLexerHooks)
import Canon.Antlr4.Lex.HCL (hclLexerHooks)
import Canon.Antlr4.Lex.YAML (yamlLexerHooks)
import Canon.Antlr4.Lex.Haskell (haskellLayoutHooks, retagSplices)
import Canon.Antlr4.Lex.JavaScript (javaScriptHooks, typeScriptHooks, typeScriptJsxHooks)
import Canon.Antlr4.Lex.Python (pythonHooks)
import Canon.Antlr4.Lex.Rust (rustLexerHooks)
import Canon.Antlr4.Lex.Scala (scalaLexerHooks)
import Canon.Antlr4.Lex.Swift (swiftLexerHooks)
import Canon.Antlr4.Query (grammarOptions)
import Canon.Antlr4.Syntax
import Canon.Antlr4.Token (Token (..))
import Canon.Preprocessor (Choice, DirectiveSyntax (..))
import Data.Char (isUpper)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as T

-- | The adaptor tracks nesting of arguments and actions so it can set token types and modes the way
-- the Java class does.
data AdaptorState
  = OutsideRule
  | InPrequel
  | InRuleOptions
  | InNamedAction
  | InLexerRule
  | InParserRule
  deriving (Eq, Show)

-- | The hooks for the ANTLR meta-grammar.
antlrLexerHooks :: LexerHooks AdaptorState
antlrLexerHooks = LexerHooks OutsideRule onAction (\_ _ _ _ _ -> True) onEmit
  where
    onAction rule _ _ _ state = case nameText rule of
      "BEGIN_ARGUMENT"
        | state == InLexerRule -> (state, [EffectPushMode (Name "LexerCharSet"), EffectMore])
        | otherwise -> (state, [EffectPushMode (Name "Argument")])
      "END_ARGUMENT" -> (state, [EffectPopMode, EffectSetTypeIfNested (Name "ARGUMENT_CONTENT")])
      _ -> (state, [])

    onEmit token state = case nameText (tokenType token) of
      ty
        | ty `elem` ["OPTIONS", "TOKENS", "CHANNELS"], state == OutsideRule -> ([token], InPrequel)
        | ty == "OPTIONS", state == InLexerRule -> ([token], InRuleOptions)
        | ty == "RBRACE", state == InPrequel -> ([token], OutsideRule)
        | ty == "RBRACE", state == InRuleOptions -> ([token], InLexerRule)
        | ty == "AT", state == OutsideRule -> ([token], InNamedAction)
        | ty == "SEMI", state == InRuleOptions -> ([token], state)
        | ty == "ACTION", state == InNamedAction -> ([token], OutsideRule)
        | ty == "ID" ->
            let retyped = if startsUpper (tokenText token) then Name "TOKEN_REF" else Name "RULE_REF"
                state' = if state == OutsideRule then (if retyped == Name "TOKEN_REF" then InLexerRule else InParserRule) else state
             in ([token {tokenType = retyped}], state')
        | ty == "SEMI" -> ([token], OutsideRule)
        | otherwise -> ([token], state)

    startsUpper t = maybe False (isUpper . fst) (T.uncons t)

-- | Selects the hook port named by a grammar's superClass option, so a grammar declares its base
-- lexer and canon supplies it: ANTLR's own adaptor, Haskell layout, the JavaScript and TypeScript
-- regex and template tracking, Python indentation, and where a Go doc comment may stand.
-- ref:dec/more-languages ref:dec/go-dialect
-- TypeScriptJsxLexerBase is the TypeScript port reading JSX, for a .tsx file. ref:dec/javascript-jsx
-- ScalaLexerBase supplies Scala 3's optional braces. ref:dec/scala-indentation
-- RustLexerBase ends each Rust line doc comment with a token. ref:dec/rust-dialect
hooksForGrammar :: Grammar ann -> SomeHooks
hooksForGrammar = hooksForGrammarWith Nothing

-- | The hook port a grammar selects, reading the conditional branches a build selects where the port
-- preprocesses. ref:dec/preprocessor-builds
hooksForGrammarWith :: Choice -> Grammar ann -> SomeHooks
hooksForGrammarWith choice grammar =
  case superClassOf grammar of
    (Name "LexerAdaptor" : _) -> SomeHooks antlrLexerHooks
    (Name "HaskellBaseLexer" : _) -> SomeHooks (haskellLayoutHooks choice)
    (Name "CSharpLexerBase" : _) -> SomeHooks (csharpLexerHooks choice)
    (Name "FSharpLexerBase" : _) -> SomeHooks (fsharpLexerHooks choice)
    (Name "JavaScriptLexerBase" : _) -> SomeHooks javaScriptHooks
    (Name "TypeScriptLexerBase" : _) -> SomeHooks typeScriptHooks
    (Name "TypeScriptJsxLexerBase" : _) -> SomeHooks typeScriptJsxHooks
    (Name "Python3LexerBase" : _) -> SomeHooks pythonHooks
    (Name "ScalaLexerBase" : _) -> SomeHooks scalaLexerHooks
    (Name "SwiftLexerBase" : _) -> SomeHooks (swiftLexerHooks choice)
    (Name "GoLexerBase" : _) -> SomeHooks goLexerHooks
    (Name "GroovyLexerBase" : _) -> SomeHooks groovyLexerHooks
    (Name "ErlangPreprocessor" : _) -> SomeHooks erlangPreprocessorHooks
    (Name "HCLLexerBase" : _) -> SomeHooks hclLexerHooks
    (Name "YAMLLexerBase" : _) -> SomeHooks yamlLexerHooks
    (Name "RustLexerBase" : _) -> SomeHooks rustLexerHooks
    (Name "EDNLexerBase" : _) -> SomeHooks ednLexerHooks
    _ -> SomeHooks noHooks

-- | Whether the hook port a grammar selects reads #if directives, so a file is read once per build.
preprocesses :: Grammar ann -> Bool
preprocesses grammar = case superClassOf grammar of
  (Name "CSharpLexerBase" : _) -> True
  (Name "HaskellBaseLexer" : _) -> True
  (Name "FSharpLexerBase" : _) -> True
  (Name "SwiftLexerBase" : _) -> True
  _ -> False

-- | How the conditional directives of the language a grammar reads are written: as Swift writes
-- them for the Swift grammar, and as the C preprocessor does for the others. ref:dec/swift-grammar
directiveSyntax :: Grammar ann -> DirectiveSyntax
directiveSyntax grammar = case superClassOf grammar of
  (Name "SwiftLexerBase" : _) -> SwiftDirectives
  _ -> CDirectives

superClassOf :: Grammar ann -> [Name]
superClassOf grammar = [NonEmpty.last v | Option (Name "superClass") (OptionValueName (QualifiedName v)) <- grammarOptions grammar]

-- | What a grammar's base lexer does to the tokens after lexing, for what its lexer rules cannot
-- tell apart: Haskell's splice opener from the operator. ref:dec/haskell-grammar-fixes
retokenizerFor :: Grammar ann -> [Token] -> [Token]
retokenizerFor grammar = case superClassOf grammar of
  (Name "HaskellBaseLexer" : _) -> retagSplices
  _ -> id
