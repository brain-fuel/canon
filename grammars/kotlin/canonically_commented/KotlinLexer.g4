/**
 * Kotlin Grammar for ANTLR v4
 *
 * Based on:
 * jetbrains.github.io/kotlin-spec/#_grammars_and_parsing
 * and
 * kotlinlang.org/docs/reference/grammar.html
 *
 * Tested on
 * github.com/JetBrains/kotlin/tree/master/compiler/testData/psi
 * (stale link)
 */

// $antlr-format alignTrailingComments true, columnLimit 150, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine true, allowShortBlocksOnASingleLine true, minEmptyLines 0, alignSemicolons ownLine
// $antlr-format alignColons trailing, singleLineOverrulesHangingColon true, alignLexerCommands true, alignLabels true, alignTrailers true

lexer grammar KotlinLexer;

// canon: letters and digits are Unicode general categories, [\p{Ll}] and the like, rather than the
// ranges of UnicodeClasses.g4, which canon's lexer tried as tokens at every character and matched
// range by range, several times slower; the categories are the current Unicode version's, as
// Kotlin's own lexer reads them through Java's Character class.

ShebangLine: '#!' ~[\r\n]*;

// canon: in the canonically commented dialect a KDoc comment is a canonical comment on the default
// channel, tokenized in a mode of its own into prose, ref:KEY, and license:KEY. /** opens one; a
// plain block comment may not start with a single star after its opener, so /**/ and /*** stay
// plain by the longest match. A comment nested in a plain one, KDoc or not, is part of it.
DOC_BLOCK_OPEN: '/**' -> pushMode(DocBlock);

DelimitedComment:
    ('/*' (~'*' | '**') (NestedComment | .)*? '*/' | '/**/' | '/***/') -> channel(HIDDEN)
;

fragment NestedComment: '/*' ( NestedComment | .)*? '*/';

LineComment: '//' ~[\r\n]* -> channel(HIDDEN);

WS: [\u0020\u0009\u000C] -> channel(HIDDEN);

NL: '\n' | '\r' '\n'?;

fragment Hidden: DelimitedComment | LineComment | WS;

//SEPARATORS & OPERATIONS

RESERVED         : '...';
DOT              : '.';
COMMA            : ',';
LPAREN           : '(' -> pushMode(Inside);
RPAREN           : ')' -> popMode;
LSQUARE          : '[' -> pushMode(Inside);
RSQUARE          : ']' -> popMode;
LCURL            : '{' -> pushMode(DEFAULT_MODE);
RCURL            : '}' -> popMode;
MULT             : '*';
MOD              : '%';
DIV              : '/';
ADD              : '+';
SUB              : '-';
INCR             : '++';
DECR             : '--';
CONJ             : '&&';
// canon: & joins a definitely non-nullable type, T & Any, Kotlin 1.7.
AMP              : '&';
DISJ             : '||';
EXCL_WS          : '!' Hidden;
EXCL_NO_WS       : '!';
COLON            : ':';
SEMICOLON        : ';';
ASSIGNMENT       : '=';
ADD_ASSIGNMENT   : '+=';
SUB_ASSIGNMENT   : '-=';
MULT_ASSIGNMENT  : '*=';
DIV_ASSIGNMENT   : '/=';
MOD_ASSIGNMENT   : '%=';
ARROW            : '->';
DOUBLE_ARROW     : '=>';
RANGE            : '..';
// canon: the half-open range ..< of Kotlin 1.8.
RANGE_UNTIL      : '..<';
COLONCOLON       : '::';
DOUBLE_SEMICOLON : ';;';
HASH             : '#';
AT               : '@';
AT_WS            : AT (Hidden | NL);
/* Disambiguating ? without spaces and with spaces (sometimes required) */
QUEST_WS     : '?' Hidden;
QUEST_NO_WS  : '?';
LANGLE       : '<';
RANGLE       : '>';
LE           : '<=';
GE           : '>=';
EXCL_EQ      : '!=';
EXCL_EQEQ    : '!==';
AS_SAFE      : 'as?';
EQEQ         : '==';
EQEQEQ       : '===';
SINGLE_QUOTE : '\'';

//KEYWORDS

RETURN_AT   : 'return@' Identifier;
CONTINUE_AT : 'continue@' Identifier;
BREAK_AT    : 'break@' Identifier;

THIS_AT  : 'this@' Identifier;
SUPER_AT : 'super@' Identifier;

PACKAGE     : 'package';
IMPORT      : 'import';
CLASS       : 'class';
INTERFACE   : 'interface';
FUN         : 'fun';
OBJECT      : 'object';
VAL         : 'val';
VAR         : 'var';
TYPE_ALIAS  : 'typealias';
CONSTRUCTOR : 'constructor';
BY          : 'by';
COMPANION   : 'companion';
INIT        : 'init';
THIS        : 'this';
SUPER       : 'super';
TYPEOF      : 'typeof';
WHERE       : 'where';
IF          : 'if';
ELSE        : 'else';
WHEN        : 'when';
TRY         : 'try';
CATCH       : 'catch';
FINALLY     : 'finally';
FOR         : 'for';
DO          : 'do';
WHILE       : 'while';
THROW       : 'throw';
RETURN      : 'return';
CONTINUE    : 'continue';
BREAK       : 'break';
AS          : 'as';
IS          : 'is';
IN          : 'in';
NOT_IS      : '!is' (Hidden | NL);
NOT_IN      : '!in' (Hidden | NL);
OUT         : 'out';
GETTER      : 'get';
SETTER      : 'set';
DYNAMIC     : 'dynamic';
AT_FILE     : '@file';
AT_FIELD    : '@field';
AT_PROPERTY : '@property';
AT_GET      : '@get';
AT_SET      : '@set';
AT_RECEIVER : '@receiver';
AT_PARAM    : '@param';
AT_SETPARAM : '@setparam';
AT_DELEGATE : '@delegate';

//MODIFIERS

PUBLIC      : 'public';
PRIVATE     : 'private';
PROTECTED   : 'protected';
INTERNAL    : 'internal';
ENUM        : 'enum';
SEALED      : 'sealed';
ANNOTATION  : 'annotation';
DATA        : 'data';
INNER       : 'inner';
TAILREC     : 'tailrec';
OPERATOR    : 'operator';
INLINE      : 'inline';
INFIX       : 'infix';
EXTERNAL    : 'external';
SUSPEND     : 'suspend';
OVERRIDE    : 'override';
ABSTRACT    : 'abstract';
FINAL       : 'final';
OPEN        : 'open';
CONST       : 'const';
LATEINIT    : 'lateinit';
VARARG      : 'vararg';
NOINLINE    : 'noinline';
CROSSINLINE : 'crossinline';
REIFIED     : 'reified';

EXPECT : 'expect';
ACTUAL : 'actual';

// canon: value, the modifier of a value class (Kotlin 1.5), is a soft keyword, a name elsewhere.
VALUE : 'value';

// canon: context, which opens context parameters (Kotlin 2.2), is a soft keyword too.
CONTEXT : 'context';

// canon: a string may open with two or more dollars, $$"...", Kotlin 2.2's multi-dollar
// interpolation; its content is lexed as a plain string's, so $$name reads as a dollar and a
// reference and $${...} as a dollar and an expression.
QUOTE_OPEN        : ('$' '$'+)? '"'   -> pushMode(LineString);
TRIPLE_QUOTE_OPEN : ('$' '$'+)? '"""' -> pushMode(MultiLineString);

RealLiteral: FloatLiteral | DoubleLiteral;

FloatLiteral: DoubleLiteral [fF] | DecDigits [fF];

fragment DecDigitOrSeparator : DecDigit | '_';
fragment DecDigits           : DecDigit DecDigitOrSeparator* DecDigit | DecDigit;
fragment DoubleExponent      : [eE] [+-]? DecDigits;

DoubleLiteral: DecDigits? '.' DecDigits DoubleExponent? | DecDigits DoubleExponent;

LongLiteral: (IntegerLiteral | HexLiteral | BinLiteral) 'L';

// canon: an unsigned literal, 1u, 0xFFu, or 1uL (Kotlin 1.5).
UnsignedLiteral: (IntegerLiteral | HexLiteral | BinLiteral) [uU] 'L'?;

IntegerLiteral:
    DecDigitNoZero DecDigitOrSeparator* DecDigit
    | DecDigit // including '0'
;

fragment UnicodeDigit: [\p{Nd}];

fragment DecDigit: '0' ..'9';

fragment DecDigitNoZero: '1' ..'9';

fragment HexDigitOrSeparator: HexDigit | '_';

HexLiteral: '0' [xX] HexDigit HexDigitOrSeparator* HexDigit | '0' [xX] HexDigit;

fragment HexDigit: [0-9a-fA-F];

fragment BinDigitOrSeparator: BinDigit | '_';

BinLiteral: '0' [bB] BinDigit BinDigitOrSeparator* BinDigit | '0' [bB] BinDigit;

fragment BinDigit: [01];

BooleanLiteral: 'true' | 'false';

NullLiteral: 'null';

Identifier:
    (Letter | '_') (Letter | '_' | UnicodeDigit)*
    | '`' ~('\r' | '\n' | '`' | '[' | ']' | '<' | '>')+ '`'
;

fragment IdentifierOrSoftKey:
    Identifier //soft keywords:
    | ABSTRACT
    | ANNOTATION
    | BY
    | CATCH
    | COMPANION
    | CONSTRUCTOR
    | CROSSINLINE
    | DATA
    | DYNAMIC
    | ENUM
    | EXTERNAL
    | FINAL
    | FINALLY
    | GETTER
    | IMPORT
    | INFIX
    | INIT
    | INLINE
    | INNER
    | INTERNAL
    | LATEINIT
    | NOINLINE
    | OPEN
    | OPERATOR
    | OUT
    | OVERRIDE
    | PRIVATE
    | PROTECTED
    | PUBLIC
    | REIFIED
    | SEALED
    | TAILREC
    | SETTER
    | VARARG
    | WHERE
    | EXPECT
    | ACTUAL
    | VALUE // canon: a soft keyword since Kotlin 1.5
    | CONTEXT // canon: a soft keyword since Kotlin 2.2
    //strong keywords
    | CONST
    | SUSPEND
;

IdentifierAt: IdentifierOrSoftKey '@';

FieldIdentifier: '$' IdentifierOrSoftKey; // why is this even needed?

CharacterLiteral: '\'' (EscapeSeq | ~[\n\r'\\]) '\'';

fragment EscapeSeq: UniCharacterLiteral | EscapedIdentifier;

fragment UniCharacterLiteral: '\\' 'u' HexDigit HexDigit HexDigit HexDigit;

fragment EscapedIdentifier: '\\' ('t' | 'b' | 'r' | 'n' | '\'' | '"' | '\\' | '$');

fragment Letter: [\p{Ll}\p{Lm}\p{Lo}\p{Lt}\p{Lu}\p{Nl}];

ErrorCharacter: .;

mode Inside;

Inside_RPAREN  : RPAREN  -> popMode, type(RPAREN);
Inside_RSQUARE : RSQUARE -> popMode, type(RSQUARE);
Inside_LPAREN  : LPAREN  -> pushMode(Inside), type(LPAREN);
Inside_LSQUARE : LSQUARE -> pushMode(Inside), type(LSQUARE);
Inside_LCURL   : LCURL   -> pushMode(DEFAULT_MODE), type(LCURL);
Inside_RCURL   : RCURL   -> popMode, type(RCURL);

Inside_DOT              : DOT               -> type(DOT);
Inside_COMMA            : COMMA             -> type(COMMA);
Inside_MULT             : MULT              -> type(MULT);
Inside_MOD              : MOD               -> type(MOD);
Inside_DIV              : DIV               -> type(DIV);
Inside_ADD              : ADD               -> type(ADD);
Inside_SUB              : SUB               -> type(SUB);
Inside_INCR             : INCR              -> type(INCR);
Inside_DECR             : DECR              -> type(DECR);
Inside_CONJ             : CONJ              -> type(CONJ);
Inside_AMP              : AMP               -> type(AMP); // canon: as AMP
Inside_DISJ             : DISJ              -> type(DISJ);
Inside_EXCL_WS          : '!' (Hidden | NL) -> type(EXCL_WS);
Inside_EXCL_NO_WS       : EXCL_NO_WS        -> type(EXCL_NO_WS);
Inside_COLON            : COLON             -> type(COLON);
Inside_SEMICOLON        : SEMICOLON         -> type(SEMICOLON);
Inside_ASSIGNMENT       : ASSIGNMENT        -> type(ASSIGNMENT);
Inside_ADD_ASSIGNMENT   : ADD_ASSIGNMENT    -> type(ADD_ASSIGNMENT);
Inside_SUB_ASSIGNMENT   : SUB_ASSIGNMENT    -> type(SUB_ASSIGNMENT);
Inside_MULT_ASSIGNMENT  : MULT_ASSIGNMENT   -> type(MULT_ASSIGNMENT);
Inside_DIV_ASSIGNMENT   : DIV_ASSIGNMENT    -> type(DIV_ASSIGNMENT);
Inside_MOD_ASSIGNMENT   : MOD_ASSIGNMENT    -> type(MOD_ASSIGNMENT);
Inside_ARROW            : ARROW             -> type(ARROW);
Inside_DOUBLE_ARROW     : DOUBLE_ARROW      -> type(DOUBLE_ARROW);
Inside_RANGE            : RANGE             -> type(RANGE);
Inside_RANGE_UNTIL      : RANGE_UNTIL       -> type(RANGE_UNTIL); // canon: as RANGE_UNTIL
Inside_RESERVED         : RESERVED          -> type(RESERVED);
Inside_COLONCOLON       : COLONCOLON        -> type(COLONCOLON);
Inside_DOUBLE_SEMICOLON : DOUBLE_SEMICOLON  -> type(DOUBLE_SEMICOLON);
Inside_HASH             : HASH              -> type(HASH);
Inside_AT               : AT                -> type(AT);
Inside_QUEST_WS         : '?' (Hidden | NL) -> type(QUEST_WS);
Inside_QUEST_NO_WS      : QUEST_NO_WS       -> type(QUEST_NO_WS);
Inside_LANGLE           : LANGLE            -> type(LANGLE);
Inside_RANGLE           : RANGLE            -> type(RANGLE);
Inside_LE               : LE                -> type(LE);
Inside_GE               : GE                -> type(GE);
Inside_EXCL_EQ          : EXCL_EQ           -> type(EXCL_EQ);
Inside_EXCL_EQEQ        : EXCL_EQEQ         -> type(EXCL_EQEQ);
Inside_IS               : IS                -> type(IS);
Inside_NOT_IS           : NOT_IS            -> type(NOT_IS);
Inside_NOT_IN           : NOT_IN            -> type(NOT_IN);
Inside_AS               : AS                -> type(AS);
Inside_AS_SAFE          : AS_SAFE           -> type(AS_SAFE);
Inside_EQEQ             : EQEQ              -> type(EQEQ);
Inside_EQEQEQ           : EQEQEQ            -> type(EQEQEQ);
Inside_SINGLE_QUOTE     : SINGLE_QUOTE      -> type(SINGLE_QUOTE);
Inside_QUOTE_OPEN       : QUOTE_OPEN        -> pushMode(LineString), type(QUOTE_OPEN);
Inside_TRIPLE_QUOTE_OPEN:
    TRIPLE_QUOTE_OPEN -> pushMode(MultiLineString), type(TRIPLE_QUOTE_OPEN)
;

Inside_VAL         : VAL         -> type(VAL);
Inside_VAR         : VAR         -> type(VAR);
Inside_FUN         : FUN         -> type(FUN);
Inside_OBJECT      : OBJECT      -> type(OBJECT);
Inside_SUPER       : SUPER       -> type(SUPER);
Inside_IN          : IN          -> type(IN);
Inside_OUT         : OUT         -> type(OUT);
Inside_AT_FIELD    : AT_FIELD    -> type(AT_FIELD);
Inside_AT_FILE     : AT_FILE     -> type(AT_FILE);
Inside_AT_PROPERTY : AT_PROPERTY -> type(AT_PROPERTY);
Inside_AT_GET      : AT_GET      -> type(AT_GET);
Inside_AT_SET      : AT_SET      -> type(AT_SET);
Inside_AT_RECEIVER : AT_RECEIVER -> type(AT_RECEIVER);
Inside_AT_PARAM    : AT_PARAM    -> type(AT_PARAM);
Inside_AT_SETPARAM : AT_SETPARAM -> type(AT_SETPARAM);
Inside_AT_DELEGATE : AT_DELEGATE -> type(AT_DELEGATE);
Inside_THROW       : THROW       -> type(THROW);
Inside_RETURN      : RETURN      -> type(RETURN);
Inside_CONTINUE    : CONTINUE    -> type(CONTINUE);
Inside_BREAK       : BREAK       -> type(BREAK);
Inside_RETURN_AT   : RETURN_AT   -> type(RETURN_AT);
Inside_CONTINUE_AT : CONTINUE_AT -> type(CONTINUE_AT);
Inside_BREAK_AT    : BREAK_AT    -> type(BREAK_AT);
Inside_IF          : IF          -> type(IF);
Inside_ELSE        : ELSE        -> type(ELSE);
Inside_WHEN        : WHEN        -> type(WHEN);
Inside_TRY         : TRY         -> type(TRY);
Inside_CATCH       : CATCH       -> type(CATCH);
Inside_FINALLY     : FINALLY     -> type(FINALLY);
Inside_FOR         : FOR         -> type(FOR);
Inside_DO          : DO          -> type(DO);
Inside_WHILE       : WHILE       -> type(WHILE);

Inside_PUBLIC      : PUBLIC      -> type(PUBLIC);
Inside_PRIVATE     : PRIVATE     -> type(PRIVATE);
Inside_PROTECTED   : PROTECTED   -> type(PROTECTED);
Inside_INTERNAL    : INTERNAL    -> type(INTERNAL);
Inside_ENUM        : ENUM        -> type(ENUM);
Inside_SEALED      : SEALED      -> type(SEALED);
Inside_ANNOTATION  : ANNOTATION  -> type(ANNOTATION);
Inside_DATA        : DATA        -> type(DATA);
Inside_INNER       : INNER       -> type(INNER);
Inside_TAILREC     : TAILREC     -> type(TAILREC);
Inside_OPERATOR    : OPERATOR    -> type(OPERATOR);
Inside_INLINE      : INLINE      -> type(INLINE);
Inside_INFIX       : INFIX       -> type(INFIX);
Inside_EXTERNAL    : EXTERNAL    -> type(EXTERNAL);
Inside_SUSPEND     : SUSPEND     -> type(SUSPEND);
Inside_OVERRIDE    : OVERRIDE    -> type(OVERRIDE);
Inside_ABSTRACT    : ABSTRACT    -> type(ABSTRACT);
Inside_FINAL       : FINAL       -> type(FINAL);
Inside_OPEN        : OPEN        -> type(OPEN);
Inside_CONST       : CONST       -> type(CONST);
Inside_LATEINIT    : LATEINIT    -> type(LATEINIT);
Inside_VARARG      : VARARG      -> type(VARARG);
Inside_NOINLINE    : NOINLINE    -> type(NOINLINE);
Inside_CROSSINLINE : CROSSINLINE -> type(CROSSINLINE);
Inside_REIFIED     : REIFIED     -> type(REIFIED);
Inside_EXPECT      : EXPECT      -> type(EXPECT);
Inside_ACTUAL      : ACTUAL      -> type(ACTUAL);
Inside_VALUE       : VALUE       -> type(VALUE); // canon: as VALUE
Inside_CONTEXT     : CONTEXT     -> type(CONTEXT); // canon: as CONTEXT

Inside_BooleanLiteral   : BooleanLiteral   -> type(BooleanLiteral);
Inside_IntegerLiteral   : IntegerLiteral   -> type(IntegerLiteral);
Inside_HexLiteral       : HexLiteral       -> type(HexLiteral);
Inside_BinLiteral       : BinLiteral       -> type(BinLiteral);
Inside_CharacterLiteral : CharacterLiteral -> type(CharacterLiteral);
Inside_RealLiteral      : RealLiteral      -> type(RealLiteral);
Inside_NullLiteral      : NullLiteral      -> type(NullLiteral);
Inside_LongLiteral      : LongLiteral      -> type(LongLiteral);
Inside_UnsignedLiteral  : UnsignedLiteral  -> type(UnsignedLiteral); // canon: as UnsignedLiteral

Inside_Identifier   : Identifier                       -> type(Identifier);
Inside_IdentifierAt : IdentifierAt                     -> type(IdentifierAt);
// canon: a KDoc comment opens inside parentheses and brackets too, as on a constructor property.
Inside_DOC_BLOCK_OPEN : '/**' -> pushMode(DocBlock), type(DOC_BLOCK_OPEN);
Inside_Comment      : (LineComment | DelimitedComment) -> channel(HIDDEN);
Inside_WS           : WS                               -> channel(HIDDEN);
Inside_NL           : NL                               -> channel(HIDDEN);

mode LineString;

QUOTE_CLOSE: '"' -> popMode;

LineStrRef: FieldIdentifier;

LineStrText: ~('\\' | '"' | '$')+ | '$';

LineStrEscapedChar: EscapedIdentifier | UniCharacterLiteral;

LineStrExprStart: '${' -> pushMode(DEFAULT_MODE);

mode MultiLineString;

TRIPLE_QUOTE_CLOSE: MultiLineStringQuote? '"""' -> popMode;

MultiLineStringQuote: '"'+;

MultiLineStrRef: FieldIdentifier;

MultiLineStrText:
    ~('"' | '$')+
    | '$' // multiline does not support escaping, so only '$' should be disallowed
;

MultiLineStrExprStart: '${' -> pushMode(DEFAULT_MODE);

MultiLineNL: NL -> type(NL);

// canon: a KDoc comment, closed by */; a star that decorates a line is dropped. A block tag such as
// @param or @return is a word of the prose.
mode DocBlock;

DOC_BLOCK_CLOSE : '*/' -> popMode;
// canon: Kotlin's comments nest, so a /* ... */ inside a KDoc comment is part of it, read whole, and
// its */ does not close the KDoc.
DOC_NESTED      : NestedComment -> skip;
DOC_REF         : 'ref:' DocKey;
DOC_LICENSE     : 'license:' DocKey;
DOC_STAR        : '*' -> skip;
DOC_WS          : [ \t\r\n]+ -> skip;
DOC_PUNCT       : [,.;:()!?[\]{}"'`<>=+|];
DOC_WORD        : ~[ \t\r\n*,.;:()!?[\]{}"'`<>=+|]+;

fragment DocKey
    : [A-Za-z0-9] ([A-Za-z0-9._-]* [A-Za-z0-9])?
    | ('dec' | 'req') '/' [A-Za-z0-9] ([A-Za-z0-9._-]* [A-Za-z0-9])?
    ;
