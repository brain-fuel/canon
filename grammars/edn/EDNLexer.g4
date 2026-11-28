/*
MIT License

Copyright (c) 2026 brain-fuel

Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
documentation files (the "Software"), to deal in the Software without restriction, including without limitation the
rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to permit
persons to whom the Software is furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all copies or substantial portions of the
Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE
WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR
OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
*/

// A lexer for EDN, the extensible data notation of https://github.com/edn-format/edn, written for
// canon from that specification. Commas and every kind of space are whitespace, and a comment
// goes to the hidden channel. A keyword is a colon, which opens the KeywordName mode, and its name,
// so a rule can name a unit by a keyword's name without its colon; nothing may stand between them.

lexer grammar EDNLexer;

/** A comment, which runs to the end of the line. */
COMMENT : ';' ~[\r\n]* -> channel(HIDDEN);

/** Whitespace: spaces, tabs, line breaks, and commas, which EDN reads as whitespace. */
WS : [ \t\r\n\f,]+ -> skip;

LBRACE : '{';
RBRACE : '}';
LBRACK : '[';
RBRACK : ']';
LPAREN : '(';
RPAREN : ')';

/** The opener of a set; its closer is a right brace. */
SET_OPEN : '#{';

/** The discard marker, which makes the next form read as nothing. */
DISCARD : '#_';

/** A tag: a hash and a symbol that starts with a letter, as #inst, #uuid, or #canon/leaf. */
TAG : '#' Alpha SymbolChar* ('/' SymbolChar+)?;

/** The colon of a keyword, whose name is the next token. */
COLON : ':' -> pushMode(KeywordName);

NIL : 'nil';
TRUE : 'true';
FALSE : 'false';

/** A string, which may span lines; a backslash escapes the character after it, and the reader checks which escapes EDN defines. */
STRING : '"' (~["\\] | '\\' .)* '"';

/** A character: a backslash and one character, or newline, return, space, tab, or u and four hexadecimal digits. */
CHARACTER : '\\' ('newline' | 'return' | 'space' | 'tab' | 'u' Hex Hex Hex Hex | ~[ \t\r\n\f]);

/** An integer, with N for an arbitrary-precision one. */
INTEGER : Integral 'N'?;

/** A floating-point number, or a decimal with the M suffix, which may have none of the other parts. */
FLOAT : Integral ('.' Digits Exponent? | Exponent) 'M'? | Integral 'M';

/** A symbol, with at most one slash that separates its namespace from its name; a lone slash is a symbol too. */
SYMBOL : SymbolFirst SymbolChar* ('/' SymbolChar+)? | '/';

fragment Integral : [+-]? ('0' | [1-9] [0-9]*);
fragment Digits : [0-9]+;
fragment Exponent : [eE] [+-]? [0-9]+;
fragment Hex : [0-9a-fA-F];
fragment Alpha : [a-zA-Z];
fragment SymbolFirst : [a-zA-Z.*+!\-_?$%&=<>] | [\p{L}];
fragment SymbolChar : SymbolFirst | [0-9:#];

mode KeywordName;

/** The name of a keyword, with an optional namespace before one slash; it returns to the mode of the colon. */
KEYWORD_NAME : (SymbolChar)+ ('/' SymbolChar+)? -> popMode;
