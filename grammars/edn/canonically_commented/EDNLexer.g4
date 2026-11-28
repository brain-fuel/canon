/**
MIT License
license:MIT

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

// The canonically commented EDN lexer. It is the plain lexer with every comment tokenized in a
// DocLine mode, so the parser can read the comment above a top-level entry as its Why. The
// EDNLexerBase hook hides every comment that is not on its own lines directly above an entry of the
// map at the top of the file: a comment after a value on its line, one inside a nested collection,
// and one parted from the next form by a blank line are notes. The grammar needs no layout hook
// otherwise, since EDN does not nest by indentation and a line break ends a comment in the mode
// itself.

lexer grammar EDNLexer;

options {
    superClass = EDNLexerBase;
}

/** Opens a comment, which is a canonical comment tokenized in the DocLine mode. A semicolon starts a comment wherever a token may start, since no EDN token holds one. ref:DEC-edn-grammar */
DOC_OPEN : ';' -> pushMode(DocLine);

/** Whitespace: spaces, tabs, line breaks, and commas, which EDN reads as whitespace. ref:DEC-edn-grammar */
WS : [ \t\r\n\f,]+ -> skip;

/** Opens a map or a set. ref:DEC-edn-grammar */
LBRACE : '{';

/** Closes a map or a set. ref:DEC-edn-grammar */
RBRACE : '}';

/** Opens a vector. ref:DEC-edn-grammar */
LBRACK : '[';

/** Closes a vector. ref:DEC-edn-grammar */
RBRACK : ']';

/** Opens a list. ref:DEC-edn-grammar */
LPAREN : '(';

/** Closes a list. ref:DEC-edn-grammar */
RPAREN : ')';

/** The opener of a set; its closer is a right brace. ref:DEC-edn-grammar */
SET_OPEN : '#{';

/** The discard marker, which makes the next form read as nothing. ref:DEC-edn-grammar */
DISCARD : '#_';

/** A tag: a hash and a symbol that starts with a letter, as #inst, #uuid, or #canon/leaf. ref:DEC-edn-grammar */
TAG : '#' Alpha SymbolChar* ('/' SymbolChar+)?;

/** The colon of a keyword, whose name is the next token, so a unit is named by a keyword's name without its colon. ref:DEC-edn-grammar */
COLON : ':' -> pushMode(KeywordName);

/** The literal nil. ref:DEC-edn-grammar */
NIL : 'nil';

/** The literal true. ref:DEC-edn-grammar */
TRUE : 'true';

/** The literal false. ref:DEC-edn-grammar */
FALSE : 'false';

/** A string, which may span lines; a backslash escapes the character after it, and the reader checks which escapes EDN defines. ref:DEC-edn-grammar */
STRING : '"' (~["\\] | '\\' .)* '"';

/** A character: a backslash and one character, or newline, return, space, tab, or u and four hexadecimal digits. ref:DEC-edn-grammar */
CHARACTER : '\\' ('newline' | 'return' | 'space' | 'tab' | 'u' Hex Hex Hex Hex | ~[ \t\r\n\f]);

/** An integer, with N for an arbitrary-precision one. ref:DEC-edn-grammar */
INTEGER : Integral 'N'?;

/** A floating-point number, or a decimal with the M suffix, which may have none of the other parts. ref:DEC-edn-grammar */
FLOAT : Integral ('.' Digits Exponent? | Exponent) 'M'? | Integral 'M';

/** A symbol, with at most one slash that separates its namespace from its name; a lone slash is a symbol too. ref:DEC-edn-grammar */
SYMBOL : SymbolFirst SymbolChar* ('/' SymbolChar+)? | '/';

fragment Integral : [+-]? ('0' | [1-9] [0-9]*);

fragment Digits : [0-9]+;

fragment Exponent : [eE] [+-]? [0-9]+;

fragment Hex : [0-9a-fA-F];

fragment Alpha : [a-zA-Z];

fragment SymbolFirst : [a-zA-Z.*+!\-_?$%&=<>] | [\p{L}];

fragment SymbolChar : SymbolFirst | [0-9:#];

mode KeywordName;

/** The name answer, which a ledger entry's prose field has, so the parser can read that field as the entry's Why; any longer name is a plain keyword name by the longest match. ref:DEC-edn-grammar */
ANSWER_NAME : 'answer' -> popMode;

/** The name of a keyword, with an optional namespace before one slash; it returns to the mode of the colon. ref:DEC-edn-grammar */
KEYWORD_NAME : (SymbolChar)+ ('/' SymbolChar+)? -> popMode;

mode DocLine;

/** The line break that ends a comment; the next line's comment, if it opens one, continues it. ref:DEC-edn-grammar */
DOC_LINE_END : '\r'? '\n' -> popMode, skip;

/** A citation of a registry reference inside a canonical comment. ref:DEC-grammar-carries-extraction-rules */
DOC_REF : 'ref:' DocKey;

/** A citation of a registry license inside a canonical comment. ref:DEC-grammar-carries-extraction-rules */
DOC_LICENSE : 'license:' DocKey;

/** Whitespace inside a comment. ref:DEC-edn-grammar */
DOC_WS : [ \t]+ -> skip;

/** Punctuation inside a canonical comment, kept separate so a citation followed by a comma is still a citation. ref:DEC-edn-grammar */
DOC_PUNCT : [,.;:()!?[\]{}"'`<>=+|#*/];

/** A word of prose inside a canonical comment. ref:DEC-edn-grammar */
DOC_WORD : ~[ \t\r\n,.;:()!?[\]{}"'`<>=+|#*/]+;

fragment DocKey
    : [A-Za-z0-9] ([A-Za-z0-9._-]* [A-Za-z0-9])?
    | ('dec' | 'req') '/' [A-Za-z0-9] ([A-Za-z0-9._-]* [A-Za-z0-9])?
    ;
