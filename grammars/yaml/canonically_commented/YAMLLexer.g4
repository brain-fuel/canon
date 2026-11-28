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

// The canonically commented YAML lexer, for Pulumi YAML programs. It is the plain lexer with every
// comment tokenized in a DocLine mode, so the parser can read a comment as the Why of the entry
// below it. The YAMLLexerBase hook turns indentation into INDENT, DEDENT, and NEWLINE tokens,
// decides where each block scalar ends, holds comments back until the line below them has its
// layout tokens, and hides a comment that is not directly above code or that follows code on its
// line.

lexer grammar YAMLLexer;

options {
    superClass = YAMLLexerBase;
}

tokens {
    INDENT,
    DEDENT,
    NEWLINE,
    QUOTE_OPEN,
    QUOTED_TEXT,
    QUOTE_CLOSE
}

/** Opens a comment, which is a canonical comment tokenized in the DocLine mode. A hash starts a comment only at the start of a token, since a plain scalar keeps a hash that follows a character other than a space. ref:dec/pulumi-yaml-grammar */
DOC_OPEN : '#' -> pushMode(DocLine);

/** A line break, which the hook reads as layout, so the parser never sees it. ref:dec/pulumi-yaml-grammar */
// canon: line breaks and spaces tell the hook whether a token starts its line, for document markers.
LINE_BREAK : '\r'? '\n' { this.lineBreak(); } -> skip;

/** Spaces and tabs between tokens. */
WS : [ \t]+ { this.space(); } -> skip;

/** The marker that starts a document. The hook reads one that does not start its line as a plain scalar. */
DOCUMENT_START : '---';

/** The marker that ends a document. The hook reads one that does not start its line as a plain scalar. */
DOCUMENT_END : '...';

/** A directive such as %YAML, from the percent sign to the end of the line. */
DIRECTIVE : '%' ~[\r\n]*;

/** The indicator of a block sequence entry, a dash followed by a space or a line break; a dash followed by anything else starts a plain scalar, which is longer. */
DASH : '-';

/** The indicator of a complex mapping key. */
QUESTION : '?';

/** The colon between a mapping key and its value; a colon followed by anything but a space or a line break stays inside a plain scalar, which is longer. */
COLON : ':';

/** Opens a flow sequence, whose contents are tokenized in the Flow mode. */
FLOW_SEQ_OPEN : '[' -> pushMode(Flow);

/** Opens a flow mapping, whose contents are tokenized in the Flow mode. */
FLOW_MAP_OPEN : '{' -> pushMode(Flow);

/** An anchor that names a node. */
ANCHOR : '&' ~[ \t\r\n,[\]{}]+;

/** An alias that refers to an anchored node. */
ALIAS : '*' ~[ \t\r\n,[\]{}]+;

/** A tag that gives a node its type, or a verbatim tag such as !<tag:yaml.org,2002:str>, which may hold commas. */
// canon: verbatim tags.
TAG : '!' ~[ \t\r\n,[\]{}]* | '!<' ~[>\r\n]* '>';

/** A double-quoted scalar, which may span lines. The hook splits it into its quotes and its text, so a quoted key's text is a token of its own. ref:dec/pulumi-yaml-grammar */
DOUBLE_QUOTED : '"' ('\\' . | ~["\\])* '"';

/** A single-quoted scalar, in which two quotes stand for one. The hook splits it like a double-quoted one. ref:dec/pulumi-yaml-grammar */
SINGLE_QUOTED : '\'' ('\'\'' | ~['])* '\'';

/** The header of a literal or folded block scalar, with its chomping and indentation indicators and any comment after it. The hook records the indentation the scalar's lines must exceed, which is that of the key or the sequence entry on the header's line. ref:dec/pulumi-yaml-grammar */
BLOCK_SCALAR : [|>] [-+0-9]* ([ \t]+ ('#' ~[\r\n]*)?)? { this.blockScalarStart(); } -> pushMode(BlockScalar);

/** A plain scalar in block context: it may hold spaces, colons not followed by a space, and hashes not preceded by one, and it cannot start with an indicator unless a dash, question mark, or colon is followed by a character other than a space. ref:dec/pulumi-yaml-grammar */
// canon: at the start of a line, three dashes or dots followed by a space or the line's end are a document marker, not a plain scalar, so `--- !tag` is a marker and a tag.
PLAIN : PlainFirst (PlainInner | [ \t]+ PlainAfterSpace)* { this.notDocumentMarker() }?;

/** A line that continues the plain scalar before it, from the line break that ends the scalar's previous line. The hook's predicate holds when the scalar is in block context and the line is indented past the scalar's parent, so the line may hold indicators, quotes, and brackets, as YAML reads them inside a plain scalar; the hook drops the line breaks and indentation from the token. ref:dec/pulumi-yaml-grammar */
// canon: a continuation line of a plain scalar is one token, so a line such as `if [[ -e f ]]; then` inside a multi-line command reads as text.
PLAIN_CONTINUATION : ('\r'? '\n' [ \t]*)+ {this.plainContinues()}? PlainContinuationFirst (PlainInner | [ \t]+ PlainAfterSpace)*;

fragment PlainContinuationFirst : ~[:# \t\r\n] | ':' ~[ \t\r\n];

fragment PlainFirst : ~[-?:,[\]{}#&*!|>'"%@` \t\r\n] | [-?:] ~[ \t\r\n];

fragment PlainInner : ~[: \t\r\n] | ':' ~[ \t\r\n];

fragment PlainAfterSpace : ~[:# \t\r\n] | ':' ~[ \t\r\n];

mode Flow;

/** Opens a nested flow sequence, typed as FLOW_SEQ_OPEN. */
FLOW_NESTED_SEQ_OPEN : '[' -> pushMode(Flow), type(FLOW_SEQ_OPEN);

/** Opens a nested flow mapping, typed as FLOW_MAP_OPEN. */
FLOW_NESTED_MAP_OPEN : '{' -> pushMode(Flow), type(FLOW_MAP_OPEN);

/** Closes a flow sequence and returns to the enclosing mode. */
FLOW_SEQ_CLOSE : ']' -> popMode;

/** Closes a flow mapping and returns to the enclosing mode. */
FLOW_MAP_CLOSE : '}' -> popMode;

/** The separator of flow collection entries. */
COMMA : ',';

/** The colon of a flow mapping entry, typed as COLON. */
FLOW_COLON : ':' -> type(COLON);

/** A comment inside a flow collection, which documents nothing. */
FLOW_COMMENT : '#' ~[\r\n]* -> channel(HIDDEN);

/** Whitespace and line breaks inside a flow collection, which are not layout. */
FLOW_WS : [ \t\r\n]+ -> skip;

/** An anchor inside a flow collection, typed as ANCHOR. */
FLOW_ANCHOR : '&' ~[ \t\r\n,[\]{}]+ -> type(ANCHOR);

/** An alias inside a flow collection, typed as ALIAS. */
FLOW_ALIAS : '*' ~[ \t\r\n,[\]{}]+ -> type(ALIAS);

/** A tag inside a flow collection, or a verbatim tag, typed as TAG. */
FLOW_TAG : ('!' ~[ \t\r\n,[\]{}]* | '!<' ~[>\r\n]* '>') -> type(TAG);

/** The indicator of a complex key inside a flow collection, typed as QUESTION; a question mark followed by anything but a space starts a plain scalar, which is longer. */
// canon: complex keys in flow collections.
FLOW_QUESTION : '?' -> type(QUESTION);

/** A double-quoted scalar inside a flow collection, typed as DOUBLE_QUOTED. */
FLOW_DOUBLE_QUOTED : '"' ('\\' . | ~["\\])* '"' -> type(DOUBLE_QUOTED);

/** A single-quoted scalar inside a flow collection, typed as SINGLE_QUOTED. */
FLOW_SINGLE_QUOTED : '\'' ('\'\'' | ~['])* '\'' -> type(SINGLE_QUOTED);

/** A plain scalar inside a flow collection, which may span lines and cannot hold a comma or a bracket, except inside a Pulumi interpolation such as ${a}, which canon reads as part of the scalar, as Pulumi means it, beyond strict YAML 1.2. A colon starts one only when no quote or bracket follows it, so the colon of a JSON-like pair is a colon. Typed as PLAIN. ref:dec/pulumi-yaml-grammar */
// canon: a plain scalar in a flow collection may continue on the next line, as YAML folds it.
FLOW_PLAIN : (Interpolation | FlowPlainFirst) (Interpolation | FlowPlainInner | [ \t\r\n]+ (Interpolation | FlowPlainAfterSpace))* -> type(PLAIN);

fragment FlowPlainFirst : ~[-?:,[\]{}#&*!|>'"%@` \t\r\n] | [-?] ~[ \t\r\n,[\]{}] | ':' ~[ \t\r\n,[\]{}"'];

fragment FlowPlainInner : ~[:,[\]{} \t\r\n] | ':' ~[ \t\r\n,[\]{}];

fragment FlowPlainAfterSpace : ~[:#,[\]{} \t\r\n] | ':' ~[ \t\r\n,[\]{}];

fragment Interpolation : '${' ~[}\r\n]* '}';

mode BlockScalar;

/** The line breaks after a line of a block scalar and the indentation of the next line that is not blank. The hook leaves the mode when that indentation does not exceed the scalar's. ref:dec/pulumi-yaml-grammar */
BLOCK_SCALAR_BREAK : ('\r'? '\n' [ \t]*)+ { this.blockScalarBreak(); } -> channel(HIDDEN);

/** The text of one line of a block scalar. */
BLOCK_SCALAR_TEXT : ~[\r\n]+;

mode DocLine;

/** The line break that ends a comment, which the hook reads as layout like any other. */
DOC_LINE_END : '\r'? '\n' { this.lineBreak(); } -> popMode, skip;

/** A citation of a registry reference inside a canonical comment. ref:dec/grammar-carries-extraction-rules */
DOC_REF : 'ref:' DocKey;

/** A citation of a registry license inside a canonical comment. ref:dec/grammar-carries-extraction-rules */
DOC_LICENSE : 'license:' DocKey;

/** Whitespace inside a comment. */
DOC_WS : [ \t]+ -> skip;

/** Punctuation inside a canonical comment, kept separate so a citation followed by a comma is still a citation. */
DOC_PUNCT : [,.;:()!?[\]{}"'`<>=+|#*/];

/** A word of prose inside a canonical comment. */
DOC_WORD : ~[ \t\r\n,.;:()!?[\]{}"'`<>=+|#*/]+;

fragment DocKey
    : [A-Za-z0-9] ([A-Za-z0-9._-]* [A-Za-z0-9])?
    | ('dec' | 'req') '/' [A-Za-z0-9] ([A-Za-z0-9._-]* [A-Za-z0-9])?
    ;
