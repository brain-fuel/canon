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

// The canonically commented EDN parser. It is the plain parser with the comment directly above a
// top-level map's entry as the entry's Why, and each entry with a keyword key a unit named by it
// without its colon, so the ledger entry :dec/lossless-green-tree is the unit
// dec/lossless-green-tree. Its value is the unit's How, and when the value is a map the string of
// its :answer field is the unit's Why as well, for now. An entry with any other key is no unit.
// The lexer hook hides every comment that is not directly above an entry of the top map, so such a
// comment is a note; one the parser still cannot place is read as an orphan, as the strayComment
// option says.

parser grammar EDNParser;

options {
    tokenVocab = EDNLexer;
    strayComment = canonicalComment;
}

/** An EDN file: forms up to end of input, of which a map is read by its entries. ref:DEC-edn-grammar */
ednFile
    : (topMap | nonMapForm | discard)* EOF
    ;

/** The map at the top of a file, as a ledger or a config is, whose entries are units. ref:DEC-edn-grammar */
topMap
    : LBRACE (discard | topEntry)* RBRACE
    ;

/** An entry of a top-level map: a unit when its key is a keyword, named by the keyword's name, namespace included, without the colon, with the comment directly above it as its Why and its value as its How. A string, symbol, number, or other scalar key, and a key that is a collection or a tagged element, names no unit, and a comment above such an entry is an orphan. ref:DEC-edn-grammar */
topEntry
    : why = canonicalComment? COLON what = keywordName discard* how = entryValue # entry
    | orphan = canonicalComment? (STRING | SYMBOL | INTEGER | FLOAT | CHARACTER | NIL | TRUE | FALSE) discard* form # scalarEntry
    | orphan = canonicalComment? (listForm | vectorForm | setForm | mapForm | tagged) discard* form # compoundEntry
    ;

/** The name of a keyword. ref:DEC-edn-grammar */
keywordName
    : KEYWORD_NAME
    | ANSWER_NAME
    ;

/** The value of a unit's entry: a map whose :answer string is the unit's Why, as a ledger entry's prose is, for now, or any other value. ref:DEC-edn-grammar */
entryValue
    : answerMap
    | form
    ;

/** A map with an :answer field holding a string, which the unit above it takes as its Why when no comment is above it. ref:DEC-edn-grammar */
answerMap
    : LBRACE (discard | answerPair | mapEntry)* RBRACE
    ;

/** The :answer field of a ledger entry, whose string is read as a Why. ref:DEC-edn-grammar */
answerPair
    : COLON ANSWER_NAME discard* why = answerString
    ;

/** The string of an :answer field, read as documentation written as data. ref:DEC-edn-grammar */
answerString
    : STRING
    ;

/** Any value. ref:DEC-edn-grammar */
form
    : nonMapForm
    | mapForm
    ;

/** Any value but a map, which a file's own map is told apart from. ref:DEC-edn-grammar */
nonMapForm
    : atom
    | listForm
    | vectorForm
    | setForm
    | tagged
    ;

/** An element of a list, vector, or set: a form, or a discarded one. ref:DEC-edn-grammar */
item
    : form
    | discard
    ;

/** A form made to read as nothing, the discards before it counted: in #_ #_ a b both a and b are discarded. ref:DEC-edn-grammar */
discard
    : DISCARD discard* form
    ;

/** A tagged element: a tag and the form it applies to, as #inst "1985-04-12T23:20:50.52Z". ref:DEC-edn-grammar */
tagged
    : TAG discard* form
    ;

/** A list. ref:DEC-edn-grammar */
listForm
    : LPAREN item* RPAREN
    ;

/** A vector. ref:DEC-edn-grammar */
vectorForm
    : LBRACK item* RBRACK
    ;

/** A set. ref:DEC-edn-grammar */
setForm
    : SET_OPEN item* RBRACE
    ;

/** A map: entries of a key form and a value form, so a key with no value is a syntax error. ref:DEC-edn-grammar */
mapForm
    : LBRACE (discard | mapEntry)* RBRACE
    ;

/** An entry of a map below the top. ref:DEC-edn-grammar */
mapEntry
    : form discard* form
    ;

/** A value that holds no other. ref:DEC-edn-grammar */
atom
    : NIL
    | TRUE
    | FALSE
    | STRING
    | CHARACTER
    | INTEGER
    | FLOAT
    | SYMBOL
    | keyword
    ;

/** A keyword: a colon and its name, which the lexer keeps adjacent. ref:DEC-edn-grammar */
keyword
    : COLON keywordName
    ;

/** A canonical comment: one or more comment lines, holding prose, reference citations, and license citations. ref:DEC-comment-reasons ref:DEC-edn-grammar */
canonicalComment
    : (DOC_OPEN docPart*)+
    ;

/** One piece of a canonical comment: a reference citation, a license citation, or prose. ref:DEC-grammar-carries-extraction-rules */
docPart
    : ref = DOC_REF
    | license = DOC_LICENSE
    | DOC_WORD
    | DOC_PUNCT
    ;
