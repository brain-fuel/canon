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

// A parser for EDN, whose values are nil, booleans, strings, characters, numbers, symbols,
// keywords, lists, vectors, maps, sets, and tagged elements, with #_ discarding the form after it.
// A map is a run of entries, each a key form and a value form, with discarded forms among them, so
// a map with a key and no value is a syntax error. The entries of a map at the top of a file are
// rules of their own, so a profile can make each a unit named by its key.

parser grammar EDNParser;

options {
    tokenVocab = EDNLexer;
}

ednFile
    : (topMap | nonMapForm | discard)* EOF
    ;

// The map at the top of a file, as a ledger or a config is.
topMap
    : LBRACE (discard | topEntry)* RBRACE
    ;

// A top-level entry whose key is a keyword, a unit named by the keyword's name, the colon left out.
topEntry
    : COLON KEYWORD_NAME discard* form # keywordEntry
    | (STRING | SYMBOL | INTEGER | FLOAT | CHARACTER | NIL | TRUE | FALSE) discard* form # scalarEntry
    | (listForm | vectorForm | setForm | mapForm | tagged) discard* form # compoundEntry
    ;

form
    : nonMapForm
    | mapForm
    ;

nonMapForm
    : atom
    | listForm
    | vectorForm
    | setForm
    | tagged
    ;

item
    : form
    | discard
    ;

discard
    : DISCARD discard* form
    ;

tagged
    : TAG discard* form
    ;

listForm
    : LPAREN item* RPAREN
    ;

vectorForm
    : LBRACK item* RBRACK
    ;

setForm
    : SET_OPEN item* RBRACE
    ;

mapForm
    : LBRACE (discard | mapEntry)* RBRACE
    ;

mapEntry
    : form discard* form
    ;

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

keyword
    : COLON KEYWORD_NAME
    ;
