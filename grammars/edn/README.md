# EDN Grammar

`EDNLexer.g4` and `EDNParser.g4` are a grammar for EDN, the extensible data notation, written for
canon under canon's MIT license (Copyright (c) 2026 brain-fuel) from the
[EDN specification](https://github.com/edn-format/edn). [antlr/grammars-v4](https://github.com/antlr/grammars-v4)
has no EDN grammar, so no line is marked as changed. `canonically_commented/` holds the dialect canon
reads `.edn` files with, declared in canon's own `canon.yaml` as the language `edn`. The decision is
recorded as `DEC-edn-grammar` in canon's `canonical_decisions.yaml`.

## What it reads

- `nil`, `true`, and `false`.
- Strings, which may span lines, with a backslash escaping the next character (the reader accepts
  the escapes EDN defines, `\t`, `\r`, `\n`, `\\`, `\"`, and `\uXXXX`).
- Characters: `\c`, `\newline`, `\return`, `\space`, `\tab`, and `\uXXXX`.
- Integers, with `N` for an arbitrary-precision one, and floats, with `M` for an exact decimal.
- Symbols, with at most one slash, and keywords, with a namespace before it.
- Lists, vectors, maps, and sets, with commas as whitespace.
- Tagged elements, as `#inst`, `#uuid`, and `#canon/leaf`, which the reader does not interpret.
- `#_` discard, which makes the next form read as nothing, so `#_ #_ a b` discards both; the
  discarded forms stay in the tree.
- Comments, which go to the hidden channel in the plain grammar.

A map is a run of entries, each a key form and a value form, so a map with a key and no value is a
syntax error. canon's recovery keeps the file whole and puts an error node where the text broke.
A map with a repeated key and a set with a repeated element parse; the value reader rejects them,
as the specification does.

A keyword is its colon, which opens the `KeywordName` mode, and its name: two tokens that nothing
can stand between. That lets the dialect name a unit by a keyword's name without the colon.

## The dialect

EDN does not nest by indentation, so neither grammar needs a lexer hook. In the dialect every
comment is tokenized in a `DocLine` mode as the yaml and HCL dialects' are, and the comment directly
above an entry of a map at the top of a file is the entry's Why.

- Each entry of a top-level map is a unit of kind `entry`, named by its key: a keyword's name with
  its namespace and without the colon (`:dec/lossless-green-tree` is `dec/lossless-green-tree`),
  or any other scalar key as written, a string key without its quotes. A key that is a collection or
  a tagged element names no unit. The value is the unit's How.
- A map below the top, and a file that is not a map, have no units.
- A comment anywhere else, including one after a value on its line, binds to what follows or is
  read as an orphan, as the `strayComment` option says (`DEC-stray-comments`).

A project that wants units from the plain grammar declares them in its `canon.yaml`:

```yaml
languages:
  edn:
    extensions: [.edn]
    lexer: grammars/edn/EDNLexer.g4
    parser: grammars/edn/EDNParser.g4
    start: ednFile
    units:
      - rule: keywordEntry
        kind: entry
        name: {token: KEYWORD_NAME, index: 1}
      - rule: scalarEntry
        kind: entry
        name: {token: STRING, index: 1}
```

## Precedent

[clojure/tools.reader](https://github.com/clojure/tools.reader) defines what each form reads as,
and its EDN reader is the reader this grammar matches. [rewrite-clj](https://github.com/clj-commons/rewrite-clj)
keeps the whitespace and comments of EDN and Clojure source in a tree beside the forms, which is
what canon's green tree does for every language. The values are read from that tree by
`Canon.Edn.Value`, and written back by `Canon.Edn.Print`.
