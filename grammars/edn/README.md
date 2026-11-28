# EDN Grammar

`EDNLexer.g4` and `EDNParser.g4` are a grammar for EDN, the extensible data notation, written for
canon under canon's MIT license (Copyright (c) 2026 brain-fuel) from the
[EDN specification](https://github.com/edn-format/edn). [antlr/grammars-v4](https://github.com/antlr/grammars-v4)
has no EDN grammar, so no line is marked as changed. `canonically_commented/` holds the dialect canon
reads `.edn` files with, declared in canon's own `canon.edn` as the language `edn`. The decision is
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

EDN does not nest by indentation, so neither grammar needs a layout hook, but the dialect's lexer has a
small one, `EDNLexerBase`, because EDN has no line breaks in its tokens and which comment is a Why is
a matter of layout. Every comment is tokenized in a `DocLine` mode as the yaml and HCL dialects' are.

- Each entry of a top-level map whose key is a keyword is a unit of kind `entry`, named by the
  keyword's name with its namespace and without the colon (`:dec/lossless-green-tree` is
  `dec/lossless-green-tree`, `:languages` is `languages`). The value is the unit's How. An entry with
  any other key, a string, a symbol, a number, a collection or a tagged element, is no unit.
- Only a comment on its own lines directly above an entry of the top map is that entry's Why. The hook
  hides every other comment, so it is a note and canon check does not report it: a comment after a
  value on its line, a comment inside a nested collection, a comment outside the top map or parted from
  the next entry by a blank line, and a comment with nothing below it in the map. Hidden comments stay
  in the tree.
- A comment above an entry that is no unit is an orphan, since it reads as a Why that documents
  nothing.
- For now, and to be revisited as necessary, when the value of an entry is a map with an `:answer`
  field holding a string, that string is the unit's Why too, as the prose of a ledger entry; a comment
  above the entry wins over it. The name `answer` has a token of its own in the keyword-name mode for
  this.
- A map below the top, and a file that is not a map, have no units.

A project that wants units from the plain grammar declares them in its `canon.edn`:

```edn
{
  :languages
  {
    :edn
    {
      :extensions [".edn"]
      :lexer "grammars/edn/EDNLexer.g4"
      :parser "grammars/edn/EDNParser.g4"
      :start "ednFile"
      :units
      [
        {
          :rule "keywordEntry"
          :kind "entry"
          :name {:token "KEYWORD_NAME" :index 1}
        }
      ]
    }
  }
}
```

## Layout

`Canon.Edn.Print` writes the Allman layout with short collections inline (owner decision, 2026-11-28): a collection of scalars that fits in 72 characters is on its key's line, and any other collection has its key on its own line, its opening brace or bracket on the next line at the key's indent, its entries two spaces in, and its closer on its own line at the key's indent. The top map's braces are on their own lines.

## Precedent

[clojure/tools.reader](https://github.com/clojure/tools.reader) defines what each form reads as,
and its EDN reader is the reader this grammar matches. [rewrite-clj](https://github.com/clj-commons/rewrite-clj)
keeps the whitespace and comments of EDN and Clojure source in a tree beside the forms, which is
what canon's green tree does for every language. The values are read from that tree by
`Canon.Edn.Value`, and written back by `Canon.Edn.Print`.
