---
id: canon.reference.check
kind: reference
title: What canon check reads and reports
---
# canon check

`canon check` reads a project and reports findings, and exits with failure when any is failing. By default it reports the findings on what changed since the last release; `canon check --all` reports every finding, and `--base`, `--head`, `--staged` and `--unstaged` choose the sides of the diff (dec/check-diff-scope).

## The merge driver hint

When `.gitattributes` gives the ledgers the merge driver `canon-ledger` and the clone's git configuration does not set `merge.canon-ledger.driver`, git would merge the ledgers as text, so the check prints one line, which does not fail it: `info: .gitattributes gives the ledgers the merge driver canon-ledger, and this clone's git configuration does not set it, so git merges them as text; run \`canon setup-git\``. See [the ledgers](ledgers.md#the-merge-driver) (dec/ledger-merge-driver).

## The round-trip gate

Every text file of the project is read into the repository IR and printed back, and the bytes printed must be the bytes read (dec/round-trip-gate). A file a language profile owns is read by the grammar of that profile; a file no profile owns is one opaque node. The check prints one line, for example:

```
info: round trip: 618 text files printed back byte for byte, 0 binary files left out
```

A file whose tree prints differently is a failing finding at the first byte that differs, with an excerpt of each side:

```
src/Main.hs:12:5: round trip: the tree prints back differently, expected " = 1\n" but got "  = 1\n"
```

The column is a byte column. An excerpt is at most 24 bytes, written as Haskell writes a string, and `<end of file>` where one side has ended. A file that no tree could be built for is reported as `file: round trip: no tree was built for the file ...`, unless its extraction failed too, which is reported alone.

| What | The gate's answer |
| --- | --- |
| A file that does not parse | Not a round-trip failure: its bytes are in error nodes and the extraction reports the syntax error once. |
| A binary file (a NUL byte in the first 8 KB, or bytes that are not UTF-8) | Left out, counted in the line above. |
| A file no profile owns | Read as one opaque node. |
| A file git ignores | Not read, unless git tracks it. |
| A directory with its own `canon.edn` | Not read; it has a check of its own. |
| A submodule named in `.gitmodules` | Not read; it is another repository. The paths of `.gitmodules` are from the top level of the repository, so a project in a subdirectory of its repository finds its own; where git names no repository (a directory outside one, or no git) a `.gitmodules` beside `canon.edn` is read, and a snapshot of the index or of a commit is its own top level. |
| A directory canon never reads (`.git`, `.canon-cache`, `node_modules`, `vendor`, `third_party`, `.stack-work` and the like) | Not read, unless the project's [`:include`](config.md#opting-vendored-code-in) opts it in. `:include` is one setting of canon's whole walk, so the extraction, the comment check and the gate read the same files. |
| The project's `:ignore` patterns | Do not apply: they keep a file out of the comment check, not out of the IR. |

A failure is a bug in canon's grammar or printer and is fixed there. A finding is exempted like any other, by an entry of the exemptions ledger that names the file, until a version.

## The canonical form

A file of an adopted family that is not in its canonical form is a failing finding that names the file and the command that writes it (dec/fmt-reorder):

```
canonical_decisions.edn: not in canonical form; run `canon fmt canonical_decisions.edn`
```

The ledgers and `canon.edn` are adopted for every project; a source language is adopted by [`:adopt`](config.md#the-canonical-form). A file whose canonical form cannot be written safely is a failing finding with the reason, `canon fmt cannot write the canonical form of this file: ...`, and fmt leaves it as it is. A file that does not parse is the extraction's finding and is not reported again. A scoped check keeps the finding for a file the diff touches, like the round-trip gate's. Where a ledger is ordered by citations, adding a citation anywhere in the project can put a ledger out of its order, and the check finds that when it reads the ledger; `:ledger-order :recency` changes only when an entry does.

## Scope and cost

The gate is part of the survey every check reads, so a scoped check reads both sides and keeps the round-trip findings of the files the diff touches or adds, as it keeps every finding about a whole file. Each file's outcome is cached in `.canon-cache` under a key made of its bytes, its path, the grammar and fixities that read it and the version of canon, so a file that has not changed is not parsed again, and the two sides of a diff share entries. A file that is extracted is parsed once for both: the extraction reads its units from the same parse the gate prints the tree of, and keeps the gate's outcome under that key as it goes. Only a file with conditional builds, a Folio page or tangled file, a file with a syntax error and a file the extraction does not walk (one the project's `:ignore` names, or no profile owns) is parsed on its own for the gate.
