---
id: canon.how-to.reverse-a-matcher-decision
kind: how-to
title: Reverse a decision the matcher made about a change
---
# Reverse a decision the matcher made about a change

canon derives which units continue, end or are new between two revisions. When it guesses wrong, or
refuses to guess, you say so once and the answer is kept in the repository. This page shows how to
list the decisions, reverse one from the command line, reverse one by editing a file, and take the
answer back. ref:DEC-lineage-assertions

## List the decisions

```
canon lineage
canon lineage HEAD
canon lineage v1.2.0..HEAD
```

With no argument the change is the working tree against `HEAD`. A revision is that commit against
its parent, and `a..b` compares the two revisions as one change. Each decision has an eight-character
id and its evidence:

```
21658476  continued  src/A.hs: render -> src/A.hs: draw
    identical semantic form, score 1.00
    address a9480945 -> a9480945
    refactor: Rename Function
```

The kinds are `continued`, `ended`, `new`, `ambiguous` (several candidates too close to call, so
none was chosen), and `descends` (a derived edge that is not continuation, such as an extracted
helper). A unit that is the same before and after is counted and left out unless you add `--all`.

## Reverse one from the command line

Say what is true of the units. `set` takes a decision id and one of these answers:

| Answer | Meaning |
|---|---|
| `continues <unit>` | the decision's unit continues as, or from, `<unit>` |
| `new` | the new unit continues nothing |
| `ended` | the old unit continues into nothing |
| `distinct` | the old and new unit of this decision are never joined |
| `distinct <unit>` | the decision's unit and `<unit>` are never joined |
| `derives <unit>` | an edge from one to the other, without continuation |

A `<unit>` is an address of at least six digits from the listing, a name, or `path:name`.
Add `--in <change>` to work on a change other than the working tree and `--note <why>` to record why.

```
$ canon lineage set 21658476 distinct
wrote ./canonical_registry/edges/a4c4cb5cc163dab7….edn
withdraw it with: canon lineage unset a4c4cb5cc163
```

For the common cases there are verbs that read like the refactor:

```
canon move parse parseModule
canon split parse parseHeader parseBody
canon merge left right into both
```

`move` says the old unit continues as the new one whatever the score. `split` says the old unit ended and
the new ones came from it. `merge` says the first old unit continues as the new one and the others
end into it.

The rest of the change is derived around what you said. Asserted pairs are fixed, a pair you said
is distinct is never offered, and the other units are matched as they would have been.

## Reverse one by editing a file

Each answer is one file under `canonical_registry/edges/`, named by the digest of its own text:

```
{:kind :distinct
 :from [{:addr #canon/addr "a9480945…" :path "src/A.hs" :name "render"}]
 :to [{:addr #canon/addr "a9480945…" :path "src/A.hs" :name "draw"}]
 :note "render and draw only look alike"}
```

`:kind` is one of `:continues`, `:distinct`, `:new`, `:ended`, `:derives`, `:split` or `:merge`. A
unit is its `:addr`, the semantic hash of its green node (what `canon spit --view ir` prints as `:sem`), which a rename, a reformat or a comment
edit does not change. A unit with no green tree is named `#canon/text-addr` instead, and the two never compare equal. `:path` and `:name` are hints that tell two copies of one form apart and tell you
which unit it is. The files for each kind take these units:

| Kind | `:from` | `:to` |
|---|---|---|
| `:continues`, `:distinct`, `:derives` | one old unit | one new unit |
| `:new` | none | one new unit |
| `:ended` | one old unit | none |
| `:split` | one old unit | one or more new units |
| `:merge` | one or more old units; the first continues | one new unit |

Change `:distinct` to `:continues` and the decision flips. Add `:note`, reflow the file, or add `;`
comments; the file still reads. The file name is only a name: after an edit it no longer matches the
text, and that does no harm. A file that cannot be read is reported with the reason and skipped, so
one bad edit never breaks the others. Two files that contradict each other are reported, and the one
whose name sorts first wins.

An assertion about units that are not in the change at hand does nothing, so assertions can stay in
the repository for good. They refer to units by address, never by commit, so a rebase or a squash
leaves them valid.

## Take an answer back

Delete the file, or:

```
canon lineage unset a4c4cb5cc163
canon lineage unset 21658476
```

The first form takes at least six characters of the file's name. The second takes the id of a
decision an assertion settled and withdraws the assertions that settled it. Either way the matcher's
own answer is back the next time you list the change.

## Name a refactor

A match derived under the normal form has a signature, such as `inline·params`, and a name from a
conventional table. To use your own name for a shape everywhere canon prints it:

```
canon name-refactor 'inline·params' "Introduce helper with config"
```

This writes `canonical_registry/names/refactors.edn`, a vector with one `{:signature … :name …}` to a line.
