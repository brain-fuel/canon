---
id: canon.how-to.replay-report
kind: how-to
title: Score the matcher against the truth with canon-replay
---
# Score the matcher against the truth with canon-replay

`canon-replay report` replays the commits that `test/replay/truth.yaml` names, runs every matcher on
each, and prints how each did on the confirmed refactors and the confirmed negatives. Run it from the
canon checkout:

```
stack run canon-replay -- report
```

By default it reads only the truth's commits, through the per-blob caches in `.canon-cache`, so a
warm run finishes in a few minutes on a laptop and the first run fills the caches. It prints:

- the score of each matcher on the truth, by kind of refactor;
- the name `node-passes` gave each confirmed refactor;
- the truth entries `node-passes` did not resolve.

Two flags are opt-in because each costs tens of minutes and gigabytes:

| Flag | Adds |
|---|---|
| `--history` | replays whole histories as well, per repository, with `--range REV` and `--limit N` |
| `--sweep` | sweeps the similarity threshold over the truth commits |

`--timings` adds the seconds each matcher took, `--out FILE` writes the report to a file, and
`--repo NAME=PATH` points a name in the truth at a checkout.

## What invalidates the caches

The key of every cached unit list and tree holds the version of canon, the version of the replay's
extraction, a digest of every language's profile and grammar files as they are on disk, and a digest
of the source of the interpreter, the green tree and the extraction as they are on disk. Change a
grammar or the parser, committed or not, and the next run reads the files again; change anything else
and nothing is read again. ref:DEC-replay-report-default

`canon lineage` reads through the same cache, keyed the same way: a file in the working tree is keyed by the blob id git would give it, so it finds what a commit holding the same bytes cached.
