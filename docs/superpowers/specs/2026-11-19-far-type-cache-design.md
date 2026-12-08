# Find All References: one database type build per search (OI-207) — design

| | |
|---|---|
| **Status** | Draft 2026-11-19, for the user's approval |
| **Items** | OI-207 (the lookup rebuilds database types per resolution), part of OI-204 |
| **Size** | Small change |

## Intent

Find All References on a copy of external base B (38,990 files in scope) takes 49 s to 7 minutes per symbol. The new phase line
(uncommitted measuring points, `FindReferences phases ... dbtypes= dbtypems=`) shows where:

| Symbol | Total | Lex | Resolve | of which database type builds |
|---|---:|---:|---:|---:|
| a much used class | 142 s | 28 s | 111 s | 101 s (13,224 builds) |
| method `Execute` | 418 s | 43 s | 369 s | 225 s (26,425 builds) |
| a much used property | 255 s | 53 s | 197 s | 89 s (10,480 builds) |
| method `GetData` | 49 s | 43 s | 1.6 s | 0.6 s (111 builds) |

Every candidate resolution looks its types up with `XProject.Lookup`, and `XProject.GetType` builds each type from the
database every time: the type's source text from its database rows (`XSourceTypeSymbol.GetTypeSource`), a parse
(`SourceWalker.Parse`), then the members' locations. About 7 to 9 ms per build, and most builds are the same few types over
and over.

## Goals

- Within one Find All References (and Rename) search, each database type is built once per project.
- Hit lists unchanged.
- The phase line shows the effect (`dbtypes=` falls to the number of distinct types).

## Non-goals

- A cache that lives longer than one search (completion, QuickInfo, Go To Definition): needs invalidation on every file
  save, thread safety and a check of who changes the returned objects. Option B, later if wanted.
- The rest of the resolve time (Execute: 144 s outside the type builds) and the parallel lex (OI-206): separate steps after
  this one, measured with the same phase line.

## Anti-goals

- No stale types: a cached type must never outlive the search that built it.
- No change for any other caller of `Lookup` (completion, QuickInfo, editor parses on other threads).

## Approaches

- **A, a cache per search (chosen by the user, 2026-11-19).** The search opens a type-cache scope on its own thread;
  while it is open, `GetType` keeps what it built and answers the same request from it. The scope is dropped at the end of
  the search, so nothing can go stale and no other thread sees it.
- B, a lasting cache in `XProject`, dropped whenever a file is written to the database: helps every feature, but needs
  invalidation, thread safety and a check of all callers. Not now.
- C, parallel lex of the candidate files (OI-206): 28 to 53 s per search, a separate step.

## How

- `XProject` gets a type-cache scope: `XProject.BeginTypeCacheScope() AS IDisposable`. Thread static: only the thread that
  opened it uses the cache (the search runs synchronously on one thread inside `Task.Run`). Nested scopes share the outer
  cache.
- In the scope, `GetType(found)` looks up a key made of the project's Id and the `IdType`/`IdProject` of every element of
  `found` (in order); a hit returns the type built before, also a NULL result. Without a scope nothing changes.
- `FindReferencesEngine.Find` opens the scope around the whole search (Rename uses the same engine).
- The existing one-entry cache of `Lookup` (`_lastFound`) already hands one object to several callers, so sharing a built
  type within one thread adds no new kind of sharing.
- The phase line stays (measuring points committed with this change).

## Left to the builder

- Unit test for the scope (hit, miss, no scope, nested scope, dropped after Dispose) on the X# side or through a test
  hook; how the key is built exactly.
- VS check: the four symbols on the copy of base B with a local measuring script, hit counts identical to the
  measurement above, times and `dbtypes=` reported.
