# Find All References: lex the candidate files ahead in parallel (OI-206) — design

| | |
|---|---|
| **Status** | Draft 2026-11-20, for the user's approval |
| **Items** | OI-206 |
| **Size** | Small change |

## Intent

After the per-search caches (OI-207) the lex of the candidate files is the largest part of a Find All References search on
a copy of external base B (38,990 files in scope): 31 s of 48 s (a much used class), 46 to 49 s of 90 to 99 s (`Execute`),
60 s of 100 s (a much used property), 45 s of 51 s (`GetData`). The search reads, filters and lexes one file after the other on its
own thread.

## Goals

- Read, filter (`ReferenceCandidateScanner.MayContain`) and lex (`ReferenceDocumentSource.Lex(file, text, out parse)`)
  the files in scope ahead of the search on background threads.
- Hits, their order and the hit window's batches unchanged; the resolve stays on the search thread (the per-search caches
  of OI-207 are thread static).
- Cancelling the search stops the readers.

## Non-goals

- Resolving in parallel (approach B): the lookup (`XSharpLookup`, `XProject.Lookup`'s one-entry cache, the per-search
  caches) is not thread safe.
- Locals and parameters (one file, the editor's private copy): unchanged, no prefetch.

## Anti-goals

- No unbounded memory: a lexed file holds its tokens and its parse; only a bounded window of files may wait.
- No change to what a file search finds or reports, including the uncertain "file not read" entry of a failing file.

## Approaches

- **A, a bounded read-ahead (chosen by the user, 2026-11-20).** N readers take the files in scope in order and produce
  (text, may-contain, tokens, parse) or the exception; the search thread consumes them in the original order and does the
  rest (`CreateDocument` with the given tokens, scan, entities, resolve) as today.
- B, whole files in parallel including the resolve: more gain, but needs a thread-safe lookup. Not now.

## How

- A small read-ahead type in `LanguageService/FindReferences` (name left to the builder) that takes the file list, a
  function file → prepared result, the number of readers and the window size, and returns the results in input order as
  they are ready (e.g. `IEnumerable<T>`). Readers stop at cancellation; an exception of one file is delivered with that
  file, so `SearchEach` logs it, counts it in `Failed` and reports "file not read" as today.
- `FindReferencesEngine.SearchFile` is split: the preparation (read, filter, lex) and the rest that takes the prepared
  result. The phase timings stay meaningful: `read`/`lex` become the summed reader time, plus a new phase `wait` for the
  time the search thread waits for the next prepared file.
- Defaults: 4 readers, a window of 16 files; the VS check compares 2, 4 and 8 readers on the copy of base B (a temporary
  environment variable or setting for the measurement only) and fixes the number.
- The process-wide counters the readers touch (`TokenSeamCounters.BridgeLex`, `XsIdeDocument.FullParses`) must count
  correctly from several threads (check, use `Interlocked` where they do not).

## Left to the builder

- Unit tests of the read-ahead (order kept with uneven delays, window bound, cancellation, exception per item) and of the
  split `SearchFile` (same hits as before for a test solution, e.g. the existing Find All References tests).
- VS check: the four symbols on the copy of base B, hits identical (2,144 / 3,390 / 775 / 5), times and the new phase line.
