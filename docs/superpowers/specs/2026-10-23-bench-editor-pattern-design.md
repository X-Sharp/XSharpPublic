# Bench: Editor-Pattern Keystroke Field and GC per Call (OI-113, OI-111)

| | |
|---|---|
| **Status** | Design approved in conversation (2026-10-23), spec awaiting review |
| **Date** | 2026-10-23 |
| **Basis** | Perf-step report `2026-10-22-parser-phase1-perf-step-report.md` §1.3 (GC-edit proxy, OI-111) and §7 (gen0 spike, OI-113) |
| **Open items taken** | OI-111, OI-113 (`docs/superpowers/open-items.md`) |
| **Branch** | local `feature/parser-phase1-diff` (head `b402eb8897`, not pushed) |
| **Kind** | Small bench change, one plan |

## 1. Goal

The net48 keystroke measurement of the bench (`XsParserBaseline.exe newkeystroke`) applies every edit to the tree of the
original text. An editor applies each edit to the tree the previous edit produced, and the gen0 spike showed that the two
patterns differ in GC cost since W4 (report §7). The child also reads the collection counts only before `WithChangedText`
and after `GetParseDiagnostics`, so a "GC edit" does not say which call collected (report §1.3 had to use
"`WithChangedText` ≥ 1 ms" as a proxy).

Done when one run shows both patterns side by side and attributes each collection to its call. The parser does not
change; every existing JSON field keeps its meaning (the Gate 0 field stays the fixed-tree aggregate, for W0–W5
comparability).

### Out of scope

- The net9 measurements in the bench process (`incrementalMs10k`, `incrementalMsRealCorpus10k`, the real-code runs):
  they keep the fixed-tree pattern (user decision 2026-10-23).
- The old editor path (`keystroke`, XsParser).
- Any parser change.

## 2. Design

### 2.1 GC per call (OI-111), child `newkeystroke`

- The child reads `GC.CollectionCount(0..2)` three times per edit: before `WithChangedText`, between the two calls,
  after `GetParseDiagnostics`. A row keeps today's `Gen0/Gen1/Gen2` (both calls together) and gets `Gen0d/Gen1d/Gen2d`
  (the diagnostics call alone); the reparse's counts are the difference.
- CSV `keystroke-new.csv`: three new columns `gen0d;gen1d;gen2d` appended after `outcome` (existing columns unchanged).
- JSON, next to the existing breakdown (per document and for all documents, `newParser` and `newParserChained`):
  - `gcEditsInReparse` and `gcEditsInDiagnostics`: `{ "any", "gen0", "gen1", "gen2" }`, counted as `gcEdits` is
    (an edit counts for a generation when that generation's count rose in that call);
  - `withoutGcInReparse`: `{ "edits", "withChangedText": Dist, "withDiagnostics": Dist }` over the edits without a
    collection inside `WithChangedText` (the exact form of the proxy of report §1.3).
- Existing `gcEdits` and `withoutGc` keep their meaning (a collection in either call).

### 2.2 Editor pattern (OI-113)

- `newkeystroke` takes an optional sixth argument `chain`. Without it the child behaves as today. With it, every edit
  (warm-up and timed) starts from the text and tree the previous edit of the same document produced: the new text is
  `previousText.WithChanges(change)` (keeps the change information the incremental parser needs; a fresh
  `SourceText.From` would force a full reparse), and the new tree replaces the document's tree.
- Positions: the same edit list as the fixed pattern (seed, documents, order). A position beyond the current text length
  is clamped to the length. Each insertion shifts the later text by one character, which the uniform random positions
  absorb.
- The bench runs the child twice, in separate processes (a fresh heap each): `newkeystroke … <csv>` as today and
  `newkeystroke … keystroke-new-chained.csv chain`. JSON `keystrokeNet48.newParserChained` has exactly the fields of
  `newParser` (including §2.1), plus `"pattern": "chained"`; `newParser` gets `"pattern": "fixed"`.
- Every mode that runs the new-parser child does both: `--all`, `--incremental-only --net48`, `--keystroke-only`. The
  second child adds seconds (1,000 edits per document) to about a minute (5,000).
- Known side effect (report §7): in the chained pattern the text is a growing chain of changed texts; gen1 collections
  were costlier there (net48 about 34 ms vs 16 ms fixed) in every build alike. The report notes it; the bench does not
  compensate.

### 2.3 Tests

- `MeasurementsTests.KeystrokeOnly_WritesBreakdown` (Smoke settings, 50 edits per document) additionally asserts, for
  `newParser` and `newParserChained`, per document and overall:
  - `newParserChained` exists, `pattern` is `fixed` / `chained`, its `byOutcome` edits sum to 50 per document;
  - `gcEditsInReparse.any + gcEditsInDiagnostics.any ≥ gcEdits.any`, `gcEditsInReparse.any ≤ gcEdits.any`,
    `gcEditsInDiagnostics.any ≤ gcEdits.any`;
  - `withoutGcInReparse.edits + gcEditsInReparse.any == 50` per document;
  - `keystroke-new.csv` and `keystroke-new-chained.csv` exist with 101 lines and the header ends with `gen0d;gen1d;gen2d`.
- `Measurements_ProduceAllFields` (the `--all` smoke) asserts `keystrokeNet48.newParserChained.edits` > 0.
- A chained-mode sanity check in the same test: in the chained run, the outcomes are not all `FullParse` (the change
  information reached the incremental parser).

## 3. Validation and report

- Release build, then pinned runs on the head (`--keystroke-only --affinity FFFF --seed 4711`, 1,000 and 5,000 edits per
  document, two runs each): `processCheck` ok, both patterns present.
- A short addendum to the perf-step report (§8): fixed vs chained for concat-vo and concat-core (p95, p95 without GC
  edits, p95 without a collection in the reparse, GC edits per call), and whether the chained numbers match the gen0
  spike (report §7). No A/B: the parser does not change.
- Gate run not needed (bench only); the full test suite green.
- `open-items.md`: OI-111 and OI-113 done with the commits.

## 4. Risks

- **Clamped positions** in the chained pattern drift from the fixed pattern's positions by at most the number of earlier
  edits of the document; the comparison is between distributions, not edit by edit.
- **The second child doubles the keystroke part's memory high-water mark only per process** (separate processes), so the
  fixed-pattern numbers are not disturbed by the chained run.
