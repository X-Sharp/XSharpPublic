# OI-116 Probe: What Makes the Accumulating Chain's gen0 Collections Cheaper

| | |
|---|---|
| **Status** | Design approved in conversation (2026-10-25), spec awaiting review |
| **Date** | 2026-10-25 |
| **Basis** | Perf-step report `2026-10-22-parser-phase1-perf-step-report.md` §7 (gen0 spike), §8 (accumulating chain), §9 (insert-undo chain); open items OI-110, OI-116 |
| **Open items taken** | OI-116 (the probe that separates the two causes; the edit-model decision itself stays with the user) |
| **Branch** | local `feature/parser-phase1-diff` (head `66818fe479`, not pushed) |
| **Kind** | Spike: a throwaway probe, its result is an answer, not code |

## 1. Question

In the net48 keystroke child, a gen0 collection inside the concat-vo reparse costs about 4.0–4.5 ms in the fixed pattern
and in the insert-undo chain (report §9), but 2.9–3.2 ms in the accumulating chain (§7, §8). The insert-undo chain
differs from the accumulating one in two ways, and §9 did not separate them:

- **(a) the text:** the accumulating chain's text drifts and collects syntax errors; the insert-undo chain's text is the
  original again before every timed insert;
- **(b) the untimed work between two timed edits:** the insert-undo chain runs an untimed reparse (the undo) and an
  untimed `GetParseDiagnostics` between two timed inserts; the accumulating chain runs nothing. (b) doubles the
  allocation per timed edit and changes which young objects are alive, and which tree survives as the next base, when a
  timed gen0 collection comes.

Done when one probe session shows which of (a) and (b) carries the difference, or says that the data is mixed. The answer
goes into OI-116, which stays the user's decision (which edit model the Gate 1 keystroke criterion uses, and whether the
gen0 cost of W4, OI-110, is real for the IDE).

### Out of scope

- Any change to the parser, the bench, the X# child or the tests; nothing of the probe is committed as code.
- Builds other than the head (no W3/W4 comparison: the question is about the edit patterns on the head).
- The edit-model decision itself.

## 2. Design

### 2.1 Probe

A copy of the §7 probe `gen0probe` (source in `phase1-evidence/perf/gen0-spike/`), built outside the repository in the
session scratchpad for `net48` and `net9.0` with the §7 project settings (workstation GC, concurrent GC, optimized). It
loads the netstandard2.0 `XSharp.CodeAnalysis.dll` of the head's Release build by reflection, as the X# child does, and
replays a `keystroke-edits.tsv` of the bench: seed 4711, 5,000 timed and 100 warm-up edits per document, the documents
concat-core and concat-vo (the edit list of a `--keystroke-only --edits 5000 --seed 4711` run of the head).

Per edit (warm-up and timed alike, in list order) the probe applies the edit's insert to its mode's base text and tree,
times `WithChangedText` and then `GetParseDiagnostics` separately (collection counts before, between and after, as the
child), and then runs its mode's untimed step. A position beyond the current text is clamped to its end and a position
between CR and LF moves in front of the CR, as in the child.

| Mode | Base of the timed insert | Untimed step after the timed insert | Text before the next edit |
|---|---|---|---|
| `fixed` | the original text and tree | none | the original |
| `chain` | the previous edit's text and tree | none | drifts (the insert stays) |
| `chain-discard` | as `chain` | the same change reparsed again on the previous tree, then `GetParseDiagnostics` of that tree; the result is dropped | drifts |
| `chain-undoredo` | as `chain` | the undo (deletion, reparse, `GetParseDiagnostics`), then the redo of the same insert (reparse, `GetParseDiagnostics`); the redo's text and tree are the next base | drifts |
| `undo` | the previous edit's text and tree | the undo (deletion, reparse, `GetParseDiagnostics`); its text and tree are the next base | the original |
| `undo-nodiag` | as `undo` | the undo without `GetParseDiagnostics` | the original |

`chain` and `undo` reproduce §8 and §9 inside the same session; `chain-discard` adds (b)'s allocation without a surviving
untimed tree; `chain-undoredo` adds (b) with a surviving untimed base while keeping the drifting text; `undo-nodiag`
removes the diagnostics part of (b) from the insert-undo chain.

Per timed edit the probe writes one CSV row: document, mode, `WithChangedText` ms, outcome, collections inside
`WithChangedText` by generation, `GetParseDiagnostics` ms and its collections; on net9 also the bytes allocated inside
`WithChangedText`, the bytes allocated by the untimed step, and for a collection inside `WithChangedText` its generation,
promoted bytes and pause (`GC.GetGCMemoryInfo`), as §7. A summary line per run states the mode, the runtime, the GC
settings and whether the text ended as the original (`undo`, `undo-nodiag`) or as the original plus all inserts (`chain`
variants), the probe's own consistency check.

### 2.2 Runs

- Release build of the head; one edit list (§2.1).
- Per runtime (net48, net9): two rounds; in each round the six modes run one after another in a fixed interleaved order,
  each in its own process, started through the pinning launcher (affinity 0xFFFF right after the start) and kept on that
  mask by re-pinning every 500 ms, as in §7; every process opted out of EcoQoS.
- 2 runtimes × 2 rounds × 6 modes = 24 processes; each replays both documents.

### 2.3 Evaluation and decision rule

Per runtime, mode and document, pooled over the two rounds (10,000 timed edits per document), and per round:

- share of edits with a gen0-only collection inside `WithChangedText` and its median `WithChangedText` ms;
- share of edits whose `WithChangedText` takes 3 ms or more; p95 of `WithChangedText`; p95 over the edits without a
  collection inside `WithChangedText`;
- the gen1 and gen2 counts and medians (reported, not used for the verdict: too few, §9);
- net9 only: median promoted bytes and pause of a gen0 collection inside `WithChangedText`; median bytes allocated per
  timed `WithChangedText` and per untimed step.

The verdict uses the net48 concat-vo gen0 median inside the reparse, pooled, with concat-core and net9 as checks. A mode
counts as **cheap** when that median is closer to `chain`'s than to `undo`'s of the same session, else as **costly**
(`fixed` is reported for orientation and takes no part in the rule). If `chain` and `undo` themselves do not differ by
more than their round-to-round spread in this session, the probe cannot answer and says so.

**Step 1, the cause** (from the two dummy variants of the accumulating chain):

| `chain-discard` | `chain-undoredo` | Verdict |
|---|---|---|
| cheap | cheap | (a): the drifting text makes the accumulating chain cheaper |
| costly | costly | (b): the untimed work, already its allocation |
| cheap | costly | (b): an untimed base tree that survives into the next timed edit |
| costly | cheap | mixed |

**Step 2, the share of the diagnostics** (from `undo-nodiag`): with a (b) verdict, `undo-nodiag` cheap means the untimed
`GetParseDiagnostics` carries the effect in the insert-undo chain, costly means the undo reparse alone does; with an (a)
verdict, `undo-nodiag` must be costly, else the result is mixed.

The verdict is mixed as well when concat-vo and concat-core give different verdicts; a mixed result is reported with its
numbers and without a verdict.

net9's promoted bytes per gen0 are the mechanism check (§7: the costlier gen0 collections promoted about a third more):
a verdict whose costly modes do not also promote more on net9 is reported with that caveat.

## 3. Deliverables

- **Report §10** in the perf-step report: the question, the six modes, the tables of §2.3 for both documents and both
  runtimes, the verdict by the rule, and what it means for OI-116 and OI-110.
- **Evidence** under `docs/superpowers/specs/phase1-evidence/perf/oi116-probe/`: the probe source and project file as
  `.txt`, the CSVs gzipped, the summary lines, the analysis script and its output, the run log; user paths scrubbed to
  `<user>`.
- **`open-items.md`:** OI-116 gets the probe's answer (it stays a decision for the user); OI-110's status names §10.
- Nothing in `src/` changes; the full test suite is not needed (no code change), `git status` shows only the documents.

## 4. Risks

- **The dummy steps change the GC rhythm, not only the live set:** more allocation per edit means more collections per
  edit; the rule compares the cost of one collection (the median ms of a gen0-only collection inside the reparse), which
  §7 found to track promoted bytes, not the collection count.
- **Two rounds may be noisy;** about 200 gen0 collections per document, mode and round inside the reparse (§9) keep the
  gen0 medians stable to a few tenths of a millisecond; the per-round values are reported next to the pooled ones.
- **net9 and net48 may disagree;** the verdict is the net48 one (the gate's runtime), net9 explains or qualifies it.
- **A probe outside the bench can drift from the child** (reflection calls, GC settings); `chain` and `undo` must
  reproduce §8 and §9 within their spread, else the probe's numbers are not comparable and the report says so.
