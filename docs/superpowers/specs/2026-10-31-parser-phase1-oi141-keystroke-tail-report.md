# Phase 1 IDE Integration, Stage B Keystroke Tail (OI-141) — Report

| | |
|---|---|
| **Item** | OI-141 (`../open-items.md`): the stage B adapter is bimodal on the keystroke chain (concat-vo p95 38.10 ms) |
| **Parent report** | `2026-10-29-parser-phase1-incremental-adapter-report.md` §2.2, ruling R9, final review I-1/I-2 |
| **Branch** | local `feature/parser-phase1-diff`: probe `38f0661260`, fix A `530d846df7`, VS log `3e3fe1954d`; not pushed |
| **Evidence** | `phase1-evidence/oi141/`: `bench-probe.json`, `bench-fix.json` (the `facadeChained` subtree of the bench with settings, machine, re-pins and the child process), the same with `-gcnonconcurrent` (control runs), and per run `*-split.txt` (the parts of the slow and fast edits); `criterion2-fix.json` (analyzer output of the VS replay) and `vs-runs.md` (its run data); counts and times only |
| **Status** | Cause measured; fix A by user decision, measured in the bench and in VS. The D4 threshold (bench adapter p95 10 ms) is not met with concurrent GC; in the VS replay the adapter p95 is 2.69 ms (§6). Decision 2026-11-01 (§7): D4 judged on the editor value, OI-141 done, the rest of the editor tail is OI-151 |

## 1. Summary

The tail is garbage collection, not work. Stage B deep-copied every member fragment on every update
(`MemberFragment.Shifted`, about 800 fragments on concat-vo, 1,800 on concat-core): 2.48 MB of the 4.36 MB an update
allocated on concat-vo. With the concurrent (background) GC that VS runs with, the gen0 budget is small, so these
allocations triggered collections inside the adapter on 2,925 of 5,000 concat-vo edits and on every concat-core edit.
The slow edits are single edits spread evenly over the run. The quadratic following-entity rule suspected in the final
review costs 0.01 ms (concat-vo) and 1.3 ms (concat-core) at p50 and is not the cause.

Fix A copies only what moves or what the file-level passes change and shares the rest. An update allocates about half
(concat-vo 4.36 → 2.04 MB, concat-core 8.56 → 3.17 MB). The adapter p95 falls from 35.7 to 17.9 ms (concat-vo) and
from 46.3 to 29.2 ms (concat-core), p50 from 4.50 to 1.25 ms and from 12.1 to 6.0 ms. The remaining tail is still GC:
without concurrent GC the same build has p95 2.08 and 6.91 ms.

In the VS replay (§6) the adapter falls from p50 2.33 / p95 15.87 to 1.54 / 2.69 ms, and the step total p95 from 70.85 to
45.65 ms (old step p50 / p95 55.77 / 105.15 ms). The rest of the editor tail is spread over all parts of the step and is
mostly not a counted collection.

## 2. Probe

`38f0661260` adds to `IdeUpdateStats` the collections during the adapter build (`AdapterGen0..2`; the existing `Gen*`
count the reparse only, final review I-1) and the parts of the stage B build: line table, walk (with the fragments built
and the shifted copies), end-of-file fragment, pseudo-entity, entity (with the following-entity rule) and block joins,
unsupported regions, comment sort. `facadekeystroke` writes them per insert (CSV) and as distributions (JSON). Test:
`IdeDocumentTests.Update_StageBSplit_InsideAdapter` (the parts lie inside the adapter time, 0 on the full path, a
collection in the adapter window is counted there and not in the reparse's).

Runs: `XSharp.Syntax.Bench --keystroke-only --edits 5000 --affinity FFFF`, Release, net48 child, bench default seed
20261009 (as `bench-after-b.json`), 5,000 timed inserts per document. The control runs set `COMPlus_gcConcurrent=0`
for the bench and its children. Adapter in ms, all timed edits (the JSON distributions):

| | concat-vo p50 / p95 | over 10 ms | edits with GC in the adapter | concat-core p50 / p95 | over 10 ms | edits with GC in the adapter |
|---|---:|---:|---:|---:|---:|---:|
| before fix, concurrent GC | 4.50 / 35.69 | 753 | 2,925 | 12.11 / 46.28 | 3,931 | 5,000 |
| before fix, GC not concurrent | 2.02 / 8.70 | 228 | 217 | 7.42 / 13.55 | 575 | 352 |

The first row reproduces `bench-after-b.json` (concat-vo 4.83 / 38.10 ms, 753 over 10 ms).

Split of the incremental concat-vo edits before the fix (`bench-probe-split.txt`, p50 ms): the 669 edits over 10 ms
spend 31.4 ms in the walk, 26.6 of it in the shifted copies and 0.2 in building; the fast edits 2.3 ms in the walk,
1.2 in the copies. Every other part is under 0.5 ms in both groups. The slow edits are single edits (536 runs of slow
copies, 533 of length 1), spread evenly over the five fifths of the run (85, 111, 120, 105, 118). `Shifted` does the same
work on every edit, so a factor of twenty in its time is not work. 214 slow edits had no collection counted in the
adapter; with concurrent GC a background gen2 collection that starts in the untimed undo update stops the threads later
without changing the adapter's counts. The control run supports this: without concurrent GC both the collections in
the adapter (2,925 → 217) and the slow edits drop.

Allocation per update (net9, a temporary probe outside the commit, one insert in the middle of the file after five
warm-up rounds): concat-vo 4.36 MB, of it 2.48 MB `Shifted` over all fragments, which spent about 2,000 of its 3,086
bytes per fragment on overhead (LINQ iterators, copies of empty lists, a dictionary per fragment, the lists of
`MemberFragment` and `IdeEntity` made in their initializers and replaced at once); concat-core 8.56 MB, 5.52 MB of it
`Shifted`.

## 3. Fix A

Decision (user, 2026-10-31): option A, an allocation diet without a change of the output. Commit `530d846df7`:

- `MemberFragment.Shifted` copies what the file-level passes change, always: the entities whose span they set (an END
  line, a USING, the end-of-file candidate, which `ApplyEndOfFileRule` changes in place), the pseudo-entities (`Merge`)
  and the END-line spans (which the following-entity rule assigns to entities). Everything else is copied only where a
  delta moves it (blocks and entities on any delta, offsets on Δoffset, comments on Δline) and shared otherwise; empty
  lists are shared; no LINQ, the dictionary only on Δoffset.
- `MemberFragment` and `IdeEntity` copies no longer allocate the lists of an empty object to replace them.
- `MemberContext.ForMember` keeps its two contexts instead of a new context and key string per member and update.
- Shared objects are also in the cache and in the previous result. Nothing changes them: the block, pseudo-entity and
  unsupported joins only read, and the VS side (`IdeModelConverter.prg`) reads the `Ide*` objects into its own.

Verification: `FragmentBuilderTests.Shifted_SharesOnlyWhatFileRulesKeep` (what is shared and what copied; the source
unchanged; written after the code, it would have failed on the old `Shifted`, which shared nothing); the full suite in
Debug, 10,884 of 10,884, with the hash guard and the `VerifyReuse` runs over the corpus; the gate run PASS,
`baseline.tsv` unchanged.

Allocation per update after the fix: concat-vo 2.04 MB (`Shifted` with no delta 0.27 MB, with a delta 1.06 MB),
concat-core 3.17 MB.

## 4. Runs after the fix

Same set-up as §2. Adapter in ms, all timed edits:

| | concat-vo p50 / p95 | over 10 ms | edits with GC in the adapter | concat-core p50 / p95 | over 10 ms | edits with GC in the adapter |
|---|---:|---:|---:|---:|---:|---:|
| before fix, concurrent GC | 4.50 / 35.69 | 753 | 2,925 | 12.11 / 46.28 | 3,931 | 5,000 |
| **fix A, concurrent GC** | **1.25 / 17.92** | 520 | 1,120 | **5.99 / 29.25** | 716 | 2,210 |
| fix A, GC not concurrent | 1.14 / 2.08 | 175 | 32 | 5.13 / 6.91 | 83 | 123 |

Total step (reparse and adapter) with concurrent GC, p50 / p95: concat-vo 4.99 / 39.28 → 1.72 / 25.35 ms, concat-core
12.94 / 47.62 → 6.60 / 31.84 ms.

- The adapter p50 drops by a factor of 3.6 (concat-vo) and 2.0 (concat-core), p95 by half (concat-vo) and by 37 %
  (concat-core).
- The D4 threshold, adapter p95 10 ms, is not met with concurrent GC (17.92 ms on concat-vo).
- The remaining tail is GC: without concurrent GC the same build has p95 2.08 / 6.91 ms. The slow incremental edits
  without a counted collection still spend their time in the walk (concat-vo p50 13.9 ms) but not in building (0.2) or
  copying (0.4) (`bench-fix-split.txt`).
- What is left without GC is work: 83 incremental concat-vo edits and 11 concat-core edits over 10 ms had no collection
  in the adapter; they rebuild one large member (concat-vo adapter p50 16.2 ms, almost all of it building; before the
  fix 80 such edits, building p50 15.5 ms).
- The control runs are a diagnosis, not an option: without concurrent GC the collections block in the reparse
  instead, and the total step p95 is 19.52 ms (concat-vo) and 28.53 ms (concat-core). The GC mode is VS's
  (`devenv.exe.config` sets none, so workstation concurrent GC), not the extension's.

## 5. What remains

The objects of the outline model live one update: the result and the cache keep them until the next update replaces
them. Such objects survive a gen0 collection and are freed only by gen1 and gen2 collections, which is what concurrent
GC turns into background work and pauses. Fix A halved them; the rest is mostly the copies of the entities after the
edit point (on an insert every fragment after it moves) and the reparse's own allocation.

## 6. VS replay

Decision (user, 2026-10-31): VS replay ON / OFF with fix A. `3e3fe1954d` appends the adapter's collections to the
new-path log line (`agc=gen0/gen1/gen2`). Release build of that commit (LanguageService deployed 2026-10-31 17:34 UTC,
`XSharp.Syntax.Ide` 17:03 UTC), the set-up of OI-140 (VS 2022 Exp, 5,000-insert replay of concat-vo.prg, devenv pinned
to 0xFFFF, no ETW): ON 1,723 s, OFF 1,940 s, the vsrun assembly check passed, the replay files unchanged
(`vs-runs.md`). The analyzer (`criterion2-fix.json`): criterion 2 (a) and (c) pass, no insert missing, 4,915
incremental edits, no reuse fallback. The comparison is the OI-140 fix A ON run (`8e8a24f5b0`, OI-140 report §6), the
same build without OI-141 fix A. Times in ms, first parse per version of each timed insert:

| | ON before (OI-140 fix A) p50 / p95 | **ON fix A** p50 / p95 | OFF p50 / p95 |
|---|---:|---:|---:|
| reparse | 0.25 / 0.96 | 0.25 / 0.96 | |
| adapter | 2.33 / 15.87 | **1.54 / 2.69** | |
| convert | 2.80 / 3.69 | 2.78 / 3.59 | |
| apply | 6.03 / 7.21 | 5.71 / 7.52 | 5.73 / 6.45 |
| step total / old step | 12.15 / 70.85 | **11.02 / 45.65** | 55.77 / 105.15 |
| steps over 30 ms / over 50 ms | 486 / 399 | 309 / 224 | |
| dropdown refresh: wait for the UI thread | 24.83 / 47.29 | 25.19 / 48.24 | 0.29 / 22.08 |

- The adapter p95 in the editor falls from 15.87 to 2.69 ms, below the 10 ms of D4. D4 is defined on the bench (net48,
  concat-vo), where it stays unmet (17.92 ms, §4); in VS the adapter collects far less often than in the bench.
- Collections in the adapter (`agc`): 42 of 5,000 edits, 28 of them with a gen1 and 1 with a gen2 collection. The few
  are expensive: adapter p50 64.68 / p95 101.79 ms with a collection, 1.54 / 2.52 ms without. Of the 210 edits with an
  adapter over 10 ms, 42 counted a collection.
- The step total p95 drops by a third (70.85 → 45.65 ms). The rest of the tail is no longer the adapter's: of the 309
  steps over 30 ms, the part over 10 ms is the reparse in 90, the adapter in 130, convert in 126 and apply in 51 (before:
  93, 268, 159, 52; one step can have several), and only 63 counted a collection in the reparse or the adapter. Convert
  does the same work on every edit (p95 3.59 ms), so 126 conversions over 10 ms are pauses of the parse thread, not
  work; what stops it is not measured (no ETW in these runs).
- The old step (OFF) is unchanged within run-to-run noise (p50 55.77 against 56.51 in the OI-140 run). The dropdown
  wait for the UI thread on the new path is unchanged (OI-140 report §6, a separate item).

## 7. Decision

Decision (user, 2026-11-01): the D4 threshold is judged on the editor value, as criterion 2 (b) was judged on the walk's
wall time (2026-10-30). In the VS replay the adapter p95 is 2.69 ms, under 10 ms; the bench p95 of 17.92 ms (§4) stays
recorded as a deviation. OI-141 is done; option B is not built. The rest of the editor tail (pauses of the parse thread
in all parts of the step) and the dropdown's wait for the UI thread on the new path go to OI-151, an ON replay under
ETW, after the manual dropdown and outline check that OI-140 left open.

The options as presented:

- **Option B:** fragments with positions relative to their member and a join that writes the result without copies of
  moved fragments; it removes most of the remaining adapter allocation, at the cost of a larger change of the fragment
  model. In VS the adapter is no longer the main part of the tail (§6).
- **Go on** with the next item and leave D4 unmet in the bench, with the editor values of §6 as the record.
- **Find the pauses** in the remaining VS tail (§6: steps over 30 ms with no collection counted, spread over all parts)
  with a replay under ETW, as in the OI-140 probe.
