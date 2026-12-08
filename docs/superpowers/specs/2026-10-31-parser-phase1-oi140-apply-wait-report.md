# Phase 1 IDE Integration, Apply on the New Path (OI-140) — Report

| | |
|---|---|
| **Item** | OI-140 (`../open-items.md`): `ApplyParseResult` on the new path is 2.5 times slower than in increment 1 |
| **Parent reports** | `2026-10-29-parser-phase1-incremental-adapter-report.md` §4.2, §4.3 |
| **Branch** | local `feature/parser-phase1-diff`, instrumentation commit `c29efefae8`; not pushed |
| **Evidence** | `phase1-evidence/oi140/` (`criterion2.json`: VS-log analyzer, ON against OFF; `vs-runs.md`: per-insert split with the dropdown handler); counts and times only |
| **Status** | Cause measured; fix A chosen by the user and made (`8e8a24f5b0`), measured in VS (§6). Manual check of dropdown and outline done 2026-11-01 (§7) |

## 1. Summary

Apply did not get more work. The parse thread waits longer in `NotifyClients`: the `ContentsChanged` handler of the
editor's dropdown bar (`DropDownClient._file_ContentsChanged`) blocks it with `ThreadHelper.JoinableTaskFactory.Run`
and switches to the UI thread before `SelectContainingMember`. On the new path apply starts about 7 ms after the edit,
while the UI thread is still busy with that edit; on the old path (and in increment 1, with the 33 ms adapter) the parse
before apply took long enough for the UI thread to be free. The fast adapter exposed a wait that was always there.

## 2. Runs

Release build of `c29efefae8` in the VS 2022 Exp instance, 5,000-insert replay of concat-vo.prg, ON then OFF, devenv
pinned to the P-cores (vsguard, 9 and 10 re-pins), no ETW. Assembly check passed in both runs; the replay files are
unchanged. The analyzer gives the same verdicts as on 2026-10-29: criterion 2 (a) and (c) pass. ON apply p50 / p95
35.0 / 68.0 ms reproduces the 34.7 / 66.1 ms of 2026-10-29.

## 3. Apply split (ms, 5,000 timed inserts, first parse per version)

| | ON p50 | ON p95 | ON sum | OFF p50 | OFF p95 | OFF sum |
|---|---:|---:|---:|---:|---:|---:|
| apply | 35.04 | 67.99 | 190,296 | 9.23 | 33.27 | 71,622 |
| `SetTypes` | 0.07 | 0.12 | 391 | 0.04 | 0.06 | 256 |
| `SaveToDatabase` | 5.75 | 8.73 | 33,750 | 5.69 | 6.57 | 31,304 |
| `NotifyClients` | 28.34 | 59.65 | 156,077 | 3.20 | 26.16 | 40,058 |
| dropdown handler, total | 28.28 | 59.58 | 155,744 | 3.15 | 26.08 | 39,818 |
| — load (no UI thread) | 0.00 | 1.34 | 1,106 | 0.00 | 1.27 | 772 |
| — wait for the UI thread before `RefreshCombo` | 0.34 | 14.71 | 13,868 | 0.22 | 0.97 | 2,779 |
| — `RefreshCombo` | 0.11 | 0.15 | 802 | 0.11 | 0.14 | 604 |
| — wait for the UI thread before `SelectContainingMember` | **22.45** | 44.59 | **110,562** | 0.18 | 20.15 | 19,924 |
| — rest (`SelectContainingMember`, `JTF.Run` hand-over) | | | 29,406 | | | 15,739 |

- `NotifyClients` is the dropdown handler: the two sums differ by 0.2 %. No other client costs measurable time in this run.
- Apply without `NotifyClients` is the same on both paths: mean 6.84 ms ON, 6.31 ms OFF. The database update did not
  change (p50 5.75 against 5.69 ms).
- 71 % of the ON notify sum is the wait before `SelectContainingMember`, 9 % the wait before `RefreshCombo`. The work on
  the UI thread is under 1 ms at p50 on both paths.
- The partial ON run of the same day (35 inserts, stopped early) showed the same picture: wait p50 19.7 ms.

## 4. Why the new path waits

The replay starts the next edit only after `ParseCompleted`, so the wait is not caused by a queue of edits. The time
from the edit to `NotifyClients` decides it: on the old path the parse before apply is p50 about 55 ms (step 64.0 minus
apply 9.2), in increment 1 the adapter alone was 32.8 ms, on the new path reparse, adapter and conversion together are
about 7 ms (total 42.4 minus apply 35.0). After 7 ms the UI thread is still handling the edit; after 30 to 55 ms it is
mostly free (OFF p95 still waits 20 ms). What the UI thread does in those milliseconds was not measured (it would need
ETW stack sampling); it does not matter for the options below.

What the wait delays: the region tags and line separators (`DoRepaintRegions`) and `ParseCompleted` of the version, both
after `ParseDocument` returns. The colours come from the lexer and are not delayed. End to end the new path is still
faster: total p50 42.4 ms against the old step p50 64.0 ms.

Ruled out on the way: GC (apply minus GC pauses p50 34.3 against 13.7 ms, with ETW), ETW overhead (increment 1 measures
the same with and without), the database lock of upstream #2125 (log stamps show no lock wait), and more database work
(`SaveToDatabase` unchanged).

## 5. Options (decision)

- **A. Do not block the parse thread.** `DropDownClient._file_ContentsChanged` (and `DocumentOutlineControl.OnFileContentsChanged`,
  which has the same pattern) start their UI work with `JoinableTaskFactory.RunAsync` instead of `Run`, and drop a
  refresh when a newer one is queued. Expected: apply about 7 ms, regions and `ParseCompleted` about 22 ms earlier at
  p50; the dropdown updates when the UI thread is free, as now. Cost: a behaviour change in upstream code that also
  affects the old path (its p95 wait of 20 ms goes too), ordering of queued refreshes, and the deadlock note in
  `ParseWithNewParserAsync` becomes obsolete. Verification: a unit test is not practical (VS UI thread); an ON/OFF
  replay with notify p50 under 1 ms and a manual check of the dropdown selection.
- **B. Keep the code, change the yardstick.** Record the wait as UI-thread contention, judge apply as apply minus
  `NotifyClients` (6.8 against 6.3 ms), and close OI-140. Nothing in the editor gets faster.

## 6. Fix A and its runs

Decision (user, 2026-10-31): option A. Commit `8e8a24f5b0`:

- `DropDownClient._file_ContentsChanged` queues one refresh on the UI thread with `JoinableTaskFactory.RunAsync` and
  returns. The refresh loads the combos, refreshes them and selects the containing member on the UI thread in one go
  (`RefreshDropDownAsync(needsUI: false)`, then `LineChanged`). While a refresh is queued and has not started, further
  changes do not queue another (an interlocked flag, reset when the refresh starts, so it reads the newest contents).
- `DocumentOutlineControl.OnFileContentsChanged` does the same for `RefreshTree`.
- The per-part timing of §3 is replaced by one line per refresh: its wait for the UI thread and its work there.

Same set-up as §2 (Release, 5,000 inserts, pinned, no ETW; assembly check passed, replay files unchanged, 9 and 10
re-pins). Criterion 2 (a) and (c) still pass.

| ms | ON before (§3) | ON fix | OFF before | OFF fix |
|---|---:|---:|---:|---:|
| apply p50 / p95 | 35.04 / 67.99 | **6.03 / 7.21** | 9.23 / 33.27 | 5.78 / 6.65 |
| `NotifyClients` p50 / p95 | 28.34 / 59.65 | 0.02 / 0.04 | 3.20 / 26.16 | 0.03 / 0.07 |
| `SaveToDatabase` p50 | 5.75 | 5.92 | 5.69 | 5.70 |
| step total (ON) / old step (OFF), p50 | 42.37 | **12.15** | 64.00 | 56.51 |
| step total / old step, p95 | 90.10 | 70.85 | 113.36 | 97.59 |
| dropdown refresh: wait for the UI thread p50 / p95 | | 24.83 / 47.29 | | 0.27 / 21.58 |
| dropdown refresh: work on the UI thread p50 / p95 | | 2.15 / 3.85 | | 1.88 / 3.42 |

- Apply is now the database update plus about 0.1 ms at p50 on both paths; the ON step p50 drops by 30.2 ms. The adapter's gain
  reaches the end of the step: the new step p50 is 4.7 times shorter than the old one (was 1.5 times).
- The dropdown refresh still starts when the UI thread is free, as before (wait p50 24.8 ms ON); it no longer holds the
  parse thread. Its work on the UI thread is 2 ms because the load moved there (§3: under 1 ms at p50 on the parse
  thread).
- 10,200 refreshes ran in each run, one per `ContentsChanged`, the same count as the dropdown lines before: the replay
  waits for each parse, so no refresh was skipped. Skipping only takes effect with faster typing.
- The ON p95 of 70.85 ms is no longer apply (p95 7.21 ms); it is the stage B keystroke tail (OI-141).
- The logs show the same exceptions as the runs before the fix, in the same numbers (clipboard, `E_INVALIDARG` while
  reading the parse options); none comes from the changed handlers.
- Not checked: the dropdown selection and the outline tree in the editor by hand. The replay does not look at them.

## 7. Manual check

2026-11-01, by the user, VS 2022 Exp with the Release build of `3e3fe1954d` (this fix and OI-141 fix A), new parser on,
`Checklist.prg` of the replay project, `ShowMembersOfCurrentTypeOnly` on. Correct: selection and jumps after lines
inserted above the class (the members move), a new method typed after the class's last method, a new function at the
end of the file, undo of all edits, and the Document Outline against the dropdown. An optional step (an edit in the
middle of concat-vo.prg with a jump to a member far below) was offered; whether it was done is not recorded.

One fault: a new member typed after the caret came from another type (from a FUNCTION up into the blank line after the
class's last method) is missing from the member list until the caret leaves the type and comes back. The user
reproduced it with the old parser, and both parsers give the same code model for the text, so it is not caused by this
fix or the new parser: OI-152, an existing fault in `DropDownClient` (`reloadCombos` and `_lastType`), to be fixed
upstream.
