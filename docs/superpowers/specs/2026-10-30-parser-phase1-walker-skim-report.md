# Phase 1 IDE Integration, Walker Parse without Member Bodies (OI-138) — Report

| | |
|---|---|
| **Spec** | `2026-10-30-parser-phase1-walker-skim-design.md` (§1 success criteria, §6 verification, §6.4 report contents) |
| **Plan** | `../plans/2026-10-30-parser-phase1-walker-skim.md` (Tasks 1–7) |
| **Parent reports** | `2026-10-29-parser-phase1-incremental-adapter-report.md` (criterion 2 (b) FAIL, OI-138) |
| **Branch** | local `feature/parser-phase1-diff`, commits `10acd3eb1b..b3ed471b99` and `7441323d69` (walk timing switch, ruling T7-L) on top of the plan commit `e41f487db9`; not pushed |
| **Evidence** | `phase1-evidence/skim/` (`skimcheck-corpus.json`, `skimcheck-corpus-core.json`, `skimcheck-external-a.json`, `skimcheck-external-b.json`, `probe-summary.json`, `probe-stage-split.json`, `walk-skim.json`, `vs-runs.md`); counts and times only |
| **Open items** | OI-138 updated; new OI-146 (known differences of the skim), OI-147 (`CommentsOf` and `CommandTextTrivia`), OI-148 (parse log on at session start with file or debug logging) |
| **Status** | Steps 1–6 of the plan and the VS run (§4, spec §6.3, 2026-10-30) done; criterion 2 (b) still not met in VS (new 1.28 times the old on the sum, 1.01 times on the walk's wall time) |

## 1. Summary

### 1.1 What was built

The walker's cold parse (Blocks, Locals and Unsupported off, Comments on) can now skim entity bodies: the parser scans a body
to its end, line start by line start, and keeps its tokens unparsed in one new green node, `UnparsedStatementsSyntax`. Editor
documents, incremental updates, blocks, locals, accessor, local function and lambda bodies and the compiler parse as before.

Ten commits after `e41f487db9`:

| Commit | What |
|---|---|
| `10acd3eb1b` | `UnparsedStatementsSyntax` (kind 1145), generated node and factory |
| `7a27af0b0d` | skim mode and scan in the parser (`ParseEntityBody`), `SkippedBodies` / `FullBodies` counters, tests |
| `92e7eae1f1` | scan carry-over: counters survive a member rewind, one predicate, Release guard, four more tests |
| `47a19aaa22` | `XsSyntaxTree` keeps the skim flag; a skimming tree is never reused incrementally |
| `48658bc96a` | `IdeParseOptions.SkipBodies`, `IdeUpdateStats.SkippedBodies/FullBodies`, rules with Blocks / Locals / Unsupported, fixture equality |
| `c94a4daca9` | `XSharp.Syntax.Bench --skim-check` (the equality command of spec §6.1) and the repo-corpus evidence |
| `40036494cf` | `--skim-check`: crashed files out of the totals, spacing |
| `9826f9d85a` | `SourceWalker` wiring: the walker's cold parse skims; log line shows the counts; `walkstats.py` reads the new fields |
| `b3ed471b99` | final-review hardening: options copied by the document, one parse-log read in the walker, `--skim-check` exit 1 tests, doc gaps |
| `7441323d69` | `XSettings.EnableWalkTimingLog` (`XSHARP_WALK_TIMING=1`): the walker's timing lines without the parse log, for the VS run (ruling T7-L) |

Tests: 10,773 green (10,739 at the start). Gate (`XSharp.Syntax.Diff.exe --gate`) PASS at `b3ed471b99`, `baseline.tsv`
unchanged.

### 1.2 Outcome per success criterion (spec §1)

| Criterion | Result |
|---|---|
| The walker's result is identical with and without skimming on the fixtures, the repo corpus and both external bases | **Met, with two documented known-difference classes** (§2.2): 0 differences on both external bases and on the fixtures; 1 file of 2,358 in the repo corpus (the same file in VO and Core) differs in the end column of one member |
| The green parser's share of the cold walk drops by at least 60% on both external bases | **PASS**: −76.5% (base A), −79.3% (base B, medians; −74.5% for the cleanest pair) (§3.2) |
| Nothing else changes: gate PASS with `baseline.tsv` unchanged, all tests green | **PASS**: gate PASS, 10,773 tests green |
| Plan Task 7 Step 1, literal bar "parse sum −60% or more on both bases" | **Not met**: −30% (A) and −34% (B), because the probe's parse sum contains the lexer, preprocessor and token conversion, which skimming does not touch (§3.1, ruling T7-C) |
| Plan Task 7 Step 1: adapter sum not higher | **PASS**: −46% (A), −52% (B) |
| Criterion 2 (b) | not expected to pass by this step, and **not met**: in the VS cold walk of base A the new side is 10,000 ms against the old 7,785 ms (1.28 times, before 1.78), median 0.47 against 0.35 ms; the walk's wall time is 16.1 against 15.9 s (1.01 times, before 1.17). Probe wall time 1.13 (A) and 1.07 (B) times the old path, before 1.72 and 1.74 (§3, §4, §5) |
| Skim active in VS (spec §7 wiring check) | **Yes**: 33,839 bodies skipped, 40 in full over the 4,167 files of the walk (probe: 33,824 / 40 on 4,166) (§4) |

## 2. Equality (spec §6.1)

`XSharp.Syntax.Bench --skim-check`: every file is parsed twice (Blocks, Locals, Unsupported off, Comments on, `SkipBodies` off
and on) and compared on the `IdeFile` JSON, the comments (text, line, column, flags), the include files, `ToFullString()` of the
skimmed tree against the source, and `SkippedBodies + FullBodies` against the number of entity bodies of the full parse.
A file that crashes in either parse is counted as a crash only.

| Corpus | Files | Equal | Different | Crashes | Bodies skipped | Bodies in full (local function) |
|---|---|---|---|---|---|---|
| test fixtures (unit test) | 64 | 64 | 0 | 0 | 237 | 20 |
| repo corpus, `--dialect VO` | 2,358 | 2,357 | **1** (index 2105) | 0 | 22,391 | 16 |
| repo corpus, `--dialect Core` | 2,358 | 2,357 | **1** (index 2105) | 0 | 22,391 | 16 |
| external base A (`--dialect VO --nostddefs`) | 4,166 | 4,166 | 0 | 0 | 33,824 | 40 |
| external base B (`--dialect VO --nostddefs`) | 46,552 | 46,552 | 0 | 0 | 227,782 | 401 |

External base B is a live working copy: its file count moves (46,548 in the spec, 46,552 in this run, 46,697 in the timing
series below); the skim counts of the added files do not change the ratios. Evidence: `skimcheck-corpus.json` (VO),
`skimcheck-corpus-core.json`, `skimcheck-external-a.json`, `skimcheck-external-b.json`.

### 2.1 The one difference in the repo corpus

Index 2105 of the sorted corpus is `src/Runtime/XSharp.VFP.Tests/CastTests.prg`, a FoxPro-dialect test file (`CAST(x AS type)`)
that the corpus run parses as VO and as Core. The first differing JSON line is the end of the last method's span
(`endColumn`, `stop`); only that member differs, and only on its last line. Later repo-corpus runs of `--skim-check` are
expected to show `different` 1 at index 2105 until the class below is dealt with (OI-146).

### 2.2 Known-difference classes (ruling F-1)

The final review reproduced the difference on synthetic VO and Core code and showed that it is not a FoxPro-only case. A
mutation run (about 3,500 copies of repo files with 1–4 random line edits each) gave 14 differences, 0 crashes, 0 body-count
mismatches; all 14 are class (a). Nothing else turned up.

**(a) A member directly followed by an END line.** If a member (method, function body, ...) is directly followed by an END line
(`END CLASS`, `END NAMESPACE`, ...), and the last line of its body has tokens the statement cannot use (for example `? 1 2 3`),
the full parse folds those tokens into `SkippedTokensTrivia` (`EatEos`), and the member's span ends before them
(`EntityBuilder` takes the previous token of the END line). The skim keeps all body tokens as real tokens, so the span ends
after them. Only the end column and the stop of that one member on its last line differ; the skimmed end is probably the one
closer to `XsParser`, which works line by line. The case needs code with a syntax error, which is the code the walker sees when
a user saves a file in the middle of an edit (0.4% of the mutated files). It cannot be matched by the scan: where the full parse
puts the junk depends on the statement and expression grammar, which the skim deliberately does not run.

**(b) Comments inside command text of a UDC rule.** Under a `#command` rule that takes the rest of a line as command text (for
example a rule of the form `NEXT <*any*> => NEXT`), the full parse puts `j /* comment */ k` after `NEXT i` into
`CommandTextTrivia`. `TreeScan` does not enter structured trivia and `CommentsOf` only lexes skipped-token, disabled-text and
preprocessor trivia again, so the full parse loses the comment; the skim has real tokens there and reports it. This needs at
least two tokens behind a command-word END line with a comment between them, and compilable code. The skimmed result is the
more faithful one; the loss is a gap of the full parse (OI-147).

So spec §6.1's byte-identity holds on code without such errors and on code without that UDC pattern: on both external bases
and the fixtures without exception, in the repo corpus for 2,357 of 2,358 files. No allowlist, no gate change, no scan change
(rulings T5-D, F-1). The synthetic cases are pinned by `SkimCheck_DifferentFile_ExitCode1WithReason` (reasons `json` and
`comments`).

## 3. Measurement (spec §6.2)

### 3.1 Cold walk, net48, one thread, P-cores

Probe outside the repo: a net48 copy of the walk probe with a `skim` switch (sets `SkipBodies`), over all `.prg` files of each
external base with the options of the base's projects (`dialect:VO`, `nostddefs+`, `d:DEBUG;TRACE`; Blocks, Locals,
Unsupported off, Comments on). Runs foreground, one at a time, off and on interleaved, pinned to the P-cores (mask 0xFFFF) with
EcoQoS opted out and a guard thread that re-applied both every 250 ms (0 corrections in every guarded run). The probe printed the
path and file time of the DLLs it loaded in every run: the Release build of `9826f9d85a` (`XSharp.Syntax.Ide.dll` 09:54:47,
`XSharp.CodeAnalysis.dll` 09:53:58, 2026-10-30); the old path is the VSParser copy of the code model, unchanged. The later
commit `b3ed471b99` changes no parse or adapter path (it copies the options once per document and reads the parse-log setting
once in the walker), so the runs were not repeated for it (ruling F-2).

The external CPU load was recorded for each run; runs above 10% load are "loaded", kept in `probe-summary.json` and left out of
the "clean" medians. Base A: 5 off/on pairs and 2 old runs; base B: 3 pairs and 2 old runs. Base B's old path throws on 2 files
that are no source files (`.prg_before` / `.prg_after` copies matched by the .NET Framework wildcard, see OI-138); they are counted
on both sides.

Medians of the clean runs, times in ms (parse sum = `Stats.ReparseMs` summed over the files, i.e. lexer + preprocessor + token
conversion + green parser; adapter sum = `Stats.AdapterMs`; wall = the whole walk; the converter of the VS walk is not in the
probe):

| Base | Setting | Parse sum | Adapter sum | Wall | Wall / old path |
|---|---|---|---|---|---|
| A | skim off | 5,307 | 1,905 | 7,257 | 1.72 |
| A | **skim on** | **3,702** | **1,036** | **4,764** | **1.13** |
| A | old path (lex + `XsParser`) | 4,229 | — | 4,230 | 1.00 |
| B | skim off | 47,435 | 16,285 | 64,116 | 1.74 |
| B | **skim on** | **31,292** | **7,811** | **39,402** | **1.07** |
| B | old path | 36,838 | — | 36,844 | 1.00 |

Drops, skim on against off: parse sum −30.2% (A), −34.0% (B); adapter sum −45.6% (A), −52.0% (B); wall −34.4% (A), −38.5% (B).
Over all guarded runs the figures are −30.7% / −35.9%, −44.9% / −52.4%, −34.0% / −40.0%. Within-setting spread of the clean runs
is about 6% (0.5% for base B on). The old path reproduces OI-138's numbers (A 4,128–4,331, B 36,494–37,193 against 3,979–4,332 and
36,154–36,216). Skim counts of the probe: A 33,824 skipped / 40 in full; B 227,982 skipped / 401 in full (the series' file count);
no file crashed, none fell back. `XsIdeDocument.Parse` throws if `SkipBodies` is combined with `Unsupported` on (the default of
`IdeParseOptions`); the walker sets `Unsupported` off when it skims.

The estimate of spec §2.3 for base A (wall 7.0–7.4 s to 5.3–5.8 s, 1.3–1.4 times the old path) is beaten: 7.26 s to 4.76 s,
1.13 times.

### 3.2 Stage split and the verdict

The parse sum cannot reach −60%: lexer, preprocessor and conversion stay, and they are 62% of it on base A (spec §2.1 says so).
With a parser stage of zero, the parse sum would still only fall by 37.9% (stage probe). The spec's §1 bar is on the green
parser, which is what skimming replaces. A second net48 probe (`Prof48`, the stages called one after the other, the same
options and DLLs, one thread, P-cores) gives that split.

Base A (median of 6 rounds, ms):

| Stage | skim off | skim on |
|---|---|---|
| lexer | 2,335 | 2,301 |
| preprocessor (conditionals only) | 383 | 321 |
| token conversion | 695 | 595 |
| **green parser** | **2,105** (1,913–2,299) | **494** (238–597) |
| `ParseText` in all | 5,553 | 3,669 |
| adapter and rest | 1,564 | 982 |
| `XsIdeDocument.Parse` in all | 7,130 | 4,596 |

Base B (runs with external load of at most 30%: 4 off, 3 on; one round per run, 3–4 minutes each, medians, ms):

| Stage | skim off | skim on |
|---|---|---|
| lexer | 21,994 | 21,856 |
| preprocessor | 2,219 | 2,176 |
| token conversion | 5,657 | 5,235 |
| **green parser** | **22,998** | **4,759** |
| `ParseText` in all | 52,140 | 33,729 |

| Green parser, skim on against off | Base A | Base B |
|---|---|---|
| medians | **−76.5%** | **−79.3%** (load at most 30%) |
| cleanest pair (load 5.8% / 6.6%) | | −74.5% (23,182 to 5,903 ms) |
| all 9 runs | | −74.3% |

Two base B skim runs with 35% and 51% external load show stage spikes (a parser stage of 27 s and 28 s, a negative conversion
increment in one); they are only in the all-runs figure and flagged in `probe-stage-split.json`. The conclusion (about −75% or
better) does not depend on the choice of runs.

**Verdict.** Spec §1 bar (green parser share −60% on both bases): **PASS**. The plan's literal Task 7 Step 1 bar (parse sum −60%):
**not met**, −30% / −34%, for the reason above (ruling T7-C). Both numbers are stated here, because the plan's wording and the
spec's §1 differ. The adapter sum is lower on both bases (−46% / −52%): spec §2.3 expected it, because
`EntityBuilder.AddLocalFunctions` no longer walks the whole body of every member through the red tree (a skimmed body is one
node). The split of the adapter's saving by cause was not measured.

## 4. VS run (spec §6.3)

Done on 2026-10-30 with the user's go. Details (machine state, build, deploy, guard counts, checks) in
`phase1-evidence/skim/vs-runs.md`; numbers in `walk-skim.json` (`walkstats.py`, same shape as `walk-b.json`).

**Setup.** VS 2022 Professional 17.14.37531.7, Exp hive `17.0_1333e1baExp`, a Release VSIX of `7441323d69` built and deployed
as in OI-133; `ASSEMBLY CHECK PASSED` before every run (`XSharp.Syntax.Ide` 11:12:47, `XSharp.CodeAnalysis` 11:12:10,
`XSharp.CodeModel` 11:12:55 UTC). External base A, the copy used before; before each run only that copy's `X#Model.xsdb` was
deleted. `vsrun.ps1 -WalkTiming -Affinity 0xFFFF`: parse log off, so that the walker skims, and `XSHARP_WALK_TIMING=1`, so
that it still writes its per-file "walk" lines (ruling T7-L; with the parse log off they were not written before). Same day:
run 1b with the new parser, run 2 with the old one; both pinned (1 re-pin, 0 opt-out failures each), no other `devenv`
running. No Exp `devenv` left, `EditorSettings.json` hash-equal after each run, repository clean.

**A voided first run (deviation D-1).** Started with the solution on the command line as before, the first run had `skipped` > 0 on only
1,934 of the 4,167 files: with file or debug logging on, the logger's start calls `XSettings.EnableAll()`, which turns the parse log
on, and the language package applies `EditorSettings.json` only later (here about 17 s into the walk), so the walker's first
2,233 files had `skipped=0` (this includes the files without any entity body: 207 of 4,167 in run 1b, about 5% of all files), so about 2,000 of them were parsed in full. Runs 1b and 2 therefore start VS without the solution and open it through DTE 60 s later, after
the language package has applied the options (`vsrun.ps1 -DeferSolutionSeconds 60`). The code was not changed (OI-148).

**Skim counts (the wiring check of spec §7).** 33,839 bodies skipped and 40 parsed in full over the 4,167 "walk new" lines,
from the first file on (`skipped=` above 0 on 3,960 files; the others have no entity body). The probe gave 33,824 / 40 on
4,166 files. 0 fallbacks. The parse log is off, so no `Unsupported` and no editor-path lines are written.

**Sums** (ms per file, summed over the 4,167 files on both sides; several walker threads, so CPU-like sums, not wall time):

| | now: sum | median | p95 | `walk-b.json` (2026-10-29) sum | change |
|---|---:|---:|---:|---:|---:|
| new: parse + adapter + converter | **10,000** | **0.470** | 5.03 | 17,418 | −42.6% |
| — parse | 6,093 | 0.273 | 3.55 | 8,762 | −30.5% |
| — adapter | 2,932 | 0.142 | 1.01 | 6,879 | −57.4% |
| — converter | 975 | 0.048 | 0.28 | 1,776 | −45.1% |
| old: lex + XsParser | **7,785** | **0.348** | 4.63 | 9,788 | −20.5% |
| — lex | 5,141 | 0.240 | 3.18 | 6,206 | −17.2% |
| — XsParser | 2,644 | 0.105 | 1.17 | 3,582 | −26.2% |
| apply new / old | 40,292 / 39,151 | 4.66 / 4.66 | 31.6 / 29.4 | 48,544 / 42,036 | |

**Wall time of the per-file lines:** new 16.1 s, old 15.9 s (2026-10-29: 19.6 s and 16.8 s). The voided mixed run took 20.2 s.

**Ratios, new / old, same day:** sum 1.28 (2026-10-29: 1.78), median 1.35 (1.34), wall 1.01 (1.17). Gap on the sum +2,215 ms
(before +7,630 ms).

**Does VS agree with the probe?** The old side moved by −20.5% between the two days with the same code path (this time the parse
log is off for both sides, so the old path writes no per-file `Lex()` / `Parse()` log lines, and the new path has `Unsupported`
off; run-to-run variance comes on top), so the changes against `walk-b.json` are not the skim's effect alone:
- the **adapter** drops −57% raw and −46% after scaling by the old side's −20.5%: as the probe's −46%;
- the **parse** drops −30.5% raw, as the probe's −30%, but only −13% after the same scaling: VS does not contradict the probe, but
  the cross-day sums cannot pin the parse drop better than that range;
- the same-day ratio is the sound comparison: parse + adapter against the old path is 1.16 times in VS and 1.12 times in the
  probe (skim on; skim off 1.60 in VS on 2026-10-29 and 1.71 in the probe). The converter (975 ms, not in the probe) comes on
  top in VS.

## 5. Criterion 2 (b): what is left

In the probe the new walk is 1.13 (A) and 1.07 (B) times the old path on wall time, before 1.72 and 1.74. Criterion 2 (b) asks for
"not slower"; it is **not met** on the probe's wall time (+0.53 s on A, +2.6 s on B), and **not met in VS** (§4): on base A the
new side sums to 10,000 ms against 7,785 ms (1.28 times, +2,215 ms; before 1.78 times, +7,630 ms), median 0.47 against
0.35 ms. On the walk's wall time the two paths are now level (16.1 against 15.9 s, +1%): the wall time is dominated by apply,
mostly the database save (about 40 s summed over the threads on both sides), not by the parse.

The VS gap in parts (sums, ms): (new parse − old lex) 6,093 − 5,141 = +952; (adapter − XsParser) 2,932 − 2,644 = +288;
converter +975 (no old counterpart). So the adapter is now about level with `XsParser`; what is left is the part of the new parse
that is not the lexer (preprocessor, token conversion, the skimmed parse; about 37% of the parse in the probe) and the converter.
Apply is +1,141 ms (+2.9%, settypes 658 against 314 ms, save +798 ms), inside the run-to-run spread of earlier runs (§5 of the
adapter report: about 10%), so it is no lever on its own.

What the new side is made of on base A (median, ms): lexer 2,301, preprocessor 321, conversion 595, green parser 494, adapter and
rest 982; together 4,596 of which the lexer alone is half. The old path's lexer is the same code (2.3 s of its 4.2 s). The lexer is
now the largest stage on both bases (A 2.3 s, B 21.9 s of about 41 s). The native lexer that writes green tokens (OI-145) would
also remove most of the conversion; its estimate (25–35% of the parse) was made before this step and is not measured. Estimate,
not measured: if the conversion's probe share of the parse (595 of 3,669 ms, 16%) holds in VS, removing it saves about 1.0 s of
the 2.2 s gap; the converter (1.0 s) and the preprocessor and skimmed parse stay, so OI-145 alone probably does not close the sum
either. After this step the decision of OI-138 is between the lexer (OI-145) together with the converter, a different definition
of (b) (on the wall time of the walk the two paths are now level: 16.1 against 15.9 s), and accepting the cold-walk cost.

**Decision (user, 2026-10-30, after this report):** criterion 2 (b) is judged on the wall time of the cold walk, so it counts as
met (1.01 times, inside the run-to-run spread); the per-file sum stays a recorded gap, and the native lexer (OI-145) comes later.
OI-138 is done; Gate 1 criterion 2 is met in VS, criterion 1 external (OI-130) remains.

## 6. Decisions taken during execution

Every ruling of the ledger (what, why, cost if wrong):

| Ruling | What | Why | Cost if wrong |
|---|---|---|---|
| P1 | In `Skim_LocalFunctionBodyParsedInFull` and `Skim_CompilerModeNeverSkims` the assertion "every body is empty or one `UnparsedStatements`" is replaced by "the body equals the full parse's body (same span, same text, no `UnparsedStatementsSyntax`)" | spec §3.1 and §7 want these bodies parsed in full, so the literal assertion cannot hold | one test assertion weaker than the plan's |
| P2 | The scan sets `_bodyBlockBase` / `_bodyBlockKind` as `ParseBodyBlock` does for an entity body while it evaluates `IsAtBlockTerminator`, and restores them | every predicate sees the state the full parse sees at the body's first statement; spec §3.1: the scan stops where the full parse stops | a little extra code in the scan |
| T2-M | The four minors of the Task 2 review (counter overcount on a UDC member rewind, predicate spelled twice, Debug-only assert, four missing test cases) went into Task 3 as a carry-over commit (`92e7eae1f1`) | the counter overcount would have made Task 5's per-file sum check fail spuriously; all four are small edits in code Task 3 reads | a slightly larger Task 3 diff |
| T4-W | `Update` on a skimming document goes through `WithChangedText` although the brief said never to | on a skimming tree `WithChangedText` → `ParseIncremental` does the full skimming reparse (Task 3), which is what spec §3.2 asks; the brief's wording was aimed at the incremental path | none functionally; a later change to `WithChangedText` must keep the `SkipsBodies` branch |
| T5-D | The one repo-corpus difference is accepted as a known case: no gate change, no allowlist, no scan change | spec §3.1 allows documenting a known case; it needs erroneous code, only the end column and stop of one member differ, and matching it would need the statement grammar the skim deliberately skips | on a VO file with such an error the end position of the last member before an END line differs by the junk tokens (a navigation range only); the brief's "0 differences on the repo corpus" is not met literally |
| T5-I1 | The documentation of the known case is done in this report and in the new OI, not in Task 5 | spec §3.1 "before the step is done" holds as the step ends with Task 7 | none (done here) |
| T6-T | The `VsLogAnalysis` test of the Task 6 brief was dropped | `VsLogAnalysis.cs` never parses "walk new" lines, there is nothing to test; the real reader is `walkstats.py`, made backward-compatible with the new fields | a format slip in `walkstats.py` would show only in the VS run |
| F-1 | The scope of T5-D is corrected: the report and OI-146 describe the general class (end column and stop of a member before an END line, on code with tokens the full parse skips) and the `CommandTextTrivia` case; "expect `different` 1, index 2105" stays | the final review reproduced the class in VO and Core on synthetic code (14 of about 3,500 mutated files) and found a second one | none (documentation) |
| F-2 | One fix wave after the measurements (no concurrent builds): one parse-log read in `SourceWalker.NewDocument`, options copied by `XsIdeDocument`, `--skim-check` exit 1 and non-json reason tests, doc gaps, `walkstats.py` spacing; the probe runs were not repeated | the changes do not touch the parse or adapter path | the options copy adds nanoseconds per file |
| T7-C | The "parse sum −60%" bar of plan Task 7 / spec §6.2 is read as spec §1's "the green parser's share of the cold walk drops by at least 60%", decided on the stage split, with a base B split added so that "on both bases" is measured; the parse-sum drop is reported as measured | the probe's parse sum includes lexer, preprocessor and conversion, which skimming never touches and which cap the parse-sum drop at about 38%; spec §2.3 itself expected the parser at 0.4–0.6 s, measured 0.49 s | the reader might take the step as passed where the plan's literal bar failed; this report shows both numbers |
| T7-L | `XSettings.EnableWalkTimingLog` (environment variable `XSHARP_WALK_TIMING=1`, read in `FixUseNewParser` like `XSHARP_FORCE_NEW_PARSER_FAILURE`): the walker's "walk old" / "walk new" lines are written with the parse log or this hook on (`WriteWalkTiming`); `SkipBodies` stays tied to the parse log only (`7441323d69`) | the timing lines went through `WriteOutputMessage`, which needs the parse log, but the walker skims only with the parse log off, so a skimming walk could not log its timings | a test hook in shipped code (off unless the variable is set) |
| D-1 (executor) | The VS runs start `devenv` without the solution and open it through DTE 60 s later (`vsrun.ps1 -DeferSolutionSeconds`); the first run, started with the solution as before, is voided | with file or debug logging on, `Logger.Start` calls `XSettings.EnableAll()` (parse log on) and the language package applies `EditorSettings.json` only later; started with the solution, 2,233 of the 4,167 files were walked before that and parsed in full (§4, OI-148) | the deferred open differs from the earlier runs' start; both sides of the same-day comparison use it |

## 7. Open items

- **OI-138** updated with the result (2026-10-30 block, VS run added); stays open: criterion 2 (b) not met in VS (1.28 times on
  the sum, 1.01 times on the wall time).
- **OI-148** new: with file or debug logging on, the parse log is on at the start of a VS session until the language package applies the
  options, so the walker does not skim the files it walks in that window (and writes parse-log lines for them).
- **OI-146** new: the known differences of the skim (classes (a) and (b); the repo file; expect `different` 1).
- **OI-147** new: `CommentsOf` does not read `CommandTextTrivia` (the gap behind class (b); a fidelity gap against `XsParser` that
  predates this step).
- Not made items (minor, out of scope of the final review's re-check): `IdeParseOptions.Clone()` has no guard against a new
  property being forgotten; `SourceWalker`'s `ForceNewParserFailure` hook keeps its own read of the parse-log setting (it does not
  feed the options).
- OI-145 (native lexer) is the next lever on criterion 2 (b); OI-140 and OI-141 are unchanged.
