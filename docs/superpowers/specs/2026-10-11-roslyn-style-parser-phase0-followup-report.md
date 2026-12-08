# Phase 0 Follow-up Report: Incremental Parsing Conditions and the Re-measure of Criterion 2

| | |
|---|---|
| **Status** | Final follow-up report: the single re-measure of Gate 0 criterion 2 that the Phase 0 recommendation asked for |
| **Date** | 2026-10-11 |
| **Basis** | `2026-10-09-roslyn-style-parser-phase0-report.md` §7 (conditions 0–4, exit rule) |
| **Spike code** | branch `spike/parser-phase0-followup` (from `spike/parser-phase0`), measured commit `6c8d410c85` |
| **Gate run** | `results-followup.json`, `XSharp.Syntax.Bench.exe --all`, 2026-10-11 08:45–09:18 UTC, Release, i7-12700, 20 logical CPUs, gate seed 20261009 |
| **Evidence** | `docs/superpowers/specs/phase0-evidence/followup/` (files listed in `phase0-evidence/EVIDENCE.md` §4) |

## 1. Result

**Criterion 2 passes on the re-measure. By the exit rule of the Phase 0 report, Phase 1 can start.**

Same gate edit set as Phase 0: 2,000 single-letter inserts in the two real-code 10k-line files, seed 20261009, each applied to the full-parse tree.

| Per keystroke, ms | Runtime | p50 | p95 | max | > 10 ms |
|---|---|---:|---:|---:|---:|
| **New parser, `WithChangedText`** (the gate figure) | **.NET Framework 4.8** | 0.128 | **1.73** | 63.4 | 10 |
| New parser, `WithChangedText` + `GetParseDiagnostics` | .NET Framework 4.8 | 0.780 | **3.48** | 63.8 | 23 |
| New parser, `WithChangedText` (comparable with Phase 0) | .NET 9 | 0.068 | 0.81 | 219.4 | 14 |
| New parser, `WithChangedText` + `GetParseDiagnostics` | .NET 9 | 0.368 | 3.37 | 219.6 | 36 |
| *Phase 0, `WithChangedText`* | *.NET 9* | *0.104* | *36.25* | *381.3* | *360* |
| **Old editor path, measured** (whole-file `SourceWalker.Lex` + `XsParser.Parse(tokens, TRUE, FALSE)`) | .NET Framework 4.8 | 179.7 | **459.3** | 869.1 | 2,000 |

- **Verdict runtime.** Criterion 2 is judged on .NET Framework 4.8 (decision of 2026-10-11), consistent with Phase 0 ruling 6: inside VS the parser runs in-process in `devenv.exe` on .NET Framework. The .NET 9 rows are there to compare with Phase 0. Both runtimes pass.
- **Verdict figure.** As specified, the verdict is on `WithChangedText`. The per-keystroke figure including `GetParseDiagnostics` also passes (p95 3.48 ms).
- **New against old, per keystroke (4.8).** p50 0.13 ms against 180 ms; p95 1.7 ms against 459 ms. With diagnostics: p95 3.5 ms against 459 ms, about 130 times faster.
- **Criterion 1 still passes in the same run:**
  - full corpus on .NET Framework 4.8: 2,396 ms new parser against 9,912 ms lex + `XsParser`, 4.1 times faster;
  - ANTLR + transformation: 70,534 ms.

## 2. What changed (conditions 0–3, plus diagnostics)

| # | Condition (Phase 0 §7) | Done |
|---|---|---|
| 0 | Record the member-level reason, confirm the cause | `XsIncrementalParser.TryReparse` reports the class-member outcome (`XsSyntaxTree.LastClassMemberOutcome`, bench field `classMemberOutcomes`). On the gate edits (outcomes only, `cond0-gateseed-outcomes.json`), **every** whole-class re-parse had the member-level reason `EntityStartChanged`: 137 in the Core file, 34 in the VO file; no other reason occurred. The Phase 0 diagnosis (an insert on a member's first line changes its head token kinds) is confirmed. |
| 1 | A real check instead of the text test for `LexerStateChange` | The text test (`/*`, `*/`, TEXT, ENDTEXT on the changed lines) is removed. Two findings: TEXT…ENDTEXT is a preprocessor command (`XSharpPreprocessor`, `PP_TEXT`), not lexer state, and IDE mode lexes without the preprocessor. And after an EOS that ends a line, the X# lexer starts in a fresh state (`_beginOfStatement`, `_lastToken`); the parser already relied on this at the entity start. The new check applies the same rule at the **end** of the re-parsed range: the token before it must be an EOS that ends a line, in the old and in the new text. A block comment or line continuation that crosses the range end therefore still forces a fallback. `/*` inside `//` or `///` comments or strings, and Text as an identifier, no longer do. |
| 2 | On `EntityStartChanged`, re-parse the previous and the edited entity | `ReparseMembers` re-parses a range of members with the parser's own member loop. For classes that is the new `XsLanguageParser.ParseClassMemberInLoop`, one step of `ParseClass`, including the class-end checks. When the edited member's head changed, the range is extended to the previous member, at both levels (outcomes `IncrementalRange`, `IncrementalClassMemberRange`). A range may come back as one, two or more members, so an edit that splits or merges entities is incremental too. |
| 3 | Widen the window for `LookaheadIncomplete` | The lookahead window grows 4x per try (3, 12, 48, 192 lines, then the end of the text) instead of falling back. Affected: multi-line continued signatures and attribute lines behind the range. |
| – | `GetParseDiagnostics` (not one of the conditions; decided on 2026-10-11 after the development measurement) | The three error marks (missing token, skipped-tokens trivia, skipped entity) set Roslyn's inherited green flag `ContainsSkippedText` (`XsParseDiagnostics.ErrorMark`). The diagnostics walk skips every subtree without it, so its cost follows the error marks, not the file size. Before: p95 14.8 ms per keystroke on 4.8 (non-gate development set). After: 2.2 ms for the diagnostics alone. |

**Gate edits, outcomes** (both files, 2,000 edits; 4.8 and .NET 9 give identical outcomes):

| Outcome | Phase 0 | Follow-up |
|---|---:|---:|
| `IncrementalClassMember` | – | 1,305 |
| `IncrementalClassMemberRange` (new) | – | 178 |
| `Incremental` (whole top-level entity) | – | 455 |
| `IncrementalRange` (new) | – | 58 |
| Fallback to a full parse | **172** (100 `LexerStateChange`, 56 `EntityStartChanged`, 12 `LookaheadIncomplete`, 4 `PreprocessorTrivia`) | **4** (all `PreprocessorTrivia`: an edit on a `#` directive line, by design) |
| Whole-class re-parse of `STATIC CLASS ACE` | 131 | 1 |

## 3. The old editor path, measured

Phase 0 compared the new parser with today's path only through full-corpus figures. Here the old path was measured per keystroke on the same 2,000 edits (`XsParserBaseline keystroke`, .NET Framework 4.8, 64-bit, workstation concurrent GC like VS):

- **What it times** is what `XSharpClassifier` does on every buffer change: `ClassifyBuffer` lexes the whole snapshot text with `SourceWalker.Lex` (lexer + preprocessor), then `ParseAsync` runs `SourceWalker.ParseBlocks`, which is `XsParser.Parse(tokens, TRUE, FALSE)`.
- **Not timed**, so the figure is a **lower bound** of the old path: building the snapshot text (`GetText`), the colour classification (`BuildColorClassifications`), outlining, and the code model database write (`SaveToDisk`). `XSharp.VSParser` comes from the GAC (installed X# 3.0.2), as in Phase 0.
- **Result:**

  | Old path, ms | p50 | p95 | max |
  |---|---:|---:|---:|
  | Lex + parse, both files | 179.7 | 459.3 | 869.1 |
  | Lex only | 69.4 | 97.9 | 141.4 |
  | `XsParser` only | 104.4 | 372.3 | 776.4 |
  | Core file (10,944 lines) | 394.5 | 520.8 | 869.1 |
  | VO file (10,186 lines) | 96.8 | 115.4 | 179.7 |

  Every one of the 2,000 keystrokes takes more than 10 ms. Every one has a GC.
- **In the IDE**, the classifier coalesces keystrokes that arrive while it is still lexing (`IsLexing`), so not every keystroke pays this cost. Each pass still costs the whole file, though, and the lexing part runs on the UI thread when the UI is idle.
- **Comparability.** Both sides run in a .NET Framework 4.8 process on the same edits and the same unedited texts. The new parser is called through reflection, which costs 0.06 µs per call. That is under 0.05 % of its p50.

## 4. How the result was obtained

- **Tuning was kept off the gate data.** The fixes were developed and timed only on a different edit set: the same files with seed 4711 (`dev-seed4711-*.json`), plus the stress runs. The gate seed was used twice: once for the condition 0 outcomes (condition 0 is about exactly those edits; outcomes are deterministic, and the timings of that run were discarded), and once in the gate run.
- **Correctness:**
  - 8,924 tests pass (`XSharp.Syntax.Tests`; Phase 0: 8,905). New tests:
    - exhaustive single-character inserts and deletes in three test files, each compared with a full parse;
    - the pruned diagnostics walk compared with an unpruned walk over all 2,357 corpus files;
    - incremental trees must now also have the same diagnostics as a full parse.
  - Stress (`XSharp.Syntax.Bench.exe --stress`): 160,000 random and chained typing edits over the whole corpus (seeds 7 and 11), with 0 mismatches in tree or diagnostics.
- **Machine.** All other applications were closed. The Citrix Receiver stayed connected; its graphics process used under 0.1 CPU-seconds per 5 seconds before the start. The run was undisturbed by the Phase 0 markers:
  - lex + `XsParser` passes 9.75–10.2 s (Phase 0 undisturbed: 9.9–10.4 s);
  - new parser on 4.8 2.32–2.65 s;
  - ANTLR 70.5 s (Phase 0 clean: 72.6–72.8 s).

## 5. What is left (carried into Phase 1)

- **The tail is GC and scheduling.** Of the 14 gate edits above 10 ms on .NET 9:
  - 4 are the `PreprocessorTrivia` full reparses (up to 219 ms with a GC);
  - the others are GC hits, or edits that take 13–16 ms without a GC, the Windows scheduler quantum, next to 0.1 ms edits on the same entity (the Phase 0 pattern).

  The max (63 ms on 4.8, 219 ms on .NET 9) is still above 10 ms. GC pressure of full reparses in large files stays a Phase 1 item.
- **No statement-level reuse** inside one entity. Big single methods are still re-parsed whole: 455 gate edits re-parsed a whole top-level entity, with p95 0.61 ms on 4.8 (max 14.1 ms).
- **Rebuilding a class costs time in proportion to its member count** (a new member list per edit). On 4.8, `IncrementalClassMember` is the slowest group of incremental edits: p95 1.80 ms (1,305 edits; whole entities 0.61 ms, ranges 0.30–0.45 ms). The gate files hold very large classes (`ACE` alone is 252K characters of one-line members). That is still far below 10 ms, but it is the next lever after GC.
- **Known code items still open:**
  - the hard-coded member-list slot index in `TryReparseClassMember` (`slot < 6`);
  - the stale `ClassDeclaration` comment in `Syntax.xml`;
  - the Roslyn `SourceText.WithChanges` CR/LF bug (report §6).
- **IDE integration is not measured on either side:** classification, outlining, and the IDE dropping its separate token stream (O3).
- **The `ContainsSkippedText` flag now means "contains an error mark"** in X# trees. No Core code path that X# trees reach depends on its C# meaning (no structured trivia). If one ever does, X# needs its own flag bit.

## 6. Effort

The follow-up was implemented by an AI coding agent (Claude) in one session on 2026-10-11, in about 3 hours of wall-clock time (from the first bench run at 07:04 UTC to the end of the gate run at 09:18 UTC, plus design and report), including all measurements. The Phase 0 estimate was 4–8 person-days of human effort. As in Phase 0 §3, agent hours do not convert to human days in any measured way.

## 7. Verification

### 7.1 Repeat run

A second `--all` run of the same commit and binaries (`results-followup-rerun.json`, 2026-10-11 10:05–10:38 UTC, machine quiet, Teams closed). It was undisturbed: baseline passes 9.67–10.21 s, ANTLR 70.9 s. All gate figures reproduce within ±10 %:

| Figure | Gate run | Repeat | Δ |
|---|---:|---:|---:|
| **.NET Framework 4.8, `WithChangedText` p95** (verdict) | 1.732 | 1.709 | −1.3 % |
| .NET Framework 4.8, with diagnostics p95 | 3.476 | 3.539 | +1.8 % |
| .NET 9, `WithChangedText` p95 | 0.809 | 0.784 | −3.1 % |
| .NET 9, with diagnostics p95 | 3.368 | 3.611 | +7.2 % |
| Old editor path p50 / p95 | 179.7 / 459.3 | 192.0 / 432.3 | +6.8 % / −5.9 % |
| Criterion 1, new parser / lex + `XsParser` (4.8) | 2,396 / 9,912 | 2,342 / 9,796 | −2.3 % / −1.2 % |
| Gate edit outcomes | | identical | |

Tail values vary more, as in Phase 0:
- .NET 9 max: 219.4 against 46.3 ms (one GC-hit `PreprocessorTrivia` fallback);
- 4.8 edits over 10 ms: 10 against 16;
- full reparse of the Core file: 49.2 against 56.9 ms.

### 7.2 Compiler unchanged

The changes touch the shared `XSharp.CodeAnalysis.dll` (the inherited green flag in `XsGreenToken` / `XsGreenTrivia`), so the Phase 0 Step 3 check was repeated:
- **Build:** compiler in Release (`src\buildcompiler.cmd Release`). `xsc` carries the `XSharp.CodeAnalysis.dll` built from `6c8d410c85` (byte-identical copies).
- **Tests:** `RunCompilertests.cmd`. Result: **identical to the Phase 0 spike run**:
  - 1,029 fixed tests, 38 failures, the same 38 tests;
  - 22 runtime-test failures, the same list;
  - all 1,046 compile steps with the same exit codes as `compilertests-spike/LogFixed-summary.txt`;
  - `LogBroken.Log` byte-identical (120 of 120 broken tests fail as expected).

## 8. Commands

As in `phase0-evidence/EVIDENCE.md` §2, plus:

```
Artifacts\bin\XSharpSyntax.Bench\Release\net9.0\XSharp.Syntax.Bench.exe --all --out Artifacts\parser-spike\followup\results-followup.json
Artifacts\bin\XSharpSyntax.Bench\Release\net9.0\XSharp.Syntax.Bench.exe --incremental-only --net48 --seed 4711 --out <file>
Artifacts\bin\XSharpSyntax.Bench\Release\net9.0\XSharp.Syntax.Bench.exe --stress 100000 --seed 11
```

- `--all` now also runs `XsParserBaseline keystroke` and `newkeystroke` on the gate edits (field `keystrokeNet48`, about 10 minutes for the old path) and times `GetParseDiagnostics` after every edit (fields `withDiagnostics`).
- `--incremental-only` does that only with `--net48`.
- `--seed` replaces the gate seed for development runs.
- `--stress` is the correctness check (untimed).
