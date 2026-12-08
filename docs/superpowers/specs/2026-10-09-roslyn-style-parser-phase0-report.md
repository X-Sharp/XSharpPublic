# Phase 0 Report: Roslyn-Style X# Parser Spike (Gate 0)

| | |
|---|---|
| **Status** | Final Phase 0 report, for the Gate 0 go/no-go decision |
| **Follow-up** | The conditional go of §7 was carried out: `2026-10-11-roslyn-style-parser-phase0-followup-report.md` (criterion 2 re-measured: p95 1.73 ms on .NET Framework 4.8, PASS). This report is left as written. |
| **Date** | 2026-10-11 |
| **Spec** | `docs/superpowers/specs/2026-10-09-roslyn-style-parser-design.md` (§6 Phase 0 / Gate 0) |
| **Spike code** | branch `spike/parser-phase0`, commits `11aa84252b..c3efc17b6d` (git range notation: the branch point `11aa84252b` is excluded; first spike commit `88750f51c3`) |
| **Main measurement** | `results.json`, "run 5" (2026-10-10 15:49 UTC), Release, i7-12700, 20 logical CPUs |
| **Evidence** | `docs/superpowers/specs/phase0-evidence/` (`EVIDENCE.md` lists every file, the build/test/bench commands and the rulings behind the verdicts). JSON file names in this report refer to that folder; they were written to the git-ignored `Artifacts/parser-spike/` |
| **Build and run** | Build with msbuild, then `dotnet test` on the test **DLL** (8,905 tests); `dotnet test` on the csproj is a silent no-op (`IsTestProject=false`). Bench: `XSharp.Syntax.Bench.exe --all`. Exact commands and prerequisites (installed X#, bootstrap csc, `sn.exe`) in `phase0-evidence/EVIDENCE.md` §2 |

## 1. Gate 0 summary

| # | Criterion (spec §6) | Measured | Threshold | Result |
|---|---|---|---|---|
| 1 | Full parse at least as fast as today's lex + `XsParser` | **2,459 ms** new parser vs **10,669 ms** lex + `XsParser`, both .NET Framework 4.8, same stopwatch method, 2,357 files / 449,149 lines: **4.3x faster** | ≤ 10,669 ms | **PASS** |
| 2 | Incremental reparse after a typing edit < 10 ms on a 10,000-line file | Real code, 2,000 single-letter inserts in two 10k-line files: **p95 36.25 ms**, max 381 ms, 360 edits > 10 ms (p50 0.104 ms). Synthetic files: p95 0.048 / 0.073 ms | p95 < 10 ms | **FAIL** |
| 3 | Effort extrapolated from the spike within ±50% of the plan (2–3 person-years) | **0.92–1.85 person-years** for parser rules + lowering (midpoint 1.38), under a stated conversion of agent effort to human days (section 3). Covers only part of the plan's scope | 1.0–4.5 PY | **PASS by the plan's rule (lower bound, partial scope)** |

**Recommendation: go to Phase 1 conditionally.** Condition: a short follow-up spike (about 4–8 person-days of human effort, derived in section 7) that closes the bounded incremental-parsing gaps named in section 7 and re-measures criterion 2 on the same real-code edit set. If p95 is then below 10 ms, start Phase 1; if not, stop and pursue option C. **This is an exception to the spec:** §6 prescribes "If Gate 0 fails: stop and pursue option C"; this recommendation asks the decider for one bounded exception — a single re-measure of criterion 2 after the follow-up spike — before applying that rule. Criterion 2 failed as specified; the evidence says the causes are identified implementation gaps, not a limit of the approach, but that has not yet been demonstrated by measurement, and the largest single cause (section 2.2, item 2) is only circumstantially diagnosed.

Step 2 (re-run, ±10 %): a second full `--all` run (2026-10-11) reproduces both gate verdicts: criterion 1 2,415 vs 10,015 ms (4.2x), criterion 2 p95 34.3 ms. The gate numbers are within ±10 %; some tail and small-value fields are not, so both runs are listed in section 8.1.

Step 3 (compiler behaviour unchanged; the binary gains unused types, see section 8.2): `RunCompilertests.cmd` gives **38 failures on the spike branch and 38 at the branch point** (1,029 fixed tests; 120 of 120 broken tests fail as expected), with identical exit codes for all 1,046 compile steps (section 8.2).

## 2. Gate 0 details

All numbers are from `results.json` (run 5; `docs/superpowers/specs/phase0-evidence/`) unless another file or run is named. Field names are the JSON keys.

### 2.1 Criterion 1: full parse

| Field | Runtime / method | ms (corpus pass) |
|---|---|---:|
| `fullParseMs.newParserNet48` | .NET Framework 4.8, separate process, stopwatch, 3 warm-up + median of 10 | **2,459** |
| `fullParseMs.lexPlusXsParser` | .NET Framework 4.8, separate process, stopwatch, 3 warm-up + median of 10; `SourceWalker.Lex` + `XsParser.Parse(tokens, TRUE, TRUE)` | **10,669** |
| `fullParseMs.newParserNet9Stopwatch` | .NET 9, same stopwatch method | 1,648 |
| `fullParseMs.newParser` | .NET 9, BenchmarkDotNet 0.15.8 median | 1,193 |
| `fullParseMs.antlrPlusTransform` | .NET 9, BenchmarkDotNet median; lexer + preprocessor + ANTLR + tree transformation | 72,798 (see provenance) |

- **Gate verdict** uses the like-for-like pair on the same runtime: 2,459 vs 10,669 ms, **4.3x**. The .NET 9 figures (6.5x stopwatch, 8.9x BenchmarkDotNet) are context only; inside VS the parser runs on .NET Framework.
- **Where the margin comes from.** The baseline spends most of its time in lexing plus preprocessing: `fullParseMsDetail.xsParserBaselineLexOnlyMedian` = 8,929 ms of the 10,669 ms. The new parser's lexer alone takes 847 ms on .NET 9 (`newParserLexOnlyStopwatchMedian`). The new IDE-mode path runs the X# lexer **without the preprocessor**, by design (spec §4, IDE mode); today's `VsParser.Lex` runs the preprocessor for every file (including `XSharpDefs.xh`). Both paths use the same X# lexer, so most of the margin comes from the lex + preprocessor stage (mainly the preprocessing the new path skips), not from a faster parser proper. Caveat: the two lexer figures are not like for like — 847 ms is on .NET 9, 8,929 ms on .NET Framework 4.8 — and the baseline loads the installed X# 3.0.2 `XSharp.VSParser` from the GAC, not a build of this branch, so this split of the margin is indicative only; the gate figure is the end-to-end pair (2,459 vs 10,669 ms, both .NET Framework 4.8).
- **Scope caveat.** The new parser covers only part of the grammar (section 6); constructs it does not model are skipped line by line, which is cheap. A complete parser will be slower than the spike. With a 4.3x margin, this criterion is not at risk unless the full grammar costs more than about 4x the spike's parse time.
- **ANTLR provenance.** The run-5 ANTLR value (116,919 ms) and a re-measure (82,308 ms) were disturbed by intermittent external machine load. results.json carries the clean run-2 value 72,797.861 ms (2026-10-10 06:19 UTC, same code path and BenchmarkDotNet job; run 1 agreed at 72,529 ms), with all three values in `fullParseMsDetail.antlrPlusTransformProvenance`. The undisturbed Step 2 re-run measured 72,628.6 ms (section 8.1), confirming it.
- **Baseline binaries.** `XSharp.VSParser` loaded from the GAC (installed X# 3.0.2, same identity as the Artifacts copy); `XSharp.CodeModel` from `Artifacts\Shared\Release`. `XsParser` throws on 1 file (`C431.prg`, NullReferenceException), counted. The first two of the ten baseline passes in run 5 were disturbed (20.2 / 20.8 s); the median is not affected (passes 3–10: 10.4–10.9 s).

### 2.2 Criterion 2: incremental reparse

**Judged on real code, p95 per typing edit** (controller ruling): `incrementalMsRealCorpus10k` pools two files, each made by appending the largest real files of one dialect until ≥ 10,000 lines. 1,000 single-letter inserts per file at positions uniform over all characters (seed 20261009, 100 untimed warm-up edits), each applied to the full-parse tree and timed around `WithChangedText`.

**What the timing covers and excludes.** The timed region is the `WithChangedText` call only: relex window, reuse decision, re-parse of the affected entity or member (or the full-reparse fallback) and the new tree root. Each edit is applied to the **pristine full-parse tree** of the file, not to the tree of the previous edit, so there is no chained typing timing; chained edits (34,443 in the Task 5 re-review probe) were checked for correctness only (section 2.2, end). **Excluded:** `GetParseDiagnostics` / `GetDiagnostics()`, which the IDE would call after each keystroke to refresh squiggles. It walks the **whole** red tree without pruning unchanged subtrees, so its cost grows with the file, not with the edit. It is an **unmeasured Phase 1 risk** on the editor keystroke path; the follow-up re-measure (section 7, condition 4) reports p95 with and without it. Also excluded: text-buffer work (`SourceText.WithChanges`) and anything the IDE does with the tree (classification, outlining).

| Run | Lines | p50 | p95 | max | > 10 ms | fallback share | full reparse |
|---|---:|---:|---:|---:|---:|---:|---:|
| `realConcatCore` (DbfCdxTests.prg + ACE.prg) | 10,944 | 0.113 | 50.35 | 381.3 | 206 | 4.9 % | 58.4 ms |
| `realConcatVo` (VOSDK Window.prg + DataBrowser.prg) | 10,186 | 0.095 | 34.52 | 268.8 | 154 | 12.3 % | 36.3 ms |
| **Pooled (`incrementalMsRealCorpus10k`)** | | **0.104** | **36.25** | **381.3** | **360 of 2,000** | **8.6 %** | |

Context (not the gate):

| Run | p50 | p95 | max | > 10 ms | fallback share |
|---|---:|---:|---:|---:|---:|
| Synthetic, 200 classes (`incrementalMs10k`) | 0.030 | 0.048 | 20.8 | 1 (a GC) | 0 |
| Synthetic, one class (`incrementalMs10kSingleClass`) | 0.045 | 0.073 | 16.2 | 1 (a GC) | 0 |
| 20 largest corpus files (`realLargestFiles`) | 0.105 | 30.2 | 255.7 | 193 | 23.2 % |
| Whole corpus, uniform (`realCorpusUniform`) | 0.078 | 14.7 | 113.3 | 62 | 16.8 % |
| 500 random edits incl. deletes, CR/LF, operators (Task 5 test, `incremental-random-edits.json`) | – | – | – | – | 21.4 % |

**The median edit is fast everywhere (0.08–0.11 ms); the tail is not.** Evidenced causes of the tail in the two gate files (run 5 unless stated):

1. **Full-reparse fallbacks: 172 of 2,000 edits (8.6 %)**, each costing a full reparse of the 10k-line file (36–58 ms) plus the GCs its 17–34 MB of allocations trigger. 169 of the 172 were > 10 ms. Reasons (`incrementalEditStats.*.outcomes`):

   | Reason | Core | VO | Pooled |
   |---|---:|---:|---:|
   | `LexerStateChange` (line holds `/*`, `*/` or the word TEXT/ENDTEXT) | 17 | 83 | 100 |
   | `EntityStartChanged` (insert in an entity's first line changed its token kinds) | 20 | 36 | 56 |
   | `LookaheadIncomplete` (relex window cut too short) | 12 | 0 | 12 |
   | `PreprocessorTrivia` (edit on a `#` directive line) | 0 | 4 | 4 |

   **The `LexerStateChange` trigger is over-broad.** It is a text test on the changed line, not a lexer-state comparison. I classified the 100 `LexerStateChange` edits by the line they hit (edit CSVs in `Artifacts/parser-spike/results.work/`, local only, see `phase0-evidence/EVIDENCE.md`): **83 lie inside `//`/`///` line comments**: 81 are `/*` in the VOSDK XML doc lines `/// <include file="Gui.xml" path="doc/Window/*" />`, and 2 are the word `Text` in a `//` comment ("// Background Color of Title, Text, and Button"); only 17 are real block-comment markers. (Corpus-wide the TEXT-word test also fires on identifiers such as `SELF:Text`; in the two gate files it did not.) Corpus-wide, 6.45 % of all characters lie on trigger lines (`incrementalFallbackTriggers`). Without the false positives, the gate files would have about 89 fallbacks (4.5 %) instead of 172.
2. **A failed member-level reparse falls back to re-parsing the whole class.** In `realConcatCore` the big class is `STATIC CLASS ACE` in ACE.prg (252,254 characters, inside `BEGIN NAMESPACE XSharp.ADS`): 131 incremental edits re-parsed the whole class, each allocating about 16.7 MB and averaging 37.5 ms (figures from the diagnostic run `results-incremental.json`, Task 6 fix round 1; outcomes are identical in run 5 because the edits are deterministic). This is why `realConcatCore`'s incremental-only p95 is 32.7 ms while `realConcatVo`'s is 3.6 ms.
   - **Correction to the Task 6 attribution.** Task 6 ascribed this to the namespace wrapper ("namespace-wrapped classes get no member-level reuse"). The run-5 edit CSV does not support that: 373 edits in the same class *were* re-parsed at member level (`IncrementalClassMember`). 126 of the 131 whole-class re-parses hit a member's **first line** (`PUBLIC STATIC METHOD …` extern declarations, `PUBLIC CONST …` fields, DELEGATE declarations); the other 5 hit 4 blank lines and 1 continuation line of a multi-line signature. Most first-line inserts landed inside a keyword, at a word edge or in whitespace, i.e. where a letter changes the token kinds. That is consistent with the member-level head-kind check (the `EntityStartChanged` rule one level down); the exact member-level reason is not recorded (the bench discards it). In a class made of one-line members, every edit is a first-line edit.
   - The same pattern produces the 98K-character whole-entity re-parses of ACE32.prg / ACE64.prg in `realCorpusUniform`.
   - **These 131 edits are not fallbacks**, so removing the false-positive fallbacks (item 1) does not touch them. They are 6.55 % of the 2,000 pooled gate edits, each about 37.5 ms and 16.7 MB — on their own more than the 5 % that sets the p95.
3. **No statement-level reuse inside one entity.** Reuse works for top-level entities and for class members (one level). A huge single method or function body is re-parsed whole. In run 5 the slowest incremental edits without a GC were whole-entity re-parses of 33K–99K-character entities (30.5 ms; 63.4 / 63.7 ms; 113.3 ms on ACE32.prg).
4. **Waiting, mostly GC-related.** Without a GC the incremental edits are fast (`incrementalWithoutGcP95` 0.95 ms Core, 0.43 ms VO). Edits that hit a GC take 19–31 ms (median). Separately, some fallback edits take far longer than their CPU work. What is established (Task 6 fix rounds 2–3, diagnostic runs, not run 5):
   - it is **not fallback detection**: `TryReparse` gives up in ≤ 0.5 ms (perturbed split run, `results-incremental-split.json`; a CPU measurement, so the perturbation does not matter materially);
   - it is **not parser CPU**: in the unperturbed probe run (`results-incremental.json`, 2026-10-10 19:12 UTC) the thread executed only 8–14 % (p50) of the wall time of slow no-GC fallbacks;
   - **background GC is probable but not proven**: over the 20 largest files, 15 of 27 slow no-GC fallbacks overlapped a background-GC end, against an upper-bound base rate of ≤ 15.8 %; over the whole corpus, 0 of 4 did (base ≤ 2.9 %). OS scheduling on this shared machine cannot be excluded. Run-to-run variation is large (27 such edits in the probe run, 10 over the largest files in run 5).

   Some incremental edits without a GC cluster at 13.9–16.7 ms, the Windows scheduler quantum, next to 0.1 ms edits on the same entities: preemption on a shared machine, by pattern, not proof.

**Correctness of incremental reuse** is not in question: 500 random edits (Task 5 theory) plus stress runs of 20,000 edits, 29,737 exhaustive and 34,443 chained edits (Task 5 re-review probe) all produced trees structurally identical to a full parse.

### 2.3 Criterion 3: effort

See section 3.

### 2.4 Memory (context, risk R6)

| | KB per 1,000 lines |
|---|---:|
| New parser: full-fidelity tree (green tree, red root, SourceText wrapper) | 665.5 (`memoryPerKLineKB.newParser`) |
| `XsParser` entities + blocks + locals **plus the token lists** the IDE keeps | 1,277.5 (`memoryDetail.xsParserPlusTokensPerKLineKB`) |
| `XsParser` entities + blocks + locals only, without tokens | 122.6 (`memoryPerKLineKB.xsParser`) |

Like for like, the new tree needs about half of what `XsParser` plus its token stream holds. That saving only materializes if the IDE drops its separate token stream (a Phase 1 design question). Whole-heap deltas (`GC.GetTotalMemory(true)`); runs 1, 2 and 5 agree within 0.3 %.

## 3. Effort extrapolation

**Rule (task brief):** spike person-days ÷ XSharp.g4 rules ported × remaining rules, plus the transformation size (18.5K lines) at the spike's measured lines-per-day rate; compare with the spec's 2–3 person-years.

**Spike effort as measured.** The spike was implemented by AI coding agents (Claude, dispatched per task, with an automated review loop), not by a human developer. From the git timestamps: branch point `11aa84252b` 2026-10-09 12:22 UTC; first spike commit 13:24 UTC; last commit `c3efc17b6d` 2026-10-10 20:25 UTC (the commits carry local time, UTC+2). That is about 1.4 calendar days, or roughly 22 hours of wall-clock agent activity (2026-10-09 12:22–18:15 UTC and 2026-10-10 about 04:00–20:30 UTC; an overnight gap after a session limit is excluded). That time includes about 3 hours of unattended benchmark runs and the re-runs caused by external machine load. **Agent hours do not convert to human days in any measured way.**

**Conversion assumption (stated, not measured).** The spike delivered 4,511 lines of hand-written production code (parser, incremental parser, token adapter, node model, `Syntax.xml`), 2,758 lines of tests and 2,615 lines of benchmark and baseline harness, plus 6,571 generated lines and a 2,660-line copy of the Roslyn generator (`git diff --numstat 11aa84252b c3efc17b6d`). I assume a senior developer who knows Roslyn's green/red trees and the X# grammar would need **25–50 person-days** for that, i.e. 200–400 hand-written lines per day including tests and harness, or 90–180 production lines per day. The spec's own Phase 0 estimate for this scope (4–6 weeks, 20–30 person-days) lies at the low end of this range.

**Rules ported.** XSharp.g4 has 189 rules. I classified each rule by what the spike parses (Core and VO dialects, IDE mode; list in Appendix A):
- 33 rules **fully** ported for Core/VO (e.g. `eos`, `parameterList`, `condBlock`, `localvar`, `iif`, `literalValue`, `keywordsoft`);
- 28 rules **partially** ported: a subset of alternatives (e.g. `entity` 5 of 22 alternatives, `statement` 9 of about 36, `classmember` 4 of 15, `expression` and `primary` without LINQ, lambdas, initializers, conditional access);
- 128 rules not ported (types other than CLASS, events, operators, properties with accessors, attributes, generics, LINQ, all FoxPro- and XBase++-specific rules, and more).

Counting a partial rule as half: **47 of 189 rules ported, 142 remaining.**

| | 25 PD (low) | 37.5 PD (mid) | 50 PD (high) |
|---|---:|---:|---:|
| Parser rules: PD ÷ 47 × 142 | 75.5 | 113.3 | 151.1 |
| Spike rate (4,511 production lines ÷ PD) | 180 lines/day | 120 lines/day | 90 lines/day |
| Transformation: 18,500 lines ÷ rate | 102.5 | 153.8 | 205.1 |
| Spike itself | 25 | 37.5 | 50 |
| **Total person-days** | **203** | **305** | **406** |
| **Person-years (220 PD/PY)** | **0.92** | **1.38** | **1.85** |

**Comparison with the plan.** ±50% of 2–3 person-years is 1.0–4.5 PY. The midpoint (1.4 PY) and the upper end (1.85 PY) lie inside; the lower end (0.92 PY) lies just below, i.e. cheaper than the plan. **Verdict: PASS by the plan's rule (lower bound, partial scope), low confidence.** The extrapolation gives no sign that the plan is underestimated. Reasons for low confidence:
- the spike person-days rest on an assumption, not a measurement;
- the rule covers only parser rules and the lowering. It omits work the plan's 2–3 PY includes: the IDE adapter and classifier/outlining integration, the CodeDom adapter (Phase 2), the ~34 binder files that read ANTLR contexts, fragment entry points and the debugger evaluator, the differential-test tooling, byte-identical IL/PDB/diagnostic parity (Gate 3), and Phase 4. So 0.9–1.8 PY is a lower bound for the whole project, not an estimate of it;
- the spike ported the frequent, regular rules first. The remaining rules include the 32 dialect predicates, FoxPro and XBase++ — the parts risk R1 is about;
- counting partial rules as fully ported (61 of 189) would lower the rule term by about 30 %; counting them as zero (33 ported, 156 remaining) would raise it by 56 % (156/33 ÷ 142/47), giving about 1.1–2.2 PY in total — still inside 1.0–4.5 PY.

Observation outside the rule: the spike was built in about 22 agent hours. If later phases are also agent-assisted, calendar time could be much shorter than any person-day figure, but that is not evidence for the gate.

## 4. Answers to O1, O3 and R7; O2 open

- **O1 — generator.** Roslyn's `Syntax.xml` generator **can be reused** as a small fork: `src/Compiler/src/Tools/XsSyntaxGenerator/` changes **72 added / 193 removed lines** of 2,673 kept lines (3,833 in the original), counted per file with `git diff --no-index --numstat` (`FORK-NOTES.md`). About 30 lines are semantic: a green/red type-name mapping plus disabled output (visitors, rewriters, red factories). The generated code (6,571 lines) compiled for netstandard2.0 and net9.0 without warnings, on Roslyn Core's unchanged `GreenNode`/`SyntaxNode`/`SyntaxTree`. **Maintainable: yes.** Known limits: red factories, `With*`/`Update` on red nodes, visitors and rewriters are not generated yet (they need hand-written X# visitor bases), and abstract nodes with fields would need one more switch-off.
- **O3 — `XSharp.VSParser.dll`.** It **can stay as a lexer(+preprocessor)-only assembly** for the LanguageService; nothing measured forces either choice. The load cost of `XSharp.CodeAnalysis` (below) is small, so there is no load-time reason to keep a parser in VSParser, and no load-time obstacle to the code model referencing XCA. Suggested path: keep VSParser lexer-only during Phases 1–2 (it still hosts `VsParser.Parse` for the CodeDom provider until Phase 2), decide on removing it in Phase 4. Open point for Phase 1: the new tree is built from XCA's lexer while the classifier lexes with VSParser's copy, so each change would be lexed twice until the classifier reads the tree's tokens. The load test confirmed that loading XCA alone pulls in no VSParser/CodeModel types (`codeAnalysisLoadDetail.vsParserOrCodeModelLoaded = false`).
- **R7 — load cost of `XSharp.CodeAnalysis`.** `codeAnalysisLoadMs` = **114 ms** (median of 5 fresh .NET Framework 4.8 processes: 111–124 ms) for `Assembly.LoadFrom` of the netstandard2.0 XCA plus the first `XsSyntaxTree.ParseText` of a 10-line file; `Assembly.LoadFrom` alone is 19 ms. One-time per process. In VS, XCA is already loaded by ProjectPackage and the debugger, so the extra cost there is close to zero. Risk R7 is low; the version coupling is unchanged (same build).
- **O2 — FoxPro entry point: stays open.** The spike did not touch FoxPro (`foxsource`, `foxclass` and the other Fox rules).
- O4 (macro compiler) was not in Phase 0's scope.

## 5. UDC edit share and risk R3

- **`udcEditShare` = 0.066.** Of 1,000 random positions over the 1,226 CompilerTests files (seed 20261009, 522 files hit), 18 (1.8 %) lie on a line with a `UDC_KEYWORD` token (a source token the VSParser preprocessor matched with a `#command`/`#translate`, including the standard UDCs from `XSharpDefs.xh`) and 48 (4.8 %) on a preprocessor directive line (`udcEditDetail`). Multi-line UDCs count on their first line only, so the value is slightly low. CompilerTests is directive-heavy; it is an upper-end sample, not typical application code.
- **What it means for R3.** In IDE mode a UDC invocation is an opaque `UdcStatement` and does **not** force a full reparse; only edits touching a directive line do (`PreprocessorTrivia`). In the real-code gate files that was 4 of 2,000 edits (0.2 %). So **R3 is real but small**: UDCs and directives are not what limits incremental reuse — the over-broad comment trigger, entity-head changes and their coarse fallbacks, and the missing statement-level reuse are (section 2.2). The mitigation in the spec still holds: a directive edit costs a full reparse: 36–58 ms on the two 10k-line gate files (`fullReparseMsCore`/`Vo`) and 1.9–33.1 ms on the 20 largest single corpus files (`incrementalEditStats.realLargestFiles.files[].fullReparseMs`). Open for Phase 1: without the preprocessor's UDC table, IDE mode recognizes UDC invocations by a command-shape heuristic (name followed by name/keyword/literal); that can hide genuine syntax errors in IDE mode (compiler mode does not use the heuristic).

## 6. Known gaps

- **Lexer gaps: none.** `Corpus.KnownLexerGaps` (`XSharpSyntax.Tests/Corpus.cs`) is empty: all 2,357 corpus files round-trip losslessly (`ToFullString() == source`) through the token adapter and the parser, in IDE and compiler mode.
- **Unsupported Roslyn Core members** (throw `NotSupportedException`; same list as `FORK-NOTES.md`, checked against the code):
  - `XsSyntaxNode`: `ReplaceCore`, `ReplaceNodeInListCore`, `InsertNodesInListCore`, `ReplaceTokenInListCore`, `InsertTokensInListCore`, `ReplaceTriviaInListCore`, `InsertTriviaInListCore`, `RemoveNodesCore`, `NormalizeWhitespaceCore`, `IsEquivalentToCore`;
  - `XsSyntaxTree`: the four `GetDiagnostics` overloads other than the tree-level one (which returns the parse diagnostics), `GetLineMappings`, `HasHiddenRegions`, `GetChangedSpans`, `GetChanges`, `IsEquivalentTo`, `GetReference`, `WithRootAndOptions`, `WithFilePath`;
  - `XsGreenNode.GetStructure` (no structured trivia); `XsGreenToken`/`XsGreenTrivia`: `SetAnnotations`, `SetDiagnostics`, `GetStructure`, `CreateSeparator`, `CreateRed`.
- **Unsupported constructs** (IDE mode, `phase0-evidence/unsupported-constructs.json`): 49,957 diagnostics in 1,534 of 2,357 files. **Read the per-construct numbers, not the total:** unsupported entity lines are reported once per line, so DEFINE alone is 57 % of all diagnostics. The table lists the 20 largest construct keys (full sorted list in the JSON; paired keys share a row).

  | Diagnostics | Files | Construct |
  |---:|---:|---|
  | 28,620 | 215 | DEFINE |
  | 3,355 | 172 | attributes on methods |
  | 2,820 | 741 | USING |
  | 2,500 | 74 | _DLL |
  | 964 | 111 | VOSTRUCT |
  | 941 | 218 | multi-line or indexed PROPERTY |
  | 778 | 202 | `IS Foo VAR x` pattern in IF |
  | 733 | 72 | attributes on functions |
  | 516 / 477 | 52 / 29 | method signatures: `)` / identifier missing (parameter attributes, SELF extension parameters, generics, `ARRAY OF`) |
  | 437 + 437 | 430 | BEGIN NAMESPACE / END NAMESPACE |
  | 419 / 417 | 112 / 111 | expression statements: identifier / `)` missing (typed arrays, generics, multi-line codeblocks, `::`) |
  | 396 | 26 | OPERATOR |
  | 363 | 119 | GLOBAL |
  | 362 | 53 | file-wide STATIC variable |
  | 261 | 96 | unexpected `,` in expression statements |
  | 183 | 116 | attributes on classes |
  | 172 | 74 | identifier missing in LOCAL declarations |

  Statements without a dedicated node, kept as opaque `UdcStatement` without a diagnostic in IDE mode (`opaqueStatements`): `?` 4,906, CASE (SWITCH bodies) 4,184, bare END 1,636, THROW 1,239, command-shaped UDC 721, TRY 674, EXIT 544, BREAK 478, CATCH 477, SWITCH 465, NOP 366, BEGIN SEQUENCE 269.
- **Nested CLASS ends the outer class.** A CLASS inside a class always closes the outer one: one missing-END-CLASS diagnostic, and the outer END CLASS becomes a stray skipped entity. Nested types are out of the spike's scope.
- **Unsupported block statements closed by a bare END.** TRY, BEGIN SEQUENCE, SWITCH and REPEAT are opaque line by line, so their bare `END` can close an enclosing IF, DO WHILE or DO CASE early (and CASE/OTHERWISE inside a SWITCH end an enclosing DO CASE block). Entity-level resync is robust against it (tested), but the statement tree inside such methods is wrong.
- **UDC handling in IDE mode** is heuristic (section 5): `?`/`??`, unmodelled statement keywords and command-shaped lines become `UdcStatement`.
- **Incremental parser:** the over-broad `LexerStateChange` trigger; `EntityStartChanged` falls back to a full parse (top level) or a whole-class re-parse (member level) instead of re-parsing two neighbours; no statement-level reuse; one class level only, and namespaces are not containers (`BEGIN NAMESPACE` is a skipped line, so a namespace-wrapped class is still a top-level entity) (section 2.2). Two code-level items for Phase 1: `XsIncrementalParser` finds the start of a class's member list with a hard-coded slot index (`slot < 6`), which breaks silently if `ClassDeclaration` in `Syntax.xml` gains fields; and it discards the class-member fallback reason (`TryReparseClassMember(..., out _)`), so the statistics only show the whole-class outcome — recording it is a prerequisite of condition 0 in section 7.
- **Stale comment in `Syntax.xml`:** the `ClassDeclaration` summary still says "VO classes have no members and no END"; the parser actually gives a class without END CLASS the members up to the next entity that cannot be a class member and reports the missing END CLASS (`XsLanguageParser.Declarations.cs`, class_ rule). Left unchanged so the generated file stays byte-identical to the measured build; fix it with the next regeneration.
- **Roslyn `SourceText.WithChanges` bug.** A deletion that joins a CR and an LF across text segments makes `CompositeText.RemoveSplitLineBreaksAndEmptySegments` throw `ArgumentOutOfRangeException` (seen once in a 20,000-edit stress run, `ModelessDialog.prg`). It is in Roslyn's text layer, before the parser runs; the IDE integration must guard against it or build the new text differently.
- **Other recorded limits:** diagnostics are derived from tree marks only (missing token, skipped tokens, skipped entity), so non-structural errors need green-node diagnostics later; a missing token followed by skipped tokens reports two diagnostics; attributes directly before END CLASS can make a class swallow following code; error codes and positions were not compared with ANTLR (constraint 1 is a Phase 3 matter).

## 7. Recommendation

**Go to Phase 1 conditionally.**

Criterion 1 passes clearly on the same runtime, criterion 3 passes with low confidence, and criterion 2 **fails** as specified (real-code p95 36 ms against < 10 ms). The question for the decision is whether that failure is structural.

The evidence points to identified, bounded gaps rather than a limit of the approach:
- the median typing edit is 0.08–0.11 ms on every real-code run, and incremental edits without a GC have p95 0.4–1.0 ms;
- 48 % of the gate files' fallbacks (83 of 172) are false positives of a single text test: trigger text inside `//`/`///` line comments (81 `/*` in doc comments, 2 the word `Text`);
- the Core file's incremental tail is one 252K-character class that is re-parsed whole when an edit in a member's first line fails the member-level check — a missing refinement of the spike's fallback ladder, not a limit of the design;
- the design's correctness held under tens of thousands of random and chained edits.

What is **not** shown: that the fixed parser reaches p95 < 10 ms. Removing the false-positive fallbacks (condition 1) leaves about 4.5 % fallbacks **plus** the 131 whole-class re-parses of `STATIC CLASS ACE` (6.55 % of the gate edits, about 37.5 ms each), which are not fallbacks: **condition 1 alone would still clearly fail.** Passing depends mainly on condition 2 turning those edits into member-level re-parses, and their cause is only circumstantial (first-line edits, consistent with the head-kind check; the member-level reason was not recorded). On top of that, GC waits on 10k-line files add tail latency that this machine could not cleanly separate from external load. The odds of passing are therefore uncertain, not good; the follow-up must first confirm the member-level cause.

**Condition (follow-up spike, before Phase 1 starts):**
0. record the member-level fallback reason and confirm the cause of the whole-class re-parses (section 2.2, item 2);
1. replace the text test for `LexerStateChange` with a real check (block-comment and TEXT…ENDTEXT tokens only, not `/*` inside `//` comments or strings, not TEXT as an identifier);
2. when an edit changes the head of an entity or class member (`EntityStartChanged`, at either level), re-parse the previous and the edited entity/member instead of the whole file or the whole class;
3. widen the lookahead window for `LookaheadIncomplete`;
4. re-measure criterion 2 on the same `incrementalMsRealCorpus10k` edit set (same seed and files) in a full `--all` run, on a quiet machine, reporting p95, max and edits > 10 ms — once as now (`WithChangedText` only) and once with `GetParseDiagnostics` included in the timed region, since the IDE runs both per keystroke (section 2.2, timing scope).

Rough estimate: **4–8 person-days**, derived with section 3's rate: the whole incremental parser (`XsIncrementalParser.cs`, 577 lines) costs 3–6 person-days at 90–180 lines/day; the fixes change only part of it, but confirming the member-level cause comes first, and the re-measure with its analysis needs about 1–2 days on a quiet machine. Statement-level reuse inside one entity is not needed for the condition but belongs in Phase 1.

**Exit rule:** if p95 on real code stays ≥ 10 ms after these fixes, stop and pursue option C as §6 prescribes; the exception is then used up. If it passes, start Phase 1 and carry the Phase 1 items named above: GC pressure of full reparses in large files, the IDE dropping its separate token stream, and the classifier/lexer split (O3).

## 8. Verification

### 8.1 Re-run of the full measurement (Step 2)

Command (Release; `dotnet run` does not work here because `sn.exe` is not on the dotnet CLI's PATH; prerequisites and the other bench modes in `phase0-evidence/EVIDENCE.md` §2):

```
msbuild src\Compiler\src\Compiler\XSharpSyntax.Bench\XSharpSyntax.Bench.csproj -restore -p:Configuration=Release -p:Platform=AnyCPU "-p:SolutionDir=<repo>\src\"
Artifacts\bin\XSharpSyntax.Bench\Release\net9.0\XSharp.Syntax.Bench.exe --all --out Artifacts\parser-spike\results-rerun.json
```

Both result files are in `docs/superpowers/specs/phase0-evidence/` (`results.json`, `results-rerun.json`).

Re-run on 2026-10-11, 05:07–05:32 UTC, 1,500 s, same machine, same commit `c3efc17b6d`, CPU idle before the start. The ANTLR iterations (1.19–1.25 min) and the XsParser passes (9.9–10.4 s) show no external load in this run. Edits, outcomes and fallback shares are identical to run 5 (deterministic).

| Field | Run 5 (`results.json`) | Re-run (`results-rerun.json`) | Diff |
|---|---:|---:|---:|
| `fullParseMs.newParserNet48` | 2,459.3 | 2,414.5 | −1.8 % |
| `fullParseMs.lexPlusXsParser` | 10,668.5 | 10,015.1 | −6.1 % |
| ratio (criterion 1) | 4.34x | 4.15x | |
| `fullParseMs.newParserNet9Stopwatch` | 1,648.1 | 1,666.1 | +1.1 % |
| `fullParseMs.newParser` (BenchmarkDotNet) | 1,192.6 | 1,215.1 | +1.9 % |
| `fullParseMs.antlrPlusTransform` | 72,797.9 (run 2, see provenance) | 72,628.6 (measured in this run, clean) | −0.2 % |
| `incrementalMsRealCorpus10k.p50` | 0.104 | 0.094 | −9.6 % |
| `incrementalMsRealCorpus10k.p95` (criterion 2) | **36.25** | **34.33** | −5.3 % |
| `incrementalMsRealCorpus10k.max` | 381.3 | 515.4 | **+35.2 %** |
| `incrementalMsRealCorpus10k.editsOver10Ms` | 360 | 364 | +1.1 % |
| `incrementalMsRealCorpus10k.fallbackShare` | 0.086 | 0.086 | 0 |
| `fullReparseMsCore` / `fullReparseMsVo` | 58.4 / 36.3 | 49.0 / 33.2 | **−16.1 %** / −8.6 % |
| `realConcatCore` / `realConcatVo` p95 | 50.4 / 34.5 | 45.4 / 33.5 | −9.9 % / −2.9 % |
| `realLargestFiles` p95 | 30.2 | 29.9 | −1.2 % |
| `realCorpusUniform` p95 | 14.7 | 8.4 | **−43.0 %** |
| `incrementalMs10k` p50 / p95 / max | 0.030 / 0.048 / 20.8 | 0.026 / 0.036 / 17.4 | **−13 % / −25 % / −16 %** |
| `incrementalMs10kSingleClass` p95 | 0.073 | 0.068 | −6.8 % |
| `fullReparseMs10k` | 35.2 | 33.8 | −3.9 % |
| `udcEditShare` | 0.066 | 0.066 | 0 |
| `codeAnalysisLoadMs` (LoadFrom alone) | 114.3 (19.3) | 105.3 (14.7) | −7.8 % (**−23.7 %**) |
| `memoryPerKLineKB` new / xs / xs + tokens | 665.5 / 122.6 / 1,277.5 | 665.5 / 122.6 / 1,277.5 | 0 |

**Result.** The gate numbers are within ±10 %: criterion 1 (−1.8 % and −6.1 %, ratio 4.3x vs 4.2x) and criterion 2's p95 (−5.3 %), edits > 10 ms and fallback share. Several tail and small-value fields are **not** within ±10 % (bold): the real-code max (+35 %), the Core full reparse (−16 %), the whole-corpus p95 (−43 %; 49 vs 62 edits > 10 ms), the synthetic incremental figures (differences of 4–12 µs) and the bare `LoadFrom` time. As the brief requires, both runs are reported; the report's figures stay those of run 5, the controller-designated main measurement. **No verdict changes:** criterion 1 passes and criterion 2 fails in both runs. The tail fields move with GC and heap state, as the Task 6 diagnostics already showed (real 10k p95 56.2 ms in one diagnostic run vs 36.3 / 34.3 ms here).

### 8.2 Compiler unchanged (Step 3)

`RunCompilertests.cmd` was run on this branch (`c3efc17b6d`) and on the branch point `11aa84252b` (dev plus two docs commits), each with a freshly built Release compiler (`compiler.slnx`, 0 warnings, 0 errors). The branch point ran in a temporary detached git worktree, which was removed afterwards.

| | Spike `c3efc17b6d` | Branch point `11aa84252b` |
|---|---:|---:|
| "Fixed" tests (expected to succeed): total / success / **fail** | 1,029 / 991 / **38** | 1,029 / 991 / **38** |
| Compile steps with a non-zero exit code (of 1,046, incl. helpers) | 38 | 38 |
| Exit code of every compile step | identical (line-by-line diff of the two logs) | |
| "Broken" tests (expected to fail): total / fail | 120 / 120 | 120 / 120 |
| Runtime tests (387): failed | 22 | 25 |

**Compiler behaviour is unchanged by the spike** (38 vs 38 compiler-test failures, identical exit codes for all 1,046 compile steps). The binaries are not identical: `XSharp.CodeAnalysis.dll` gains about 50 unused public types in namespace `XSharp.Syntax` (the generated red nodes plus `XsSyntaxTree`, `XsSyntaxNode`, `XsSyntaxKind`, `XsParseMode`) and two `InternalsVisibleTo` entries (`XSharp.Syntax.Tests`, `XSharp.Syntax.Bench`, in `Assembly.cs`), and `src/Compiler/eng/Directory.Packages.props` gains a central `Microsoft.NET.Test.Sdk` version. `XSharpVSParser.csproj` excludes `XSharpSyntax\**`, so `XSharp.VSParser.dll` is unaffected. The runtime-test difference (22 vs 25) is not a compiler difference: the three extra failures at the branch point (C703, C901, R832) are tests that **fail to compile on both commits**; the main checkout still had their executables from an older run (2026-10-09 08:26, before the spike), which the runtime harness then executed, while the fresh worktree had none. The 38 failing tests are pre-existing on dev.

Procedure: the committed `buildcompiler.cmd` hard-codes VS 2022 Enterprise, which is not installed here, so the worktree build ran its steps by hand (`VsDevCmd.bat` of VS 2022 Professional, `dotnet restore compiler.slnx -p:Configuration=Release`, `msbuild compiler.slnx /p:Configuration=Release /t:Build /m`); the main checkout used its local `buildcompiler.cmd Release`. Logs: `docs/superpowers/specs/phase0-evidence/compilertests-spike/` and `.../compilertests-branchpoint/` hold `LogBroken.Log` in full and an extract of `LogFixed.Log` (summary block, failed-test titles, runtime-test result and the exit code of every compile step; the two exit-code lists are identical). The full logs, including the branch-point console log, are kept locally (see `EVIDENCE.md` §1). The branch-point build no longer exists, so its counts can be re-read but not re-run without a new worktree.

**Before any merge toward dev** (the spike branch is not meant to be merged as is):
- make the `XSharp.Syntax` types `internal`, or put the `XSharpSyntax\**` compile items of `XSharpCodeAnalysis.csproj` behind an opt-in property, so that the shipped `XSharp.CodeAnalysis.dll` does not grow a public API;
- revisit the central `Microsoft.NET.Test.Sdk` entry in `Directory.Packages.props`, and in the test/bench projects the `NoWarn` of NU1603/NU1608, the disabled transitive pinning (`CentralPackageTransitivePinningEnabled=false`) and the BenchmarkDotNet `VersionOverride`;
- rebuild the compiler and the `Artifacts\Shared` assemblies after returning to dev: building the spike's test or bench project overwrites `Artifacts\Shared\<Configuration>\XSharp.CodeAnalysis.dll` with a spike build;
- the generated red node names (`ClassDeclarationSyntax`, `MethodDeclarationSyntax`, …) duplicate the C# node names in `LanguageService.CodeAnalysis.XSharp.Syntax`; code that imports both namespaces gets ambiguous references, so rename or alias them before the trees meet in the same files.

## Appendix A: XSharp.g4 rules ported by the spike

Method: every rule of `src/Compiler/src/Compiler/XSharpCodeAnalysis/Parser/XSharp.g4` (189 rules; `keywordvo` is commented out and not counted) was classified against the spike parser (`XsLanguageParser*.cs`, whose code cites the .g4 lines it ports) and the corpus results. "Full" means all alternatives relevant to Core and VO are parsed; "partial" means a subset.

- **Full (33):** `eos`, `funcproctype`, `callingconvention`, `parameterList`, `parameterDeclMods`, `statementBlock`, `funcprocModifiers`, `methodtype`, `classModifiers`, `classvarModifiers`, `constructorModifiers`, `memberModifiers`, `condBlock`, `localvar`, `impliedvar`, `assignoperator`, `iif`, `argumentList`, `unnamedArgument`, `bracketedArgumentList`, `arrayRank`, `typeName`, `nativeType`, `xbaseType`, `usualTypeName`, `literalValue`, `arrayElement`, `codeblockParamList`, `codeblockExprList`, `identifier`, `identifierName`, `keywordsoft`, `varidentifier`.
- **Partial (28):** `source`, `entity`, `funcproc`, `signature`, `parameter`, `method`, `class_`, `classvars`, `classvar`, `arraysub`, `property`, `propertyAutoAccessor`, `classmember`, `constructor`, `statement`, `localdecl`, `expression`, `primary`, `aliasExpression`, `namedArgument`, `datatype`, `literalArray`, `codeblock`, `codeblockCode`, `lambdaParameterList`, `name`, `aliasedName`, `simpleName`.
- **Not ported (128):** all other rules, e.g. `namespace_`, `interface_`, `structure_`, `delegate_`, `enum_`, `event_`, `operator_`, `destructor`, `using_`, `vodefine`, `voglobal`, `vodll`, `vostruct`, `vounion`, `filewidevar`, `attributes` and the attribute rules, `typeparameters` and the generic rules, `switchBlock`, `catchBlock`, `recoverBlock`, `memvardecl`, `fielddecl`, `localfuncproc`, the initializer rules, `anonType`, the tuple and designation rules, `anonymousMethodExpression`, the LINQ rules, `script`/`macroScript`, and all `fox*` and `xpp*` rules.

## Appendix B: sources

Paths starting with `phase0-evidence/` are relative to `docs/superpowers/specs/` and are committed.

| Item | File |
|---|---|
| File list, provenance, build/test/bench commands, rulings | `phase0-evidence/EVIDENCE.md` |
| Main measurement (run 5) and methodology | `phase0-evidence/results.json` (keys `methodology`, `machine`, `fullParseMsDetail`, `incrementalEditStats`, `fallbackDiagnosis`) |
| Re-run for Step 2 | `phase0-evidence/results-rerun.json` |
| Unperturbed fallback probe run | `phase0-evidence/results-incremental.json` |
| Perturbed split run | `phase0-evidence/results-incremental-split.json` |
| Random-edit outcomes | `phase0-evidence/incremental-random-edits.json` |
| Unsupported constructs | `phase0-evidence/unsupported-constructs.json` |
| Compiler-test results (spike, branch point) | `phase0-evidence/compilertests-spike/`, `phase0-evidence/compilertests-branchpoint/` |
| Per-edit data of run 5 (local only) | `Artifacts/parser-spike/results.work/edits-*.csv`, zipped with the other work files and the full logs in `Artifacts/parser-spike/phase0-evidence-full.zip` (git-ignored; reproducible by a re-run, the edits are deterministic) |
| Generator fork, NotSupported members | `src/Compiler/src/Tools/XsSyntaxGenerator/FORK-NOTES.md` |
| Lexer gaps | `src/Compiler/src/Compiler/XSharpSyntax.Tests/Corpus.cs` (`KnownLexerGaps`) |
| Implementer reports, review ledger (local only) | `.superpowers/sdd/2026-10-09-parser-phase0-spike/` (git-ignored, not in the repository); their decisive content — run commands and the rulings behind the verdicts — is inlined in `phase0-evidence/EVIDENCE.md` |
