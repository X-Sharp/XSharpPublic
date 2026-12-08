# Native Lexer as a Selectable Compiler Engine (OI-241 First Stage): Report

| | |
|---|---|
| **Date** | 2026-11-27 |
| **Design / plan** | `2026-11-27-compiler-native-lexer-design.md` (§6 is the bar), `../plans/2026-11-27-compiler-native-lexer.md` |
| **Branch** | `feature/parser-phase1-diff` (local, not pushed); code `3d9ed2aa05` .. `336644984f` (10 commits, listed in §1), Bench mode of Task 8 `ea72366cbc`, `b0fd339ed1` and the commit of this report |
| **Evidence** | `phase1-evidence/compiler-native-lexer/evidence.json`; raw logs and scripts in the session scratchpad (not in the repo) |

## 0. Summary

- **The native lexer is a selectable engine of the compiler** (`/lexer:antlr|native|native-verify`, environment
  `XSHARP_LEXER`, MSBuild `XSharpLexer`); the default stays the old engine, and `/parser:xs` selects the native lexer unless
  `/lexer` says otherwise.
- **No difference found.** The compiler suite gives the same `LogBroken.Log` (byte-identical) and the same
  `Compiling test` / `Exit code` lines of `LogFixed.Log` in every mode; the verify runs print no `lexer: native differs` and no
  `parser: ANTLR fallback` line; `XSharp.Core` is byte-identical (DLL and PDB) for old and native lexer with both parsers; the
  whole runtime (59 outputs), base A (547) and base B (2,987) give the same diagnostics and the same IL; the broken-directive
  shapes give the same diagnostics. That the native engine really ran in the environment-variable builds is shown by stack
  samples of the compiler server taken during repeat builds started the same way (§8).
- **One unexplained, not reproduced suite failure pair** in the first native-verify run (C135, R902), see §3.
- The Syntax suite (18,815 passed), `LanguageService.Tests` (715) and gate 2 (PASS, 73,128 units) are green.
- **Speed (§7):** the native lexer is a small gain, not a large one. Ratios below are old / native (above 1 = native faster) in the
  summary; the §7 table gives native / old. The lex step alone is 1.05 times faster (repo corpus and base
  A, range 1.00 to 1.13 over 16 pairs of passes). `XSharp.Core` through the compiler server is not distinguishable from noise
  (medians suggest 6 to 7 %: 502 to 468 ms,
  424 to 399 ms with `xs`; per-round ratios cross 1), the cold `xsc` on net472 and .NET 9 shows no change beyond the noise (+1 % / +3 %), and the base A
  rebuild is dominated by the run-to-run noise of the machine (54 to 147 s for the same configuration). The large speed gain
  stays the one of `/parser:xs` (cold `Core` 3.76 to 3.06 s, .NET 9 3.94 to 1.58 s).
- **Not verified:** see §6.

## 1. Commits

| Commit | Content |
|---|---|
| `3d9ed2aa05` | Lexer mode: `/lexer:` option, resolution, MSBuild property (Task 2, compiler) |
| `943ff2d977` | `CompilerLexer` mode resolution and `ModeFor`, tests (Task 2) |
| `b489ef9831` | Native lexer adapter pieces (settings, `OffSet`, lexer flags, `LexErrors`) (Task 3) |
| `bbf36586ea` | `XSharpLexer` native mode (Task 4, compiler) |
| `3fdb60e191` | Include cache partition from the engine, `XSharpParseOptions.WithLexerMode` (Task 5, compiler) |
| `99865ad788` | Comparison tools stay on the old engine, isolation tests (Task 5) |
| `ce7ca3bd57` | Include lexer follows `ForceOldEngine` of the main lexer (Task 5 fix, compiler) |
| `5b58c6010c` | Isolation tests for the include fix (Task 5 fix) |
| `669c915a28` | `LexerVerify`, tests (Task 6) |
| `336644984f` | `XSharpLexer` verify mode; native-mode lex failure thrown again (Task 6, compiler) |

Base of the work: the merge `8b89551fcb`. All results below are from the Release build of `Compiler.slnx` at `336644984f`
(`XSharp.CodeAnalysis.dll` of 2026-11-27 11:37, `xsc.exe` on net472).

## 2. Results

Reference for "identical": the default run, or the baseline of Task 1 (the machine has no .NET 10.0.5 runtime reference
assemblies, so C956, C983, C989, C990, D001, D003, D004 fail to compile in every mode; C955 and the flaky C914 fail at run
time; the baseline's old-engine run also had the flaky C230 compile timeout, counted as a compiler problem).

| # | Check | Command (short) | Result |
|---|---|---|---|
| 1 | Compiler suite, 7 runs, 6 modes | `.\runtests.cmd` from `src\CompilerTests` (PowerShell/cmd), env per mode, `XSCompiler` stopped before each | default, `XSHARP_LEXER=native`, `XSHARP_PARSER=xs`, `xs` + `XSHARP_LEXER=antlr`, `XSHARP_PARSER=xs-verify` + `native-verify`, and `native-verify` (second run): every run Fixed 1034 total, 1027 ok, 7 fail (the compile failures C956 C983 C989 C990 D001 D003 D004, all missing .NET 10.0.5 reference assemblies), 0 compiler problems, runtime tests failed 2 (C914 flaky, C955), Broken 120/120; `LogBroken.Log` SHA-256 `436219959a6b...bf8fea` identical in all runs including the baseline; 2,105 `Compiling test` / `Exit code` lines identical to the default run; 0 `lexer: native differs`, 0 `parser: ANTLR fallback`. The first `native-verify` run is the exception (§3). |
| 2 | `XSharp.Core` `/deterministic` | `xsc @core.rsp /parser:{antlr,xs} /lexer:{antlr,native}`, same `/out` path | DLL (779,776 bytes, SHA-256 `5cfa2333...`) and PDB (904,704 bytes, `7b2eac81...`) byte-identical in all four variants |
| 3a | Whole runtime IL | `XSHARP_LEXER=native XSHARP_PARSER=antlr`, `msbuild src\Runtime.slnx -t:Rebuild -p:Configuration=Release`, `ilspycmd -il` per output; compared with the same build and the old lexer | 59 outputs, 59 IL files equal, the 23 distinct diagnostics equal (including the 2 errors that every run has: MSB3644, XS1061) |
| 3b | Base A IL | same, the base A solution, Rebuild Release x86; compared with the baseline IL of the same folder (old lexer) | 547 outputs, diagnostics equal (1), 547 IL files equal |
| 3c | Base B IL | same, the base B solution | 2,987 outputs, diagnostics equal (0), 2,987 IL files equal (the copies of one GUI assembly too; the OI-287 constant did not vary in this run). Build 1,212 s, IL dump about 110 minutes, run in the background, no part skipped |
| 4 | Broken directives | `xsc <shape>.prg /dialect:Core /target:library`, 13 files, 7 environments | diagnostics and exit codes byte-identical for default, `/lexer:native`, `native-verify`, `/lexer:antlr`, `XSHARP_PARSER=xs`, `xs` + `antlr`; `xs-verify` + `native-verify` equals `xs-verify` + `antlr` (§4) |
| 5a | Syntax suite | `dotnet vstest XSharp.Syntax.Tests.dll` (Debug), after the Task 6 build | 18,815 passed, 0 failed, 1 skipped (`BrokenLine_IncludePathInvalid_OnlyLineDropped`, .NET Framework only), 7 m 59 s (baseline 17,633; Tasks 2 to 6 added the tests) |
| 5b | `LanguageService.Tests` | `dotnet vstest XSharp.LanguageService.Tests.dll` (net48), after building `LanguageService2022.csproj` | 715 passed, 0 failed |
| 5c | Gate 2 | `XSharp.Syntax.Bench.exe --bridge-trees corpus --out ... --gate` (Release) | units 73,128, different 0, not bridged 0, crashes 0, not compared 30 (the baseline's 30), PASS |

The runtime IL of the older baseline (`baseline` of the XNode-facts work, built from another worktree path) differs from both
new runs in 29 of 59 files, only by the hash in the generated class name `Functions$DT_<hash>$` (a hash of the source path,
OI-298) and by data addresses behind it; that is why the same-folder old-lexer build is the reference for the runtime.
Base A and base B are built from the same folders as their baseline, so the baseline is the reference there.

`XSharpVSParser.csproj` (old engine only, `#if !VSPARSER` around every native-engine reference) and `XSharpEvaluator` build:
rebuilt after the final-review fixes, `XSharp.VSParser.dll` and `XSharp.Evaluator.dll` (Debug) of 2026-11-27 17:56.

## 3. The first native-verify suite run

The first run in `XSHARP_LEXER=native-verify` had two compile steps that failed without any difference line: **C135 exit
code -1 with no compiler output** and **R902 `Timed out!`** (Fixed: 1025 ok, 2 compiler problems; the failure list has C135
and R902 in addition to the seven compile failures of every run). It is the only run of seven with a deviation. The three
runs with `native-verify` took 15.4, 12.1 and 14.2 minutes against 3.3 to 3.7 for the four other modes (durations in
`evidence.json`, `compilerSuite.durationsSeconds`), but that is not a cost of the verify mode: a single suite compile through
the server costs the same in every mode (C135: median 178 ms default, 177 native, 176 `native-verify`; a file with the
555 KB `VOWin32APILibrary.vh` include: 443 to 515 ms default, 457 to 785 native, 497 to 779 `native-verify`, warm), and the
default mode alone took 11.4 minutes in the final-review rerun (§8) with unchanged results. The suite duration follows the
machine's state (the machine was slow at that time: the trivial standalone compiles of the same files took 4 to 25 s), so a
20 s per-compile timeout under load is plausible. Evidence against a lexer difference: no `lexer: native differs`
line (verify mode prints one per differing file, and it never throws), the second full `native-verify` run and the combined
`xs-verify` + `native-verify` run both gave exactly the default run's result lines, and C135 / R902 compile in
`native-verify` standalone (6 runs; R902 needs the suite's dialect options, so the standalone R902 compile was run without
them and only shows that it does not hang). I did not find the cause of the first run; I record it as a flaky timeout, not as
verified. If it shows up again in the CI, look at `xsc` exit code -1 (a crash of the compiler process or of the server) first.

## 4. Broken directives (step 4)

No compiler test case covers bare `#line`, `#line n "file"` or the `#pragma warnings (` shapes. A case could not pin them:
the suite classifies a case as compiling (Fixed, no errors) or failing (Broken group, any error); it cannot compare a
diagnostic text, and the compiler gives `XS9999` for these shapes (OI-252), so a Fixed case does not exist for them and a
Broken case would pass for any error. So the scripted run of the ruling was used.

Shapes (all as a file of a function `Start`): bare `#line`; `#line // c`; `#line 5 "x.prg"`; `#pragma warnings ( pop`;
`#pragma warnings(123,off`; `#pragma warning ( 123 , off`; `#pragma options ( pop`; the first three in a file with a
`#command`; a bare `#line` in an `#include`d file; the shapes inside an inactive `#ifdef NOPE` block; and a valid
`#line 7` plus `#pragma warnings(165, off)`.

Today's behaviour, unchanged in every environment: `XS9999` at (1,1) with an index-out-of-range stack from
`doLineDirective` or `doPragmaDirective` (also for the lines in an inactive block), exit 1; `#line n "file"` (also with
`#command`) and the valid shapes compile, exit 0. The output (text, stack and exit code) is byte-identical for the old
and the native lexer under the old parser and under `XSHARP_PARSER=xs`. With `xs-verify` the bridge adds one `parser: ANTLR
fallback: token stream: the stream has no EOF token` line for each of the ten shapes the preprocessor throws on, identically
with `XSHARP_LEXER=antlr` and `native`: that line is the bridge's own and independent of the lexer. (Zero fallback lines is
true for the suite, not for files that make the preprocessor throw.)

## 5. Deferred items

New open items (`open-items.md`): OI-300 (the IDE producer's EOF column after an unclosed comment), OI-301 (`LexInclude`
reports `ERR_OpenEndedComment` for a queued comment), OI-302 (cached include tokens keep their lexer and char stream alive).
OI-251 got item (e) and OI-241 a dated note. The minors of the review rounds that the ledger marks "fix in the final wave"
are fixed there (§8): verify-mode `WriteLine` outside the `try`, `LexerVerifyTests` counter and the env-mutating
`CompilerLexerModeTests` in non-parallel collections, `Reset()` before EOF in verify mode, the redundant inner
`#if !VSPARSER`, and a comment on the deliberate `EndsWith` without `Ordinal`. Not changed: no `Xsc` `/lexer` test, mutable
`XsAntlrInput` setters, one allocation per differing file, and the verify-mode writer's thread safety (one `WriteLine` per
differing file on the options' `ConsoleOutput`, the same unsynchronised pattern as the parser bridge's fallback line in
`XSharpLanguageParser.cs`).

## 6. What was not verified

- **Only the net472 `xsc.exe`** was used; no .NET Core `xsc` / build server run, and no `XSCompiler` server on .NET Core.
- **The compiler does not count which engine ran.** The positive proof for the environment-variable runs is the stack
  sampling of §8 (repeat builds of the runtime and base A, not the IL runs themselves); an unknown value falls back to the old
  engine by design, so a typo in a script would not show as an error.
- **The MSBuild property `XSharpLexer` needs the repository's build task.** With the installed X# MSBuild folder the property
  is ignored silently (no `/lexer` switch, old engine; §8); with `XSharpMsBuildDir` pointing at the Release `XSharp.Build`
  output it becomes `/lexer:native` and the native engine runs. No IL run used the property.
- **The base A and base B comparison is against the earlier old-lexer IL** (same folders, older compiler build), not against
  an old-lexer rebuild at `336644984f`; the runtime was compared against such a rebuild. Equal IL for 3,534 outputs makes a
  drift between the two builds unlikely but they are not the same measurement.
- **No xs-parser (`/parser:xs`) IL run of the runtime and the bases** with the native lexer; `/parser:xs` was covered by the
  suite and `XSharp.Core` only.
- The first native-verify suite run's C135 / R902 deviation (§3) is not explained.
- The Syntax suite and `LanguageService.Tests` ran on Debug builds, gate 2 on Release; the suite and the IL runs on the
  Release compiler. No VS Exp / IDE check (the IDE path is not changed by this stage except the producer overloads of OI-300 to OI-302).
- Allocations of the lex step were not measured (§7). Base B was not rebuilt for timing (§7).

## 7. Timings (Task 8)

Design §7. All measurements: Release build of `Compiler.slnx` (`XSharp.CodeAnalysis.dll` of 2026-11-27 11:37, no compiler change
since), the Bench from commit `b0fd339ed1`. Machine conditions: the developer machine with its usual programs open (browser,
Teams, Visual Studio, terminal), nothing else of mine running during a measurement; every measured process pinned to the P-cores
(mask FFFF): the Bench through `--affinity FFFF` (its guard repinned 0 times), `xsc` / `dotnet xsc.dll` through
`ProcessorAffinity` right after the start, the base A build through the affinity of its `cmd` parent (MSBuild, its nodes and the
compiler server inherit it), the compiler server pinned after its first call. Priority High for `xsc`. The EcoQoS opt-out is done
by the Bench's `ProcessQos` only; the processes started by the scripts were not opted out explicitly. Each mode (parser x lexer)
runs in its own process; the four combinations alternate within a round, the order reverses every other round; the compiler
server and MSBuild processes are stopped before every run. The ratio is native / old (below 1 = native faster) unless it says
otherwise; the ranges are the per-round ratios, medians are of the rounds. Raw numbers are in `evidence.json` (`timings`);
the scripts and logs are in the session scratchpad.

| Measurement | antlr / old | antlr / native | xs / old | xs / native | native / old (antlr, xs) | per-round range |
|---|---:|---:|---:|---:|---|---|
| Lex step, repo corpus (2,362 files), Bench, ms | 632 | 601 | | | 0.95 | 0.88 to 1.00 (16 pairs) |
| Lex step, base A (4,221 files), Bench, ms | 1,202 | 1,137 | | | 0.95 | 0.91 to 1.01 (16 pairs) |
| `XSharp.Core`, cold `xsc` net472, ms (6 rounds) | 3,758 | 3,791 | 3,062 | 3,088 | 1.009, 1.008 | 0.96 to 1.06, 0.98 to 1.04 |
| `XSharp.Core`, compiler server, ms (6 rounds, median of 3 calls after 2 warm-up calls; not distinguishable from noise) | 502 | 468 | 425 | 399 | 0.93, 0.94 | 0.86 to 1.66, 0.62 to 1.32 |
| `XSharp.Core`, `xsc` on .NET 9, ms (6 rounds) | 3,941 | 4,054 | 1,576 | 1,613 | 1.029, 1.024 | 0.99 to 1.07, 0.99 to 1.05 |
| Base A rebuild, 31 compiles, s, best of 6 (median) | 58.6 (72.2) | 59.8 (76.8) | 53.9 (61.6) | 49.3 (69.3) | not measurable | per round 0.42 to 1.36 |

Readings:

- **The lex step is about 5 % faster with the native engine** (`XSharpLexer.Create(...).GetTokenStream()`, one thread, 8 passes
  in pairs over 4 processes; JSON `ratio` 1.05, range 1.00 to 1.13 per pair). The first version of the Bench mode alternated the
  engine order from pass to pass and took the median of an odd number of passes; that showed ratios between 0.85 and 1.34,
  because the engine that goes first on a text lexes it cold and the second one warm. The Bench mode now measures passes in pairs
  (one per order) and takes the mean of a pair; those numbers are the ones above, the first ones are not used.
- **`XSharp.Core` cold: no measurable change.** The lex step of its 71 files is a few percent of a 3 to 4 s compile that is
  dominated by JIT and start-up; a 5 % gain of a share that small is below the noise (spread of one configuration about 5 %).
  On .NET 9 the native engine is 2 to 3 % slower in the medians, within the spread too (per-round 0.99 to 1.07).
- **Compiler server (warm): not distinguishable from noise (medians suggest 6 to 7 %: 502 to 468 ms, 425 to 399 ms)**; the per-round ratios range from
  0.62 to 1.66 and cross 1 (single slow calls of 0.5 to 0.8 s); a reading, not a proof.
- **`/parser:xs` is the big one, as before:** cold net472 3,758 to 3,062 ms (-18 %), .NET 9 3,941 to 1,576 ms (-60 %), server
  502 to 425 ms; with the native lexer on top 3,088 ms, 1,613 ms, 399 ms.
- **Base A rebuild: the noise is larger than any lexer effect.** Same configuration: 58.6 to 96.8 s (`antlr` / old, six runs),
  53.9 to 147.5 s (`xs` / old). Six rounds (two batches of three) on a machine that was not quiet (the cause of the slow runs was
  not investigated). Best of six: 58.6, 59.8, 53.9, 49.3 s; medians 72.2, 76.8, 61.6,
  69.3 s. All 24 builds exited 0 with 0 error lines. Read as: `xs` tends to be faster than `antlr` (best 53.9 / 49.3 against 58.6 / 59.8
  s; not significant given the 54 to 147 s spread), and the native lexer is not distinguishable from the old one at this noise level. The earlier base A figures (84.5 s to 54.9 s,
  best of three) were measured under other conditions.
- **Verify mode costs nothing measurable cold:** `XSharp.Core` cold, `antlr` parser, 6 rounds: old 4,088 ms, native 4,031 ms,
  `native-verify` 4,054 ms (the machine was slower during this run than in the main series: 4.0 s for the old lexer against 3.76 s).
  Verify lexes twice and compares; the second lex of a 71-file project is small compared with the compile. The same holds
  warm through the server (§3). The longer suite runs in verify mode (§3) are the machine's state, not this cost.

Not measured: base B rebuild (optional; the Task 7 base B build took 1,212 s and its IL dump about 110 minutes; skipped); allocations of the lex step (the Bench mode measures time
only); an end-to-end gain on a quiet machine for the base A rebuild (more rounds would be needed to see a few percent in a noise
of +/- 25 %).

## 8. Final review fixes

**Proof that the native engine ran in the environment-variable builds.** The IL runs of §2 (3a to 3c) set `XSHARP_LEXER=native`
for MSBuild, which hands it to the compiler server it starts; nothing in the output says which engine lexed. `dotnet-trace`
does not attach to the net472 server and ETW sampling needs elevation, so the proof is a sampling of managed stacks: a small
ClrMD 3.1 tool (session scratchpad, not in the repo) attaches every 100 ms to every `XSCompiler` / `xsc` process, walks the
managed stack of each thread, and counts the stacks with `XsNativeLexer.Lex`, `XsAntlrTokens.Produce` or the old engine's
`XSharpLexer.nextOldToken`; at the end it reads which of these methods were JIT compiled (a method is compiled at its first
call) and counts the live `XsNativeLexer` objects. The builds were started like the Task 7 runs (`XSHARPDEV` = the Release
net472 `xsc` of 11:37, `XSHARP_PARSER=antlr`, compiler server and MSBuild stopped first, `msbuild -t:Rebuild
-p:Configuration=Release -restore -m`), with the same compiler binaries as the IL runs:

| Build | Lexer setting | Servers | Stacks with `Produce` / `XsNativeLexer.Lex` / `nextOldToken` | JIT compiled | Live `XsNativeLexer` |
|---|---|---:|---|---|---:|
| `XSharp.Core` (control) | none | 1 | 0 / 0 / 0 | `nextOldToken` only | 0 |
| Runtime (`Runtime.slnx`, Any CPU) | `XSHARP_LEXER=native` | 2 | 23 / 22 / 0 | `Produce`, `lexNative`, `XsNativeLexer.Lex` in both; `nextOldToken` in neither | 61 |
| Base A (x86) | `XSHARP_LEXER=native` | 2 | 3 / 1 / 0 | `Produce`, `lexNative`, `XsNativeLexer.Lex` in both; `nextOldToken` in neither | 46 |
| `XSharp.Core` | `-p:XSharpLexer=native`, installed X# MSBuild folder | 1 | 0 / 0 / 0 | `nextOldToken` only | 0 |
| `XSharp.Core` | `-p:XSharpLexer=native`, `XSharpMsBuildDir` = Release `XSharp.Build` | 1 | 0 / 0 / 0 | `Produce`, `lexNative`, `XsNativeLexer.Lex`; not `nextOldToken` | 22 |

So in the environment-variable builds every compile in the servers lexed with the native engine (the old engine's token loop
was never even compiled), and the control shows the opposite. The runtime build ended with the same two errors as in Task 7
(MSB3644, XS1061); base A built with 0 errors. The `xsc` processes are the clients that hand the compile to the server (no
lexer frames, nothing compiled). The MSBuild property only works with the repository's build task (§6).

**Code changes** (`7417641914` compiler code, OI-251 (e); `6f0fa0dce5` tests and the `XsAntlrTokens` comment):

- Include engine, one source of truth (`XSharpPreprocessor.XSharpLexerServices`): the services take the engine of the main
  lexer once, at the first read of the partition (the preprocessor's constructor), and both the include cache partition and
  the include lexer follow it: old engine → `ForceOldEngine`, native / verify → the options `WithLexerMode("native" |
  "native-verify")`. A preprocessor built before its lexer is filled, or with options that name another lexer mode than the
  lexer's engine, therefore never caches native include tokens under the plain key. `XSharp.VSParser` keeps the earlier code.
- Verify mode: counting and writing the difference line are inside a `try` (a throwing writer no longer escapes
  `NextToken`); `Reset()` before the comparison clears the collected tokens.
- `XSharpCommandLineParser`: the redundant inner `#if !VSPARSER` is gone.
- `XsAntlrTokens`: comment on the deliberate culture-sensitive `EndsWith("*/")` (the old engine's call).
- Tests: `LexerEngineIsolationTests` (preprocessor before fill; options differing from the engine in four combinations),
  `LexerVerifyTests` (throwing writer; reset before EOF), and non-parallel collections for `LexerVerifyTests` and
  `CompilerLexerModeTests`.

**Checks after the fixes:** the focused tests (123) pass, the Syntax suite 18,823 passed, 0 failed, 1 skipped (4 m 22 s); the compiler suite in default mode (Release
compiler of 17:34) gives a byte-identical `LogBroken.Log` (SHA-256 `436219959a6b...`) and the same 2,104 `Compiling test` /
`Exit code` lines of the compile steps as the Task 7 default run; the only differing line is the runtime tests' exit code
(1 instead of 2: the flaky C914 passed). Duration 682 s (Task 7 default: 223 s), on a busy machine.
