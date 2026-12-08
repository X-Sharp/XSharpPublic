# Phase 1: Native Lexer Path, Where It Was Slower than ANTLR (OI-255) — Report

| | |
|---|---|
| **Item** | OI-255 (`../open-items.md`); new follow-ups OI-260 to OI-265 |
| **Base** | `feature/parser-phase1-diff` at `afa0dc6521` (the state of `2026-11-15-parser-phase1-no-antlr-lexer-report.md`) |
| **Evidence** | `phase1-evidence/native-lexer-perf/oi255.json` (counts and times only) |
| **Status** | 2026-11-17. The causes are found and measured. The UDC-file slowdown is gone (native is now 3 to 7% faster than ANTLR on the same measure). The cold rule-set build is still slower with the switch on (+29%, was +35%): the difference is JIT time and include lexing that the switch-off path pays outside the timer, not extra work in the build. OI-255 stays **open** for that figure |

External VO code bases are named "base A" and "base B" throughout; no code, names or paths of them are in this report.
"On" is the native-lexer switch on, "off" is today's ANTLR lexer.

## 1. Summary

- **The cold rule-set build (+36%) is an attribution effect, not slower code.** In a warm process the builds are equal: 875
  file layers 82 to 92 ms with either lexer, a header layer 3.0 to 3.4 ms (native at most 0.3 ms above ANTLR). In a cold
  process the on-run spends
  29 ms more of the build in the JIT compiler (37 against 8.5 ms) and lexes 56 include files inside the build (24 ms); the
  off-run compiled the preprocessor and lexed the same include files earlier, in the file's own lex, outside the timer. The
  two parts add up to the whole difference (53 of 54 ms).
- **The honest cold figure is the first file.** The first file of a cold process takes 185 ms on against 163 ms off (+13%,
  new measure `firstFileMs`): the on-run compiles the native lexer and the preprocessor, the off-run only what the ANTLR
  path needs. The whole run over the repo corpus (two parses of 2,356 files) takes 8.1 s on against 14.9 s off.
- **UDC files were not slower in steady state.** With warm rule sets the 59 `native:pp` files of the repo lex 15 to 22%
  faster natively and parse about equally (new split `preprocessorRoute` of `--lex-measure`). The reported +3 to +7.5% comes
  from `--udc-match-time`, which empties the rule sets before every pass: a quarter of a pass is rule-set building, equal for
  both lexers, and the rest lost the native lexer's advantage to the cost of producing `XSharpToken`s, which was as high as
  lexing with ANTLR. In this session the measure showed 0 to 2% at the base, not 3 to 7.5%.
- **What was optimized:** the `XSharpToken` producer (`XsAntlrTokens.Produce`), which every native preprocessor input goes
  through (UDC files, include files, rule-set sources, the rule match of a statement). It no longer copies the source into
  a character array, no longer reads its own tokens into a second list, and builds the trivia arrays without a list.
  UDC-file parse on against off: 1.00 → 0.95 (full options), 1.02 → 0.98 (walker options).
- **"+10% against OI-145" is session drift.** The ANTLR side of the same run varies by more than that inside this session;
  the on/off ratio of the repo corpus is 0.37 to 0.39 before and after, the OI-145 / stage 1 value.
- **The profiles show larger costs that do not depend on the lexer** (file-system probes, one file layer per file with
  directives, three lexes of the standard header at a cold start). They are filed as OI-260 to OI-263.
- Parity 0 on every corpus, `antlrlex` 0 at every site, language-service suite green. **The Syntax suite is not reliably
  green:** four of eight full runs had failures, three of them from a test-order dependence on the casing of an include file
  name (OI-265); it is not known whether this work makes that more frequent (§6).

## 2. How it was measured

All runs pinned to the P-cores (`--affinity FFFF`; the cold runs set the affinity of the started process), on a workstation
with other programs open. Two bench builds were run alternately: "before" is the build of `afa0dc6521`, "after" the build of
this work. Times of one build against the other differ by up to ±8% from run to run even for code that did not change (the
ANTLR side of the same corpus), so the tables give the on/off ratio inside one process next to the absolute times; the ratio
is the stable figure.

New and extended bench modes (all write counts and times only):

| Mode | What it gives |
|---|---|
| `--skim-check corpus` (extended) | `udcHeaderBuildMs` / `udcHeaderLayersBuilt` (the header layers' part of `udcBuildMs`), `udcBuildJitMs` (JIT time of the building thread inside the builds, `JitInfo.GetCompilationTime`), `nativeIncludeLexes` / `nativeIncludeLexMs` (include files lexed by the native services), `firstFileMs`, `checkMs` |
| `--udc-build-time corpus` (new) | The rule-set builds in a warm process, uncached, both lexers alternating: header layers with a warm and with an emptied include cache, and the file layer of every file with directives. `--only native\|antlr` for a profiler |
| `--lex-measure` (extended) | `preprocessorRoute`: lex and parse times of the files on route `native:pp` alone (rule sets warm) |
| `--udc-match-time` (extended) | `--only native\|antlr` for a profiler |

Profiles: `dotnet-trace` (sample profiler) on `--udc-build-time --only …` and `--udc-match-time --only …`, 40 to 60 passes,
read as inclusive time per call path. Its figures for allocating frames (list growth, array copies) are too high to be their
own work; they probably hold allocation and GC time. The profiles were used to find candidates; the decisions rest on the
counters and the A/B runs.

## 3. Causes

### 3.1 Cold rule-set build (`udcBuildMs` of `--skim-check corpus`, cold process)

Median of 5 alternating runs, after this work (the split fields do not exist in the "before" build):

| | off | on | on − off |
|---|---:|---:|---:|
| `udcBuildMs` (2 header layers, 875 file layers) | 184.3 | 238.2 | +53.9 |
| of it: header layers | 18.7 | 46.5 | +27.8 |
| of it: JIT on the building thread | 8.5 | 37.4 | +28.9 |
| include files lexed by the native services | 0 | 56 files, 24.3 ms | +24.3 |
| first file (two parses, everything cold) | 162.9 | 184.6 | +21.7 |
| all 2,356 files (two parses each) | 14,894 | 8,106 | −6,788 |

- **JIT (+29 ms).** With the switch off every file runs the preprocessor in its own lex, so the preprocessor and the ANTLR
  lexer are compiled before the first rule-set build starts. With the switch on a plain file never runs the preprocessor (the
  header cache and the conditionals pass work on the native arrays), so the first header layer compiles the preprocessor, the
  `XSharpToken` producer and the lexer services inside the timer.
- **Include lexing (+24 ms).** Off: the file's lex has put every include file into the preprocessor's include cache (keyed by
  file name) before the rule-set build asks for it; the build lexes nothing. On: the file's lex reads its includes from the
  native arrays (`XsNativeIncludes`), so the rule-set build is the first preprocessor run that needs them as `XSharpToken`s and
  lexes them (`LexInclude`), once per include cache partition (dialect and lexer options). Today's cache shares one lex across
  all dialects, which is the known wrong sharing of OI-251; the native partition is correct and costs a lex per partition.
- **The rest is equal.** `--udc-build-time`, warm process, median of 15 passes, three runs each (ms, ANTLR / native):

  | | before the producer change | after |
  |---|---|---|
  | 875 file layers | 89.5 to 91.5 / 88.4 to 91.8 | 82.1 to 86.1 / 82.9 to 86.5 |
  | 10 header layers, include cache warm | 32.2 to 34.0 / 32.7 to 34.5 | 29.6 to 31.1 / 32.7 to 33.1 |
  | 10 header layers, include cache emptied | 34.8 to 37.1 / 57.6 to 59.1 | 33.0 to 35.3 / 49.2 to 51.8 |

  The last row is the per-partition lex again (the ten header layers of the corpus' option sets need the standard header in
  several partitions; ANTLR lexes it once for all); the producer change took 12% off it. A header layer with a warm include
  cache is 1 to 3% (before) and 6 to 10% (after, 0.2 to 0.3 ms per layer) slower natively; the "before" runs are from an
  earlier hour of the session, the native figure is the same in both.

So nothing in the build is slower per unit of work with the native lexer. What the on-run does more of at a cold start is
listed in OI-261 (by code reading, the standard header is lexed natively three times, by three consumers).

### 3.2 UDC files (`native:pp`)

Two different measures were mixed in the earlier figures:

- **Steady state** (`--lex-measure corpus`, `preprocessorRoute`, 59 files, rule sets and match cache warm; before this
  work's producer change): lex 65.8 to 72.7 ms native against 85.9 to 86.4 ANTLR, whole parse 127.0 to 127.9 against 131.1 to
  133.5. Native was already faster.
- **`--udc-match-time`** empties the rule sets and the match cache before every pass. A pass over the 58 UDC files then
  rebuilds its header layers and 58 file layers and runs the matcher 273 times; the builds are a quarter of the pass (profile:
  `XsUdcOracle.Resolve` 26 to 27% of the time with either lexer). On this measure native was 0 to 2% slower at the base
  (7 paired runs: 0.98 to 1.02 full options, 1.00 to 1.04 walker options; the earlier report's +3 to +7.5% was not reached
  in this session).

Where the native side lost its lexing advantage (profile of `--udc-match-time`, inclusive time below `XsLex.File`):

| | native | ANTLR |
|---|---:|---:|
| lexing | native lexer 2% | `XSharpLexer` 8% (most of it the trivia arrays) |
| `XsAntlrTokens.Produce` | 6% (two thirds of it the trivia arrays) | n/a |
| preprocessor run (`MarkInactiveTokens`) | 13% | 12% |
| conversion to green tokens | 3.3% | 2.5% |

Producing `XSharpToken`s cost as much as lexing them with ANTLR. `Produce` copied the whole source into a character array
(`AntlrInputStream`), filled a list, then let the token stream read that list token by token into a second list, and made
each token's trivia through a `List` and `ToImmutableArray` (an enumeration through interfaces per token).

### 3.3 Repo native parse "+10% against OI-145"

Not reproduced as a regression. In this session the ANTLR side of the same run varies between 2,350 and 2,750 ms (the
earlier report: 2,356), and the two bench builds differ by up to 8% on unchanged code. The ratio is 0.374 to 0.394
at the base and 0.381 to 0.391 after this work; OI-145 stage 2 and stage 1 of the last work had 0.37. Base B was not
re-measured against OI-145 (the tree changed).

One real cost was found on the way: the file-layer table holds 512 entries and is emptied when full, and each file with
directives has its own layer (the key holds the path). A run over more than 512 such files (repo corpus 875, base A 1,134)
therefore builds file layers again in every pass: 82 to 92 ms for all 875 of the repo corpus, up to 9% of the native
whole-corpus parse (how many a pass really rebuilds was not counted). It does not depend on the lexer (OI-262).

Follow-up 2026-11-18 (OI-262, `oi262.json`): a file whose directives cannot change the rules or the defines (`#region`,
the conditionals, `#pragma`, `#nullable`) now gets the header layer. File layers built in a `--skim-check` run: repo 875 →
224, base A 1,134 → 12, base B 7,718 → 3; `udcBuildMs` repo on 272 → 148 ms, base B on 621 → 17 ms; claimed UDC statements
unchanged. The rest (equal directive texts in two files) is OI-270.

Follow-up 2026-11-18 (OI-263, `oi263.json`): the first open of a file in a fresh VS 2022 Exp instance (Debug, base A, 3
alternating rounds) is faster with the switch on: reparse 34 / 42 ms and 42 / 51 ms, total 151 / 160 ms and 163 / 170 ms (a
file without directives and one with a file layer). The cold-process cost of §3.1 does not show in VS; OI-255 is closed.

### 3.4 Costs that do not depend on the lexer

Seen in both profiles with nearly the same share; not changed here (most of it is compiler code, which this work does not touch):

- File-system probes are 21 to 22% of a UDC-file pass with cold rule sets and a third of a header-layer build
  (`File.Exists`, `FileInfo`): `PPIncludeFile.Get` and its `Clone` each stat the file, every preprocessor constructor calls
  `File.Exists` and walks the whole include cache (`ClearOldIncludes`), `XsUdcRuleSets.IncludesOf` and `ResolveInclude` stat
  again (OI-260).
- `initStdDefines` in the preprocessor constructor is 9% of a UDC-file pass (the standard header through the conditionals-only
  cache, once per file).

Follow-up 2026-11-18 (OI-260, `oi260.json`): the file queries were attributed by caller and the cheap part removed (the
include cache's double queries, `ClearOldIncludes` on every constructor, a dead query in `ResolveInclude`, the queries of
`IncludesOf`): file layers −25%, warm header layers −13 to −17%, whole parse of the UDC files −4%. The rest is in OI-266 to
OI-268.

## 4. Changes

| Commit | Content |
|---|---|
| `5f49924a73` `[Syntax] OI-255: counters and bench modes for the rule-set builds` | `XsUdcRuleSets`: header-layer count and time, JIT time inside the builds; `XsNativeLexerServices`: time in `LexInclude`; bench: the fields and modes of §2 |
| `99b7ac6754` `[Syntax] OI-255: cheaper XSharpToken production` | `XsAntlrTokens.Produce`: `XsStringCharStream` over the source string in place of `AntlrInputStream` (no copy of the text); the token stream adopts the produced list (`XsTrackedTokenStream.Adopt`, tokens get their `TokenIndex` while they are created) in place of `Fill`; the token source answers the constructor's position query without the list while building; trivia arrays from a reused buffer (`ImmutableArray.Create`). Tests: the stream's state against a filled lexer stream, the character stream against `AntlrInputStream`, trivia of one and several tokens |
| `4018ad1894`, `f28d77b9f5` `[Syntax] OI-258: NativeWalk_AntlrlexZero …` | The test failed once in a full run of this work: `ClearIncludeCache` leaves `PPIncludeFile.cache`, so its last assertion depended on whether an earlier test had lexed the fixtures' includes within a minute. The first fix (`4018ad1894`) emptied that cache, which was wrong: a cache entry keeps the file name of the first `#include` that found it (the keys ignore case), so an entry that is created again by another includer changes the token source names that the parity tests compare. The second commit takes the emptying out again and lets the assertion accept includes that an earlier test of the run lexed natively. The name dependence itself is not from this work and still fails full runs now and then (§6, OI-265) |
| the docs commit of this report | this report, `oi255.json`, `open-items.md` |

No compiler file is touched (`XSharpPreprocessor.cs`, `XSharpLexerCode.cs` unchanged), so the compiler check was not run.

Tried and dropped: a plain array for `XSharpToken.Trivia` (saves the box of the immutable array). It is not the lexer's list
type and showed no gain.

## 5. Before / after

Before = build of `afa0dc6521`, after = this work; alternating processes, same pinning.

| Measure | off (after build) | on before | on after | on/off before | on/off after |
|---|---:|---:|---:|---:|---:|
| Cold rule-set build, `udcBuildMs`, median of 5 | 184.3 (before build: 182.4) | 246.5 | 238.2 | 1.35 | 1.29 |
| First file, cold, median of 5 | 162.9 | n/a | 184.6 | n/a | 1.13 |
| UDC files, whole parse, full options (58 files, median of 15, 7 paired runs) | 216.3 to 231.1 | 214.5 to 221.5 (median 218.2) | 207.1 to 219.4 (median 212.0) | 0.98 to 1.02 (median 1.006) | 0.93 to 0.97 (median 0.953) |
| UDC files, whole parse, walker options | 137.1 to 145.3 | 142.0 to 150.0 (median 143.0) | 134.2 to 142.2 (median 137.7) | 1.00 to 1.04 (median 1.015) | 0.95 to 0.99 (median 0.978) |
| UDC matcher total (273 runs) | 22.4 to 25.0 | 23.0 to 25.0 (median 24.6) | 24.9 to 28.6 (median 26.0) | 1.00 to 1.05 | 1.07 to 1.15 |
| Repo corpus, whole parse (2,356 files, median of 5, 3 paired runs) | 2,348 to 2,420 | 988 to 1,019 | 918 to 925 | 0.374 to 0.394 | 0.381 to 0.391 |
| Repo corpus, allocation of the native parse | n/a | 377.9 MB | 372.3 MB | | |
| Base A, src only, NoStdDef (4,242 files, 2 paired runs) | 3,470 to 3,702 | 1,601 to 1,626 | 1,504 to 1,554 | 0.461 to 0.468 | 0.420 to 0.433 |
| Base B, NoStdDef (46,833 files, 1 paired run; off in the before build: 32,946) | 29,731 | 14,638 | 13,946 | 0.444 | 0.469 |

The `native:pp` files in steady state (`--lex-measure corpus`, `preprocessorRoute`, 59 files, rule sets warm; ms, native /
ANTLR; "before" is the base code with only the new counter, two runs; "after" three runs):

| | before | after |
|---|---|---|
| lex (`XsLex.File`) | 65.8 to 72.7 / 85.9 to 86.4 (0.76 to 0.85) | 84.1 to 89.4 / 100.6 to 112.4 (0.78 to 0.85) |
| whole parse | 127.0 to 127.9 / 131.1 to 133.5 (0.96 to 0.97) | 118.6 to 135.9 / 122.2 to 133.2 (0.89 to 1.07) |

The two columns come from different process runs (the machine was slower in the later ones, on both sides); the ratio shows
no change on this measure. Its lex figure is dominated by the preprocessor run, which both lexers share.

Reading the tables:

- The UDC-file slowdown is gone on the measure that showed it: native is 3 to 7% (full) and 1 to 5% (walker) faster than
  ANTLR; in absolute terms the median of the native pass moved from 218.2 to 212.0 ms (full) and from 143.0 to 137.7 ms
  (walker).
- The matcher total moved the other way, by 1.4 ms in the median, although the whole parse got faster. The matcher's own code did
  not change and the producer it calls got cheaper. No cause was found; the likely one is that a garbage collection of the
  (deterministic) pass now falls into the timed matcher region. It is listed under OI-255 as not explained.
- Bases A and B have no `native:pp` file and no UDC rule; their changes (A better, B worse on the ratio) are inside the
  build-to-build noise named in §2 (the ANTLR side of the same runs moved by 5 and 10%). The same holds for the repo corpus
  as a whole.
- Gate 0 (keystroke) was not run: the keystroke path lexes slices with the native arrays and does not produce
  `XSharpToken`s.

## 6. Parity and tests

| Check | Result |
|---|---|
| `--token-parity` (fixtures, repo, base A, base B; default and NoStdDef) | 0 differences, 0 crashes: fixtures 165,851 tokens and repo 23,687,834 (all 7 dialects, default and NoStdDef); base A 4,201 files, 6,794,849 tokens; base B 45,731 files, 65,909,754 tokens (own dialect, default and NoStdDef) |
| `--lex-parity` (the same) | 0 core, file and slice differences, 0 crashes, 0 native failures, 0 both-default slices on all of them; `brokendirective-include` 7 on the fixtures (the one broken-directive fixture per dialect), 0 elsewhere; routes of the repo: native 1,659, native:cond 638, native:pp 59 |
| `--udc-parity --all-statements` (fixtures and repo: one process per dialect, 7 each; bases: own dialect, default and NoStdDef) | 0 differences, 0 crashes in every run: fixtures 2,649 statements per dialect process (`brokenDirective` 1, the same fixture), repo 346,868, base A 667,366, base B 5,869,825 |
| `--antlrlex-sites` (fixtures, repo, base A, base B) | `antlrlex` 0 and no site with a count in all 12 combinations (walker, full, lexer-only; the bases with NoStdDef) |
| Syntax suite | **Not reliably green.** 17,648 cases, 7 new. Eight full runs during this work: four green (17,647 passed, 0 failed, 1 skipped: `IncludePathInvalid`, .NET Framework only), four with failures. With the final test code: two green, one with 14 failures. The failures: (a) `NativeWalk_AntlrlexZero`, its include assertion, once (fixed, §4); (b) parity tests of `NativeLexerServicesTests` and `UdcNativeParityTests` in three runs (1, 1 and 14 cases; the first two with the cache-emptying variants of §4, the last with the final code), every time the same difference: one include file is named `dbcmd.xh` on the ANTLR side and `DBCmd.xh` on the native side (OI-265; the tokens are equal); (c) `IdeDocumentTests.Update_EditInLastEntity_FragmentsUntouched` once ("nothing reused"), not reproduced. The classes of (a) and (b) pass alone (4 runs) |
| Language-service suite (net48, against the rebuilt netstandard2.0 assemblies) | 215 passed, 0 failed |
| Compiler check | not needed: no compiler file changed |

## 7. What is left

- **OI-255 stays open** for the cold rule-set build: on 238 ms against off 184 ms. Nothing in the build is slower; closing the
  gap means moving work out of the first build (compile the preprocessor earlier, lex the includes earlier), which only moves
  it inside the first file, or removing work for both lexers (OI-260, OI-262) or the repeated header lexes (OI-261). The
  first-file figure (+22 ms on, bench, net9) is the one to judge by, and it is not measured in VS (OI-263).
- The matcher total on the native side (+1.4 ms in the median on `--udc-match-time`) is not explained.
- New items: OI-260 (file-system probes in the include cache and the rule-set builds), OI-261 (the standard header is lexed
  natively three times at a cold start), OI-262 (one file layer per file with directives; the 512-entry table), OI-263
  (cold first file with the switch on, not measured in VS), OI-264 (`--udc-match-time` measures cold rule sets; a
  steady-state matcher measure is missing), OI-265 (parity tests fail now and then on the casing of an include file name).

## 8. Not verified

- Nothing in VS: no deploy, no Exp run. All figures are bench figures on net9; the JIT share of a cold start is different on
  .NET Framework with the partial NGEN image.
- Base B and base A were measured in one and two paired runs; base B's rule-set and include behaviour was not profiled
  (it has no UDC rule).
- The cause of the build-to-build differences of up to 8% on unchanged code (§2) is not known.
- Whether the intermittent parity-test failures (OI-265) are more frequent with this work than at the base: no full runs of
  the base were made. The mechanism found (the include cache keeps the first includer's casing) does not involve the changed
  code, and the parity bench runs over all corpora, which run one mode per process, show 0 differences.
- Gate 0, the Diff gate and the skim gate were not run (the skim check's result fields were unchanged in the cold runs: 1
  difference with the switch on and off, as before).
