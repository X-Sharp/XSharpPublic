# Phase 1: A Native Lexer that Writes Green Tokens (OI-145) — Report

| | |
|---|---|
| **Item** | OI-145 (`../open-items.md`); follow-ups OI-238 to OI-249 |
| **Spec** | `2026-11-14-parser-phase1-native-lexer-design.md` (goals G1–G5, verification §6) |
| **Plan** | `../plans/2026-11-14-parser-phase1-native-lexer.md` (19 tasks, two stages) |
| **Branch** | local `feature/parser-phase1-diff`, `7d026b208b..f802fcb92c` (§7), plus the docs commit of this report; not pushed |
| **Evidence** | `phase1-evidence/native-lexer/` (committed: `stage1-checks.json`, `stage1-g5.json`, `stage2-checks.json`, `stage2-g5.json`, `lexparity-repo.json`; counts and times only). Task reports, reviews, the ledger and the VS run material are in `.superpowers/sdd/2026-11-14-parser-phase1-native-lexer/` (local, not committed) |
| **Status** | Done 2026-11-15. Both stages met the gate (token parity 0 differences on every corpus and dialect, gates unchanged, compiler output unchanged) and G5 is reported for both stages. OI-145 is **done** |

External VO code bases are named "base A" and "base B" throughout; no code, names or paths of them are in this report.

## 1. Summary

With the new parser on and the switch on (default), the whole-file lex and the conditionals pass run on a native lexer that
writes green tokens and trivia directly from the text. Files with UDC rules (`#command` / `#translate` family) and one file
shape of the repo corpus stay on today's path (§4).

- **Stage 1** (native lexer, green builder, standard header from one header run per options key): lex + convert −10% (repo,
  default options) to −41% (base A), whole parse (with the UDC rule match) −40% / −32% (repo / base A).
- **Stage 2** (native conditionals pass, `#include` files, `#pragma options`): lex −35% / −67% / −69% (repo / base A / base B),
  whole parse −61% / −57% / −55%, allocations −66% / −68% / −66%. No file of base A or base B is left on today's path.
- **The VS cold walk gains less than the parse.** Base A: parse sum −50% (8.8 s on, 17.6 s off), wall time −6%
  (16.3 s against 17.3 s). Base B: parse sum −57%, wall time −7%. The wall time is bound by the database apply/save (OI-242).
- **Parity is the gate.** `--lex-parity` compares both paths token by token on the fixtures, the repo corpus (every dialect,
  default options and NoStdDef) and both external bases: 0 differences, 0 native fallbacks, 0 both-default slices, in both
  stages. The Diff gate, `baseline.tsv`, the skim gate and the compiler check are unchanged with the switch on and off.
- The switch ("Use the native lexer (new parser only, after restart)") is fixed per session; with it off, tokens, behaviour
  and log lines are those of today's new path.

## 2. Outcome per goal (spec §1.1)

| Goal | Result |
|---|---|
| **G1** Stage 1, native lexer + green builder + standard header, `LexSlice` | Met. Kind, width, text, every trivia element, memvar table, UDC directive starts and include-file list equal to `XsTokenAdapter` on all corpora (§3.1). `LexSlice` is native for every file with the switch on; slice parity counted at line starts (repo 71,301 slices, 827 skipped; base A 18,632 / 221; base B 172,402 / 5). |
| **G2** Stage 2, native conditionals | Met. `#define` / `#undef` / `#if` family, `#include` files (own include cache), the standard header (one native run per options key, shared by all folders with the same probe resolution) and `#pragma options` (Task 16) run on the native tokens; disabled spans equal. |
| **G3** Switch | Met. `UseNativeLexer` on the IDE options page next to the new-parser option, default on, greyed out while the new parser is off, fixed per session; carried by the tree and the Ide options, not by `CSharpParseOptions`. Bench, gate and parity tools take `--native-lexer on|off` (parity: `--lex-parity`, measurement: `--lex-measure`). |
| **G4** Permanent parity gate | Met. `--lex-parity` over the fixtures and the repo corpus in the regular gate set (CI step); the external bases run locally. It fails on any difference and on any native fallback (a vacuous pass was found and fixed in the Task 10 review). |
| **G5** Measured saving per stage, on vs. off | Reported for both stages (§5, §6), including the UDC rule match in the parse figure, the cold walk and Find All References. |

## 3. Verification (spec §6)

### 3.1 Parity gate, `--lex-parity` (all runs: coreDifferent, fileDifferent, sliceDifferent, crashes, nativeFailures, slicesBothDefault = 0)

| corpus | files | stage 1 routes (slices, all dialects for repo) | stage 2 routes |
|---|---:|---|---|
| fixtures (all dialects; 96 files in stage 1, 98 in stage 2) | 98 | native 609, antlr:cond 35, antlr:include 14, antlr:udc 14 | native 609, native:cond 63, antlr:udc 14 |
| repo corpus, default options and NoStdDef | 2,356 | native 13,097, antlr:cond 1,197, undef 7, include 763, udc 406, pragma 980, directive 42 | native 11,613, native:cond 4,466, antlr:udc 406, antlr:ifexpr 7 |
| base A (default and NoStdDef) | 4,197 | native 3,668, antlr:cond 524, antlr:include 5 | native 3,666, native:cond 531 |
| base B (default and NoStdDef) | 45,709 | native, antlr:cond 192 | native 45,502, native:cond 207 |

After stage 2 only `antlr:udc` (a design exclusion, spec §1.2) and `antlr:ifexpr` (a `#if` expression shape the pass does not
reproduce, 1 repo file) are left; bases A and B have no `antlr:*` route.

### 3.2 Other checks

| check | stage 1 | stage 2 |
|---|---|---|
| Syntax suite | 12,089 passed, 0 failed | 13,553 passed, 0 failed |
| Language-service suite | 205 / 0 (VS 2019 `LanguageService.csproj` compiles) | 205 / 0 (compiles) |
| Diff gate, `baseline.tsv` | switch on = off; baseline unchanged; base B only the known OI-228 mismatch | same: repo PASS, base A PASS (exit 1 only for "unused scope entries 5"), base B one M without an `xsparser:*` cause (OI-228); mismatch counts equal on and off |
| Skim gate (`--skim-check corpus`) | 1 difference (index 2103, OI-146, committed) | the same one, on and off |
| Gate 0 (keystroke, net48, p95, limit 10 ms) | 1.229 on / 2.762 off | 1.428 on / 2.795 off (p50 0.223 / 0.287) |
| Compiler check against `d6ceb34fb5` | `LogBroken.Log` byte-identical, `LogFixed.Log` compile lines identical (2,103) | the same; `git diff --name-only` in `XSharpCodeAnalysis` lists only `XSharpSyntax\` files |

Gate 0 pins were reset by the E-core scheduler during the 38-minute runs (12 and 10 repins in stage 2); p95 is 7 times below
the limit, but the figures are not a clean sub-millisecond A/B.

## 4. Routing: what stays on today's path

Routes per reason are counted per file (`XsLexRoutes`: `native`, `native:cond`, `antlr:*`) and appear in the bench, the
parity tool and the VS log (`lex=<route>` on walk lines, `lexnative=` / `lexantlr=` on the parse lines).

| corpus (files) | stage 1 | stage 2 |
|---|---|---|
| repo, default options (2,356) | native 1,871; antlr:cond 171, undef 1, include 109, udc 58, pragma 140, directive 6 | native 1,659; native:cond 638; antlr:udc 58; antlr:ifexpr 1 |
| base A, NoStdDef (12,579) | native 10,996; antlr:cond 1,568; antlr:include 15 | native 10,990; native:cond 1,589 |
| base B, NoStdDef (46,811) | not measured (parity: 192 of 45,709 antlr:cond) | native 46,604; native:cond 207 |

- UDC directive files (58 in the repo): design exclusion, OI-238.
- `antlr:ifexpr` (1): OI-238. `#text` / `#endtext` lines route to today's path; none in any corpus.
- Malformed shapes that throw in the preprocessor (`#line` without operand, `#line n "file"`, `#pragma warnings ( pop`,
  `#pragma options ( pop` and the like) route to today's path (`antlr:directive`); a header with such a shape fails as in
  stage 1. None occurs in a corpus.
- Includes that carry `#pragma options` keep routing to `antlr:pragma` (Task 16 ruling, OI-248); none in a corpus.

### Task 16 decision (spec §4.2: `#pragma options` natively, only if the gate shows it is needed)

Rule from the plan: build it if the repo corpus shows `antlr:pragma` or `antlr:headerpragma` in at least 1% of files.
Counts (default options, Task 15 fix round 2): repo `antlr:pragma` 148 of 2,334 files (6.3%), `antlr:headerpragma` 0; base A 0;
base B 0. **Decision: build** (6.3% is at least 1%). Result: `antlr:pragma` 148 → 0 in the repo, memvar table equal to today's
on all corpora (34 shapes × active / inactive × file / include / stddefs header × NoStdDef ± × memvar ±, in tests). Bases A and B
unchanged (no such files). The controller applied the numeric rule without waiting (ledger R2).

## 5. G5, stage 1 (median of 5 passes, pinned to the P-cores, EcoQoS off; off = today's path)

`--lex-measure` (lex = lex + preprocess + convert; parse = whole parse including the UDC rule match).

| corpus | files | lex ms off / on | parse ms off / on | alloc MB off / on |
|---|---:|---:|---:|---:|
| repo, default options (std header) | 2,356 | 1,846.4 / 1,648.7 | 2,377.8 / 1,419.6 | 1,108.9 / 621.0 |
| base A, NoStdDef | 12,579 | 7,523.2 / 4,443.4 | 9,488.7 / 6,457.7 | 5,662.5 / 3,354.4 |

Cold walk of base A (bench walker, net48, 12,579 files, single thread):

| | parse sum | p50 / p95 | wall |
|---|---:|---|---:|
| on, first measurement (Task 11) | 33.5 / 33.4 s | 0.349 / 8.87 ms | 41 s |
| off | 31.7 / 31.5 s | 0.835 / 9.50 ms | 40 s |
| on, after the header-cache fix (Task 11b) | 18.1 s | 0.36 ms | 31 s |

The first stage 1 walk was 5% *slower* than off: the header cache was keyed by folder, so 3,142 header runs (6.4 ms each,
20.2 s of 33.8 s) were done. Task 11b shares one header result between all folders whose probes resolve identically, as
`XsUdcRuleSets` does: header runs 3,142 → 1.

VS check of stage 1 (Task 12, Exp, Debug deploy, base A with 4,167 files; all checks identical on and off): open, typing
(replay with 300 edits and 26 typed characters in a base A file), colors (p50 / p95 57.5 / 81.9 ms on against 56.9 / 84.5 off),
dropdowns (5 caret positions), Find All References (6 symbols, 2 rounds, hit lists identical, search time 0–36% lower on in the
first round), option off (old path only, no `lex=` field). Cold walk: parse sum 13.1 s on / 17.2 s off (−24%), wall 17 s on both
(old path 16 s).

## 6. G5, stage 2

| corpus | files | lex ms off / on | parse ms off / on | alloc MB off / on |
|---|---:|---:|---:|---:|
| repo, default options (std header) | 2,356 | 1,985.4 / 1,293.0 | 2,202.3 / 854.4 | 1,108.4 / 376.3 |
| base A, NoStdDef | 12,579 | 7,380.2 / 2,400.2 | 9,682.7 / 4,126.4 | 5,662.5 / 1,801.2 |
| base B, NoStdDef | 46,811 | 22,495.2 / 7,061.7 | 29,232.3 / 13,096.6 | 18,374.1 / 6,319.0 |

Ratios on / off: repo lex 0.65, parse 0.39, alloc 0.34; base A lex 0.33, parse 0.43, alloc 0.32; base B lex 0.31, parse 0.45,
alloc 0.34. Stage 1 parse ratios were 0.60 (repo) and 0.68 (base A). The off columns differ between stages by run noise only (same
path).

Cold walk of base A (bench walker, net48, 12,579 files, single thread, pinned, order on / off / on / off):

| run | parse sum ms | p50 / p95 ms | wall s |
|---|---:|---:|---:|
| on | 11,231 / 11,269 | 0.315 / 3.10, 0.319 / 2.90 | 23 / 20 |
| off | 31,695 / 31,000 | 0.820 / 9.43, 0.803 / 9.32 | 40 / 39 |

Parse sum −64% against off (stage 1: 18.1 s after the Task 11b fix, 33.5 s before); header runs 1.

### VS check of stage 2 (Task 18, Exp, Debug deploy; every check identical on and off)

Checked on a synthetic conditional / include project, base A (4,167 files) and base B (118 projects, 45,359 files; a
scratchpad solution over its X# projects):

- Colors read through UI Automation text runs, byte-identical on / off / new parser off at every step (open, typing in an
  excluded branch, on a directive line, on an ordinary line, header edit and save, header restore).
- Typing bursts (26 characters), dropdowns at 5 caret positions, Find All References (6 symbols × 2 rounds on each base; hit
  lists and stats lines identical; search time on is 2–15% lower on base A and 3–12% lower in 9 of 12 calls on base B, FAR is
  dominated by candidate search and resolve, 1–23 files lexed per symbol).
- 0 fallbacks, 0 errors other than the environment noise (`AllowPasteCommand`; base B: unresolved references to C# projects in
  the scratchpad solution).
- Cold walk (`.xsdb` deleted, order on / off / on / off, pinned):

| base | parse sum on / off | p50 on / off | wall on / off | OpenSolution → last walk line |
|---|---:|---|---:|---:|
| A (4,167) | 8.8 s / 17.6 s (−50%; stage 1: −24%) | 0.50 / 0.93 ms | 16.3 s / 17.3 s (−6%) | 30.5 s / 31.1 s |
| B (45,359) | 57.3 s / 134.3 s (−57%) | 0.29 / 0.50 ms | 97.3 s / 104.4 s (−7%) | 156.3 s / 162.7 s (−4%) |

  Routes in VS: base A native 3,638 + native:cond 529, base B native 45,157 + native:cond 202, no `antlr:*`. The walk is apply /
  DB-save bound (about 35 s summed on A, about 355 s on B): OI-242.

## 7. Commits (local, not pushed)

Base `7d026b208b`; stage 1 = Tasks 1–12, stage 2 = Tasks 13–18.

| Commit | Task | Content |
|---|---|---|
| `0d6b832441`, `324ea32ace` | 1 | Native lexer core on struct arrays, tables read from `XSharpLexer`; review minors |
| `ef33db8d1c` | 2 | Green builder over the token arrays |
| `d22a535890`, `920a574dc6` | 3 | Directive starts and memvar table from the arrays; EOF token memvar default |
| `c134ff49e2`, `30f69ee79d` | 4 | Native `LexSlice` with re-applied disabled spans; corpus span test |
| `12f9c170f2`, `0c00cba1fd` | 5 | Standard-header cache per options key; new / shadowed headers, throttled checks |
| `d6ea8090d2`, `c60c4d7a8b` | 6 | Routing, `XsLex.File`, counters, fallback; unusable path → today's path |
| `14ba7a2e82`, `53fc3a502a` | 7 | Switch carried by the tree and the Ide options; slice fallback on internal failure |
| `4184154764` | 8 | Native lexer option fixed per session, routes in the parse log |
| `20fc3031a9` | 9 | `--native-lexer` for bench and gate, `--lex-measure` |
| `d9aff21baf`, `64f9bff0f4` | 10 | `--lex-parity`, fixtures and repo corpus in CI; fallbacks fail the gate |
| `63b406f7fb` | 11 | Stage 1 parity and measurements (evidence) |
| `9397c7e7ff`, `b4aaa4e7d4` | 11b | Header cache shared across folders with the same probe resolution; epoch after include-cache clear |
| (no commit) | 12 | Stage 1 VS check |
| `c3094fdff0` | 13 | Native conditionals pass |
| `08c5f39d28`, `daa0cec314` | 14 | `#include` files on the native pass; include cache keyed on an empty `#if` stack |
| `0cc6f03432`, `6d9dfbbb05`, `8a25392eca` | 15 | Native standard header and stage 2 routing; `#line` shapes; directive sweep, malformed `#pragma warnings (` |
| `a783e99b18` | 16 | `#pragma options` on the native path |
| `f802fcb92c` | 17 | Stage 2 parity and measurements (evidence) |
| (no commit) | 18 | Stage 2 VS check |
| the docs commit of this report | 19 | Report and open items |

Tasks 1–10, 11b and 13–16 each had a review, with fix rounds for Tasks 3, 5, 7, 10, 11b and 14 (one each) and Task 15 (two).
Findings that mattered: a vacuous gate pass on native fallbacks (Task 10), the header cache keyed by folder (Task 11, diagnosed
by measurement, fixed in 11b), stale header results across an include-cache clear (11b), a cache key that could not tell an
empty `#if` stack from a non-empty one (Task 14), and directive shapes that throw in the preprocessor but not natively (Task 15,
three rounds).

## 8. Deviations and rulings

- **R1 (ledger):** files under `XSharpCodeAnalysis\XSharpSyntax\` (the new parser, including `XsTokenAdapter.cs`) are not
  "existing compiler source" (spec §1.2) and may be edited, for example to make a helper internal. Nothing else in
  `XSharpCodeAnalysis` was changed; the compiler check (§3.2) shows output and test logs unchanged. This reading stays a
  compiler-review question if it is read more strictly.
- **R2 (ledger):** Task 16's decision follows the plan's numeric rule without waiting for the user (§4).
- **Parity over the brief:** where the brief and the preprocessor differ, the preprocessor wins (Tasks 13–16): `#if` never sees
  macros (`#if __VO2__` is false), unary minus does not negate, `__XSHARP3__` throws and routes to today's path; pragmas are
  collected inside inactive branches too; `"all"` is no option name, only `pop` gives All; the pass also takes the dialect for
  `xpp1` / `fox1..3`. These upstream quirks are OI-245.
- **Native follows the cold run, not the warm one (Tasks 5, 14, 16):** the preprocessor's light include cache drops include
  pragmas on a warm run and has the same key hole for stray `#else` / `#endif` in includes. The native include cache equals the
  uncached run. OI-244.
- **Added Task 11b** (not in the plan): the stage 1 header cache was the cause of the cold-walk regression.
- **`XsHeaderCache` calls the existing internal `XSharpPreprocessor.ClearIncludeCache()`** when a probe resolves differently
  (no compiler-file edit); both paths are then fresh after a header change.
- **`XSettingsShim.cs` in the `XSharpSyntax.Color` tool** (Task 9): the dev tool links a file that reads
  `XSettings.UseNativeLexer`; it gets the product default and cannot be switched off. OI-249.
- **`--all` in-process parses** stay on the public (ANTLR) overloads; Gate 0's net48 keystroke child takes the switch.
- **Task 12 and 18 deploys** were Debug builds into the VS 2022 Exp hive, pre-approved by the user; times are Debug times,
  only the on / off comparison within a deploy is meaningful.
- **Base B in the VS check** was added at the user's request (2026-11-15) after the base A checks.

## 9. Not verified

- Release VS numbers: both VS checks ran on a Debug deploy.
- The net48 `AntlrHeaderFailed` route (unusable include path under NoStdDef) is only tested through a seam, not on a net48 host.
- A user `CustomDefs.xh` / standard header carrying memvar pragmas is compared against the cold run only (the warm run of
  today's path drops them); no corpus has one.
- Gate 0 has one run per stage and switch position; the E-core pin resets make sub-millisecond differences soft.
- FAR time in the bench was not measured (G5 lists it); the VS FAR numbers (both stages) show equal hit lists and 0–15% lower
  search times, dominated by resolve.
- `lexnative=` under-counts `native:cond` lexes (OI-247, to be fixed in the final-review wave).
- The final whole-branch review of this sub-project is still to run; the minors deferred by the task reviews are in OI-249.
- Nothing is pushed or merged; the compiler-review question of R1 is open until the branch goes to review.

## 10. New and changed open items

OI-145 done. New: OI-238 (routes left: UDC, `#text`, `ifexpr`), OI-239 (UDC rule match, rule sets, `SourceLexer` on
`XSharpLexer`), OI-240 (green-builder sharing), OI-241 (second lexer copy drifts), OI-242 (VS cold walk bound by apply / save),
OI-243 (Options Cancel rewrites `EditorSettings.json`), OI-244 and OI-245 (upstream: warm include cache holes, preprocessor
quirks), OI-246 (saving a header does not reparse the open includer), OI-247 (`lexnative=` misses `native:cond`), OI-248
(include `#pragma options` route), OI-249 (deferred minors). Next free ID: OI-250.
