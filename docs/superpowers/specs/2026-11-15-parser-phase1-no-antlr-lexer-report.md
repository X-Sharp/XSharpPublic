# Phase 1: No ANTLR Lexer on the New IDE Path (OI-238, OI-239) — Report

| | |
|---|---|
| **Items** | OI-238 (files that stay on today's lexer path), OI-239 (UDC rule match, rule sets, `SourceLexer` on `XSharpLexer`); follow-ups OI-250 to OI-259 (`../open-items.md`) |
| **Spec** | `2026-11-15-parser-phase1-no-antlr-lexer-design.md` (goals G1–G6, verification §5) |
| **Plan** | `../plans/2026-11-15-parser-phase1-no-antlr-lexer.md` (13 tasks plus Task 6b and a tooltip fix; two stages) |
| **Branch** | local `feature/parser-phase1-diff`, `746e5aa3e0..2ca84a7ddb` (§7), plus the docs commit of this report; not pushed |
| **Evidence** | `phase1-evidence/no-antlr-lexer/` (committed: `stage1-checks.json`, `stage1-g6.json`, `stage2-checks.json`, `stage2-g6.json`; counts and times only). Task reports, reviews, the ledger and the VS run material are in `.superpowers/sdd/2026-11-15-parser-phase1-no-antlr-lexer/` (local, not committed) |
| **Status** | Done 2026-11-17. With the new parser on and the native-lexer switch on, no `XSharpLexer` is created on the new IDE path: `antlrlex=0` in every check, in the bench and in VS. OI-238 and OI-239 are **done**. One compiler edit (the additive hook of §4) needs upstream sign-off before a merge to dev (OI-251) |

External VO code bases are named "base A" and "base B" throughout; no code, names or paths of them are in this report.

## 1. Summary

OI-145 gave the new path a native lexer for whole files and the conditionals pass, but UDC files, `#text`, one `#if` shape, the
UDC rule match, the rule sets, `SourceLexer` and the preprocessor's own `#include` lexing still created ANTLR lexers. This work
removes every one of those sites on the new path.

- **Stage 1** (no compiler edit): a native `XSharpToken` producer; every former `antlr:*` route becomes `native:pp` (native
  tokens into today's preprocessor, which gets an empty lexer object); the UDC matcher, the rule sets, the directive texts,
  `SourceLexer` and the slice lex lex natively; broken directives drop only their line and get a diagnostic (G4).
- **Stage 2** (one additive compiler hook, `IPPLexerServices` in `XSharpPreprocessor.cs`): the preprocessor takes include-file
  tokens, `HasPPIfdefs` and `ReclassifyTokens` from the caller; the keyword tables come from a static builder
  (`XSharpLexer.KeywordTables`) that creates no lexer. The empty lexer object and the keyword-table lexer are gone.
- **No `XSharpLexer` is constructed on the new path** with the switch on: `--antlrlex-sites` is 0 at every site on the fixtures,
  the repo corpus, base A and base B; in VS every log line of every session carries `antlrlex=0` and `lexantlr=0`.
- **Parity is the gate and it holds.** Token parity (every `XSharpToken` field and the three flags), `--lex-parity` and UDC
  parity (rule sets, match marks) show 0 differences, 0 crashes and 0 native failures on all corpora in both stages, except
  the counted G4 class (cause `brokendirective`).
- **No slowdown for plain files; UDC (`native:pp`) files are 3% to 10% slower, and two more figures got worse.** The repo
  native parse is 10% above OI-145 (854 → 938 ms; on/off ratio 0.37 → 0.40 between the stages), base B +6% (ratio 0.45 → 0.47),
  and the 58 UDC files parse 3% to 7.5% slower with the switch on than off. The cold UDC rule-set build is 36% slower (all
  OI-255, accepted by controller ruling for this work). The Diff gate fails identically with the switch on and off and at the
  plan base (OI-256, not caused by this work).
- **A second fix found on the way:** the QuickInfo source dismissed the platform's whole async QuickInfo session whenever it had
  nothing to show, which hid every error-tag tooltip. That is pre-existing upstream behaviour; fixed in `2ca84a7ddb` (§8).

## 2. Outcome per goal (spec §1.2)

| Goal | Result |
|---|---|
| **G1** No `XSharpLexer` on the new path | Met. `antlrlex=` is attributed at the call sites (no counter in `XSharpLexer`). Stage 1 left the preprocessor's empty lexer object (`PpEmptyLexer` 987 to 7,720 per corpus) and the keyword-table lexer (`Keywords` 1 to 5); stage 2 removed both and the preprocessor's include lexing. Stage 2: all sites 0 in 12 combinations (fixtures, repo, base A, base B × walker / full / lexonly). VS: 0 on every line of every switch-on log (repo, base A, base B, the kept instance); max `lexnative` 237. |
| **G2** One UDC engine | Met. `XSharpPreprocessor` still does every UDC step (rule parse, match, result markers); it receives native `XSharpToken`s. No second copy of UDC logic. |
| **G3** Parity | Met (§3.1). The deliberate exception is G4, counted under its own cause. |
| **G4** Better than today for broken directives | Met (§5). Verified in VS: squiggles on every broken class, the include-not-found line gets the whole-line squiggle and a tooltip, shown once. |
| **G5** Compiler unchanged | Met. `RunCompilertests` at `746e5aa3e0` and at HEAD: `LogBroken.Log` byte-identical (10,763 bytes), 2,103 `Compiling test` / `Exit code` lines of `LogFixed.Log` identical, both "SUCESS", after the hook commit, after its fix round and at the stage 2 checks (stage 1 has no compiler edit). |
| **G6** No slowdown | Met for plain files (lex equal or better, parse 0.40 / 0.43 / 0.47 of the ANTLR time). Not met for UDC / `native:pp` files: whole parse +3% to +7.5% on against off, repo native parse +10% against OI-145 (ratio 0.37 → 0.40), base B +6% (0.45 → 0.47), cold rule-set build +36% (§6). Accepted by controller ruling, filed as OI-255. |

## 3. Verification (spec §5)

### 3.1 Parity gates (all runs: 0 differences, 0 crashes, 0 native failures, 0 both-default slices)

`--token-parity` compares every field of the producer's `XSharpToken` list (type, channel, text, start / stop, line, column,
source name, index) and the three flags (`HasPPIfdefs`, `MustBeProcessed`, trivia) against `XSharpLexer` + `XSharpTokenFactory`
for each file. `--lex-parity` compares the whole-file lex and slice lex. `--udc-parity --all-statements` compares rule sets,
match marks and `XsUdcMatch` lists; from stage 2 on it runs one process per dialect (the all-dialects single process shows 12
FoxPro differences that come from today's dialect-agnostic include cache, see §8).

| corpus | files | tokens (token parity) | statements (UDC parity) | `--lex-parity` routes, stage 2 |
|---|---:|---:|---:|---|
| fixtures, 7 dialects (default and NoStdDef) | 99 | 165,851 | 2,649 per dialect process | native 609, native:cond 70, native:pp 14, native:pp(udc) 14 |
| repo corpus (default and NoStdDef) | 2,356 | 23,687,834 | 346,868 per dialect process | native 11,613, native:cond 4,466, native:pp(udc) 406, native:pp(ifexpr) 7 |
| base A | 4,200 (stage 1: 4,197) | 6,794,371 | 667,296 | native 3,669, native:cond 531 |
| base B | 45,730 (stage 1: 45,709) | 65,909,472 | 5,869,787 | native 45,523, native:cond 207 |

- `brokendirective-include` is 7 on the fixtures (the one broken-directive fixture once per dialect run) and 0 everywhere else;
  `brokendirective` (document lines) is 0 in the corpora. On the fixtures the UDC parity reports `brokenDirective` = 1 per
  dialect process (the same broken fixture). Every other difference would fail the gate.
- The bases grew between the stages (A +3, B +21 files); the numbers are comparable in kind, not file for file.
- Stage 1 had the same zeros, with the routes `native:pp` = 413 on the repo (UDC 406, `#if` expression 7) in place of today's
  `antlr:*`.

### 3.2 Other checks

| check | stage 1 | stage 2 |
|---|---|---|
| Syntax suite | 17,574 passed, 0 failed, 2 skipped (stage-2 and .NET Framework cases) | 17,640 passed, 0 failed, 1 skipped (`IncludePathInvalid`, .NET Framework only) |
| Language-service suite | 215 / 0; VS 2019 `LanguageService.csproj` compiles | 215 / 0; VS 2019 compiles (Release, no deploy) |
| Diff gate, `baseline.tsv` | PASS on repo (1,736, new 0) and base A (1,294); base B one mismatch (OI-228) | **FAIL, identical with the switch on and off and at the plan base** (§6, OI-256) |
| Skim gate (`--skim-check corpus`) | 1 difference (index 2103, OI-146) on and off | the same one, 5 runs on and off |
| Gate 0 (keystroke, net48, p95, limit 10 ms) | 1.096 on / 3.776 off | 1.181 on / 2.854 off (p50 0.205 / 0.289) |
| Compiler check against `746e5aa3e0` | n/a (no compiler edit) | `LogBroken.Log` byte-identical, 2,103 result lines identical |

Gate 0 is one run per switch position, pinned to the P-cores; sub-millisecond differences are soft.

## 4. Sites and routes

### 4.1 The `XSharpLexer` sites of spec §1.1 and what replaced them

| Site | Before | After (switch on) |
|---|---|---|
| `XsTokenAdapter.LexFile` / `LexFileTokens` / `LexSlice`, every `antlr:*` route | ANTLR lexer + preprocessor | native tokens + preprocessor with native services (`native:pp`; `(udc)`, `(ifexpr)`, `(directive)`, `(include)`, … as sub-routes) |
| `XsHeaderCache` header fallback | ANTLR lexer | native; a broken header line is dropped and traced |
| `XsUdcMatcher.Match` | one lexer per statement | native tokens (`XsAntlrTokens.Preprocessor`) |
| `XsUdcRuleSets` (header, file layer, rule texts), `XsUdcDirectives` | ANTLR lexer | native tokens; the file layer survives a broken line (it is replaced by `#error` in the synthetic source) |
| `SourceLexer`, `IdeTokenView` line lex, slice lex | ANTLR lexer | native lexer over the slice; a failure is traced and counted |
| `XsNativeKeywords` | one empty lexer per options key | `XSharpLexer.KeywordTables(options)`, no lexer |
| `XSharpPreprocessor` `#include` lexing, `ReclassifyTokens`, `HasPPIfdefs` | `new XSharpLexer` inside the preprocessor | `IPPLexerServices` (§4.2) implemented by `XsNativeLexerServices` |
| `antlr:failure` (the native lexer threw) | ANTLR fallback | none: traced, counted, the exception reaches the OI-219 handling (last good model, lexer-only colors); `XsSyntaxTree.LexOnly` returns a tree with no code tokens instead of throwing |

Out of scope and unchanged (spec §1.1): `XsOracle` and the parity tools (they keep ANTLR as the reference), the old path and the
switch-off path, the token-kind constants, and the `XSharp.VSParser` sites (OI-250). With the switch off the code is today's
code; `SwitchOff_Unchanged` and the on/off VS comparison cover it.

### 4.2 The hook (stage 2)

`XSharpPreprocessor.cs`: `interface IPPLexerServices { HasPPIfdefs; IncludeCachePartition; IncludeTokenSource(tokens, name);
ReclassifyTokens(tokens); LexInclude(text, resolvedName, options) }` and `sealed class PPIncludeLex { Tokens, MustBeProcessed,
Errors }` (immutable, non-null lists). The two existing constructors keep their signatures and delegate to new overloads that
take the services; a private wrapper around the lexer is the default. `XSharpLexerCode.cs` gets `XSharpKeywordTables`,
`XSharpLexer.KeywordTables(options)` and a static `ReclassifyTokens` (instance and static share one body). About 110 lines in
two compiler files.

- **Include cache partition.** The static `PPIncludeFile` cache (and the light conditionals cache) is keyed by file name only,
  so hooked and unhooked runs would have shared tokens. Non-default services must give a non-empty `IncludeCachePartition`;
  the native services use `native:<dialect>:<modern|->:<memvars|->:<macro|->:<kind>`, every option the lexer reads. The default
  path keeps today's keys byte for byte. This was the one Important finding of the hook review (fixed in `70fdb5e375`).
- **Hooked include path.** `ListTokenSource` with the services' token factory instead of `XSharpListTokenSource` (which needs a
  lexer); functionally the same.
- **Broken include lines.** `LexInclude` neutralizes broken lines (bare `#line`, `#line n "file"`, malformed `#pragma x (`,
  invalid include path) by retyping their directive token to `PP_ERROR` before the preprocessor sees them, so a broken line in
  an include no longer makes the preprocessor throw (F1 of the stage 1 VS check, §8). The line is reported on the document's
  `#include` line.

## 5. G4: broken directives

A broken active directive drops only its line (its tokens stay preprocessor-line trivia, it has no effect); the rest of the file
is evaluated normally. Today the whole file loses its preprocessing.

| Kind | Code | Text |
|---|---|---|
| `#line` without a number | XS1576 (reused, `ERR_InvalidLineNumber`) | The line number specified for #line directive is missing or invalid |
| `#line n "file"` | XS9150 (new) | The #line directive with a file name is not evaluated by the editor; the line is ignored |
| malformed `#pragma warnings (` shapes | XS9151 (new) | Malformed #pragma directive; the line is ignored |
| include path with invalid characters (.NET Framework only) | XS9003 (reused, `ERR_PreProcessorError`) | Pre-processor: Invalid characters in the include file name 'x' |
| include not found | XS9003 | Pre-processor: Include file not found: 'x' |
| include unreadable | XS9003 | Pre-processor: Error reading include file 'x' |
| broken line inside an include file | XS9152 (new) | Include file has an invalid directive at line n |

XS9150 to XS9152 are `DiagnosticDescriptor`s without an `ErrorCode` value (adding one would be a compiler edit); their
`Diagnostic.Code` is 0 (OI-257). Scope: a broken line in an inactive branch is silent; in an include it is reported on the
`#include` line; in the standard header it is dropped and traced only. Include not found / unreadable change nothing else.

The editor consumer is `DirectiveErrorTags` in `XSharpErrorColorizer` (Task 6b; the plan had no consumer, the new parser's
diagnostic list was not shown anywhere). It tags only XS1576, XS9003 and XS9150 to XS9152 on the current snapshot, so other
parse errors are not squiggled. Brake mode (Disable Entity Parsing) shows no directive squiggles by design: a brake never parses.

## 6. Measurements

`--lex-measure` (median of 5, pinned to the P-cores, `--affinity FFFF`; off = switch off = today's path; parse includes the UDC
rule match). Stage 1 in brackets.

| corpus | files | lex ms off / on | parse ms off / on (ratio) | alloc MB off / on |
|---|---:|---|---|---|
| repo, default options | 2,356 | 1,716 / 1,226 (1,894 / 1,365) | 2,356 / 938, 0.40 (2,420 / 893, 0.37) | 1,109 / 378 |
| base A, NoStdDef | 12,582 (12,579) | 7,257 / 2,326 (7,407 / 2,360) | 9,269 / 4,003, 0.43 (9,725 / 4,207, 0.43) | 5,663 / 1,802 |
| base B, NoStdDef | 46,832 (46,811) | 22,325 / 7,080 (22,966 / 7,309) | 29,586 / 13,856, 0.47 (28,497 / 13,305, 0.47) | 18,380 / 6,322 |

OI-145 stage 2 native parse was 854 / 4,126 / 13,097 ms (repo / A / B): now 938 / 4,003 / 13,856 (repo +10%, B +6%, A −3%). The
repo contains the 58 UDC files; A and B have no UDC rules and are unchanged. The lex times are equal or better.

**UDC files** (58 repo files routed `native:pp(udc)`; `--udc-match-time`, rule sets and match caches cold in every pass,
median of 5, two runs in stage 2):

| | matcher total off / on | whole parse off / on |
|---|---|---|
| stage 1, full options | 25.9 / 23.7 ms (−8%) | on +13% |
| stage 2, full options | 24.8 / 25.1 and 23.2 / 25.6 ms (+1%, +10%) | 221.7 / 229.3 and 212.1 / 228.0 ms (+3%, +7.5%) |
| stage 2, walker options (4 matcher runs) | 0.30 / 0.29 and 0.32 / 0.30 ms | 141.1 / 147.5 and 142.0 / 145.7 ms (+4.5%, +2.6%) |

The matcher total is equal within run noise (+1%, +10%); the 58 files gain nothing and lose a few ms (the spec expected a gain, "the size is not a goal").
The stage 1 matcher advantage is gone in stage 2.

**Cold UDC rule-set build** (`udcBuildMs` of `--skim-check corpus`, alternating, 5 runs each): off median 192.3 ms (170.5 to
222.5), on 261.0 ms (246.6 to 281.5): **on is 36% slower**, once per dialect per session (about 70 ms over 875 file layers and
the standard headers). Stage 1 was +19% (single run each, 241.7 against 203.5 ms). The stage 2 services path did not remove it.
The cause is not found (OI-255).

**Diff gate.** `XSharp.Syntax.Diff --gate` fails on all three code bases with the switch on and off alike
(repo: mismatch 1,744, 8 new against `baseline.tsv`; base A 1,300, in-scope mismatches without an `xsparser:*` cause 4; base B
24,842, 8), and also at the plan base `746e5aa3e0` (repo and base A re-run there with a separately built Diff). The 8 new repo
entries are local function / procedure namespace entries (old side `Name`, new side `(Global Scope).Name`) in files under
`src/CompilerTests/Applications`. Stage 1 passed. Hypothesis, not proven: the old side `XSharp.VSParser.dll` was rebuilt
between the stages (the G5 Release build) while `XSharp.CodeModel.dll` is older. `baseline.tsv` is untouched (OI-256).

**VS cold walk** (Task 8, stage 1 code, Exp Debug deploy; one run per switch position): parse sum base A −52%, base B −58%.
Task 12 (stage 2 code): base A 9.6 / 16.5 s (−42%), base B 58.6 / 131.1 s (−55%); wall time 16.7 / 17.1 s and 99.2 / 102.6 s
(−2%, −3%), the walk being apply-bound (OI-242). The repo solution's walk is 126 files and noise.

## 7. Commits (local, not pushed)

Base `746e5aa3e0`; stage 1 = Tasks 1–8, stage 2 = Tasks 9–12.

| Commit | Task | Content |
|---|---|---|
| `bcbde80654`, `092e643715`, `eac692be68` | 1 | `XSharpToken` producer over the native lexer; line / column / `MustBeProcessed` as the lexer; queue and old-style pragma rules (two fix rounds) |
| `1c7a40defa` | 2 | `antlrlex=` counter at every new-path lexer construction |
| `784b2867f2`, `2c1aa568d4` | 3 | Native tokens into today's preprocessor on every former `antlr:*` route; a native failure yields no tokens instead of an exception on the token paths |
| `a80a45b062` | 4 | UDC rule match and rule sets on native tokens; bench `--token-parity`, `--udc-parity` |
| `d5b8139d13`, `3703d211b7` | 5 | `SourceLexer` and the slice lex native; failure traced and counted |
| `52fb865d84`, `741a14edc8` | 6 | Broken directives drop only their line, with a diagnostic; `brokendirective` parity excuses only the dropped lines |
| `5a4f31f572` | 6b | Broken-directive squiggles in the editor (`DirectiveErrorTags`) |
| `fa24b21e18`, `87c4fc33bc`, `0b4f7ada11` | 7 | Stage 1 parity and measurements (evidence); rule-match timer and `--antlrlex-sites` |
| (no commit) | 8 | Stage 1 VS check |
| `b4a8e6888b`, `70fdb5e375` | 9 | The additive hook in `XSharpPreprocessor`; include cache partitioned per services |
| `765dd506f1` | 10 | `XsNativeLexerServices`; no ANTLR lexer on the native path; F1 fix |
| `e884b225be` | 11 | Stage 2 parity and measurements (evidence) |
| (no commit) | 12 | Stage 2 VS check and the user's manual check |
| `2ca84a7ddb` | 12 fix | QuickInfo no longer dismisses other tooltips |
| the docs commit of this report | 13 | Report and open items |

Tasks 1 to 7 and 9 to 11 and 6b had a review, with fix rounds for Tasks 1 (two), 3, 5, 6, 7 and 9 (one each). Findings that
mattered: a producer that was not a port of the lexer's line / column counting (Task 1, three classes of drift found by the
review), a native failure escaping on three UI-thread paths (Task 3), a `brokendirective` cause that excused a whole file
(Task 6), a rule-match total that was not measured (Task 7), an include cache shared between hooked and unhooked runs (Task 9).
Task 8 found F1 (§8); Task 12's manual check found the hidden error tooltips (§8).

## 8. Deviations and rulings

- **One compiler hook, upstream sign-off needed.** Spec §2 allows the additive hook in `XSharpPreprocessor.cs` and the static
  keyword tables in `XSharpLexerCode.cs`; like OI-216 it needs the upstream developers' agreement before a merge to dev
  (OI-251). Without the hook the preprocessor runs as before (G5 proof in §2).
- **Task 6b added** (not in the plan): the new parser's diagnostic list had no VS consumer, so G4's squiggle could not appear.
  `DirectiveErrorTags` tags only the broken-directive codes (ledger ruling).
- **Tooltip fix (`2ca84a7ddb`), a small upstream behaviour change.** `XSharpQuickInfoSource.GetQuickInfoItemAsync` called
  `session.DismissAsync()` on its three "nothing to show" paths, which dismisses the whole async QuickInfo session including the
  platform's error-tag tooltip. That hid the tooltip of every error squiggle (also the build's) and was the reason the
  include-not-found squiggle had no tooltip. The three calls now return `null`; the dismiss for the debugger / `DisableQuickInfo`
  case stays. Other providers' tooltips now survive an X# "nothing to show". This is outside the spec's file set (a
  LanguageService file, named by the ruling) and changes behaviour on the old path and with the switch off too; a three-line revert.
- **Preprocessor wins over the brief** where they differ (as in OI-145): neutralized include lines change include token types
  against `XSharpLexer` on purpose; `Services_IncludeTokens_SameAsLexer` checks the difference is exactly the broken lines.
- **Today's include cache is dialect-agnostic** (`PPIncludeFile` keyed by file name): an include lexed first in one dialect is
  reused for every dialect in the process. The all-dialects udc-parity process therefore shows 12 spurious FoxPro differences
  (files including one runtime header); the gate runs one process per dialect, where it is 0. The native partition is per lexing
  options and correct. Not changed (compiler behaviour, OI-251 note).
- **Rule-set / match cache keys exclude the lexer kind** (Task 4 ruling): the switch is fixed per session and parity is gated.
- **F1 (stage 1 regression, found by Task 8, fixed in Task 10).** With the switch on, a file that includes a header with a bare
  active `#line` made the UDC file-layer build throw in `XSharpPreprocessor.doLineDirective`; 18 "UDC rules … failed" log lines
  per session. Cause: the file layer's preprocessor still lexed the header with ANTLR. Fixed by the services' include
  neutralization, with a test through `XsUdcRuleSets.BuildFile`. Task 12: 0 such lines (Task 8: 18). The 18 lines were one per
  installed version (the classifier logs the first failure per `TreeTokenSource`), not a latch bug.
- **Ledger rulings that shaped the work:** Task 6b added; the include-cache partition fixed in the hook task rather than
  deferred; the `#include`-line mapping of a broken include line uses the position of the last token read from the document
  stream, which relies on the preprocessor reading its input only through `Get` (a heuristic, OI-258); the Diff gate failure
  and the rule-set slowdown are open items, not blockers (OI-255, OI-256); VS deploys to the Exp hive were approved in advance
  by the user ("braucst nicht fragen", 2026-11-15).
- **Manual check, user, 2026-11-17 (Exp, hive deploy verified by hash, 215 LS tests).** F1 gone; `antlrlex=0` everywhere in VS;
  G4 squiggles including the whole-line squiggle on the include-not-found `#include` line; tooltip fix in place; the tooltip
  shows **once** (no duplicate with the build's include-not-found error, which settles the Task 6b minor "possible duplicate
  squiggle"); quick info, parameter info and completion work with the switch on and with it off (on `Upper` and on a project
  type). Brake mode (Disable Entity Parsing ticked in the options dialog) shows no directive squiggles: by design (the brake
  never parses; pinned by `DirectiveErrorTagsTests.LexOnlySource_NoDirectiveTags`), which also explained one "missing squiggle"
  report in that session (F3, not a bug).
- **Evidence kept local:** the VS run logs, screenshots and scratch solutions of Tasks 8 and 12 are in the scratchpad; only
  counts and times are committed.

## 9. Not verified

- Release VS numbers: both VS checks ran on a Debug deploy; only the on / off comparison within a deploy is meaningful.
- The .NET Framework branches of the invalid-include-path case (`XsNativeIncludes`, `XsPpBrokenLines`, header name) run on no
  test host here (the Syntax tests run on net9; the skip is `BrokenLine_IncludePathInvalid_OnlyLineDropped`).
- How often the second preprocessor run for an include with broken lines happens (light include cache hit): no counter exists;
  proxy: no `#line` / `#pragma x(` line in any corpus header or program, `brokendirective` 0 on the repo and both bases.
- Gate 0 and the cold rule-set figure are single or five-run medians on a workstation with E-cores; pins were reset 0 to 2 times
  per run, counted.
- Cause of the Diff gate failure (hypothesis only) and of the rule-set slowdown (not profiled).
- Header edits reaching an open includer (OI-253): partly observed, not fixed.
- Nothing is pushed or merged; the upstream review of the hook is open.
- Not seen again: the Exp instance that hung once on 2026-11-17 08:08 (OI-259), no dump.

## 10. New and changed open items

OI-238 and OI-239 **done**. New: OI-250 (the `XSharp.VSParser` lexer sites), OI-251 (the hook needs upstream sign-off),
OI-252 (the compiler's behaviour on the G4 shapes), OI-253 (stale include squiggles), OI-254 (latched UDC rule-set failure
not cleared when the include is fixed), OI-255 (cold rule-set build +36%), OI-256 (Diff gate FAIL independent of the switch),
OI-257 (`Diagnostic.Code` 0 for XS9150 to XS9152), OI-258 (deferred minors), OI-259 (Exp hang once, note). Next free ID: OI-260.
