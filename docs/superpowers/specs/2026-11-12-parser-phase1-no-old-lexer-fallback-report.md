# Phase 1 IDE Integration, No Old-Lexer Fallback on the New Path (OI-159, OI-219) — Report

| | |
|---|---|
| **Items** | OI-159, OI-219 (`../open-items.md`); touches OI-127 (the stack guard stays as a backstop) |
| **Spec** | `2026-11-12-parser-phase1-no-old-lexer-fallback-design.md` (approved 2026-11-12, decisions N1–N8, failure paths F1–F8) |
| **Plan** | `../plans/2026-11-12-parser-phase1-no-old-lexer-fallback.md` (7 tasks) |
| **Branch** | local `feature/parser-phase1-diff`, `aec66dff30..4d6d78419c` (§2), plus the docs commit; not pushed |
| **Evidence** | Task reports, reviews and VS run material in `.superpowers/sdd/2026-11-12-parser-phase1-no-old-lexer-fallback/` (local, not committed): `task-N-report.md`, `task-N-review.md`, `task-6-vs-report.md`, `gate0-task1.txt`, `run/`, `vs/`; counts and times only |
| **Status** | Done 2026-11-12: with the option on, the old lexer and XsParser are not reachable from the new path's failure paths, from the token source before the first install, or from the lazy whole-file list; deep nesting parses (shared budget of 100 levels); a file the new parser crashes on keeps its last good model and gets lexer-only colors; compiler output unchanged; the "last good model after a later failure" case and the recovery were checked in VS in the final review round (§5.3); **not VS-verified**: XS9002 on a too-deep member (§8); new items OI-224 to OI-233 (§9) |

## 1. Summary

**The new path no longer reads the old lexer when something fails.** After OI-181 / OI-191 the old lexer was left in the
safety nets of the new path (XsParser fallback, `SwitchToLexer`, the line fallback, the token source before the first
install, the lazy whole-file list, the bridge's crash case). This step replaced each of them by the new parser's own
lexer, and made the most likely failure, deep nesting, no failure at all.

- **Parser (N2, N4).** One shared nesting budget of 100 levels across all kinds (blocks, expressions, parentheses,
  codeblocks and lambdas, generics, namespaces and types). Beyond it the member keeps its header and its entity, the rest of
  the member becomes skipped tokens with one diagnostic (XS9002, "nesting deeper than 100 levels; the rest of this member is
  not parsed"), and the file goes on at the next member. Deterministic, thread- and build-independent; incremental parse
  equals full parse. The OI-127 stack guard stays as the backstop.
- **Lexer-only source (N1, N3).** `XsIdeDocument.LexOnly` gives a token-only view from the new lexer (preprocessor and
  excluded regions included, no parser); `TreeTokenSource.LexOnly` wraps it as an `IXsTokenSource`. UDC words are marked only
  when the rule set is already cached, never built.
- **Classifier (F1–F4, F7, F8).** A failed version installs the lexer-only source and applies no model (the last good model
  stays, N6; a failure inside convert/apply is not rolled back, N8); `StayOnOldParser` is gone (every version is tried
  again); `SwitchToLexer` and the line fallback use the new lexer; before the first install and for the lazy whole-file list
  the new lexer is used too.
- **Code model walker (F5).** A failed `TryNewParser` keeps the file's entities; neither `SourceWalker.Lex` nor XsParser runs.
  `XProject.GetGlobalMembers` returns NULL for a walker without entities (found by the review of Task 5); since the final
  review (I2) only when the walker uses the new parser, so the option-off path is unchanged.
- **Bridge (F6, OI-219).** `TokenBridge.Lex` / `TreeTokenSource.WholeFile` take the whole-file list from the lexer-only
  source when the parse gives no token view; Find All References searches the file, signature help no longer throws.
- **Counters and logs.** New `lexonly=` field in the parse log line, `TokenSeamCounters.LexOnly`, `Colors source=lexonly`
  and `ParseAsync lexonly ... model kept` lines, `lexOnly` in the Bench's VS log analysis.

## 2. Commits (local, not pushed)

| Commit | Task | Content |
|---|---|---|
| `aec66dff30` | spec | Design |
| `0f062808de` | plan | Implementation plan |
| `fb65db51ae` | T1 | Shared nesting budget of 100 levels in the new parser (OI-159) |
| `17e02f9e5b` | T2 | Lexer-only token view (`XsIdeDocument.LexOnly`, `XsSyntaxTree.LexOnly`) |
| `bfb7f3ccc9` | T3 | Lexer-only source and the bridge fallback (F6, OI-219), counter, `CalculateCommaPosition` overload |
| `260106ee9f` | T4 | Classifier without the old lexer and XsParser on the new path (F1–F4, F7, F8) |
| `3edba80d52` | T5 | Code model walker keeps the last good entities (F5) |
| `94dc7c3041` | T5 fix | `GetGlobalMembers` returns no result when the new parser failed on the source |
| `4d6d78419c` | T6 | `lexonly` field in the VS log analysis (Bench) |
| `a4add72429` | final review | `GetGlobalMembers` guards on the new parser only (I2), `DepthLimit_Linear` without a wall clock (M1); then these doc corrections |

All reviews: spec compliant, no Critical. Task 5's review found one Important (`XProject.GetGlobalMembers` unguarded on an
empty entity list), fixed in `94dc7c3041`; Tasks 1–4 and 6 had 0 Important.

## 3. Outcome per verification criterion (spec §6)

| # | Criterion | Result | Evidence |
|---|---|---|---|
| 1 | Unit tests: deep nesting of each kind and mixed kinds at 99/100/101/1,000/10,000 levels on a 1 MB thread; no crash, diagnostic beyond the limit, next member intact, linear time; full equals incremental | **Met** | T1: `DepthLimit_*` and the changed OI-127 facade tests (62 in `DeepExpressionTests`, 105 new cases overall); RED 48 failures before, GREEN after; boundary test pins level 100 = no diagnostic, 101 = one |
| 1 | F1, F3, F4, F5, F6 with a forced failure; F7, F8 on the new path: no old-lexer call, last good model kept, lexer-only colors | **Met** (unit tests for the parts below; F1's buffer half by the VS check) | T3: `WholeFile_ParseCrash_UsesLexOnly`, `SignatureHelp_ParseCrash_NoThrow`, `LexOnlySource_*`; T4: `NewPathFallbackTests` (5, the static helpers `NewPathSources` / `IdeDocumentState`, not the classifier's choice to apply nothing); T5: `SourceWalkerFallbackTests` (3, the code model walker). The classifier's F1 wiring (no apply on a failed version, the last good model kept, the next good version applied) rests on reading plus the VS check of §5.3 (final review I1); F7/F8 wiring by reading plus the VS counters (review T4 M4) |
| 2 | Gate and Gate 0 green; `baseline.tsv` unchanged on the repo corpus and both external bases | **Met with one item** | Repo gate PASS; external base A PASS; external base B: one in-scope mismatch, not caused by this branch (§4.2, OI-228); Gate 0 p95 2.901 ms (< 10); `baseline.tsv` untouched |
| 3 | Compiler tests: `LogBroken.Log` byte-identical, `LogFixed.Log` compile lines identical | **Met** | Compared against the 2026-11-11 reference logs (ruling R3, §7); 2,103 lines identical |
| 4 | VS, option on: open, typing, CompleteWord, ParameterInfo, FormatDocument, Find All References, a forced-failure file, a deeply nested file; `oldlex` / `lazylex` 0; failure counted; colors present; last good model kept | **Met, with the gaps of §8** | `task-6-vs-report.md`: on1 to on3 (§5) |
| 5 | VS, option off: old path's behaviour and log lines unchanged | **Met** | off1, off2 (§5); log strings unchanged in git. The `GetGlobalMembers` guards of `94dc7c3041` also changed the option-off path (an exception became "not found"); the final review (I2) gated them on the new parser, so `git diff 013adcdc38` shows option off unchanged there (§6 F-I2) |
| 6 | Report, open items updated (OI-159, OI-219 done; new items from OI-224), committed locally | **Met** | this report and `../open-items.md` |

## 4. Measurements

### 4.1 Tests

| Suite | Result |
|---|---|
| `XSharpSyntax.Tests` (Debug) | 11,634 passed, 0 failed (11,522 before the step, +105 in T1, +6 in T2, +1 in T6); re-run after the final review fixes: 11,634 passed |
| `XSharpSyntax.Tests` (Release, as CI runs it) | 11,634 passed, 0 failed (final review round, M1) |
| `LanguageService.Tests` (net48) | 188 passed, 0 failed (174 before the step: +6 T3, +5 T4, +3 T5); re-run after the final review fixes: 188 passed |
| Compiler tests (`runtests.cmd`, Release compiler) | exit 0, 6 m 24 s |

The 32 files the compiler tests leave in `src\CompilerTests` were deleted; `git status` showed only `schema-sample.json` and
`.claude/` (both never committed).

### 4.2 Gate (T6, on `4d6d78419c`)

| Corpus | Files | Crashes old / new | Mismatches | Result |
|---|---|---|---|---|
| Repo | 2,356 | 0 / 0 | 1,736 (all `xsparser:*`; against baseline: new 0, changed 0, fixed 0, stale 0); oracle 1 disagreement (allowlisted) | PASS |
| External base A | 4,196 | 0 / 0 | 1,294, all `xsparser:*`; U 0, V 0, oracle 0 | PASS |
| External base B | 45,709 | 0 / 0 | 24,824, of which **1** unattributed; U 0, V 0, oracle 0 | FAIL on the gate view by that one item |

The one item on base B: a class's doc comment text keeps a second U+FEFF where the old side drops it. The only candidate
is the corpus: the file it comes from starts with two byte order marks and was modified on 2026-11-11, after the last run
with 0 non-`xsparser` mismatches for that base (2026-10-31, OI-130). The branch diff `0f062808de..HEAD` contains no hunk
that touches BOM, U+FEFF or XML-comment handling (searched). The attribution is **inferred, not proven**; it is OI-228.

### 4.3 Gate 0 (keystroke, net48, with diagnostics, Release, pinned `--affinity FFFF`, seed 4711)

| Run | p50 | p95 | Note |
|---|---|---|---|
| Before the step | – | 3.052 ms | |
| After T1 (`fb65db51ae`, checkpoint, T1 M1) | 0.291 | 3.081 ms | within noise |
| After T6 (`4d6d78419c`, final) | 0.288 | **2.901 ms** | mean 1.275, max 101.6, 43 edits over 10 ms; threshold 10 ms met |

The T1 checkpoint was taken early because the budget adds a frame per sub-expression and a state snapshot per member.

### 4.4 Compiler output

Release `Compiler.slnx` built (exit 0), `runtests.cmd` run. `LogBroken.Log` is byte-identical to the reference,
`LogFixed.Log` compile and exit-code lines (2,103) are identical. The compiler does not compile `XSharpSyntax\**`; the
check confirms it (ruling R3: against the logs of the 2026-11-11 09:01 run, which came from the re-check of `8e38bb6f88`,
the only non-docs commit after `013adcdc38`; no checkout was switched).

## 5. VS check (Exp, Debug deploy with the user's OK 2026-11-12)

Setup: `XSharpSyntax.Ide` then `ProjectPackage2022` Debug, deployed to `17.0_1333e1baExp` (hive hashes of the deployed
assemblies equal the build output, re-checked after the last run; manifest not rewritten). A synthetic solution (`Replay.sln`,
project `CheckVO`, VO dialect) with a small checklist file, a file the hook forces to fail (`XSHARP_FORCE_NEW_PARSER_FAILURE`),
and a generated file with 1,000 nested IF levels. Runs: on1, on2, on3 (option on), off1, off2 (option off); every run
ended with `DTE.Quit`, the user's own VS instance was untouched.

### 5.1 Option on

| Command | Healthy file | Forced-failure file | 1,000-level file |
|---|---|---|---|
| Open | new parser, colors from the tree, model applied, `oldlex` 0, `lazylex` 0, `lexonly` 0 | `Colors source=lexonly ... first failed version`, `model kept`, colors present, no outlining, dropdowns empty | parsed on the new path in 57 ms, no crash, model applied, colors present |
| Typing | all versions incremental new parser, `oldlex`/`lazylex`/`lexonly` 0 | every version counted once as `lexonly` (121 to 122 lines), no old-parser line | v=3..62 new parser, `lexonly` constant |
| CompleteWord, ParameterInfo | sessions start, no exception | same, no exception | same; signature found |
| FormatDocument | identical to option off | one blank line differs (Deviation 1) | identical to option off; 46 ms against 4,757 ms off |
| Find All References | via the bridge, `failed 0`; forced file's call found as unresolved (Deviation 2) | none inside it (Deviation 2) | hits 2, `failed 0` |

| Run | oldlex | lazylex (max) | lexOnly | from the forced file | `old parser` lines |
|---|---|---|---|---|---|
| on1 | 0 | 0 | 121 | 121 | 0 |
| on2 | 0 | 0 | 122 | 122 | 0 |
| on3 | 0 | 0 | 122 | 122 | 0 |

`lexonly` changed only on lines of the forced buffer. F7 did not count for the healthy buffers. No exception from the
language service in any run except the forced `ForceNewParserFailure` and the DB race of §6 (OI-229).

### 5.2 Option off

`old parser v=` / `ManualParse` / `walk old` lines only, no `new parser` line, no `lexonly` field, no `Colors source=` line;
Find All References `lex=old`; FormatDocument text identical to option on for the two healthy files. The old-path log strings
are unchanged by the branch (`git diff 013adcdc38 HEAD -- src/VisualStudio` has no hunk on them). Compared against this
branch's own option-off build, not a pre-branch build.

### 5.3 Last good model after a later failure, and recovery (final review I1)

Same hive deploy as §5 (checked before the run with ilspycmd: the hive's `XSharp.LanguageService2022.dll` has
`InstallLexOnlySource` and the `ParseAsync lexonly v=… model kept` string, `XSharp.Syntax.Ide.dll` has
`XsIdeDocument.LexOnly`; no LanguageService, CodeModel or Syntax source changed between `4d6d78419c` and the run). Option
on, no forced-failure hook, the healthy checklist file. Steps: good versions (typing, v=3..20, incremental new parser); then
one paste of a field whose type is a dotted name of 10,000 parts (`EXPORT oDeep AS a.a.….a`, 19,999 characters) into the
class (OI-224: the adapter's recursive `TypeNodeText` throws `InsufficientExecutionStackException`); then more typing in
another member while the field is there; then the line deleted and more typing.

| Phase | Log | Dropdowns (caret in `Init`, `Score`, `UseCustomer`; item lists) |
|---|---|---|
| Good (v=2..20) | `new parser`, `Colors source=tree`, `oldlex` 0, `lexonly` 0 | `Customer` / `Init(STRING) AS USUAL`, `Customer` / `Score() AS INT`, `(Global Scope)` / `UseCustomer() AS INT`; types `(Global Scope) \| Customer` |
| Failing (v=21..42) | v=21: `Colors source=lexonly … first failed version`, cause `InsufficientExecutionStackException` in `XsParserConventions.TypeNodeText`; every failed version `ParseAsync lexonly v=N model kept` (21 lines, `lexonly` 1 → 22; v=24 superseded), no `new parser` line; the walker's F5 line `SourceWalker new parser fallback` once | unchanged in all three positions, also after the typing in `Score`; item lists unchanged; colors, outlining and separators present (screenshot) |
| Recovered (v=43 on) | v=43: `Colors source=tree incremental=False … repaint=all` and `ParseAsync new parser v=43` (full parse, model applied); v=44.. incremental again; `lexonly` stays 22 | as in the good phase |

Whole run: `oldlex` 0 and `lazylex` 0 on every line (96 `lazylex` fields), 0 `old parser` / `ManualParse` lines, no ERR line
except the environmental clipboard lines. The devenv was started and closed by the driver (`DTE.Quit`, exit 0);
`EditorSettings.json` restored (hash-equal). A first attempt with the same name as a LOCAL type inside a function body
did not fail the classifier: the adapter does not render local types, only the code model walker failed (F5, entities kept),
so the trigger has to be in an entity's signature.

## 6. Deviations and rulings

| ID | Topic | Ruling | Cost if wrong |
|---|---|---|---|
| R1 | `LexOnly_RunsNoParser` has no parser counter | Asserts the tree has only the token containers (no member or statement nodes) | A weaker test |
| R2 | No hook to force a crash in `WholeFile` | Internal test seam `TreeTokenSource.ParseForTests` (null in production) | A small internal seam |
| R3 | Compiler comparison against a run on `013adcdc38` | Against the 2026-11-11 reference logs; no checkout switching | A false diff |
| T1-C1 | The brief put the skipped text on the next token | Stays inside the member (body's last token): otherwise an incremental edit finds the next member as the edited one and incremental differs from full | A different node shape |
| T1-C2 | Nested types beyond 100 levels | One diagnostic per extra type line, linear, no crash; OI-225 | Noisy diagnostics on synthetic input |
| T1-C3 | Dotted chains (N7) still reach the stack guard | With the budget they crash in the adapter's `TypeNodeText` (N1 covers it); OI-224 | A crash instead of a model on 10,000-part names |
| T1-C4 | Skim mode gives no depth diagnostic | Accepted (walker mode reports no body diagnostics) | None |
| T1-C5 | Cost of the budget | Gate 0 checkpoint after T1 (§4.3) | – |
| T4-C1 | `XDocument.GetTokensInSingleLine` has no caller | Left; removal is hygiene, OI-226 | None |
| T4-C2 | `XSHARP_COLOR_DUMP` (developer env var) lexes with the old lexer | Accepted, named here: the claim "unreachable" has this one exception; OI-226 | None |
| T4-C3 | F8 counts as `bridgelex` too | Accepted (it is a bridge lex) | – |
| T4-C4 | Analyzer regex loses `buffer=` until T6 | T6 fixed it | – |
| – | `SourceKind.OldLexer` not added (controller ruling) | After T4 nothing on the new path installs an old-lexer source; the option-off path does not use `InstalledSource` | – |
| T6-C1 | Base B: one mismatch (§4.2) | Corpus change, not this branch; stated as inferred; OI-228 | A doc-comment text regression on double-BOM files, visible only in quick info |
| T6-V1 | A buffer whose **first** version fails has no model: empty dropdowns although the DB holds the entities, FormatDocument indent differs by one blank line, Find All References inside it finds nothing, from elsewhere it counts the file's call as late-bound | Accepted: spec N1 / Review Focus 3 say the model stays empty when no good version exists, and real failures are crashes only; proposal in OI-227 | Degraded editing on a crashing file only |
| T6-V2 | XS9002 and "last good model after a later failure" are not VS-verified | XS9002 rests on the unit tests of T1 (§8). The later-failure case was not covered by unit tests (the final review, I1, corrected this row): it was checked in VS in the final review round with a real crash after good versions (§5.3) | A VS-only difference in the diagnostic |
| T6-V3 | `UNIQUE constraint failed: IncludeFilesPerFile` once in five runs | Not this branch's code; OI-229 | – |
| T1 M3 | **Deviation from spec §4.1:** XS9002 sits at the first token of the too-deep body or member (`CreateTooDeep`), not at the token where the limit was hit (`NestingTooDeepException.TokenIndex` is carried but unused) | Accepted: the IDE shows no new-parser diagnostics, so there is no user effect today; OI-233 | A less precise squiggle once the IDE shows these diagnostics |
| T4 M7 | **Deviation from spec §1.3:** a lexer exception in F1 keeps the previous install, so the failed version shows the previous version's colors shifted onto it and is not counted, where the spec says "the version has no colors (counted)" | Accepted: shifted colors are friendlier than none; OI-232 (4) | Wrong colors on a version whose lexer also throws |
| F-I2 | `XProject.GetGlobalMembers`' guards (`94dc7c3041`) also applied with the option off (an empty entity list or a first entity without a parent type returned NULL instead of throwing) | Final review: gated on `walker:UsesNewParser()`, so the option-off path is as at `013adcdc38` (spec §1.4); the test now adds the file to the project so that the new parser really runs and fails; applying the guard for both parsers is a proposal in OI-232 (7) | Option off keeps the pre-existing throw on an empty list |
| F-M1 | `DepthLimit_Linear` asserted a 500 ms wall clock, run in Debug only; CI runs the suite in Release on hosted runners | Final review: asserts the growth from 1,000 to 10,000 levels (best of three each, ratio < 40; linear is about 10, the old quadratic behaviour about 100) instead of a wall clock; the suite was run in Release too (§4.1) | A ratio test is noisier on very short times; the best-of-three keeps it stable |

Clipboard ERR lines (`AllowPasteCommand`) are environmental and not recorded as an item. Final-review-style minors are in
OI-230 to OI-233.

## 7. Known facts about the failure paths after this step

- With the option on and a dialect the new parser supports, `oldlex` and `lazylex` are 0 everywhere, the failure paths
  included, except: (a) `XSHARP_COLOR_DUMP` (developer tool), (b) `ColorsFromParse()` false (`DisableEntityParsing` or
  `DisableSyntaxHighlighting`, OI-231; with `DisableSyntaxHighlighting` the line lex of `XDocument.OldPathTokenSource` is not
  counted as `oldlex`, so a 0 there proves nothing), (c) `XDocument.GetTokensInSingleLine` (no caller). The goal "the old
  lexer is unreachable with the option on" is therefore met for every path a user can trigger except (b), which is named as
  OI-231 (to close before the old lexer is removed).
- **`lazylex` no longer means "old lexer".** It counts whole-file materializations (`MaterializeTokens`) on either path; F8
  now materializes through the bridge with the new lexer, so with the option on `lazylex` can be non-zero without any
  old-lexer read (it was 0 in every VS run). Only with the option off does it mean an old-lexer read. This corrects spec
  §4.6 ("can only be non-zero with the option off"); `oldlex` is the counter that proves the absence of old-lexer reads.
- The kept model after a failed version is not shifted to the new snapshot (N6); regions of the failed version's lexer and the
  last good parser regions are compared in one stack (OI-232).
- Per N8 a failure during convert or apply is counted, logged and switches the colors, but does not roll the half-applied
  model back.

## 8. Not verified in VS

- **XS9002 on the too-deep member**: the X# IDE shows no new-parser diagnostics (status bar "No issues found", the error
  list returned nothing). In VS it is verified only that the 1,000-level file parses on the new path without a crash. The
  diagnostic rests on the unit tests.
- **The last good model after a later failure** is no longer in this list: verified in the final review round (§5.3) with a real adapter crash after
  good versions (the per-file hook of T6 fails every version, so T6 could only observe the first-version case).
- Typing went through `TextSelection.Insert` per character, not the type-char command chain; auto-triggered completion was not
  exercised. CompleteWord and ParameterInfo were checked by log lines and the absence of exceptions, not by list content.
- Colors were checked by screenshots, not by a classification comparison.
- Option off against a pre-branch build. The VS 2019 project (`LanguageService.csproj`) was compiled once in the final review
  round (Debug, Platform=AnyCPU, compile only, exit 0, 0 errors; no VSIX, no deploy, no manifest rewritten); it was not run in
  VS 2019.

## 9. Open items

`../open-items.md` (next free ID OI-234):

- **OI-159** done (`fb65db51ae`, `17e02f9e5b`, `bfb7f3ccc9`, `260106ee9f`, `3edba80d52`, `94dc7c3041`).
- **OI-219** done (`bfb7f3ccc9`).
- **New:** OI-224 flat and dotted chains still reach the stack guard (N7); OI-225 nested types beyond 100 levels give one
  diagnostic per extra line; OI-226 `XDocument.GetTokensInSingleLine` has no caller, `XSHARP_COLOR_DUMP` uses the old lexer;
  OI-227 a buffer whose first version fails has no model; OI-228 a second U+FEFF in a doc comment on one external base;
  OI-229 `IncludeFilesPerFile` UNIQUE race; OI-230 `NestingTooDeepException` can escape from look-ahead in the catch
  handlers; OI-231 the old lexer is still reachable with the option on when entity parsing is disabled; OI-232 follow-ups of
  the failure path in the classifier; OI-233 the parked minors of Tasks 1 to 5 and 6.
