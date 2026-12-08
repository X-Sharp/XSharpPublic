# Phase 1 IDE Integration, Verified UDC Marking on the New Path (OI-182, OI-030 option b) — Report

| | |
|---|---|
| **Items** | OI-182, OI-030 option (b) (`../open-items.md`); the new-path part of OI-031 and the B5 restriction of increment B |
| **Spec** | `2026-11-07-parser-phase1-udc-rule-match-design.md` (approved 2026-11-07, decisions U1–U5, calls §7; dated notes 2026-11-08 under §3.2 and §3.3, §8.1) |
| **Plan** | `../plans/2026-11-07-parser-phase1-udc-rule-match.md` (11 tasks) |
| **Branch** | local `feature/parser-phase1-diff`, `abd6b7d28a..5dd366e1cb` (13 commits, §2), plus the docs commit; not pushed |
| **Evidence** | `phase1-evidence/udc-rule-match/`: `parity-runs.md` (compiler-unchanged checks, area `udc`, colorseam, consumer corpus test, chains, build and match times, offline replay harness), `vs-runs.md` (scripted session, both replay pairs), `udc-rules-timing-task2.json` / `-task3.json` (bench output), `session-on-analysis.json`, `replay-task10-analysis.json`, `replay-r1-fix-analysis.json`, `replay-r1-fix-colors-nocheck.txt`; counts and times only |
| **Status** | Done 2026-11-08: one UDC matcher (the compiler's rule match in a rules-only / match mode) serves the one-line lex, Goto Definition / quick info and the colors; `udclex` is gone, the old lexer is not called on the new path except by Find All References (OI-181); parity `other` 0 on the fixtures, the repo corpus and both external bases; compiler output unchanged; Gate 1 step total met within run spread; **the new colors miss their target by about 1 ms (ruling T10-R7, OI-192)**; **the manual check by the user (Task 10 Step 5) was not done** (§7); new items OI-191 to OI-200 (§10) |

## 1. Summary

**The new path no longer asks the old lexer which words are UDC keywords.** A rule set (standard header, includes and the
file's own directives, with the state per directive ordinal) is built by the XCA preprocessor in a new rules-only mode
and cached per key; a match mode runs the compiler's own translate / command pipeline for one statement and reports the
source tokens a rule matched, exactly as the VSParser build marks them. The one-line lex (format-on-type, completion,
parameter info), the synthetic tokens' `UDCLocation` / `UDCType` (Goto Definition, quick info) and the colors all read
this matcher (U1). The B6 bridge (`udcLexer`, `UdcWordsOf`, `CountedUdcLexer`, `udclex=`) is removed; after a
`SwitchToLexer` the line lexes count as `oldlex`.

**The marks are the old whole-file lex's marks.** Per statement the matcher equals the VSParser whole-file lex on the
IDE fixtures (22 marks), the FoxPro fixtures (14) and the repo corpus (4,133 marks in 282,647 statements); the two
external VO code bases have no UDC rules and show 0 false marks over about 5.5 million statements. The colorseam
`udc-wordlist` class is 0 everywhere (repo colors equal in 2,356 of 2,356 files, before 2,219), the B5 `udc-location`
difference of the consumer test went from 248 to 0, and the chains compare marks, type and rule location on 1.79 million
changed lines without a failure.

**The compiler is unchanged.** Its preprocessor output (`.ppo`, token dump, errors) is identical on 7,356 files and the
compiler tests give the same results, checked after every task that touched the shared preprocessor.

**The Gate 1 step total holds, the new colors are about 1 ms slower.** The first Release replay (Task 10) showed the new
colors 13 times slower (18.91 / 33.76 ms): every version re-matched every statement it touched. A match cache per rule
set (ruling T10-R1, `5dd366e1cb`) brought them to 2.47 / 3.65 ms against the target 1.45 / 2.28 ms; the step total is
11.28 / 26.99 ms against 11.36 / 26.09 ms (met within run spread). The remaining gap was accepted (ruling T10-R7) and is
OI-192; the old path's colors still cost 46.72 ms at p50.

| Criterion | Measure | Result | Verdict |
|---|---|---|---|
| §5.1 matcher vs old whole-file lex | area `udc`, `other` per statement | 0 on IDE (75 files), FoxPro (21), repo (2,356), base A (4,193), base B (45,687) | met |
| §5.1 one-line lex vs `LexLineAlone` | `lexline.other`; `lexline.file-rules` reported | other 0 everywhere; file-rules repo 1,110 (65 files), IDE 5, all with a file rule source | met (reported, all explained) |
| §5.1 colors | colorseam `udc-wordlist` | 0 on every corpus (increment B: 835 in Core / VO repo files) | met |
| §5.1 Goto / quick info | fixture tests per `PPUDCType` (kind, file, line, column, name) | 7 directive types and 3 header dialects equal; consumer test B5 248 → 0 | met (interval: F13, OI-198) |
| §5.1 compiler unchanged | `--pp-dump` SHA-256, compiler tests | 0 of 7,356 files differ; compiler test lines identical (Tasks 1, 3, 9) | met |
| §5.2 Gate 0 | `--gate`, `baseline.tsv` | PASS, unchanged (Tasks 2, 3, 4, 9, R1) | met |
| §5.2 rule set build | targets of plan Task 2 Step 5 | header ≤ 84.4 ms (≤ 150), file layer p95 0.40 ms (≤ 10), `Of` p95 0.042 ms (≤ 0.3) | met |
| §5.2 match per statement | p95 "well under 1 ms" (plan: ≤ 0.5) | repo 0.071 ms | met |
| §5.2 Gate 1 step total | Release replay vs 11.36 / 26.09 ms | 11.28 / 26.99 ms (R1 fix) | met within run spread |
| §5.2 new colors | Release replay without check versions vs 1.45 / 2.28 ms | 2.47 / 3.65 ms (R1 fix; Task 10: 18.91 / 33.76) | **missed, accepted (T10-R7, OI-192)** |
| §5.3 VS, old lexer | `udclex` field; `oldlex` per command | no `udclex`; `oldlex` 0 except Find All References (1 / 3 per call, OI-181); 0 over 10,201 replay versions | met |
| §5.3 VS, fallback | `udcfallback − udcpending`; `udcbuild` on the UI thread | 0; 0 synchronous builds | met as ruled (T10-R2) |
| §5.3 VS, Goto / quick info | defining rule per dialect (Core, VO, FoxPro, XPP), header and own | Goto lands on the rule line in all four dialects; pseudo-function `#define` does nothing in both modes (OI-194); quick info ran, content not readable | met for Goto; quick info by hand open |
| §5.3 VS, option off | no `XSharp.Syntax.Ide`, same commands | met | met |
| §5.3 manual check by the user | | **not done** (§7) | open |

## 2. What was built

| Task | Commits | What |
|---|---|---|
| 1 | `765d187b03` | XCA: `PPRule.Matches(…, out matchedTokens)`, the VSParser marking moved into `MarkUdcKeywords` (compiled in both builds, the location lines VSParser only; pre-flight F10), `FirstMatchToken`, `Ordinal` / `InMainFile`, `FindMatchingRule(…, maxOrdinal)`, `PPRuleDictionary.Clone()`. Bench `--pp-dump` for the compiler-unchanged check. |
| 2 | `ba4b25bd34`, `0e057ef9b5` | XCA: `PPMode` (Compiler, RulesOnly, Match) with a start state; `XsUdcDirectives` (directive texts and the tree walk, F11), `XsUdcRuleSet` (header and file layer, `DefinesAt(ordinal)`, own-rule lines), `XsUdcRuleSets` (header key with the resolved standard header, file key over all directive texts, bounded tables, include checks); `IdeParseResult.DirectiveStarts`. Bench `--udc-rules`. Fix round: the header key names the nested includes per folder (a folder-local `CustomDefs.xh`). |
| 3 | `9e1ecfa7f9` | XCA match mode (`MatchObserver`, `MaxRuleOrdinal`, directive lines not run, `MaxMatchPasses` 256) and `XsUdcMatcher`; Ide facade `UdcDocumentRules` (`Of(result)`, `Of(view)` (F4), `EnsureBuilt`, `OrdinalAt`, `Match`), `UdcMatch`, `UdcRuleLocation`, `UdcBuildInfo`; internal `FaultForTests` (F6). Expectations taken from a VSParser oracle run. |
| 4 | `08a8f64d6b` | `IdeTokenView.TryGetUdcStatement` (statement = `;` continuation lines; text, excluded, directive, comment lines skipped; `PP_ENDTEXT` added from a corpus finding); colorseam area `udc` (matcher vs the old whole-file lex per statement), cause `skipped-statement`, build and match timing, pass-limit counter (`UdcDocumentRules.MatchPassLimitHits`, public: the Color assembly is signed with another key). |
| 5 | `5c9de962a3` | The one-line lex on the matcher (`IdeTokenView.LexLine(…, rules, onFallback)`, `TreeTokenSource.LexText` with a synchronous, counted build); the B6 bridge removed; `TokenSeamCounters` `UdcBuild`, `UdcBuildMs`, `UdcFallback`, `UdcPending`; `SnapshotTokenSource(lineLexIsOld)` so the `SwitchToLexer` line lexes count once as `oldlex` (F2); IVT to `XSharp.LanguageService.Tests`. |
| 6 | `795434f583` | `IdeTokenView.WithUdcRules` (matcher view, statement match cache per view), `UdcRuleAt`, `LexLine(…, out matches)`; `SyntheticTokens.Create(…, udcLocation, udcType)` and `RuleToken` (F13: `XSharpToken`, no offset); B5 lifted, `XSharpLookup` unchanged; `SeamFixtures` use one document path (F12). |
| 7 | `2b2888b2db`, `2af03665dd` | Colors from the matcher: `TreeTokenSource` wraps the view when the rules are built (F5), otherwise it is pending (word list, counted) and `StartUdcBuild` builds in the background; the classifier swaps the matcher source in (`SwapUdcSource`, CAS) and repaints the painted lines; a matcher view over unbuilt rules caches nothing. Fix round: only painted lines are pending (`NotePainted`, I1), a `SwitchToLexer` replacement is carried over (M1), `ColorCore.LineRanges`. |
| 8 | `bfbdcfc7c5` | Log fields `udcbuild=`, `udcbuildms=`, `udcfallback=`, `udcpending=`; `--analyze-vs-log` members `udcBuild`, `udcBuildMs`, `udcFallback`, `udcPending`, `udcUiBuilds`, `udcUiHeaderBuilds`. |
| 9 | `2d14714731`, `72528c9d76` | Colorseam on the matcher (colors, line tokens with `UDCType` / `UDCLocation`, chains), lexline causes `lexline.file-rules` / `lexline.other`, class `udc-tree-matcher` (`IdeTokenView.UdcAgreement`); `TokenSeamCorpusTests` on the matcher (F3); gate, `--pp-dump` and compiler tests re-run. Fix round: `file-rules` also checks the new mark's rule origin (I1), `UdcDocumentRules.HeaderFiles`. |
| 10 | `5dd366e1cb` | VS check (§6): Release deploy, scripted session option on and off, replay pair. Fix round R1: `UdcMatchCache`, one match cache per rule set across versions (key: options, path, ordinal, statement text; two generations of 16,384 entries), `UdcDocumentRules.MatchRuns`; second Release replay pair. |
| 11 | — | This report, the evidence and the open items. |

Suites at `5dd366e1cb`: XSharp.Syntax.Tests 11,518 passed, XSharp.LanguageService.Tests 151 passed, 0 failed; gate PASS
with `baseline.tsv` unchanged. 39 files, +6,081 / −223 lines over the branch range.

## 3. Compiler unchanged (spec §5.1) and Gate 0

The match result, the rules-only and match modes and the ordinal stamping live in the shared `XSharpPreprocessor` /
`XSharpPPRule`, so every task that changed them checked the compiler (pre-flight F9):

- **`--pp-dump`** (Bench, the old preprocessor constructor over the gate list, the FoxPro and the IDE fixtures: `.ppo`,
  token dump with type / channel / position / text, lexer and preprocessor errors): 0 of 7,356 files differ after
  Task 1, Task 2 (both rounds), Task 3 and Task 9; token and error counts identical (3,221,968 gate tokens, 178 errors,
  0 crashes).
- **Compiler tests** (`runtests.cmd`, what `RunCompilertests.cmd` calls): the `Compiling test` / `Exit code` lines of
  `LogFixed.Log` identical, `LogBroken.Log` byte-identical, 1033 / 1027 / 6 after Tasks 1, 3 and 9. In Task 3 the runtime
  macro test C914 passed where the baseline failed (flaky runtime test, ruling T3-c); in Task 9 the run matched the
  baseline exactly.
- **VSParser marking unchanged**: `ilspycmd` shows the same assignments in the same order (Task 1); the oracle output on
  the Task 3 cases is identical before and after.
- **Gate 0**: PASS, baseline new / changed / fixed 0 / 0 / 0 after Tasks 2, 3, 4, 9 and the R1 fix. The parse,
  `ConditionalsOnly` and the include cache are unchanged in behaviour (U3; F9 reads "not touched" as no behaviour or
  Gate 0 change).

## 4. Build and match times (plan Task 2 Step 5)

The plan fixed provisional targets from the first measurement; every value stayed well below them
(`phase1-evidence/udc-rule-match/parity-runs.md` §6):

| Measurement | Measured (ms) | Target |
|---|---|---|
| Header layer, first build in the process (Core: JIT and include lexing) | 84.4 | ≤ 150 |
| Header layer warm p95: Core / VO / FoxPro / XPP / Harbour | 6.5 / 5.7 / 19.7 / 6.2 / 5.8 | ≤ 150 |
| File layer, 20 repo files with the most directives: p50 / p95 / max | 0.21 / 0.40 / 5.1 | p95 ≤ 10 |
| File layer in the repo colorseam run (n 870): p50 / p95 / max | 0.17 / 1.12 / 5.2 | p95 ≤ 10 |
| `XsUdcDirectives.Of` on concat-vo: p50 / p95 | 0.040 / 0.042 | p95 ≤ 0.3 |
| Match per statement, repo colorseam run: p50 / p95 / max | 0.040 / 0.071 / 12.8 | p95 ≤ 0.5 |
| Match per statement, IDE fixtures, lines with a match (n 14): p50 / p95 | 0.056 / 0.079 | p95 ≤ 0.5 |

Under 12-way contention the external shards gave match p95 0.16–0.18 ms and isolated maxima up to 377 ms (GC pauses).
The match timing has thin coverage of matching lines (14 in the bench, the gate corpus has few UDCs); the repo colorseam
run covers the 4,133 marks.

## 5. Parity (spec §5.1)

Details: `phase1-evidence/udc-rule-match/parity-runs.md`.

### 5.1 Matcher against the old whole-file lex (area `udc`)

Per statement (`TryGetUdcStatement`) the matches are paired with the VSParser whole-file lex's default-channel
`UDC_KEYWORD` tokens of the statement's lines: start, length, original kind, `UDCType`, and the rule location's file,
line, column and text.

| Corpus | Files | Statements | Matches / old marks | vsparser-keyword | skipped-statement | other |
|---|---:|---:|---:|---:|---:|---:|
| IDE fixtures | 75 | 2,158 | 22 / 22 | 0 | 0 | **0** |
| FoxPro fixtures | 21 | 184 | 14 / 14 | 0 | 0 | **0** |
| Repo | 2,356 | 282,647 | 4,133 / 4,133 | 0 | 0 | **0** |
| Base A | 4,193 | 569,236 | 0 / 0 | 0 | 0 | **0** |
| Base B | 45,687 | 4,929,452 | 0 / 0 | 0 | 0 | **0** |

The external bases build with NoStdDef and have no own rules: they prove "no false marks", not marking parity
(ruling T4-d); the positive evidence is the repo's 4,133 marks and the fixtures' 36. The one finding (repo, before the fix:
an `ENDTEXT` behind a `;` continuation of a text line, matched by the header's `#xcommand ENDTEXT` although the old text
mode ends there) was a statement-extraction defect, fixed red-first (`PP_ENDTEXT` marks a text line). The deferred
ordinal risks of Task 2 (M1 `&&` comments, M2 no ordinal count check) did not show: they would appear here as rule-state
differences. Pass-limit hits 0 in every run.

### 5.2 Colorseam on the matcher

| Corpus | colors udc-wordlist | lines udc-wordlist | udcLocationOnlyOld | lexline.file-rules | lexline.other | udc-tree-matcher tree-only / matcher-only | other |
|---|---:|---:|---:|---:|---:|---|---:|
| IDE fixtures (75) | 0 | 0 | 0 | 5 (1 file) | 0 | 0 / 6 | **0** |
| FoxPro fixtures (21) | 0 | 0 | 0 | 0 | 0 | 0 / 0 | **0** |
| Repo (2,356) | 0 | 0 | 0 | 1,110 (65 files) | 0 | 2 / 1,534 | **0** |
| Base A (4,193) | 0 | 0 | 0 | 0 | 0 | 0 / 0 | **0** |
| Base B (45,687) | 0 | 0 | 0 | 0 | 0 | 0 / 0 | **0** |

- **Colors, line flags and regions** are equal in every file of every corpus. The repo's area `lines` lost its 3,257
  `udc-wordlist` differences; the line tokens now also compare `UDCType` and `UDCLocation`.
- **`lexline.file-rules`** (spec §3.2, one rule set for every consumer): the tree's one-line lex knows the file's own and
  included rules, the old one-line lex only the header. A pair counts here only when the old lex alone agrees with the
  header-only match and the tree's mark equals the full match with a file rule (review I1). Repo: 1,102 words marked
  only by the tree (the file's own commands), 8 where the file's own rule overrides the header's, 0 the other way;
  three cause lines were audited by hand. `lexline.other` 0.
- **`udc-tree-matcher`** (spec §3.3, named, not a failure): matcher-only are expression statements whose first word a
  header `#command` matches, so the old lex and the matcher mark it while the parser builds an expression statement
  (about 1,330 `Assert…(…)` lines of the header's `ASSERT` command, plus `Use(…)`, `Wait`, `Set…`, `Dump`, `Delete`,
  `Skip`, `Select`, `Close`, `ENDFOR`); tree-only are 2 `END` lines in an invalid-code file. Colors are equal on all of
  them; the visible effect is limited to the outline / block structure (OI-191).

### 5.3 Consumers and chains

- **`TokenSeamCorpusTests`** (repo, 47,120 positions): other 0; UdcSymbol 863 equal and B5 `udc-location` 0 (increment B:
  248). CaseEdits still uses the legacy label `udc-wordlist:lexline` for the file-rules effect (109 with UDC keyword case
  on, 104 off, all "the tree's lex marks a word the old one-line lex does not"; ruling T9-e).
- **Chains** (built-in, concat-fox, concat-vo, concat-core; 22,400 versions): 0 region, set and line failures over
  1,790,257 compared lines, with marks, `UDCType` and `UDCLocation` compared on every changed line. Re-run after the R1
  match cache with identical results, so the cached, shifted matches with the version's own rule locations are checked
  over the same lines.

## 6. VS (spec §5.3)

Run data: `phase1-evidence/udc-rule-match/vs-runs.md`. Release deploy of `72528c9d76` (Task 10) and of `5dd366e1cb` (R1
fix), every X# assembly in the hive hash-equal to the build output; `ilspycmd` showed `UdcDocumentRules.Match`,
`TreeTokenSource.StartUdcBuild`, `PPRule.FirstMatchToken`, no `CountedUdcLexer`, no `udclex=`, and `UdcMatchCache` after
the fix.

### 6.1 Scripted session, option on and off (Task 10 Step 3)

A VO project (concat-vo plus a check file with its own `#command`, `#xtranslate` and pseudo-function `#define`), the
FoxPro and XPP check projects and a Core project, each with an own `#command`; header UDCs `DEFAULT` (VO), `STORE`
(FoxPro), `COMMIT` (XPP), `SET EXACT` (Core).

- **Old lexer:** no `udclex=` field; `oldlex` 0 after every command except Find All References (1 lazy lex, 3 reads per
  call, OI-181).
- **One-line lex on the matcher:** completion 1 `linelex`, parameter info 5, Format Document about one per line (5,874 on
  concat-vo), `udcbuild` 0 everywhere: the rules were always built before a line lex needed them, so the synchronous build
  path ran only in unit tests (ruling T5-b / T10-R3).
- **Fallback:** `udcfallback` 68 = `udcpending` 68: 3 painted lines per first open of a document with own directives,
  56 after editing a `#command` line, each until the background build arrived (ruling T10-R2).
- **Goto Definition** lands on the defining rule for header and own `#command`, `#xcommand` and `#xtranslate` in all four
  dialects, also after the rule was edited; on the pseudo-function `#define` it stays on the line, with the option off
  too (pre-existing, OI-194). Quick info ran without error on every target; its content was not readable through UIA
  while VS was in the background (§7).
- **Option off:** the same commands, Goto identical in all 13 cases, no `XSharp.Syntax.Ide` and no new-parser line.
- **Exceptions:** option on, 1 `KeywordMatchingTagger` "Collection was modified" in an XPP file right after
  CompleteWord (OI-184); option off, 31 `ArgumentOutOfRangeException` in the old path's `XsParser.Parse` while typing in
  concat-vo (OI-195); clipboard errors from the user's desktop session (environment).

### 6.2 Replay pairs (Task 10 Step 4 and the R1 fix)

| ms, p50 / p95 | target: increment B §5.4 | Task 10 (`72528c9d76`) | **R1 fix (`5dd366e1cb`)** |
|---|---:|---:|---:|
| reparse / adapter / convert / apply p50 | 0.26 / 1.61 / 2.70 / 5.77 | 0.25 / 1.58 / 2.75 / 5.74 | 0.25 / 1.52 / 2.63 / 5.69 |
| **step total** | **11.36 / 26.09** | 12.87 / 32.84 | **11.28 / 26.99** |
| **new colors without the 94 check versions** | **1.45 / 2.28** | 18.91 / 33.76 | **2.47 / 3.65** |
| new colors, all versions | 1.46 / 5.88 | 18.97 / 39.16 | 2.47 / 13.01 |
| new colors on the check versions | 11.9 / 24.9 | 223.6 / 296.9 | 16.16 / 32.16 |
| colors UI share | 0.044 / 0.134 | 0.367 / 1.580 | 0.061 / 0.181 |
| region walk, incremental / whole file p50 | 0.108 / 12.05 | 1.333 / 230.7 | 0.208 / 16.02 |
| old step / old colors p50 (OFF) | 61.46 / 48.48 | 60.35 / 47.51 | 56.23 / 46.72 |
| oldLex / lineLex / lazyLex; udcBuild | 0 / 0 / 0; – | 0 / 0 / 0; 0 | 0 / 0 / 0; 0 |
| udcFallback = udcPending | – | 152 | 90 |

**Task 10 (R1):** the stages reparse..apply were unchanged; the extra time was the color work. The classifier builds a
new matcher view per version and the only match cache was per view, so the region walk (parse thread, inside the step
total) and the lazy line flags re-lexed and re-matched every statement they touched on every version (offline: 60
statements per incremental walk, all 5,832 per whole-file walk, 2.33 million matcher runs over the replay). The fix keeps
the matches per rule set across versions (the matcher is a pure function of rule set, ordinal, statement text, options and
path); rule locations still come from the version's own directive list, so a moved rule gets its new line. Matcher runs
over the offline replay: 81,297, of which 70,880 in the 16 whole-file walks after directive edits. Reading the plain view in
the region walk instead was rejected: `RegionsFor` and `ScanForLastToken` depend on kinds the marking sets.

**After the fix:** step total p50 11.28 (target 11.36), p95 26.99 (+0.90 ms, inside the 1.5 ms spread of the increment A
pairs): **met within run spread**. New colors 2.47 / 3.65 ms against 1.45 / 2.28: **missed by about 1.0 / 1.4 ms**. The
incremental region walk accounts for about 0.1 ms; the rest is the cost of a cache hit (the statement substring, a key
hash and equality over the full statement text, the shifted copy) on every line touched per version, and the line flags
over the matcher view, not timed per component. Ruled acceptable for this increment (T10-R7: the step total, the Gate 1
measure, is met; the old path is about 19 times slower), recorded as OI-192.

**Pending windows (T10-R2):** every `udcpending` increment of both ON runs starts at a full reparse after an edit on a
directive line: the new directive text means a new rule set, built in the background while the painted lines use the word
list, then swapped in and repainted. `udcfallback − udcpending` is 0 (no build or match fault). The count depends on how
many lines are painted before the build arrives (152 vs 90). On a directive edit the matcher cold-matches the whole file
once on the new set (offline about 224 ms, off the UI thread, OI-193).

## 7. Manual check (plan Task 10 Step 5): not done

The scripted session ran while the user worked on the machine, so quick info contents and the visible colors could not be
read. The user has not done the check yet. Option on and off, with the Release deploy that is in the Exp hive now:

1. Quick info on the header UDCs `DEFAULT` (VO), `STORE` (FoxPro), `COMMIT` (XPP), `SET EXACT` (Core) and on the
   file-own `LOGLINE`, `TWICE`, `SQUARED`, `FOXLOG`, `XPPLOG`, `CORELOG`: does it show the command (kind and name), the
   same on and off?
2. Goto Definition (F12) on the same words: lands on the rule line in the header or the own file; `SQUARED` (pseudo-function
   `#define`) does nothing in both modes (OI-194).
3. Colors of UDC keywords after opening a file with its own `#command` and after editing a `#command` line: correct right
   after the background build (a short word-list window is expected, T10-R2).
4. Typing speed and color lag in a large VO file (concat-vo size) with the option on.
5. Format-on-type and Format Document on lines with file-own UDCs (`LOGLINE "x"`): keyword case per the UDC keyword case
   setting.
6. FoxPro completion after `THIS.` (12 items on, 15 off; increment B also saw 12) and parameter info on XPP and Core (no
   popup seen in either mode by UIA).
7. Find All References (Core, VO): the rows as before.

The item is tracked with the increment B check in OI-187.

## 8. Deviations from the spec and the plan

### 8.1 Spec wording corrected by the implementation (dated notes in the spec)

- **§3.2 "last matching rule" (pre-flight F1, ruling T3-b).** At top level `PPRule.Replace` copies the pass-through
  tokens (`new XSharpPPToken(t, source)`), so a later round marks the copy; the source token keeps the **first** rule and
  its own original kind. A VSParser oracle run confirmed it (`#xcommand A <x:ON> => B <x>`, `#xcommand B ON => ? 1`,
  `A ON`: `ON` with rule A and original kind ON). The spec's binding sentence "parity is defined by [the VSParser block]"
  wins; the matcher follows the oracle and the test was renamed (`Match_TokenRematched_AsVsParser`). §7 call 4 reads
  accordingly. The plan's derived ruling (`OriginalKind == UDC_KEYWORD` for a twice-matched token) was dropped with it.
- **§3.3 item 3 "a per-version cache" (ruling T10-R1).** A per-view cache made the colors 13 times slower in VS; the
  matches are cached per rule set across versions (`UdcMatchCache`), with the per-view cache on top (§6.2).

### 8.2 Other deviations

- **`MaxMatchPasses` 256** (Match mode only, not in the plan): two commands that produce each other
  (`#xcommand AA <x> => BB <x>`, `#xcommand BB <x> => AA <x>`, then `AA 1`) make the compiler's pass loop run forever, in
  the in-process compiler constructor, this build's `xsc.exe` and the installed one; the VSParser build terminates (the
  reason was not found). The compiler is left unchanged (OI-196); the IDE must not freeze. The bound was never hit in any
  corpus.
- **Public diagnostics** on `UdcDocumentRules`: `MatchPassLimitHits` (Task 4), `HeaderFiles` (Task 9 fix), `MatchRuns`
  (R1 fix). `XSharp.Syntax.Color` is signed with another key, so IVT is not possible (ruling T4-c).
- **`TreeTokenSource`** got a 7th optional parameter (a logger) and `IdeTokenView.LexLine` a public overload with
  `out matches` (a second match call would double the cost).
- **The rules-only build and the matcher re-lex** the header, the directive texts and each statement with `XSharpLexer`
  (§3.2 call 3); no parse tokens are kept per version.
- **The deploy procedure** used the plain Release procedure of increment B §5.4 instead of the OI-133 mix named in the
  Task 10 brief; every deployed X# assembly is a Release build of the head.
- **The shared Exp hive** held another session's build (15:09) that the Task 10 deploy replaced; that session has to
  redeploy (T10-R6). A first copy into a wrong subfolder (8.3 path) was removed and the folder verified against its
  pre-deploy listing before the real copy.
- **Not re-run after the R1 fix:** the external bases (the fix changes no marking; repo, fixtures and chains were re-run
  with identical results).
- **TDD:** Task 2 wrote its tests after the code (a mutation check replaced the red run); three single tests in Tasks 3,
  5 and 9 have no red run of their own (deferred minors, OI-199 / OI-200).

### 8.3 Controller rulings

Each ruling with its cost if wrong, in ledger order. F1–F15 are the pre-flight rulings (`preflight.md` of the SDD folder),
accepted as written; T*n*-*x* are the rulings during the tasks.

| Ruling | Decision | Cost if wrong |
|---|---|---|
| F1 | Parity = the VSParser oracle; keep by-reference reporting, take the twice-matched expectation from an oracle run; note the inaccurate §3.2 sentence. | A matcher bent to last-rule-wins would create `udc` differences that look like matcher defects. |
| F2 | Count a `SwitchToLexer` line lex once (`lineLexIsOld` in `SnapshotTokenSource`, no `CountedOldLexer`). | `oldlex` counts inflated twofold. |
| F3 | `ColorSeam.cs` and `TokenSeamCorpusTests.cs` join Tasks 5 and 9. | A fix round at build time. |
| F4 | `UdcDocumentRules.Of(IdeTokenView)` added; the colorseam path parameter only if the tree has no path (it had one: dropped, T4-a). | Small. |
| F5 | The `TreeTokenSource` constructor owns the wrap and wraps only a view without rules. | Two piece and match caches per version. |
| F6 | Internal `FaultForTests` hook plus IVT to `XSharp.LanguageService.Tests`. | A public test-only member. |
| F7 | Read the B2 constraint as in force: only `TreeTokenSource.cs` in Colorizer and NoInlining new-path classifier methods name Ide types. | Reviewers block over a constraint the code never met. |
| F8 | Task 5 drops `udclex=` from the log line; Task 8 adds the new fields. | A broken Task 5 build. |
| F9 | `--pp-dump` comparison in Task 2 too; "ConditionalsOnly not touched" read as no behaviour or Gate 0 change. | A diff found late, bisected across two commits. |
| F10 | One `MarkUdcKeywords` in both builds, location lines VSParser only. | Two copies of the marking drift. |
| F11 | `Walk` uses `BlockBuilder`'s definition (first parsed token per `PreprocessorLineTrivia`); the list is `DirectiveStarts`. | A red test or an ordinal shift on indented directives. |
| F12 | `SeamFixtures` use `test.prg` on both sides; tests that break on own rules are updated with a note, never loosened. | `UdcLookupTests` fail on the path. |
| F13 | The rule token is an `XSharpToken`; Range-only parity, the empty `TextInterval` is a known gap (OI-198). | A navigation that uses the interval lands at the file start. |
| F14 | A Match-mode start state sets `_hasCommandrules` / `_hasTransrules`; `DefinesAt` uses the old constructor's comparer. | One red round. |
| F15 | Line labels of the brief corrected (`addDefine`, `removeDefine`, `doUnDefDirective`). | None. |
| T1-a | Task 1 minors carried: `Clone()` shares rule objects, so Task 2 stamps only its own new rules; a direct `MarkUdcKeywords` test in Task 3; `--pp-dump` minors in Task 2. | One small follow-up. |
| T3-a | Match mode caps the pass loop at 256; the compiler hang is pre-existing and goes upstream (OI-196). | A legitimate UDC chain over 256 passes loses marks (none in any corpus). |
| T3-b | Spec §3.2 "last rule wins" is inaccurate for source tokens (first rule, own kind kept); noted in the report and the spec. | Spec wording only. |
| T3-c | C914 passing against a failing baseline is a flaky runtime macro test; compile results identical. | None (`LogBroken.Log` byte-identical). |
| T4-a | F4 resolved by dropping the path parameter (the tree carries `SourcePath`). | None. |
| T4-b | Compiler-unchanged checks not re-run after the read-only `MatchPassLimitReached` getter; deferred to Task 9 (done there: 0 differences, compiler tests identical). | Caught in Task 9. |
| T4-c | Public `UdcDocumentRules.MatchPassLimitHits` accepted (no IVT across signing keys). | One public counter on the facade. |
| T4-d | The external bases prove only "no false marks"; parity evidence = repo 4,133 + fixtures 36. | Marking parity rests on the repo and the fixtures. |
| T5-a | Fallback-version sources wrap the old full lex, so their line lexes are old-lexer lexes and count as `oldlex`. | None. |
| T5-b | The UI-thread first header build and the `SeamSource` wiring are checked in Task 8 (`ui=` field) and Task 10. | Found in Task 10 (VS: no synchronous build at all). |
| T6-a | A matcher view over unbuilt rules must not cache the word list; Task 7 fixes it. | Stale word-list colors for the version. |
| T6-b | Fault-hook tests in one non-parallel xunit collection. | Flaky CI. |
| T7-a | Spec §3.5 "the affected lines" binds: pending lines are the painted lines only; the region walk, line state and identifier index neither record nor count. | A few lines painted from the word list keep stale colors until the next parse. |
| T9-a..e | (Implementer, reviewed) TreeOnly only for `UdcStatement`s the word list marks; MatcherOnly only for a statement's first line and a piece outside any `UdcStatement`; `udc-tree-matcher` named, not a failure; `lexline.file-rules` = old lex alone agrees with the header-only match (tightened by review I1: the new mark must come from a file rule); the corpus test keeps its legacy label. | Informational class or naming only; a header difference hidden by a coinciding file rule (none: `lexline.other` 0, area `udc` 0). |
| T10-R1 | The colors regression is load-bearing (Gate 1): fix round with a fresh implementer, cause confirmed offline, then a second Release replay after asking the user. | One more VS round (taken). |
| T10-R2 | `udcfallback = udcpending` after directive-line full reparses is the spec §3.5 window; the expectation "udcFallback 0" is read as fallback minus pending 0. | None for correctness; a zero window needs a synchronous file-layer build on directive edits. |
| T10-R3..R6 | No synchronous build in VS (sync path covered by unit tests); Goto on a pseudo-function `#define` (OI-194), the tagger race and the old-path `XsParser` exception (OI-184, OI-195) are pre-existing or out of scope; the shared hive's foreign build was replaced (redeploy by its owner). | Findings of those items need their own fixes. |
| T10-R7 | The remaining ~1 ms colors gap is accepted and becomes an open item (OI-192): the step total, the Gate 1 measure, is met and the old path is ~19 times slower. | One more fix and replay round later. |

## 9. Known gaps and deferred findings

None blocks OI-182. Grouped as in the open items (§10).

- **The tree still decides on the word list** (spec §3.3, OI-191): `BlockBuilder` and the parser's `UdcStatement` decision
  (which also suppresses diagnostics) run inside the parse / adapter; repo matcher-only 1,534 lines, tree-only 2.
- **Header key** (plan ruling, spec §3.1 header; Task 2 fix I1): the standard header is resolved as the old path does it
  (document folder, include paths, default folders) and the key carries the resolution of every include the header build
  looked for, per folder. Left: a first-use race on the empty-signature key (one call may get another folder's layer), the
  probe union grows per base key and changes every folder's key once when a new include name appears, the probe table is
  unbounded, a file-layer include change is noticed after up to about 4 s (the remark says 2 s), and nested includes of
  folder-local files can over-key (OI-199).
- **Directives inside disabled text** (plan ruling, spec §3.1 directive list): directive lines inside an excluded branch
  that the tree keeps as disabled text are not in the directive list; they are inactive in both the parse and the
  rules-only build, so the ordinals agree. `XsUdcDirectives.Of` treats `&&` after `;` as a comment in every dialect (Task 2
  M1) and `BuildFile` does not check the ordinal count (M2); neither showed in any corpus (§5.1), but the external bases,
  which have no UDCs, cannot reveal an ordinal drift (OI-199).
- **Statement extraction** joins only `;` continuations; a multi-line block comment inside a statement splits it (never a
  difference in any corpus; OI-199).
- **Rule interval** (F13): the new rule token has no offset, so `UdcSymbol`'s `Interval` is empty on the new path; Range
  (kind, file, line, column, name) is equal (OI-198).
- **Match cost** (T10-R7): a cache hit copies and hashes the full statement text; the generations thrash above about
  16,000 statements; up to 544 rule sets × 32,768 entries; superseded rule sets keep their caches until the table is
  cleared (OI-192). A directive edit cold-matches the whole file once (OI-193).
- **After the background swap** the line-state provider and the identifier index keep the pending (word-list) source for
  that version; the cost carry-over can lose ticks; if `AfterInstall` throws, the version stays pending (OI-197).
- **The compiler hang** on mutually recursive `#xcommand`s (OI-196) and the pre-existing editor findings of Task 10
  (OI-184, OI-194, OI-195).
- **Deferred minors** of the task reviews: rule set, preprocessor and matcher (OI-199); line lex, views, colors, counters and
  tooling (OI-200).

## 10. Open items

Updated in `../open-items.md` (next free ID OI-201):

- **OI-182** done (`765d187b03`..`5dd366e1cb`): the line lex marks with the matcher, `udclex` is gone, the `SwitchToLexer`
  line lexes count as `oldlex`.
- **OI-030** option (b) done for the new path (one matcher for the line lex, Goto / quick info and the colors; B5 lifted);
  the tree's decision stays on the word list (OI-191).
- **OI-031** new-path part done: the word list remains only in `BlockBuilder`, the parser's `UdcStatement` decision and the
  colors' fallback before a document's rule set exists.
- **OI-191**: `BlockBuilder` and the parser's `UdcStatement` decision on the matcher (`udc-tree-matcher` counts).
- **OI-192**: the match-cache hit cost (T10-R7) and the cache's bounds (eviction churn, memory, old rule-set caches).
- **OI-193**: a directive-line edit cold-matches the whole file inside the pending window.
- **OI-194**: Goto Definition on a pseudo-function `#define` does nothing in both modes.
- **OI-195**: `ArgumentOutOfRangeException` in the old path's `XsParser.Parse` with the option off.
- **OI-196**: upstream, the compiler hangs on mutually recursive `#xcommand`s; Match mode caps at 256 passes.
- **OI-197**: the line-state provider and the identifier index keep the pending source after the swap.
- **OI-198**: the new path's `UdcSymbol` has an empty interval (F13).
- **OI-199**, **OI-200**: the deferred minors of §9.
- Touched: OI-184 (the tagger's "Collection was modified" in the session), OI-187 (this increment's manual check list,
  §7), OI-183 (the check versions after the R1 fix), OI-181 (Find All References unchanged, 1 / 3 per call).

## 11. Final whole-branch review

Review of `45d4dcc4d0..340c2fcf83`: ready to merge with fixes; no critical finding. Fixed in `3a56e6fa68` and
`592bed7ff5`:

- **Important 1, a failing rule-set build was retried on every one-line lex** (on the UI thread, once per line of a
  Format Document; against spec §3.5 "udcbuild on the UI thread at most once per header key"). `UdcDocumentRules` now
  remembers the first exception of its build (`BuildFailure`) and rethrows it without building again; `TreeTokenSource`
  falls back to the word list on a remembered failure without calling the build, counted as `udcfallback` and logged
  once per source as before. The next version (a new instance) gets one new try. Tests:
  `UdcMatcherTests.EnsureBuilt_BuildThrew_RethrownWithoutBuildingAgain`,
  `UdcColorsTests.LexText_BuildThrows_NotBuiltAgain` and `StartUdcBuild_BuildThrows_LexTextDoesNotBuildAgain` (red
  before the fix: the second call built again, 3 and 2 builds instead of 1).
- **Important 2, no check of the file layer's directive count** (OI-199 M2). `XsUdcRuleSets.BuildFile` throws when the
  preprocessor's `DirectiveOrdinal` differs from the directive list, so a drift becomes a counted, logged fallback
  instead of rules and defines at shifted ordinals. This also makes the `&&` case (M1) visible: in Core `; && x` does not
  continue a line for the lexer, the directive list takes the next line in, and the preprocessor counts one directive
  more (`UdcMatcherTests.EnsureBuilt_PreprocessorDirectiveCountDiffers_Throws`, red before the fix).
- **Two drifts the guard found at once,** both silent before (wrong ordinals, with no effect on any mark in the
  corpora):
  - *Block comment opened in a directive line* (colorseam region chain, typing `/*` into a directive line: 44 line
    failures of 27,549). In the document the comment closes on a later line that is no directive; the synthetic source
    of the file layer holds only the directives, so there it ran over the next directives (the preprocessor counted 4
    of 9, 5 of 8). `BuildFile` now closes a block comment still open at the end of a directive's text (`*/` appended,
    decided by the lexer's `ML_COMMENT`); the comment is hidden, so the directive's tokens are unchanged
    (`EnsureBuilt_DirectiveEndsInOpenBlockComment_SameOrdinalsAsDocument`). Commit `3a56e6fa68`.
  - *Include file ending in blanks* (repo corpus: the four `XSharp.Rdd` CDX page files, whose `CdxDebug.xh` ends with a
    blank after its last line break). The preprocessor reads the include's last blanks and the next line of the
    document as one line, and the rules-only run decided "main file" before reading the line, so the directive behind
    the `#include` was not counted. `XSharpPreprocessor` now counts a line by the file of its first non-hidden token
    (`isMainFileDirectiveLine`, `FromInclude`), in rules-only mode only
    (`EnsureBuilt_IncludeEndsInBlanks_NextDirectiveCounted`, red with the guard alone). Commit `592bed7ff5`.
- **Minor 4:** the `MatchPassLimitHits` doc comment says matcher runs, cache hits not counted.
- The changes in the XCA assembly are on the rules-only path only (`XsUdcRuleSets`, which the compiler does not call,
  and the `PPMode.RulesOnly` branch of `XSharpPreprocessor.PreProcess`); the `.ppo` dump and the compiler tests were
  re-run on the final code and are unchanged.
- The other minors are open items: Match-mode setup per statement (Minor 1) in OI-193, the rule-set table cleared at
  512 entries (Minor 3) in OI-192, the snapshot line matched at the older version's ordinal (Minor 2), pending versus
  fallback counting after a failed build (Minor 7) and the public diagnostics and raw IVT key (Minors 5, 6) in OI-200;
  Minor 8 was already in OI-192.

Verification on the final code (`592bed7ff5`): XSharp.Syntax.Tests 11,522 / 11,522 (+4), LanguageService.Tests 153 / 153
(+2); Gate (`--gate`) PASS, baseline new / changed / fixed 0 / 0 / 0; colorseam equal to the Task 10 fix run on the IDE
fixtures (75 files, other 0, udc 22 = 22 marks), the FoxPro fixtures (21, 14 = 14), the repo corpus (2,356 files, other
0, 4,133 = 4,133 marks in 282,647 statements, cause counts identical) and the chains built-in (4,350 versions, 27,571
lines), concat-fox (4,950 / 52,330) and concat-vo (6,550 / 566,993), 0 failures each; `.ppo` dump 0 differences on
7,356 files; compiler tests: the 2,103 compile lines identical, `LogBroken.Log` byte-identical, 1033 / 1027 / 6 with the
same failed tests (the runtime test C914 passed this time, as in Task 3: flaky). Not rerun: the concat-core chain and
the two external bases.
