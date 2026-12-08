# Phase 1 IDE Integration, Last Old-Lexer Reads and the UDC Decision in the Parser (OI-181, OI-191) — Report

| | |
|---|---|
| **Items** | OI-181, OI-191 (`../open-items.md`); the rest of OI-031 (`XsCommandWords` removed) |
| **Spec** | `2026-11-09-parser-phase1-last-old-lexer-reads-design.md` (approved 2026-11-09, decisions L1–L5, calls C1–C4 in §7) |
| **Plan** | `../plans/2026-11-09-parser-phase1-last-old-lexer-reads.md` (10 tasks; Task 9a inserted after the Task 9 stop) |
| **Branch** | local `feature/parser-phase1-diff`, `3e750ae36c..55ceac068f` (14 commits, §2), plus the docs commit; not pushed |
| **Evidence** | `phase1-evidence/last-old-lexer-reads/`: `parity-runs.md` (compiler-unchanged checks, gate, colorseam, chains, bridge parity, S1 exactness, Gate 0, parse cost, rule-set table, bridge cost), `vs-runs.md` (deploys, scripted sessions, Find All References hit lists and times, replay pair, manual check), `replay-analysis.json`, `replay-colors-nocheck.txt`, `session-test-solution-on-analysis.json`, `session-base-a-on-analysis.json`, `skim-repo.json`, `skim-base-a.json`, `skim-base-b.json`; counts and times only |
| **Status** | Done 2026-11-11: the parser decides UDC statements from the rule set like the compiler (L2, L5); `XsCommandWords` is gone; Find All References, parameter info and the lookup read a whole-file token list from the new path (the bridge); with the option on the only old-lexer reads left are the XsParser crash fallback (OI-159) and `SwitchToLexer`; compiler output unchanged (verified on the final head
`ef84893150`); Find All References on base A 1.13 times the option-off time (pooled, met, after Task 9a); **replay step total p95 30.97 against 26.99 ms, not met, accepted by the user as OI-202**; manual check done by the user ("schaut gut aus"); new items OI-202 to OI-217 (§12) |

## 1. Summary

**The parser decides what a UDC statement is, from the same rule set the colors use.** In Ide mode the tree resolves the
document's rule set (standard header, includes, the file's own directives) before the parse and hands the parser an oracle.
A statement whose first token is an identifier (L5) and whose first word is a command key is asked; when a `#command`-type
rule matches its first token the parser reads it as a `UdcStatementSyntax` directly (L2: also `Assert(x > 0)` in FoxPro,
`Close()` in VO, exactly as the compiler rewrites them). Keyword-first lines (`NEXT i`, `END CLASS`, XPP `ENDFOR`) stay
native and close their blocks. The word list `XsCommandWords` and its 750 lines are gone; nothing marks or claims by a word
list any more (no fallback, L2).

**The old lexer is gone from the new path except for two counted fallbacks.** A bridge (`TokenBridge`,
`TreeTokenSource.WholeFile`) gives Find All References, the interpolated-string holes and parameter info a whole-file
`IList<IToken>` with the old list's contract from the new parse; the bridge tokens equal `VsParser.Lex` on 76.0 million
tokens (repo and both external bases) except four named quirk classes of the old lexer. In VS `oldlex` stayed 0 after every
command and over the 10,227 versions of the replay.

**The compiler is unchanged.** Its preprocessor output (`.ppo`, token dump, errors) is identical on 2,452 files and the
compiler tests give the same results, checked after every task that touched shared code and again on the final head
`ef84893150`.

**Find All References needed one more task.** The first VS measurement gave 1.60 times the option-off time on base A (stop
at 1.2). The user asked to measure the cause first ("erst ursache messen"): the bridge's matcher view ran the UDC matcher
for every statement of every candidate file (59,577 runs, 0 marks) and every candidate file was parsed twice. Task 9a (user:
"Ja, beides umsetzen") added an exact matcher pre-filter (S1) and handed the bridge parse to the code model (S2). Afterwards:
1.07 with the parse log on; with the log off four pairs 1.57 / 1.18 / 1.03 / 1.13, pooled 1.13, median 1.16; hit lists
identical in every run.

**The editor's step total holds at p50, not at p95.** Replay: 11.97 ms (target 11.28 ± 1.5, met) / 30.97 ms (26.99 ± 1.5,
**not met**); `udcpending` 0 (was 90), `oldLex` 0. The user accepted the p95 as an open item (OI-202). A new `lineLex` count
of about one per version is unexplained (OI-203).

| Criterion | Measure | Result | Verdict |
|---|---|---|---|
| §5.1 `udc-tree-matcher` | colorseam classes | in scope `other` 0 on IDE (75), FoxPro (21), repo (2,351), base A (4,184), base B (45,688); `matcher-only.keyword-first` IDE 1 / repo 2, `tree-only.invalid-code` 0; 4 foreign-dialect top-level lines (F17, OI-215) | met |
| §5.1 gate | `--gate`, `baseline.tsv` | PASS, U 0, baseline 0 / 0 / 0 and byte-identical; cause Q115 added, 0 corpus lines | met |
| §5.1 parser tests | the spec's list | 21 tests (`ParserUdcDecisionTests`) | met |
| §5.1 bridge tokens | `BridgeTokenCorpusTests` | `other` 0 on repo, base A, base B; quirk classes named | met |
| §5.1 FAR hit lists | ON = OFF | 14 symbols (8 test solution, 6 base A), identical in every run | met |
| §5.1 compiler mode | `--pp-dump`, compiler tests | 0 of 9,808 dump files differ; compiler test lines identical (Tasks 1, 3, 4, 4 fix, 5, and the final head `ef84893150`) | met |
| §5.2 Gate 0 | net48 incremental p95 with diagnostics | 3.052 ms (before 2.608; Task 8 3.093) | met |
| §5.2 full parse cost | repo corpus before / after | net9 +27%, net48 +18%; concat-vo full reparse unchanged | reported |
| §5.2 replay step total | Release, vs 11.28 / 26.99 ± 1.5 ms | 11.97 / **30.97** | **p50 met, p95 not met; accepted (OI-202)** |
| §5.2 replay counters | `udcpending`, `oldLex` | 0, 0 | met |
| §5.2 FAR wall time | base A, ON ≤ 1.2 × OFF | 1.60 first; after Task 9a log on 1.07, log off pooled 1.13 (median of pairs 1.16) | met after Task 9a |
| §5.3 VS, old lexer | `oldlex` per command; `VsParser.Lex` | 0 after every command; no `VsParser.Lex` outside the option-off branches | met |
| §5.3 manual check | user, option off and on | "schaut gut aus" (2026-11-11) | met |

## 2. What was built

| Task | Commits | What |
|---|---|---|
| 1 | `45fb48325e` | XCA: `PPRuleDictionary.HasKeyFor` (the preprocessor's key loop), `PPRule.ResultStartsText`; `XsUdcRuleSet.MayStartCommand` / `MayStartTranslate` / `MayStartText`; `XsUdcOracle` (`IXsUdcOracle`, `XsUdcAnswer`, `Resolve` in Build or CachedOnly mode, `Ask` with statement text, ordinal and the shared match cache); `XsUdcMatchCache` moved from the Ide into XCA with one `Match` helper for colors and oracle; failure latch per key in `XsUdcRuleSets` (same exception rethrown, bounded, cleared with the tables); `XsUdcDirectives.Shift`. |
| 2 | `9572fa15e4` | The Ide parser asks the oracle at the start of a statement or member (identifier first, `MayClaim`, `Ask().Claimed`) and reads a claimed line directly as `UdcStatementSyntax` / `UdcMemberDeclaration`; the error re-read stays for unclaimed lines, its XS9002 from the oracle; slices get the oracle with their absolute start; `XsReparseOutcome.UdcRulesChanged` (another rule-set object → full parse); `XsTokenAdapter.LexFile(out directiveStarts)`; tree properties `UdcRuleSet`, `UdcRulesPending`, `UdcRulesFailure`, `UdcOracle`, `DirectiveStarts`; line bounds from the characters (Roslyn's split-CRLF line bug, OI-126); the latch traces once per key. |
| 3 | `b1e43ef13a`, `541286e16a` | C1: `UdcDocumentRules.Of(IdeParseResult)` takes the tree's set (no second build); C3: `XsIdeDocument.CachedUdcRulesOnly()` (thread-static scope) for UI-thread parses, a pending tree starts one background build per version and a full reparse; header warm-up per dialect and options; `XsTokenAdapter` directive starts fixed for a block comment that ends on a later line. Fix round: the rebuild's parse applies after the pending one, a bounded reparse retry (10 attempts) with log lines, the warm-up reads the parse's options. |
| 4 | `48ee026223`, `6da305652b`, `cb5e8d0582` | `XsCommandWords` (+ `XsRuleWords`, `XsRuleWordFlags`) and `CommandWordTests` deleted; `BlockBuilder`, `FragmentCacheValidity` (keyed on the rule-set object and the pending flag), `IdeTokenView` (the plain view marks no UDC), the runner (`XsIdeAdapter.CommandLines`, standard-header words via `XsUdcRuleSet.IsCommandWord` / `IsTranslateWord`) and the colorseam on the rule set; colorseam classes split. Review fixes: TreeOnly from the oracle's own claim (`XsIdeAdapter.AskStatement`); the compiler lexer's preprocessor keyword table per dialect and macro lexer (`XSharpLexer.SymPPIds`: a VO `#comm` line was no directive in a process that lexed Core first; OI-216). |
| 5 | `512d5ce757` | Diff cause Q115 (a difference on a statement the oracle claims), `IdeCommandLine.EndLine` / `Claimed`; gate, colorseam, chains and the compiler checks re-run; `baseline.tsv` re-taken, unchanged. |
| 6 | `557b69d1c2` | The bridge: `TreeTokenSource.WholeFile` (full parse with Blocks, Locals, Unsupported off, SkipBodies off by F18; matcher view; consecutive `TokenIndex`; EOF; three old-list details: the line break of an empty line, `NL` on an empty text-block line, an `EOS` behind a directive at the end of the file), `TokenBridge` (`AppliesTo`, `Lex`, `StatementTokens`; names no Ide type), counter `bridgelex`; `BridgeTokenCorpusTests`. |
| 7 | `8d1cc21792` | `ReferenceDocumentSource.Lex` (files and interpolation holes), `FindReferencesCommand` (name, arguments, `ForCreation` from the caret statement), signature help (`CalculateCommaPosition` over the bridge) and `XSharpLookup` (the dead `GetTokensInLineAndFollowing` fallback removed) on the bridge with the option on; the bridge runs cached-only on the UI thread (F5); log `XSharp.FindReferences lex= files= bridgelex= ms=`, classifier field `bridgelex=`, analyzer members. |
| 8 | `127d021a6f`, `5032e853e4` | `--skim-check` fields `udcTableClears`, `udcFileLayersBuilt`, `udcBuildMs` (+ `udcStatements`, `udcAsked`, `udcMatcherRuns`, `udcClaimedStatements`), three diagnostic counters in `XsUdcRuleSets`; measurements (§6); OI-192 (5) measured. Fix round: the test asserts exact values in the non-parallel collection. |
| 9 | — | VS check (§7): two Release deploys, scripted sessions, Find All References on and off, replay pair, the user's manual check. |
| 9a | `d41e54173b`, `55ceac068f` | S1: `XsUdcRuleSet.MayMatch` (a statement runs the matcher only when one of its words fits a command or translate key, a non-word key occurs in it, a define leads to a key, or a `__` macro could), asked in `XsUdcMatchCache.Match` for the bridge, the classifier and the oracle; test hooks `PrefilterOffForTests`, `VerifySkipsForTests`. S2: `TokenBridge.Lex(file, text, out parse)` with comments on; `FindReferencesEngine.ParseEntities` hands the parse to `SourceWalker.Parse(text, false, parse)`, which takes it when `CanTakeParse` holds (no locals, same path, no forced failure). |
| 10 | — | This report, the evidence and the open items. |

Suites at `55ceac068f`: XSharp.Syntax.Tests 11,582 passed, XSharp.LanguageService.Tests 174 passed, 0 failed. 73 files,
+5,767 / −1,861 lines over the plan range.

## 3. Compiler unchanged and Gate 0

The parser, the token adapter, the rule-set classes and (Task 4 fix) the compiler lexer are shared with the compiler, so
the compiler checks ran after Tasks 1, 3 (fix), 4, 4 (fix) and 5 and on the final head (`parity-runs.md` §1):

- **`--pp-dump`** over the gate list (2,356 files), the IDE (75) and FoxPro (21) fixtures: 0 of 9,808 dump files differ in
  every run; 3,221,968 / 20,746 / 1,651 tokens, 178 errors, 0 crashes.
- **Compiler tests** (`.\runtests.cmd`): `Compiling test` / `Exit code` lines of `LogFixed.Log` identical,
  `LogBroken.Log` byte-identical, 1033 / 1027 / 6 each time.
- **`SymPPIds`** (Task 4 fix, compiler lexer, `XSharpLexerCode.cs:232-234` and `2740-2753`): one preprocessor keyword
  table per (dialect, macro lexer) instead of one per process. A single-dialect process builds the same table, so a
  single-dialect xsc run is unchanged. In a multi-dialect process four-letter directive abbreviations and XPP `#XTRANS` now
  follow each lexer's dialect. That covers the VS old path, VSParser and the tests, and also two compiler processes:
  the shared compiler server `XSCompiler`, which compiles projects of several dialects in one process, and a process whose
  first lexer comes from the runtime macro compiler. There compiler behaviour changes, for the better (final review I2).
  The single-dialect re-checks above cannot show this. Recommendation: its own upstream commit or PR with a two-dialect
  test and the upstream developers' sign-off before any merge to dev; the branch history is not split for it (OI-216).
- **Final head** (`ef84893150`, after Tasks 8 and 9a, which changed XCA files among them a read-only
  `PPRuleDictionary.Keys` getter in the compiler-shared `XSharpPPHelpers.cs`): identical to Task 5. `--pp-dump`: 0 of
  9,424 / 300 / 84 dump files differ (gate list, IDE, FoxPro), tokens 3,221,968 / 20,746 / 1,651, errors 178 / 0 / 0, 0
  crashes. Compiler tests: `LogBroken.Log` byte-identical; the `Compiling test` / `Exit code` lines of `LogFixed.Log`
  identical; 1033 tests, 1027 succeeded, the runtime failures C914 and C955 and the C956 compile problem (missing .NET 10
  reference assemblies on this machine) as before.

**Gate 0** (net48 incremental p95 with diagnostics, < 10 ms, stop > 5 ms): 2.608 before, 2.475 after Task 2
(keystroke part only), 3.093 after Task 8 (ruling F21: the pooled criterion holds; concat-vo alone 6.8 was left to the
replay), **3.052** after Task 9a, where concat-vo alone came back to 3.71 because the classifier's matcher view runs less.

## 4. Tests changed by L2 and L5

None loosened (each change reviewed; several are stricter):

- **L2, the compiler's semantics (Task 2), 4 tests**, each checked with xsc `/ppo`: VO `AVERAGE nTotal TO nAvg` (the
  compiler does not match it, XS9002) replaced by `SUM`; `find := x +` (the FIND rule claims it) moved to the new
  `CommandLine_ClaimedByRule_IsUdc`; VO `SELECT * FROM …` and `SKIP -1 ALIAS Customer` now assert a diagnostic, FoxPro
  `SELECT` asserts a claimed statement; `Close()` (claimed by CLOSE) replaced by `Dispose()` in a destructor test.
- **Spec §3.1, the parse builds the set (Task 2), 13 tests** whose subject is a first build, an unbuilt state or the match
  cache now take their tree from a cached-only parse (helpers assert the pending state); assertions unchanged.
- **Task 3, 8 LanguageService tests** (6 `UdcColorsTests`, 2 `SnapshotTokenSourceTests`) broken unseen by Task 2 (that
  suite was not run there, ruling F11): their helpers parse cached-only again; assertions unchanged.
- **L2, no word-list fallback (Task 4):** `CommandWordTests` converted into `UdcOracleTests` (header, include and own keys
  as the preprocessor, directive forms, standard-header translate words, abbreviation theory of 10 rows, `#comm`);
  expectations that relied on the word list inverted with a reason (the plain view, `LexLine` without rules, a failing
  match and pending colors mark nothing: `IdeTokenViewTests`, `UdcColorsTests`, `SnapshotTokenSourceTests`,
  `LookupLineTests`, `LineFormatterTests`, `SeamFixtures`); the word-list cache tests (4 `HeaderSet_*`,
  `StandardHeader_WordsAreSharedBetweenParses`) dropped with the cache.
- **L5:** `NEXT i` under a `#command NEXT` stays native (`matcher-only.keyword-first`, pinned by an `UdcAgreement` test).
- **Adapter hashes:** two invalid-code compiler tests re-recorded (C453 now an expression statement with the compiler's
  error; C461 `END mybad` now "unknown command").
- **Visible effect for the user** (Task 2 concerns): lines the old word list accepted but the compiler does not match
  (`AVERAGE x TO y`, `SKIP -1 ALIAS a`, `SELECT * FROM …` in VO) now show the compiler's XS9002 or syntax error; calls a
  header `#command` matches (`Close()`, FoxPro `Assert(…)`) are UDC statements in the outline.

## 5. Parity (spec §5.1)

Details: `phase1-evidence/last-old-lexer-reads/parity-runs.md` §2–§6.

### 5.1 Gate and colorseam

- **Gate** PASS after Tasks 2 and 5; in scope U 0, M other than `xsparser:*` 0; baseline new / changed / fixed 0 / 0 / 0,
  `baseline.tsv` byte-identical after `--update-baseline`. The new cause **Q115** (an entity, block or local difference on
  a statement the oracle claims) has no corpus hit: no difference lies on a claimed line that an earlier rule does not
  already explain; it is a guard, covered by its unit test (F16).
- **Colorseam** `udc-tree-matcher`: before (word list) repo tree-only 2 / matcher-only 1,534, IDE 0 / 6; after:

| Corpus | tree-only.invalid-code | matcher-only.keyword-first | udc-tree-matcher.other | colors / flags / regions equal |
|---|---:|---:|---:|---|
| IDE fixtures (75) | 0 | 1 | 0 | all |
| FoxPro fixtures (21) | 0 | 0 | 0 | all |
| Repo in scope (2,351) | 0 | 2 | **0** | all |
| Repo all (2,356) | 0 | 2 | 4 (F17) | all |
| Base A (4,184) | 0 | 0 | 0 | all |
| Base B (45,688) | 0 | 0 | 0 | all |

  The 1,529 in-scope matcher-only lines (mostly FoxPro `Assert…(…)`) are now claimed by the tree (L2); the 2 tree-only
  lines were the C461 `END` lines (now unknown commands). The 4 `other` lines are top-level `SET ALTERNATE` /
  `CLOSE ALTERNATE` of one FoxPro script file listed as Core: statements outside any entity are not parsed in Core or
  FoxPro, so the oracle never claims them (ruling F17, OI-215). Area `other` and `lexline.other` 0 everywhere.
- **Chains** (built-in, concat-fox, concat-vo, concat-core; 22,400 versions, 1,758,487 lines): 0 region, set and line
  failures.

### 5.2 Bridge parity classes

`BridgeTokenCorpusTests` (Task 6; every field the helpers use): `other` **0** on the repo (3,385,328 tokens), base A
(6,778,086) and base B (65,864,734). Named classes, each requiring the bridge's value to be the real one: old-column-quirk
31,681 / 29,286 / 301,279 (the old Column after a multi-line token or a `;` continuation), old-line-quirk 142 / 0 / 0,
lexer-text 102 / 4 / 55, ctrl-z-eof 1 / 0 / 0, udc-marking and vsparser-keyword 0. Unchanged after Task 9a (repo details
byte-identical). FAR hit lists through the bridge: §7.3.

## 6. Cost (spec §5.2)

- **Full parse** (repo corpus, medians): new parser net9 2,367 → 3,009 ms (+27%), net48 3,363 → 3,983 ms (+18%); the old
  baselines unchanged; concat-vo full reparse 34.46 → 32.53 ms (warm cache). The rule-set work in the parse (oracle,
  pre-filter, matcher, file layers) is the new cost. First header build in the process about 90 ms (Core, JIT included),
  below the run spread of a corpus pass.
- **Oracle use** (`--skim-check`): repo 155,101 statements, 2,552 asked (1.65%), 1,902 matcher runs, 1,158 claimed; the
  external bases ask nothing (no standard header, no own commands).
- **Rule-set table clears** (`--skim-check`, one process, every file skimmed as the walker does): repo 1 (875 file layers),
  base A 2 (1,132), base B 15 (7,713); about one clear per 512 layers, each costing one layer rebuild (0.08 to 0.25 ms) and
  a cold match cache per open document on its next parse. Recorded in OI-192 (5) (Task 8 commit).
- **Bridge cost** (sum over the corpus): Task 8 with Debug dependencies base A 18.2 times the old lex, repo 2.96 times.
  Release harness over the 89 base A candidate files, two runs: the FAR diagnosis (on the earlier Exp-deploy DLLs) 10.4
  times the old lex, 62% of it the matcher view; the Task 9a harness (same build with the pre-filter off, then on) 11.30
  before and 3.51 after S1 + S2 (bridge with comments on); repo 1.69 → 1.13 (Task 9a harness). Signature help: the bridge of the argument text p50 0.46 ms against 2.46 ms for the old lex.

## 7. VS (spec §5.2, §5.3)

Run data: `phase1-evidence/last-old-lexer-reads/vs-runs.md`. Two Release deploys (`5032e853e4`, then `55ceac068f`, each
approved by the user), every X# assembly in the hive hash-equal to the build output, `ilspycmd` checks passed.

### 7.1 Scripted sessions

- **Old lexer:** `oldlex` 0 after every command, option on, both deploys (open, typing, CompleteWord, ParameterInfo,
  FormatDocument, Find All References), 0 `oldlex first read`, 0 `udclex`; every FAR line `lex=bridge`.
- **Bridge:** `bridgelex` = files lexed per FAR call (+1-2 for the caret statement and interpolation holes), 4 per
  ParameterInfo step (the typed `(` and the command), 0 elsewhere.
- **Rule sets:** `udcbuild`, `udcfallback`, `udcpending` 0, no UI-thread build, no `Udc rules pending` line: the header
  was warm before the first typing command. So the pending rebuild and its retry (Task 3 minor 2) were not observed in VS
  (OI-209), and whether parameter info on the UI thread right after a `#command` edit left the UDC words unmarked is not
  visible in the log (Task 7 M3, OI-210); the popup appeared and nothing was built on the UI thread.
- **Option off:** no new-parser line, no `XSharp.Syntax.Ide`, every FAR line `lex=old`, the same completion counts and
  popups.

### 7.2 Find All References wall time on base A

| Run | Parse log | ON / OFF (sum of per-symbol medians, ms) | Ratio |
|---|---|---|---:|
| First deploy (`5032e853e4`) | on | 9,741.7 / 6,080.1 | **1.60** (stop) |
| After Task 9a (`55ceac068f`) | on | 6,875.7 / 6,401.1 | 1.07 |
| Pair 1 (ON first) | off | 9,450.3 / 6,025.8 | 1.57 |
| Pair 2 (OFF first) | off | 6,942.7 / 5,876.6 | 1.18 |
| Pair 3 (OFF first) | off | 6,851.0 / 6,647.2 | 1.03 |
| Pair 4 (ON first) | off | 6,800.5 / 5,998.9 | 1.13 |
| **Pairs 1–4 pooled** (median of 12 runs per symbol) | off | 6,886.6 / 6,086.1 | **1.13** (median of the pair ratios 1.16) |

After pairs 1 and 2 (pooled 1.22) the user asked for more pairs ("Ja, nachmessen"). Pair 1 is treated as an outlier
(ruling, §11): its class-symbol ON runs (6,850 / 6,310 / 4,362 ms) are the only ones above 4.2 s of twelve, the ON-first
order does not explain it (pair 4), and without the class symbol it would be 1.13. Pooled per symbol: method 0.94,
property 1.23, class 1.20, local 1.43, interpolated 1.43 (both a few ms), late-bound 1.10. **Hit lists identical** on and
off for all 14 symbols in every run.

Rows per symbol (8 test-solution and 6 base A symbols): `phase1-evidence/last-old-lexer-reads/vs-runs.md` §3.

What is left of the gap (walker lines of the class symbol, pair 4): the resolver parses 26 files again and again (451
parses for one search, one file 57 times), on the new path about 1.6 ms per skimmed parse (the adapter alone 0.9 ms)
against about 1.05 ms on the old path; these walks are the lookup building types from the database per resolution,
uncached in both modes. OI-204 and OI-207.

### 7.3 Replay pair (concat-vo, 5,000 edits, Release)

| ms, p50 / p95 | Target (R1 `5dd366e1cb`) | `55ceac068f` |
|---|---:|---:|
| reparse / adapter / convert / apply p50 | 0.25 / 1.52 / 2.63 / 5.69 | 0.67 / 1.44 / 2.75 / 5.81 |
| reparse / adapter / convert / apply p95 | 0.93 / 2.59 / 3.16 / 6.53 | 1.58 / 2.88 / 3.57 / 6.93 |
| **step total** | **11.28 / 26.99** | **11.97 / 30.97** |
| new colors without the check versions | 2.47 / 3.65 | 3.06 / 5.19 |
| old step p50 (OFF) | 56.23 | 57.72 |
| oldLex / lazyLex / **lineLex** | 0 / 0 / 0 | 0 / 0 / **8,263** |
| udcFallback / udcPending | 90 / 90 | **0 / 0** |

- **p50 met** (+0.69 ms, within 1.5); the reparse p50 rise (0.25 → 0.67) fits the rule-set resolve the parse now does.
- **p95 not met** (+3.98 ms): each stage's p95 rose a little (together about 1.75 ms), the rest is in the tail of the total
  (max 417.7 against 244.6 ms). One run only; earlier same-procedure runs of different builds differed by more than 1.5 ms
  at p95. The user accepted it as an open item on 2026-11-10 ("Akzeptieren, weiter"): OI-202 (a second ON run and the
  per-stage tail).
- **`udcpending` 0:** the parse builds the set, so the classifier's pending window is gone (C1).
- **`lineLex` 8,263:** about one new-path line lex per version (8,251 increments over 10,228 versions) where both earlier
  replays had 0; not an old-lexer read; cause not investigated (OI-203). It may account for part of the p95 rise.
- The OFF log has no `XSharp.Syntax.Ide` line.

## 8. Task 9a: the Find All References cost

**Diagnosis** (user: "erst ursache messen", 2026-11-10; harness on the Release Exp DLLs over the 89 distinct candidate files
of the six base A symbols):

- No duplicate bridge lexes: one per candidate file per call.
- 62% of the bridge was the matcher view: `WithUdcRules` ran `XsUdcMatcher.Match` for every statement (a new lexer and
  preprocessor each, 42–48 µs), 59,577 runs that marked 0 words, because base A's rule sets have no commands and no
  translates. The match cache never helped: its key holds the parse options by reference and each bridge parse maps new
  options (S6, OI-205).
- `ParseEntities` parsed every file with candidates a second time (both modes do so; 505 ms on the new path).
- The lookup re-parses database types per resolution, uncached, in both modes (OI-207).
- Options weighed (estimated ratio): S1 matcher pre-filter 1.20, S2 one parse per file 1.52 alone, both 1.12; a lex-only
  bridge (1.16) and SkipBodies in the bridge (1.58) conflict with F18; S6 helps only repeated searches; S7 parallel
  prefetch 1.02 with S1 (wall time only, OI-206).

**S1, matcher pre-filter** (`d41e54173b`). Exact by construction: the matcher marks only when `FindMatchingRule` finds a
rule whose key fits a token's text; that token is one of the statement's own (its text is in the statement) or one a
define or a macro produced; the filter looks for exactly these. Words in comments and strings count too and ordinals are
not checked, so the filter is a superset. Corpus proof with every skipped statement matched anyway: **0 skip violations** over
5.78 million statements, UDC marks per file identical (IDE 22, FoxPro 14, repo 4,133, bases 0), colorseam and bridge
outputs unchanged. Matcher runs: base A 432,941 → 0, base B 4,115,551 → 0, repo 218,453 → 78,693 (the standard header's
keys are common words, OI-217). 12 unit tests (empty set, command key first, translate key later, TEXT rule, abbreviated
and case-variant first word, continued statement, a define that gives a key, …), red with the filter disabled.

**S2, one parse per file** (`55ceac068f`). The bridge's parse (comments on, full bodies, F18 kept) feeds the token list and
the code model's entity walk; option off unchanged. Test: one file search parses once (`XsIdeDocument.FullParses` delta 1,
red at 2), entities, ranges, source code and comment tasks equal today's second (skimmed) parse; a parse for another path
is not taken.

**Effect:** harness bridge sum 4,031 → 1,252 ms, estimated ratio 1.06; VS 1.07 (log on) and 1.13 (log off pooled), §7.2.
Gate 0 3.052 ms. The review approved with 8 minors, deferred (OI-208).

## 9. Manual check (Task 9 Step 5)

Done by the user on 2026-11-11 in the Exp hive (Release `55ceac068f`), option off and on, on the test solution's VO check
file: outline and colors on the `Assert(…)` lines and on the own `#command CHECKLOG` line, the `TEXT … ENDTEXT` block, the
`NEXT i` and `END CLASS` blocks closing, Find All References rows for `Book` and `Ledger`. Verdict, verbatim: "schaut gut
aus".

## 10. Deviations

- **Task 9a inserted** after the Task 9 stop (FAR 1.60), with two user decisions (§8). Task 9 then re-measured after a
  second deploy, two more log-off pairs and the replay, each approved by the user.
- **The replay p95 target is not met** and was accepted (OI-202).
- **The plan's VO `Assert(x > 0)` example is false** (F9): only FoxPro's header has an `ASSERT` command; the tests use
  FoxPro `Assert` or VO `DEFAULT x TO 1`.
- **The bridge parses with SkipBodies off** (F18) against the plan's verbatim value: skimmed bodies lose the text-line
  typing of TEXT blocks in bodies (about 400 type differences on the repo); costs about 22% of the bridge on base A.
- **Spec §5.1 "0 / 0 everywhere"**: 4 `udc-tree-matcher.other` lines in one foreign-dialect file (F17).
- **Q115** tests the oracle's claim only (the old lex is not available to the attributor, F16) and has no corpus hit.
- **`UdcAgreement`** counts claims only (F14, tightened by the Task 4 review): TreeOnly from the oracle's own `Claimed`.
- **Standard-header words** are the rule's word, not the bare key lookup (F13: the Q80 `__DBFX` test).
- **A compiler-lexer fix** outside the plan (Task 4 fix, `SymPPIds`), found through the dropped `#comm` case; single-dialect
  compiler output unchanged (§3), but the shared compiler server and macro-compiler-first processes change for the better,
  which the re-checks cannot show; split upstream with its own test (OI-216).
- **Gate 0 in Task 2** ran the keystroke part only (`--keystroke-only`); the full `--all` ran in Tasks 8 and 9a.
- **Task 2 broke 8 LanguageService tests unseen** (that suite was not run); fixed in Task 3, ruling F11.
- **Task 4 has no compile-red log** (tests and code converted together, F15).
- **`SourceWalker.prg` has no BOM** (as at the base; left as it was, Task 9a review minor 7).
- **`RunCompilertests.cmd`** cannot find `runtests.cmd` on this machine (no `.\`); every task ran `.\runtests.cmd` in
  `src\CompilerTests` directly.
- **Environment:** the shared Exp hive holds 57 stale files from another session's Debug deploy of 2026-11-09 (26 `.pdb` /
  `.xml`, 30 project-template sources, one `XSharp.LanguageService2022.Search.dll` that nothing references); none is
  loaded, nothing was deleted. The first deploy script wrote its hive snapshot into a scratchpad folder of the previous
  task (scratchpad only).

## 11. Rulings and user decisions

Each with its cost if wrong, in ledger order. F1–F8 are the pre-flight rulings (`preflight.md` of the SDD folder).

| Ruling | Decision | Cost if wrong |
|---|---|---|
| F1 | Task 2 adds `out directiveStarts` beside `out commandWords`; Task 4 removes the words. | Rework in Task 4 (none). |
| F2 | `Shift` gives `null` for a start inside the change. | Trivial. |
| F3 | Drop the self-comparing fixture test; Task 2 compares the text `Ask` builds from the parser's positions with the view's. | None (the test is real). |
| F4 | One TEXT criterion; `BlockBuilder` reads the parser's node, no own key check. | Two TEXT truths (L2). |
| F5 | The bridge runs inside `CachedUdcRulesOnly()` on the UI thread (C3). | Signature help sees unmarked UDC words until the set is cached (OI-210). |
| F6 | The stop rule is spec §5.2's FAR wall time; Task 8 reports the lex ratio only. | Decided in Task 9 (stop at 1.60, Task 9a). |
| F7 | Ide types only in NoInlining members that run with the option on; no new LanguageService file names one except `TreeTokenSource.cs`. | None (held in every task). |
| F8 | `--skim-check` gets a folder or `corpus`. | None. |
| F9 | VO has no header ASSERT; tests use FoxPro `Assert` or VO `DEFAULT x TO 1`. | Test rewrites only. |
| F10 | CachedOnly on a latched failed key gives Pending, not Failure; no reschedule on a latched key. | One-line change in Task 3. |
| F11 | From Task 4 on every implementer runs LanguageService.Tests when XCA / Ide parse behaviour changes. | A few minutes per task. |
| F12 | Task 3 minors 1, 2, 5, 7 fixed at once; 3, 4, 6, 8 deferred. | One round (taken); deferred ones in OI-212. |
| F13 | Standard-header words: key, then the rule's real word as the preprocessor compares it. | None visible (Q80 held). |
| F14 | `UdcAgreement` counts claims only. | Colorseam class numbers redefine (none after the review fix). |
| F15 | Missing compile-red log in Task 4 accepted. | None. |
| F16 | Q115 = the oracle's claim, behind every other quirk rule; a guard without a corpus hit is acceptable. | One rule edit in the diff tool. |
| F17 | The 4 top-level FoxPro script lines are accepted; open item. | A user FoxPro script with top-level commands lacks the UDC claim on the new path (OI-215). |
| F18 | The bridge keeps SkipBodies off (parity of TEXT typing in bodies). | About 22% of the bridge time; S5 would save about 146 ms of the base A FAR. |
| F19 | The lex ratio is reported (F6 restated for Task 8); FAR on / off is measured in VS in Task 9, stop above 1.2. | None (applied). |
| F20 | The VS 2019 `LanguageService.csproj` CS2001 is environmental; checked in Task 9. | None: no CS2001 in Task 9 (stale obj). |
| F21 | Gate 0 holds on its pooled criterion (3.093 < 5); concat-vo alone (6.8) is checked by the replay; +18–27% parse is a report item. | The replay shows a regression: the p95 was not met (OI-202); concat-vo alone 3.71 after Task 9a. |
| T9a-R | Task 9a review minors 1–8 deferred, none fixed before the VS re-measure (it reads the `ms=` line, not the walker `parse=` sum). | A later small fix round (OI-208). |
| T9-R | Log-off pair 1 (1.57) treated as an outlier; pooled 1.13 meets the criterion. | FAR on / off nearer 1.2–1.3 on some machines. |

User decisions (verbatim): first Release deploy "ja deploye"; after the stop "erst ursache messen"; Task 9a "Ja, beides
umsetzen"; second deploy "Ja, deployen"; more log-off pairs "Ja, nachmessen"; replay pair "Ja, starten"; the replay p95
"Akzeptieren, weiter"; manual check "schaut gut aus".

## 12. Known gaps and open items

Updated in `../open-items.md` (next free ID OI-223):

- **OI-181** done (`557b69d1c2`, `8d1cc21792`, `d41e54173b`, `55ceac068f`): with the option on the only old-lexer reads
  left are the XsParser crash fallback (OI-159) and `SwitchToLexer` after a tree-source exception, both counted.
- **OI-191** done (`45fb48325e`..`512d5ce757`, measured in `127d021a6f` / `5032e853e4`): the parser and `BlockBuilder`
  decide from the rule set. Final review fix (`8e38bb6f88`, I1 and M1): the TEXT and END-line word tests are the rule word
  as the preprocessor compares it (`PPRule.FirstWordMatches`), by the rule ordinal, so `TextMode` / `Text2` stay expression
  statements and `ENDIF 1 2` under a mere key match keeps its diagnostic; `IdeTokenView` and `BlockBuilder` read the
  parser's text-block decision (F4). Gate, colorseam, `.ppo` dumps and compiler tests unchanged.
- **OI-031** done: the word list is gone; of its gaps, four are closed by the matcher and one (a text block ends in front
  of a member boundary) stays by design.
- Touched: OI-159 and OI-180 (scope unchanged), OI-187 (the manual check of this plan), OI-192 (5) (Task 8 clears).
- **New:** OI-202 replay p95; OI-203 `lineLex` per version; OI-204 FAR resolver re-parses on the new path; OI-205 S6
  match-cache key by reference and its bound; OI-206 S7 parallel bridge prefetch; OI-207 the lookup's database-type
  re-parses; OI-208 Task 9a minors 1–8; OI-209 the pending rebuild and its retry not observed in VS; OI-210 UDC marks
  after a UI-thread parameter info not visible; OI-211 to OI-214 the deferred minors of Tasks 1–8 (parser, oracle and rule
  set; classifier pending path; bridge and Find All References; runner, colorseam, harness and bench); OI-215 top-level
  FoxPro script statements (F17); OI-216 upstream note on `SymPPIds` (corrected by the final review: also the compiler
  server and macro-compiler-first processes, a merge prerequisite); OI-217 the repo's matcher runs after S1.
- **Final review follow-ups (open):** OI-218 pending / failed flips force full reparses; OI-219 no bridge fallback when the
  new parser crashes on a file; OI-220 `FullParseWithReason` runs a discarded slice parse; OI-221 the header warm-up key
  lacks the header folder; OI-222 `SourceWalker.ActiveParseOptions` made public.
