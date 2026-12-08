# Phase 1 IDE Integration, Colorization Increment B, the Other Token Consumers (OI-153, OI-158) — Report

| | |
|---|---|
| **Items** | OI-153 (`../open-items.md`), OI-158 (follow-ups of the OI-155/156 review) |
| **Spec** | `2026-11-05-parser-phase1-colorization-b-design.md` (approved 2026-11-05, decisions B1–B6; B6 amended 2026-11-07, §6.1) |
| **Plan** | `../plans/2026-11-05-parser-phase1-colorization-b.md` (12 tasks) |
| **Branch** | local `feature/parser-phase1-diff`, `909c891512..25a0c0b515` (14 commits, §2), plus the docs commit; not pushed |
| **Evidence** | `phase1-evidence/colorization-b/`: `seam-runs.md` (colorseam area `lines`, consumer cores, chains, OI-158 region chain), `vs-runs.md` (scripted session, C1 check, both replay pairs), `replay-debug-analysis.json` and `replay-release-analysis.json` (analyzer output of the two pairs); counts and times only |
| **Status** | Done 2026-11-07: every token consumer of the plan reads `IXsTokenSource`; seam `other` 0 on the repo corpus, both external bases and the fixtures; `oldlex` / `lazylex` 0 on the new path in VS except Find All References (OI-181); Gate 1 step total met in Release; **the manual check by the user (Step 5) was not done** (§7); new items OI-181 to OI-190 (§9) |

## 1. Summary

**On the new path the editor features now read their tokens through the same seam as the colors.** The line formatter,
line keywords, comment command, identifier matching, the implement-interface light bulb, the debugger's proximity
expressions, the tokenizer (completion, signature help, peek, Goto Definition), quick info and the lookup's line read all
take an `IXsTokenSource` for their snapshot (`GetTokenSource`). With the option off they read a `LexerTokenSource` over the
old lexer's own token objects, so the old path is unchanged (B2). In a scripted VS session with the option on no feature
except Find All References read the document's old-lexer tokens (`oldlex=0`, `lazylex=0`); Find All References still reads
the whole-file token list (1 lazy whole-file lex and 3 counted reads per call, ruled out of scope, OI-181).

**The tokens are the old lexer's tokens wherever the old lexer is right.** Over the repo corpus, both external VO code bases
and the fixtures every per-line difference between the old lexer's line tokens and the tree's synthetic line tokens has a
named cause (`other` 0); two tree differences the comparison found (a zero-width token, `>>` as one token) were fixed. The
consumers' results on sampled positions are equal or differ only by named causes (`other` 0 over 1,046,040 positions).

**One dependency on the old lexer remains on purpose.** The tree's one-line lex, which format-on-type and the completion
and signature-help line reads use for a just-typed line, takes its UDC keyword marking from the old one-line VSParser lex
(B6 amendment, approved by the user 2026-11-07, §6.1). Each such call is counted as `udclex=`: 5,875 for a whole-file
Format Document of concat-vo, 1 per completion, 5 per parameter info. The old lexer can therefore not be removed yet; that
needs a native rule match or the native lexer (OI-182).

**The Gate 1 step numbers are not worse** (Release: step total p50 / p95 11.36 / 26.09 ms against 11.99 / 25.88 ms after
increment A, §5.4). The new colors' p95 rose from 2.09 to 5.88 ms through the OI-158 region self-check, which runs on every
64th version in Release (OI-183); without the check versions it is 2.28 ms.

| Criterion | Measure | Result | Verdict |
|---|---|---|---|
| §6.1 old-path guard | fixture tests per group, green before and after the move | LanguageService.Tests 128 passed (new project; 0 before), syntax suite 11,462 passed | met |
| §6.2 new path equal, line tokens | colorseam `lines`, `other` | 0 on IDE fixtures (75 files), FoxPro fixtures (21), repo (2,356), base A (4,184), base B (45,666) | met |
| §6.2 new path equal, consumers | corpus test, 20 positions per file, `other` | 0 on all five areas (1,046,040 positions) | met |
| §6.3 incremental | chain line failures (`LineTokens` after an update vs a full parse) | 0 of 1,790,257 compared lines (built-in, concat-fox, concat-vo, concat-core) | met |
| §6.4 VS, old lexer on the new path | `oldlex` / `lazylex` for document tokens | 0 / 0 for every command except Find All References (1 / 3 per call, ruled, OI-181); 0 / 0 over the 10,201 versions of each ON replay (Debug and Release) | met with the FAR exception |
| §6.4 VS, one-line lexes | `linelex` / `udclex` reported | reported per command (§5.1); `linelex` equals `udclex` everywhere | reported |
| §6.4 Gate 1 step numbers | ON step total p50 / p95 vs increment A §9.3 11.99 / 25.88 ms | Release 11.36 / 26.09 ms; the Debug pair (53.69 / 83.14 ms) counts only for the counters | met |
| §6.4 manual check by the user, option on and off | | **not done** (user decision 2026-11-07, §7) | open (OI-187) |
| OI-158 | region self-check, cache test, typing cases, re-walk start | self-check 0 mismatches (10,029 Debug, 156 Release checks); chain 0 failures over 33,450 versions | met |

## 2. What was built

| Task | Commits | What |
|---|---|---|
| 1 | `1de33364b8` | `XSharp.Syntax.Ide`: `IdeTokenPiece.OriginalKind` (the lexer kind of a UDC keyword), `IdeTokenView.LineStart` and `LexLine` (one-line lex with the new parser's lexer, B6), `SourceLexer.LexText` as the one place that runs `XSharpLexer` for the view (OI-145). One UDC rule helper for the view and the line lex. |
| 2 | `a6216040d5` | Seam extensions on `IXsTokenSource`: `LineStart`, `LineTokens(line, withContinuation)` (B3: the old path returns the original token objects, the tree path fresh `XSharpToken`s via `SyntheticTokens`), `LexText`, `LexLine`, `IsNonCodeLine`, `CopiesTokens`; `XsToken.OriginalKind`; `XsTokenExtensions` (text, line, column). New test project `LanguageService.Tests` (net48). |
| 3 | `d84cd56f24`, `ce669d177e` | `SnapshotTokenSource` (a consumer's snapshot newer than the installed source: unchanged lines translated, changed lines lexed alone and counted `linelex`), `XSharpClassifier.GetTokenSource` / `ITextBuffer.GetTokenSource`, `TokenSeamCounters` (`oldlex=`, `linelex=` on the new-parser log line). Fix round: untranslated old-path lines have no base origin. |
| 4 | `35be6fd035` | Group 1a: line formatter (indent, keyword case, format-on-type through `LexLine`) and line keywords (also the classifier's new-path `BuildLineKeywords`) on the seam; VS-free cores in `TokenSeam/LineTokenConsumers.cs`. |
| 5 | `de2592b603` | Group 1b: comment command, identifier matching, implement-interface light bulb, debugger proximity expressions. |
| 6 | `458f5d6769` | Group 2a: the tokenizer (`GetTokenList`, `GetTokensUnderCursor`, `GetTokenListBeforeCaret`) moved verbatim into `TokenSeam/TokenListCore.cs`, reading `XSharpSearchLocation.Tokens` (the source of the location's snapshot); completion, signature help, peek and the symbol resolver reach it unchanged. |
| 7 | `3b56ea2578` | Group 2b: the lookup's pseudo-function line read and quick info's line read on the seam; UDC keywords without a rule location on the new path return no symbol (B5). |
| 8 | `0a7c8b588f` | Cleanup: every `XDocument` token accessor counts as `oldlex` on the new path (`OldLexProbe`, first caller logged once), including the old-path line lexes before the first install (ruling R9). |
| 9 | `e209bdb801` | OI-158: region self-check (Debug every version, Release every 64th; `regioncheck=checked/mismatches`), `LexInLine` cache invalidation test, typing cases `;`, `#ifdef`/`#endif` and `TEXT`/`ENDTEXT` around existing runs, re-walk start at the window and a binary search for the earliest reaching run. |
| 10 | `ef7bd1bb3e`, `e7ee2685f3`, `99fcb3fd1c` | colorseam area `lines` with cause rules, context-fix counts and the chain line check; corpus test `TokenSeamCorpusTests` over the consumer cores; tree fixes (zero-width omitted-expression token left out, `>>` handed out as two `>`, a leading U+FEFF kept out of the token text). Round 1 tightened `old-line-quirk`; round 2 took the line lex's UDC marking from the old one-line lex (§6.1). |
| — | `25a0c0b515` | Final review fixes: C1 (Find All References' private documents read their own cached line lists again; with the option off the references inside interpolated strings were lost, a B2 break), I1 (lazy origin array per source), I2 (the VSParser UDC lex counted as `udclex=`, analyzer field `udcLex`), I3 (a test no longer pins the installed header's line and column). |
| 11 | — | VS check (§5): Debug deploy, scripted session, C1 check, Debug replay pair; Release deploy and replay pair. No code change. |

Suites at `25a0c0b515`: LanguageService.Tests 128 passed, XSharp.Syntax.Tests 11,462 passed, 0 failed; gate PASS with
`baseline.tsv` unchanged (last run on `99fcb3fd1c`; the final fixes touch neither the parser nor the gate). 43 files,
+6,684 / −1,063 lines over the branch range.

## 3. Corpus comparison (spec §6.2)

Details and the per-consumer table: `phase1-evidence/colorization-b/seam-runs.md`.

### 3.1 Line tokens (colorseam, area `lines`)

Per line the old lexer's `LineTokens(line, false)` against the tree source's (type, text, start, stop, line, column,
channel, original type of a UDC keyword). Causes (counted per token pair, or per line for whole-line causes):

- `udc-wordlist`: only the UDC marking differs (the word-list gaps, OI-031);
- `vsparser-keyword`: as in increment A (0 everywhere);
- `old-column-quirk`: the old lexer's column is one short per `;` earlier on the line or behind a `;` continuation, the
  tree's column equals start minus line start (ruling R7, widened R11);
- `lexer-text`: the old lexer rewrites the text (`_` digit separators removed, a doubled quote read as one, a FoxPro `;`
  continuation inside a string skipped); the tree keeps the source text (R12, R20);
- `old-line-quirk`: the old lexer's Line runs one short after a FoxPro string with a `;` continuation, so its per-line
  grouping is off; named only when the regrouped old line pairs with the tree line (R14);
- `ctrl-z-eof`: the old lexer ends the file at U+001A (R13);
- `directive-pieces`: a directive as the last line without a line break, where the old lexer adds a zero-width EOS on the
  preprocessor channel (increment A P4a).

| Area | Files | lines equal | udc-wordlist (lines) | old-column-quirk | lexer-text | old-line-quirk | ctrl-z-eof | directive-pieces | other |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| IDE fixtures | 75 | 58 | 14 | 48 | 1 | 0 | 0 | 0 | **0** |
| FoxPro fixtures | 21 | 20 | 8 | 0 | 0 | 0 | 0 | 0 | **0** |
| Repo, all | 2,356 | 1,476 | 3,257 | 31,681 | 100 | 21 | 1 | 1 | **0** |
| Base A | 4,184 | 2,449 | 0 | 29,266 | 4 | 0 | 0 | 80 | **0** |
| Base B | 45,666 | 26,008 | 0 | 301,131 | 66 | 0 | 0 | 49 | **0** |

Colors, line flags and regions stay as in increment A (repo `udc-wordlist` colors restricted to Core and VO: 835 in 71
files, against 828 in 69; the other dialects joined the scope since). New parse failures and old self-check failures 0.
Base A ran with the rules before fix round 1, base B with those before round 1 and round 2 (ruling R17); the later rules
can only rename causes or make pairs equal, and both bases had none of the affected causes.

**Context fixes** (spec §3.3, counted, not causes): on a line the tree reads as comment, excluded code, text block or a
`#command` continuation, the old lexer's lex of that line alone reads code. Repo 6,053 / 5,116 / 66 / 284 lines (comment /
excluded / text / directive), base A 4,984 / 9,570 / 0 / 0, base B 37,773 / 430 / 0 / 0. On the new path format-on-type,
completion and matching use the contextual reading on these lines.

**Two tree defects found and fixed** (red tests first): the tree's zero-width `OmittedExpressionToken` (as in `{ |x|, x }`)
reached the consumers as a token of unknown type; `>>` came as one RSHIFT (the parser joins it) where the old lexer and the
lookup expect two GT tokens (110 repo lines in 39 files, 78 lines in base A). A leading U+FEFF in a token's text is kept out
of the text and in the span, as the old lexer does (R12).

### 3.2 Consumer results (corpus test)

`TokenSeamCorpusTests` runs the VS-free consumer cores on both sources at 20 positions per file (`Random(20261105)`, even
positions moved to the line start): CaseEdits (format-on-type, with UDC keyword case on and off), CanChangeLine,
MultiLineCommentStart, IdentifierAt, EntityImplements, the proximity expressions, the three tokenizer entry points,
IsFirstTokenOfStatement, UdcSymbol and LineKeywords.

| Area | Files / positions | equal results | other |
|---|---|---:|---:|
| IDE fixtures | 75 / 1,500 | 18,846 | **0** |
| FoxPro fixtures | 21 / 420 | 4,808 | **0** |
| Repo | 2,356 / 47,120 | 871,667 | **0** |
| Base A | 4,184 / 83,680 | 1,535,950 | **0** |
| Base B | 45,666 / 913,320 | 15,247,769 | **0** |

The named differences are the causes of §3.1 (in the tokenizer and proximity cores mostly `udc-wordlist` and
`old-column-quirk`), the context fixes (CaseEdits only), and UdcSymbol (the old token has a rule location, the new never,
B5: repo 248, IDE 6, FoxPro 8). Visible effects on the new path: the debugger gets the source spelling of a literal
(`1_000`, `"a""b"`; repo 40 proximity results) and completion / quick info on a UDC keyword offer no rule (B5).

### 3.3 The line lex's UDC marking (format-on-type)

Fix round 1 counted the UDC marking of the two one-line lexes (`udc-wordlist:lexline`): the tree's `LexLine` marked every
line-start standard-header command word, the old preprocessor only words of a matching rule. Repo: 33,315 words marked only
by the tree (ENDIF, END, NEXT, SET, ENDDO, DEFAULT, ENDCASE and identifiers such as `total`), 892 only by the old lexer
(TO, INTO, VALUES, ON). With the default settings (keyword case Upper, identifier case on, UDC keyword case off)
format-on-type would have stopped upper-casing `endif` and lost identifier case on `total := 1`, a default-visible
regression (ruling R16). Round 2 took the marking from the old one-line lex (§6.1): 0 / 0 on IDE, FoxPro and repo, CaseEdits
equal apart from context fixes, colors byte-identical. Bases A and B were not measured for this column.

## 4. Incremental (spec §6.3) and OI-158

**Line tokens after incremental updates** equal those after a full parse of the same text (both `withContinuation` forms,
all members, no UDC location on either side):

| Document | versions | incremental | lines compared | line failures |
|---|---:|---:|---:|---:|
| built-in | 4,350 | 2,229 | 27,571 | **0** |
| concat-fox (21 FoxPro fixtures, 300 edits plus typing) | 4,950 | 3,619 | 52,330 | **0** |
| concat-vo (1,100 edits plus typing) | 6,550 | 5,290 | 566,993 | **0** |
| concat-core (1,100 edits plus typing) | 6,550 | 5,465 | 1,143,363 | **0** |

The chains used `keystroke-edits.tsv` (1,100 edits per document), not the 5,000-edit list, and no negative control for the
line check was run.

**OI-158** (`e209bdb801`):

1. **Region self-check:** every Nth incremental region derivation is compared with a whole-file walk (Debug N = 1,
   Release N = 64); a mismatch is logged, the whole-file set kept and chained from. VS: 10,029 checks (Debug) and 156
   (Release), 0 mismatches.
2. **`LexInLine` cache test** with one green trivia under two line texts (`SkippedTokens_LexInLineCache_InvalidatedByLineContext`);
   real updates never reuse such a trivia across an edit on its line, so the test substitutes the green node. Mutation
   check: without the Before/After comparison it fails.
3. **Typing cases** `;` (line end and random), `#ifdef X` / `#endif` and `TEXT` / `ENDTEXT` wrapped around existing runs:
   built-in 4,350, concat-core and concat-vo 14,550 versions each, 0 failures, 0 set failures.
4. **Re-walk start** at the window start and the earliest reaching run by binary search over a prefix maximum of run ends;
   the mean window lines are unchanged (12.18 / 153.87 / 100.17), the gain is CPU only and not timed. The re-walk start at
   F is practically never reached by the chain (deferred, OI-190).

## 5. VS (spec §6.4)

Run data: `phase1-evidence/colorization-b/vs-runs.md`. The workstation was locked during the scripted session: typing went
through DTE (`TextSelection.Text`, `NewLine()`), commands through `ExecuteCommand`, results were read with UIA and from the
log.

### 5.1 Scripted session, option on (Debug deploy)

A VO project (concat-vo.prg and a check file), the FoxPro check project of Dialects 2 and a Core console project. Each
command was followed by a probe edit so that the new-parser log line reports the buffer's counters; deltas per command
(lazylex / oldlex / linelex / udclex):

| Command | Delta |
|---|---|
| open, typing (`if` / `endif`, `IF` / `ENDIF`), quick info (member and UDC keyword), peek, comment / uncomment, caret on identifiers, light bulb | 0/0/0/0 |
| completion after `:` / `.` | 0/0/1/1 |
| parameter info | 0/0/5/5 |
| Format Document: check file / FoxPro file / concat-vo | 0/0/23/23, 0/0/85/85, 0/0/5,875/5,875 |
| Find All References (Core, VO) | **1/3/0/0** per call |
| build, breakpoint, Autos, step over | 0/0/0/0 |

- Every command worked. Quick info on the UDC keyword DEFAULT showed nothing, as B5 expects. The light bulb offered
  "Implement interface". Autos listed the proximity expressions, but the expression evaluator failed with
  `TypeLoadException`s: the GAC'd `XSharp.Evaluator` does not match this branch's `XSharp.CodeAnalysis` (environment, D3,
  OI-187).
- `oldlex` and `lazylex` are 0 for every command except Find All References, which reads the whole-file token list of the
  buffer's `XDocument` (`FindReferencesCommand`, ruling R10, OI-181).
- `linelex` equals `udclex` after every command: every counted line lex was a just-typed / formatted line, and each paid one
  VSParser lex for the UDC marking (§6.1). Typing through DTE gave 0 line lexes; it is not certain that this path reaches
  format-on-type as real keystrokes do (OI-187).
- Comment inside a `/* */` block followed by Uncomment strips the block's opening `/*` (D4); byte-identical with the option
  off, so pre-existing (OI-185).

### 5.2 C1 check, option off

Find All References on a local used inside `i"...{x}..."`: Core 3 rows and VO 4 rows, the interpolated references listed,
the name in a block comment not listed. The final-review defect C1 is fixed on the old path (B2 holds).

### 5.3 Replay pair, Debug deploy (counters)

5,000 timed inserts with undo on concat-vo (vsrun, pinned, assembly check by SHA-256 because the deploy rewrites write
times). ON: 10,201 new-parser lines, all `lazylex=0 oldlex=0`, final counters 0/0/0/0, `regioncheck=10029/0`; OFF: no
`XSharp.Syntax.Ide` line. Analyzer: samples 5,000 / 5,000, a / c true / true, `colorsFaster` true, oldLex / lineLex / udcLex /
lazyLex 0. The times do not decide Gate 1: Debug code plus a whole-file region check on every version (step total 53.69 /
83.14 ms; without `regions=` about 15.87 / 28.18 ms). The ON log has 8 `KeywordMatchingTagger.GetTags`
NullReferenceExceptions (`KeywordMatching.cs:180`), the OFF log none; the same exception was seen once in an older
option-off log (D8, OI-184).

### 5.4 Replay pair, Release deploy (Gate 1 step numbers)

Release build of `25a0c0b515` by the §9.3 procedure, VSIX contents copied into the hive, `/updateconfiguration`;
`RegionCheckInterval = 64` and no `DisableOptimizations` verified with ilspycmd.

| | increment A §9.3 p50 / p95 | **this run** p50 / p95 |
|---|---:|---:|
| reparse | 0.30 / 1.08 | 0.26 / 0.96 |
| adapter | 1.74 / 2.87 | 1.61 / 2.66 |
| convert | 2.76 / 3.51 | 2.70 / 3.45 |
| apply | 6.12 / 7.37 | 5.77 / 6.85 |
| **step total** | **11.99 / 25.88** | **11.36 / 26.09** |
| new colors | 1.48 / 2.09 | 1.46 / **5.88** |
| colors UI share | 0.050 / 0.133 | 0.044 / 0.134 |
| old step (OFF) | 60.77 / 87.47 | 61.46 / 134.68 |
| old colors (OFF) | 48.81 / 115.28 | 48.48 / 153.56 |
| oldLex / lineLex / udcLex / lazyLex | – | 0 / 0 / 0 / 0 |
| `colorsFaster`, verdict a / c | true, true / true | true, true / true |

**Gate 1 step total: met.** p50 is 0.63 ms better, p95 0.21 ms (0.8 %) worse, inside the run spread (the two increment A
pairs differed by 1.5 ms at p95); every stage is at or below §9.3. The region derivation is unchanged (10,029 incremental
p50 0.108 ms, 172 whole-file walks). **The new colors' p95 rose to 5.88 ms:** the 156 self-check versions pay a whole-file
walk (colors p50 / p95 11.9 / 24.9 ms on those versions), which together with the 172 whole-file repaints moves the p95 into
the tail; without the check versions the colors are 1.45 / 2.28 ms. The colors target of §9.3 (p95 ≤ 25.3 ms) still holds;
the step total does not contain the check (ruling R25, OI-183). The OFF run's heavier tail is machine state of that run
(11 guard repins). The OFF log has one NullReferenceException in `XDatabase.UpdateFileContents` / `WriteLocalFunctions`
(old path, 1 in 10,200 versions; OI-186); the ON log has no `KeywordMatchingTagger` exception.

## 6. Deviations from the spec and the plan

### 6.1 Amendment to B6 (approved by the user 2026-11-07)

B6 said the just-typed line is lexed with the new parser's lexer, not with VSParser. As built, the tree source's one-line
lex (`LexText` / `LexLine`) keeps the new lexer's kinds, roles, spans and dialect forms, but **takes the UDC keyword marking
from the old one-line VSParser lex** of the same line (`XDocument.LexLineAlone`, lexer plus the preprocessor's rule match):
a piece is `UDC_KEYWORD`, with the old token's original type, exactly where the old lex has a default-channel
`UDC_KEYWORD` of the same span. Why: the new side has only the first words of the rules (OI-031, option a+), and a
one-line parse marks a lone `ENDIF` as well; the word list made format-on-type re-case differently on 33,315 repo words with
the default settings (§3.3). The old path makes the same call for the same consumer, so the cost per formatted line is the
old path's cost.

Each VSParser call is counted as `udclex=` on the new-parser log line (beside `oldlex=`, which still counts document-token
reads, and `linelex=`, which counts the seam's one-line lexes), and `--analyze-vs-log` reports `udcLex`. Measured in VS: 1
per completion, 5 per parameter info, about one per line of a Format Document (§5.1). The user's goal stays that the old
lexer can be removed from the editor completely; until a native rule match (OI-030 option b) or the native lexer (OI-145)
replaces this call it must stay, and the option must stay switchable (OI-182). The spec carries a dated amendment note
under B6.

### 6.2 Other deviations

- **Find All References** (`FindReferencesCommand`, from dev PR #2148, after the spec's inventory) still reads the
  buffer's whole-file `XDocument.Tokens` (ruling R10): on the new path 1 lazy whole-file lex and 3 counted reads per call.
  Moving it needs a whole-file or windowed token API on the seam (OI-181).
- **The lookup's fallback** without a document (`location.Tokens` null) keeps today's `GetTokensInLineAndFollowing` read,
  and **Find All References' private documents** (`ReferenceDocumentSource`) still lex candidate files with VSParser; both
  are uncounted (no hook) and listed under OI-181.
- **`GetLineIndent(-1)`** answers indent 0 instead of throwing (both paths; an END-of-type keyword on line 0), an old-path
  change on an exception path, not decided (OI-189).
- **Context wins** (spec §3.3): formatter, completion and matching treat comment, excluded, text and `#command`
  continuation lines by their context on the new path (§3.1 counts); this is the intended behavior, not a regression.
- **The Debug replay pair** cannot decide Gate 1 (region check on every version); the verdict comes from a second, Release
  pair (ruling R23).
- **Base A and base B** were not rerun with the final cause rules (R17); their `lexline` columns were never measured.
- **The manual check** (plan Task 11 Step 5) was not done (§7).

### 6.3 Controller rulings

Each ruling with what it costs if it is wrong. Numbered here in ledger order (R1–R3 are the pre-flight rulings).

| Ruling | Decision | Cost if wrong |
|---|---|---|
| R1 | Run Tasks 1–10 and the Task 11 compile check before any deploy or Exp run; then ask the user (another session used VS). | Only a later start of the VS steps. |
| R2 | colorseam `lines` re-implements the member comparison of `SeamFixtures.AssertSameTokens` (the test project is not referenceable from the tool). | Two member lists (and later the cause rules) to keep in sync. |
| R3 | `SeamFixtures.XDocumentLines`, a copy of the classifier's grouping loop, is the test oracle, not duplication. | None. |
| R4 | `LexText` takes `XSharpParseOptions` (the bootstrap rename of `CSharpParseOptions`). | None (same type). |
| R5 | A lone FoxPro ENDDEFINE is a `UDC_KEYWORD` with original kind ENDDEFINE (standard-header command word). | None; consistent with the UDC marking. |
| R6 | The test project gets `System.Runtime.CompilerServices.Unsafe` 6.0.0 (net48 runtime needs it for `XSharp.CodeAnalysis`). | One more rebase-conflict line. |
| R7 | The old lexer's column quirks (after a block-comment end, after a `;` continuation) are a cause class `old-column-quirk`, not `other`. | A consumer that depends on the quirk differs on the new path. |
| R8 | The tokenizer reads the source of `location.Snapshot`, not the buffer's current snapshot. | A Find All References race reads the document's tokens instead of a fresh lex alone. |
| R9 | Old-path lex-alone reads while the option is on and no source is installed yet count as `oldlex`. | A few counted lexes at document open (none seen in VS). |
| R10 | `FindReferencesCommand`'s whole-file `Tokens` reads are not moved in increment B (OI-181); VS reports them separately. | Find All References keeps one lazy old lex per version on the new path (measured: 1 lazy lex, 3 reads per call). |
| R11 | `old-column-quirk` widened to "behind any `;` of the line"; the tree column must equal start minus line start. | A consumer reading the old column behind a `;` sees the corrected one. |
| R12 | `lexer-text` named for `_` digit separators and doubled quotes; a leading U+FEFF is kept out of the synthetic token text instead (a BOM in an identifier breaks lookups). | Consumers (the debugger's proximity expressions) get the source spelling on the new path. |
| R13 | `ctrl-z-eof` named, with the tree-side constraint (only whitespace after U+001A). | None beyond one repo line. |
| R14 | `old-line-quirk` named only after tightening (regrouped old tokens, all other members equal per pair). | More cause code in two copies (R2). |
| R15 | First reading: the line lex's command-word marking stays in the `udc-wordlist` family (`udc-wordlist:lexline`), deferred to OI-031. | Superseded by R16. |
| R16 | Revises R15: the over-marking is fixed in Task 10 round 2 (default-visible formatter regression). | More work in Task 10; the colors keep the word list (OI-031 unchanged). |
| R17 | The chains and base B are not rerun after round 1 (base B labelled run2); the repo is rerun. | Base B's final-rule and `lexline` numbers are not measured. |
| R18 | The raw U+FEFF literals in two sources are replaced in the round (no invisible characters for escapes). | None. |
| R19 | The new path's per-line call into the old one-line lex is accepted for increment B, but must be counted, and replacing it is an open item. | A counter change (done as `udclex`, final fix I2). |
| R20 | `lexer-text` third form (FoxPro `;` continuation inside a string) accepted. | A consumer reading the old continuation text of such a string differs. |
| R21 | One fix wave for final review C1, I1, I2, I3; the B6 amendment goes to the user with the deploy question; the other minors become open items. | One more fix wave. |
| R22 | User, 2026-11-07: B6 amendment accepted, deploy and Exp go. | — |
| R23 | The Gate 1 verdict needs a Release deploy and a new ON/OFF pair; the user is asked first. | One extra one-hour pair. |
| R24 | D8 (`KeywordMatchingTagger` NRE), D4 (Uncomment in a block comment), D3 (GAC'd evaluator) are pre-existing or environment and go to the open items; none blocks increment B. | D8 is an increment-B race and needs a fix. |
| R25 | The colors p95 rise from the Release region self-check is accepted (target p95 ≤ 25.3 ms holds) and becomes an open item. | One small follow-up change. |
| R26 | The OFF-run NRE in `XDatabase.UpdateFileContents` / `WriteLocalFunctions` is pre-existing and goes to the open items. | An old-path race needs a fix. |
| R27 | User, 2026-11-07 ("mach weiter"): the manual check is not done; Task 12 goes on and lists it as open. | Findings of a later manual check need a follow-up. |

## 7. Manual check (plan Task 11 Step 5): not done

The user chose on 2026-11-07 to go on without the manual check in VS. It stays open (OI-187). What it was meant to cover,
and what the scripted run does not:

- **Format-on-type by hand.** The scripted run typed through DTE (`TextSelection.Text`, `NewLine()`), not real keystrokes,
  and those edits produced 0 line lexes; whether format-on-type (keyword case, identifier case, UDC keyword case on the new
  path with the B6 amendment) behaves as on the old path is covered by the corpus test and the fixture tests, not by hand.
- The visible results the locked workstation hid: quick info contents, peek, the light bulb's insert text, identifier
  highlight, colors after a command.
- Option on and option off side by side, and the debugger's Autos values (the Exp hive now holds a Release
  `XSharp.Evaluator` matching this branch; whether that removes D3 was not checked).

## 8. Known gaps and deferred findings

From the ledger's minor findings and the run notes; none blocks OI-153. Grouped as in the open items (§9).

- **Seam and sources** (OI-188): the grouping loop exists three times (classifier, `LexerTokenSource`, test oracle);
  `SyntheticTokens` recomputes line and column per token; `XsToken` grew from 20 to 24 bytes; the tree's `LexLine` on
  whitespace-only or empty lines is untested; `TokensOnLine` continuation differs between same-version and shifted sources;
  the shifted block-comment start line is a clipped token, the same-version one whole (undocumented); `GetTokenSource`
  dispatch duplicated in `Extensions` and `XDocument`; `TokenAt` walk-back can lex many lines; the exception fallback counts
  `oldlex` with a no-lex lexer; no unit test for `SnapshotLines` / `OldPathTokenSource` (they need a VS snapshot); a test
  comment at `SnapshotTokenSourceTests` :272 does not match its fixture; a double copy per cached line in
  `LineListTokenSource`; the UDC piece of the line lex takes the old token's original type; FoxPro chain test copies
  `UniformEdits`; `LexLine` has no multi-line state (by design, B6 plus `IsNonCodeLine`).
- **Consumers** (OI-189): `GetLineIndent(-1)` now 0 instead of a throw; stale comment in `GetLineKeywordsAsync`; settings
  read twice per line in `FormatLineCase`; the `OriginalKeyword` test copies the formatter's UDC branch, never exercised;
  a new `SnapshotTokenSource` per call in the indent walk-back loops; `ImplementInterfaceProvider.SearchImplement` is dead
  code carrying seam logic; unused using in `IdentifierMatching.cs`; parameter name in the proximity range check;
  `XSharpSearchLocation._tokens` copied by `With()` clones; no test for a null source and no plain `includeKeywords`
  characterization in the tokenizer tests; `AdjustStartLineNumber` reads current line states while tokens come from the
  location's snapshot; `XSharpQuickInfo` reads `location.Tokens` without a null check; the quick-info test re-implements the
  expression; the debugger gets the source spelling of `1_000` / `"a""b"` (R12).
- **Counters, probe, self-check, tooling** (OI-190): the probe's log and stack walk not in try/catch; no `XDocument`-level
  wiring test; `IsProbeFrame` untested; the counters are bound to a classifier instance; the first-read log is once per
  document lifetime; `XSharpClassifier` :648 `Tokens != null` counts one extra `oldlex` per parse once a consumer has
  materialized the version; `SwitchToLexer` fallback line lexes count only as `linelex` (they are VSParser lexes); an old
  Bench misreads `udclex` logs; the re-walk start at F is practically never reached by the chain; a self-check exception is
  counted as a mismatch; the Debug `regions=` time includes the self-check walk; the ColorSeam typing glues a closer to the
  last line without a line break; the corpus test's direction label for two-way lines; bases A and B never measured for
  `lexline`; colorseam on the repo is about 3 times slower (25 minutes under load) with the line lex; the chains used the
  1,100-edit list and had no negative control for the line check.
- **Resolved during the increment** (ledger minors closed by later work): old-path lexes uncounted while the option is on
  and nothing is installed (Task 3; counted since Task 8, R9); `OldPathTokenSource` re-lexing a version whose lists were set
  without a source (Task 4; final fix C1); the test pinning the installed header's line and column (Task 7; final fix I3);
  `linelex` mixing the tree's line lex and the VSParser UDC lex, without a counter test and with a stale counter doc
  (Task 10; final fix I2, `udclex`).

## 9. Open items

Updated in `../open-items.md` (next free ID OI-191):

- **OI-153** and **OI-158** done (`1de33364b8`..`25a0c0b515`).
- **OI-181**: Find All References' whole-file token reads, the lookup fallback without a document, and the private
  reference documents' VSParser lexes.
- **OI-182**: the VSParser UDC lex (`udclex`) on the new path's line lex, and the `SwitchToLexer` line lexes; needs a native
  rule match (OI-030 option b) or OI-145 before the old lexer can go; until then the option stays switchable.
- **OI-183**: the Release region self-check raises the colors p95 to 5.88 ms (off in Release, or a lower rate).
- **OI-184**: `KeywordMatchingTagger.GetTags` NullReferenceException (`KeywordMatching.cs:180`, D8).
- **OI-185**: Comment / Uncomment inside a `/* */` block strips the block's opening `/*` (D4, pre-existing).
- **OI-186**: NullReferenceException in `XDatabase.UpdateFileContents` / `WriteLocalFunctions` on the old path.
- **OI-187**: the manual check (§7), including format-on-type by real keystrokes and the debugger evaluator (D3).
- **OI-188**, **OI-189**, **OI-190**: the deferred minors of §8 (seam and sources; consumers; counters, probe, self-check
  and tooling).
- Existing and touched: OI-030 (B5: no UDC rule location on the new path until it is done), OI-031 (word-list gaps, now
  only in colors and the whole-file line tokens), OI-145 (native lexer), OI-180 (the lookup chain on `XsToken`).
