# Phase 1 IDE Integration, Brake Settings on the New Lexer (OI-231, OI-226) — Report

| | |
|---|---|
| **Items** | OI-231, OI-226 (`../open-items.md`); follow-ups OI-234 to OI-236 |
| **Spec** | `2026-11-12-parser-phase1-brake-settings-new-lexer-design.md` (goals G1–G4) |
| **Plan** | `../plans/2026-11-12-parser-phase1-brake-settings-new-lexer.md` (6 tasks) |
| **Branch** | local `feature/parser-phase1-diff`, `d55c55ea7a..fea20e464d` (§2), plus the docs commit; not pushed |
| **Evidence** | Task reports, reviews and VS run material in `.superpowers/sdd/2026-11-12-parser-phase1-brake-settings-new-lexer/` (local, not committed): `progress.md`, `task-N-report.md`, `task-N-review.md`, `task-5-checks-report.md`, `task-5-vs-report.md`, `final-review.md`, `fix-wave-report.md`, `fix-wave-review.md`, `run/`; counts and times only |
| **Status** | Done 2026-11-13: with the option on, the old lexer is unreachable on the editor paths, including both brake boxes and the color dump; no brake parses the buffer; compiler output unchanged; checked in VS (Exp) except the items in §6; the fix wave of the final review deployed to Exp and checked with the option off |

## 1. Summary

**With the option on, nothing in the editor reads the old lexer any more.** After OI-159 / OI-219 the old lexer was reachable
with the option on only through the two brake boxes of *Tools → Options → Text Editor → X# → Intellisense* and through the
`XSHARP_COLOR_DUMP` diagnostic. Both are gone. The boxes keep their meaning (an emergency brake: as little work as possible,
no parse); only the lexer behind them changed.

- **G1, Disable Entity Parsing.** Each version is prepared lazily and the lexer-only source of the new lexer is installed
  (colors, regions, line flags, repaint). No parse, no model change (an installed model stays). One log line per installed
  version, `Colors source=lexonly v=<n> reason=brake lexonly=<count> buffer=<id>`; each version is counted once.
- **G2, Disable Syntax Colorization.** No colors, no parse and, as before, no document is created. A document that exists
  already (box ticked while the file was open) is prepared lazily; token consumers read the installed source through the seam,
  or the per-version lexer-only cache, never `OldPathTokenSource`. An installed source keeps its colors until the box is
  unticked (as the old path keeps stale colors).
- **G3.** `oldlex` is attached on these paths and stays 0; `lazylex` (whole-file materialization) takes the lexer-only list
  (`BrakeTokens`), never `TokenBridge.Lex`, which parses. Signature help lexes its argument substring with the new lexer
  without counting a version (T3-C1).
- **G4, OI-226.** `XDocument.GetTokensInSingleLine` and `CheckIdentifierIndex` are removed; the color dump itself stays. Doc
  comments that cited the removed method now cite `XDocument.TokensInSingleLine` (final review M2).
- **Guards, not absence of a document.** `ParseAsync` returns at once in brake mode, so `Parse()` and `LexAsync` parse nothing;
  `ParseCompleted` is not raised.
- **Analyzer.** The Bench's VS log analysis has a `brake` field (count of `reason=brake` lines); `lexOnly` reads the running
  count from the brake lines and the F1 line.

## 2. Commits (local, not pushed)

| Commit | Task | Content |
|---|---|---|
| `a4058a24c7` | spec | Design |
| `d55c55ea7a` | plan | Implementation plan |
| `51f2d13bf8` | T1 | OI-226: remove `GetTokensInSingleLine` and the old-lexer identifier check of the color dump |
| `f7f6a7a234` | T2 | Disable Entity Parsing colors from the new lexer's lexer-only view |
| `6a95eb0218` | T3 | Disable Syntax Colorization serves tokens from the new lexer |
| `a8fb5a8bde` | T3 | Signature help lexes the arguments with the new lexer under a brake |
| `f3cd27ce62` | T3 fix | Signature help under a brake counts no `lexonly` (T3-C1) |
| `4cc7c08f29` | T4 | `brake` field in the VS log analysis (Bench) |
| `9a86413488` | fix wave | Analyzer `lexOnly` reads the brake and F1 lines (I1, M4) |
| `fea20e464d` | fix wave | One brake predicate, comments, test (M1, M2, M3) |

Task reviews: all spec compliant, 0 Critical, 0 Important (Task 2: 5 Minor, Task 3: 3, Task 4: 2).

## 3. Outcome per verification criterion (spec §6)

| # | Criterion | Result | Evidence |
|---|---|---|---|
| 1 | Unit tests: source and lexer per mode (option off/on × each box), brake never parses, `MaterializeTokens` yields the lexer-only list, `oldlex` attached and 0 | Met | LS 198 / 0 failed; Syntax 11,635 / 0 failed. The tests that need VS types are VS-check items (ruling R1) |
| 2 | Full checks: Syntax suite, LS tests, gate (repo + both external bases, `baseline.tsv` unchanged), Gate 0, compiler output, VS 2019 `LanguageService.csproj` | Met; one expected item (§4) | §4 |
| 3 | VS check with each box ticked: open, typing, CompleteWord, ParameterInfo, FormatDocument, brace matching | Met for everything that could be driven; not driven: §6 | §5 |
| 4 | Ticking and unticking while the file is open: colors kept, `oldlex` 0, no parse while ticked, a parse right after unticking | Met | §5 |
| 5 | Option off: the old path's lines | Met | §5 |
| 6 | `XSHARP_COLOR_DUMP` set, option on: no `ColorDump identifiers` line, no old lex | Met | 0 lines in both option-on runs |

## 4. Measurements

Head `4cc7c08f29` for the checks; the two test suites were run again after the fix wave.

| Check | Result |
|---|---|
| Syntax suite (Debug, net9.0) | 11,635 passed, 0 failed (after the fix wave too) |
| LanguageService.Tests (net48) | 198 passed, 0 failed (after the fix wave too) |
| Gate, repo | PASS: baseline new 0 / changed 0 / fixed 0 (`baseline.tsv` unchanged); the allowlisted Oracle disagreement 1; crashes 0 |
| Gate, external base A | PASS: U 0, M other than `xsparser:*` 0, V 0, crashes 0 |
| Gate, external base B | FAIL by exactly one known item: 1 in-scope mismatch without an `xsparser:*` cause, consistent with OI-228 (U 0, V 0, crashes 0) |
| Gate 0 (Release, net48, seed 4711) | `keystrokeNet48.newParser.withDiagnostics.p95` = 3.531 ms (limit 10; last 2.901); p50 0.31 ms; old editor path p95 770.8 ms |
| Compiler output (ruling R2) | `git diff --stat f42a02f2e8..HEAD -- src/Compiler`: 2 files, all under XSharpSyntax.Bench / XSharpSyntax.Tests; no compiler source touched |
| VS 2019 `LanguageService.csproj` | 0 errors |

## 5. VS check (Exp, Debug deploy with the user's OK 2026-11-13)

Four runs on a copy of a repo sample file in a scratch VO project; edits not saved. R1 option on, entity parsing ticked; R2 option
on, colorization ticked; R3 and R4 option off with the same boxes. The deployed assemblies were verified by content: the brake
helpers are present, `GetTokensInSingleLine`, `CheckIdentifierIndex` and `ColorDump identifiers` are absent, and
`XSharp.Syntax.Ide loaded=True` with the option on, `loaded=False` with it off.

- **Entity parsing ticked (R1).** Colors from the first paint; 30 `reason=brake` lines over 30 versions, none twice for one
  version, `lexonly=` on them runs 1 to 30; no `new parser v=` and no `ParseAsync` while ticked; `oldlex` 0, `bridgelex` 0,
  `lazylex` 0 on all 30 `Colors cost` lines. CompleteWord, ParameterInfo (typing a comma added no `lexonly`), FormatDocument and
  identifier matching work; keyword matching finds 0 because it needs parse blocks, as the old path with entity parsing off.
- **Colorization ticked at open (R2).** No classifier line at all: no install, no document, no parse, 0 `reason=brake`, 0 `oldlex`.
- **Switching.** Untick entity parsing: the next edit parses (`new parser v=27`, tree source installed). Tick it with a tree
  source installed: the tree colors stay for one more version, the next edit installs `reason=brake`, the model stays (the
  dropdown shows the member), no parse afterwards. Colorization unticked: parse at once; ticked again: the installed tree
  colors stay, versions are only prepared lazily, no parse, no install, `lexonly` 0 (the consumers read the installed source).
- **Color dump set.** 0 `ColorDump identifiers` lines; the dump lines say `source=lexonly` / `source=tree`.
- **Option off (R3, R4).** The old path's lines (`BuildColorClassifications`, `SourceWalker -->> Lex()`, old parser) and none
  of `new parser`, `reason=brake`, `lexonly`, `oldlex`, `lazy full lex`.
- **Bench log analysis.** R1: brake 30, lexOnly 25, oldLex 0, bridgeLex 0 (before the analyzer fix, §7); R2: brake null, 0 for
  the rest; R3 / R4: no new-path fields.
- **Restore.** `EditorSettings.json` restored (hash equals the original); all four Exp instances closed through `DTE.Quit()`;
  the user's own VS was not touched.

## 6. Not verified

- **`///` → `Parse()` path (T2 item 1)** and the **dropdown forced repaint (`ForceClassifyAsync`, T2 item 5)** were not driven
  in VS (locked workstation, no keyboard input; the dropdown selection raised no event through UIA). Covered by unit tests only
  (`Brake_ParseCall_NoParseNoEvent` for the guard).
- **Whole-file `lazy full lex` under a brake** was not triggered in any run: signature help reads the token source, not
  `XDocument.Tokens`. `BrakeTokens` is covered by unit tests only.
- **Colors** were checked from install lines, color dumps and cost lines, not visually (locked screen).
- **The fix wave** was first judged from source only (`ColorsFromParse()` now calls `TokenBridge.BrakeSet()` on the
  option-off path too). On 2026-11-13 head `35527580b3` was deployed to Exp (hive DLLs checked with ilspycmd: the shared
  `NewPathSources.BrakeSet`, no `UsesTreeColors`) and the option-off case checked in VS: with both boxes off and with Disable
  Entity Parsing ticked, typing and CompleteWord logged `XSharp.Syntax.Ide loaded=False` on every color dump (9 of 9 each,
  `XSHARP_COLOR_DUMP` set) and no `new parser v=` line. The brake matrix itself was not re-run on this head.
- A `new parser v=` line right after ticking a box is the parse that was already in flight (final review M6), not a brake that
  parses.

## 7. Deviations and rulings

- **R1** Tests that cannot avoid the classifier's VS types are VS-check items (Task 5), the decision logic sits in VS-free
  helpers (`NewPathSources`). Cost if wrong: weaker unit coverage, caught in VS.
- **R2** Compiler check = diff of `src/Compiler` shows only Bench/Tests changes, no compiler test run: no compiler source is
  touched and the previous reference logs were deleted with their workspace. Holds (§4).
- **R3** In brake mode with colorization ticked, Task 2 neither creates a document nor installs colors (Task 3 completes the
  branch), so Task 2 ships no behaviour Task 3 must undo (spec 4.3).
- **T2-C1** The brake install lexes the whole file on `LexAsync`'s thread (UI at open): the same place as `ClassifyBuffer` on the
  old path, the new lexer is not slower. Cost if wrong: a UI pause on huge files, not measured separately.
- **T2-C2 / T2-R1** `UsesTreeColors()` left to the reviewer (deleted in the fix wave, M1); signature help's argument lexing
  switches to the lexer-only list in brake mode (spec 1.3), the old-lex branch for option off unchanged.
- **T3-C1** Signature help under a brake uses the non-counting lexer-only lex (a substring is not a version). Fixed in
  `f3cd27ce62`.
- **T3-C2** `ForceClassifyAsync` may repaint an installed source with colorization off: spec 4.3 keeps an installed source
  until unticked, as the old path keeps stale colors.
- **VS check rulings.** `///` Parse() and the dropdown repaint accepted on unit tests (§6); no `lazy full lex` in the matrix,
  accepted; colors from logs, accepted.
- **ParameterInfo parses a DB-built source under a brake** (`XDbResultHelpers.BuildFullFuncsInFile`: not the buffer, outside
  anti-goal 1.3 by its wording, like Find All References). Recorded as OI-234 together with the other parse work found by the
  final review (`XSharpLookup.FindMember`'s `file.Parse()` fallback, the Go To Definition SourceWalker parse, `WarmUdcHeader`),
  not fixed here: explicit user actions, not the buffer's colorization path. Cost if wrong: a brake that still does some parse
  work on those commands.
- **NRE in ParameterInfo and `Goto failed` with colorization ticked at open and no document**: pre-existing (the option off
  does the same, code from 2023). OI-235, not fixed here.
- **Analyzer identity.** Spec §4.2 says "`lexonly` minus `brake` = failed versions". In VS the analyzer's `lexOnly` ignored the
  brake lines and gave 25 against brake 30. After the final review's fix (I1, `9a86413488`) `lexOnly` is the maximum over the
  new-parser lines, the brake lines and the F1 line, and the identity reported is **`lexOnly − brake ≥ 0`, an upper bound on the
  versions that were lexer-only for another reason** (F7 pre-install sources, F6 bridge crashes and F1 failures also count). It
  is not the equality of the spec.
- **No second Exp deploy for the fix wave** (§6), ruled with the cost named there.
- **Minors left on purpose** (final review M5–M10, counter or cosmetic effects only, no parse under a brake): OI-236.

## 8. Final review

Whole-branch review of `f42a02f2e8..4cc7c08f29`: ready after fixes, 0 Critical, 1 Important, 10 Minor.

- **I1 (fixed, `9a86413488`).** The analyzer's `lexOnly` ignored the brake lines, so `lexOnly − brake` could go negative.
- **M1–M4 (fixed).** M1: one brake predicate (`NewPathSources.BrakeSet`) instead of three spellings, the dead `UsesTreeColors`
  deleted (`fea20e464d`). M2: six doc comments now cite the method that exists. M3: a vacuous `OldLex` assertion removed. M4:
  the `s_far` comment and spacing in the analyzer (`9a86413488`).
- **M5–M10 (left, OI-236).** Counter double counts under a race (including a concurrent `LexAsync` installing one version
  twice), a parse in flight when a box is ticked finishes once, a lexer-only source built although a tree source of the same
  snapshot is installed, `BrakeSource` not NoInlining, a test that flips process-wide settings, and classifier wiring that no
  unit test or VS run exercised. The fix wave's re-review is clean.

The review also set aside, as outside plan and spec, the other parse work under a brake (OI-234).

## 9. Open items

| ID | Content |
|---|---|
| OI-234 | Other parse work while a brake is set: ParameterInfo (DB-built source), `XSharpLookup.FindMember`'s `file.Parse()` fallback, Go To Definition SourceWalker parse, `WarmUdcHeader`. |
| OI-235 | Pre-existing: file opened with Disable Syntax Colorization ticked, then ParameterInfo NRE message box, light bulbs log `Goto failed`. |
| OI-236 | Parked minors M5–M10 of this plan. |
