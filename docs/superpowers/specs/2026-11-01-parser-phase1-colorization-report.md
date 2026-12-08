# Phase 1 IDE Integration, Colorization on the New Tree, Increment A (OI-124) — Report

| | |
|---|---|
| **Item** | OI-124 (`../open-items.md`), increment A; takes OI-034 (`][` split), counts OI-031 (UDC word-list gaps) |
| **Spec** | `2026-11-01-parser-phase1-colorization-design.md` (approved 2026-11-01, decisions C1–C6) |
| **Plan** | `../plans/2026-11-01-parser-phase1-colorization-a.md` (8 tasks, `331b85253e`) |
| **Branch** | local `feature/parser-phase1-diff`, `331b85253e..1ef5900712` (15 commits, §2), plus the docs commit; not pushed |
| **Evidence** | `phase1-evidence/colorization/`: `colorseam-repo-summary.txt` (the seam's summary over the repo corpus), `colorseam-external.md` (counts of both external VO code bases, no names), `criterion-c5-2.json` and `criterion-c5-2-run2.json` (analyzer output of the VS replay pairs), `vs-runs.md` (run data); counts and times only |
| **Status** | Done 2026-11-02: C5 (1) and C5 (2) met (base A had 4 `other` from one view defect, fixed in `1ef5900712`, §3.3); Gate 1 step p95 not worse, step p50 doubled (§4.2, OI-156); manual check by the user passed (§8); three open items (§7) |

## 1. Summary

**Colors on the new path are about four times cheaper per version at p95 than the old full lex, and in the replay almost
none of the work is on the UI thread.** In two pairs of 5,000-insert replays of concat-vo the new path's color cost per
version is p50 / p95 11.3 / 25.3 ms and 11.1 / 23.8 ms against the old `ClassifyBuffer` 45.9 / 103.1 and 46.2 / 102.5 ms
(`colorsFaster` true in both pairs and both cross pairs). Of the new cost, p95 0.04 ms runs on the UI thread in the replay
(the replay does not move the caret; with the caret on an identifier, `IdentifierMatching` builds the whole-file
identifier index on the UI thread once per version, which the replay never measured, and which the old path's UI-thread
lex contained as well); the old lex ran entirely on the UI thread. No version fell back, no whole-file lazy lex of `XDocument` happened (0 in both runs).

**The colors are the old path's colors.** Over the repo corpus every in-scope difference is a UDC word-list gap (828,
expected by C4); both external bases are equal in every file. The one defect the seam found, a `;` statement separator
inside excluded `#if` code left uncolored on the new path (4 characters in 3 files of base A), is fixed in `1ef5900712`
(§3.3); base A is now equal in all 4,166 files.

**The Gate 1 step p95 is not worse** (41.43 / 39.91 ms against 45.65 ms in OI-141 §6), **but the step p50 doubled**
(11.02 → 21.89 / 21.84 ms): the step now contains the per-version lexer-region walk over the whole file on the parse
thread (p50 10.9 ms), which spec §4 item 5 puts there. It replaces a 46 ms full lex on the UI thread, so the work per
keystroke falls by about 35 ms at p50, but the time from edit to the applied outline grows by the walk (§4.2; OI-156,
§7).

| Criterion | Measure | Result | Verdict |
|---|---|---|---|
| C5 (1) repo corpus, in scope (Core/VO) | `other` | 0 of 2,187 files; `udc-wordlist` 828 (69 files) | met |
| C5 (1) external base A (VO, NoStdDef) | `other` | 4 (3 files, one cause) before the fix `1ef5900712`; **0** of 4,166 files after (§3.3) | met |
| C5 (1) external base B (VO, NoStdDef) | `other` | 0 of 45,651 files; every file equal | met |
| C5 (2) VS replay, 5,000 inserts of concat-vo | colors p95 new vs old full lex | 25.35 vs 103.09 ms (pair 1), 23.77 vs 102.48 ms (pair 2); `colorsFaster` true | met |
| Gate 1 criterion 2, step numbers | step total p95 new vs OI-141 §6 45.65 ms | 41.43 / 39.91 ms (p50 21.89 / 21.84 against 11.02); old step p95 99.44 / 95.43 | met at p95; p50 worse (§4.2) |
| Manual check in VS (option on) | colors while typing, on open, excluded code, outline | all fine (user, 2026-11-02, fixed build; "prinzipiell passt es"); fallback colors: automated ForceFail dumps (§2, tasks 5 and 6), not checked by hand | passed (§8) |

## 2. What was built

| Task | Commits | What |
|---|---|---|
| 1 | `002310a3d7` | Color dump diagnostic `XSHARP_COLOR_DUMP` in the classifier (color spans, line flags, lexer regions per version); golden dumps OFF/ON of three replays, equal. Off without the variable. |
| 2 | `a6ba9bf834`, `24dd263dff` | Token API `IXsTokenSource` / `XsToken` / `XsTokenRole`, `LexerTokenSource` over the old lexer's tokens, `ColorCore` (color kinds, line flags, lexer regions, identifiers) as a pure move out of `XSharpClassifier`; `LineFlags` to `Colorizer/LineFlags.cs` (P3); a fused single-pass whole-buffer method for the old path (P8). Dumps byte-equal to the golden set. |
| 3 | `0830054577`, `2f058af86e` | `IdeTokenView` in `XSharp.Syntax.Ide`: pieces per line over green tokens and trivia, roles and kinds as `LexerTokenSource` (P4, P4a), preprocessor lines re-lexed behind `ITriviaLexer`, `][` split (OI-034), UDC words from the parser's word list (C4), TEXT-line trivia, excluded text re-lexed on demand as a whole trivia (P9). 19 view tests plus the 300-edit incremental-equality chain (P5). |
| — | `3d00290b02` | OI-154 added (TEXT-line comment characters uncolored on both paths). |
| 4 | `bc2e154e1f`, `93dbf2d291` | `TreeTokenSource` (the only LanguageService file naming `XSharp.Syntax.Ide` types); `XSharp.Syntax.Color` (net472, links the Colorizer sources); `XsParserBaseline colorseam` with causes per category, scope input from `XSharp.Syntax.Diff --write-lists` (P10, P11), exit code and counts-only mode (P12); three view fixes found by the seam (empty node, EOF piece, TEXT continuation). |
| 5 | `02657d6525`, `0dc132e93a`, `4f39d1099a` | Classifier colors on demand from the installed source (`GetClassificationSpans` per requested line, translation between snapshots), fallback version colored from a full old lex, changed-lines repaint widened to the re-parsed range (P15) and to the whole buffer on a skipped base version (P15a), lock order, lazy `XDocument` (pulled forward from Task 6, P6), highlighting-off gate (P16). |
| 6 | `c6c284b1f7` | Line states on demand from the source (provisional flags before the install, no lex), identifier index from `ColorCore.Identifiers` on first request, lexer regions per version on the parse thread, lazy-lex counter `lazylex=` with caller. Full dumps (colors, L and R lines) ON equal to golden-on. |
| 7 | `60a92dc3e2`, `ed5cce0f5c` | Cost fields: `colors=` on the old-parser line (time of `ClassifyBuffer`), `XSharpClassifier.Colors cost v=N colors= colorsui= lazylex= lazylexms=` per new-path version; the lazy whole-file lex time charged to `colors` (P18); `--analyze-vs-log` reports colors/colorsUi/lazyLex/lazyLexMs/oldColors, sample counts and `colorsFaster`. |
| 8 | `1ef5900712` | Seam and VS runs (§3, §4); the fix for the defect the seam found (ruling P19): a mid-line `;` EOS in excluded text stays Excluded in `IdeTokenView.AddDisabledText`, with a view test. Then this report, the evidence and the open items. |

Syntax suite (Debug) at the end of Task 8: 10,915 passed, 0 failed; gate PASS with `baseline.tsv` unchanged (Tasks 4–8).

## 3. Color seam (criterion C5 (1))

`XsParserBaseline colorseam` computes per file both sides through the same per-line entry points of `ColorCore`
(old: `SourceWalker.Lex` → `LexerTokenSource`; new: `SourceWalker.NewDocument` → `IdeTokenView`) and compares colors per
character, line flags per line and the lexer region lists; every old side also passes a self-check (the classifier's fused
pass equals the per-line methods). Causes: `udc-wordlist` (the same piece, only the UDC marking differs), `vsparser-keyword`
(P11), `out-of-scope-dialect` (P10: an unexplained difference in a foreign-dialect file), `other` (everything else; exit 1).
Build: Debug of `ed5cce0f5c` for the runs below, except where §3.3 says otherwise (`XSharp.Syntax.Ide` / `XSharp.Syntax.Color` 2026-11-01 17:49/17:50, `XSharp.VSParser`
2026-10-30, no VSParser source change since), ordinary 1 MB stack.

### 3.1 Repo corpus

The gate's list (`XSharp.Syntax.Diff --write-lists`, 2,358 files) with its scope classes (`scope=`); 43 s; exit 0.

| Scope | Files | equal colors / flags / regions | udc-wordlist | vsparser-keyword | out-of-scope-dialect | other |
|---|---:|---:|---:|---:|---:|---:|
| in scope (Core/VO) | 2,187 | 2,118 / 2,187 / 2,187 | 828 (colors; 69 files) | 0 | 0 | **0** |
| invalid code | 4 | 3 / 4 / 4 | 1 | 0 | 0 | 0 |
| foreign dialect | 167 | 109 / 162 / 167 | 410 (49 files) | 19 (12 files) | 371 (colors 338, flags 33; 5 files) | 0 |
| all | 2,358 | 2,230 / 2,353 / 2,358 | 1,239 (119 files) | 19 | 371 | **0** |

New parse failures 0, old self-check failures 0. The numbers equal the Task 4 fix-round run on `93dbf2d291`: the
classifier commits of Tasks 5–7 did not change the core or the view. In scope every difference is a UDC keyword of the
standard header that the word list (a+) does not mark (top words NODEBUG, NOSHOW, ZGET, ZSAY, INLINE, WAIT): the OI-031
gaps of C4, all in colors, none in line flags or regions. The foreign-dialect rows are files that never take the new path
in VS (dialect gate): the VFP TEXT forms the old Core preprocessor does not enter text mode for (371) and the keywords the
VSParser lexer enables in every dialect (19).

### 3.2 External VO code bases

Both bases: every file `dialect:VO`, `nostddefs+` and the project defines, from the projects' own options
(`--write-lists --corpus-root <base>`, the `.claude` worktree copy skipped); `notext` counts-only mode. Details:
`phase1-evidence/colorization/colorseam-external.md`.

| | Base A | Base B |
|---|---:|---:|
| Files | 4,166 | 45,651 |
| equal colors / flags / regions | 4,163 / 4,166 / 4,166 | 45,651 / 45,651 / 45,651 |
| udc-wordlist / vsparser-keyword | 0 / 0 | 0 / 0 |
| other, before the fix (`ed5cce0f5c`) | **4** (colors; 3 files) | **0** |
| other, after the fix (`1ef5900712`) | **0** (all 4,166 files equal) | not rerun (§3.3) |
| new parse failed, old self-check failures | 0, 0 | 0, 0 |

`udc-wordlist` is 0 on both: with NoStandardDefs the standard header's UDCs are not active.

### 3.3 The one cause found: a `;` statement separator in excluded code (fixed)

**Before the fix** (`ed5cce0f5c`): all four `other` differences of base A were one character each: a `;` statement
separator in the middle of a line in an excluded `#if` branch (in the four cases after a member header,
`METHOD M() AS VOID ; SUPER:M()`). Synthetic reproduction:

```
#ifdef NOT_DEFINED_X
   a := 1 ; a := 2
#endif
```

The old preprocessor moves every token of an excluded line to the DEFOUT channel except the EOS that ends the line, so the
`;` (an EOS of length 1) is colored Excluded. `IdeTokenView.AddDisabledText` (P9) gave role Code to every default-channel
EOS of its re-lex, on the assumption that each ends a line; the `;` was therefore uncolored (plain foreground between gray
characters) on the new path. Four of five synthetic probes (method header, FUNCTION header in an `#else` branch, two
statement lines) reproduced it, a `;` line continuation in excluded code did not. A view defect, not a UDC gap.

**Fix** (ruling P19, `1ef5900712`): the EOS branch requires a default-channel EOS that is only a line break
(`t.Type == EOS && t.Channel == 0 && t.LineBreakOnly`); any other EOS falls through to Excluded. View test
`IfdefExcludedBlock_MidLineSeparatorStaysExcluded` (red before, green after); full Debug syntax suite 10,915 passed,
0 failed; gate PASS, `baseline.tsv` unchanged.

**After the fix** (Debug, Ide dll built with the fix):

| | Files | equal colors / flags / regions | other | udc-wordlist |
|---|---:|---:|---:|---:|
| synthetic probes | 5 | 5 / 5 / 5 (before: 4 of 5 differed) | 0 | 0 |
| base A | 4,166 | 4,166 / 4,166 / 4,166 | **0** | 0 |
| repo corpus, in scope | 2,187 | 2,118 / 2,187 / 2,187 | **0** | 828 (69 files) |

The repo corpus run (all files) also has `other` 0 and old self-check failures 0; its numbers are identical to the pre-fix
run. Base B (45,651 files) was **not rerun**: it was equal in every file before the fix, so it holds no file where the old
`Code` mapping of a mid-line `;` in excluded text differed from the old path. The change turns exactly that piece to
Excluded, which is what the old path has, so it cannot create a difference there.

## 4. VS replay (criterion C5 (2))

Release build of `ed5cce0f5c` (the fix `1ef5900712` changes only the view's excluded-text mapping, not the replay's work), deployed with the pkgdefs, VS 2022 Exp, `keystroke-edits-5000.tsv` on concat-vo.prg
(5,000 timed inserts, each followed by its undo), devenv pinned to 0xFFFF with EcoQoS opt-out, no ETW,
`XSHARP_COLOR_DUMP` not set. Two ON/OFF pairs in one session (ON 1,693 / 1,695 s, OFF 1,939 / 1,942 s); the vsrun assembly
check passed and the replay files were unchanged in all four runs (`vs-runs.md`). The analyzer: `criterion-c5-2.json`
(pair 1), `criterion-c5-2-run2.json` (pair 2). Times in ms, first line per version of each timed insert; sample counts
5,000 of 5,000 on both sides of both pairs.

### 4.1 Color cost

| | pair 1 p50 / p95 | pair 2 p50 / p95 |
|---|---:|---:|
| new `colors` (install, region walk, paint calls, line flags, identifiers, lazy lexes) | **11.27 / 25.35** | **11.15 / 23.77** |
| of it on the UI thread (`colorsui`) | 0.014 / 0.043 | 0.014 / 0.041 |
| lazy whole-file lexes of `XDocument` (count, ms) | 0, 0 | 0, 0 |
| old `colors` (`ClassifyBuffer`: full lex and classification, UI thread at idle) | 45.89 / 103.09 | 46.17 / 102.48 |
| `colorsFaster` (new p95 < old p95) | true | true |

- The new cost is dominated by the lexer-region walk, a walk over the whole file per version on the parse thread
  (all 10,201 versions of a run: p50 / p95 10.90 / 24.84 ms, run 2 10.78 / 23.41 ms). Installing the source costs
  0.04 / 0.07 ms; the paint calls for the changed line are a few microseconds.
- Every version was colored from the tree (10,201 `source=tree`, no fallback); repaint one span 10,029 times, the whole
  buffer 172 times (full reparses and the first install).
- The comparison is conservative for the new side: its `colors` include the paint calls, the old side's stored spans do
  not; the region walk is counted on the new side, while the old side's regions are inside `ClassifyBuffer`.
- With the option off, `XSharp.Syntax.Ide` was not loaded (no log line in either OFF run).

### 4.2 Gate 1 step numbers

| | OI-141 §6 ON p50 / p95 | **pair 1 ON** | **pair 2 ON** | OI-141 OFF | pair 1 OFF | pair 2 OFF |
|---|---:|---:|---:|---:|---:|---:|
| reparse | 0.25 / 0.96 | 0.25 / 0.93 | 0.24 / 0.93 | | | |
| adapter | 1.54 / 2.69 | 1.57 / 2.55 | 1.58 / 2.51 | | | |
| convert | 2.78 / 3.59 | 2.71 / 3.07 | 2.68 / 3.06 | | | |
| apply | 5.71 / 7.52 | 5.57 / 6.20 | 5.60 / 6.26 | | | |
| step total / old step | 11.02 / 45.65 | **21.89 / 41.43** | **21.84 / 39.91** | 55.77 / 105.15 | 58.07 / 99.44 | 58.36 / 95.43 |

Criterion 2 (a) and (c) pass in both pairs (4,915 incremental edits, no reuse fallback). The step total p95 is below the
OI-141 value in both runs, so the step numbers are not worse at p95. The p50 is about 10.9 ms higher: `total=` on the
new-parser line now includes `InstallTreeSource` and `AfterInstall`, whose lexer-region walk is the 10.9 ms (the parts
reparse to apply are unchanged). The old path had no such cost inside the step because its regions came from the
`ClassifyBuffer` lex on the UI thread, which the new path no longer runs. Per keystroke the new path does about
11 + 11 ms (step without colors plus colors) where it did 11 + 46 ms before increment A (step plus the old lex the new
path still ran for colors), but the outline (applied in the step) arrives about 11 ms later. The region walk follows
spec §4 item 5 ("collected once per version in the background step"); making it incremental is proposed in §7.

## 5. Deviations from the spec and the plan

### 5.1 Corrections of the spec

- **§3.2 "a disabled-text trivia is one Excluded piece (colored as a whole, no re-lex)".** Wrong for C5: the old path's
  DEFOUT tokens carry lexer types, a block comment that starts in excluded code continues past `#endif`, and the old path
  builds line flags and region runs (`//` runs, `#include` runs) inside excluded code. Ruling P9: the excluded text is
  re-lexed lazily as a whole trivia when a line inside it is first asked for, cached per green trivia, behind
  `ITriviaLexer`; role stays Excluded. "No re-lex" was a cost argument, not a behavior requirement. Cost: the first view
  of a large excluded branch pays a lex of that branch (not separable in the replay logs; concat-vo's whole new-path cost
  stays at p95 24–25 ms per version, §4.1).
- **§3.2 "a preprocessor-line trivia is re-lexed only where the line holds more than one color".** The view re-lexes the
  whole preprocessor-line trivia (cached per green node). Ruling P9 covers it; behavior is equal (colorseam, other 0), the
  cost is inside the measured per-version cost (§4.1).
- **§4 item 3 "ClassificationChanged covers the changed lines only".** Wrong: the incremental parser can change colors
  outside the edited lines without falling back to a full parse (an edit that opens a block comment inside a member
  re-parses the member). Ruling P15: the repaint after an incremental reparse covers the union of the changed lines and
  the re-parsed range(s) (whole lines; `IdeUpdateStats.ReparsedStart/Length`); a lexer-state change that crosses the
  re-parsed range still forces a full parse (`LexerStateChange`). P15a: when an update's base is not the previously
  installed snapshot, the whole buffer is repainted.

### 5.2 Controller rulings

Each ruling with what it costs if it is wrong. (No ruling P14 was issued.)

| Ruling | Decision | Cost if wrong |
|---|---|---|
| P1 | Dump comparisons compare the versions present in both runs byte by byte, report the overlap and include each replay's final version (versions are picked at UI idle). | A version only one run classified escapes the guard. |
| P2 | Dump R lines hold lexer regions only, not the parser entity/block regions. | A change in the merge of lexer and parser regions goes unguarded (manual outline check). |
| P3 | `LineFlags` moves to `Colorizer/LineFlags.cs`, same namespace and name. | None beyond a file move. |
| P4 | Both sources give a piece the same Role and Kind (Kind = the old lexer's type; trivia roles by type on Hidden/Default). | Rework of the role mapping. |
| P4a | On PREPROCESSOR and DEFOUT channels the channel role wins; piece counts on directive lines may differ. | Seam needs a merge rule for directive lines (it compares per character). |
| P5 | The incremental-equality chain uses the tests' generator and seed 20261009. | A different edit mix than the bench. |
| P6 | Task 5's dump compares spans only; lazy `XDocument` may be pulled forward. | Interim commit with degraded line states (local only). |
| P7 | Dump comparisons may mask the timing-dependent entity bits of L lines, counted. | An entity-flag regression slips past the dump (manual check). |
| P8 | The old path gets a fused single-pass method; it must not get slower. | One more method in `ColorCore`. |
| P9 | Excluded text re-lexed lazily as a whole trivia (§5.1). | First view of a large excluded branch pays its lex. |
| P10 | C5 (1) judged on in-scope files; foreign-dialect differences are `out-of-scope-dialect`. | None for users (dialect gate); the numbers are shown. |
| P11 | Cause `vsparser-keyword` (word- and position-exact): VSParser-only keywords that the compiler reads as identifiers in Core/VO. | A real defect hidden behind the category. |
| P12 | Seam self-check failure fails the run; `notext` writes no paths. | A few lines more. |
| P13 | Span segmentation differences with equal per-character colors (`>>` one piece vs two) count as equal. | None visible; a consumer counting spans would see it (none exists). |
| P15 / P15a | Repaint covers the re-parsed range; whole buffer on a skipped base (§5.1). | A color change outside the range stays stale until relayout; occasional whole repaints. |
| P16 | Lazy-token retry and the highlighting-off gate join a fix round. | A few lines more. |
| P17 | `60a92dc3e2` keeps its Sonnet attribution trailer (no amend). | One trailer differs. |
| P18 | The lazy whole-file lex time is charged to `colors` (`lazylexms`); the analyzer reports sample counts. | None. |

### 5.3 Other deviations

- Task 5 pulled the lazy `XDocument` and the on-demand line flags of Task 6 forward (P6) and changed the
  `IdentifierMatching` guard (outside its file list) to keep whole-file lexes off the UI thread.
- The colorseam has no unit tests of its cause logic (`ColorSeam` builds VSParser `IToken`s, not reachable from net9);
  the fixture, probe and corpus runs are its test.
- The new side's `colors` includes the time of the paint calls (`GetClassificationSpans`), the old side's does not (the
  old path returns stored spans); the comparison is conservative for the new path.

## 6. Known gaps and deferred findings

From the ledger's minor findings, grouped; none blocks C5.

- **Classifier concurrency (narrow races).** `XSharpLineState`: `Get` merges final flags with `AddOrUpdate` outside
  `lock(dict)` while `SetFlags` reads-modifies-writes inside it (a lost update, new since Task 6); the pre-existing lock-free
  `Get` in a `Clear` window; `AbsorbPendingLazy` / `GetClassificationSpans` after a flush can lose a cost charge.
- **Repaint and stale highlights.** The repaint superset excludes context outside the re-parsed green node (UDC words,
  `ColorCore` lookback across reused nodes); identifier highlights on unchanged lines may stay missing after an incremental
  install until the caret moves; the skipped-base whole-repaint branch is covered by review only.
- **Fallback handoff.** `TriggerRepaint` before `Install` publishes the lexer source; state passed through fields;
  `SwitchToLexer` logs once per classifier (no counter); ForceFail exercises the per-version fallback install only for
  the first versions (`StayOnOldParser`).
- **View details.** `FindToken` scans children linearly per level; `AddLexed` re-lexes a multi-line trivia per line
  (quadratic in its line count); identifiers in excluded code (`IsIdentifierPiece` ignores the role); `IdeTokenPiece` public
  constructor; a comment on a TEXT header line has no fixture; `LINE_CONT` on a TEXT line keeps its kind;
  `TreeTokenSource.GetText` length clamp vs `IToken.Text` semantics (`@@x` identifiers).
- **Line model.** Line states follow editor line breaks, `lineTokens` follow ANTLR lines (lone CR, U+2028).
- **Old-path code.** `LexerRegions` defaults should be required parameters; `LexerTokenSource` line table not guarded
  against out-of-order starts; `_lexedText` keeps a second copy of the buffer; the "immutable" comment vs benign-race
  caches; `RoleOf` repeats cases; `ClassifyAll` re-derives piece start lines; `ColorResult.Flags` keeps its largest
  capacity.
- **Diagnostics.** Dump file name collides for same-named files; the env var is read at type load; the dump-run
  identifier check logs a second `identifiers` line; a stack trace is logged on every lazy lex in production; the dump
  diagnostic stays in the code (off without the variable), its removal is the user's decision.
- **colorseam tooling.** A NULL old lex aborts the run instead of counting a crash; the region cause line describes only
  the old piece; in `notext` an exception while reading or lexing a file writes its path to stderr (kept in the run
  folder); `--write-lists` silently ignores `--gate`; mixed causes on one flag line take the first pair's cause.
- **Measurement.** A `GetClassificationSpans` call finishing after its version's flush loses its time (slight bias toward
  new); `BuildIdentifierIndex` exception skips the charge; no closing flush for the last version of a buffer.

## 7. Open items

Added to `../open-items.md` (next free ID OI-158).

- **OI-155**: **`XSharpLineState` lost update** between `Get`'s final-flag merge (`AddOrUpdate` outside `lock(dict)`) and
  `SetFlags` (read-modify-write inside it), new since Task 6 (review minor). Fix: merge and `_computed` under `lock(dict)`.
  Effect: a rare stale line state until the next edit. Small (ruling P22).
- **OI-156**: **Lexer-region walk per version inside the parse step** (§4.2): p50 10.9 ms of the step total
  (11.02 → 21.89 ms) is the whole-file walk of `ColorCore.LexerRegions` after each install. Options: reuse the regions
  outside the re-parsed range (shift them, re-walk only the range plus the runs that touch it), or compute them after the
  apply (outside the step, before the outline refresh). Real work; the step p95 is met without it (ruling P20).
- **OI-157**: **`GetRegionTags()` stalls on the UI thread in the first Exp start after a deploy** (§8.1): three calls took
  9.4 s, 21.1 s and 14.3 s; cause not established (ruling P23).
- Existing: OI-153 (increment B), OI-154 (TEXT-line comments), OI-030 (verified UDC marking), OI-031 (word-list gaps:
  828 in-scope differences on the repo corpus, 0 on the external bases), OI-145 (native lexer; replaces `ITriviaLexer`).
- The remaining minor findings of §6 stay in this report; increment B (OI-153) revisits the classifier and the view.
  (The excluded-`;` defect, once proposed as an item, was fixed, §3.3, and needs none.)

## 8. Manual check (step 3)

Done by the user on 2026-11-02 in VS 2022 Exp with the option on, on the build containing `1ef5900712`: colors while
typing, on open, in excluded code and the outline were fine (the user: "prinzipiell passt es"). A fallback version was not
exercised by hand; its colors are covered by the automated ForceFail dumps of tasks 5 and 6 (§2).

### 8.1 Observation: `GetRegionTags()` stalls at the first start

During the first Exp start after the deploy and `/updateconfiguration`, three `GetRegionTags()` calls on the UI thread took
9.4 s, 21.1 s and 14.3 s (07:11:01, 07:11:16 and 07:11:47 local) while the user toggled `#region` blocks in concat-vo.prg
(4,092 region tags). The call holds only `lock(gate)` and a list copy; no classifier work was logged in that window; RAM
was ample. After a VS restart with WPR (CPU and .NET) recording from the start, the stall did not recur (no call longer
than 0.1 s). Cause not established; the lock and its caller predate this increment. Recorded as OI-157 (ruling P23) with
the capture method: WPR CPU + DotNET from VS start, and the lock-wait time logged inside `GetRegionTags`.

## 9. OI-155 / OI-156 follow-up

2026-11-02, local commits `a7affa712d` (OI-155), `e6ddf04d50` and `80c4d07346` (OI-156), not pushed. **The step p50 is back
at 12 ms (21.89 → 11.99 ms), the per-version color cost falls from 11.3 / 25.3 to 1.5 / 2.1 ms (p50 / p95), and the
regions are the same as from a whole-file walk.** Evidence in `phase1-evidence/colorization/`: `oi156-region-chain.txt`,
`oi156-analysis.json`, `oi156-vs-runs.md` (counts and times only).

### 9.1 What changed

| Item | Commit | Change |
|---|---|---|
| OI-155 | `a7affa712d` | `XSharpLineState.Get` runs the flag provider outside `lock(dict)` as before, then merges the final flags and marks the line computed in one step under `lock(dict)` (only when the line is not computed yet), so `SetFlags`' read-modify-write cannot be lost between the two. No test assembly reaches `XSharpLineState` (LanguageService, net472 with VS references); review only. |
| OI-156 regions | `e6ddf04d50` | After an incremental install on the P15 path (the update started from the installed version) `AfterInstall` derives the lexer regions from the previous version's (`ColorCore.LexerRegionsAfterEdit`, the decided approach): it keeps the regions added in front of the re-walk start, walks the window again with a fresh run state, and shifts the previous regions behind the first line start where both walks are back in step. The window: the edits and the re-parsed range; its first line moves back while a piece crosses into it (either version), while a previous run that starts before it ends on it or later, and until the run scan of a piece in front of it (the first non-white-space piece from the line on and the two behind it, the old `ScanForLastToken` lookahead) ends before the window. Back in step: a line start at or behind the window end, no open run in the new walk, no previous run (started in the window) reaching it, and a line start of the previous version at P - delta. Any other case walks the whole file (full parse, P15a skipped base, no previous regions, other `IsFoxPro` / `DisableRegions`, a replaced source, an exception). The regions of a version are kept on its `InstalledSource` (`LexerRegionSet`, entries grouped by the piece that added them, so a run tells itself from a `#region` / `#endregion` pair). The `Colors source=tree` line logs `regionsinc=0|1`. |
| OI-156 proof | `e6ddf04d50` | `XsParserBaseline colorseam` first runs `ColorSeam.CheckRegionChain` (fails the run on a difference): per version of an edit chain the incremental regions must equal `ColorCore.LexerRegions` of the whole file (same order, starts, lengths, IsStart), chained as the classifier chains them. On a built-in document (every region kind, also in excluded code) always; with `chain=<edit list>` also on the documents of a keystroke edit list (W and E edits, each insert followed by its undo); then on each document 25 seeded positions (seed 20261009, half of them line starts) per text `/*`, `*/`, `//`, `///`, `#region`, `#endregion`, a USING line and a `#define` line, typed and deleted character by character. |
| OI-156 `AddLexed` | `80c4d07346` | Skipped-token and command-text trivia are lexed once per green trivia (`ITriviaLexer.LexInLine`, `ConditionalWeakTable` in `SourceTriviaLexer`), with the text around the trivia on its lines and the lexer options kept with the result and compared on a hit (the in-line lex depends on them); a different context lexes again. The `][` trivia stays uncached. View test `SkippedTokens_LexedOncePerGreenTrivia` (red before: a second view of the same tree lexed again). |

### 9.2 Proof and regression checks

| Check | Result |
|---|---|
| Region chain, built-in document | 2,650 versions: 1,541 incremental, 1,109 after full parses (directive edits), 0 declined, **0 failures** |
| Region chain, concat-core (`keystroke-edits-5000.tsv`, 5,100 edits + undos, typing) | 12,850 versions: 12,506 incremental, 344 after full parses, **0 failures** |
| Region chain, concat-vo (same) | 12,850 versions: 12,225 incremental, 625 after full parses, **0 failures** |
| Deliberately broken window (the "no open run" condition removed, then reverted) | built-in document: **2 failures** (a `/` typed into a `//` line in front of the `///` lines makes it a doc-comment line whose run now reaches past the window; the walk stopped at the window end and kept the previous run), exit 1 |
| Syntax suite (Debug) | 10,916 passed, 0 failed (one new view test) |
| Gate (`XSharp.Syntax.Diff --gate`) | PASS, `baseline.tsv` unchanged |
| Colorseam repo corpus (2,358 files, scope file, cwd repo root) | identical to §3.1: in scope other **0**, udc-wordlist 828 (69 files); all files other 0, old self-check failures 0 |
| VS dumps ON (`edits-50.tsv` on concat-vo and concat-core, Checklist.prg open), Release | against golden-on per P1 / P13: R lines equal in every file (vo 101, core 101, checklist 1), L lines equal, color spans equal except the 1,212 segmentation-only spans of vo already accepted in Task 6; byte-equal to the Task 6 ON dumps |

### 9.3 VS replay (5,000 inserts, concat-vo)

Release build of `80c4d07346` (ProjectPackage2022 and XSharp.Syntax.Ide built separately), deployed with the pkgdefs, then
`devenv /rootsuffix Exp /updateconfiguration`; one ON/OFF pair without dumps, devenv pinned to 0xFFFF (vsguard), vsrun
assembly check passed, replay files unchanged in both runs. Times in ms, p50 / p95, first line per version of each timed insert
(`oi156-analysis.json`); sample counts 5,000 / 5,000 on both sides.

| | §4.2 pair 1 / pair 2 | **OI-156** |
|---|---:|---:|
| step total | 21.89 / 41.43, 21.84 / 39.91 | **11.99 / 25.88** |
| reparse, adapter, convert, apply (p50) | 0.25, 1.57, 2.71, 5.57 | 0.30, 1.74, 2.76, 6.12 |
| new `colors` | 11.27 / 25.35, 11.15 / 23.77 | **1.48 / 2.09** |
| of it on the UI thread | 0.014 / 0.043 | 0.050 / 0.133 |
| old `colors` (OFF) | 45.89 / 103.09 | 48.81 / 115.28 |
| old step (OFF) | 58.07 / 99.44 | 60.77 / 87.47 |
| `colorsFaster`, verdict a / c | true, true / true | true, true / true |
| incremental edits, reuse fallbacks | 4,915, 0 | 4,915, 0 |

Lexer-region time per version, all 10,201 versions (the `regions=` field of the `Colors source=tree` lines):

| | versions | p50 | p95 | max |
|---|---:|---:|---:|---:|
| before (§4.1, on1) | 10,201 | 10.90 | 24.84 | 151.51 |
| incremental (`regionsinc=1`) | 10,029 (98.3 %) | 0.105 | 0.371 | 41.12 |
| whole file (`regionsinc=0`: the first install and the full reparses) | 172 | 12.14 | 51.45 | 74.34 |
| all | 10,201 | 0.107 | 0.388 | 74.34 |

Targets of the brief: step total p50 back near 11 ms (11.99; the parts reparse to apply are together about 0.8 ms slower
at p50 than in §4.2 and the OFF side is slower too, machine state), p95 ≤ 45.65 ms (25.88), colors p95 not worse than 25.3 (2.09),
`colorsFaster` true; all met. The 172 whole-file walks are exactly the versions repainted as a whole (the first install and
the full reparses of OI-134). The UI share of the color cost rose from 0.014 to 0.050 ms at p50 (paint calls and line flags,
not the region walk, which runs on the parse thread); it stays far below the old path's UI-thread lex.

### 9.4 Deviations and notes

- The window is computed from the version changes between the previous installed snapshot and the new one (the union of the
  tracked change spans, `ChangedRange`) and the parser's re-parsed range; the method relies on the incremental parser's
  guarantee that pieces outside that union are the previous version's pieces. The chain proof checks the result, not the
  guarantee itself; a piece that changed outside the window would show up there as a failure (none in 28,350 versions).
- The proof's chain runs in the colorseam process, not in the syntax suite: `ColorCore` is linked only into net472
  assemblies (LanguageService, `XSharp.Syntax.Color`).
- The `AddLexed` cache compares the context text on every hit (the lines around the trivia, usually short); the green
  trivia alone is no sufficient key because the in-line lex reads the rest of the lines.
- OI-155 has no test (see 9.1).
