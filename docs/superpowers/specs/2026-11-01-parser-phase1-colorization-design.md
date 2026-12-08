# Phase 1, IDE Integration: Colorization on the New Tree, Increment A (OI-124)

| | |
|---|---|
| **Status** | Approved (user, 2026-11-01) |
| **Date** | 2026-11-01 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 Phase 1 ("classifier, outlining and keyword matching on the incremental tree"); `2026-10-26-parser-phase1-ide-integration-design.md` (decision I1: colorization stayed on the old lexer) |
| **Open items taken** | OI-124 (this spec), OI-034 (`][` split), OI-031 (UDC word-list gaps: counted, not fixed) |
| **Open items deferred** | OI-030 (verified UDC marking: later, its own step) |
| **Open items created** | OI-153 (increment B: the other token consumers) |
| **Branch** | local `feature/parser-phase1-diff`, not pushed |
| **Kind** | One increment (A) of two, one implementation plan |

## 1. Goal

Make the editor's colors, line states and lexer regions come from the new parser's tree when the new-parser option is
on, through a token API that every token consumer will use, so that:

- **speed:** the classifier no longer re-lexes the whole buffer on every version (today: `XSharpClassifier.ClassifyBuffer`,
  on the UI thread at idle, VSParser lexer plus the full preprocessor);
- **consistency:** colors, excluded code and line states follow the same lex and preprocessor decision as the parse;
- **removal path:** the editor stops depending on the VSParser lexer, so that `XsParser` and the old lexing can be removed
  after the default switch, and a later native lexer that produces green tokens (OI-145) changes nothing for consumers.

### 1.1 Decisions (user, 2026-11-01)

| ID | Question | Decision |
|---|---|---|
| C1 | What should colorization on the new tree bring? | Speed in the editor, consistent colors, and the path to removing the old lexer (all three). |
| C2 | Where is the seam? | **A token API that the consumers move to**, not an `IToken` compatibility stream built from the tree. The stream would be a throwaway adapter on an ANTLR interface. While `XsParser` is the default, the API has two implementations: over the old lexer's tokens and over the tree; the existing option chooses. |
| C3 | Split | **Increment A** (this spec): the token API with both implementations, the classifier (colors, line states, identifier index, lexer regions) on it, and the consumers that read only line states. **Increment B** (OI-153): the other token consumers move in groups, each verified equal on the old path first. |
| C4 | UDC keywords on the new path | **The word list (a+)** of the new parser marks UDC keyword tokens. Differences to the full preprocessor (OI-031 gaps) are counted and classified. OI-030 (verified marking) stays a later step. |
| C5 | Done criteria for A | (1) Color spans, line states and lexer regions are equal on both paths over the repo corpus and both external VO code bases, every difference classified (only UDC word-list gaps expected). (2) VS replay: the new path's color cost per version is below the old full lex at p95, both measured in the same pair of runs. |
| C6 | When are colors computed? | **On demand from the tree, Roslyn style** (approach 1 of §5): `GetClassificationSpans(span)` classifies only the requested lines. Alternatives in §5. |

Assumptions, stated and not asked: dialects Core and VO only (as increment 1); the option stays global and applies from
the next VS start; the classification types and colors the user sees do not change.

## 2. Current state (2026-11-01)

From a read of the code (paths relative to `src\`, LS = `VisualStudio\LanguageService\`):

- **Lexing.** One `XSharpClassifier` per buffer. `Buffer_Changed` schedules `LexAsync` at UI idle priority (one pending at
  a time); `LexAsync` runs `ClassifyBuffer` and then `ParseAsync` (LS `Classifier\XSharpClassifier.cs` 170-257).
  `ClassifyBuffer` lexes the whole snapshot with `SourceWalker.Lex` → `VsParser.Lex` (XSharpLexer plus the full
  `XSharpPreprocessor`, which turns UDC words into `UDC_KEYWORD` and moves excluded code to `DEFOUTCHANNEL`) and stores
  the tokens in `XDocument` (270-304).
- **Classification.** `BuildColorClassifications` (826-975) walks all tokens once: color spans via `ClassifyToken`
  (622-768, by channel and token type), tokens per line, the identifier index, line states (`LS Classifier\LineState.cs`
  flags), lexer regions (`#region`, block comments, runs of `#include`, `#define`, `//`, `///`, `USING`). Spans are kept in
  `XClassificationSpans`; `GetClassificationSpans` (1075) returns the stored spans of the requested lines (its own TODO
  asks for on-demand spans from the token stream). `TriggerRepaint` raises `ClassificationChanged` for the whole snapshot.
- **New path.** With the option on (Core/VO), `ParseAsync` runs `ParseWithNewParserAsync` after `ClassifyBuffer`; the
  buffer is lexed twice (old lexer in full for colors and token consumers; the new parser lexes the changed slice).
- **Consumers.** About 16 places read `XDocument` tokens directly (`IToken`, channels, `XSharpToken` casts): the
  classifier, `XDocument`, `Tokenizer`/`Extensions`, completion source and helpers, signature help (command handler and
  source), quick info, lookup, line formatter, line keywords, comment command, identifier matching, implement-interface
  light bulb, `XSharpLanguageService` (debugger proximity), and `XsParser` (old parse and fallback). About 6 read only line
  states (line separators, document formatter, common action provider, signature command handler, quick info first
  line, tokenizer start line); about 5 read classification spans or events.
- **The tree's tokens.** `XsSyntaxKind` token kinds 1..363 equal the `XSharpLexer` constants (test
  `TokenAdapterTests.Lex_TokenKindsEqualLexerTokenTypes`). Trivia kinds 900-909 (whitespace, comments, line
  continuation, end of line, preprocessor line, disabled text, skipped tokens, command text) have no lexer equivalent;
  a preprocessor line or a disabled region is one trivia. `SourceLexer` (XSharp.Syntax.Ide) re-lexes trivia text into
  lexer tokens. `XsTokenAdapter.MarkInactiveTokens` restores token types the preprocessor changed, so no `UDC_KEYWORD`.
  `XsIdeDocument.Tree` is internal; `IdeParseResult` exposes no tokens.
- **Constraint.** With the option off `XSharp.Syntax.Ide` is never loaded (classifier comment at `_ideGate`).

## 3. Architecture

### 3.1 The token API `IXsTokenSource` (LanguageService)

The seam every token consumer uses. It lives in the LanguageService (C#), so the old path does not load the tree
assembly. One instance describes one buffer snapshot and is immutable.

- `ITextSnapshot Snapshot`
- `XsToken TokenAt(int position)`: the token or trivia piece that contains the position.
- `IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation)`: all pieces on the line in order, whitespace and
  comments included; with `withContinuation`, the following lines joined by line continuations.
- `XsToken` (struct): `Kind` (int; the `XSharpLexer` type number for code tokens, so the existing constant checks keep
  working), `Start`, `Length`, `Role` (Code, Whitespace, Comment, DocComment, Preprocessor, Excluded, LineContinuation,
  EndOfLine), `IsUdcKeyword`, and the text (taken from the snapshot on request).

The exact member list is fixed by the plan from what the classifier and the line-state consumers need; increment B
extends it only if a consumer needs more.

### 3.2 Two implementations

- **`LexerTokenSource` (old path).** Over the `IToken` list the old lexer produced for the snapshot (`XDocument`): channel
  → role (Default → Code, Hidden → Whitespace/Comment/LineContinuation by type, `XMLDOCCHANNEL` → DocComment,
  `PREPROCESSORCHANNEL` → Preprocessor, `DEFOUTCHANNEL` → Excluded), type → kind, `UDC_KEYWORD` → `IsUdcKeyword`. The
  lexing behind it is unchanged.
- **`TreeTokenSource` (new path).** A thin wrapper around a public read-only view in `XSharp.Syntax.Ide`,
  `IdeTokenView`, bound to one `IdeParseResult` (and so to one immutable tree). The view walks green tokens and their
  trivia; it maps trivia kinds to roles. A disabled-text trivia is one Excluded piece (colored as a whole, no re-lex).
  A preprocessor-line trivia is re-lexed (`SourceLexer`) only for the lines asked for and only where the line holds more
  than one color (a comment behind a directive); this re-lex sits behind one internal interface so that the native lexer
  (OI-145) can replace it. UDC keyword tokens are marked with the parser's word list (a+). A line index (line → first
  piece) is built lazily per view.

### 3.3 Choosing the implementation

Per buffer version, by the same rule as the model today: option on, dialect Core or VO, and the new parse of this
version succeeded → `TreeTokenSource`; otherwise `LexerTokenSource` with the full lex as today (the existing
`NewParserOutcome.Fallback` applies to colors too). The next version tries the tree again.

### 3.4 Colorizer core (shared, VS-free)

The logic that today maps tokens to colors (`ClassifyToken`), computes line-state flags and finds lexer regions moves into
a core that works on `IXsTokenSource` only and has no VS dependencies. It is compiled (linked source) into the
LanguageService and into the comparison tool of §7.4. The move is a pure move: fixture tests with fixed expected spans on
the old path are written before it (§7.1). The `][` token (OI-034) is split here into its two brackets and the trivia
between them.

## 4. Data flow and timing

1. **Per edit, new path.** `LexAsync` runs at UI idle after the edit as today, but skips the full lex of `ClassifyBuffer`;
   only `ParseAsync` runs (reparse, adapter, convert, apply). After the reparse, the classifier installs the
   `TreeTokenSource` of the new version. It is immutable and is read on the UI thread without `_ideGate`.
2. **Request for a newer snapshot.** Between an edit and its reparse, VS asks for colors of a snapshot without a tree. The
   classifier uses the latest source: it translates the requested span back to that source's snapshot, classifies there
   and translates the spans forward. This is the delay users have today (colors are right after the idle lex).
3. **`ClassificationChanged`.** After an incremental reparse the classifier raises it for the changed lines only (the text
   changes between the previous source and the new one, extended to whole lines). Colors are lexical, and every change
   that moves colors across lines (block comment, multi-line string, preprocessor activity) makes the parser fall back to
   a full parse; after a full parse the whole buffer is raised, as today.
4. **Line states.** On the new path computed on demand per line from the source and cached per version: excluded, in a
   block comment, continued, doc or single-line comment, TEXT block, line starts with `[`. The entity flags stay with
   `RegisterEntityBoundaries`.
5. **Lexer regions.** Collected once per version in the background step from the source (a walk over green tokens and
   trivia, no lexing, not on the UI thread) and merged with the parser regions for outlining as today.
6. **Identifier index.** Built on demand from the source the first time identifier matching asks for it in a version.
7. **Until increment B.** Consumers not yet moved read `XDocument`. On the new path `XDocument` becomes lazy: its
   line accessors lex only their line (as `GetTokensInSingleLine` does today); the whole-file accessors (`Tokens`,
   `TokensPerLine`) lex the snapshot on first access and cache it per version. A counter in the log shows how often that
   happens while typing; increment B removes these accesses.

## 5. Approaches considered

1. **On demand from the tree (chosen, C6).** Classify only the requested lines; no per-version walk over the file on the
   UI thread. Largest change to the classifier, which today builds everything up front; fits the later native lexer.
2. **Whole file per version, from the tree.** One walk as today over green tokens instead of a lex, on the parse thread.
   Smallest change; still linear in the file size per keystroke, without the lex. Not chosen: half the speed goal.
3. **Whole file with reuse per member.** As 2, with spans and line data reused per member fragment by green-node identity
   (as stage B of the adapter). Fast, but complex, and per-update allocations are the GC driver found in OI-141.
4. **`IToken` compatibility stream from the tree** (seam at `XDocument.Tokens`). All consumers unchanged at once; rejected
   by C2 because it is a throwaway adapter on an ANTLR interface.

## 6. Error handling and concurrency

- **Option off:** `LexerTokenSource` with the full lex as today; the old-path equality tests (§7.1) guarantee unchanged
  colors, line states and regions.
- **Fallback of the new parser for a version:** `LexerTokenSource` with a full lex for that version, whole-buffer repaint.
- **Unsupported dialects** (Fox, XPP, Harbour): always the old path.
- **First open of a file:** the constructor colors synchronously today; on the new path it runs the first full parse
  synchronously instead (needed anyway), so the file never shows uncolored.
- **Exception inside `TreeTokenSource` while coloring** (a bug): caught, logged once, the classifier switches that version
  to `LexerTokenSource`.
- **Translation between snapshots fails** (span deleted): no spans for that part; the repaint after the next parse
  supplies them.
- **Concurrency:** sources and trees are immutable; the per-version caches (line states, identifiers, line index) are
  filled lazily and thread-safe. The UI thread never waits on `_ideGate`.

## 7. Verification

### 7.1 Old-path guard (before the move)

Fixture tests that fix the color spans, line states and lexer regions the current classifier produces on the old path,
written and green before the core is moved, and green after it.

### 7.2 `IdeTokenView` unit tests (XSharp.Syntax.Tests)

Roles, kinds and positions on fixtures: continuation lines, preprocessor lines (with a trailing comment), disabled text,
doc comments, TEXT blocks, the `][` token, UDC word-list marking, the first and the last line, an empty file.

### 7.3 Incremental equality

Over the keystroke chains of concat-vo and concat-core, the token view after each incremental update equals the view
after a full parse of the same text (pieces, roles, kinds, positions), as `VerifyReuse` does for the adapter.

### 7.4 Color seam (criterion C5 (1))

A comparison tool (the bench or `XsParserBaseline`) computes, per file of the repo corpus and both external VO code bases:
old = old lexer → `LexerTokenSource` → core; new = tree → `IdeTokenView` → core; and compares color spans, line states per
line and lexer regions. Every difference gets a cause, as in the diff runner; only UDC word-list gaps are expected. The
report holds counts only, no code of the external bases.

### 7.5 VS replay (criterion C5 (2))

ON and OFF, 5,000 inserts on concat-vo as before. New log fields per version: old path, the time of `ClassifyBuffer`
(lex plus `BuildColorClassifications`); new path, installing the source, the region walk, the sum of
`GetClassificationSpans` calls, and the lazy line-state and identifier builds; plus the counter of lazy whole-file lexes
of `XDocument`. Passed when the new cost is below the old at p95; the UI-thread share is reported separately. The Gate 1
step numbers (criterion 2) must not get worse.

### 7.6 Manual check

Colors, outline and excluded code in VS while typing, on open, and on a fallback (as for OI-140).

## 8. Scope

In: `IXsTokenSource`, `LexerTokenSource`, `IdeTokenView` and `TreeTokenSource`; the colorizer core; the classifier on
the API (colors on demand, changed-lines repaint, line states, identifier index, lexer regions); the line-state
consumers on the API; lazy `XDocument` on the new path; the word-list UDC marking; OI-034; the tests and runs of §7; a
report.

Out: the other token consumers (OI-153, increment B); verified UDC marking (OI-030); semantic coloring; dialects other
than Core and VO (OI-100 to OI-102); the native lexer (OI-145); keyword matching and outlining beyond the lexer regions
(they already run on the new path's entity and block lists).

## 9. Risks

| Risk | Mitigation |
|---|---|
| The pure move of `ClassifyToken` and the line-state code changes behavior on the old path | Fixture guard first (§7.1), the color seam also on the old path through `LexerTokenSource` |
| Translating spans between snapshots shows wrong colors for a moment | Same delay as today; the repaint of the changed lines after the reparse corrects it |
| Changed-lines repaint misses a color change outside the edited lines | Lexical colors plus the parser's full-parse fallback for cross-line lexer state; the incremental-equality check (§7.3) and the manual check |
| Lazy `XDocument` whole-file lexes keep the old cost while typing | Counted in the replay; increment B removes them; criterion C5 (2) measures with them |
| UDC word-list gaps give visible color differences | Counted and classified (§7.4); OI-030 later |

## 10. Open items

- **OI-153** (new): increment B, the other token consumers move to `IXsTokenSource` in groups (tokenizer, completion,
  signature help and quick info; lookup; formatter, comment command and matching; the rest), each verified equal on the
  old path first; afterwards `XDocument`'s token lists and the lazy lex go away on the new path.
- OI-124 is taken by this spec; OI-034 is closed by it; OI-031 is counted here; OI-030 stays open.
