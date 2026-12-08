# Parser Phase 1: the brake settings on the new lexer (OI-231, OI-226) — design

Date: 2026-11-12. Branch `feature/parser-phase1-diff`. Predecessor: OI-159/OI-219
(`2026-11-12-parser-phase1-no-old-lexer-fallback-design.md` and its report).

## 1. Intent

The old VSParser lexer must be able to go away completely; until then the new path stays switchable
(`XSettings.UseNewParser`). After OI-159/OI-219 the old lexer runs with the option on only in two "brake" settings of
*Tools → Options → Text Editor → X# → Intellisense* and in one developer diagnostic. This step removes those, so that with the
option on the old lexer is unreachable without exception (only the old path, option off or an unsupported dialect, uses it).

The two check boxes are an emergency brake (user, 2026-11-12): a user ticks them when the editor is slow or crashes on a file.
They keep their meaning: as little work as possible, **no parse**. Only the lexer behind them changes.

### 1.1 Goals

- G1 **Disable Entity Parsing** (`XSettings.DisableEntityParsing`, highlighting on), option on, supported dialect: keyword
  colors, regions and line flags from the new lexer's lexer-only view of each version (`TreeTokenSource.LexOnly`, OI-159
  Task 2/3); no parse, no model in the editor (as today).
- G2 **Disable Syntax Colorization** (`XEditorSettings.DisableSyntaxHighlighting`), option on, supported dialect: no colors, no
  parse, no document (as today). Where a document exists anyway (the box was ticked while the file was open), the features that
  read tokens get them from the new lexer's lexer-only view instead of the old lexer.
- G3 With the option on, the `oldlex` counter is attached on these paths too and stays 0; `lazylex` (whole-file
  materialization) never parses on these paths.
- G4 OI-226: `XDocument.GetTokensInSingleLine` (no caller) is removed; `CheckIdentifierIndex` (the `XSHARP_COLOR_DUMP` comparison
  of the new path's identifier index against a full old lex) is removed. The color dump itself (`DumpColors`,
  `DumpSourceColors`, `WriteDump`) stays.

### 1.2 Non-goals

- No new behaviour of the check boxes (e.g. dropdowns with colorization off): rejected, they are a brake.
- Find All References keeps calling the token bridge directly (`FindReferencesCommand`, `ReferenceDocumentSource`: a new-parser
  whole-file parse of each file) even with a brake set: an explicit user action, already on the new lexer/parser. Out of scope.
  (Signature help and the other whole-file readers go through `XDocument.Tokens` → `MaterializeTokens` and so follow 4.2.)
- No new behaviour for a buffer that has no document with colorization off (features that check `GetDocument() == null` stay
  off, as today).
- No removal of the old lexer or of the old path (option off). OI-216 and the dev merge are separate.

### 1.3 Anti-goals (a failure even if it works)

- A brake that parses: any new-parser parse of the buffer's text while a brake is set (including a whole-file
  materialization through `TokenBridge.Lex`).
- Any change with the option off: behaviour, log lines, counters (spec §1.4 of the predecessor).
- `XSharp.Syntax.Ide` loaded with the option off (new-path code behind `[MethodImpl(MethodImplOptions.NoInlining)]`).

## 2. Today (code facts)

| Case | Colors | Parse | Token consumers (`GetTokenSource`) | Whole-file accessors |
|---|---|---|---|---|
| Option on, both boxes off | tree source per version (`UsesTreeColors`) | new parser | installed source via the seam | `MaterializeTokens` → `TokenBridge.Lex` |
| Disable Entity Parsing | `ClassifyBuffer` → `_sourceWalker.Lex` (old lexer, whole file) | none (`ParseAsync` returns at once) | `XDocument.OldPathTokenSource` (old tokens; other snapshots `LexLineAlone`, old lexer) | old token lists |
| Disable Syntax Colorization | none (`ClassifyBuffer` returns false) | none (`LexAsync` → success false → no `ParseAsync`) | no document → empty source; with a document (box ticked while open) `OldPathTokenSource`, `oldlex` not attached | stale old lists |
| `XSHARP_COLOR_DUMP` set | — | — | `CheckIdentifierIndex` → `XDocument.GetTokens(text)` (old lexer) | — |

`ColorsFromParse()` = `!DisableEntityParsing && !DisableSyntaxHighlighting`; `UsesTreeColors()` = `ColorsFromParse() &&
_sourceWalker.UsesNewParser()`. Both boxes can be changed while documents are open (`IntellisenseOptions` writes the statics).

## 3. Approaches

- **A — the lexer-only view of the new path (chosen, user 2026-11-12).** A "brake mode" = option on, supported dialect, a box
  ticked. Colors (G1) from a lexer-only source installed per version as F1 does after a failed parse, but without a parse and
  without failure semantics; token consumers (G1, G2) through the seam over that source or, with colorization off, through the
  F7 per-version cache (`NewPathSources.BeforeInstall`). Cost: the brake no longer protects from the new *lexer*, only from the
  new parser; the real brake for the whole new path is the option itself. Size about F3/F4 of OI-159.
- **B — keep the old lexer behind the boxes as a documented exception.** No work now, but the removal of VSParser needs A anyway,
  later and with less context. Rejected.

## 4. Design

### 4.1 Brake mode

`BrakeMode()` (classifier, touches no `XSharp.Syntax.Ide` type) = `_sourceWalker != null && _sourceWalker.UsesNewParser() &&
!ColorsFromParse()`. Read per call (the boxes can change). New-path code it reaches is behind NoInlining as today.

The classifier's mode is a three-way switch, used everywhere `UsesTreeColors()` decides today (the constructor's synchronous
first pass, `LexAsync`, `GetTokenSource`, the forced repaint): **tree** (`UsesTreeColors()`), **brake** (`BrakeMode()`),
**old** (neither). `ClassifyBuffer` is reachable only in the old mode.

**No parse (anti-goal 1.3), by guards, not by the absence of a document** *(my call after the builder check)*: `ParseAsync`
returns `false` at once in brake mode (as it does today for `DisableEntityParsing`), and so `Parse()` (e.g. from
`CompletionXmlDoc`) and `LexAsync` parse nothing; `ParseCompleted` is not raised in brake mode (as today with entity parsing
off). A unit test pins that brake mode reaches neither the new parser nor `TokenBridge`.

### 4.2 Disable Entity Parsing (highlighting on)

- Document open and every new version (`LexAsync`, the constructor's synchronous first pass): instead of `ClassifyBuffer`, the
  version is prepared lazily (`PrepareTreeVersion`, no lex) and the lexer-only source of the version is installed
  (`InstallLexOnlySource`-like: `Install`, `AfterInstall` with regions, line flags, repaint). No `ParseAsync`, no model, no
  `NoteFallback`, no "first failed version" log line.
- Its log line, one per installed version (not the F1 once-per-buffer logic): `XSharpClassifier.Colors source=lexonly
  v=<n> reason=brake lexonly=<count> buffer=<id> …`; the F1 lines keep their text. Counted as `lexonly`, **once per version**:
  the install takes the version's source from the F7 `VersionCache` when a consumer built it first, and a consumer after the
  install reads the installed source *(my call)*. The VS-log analyzer (`XSharpSyntax.Bench/VsLogAnalysis.cs`) counts the
  `reason=brake` lines as a field of their own (`brake`), so `lexonly` minus `brake` stays "failed versions".
- A forced repaint of the same version (`forceRepaint`, `ForceClassifyAsync` from the dropdowns) repaints the installed
  source, as `PrepareTreeVersion` does on the tree path; no reinstall *(my call)*.
- Whole-file accessors (`MaterializeTokens`) in brake mode take the lexer-only token list of the version (the installed source's
  tokens, or `TreeTokenSource.LexOnly` of the text) — never `TokenBridge.Lex`, which parses. Counted as `lazylex` as today.
- The seam (`SeamSource`) and `GetTokenSource` serve the installed lexer-only source as for F1 versions.

### 4.3 Disable Syntax Colorization

- No colors are installed, no parse runs and **no document is created** (as today: features that need a document stay off)
  *(my call after the builder check: the brake keeps its meaning exactly; creating a document would switch features on)*.
- A document that exists already (the box ticked while the file was open, after the tree or the brake of 4.2 prepared it)
  stays; new versions are prepared lazily (`PrepareTreeVersion`, no lex) so that its whole-file accessors read the lexer-only
  list as in 4.2 and the `oldlex` counter stays attached. Its line flags come from the installed source (`PendingFlags`), as
  on the tree path.
- `GetTokenSource` in brake mode: an installed source of this buffer through the seam (as today); without one the F7 source
  (`BeforeInstallSource`: lexer-only per version, cached, counted once as `lexonly`). Never `OldPathTokenSource`.
- An installed source of an earlier mode is **not** dropped: it keeps its colors until the box is unticked, as the old path
  keeps its last colors after `ClassifyBuffer` returns false *(my call: no new mechanism; the old path shows stale colors
  too)*. No repaint is forced by the switch.

### 4.4 Switching while a file is open

- Into brake mode: the next version follows 4.2/4.3; an installed tree source keeps coloring until the next version's
  lexer-only install replaces it (entity parsing off) or the box is unticked (colorization off); the model stays (the brake
  stops parsing, it does not clear the model).
- Out of brake mode: the next `LexAsync` runs the tree path; the first parse installs a tree source over the lexer-only one.
- Option off ↔ on is unchanged (the existing "leaving" branch of `LexAsync`).

### 4.5 OI-226

- Remove `XDocument.GetTokensInSingleLine` and the `GetTokensInSingleLine` count name; update `OldLexProbeTests` and the doc
  comments that cite it (they describe the one-line lex; cite `XDocument.LexLineAlone` instead).
- Remove `CheckIdentifierIndex` and its call in `DumpSourceColors`. With the dump set and the option on, nothing reads the old
  lexer.

## 5. Constraints

- Option off: no behaviour, log line or counter change; `ClassifyBuffer`, `OldPathTokenSource` and the brake behaviour of the old
  path stay as they are. Compiler output unchanged (no XCA change expected).
- An unsupported dialect with the option on stays on the old path (as today).
- Code CRLF + UTF-8 BOM, Edit tool; docs LF, English. New LanguageService files into both `LanguageService2022.csproj` and
  `LanguageService.csproj`. No "CSharp" in new XCA identifiers. Never xslint.
- No code or names from the external VO code bases in anything committed.

## 6. Verification

- Unit tests (LanguageService.Tests, VS-free where the logic sits in static helpers as `NewPathSources`): the choice per mode
  (option off/on × each box) of source kind and lexer; brake mode never parses (no `TokenBridge` call, no new-parser parse
  counter); `MaterializeTokens` in brake mode yields the lexer-only list; `oldlex` attached and 0.
- Full checks as OI-159 Task 6: Syntax suite, LS tests, gate (repo + both external bases, `baseline.tsv` unchanged), Gate 0,
  compiler tests against the reference logs, VS 2019 `LanguageService.csproj` compiles.
- VS check (Exp; ask the user before the deploy): option on with each box ticked — open, typing, CompleteWord, ParameterInfo,
  FormatDocument, brace matching; `oldlex` 0, no `new parser v=` lines (no parse), `lexonly … reason=brake` per version with
  entity parsing off, colors present (entity parsing off) / absent (colorization off, file opened with the box ticked: no
  document, as today); ticking and unticking each box while the file is open (colors kept, `oldlex` 0, no parse while ticked,
  a parse right after unticking); option off: the same commands show the old path's lines.
- `XSHARP_COLOR_DUMP` set, option on: no `ColorDump identifiers` line, no old lex.

## 7. Left to the builder

The exact helper split between the classifier and `NewPathSources`, the test seams, and whether 4.2's install reuses
`InstallLexOnlySource` with a reason parameter or a sibling method.
