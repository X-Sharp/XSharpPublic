# Parser Phase 1: a native lexer that writes green tokens (OI-145) — design

Date: 2026-11-14. Branch `feature/parser-phase1-diff`. Source: OI-145 and its spike of 2026-11-14 (numbers in the OI-145
entry of `open-items.md`; spike code, not committed, in the session scratchpad `lexer-spike\`).

## 1. Intent

The new parser lexes with the compiler's hand-written `XSharpLexer` on the ANTLR runtime types and converts its tokens into
green tokens afterwards (`XsTokenAdapter.Convert`); for every file of a normal IDE project (standard header, `!NoStdDef`) and
for every file with directives, the compiler's `XSharpPreprocessor` also runs over the ANTLR token stream (conditionals only)
to mark excluded code. A lexer that writes green tokens and trivia directly from the text, and a conditionals pass on its
tokens, remove most of that cost. The spike measured −61% / −66% of lex + convert time and −77% of allocations on the two
external bases, about −50% of the whole parse on files without directives, with 100% token parity on 52 M tokens.

Note on the spike's numbers: both external bases ran with `NoStdDef` (VO migrations), and the whole parse was measured
without the UDC rule match. A normal project (standard header) also pays for the header pass and the rule match of the
header's `#xcommand` rules; G5 measures that case too.

Who gains: everything that parses whole files on the new path — the code-model walker at solution load and on save, Find All
References' per-file parse, the classifier's first parse of an opened file — in NoStdDef code bases and, from stage 1 on (§4.1),
in normal projects. The keystroke path (incremental reparse of a slice) gains less; it is already well within Gate 0.

### 1.1 Goals

- G1 **Stage 1 — native lexer.** For a file whose directives need no conditional evaluation (§4.1), the new parser's tokens
  come from a native lexer + green builder, token for token identical to today's `XsTokenAdapter` output (kind, width, text,
  every trivia element, the memvar table, the UDC directive starts, the include-file list), including the standard-header
  case and `LexSlice` (the incremental parser's slice lex with disabled spans).
- G2 **Stage 2 — native conditionals.** Files with `#if` / `#ifdef` / `#ifndef` / `#elif` / `#else` / `#endif` / `#undef`
  (defines from the parse options, the standard header and `#include` files) also take the native path: a conditionals-only
  pass on the native tokens marks excluded code exactly as `XSharpPreprocessor` in its `ConditionalsOnly` / `MarkInactiveCode`
  mode does today (disabled text trivia, include-file list).
- G3 **A switch** (user, 2026-11-14): a setting next to the new-parser option ("native lexer"), default on, effective only
  while the new parser is on, fixed per session like the parser option. The bench, the gates and the parity tools take the
  same switch, so both paths can be compared at any time.
- G4 **A permanent parity gate**: native vs. today's path, token by token, on the fixtures, the repo corpus (all dialects) and
  both external bases; part of the regular gate set (CI runs it on the fixtures and the repo corpus; the external bases are
  local only), so a later change of `XSharpLexer` that the native copy lacks fails it.
- G5 Measured saving reported per stage, switch on vs. off: lex + preprocess + convert, the whole parse **including the UDC
  rule match** as the IDE runs it, the walker's cold walk, and Find All References — on a NoStdDef external base and on a
  standard-header corpus (the repo corpus with its default options).

### 1.2 Non-goals

- No change to the compiler (user, 2026-11-14), read as: **no edit to an existing compiler source file** (`XSharpLexer`,
  `XSharpPreprocessor`, the rule and option classes); compiler output unchanged. The new parser's code lives in
  `XSharpCodeAnalysis\XSharpSyntax` and is compiled into `XSharp.CodeAnalysis.dll`, which xsc and the compiler server also
  load, but it is not on any compiler code path; adding files there is how the whole branch works *(my reading; the branch's
  earlier compiler edits — OI-216, the preprocessor's ConditionalsOnly / RulesOnly / Match modes — are not touched)*.
- No shared lexer core (it changes the compiler's lexer; see §3).
- The UDC rule match keeps lexing each statement with `XSharpLexer` (`XsUdcMatcher`), and the rule sets and `SourceLexer`
  stay on `XSharpLexer`: out of scope *(my call: they read short texts, not whole files; a later item)*.
- Files with `#command` / `#translate` / `#xcommand` / `#xtranslate` (UDC rules), `#text` / `#endtext`, and anything the native
  path does not reproduce exactly stay on today's path.
- No change with the new-parser option off (the old path); no incremental relex.

### 1.3 Anti-goals (a failure even if it works)

- A token difference between the two paths on any corpus that is not caught by the gate.
- Any change to compiler output or to the old path.
- A native path that cannot be switched off.
- New-path code loaded with the new-parser option off (NoInlining discipline as today).

## 2. Today (code facts)

- `XsTokenAdapter.cs`: `Lex(string|SourceText, options)` (slice lex), `LexSlice(source, options, disabledSpans)` (no
  preprocessor; re-applies the disabled spans of the old tree), `LexFile(..., path, out includeFiles, out preprocessorFailed,
  out memvarsAt, collectDirectives, out directiveStarts)`: the preprocessor runs when `lexer.HasPreprocessorTokens ||
  !options.NoStdDef` (`:233`), conditionals only, marking DEFOUT; errors discarded. `MemvarStates` needs the preprocessor's
  `PragmaOption` list (`#pragma options`) and the source `IToken` per green token.
- For a file without conditionals the header pass changes **no token** (DEFOUT comes only from inactive lines; active lines
  are returned untouched in ConditionalsOnly mode) but it fills the **include-file list** with `XSharpDefs.xh` and its nested
  headers, which depend on the dialect and the defines (`dbcmd.xh`, `memvar.xh` under `__MEMVAR__`, the dialect headers,
  `set.xh`, `CustomDefs.xh`); that list reaches the code model (`IdeParseResult.IncludeFiles`). `CustomDefs.xh` is user-editable
  and could add defines or `#pragma options`.
- The lexer flags further directives: `#undef`, `#text` / `#endtext` (handled by the preprocessor even in ConditionalsOnly),
  `#error` / `#warning`, `#line`, `#stdout`, `#nullable`.
- Keyword and directive tables: `XSharpLexer.KwIds` and `SymPPIds` are public, reachable through `XSharpLexer.Create("", "",
  options)`. `SymPPIds` is per dialect and macro lexer only since OI-216 (an open upstream item); `KwIds` is cached per dialect.
- The new-parser option `XSettings.UseNewParser` is fixed once per session (`FixUseNewParser`, from `EditorSettings.json`
  before the database opens; the UI says "after restart"). The tree reparses with its stored options; the slice lex gets only a
  `CSharpParseOptions` (`XsIncrementalParser`), which cannot carry a new field without a compiler edit.
- Files with preprocessor tokens: repo 39%, external base A 27%, base B 17% (spike). Repo / A: `#if` family 189 / 529,
  `#include` 118 / 5, `#command`/`#translate` 58 / 0, only `#define` / `#region` / `#pragma` / macro words 588 / 605.

## 3. Approaches

- **A — a native copy in the new parser, files with conditionals on today's path.** ~6–9 days.
- **B — A plus a native conditionals pass (chosen, user 2026-11-14), built in two stages** (stage 1 ≈ A with its own gate;
  stage 2 = the conditionals pass) with one switch for both (G3). Another ~5–10 days.
- **C — keep the ANTLR lexer, speed up only the conversion.** The lexer is 10.9 of 14.4 s on base B. Rejected.
- **Shared lexer core** (`XSharpLexer` builds its ANTLR tokens from a struct-array core): one state machine, but an edit to the
  compiler's lexer. Rejected by the user for now.

## 4. Design

### 4.1 Stage 1: native lexer, green builder, standard header

- A native lexer (struct arrays of type, channel, start, stop; no ANTLR token objects, no substrings) ported from
  `XSharpLexer.NextToken` and its helpers, all dialects, as in the spike. Keyword and directive tables are **read from
  `XSharpLexer`** (`KwIds`, `SymPPIds` of a lexer created for the options) *(my call: one source for the tables without a
  compiler edit; both paths then share the tables' behaviour, including OI-216's, so parity holds whatever upstream decides on
  OI-216)*.
- A green builder over those arrays (the spike's port of `Convert`, short texts interned, whitespace / end-of-line trivia
  shared); more sharing only if measured worth it.
- The memvar table and the UDC directive starts from the arrays (token-index based).
- **The standard header without conditionals** *(my call after the builder check: otherwise stage 1 gains nothing on a normal
  project)*: for a file whose tokens need no conditional evaluation, the native path produces the tokens alone and takes the
  header's outputs — include-file list and `#pragma options` — from **one header run per options key** (dialect, defines,
  standard-defs settings), cached; the gate compares the include lists. If that header run yields `#pragma options` or defines
  that would matter to the file (e.g. a user `CustomDefs.xh` with `#pragma options`), the file takes today's path.
- **Routing (stage 1)**, with the switch on: native when the file has no `#if` family / `#undef`, no `#include`, no UDC
  directive, no `#text` / `#endtext`, no `#pragma options` line, and no other directive the gate has not shown to be
  neutral (`#error`, `#warning`, `#line`, `#stdout`, `#nullable` start on today's path; `#define`, `#region`, `#pragma` other
  than options and macro words are native if the gate shows identical outputs). The predicate mirrors the adapter's
  condition, not the preprocessor's. Everything else: today's path, counted per reason.
- `LexSlice` (no preprocessor) is native for every file when the switch is on *(my call: the slice lex re-applies the old
  tree's disabled spans and never runs the preprocessor, so it does not depend on how the full parse was lexed; the gate covers
  it with slices of both kinds of file)*.
- Lex errors: none reported (today's are discarded too); an internal failure of the native path falls back to today's path
  for that file, counted.

### 4.2 Stage 2: native conditionals

- A conditionals-only pass over the native token arrays: `#define` / `#undef`, `#if` / `#ifdef` / `#ifndef` / `#elif` /
  `#else` / `#endif` with the expression forms `XSharpPreprocessor` accepts in `ConditionalsOnly`, defines from the parse
  options, the standard header (natively evaluated, cached per options key) and `#include` files (lexed natively, include
  resolution as the preprocessor does it, include-file list identical), excluded code marked as today (DEFOUT →
  `DisabledTextTrivia`).
- Routing (stage 2): native for every file without UDC directives, `#text` / `#endtext` and constructs the pass does not
  reproduce; today's path for the rest, counted per reason. Parsing `#pragma options` natively (for the memvar table) is part
  of stage 2 if the gate shows it is needed on the corpora; otherwise such files stay on today's path *(my call)*.

### 4.3 The switch

One setting ("native lexer", name left to the builder) on the IDE options page next to the new-parser option, default on,
effective only with the new parser on, **fixed per session like `UseNewParser`** ("after restart") *(my call after the
builder check: same rule as the option it belongs to)*. It is carried by the new parser itself, not by `CSharpParseOptions`
(no compiler edit): a field of the tree that every entry point (`XsIdeAdapter`, `XsIdeDocument`, `LexOnly`, the incremental
parser's slice lex) passes on. Bench, gate and parity tools take a command-line switch with the same meaning. With the
switch off, behaviour, tokens and log lines are those of today's new path.

### 4.4 Parity gate

A tool mode that lexes each file both ways and compares token by token: kind, width, text, every trivia element, the memvar
table, the directive starts, the include-file list and (stage 2) the disabled spans; plus slices (`LexSlice`) at line starts.
Runs on the fixtures, the repo corpus in every dialect, and both external bases; result 0 differences (files routed to today's
path are counted and reported per reason). In the regular gate set; CI runs it on the fixtures and the repo corpus.

### 4.5 Counters and logging

Per file: native or today's path, with the reason for today's path; summed in the bench and the VS log analysis.

## 5. Constraints

- No edit to existing compiler source files; compiler output unchanged (compiler tests and the compiler-diff check as on the
  earlier steps).
- Old path (new-parser option off) unchanged; new-path code behind NoInlining as today.
- Code CRLF + UTF-8 BOM, Edit tool; docs LF, English. No "CSharp" in new XCA identifiers (the bootstrap rename). Never xslint.
- No code or names from the external VO code bases in anything committed; counts and times only.
- Benchmarks pinned to the P-cores (affinity, EcoQoS off).

## 6. Verification

- Each stage: the parity gate at 0 differences on fixtures, repo (all dialects, default options = standard header, and
  NoStdDef) and both external bases; unit tests for the lexer's hard cases (positional keywords, abbreviations, retroactive
  token changes, numbers, strings, comments, `;` continuation, FoxPro forms), the routing predicate and the header cache; the
  Syntax and LS suites; the existing gates (`baseline.tsv` unchanged); Gate 0; the compiler check.
- Measurements per stage (G5), switch on vs. off.
- VS check (Exp; ask the user before the deploy): open, typing, colors, dropdowns, FAR with the switch on and off; the per-file
  routing counters in the log; option off unchanged.

## 7. Left to the builder

The file split inside the new parser, the options key of the header cache, the exact routing predicate per stage within §4.1
/ §4.2, the switch's name and plumbing, the gate's tool home, and whether green-builder sharing beyond the spike is worth it.
