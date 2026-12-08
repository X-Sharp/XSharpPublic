# Phase 1, IDE Integration: Colorization Increment B, the Other Token Consumers (OI-153)

| | |
|---|---|
| **Status** | Approved by the user 2026-11-05 |
| **Parent** | `specs/2026-11-01-parser-phase1-colorization-design.md` (increment A, decision C3) |
| **Open items** | Takes OI-153 and OI-158; creates OI-180 (the lookup chain on `XsToken`, approach (b)) |
| **Branch** | `feature/parser-phase1-diff`, local commits only |

## 1. Intent

Increment A made the classifier color from the new tree through the token seam `IXsTokenSource`. About 20 places in the
LanguageService still read the old lexer's tokens from `XDocument`. On the new path `XDocument` then lexes their line
(or, rarely, the whole file) with the old lexer (VSParser `XSharpLexer` plus preprocessor).

The user's goal (2026-11-05): **in the end the old lexer must be able to go away from the editor**; every editor feature
reads its tokens through the same seam as the colors. Increment B does that for the token consumers.

Measured before this spec: lazy whole-file lexes of `XDocument` are rare (4 in all VS logs of 2026-10-29..11-05, about
8 ms each, all from `BuildLineKeywords`; 0 in the increment A replay). So the gain is not typing speed. The gain is one
token source for colors and features (the same UDC marking and dialect forms as the parser) and no old-lexer calls on
the new path.

### 1.1 Decisions (user, 2026-11-05)

| ID | Topic | Decision |
|---|---|---|
| B1 | Approach | Every consumer reads `IXsTokenSource` (approach 1 of §5). One code path; the old path through `LexerTokenSource`, the new path through `TreeTokenSource`. |
| B2 | Switchable | The option must keep working both ways. Option off: behavior exactly as today, `XSharp.Syntax.Ide` not loaded. |
| B3 | Lookup chain | Boundary at the tokenizer (approach (a) of §5.2): the tokenizer reads the line from the seam and hands the lookup chain an `IList<IToken>` of that line. `XSharpTokenList`, `XSharpLookup.RetrieveElement` and the code model's token lists stay `IToken`. Moving them to `XsToken` is later work (OI-180). |
| B4 | XsParser | Out of scope: it is the old path itself and goes away with it. |
| B5 | UDC keywords | On the new path, Goto Definition and quick info on a UDC keyword (today from `XSharpToken.UDCLocation` / `UDCType`, the defining `#command`/`#translate`/`#define`) are not offered until verified UDC marking (OI-030). The synthetic tokens carry `UDC_KEYWORD` but no rule location; the lookup's UDC case returns nothing for them. |
| B6 | The just-typed line | Where a consumer needs a fresh lex of one line (the line formatter's `FormatLineCase`, which today lexes the line text in isolation with `VsParser.Lex` on the UI thread), the new path lexes that line with the lexer the new parser uses (the compiler's `XSharpLexer` in `XSharp.CodeAnalysis`, through `XSharp.Syntax.Ide`), not with `XSharp.VSParser`. Same flow and cost; the native lexer (OI-145) later replaces it. |

**Amendment to B6 (2026-11-07, approved by the user).** On the new path the line lex (`LexText` / `LexLine` of the tree
source) keeps the new lexer's kinds, roles and spans but takes the **UDC marking** from the old one-line VSParser lex of the
same line (`XDocument.LexLineAlone`, lexer plus preprocessor rule match): a piece is `UDC_KEYWORD` exactly where that lex has
a default-channel `UDC_KEYWORD` of the same span. Reason: the word list alone marked every line-start command word (33,315
repo words such as ENDIF, END, NEXT), so format-on-type with the default settings stopped upper-casing `endif` and lost
identifier case on lines like `total := 1`. Each such VSParser call is counted separately as `udclex=` (beside `oldlex=`
and `linelex=`). The old lexer therefore stays on the format-on-type and completion line path until a native rule match
(OI-030 option b) or the native lexer (OI-145) replaces it (OI-182). Report:
`2026-11-05-parser-phase1-colorization-b-report.md` §6.1.

## 2. Current state (inventory 2026-11-05)

Paths relative to `src\VisualStudio\`; LS = `LanguageService\`, CM = `XSharpCodeModelXs\`. Full list with every line
in the planning inventory; the plan repeats what each task needs.

- **The seam.** `IXsTokenSource` (LS `Colorizer\IXsTokenSource.cs`): `Version`, `LineCount`, `GetText`, `TokenAt`,
  `TokensOnLine(line, withContinuation)`, `LineOf`. `XsToken`: `Kind`, `Start`, `Length`, `Role`, `IsUdcKeyword`, `End`,
  `IsHidden` (no text, line, column, channel, original token). The classifier holds the source per snapshot in the private
  `_installed`; no consumer can ask for it today.
- **`XDocument`** (LS `Document\XDocument.cs`): whole-file `Tokens`, `TokensPerLine` (lazy on the new path); per line
  `GetTokensInLineAndFollowing`, `GetTokensInSingleLine` (lexes the one line); `GetTokens(string)` lexes arbitrary text.
- **Group 1, line consumers** (need kind, text, position, channel; per line): `LineFormatter` (also the original token of
  a UDC keyword), `LineKeywords` (original token; also called by the classifier), `CommentCommand`, `IdentifierMatching` /
  `AbstractMatching`, `ImplementInterfaceProvider` (reads `TokensPerLine`, background), debugger proximity expressions in
  `XSharpLanguageService` (relies on hidden tokens to reset the expression).
- **Group 2, the lookup chain:** `Tokenizer` (`GetTokenList`, `BeforeCaret`, `UnderCursor`; mutates `Type` and `Text`,
  relies on object identity), `Extensions`, `XSharpCompletionSource` and `CompletionHelpers.TokenListAsString`,
  `SignatureCommandHandler`, `XSharpQuickInfo` (reads `UDC_KEYWORD` line, type, text), `XSharpPeekItemSource`,
  `XSharpLookup` (reads one more line from `XDocument`; uses `Channel`, `Line`, `UDCLocation`, `UDCType`; mutates `Text`;
  compares by reference). Shared helpers in CM: `XSharpTokenList` (X#), `XSourceVariableSymbol.Expression` (built by
  XsParser and by `IdeModelConverter`, which already synthesises `CommonToken`s), `XSourceBlock.Token`, `BlockTokens`.
- **Not consumers of the document's tokens:** `SignatureHelpSource` (lexes a string), `XSharpShellLink`, CodeDom,
  `XFormattingRule`; `KeywordMatching` / `GotoCommand` (code-model block tokens). Old parse:
  `XSharpClassifier` → `SourceWalker.ParseBlocks(xDocument.Tokens)` and `XsParser` (old path only, B4).
- **Dialects:** since Dialects 1 and 2 every corpus dialect (Core, VO, XPP, Harbour, FoxPro) uses the new path when the
  option is on.

## 3. Architecture

### 3.1 Getting the source of a snapshot

A consumer asks the buffer's classifier for the token source of its snapshot:
`IXsTokenSource XSharpClassifier.GetTokenSource(ITextSnapshot snapshot)` (internal to the LanguageService, plus a static
helper on `ITextBuffer`/`XFile` like the existing `GetClassifier()` route).

- New path, source installed for that version: the `TreeTokenSource`.
- Requested snapshot newer than the installed source (between an edit and its reparse): the consumer's lines are read
  from the latest source after translating its positions (as the colors do), or, if a line changed since that source,
  that line is lexed alone with the new parser's lexer (B6), counted (`linelex=` in the log). Old-lexer (VSParser) calls
  for document tokens on the new path are counted separately (`oldlex=`) and must reach 0.
- Old path (option off, or a version that fell back): a `LexerTokenSource` over the tokens `XDocument` holds today.

### 3.2 Seam extensions

Only what the consumers need, fixed by the plan per group; expected:

- the token text (from the snapshot), the line and column of a token (from `LineOf`);
- for a UDC keyword, the original keyword kind/text the two line consumers read from `XSharpToken.Original` (the tree view
  knows it from the word list; `LexerTokenSource` from the `XSharpToken`); no rule location (B5);
- a one-line lex of a snapshot line with the new parser's lexer (B6), for consumers that need the just-typed text;
- the channel role the debugger expression relies on (hidden tokens) is already `Role`/`IsHidden`.

### 3.3 The line `IToken` list for the lookup chain (B3)

`IList<IToken> LineTokens(int line, bool withContinuation)` on the seam:

- `LexerTokenSource` returns **the original lexer token objects** of that line (so the old path stays bit-identical:
  same objects, same identity, same `XSharpToken` members).
- `TreeTokenSource` builds fresh `XSharpToken` objects for that line on each call (type, text, start/stop index, line,
  column, channel from the role, `UDC_KEYWORD` and its original keyword; no UDC rule location, B5), so mutations by the
  tokenizer never touch shared state.

The tokenizer and the one extra line read in `XSharpLookup` use this; everything behind them is unchanged.

Fixed details (my calls after the builder check, 2026-11-05):

- **Channel from role:** the reverse of `LexerTokenSource`'s mapping (Code → Default, Whitespace/Comment/LineContinuation/
  EndOfLine → Hidden, DocComment → `XMLDOCCHANNEL`, Preprocessor → `PREPROCESSORCHANNEL`, Excluded → `DEFOUTCHANNEL`);
  verified by the per-line comparison (§6.2).
- **Coordinates:** as `GetTokensInSingleLine` today: buffer start/stop indexes, `IToken.Line` 1-based, column 0-based.
- **Continuation:** `withContinuation` follows the source's line states (`IsContinued`), the same rule the old path uses,
  so `AdjustStartLineNumber` in the tokenizer keeps working.
- **Context wins:** where an isolated line lex reads a line as code but the line is inside a block comment, an excluded
  `#ifdef` branch or a `TEXT` block, the source's contextual reading is used (comment/excluded/text tokens). The formatter
  already skips block-comment and `TEXT` lines through line states; new is that it also leaves excluded `#ifdef` lines
  alone, and that completion and matching never treat such lines as code. Counted as fixes in §6.2, listed per class, not
  as regressions. The fresh one-line lex of B6 keeps the formatter's line-state guards.
- **Option switch:** decided per call and per version as for colors (`UsesNewParser` is read live); consumers never cache
  a source across calls.

### 3.4 What leaves `XDocument`

After all groups: on the new path no consumer calls `Tokens`, `TokensPerLine`, `GetTokensInLineAndFollowing` or
`GetTokensInSingleLine`; those accessors stay for the old path. `GetTokens(string)` (lexing a snippet of text, not the
document) stays as is; it is not a document-token read (its own item if the lexer is removed entirely).

## 4. Order of work (groups)

Each group: first fixture tests that fix today's behavior on the old path (as increment A §7.1), then the move to the
seam, green on the old path, then the new path checked equal (§6.2).

1. **Seam access and extensions** (§3.1, §3.2, §3.3) with `IdeTokenView`/`TreeTokenSource` tests.
2. **Group 1:** line formatter, line keywords (incl. the classifier's calls), comment command, identifier/brace
   matching, implement-interface light bulb, debugger proximity expressions.
3. **Group 2:** tokenizer and extensions, completion, signature help, quick info, peek, the lookup's line read.
4. **Cleanup:** no document-token reads on the new path; the lazy whole-file lex path of `XDocument` is reached only by
   the old path; counters.
5. **OI-158:** the self-check of the incremental lexer regions (DEBUG/log), the `LexInLine` cache test, the extra typing
   cases (`;` continuation, `#ifdef` around existing runs, `TEXT`/`ENDTEXT`), the two re-walk performance points.

## 5. Approaches considered

### 5.1 Overall

1. **Every consumer on `IXsTokenSource` (chosen, B1).** One code path, the switch already exists; nothing depends on the
   old lexer afterwards. Most rewriting.
2. **Synthetic `IToken` stream for the whole document.** Fast to build, consumers unchanged; keeps the ANTLR types
   everywhere and misses the goal (rejected as in increment A, C2).
3. **Two code paths per consumer.** Old path untouched for sure, but doubled code to remove later.

### 5.2 The lookup chain

- **(a) Boundary at the tokenizer (chosen, B3):** the line's `IToken` list is built from the seam; the lookup engine and
  the code model keep `IToken`. The old lexer is gone from the editor; the ANTLR token type remains in the lookup chain
  (as it does in the code model's converter today).
- **(b) The lookup chain on `XsToken`:** `XSharpTokenList`, `RetrieveElement` and the code model's token lists move too.
  Largest change in the X# code model and the lookup, the highest risk for completion and quick info. Later (OI-180).

## 6. Verification

### 6.1 Old-path guard

Per group, fixture tests written green before the move and green after it: formatter output, keyword case results,
comment/uncomment results, matching spans, light-bulb insert text, proximity expressions, tokenizer results
(`GetTokenList`, `BeforeCaret`, `UnderCursor`) and the lookup inputs on fixed lines. They run on the old path
(`LexerTokenSource`) and pin today's behavior.

### 6.2 New path equal

A comparison run over the repo corpus and both external VO code bases (counts only in the report): per line, the line
`IToken` list from `TreeTokenSource` against the old lexer's line tokens (type, text, start, stop, line, column, channel,
UDC data); per group, the consumers' results on both sources for sampled positions. Every difference gets a cause;
expected are only the UDC word-list gaps (OI-031) and dialect forms where the new parser is right (documented).

### 6.3 Incremental

The seam's line lists after each incremental update equal those after a full parse (keystroke chains of concat-vo,
concat-core and a FoxPro file).

### 6.4 VS

- A scripted Exp session (typing, completion, signature help, quick info, peek, format document, comment/uncomment,
  identifier highlight, implement-interface light bulb, a debugger break with proximity expressions) on concat-vo and the
  FoxPro check solution, option on: **VSParser lexer calls for document tokens on the new path = 0** (new `oldlex=`
  counter, lazy whole-file lexes 0); one-line lexes with the new parser's lexer (`linelex=`) are reported.
- Deploys into the shared Exp hive only after asking the user (another session may be testing with it).
- Gate 1 step numbers (criterion 2) not worse than after increment A.
- Manual check by the user, option on and off.

## 7. Error handling and concurrency

- Option off: unchanged (`LexerTokenSource` over today's tokens, same token objects).
- New parser fallback for a version: `LexerTokenSource` for that version, as for colors.
- A bug inside the tree source while a consumer reads it: caught, logged once, that consumer falls back to the old
  path's line read for that call.
- Sources are immutable; line token lists built for the lookup are fresh per call; consumers on the UI thread never wait
  on `_ideGate`.

## 8. Scope

In: seam access and extensions, `LineTokens`; groups 1 and 2; cleanup of document-token reads on the new path; OI-158;
the tests and runs of §6; a report.

Out: XsParser and `SourceWalker.ParseBlocks` (old path, B4); `XSharpTokenList`/`RetrieveElement`/code-model token lists on
`XsToken` (OI-180); `XDocument.GetTokens(string)` and other snippet lexing; verified UDC marking (OI-030); the native
lexer (OI-145); removing the old lexer from the build.

## 9. Risks

| Risk | Mitigation |
|---|---|
| A moved consumer behaves differently on the old path | Old-path fixtures first (§6.1); `LexerTokenSource` returns the original token objects |
| Synthetic `XSharpToken`s miss a member the lookup reads (channel, original UDC keyword) | Per-line equality of all read members on the corpus (§6.2); UDC rule location deliberately absent (B5) |
| Consumers hit a snapshot newer than the installed source | Translation or a counted one-line old lex (§3.1); measured in the probe and in §6.4 |
| Tokenizer mutations leak into shared state | Fresh objects per call on the new path |
| Completion/quick info regressions are hard to see in tests | Sampled-position comparison (§6.2) plus the scripted VS session and the user's check |

## 10. Open items

- **OI-153** taken by this spec; **OI-158** taken (group 5).
- **OI-180** (new): the lookup chain (`XSharpTokenList`, `RetrieveElement`, the code model's `Expression`/block token
  lists) on `XsToken`, so the ANTLR token types can leave the editor too (approach (b), B3). Target: after increment B.
- OI-031: its last bullet (FoxPro `= expr` and `\text`) is outdated since Dialects 2 Task 9; fixed in the same commit.
