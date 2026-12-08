# Phase 1, IDE Integration: Verified UDC Marking on the New Path (OI-182, OI-030 option b)

| | |
|---|---|
| **Status** | Approved by the user 2026-11-07 (including the calls in §7) |
| **Parent** | `specs/2026-11-05-parser-phase1-colorization-b-design.md` (B5, B6 amendment) |
| **Open items** | Takes OI-182 and OI-030 option (b); closes the new-path part of OI-031 (word-list gaps) and the B5 restriction |
| **Branch** | `feature/parser-phase1-diff`, local commits only |

## 1. Intent

The user's goal: **the old lexer (XSharp.VSParser) must be able to go away from the editor completely; until then the
option stays switchable both ways.** After increment B the last old-lexer call on the new path is the UDC marking of the
one-line lex: `TreeTokenSource.LexText` / `LexLine` ask `XDocument.LexLineAlone` (VSParser lexer plus preprocessor) which
words are UDC keywords, counted as `udclex=` (1 per completion, 5 per parameter info, about one per line of a Format
Document). Two more gaps have the same cause, the new path has no rule match:

- the colors mark UDC keywords from a word list (`XsCommandWords`, OI-031): 828 color differences in 69 repo files against
  the old lexer, plus over-marking that increment B had to repair for the formatter;
- Goto Definition and quick info on a UDC keyword offer nothing on the new path (B5): the synthetic tokens carry
  `UDC_KEYWORD` but no rule location.

This spec adds one **UDC matcher** that checks tokens against the real `#command` / `#translate` / pseudo-function
`#define` rules and serves all three consumers.

### 1.1 Decisions (user, 2026-11-07)

| ID | Topic | Decision |
|---|---|---|
| U1 | Scope | One matcher for all three consumers: the one-line lex (formatter, completion, parameter info), Goto Definition and quick info (rule location), and the colors (replaces the word list). |
| U2 | Approach | Reuse the compiler's rule match (approach A of §4): the XCA preprocessor gets a rules-only entry and returns the match result instead of writing VSParser-only token fields. No separate matcher re-implementation. |
| U3 | Not in the parse | The matcher runs outside the parse. The Ide-mode parse keeps `ConditionalsOnly` (W0a: the full preprocessor raised the net48 incremental p95 from 3.7 to 94.1 ms). Gate 0 must not move. |
| U4 | Lexer-neutral boundary | The matcher's public surface takes a statement as text plus its position in the document and returns matches as spans plus rule data. Only its inside depends on the ANTLR token types (it lexes the statement with the compiler's `XSharpLexer`, §3.2); it moves with the preprocessor when the native lexer replaces the old one (OI-145). |
| U5 | Switchable | Option off: behavior exactly as today, `XSharp.Syntax.Ide` not loaded (B2). The VSParser build keeps marking tokens as today. |

## 2. Current state (2026-11-07)

Paths: CA = `src\Compiler\src\Compiler\XSharpCodeAnalysis\`, PP = `CA\Preprocessor\`, LS = `src\VisualStudio\LanguageService\`.

- **Rule match in the compiler.** `PPRule.Matches(tokens, out PPMatchRange[] matchInfo)` (PP `XSharpPPRule.cs:1590`) and
  `PPRuleDictionary.FindMatchingRule` (PP `XSharpPPHelpers.cs:150-176`) are compiled in XCA. `Matches` builds the list
  `matchedWithToken` (the source tokens that matched rule tokens) in XCA too, but only the `#if VSPARSER` block
  (`XSharpPPRule.cs:1668-1680`) uses it: per non-operator token it sets `Type = UDC_KEYWORD`, `UDCLocation` (the rule's
  first token), `UDCType` (`PPUDCType`, 1-7: Define, Command, Translate, XCommand, XTranslate, YCommand, YTranslate) and
  `Original`. `UDCLocation` / `UDCType` exist only in the VSParser build of `XSharpToken` (CA `Parser\XSharpToken.cs:213-216`).
  The compiler's `doReplace` keeps no match result (`XSharpPreprocessor.cs:3321-3340`).
- **Ide-mode preprocessor.** `XsTokenAdapter.MarkInactiveTokens` runs `XSharpPreprocessor` with
  `conditionalsOnly: true`: it handles `#define` / `#undef`, `#if…#endif` and `#include` (also the embedded standard header,
  `loadResources()`), with the light include cache, but `doUDCDirective` returns early (no rules), `ProcessLine` returns
  lines unchanged, no output tokens.
- **Word list.** `XsCommandWords` (CA `XSharpSyntax\InternalSyntax\XsCommandWords.cs`) collects the first match word per rule
  from the included header texts (`ForHeader`, cached by file and timestamp) and from the file's own rule directives;
  attached as `XsSyntaxTree.CommandWords`. `IdeTokenView.IsUdcWord` marks a line's first word (and translate words
  anywhere) as `UDC_KEYWORD`; `IdeTokenView.LexLine` and the whole-file view use it; `BlockBuilder` too.
- **The B6 bridge.** `TreeTokenSource.UdcWordsOf` keeps a piece `UDC_KEYWORD` only where `XDocument.LexLineAlone` has a
  default-channel `UDC_KEYWORD` of the same span (`udcLexer` constructor parameter, wired in
  `XSharpClassifier.InstallTreeSource`, counted by `CountedUdcLexer`).
- **Readers of the rule data.** `XSharpLookup.UdcSymbol` (LS `Lookup\XSharpLookup.cs` ~652-715) needs `UDCLocation`
  (`SourceName`, line, column) and `UDCType`; quick info (`XSharpQuickInfo.cs:107-113`) needs a line-first
  `UDC_KEYWORD`. `SyntheticTokens.Create` sets neither field.

## 3. Architecture

### 3.1 The rule set

A **rule set** is the preprocessor state after the header: the `#command` / `#translate` / pseudo-function `#define` rules
and the `#define` symbols of the standard header (per dialect and options), the included files, and the file's own rule
directives, in source order. It is built by the XCA preprocessor in a new **rules-only mode**: directives are processed as
the compiler does (rules built, `#if` branches honored), no line is expanded, nothing is written.

- Built once per key and cached, shared across documents and threads (immutable after build). Key: dialect and the
  options that change the header, the included files with their timestamps (as `XsCommandWords.ForHeader`), and a hash
  of **all** directive lines of the file in source order (`#command` / `#translate` / `#define` / `#undef` / `#if…` /
  `#include` …), not of their positions. Files without directives share the header's rule set.
- **Positional state by ordinal.** Rules and `#define` symbols defined or undefined in the file apply only after their
  directive, as in the compiler. The rule set records its state per **directive ordinal** (the n-th directive line), not
  per line number, so edits above a directive do not invalidate it. A match for line L uses the state after the last
  directive line before L (the caller maps L to that ordinal from the current tree).
- **A separate pass, off the UI thread** (my call): the rules-only build lexes and preprocesses the header and the file's
  directive lines itself; the parse's `ConditionalsOnly` run is not changed. Building the rules inside the parse's
  preprocessor run is a permitted later optimization only if the first measurement shows the separate pass is too
  expensive and Gate 0 still holds.

### 3.2 The match

`UdcMatcher.Match(ruleSet, statementTokens)` runs the compiler's pipeline for one statement, as `ProcessLine` would
(translate rules, then command rules, repeated as the compiler repeats them), but it does not keep the expansion. It
returns, per source token that a rule matched (the `matchedWithToken` tokens that are not operators, the same selection as
the VSParser block):

- span (start, length) in the statement's source text;
- the original kind (the token kind before marking);
- the rule's location (file name, line, column of the rule's first token) and `PPUDCType`.

**Input tokens** (my call): the matcher lexes the statement text with the compiler's `XSharpLexer` (the lexer the new
parse and the B6 line lex already use), with the file's lexer options and dialect, and runs `ReclassifyTokens` as
`doNormalLine` does. It does not keep the parse's ANTLR tokens per version (memory) and does not map green kinds back
(parity risk). Defines are substituted before the rule match, as `doNormalLine` does, from the rule set's state (§3.1).

**Marking semantics = the VSParser build's** (my call): tokens produced by an expansion are never reported. A source token
that survives an expansion (result markers pass the token object through) and is matched again in a later round
(the next translate/command iteration or the recursive `ProcessLine` after `splitCommands`) is reported once, with the
**last** matching rule's location and type, and the mark stays even when `usedRules.HasRecursion` later drops the
result. This is exactly what the VSParser block produces today, so parity is defined by it.

**Note (2026-11-08, implementation).** The "last matching rule" sentence is inaccurate for source tokens: at top level
`PPRule.Replace` copies the pass-through tokens, so a later round marks the copy and the source token keeps the **first**
rule and its own original kind (confirmed by a VSParser oracle run). The binding part, parity with the VSParser block,
holds; the matcher follows it (report `2026-11-07-parser-phase1-udc-rule-match-report.md` §8.1). The same applies to §7
call 4.

The XCA change: `PPRule.Matches` hands
`matchedWithToken` to its caller (an out parameter or a result object), and the VSParser block marks tokens from that same
list, so the VSParser build behaves exactly as today. The compiler (no VSParser) ignores the result; its output, its
diagnostics and its `.ppo` files must not change.

**Statement, not line.** A rule matches a statement, which can span lines through `;` continuations. Each consumer passes
the whole statement the old path saw:

- the one-line lex: the line alone, as `LexLineAlone` does today;
- colors and the token source: the statement around the line (the continuation lines, from the line states), as the old
  whole-file lex did.

**One rule set for every consumer** (my call). Today's `LexLineAlone` lexes the line in isolation: it sees the standard
header (and an `#include` on that same line) but never the file's included headers or its own `#command` lines. The
matcher always uses the full rule set at line L (§3.1). So with the option on, the formatter, completion and parameter
info now also know the file's own and included commands, and agree with the colors and Goto. With the option off nothing
changes (U5). Parity is therefore measured against the old **whole-file** lex at that line (§5.1), not against
`LexLineAlone`.

**Lines the matcher does not see** (my call): callers skip statements inside `TEXT…ENDTEXT` blocks and inactive `#if`
branches, using the line states of the new tree (increment B's "context wins"); the rule set carries no conditional state
per line.

### 3.3 Consumers on the new path

1. **One-line lex** (`TreeTokenSource.LexText` / `LexLine`, `IdeTokenView.LexLine`): the UDC marking comes from the
   matcher. The `udcLexer` parameter, `UdcWordsOf`, `CountedUdcLexer` and the `udclex=` field go away (OI-182). After a
   `SwitchToLexer` the line lexes are VSParser lexes and are counted as `oldlex` (OI-182, second part).
2. **Goto Definition and quick info.** `SyntheticTokens.Create` and the seam's line `IToken` list set `UDCLocation` (a token
   carrying file name, line and column of the rule) and `UDCType` from the match, so `XSharpLookup.UdcSymbol` works
   unchanged. B5 is lifted.
3. **Colors** (`IdeTokenView` on the color path): a word is `UDC_KEYWORD` where the matcher says so. The matcher runs per
   statement on demand, like the colors themselves (increment A), with a per-version cache, never as a whole-file pass
   inside the parse. *Note (2026-11-08, ruling T10-R1):* a per-version cache made the colors 13 times slower in VS; the
   matches are cached per rule set across versions, with the per-view cache on top (report §6.2, §8.1).

**Not switched in this increment** (my call): `BlockBuilder` and the parser's `UdcStatement` decision (which also
suppresses diagnostics) run whole-file inside the parse/adapter and stay on the word list (U3). Where the colors (matcher)
and the tree (word list) disagree on a line, the colorseam run reports it as a named class and it becomes an open item;
the visible effect is limited to the outline/block structure of such lines.

### 3.4 What stays

- The parse, `ConditionalsOnly` and the include cache are unchanged (U3). `XsSyntaxTree.CommandWords` stays for the
  fallback (§3.5) until a later cleanup removes it.
- Option off: no change (U5).
- The colors' classification of a UDC keyword (which color) is unchanged; only which words are marked changes.

### 3.5 Failure and fallback

The header rule set is shared across documents, so after the first document of a dialect only the file's own directives
are built. Until a document's rule set exists (my calls):

- **Colors** use the word list and count it (`udcfallback=` on the new-parser log line); when the rule set arrives the
  classifier raises `ClassificationChanged` for the affected lines.
- **The one-line lex** (formatter, completion, parameter info) does not fall back to the word list (that would bring back
  the over-marking increment B fixed): it builds the missing rule set synchronously, timed and counted (`udcbuild=`).
- If building or matching throws, the statement falls back to the word list, counted as `udcfallback`. The old lexer is
  never called.

VS targets: `udcfallback` 0 once a document's rule set exists (the window before it is reported separately), `udcbuild`
on the UI thread at most once per header key.

## 4. Approaches considered

| | Approach | Trade-off | Decision |
|---|---|---|---|
| A | Reuse the compiler's rule match through a rules-only preprocessor entry and a match result from `PPRule.Matches` | Exact old semantics (markers, optional clauses, 4-letter abbreviations, dialects) for free; touches shared compiler code, which must stay behavior-neutral | **Chosen (U2)** |
| B | A separate matcher in `XSharp.Syntax` on green tokens that reads the rule text itself | Lexer-independent now and no compiler change; re-implements the most error-prone part of the preprocessor, a second code path to keep in sync | Rejected: high parity risk, and the work it saves moves with the preprocessor under OI-145 anyway |
| C | Full preprocessor (rule match) inside the Ide-mode parse | One pass gives everything; reopens W0a (94.1 ms p95, full parse 18 s) and ties the editor to the ANTLR preprocessor more | Rejected (U3) |

## 5. Verification

### 5.1 Parity

- **Matcher vs old whole-file lex:** per statement of the repo corpus, both external bases and the fixtures, the
  matcher's UDC spans, original kinds and rule data equal the VSParser whole-file lex's `UDC_KEYWORD` tokens (with
  `UDCLocation` / `UDCType`) at that statement. Target: 0 differences without a named cause.
- **One-line lex vs `LexLineAlone`:** reported, not a target; the differences must all be explained by the file's own or
  included rules (§3.2).
- **Colors:** the colorseam comparison against the old whole-file lex. Target: the `udc-wordlist` cause class goes to 0
  (828 in-scope repo differences today); any rest is a named cause class with a ruling.
- **Goto / quick info:** fixture tests per `PPUDCType` that the lookup on a new-path token returns the same symbol (kind,
  file, position) as on the old path.
- **Compiler unchanged:** compiler tests (`RunCompilertests.cmd`) green; for the repo corpus the compiler's preprocessor
  output (`.ppo`) is byte-identical before and after.

### 5.2 Performance

- Gate 0 unchanged (the parse is not touched): `XSharp.Syntax.Diff --gate` PASS, `baseline.tsv` unchanged.
- Rule set build: measured per dialect header and with large includes; must run off the UI thread; reported, with a
  target fixed in the plan from a first measurement.
- Match per statement: p95 well under 1 ms on the corpus; colors p95 in the VS replay not worse than increment B (Release
  1.45 / 2.28 ms without the region self-check versions), Gate 1 step total not worse than 11.36 / 26.09 ms within run
  spread. Release deploy for all timing (increment B lesson).

### 5.3 VS

Option on: `udclex` gone, `oldlex` 0 for every command (Find All References excepted, OI-181), `udcfallback` 0 after the
first install; Goto Definition and quick info on UDC keywords (Core, VO, FoxPro, XPP) show the defining rule. Option off:
as before. Manual check by the user.

## 6. Non-goals

- The native lexer (OI-145) and moving the preprocessor off the ANTLR token types.
- Expanding UDCs in the editor (e.g. showing the expansion); only marking and location.
- Find All References whole-file reads (OI-181).
- Removing `XsCommandWords` entirely (later cleanup once the fallback count stays 0).
- `BlockBuilder` and the parser's `UdcStatement` decision on the matcher (§3.3; new open item).

## 7. Calls made after the builder check (2026-11-07)

Marked "my call" in the text; the user checks them while reading:

1. One rule set (full, at line L) for every consumer; parity against the old whole-file lex (§3.2, §5.1).
2. `BlockBuilder` and the parser's `UdcStatement` stay on the word list; disagreements are counted (§3.3).
3. The matcher re-lexes each statement with the compiler's `XSharpLexer` (§3.2).
4. Marking semantics exactly as the VSParser build, last rule wins (§3.2).
5. The rules-only build is a separate pass off the UI thread; inside the parse only as a measured later optimization (§3.1).
6. Cache key over all directive lines; positional state by directive ordinal (§3.1).
7. Colors fall back to the word list and refresh; the one-line lex builds the rule set synchronously instead (§3.5).
8. TEXT blocks and inactive `#if` branches are skipped by the callers from the tree's line states (§3.2).

## 8. Left to the builder

- The exact shape of the rules-only entry (a constructor flag or a separate builder class) and of the match result.
- Where the rule-set cache lives (XCA `XSharp.Syntax` vs `XSharp.Syntax.Ide`) and its eviction.
- The per-version cache of statement matches for the colors.
- How the rule location token is represented on the LanguageService side (it must satisfy `XSharpLookup.UdcSymbol`).
