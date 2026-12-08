# Phase 1, IDE Integration: Last Old-Lexer Reads and the UDC Decision in the Parser (OI-181, OI-191)

| | |
|---|---|
| **Status** | Approved by the user 2026-11-09 (including L4 and the calls in §7) |
| **Parent** | `specs/2026-11-07-parser-phase1-udc-rule-match-design.md` (verified UDC marking, U3) |
| **Open items** | Takes OI-181 and OI-191; removes `XsCommandWords` (OI-031 rest) |
| **Branch** | `feature/parser-phase1-diff`, local commits only |

## 1. Intent

The user's goal stays: **the old lexer (XSharp.VSParser) must be able to go away from the editor completely; until then
the option stays switchable both ways.** After the verified UDC marking two things still keep the old lexer, or its
replacement word list, alive on the new path:

- **Find All References and a few snippet lexes (OI-181).** The search lexes every candidate file (open or not) and every
  interpolation hole with `VsParser.Lex`, uncounted; the command reads the caret document's whole-file `XDocument.Tokens`
  (one lazy whole-file old lex per version); parameter info lexes the signature text with `XDocument.GetTokens`, uncounted.
- **The parser's UDC decision (OI-191).** The parser and `BlockBuilder` decide UDC statements from the word list
  `XsCommandWords`, while the colors, line tokens and the line lex use the real rule match. Repo colorseam class
  `udc-tree-matcher`: 1,534 matcher-only lines (mostly `Assert…(…)` lines matched by the header's `ASSERT` command), 2
  tree-only lines (invalid code).

The user also asked that the result fit a later replacement by a Roslyn-style parser: one source of truth for what a
statement is, at the place where such a parser would decide it.

### 1.1 Decisions

| ID | Topic | Decision |
|---|---|---|
| L1 | Scope (user, 2026-11-09) | OI-181 and OI-191 together. |
| L2 | UDC semantics (user, 2026-11-09) | **Like the compiler**: a statement whose first token a `#command` / `#xcommand` / `#ycommand` rule matches is a UDC statement in the tree, also when it would parse as a valid expression statement (`Assert(x > 0)`). |
| L5 | Which matches claim a line (user, 2026-11-09, after the builder check) | **Only lines whose first token is an identifier**, not a keyword of the language. Rules that only restate native syntax (`NEXT <*any*> => NEXT`, `END <kw> <*any*>`, `ENDCLASS`, XPP / Harbour `ENDFOR`, `ENDSEQUENCE`, FoxPro `ENDDEFINE`, `ENDSCAN`, `ENDWITH`) do not turn the line into a UDC statement; the parser keeps parsing them natively, so blocks keep their ends. FoxPro `SCAN … ENDSCAN` keeps today's handling. |
| L3 | Where the decision is made (user, 2026-11-09, approach A) | **In the parser**, from the rule set, not in a pass after the parse. |
| L4 | Find All References (my recommendation, accepted with L3; confirm on review) | A **bridge**: on the new path a whole-file `IList<IToken>` comes from the new lexer, so the search helpers stay unchanged. Moving the helpers to `XsToken` belongs to OI-180. |

## 2. Current state (2026-11-09, head `78803366ef`)

**Parser.** `XsLanguageParser` (Ide mode) takes `XsCommandWords` from `XsTokenAdapter.LexFile` (header words per dialect,
included files, the file's own directive lines). A valid statement is never made a UDC statement: only a one-line
statement that fails to parse on a line whose first word is a command word (or that holds a translate word) is rewound
and re-read as an opaque `UdcStatementSyntax` (`Statements.cs` ~170-226, ~1060; members `Declarations.cs` ~76-106).
`known: false` marks the first token unexpected (XS9002, "unknown command"). `IsTextWord` starts a TEXT block, `END
<command word>` takes the rest of the line as `CommandTextTrivia`. Compiler mode never sees command words.
`UdcStatementSyntax` keeps the line's tokens (with trivia) plus the EOS; no consumer in Ide or LanguageService reads
expression nodes inside statements (checked: LocalBuilder, BlockBuilder, quick info, inlay hints, FAR all work on tokens).

**Rule set.** `XsUdcRuleSets` (CodeAnalysis) builds and caches the header layer (key: header file, dialect, options) and
the file layer (key: header key, path, directive texts). Measured (UDC report §5): header first build in the process
84.4 ms, warm p95 5.7-19.7 ms per dialect; file layer p95 1.12 ms, max 5.2 ms; one statement match p50 / p95 0.040 /
0.071 ms. `UdcDocumentRules` (Ide) never builds at parse time; the classifier builds in the background and swaps the
token source when done (pending window, word list meanwhile; `udcpending` 90 in the last replay).

**Find All References.** See the OI-181 entry. Token fields the helpers use: Type, Channel, Text, StartIndex, StopIndex,
Line, Column, TokenIndex (identity check `tokens[t.TokenIndex] == t`), and `CommonToken` mutation when hole tokens are
spliced into a string's place. Name and arguments at the caret need only the statement around the caret.

**Other readers.** `XSharpLookup` ~1057 falls back to `GetTokensInLineAndFollowing` when `location.Tokens` is null, which
cannot happen for an editor buffer (dead path). The new path's crash fallback to XsParser (`ParseWithXsParser`, OI-159)
reads `xDocument.Tokens` by design.

## 3. Architecture

### 3.1 The rule set in the Ide parse

In Ide mode `XsSyntaxTree` gets the document's rule set **before** the parser runs, with `XsUdcRuleSets.GetOrBuild`,
synchronously on the parse thread (the IDE parse already runs off the UI thread). The file's directive list comes from
the lexed tokens (the token adapter already walks the directive lines for the command words), not from `BlockBuilder`.

- The header layer is shared by every document of a dialect and options; its first build (about 85 ms) happens once per
  process and header, on the first parse that needs it. A file layer costs about 1 ms.
- Because the parse builds the set, `UdcDocumentRules.Of` finds it cached for the colors: the classifier's pending window
  normally disappears; it remains only as the path for a failed build.
- A failed build (header error, directive-count guard) is latched per key like `BuildFailure` and logged once. The tree
  then has **no** rule set: no statement becomes UDC by rule, the colors mark no UDC keywords, the parse diagnostics show
  the lines as code. No word-list fallback (L2: no second truth).

### 3.2 The decision

The parser gets a small Ide-only oracle (an interface in CodeAnalysis, built by the tree) next to its tokens:

- **Identifier first (L5):** a statement whose first token is a keyword is never asked; it parses natively as today.
- **Prefilter:** the set of first match words of the command-type rules, taken from the rule set itself (exact or
  four-character abbreviation and case per rule type, as the preprocessor applies them). Only a statement whose first
  token passes is asked; for nearly all statements the cost is one hash lookup.
- **Match:** the oracle builds the statement text (the line plus its `;` continuation lines) from the source, finds the
  directive ordinal of the line and runs the matcher through the same `UdcMatchCache` the colors use, so a statement is
  matched once per rule set. The statement is a UDC statement when a command-type rule (UDC type 2, 4, 6) marks its first
  token. A match by a translate rule alone does not change the statement's shape.
- **Parser:** at the start of a statement or member, if the oracle says UDC the parser reads the statement directly as a
  `UdcStatementSyntax` / `UdcMemberDeclaration` (known), without parsing it as code first. The error re-read path stays for
  lines the oracle did not claim, and its `known` flag (XS9002) comes from the oracle. TEXT blocks and `END <word>` use the
  rule set's words the same way.
- Slice parsers of the incremental parse get the oracle with the slice's absolute start, so positions map to the source.

### 3.3 Incremental parse

Reused nodes keep their decision while the rule set is the same object. The rule set changes only by a directive-line edit
(already a full reparse) or by a changed header or include file (the 2 s revalidation in `XsUdcRuleSets`). When the new
parse's rule set differs from the previous tree's, the parse is a full parse.

### 3.4 What goes

`XsCommandWords` is removed: the parser, `BlockBuilder`, `FragmentBuilder` cache validity, `IdeTokenView`'s word marking
of the plain view, the runner table in `XsIdeAdapter` and the ColorSeam counters move to the rule set (or lose the
word-list class). If a consumer cannot move without a design question, it stays and gets a new OI.

### 3.5 Find All References and snippet lexes (bridge)

One LanguageService helper lexes a text with the new path and returns a whole-file `IList<IToken>` with the old list's
contract: `XSharpToken` objects (mutable `CommonToken`), consecutive `TokenIndex`, the old lexer's channels for comments,
preprocessor lines, excluded code and XML doc, the EOS tokens, and UDC keywords as `UDC_KEYWORD` with their rule location
from the matcher. It builds on the new lexer's token view; whether it needs a full parse or a lex-only entry is left to
the builder (§7).

On the new path (option on):

- `ReferenceDocumentSource.Lex` (candidate files and interpolation holes) uses the bridge.
- `FindReferencesCommand` takes name, arguments and `ForCreation` from the caret location's token source (the statement
  around the caret, with continuation lines) instead of `location.Document.Tokens`.
- `SignatureHelpSource` lexes the signature text with the bridge.
- The `XSharpLookup` fallback reads the location's token source; the dead `GetTokensInLineAndFollowing` call goes.
- Bridge lexes are counted (new counter `bridgelex` in the existing seam counters), so a VS log shows that they replaced
  `oldlex` and the old `VsParser.Lex` calls.

With the option off nothing changes. After this the only old-lexer reads on the new path are the XsParser crash fallback
(OI-159) and `SwitchToLexer` after a tree-source exception, both counted.

## 4. Approaches considered

| | Approach | Trade-off |
|---|---|---|
| **A (chosen, L3)** | The parser decides UDC from the rule set (§3.2) | One truth, at the place where a Roslyn-style parser would decide; costs a rule-set build in the parse (once per header, about 1 ms per file layer) and an Ide-only oracle in the parser. |
| B | Parse as today, then `BlockBuilder` reads the matcher after the parse | Smaller and keeps the parse pure, but tree and outline disagree; the duplication would have to be removed again for a Roslyn-style parser. |
| C | Keep the word list in the parser, widen it | Cheap, but stays a second, inexact truth (the reason for OI-031). |

For Find All References: the bridge (chosen, L4) against moving the helpers to `XsToken` now (larger; part of OI-180,
when the ANTLR token type leaves the editor as a whole).

## 5. Verification

### 5.1 Parity

- Colorseam: class `udc-tree-matcher` 0 / 0 on the repo, the IDE fixtures, the FoxPro fixtures and both external bases,
  except tree-only lines in invalid code and matcher-only lines that start with a keyword (L5); both named and counted.
- Gate run (`XSharp.Syntax.Diff --gate`): U 0; entity, block and local changes only on the matcher-only lines, with a cause
  rule; `baseline.tsv` re-taken with that cause.
- Parser tests for: `Assert(x > 0)` with the header rule is UDC, without it an expression statement; `NEXT i`,
  `END CLASS Foo`, XPP `ENDFOR` stay native and close their blocks (L5); a translate-only line
  stays an expression; an abbreviated and a case-variant command word; a file-own `#command` above and below the line
  (ordinal); a continued statement; a member-level UDC; XS9002 only for unclaimed lines; a failed rule-set build.
- Bridge tokens against `VsParser.Lex` tokens on the repo corpus and both external bases for the fields the helpers use;
  every difference class named (UDC marking differences are expected and already explained by the colorseam).
- Find All References on the T10 test solution and on external base A: identical hit lists with the option on and off for a fixed
  list of symbols (method, property, class with `Foo{`, local, a name in an interpolated string, a late-bound name).
- Compiler mode untouched: compiler tests and `.ppo` comparison unchanged.

### 5.2 Performance

- Gate 0 (net48 incremental p95 with diagnostics under 10 ms) holds.
- Full parse cost on the repo corpus and concat-vo, before and after (the rule-set work in the parse is the new cost).
- VS Release replay (concat-vo, 5,000 edits): step total within run spread of 11.28 / 26.99 ms; `udcpending` drops to
  about 0; `oldlex` 0.
- Find All References wall time on base A for the fixed symbol list, option on against option off: on not slower than
  1.2 times off (my call; report the numbers either way).

### 5.3 VS

Scripted session with the option on: Find All References, parameter info, completion, format: `oldlex` 0, no `VsParser.Lex`
outside the crash fallback. A short manual check by the user of outline and colors on `Assert` lines and of Find All
References results, option on and off.

## 6. Non-goals

- Moving the search helpers, lookup and code model token lists to `XsToken` (OI-180).
- A native lexer (OI-145); removing the option or the old path.
- The matcher's own costs (OI-192, OI-193), beyond what the parse-time build changes as a side effect.
- The XsParser crash fallback (OI-159).

## 7. Calls made after the builder check (2026-11-09, mine; check on review)

- **C1 The colors use the parse's rule set.** The tree carries the rule set object it parsed with; `UdcDocumentRules.Of`
  takes it from the tree instead of rebuilding a key from `DirectiveStarts`, so parse and colors cannot disagree and no
  second build happens. A test pins that both lists of directives agree on the fixtures.
- **C2 A changed header waits for the next edit.** An open document that is not edited keeps its decisions until its next
  parse (same as the old path's behaviour for header edits). No notification from the rule-set cache.
- **C3 Never build on the UI thread.** A parse that runs on the UI thread (e.g. `CompletionXmlDoc` calls
  `classifier.Parse()` from a typing command) only takes a rule set that is already cached; otherwise the tree is marked
  *rules pending*, nothing is claimed, and a background build is started that ends in a full reparse. The header is also
  warmed in the background when the first X# document of a dialect opens.
- **C4 A failed build makes the parser lenient as today.** Without a rule set (failed or pending) no line is claimed and
  no XS9002 "unknown command" is raised, exactly as with today's null word list.

## 8. Left to the builder

- The oracle's shape (interface or delegate) and how the tree hands it to the full and slice parsers.
- Whether the bridge needs a full parse (`XsIdeDocument.Parse`) or a lex-only entry on the token adapter, decided by the
  base A timing.
- How the prefilter applies abbreviation and case rules (it must never reject a line the matcher would claim; the parity
  tests prove it).
- The cause rule names for the gate and the colorseam.
