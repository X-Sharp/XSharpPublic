# Extending the syntax of the Roslyn-style X# parser

How to teach the new parser (`XSharp.Syntax`, `XsLanguageParser`) a new construct: a statement, an expression form, an
entity, a clause or a dialect form. The parser serves the IDE (code model, colorization, incremental reparse) and the compiler
(default; `/parser:antlr` selects the ANTLR parser, `XSharp.g4`). The worked example throughout is the FoxPro main program. A second, lexer-centred example (a new token type, nothing
changes in the tree) is `EXTENDING-example-raw-strings.md`.

## 0. The rule that decides everything: ANTLR is the reference

The language is defined by the compiler grammar `src/Compiler/src/Compiler/XSharpCodeAnalysis/Parser/XSharp.g4` (and the
lexer `XSharpLexer`). The new parser must accept what the compiler accepts, build the same shape, and report an error
where the compiler reports one. So:

- A **new language feature** goes into the compiler first (grammar, lexer, tree transformation); the new parser follows.
- A **gap** (the compiler already has it, the new parser not) starts from the grammar rule: read it, and cite it in the
  parse method (the existing code writes the rule and its line, e.g. `// 603 whileStmt`).
- "Same shape" is checked mechanically by the diff tool and its oracle (step 8), not by eye.

## 1. Tokens and keywords

Token kinds **are** the ANTLR token types: `XsSyntaxKind` values 1..364 equal the `XSharpLexer` constants
(`Generated\XSharp.tokens`), checked by a unit test; trivia kinds start at 900, node kinds at 1000. They stay that way.
What the new parser replaced is the lexer *engine*, not the kinds: `XsNativeLexer` is a port of
`XSharpLexer.NextToken` that writes (type, channel, start, stop) into arrays instead of creating ANTLR token objects, and
it assigns the same type numbers. So there are three places to keep in step: the ANTLR lexer (the compiler), the token
part of `XsSyntaxKind.cs`, and the native lexer.

- **A new keyword**: add it to the compiler's lexer (grammar + keyword tables, `XSharpLexer.KwIds`), regenerate the ANTLR
  output, then add the same name and value to the token part of `XsSyntaxKind.cs`. The native lexer
  (`InternalSyntax/NativeLexer/XsNativeKeywords.cs`) copies `KwIds`/`SymPPIds` per dialect at run time, so a plain
  keyword needs nothing there. Keep `FIRST_KEYWORD`/`LAST_KEYWORD` (`XsParserConventions.IsKeyword`) right.
- **A new kind of text the lexer must recognize** (an operator, a literal or comment form, a dialect-specific lexing
  rule) — a new token type: add the rule and its type to the ANTLR lexer, the same number to `XsSyntaxKind.cs`, and the
  same recognition to `XsNativeLexer.cs` (a second implementation of `XSharpLexer`'s logic: it can drift). Then run
  the parity checks (`LexParityTests`, `XSharpSyntax.Bench --token-parity` / `--lex-parity` over the corpora): zero
  differences is the bar.
- **A new form of a token that exists** (the FoxPro datetime literal `{^2019-01-04 10:11}` is still a `DATETIME_CONST`): change
  the sub-lexer in `XSharpLexerCode.cs` and its port in `XsNativeLexer.cs`, with the same order of the conditions. The parser, the
  bridge and the transformation need nothing. `NativeLexerTests` compares both lexers on short texts in every dialect
  (`AssertSameAsAntlr`): add the new forms and malformed ones, where the end of the token is easy to get wrong.
- Most X# keywords are also valid identifiers. Do not add a keyword to the "never an identifier" set unless the compiler
  rejects it as a name; follow `IsIdentifierLike` and the soft-keyword handling in `XsLanguageParser.cs`. A keyword that the
  grammar lists in `keywordsoft` goes into two more lists, or its use as a name stops compiling: `s_softKeywords` in
  `XsLanguageParser.cs` and `s_keywordSoft` in `Bridge/ContextBridge.Types.cs`.

## 2. The node: `Syntax.xml` and `XsSyntaxKind.cs`

Nodes are declared in `Syntax.xml` (Roslyn's format) and generated into `Generated/XsSyntax.Generated.cs` (green and red
classes, `XsSyntaxFactory`). Example:

```xml
<Node Name="FoxMainProgramSyntax" Base="MemberDeclarationSyntax">
  <TypeComment><summary>The FoxPro main program (XSharp.g4 foxsource ...)</summary></TypeComment>
  <Kind Name="FoxMainProgram"/>
  <Field Name="Body" Type="StatementBlockSyntax"/>
</Node>
```

1. Pick the base: `MemberDeclarationSyntax` (entities), `StatementSyntax`, `ExpressionSyntax`, or a plain `XsSyntaxNode`
   for parts (clauses, lists). Reuse an existing node when the construct is a variant of one (an extra optional token
   field is cheaper than a new node everywhere downstream).
2. Fields keep **every** token, including keywords and the end-of-statement token (`Eos`): the tree is full fidelity,
   `Root.ToFullString()` must give the source back byte for byte. No field may have the name of a member of `GreenNode` or
   `SyntaxNode` (`Width`, `Kind`, `Parent`): it would hide it (CS0108, CS0114). Optional parts are `Optional="true"`. Token fields have
   no `<Kind>` restriction (X# spells many constructs several ways; the parser decides).
3. Add the node kind by hand to `XsSyntaxKind.cs` after `FirstNodeKind = 1000` (the generator does not create kinds; the
   build fails when one is missing). Never renumber existing kinds.
4. Regenerate (see `src/Compiler/src/Tools/XsSyntaxGenerator/FORK-NOTES.md`):

   ```
   dotnet run --project src/Compiler/src/Tools/XsSyntaxGenerator "-p:SolutionDir=<repo>\src\\" -p:Platform=AnyCPU -- src/Compiler/src/Compiler/XSharpCodeAnalysis/XSharpSyntax/Syntax.xml src/Compiler/src/Compiler/XSharpCodeAnalysis/XSharpSyntax/Generated
   ```

   The output is deterministic; commit the regenerated file with the change.

## 3. The parse method

`InternalSyntax/XsLanguageParser*.cs` is one partial class split by area:

| File | Holds |
|---|---|
| `XsLanguageParser.cs` | entry, token cursor (`CurrentKind`, `PeekKind`, `EatToken`), options, dialect and identifier helpers, nesting budget |
| `.Declarations.cs` | compilation unit, entities, types, members, signatures, dialect class forms (XPP, FoxPro) |
| `.Statements.cs` | statements (`ParseStatementCore` dispatches on the first token), blocks |
| `.Expressions.cs` | expressions, precedence, casts, initializers, lambdas, queries |
| `.Recovery.cs` | member boundaries, skipped entities/tokens, type-end scans |
| `.Accessors.cs` | accessor and property bodies |

Guidelines that the existing code follows:

- **Dispatch** where the construct starts: a `case` in `ParseStatementCore` for a statement keyword, the member dispatch in
  `ParseMemberCore` / `ParseCompilationUnit` for an entity, the right precedence level for an expression. Use look-ahead
  (`PeekKind(n)`, `IsAt...` predicates) to tell look-alikes apart, as ANTLR's alternatives do; never consume speculatively
  without the existing reset helpers.
- **Dialects**: gate dialect forms on `_options.Dialect` (e.g. `XSharpDialect.FoxPro`) exactly where the grammar has a
  dialect predicate. Outside its dialect the text must keep today's behaviour (usually an error / skipped entity) — the
  FoxPro main program stays a `SkippedEntitySyntax` with XS9002 in Core, and a test pins that.
- **Both modes**: `XsParseMode.Ide` (editor text, UDC lines still present) and `XsParseMode.Compiler` (preprocessed).
  Parse tests run both.
- **Nesting**: anything that can nest (blocks, expressions, types) goes through the nesting budget (`EnterLevel`,
  `MaxNestingDepth`, `NestingTooDeepException`). A construct takes the more levels the more stack the steps behind the parser
  need for it (the constants below `MaxNestingDepth`). Do not write a recursive helper that bypasses it; deep
  input must give a diagnostic, never a stack overflow (see the `DepthLimit_*` tests).
- **Tokens and errors**: consume with the helpers of `XsLanguageParser.cs` — `EatToken()`, `EatToken(kind)` (a missing
  token when the kind does not match), `EatIdentifier()`, `EatEos()` (the end of statement, with the rest of the line as
  skipped-tokens trivia) — or `XsGreenToken.Missing(kind)`; unexpected tokens become skipped-token trivia; diagnostics from `XsParseDiagnostics.cs` with the compiler's codes. A broken construct must not swallow the
  next member: check `IsAtMemberBoundary` and the recovery scans in `.Recovery.cs` when the construct can contain lines
  that look like member starts.
- **Skim mode** (`SkipBodies`, walker): if the construct lives inside a body, check that skimming still finds the body's
  end and the local functions (`ParserSkimTests`).

## 4. Incremental reparse (only for members, containers and anything that changes member boundaries)

`InternalSyntax/XsIncrementalParser.cs` re-parses only the edited member (and rebuilds the containers around it:
namespaces, types, enums). A new **statement or expression** needs nothing here. A new **entity**, a new **container**,
or a construct whose extent depends on the text after it (like the FoxPro main program, which reaches to the first
entity) needs a rule: either the edited region is reusable as a member (container rules), or the edit forces a full
parse with an outcome (`XsReparseOutcome`, e.g. `FoxMainProgram`). Test with `IncrementalTests`: every edit must give
the same tree as a full parse of the edited text (`..._EqualsFull`).

## 5. IDE adapter: entities, blocks, locals (`XSharpSyntax.Ide`)

The code model consumes `IdeEntity`/blocks/locals built from the tree:

- `EntityBuilder.cs` — entities (types, members, functions, defines, ...); a new entity kind gets an `Add...` method and a
  case in `VisitMember`. Fill the same fields as the old `XsParser` (`XSharpCodeModelXs\Parser\XsParser.prg`) would:
  kind, name, type name, modifiers, `SourceCode`, ranges, XML comments.
- `BlockBuilder.cs` — blocks for outlining / keyword matching (IF/ENDIF, loops, ...): a new block statement needs its
  block here.
- `LocalBuilder.cs` — locals and parameters for completion; a construct that declares variables or a new body owner needs
  a case.
- Document the field mapping in `XSharpSyntax.Ide/ide-schema.md` (one line per entity kind).

## 6. Colorization

Token colors come from `src/VisualStudio/LanguageService/Colorizer/ColorCore.cs` (`Classify`) over the token kinds; a new
keyword gets the keyword color through `XSharpLexer.IsKeyword` (so step 1 is enough). Only special tokens (literal forms, text blocks, directive words) need
a case there. Check with the color seam (`XSharpSyntax.Color/ColorSeam.cs`, `XsParserBaseline colorseam`).

## 7. Tests (`XSharpSyntax.Tests`)

- A parser test class per area (`Parser<Area>Tests.cs`): every test parses in both modes, asserts the round trip
  (`Assert.Equal(source, tree.Root.ToFullString())`), the node shape, and the diagnostics (none for valid code, the
  compiler's code for invalid code). Include the negative dialect test and a nesting/recovery case.
- `IncrementalTests` (step 4), `IdeAdapterTests` (step 5), `ParserSkimTests` when bodies are involved.
- Fixture corpus for dialect files (`FoxFixtures/`, project + `baseline.tsv`, `FoxFixtureTests`).
- Build and run:

  ```
  dotnet build src/Compiler/src/Compiler/XSharpSyntax.Tests/XSharpSyntax.Tests.csproj -c Debug -p:Platform=AnyCPU "-p:SolutionDir=<repo>\src\\"
  dotnet vstest Artifacts/bin/XSharpSyntax.Tests/Debug/net9.0/XSharp.Syntax.Tests.dll
  ```

  (Strong-name signing needs `sn.exe` on the PATH, e.g. the NETFX 4.8 Tools folder of the Windows SDK.)

## 8. The diff tool and the oracle (the acceptance gate)

`XSharpSyntax.Diff` (see its `README.md`) compares, per file of a corpus, what the old IDE parser (`XsParser`) and the
new parser produce (entities, blocks, locals), and the oracle compares the new parser's verdict with ANTLR's.

1. Run it on the repository corpus, the fixture corpora (`--corpus-root .../FoxFixtures`) and, if available, the external
   code bases (`--corpus-root <folder>`), with `--baseline`, `--allowlist`, `--scope` as the README describes.
2. Every new difference is either a bug (fix the parser or the adapter) or a known, explained difference of the old
   parser. Explained differences get a cause rule in `CauseAttributor.cs` (`Q<n>`, with `OldFacts.cs` helpers and a
   `CauseAttributorTests` case), never a blanket allowlist entry.
3. An oracle disagreement (ANTLR accepts, the new parser errors, or the reverse) is a bug unless listed with a reason in
   `oracle-allowlist.json`; fixing a gap usually removes an entry there.
4. Update `baseline.tsv` only through the tool (`--update-baseline`, `--accept <glob>`) and commit it with the change; the
   adapter-output hashes of the IDE fixtures are re-recorded with `XS_WRITE_ADAPTER_HASHES=1`.

### 8.1 Gate 2: the tree shape against ANTLR

The oracle compares verdicts only. Gate 2 compares the **shape**: the Compiler-mode tree of the new parser, bridged into ANTLR's
context objects (`XSharpCodeAnalysis/XSharpSyntax/Bridge/ContextBridge*.cs`), must equal ANTLR's parse tree unit by unit (context class,
children, tokens, Start/Stop, labeled fields).

```
XSharp.Syntax.Bench.exe --bridge-trees corpus   --out <dir> --gate
XSharp.Syntax.Bench.exe --bridge-trees fixtures --out <dir> --gate
XSharp.Syntax.Bench.exe --bridge-trees <folder> --out <dir> --gate --baseline <outside the repo>\bridge-baseline.tsv
```

1. A new node kind or a new form needs its builder in the bridge (the gate fails with "not bridged" until it has one): the
   context ANTLR builds for it, from XSharp.g4, with its labeled fields.
2. A "different" unit means the new parser groups the tokens differently from ANTLR: fix the parser (the bridge never consults
   ANTLR). A reading kept on purpose gets an entry with its reason in `XSharpSyntax.Bench/Bridge/bridge-allowlist.json`.
3. The baselines (`bridge-baseline-corpus.tsv`, `bridge-baseline-fixtures.tsv`) list the files that are not compared (a syntax
   error, a preprocessor failure); update them only with `--update-baseline` and commit them with the change.

### 8.2 The compiler: from the bridged context to the C# tree

The tree transformation still walks ANTLR's context classes, but reads a bridged construct from the new tree. The FoxPro
`CAST(expr AS type)` (`foxCastExpression`, `FoxCastExpressionSyntax`) shows all the places:

Before that, the parser has to tell the cast from a call of a function `Cast()`. ANTLR tries the alternatives; the new parser looks
ahead once (`IsFoxCastAt`): an `AS` directly between the parentheses makes it a cast. To find such a rule, look for everything else in
the grammar that can put the same token there, and exclude it: the type of a query source (`Cast(FROM i AS INT IN x SELECT i)`), of an
`OUT` argument (`Cast(OUT y AS INT)`, `Cast(OUT m.y AS INT)`) and of a codeblock parameter (inside its braces). Do not end the
search at a token that an operand can contain (the comma of `Dictionary<INT, STRING>{}`). Each of these is a row of `FoxCast_BridgedTreeEqualsAntlr`.

1. **Bridge** (`ContextBridge.Expressions.cs`, `case FoxCastExpressionSyntax`): build the context with `Origin(...)`, which gives
   it a side object (`XsNode`) with the link to the node, and its children with `ChildExpr` (or `Child(...)`), so that they are
   found by node. Match the tokens in source order. Without `Origin` the facts test (`CorpusFactsTests`) fails.
2. **Lowering** (`XSharpTreeTransformation*.cs`): `ExitFoxCastExpression` calls `LowerFoxCast(context.XsNode)` when
   `context.XsOrigin` is set. It reads the parts from the node (`o.Red<...>()`), the results of the children with `o.Node(child)`
   (`o.NodeOpt` for an optional one), tokens with `o.Token(...)`, and puts the result with `n.Put(...)`. The rest is the code of the
   ANTLR route. `LoweringGuardTests` fails when a `Lower...` method reads a context: read the part from the node instead. Do not add
   the method to the lists of that test or raise a count there; they hold what is left of the move to the new tree and only shrink.
3. **Errors after the parse** (`XSharpParseErrorAnalysis.cs`): a check of the construct there (the unknown type name of CAST) reads
   the node in the same way.
4. **Tests**: `CompilerBridgeTests` compares the bridged tree with ANTLR's, also for the forms that must stay a name or a call;
   `XsNodeTests` compares the transformed trees. Then compile a small program with `/parser:antlr` and without, and compare the
   output.

## 9. Checklist

- [ ] Grammar rule read (or compiler changed first); rule cited in the parse method.
- [ ] Token kinds / keyword tables match `XSharpLexer`; native lexer parity 0 if lexing changed.
- [ ] `Syntax.xml` node + `XsSyntaxKind` kind; generator re-run; round trip holds.
- [ ] Parse method: dispatch, dialect gate, both modes, nesting budget, recovery, skim.
- [ ] Incremental rule if member boundaries are affected; `_EqualsFull` tests.
- [ ] `EntityBuilder` / `BlockBuilder` / `LocalBuilder` + `ide-schema.md`.
- [ ] Colors only for special tokens.
- [ ] Tests green; diff tool gates (repo, fixtures, external) PASS; cause rule or oracle-allowlist change explained.
- [ ] Gate 2 (`--bridge-trees ... --gate`, §8.1) PASS on repo, fixtures and external; a new form bridged, a kept reading allowlisted with its reason.
- [ ] Lowering reads the node (§8.2); same C# tree and same errors as with `/parser:antlr`.
