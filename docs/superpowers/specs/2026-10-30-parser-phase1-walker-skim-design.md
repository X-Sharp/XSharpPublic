# Phase 1, IDE Integration: a Walker Parse without Member Bodies (OI-138)

| | |
|---|---|
| **Status** | Approved (user, 2026-10-30) |
| **Date** | 2026-10-30 |
| **Parent spec** | `2026-10-26-parser-phase1-ide-integration-design.md` (Gate 1 criterion 2 (b)); `2026-10-28-parser-phase1-incremental-adapter-design.md` (§3.1 stage A, D1) |
| **Basis** | OI-138 analysis of 2026-10-29 (stage times, Roslyn reference, tuning step `405152e8bb`), the body-share probe of 2026-10-30 (§2.2) |
| **Open items taken** | OI-138 (the parse part of the cold-walk gap) |
| **Open items kept apart** | OI-145 (native lexer), OI-140, OI-141 |
| **Branch** | local `feature/parser-phase1-diff` (head `ff9003725e`, not pushed) |
| **Kind** | One step, one implementation plan |

## 1. Goal

Make the code model's cold walk cheaper by not parsing what it does not read: the statements inside member bodies. The
walker parses every file of a solution once, with blocks, locals and (normally) the unsupported regions off, keeps the
entities and the comment tasks, and throws the tree away. In that mode the parser skims an entity body to its end and
keeps its tokens unparsed. Everything else (editor documents, incremental updates, blocks, locals, the compiler) parses
as today.

Success means:
- the walker's result (entities, comments, includes) is identical with and without skimming on every file of the repo
  corpus and of both external bases (§6.1);
- the green parser's share of the cold walk drops by at least 60% on both external bases (§6.2);
- nothing else changes: gate PASS with `baseline.tsv` unchanged, all tests green.

Criterion 2 (b) is not expected to pass by this step alone (§2.3); the step records the new gap.

### 1.1 Decisions (user, 2026-10-29/30)

- **D1** Order: the cheap tuning first (done, `405152e8bb`), then this step, the native lexer later as its own
  sub-project (OI-145).
- **D2** Approach A of the three proposed: a skim mode inside the parser. Not B (a second header scanner over the green
  tokens, which would duplicate the member grammar as `XsParser` does) and not C (bodies parsed on demand, which would
  reach into the green/red model and the incremental parser).
- **D3** The spec starts from a measurement of the body share (§2.2).

## 2. Current state

### 2.1 Where the cold walk spends its time (net48, one thread, base A, after `405152e8bb`)

| Part | Time |
|---|---|
| lexer (shared with the old path) | 2.3–2.4 s |
| preprocessor (conditionals only) | 0.3–0.4 s |
| token conversion | 0.7–0.9 s |
| green parser | 1.8–2.1 s |
| adapter | 1.9–2.0 s |
| old path in all (lex + `XsParser`) | 4.0–4.3 s |

The converter (`IdeModelConverter`) is not in the probe (VS sum 1.8 s for base A).

### 2.2 Body share (probe of 2026-10-30, net9, `nostddefs+` options)

Outermost `StatementBlockSyntax` nodes (entity and accessor bodies) of the current full parse:

| Corpus | Files | Tokens in bodies | Characters in bodies | Bodies | Bodies with a local function |
|---|---|---|---|---|---|
| external base A | 4,166 | 84.8% | 79.6% | 34,317 | 40 |
| external base B | 46,548 | 89.1% | 86.0% | 231,444 | 403 |
| repo runtime (`src/Runtime`, standard header) | 1,131 | 65.0% | 54.7% | 20,536 | 13 |

### 2.3 Expected effect (estimate, to be measured)

Skimming visits each body token once (to find the line starts) instead of parsing it. With 85–89% of the tokens in
bodies, the green parser should drop from 1.8–2.1 s to about 0.4–0.6 s on base A. The adapter also gets cheaper:
`EntityBuilder.AddLocalFunctions` walks every member with `DescendantNodes`, through the red tree of the whole body. The
lexer, the preprocessor and the conversion stay. Estimated cold walk on base A: from 7.0–7.4 s to 5.3–5.8 s, about 1.3
to 1.4 times the old path (now 1.6–1.9). Criterion 2 (b) still needs the lexer work of OI-145 or a decision on its
definition.

## 3. Architecture

### 3.1 Why a line scan finds the same body end

`ParseEntityBody` parses `ParseStatementBlock(_ => IsAtMemberBoundary(inBody: true, inTypeMember))`. Every nested block
(IF, DO CASE, a block lambda, ...) is parsed with its own terminator pushed on `_blockTerminators`, and
`IsAtBlockTerminator` asks every terminator on the stack, the entity body's included. So a member-boundary line ends
every open block, and the body ends at the first statement start where `IsAtMemberBoundary` holds. Statement starts are
the first token and every token after an EOS. A scan that checks `IsAtMemberBoundary` at those positions, without
parsing, therefore stops where the full parse stops. Two things need care:
- **Local functions.** Inside a `LOCAL FUNCTION` / `LOCAL PROCEDURE` body, `END FUNCTION` / `ENDFUNC` are no member
  boundary (`IsInLocalFunctionBody`). The scan does not model that, so a body that has a line starting a local function
  (`IsLocalFunctionStartAt`) is parsed in full (0.1–0.2% of the bodies, §2.2). Local functions are entities.
- **Statement starts that are not line starts.** Only an EOS ends a statement, and multi-line tokens (TEXT blocks,
  multi-line strings) are single tokens, so the token stream has no other statement start. The equality check of §6.1 is
  the proof on real code. A difference found there is fixed in the scan or documented as a known case before the step
  is done.

### 3.2 Option and plumbing

- New option `IdeParseOptions.SkipBodies` (bool, default false). It is valid only with `Blocks`, `Locals` and
  `Unsupported` all off; any other combination throws `ArgumentException` from `XsIdeDocument.Parse`, because those
  results read the bodies.
- `XsIdeDocument` passes it to an internal `XsSyntaxTree.ParseText(..., skipBodies)` overload; the parser gets it as a
  constructor argument and honours it only in `XsParseMode.Ide`. The tree records it (`XsSyntaxTree.SkipsBodies`).
- `XsIdeDocument.Update` on a skimming document parses the new text in full, again with skimming: no incremental reuse,
  no stage B fragments (the walker never updates its document; the rule only keeps the API safe).
- `SourceWalker.NewDocument` sets `SkipBodies` when `lBlocks` and `lIncludeLocals` are false and
  `XSettings.EnableParseLog` is off, which is exactly the walker's call (`ParseText(cSource, FALSE, FALSE)`). The
  classifier's `NewDocument(text, TRUE, FALSE)` is not affected.

### 3.3 The skimmed body in the tree

- New node `UnparsedStatementsSyntax : StatementSyntax` in `Syntax.xml`, kind `UnparsedStatements`, one field
  `Tokens` (`SyntaxList<SyntaxToken>`), modelled on `SkippedEntitySyntax` and `UdcStatementSyntax`.
- A skimmed entity body is a `StatementBlockSyntax` with one `UnparsedStatementsSyntax` that holds the body's green tokens
  as they are, with their trivia. An empty body stays an empty block.
- The tree stays lossless (`ToFullString()` equals the source). Comments and preprocessor lines inside bodies are trivia
  of the kept tokens, so `TreeScan` (green walk since `405152e8bb`) finds them as before.
- `XsParseDiagnostics` reports nothing inside a skimmed body. Nothing in the walker reads parse diagnostics.

### 3.4 What is skimmed

- Entity bodies (`ParseEntityBody`): function, procedure, method, access/assign, constructor, destructor, operator.
- Not in this step: accessor bodies (`ParseAccessorBody`, PROPERTY/EVENT GET/SET ... END), local function bodies, lambda
  and codeblock bodies outside a skimmed body. Accessor bodies may follow if §6.2 shows a worthwhile rest.

### 3.5 Statistics

`IdeUpdateStats` gets `SkippedBodies` (bodies skimmed) and `FullBodies` (bodies parsed in full because of a local
function). The walker's "walk new" log line adds both, so a VS run shows that skimming happened.

## 4. Data flow

| Consumer | Options | Skims |
|---|---|---|
| `ModelWalker` → `SourceWalker.Parse(FALSE)` → `ParseText(cSource, FALSE, FALSE)`, parse log off | Blocks off, Locals off, Unsupported off | yes |
| same, parse log on | Unsupported on | no |
| `SourceWalker.Parse(TRUE)` (locals) | Locals on | no |
| classifier (`NewDocument(text, TRUE, FALSE)`, incremental) | Blocks on | no |
| `XsIdeAdapter.Build` (bench, oracle, tests) | as passed | only with `SkipBodies` |
| Compiler mode | — | never |

## 5. Error handling

- A failure in the scan must not lose the file: the parser runs in the walker's existing try/fallback
  (`TryNewParser` falls back to `XsParser` on an exception), so no new handling is needed. The scan itself only reads
  tokens; it cannot throw on input that the full parse accepts.
- `SkipBodies` with an incompatible option combination is a programming error (`ArgumentException`), not a fallback.

## 6. Verification

### 6.1 Equality (the gate of this step)

For `Blocks`, `Locals` and `Unsupported` off and `Comments` on, the facade result with `SkipBodies` (entities, comments,
include files, pseudo-entities, XML comments; the `IdeFile` JSON plus the comment list) must be byte-identical to the
result without it:
- every fixture of the test project (unit test, §7);
- the repo corpus: a new `skimcheck` command of `XSharpSyntax.Bench` over the corpus the gate uses, reporting files,
  differences and the first differing JSON line per file;
- both external bases: the same command run from outside the repo; only counts are recorded (external code rule).

Also on every file: `ToFullString()` of the skimmed tree equals the source, and `SkippedBodies + FullBodies` equals the
number of entity bodies of the full parse.

### 6.2 Measurement (net48, one thread, P-cores)

The net48 walk probe (scratchpad, as in OI-138) with skimming on and off, runs interleaved, two each, on both external
bases: parse sum, adapter sum, wall time, against the old path. Pass for this step: the parse sum drops by at least 60%
on both bases, and the adapter sum does not grow. Also the stage split (lexer, preprocessor, conversion, parser) on
base A, so the report can say what is left of the gap.

### 6.3 VS run (end of the step, experimental hive)

One cold walk of base A in the experimental hive (`vsrun`, `.xsdb` deleted, parse log off), as in the OI-125 report:
the "walk new" sums and the walk's wall time against the last run (`walk-b.json`), and the skim counts in the log.

### 6.4 Report

A short report `specs/2026-10-30-parser-phase1-walker-skim-report.md`: the equality results, the numbers of §6.2 and
§6.3, the new criterion 2 (b) gap, and the OI-138 entry updated.

## 7. Tests

- `UnparsedStatementsSyntax`: the generated node round-trips (`ToFullString`), kind and field.
- Parser: a function, a method in a class, a VO ACCESS/ASSIGN, a constructor, an operator: skimmed body equals the
  source text between header and next member; an empty body; a body at the end of the file; a class-variable line
  ending a method body in a type (`inTypeMember`); a body with `LOCAL FUNCTION` is parsed in full (`FullBodies` 1); a body
  with a block lambda over several lines; a body with `#ifdef` disabled text and comments (lossless, `TreeScan` items
  equal to the full parse).
- Facade: `SkipBodies` with `Blocks`, `Locals` or `Unsupported` on throws; `Update` on a skimming document parses fully
  and skims again; the fixture equality of §6.1.
- Walker wiring: `SourceWalker.NewDocument` sets the option only for the walker's combination (a code model test if the
  existing test setup allows, else checked in the VS run log).

## 8. Scope

In: the option, the parser scan, the node, the facade rules, the walker wiring, the stats and log line, the `skimcheck`
command, the measurements and the report.

Out: accessor bodies (§3.4), the native lexer (OI-145), a different definition of criterion 2 (b), the editor path,
Compiler mode, the old `XsParser`.

## 9. Risks

| Risk | Mitigation |
|---|---|
| The scan ends a body somewhere else than the full parse (a statement start the scan does not see) | §6.1 on three corpora, byte-identical results; a difference blocks the step |
| A consumer reads statements of a skimmed body | the option is rejected with Blocks, Locals or Unsupported; §4 lists every consumer |
| The gain is smaller than estimated (the scan's own cost per line) | §6.2 measures it; the report states the real numbers |
| A future caller updates a skimming document and expects incremental speed | `Update` documents and implements the full reparse |

## 10. Open items

- Update OI-138 with the measured result.
- New items only for what §6.1 or §6.2 turns up.
