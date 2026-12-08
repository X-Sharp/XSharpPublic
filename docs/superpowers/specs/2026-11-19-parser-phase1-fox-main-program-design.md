# FoxPro main program in the new parser (OI-176, OI-215) — design proposal

Status: **approved** (user, 2026-11-19: "ja A, dateiname und usual, alter pfad ok": approach A, the entity named after the file
with type USUAL, the option-off path without an entity). Items: OI-176 (the FoxPro main program), OI-215 (top-level FoxPro statements are
never claimed as UDC statements). Target in both entries: a FoxPro follow-up before FoxPro becomes the default of the new parser.

## 1. Intent

A FoxPro program file may start with statements in front of its first FUNCTION / PROCEDURE / DEFINE CLASS: the classic VFP main
program (`main.prg` with set-up code, `DO FORM`, `READ EVENTS`). The compiler accepts and compiles it; the new parser treats it as a
broken entity. The new parser should read such a file the way the compiler does, so that the IDE shows the main program like a
function (dropdown, locals, blocks, outline) instead of an error, and the UDC statements in it are decided like any other
statement.

## 2. What exists today

| Who | Behaviour |
|---|---|
| Compiler | FoxPro files are parsed with `foxsource` (XSharp.g4: file-wide PUBLIC lines, then a statement block, then the entities; `XSharpLanguageParser.cs` chooses it for the FoxPro dialect). A non-empty block becomes a generated `FUNCTION <file name without extension>()` with the CompilerGenerated attribute, `AS VOID` when the name equals the entry point, inserted as the first entity (`XSharpTreeTransformationFox.CreateDefaultEntity`, `EnterFoxsource` / `ExitFoxsource`). |
| XsParser (old IDE path) | Nothing: no entity, no locals, no blocks for the leading statements. |
| New parser | `ParseCompilationUnit` reads members only; the leading statements become a `SkippedEntitySyntax` with `XS9002 Parser: unexpected or unsupported entity '<first line>'`. The IDE output equals XsParser's (no entity), but the file has a parse error that the compiler does not have. |
| Oracle | `XsOracle` uses `foxsource` for FoxPro (ruling F-R18), so ANTLR accepts such a file and the new parser rejects it: one V line (C687), allowlisted for OI-176 in `oracle-allowlist.json` (to be removed when this is done). |
| UDC (OI-215) | Statements outside any entity are not parsed into statements, so the parser's UDC decision never claims a UDC there while the colors' matcher marks it (colorseam `udc-tree-matcher.other` 4 in one repo file). |

Cases: the repo's 15 FoxPro projects have no such file (a text scan of the first code line per file; the one hit is a test
fixture with a file-wide PUBLIC, already supported); the compiler test C687 (`PRIVATE i1` in front of the first FUNCTION); the
OI-215 file runs as Core in the corpus. External bases A and B are VO. Real VFP applications do use main programs, so the case
matters for users even though the corpus barely has it.

## 3. Goals, non-goals

Goals:
- G1. In the FoxPro dialect, a statement block in front of the first entity (behind file-wide PUBLIC lines, as `foxsource`) parses
  into statements: no XS9002, the same diagnostics as for the same statements in a function body.
- G2. The IDE model gets a Function entity for it, named as the compiler names it, with its locals, blocks and outline.
- G3. UDC statements in the block are decided by the parser as everywhere else (OI-215).
- G4. Incremental reparse stays equal to the full parse; compiler output unchanged (this is IDE parser only).

Non-goals:
- Other dialects: a top-level statement stays a skipped entity with XS9002 (the compiler rejects it too).
- Statements after the first entity: they belong to that entity's body (a FUNCTION without ENDFUNC), as in the compiler.
- XsParser: not changed. The old path keeps showing nothing; the new path is better here, by design.
- Scripts (`.prgx`, `script` rule) and the macro compiler.

## 4. Approaches

**A. A new member node `FoxMainProgramSyntax` (recommended).** `Syntax.xml` gets a member node with one field, `Body`
(`StatementBlockSyntax`), no header tokens. `ParseCompilationUnit` in FoxPro: after the file-wide PUBLIC lines (they stay
`FileWideVariable` members, as today), when the next line starts a statement and not an entity, parse a statement block that ends
at the first entity line (the same boundary test the member loop uses) and add it as the first member. The adapter builds a
Function entity from it, the name from the tree's file path. Lossless (no invented tokens), the tree says exactly what the source
is, and every walker that visits member bodies (locals, blocks, UDC decision, colors) reaches the statements once it treats the
node like a body. Cost: a new node kind that every member switch must tolerate (default branches mostly do).

**B. Reuse `FunctionDeclarationSyntax` with missing header tokens.** The block becomes a function whose FUNCTION keyword and name
are missing tokens. Fewer new code paths, but missing tokens mean diagnostics (they would have to be suppressed), the identifier
would be empty or invented, and every consumer that reads the header (signature, dropdown text, Go To Definition, rename) would see
a half function. Rejected: it hides a real construct behind a fake one.

**C. Keep the skipped entity, add only an IDE pseudo-entity.** The parser stays as it is (XS9002 stays), the adapter makes a
Function entity from the skipped region. Smallest change, but G1 and G3 are not met (no statements, no locals, no UDC decision,
the error stays), and the oracle entry stays. Rejected as a half solution.

## 5. Design (approach A)

5.1 Parser
- Only in the FoxPro dialect and only at the start of the compilation unit: blank lines, comments, directives, `#region`, global
  attribute lines and file-wide PUBLIC lines are read as today; the first other line decides. An entity line: no main program. A
  statement line: `FoxMainProgramSyntax` with a statement block that ends in front of the first line at which the member loop would
  start an entity (`IsAtMemberBoundary(inBody: false, ...)` as used for top-level members), or at the end of the file.
  Implementation note (2026-11-19, final review): the start test and the end of the block use the body form,
  `IsAtMemberBoundary(inBody: true, ...)` (the block is read by `ParseEntityBody`), so `PRIVATE x` and `PUBLIC ARRAY a(3)` stay
  statements as in a body. The incremental parser does a full parse for every edit up to the first logical line of the entity
  behind the main program instead of reparsing it as a member (5.3; executor ruling).
- The block is parsed like a function body (one nesting level for the member, one for the block), so the nesting budget, the
  block terminators and the UDC statement decision behave as in a body. RETURN is allowed (the compiler accepts it).
- A file that is only statements (no entity at all) is one main program.

5.2 IDE adapter (`XSharp.Syntax.Ide`)
- `EntityBuilder`: one entity, Kind `Function`, Name = file name without extension (as `CreateDefaultEntity`), TypeName `USUAL`
  (a FoxPro function without AS; the compiler's `AS VOID` for the entry point is not known to the IDE), no parameters, span from the
  first statement to the end of the block, SourceCode the first statement line, no XML comments. Modifiers as a FUNCTION without
  modifiers.
- Locals and blocks: the block is walked like a function body (`LOCAL`, `PRIVATE`, `PUBLIC` inside it, IF / FOR / DO CASE blocks).
- Dropdown / outline: from the entity and its blocks, nothing special.

5.3 Incremental parser
- The main program is a member of the compilation unit. An edit inside it reparses it as a member; an edit that can change where it
  ends (an edit on its first or last line, or one that inserts or removes an entity line inside or right behind it) falls back to the
  full parse. Correctness check as always: incremental equals full (`IncrementalTests.AssertEqualsFullParse`).

5.4 Diff gate, oracle, goldens
- Oracle: the C687 entry in `oracle-allowlist.json` is removed (the new verdict becomes ok, as ANTLR's).
- Diff gate: on such a file the new side has one more entity than XsParser (the main program Function). A cause rule for it
  (a new Q number: "new: the FoxPro main program, XsParser builds no entity there") in `CauseAttributor`, so it lands as an
  `xsparser:*` difference and the gate stays PASS. Baseline lines for C687 change accordingly.
- Adapter goldens and fixtures: new FoxPro fixtures (main program only; PUBLIC lines + main program + functions; main program with
  a UDC statement; Core file with the same text stays a skipped entity).

5.5 OI-215
- Covered by 5.1 for FoxPro files. The one repo file of OI-215 runs as Core in the corpus (foreign dialect) and stays as it is.

## 6. Tests

- Parser: FoxPro file with leading statements → `FoxMainProgramSyntax` first, no diagnostics, lossless; the same text in Core →
  skipped entity with XS9002 as today; file-wide PUBLIC lines in front stay `FileWideVariable`; only statements, no entity; nesting
  beyond the budget inside the main program → one XS9002 (OI-159 rules).
- UDC: a `#command` statement in the main program is claimed (OI-215 probe: `other` 0 at the top level).
- Adapter: entity Function named after the file, locals and blocks of the block.
- Incremental: edits inside, on the first line, behind the last statement, inserting a FUNCTION line inside → equal to the full parse.
- Oracle: `FoxPro_MainProgram_OracleUsesFoxsource` expects new = ok; the C687 allowlist entry is gone and the oracle stays clean.
- Gates: Syntax suite, repo gate PASS, `baseline.tsv` update for C687 only; VS check: a FoxPro file with a main program in the
  dropdown and outline, option on and off (off shows nothing, as today).

## 7. Open questions for the user

1. Approach A (new node) as recommended?
2. Entity name and type: file name and `USUAL`, as above? (Alternative: mark it as generated in the dropdown text, e.g. the file name
   in angle brackets; the compiler's name is the plain file name, which is also what `DO main` style calls resolve to.)
3. Option off (XsParser) stays without an entity: accepted as a difference between the paths?
