# Dialects, Sub-project 2: FoxPro in the New Parser (corpus, grammar, IDE)

| | |
|---|---|
| **Status** | Draft for review (user decisions 2026-11-04 in §1.1) |
| **Date** | 2026-11-04 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 Phase 1; `2026-10-26-parser-phase1-ide-integration-design.md` (increment 1, Core/VO) |
| **Predecessor** | `2026-11-03-parser-dialects-1-xpp-harbour-design.md` (XBase++, Harbour; done 2026-11-04, head `e02abc8c33`, report `2026-11-03-parser-dialects-1-report.md`) |
| **Open items taken** | OI-100 (the FoxPro part), OI-102, OI-033 (the FoxPro part of the dialect precondition of the default switch) |
| **Open items left** | OI-101 (invalid-code, frozen), OI-162/OI-163 (XPP, not FoxPro), OI-167 (upstream) |
| **Branch** | local `feature/parser-phase1-diff` (head `e02abc8c33`, not pushed) |
| **Kind** | One sub-project, one implementation plan in waves W0–W3 |

## 1. Goal

The new parser parses FoxPro (VFP) files as well as it parses Core, VO, XBase++ and Harbour, under the same gate, and
Visual Studio uses it for FoxPro behind the existing global option (`UseNewParser`). After this sub-project every dialect
the repo corpus has is in scope; FoxPro is the last dialect precondition of the default switch (OI-033).

Unlike sub-project 1, the target is **every FoxPro form of `XSharp.g4`**, not only the forms the corpus shows: real VFP code
(which we do not have, §1.2) uses forms the repo's compiler tests hardly contain.

Today the new parser knows FoxPro only at the edges: `FOR EACH`, `ENDTRY`, `ENDWITH`, `ENDFUNC`/`ENDPROC` (lexer keywords),
`PUBLIC` without the memvar option, `TEXT … ENDTEXT` (the `#text` rule of the standard header); a `DEFINE CLASS` is a skipped
entity (`Declarations.cs` "DEFINE … starts the FoxPro DEFINE CLASS"). `XsIdeAdapter.ParseOptionsFor` throws for FoxPro and
`XsIdeDocument.Supports` refuses it; the Diff runner parses the 133 FoxPro files (and the FoxPro script folder) as Core and
freezes them as `foreign-dialect`: U 84, M 351 (`unattributed` 28, `cascade` 4), V 1 (C970).

### 1.1 Decisions (user, 2026-11-04)

| ID | Question | Decision |
|---|---|---|
| F1 | Scope of the grammar | All FoxPro forms of `XSharp.g4`, not only those of the corpus |
| F2 | Deliverable | Gate (as for Core/VO/XPP) + VS enablement + manual VS check, as in sub-project 1 |
| F3 | Test bed | The repo corpus only (no external VFP code base exists), plus fixtures per construct |
| F4 | Representation and shape | Own FoxPro syntax nodes following `XSharp.g4` (as X4 for XPP); one sub-project in waves |
| F5 | Incremental unit | The FoxPro class is re-parsed whole on an edit inside it; per-method reuse later (new OI) |

### 1.2 Corpus in scope

FoxPro: 133 files of projects with `Dialect` FoxPro (CompilerTests apps, `XSharp.VFP.Tests`, `src/Tests` FoxPro projects;
W0 fixes the exact list). The FoxPro script folder `src/Runtime/XSharp.VFP.UI/FoxProClassMembers/**` is in no project and
keeps its `scope.json` entry (it is parsed as Core today; W0 decides whether it moves to FoxPro by a scope rule or stays
out, with a reason). The runtime libraries `XSharp.VFP` / `XSharp.VFP.UI` are not FoxPro-dialect projects and stay what they
are. C970 (the one V line) is looked at in W0.

## 2. W0: Infrastructure (no grammar)

As W0 of sub-project 1 (spec 2026-11-03 §2), for FoxPro:

1. `CorpusFiles.DialectFor` returns `FoxPro` for project dialect FoxPro; the new parser, `XsParserBaseline` and the ANTLR
   oracle all get it. `XsIdeAdapter.ParseOptionsFor` maps `FoxPro` to `XSharpDialect.FoxPro`; `Supports` unchanged in W0.
2. `CorpusScope` drops FoxPro from the foreign list (none left). The standard-header command words of FoxPro
   (`FoxProCmd.xh`, `FoxProSet.xh`, `FoxProSql.xh` as the compiler includes them for the dialect) are what
   `XsIdeAdapter.IsStandardHeaderCommandWord` uses for a FoxPro file; W0 checks that.
3. One `--update-baseline --accept` run, its path set checked to touch only the reclassified FoxPro files; their adapter
   hashes re-recorded the same way. Core/VO/XPP/Harbour lines and hashes unchanged.
4. The W0 numbers per construct and the construct list (unsupported constructs, mismatch causes) go into the report.
5. **Fixture harness for forms outside the corpus** (F1, F3): each FoxPro fixture is checked on two sides — oracle C1
   (ANTLR with the FoxPro dialect and the new parser agree on "has syntax error") and the entity/block/local lists against
   an `XsParserBaseline` dump of the fixture (as the Diff runner compares corpus files). W0 builds the harness and the
   fixture list (one fixture per grammar form in §3 and §4); the waves fill them.

6. **Project options** (my call): W0 records which compiler options the FoxPro corpus projects set (`/memvar`,
   `/undeclared`, `/fox1`, `/fox2`, …) and passes the ones that change parsing (at least `MemVars`, which gates
   `foxmemvardecl`, XSharp.g4:601) to all four sides: new parser, `XsParserBaseline`, oracle and the VS path
   (`IdeParseOptions`; a flag it lacks is added there). Fixtures carry an options header with the same flags.

**Fixture expectations** (my call): a fixture is compared with the `XsParserBaseline` dump by default. Where `XsParser` has
no or a wrong shape for a form (likely candidates: `DECLARE … IN dll`, `\text`, `= expr`, `DO … WITH`, `ADD OBJECT`,
`THISACCESS`), the fixture carries its own golden entity/local list plus a line naming the `XsParser` mechanism (as a quirk
reason, ruling R10 of sub-project 1); that line also goes into the quirk catalogue. Recovery fixtures (missing `ENDDEFINE`,
half-typed members) are judged by golden tree and diagnostics in unit tests, not by oracle C1, which only checks valid code.

Done when: all sides use the FoxPro dialect, the other dialects are unchanged, the W0 numbers and construct list are in the
report, and the fixture harness runs (red where a form is not yet built).

## 3. W1: FoxPro classes (`foxclass`)

### 3.1 Syntax nodes (from `XSharp.g4` `foxclass`, `foxclassmember` and their sub-rules)

| Node | Source form |
|---|---|
| `FoxClassDeclarationSyntax` | attributes, `DEFINE`, class modifiers, `CLASS`, optional `nameDot`, name, type parameters, `AS` base type, `OF` class library (`foxclasslib`), constraint clauses, `OLEPUBLIC`, eos, members, `ENDDEFINE` / `END DEFINE` |
| `FoxClassVarsSyntax` | attributes, classvar modifiers, optional `FIELD`, name list, optional `AS type` |
| `FoxFieldSyntax` | attributes, classvar modifiers, optional `FIELD`, `name := / = expression`, optional `AS type` |
| `FoxMethodSyntax` | attributes, member modifiers, `FUNCTION`/`PROCEDURE`, signature, `HELPSTRING expr`, `THISACCESS(id)`, body, optional `ENDFUNC` / `ENDPROC` / `END FUNCTION|PROCEDURE` |
| `FoxImplementsSyntax` | `IMPLEMENTS type [EXCLUDE] [IN expression]` |
| `FoxAddObjectSyntax` | attributes, `ADD OBJECT`, classvar modifiers, name, `AS type`, `NOINIT`, `WITH` initializer list |
| `FoxPemComAttribSyntax` | `DIMENSION id[expr[, expr]]` / `DIMENSION id(expr[, expr])` / `id[expr] = expr` |

Constructor and destructor members reuse the existing nodes (the grammar does). `FoxClassDeclarationSyntax` is its own type
declaration kind, as `XppClassDeclarationSyntax` is. Visibility (`HIDDEN`, `PROTECTED`, …) is a modifier per member, not a
section.

### 3.2 Parser

- **Dialect switch** exactly where the grammar has `{IsFox}?`: with `Dialect == FoxPro` a `DEFINE CLASS` at an entity start
  is a FoxPro class; otherwise the Core/VO/XPP/Harbour paths run unchanged (baseline, adapter hashes, Gate 0 unchanged).
  `DEFINE` followed by anything other than `CLASS` (`DEFINE WINDOW/MENU/POPUP …`, standard-header UDCs of `FoxProCmd.xh`)
  stays what it is today (a UDC statement or a VO `DEFINE`); command-heavy FoxPro code (`SET`, `USE`, …) reaches the parser as
  opaque UDC statements, as in the other dialects (my call; W0 confirms from the corpus).
- **Member boundaries:** a FoxPro method body ends at the next class-member start, `ENDFUNC`/`ENDPROC`/`END …`, or
  `ENDDEFINE`; a field line (`name = expr`) at class level is a member, inside a method body a statement. The builder
  defines the exact rule from the grammar and `XsParser` (`ParseFoxClass`, `ParseFoxMethod`, `ParseFoxFields`,
  `XsParser.prg` around :3472–3700, :969, :1244, :1505–1560) and pins it with tests.
- **Recovery:** `ENDDEFINE` is a block terminator; a missing `ENDDEFINE` ends the class at the next entity start that cannot
  be a FoxPro class member, as for END-less XPP/Core types; diagnostic in Compiler mode.
- **Incremental:** the FoxPro class is a top-level entity reused whole by the blender (as the XPP class, OI-164 analogue);
  stage B treats its members as one unit, so an edit inside a method re-parses the whole class. Accepted for this
  sub-project (user, 2026-11-04); per-method reuse inside a FoxPro class (large classes converted from VCX files) becomes a new
  OI, recorded in W1. The lessons of sub-project 1's final review apply from the start: the
  "may the scan reach" check looks into earlier namespaces/types, and an XPP-style seeded random-edit theory over the
  FoxPro files is part of the tests.

### 3.3 Adapter (entities)

The FoxPro nodes map to `XEntity` kinds as `XsParser` builds them: class with `ClassType` FoxPro; fields from class vars,
field initializers and `DIMENSION` (type `ARRAY`); methods from `FUNCTION`/`PROCEDURE`, with the `_ACCESS` / `_ASSIGN` name
suffix turning a method into an Access / Assign of the stripped name (`XsParser.prg:3566-3574`); `IMPLEMENTS` adds an
interface, no entity; `ADD OBJECT` as `XsParser` gives it. Where `XsParser` is wrong, the precedent of sub-project 1 holds
(ruling R10): the adapter gives the correct shape and the difference is a catalogued quirk, unless that changes what users
see for the worse.

## 4. W2: FoxPro statements, the rest, and the gate run

### 4.1 Statement and declaration forms (OI-102 and the grammar)

| Form | Grammar |
|---|---|
| `LPARAMETERS a [AS type [OF lib]], …` | `foxlparameters` |
| `MEMVAR / PARAMETERS / PRIVATE / PUBLIC` with `&`, initializer, `AS type` | `foxmemvardecl`, `foxmemvar` |
| `DIMENSION / DECLARE a(3,3) [AS type]`, `PUBLIC [ARRAY] a(…)`, `LOCAL ARRAY a(…)`, `DIMENSION this.Field(10)` | `foxdimvardecl`, `foxdimvar` |
| file-wide `PUBLIC` (FoxPro form) | `filewidevar` |
| `= expression` | `foxexpressionStmt` |
| `\text` / `\\text` | `foxtextoutStmt` |
| `DO [&]name [WITH args]` | `doStmt` |
| `m.name` / `M.name` | `varidentifier` |
| `DECLARE [type] name IN dll[.ext] [AS alias] params` | `foxdll`, `foxdllparam` (an entity) |
| `TEXT … ENDTEXT`, `FOR EACH`, `ENDTRY`, `ENDWITH` | existing; checked in the FoxPro dialect |

Locals (my call): the new side gives the locals `XsParser` gives for these forms (memvar forms included where `XsParser`
lists them), and catalogues a quirk where that shape is wrong, as for XPP (Q98–Q101). `LocalBuilder` reads the FoxPro
declarations the way `XsParser` does (`ParseFoxProDim` `XsParser.prg:3396`,
`ParseArraySubFox` :2461); the old note "the new tree has no node for FoxPro DIMENSION / DECLARE" (`LocalBuilder.cs:51`) goes.

### 4.2 Rest and gate

- Whatever the W0 construct list shows beyond §3 and §4.1.
- Quirks of `XsParser` on FoxPro files are catalogued (next free Q number), with cause rules (allowlist entries where a
  `when` fact is cheap, ruling R13 of sub-project 1), not fixed in `XsParser`.
- Gate run with the oracle; Gate 0 re-measured on Core/VO.

## 5. W3: VS enablement

- `XsIdeDocument.Supports` admits `FoxPro`.
- Manual VS check in the Exp instance with a small test solution in the session scratchpad (`Debug|Any CPU` mapping): one
  FoxPro project with a `DEFINE CLASS` (class vars, field initializers, `ADD OBJECT`, `IMPLEMENTS`, methods incl. `_ACCESS`
  / `_ASSIGN`, `ENDFUNC`), file-level `PROCEDURE`s with `LPARAMETERS`, `DIMENSION`, `DO … WITH`, `TEXT … ENDTEXT`, a
  `DECLARE … IN dll`; plus one Core project. Dropdowns, outlining, colors, typing in the class header, a method, a field
  line and a file-level procedure, `ENDDEFINE` deleted and retyped, option off unchanged.
- **Every deploy into the Exp hive is asked for first** (user rule 2026-11-04); the check itself runs with the user.

## 6. Tests

- Fixtures per construct (golden tree + round trip) for every form in §3.1 and §4.1, each also through the W0 fixture
  harness (oracle C1 + `XsParserBaseline` entity parity).
- FoxPro keywords used as names in a Core file (the lexer makes them identifiers outside FoxPro).
- Incremental: rows for the class boundaries and an FoxPro-only seeded random-edit theory (incremental == full parse).
- Regression guard: Core/VO/XPP/Harbour lines of `baseline.tsv` and their adapter hashes unchanged; Gate 0 PASS.

## 7. Error handling

As sub-project 1 §7: until W3 a FoxPro file in VS keeps the old path; after W3 a parse failure falls back as for the other
dialects (`IdeFile.Crash` → `XsParser`). An `XsParserBaseline` crash on a reclassified file becomes a crash entry with an OI
and a `scope.json` entry with a reason; `XsParser` is not changed.

## 8. Gate and done

| Criterion | Target |
|---|---|
| Gate view (`--gate`, oracle) | in-scope U 0, every in-scope M `xsparser:*`, in-scope V 0, with FoxPro in scope (no foreign class left) |
| Fixtures | every §3.1 / §4.1 form has a fixture that passes the fixture harness |
| Suite | green (Debug), count reported |
| Other dialects | `baseline.tsv` lines and adapter hashes unchanged outside the reclassified files; Gate 0 PASS |
| VS | `Supports` admits FoxPro; manual check of §5 passed (user) |

## 9. Out of scope

Changes to `XsParser` and to the code model's DB rebuild (OI-167 class of problems); OI-101; Vulcan/XBaseNet parse dialect;
an own Gate 1 performance measurement for FoxPro; new classification types or colors; the default switch; FoxPro runtime
semantics (only parsing and the IDE's code model).

## 10. Commits and rules

As in sub-project 1: local commits with `git commit`, explicit paths, trailer
`Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`; no push, merge, rebase or branch switch without the user; code
files CRLF + UTF-8 BOM, docs LF; never xslint; never code or names of the external VO code bases; ask before every Exp
deploy; a report `specs/2026-11-04-parser-dialects-2-report.md` with the W0 start numbers, rulings and the gate result.

## 11. Left to the builder

- The exact member-boundary rule of a FoxPro class body (§3.2), derived from the grammar and `XsParser`, with tests.
- Node field names, kind numbers (next free ranges in `XsSyntaxKind.cs`), and how the fixture harness is wired into the
  test project.
- The wave/task split inside W1/W2 and the order of the §4.1 forms.
