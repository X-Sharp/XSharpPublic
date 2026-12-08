# Dialects, Sub-project 1: XBase++ and Harbour in the New Parser (corpus, grammar, IDE)

| | |
|---|---|
| **Status** | Draft for review (user decisions 2026-11-03 in §1.1) |
| **Date** | 2026-11-03 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 Phase 1; `2026-10-26-parser-phase1-ide-integration-design.md` (increment 1, Core/VO) |
| **Basis** | Gate 1 criteria 1 and 2 met for Core/VO (OI-033, 2026-11-01); rebase on `origin/dev` `efb8b70c0b` (2026-11-03); SP2 W5 report §16 (hand-over), D3 scope classes |
| **Open items taken** | OI-100 (the XBase++ and Harbour part), OI-033 (the dialect precondition of the default switch, XBase++/Harbour part) |
| **Open items left** | OI-100 (FoxPro part), OI-101, OI-102: sub-project 2 (FoxPro) |
| **Branch** | local `feature/parser-phase1-diff` (head `e1f3e820c0`, not pushed) |
| **Kind** | One sub-project, one implementation plan in waves W0–W3 |

## 1. Goal

The new parser parses XBase++ (XPP) and Harbour files as well as it parses Core and VO, under the same gate. Visual Studio
then uses it for these dialects behind the existing global option (`UseNewParser`). FoxPro stays `foreign-dialect` and is
sub-project 2.

Today the new parser handles no XPP construct beyond lexer-driven keywords (`ENDFUNC`, `ENDTRY`, …) and the `::Name` SELF
member; `XsIdeAdapter.ParseOptionsFor` throws for any dialect except Core and VO; `XsIdeDocument.Supports` admits only Core
and VO, so `SourceWalker.UsesNewParser` and the classifier fall back to `XsParser` for every other dialect; and the Diff
runner parses every corpus file as Core or VO (`CorpusFiles.DialectFor`), the XPP and Harbour files being frozen as
`foreign-dialect`.

### 1.1 Decisions (user, 2026-11-03)

| ID | Question | Decision |
|---|---|---|
| X1 | Order of the dialects | Harbour + XBase++ first (this sub-project), FoxPro second |
| X2 | Deliverable | Gate (as for Core/VO) + VS enablement + manual VS check; no own Gate 1 performance measurement |
| X3 | Test bed | The repo corpus only (no external XPP/Harbour code base), plus fixtures per construct |
| X4 | XPP class representation | Own XPP syntax nodes following `XSharp.g4` (not mapped onto Core nodes, not an opaque entity scan) |

### 1.2 Corpus in scope (rough counts, 2026-11-03)

XPP/XBasePP: about 34 files (CompilerTests apps with viproj `Dialect` XBasePP 27, `XSharp.XPP.Tests` 5, `src/Tests`
XPP projects 2). Harbour: about 4 (CompilerTests 3, `XSharp.Harbour.Tests` 1). W0 fixes the exact numbers. The runtime
libraries `XSharp.XPP` and `XSharp.Harbour` are `XBaseNet` projects and stay what they are today. Vulcan and XBaseNet
files keep their current parse dialect (Core); changing that is not part of this sub-project.

## 2. W0: Infrastructure (no grammar)

1. **Parse dialect per file.** `CorpusFiles.DialectFor` returns `XPP` for a file whose project dialect
   (`ProjectDialectFor`) is `XBasePP` or `XPP`, and `Harbour` for `Harbour`; VO and Core as today; FoxPro stays Core (it
   remains `foreign-dialect`, its frozen lines unchanged).
2. **All three sides get that dialect:** the new parser (through `IdeParseOptions.Dialect`), `XsParserBaseline` (the
   corpus-list column, already per line; one `XProject` per dialect) and the ANTLR oracle (its parse options' dialect).
3. **`XsIdeAdapter.ParseOptionsFor`** maps `XPP` and `Harbour` to `XSharpDialect.XPP` / `XSharpDialect.Harbour` and still
   throws for FoxPro. `XsIdeDocument.Supports` is unchanged in W0.
4. **Scope.** `CorpusScope` drops XPP, XBasePP and Harbour from the foreign list; FoxPro stays. `tester.prg` stays an
   invalid-code entry of `scope.json` (XPP code in a VO app).
5. **Baseline.** One `--update-baseline --accept` run for the reclassified files only (Core/VO lines must not change:
   checked by a diff of `baseline.tsv` restricted to the other files). The adapter hashes (`adapter-output.tsv`) of the
   reclassified files are re-recorded the same way. The resulting U/M/V counts of the XPP/Harbour files are the start
   point, reported per construct.
6. **Construct list.** From the W0 run, the list of unsupported constructs and mismatch causes per dialect, which W1/W2
   work down (as in SP2).

Done when: the runner, the old side and the oracle use the file's dialect; Core/VO gate lines and hashes are unchanged;
the W0 numbers and the construct list are in the W0 section of the report.

## 3. W1: XBase++ classes

### 3.1 Syntax nodes (from `XSharp.g4` rules `xppclass` … `xppinlineMethod`)

| Node | Source form |
|---|---|
| `XppClassDeclarationSyntax` | attributes, modifiers (`STATIC FREEZE FINAL SEALED ABSTRACT`), `CLASS`, optional `nameDot`, name, type parameters, `FROM`/`SHARING` list, `IMPLEMENTS` list, constraint clauses, end of statement, members, `ENDCLASS` |
| `XppVisibilitySectionSyntax` | `HIDDEN: PROTECTED: EXPORTED: INTERNAL: PUBLIC: PRIVATE:` |
| `XppClassVarsSyntax` | member modifiers, `VAR` names, `IS … IN` or `AS type`, `SHARED`, `READONLY`, `ASSIGNMENT <visibility>`, `NOSAVE` |
| `XppMethodDeclarationSyntax` | attributes, member modifiers, `METHOD` name list with optional untyped parameter lists, or one name with `IS … IN` |
| `XppPropertyDeclarationSyntax` | attributes, `ACCESS`/`ASSIGN`, member modifiers, `METHOD` name, optional `VAR` name, optional `AS type` |
| `XppInlineMethodSyntax` | attributes, `INLINE`, accessors, member modifiers, `METHOD` signature, body, optional `END METHOD` |
| `XppMethodSyntax` (file level) | attributes, accessors, member modifiers (incl. `CLASS`), `METHOD`, optional `ClassName:`, signature, body, optional `END METHOD` |

`XppClassDeclarationSyntax` is a new type declaration kind, not a variant of `TypeDeclarationSyntax`: its header, member
forms and terminator differ. Member modifiers are the `xppmemberModifiers` token set (`DEFERRED FINAL INTRODUCE OVERRIDE
CLASS SYNC STATIC` and the X# synonyms).

### 3.2 Parser

- **Dialect switch** exactly where the grammar has `{IsXPP}?`: with `Dialect == XPP` a `CLASS` at the start of an entity is
  an XPP class and a file-level `METHOD` is an `xppmethod`; otherwise the Core/VO paths run unchanged. Core and VO parse
  bit-identically (baseline, adapter hashes, Gate 0 unchanged).
- **Recovery:** `ENDCLASS` is a block terminator. A missing `ENDCLASS` ends the class at the next entity start that cannot be
  an XPP class member, the same rule as for END-less Core types; diagnostic in Compiler mode.
- **Incremental:** the XPP class is a top-level entity like any type and is reused whole by the blender; file-level XPP
  methods are entities of their own. Stage B (member fragments) treats the members of an XPP class as one unit; no
  fragment reuse inside the class header in this sub-project.

### 3.3 Adapter (entities)

The XPP nodes map to the existing `XEntity` kinds as `XsParser` builds them (`XsParser.prg`: `InXppClass`,
`HasXppEndClass`, `INLINE` handling, `CLASS METHOD` as a static method): class, fields from `VAR`, methods and properties
from the declarations, inline methods with their bodies. A file-level `METHOD` is attached the way `XsParser` attaches it
(to `ClassName:` when given, else to the XPP class in effect); a declaration and its implementation become the entity
shape and ranges `XsParser` gives, as observed in the W0 run. The Diff runner's entity, block and local lists are the
check.

## 4. W2: the rest and the gate run

- Whatever the W0 construct list shows beyond W1 (expected candidates: `SYNC`, `CLASS METHOD` forms, `INIT`/`EXIT`
  procedures, XPP statement forms; Harbour specifics if the W0 run finds any; the grammar has no Harbour entity forms).
- Quirks of `XsParser` found on XPP files are catalogued (next free Q number) and allowlisted, not fixed in `XsParser`.
- Gate run with the oracle.

## 5. W3: VS enablement

- `XsIdeDocument.Supports` admits `XPP` and `Harbour` (the `XSharpDialect` names that `SourceWalker` passes, from
  `ActiveParseOptions:Dialect:ToString()`).
- `ParseOptionsKey` already includes the dialect, so a project or dialect change starts a new document (OI-160).
- Manual VS check in the Exp instance with a small test solution (one XPP console project, one Harbour project, one Core
  project; in the session scratchpad, `Debug|Any CPU` mapping): dropdowns, regions, tree colors, typing in a class header,
  in an inline method and in a file-level method, `ENDCLASS` deleted and retyped; option off unchanged.

## 6. Tests

- **Fixtures per construct** in `XSharpSyntax.Tests` (golden tree + round trip, as in SP2): every `xppclass` variant, every
  member kind, file-level methods with and without `ClassName:`, missing `ENDCLASS`, optional `END METHOD`, the XPP keywords
  used as names in a Core file.
- **Regression guard:** Core/VO lines of `baseline.tsv` and their adapter hashes unchanged after W0; Gate 0 re-measured on
  Core/VO and still PASS (the dialect switch must not slow Core down).
- **Oracle C1** with the project dialect: ANTLR and the new parser agree per file on "has syntax error".

## 7. Error handling

- Until W3, an XPP or Harbour file in VS keeps the old path (`Supports` false); after W3 a parse failure falls back as for
  Core/VO (`IdeFile.Crash` → `XsParser`, OI-127/OI-159 unchanged).
- If the old side fails on a reclassified file (an `XsParserBaseline` crash with the real dialect), the file is recorded as
  a crash entry with an OI and kept out of the gate view by a `scope.json` entry with a reason; `XsParser` is not changed.

## 8. Gate and done

| Criterion | Target |
|---|---|
| Gate view (`--gate`, oracle) | in-scope U 0, every in-scope M `xsparser:*`, in-scope V 0, with XPP and Harbour in scope |
| Suite | green (Debug), count reported |
| Core/VO | `baseline.tsv` lines and adapter hashes unchanged outside the reclassified files; Gate 0 PASS |
| VS | `Supports` admits XPP and Harbour; manual check of §5 passed (user) |

## 9. Out of scope

FoxPro (OI-102 and the FoxPro files of OI-100: sub-project 2); OI-101 (invalid-code, frozen); Vulcan/XBaseNet parse
dialect; an own Gate 1 performance measurement for XPP; new classification types or colors; changes to `XsParser`; the
default switch.

## 10. Commits and rules

As in the earlier sub-projects: local commits with `git commit`, explicit
paths, trailer `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`; no push, merge, rebase or branch switch without
the user; code files CRLF + UTF-8 BOM; never xslint; never code or names of the external VO code bases; a report per
sub-project (`specs/2026-11-xx-parser-dialects-1-report.md`) with the W0 start numbers, rulings and the gate result.
