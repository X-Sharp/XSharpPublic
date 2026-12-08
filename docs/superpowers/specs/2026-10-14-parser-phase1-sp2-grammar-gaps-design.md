# Phase 1, Sub-project 2: Closing the Core/VO Grammar Gaps

| | |
|---|---|
| **Status** | Design approved in conversation, spec awaiting review |
| **Date** | 2026-10-14 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 Phase 1, §5.2, §5.5, §7.1 |
| **Basis** | regression guard `2026-10-13-parser-phase1-regression-guard-design.md`; report 2 `2026-10-13-parser-phase1-diff-report-2.md` (cited as R2), report 1 (R1) |
| **Branch** | local `feature/parser-phase1-diff` (head `891ef4885b`, no upstream) |
| **Scope** | Core and VO dialects, IDE mode, the Core/VO corpus (2,358 files). XPP, FoxPro and Harbour are a later goal, not part of this sub-project. |
| **Kind** | Umbrella spec: gates, the `#if` decision, shared rules, wave order. Each wave gets its own implementation plan. |

## 1. Goal

Close the grammar gaps of the new parser until it fully supports Core and VO in IDE mode. This
is the precondition for pushing `feature/parser-phase1-diff` (user decision 2026-10-13).

Starting point (verified 2026-10-14, the runner exits 0 against `baseline.tsv`):

| | Diffs |
|---|---:|
| Unsupported (317 constructs) | 79,276 |
| Allowlisted | 48,460 |
| Mismatch | 12,105 (cascade 9,446; attributes 1,096; if-region 785; unattributed 471; enum 111; xsparser:Q3/Q12 90; member-kind 54; if-contains 52) |

The parser is still the Phase 0 subset (about 2,100 lines in `XSharpSyntax/InternalSyntax`, 44
node types in `Syntax.xml`): FUNCTION, CLASS, METHOD, CONSTRUCTOR, single-line PROPERTY, fields,
about twelve statements and a precedence-climbing expression parser. Everything else becomes a
`SkippedEntitySyntax` or an opaque statement, which the IDE adapter reports as Unsupported.

Unsupported diffs are weighted by IDE elements, not by occurrences: one DEFINE-heavy VO SDK
header weighs as much as hundreds of TRY blocks.

### Out of scope

- Compiler mode beyond what oracle C1 needs (§2.2); lowering; Phase 3.
- Full grammar-rule coverage for constructs the corpus does not contain (moved to Phase 3,
  where lowering needs it).
- Error-code parity with ANTLR (`ErrorFacts`) and first-error position parity as a gate (§2.2
  measures the position only).
- Other dialects.
- Rebasing on `origin/dev`, pushing, PRs.
- The adapter's algorithmic slowness (R2 §11 item 5), unless a wave's performance check
  requires it.

## 2. Gates

### 2.1 Push gate (end of W5)

On the Core/VO corpus:

1. **Gate A (IDE-view parity).** A runner run against the committed baseline exits 0 with no
   crash, and
   - `baseline.tsv` has **no `U` line** (Unsupported = 0);
   - every remaining `M` line has a cause `xsparser:*`, i.e. a named XsParser bug of the quirk
     catalogue, and is allowlisted where the predicates can express it. The causes `cascade`,
     `attributes`, `if-region`, `if-contains`, `enum`, `member-kind` and `unattributed` no
     longer occur.
2. **Gate C1 (syntax-verdict parity).** For every file, ANTLR and the new parser agree whether
   the file has a syntax error (§2.2). Every disagreement is allowlisted with a reason (e.g. "ANTLR
   accepts X wrongly").
3. **Existing guarantees hold:** all tests green; IDE-mode round trip; recovery and stress tests;
   Gate 0 performance (incremental reparse p95 under 10 ms on net48; full parse not slower than
   lex + `XsParser`), measured after every wave with the process pinned to the P-cores.

**Corpus scope of Gates A and C1 (amended by the W5 plan, user decision D3, 2026-10-19).** The corpus
still holds every file and the runner still compares each one as Core (or VO, as `DialectFor` says),
but classifies it as `in-scope`, `foreign-dialect` or `invalid-code`. A file is `foreign-dialect` when
the project that compiles it has the Dialect FoxPro, XBasePP, XPP or Harbour (the viproj entry of a
CompilerTests application, the xsproj of a runtime file), or when `scope.json` lists it as one (a
FoxPro script in no project); Vulcan and XBaseNet projects are in scope. A file is `invalid-code` when
`scope.json` lists it with a reason: compiler crash tests and files that are invalid for the dialect
they are compared as; the entry is valid only while the oracle reports error/error for the file. Every
other file is `in-scope`. Gates A and C1 above apply to the in-scope files only (the "no `U` line",
"only `xsparser:*` causes" and "every disagreement allowlisted" criteria are read over them). The
`foreign-dialect` and `invalid-code` files keep their frozen `U`, `M` and `V` lines in the baseline (a
new, changed or unsupported+ entry still fails the run), they are reported in their own section of the
report for the later dialect sub-project, and fixing them is not part of this sub-project. An
`invalid-code` file the oracle no longer rejects with both parsers, and a `scope.json` entry that
matches no corpus file, fail every run. The runner's `--gate` flag checks the in-scope criteria.

### 2.2 Oracle C1

Both parsers live in `XSharp.CodeAnalysis`, so the oracle runs in the runner's process. Per
file, the lexer and the preprocessor run **once**, with the same parse options as the IDE side;
the same preprocessed token stream goes to

- `XSharpParser.source()`, SLL with LL fallback as in `VsParser.Parse`, and
- `XsTokenAdapter.Convert` → `XsLanguageParser` in `XsParseMode.Compiler`.

Both therefore see identical tokens. Lexer and preprocessor errors belong to both and do not
count.

- **Verdict:** ANTLR's parser reports at least one syntax error (the errors of the ANTLR error
  strategy only; `XSharpParseErrorAnalysis` and the tree transformation do not run) / the new
  tree has at least one parse diagnostic of `XsLanguageParser`.
- **First-error position:** when both report an error, the token offset of the first one is
  compared. Reported only (counts equal / different, and the list); it is the starting number
  for Phase 3's hard constraint, not a gate.
- **Baseline:** new line type `V <tab> path <tab> antlr <tab> new` (verdicts `ok`/`error`), only
  for files whose verdicts differ. Classification as for `M`: a new or changed `V` fails the run;
  a fixed one is progress; stale, crash exclusion, `--update-baseline` and `--accept` as for `M`.
- **Allowlist:** a separate `oracle` section in `allowlist.json` (file glob, the two verdicts,
  mandatory reason). An allowlisted disagreement is not a `V` line.
- **Option:** `--no-oracle` skips the oracle for quick local runs. Gate runs always run it. A run
  without the oracle leaves the `V` lines untouched (neither fixed nor stale).
- **Report:** a section "Oracle" in `report.md` (verdict table, disagreements with source
  excerpts, first-error position counts); `report.json` gets the per-file verdicts.

### 2.3 Wave invariants

Each wave lowers `U` and `M` and ends with a run that exits 0. Fixed entries are taken over
with `--update-baseline`; a new entry only with `--accept <glob>` and a reason in the wave
report.

## 3. W0: Infrastructure

### 3.1 W0a: `#if` in IDE mode

The 837 `#if` mismatches (if-region 785, if-contains 52) are new-parser issues: the new parser
lexes IDE mode without the preprocessor and sees the code of every branch. XsParser does not:
`SourceWalker.Lex` → `VsParser.Lex` → `LexerHelper` runs the real `XSharpPreprocessor` over the
lexer tokens, discards its output and keeps only its effect on the lexer tokens — excluded code
moved to `DEFOUTCHANNEL` — plus the list of included files (`VsParser.cs:52-87`). So includes,
the standard header (unless `NoStdDef`) and file `#define`s all count.

Decision (parent spec §5.2): IDE mode evaluates the conditions the same way.

- In IDE mode, `XsTokenAdapter.Lex` runs the existing `XSharpPreprocessor` over the lexer
  tokens after lexing, under the same condition as `LexerHelper` (`HasPreprocessorTokens ||
  !NoStdDef`). The preprocessor output is discarded. The adapter already turns `DEFOUTCHANNEL`
  tokens into `DisabledTextTrivia` (`XsTokenAdapter.cs:211-216`).
- The included files are exposed on `XsSyntaxTree` as `IncludeFiles` (the IDE needs them to
  reparse after an `.xh` change; that reparse belongs to the IDE integration, not to W0).
- **Incremental path:** an edit that touches a directive line or `DisabledTextTrivia` triggers a
  full reparse (parent spec §5.5 already does so for directives). Other edits go through the
  blender as before.
- **Options:** the new side uses the same parse options as the old side. The plan verifies what
  the old side uses today (dialect options and the standard header); if the corpus needs project
  defines, both sides get them the same way.
- **Cost:** full parse before/after on the corpus, and the Gate 0 incremental measurement on
  net48 on a **non-gate** edit set (the gate set stays unused). If the 10 ms target is missed,
  W0a stops and the user decides (e.g. caching the preprocessor state per file).
- **Expected:** the `if-*` mismatches disappear. New mismatches can appear where XsParser has
  bugs of its own in excluded code; each is explained in the W0 report.

### 3.2 W0b: Oracle C1

As in §2.2: an `OracleRunner` in the diff project, the `V` line type, the `oracle` allowlist
section, `--no-oracle`, the report section. The first run takes over today's disagreements with
`--update-baseline --accept "**"` as the starting set, grouped by cause in the W0 report. Most are
expected to be "ANTLR ok, new parser error" from grammar gaps; they shrink with the waves.

### 3.3 Tests (TDD)

- `#if`: fixtures with `#ifdef`/`#else`, with a file `#define`, and with a `#define` from an
  include; round trip with disabled text; an edit inside disabled text reparses fully and equals a
  fresh parse.
- Oracle: one fixture per verdict combination; `V` classification tests like the `M` tests
  (new, changed, fixed, stale, `--accept`, crash exclusion); `--no-oracle` leaves `V` lines alone.

## 4. Shared rules for W1–W5

### 4.1 Grammar

- One node kind per language construct in `Syntax.xml`, not per ANTLR rule (parent spec §5.1).
  Dialect variants get their own kinds; shared constructs exist once.
- Every parse method names the ANTLR rule it follows in a comment (e.g.
  `// XSharp.g4: classmember -> event_`), the mitigation of parent-spec risk R1. Semantic
  predicates become explicit checks on `Options.Dialect` or the compiler options; positional
  keywords stay in the lexer.
- Existing node shapes may change when a gap requires it (e.g. a `TypeSyntax` instead of a name
  token). Golden dumps are then regenerated deliberately and the change is named in the wave
  report.
- Recovery stays robust: resync points for every new construct; truncated variants never throw.
- Expressions are not a wave of their own. Expression gaps show as "unexpected X in …Statement"
  and are closed in the wave whose statements they affect (lambdas and `=>` in W2/W4, collection
  initializers in W4); the rest goes to W5. Expression structure the runner cannot see is covered
  by oracle C1.

### 4.2 Adapter

- Every new construct that XsParser reports as an entity, block or local is mapped in the IDE
  adapter, following XsParser without reproducing its quirks (ruling R18 of sub-project 1).
- A wave's goal for its constructs: their `U` lines disappear without new unexplained `M` lines.
- XsParser quirks found on the way go into the quirk catalogue (R1 appendix B, R2 §8). Where the
  existing predicates suffice they get `when` entries; a new predicate needs its own test and the
  "X matched, Y confirmed by the formula" evidence of R2 §6.2.

### 4.3 Tests per construct (TDD)

- golden tree dump, for Core and for VO where they differ;
- an IDE fixture with the adapter's golden output;
- round trip;
- truncated variants in the recovery test;
- the oracle covers the corpus occurrences.

### 4.4 Wave procedure

- One implementation plan per wave under `docs/superpowers/plans/`, based on this spec. It starts
  with the exact construct list of its wave from the then current run.
- Task commits on the local branch without asking while an approved wave plan runs (user's grant,
  renewed per wave); the spec and each plan are committed only after the user's approval. No push,
  no merge, no PR.
- At the end of a wave:
  1. a corpus run with the oracle, exit 0;
  2. `--update-baseline`, new entries only with `--accept` and a reason;
  3. performance on the P-cores against the state before the wave: full parse, incremental net48,
     test-suite time;
  4. a short report `docs/superpowers/specs/<date>-parser-phase1-sp2-wN-report.md` (numbers,
     causes, accepted entries, changed node shapes) with evidence under
     `phase1-evidence/sp2-wN/`;
  5. `git bundle` of the local-only branches (`^origin/dev`) to a local backup folder, copied to a second,
     external drive.
- **Stop rule:** when a wave grows beyond its cut (e.g. a construct changes a node shape a later
  wave depends on), work stops and the new cut goes to the user.

## 5. Waves W1–W5

The assignment is a first estimate from the construct names of the final run of R2 (pattern
matching, cascade not counted); each wave plan fixes the exact list.

| Wave | Content | Constructs | Unsupported today | Effect on mismatches |
|---|---|---:|---:|---|
| **W1** Types | `TypeSyntax`, the full type syntax: qualified, generic `<…>` with `OF` constraints, arrays, nullable `?`, `PTR`, used everywhere (fields, locals, parameters, return types, INHERIT, IMPLEMENTS). Type declarations: INTERFACE, STRUCTURE, ENUM with members, DELEGATE, nested types, IMPLEMENTS, generic classes, BEGIN/END NAMESPACE as a real node, USING (including `USING x := y`, `USING STATIC`) | 32 | ≈ 8,900 | large: most of the cascade (≈ 9,400) and `enum` (111) |
| **W2** Members and attributes | Attributes as attribute-list nodes (before entities, members, parameters, at file level; continued with `;`), CustomAttributes in the adapter. Multi-line and indexed PROPERTY with GET/SET blocks and auto properties, EVENT (with ADD/REMOVE), OPERATOR, DESTRUCTOR, `=>` bodies, extension `SELF` parameters, END variants | 28 | ≈ 25,400 | `attributes` (1,096), `member-kind` (54) |
| **W3** VO entities | DEFINE, GLOBAL, _DLL FUNCTION/PROCEDURE, VOSTRUCT/UNION with members, file-wide variables (modifiers + name), `_INIT1`–`_INIT3` procedures | 9 | ≈ 38,800 | small (the diffs are already Unsupported) |
| **W4** Statements | TRY/CATCH/FINALLY/THROW, SWITCH with CASE patterns, BEGIN SEQUENCE/LOCK/USING/UNCHECKED/CHECKED/FIXED/SCOPE, REPEAT…UNTIL, EXIT/LOOP/BREAK, NOP, QMARK (`?`/`??`), PRIVATE/PUBLIC/MEMVAR/PARAMETERS/FIELD, WITH, `IF VAR`, `FOR … AS T`, `FOREACH … IN`; blocks in the adapter for the statements that are opaque today | 90 | ≈ 5,300 | small, but new blocks; XsParser block quirks may surface |
| **W5** Long tail and close | The ~158 small constructs (≈ 850 diffs, many of them follow-on errors of earlier gaps). The 380 unattributed mismatches (R2 appendix A) investigated one by one. Remaining mismatches moved to `xsparser:*`, with the predicates "old stop at EOF" and "old stop past the parent's END" (R2 §11 items 1, 2). C1 disagreements to zero or allowlisted. The push-gate run and a closing report | ~158 | ≈ 850 | the rest down to the gate |

Order rationale: infrastructure first, so that every wave is measured by both gates; then by
cascade effect, so that later waves see clean diffs instead of cascade noise. Unsupported weight
does not decide the order (W3 is the largest by diffs and small by grammar).

## 6. Risks

| Risk | Mitigation |
|---|---|
| The preprocessor in IDE mode breaks the 10 ms incremental target | Measured in W0a on a non-gate edit set; stop and user decision if missed |
| Closing a gap reveals XsParser quirks that the predicates cannot express | Quirk catalogue, new predicates with test and confirmation evidence; residue named per wave |
| A new node shape forces changes in already finished waves | Stop rule (§4.4); W1 fixes `TypeSyntax` early because every later wave uses it |
| The oracle disagrees because ANTLR is wrong | Allowlisted with a reason; listed in the wave report |
| Grammar drift on `origin/dev` (parent risk R2) | Out of scope here; the rebase before the push compares `XSharp.g4` changes since `1b0e183223` |
| A wave takes far longer than planned | Each wave is a self-contained step with its own report; the order lets the user stop after any wave with a consistent state |
