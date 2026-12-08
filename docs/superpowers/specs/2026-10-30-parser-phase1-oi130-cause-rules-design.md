# Phase 1, IDE Integration: Cause Rules for the External VO Code Bases (OI-130)

| | |
|---|---|
| **Status** | Approved (user, 2026-10-30) |
| **Date** | 2026-10-30 |
| **Parent spec** | `2026-10-26-parser-phase1-ide-integration-design.md` (Gate 1 criterion 1, condition I7, §6.1 item 2) |
| **Basis** | External counts of 2026-10-26 (`phase1-evidence/ide/external-counts.md`); re-run and classification of 2026-10-30 (§2) |
| **Open items taken** | OI-130 |
| **Branch** | local `feature/parser-phase1-diff` (head `7ba9be2c3d`, not pushed) |
| **Kind** | One step, one implementation plan |

## 1. Goal

Gate 1 criterion 1 has a hard extra condition for the two external VO code bases (I7): 0 mismatches without an
`xsparser:*` cause, 0 Unsupported, 0 crashes. Unsupported and crashes are 0 on both bases; 378 (base A) and 829 (base B)
mismatches have no `xsparser:*` cause. This step gives every one of them a cause that names the XsParser mechanism
behind it, or fixes the new parser where the new parser is wrong.

Success means:
- both external bases: 0 in-scope mismatches with a cause other than `xsparser:*` (the runner's gate view), 0 Unsupported,
  0 crashes (§5);
- every new or widened rule is proved by a synthetic fixture whose old side is real XsParser output (§4); no external code
  enters the repository;
- the repository gate: PASS with `baseline.tsv` unchanged, all tests green.

### 1.1 Decisions (user, 2026-10-30)

| ID | Question | Decision |
|---|---|---|
| C1 | How the rules are cut | **One narrow rule per XsParser mechanism**, each with a synthetic fixture; plus two structural changes (S1, S2). No coarse shape rules, no external allowlist. |
| C2 | The rule catalog | **Approved as presented** (§3): S1, S2, new quirks Q83–Q93, widened Q14c, Q42, Q50, Q53, Q59, Q64, Q69, Q81, Q82 and unnamed-local. The neutral span-end differences (Q85, Q86) and the doubled BOM (Q81) are `xsparser:*` causes. |

Standing rule (task brief): a rule that would hide a real difference of the new parser is not written without asking the
user first. If the implementation finds such a line, it stops and asks; a fix of the new parser is then the default.

## 2. Current state (2026-10-30)

Re-run on `7ba9be2c3d` (Debug; `BuildOldSide;Build`), `--corpus-root <base> --no-oracle --update-baseline` with a separate
baseline and out folder outside the repo, the repository's `allowlist.json`:

| | Base A | Base B |
|---|---:|---:|
| Files | 4,166 | 45,648 |
| Mismatches | 1,282 | 24,793 |
| of them not `xsparser:*` | 378 | 829 |
| — `unattributed` | 162 | 736 |
| — `if-region` / `if-contains` | 212 | 83 |
| — `cascade` / `enum` | 4 | 10 |
| Unsupported, crashes | 0, 0 | 0, 0 |

A prototype classification (scratch script over `report.json` and both dumps) assigns these mismatches to the mechanisms
of §3. Every line inspected so far is an XsParser defect or an XsParser-only text or span convention; none is a defect of
the new parser. Two observations shape the design:

- **The `if-region` rule fires too early.** It runs before all quirk rules and takes every diff whose line lies inside any
  `#if` region, active or not. Files of both bases are wrapped whole in `#ifndef ANYCPU`, so known quirks (Q42 above all)
  come out as `if-region`.
- **Locals are keyed by name and occurrence.** When XsParser misses one local (a Q53 CATCH variable, a deconstruction), every
  later local of that name in the member pairs with the wrong partner: span diffs and one trailing ExtraInNew that no
  ExtraInNew rule explains, because the extra local's line has an old local of that name. On the two bases this is 136 and
  234 lines.

## 3. Rules

All rules live in `XSharpSyntax.Diff\CauseAttributor.cs` and follow its conventions: first match wins, a rule checks the
mechanism (the source text, the old and new element), not only the shape of the values. Quirk numbers continue at Q83
(next free after the SP2 W5 report). Each new rule gets a `public const string`, an entry in the class summary, the README
cause list, and a fixture (§4).

### 3.1 Structural changes

**S1 — `if-region` and `if-contains` after the quirk rules.** `CauseOf` checks `Fact.InsideIfRegion` after
`ResidueQuirk` (before `Enum`, the late cascade rule and `IfContains`), instead of before Q26. The Q20/Q75/Q3-Q12/Q21 rules
that run before it today stay where they are. Effect on the repository: only Mismatch causes can change, from `if-region`
to an `xsparser:*` quirk; the baseline holds no causes, so it does not change, and the gate's non-quirk count can only
fall. The repo report's per-cause counts are recorded in the step's report.

**S2 — locals occurrence shift.** For a Locals diff of owner O and name N (any rule, any field) that no earlier rule
explains: align O's old and new locals named N by start line, with the old lines shifted by O's Q17 prefix shift
(`OldFacts.PrefixLineShift`). The diff gets cause C when
- the aligned lines differ only by locals present on one side (new-only lines for a quirk that drops locals, old-only
  lines for a quirk that adds them), and
- every one-sided local is explained by one rule that explains a lone ExtraInNew / MissingInNew of that local (the rule is
  evaluated on a synthetic diff for that local, keyed by its own occurrence), and all of them by the same cause C.

Otherwise S2 does not apply (no root, two different roots, or a local present on both sides with other values). S2 runs
after the Locals rules of `StatementQuirk` and the new Locals rules of §3.2, so that a directly explained diff keeps its own
cause.

### 3.2 New quirks

| ID | XsParser mechanism | Diffs the rule takes | Fixture | A / B (proto) |
|---|---|---|---|---:|
| Q83 | A LOCAL FUNCTION / PROCEDURE inside an open block: the blocks pass ends at the local function's END and loses the open blocks around it, so their later middle and end keywords are not children | Blocks Value `children[k]` (old null or shifted) and `closed false → true` of a block whose new range contains the start of a new LocalFunc/LocalProc entity, where every old child of that block lies before that start | `oi130_localfunc_in_block.prg` | 10 / 278 |
| Q84 | `SourceWalker.ParseLocals` lexes the member text alone: an `#else`/`#endif` whose `#if` lies before the member starts flips the branch, so the locals come from the excluded part | Locals MissingInNew whose old local's start line is excluded code (`OldFacts.IsExcludedLine`); the occurrence shift through S2 | `oi130_locals_else_branch.prg` | 75 / 0 |
| Q85 | The old range of an entity runs to the next active token; directive lines (`#endif`, `#else`, `#region`), excluded code and trivia behind the last code line are inside it | Entities span end fields where the text between the new end and the old end is only white space, comments, directive lines and excluded lines, and holds at least one directive line | `oi130_span_end_directive.prg` | 67 / 30 |
| Q86 | XsParser skips `DECLARE METHOD/ACCESS/ASSIGN` lines (no entity) and keeps them in the previous entity's range | Entities span end fields where the text between the new end and the old end is only trivia and DECLARE lines (at least one) | `oi130_span_end_declare.prg` | 0 / 39 |
| Q87 | The VS lexer reads `>>` as one shift token: the generic type closes one level too late, so XsParser cuts the type at the next comma, loses the return type (USUAL / missing type) and the parameters behind, or makes a nameless field from the rest | Entities/Locals `typeName`, `interfaces`, `parameters[k]` and `parameters[k].*`, `sourceCode` / `value`, and the Entities MissingInNew of a nameless old field, on a declaration line with `>>` in a type position or a generic cut at a comma, where the old value is a prefix of the new one cut at `,`, or the dialect's missing type | `oi130_nested_generics.prg` | 12 / 70 |
| Q88 | A field or property initializer continued over `;` lines: XsParser stops at the line end and never reaches the AS clause | Entities `typeName` with the dialect's missing type on a line that ends with `;` inside an initializer, new type = the AS clause behind the continuation; its `value` | `oi130_multiline_initializer.prg` | 1 / 2 |
| Q89 | A deconstruction `VAR (a, b) := …` declares no locals | Locals ExtraInNew on a `VAR (` / `LOCAL (` line naming the local inside the parentheses; the shift through S2 | `oi130_deconstruction.prg` | 3 / 40 |
| Q90 | Keywords used as names: `FOREACH field AS T IN …` (FIELD statement), an enum member or field named `abstract` / `default`, a statement starting with `event:` (EVENT entity) | Locals ExtraInNew of such a FOREACH variable; Entities ExtraInNew of such a member and the span end of the member before it; Blocks MissingInNew of an old EVENT block on such a statement line and the IF block whose children it shifts | `oi130_keyword_names.prg` | 0 / 12 |
| Q91 | An attribute line ending with `;` before FUNCTION/PROCEDURE: XsParser's range is the header only and the member has no locals | Entities span end fields of that member; its Locals ExtraInNew | `oi130_attribute_continuation.prg` | 0 / 8 |
| Q92 | A local's expression ends at an empty argument line (`, ;`) or at a comment in front of the continuation | Locals `expression` and span end fields where the old expression is a prefix of the new one and ends before such a line or comment | `oi130_expression_continuation.prg` | 4 / 4 |
| Q93 | A continued call argument line (`name,;`) is read as a declaration | Locals MissingInNew of a local on a line that continues a call's argument list | `oi130_call_continuation.prg` | 0 / 3 |

### 3.3 Widened quirks

| Quirk | Today | Widened to | Fixture |
|---|---|---|---|
| Q14c | FOR LOCAL / VAR / IMPLIED opens no block | also the LOOP/EXIT of that FOR counted as a child of the enclosing loop block (children shift) | `oi130_widened.prg` |
| Q42 | lone END of a property accessor | also the END of an EVENT's ADD/REMOVE accessors, and of a property with an attribute line in front | `oi130_widened.prg` |
| Q50 | field initializer cut at IS | also an expression-bodied member's `sourceCode` and a local's `expression` cut at IS | `oi130_widened.prg` |
| Q53 | CATCH local missed behind a line read to its EOS | also a STATIC LOCAL line and a declaration on a continued line behind ELSEIF | `oi130_widened.prg` |
| Q59 | an owner gets its local functions' locals | also a local function owner that gets the locals of a nested local function | `oi130_widened.prg` |
| Q64 | the AS type behind a block lambda's brace is lost | also an anonymous `DELEGATE (…) { … } AS T` | `oi130_widened.prg` |
| Q69 | tuple type text loses its blanks | also a tuple type inside a generic argument | `oi130_widened.prg` |
| Q81 | texts built from token texts | also a doubled BOM (U+FEFF as the first text character) and `""` inside an extended string | `oi130_widened.prg` |
| Q82 | end column behind `;` delimiters | also the start column of `;`-separated enum members on one line | `oi130_widened.prg` |
| unnamed-local | the unnamed local itself | also the other declarators of the same LOCAL line (their type and the ones behind it) | `oi130_widened.prg` |

The fixture names are the plan's starting point; the plan may merge or split fixtures.

### 3.4 Order

New rules go into the existing order so that no current repo line moves: the Locals and Blocks rules into
`StatementQuirk`, the span and text rules into `ResidueQuirk`, both behind every existing check of their area; S2
directly behind `ResidueQuirk`, in front of the moved `if-region` check (S1, §3.1). A widened rule keeps its place.

## 4. Testing

Every mechanism is proved twice, with synthetic code only:

1. **Fixture with a real old side.** A `.prg` under `XSharpSyntax.Tests\IdeFixtures` (first line `// dialect: VO` where the
   mechanism needs it) with its XsParser golden written by `XsParserBaseline dump` (as the existing fixtures), entries in
   `fixture-allowlist.json` that name the quirk (fixtures are not in the repo corpus, so `adapter-output.tsv` and
   `baseline.tsv` do not change). A new fixture test compares each OI-130 fixture's golden with the adapter output as the
   runner does (blocks and locals on, no allowlist), attributes the diffs, and asserts that every Mismatch has the expected
   `xsparser:*` cause, so the rule is proved on what XsParser really writes.
2. **Unit tests** in `CauseAttributorTests`: for each rule a positive case and at least one negative case where the
   shape is the same but the mechanism is absent (S1: a quirk inside an inactive region and a non-quirk line inside an
   active one; S2: two roots with different causes, a root no rule explains).

Regression:
- the full test suite green (`XSharpSyntax.Tests`; `Goldens_AreFresh` covers the new goldens);
- the repository gate run (`--gate`, with oracle) PASS, `baseline.tsv` byte-identical; the per-cause counts before and
  after go into the report.

## 5. Measurement

1. Both external bases again (`--corpus-root <base> --no-oracle --update-baseline`, a fresh baseline and out folder outside
   the repo, the repository allowlist), from the same build as the tests.
2. Condition: gate view in-scope `M other than xsparser:*` 0, U 0, crashes 0, on both bases.
3. The seam check of base B (`XsParserBaseline seam`), which has not run yet (OI-130 text), and again on base A.
4. Output: `phase1-evidence/ide/external-counts.md` gets a dated section with the new table (counts per cause, files,
   seam results), synthetic descriptions only; no file names, no code, user profile as `<user>`.

If lines remain without an `xsparser:*` cause, the implementation classifies them; an XsParser mechanism gets a rule under
this spec, a new-parser defect goes to the user (§1.1 standing rule).

## 6. Documents

- `open-items.md`: OI-130 done (dated block with the counts and commits), the State line (line 7), new OIs for anything
  deferred (next free OI-149).
- `XSharpSyntax.Diff\README.md`: the cause list (S1 order, S2, Q83–Q93, widened quirks).
- A short step report `specs/2026-10-30-parser-phase1-oi130-cause-rules-report.md`: rules, counts before/after (repo and
  external), seam results, open points.

## 7. Out of scope

- Fixing XsParser. The rules describe its defects; the old path stays as it is.
- The default switch and Gate 1 itself (criterion 3 needs a release cycle).
- Repo allowlist cleanup that S1 may make possible (allowlisted `if-region` lines that a quirk now explains): recorded as
  an OI if the report finds any, not done here.
