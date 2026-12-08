# Phase 1, IDE Integration: Cause Rules for the External VO Code Bases (OI-130) — Report

| | |
|---|---|
| **Date** | 2026-10-31 |
| **Spec** | `2026-10-30-parser-phase1-oi130-cause-rules-design.md` (approved 2026-10-30) |
| **Plan** | `../plans/2026-10-30-parser-phase1-oi130-cause-rules.md` (native execution) |
| **Branch** | local `feature/parser-phase1-diff`, from `d817c62c7e`; nothing pushed |
| **Result** | Gate 1 criterion 1, external condition I7: **met** on both bases (0 mismatches without an `xsparser:*` cause, 0 Unsupported, 0 crashes) |

## 1. Result

| | Base A | Base B |
|---|---:|---:|
| Files | 4,166 | 45,651 |
| Mismatches | 1,282 → 1,281 | 24,793 → 24,793 |
| without an `xsparser:*` cause | **378 → 0** | **829 → 0** |
| — `unattributed` | 162 → 0 | 736 → 0 |
| — `if-region` / `if-contains` | 212 → 0 | 83 → 0 |
| — `cascade` / `enum` | 4 → 0 | 10 → 0 |
| Unsupported, crashes | 0, 0 | 0, 0 |

Runs from the final build (`c5cf87490d`), `--corpus-root <base> --no-oracle --update-baseline` with a separate baseline and out
folder outside the repository and the repository's `allowlist.json`. The one mismatch less on base A is the adapter fix of §3.

Repository: all tests green (10,871; the known flake OI-129 failed once in a full run during the step and passed alone 3/3),
gate PASS (`--gate`, with oracle), `baseline.tsv` unchanged, and the Mismatch counts per cause of the repository gate run are
identical before S1 and after the last rule (every step was checked against `causes-before`).

## 2. Rules

All in `XSharpSyntax.Diff/CauseAttributor.cs`; the mechanism of each is checked in the source text and in XsParser (cited in the
rule's XML doc), and each is proved by a fixture under `XSharpSyntax.Tests/IdeFixtures` whose old side is real XsParser output
(`CauseFixtureTests`) plus positive and negative unit tests (`CauseAttributorTests`).

| Rule | Mechanism | A / B | Fixture |
|---|---|---:|---|
| S1 | `if-region` behind every quirk rule; whole files wrapped in `#ifndef X` hid their quirks (Q42 above all) | — | `oi130_if_region` |
| S2 | the locals of one owner and name behind a quirk-dropped or quirk-added local pair with the wrong partner; they take the root's cause when all roots agree | (in Q53 etc.) | `oi130_locals_shift` |
| Q83 | XsParser clears its block stack at every entity start (XsParser.prg:329, :360), a LOCAL FUNCTION included: the blocks around it lose their later children; the CATCH local of a TRY around one | 10 / 280 | `oi130_localfunc_in_block` |
| Q84 | `SourceWalker.ParseLocals` lexes the member alone, so an `#else` whose `#if` lies in front flips the branch: locals (and a Value local's type) from excluded code | 77 / 1 | `oi130_locals_else_branch`, `oi130_entity_texts` |
| Q85 | the old range runs to the last EOS in front of the next entity; a `;` in a directive's text is one: directive lines and excluded code inside | 0 / 3 | `oi130_span_end_gap` |
| Q86 | DECLARE lines (also VO's `declare acces`) make no entity: inside the range of the field in front | 0 / 39 | `oi130_span_end_gap` |
| Q89 | a deconstruction `VAR (a, b) :=` declares no local | 5 / 68 | `oi130_names` |
| Q90 | keywords as names: `FOREACH field` (the FIELD keyword), a member named `abstract` (a modifier; in an ENUM the members behind it are lost), a statement starting with `event:` (an Event block) | 0 / 18 | `oi130_names` |
| Q91 | the last top-level member holding a LOCAL FUNCTION keeps its header range (the local function is the last entity of the list) and has no locals | 0 / 13 | `oi130_statements` |

Widened: Q14c (the LOOP of a FOR LOCAL is a child of the enclosing loop), Q16 (field form; a comment or `;` continuation before the
comma; the split form on a continued line), Q22 (comma form, `>>` losing the return type and parameters, the declarator from the
rest of a cut type, a tuple with a generic inside a generic, `interfaces`, `>>` behind an attribute line or a simple generic), Q23
(a qualified name behind a generic), Q42 (the END token of a property, event or ENUM closed by a lone END; an ENUM closed so and
the members behind it, in front of the cascade rule), Q50 (IS NOT, a logical rest, an expression body's sourceCode), Q53 (a STATIC
LOCAL behind a middle keyword line), Q59 (local function owners), Q64 (`DELEGATE (...) {}` AS T; the new local's line), Q69
(tuples inside generics), Q71 (OUT on a continued line; IS T VAR x on a VAR line), Q81 (a leading U+FEFF), Q82 (the columns of
`;`-separated enum members), `unnamed-local` (the declarators without an initializer beside it). The sibling rule (a local's span
and type diffs take the Q16/Q50 cause of its expression) also replaces `if-region` and `if-contains`.

Mismatch counts of the main existing quirks on the bases, before → after (A / B): Q53 82 → 211 / 98 → 243, Q42 2 → 49 / 50 → 102,
Q22 51 → 61 / 326 → 395, Q3/Q12 42 → 103 / 21,439 → 21,451 (S1), Q16 7 → 13 / 78 → 91, Q50 4 → 12 / 24 → 40.

## 3. Decisions and rulings

- **C1, C2 (user, 2026-10-30):** one narrow rule per XsParser mechanism; the catalog of the spec.
- **Adapter fix (user, 2026-10-31):** the one difference of the new side: the locals of a block lambda in a property's
  initializer were not collected (the block lambdas of a member body are). `LocalBuilder` now gives them to the property
  (`c5cf87490d`, test `Locals_BlockLambdaInPropertyInitializer_BelongToTheProperty`); base A 1 line, repo unchanged.
- **Numbers not used:** Q87 (the `>>` cases are the Q22 mechanism), Q88 (renamed to the Q16 field form), Q92 and Q93 (the Q16
  cut and split forms). The spec's descriptions of Q88 and Q91 were corrected by the fixtures: Q88 is a `>` operator in the
  initializer, not the continuation; Q91 is the local function in the last member, not the attribute line.
- Rulings of the execution (ledger): the fixture test uses the repository allowlist (as the external runs do); the Q42 entity form
  came with S1; S2 accepts only `xsparser:*` roots and checks the diff's side; the existing test `Attribute_FirstRuleWins` pins the
  post-S1 order; the widened unnamed-local rule sits behind the Q16 split form and takes declarators without an initializer only, so
  no repository line moves; Q50 keeps the W3 §14 limit (an arithmetic rest is no Q50).

- **Final review** (fresh reviewer, whole branch): no Critical; five Important and four re-graded Minor findings, each a rule
  condition too broad to rule out a hidden new-parser difference, all fixed with a test that failed first: S2 compares the
  values of the locals it pairs; no quirk takes a new local on an excluded line; the Q22 declarator form needs a nested generic
  in a type position (not `<<`) and the prefix form a cut at the first `>`; the ENUM form of Q42 checks one enum for path and END
  line; the Q84 type form takes Value locals only and the locals form the Q17-shifted line; the Q16 field form needs a `<` or `>`
  in the initializer; Q90 needs the modifier word declared as the name. Both bases stay at 0 with the same counts per cause.

## 4. Seam check

`XsParserBaseline seam` over the final runs' file lists and old dumps (DEVPATH set), on both bases; base B for the first time.

| | Base A | Base B |
|---|---:|---:|
| Files | 4,166 | 45,651 |
| (a) on equals the facade | 4,166 | 45,650 |
| off equals the old dump | 4,166 | 45,651 |
| usings / comment tasks / includes equal | all | all |
| type list equal (judged where the JSON of off and on is equal) | all judged | all judged |
| (c) ParseLocals locals of on equal off (reported) | 3,915 (251 differ) | 45,245 (406 differ) |
| implied kinds / expression tokens equal (reported) | 4,066 / 4,064 | 45,292 / 45,283 |

The one failed check of base B is a file that holds only a multi-line `/* */` comment: for a file without entities the seam rule
compares on with off (the code model's `(Global Scope)` entity), and the two differ only in that entity's end column, 1 on the
new path (the column of the comment's last line) and 182 on the old (XsParser's Q51: the start column plus the text length of a
multi-line token). The new path is right; the seam tool does not know Q51 (OI-150). The ParseLocals differences are the known
ParseLocals shift and the mechanisms of §2 (Q84, Q59, Q83), reported, not judged, as on 2026-10-26 (252 files on base A then).

## 5. Open points

- OI-149: `unnamed-local` (the declarators beside it) has no fixture: the base B declarator XsParser leaves without a name
  (the fourth name of a six-name LOCAL line) could not be reproduced synthetically; the rule is proved by unit tests only.
- OI-150: the seam check's rule for files without entities (on equals off) does not allow Q51's end column (§4).
- Gate 1 itself still needs criterion 3 (a release cycle as opt-in).
