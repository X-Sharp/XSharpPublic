# Embedded SQL compatibility notes

## DEFAULT and CHECK in exchanged databases

Visual FoxPro 9.0.7423 stores inclusive comparisons in CHECK expressions as
`=>` and `=<`. X# accepts both spellings when loading stored rules. In a
database created by VFP, X# applied numeric and memo defaults and raised 1582
for a field rule and 1583 for a record rule, with the original error text. VFP
also applied defaults and enforced both rules when it opened the X# database
in the equivalent test with a character field in place of the memo.

VFP rejected the X# table containing a memo field with error 1748. In that
file, X# wrote a 10-byte memo pointer while the VFP-created table used 4 bytes.
This DBF layout difference affects file exchange independently of DEFAULT
and CHECK support.

## UNIQUE constraints on free tables

Persistent SQL UNIQUE constraints require a DBC in X#. A legacy custom tag and a candidate tag can share the same CDX flag, and a free table has no catalog entry to distinguish them. X# treats ambiguous existing tags as custom. To enforce a unique key after reopening, recreate the constraint on a DBC table. CREATE CURSOR with UNIQUE continues to enforce uniqueness while the cursor is open.

## Persistent relationships and referential integrity

CREATE TABLE stores FOREIGN KEY and REFERENCES relationships in the DBC and
creates structural CDX tags. NODUP makes the child tag a candidate tag.
Like VFP, defining a relationship alone does not enforce parent existence or
restrict parent updates and deletes. Removing a referenced parent table raises error 1577.
Remove the referencing child table first.

Visual FoxPro 9 opened the X# database and reported the expected child table,
parent table, and tags through ADBOBJECTS. X# read the same relationship from
a database created by Visual FoxPro 9.

### VFP Restrict Insert

DBFVFP enforces Restrict Insert automatically for existing DBC relations with
an insert Restrict policy and the corresponding stock VFP RI Builder trigger.
It checks staged child appends and edits that change a child key, using the
matching trigger for each operation. Raw record writes and bulk transfers are
outside this support. Tables without that metadata, including databases created by
X# with plain REFERENCES declarations, keep their previous write behavior.
X# reads the rule as catalog metadata and leaves the DBC and its stored code intact.

This support covers direct Integer and fixed Character keys on separate
tables. Missing or deleted parents and NULL child keys raise error 1539.
A blank Character child key can match a blank parent key. Parent update and
delete rules, cascades, custom triggers, and stored procedure execution are
outside this support. The parent lookup checks existence at the time of the
child write.

## String equality with SET ANSI and SET EXACT

Visual FoxPro 9.0.7423 defaults to `SET ANSI OFF` and `SET EXACT OFF`. For SQL `=`, `SET ANSI OFF` compares through the length of the shorter string, so `AB` matches `ABC` in either operand order. `SET ANSI ON` compares after padding the shorter string with blanks, so `AB` matches `AB` stored in a wider character field. xBase expressions such as `COUNT FOR` and `SET FILTER` use `SET EXACT` for this comparison.

With `AB` and `ABC` stored in a `C(6)` field, VFP returned these results.

| SET ANSI | SET EXACT | SQL `txt = "AB"` | xBase `COUNT FOR txt = "AB"` |
|---|---|---|---|
| OFF | OFF | Both rows | 2 |
| OFF | ON | Both rows | 1 |
| ON | OFF | `AB` only | 2 |
| ON | ON | `AB` only | 1 |

### Two-table reproduction

```foxpro
CREATE CURSOR lhs (id I, txt C(6))
INSERT INTO lhs VALUES (1, "AB")
INSERT INTO lhs VALUES (2, "ABC")
CREATE CURSOR rhs (rid I)
INSERT INTO rhs VALUES (9)

SET ANSI OFF
SET EXACT ON
SELECT lhs.id FROM lhs, rhs ;
    WHERE lhs.txt = "AB" AND rhs.rid = 9 ;
    ORDER BY lhs.id INTO CURSOR cmp_result

SELECT lhs
COUNT FOR txt = "AB" TO lnCount
```

VFP and X# return IDs 1 and 2 with optimization enabled or disabled. In VFP, the xBase count is 1. Embedded SELECT uses index-based candidate pruning and evaluates remaining predicates with SQL comparison rules.

## Ties at the ordered TOP cutoff

X# includes every row tied on the `ORDER BY` keys at the cutoff for both `TOP n` and `TOP n PERCENT`. In Visual FoxPro 9.0.7423, `SET ENGINEBEHAVIOR` controls that behavior. Modes 70-80 include ties, and modes 81-90 stop at the requested row count. VFP 9 defaults to mode 90.

For five rows with scores `100, 90, 90, 80, 70`, both `TOP 2` and `TOP 40 PERCENT` with `ORDER BY Score DESC` give these results.

| Runtime mode | Scores returned |
|---|---|
| X# | `100, 90, 90` |
| VFP 9, `SET ENGINEBEHAVIOR 80` | `100, 90, 90` |
| VFP 9, default mode 90 | `100, 90` |

An engine-mode compatibility setting and bounded sorting for ordered `TOP` are deferred.

## Implicit MACHINE ordering of grouped text

Grouping treats trailing spaces as padding and keeps tabs significant. With `AB` and `AB` followed by a tab stored in a `C(6)` column, Visual FoxPro 9.0.7423 placed the tab group first when `GROUP BY` had no `ORDER BY`. X# sorts the trimmed byte keys and places the shorter `AB` key first. This implicit ordering difference is deferred.

## Work areas for automatically opened SELECT sources

X# closes DBF work areas opened by SELECT when execution finishes or fails, including when a later source cannot be opened. Work areas already open before SELECT stay open on source acquisition failure.

In a VFP 9 check, a successful SELECT into a cursor left the automatically opened DBF alias open. A SELECT with an unknown field in its WHERE clause raised error 1806, left the DBF alias open, and kept the caller's work area selected. X# releases the DBF in both cases. When a source is missing, X# intentionally throws a runtime error and cleans up previously opened sources rather than displaying an interactive file picker dialog.

## Default SELECT cursor alias and TOP extensions

When a `SELECT` omits an `INTO` clause, X# writes results to a read-write cursor named `QUERYRESULT` instead of opening VFP 9's interactive browse/read-only `Query` cursor. This behavior is retained for X# compatibility.

X# also allows `TOP n` / `TOP n PERCENT` without an `ORDER BY` clause (taking rows in scan order) and allows per-branch `TOP` clauses inside `UNION` queries as intentional extensions beyond VFP 9's stricter syntax rules.

## Unsupported SELECT output, display, and buffering options

In Visual FoxPro 9, `SELECT` supports interactive console/print output clauses (`TO FILE ... [ADDITIVE]`, `TO PRINTER [PROMPT]`, `TO SCREEN`), interactive display options (`PREFERENCE`, `NOCONSOLE`, `PLAIN`, `NOWAIT`), and per-table `WITH (BUFFERING = lExpr)` to read uncommitted buffered changes.

X# explicitly rejects the following options with runtime/parser errors rather than ignoring them:

- `TO FILE`, `TO PRINTER`, `TO SCREEN`, `PREFERENCE`, `NOCONSOLE`, `PLAIN`, and `NOWAIT` are rejected as unsupported interactive/output options. These words remain usable as ordinary column names, table names, and explicit `AS` aliases.
- Per-table `WITH (BUFFERING = lExpr)` is accepted on `SELECT` `FROM`/`JOIN` table sources when `lExpr` evaluates to `.F.` (matching X#'s direct unbuffered work-area reads). Expressions evaluating to `.T.` are unconditionally rejected because RDD table and row buffering (`TABLEUPDATE`/`TABLEREVERT`) are not implemented. Non-logical values, non-`BUFFERING` `WITH (...)` hints, and `WITH (BUFFERING = ...)` on derived tables, join groups, `UPDATE`, or `DELETE` are also rejected.

## AUTOINC seed and step

CREATE TABLE and CREATE CURSOR persist AUTOINC seeds and steps for nonnullable integer columns. NEXTVALUE accepts signed decimal integer literals, including zero and negative seeds. STEP accepts integer literals from 1 through 255. Both default to 1.

VFP 9 also evaluates expressions in these clauses, including caller variables, and truncates fractional numeric values. X# requires integer literals.

An append fails with numeric overflow if advancing a 32-bit AUTOINC counter would exceed its representable range. As observed in VFP 9.0.0000.7423, the failed append adds no row and leaves the work area at EOF. Counters reserved before the exhausted column advance in field order. The exhausted counter and later counters retain their values.

## Direct CDX tags on Currency and DateTime fields

Direct DBFVFP tags use signed scaled Currency keys and DateTime keys that include the time of day. X# opened tags written by Visual FoxPro 9.0.7423 and matched the reference results for signed Currency seeks, a soft-seek miss, NULL ordering, and duplicate DateTime keys on the same day. Visual FoxPro also opened X#-generated tags and found the expected Currency and DateTime records.

Rebuild direct Currency or DateTime tags created by older X# versions with REINDEX before relying on their ordering or seeks. Embedded SQL continues to evaluate these predicates without direct Currency or DateTime seek pruning.

## Dynamic SQL names and macro text

Embedded SQL expands `&variable` once the command reaches the SQL runtime. Character variables can supply names or SQL fragments, with an optional dot marking the end of the variable name. Name positions such as `FROM` and `INTO CURSOR` can also evaluate a parenthesized character expression as a single name.

Keep the command-routing keywords visible in source. For example, `SELECT &columns FROM (tableName) &tail` reaches the SQL parser, but a macro that supplies the initial `FROM` keyword may be handled by the ordinary FoxPro command rules. INSERT VALUES still passes its compiled value expressions directly.
