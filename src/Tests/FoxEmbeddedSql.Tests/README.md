# Embedded SQL compatibility notes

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

In VFP, the SQL query returns IDs 1 and 2 with optimization enabled or disabled, and `lnCount` is 1. In X#, the unindexed multi-table optimizer can use an xBase `DbSetFilter` to build its candidate set. Under these settings, that filter can drop the `ABC` row before the final SQL `WHERE` runs.

The optimizer change and any additional compatibility option are deferred.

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
