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
