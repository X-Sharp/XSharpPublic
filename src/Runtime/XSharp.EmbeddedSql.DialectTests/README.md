# Embedded SQL in VO, Vulcan, XBaseNet, XBase++ and Harbour

The standard X# headers provide SELECT, INSERT, UPDATE, DELETE, CREATE CURSOR, CREATE TABLE, ALTER TABLE and DROP TABLE. Reference XSharp.Core, XSharp.RT, XSharp.Data, XSharp.Rdd and XSharp.MacroCompiler. Use matching compiler, header and runtime builds. XSharp.VFP is optional.

Open source tables and existing write targets first. Reference them by work-area alias. INSERT, UPDATE and DELETE support DBF, DBFNTX, DBFCDX and DBFVFP. Targets must be writable.

```xsharp
FUNCTION ProcessInvoices(minimum AS INT) AS VOID
    USE invoices VIA "DBFCDX" NEW
    USE archive VIA "DBFCDX" NEW
    INSERT INTO invoices (id, amount) VALUES (101, 75)
    UPDATE invoices SET amount = amount + 5 WHERE id = 101
    INSERT INTO archive (id, amount) SELECT id, amount FROM invoices WHERE amount > minimum
    SELECT id, amount FROM archive INTO CURSOR archived
    DELETE FROM invoices WHERE id = 101
    RETURN
```

## Command behavior

- SELECT creates temporary DBFVFP cursors. Use `INTO CURSOR name READWRITE` for a writable cursor or omit the destination to select QUERYRESULT.
- SELECT INTO ARRAY returns an X# ARRAY. One column produces a flat list of values. Multiple columns produce an array of rows. A nonempty result updates an existing array in place or creates a memory variable if the name is unresolved. Empty results leave the target untouched.
- INSERT FROM ARRAY treats a flat array as one record and nested arrays as rows. Wrap each value of a single-column SELECT result in its own row before reinserting it. INSERT FROM NAME matches object members to fields. INSERT FROM MEMVAR reads matching variables, preferring field aliases over physical names.
- INSERT accepts an optional column list. VALUES expressions compile in the caller's dialect. Use `NIL` for a null value in a nullable field. INSERT SELECT reads the source before appending, including when source and target are the same table.
- UPDATE supports FROM, joins and subqueries. DELETE supports comma-separated sources with an explicit target. For example, `DELETE i FROM invoices i, archive a WHERE i.id = a.id`.
- `RuntimeState.Tally` reports the number of rows selected, inserted by SELECT or FROM ARRAY, updated or deleted. INSERT VALUES, FROM NAME and FROM MEMVAR preserve the previous count.
- SQL acquires missing record locks on shared tables and releases its own locks. Existing caller locks remain in place. If a later row fails, earlier writes can remain in the table.
- SQL uses `Set.SqlAnsi` for comparisons. The host dialect retains its own SET ANSI command. Macro expressions use the functions available in the application.

## SQL scalar functions

The shared SQL evaluator handles the following calls without an XSharp.VFP reference. Its definitions take precedence over same-named host functions in SQL expressions, including UPDATE assignments and SQL CHECK rules. INSERT VALUES still uses caller expressions.

| Call | Result |
|---|---|
| `ISNULL(value)` | A nonnullable logical indicating whether the value is SQL NULL. |
| `INLIST(value, item, ...)` | A match returns true. With no match, a NULL argument makes the result NULL. Uses host `=` for strings. |
| `BETWEEN(value, low, high)` | Inclusive range comparison with SQL NULL semantics. |
| `ROUND(number, places)` | Rounded numeric value, or NULL if either argument is NULL. |
| `DTOT(day)` | DateTime at midnight, preserving empty dates and NULL. |
| `TTOD(stamp)` | Date without the time, preserving empty timestamps and NULL. |

See the [VFP compatibility notes](../XSharp.EmbeddedSQL.Tests/README.md#shared-scalar-functions) for list size, string comparisons and untyped NULL projections.

### Functions left to the host

Other scalar calls depend on the functions available to the macro compiler. These calls failed in a VO application without XSharp.VFP and are candidates for shared SQL support.

| Priority | Calls |
|---|---|
| P1 | `NVL`, `EVL` |
| P2 | `ICASE`, `ISBLANK`, `VARTYPE` |
| P2 | `CEILING`, `SIGN` |
| P2 | `CTOT`, `GOMONTH`, `WEEK`, `HOUR`, `MINUTE`, `SEC` |
| P2 | `CHRTRAN`, `BINTOC`, one-argument `TRANSFORM` |

The parser also recognizes the following scalar calls. Their availability and behavior depend on the host. This list excludes SQL operators, casts and aggregate forms of MIN and MAX.

| Group | Host functions |
|---|---|
| Text | UPPER, LOWER, PROPER, ALLTRIM, LTRIM, RTRIM, TRIM, LEFT, RIGHT, SUBSTR, LEN, PADR, PADL, PADC, SPACE, REPLICATE, STUFF, STRTRAN, AT, ATC, RAT, OCCURS |
| Conversion | CHR, ASC, STR, VAL, TRANSFORM with a format |
| Numeric | ABS, INT, FLOOR, MOD, SQRT, EXP, LOG, LOG10, MIN, MAX |
| Date and time | DATE, DATETIME, YEAR, MONTH, DAY, DOW, CDOW, CMONTH, DTOC, DTOS, CTOD, STOD, TIME, SECONDS |
| Tests and conditions | EMPTY, IIF, ISALPHA, ISDIGIT, ISLOWER, ISUPPER, LIKE |
| Work areas | DELETED, RECNO, RECCOUNT, BOF, EOF, FOUND, ALIAS, SELECT, USED |
| Runtime and evaluation | TYPE, SYS, RAND, EVAL, EVALUATE, EXECSCRIPT |

## Cursors and free tables

- CREATE CURSOR creates a writable temporary DBFVFP cursor. An existing alias can be replaced only if it is a writable temporary DBFVFP cursor.
- CREATE TABLE with or without FREE and SELECT INTO TABLE or DBF create a free DBFVFP table and leave it selected. The default RDD stays unchanged. These commands always treat SAFETY as on, even after `SetSafety(FALSE)`. They reject existing files, orphaned FPT or CDX files and conflicting aliases.
- CREATE CURSOR and CREATE TABLE accept FROM ARRAY with nested rows of field name, type, width and decimals. A fifth element supplies a field alias and a sixth supplies numeric field flags, as in DbStruct(). FoxPro AFIELDS() metadata requires the FoxPro dialect.
- ALTER TABLE accepts writable temporary DBFVFP cursors and free VFP-format tables. DROP TABLE accepts only free VFP-format tables. Both require open aliases. Changing a schema or replacing a cursor requires a single open handle with no file, record or explicit header locks. Opening a legacy DBF with DBFVFP does not convert it.
- Temporary cursors support DEFAULT and CHECK. The first CHECK declaration installs the SQL predicate compiler in `DbRuleEvaluation.CompilePredicate` if the hook is empty. Later DBFVFP checks in the process use that compiler too. An application-supplied compiler stays in place.

Automatic table opening, DBC name resolution, database-backed schemas, views, relationships and transaction commands remain FoxPro features.

## Compiler settings

When using a compiler built from this repository alongside an older X# installation, set `INCLUDE` to search `src\Common` first. Installed headers take precedence over embedded defaults.

Enable `/memvar+` to reference locals and parameters inside SQL text, including parenthesized aliases. For Vulcan projects set `<CommandLineOption>/memvar+</CommandLineOption>` because the MSBuild task skips the MemVar property for this dialect.

With `/memvar+`, any method marked with `NeedsAccessToLocals` can read caller locals and parameters by name. This includes `MemVarGet()` and `MemVarPut()`. Only `NeedsAccessToLocals(TRUE)` writes changes back to the caller. A local takes precedence over a memory variable of the same name. With `/memvar-`, SELECT INTO ARRAY cannot see a same-named local and can create a memory variable instead.

Existing `#include "EmbeddedSql.xh"` directives remain valid. Procedural database commands take precedence over the shared SQL rules. Use `CustomDefs.xh` or later UDCs to override them. Projects using `/nostddefs` can include the SQL header explicitly.

## Running the tests

Run `dotnet test -c Release -p:SqlDialect=VO`. Repeat with Vulcan, XBaseNet, XPP and Harbour. The test project intentionally has no XSharp.VFP reference.
