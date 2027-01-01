# Embedded SQL in VO, Vulcan, XBaseNet, XBase++ and Harbour

The standard X# headers provide SELECT, INSERT, UPDATE, DELETE, CREATE CURSOR, CREATE TABLE, ALTER TABLE and DROP TABLE. Reference XSharp.Core, XSharp.RT, XSharp.Data, XSharp.Rdd and XSharp.MacroCompiler. Use matching compiler, header and runtime builds. XSharp.VFP is optional.

Embedded SQL enables [temporary indexes and disk spilling](../XSharp.EmbeddedSQL.Tests/README.md#temporary-sql-indexes) by default. Scratch files in the system temporary directory can contain source data. Set `RuntimeState.SqlOptimizeTemporaryDiskIndexes := FALSE` on the executing thread to disable spilling for SQL indexes and hashes.

Open aliases take precedence. SQL opens a closed free source read-only through the default RDD selected at statement entry and closes its reader afterwards. Set the AppContext switch `XSharp.EmbeddedSql.RequireOpenAliases` to restore the previous alias-only behavior. Existing write targets must be open unless `XSharp.EmbeddedSql.OpenWriteTargets` is enabled. An automatically opened write target stays open. The alias-only switch takes precedence. INSERT, UPDATE and DELETE accept writable DBF, DBFDBT, DBFFPT, DBFNTX, DBFCDX, DBFVFP, DBFMEMO and DBFMEMOCDX targets. Custom drivers can opt in per operation.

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

- SELECT without a destination leaves the read-only temporary cursor `QUERY` selected. Use `INTO CURSOR name READWRITE` for a writable result. To retain the previous name and write access, specify `INTO CURSOR QUERYRESULT READWRITE`.
- SELECT INTO ARRAY returns an X# ARRAY. One column produces a flat list of values. Multiple columns produce an array of rows. A nonempty result updates an existing array in place or creates a memory variable if the name is unresolved. Empty results leave the target untouched.
- INSERT FROM ARRAY treats a flat array as one record and nested arrays as rows. Wrap each value of a single-column SELECT result in its own row before reinserting it. INSERT FROM NAME matches object members to fields. INSERT FROM MEMVAR reads matching variables, preferring field aliases over physical names.
- INSERT accepts an optional column list. VALUES expressions compile in the caller's dialect. Use `NIL` for a null value in a nullable field. INSERT SELECT reads the source before appending, including when source and target are the same table.
- UPDATE supports FROM, joins and subqueries. DELETE supports comma-separated sources with an explicit target. For example, `DELETE i FROM invoices i, archive a WHERE i.id = a.id`.
- SELECT, INSERT SELECT, UPDATE and DELETE ignore `SET FILTER` and honor `SET DELETED`. Programs that relied on a work-area filter may now read or change more rows. Use `WHERE` to restrict them. Ordinary xBase navigation still honors the filter.
- `RuntimeState.Tally` reports the number of rows selected, inserted by SELECT or FROM ARRAY, updated or deleted. INSERT VALUES, FROM NAME and FROM MEMVAR preserve the previous count.
- SQL acquires missing record locks on shared tables and releases its own locks. Existing caller locks remain in place. If a later row fails, earlier writes can remain in the table.
- SQL uses `Set.SqlAnsi` for comparisons. The host dialect retains its own SET ANSI command. Macro expressions use the functions available in the application.

## SQL scalar functions

The shared SQL evaluator handles the following calls without an XSharp.VFP reference. Its definitions take precedence over same-named host functions in SQL expressions, including UPDATE assignments and SQL CHECK rules. INSERT VALUES still uses caller expressions.

| Call | Result |
|---|---|
| `ISNULL(value)` | A nonnullable logical indicating whether the value is SQL NULL. |
| `NVL(value, fallback)` | Returns the fallback for NULL. |
| `EVL(value, fallback)` | Returns the fallback for an empty value. NULL stays NULL. |
| `ISBLANK(value)` | Tests for a blank value. NULL, zero and false return false. |
| `VARTYPE(value [, keepType])` | Returns the type code. For NULL, returns `X` unless `keepType` is true and the declared type is known. |
| `IIF(condition, yes, no)` | Evaluates the yes branch when the condition is true, otherwise the no branch. |
| `ICASE(condition, value, ... [, default])` | Evaluates the first matching value. With no match, returns the default or NULL. |
| `INLIST(value, item, ...)` | A match returns true. With no match, a NULL argument makes the result NULL. Uses host `=` for strings. |
| `BETWEEN(value, low, high)` | Inclusive range comparison with SQL NULL semantics. |
| `ROUND(number, places)` | Rounded numeric value, or NULL if either argument is NULL. |
| `DTOT(day)` | DateTime at midnight, preserving empty dates and NULL. |
| `TTOD(stamp)` | Date without the time, preserving empty timestamps and NULL. |

Predicates compare the full `NVL` or `EVL` fallback. A cursor can truncate it to the projected field width. See the [VFP compatibility notes](../XSharp.EmbeddedSQL.Tests/README.md#shared-scalar-functions) for list size, string comparisons and untyped NULL projections.

### Functions left to the host

Other scalar calls depend on the functions available to the macro compiler. These calls failed in a VO application without XSharp.VFP and are candidates for shared SQL support.

| Priority | Calls |
|---|---|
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
| Tests and conditions | EMPTY, ISALPHA, ISDIGIT, ISLOWER, ISUPPER, LIKE |
| Work areas | DELETED, RECNO, RECCOUNT, BOF, EOF, FOUND, ALIAS, SELECT, USED |
| Runtime and evaluation | TYPE, SYS, RAND, EVAL, EVALUATE, EXECSCRIPT |

## Reading other drivers

A custom driver can supply SELECT from an open work area without a physical file. SQL can snapshot the rows for a self-join. See [RDD capabilities](../XSharp.Data/EmbeddedSql/Architecture.md#rdd-capabilities) for registration, writes, custom output and index access.

Open SDF, DELIM, CSV and TSV readers with a field layout before querying them. CSV and TSV consume the header. SQL snapshots these sequential readers from the first record and restores the original position. A nonempty reader must be positioned on a row. See [TextSource](SelectTests.prg) for the `CoreDb.Create` open-only call.

## Cursors and free tables

- CREATE CURSOR creates a writable temporary DBFVFP cursor. An existing alias can be replaced only if it is a writable temporary DBFVFP cursor.
- All SQL cursors use DBFVFP, including `QUERY`, named SELECT cursors and intermediate results. They retain SQL NULL support and automatic cleanup even if the default RDD cannot create persistent SQL tables.
- An implicit SELECT replaces any existing `QUERY` alias after reading it if used as a source. This discards a temporary cursor or closes a persistent table and releases its locks. The table file remains intact. Use a different `INTO CURSOR` name to preserve the open alias.
- CREATE CURSOR and CREATE TABLE accept FROM ARRAY with nested rows of field name, type, width and decimals. A fifth element supplies a field alias and a sixth supplies numeric field flags, as in DbStruct(). FoxPro AFIELDS() metadata requires the FoxPro dialect.
- ALTER TABLE accepts writable temporary DBFVFP cursors and free VFP-format tables. DROP TABLE accepts only free VFP-format tables. Both require open aliases. Schema changes and CREATE CURSOR replacements require a single open handle with no file, record or explicit header locks. Opening a legacy DBF with DBFVFP does not convert it.
- Temporary cursors support DEFAULT and CHECK. The first CHECK declaration installs the SQL predicate compiler in `DbRuleEvaluation.CompilePredicate` if the hook is empty. Later DBFVFP checks in the process use that compiler too. An application-supplied compiler stays in place.

### Persistent table output

CREATE TABLE with or without FREE, CREATE TABLE FROM ARRAY and SELECT INTO TABLE or DBF create a free table using the default RDD at the start of the statement. The new table stays selected. SQL leaves the default unchanged. Existing tables keep their original driver. FoxPro continues to use DBFVFP for SQL output.

| Output | DBF | DBFDBT, DBFNTX | DBFFPT, DBFCDX | DBFMEMO, DBFMEMOCDX | DBFVFP |
|---|---|---|---|---|---|
| Character, Numeric, Date, Logical | Yes | Yes | Yes | Yes | Yes |
| CREATE TABLE with text Memo | No | DBT | FPT | DBV | FPT |
| SELECT INTO TABLE with text Memo | No | DBT | FPT | DBV | FPT |
| Nullable or extended VFP fields | No | No | No | No | Yes |
| UNIQUE, AUTOINC or explicit CODEPAGE | No | No | No | No | Yes |
| Durable schema journal | No | No | No | No | Yes |

`CAVODBF` is an alias for DBF. A registered storage factory for DBFMEMO or DBFMEMOCDX takes precedence over built-in DBV output. Other drivers require a registered storage factory. For the previous behavior, select `RddSetDefault("DBFVFP")` before creating the table and restore the previous driver in FINALLY. Existing files need no conversion.

- These commands always treat SAFETY as on, even after `SetSafety(FALSE)`. They reject existing tables, conflicting aliases and orphaned DBT, FPT, NTX or CDX files. DBFMEMO and DBFMEMOCDX also reject a matching DBV file, even for a table without memos. This protects standalone DBFBLOB files.
- Classic tables use the driver's native encoding and standard memo extension. Use unique physical field names of up to ten encoded bytes. A separate field alias cannot be persisted. Classic DBT, FPT and DBV memo pointers occupy ten bytes. SQL rejects DBT memo values containing CHR(26) because this byte ends the memo.
- SQL checks the result schema even for empty results. COUNT(*) produces a nonnullable Numeric field. SUM, AVG and outer joins can produce nullable fields. Use an explicit conversion such as `CAST(SUM(qty) AS N(16,2) NOT NULL) AS total` when the result must be numeric and a NULL should raise an error.

DBC name resolution, database-backed schemas, views, relationships and transaction commands remain FoxPro features.

## Compiler settings

When using a compiler built from this repository alongside an older X# installation, set `INCLUDE` to search `src\Common` first. Installed headers take precedence over embedded defaults.

Enable `/memvar+` to reference locals and parameters inside SQL text, including parenthesized aliases. For Vulcan projects set `<CommandLineOption>/memvar+</CommandLineOption>` because the MSBuild task skips the MemVar property for this dialect.

With `/memvar+`, any method marked with `NeedsAccessToLocals` can read caller locals and parameters by name. This includes `MemVarGet()` and `MemVarPut()`. A local takes precedence over a memory variable of the same name. With `/memvar-`, SELECT INTO ARRAY cannot see a same-named local and can create a memory variable instead.

With a matching compiler and runtime, marked calls normally see live values. Writes through `NeedsAccessToLocals(TRUE)` are visible immediately, including to callbacks, and survive a later exception. With `NeedsAccessToLocals(FALSE)`, assignments by name are visible only within that call. Mutating a referenced object still affects the object.

The compiler keeps the previous snapshot behavior for older runtimes and calls where it cannot safely capture all variables, including calls with a `REF` parameter in scope. In that case writable calls copy changes back only on normal return.

User `#translate` and `#xtranslate` rules run before SQL commands capture their text. Existing `#include "EmbeddedSql.xh"` directives remain valid. Procedural database commands take precedence over the shared SQL rules. Use `CustomDefs.xh` or later UDCs to override them. Projects using `/nostddefs` can include the SQL header explicitly.

## Running the tests

Run `dotnet test -c Release -p:SqlDialect=VO`. Repeat with Vulcan, XBaseNet, XPP and Harbour. The test project intentionally has no XSharp.VFP reference.
