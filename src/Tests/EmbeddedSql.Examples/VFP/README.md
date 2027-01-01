# Embedded SQL in the X# FoxPro dialect

Follow the [build and run instructions](../README.md#build-and-run) with `$dialect = "VFP"` to run [XSqlExample.VFP](XSqlExample.VFP.xsproj). See the [menu](../README.md#choose-an-example) for the shared SQL examples.

[Schema.prg](Examples/Schema.prg) creates `sales.dbc` and its DBFVFP tables. Use `--keep` to inspect the primary keys and relationships. `REFERENCES` records the relationships without installing referential integrity rules.

[Dialect.prg](Common/Dialect.prg) uses FoxPro arrays, `CreateObject("Empty")`, `_TALLY` and work-area commands.

Choose **13** for [database views and transactions](Examples/Database.prg). The example creates a local view, commits a database-qualified insert into a table with an `AUTOINC` field, then reuses a parsed `SELECT` to show the dispatch note before and after rollback.

Choose **14** for [optimistic table buffering](Examples/Buffering.prg). A writable copy of the inventory starts with one product. A `LEFT JOIN` reads the same cursor with `WITH (BUFFERING = .T.)` and `WITH (BUFFERING = .F.)` to compare pending and stored stock. The new product has `RECNO() = -1` and no stored stock until `TABLEUPDATE()` saves both changes. `TABLEREVERT()` discards a later correction.