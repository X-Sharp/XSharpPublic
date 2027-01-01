# Embedded SQL in the X# VO dialect

Follow the [build and run instructions](../README.md#build-and-run) with `$dialect = "VO"` to run [XSqlExample.VO](XSqlExample.VO.xsproj). See the [menu](../README.md#choose-an-example) for the shared SQL examples.

[Schema.prg](Examples/Schema.prg) creates DBFCDX free tables and structural tags. In topic **1**, the receiving cursor uses DBFVFP storage for `ALTER TABLE`. The example temporarily switches to DBFVFP to create and drop a disposable shipment table, then restores the original driver. The project has no XSharp.VFP reference.

[Dialect.prg](Common/Dialect.prg) uses nested arrays, a typed delivery object, `RuntimeState.Tally` and `USE ... NEW`.