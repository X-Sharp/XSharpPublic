// TestSupport.prg
USING System
USING System.Diagnostics
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XSharp.Parsers
USING XSharp.RDD.Enums
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.VFP

FUNCTION InsertTemporalKeyRow(aliasName AS STRING, id AS INT, dateValue AS USUAL, ;
    timestampValue AS USUAL, logicalValue AS USUAL) AS VOID
    DbSelectArea(aliasName)
    DbAppend()
    FieldPut(1, id)
    FieldPut(2, dateValue)
    FieldPut(3, timestampValue)
    FieldPut(4, logicalValue)
    RETURN

FUNCTION TestValueComparison() AS VOID
    IF !ValueSame(100.50, 100.5)
        THROW Exception{"Equivalent numeric values should compare equal"}
    ENDIF
    IF ValueSame(100.50, 100.51)
        THROW Exception{"Different numeric values should not compare equal"}
    ENDIF
    RETURN
