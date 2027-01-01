//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

// Owns materialized matches and their optional lookup for one DML command.
INTERNAL PARTIAL CLASS SqlDmlSources IMPLEMENTS IDisposable
    INTERNAL SourceBitmap AS RecordBitmap
    INTERNAL Records AS List<LONG>
    INTERNAL Rows AS SqlTupleRows
    INTERNAL ByTarget AS Dictionary<LONG, SqlTupleRows>
    INTERNAL Compacted AS LOGIC
    INTERNAL Lookup AS ISqlCandidateLookup
    PRIVATE TargetRecord AS LONG

    INTERNAL PROPERTY Count AS INT GET IIF(SELF:Records != NULL, SELF:Records:Count, ;
        IIF(SELF:ByTarget != NULL, SELF:ByTarget:Count, SELF:Rows?:Count ?? ((ISqlKeySource)SELF:Lookup):KeyCount))

    PUBLIC METHOD Dispose() AS VOID
        (SELF:Lookup ASTYPE IDisposable)?:Dispose()
        SELF:Rows?:Dispose()
        IF SELF:ByTarget != NULL
            FOREACH VAR rows IN SELF:ByTarget:Values
                rows:Dispose()
            NEXT
        ENDIF
        RETURN

    INTERNAL METHOD AddRow(row AS LONG[], firstOnly AS LOGIC, keys := NULL AS List<SqlExpressionPlan>) AS VOID
        VAR rows := SELF:Rows
        IF SELF:ByTarget != NULL
            VAR record := row[SELF:TargetIndex + 1]
            IF !SELF:ByTarget:TryGetValue(record, OUT rows)
                rows := SqlTupleRows{}
                SELF:ByTarget:Add(record, rows)
            ENDIF
        ENDIF
        VAR keep := !firstOnly .OR. rows:Count == 0
        IF SELF:ByTarget == NULL .AND. (SELF:TargetIndex >= 0 .OR. keys != NULL)
            // Earlier compacted tuples already contain the first qualifying
            // match. Continue collecting in source order if the index fails.
            keep := TRUE
            IF SELF:Lookup IS SqlHashLookup VAR builder
                VAR byRecord := SELF:TargetIndex >= 0
                IF !builder:TryAddTuple(rows:Count, IIF(byRecord, NULL, keys), !byRecord .OR. firstOnly, ;
                    OUT keep, IIF(byRecord, row[SELF:TargetIndex + 1], 0))
                    SELF:Lookup := NULL
                ENDIF
            ENDIF
        ENDIF
        IF keep
            rows:Add(IIF(SELF:Adaptive, (LONG[])row:Clone(), row))
        ELSE
            SELF:Compacted := TRUE
        ENDIF
        RETURN

    INTERNAL METHOD GroupByTarget() AS VOID
        IF SqlTemporaryStorage.SpillEnabled
            SELF:Lookup := SqlHashLookup{NULL}{TargetRecord := { => SELF:TargetRecord }}
            SELF:Rows := SqlTupleRows{}
        ELSE
            SELF:ByTarget := Dictionary<LONG, SqlTupleRows>{}
        ENDIF
        RETURN
END CLASS

END NAMESPACE
