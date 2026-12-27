//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System

BEGIN NAMESPACE XSharp.Data.Sql

// Function kinds, currency flags and input sharing belong to the plan.
// Keep only mutable state, first-row positions and original group order on disk.
INTERNAL SEALED CLASS SqlGroupRows INHERIT SqlStoredRows<SqlAggregateGroup>
    PRIVATE INITONLY _context AS SqlSelectAggregationContext
    INTERNAL Distinct AS SqlGroupedSet

    INTERNAL CONSTRUCTOR(context AS SqlSelectAggregationContext)
        SELF:_context := context
        RETURN

    INTERNAL METHOD AddGlobal(group AS SqlAggregateGroup) AS VOID
        // The single global accumulator is also updated directly by count plans.
        SELF:_storage := NULL
        SELF:Add(group)
        RETURN

    PROTECTED OVERRIDE METHOD Encode(item AS SqlAggregateGroup) AS USUAL[]
        VAR keys := item:KeyValues:Length
        VAR positions := item:SourceRecordNumbers?:Length ?? 0
        VAR values := USUAL[]{4 + keys + positions + 7 * (item:States?:Length ?? 0)}
        values[1] := item:Sequence
        values[2] := item:InputCount
        values[3] := keys
        values[4] := positions
        System.Array.Copy(item:KeyValues, 0, values, 4, keys)
        VAR n := 4 + keys
        FOR VAR i := 1 TO positions
            values[++n] := item:SourceRecordNumbers[i]
        NEXT
        IF !item:CountRowsOnly
            FOREACH VAR state IN item:States
                values[++n] := state:Count
                values[++n] := state:NumericTotal
                values[++n] := state:CurrencyTotal
                values[++n] := state:HasValue
                values[++n] := state:Value
                IF state:IsDistinct
                    values[n + 1] := state:DistinctValues:First
                    values[n + 2] := state:DistinctValues:Id
                ENDIF
                n += 2
            NEXT
        ENDIF
        RETURN values

    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS SqlAggregateGroup
        VAR keys := USUAL[]{(INT)values[3]}
        System.Array.Copy(values, 4, keys, 0, keys:Length)
        VAR group := SqlAggregateGroup{keys, SELF:_context:Aggregates, SELF:_context:CurrencyAggregates, ;
            (LONG)values[1], SELF:_context:GroupedCountOnly}
        group:InputCount := (LONG)values[2]
        VAR n := 4 + keys:Length
        VAR positions := (INT)values[4]
        IF positions > 0
            group:SourceRecordNumbers := LONG[]{positions}
            FOR VAR i := 1 TO positions
                group:SourceRecordNumbers[i] := (LONG)values[++n]
            NEXT
        ENDIF
        IF !group:CountRowsOnly
            FOREACH VAR state IN group:States
                state:Count := (LONG)values[++n]
                state:NumericTotal := (FLOAT)values[++n]
                state:CurrencyTotal := (System.Decimal)values[++n]
                state:HasValue := (LOGIC)values[++n]
                state:Value := values[++n]
                IF state:IsDistinct
                    state:DistinctValues:First := values[n + 1]
                    state:DistinctValues:Id := (INT)values[n + 2]
                ENDIF
                n += 2
            NEXT
        ENDIF
        RETURN group
END CLASS
END NAMESPACE
