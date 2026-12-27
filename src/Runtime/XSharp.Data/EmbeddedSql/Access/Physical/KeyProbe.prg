//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlKeyProbe
    // Bound both the number of seeks and the records visited before bitmap filtering.
    INTERNAL STATIC METHOD IsSparse(records AS LONG, keys AS INT) AS LOGIC
        RETURN records >= SqlBitmapAccess.MinCdxProbeRows .AND. keys <= Math.Min(64, records >> 5)

    INTERNAL STATIC METHOD CanProbe(rdd AS IRdd, records AS LONG, keys AS INT) AS LOGIC
        RETURN IsSparse(records, keys) .AND. SqlBitmapAccess.SupportsCdxProbes(rdd, records)

    INTERNAL STATIC METHOD TryNormalize(rdd AS IRdd, field AS RddFieldInfo, order AS LONG, ;
        value AS USUAL, normalized OUT OBJECT) AS LOGIC
        normalized := NULL
        RETURN !value:IsNull .AND. !SqlKeySemantics.IsMinimumDate(value) .AND. ;
            (field:FieldType != DbFieldType.Number .OR. QueryOptimizer.IsExactNumber((REAL8)value)) .AND. ;
            QueryOptimizer.TryPrepareEqualitySeekForField(rdd, field:Ordinal, (OBJECT)value, order, FALSE, ;
                OUT normalized) == SqlSeekValueStatus.Valid

    // Probe each distinct non-NULL key once. A failed trial must leave the hash usable.
    INTERNAL STATIC METHOD Collect(source AS ISqlKeySource, rdd AS IRdd, field AS RddFieldInfo, order AS LONG, ;
        limit AS LONG, rows AS List<LONG>, probes REF INT, firstOnly := FALSE AS LOGIC) AS LOGIC
        LOCAL collect := { recNo => rows:Add(recNo) } AS Action<LONG>
        VAR reverse := firstOnly .AND. SqlCdxProbe.IsDescendingOrder(rdd, order)
        TRY
            IF !source:TryGetKeys(OUT VAR keys)
                RETURN FALSE
            ENDIF
            FOREACH VAR key IN keys
                IF !TryNormalize(rdd, field, order, key[1], OUT VAR normalized)
                    RETURN FALSE
                ENDIF
                System.Threading.Interlocked.Increment(REF probes)
                IF firstOnly
                    IF !SqlWorkarea.Seek(rdd, normalized, FALSE, reverse)
                        RETURN FALSE
                    ENDIF
                    IF rdd:Found
                        IF SqlExpressionPlan.CompareValues(USUAL{rdd:GetValue(field:Ordinal)}, key[1], XTokenType.EQ) != SqlTriState.True
                            RETURN FALSE
                        ENDIF
                        rows:Add((LONG)rdd:RecNo)
                    ENDIF
                    LOOP
                ENDIF
                // The duplicate walk may reach EOF just after exceeding its traversal limit.
                IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(normalized, limit - rows:Count, collect, field:Name, field:Ordinal) .OR. ;
                   rows:Count > limit
                    RETURN FALSE
                ENDIF
            NEXT
        CATCH failure AS Exception
            IF SqlErrors.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN FALSE
        END TRY
        RETURN ValidateRecords(rdd, rows)

    // Every physical record must appear once, in scan order.
    INTERNAL STATIC METHOD ValidateRecords(rdd AS IRdd, rows AS List<LONG>) AS LOGIC
        rows:Sort()
        VAR previous := 0
        FOREACH VAR recNo IN rows
            IF recNo <= previous
                RETURN FALSE
            ENDIF
            previous := recNo
        NEXT
        RETURN previous <= rdd:RecCount
END CLASS

END NAMESPACE
