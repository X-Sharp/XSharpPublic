//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Sql
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    PRIVATE STATIC METHOD EvaluateDeletedExpression(target AS SqlOptimizableTarget, expectedDeleted AS LOGIC, ;
        recordCount AS LONG) AS RecordBitmap
        IF target == NULL .OR. !target:IsDeletedExpression
            RETURN NULL
        ENDIF
        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF
        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(target:TableName, "DELETED()", ;
                FALSE, 1, TRUE, FALSE, FALSE) AS SqlIndexTagMatch
            IF tagMatch == NULL
                RETURN NULL
            ENDIF
            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF
            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            RecordTagMatchDiagnostic(tagMatch)
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(expectedDeleted, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) })
                RETURN NULL
            ENDIF
            RETURN result
        CATCH ex AS Exception
            IF !scope:CanDecline(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateIsNullExpression(isNullExpr AS SqlIsNullExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        IF isNullExpr == NULL .OR. isNullExpr:IsNegated .OR. isNullExpr:Expr == NULL
            RETURN NULL
        ENDIF
        IF !TryExtractSingleTableField(isNullExpr:Expr, tableAliases, OUT VAR tableName, OUT VAR fieldName)
            RETURN NULL
        ENDIF
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT VAR scope)
            RETURN NULL
        ENDIF
        TRY
            IF !TryGetIndexFieldMetadata(fieldName, OUT VAR meta)
                RETURN NULL
            ENDIF
            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            // Non-nullable DBF columns can never contain NULL values.
            IF !meta:NullableField
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.NullIndexScans)
                isExact := TRUE
                RETURN result
            ENDIF
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(tableName, fieldName:ToUpperInvariant(), ;
                TRUE, 0, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL .OR. tagMatch:MatchKind != SqlIndexMatchKind.SimpleField
                RETURN NULL
            ENDIF
            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            IF !SqlIndexHelper.TryCollectNullRecNos(descending, meta:FieldPosition, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR scanned)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.NullIndexScans)
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
            isExact := TRUE
            RETURN result
        CATCH ex AS Exception
            IF !scope:CanDecline(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY
END CLASS

END NAMESPACE
