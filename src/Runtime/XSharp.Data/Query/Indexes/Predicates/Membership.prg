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
    PRIVATE STATIC METHOD EvaluateInListExpression(inExpr AS SqlInListExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        IF inExpr == NULL .OR. inExpr:IsNegated .OR. ;
           inExpr:ValueExpression == NULL .OR. inExpr:Items == NULL .OR. inExpr:Items:Count == 0
            RETURN NULL
        ENDIF

        IF !TryExtractOptimizableTarget(inExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
            RETURN NULL
        ENDIF

        VAR literalsOnly := TRUE
        VAR rawValues := OBJECT[]{inExpr:Items:Count}
        FOR VAR i := 1 TO rawValues:Length
            VAR unwrapped := SqlExpressionContext.Unwrap(inExpr:Items[i - 1])
            IF !SqlIndexInvariant.TryEvaluateIndexInvariant(unwrapped, tableAliases, OUT VAR evaluated, OUT VAR isNullVal)
                RETURN NULL
            ENDIF
            IF isNullVal
                // In a positive IN, a literal NULL can never contribute a match.
                literalsOnly := literalsOnly .AND. unwrapped IS SqlLiteralExpressionContext
                LOOP
            ENDIF
            rawValues[i] := evaluated
        NEXT

        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            VAR tagMatch := FindCandidateOrder(target:TableName, target, meta)
            IF tagMatch == NULL
                RETURN NULL
            ENDIF

            VAR keyType := ExactKeyType(meta, tagMatch)
            VAR uniqueSeekKeys := List<OBJECT>{rawValues:Length}
            VAR seenCanonical := HashSet<OBJECT>{}
            FOR VAR i := 1 TO rawValues:Length
                VAR rawVal := rawValues[i]
                IF rawVal == NULL
                    LOOP
                ENDIF
                literalsOnly := literalsOnly .AND. IsExactLiteral(keyType, inExpr:Items[i - 1], rawVal)
                LOCAL unusedInclusive := FALSE AS LOGIC
                VAR status := TryPrepareSeekValue(meta, rawVal, XTokenType.EQ, tagMatch:OrderNumber, ;
                    target:ExpressionOrder != NULL, OUT VAR normalizedKey, REF unusedInclusive, tagMatch:TypedSeek)
                IF status == SqlSeekValueStatus.Unsupported
                    RETURN NULL
                ELSEIF status == SqlSeekValueStatus.Impossible
                    LOOP
                ENDIF
                VAR canonicalKey := BuildCanonicalDedupeKey(meta:FieldType, normalizedKey)
                IF seenCanonical:Add(canonicalKey)
                    uniqueSeekKeys:Add(normalizedKey)
                ENDIF
            NEXT

            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            VAR keyReader := BuildTagKeyReader(tagMatch)
            VAR collect := BitmapCollector(result)

            FOREACH VAR seekKey IN uniqueSeekKeys
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                RecordTagMatchDiagnostic(tagMatch)
                IF !CollectEquality(seekKey, target:FieldName, tagMatch, descending, recordCount, keyReader, collect)
                    RETURN NULL
                ENDIF
            NEXT

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.InListSeeks)
            isExact := literalsOnly .AND. keyType != NULL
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
