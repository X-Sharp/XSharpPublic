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
    PRIVATE STATIC METHOD EvaluateLikeExpression(likeExpr AS SqlLikeExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>) AS RecordBitmap
        IF likeExpr == NULL .OR. likeExpr:IsNegated .OR. likeExpr:EscapeExpression != NULL .OR. ;
           likeExpr:ValueExpression == NULL .OR. likeExpr:PatternExpression == NULL
            RETURN NULL
        ENDIF

        IF !TryExtractOptimizableTarget(likeExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
            RETURN NULL
        ENDIF

        IF !SqlIndexInvariant.TryEvaluateIndexInvariant(likeExpr:PatternExpression, tableAliases, OUT VAR patternObj, OUT VAR patternIsNull) .OR. ;
           patternIsNull .OR. !(patternObj IS STRING VAR pattern)
            RETURN NULL
        ENDIF
        IF !TryExtractLikePrefix(pattern, OUT VAR prefix) .OR. !IsPrintableAscii(prefix)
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
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            IF meta:FieldType != "C" .OR. meta:NullableField .OR. meta:BinaryField
                RETURN NULL
            ENDIF

            VAR tagMatch := FindCandidateOrder(target:TableName, target, meta)
            IF tagMatch == NULL .OR. !SqlIndexHelper.IsMachineTagCollation(tagMatch:OrderNumber)
                RETURN NULL
            ENDIF

            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            IF prefix:Length > meta:FieldLength
                // A fixed-width C(FieldLength) value can never start with a longer prefix.
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                RecordTagMatchDiagnostic(tagMatch)
                RETURN result
            ENDIF

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
            RecordTagMatchDiagnostic(tagMatch)

            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC

            IF tagMatch:MatchKind != SqlIndexMatchKind.CompositePrefix .AND. prefix:Length == meta:FieldLength
                LOCAL eqField := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, target:FieldName, "") AS STRING
                IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(prefix, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    eqField)
                    RETURN NULL
                ENDIF
                RETURN result
            ENDIF

            LOCAL keyLen := IIF(tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix, tagMatch:KeySize, meta:FieldLength) AS INT
            IF !SqlIndexHelper.TryCollectPrefixRangeRecNos(prefix, keyLen, ;
                descending, meta:FieldPosition, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR scanned, BuildTagKeyReader(tagMatch))
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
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
