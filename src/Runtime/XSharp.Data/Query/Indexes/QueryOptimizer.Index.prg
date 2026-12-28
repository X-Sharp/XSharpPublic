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
    INTERNAL STATIC METHOD HasExactKey(tag AS SqlIndexTagMatch, fieldType AS STRING, length AS INT, nullable AS LOGIC) AS LOGIC
        IF tag == NULL .OR. tag:MatchKind != SqlIndexMatchKind.SimpleField
            RETURN FALSE
        ENDIF
        RETURN MatchesKeyType(tag:KeyType, tag:KeySize, fieldType, length, nullable)

    // Join discovery has already identified a simple field tag. Avoid parsing all open tags again.
    INTERNAL STATIC METHOD HasExactFieldKey(rdd AS IRdd, order AS LONG, field AS RddFieldInfo) AS LOGIC
        VAR keyType := Convert.ToInt32(rdd:OrderInfo(DBOI_KEYTYPE, DbOrderInfo{}{Order := order}))
        VAR keySize := Convert.ToInt32(rdd:OrderInfo(DBOI_KEYSIZE, DbOrderInfo{}{Order := order}))
        RETURN MatchesKeyType(keyType, keySize, field:FieldTypeStr, field:Length, field:Flags:HasFlag(DBFFieldFlags.Nullable))

    PRIVATE STATIC METHOD MatchesKeyType(keyType AS INT, keySize AS INT, fieldType AS STRING, length AS INT, nullable AS LOGIC) AS LOGIC
        VAR size := keySize - IIF(nullable, 1, 0)
        SWITCH fieldType
        CASE "I"
            RETURN length == 4 .AND. size == 4 .AND. keyType == (INT)__UsualType.Long
        CASE "D"
            RETURN size == 8 .AND. keyType == (INT)__UsualType.Date
        CASE "N"
            RETURN size == 8 .AND. keyType == (INT)__UsualType.Float .AND. RuntimeState.FloatDelta == 0
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD ExactKeyType(meta AS SqlIndexFieldMetadata, tag AS SqlIndexTagMatch) AS STRING
        RETURN IIF(!tag:TypedSeek .AND. HasExactKey(tag, meta:FieldType, meta:FieldLength, meta:NullableField), meta:FieldType, NULL)

    PRIVATE STATIC METHOD IsExactLiteral(fieldType AS STRING, expression AS SqlExpressionContext, value AS OBJECT) AS LOGIC
        IF fieldType == NULL
            RETURN FALSE
        ENDIF
        VAR literal := SqlExpressionAnalysis.IndexLiteral(expression, fieldType != "D")
        IF literal == NULL
            RETURN FALSE
        ENDIF
        IF fieldType == "D"
            VAR day := ToComparisonDateTime(value)
            RETURN literal:Token:Type == XTokenType.DATE_CONST .AND. day != DateTime.MinValue .AND. day == day:Date
        ENDIF
        IF literal:Token:Type != XTokenType.NUMERIC_CONST
            RETURN FALSE
        ENDIF
        IF fieldType == "I"
            RETURN value IS LONG
        ENDIF
        RETURN (value IS LONG VAR n .AND. n != 0) .OR. ;
            (value IS REAL8 VAR number .AND. IsExactNumber(number))

    // CDX distinguishes signed zero. From 2^53 adjacent integers can map to the same key.
    INTERNAL STATIC METHOD IsExactNumber(number AS REAL8) AS LOGIC
        RETURN number != 0 .AND. Math.Abs(number) < 9007199254740992.0

    PRIVATE STATIC METHOD RecordTagMatchDiagnostic(tagMatch AS SqlIndexTagMatch) AS VOID
        IF tagMatch == NULL
            RETURN
        ENDIF
        IF tagMatch:MatchKind == SqlIndexMatchKind.Expression
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.ExpressionIndexSeeks)
        ELSEIF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.CompositePrefixSeeks)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD BuildTagKeyReader(tagMatch AS SqlIndexTagMatch) AS Func<USUAL>
        IF tagMatch:MatchKind == SqlIndexMatchKind.SimpleField
            RETURN NULL
        ENDIF
        LOCAL cb := tagMatch:KeyCodeBlock AS ICodeblock
        IF cb != NULL
            RETURN { => (USUAL)cb:EvalBlock() }
        ENDIF
        LOCAL orderNum := tagMatch:OrderNumber AS LONG
        RETURN { => (USUAL)DbOrderInfo(DBOI_KEYVAL, "", orderNum) }

    PRIVATE STATIC METHOD FindCandidateOrder(tableName AS STRING, target AS SqlOptimizableTarget, ;
        meta AS SqlIndexFieldMetadata) AS SqlIndexTagMatch
        IF target:ExpressionOrder != NULL
            RETURN target:ExpressionOrder
        ENDIF
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        IF target:IsSimpleField .AND. !SqlIndexHelper.SupportsBinaryKeyOptimization(rdd)
            RETURN SqlIndexHelper.FindTypedOrder(rdd, meta:FieldPosition)
        ENDIF
        RETURN SqlIndexHelper.FindMatchingOrder(tableName, target:CanonicalExpression, ;
            target:IsSimpleField, target:ExpectedPrefixWidth, target:IsDeletedExpression, ;
            FALSE, !target:IsDeletedExpression .AND. SetDeleted())

    PRIVATE STATIC METHOD BitmapCollector(result AS RecordBitmap) AS Action<LONG>
        RETURN { recNo => result:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match) }

    PRIVATE STATIC METHOD CollectEquality(key AS OBJECT, fieldName AS STRING, tag AS SqlIndexTagMatch, ;
        descending AS LOGIC, records AS LONG, keyReader AS Func<USUAL>, collect AS Action<LONG>) AS LOGIC
        IF tag:MatchKind != SqlIndexMatchKind.CompositePrefix
            RETURN SqlIndexHelper.TryCollectEqualitySeekRecNos(key, records, collect, ;
                IIF(tag:MatchKind == SqlIndexMatchKind.SimpleField, fieldName, ""))
        ENDIF
        IF !SqlIndexHelper.TryCollectPrefixRangeRecNos((STRING)key, tag:KeySize, descending, 0, records, ;
            collect, OUT VAR scanned, keyReader)
            RETURN FALSE
        ENDIF
        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
        RETURN TRUE

    PRIVATE STATIC METHOD CollectNormalizedRange(result AS RecordBitmap, tag AS SqlIndexTagMatch, ;
        descending AS LOGIC, meta AS SqlIndexFieldMetadata, keyType AS STRING, keyReader AS Func<USUAL>, ;
        lower AS OBJECT, lowerInc AS LOGIC, upper AS OBJECT, upperInc AS LOGIC) AS RecordBitmap
        IF tag:MatchKind != SqlIndexMatchKind.CompositePrefix
            RETURN CollectRangeBitmap(result, descending, lower, lowerInc, upper, upperInc, ;
                meta:FieldType, meta:FieldPosition, keyType != NULL .AND. !meta:NullableField, keyReader)
        ENDIF
        IF lower != NULL .AND. upper != NULL
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
        ENDIF
        IF !SqlIndexHelper.TryCollectCompositePrefixRangeRecNos(lower != NULL, (STRING)lower, lowerInc, ;
            upper != NULL, (STRING)upper, upperInc, tag:PrefixWidth, tag:KeySize, descending, result:Length, ;
            keyReader, BitmapCollector(result), OUT VAR scanned)
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
        RETURN result

    INTERNAL STATIC METHOD CollectRangeBitmap(result AS RecordBitmap, descending AS LOGIC, ;
        lowerKey AS OBJECT, lowerInc AS LOGIC, upperKey AS OBJECT, upperInc AS LOGIC, ;
        fieldType AS STRING, fieldPos AS INT, nonNullableKey AS LOGIC, keyReader := NULL AS Func<USUAL>, ;
        upperPosition := 0 AS LONG) AS RecordBitmap
        LOCAL compare := NULL AS Func<USUAL, OBJECT, INT>
        IF lowerKey != NULL .AND. upperKey != NULL
            compare := BuildFieldToBoundComparer(fieldType)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
        ELSEIF nonNullableKey
            // A one-sided seek already establishes the boundary. No per-row NULL check remains.
            fieldPos := 0
        ENDIF
        VAR onMatch := BitmapCollector(result)
        LOCAL scanned AS LONG
        IF upperPosition > 0
            IF !SqlIndexHelper.CollectPositionedRange(RuntimeState.DataSession:CurrentWorkarea, IIF(descending, 1, -1), ;
                descending, result:Length, onMatch, OUT scanned) .OR. scanned != upperPosition
                RETURN NULL
            ENDIF
        ELSEIF !SqlIndexHelper.TryCollectRangeRecNos(lowerKey != NULL, lowerKey, lowerInc, upperKey != NULL, upperKey, ;
            upperInc, descending, fieldPos, result:Length, compare, onMatch, OUT scanned, keyReader)
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
        RETURN result

END CLASS

END NAMESPACE
