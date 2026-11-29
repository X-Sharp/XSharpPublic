//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using System.Collections.Generic

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlEqualityKeyFieldPair
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL InnerField AS SqlNameExpressionContext

    INTERNAL CONSTRUCTOR(outerField AS SqlNameExpressionContext, innerField AS SqlNameExpressionContext)
        SELF:OuterField := outerField
        SELF:InnerField := innerField
        RETURN
END CLASS

INTERNAL CLASS SqlSelectJoinPlan
    INTERNAL OnPredicates AS List<SqlExpressionPlan>
    INTERNAL HashCursor AS SqlHashJoinCursor

    INTERNAL CONSTRUCTOR(onPredicates AS List<SqlExpressionPlan>, hashCursor AS SqlHashJoinCursor)
        SELF:OnPredicates := onPredicates
        SELF:HashCursor := hashCursor
        RETURN
END CLASS

// Hashes the incoming source once, then probes it for each already-positioned
// left row. Values stored in the buckets are physical record numbers so the
// normal join executor can preserve the RDD's row identity and ordering.
INTERNAL CLASS SqlJoinHashLookup
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _buckets AS Dictionary<USUAL[],List<LONG>>

    INTERNAL CONSTRUCTOR(outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        buckets AS Dictionary<USUAL[],List<LONG>>)
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_buckets := buckets
        RETURN

    INTERNAL METHOD FindMatches() AS List<LONG>
        VAR key := USUAL[]{SELF:_outerKeyCodeBlocks:Count}
        FOR LOCAL i := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
            key[i] := (USUAL)SELF:_outerKeyCodeBlocks[i-1]:Eval()
            IF key[i]:IsNull
                RETURN List<LONG>{}
            ENDIF
        NEXT
        LOCAL matches AS List<LONG>
        IF SELF:_buckets:TryGetValue(key, OUT matches)
            RETURN matches
        ENDIF
        RETURN List<LONG>{}
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD HashJoinFieldType(tableName AS STRING, fieldName AS STRING) AS STRING
        VAR fieldPosition := (tableName)->FieldPos(fieldName)
        IF fieldPosition <= 0
            RETURN NULL
        ENDIF
        VAR structure := (tableName)->DbStruct()
        LOCAL descriptor := (STRING) structure[fieldPosition][2] AS STRING
        IF String.IsNullOrEmpty(descriptor)
            RETURN NULL
        ENDIF
        descriptor := descriptor:ToUpperInvariant()
        IF descriptor:Length == 1
            RETURN descriptor
        ENDIF
        // RddFieldInfo.FieldTypeFlags appends a colon and field flags.
        // Only nullability is needed here; other flags retain the fallback.
        IF descriptor:Length == 3 .AND. descriptor[1] == c':' .AND. descriptor[2] == c'0'
            RETURN descriptor:Substring(0, 1)
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsHashJoinFieldType(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF

        RETURN fieldType:Equals("N", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("I", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("B", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("F", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsFloatBackedSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN String.Equals(fieldType, "N", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "B", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "F", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsSqlEqualityKeyFieldType(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF
        // FLOAT equality can use SET FLOATDELTA, which is approximate and
        // cannot be represented by a stable hash key. Keep those predicates
        // on the baseline path whenever the setting is nonzero.
        IF IsFloatBackedSqlFieldType(fieldType) .AND. RuntimeState.FloatDelta != 0
            RETURN FALSE
        ENDIF
        IF IsHashJoinFieldType(fieldType)
            RETURN TRUE
        ENDIF
        RETURN fieldType:Equals("Y", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("C", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("D", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("T", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("L", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsNumericSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN IsSqlEqualityKeyFieldType(fieldType) .AND. ;
               (IsHashJoinFieldType(fieldType) .OR. ;
                String.Equals(fieldType, "Y", StringComparison.OrdinalIgnoreCase))

    PRIVATE STATIC METHOD SqlEqualityKeyFieldsCompatible(leftTable AS STRING, leftField AS STRING, ;
        rightTable AS STRING, rightField AS STRING) AS LOGIC
        VAR leftType := HashJoinFieldType(leftTable, leftField)
        VAR rightType := HashJoinFieldType(rightTable, rightField)
        IF !IsSqlEqualityKeyFieldType(leftType) .OR. !IsSqlEqualityKeyFieldType(rightType)
            RETURN FALSE
        ENDIF
        IF IsNumericSqlFieldType(leftType) .AND. IsNumericSqlFieldType(rightType)
            RETURN TRUE
        ENDIF
        IF !String.Equals(leftType, rightType, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF leftType == "C"
            VAR leftPosition := (leftTable)->FieldPos(leftField)
            VAR rightPosition := (rightTable)->FieldPos(rightField)
            VAR leftStructure := (leftTable)->DbStruct()
            VAR rightStructure := (rightTable)->DbStruct()
            RETURN leftStructure[leftPosition][3] == rightStructure[rightPosition][3]
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD FindHashJoinKeys(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTable AS STRING, innerTable AS STRING, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS VOID

        IF expression IS SqlParenExpressionContext VAR parenExpr
            FindHashJoinKeys(parenExpr:Expr, tableAliases, outerTable, innerTable, keys)
            RETURN
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr
            IF logicExpr:Op:Type == XTokenType.AND
                FindHashJoinKeys(logicExpr:Left, tableAliases, outerTable, innerTable, keys)
                FindHashJoinKeys(logicExpr:Right, tableAliases, outerTable, innerTable, keys)
            ENDIF
            RETURN
        ENDIF

        IF expression IS SqlCompareExpressionContext VAR compareExpr
            IF compareExpr:Op:Type != XTokenType.EQ .OR. ;
               compareExpr:Left IS NOT SqlNameExpressionContext .OR. ;
               compareExpr:Right IS NOT SqlNameExpressionContext
                RETURN
            ENDIF

            VAR leftName := (SqlNameExpressionContext) compareExpr:Left
            VAR rightName := (SqlNameExpressionContext) compareExpr:Right
            IF String.IsNullOrEmpty(leftName:Table) .OR. String.IsNullOrEmpty(rightName:Table)
                RETURN
            ENDIF

            VAR leftDependencies := leftName:GetTableDependencies(tableAliases)
            VAR rightDependencies := rightName:GetTableDependencies(tableAliases)
            IF leftDependencies:Count != 1 .OR. rightDependencies:Count != 1
                RETURN
            ENDIF

            IF leftDependencies[0]:Equals(outerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
               rightDependencies[0]:Equals(innerTable, StringComparison.OrdinalIgnoreCase)
                keys:Add(SqlEqualityKeyFieldPair{leftName, rightName})
            ELSEIF rightDependencies[0]:Equals(outerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                   leftDependencies[0]:Equals(innerTable, StringComparison.OrdinalIgnoreCase)
                keys:Add(SqlEqualityKeyFieldPair{rightName, leftName})
            ENDIF
        ENDIF
        RETURN

    // Build a lookup for an incoming source against one or more sources on
    // the left side of the current join step. Any failure leaves execution on
    // the ordinary nested-loop path.
    PRIVATE STATIC METHOD TryCreateJoinHashLookup(onClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING, innerRecords AS IList<LONG>) AS SqlJoinHashLookup
        IF !SqlOptimizationsEnabled() .OR. onClause == NULL .OR. ;
           ContainsPotentiallyVolatileExpression(onClause)
            RETURN NULL
        ENDIF

        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        FOREACH VAR outerTable IN outerTables
            FindHashJoinKeys(onClause, tableAliases, outerTable, innerTable, keyPairs)
        NEXT
        IF keyPairs:Count == 0
            RETURN NULL
        ENDIF

        VAR outerKeyCodeBlocks := List<CODEBLOCK>{}
        VAR innerKeyCodeBlocks := List<CODEBLOCK>{}
        FOREACH VAR pair IN keyPairs
            IF !SqlEqualityKeyFieldsCompatible(outerTableFor(pair, tableAliases), pair:OuterField:Name, ;
                                               innerTable, pair:InnerField:Name)
                RETURN NULL
            ENDIF
            VAR outerCode := MCompile(pair:OuterField:ToResolvedString(tableAliases))
            VAR innerCode := MCompile(pair:InnerField:ToResolvedString(tableAliases))
            IF outerCode == NULL .OR. innerCode == NULL
                RETURN NULL
            ENDIF
            outerKeyCodeBlocks:Add(outerCode)
            innerKeyCodeBlocks:Add(innerCode)
        NEXT

        VAR buckets := Dictionary<USUAL[],List<LONG>>{SqlEqualityKeyComparer{}}
        TRY
            FOREACH VAR recordNumber IN innerRecords
                DbGoto(recordNumber, innerTable)
                VAR key := USUAL[]{innerKeyCodeBlocks:Count}
                LOCAL hasNull := FALSE AS LOGIC
                FOR LOCAL i := 1 AS INT TO innerKeyCodeBlocks:Count
                    key[i] := (USUAL)innerKeyCodeBlocks[i-1]:Eval()
                    IF key[i]:IsNull
                        hasNull := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF hasNull
                    LOOP
                ENDIF
                IF buckets:TryGetValue(key, OUT VAR bucket)
                    bucket:Add(recordNumber)
                ELSE
                    VAR newBucket := List<LONG>{}
                    newBucket:Add(recordNumber)
                    buckets[key] := newBucket
                ENDIF
            NEXT
            RETURN SqlJoinHashLookup{outerKeyCodeBlocks, buckets}
        CATCH AS Exception
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD outerTableFor(pair AS SqlEqualityKeyFieldPair, ;
        tableAliases AS IDictionary<STRING,STRING>) AS STRING
        VAR dependencies := pair:OuterField:GetTableDependencies(tableAliases)
        IF dependencies:Count == 1
            RETURN dependencies[0]
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD PrepareSelectJoinPlan(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        evaluationContext AS SqlExpressionEvaluationContext) AS SqlSelectJoinPlan
        VAR onPredicates := List<SqlExpressionPlan>{}
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Inner .OR. joinContext:Kind == FoxSelectJoinKind.Left
                PrepareSubqueryExpression(joinContext:OnClause, selectCtx:TableAliases)
                VAR predicate := SqlExpressionExecutor.CompileValue( ;
                    joinContext:OnClause, evaluationContext)
                onPredicates:Add(predicate)
            ENDIF
        NEXT

        LOCAL hashCursor := NULL AS SqlHashJoinCursor
        // Build candidate pairs only for the existing narrow two-table equijoin shape.
        // The complete ON predicate remains in OnPredicates and is checked per pair.
        IF SqlOptimizationsEnabled() .AND. tableNames:Count == 2 .AND. selectCtx:Joins:Count == 1 .AND. ;
           selectCtx:Joins[0]:Kind == FoxSelectJoinKind.Inner .AND. ;
           !ContainsPotentiallyVolatileExpression(selectCtx:Joins[0]:OnClause) .AND. ;
           !((STRING)tableNames[1]):Equals((STRING)tableNames[2], StringComparison.OrdinalIgnoreCase)
            VAR outerTable := (STRING)tableNames[1]
            VAR innerTable := (STRING)tableNames[2]
            VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
            FindHashJoinKeys(selectCtx:Joins[0]:OnClause, selectCtx:TableAliases, outerTable, innerTable, keyPairs)
            IF keyPairs:Count > 0
                LOCAL outerKeyCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
                LOCAL innerKeyCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
                LOCAL compatible := TRUE AS LOGIC
                FOREACH VAR keyPair IN keyPairs
                    IF !SqlEqualityKeyFieldsCompatible(outerTable, keyPair:OuterField:Name, innerTable, keyPair:InnerField:Name)
                        compatible := FALSE
                        EXIT
                    ENDIF
                    VAR outerKeyCodeBlock := MCompile(keyPair:OuterField:ToResolvedString(selectCtx:TableAliases))
                    VAR innerKeyCodeBlock := MCompile(keyPair:InnerField:ToResolvedString(selectCtx:TableAliases))
                    IF outerKeyCodeBlock == NULL .OR. innerKeyCodeBlock == NULL
                        compatible := FALSE
                        EXIT
                    ENDIF
                    outerKeyCodeBlocks:Add(outerKeyCodeBlock)
                    innerKeyCodeBlocks:Add(innerKeyCodeBlock)
                NEXT
                IF compatible
                    VAR comparer := SqlEqualityKeyComparer{}
                    VAR keyBuckets := Dictionary<USUAL[],List<LONG>>{comparer}
                    TRY
                        (innerTable)->DbGoTop()
                        DO WHILE !(innerTable)->Eof()
                            VAR keyValue := USUAL[]{innerKeyCodeBlocks:Count}
                            LOCAL hasNullKey := FALSE AS LOGIC
                            FOR LOCAL keyIndex := 1 AS INT TO innerKeyCodeBlocks:Count
                                keyValue[keyIndex] := (USUAL)innerKeyCodeBlocks[keyIndex-1]:Eval()
                                IF keyValue[keyIndex]:IsNull
                                    hasNullKey := TRUE
                                    EXIT
                                ENDIF
                            NEXT
                            IF !hasNullKey
                                VAR innerRecNo := (LONG)(innerTable)->RecNo()
                                IF keyBuckets:ContainsKey(keyValue)
                                    keyBuckets[keyValue]:Add(innerRecNo)
                                ELSE
                                    VAR bucket := List<LONG>{}
                                    bucket:Add(innerRecNo)
                                    keyBuckets[keyValue] := bucket
                                ENDIF
                            ENDIF
                            (innerTable)->DbSkip(1)
                        ENDDO

                        hashCursor := SqlHashJoinCursor{outerTable, outerKeyCodeBlocks, keyBuckets}
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
                    CATCH AS Exception
                        hashCursor := NULL
                    END TRY
                ENDIF
            ENDIF
        ENDIF
        RETURN SqlSelectJoinPlan{onPredicates, hashCursor}

END CLASS
END NAMESPACE
