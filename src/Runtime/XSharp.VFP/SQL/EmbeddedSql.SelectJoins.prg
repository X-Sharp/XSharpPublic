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
using XSharp.RDD.Enums
using System.Collections.Generic
using System.IO
using System.Linq
using System.Text
using System.Text.RegularExpressions

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlSelectJoinPlan
    INTERNAL OnPredicates AS List<SqlExpressionPlan>
    INTERNAL HashCursor AS SqlHashJoinCursor

    INTERNAL CONSTRUCTOR(onPredicates AS List<SqlExpressionPlan>, hashCursor AS SqlHashJoinCursor)
        SELF:OnPredicates := onPredicates
        SELF:HashCursor := hashCursor
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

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
