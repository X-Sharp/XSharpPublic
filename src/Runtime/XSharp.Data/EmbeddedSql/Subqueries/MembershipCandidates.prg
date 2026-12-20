//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD FindMembershipCandidate(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS SqlSubqueryExpressionContext
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN FindMembershipCandidate(paren:Expr, outerScope, tableName, subqueryResults)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression .AND. ;
               logicExpression:Op:Type == XTokenType.AND
            VAR candidate := FindMembershipCandidate(logicExpression:Left, outerScope, tableName, subqueryResults)
            IF candidate != NULL
                RETURN candidate
            ENDIF
            RETURN FindMembershipCandidate(logicExpression:Right, outerScope, tableName, subqueryResults)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            IF !HasPreparedSubqueryValues(inExpression, subqueryResults) .OR. ;
               HasExternalSubqueryReference(inExpression:Subquery, outerScope) .OR. ;
               !(inExpression:ValueExpression IS SqlNameExpressionContext VAR field) .OR. ;
               String.IsNullOrEmpty(field:Table)
                RETURN NULL
            ENDIF
            LOCAL resolved := ResolveSourceTable(field:Table, outerScope?:AliasScope) AS STRING
            IF String.Equals(resolved, tableName, StringComparison.OrdinalIgnoreCase)
                RETURN inExpression
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD BuildMembershipCandidates(expression AS SqlSubqueryExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS List<LONG>
        IF !SqlSubqueryPosition.TryEnter(tableName, OUT VAR position, OUT VAR tableRdd)
            RETURN NULL
        ENDIF
        LOCAL candidates := NULL AS List<LONG>
        TRY
            VAR evaluationContext := SqlExpressionEvaluationContext{aliases, NULL, subqueryResults}
            VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, evaluationContext)
            VAR bitmap := RecordBitmap{}
            bitmap:Length := (LONG)tableRdd:RecCount
            VAR visited := List<LONG>{}
            SqlWorkarea.GoTopChecked(tableRdd)
            DO WHILE !tableRdd:EoF
                LOCAL recordNumber := (LONG)tableRdd:RecNo AS LONG
                visited:Add(recordNumber)
                IF predicate:Evaluate() == SqlTriState.True
                    bitmap:SetMatchState(recordNumber, RecordBitmap.RecordMatchState.Match)
                ENDIF
                SqlWorkarea.SkipChecked(tableRdd, 1)
            ENDDO
            candidates := List<LONG>{}
            FOREACH VAR recordNumber IN visited
                IF bitmap:GetMatchState(recordNumber) == RecordBitmap.RecordMatchState.Match
                    candidates:Add(recordNumber)
                ENDIF
            NEXT
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MembershipBitmaps)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipCandidates, candidates:Count)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipScanned, visited:Count)
        CATCH failure AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            candidates := NULL
        FINALLY
            position:Restore(tableRdd)
        END TRY
        RETURN candidates

END CLASS
END NAMESPACE
