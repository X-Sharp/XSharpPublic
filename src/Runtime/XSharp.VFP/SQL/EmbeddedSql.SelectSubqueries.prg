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

INTERNAL CLASS SqlCorrelatedScalarMemo
    INTERNAL OuterValueCodeBlocks AS IList<CODEBLOCK>
    INTERNAL Values AS Dictionary<USUAL[],USUAL>

    INTERNAL CONSTRUCTOR(outerValueCodeBlocks AS IList<CODEBLOCK>)
        SELF:OuterValueCodeBlocks := outerValueCodeBlocks
        SELF:Values := Dictionary<USUAL[],USUAL>{SqlEqualityKeyComparer{}}
        RETURN
END CLASS

INTERNAL CLASS SqlCorrelatedInPlan
    PRIVATE _outerValueCodeBlock AS CODEBLOCK
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _innerValues AS Dictionary<USUAL[],Dictionary<USUAL[],BYTE>>
    PRIVATE _isNegated AS LOGIC

    INTERNAL CONSTRUCTOR(outerValueCodeBlock AS CODEBLOCK, outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        innerValues AS Dictionary<USUAL[],Dictionary<USUAL[],BYTE>>, isNegated AS LOGIC)
        SELF:_outerValueCodeBlock := outerValueCodeBlock
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_innerValues := innerValues
        SELF:_isNegated := isNegated
        RETURN

    INTERNAL METHOD Matches() AS LOGIC
        LOCAL outerValue := (USUAL)SELF:_outerValueCodeBlock:Eval() AS USUAL
        LOCAL found := FALSE AS LOGIC
        LOCAL outerKey := USUAL[]{SELF:_outerKeyCodeBlocks:Count} AS USUAL[]
        LOCAL hasNullKey := FALSE AS LOGIC
        FOR LOCAL keyIndex := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
            outerKey[keyIndex] := (USUAL)SELF:_outerKeyCodeBlocks[keyIndex-1]:Eval()
            IF outerKey[keyIndex]:IsNull
                hasNullKey := TRUE
                EXIT
            ENDIF
        NEXT
        IF !hasNullKey .AND. !outerValue:IsNull
            LOCAL innerSet AS Dictionary<USUAL[],BYTE>
            IF SELF:_innerValues:TryGetValue(outerKey, OUT innerSet)
                found := innerSet:ContainsKey(USUAL[]{outerValue})
            ENDIF
        ENDIF
        // A NULL correlation component makes the correlated equality return no
        // rows. NOT IN therefore complements the empty result set as before.
        RETURN IIF(SELF:_isNegated, !found, found)
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL
    INTERNAL STATIC METHOD PrepareDeleteInPredicate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING, candidateRows OUT List<LONG>) AS SqlExpressionPlan
        candidateRows := NULL
        IF ! (expression IS SqlSubqueryExpressionContext VAR inExpression) .OR. ;
           !inExpression:IsIn() .OR. inExpression:IsNegated
            THROW Error{"DELETE currently supports only a positive IN (SELECT ...) predicate"}
        ENDIF
        IF HasExternalSubqueryReference(inExpression:Subquery)
            THROW Error{"Correlated DELETE IN subqueries are not supported yet"}
        ENDIF

        PrepareSubqueryExpression(expression, aliases)
        VAR evaluationContext := SqlExpressionEvaluationContext{aliases}
        VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, evaluationContext)
        IF SqlOptimizationsEnabled() .AND. IsSafeMembershipRemainder(expression, aliases, FALSE)
            VAR candidate := FindMembershipCandidate(expression, aliases, tableName)
            IF candidate != NULL
                candidateRows := BuildMembershipCandidates(candidate, aliases, tableName)
            ENDIF
        ENDIF
        RETURN predicate

    PRIVATE STATIC METHOD IsCountOnlyProjection(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type == XTokenType.COUNT .OR. ;
                   aggregateExpression:FunctionToken:Type == XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsCountOnlyProjection(parenExpression:Expr)
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD PrepareSubqueryExpression(expression AS SqlExpressionContext, ;
        outerTableAliases := NULL AS Dictionary<STRING,STRING>, deferCorrelated := FALSE AS LOGIC, ;
        refreshCorrelated := FALSE AS LOGIC, ;
        scalarMemos := NULL AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR scalarQuery := scalarExpression:Subquery
            LOCAL scalarCorrelated := HasExternalSubqueryReference(scalarQuery) AS LOGIC
            IF refreshCorrelated .AND. !scalarCorrelated .AND. scalarExpression:IsPrepared
                RETURN
            ENDIF
            IF scalarCorrelated .AND. (outerTableAliases == NULL .OR. ;
               HasUnsupportedSubqueryCorrelation(scalarQuery, outerTableAliases))
                THROW Error{"Only references to the immediate outer query in a scalar subquery WHERE clause are supported"}
            ENDIF
            IF scalarQuery:SelectList:Count != 1
                THROW Error{"Scalar subquery must return exactly one column"}
            ENDIF
            IF scalarCorrelated .AND. deferCorrelated
                scalarExpression:Value := NULL
                IF scalarExpression:ResultFieldDefinition == NULL
                    scalarExpression:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery)
                ENDIF
                IF SqlOptimizationsEnabled() .AND. scalarMemos != NULL .AND. ;
                   !scalarMemos:ContainsKey(scalarExpression)
                    VAR deferredMemo := TryCreateCorrelatedScalarMemo(scalarQuery, outerTableAliases)
                    IF deferredMemo != NULL
                        scalarMemos[scalarExpression] := deferredMemo
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCachePlans)
                    ENDIF
                ENDIF
                scalarExpression:IsPrepared := TRUE
                RETURN
            ENDIF
            LOCAL scalarMemo := NULL AS SqlCorrelatedScalarMemo
            LOCAL scalarMemoKey := USUAL[]{1} AS USUAL[]
            LOCAL useScalarMemo := FALSE AS LOGIC
            IF scalarMemos != NULL
                useScalarMemo := scalarMemos:TryGetValue(scalarExpression, OUT scalarMemo)
            ENDIF
            IF useScalarMemo
                scalarMemoKey := USUAL[]{scalarMemo:OuterValueCodeBlocks:Count}
                LOCAL hasNullScalarKey := FALSE AS LOGIC
                FOR LOCAL keyIndex := 1 AS INT TO scalarMemo:OuterValueCodeBlocks:Count
                    scalarMemoKey[keyIndex] := (USUAL)scalarMemo:OuterValueCodeBlocks[keyIndex-1]:Eval()
                    IF scalarMemoKey[keyIndex]:IsNull
                        hasNullScalarKey := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF hasNullScalarKey
                    // A NULL equality key cannot match an inner row. An
                    // ungrouped COUNT therefore returns zero; other scalar
                    // queries with no matching row return NULL.
                    IF IsCountOnlyProjection(scalarQuery:SelectList[0])
                        scalarExpression:Value := 0
                    ELSE
                        scalarExpression:Value := NULL
                    ENDIF
                    scalarExpression:IsPrepared := TRUE
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                    RETURN
                ENDIF
                LOCAL memoValue AS USUAL
                IF scalarMemo:Values:TryGetValue(scalarMemoKey, OUT memoValue)
                    scalarExpression:Value := memoValue
                    scalarExpression:IsPrepared := TRUE
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
                    RETURN
                ENDIF
            ENDIF
            LOCAL scalarAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL savedScalarArea := VoDbGetSelect() AS DWORD
            LOCAL previousScalarTarget := scalarQuery:TargetCursor AS STRING
            LOCAL addedScalarAliases := List<STRING>{} AS List<STRING>
            scalarExpression:IsPrepared := FALSE
            TRY
                scalarQuery:TargetCursor := scalarAlias
                IF scalarCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !scalarQuery:TableAliases:ContainsKey(outerAlias:Key)
                            scalarQuery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedScalarAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
                ExecuteSelect(scalarQuery)
                IF !Used(scalarAlias) .OR. (scalarAlias)->FCount() != 1
                    THROW Error{"Scalar subquery must return exactly one column"}
                ENDIF
                scalarExpression:ResultFieldDefinition := (scalarAlias)->DbStruct()[1]
                (scalarAlias)->DbGoTop()
                scalarExpression:Value := NULL
                IF !(scalarAlias)->Eof()
                    scalarExpression:Value := (USUAL)(scalarAlias)->FieldGet(1)
                    (scalarAlias)->DbSkip(1)
                    IF !(scalarAlias)->Eof()
                        THROW Error{"Scalar subquery returned more than one record"}
                    ENDIF
                ENDIF
                scalarExpression:IsPrepared := TRUE
                IF useScalarMemo
                    scalarMemo:Values[scalarMemoKey] := scalarExpression:Value
                ENDIF
            FINALLY
                scalarQuery:TargetCursor := previousScalarTarget
                FOREACH VAR outerAlias IN addedScalarAliases
                    scalarQuery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(scalarAlias)
                    (scalarAlias)->DbCloseArea()
                ENDIF
                IF savedScalarArea > 0
                    DbSelectArea(savedScalarArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            VAR existsQuery := existsExpression:Subquery
            VAR existsAggregates := List<SqlAggregateExpressionContext>{}
            FOREACH VAR selectedExpression IN existsQuery:SelectList
                CollectAggregates(selectedExpression, existsAggregates)
            NEXT
            IF existsAggregates:Count > 0
                THROW Error{"Aggregate expressions in EXISTS subqueries are not supported"}
            ENDIF
            LOCAL existsCorrelated := HasExternalSubqueryReference(existsQuery) AS LOGIC
            IF refreshCorrelated .AND. !existsCorrelated .AND. existsExpression:IsPrepared
                RETURN
            ENDIF
            IF existsCorrelated .AND. (outerTableAliases == NULL .OR. ;
               HasUnsupportedSubqueryCorrelation(existsQuery, outerTableAliases))
                THROW Error{"Only references to the immediate outer query in an EXISTS subquery WHERE clause are supported"}
            ENDIF
            IF existsCorrelated .AND. deferCorrelated
                existsExpression:HasRows := FALSE
                existsExpression:IsPrepared := TRUE
                RETURN
            ENDIF
            LOCAL existsAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL savedExistsArea := VoDbGetSelect() AS DWORD
            LOCAL addedExistsAliases := List<STRING>{} AS List<STRING>
            LOCAL previousTarget := existsQuery:TargetCursor AS STRING
            existsExpression:IsPrepared := FALSE
            TRY
                existsQuery:TargetCursor := existsAlias
                IF existsCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !existsQuery:TableAliases:ContainsKey(outerAlias:Key)
                            existsQuery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedExistsAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
                ExecuteSelect(existsQuery)
                IF !Used(existsAlias)
                    THROW Error{"EXISTS subquery did not produce a result cursor"}
                ENDIF
                (existsAlias)->DbGoTop()
                existsExpression:HasRows := !(existsAlias)->Eof()
                existsExpression:IsPrepared := TRUE
            FINALLY
                existsQuery:TargetCursor := previousTarget
                FOREACH VAR outerAlias IN addedExistsAliases
                    existsQuery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(existsAlias)
                    (existsAlias)->DbCloseArea()
                ENDIF
                IF savedExistsArea > 0
                    DbSelectArea(savedExistsArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            VAR subquery := inExpression:Subquery
            LOCAL isCorrelated := HasExternalSubqueryReference(subquery) AS LOGIC
            IF refreshCorrelated .AND. !isCorrelated .AND. inExpression:IsPrepared
                RETURN
            ENDIF
            IF isCorrelated
                IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(subquery, outerTableAliases)
                    THROW Error{"Only references to the immediate outer query in an IN subquery WHERE clause are supported"}
                ENDIF
                IF deferCorrelated
                    inExpression:Values := List<USUAL>{}
                    inExpression:IsPrepared := TRUE
                    RETURN
                ENDIF
            ENDIF
            IF subquery:SelectList:Count != 1
                THROW Error{"IN subquery must return exactly one column"}
            ENDIF
            LOCAL alias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL previousInTarget := subquery:TargetCursor AS STRING
            subquery:TargetCursor := alias
            VAR savedArea := VoDbGetSelect()
            LOCAL addedOuterAliases := List<STRING>{} AS List<STRING>
            inExpression:IsPrepared := FALSE
            TRY
                // Correlated names are lexical references, not additional FROM
                // sources. Add their parent alias mappings only while resolving
                // and executing this inner SELECT.
                IF isCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !subquery:TableAliases:ContainsKey(outerAlias:Key)
                            subquery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedOuterAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                ExecuteSelect(subquery)
                IF !Used(alias)
                    THROW Error{"IN subquery did not produce a result cursor"}
                ENDIF
                IF (alias)->FCount() != 1
                    THROW Error{"IN subquery must return exactly one column"}
                ENDIF
                VAR values := List<USUAL>{}
                (alias)->DbGoTop()
                DO WHILE !(alias)->Eof()
                    values:Add((USUAL)(alias)->FieldGet(1))
                    (alias)->DbSkip(1)
                ENDDO
                inExpression:Values := values
                inExpression:IsPrepared := TRUE
            FINALLY
                subquery:TargetCursor := previousInTarget
                FOREACH VAR outerAlias IN addedOuterAliases
                    subquery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(alias)
                    (alias)->DbCloseArea()
                ENDIF
                IF savedArea > 0
                    DbSelectArea(savedArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR quantifiedExpression .AND. quantifiedExpression:IsQuantified()
            VAR quantifiedQuery := quantifiedExpression:Subquery
            LOCAL isQuantifiedCorrelated := HasExternalSubqueryReference(quantifiedQuery) AS LOGIC
            IF refreshCorrelated .AND. !isQuantifiedCorrelated .AND. quantifiedExpression:IsPrepared
                RETURN
            ENDIF
            IF isQuantifiedCorrelated
                IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(quantifiedQuery, outerTableAliases)
                    THROW Error{"Only references to the immediate outer query in a quantified subquery WHERE clause are supported"}
                ENDIF
                IF deferCorrelated
                    quantifiedExpression:Values := List<USUAL>{}
                    quantifiedExpression:IsPrepared := TRUE
                    RETURN
                ENDIF
            ENDIF
            IF quantifiedQuery:SelectList:Count != 1
                THROW Error{"Quantified subquery must return exactly one column"}
            ENDIF
            LOCAL quantifiedAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL previousQuantifiedTarget := quantifiedQuery:TargetCursor AS STRING
            quantifiedQuery:TargetCursor := quantifiedAlias
            VAR savedQuantifiedArea := VoDbGetSelect()
            LOCAL addedQuantifiedAliases := List<STRING>{} AS List<STRING>
            quantifiedExpression:IsPrepared := FALSE
            TRY
                IF isQuantifiedCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !quantifiedQuery:TableAliases:ContainsKey(outerAlias:Key)
                            quantifiedQuery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedQuantifiedAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                ExecuteSelect(quantifiedQuery)
                IF !Used(quantifiedAlias) .OR. (quantifiedAlias)->FCount() != 1
                    THROW Error{"Quantified subquery must return exactly one column"}
                ENDIF
                VAR quantifiedValues := List<USUAL>{}
                (quantifiedAlias)->DbGoTop()
                DO WHILE !(quantifiedAlias)->Eof()
                    quantifiedValues:Add((USUAL)(quantifiedAlias)->FieldGet(1))
                    (quantifiedAlias)->DbSkip(1)
                ENDDO
                quantifiedExpression:Values := quantifiedValues
                quantifiedExpression:IsPrepared := TRUE
            FINALLY
                quantifiedQuery:TargetCursor := previousQuantifiedTarget
                FOREACH VAR outerAlias IN addedQuantifiedAliases
                    quantifiedQuery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(quantifiedAlias)
                    (quantifiedAlias)->DbCloseArea()
                ENDIF
                IF savedQuantifiedArea > 0
                    DbSelectArea(savedQuantifiedArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlParenExpressionContext VAR parenExpression
            PrepareSubqueryExpression(parenExpression:Expr, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            PrepareSubqueryExpression(prefixExpression:Expr, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            PrepareSubqueryExpression(binaryExpression:Left, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
            PrepareSubqueryExpression(binaryExpression:Right, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                PrepareSubqueryExpression(child, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryCreateCorrelatedScalarMemo(subquery AS FoxSelectContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>) AS SqlCorrelatedScalarMemo
        IF subquery:SelectList:Count != 1 .OR. subquery:TableList:Count == 0 .OR. ;
           subquery:GroupByItems:Count != 0 .OR. ;
           subquery:HavingClause != NULL .OR. subquery:OrderByClause:Count != 0 .OR. ;
           subquery:UnionBranches:Count != 0 .OR. subquery:IsDistinct .OR. ;
           !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR residualWhere := ExtractCorrelatedKeyEqualities(subquery:WhereClause, ;
            subquery:TableAliases, outerTableAliases, correlationKeys)
        IF correlationKeys:Count < 1 .OR. ;
           (residualWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(residualWhere, subquery:TableAliases) .OR. ;
             ContainsInSubqueryExpression(residualWhere)))
            RETURN NULL
        ENDIF
        LOCAL outerValueCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
        FOREACH VAR keyPair IN correlationKeys
            VAR outerField := keyPair:OuterField
            LOCAL resolvedOuterTable := outerField:Table AS STRING
            outerTableAliases:TryGetValue(outerField:Table, OUT resolvedOuterTable)
            LOCAL resolvedInnerTable := keyPair:InnerField:Table AS STRING
            subquery:TableAliases:TryGetValue(keyPair:InnerField:Table, OUT resolvedInnerTable)
            IF !IsSqlEqualityKeyFieldType(HashJoinFieldType(resolvedOuterTable, outerField:Name)) .OR. ;
               !IsSqlEqualityKeyFieldType(HashJoinFieldType(resolvedInnerTable, keyPair:InnerField:Name))
                RETURN NULL
            ENDIF
            VAR outerValueCodeBlock := MCompile(outerField:ToResolvedString(outerTableAliases))
            IF outerValueCodeBlock == NULL
                RETURN NULL
            ENDIF
            outerValueCodeBlocks:Add(outerValueCodeBlock)
        NEXT
        RETURN SqlCorrelatedScalarMemo{outerValueCodeBlocks}

    PRIVATE STATIC METHOD HasCorrelatedInSubquery(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF HasExternalSubqueryReference(subqueryExpression:Subquery)
                IF HasUnsupportedSubqueryCorrelation(subqueryExpression:Subquery, tableAliases)
                    LOCAL subqueryKind := "subquery" AS STRING
                    IF subqueryExpression:IsScalar()
                        subqueryKind := "scalar subquery"
                    ELSEIF subqueryExpression:IsExists()
                        subqueryKind := "EXISTS subquery"
                    ELSEIF subqueryExpression:IsIn()
                        subqueryKind := "IN subquery"
                    ELSEIF subqueryExpression:IsQuantified()
                        subqueryKind := "quantified subquery"
                    ENDIF
                    THROW Error{"Only references to the immediate outer query in a " + subqueryKind + " WHERE clause are supported"}
                ENDIF
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasCorrelatedInSubquery(parenExpression:Expr, tableAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasCorrelatedInSubquery(prefixExpression:Expr, tableAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasCorrelatedInSubquery(binaryExpression:Left, tableAliases) .OR. ;
                   HasCorrelatedInSubquery(binaryExpression:Right, tableAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasCorrelatedInSubquery(child, tableAliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD HasUnsupportedSubqueryCorrelation(subquery AS FoxSelectContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        // This incremental implementation supports correlation only from the
        // subquery WHERE clause to aliases in its immediate parent SELECT.
        FOREACH VAR expression IN subquery:SelectList
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(subquery:HavingClause, subquery:TableAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN subquery:GroupByItems
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN subquery:Joins
            IF HasExternalSubqueryDependency(join:OnClause, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN subquery:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF subquery:UnionBranches:Count > 0
            RETURN TRUE
        ENDIF
        IF subquery:WhereClause == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR dependency IN subquery:WhereClause:GetTableDependencies(subquery:TableAliases)
            LOCAL isInnerTable := FALSE AS LOGIC
            FOREACH VAR innerTable IN subquery:TableAliases:Values
                IF innerTable:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                    isInnerTable := TRUE
                    EXIT
                ENDIF
            NEXT
            IF isInnerTable
                LOOP
            ENDIF
            IF !outerTableAliases:ContainsKey(dependency)
                LOCAL isOuterTable := FALSE AS LOGIC
                FOREACH VAR outerTable IN outerTableAliases:Values
                    IF outerTable:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                        isOuterTable := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF !isOuterTable
                    RETURN TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN FALSE

    // Validate lexical scopes before correlation aliases are temporarily added
    // to a subquery. Otherwise a grandparent can appear to be its parent.
    PRIVATE STATIC METHOD ContainsScalarSubquery(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           (subqueryExpression:IsScalar() .OR. subqueryExpression:IsQuantified())
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN ContainsScalarSubquery(paren:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsScalarSubquery(prefix:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsScalarSubquery(binary:Left) .OR. ContainsScalarSubquery(binary:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                IF ContainsScalarSubquery(item)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    // The direct IN renderer produces a WHERE-safe Boolean, where UNKNOWN is
    // false. Applying NOT to that value would incorrectly turn UNKNOWN into
    // true, so wrapped membership predicates must use the three-value evaluator.
    PRIVATE STATIC METHOD ContainsNegatedMembership(expression AS SqlExpressionContext, ;
        negated := FALSE AS LOGIC) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. subqueryExpression:IsIn()
            RETURN negated
        ELSEIF expression IS SqlInListExpressionContext
            RETURN negated
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsNegatedMembership(prefix:Expr, negated .OR. prefix:Op:Type == XTokenType.NOT)
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN ContainsNegatedMembership(paren:Expr, negated)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsNegatedMembership(binary:Left, negated) .OR. ;
                   ContainsNegatedMembership(binary:Right, negated)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                IF ContainsNegatedMembership(child, negated)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    // Only a positive conjunct can safely discard rows before the full WHERE.
    PRIVATE STATIC METHOD FindMembershipCandidate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING) AS SqlSubqueryExpressionContext
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN FindMembershipCandidate(paren:Expr, aliases, tableName)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression .AND. ;
               logicExpression:Op:Type == XTokenType.AND
            VAR candidate := FindMembershipCandidate(logicExpression:Left, aliases, tableName)
            IF candidate != NULL
                RETURN candidate
            ENDIF
            RETURN FindMembershipCandidate(logicExpression:Right, aliases, tableName)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            IF inExpression:Values == NULL .OR. HasExternalSubqueryReference(inExpression:Subquery) .OR. ;
               !(inExpression:ValueExpression IS SqlNameExpressionContext VAR field) .OR. ;
               String.IsNullOrEmpty(field:Table)
                RETURN NULL
            ENDIF
            LOCAL resolved := field:Table AS STRING
            IF aliases:ContainsKey(field:Table)
                resolved := aliases[field:Table]
            ENDIF
            IF String.Equals(resolved, tableName, StringComparison.OrdinalIgnoreCase)
                RETURN inExpression
            ENDIF
        ENDIF
        RETURN NULL

    // Pruning must not suppress a scalar cardinality error or a failure opening
    // a correlated source. Only admit correlated shapes whose execution is
    // known to be single-row (COUNT) or existence-only and uses open fields.
    PRIVATE STATIC METHOD IsSafeCorrelatedCandidate(query AS FoxSelectContext, ;
        outerAliases AS Dictionary<STRING,STRING>, scalar AS LOGIC) AS LOGIC
        IF query:TableList:Count != 1 .OR. query:SelectList:Count != 1 .OR. ;
           query:Joins:Count != 0 .OR. query:GroupByItems:Count != 0 .OR. ;
           query:HavingClause != NULL .OR. query:UnionBranches:Count != 0 .OR. ;
           query:OrderByClause:Count != 0 .OR. query:IsDistinct .OR. ;
           !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL innerTable := (STRING)query:TableList[0] AS STRING
        IF !Used(innerTable)
            RETURN FALSE
        ENDIF
        IF scalar
            IF !(query:SelectList[0] IS SqlAggregateExpressionContext VAR aggregate) .OR. ;
               !aggregate:IsStar .OR. ;
               aggregate:FunctionToken:Type != XTokenType.COUNT .AND. ;
               aggregate:FunctionToken:Type != XTokenType.CNT
                RETURN FALSE
            ENDIF
        ELSE
            IF !(query:SelectList[0] IS SqlNameExpressionContext VAR selected) .OR. ;
               String.IsNullOrEmpty(selected:Table) .OR. !query:TableAliases:ContainsKey(selected:Table) .OR. ;
               !String.Equals(query:TableAliases[selected:Table], innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               (innerTable)->FieldPos(selected:Name) == 0
                RETURN FALSE
            ENDIF
        ENDIF
        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR innerOnlyWhere := ExtractCorrelatedKeyEqualities(query:WhereClause, ;
            query:TableAliases, outerAliases, correlationKeys)
        IF correlationKeys:Count == 0 .OR. ;
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, query:TableAliases) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN FALSE
        ENDIF
        FOREACH VAR keyPair IN correlationKeys
            LOCAL innerKeyTable := keyPair:InnerField:Table AS STRING
            query:TableAliases:TryGetValue(keyPair:InnerField:Table, OUT innerKeyTable)
            LOCAL outerKeyTable := keyPair:OuterField:Table AS STRING
            outerAliases:TryGetValue(keyPair:OuterField:Table, OUT outerKeyTable)
            IF !String.Equals(innerKeyTable, innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               !Used(outerKeyTable) .OR. ;
               !SqlEqualityKeyFieldsCompatible(outerKeyTable, keyPair:OuterField:Name, ;
                                                innerKeyTable, keyPair:InnerField:Name)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD HasUnsafeCorrelatedCandidate(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsQuantified()
                RETURN TRUE
            ELSEIF subqueryExpression:IsScalar()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerAliases, TRUE)
            ELSEIF subqueryExpression:IsExists()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerAliases, FALSE)
            ELSEIF subqueryExpression:IsIn()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery)
            ENDIF
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN HasUnsafeCorrelatedCandidate(paren:Expr, outerAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN HasUnsafeCorrelatedCandidate(prefix:Expr, outerAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN HasUnsafeCorrelatedCandidate(binary:Left, outerAliases) .OR. ;
                   HasUnsafeCorrelatedCandidate(binary:Right, outerAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                IF HasUnsafeCorrelatedCandidate(item, outerAliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsSafeMembershipOperand(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN !HasExternalSubqueryReference(scalarExpression:Subquery) .OR. ;
                   IsSafeCorrelatedCandidate(scalarExpression:Subquery, outerAliases, TRUE)
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF String.IsNullOrEmpty(field:Table) .OR. !outerAliases:ContainsKey(field:Table)
                RETURN FALSE
            ENDIF
            VAR tableName := outerAliases[field:Table]
            RETURN Used(tableName) .AND. (tableName)->FieldPos(field:Name) > 0
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            VAR tokenType := literal:Token:Type
            RETURN tokenType == XTokenType.NUMERIC_CONST .OR. tokenType == XTokenType.STRING_CONST .OR. ;
                   tokenType == XTokenType.DATE_CONST .OR. tokenType == XTokenType.DATETIME_CONST .OR. ;
                   tokenType == XTokenType.TRUE_CONST .OR. tokenType == XTokenType.FALSE_CONST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsNumericMembershipOperand(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            // Deferred correlated values have not been read yet. Eligibility
            // already restricts them to COUNT(*), which is numeric.
            RETURN IsNil(scalarExpression:Value) .OR. scalarExpression:Value:IsNull .OR. scalarExpression:Value:IsNumeric
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF String.IsNullOrEmpty(field:Table) .OR. !outerAliases:ContainsKey(field:Table)
                RETURN FALSE
            ENDIF
            RETURN IsNumericSqlFieldType(HashJoinFieldType(outerAliases[field:Table], field:Name))
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            RETURN literal:Token:Type == XTokenType.NUMERIC_CONST
        ENDIF
        RETURN FALSE

    // Do not skip evaluation of volatile expressions or expressions that can
    // fail on rows rejected by the bitmap.
    PRIVATE STATIC METHOD IsSafeMembershipRemainder(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>, hasScalar AS LOGIC) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN IsSafeMembershipRemainder(paren:Expr, outerAliases, hasScalar)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            RETURN logicExpression:Op:Type == XTokenType.AND .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Left, outerAliases, hasScalar) .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Right, outerAliases, hasScalar)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            RETURN IsSafeMembershipOperand(comparison:Left, outerAliases) .AND. ;
                   IsSafeMembershipOperand(comparison:Right, outerAliases) .AND. ;
                   (!hasScalar .OR. (IsNumericMembershipOperand(comparison:Left, outerAliases) .AND. ;
                                     IsNumericMembershipOperand(comparison:Right, outerAliases)))
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            RETURN inExpression:Values != NULL .AND. !HasExternalSubqueryReference(inExpression:Subquery) .AND. ;
                   IsSafeMembershipOperand(inExpression:ValueExpression, outerAliases)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            RETURN !HasExternalSubqueryReference(existsExpression:Subquery) .OR. ;
                   IsSafeCorrelatedCandidate(existsExpression:Subquery, outerAliases, FALSE)
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD BuildMembershipCandidates(expression AS SqlSubqueryExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING) AS List<LONG>
        LOCAL selectedArea := VoDbGetSelect() AS DWORD
        LOCAL savedRecNo := (LONG)(tableName)->RecNo() AS LONG
        LOCAL wasBof := (tableName)->Bof() AS LOGIC
        LOCAL wasEof := (tableName)->Eof() AS LOGIC
        LOCAL candidates := NULL AS List<LONG>
        TRY
            VAR predicate := MCompile(expression:ToResolvedString(aliases))
            IF predicate == NULL
                RETURN NULL
            ENDIF
            VAR bitmap := RecordBitmap{}
            bitmap:Length := (LONG)(tableName)->RecCount()
            VAR visited := List<LONG>{}
            (tableName)->DbGoTop()
            DO WHILE !(tableName)->Eof()
                LOCAL recordNumber := (LONG)(tableName)->RecNo() AS LONG
                VAR matchValue := (USUAL)predicate:Eval()
                visited:Add(recordNumber)
                IF !IsNil(matchValue) .AND. !matchValue:IsNull .AND. (LOGIC)matchValue
                    bitmap:SetMatchState(recordNumber, RecordBitmap.RecordMatchState.Match)
                ENDIF
                (tableName)->DbSkip(1)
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
        CATCH AS Exception
            candidates := NULL
        FINALLY
            IF wasBof .AND. !wasEof
                (tableName)->DbGoTop()
                (tableName)->DbSkip(-1)
            ELSEIF wasEof
                (tableName)->DbGoBottom()
                (tableName)->DbSkip(1)
            ELSE
                DbGoto(savedRecNo, tableName)
            ENDIF
            IF selectedArea > 0
                DbSelectArea(selectedArea)
            ENDIF
        END TRY
        RETURN candidates

    // Candidate pruning must not skip or duplicate calls whose behavior may be
    // observable. Opaque macro expressions and function calls therefore keep
    // the full scan/recheck path, even when another conjunct is indexable.
    PRIVATE STATIC METHOD ContainsPotentiallyVolatileExpression(expression AS SqlExpressionContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ELSEIF expression IS SqlSimpleExpressionContext .OR. expression IS SqlFunctionCallExpressionContext .OR. ;
               expression IS SqlSubqueryExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR parenthesized
            RETURN ContainsPotentiallyVolatileExpression(parenthesized:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsPotentiallyVolatileExpression(prefix:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsPotentiallyVolatileExpression(binary:Left) .OR. ;
                   ContainsPotentiallyVolatileExpression(binary:Right)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN ContainsPotentiallyVolatileExpression(aggregate:Argument)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            IF ContainsPotentiallyVolatileExpression(inList:ValueExpression)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inList:Items
                IF ContainsPotentiallyVolatileExpression(item)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                IF ContainsPotentiallyVolatileExpression(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE
    END METHOD

    PRIVATE STATIC METHOD ValidateNestedSubqueries(expression AS SqlExpressionContext, ;
        parentAliases AS Dictionary<STRING,STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL child := NULL AS FoxSelectContext
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsIn() .OR. subqueryExpression:IsQuantified()
                ValidateNestedSubqueries(subqueryExpression:ValueExpression, parentAliases)
            ENDIF
            child := subqueryExpression:Subquery
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            ValidateNestedSubqueries(paren:Expr, parentAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            ValidateNestedSubqueries(prefix:Expr, parentAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            ValidateNestedSubqueries(binary:Left, parentAliases)
            ValidateNestedSubqueries(binary:Right, parentAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                ValidateNestedSubqueries(item, parentAliases)
            NEXT
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            FOREACH VAR argument IN functionCall:Exprs
                ValidateNestedSubqueries(argument, parentAliases)
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregate
            ValidateNestedSubqueries(aggregate:Argument, parentAliases)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            ValidateNestedSubqueries(inList:ValueExpression, parentAliases)
            FOREACH VAR item IN inList:Items
                ValidateNestedSubqueries(item, parentAliases)
            NEXT
        ENDIF
        IF child != NULL
            IF HasExternalSubqueryReference(child) .AND. HasUnsupportedSubqueryCorrelation(child, parentAliases)
                THROW Error{"Only references to the immediate outer query in a subquery WHERE clause are supported"}
            ENDIF
            ValidateSelectSubqueries(child)
        ENDIF
        RETURN

    // Keep the parser syntax-focused. VFP rejects logical special-function
    // results when used with arithmetic operators; validate that semantic
    // mismatch here before row execution so empty sources behave consistently.
    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmetic(query AS FoxSelectContext) AS VOID
        IF query == NULL
            RETURN
        ENDIF
        FOREACH VAR expression IN query:SelectList
            ValidateSpecialFunctionArithmeticExpression(expression)
        NEXT
        ValidateSpecialFunctionArithmeticExpression(query:WhereClause)
        ValidateSpecialFunctionArithmeticExpression(query:HavingClause)
        FOREACH VAR groupItem IN query:GroupByItems
            ValidateSpecialFunctionArithmeticExpression(groupItem)
        NEXT
        FOREACH VAR orderItem IN query:OrderByClause
            ValidateSpecialFunctionArithmeticExpression(orderItem:Expression)
        NEXT
        FOREACH VAR join IN query:Joins
            ValidateSpecialFunctionArithmeticExpression(join:OnClause)
        NEXT
        FOREACH VAR derivedTable IN query:DerivedTables
            ValidateSpecialFunctionArithmetic(derivedTable:Value)
        NEXT
        FOREACH VAR unionBranch IN query:UnionBranches
            ValidateSpecialFunctionArithmetic(unionBranch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmeticExpression(expression AS SqlExpressionContext) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlBinaryExpressionContext VAR binaryExpression
            IF IsArithmeticOperator(binaryExpression:Op:Type) .AND. ;
               (IsSpecialFunctionValue(binaryExpression:Left) .OR. ;
                IsSpecialFunctionValue(binaryExpression:Right))
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
            ValidateSpecialFunctionArithmeticExpression(binaryExpression:Left)
            ValidateSpecialFunctionArithmeticExpression(binaryExpression:Right)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF (prefixExpression:Op:Type == XTokenType.PLUS .OR. ;
                prefixExpression:Op:Type == XTokenType.MINUS) .AND. ;
               IsSpecialFunctionValue(prefixExpression:Expr)
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
            ValidateSpecialFunctionArithmeticExpression(prefixExpression:Expr)
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            ValidateSpecialFunctionArithmeticExpression(parenExpression:Expr)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            FOREACH VAR argument IN functionCall:Exprs
                ValidateSpecialFunctionArithmeticExpression(argument)
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            ValidateSpecialFunctionArithmeticExpression(aggregateExpression:Argument)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            ValidateSpecialFunctionArithmeticExpression(subqueryExpression:ValueExpression)
            ValidateSpecialFunctionArithmetic(subqueryExpression:Subquery)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            ValidateSpecialFunctionArithmeticExpression(inListExpression:ValueExpression)
            FOREACH VAR item IN inListExpression:Items
                ValidateSpecialFunctionArithmeticExpression(item)
            NEXT
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                ValidateSpecialFunctionArithmeticExpression(child)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IsSpecialFunctionValue(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSpecialFunctionValue(parenExpression:Expr)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall .AND. ;
               functionCall:FunctionToken != NULL
            RETURN functionCall:FunctionToken:Type == XTokenType.ISNULL .OR. ;
                   functionCall:FunctionToken:Type == XTokenType.INLIST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsArithmeticOperator(operatorType AS XTokenType) AS LOGIC
        RETURN operatorType == XTokenType.PLUS .OR. operatorType == XTokenType.MINUS .OR. ;
               operatorType == XTokenType.MULT .OR. operatorType == XTokenType.DIV .OR. ;
               operatorType == XTokenType.MOD .OR. operatorType == XTokenType.EXP

    PRIVATE STATIC METHOD ValidateSelectSubqueries(query AS FoxSelectContext) AS VOID
        ValidateSpecialFunctionArithmetic(query)
        FOREACH VAR derivedEntry IN query:DerivedTables
            IF HasExternalSubqueryReference(derivedEntry:Value)
                THROW Error{"Derived table subqueries cannot be correlated"}
            ENDIF
            ValidateSelectSubqueries(derivedEntry:Value)
        NEXT
        FOREACH VAR expression IN query:SelectList
            IF HasCorrelatedProjectionSubquery(expression) .AND. IsAggregateSelect(query)
                ValidateCorrelatedProjectionGrouping(expression, query)
            ENDIF
            ValidateNestedSubqueries(expression, query:TableAliases)
        NEXT
        ValidateNestedSubqueries(query:WhereClause, query:TableAliases)
        FOREACH VAR branch IN query:UnionBranches
            ValidateSelectSubqueries(branch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD HasCorrelatedProjectionSubquery(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN HasExternalSubqueryReference(scalarExpression:Subquery)
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasCorrelatedProjectionSubquery(parenExpression:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasCorrelatedProjectionSubquery(prefixExpression:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasCorrelatedProjectionSubquery(binaryExpression:Left) .OR. ;
                   HasCorrelatedProjectionSubquery(binaryExpression:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasCorrelatedProjectionSubquery(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsAggregateSelect(query AS FoxSelectContext) AS LOGIC
        IF query:GroupByItems:Count > 0
            RETURN TRUE
        ENDIF
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR expression IN query:SelectList
            CollectAggregates(expression, aggregates)
        NEXT
        CollectAggregates(query:HavingClause, aggregates)
        FOREACH VAR orderItem IN query:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT
        RETURN aggregates:Count > 0

    PRIVATE STATIC METHOD ValidateCorrelatedProjectionGrouping(expression AS SqlExpressionContext, ;
            parentQuery AS FoxSelectContext) AS VOID
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR subquery := scalarExpression:Subquery
            IF HasExternalSubqueryReference(subquery) .AND. ;
               HasUngroupedOuterReference(subquery:WhereClause, subquery:TableAliases, parentQuery)
                THROW Error{"Correlated scalar projection references must appear in GROUP BY"}
            ENDIF
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            ValidateCorrelatedProjectionGrouping(parenExpression:Expr, parentQuery)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            ValidateCorrelatedProjectionGrouping(prefixExpression:Expr, parentQuery)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            ValidateCorrelatedProjectionGrouping(binaryExpression:Left, parentQuery)
            ValidateCorrelatedProjectionGrouping(binaryExpression:Right, parentQuery)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                ValidateCorrelatedProjectionGrouping(child, parentQuery)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD HasUngroupedOuterReference(expression AS SqlExpressionContext, ;
            innerAliases AS Dictionary<STRING,STRING>, parentQuery AS FoxSelectContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            IF !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               !innerAliases:ContainsKey(nameExpression:Table) .AND. ;
               parentQuery:TableAliases:ContainsKey(nameExpression:Table)
                VAR resolvedReference := nameExpression:ToResolvedString(parentQuery:TableAliases)
                FOREACH VAR groupItem IN parentQuery:GroupByItems
                    VAR resolvedGroupExpression := ResolveGroupItem(groupItem, parentQuery)
                    VAR resolvedGroup := resolvedGroupExpression:ToResolvedString(parentQuery:TableAliases)
                    IF resolvedReference:Equals(resolvedGroup, StringComparison.OrdinalIgnoreCase)
                        RETURN FALSE
                    ENDIF
                NEXT
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasUngroupedOuterReference(parenExpression:Expr, innerAliases, parentQuery)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasUngroupedOuterReference(prefixExpression:Expr, innerAliases, parentQuery)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasUngroupedOuterReference(binaryExpression:Left, innerAliases, parentQuery) .OR. ;
                   HasUngroupedOuterReference(binaryExpression:Right, innerAliases, parentQuery)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN HasUngroupedOuterReference(aggregateExpression:Argument, innerAliases, parentQuery)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasUngroupedOuterReference(child, innerAliases, parentQuery)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF HasUngroupedOuterReference(inListExpression:ValueExpression, innerAliases, parentQuery)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF HasUngroupedOuterReference(item, innerAliases, parentQuery)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD TryCreateCorrelatedInPlan(inExpression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, outerTableName AS STRING) AS SqlCorrelatedInPlan
        VAR subquery := inExpression:Subquery
        IF !HasExternalSubqueryReference(subquery) .OR. ;
           HasUnsupportedSubqueryCorrelation(subquery, outerTableAliases) .OR. ;
           subquery:SelectList:Count != 1 .OR. subquery:TableList:Count != 1 .OR. ;
           subquery:Joins:Count != 0 .OR. subquery:GroupByItems:Count != 0 .OR. ;
           subquery:HavingClause != NULL .OR. subquery:OrderByClause:Count != 0 .OR. ;
           subquery:UnionBranches:Count != 0 .OR. subquery:IsDistinct .OR. ;
           !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        IF !(inExpression:ValueExpression IS SqlNameExpressionContext VAR outerValue) .OR. ;
           !(subquery:SelectList[0] IS SqlNameExpressionContext VAR innerValue) .OR. ;
           String.IsNullOrEmpty(outerValue:Table) .OR. String.IsNullOrEmpty(innerValue:Table)
            RETURN NULL
        ENDIF

        LOCAL resolvedOuterTable := outerValue:Table AS STRING
        outerTableAliases:TryGetValue(outerValue:Table, OUT resolvedOuterTable)
        IF !resolvedOuterTable:Equals(outerTableName, StringComparison.OrdinalIgnoreCase)
            RETURN NULL
        ENDIF
        LOCAL resolvedInnerTable := innerValue:Table AS STRING
        subquery:TableAliases:TryGetValue(innerValue:Table, OUT resolvedInnerTable)
        IF !resolvedInnerTable:Equals((STRING)subquery:TableList[0], StringComparison.OrdinalIgnoreCase)
            RETURN NULL
        ENDIF

        IF !SqlEqualityKeyFieldsCompatible(resolvedOuterTable, outerValue:Name, resolvedInnerTable, innerValue:Name)
            RETURN NULL
        ENDIF

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR innerOnlyWhere := ExtractCorrelatedKeyEqualities(subquery:WhereClause, ;
            subquery:TableAliases, outerTableAliases, correlationKeys)
        LOCAL hasMembershipCorrelation := FALSE AS LOGIC
        LOCAL outerKeyCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
        FOREACH VAR keyPair IN correlationKeys
            LOCAL pairOuterTable := keyPair:OuterField:Table AS STRING
            outerTableAliases:TryGetValue(keyPair:OuterField:Table, OUT pairOuterTable)
            LOCAL pairInnerTable := keyPair:InnerField:Table AS STRING
            subquery:TableAliases:TryGetValue(keyPair:InnerField:Table, OUT pairInnerTable)
            IF !SqlEqualityKeyFieldsCompatible(pairOuterTable, keyPair:OuterField:Name, ;
                                               pairInnerTable, keyPair:InnerField:Name)
                RETURN NULL
            ENDIF
            IF keyPair:OuterField:ToResolvedString(outerTableAliases):Equals( ;
               outerValue:ToResolvedString(outerTableAliases), StringComparison.OrdinalIgnoreCase) .AND. ;
               keyPair:InnerField:ToResolvedString(subquery:TableAliases):Equals( ;
               innerValue:ToResolvedString(subquery:TableAliases), StringComparison.OrdinalIgnoreCase)
                hasMembershipCorrelation := TRUE
            ENDIF
            VAR keyCodeBlock := MCompile(keyPair:OuterField:ToResolvedString(outerTableAliases))
            IF keyCodeBlock == NULL
                RETURN NULL
            ENDIF
            outerKeyCodeBlocks:Add(keyCodeBlock)
        NEXT
        IF correlationKeys:Count < 1 .OR. !hasMembershipCorrelation .OR. ;
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, subquery:TableAliases) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN NULL
        ENDIF

        VAR outerValueCodeBlock := MCompile(outerValue:ToResolvedString(outerTableAliases))
        IF outerValueCodeBlock == NULL
            RETURN NULL
        ENDIF

        LOCAL innerAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
        VAR innerSelect := CopySelectBranch(subquery, innerAlias)
        innerSelect:WhereClause := innerOnlyWhere
        VAR expandedSelectList := List<SqlExpressionContext>{}
        FOREACH VAR selectedExpression IN subquery:SelectList
            expandedSelectList:Add(selectedExpression)
        NEXT
        FOREACH VAR keyPair IN correlationKeys
            expandedSelectList:Add(keyPair:InnerField)
        NEXT
        innerSelect:SelectList := expandedSelectList
        LOCAL savedArea := VoDbGetSelect() AS DWORD
        VAR innerValueSet := Dictionary<USUAL[],BYTE>{SqlEqualityKeyComparer{}}
        VAR innerValues := Dictionary<USUAL[],Dictionary<USUAL[],BYTE>>{SqlEqualityKeyComparer{}}
        TRY
            ExecuteSelect(innerSelect)
            IF !Used(innerAlias)
                RETURN NULL
            ENDIF
            (innerAlias)->DbGoTop()
            DO WHILE !(innerAlias)->Eof()
                VAR value := (USUAL)(innerAlias)->FieldGet(1)
                VAR innerKey := USUAL[]{correlationKeys:Count}
                LOCAL hasNullKey := FALSE AS LOGIC
                FOR LOCAL keyIndex := 1 AS INT TO correlationKeys:Count
                    innerKey[keyIndex] := (USUAL)(innerAlias)->FieldGet(keyIndex + 1)
                    IF innerKey[keyIndex]:IsNull
                        hasNullKey := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF !hasNullKey .AND. !value:IsNull
                    IF !innerValues:TryGetValue(innerKey, OUT innerValueSet)
                        innerValueSet := Dictionary<USUAL[],BYTE>{SqlEqualityKeyComparer{}}
                        innerValues[innerKey] := innerValueSet
                    ENDIF
                    VAR valueKey := USUAL[]{value}
                    IF !innerValueSet:ContainsKey(valueKey)
                        innerValueSet[valueKey] := 0
                    ENDIF
                ENDIF
                (innerAlias)->DbSkip(1)
            ENDDO
        FINALLY
            IF Used(innerAlias)
                (innerAlias)->DbCloseArea()
            ENDIF
            IF savedArea > 0
                DbSelectArea(savedArea)
            ENDIF
        END TRY
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedInPlans)
        RETURN SqlCorrelatedInPlan{outerValueCodeBlock, outerKeyCodeBlocks, innerValues, inExpression:IsNegated}

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualities(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, outerAliases AS IDictionary<STRING,STRING>, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren .AND. paren:Expr IS SqlCompareExpressionContext
            VAR residual := ExtractCorrelatedKeyEqualities(paren:Expr, innerAliases, outerAliases, keys)
            IF residual == NULL
                RETURN NULL
            ENDIF
            RETURN SqlParenExpressionContext{} { Open := paren:Open, Expr := residual, Close := paren:Close }
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR logicExpression .AND. logicExpression:Op:Type == XTokenType.AND
            VAR leftResidual := ExtractCorrelatedKeyEqualities(logicExpression:Left, innerAliases, outerAliases, keys)
            VAR rightResidual := ExtractCorrelatedKeyEqualities(logicExpression:Right, innerAliases, outerAliases, keys)
            IF leftResidual == NULL
                RETURN rightResidual
            ELSEIF rightResidual == NULL
                RETURN leftResidual
            ENDIF
            RETURN SqlLogicExpressionContext{} { Left := leftResidual, Op := logicExpression:Op, Right := rightResidual }
        ENDIF
        IF expression IS SqlCompareExpressionContext VAR compare .AND. compare:Op:Type == XTokenType.EQ .AND. ;
           compare:Left IS SqlNameExpressionContext VAR leftField .AND. ;
           compare:Right IS SqlNameExpressionContext VAR rightField .AND. ;
           !String.IsNullOrEmpty(leftField:Table) .AND. !String.IsNullOrEmpty(rightField:Table)
            IF innerAliases:ContainsKey(leftField:Table) .AND. outerAliases:ContainsKey(rightField:Table)
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField})
                RETURN NULL
            ELSEIF innerAliases:ContainsKey(rightField:Table) .AND. outerAliases:ContainsKey(leftField:Table)
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField})
                RETURN NULL
            ENDIF
        ENDIF
        RETURN expression

    PRIVATE STATIC METHOD ContainsInSubqueryExpression(expression AS SqlExpressionContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN ContainsInSubqueryExpression(parenExpression:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN ContainsInSubqueryExpression(prefixExpression:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN ContainsInSubqueryExpression(binaryExpression:Left) .OR. ;
                   ContainsInSubqueryExpression(binaryExpression:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF ContainsInSubqueryExpression(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD HasExternalSubqueryReference(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR expression IN selectCtx:SelectList
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(selectCtx:WhereClause, selectCtx:TableAliases) .OR. ;
           HasExternalSubqueryDependency(selectCtx:HavingClause, selectCtx:TableAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN selectCtx:GroupByItems
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN selectCtx:Joins
            IF HasExternalSubqueryDependency(join:OnClause, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR branch IN selectCtx:UnionBranches
            IF HasExternalSubqueryReference(branch)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD HasExternalSubqueryDependency(expression AS SqlExpressionContext, ;
            aliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR dependency IN expression:GetTableDependencies(aliases)
            LOCAL found := FALSE AS LOGIC
            FOREACH VAR tableName IN aliases:Values
                IF tableName:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                    found := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !found
                RETURN TRUE
            ENDIF
        NEXT
        IF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasExternalSubqueryDependency(parenExpression:Expr, aliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasExternalSubqueryDependency(prefixExpression:Expr, aliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasExternalSubqueryDependency(binaryExpression:Left, aliases) .OR. ;
                   HasExternalSubqueryDependency(binaryExpression:Right, aliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasExternalSubqueryDependency(child, aliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN HasExternalSubqueryDependency(aggregateExpression:Argument, aliases)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF HasExternalSubqueryDependency(inListExpression:ValueExpression, aliases)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF HasExternalSubqueryDependency(item, aliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    /// Determine whether a SELECT projection may produce NULL. LEFT JOIN's
    /// temporary source copies already mark NULL-extended fields nullable, so
    /// this uses the same metadata path for preserved and optional sides.
    PRIVATE STATIC METHOD IsSelectProjectionNullable(expression AS SqlExpressionContext, ;
        selectCtx AS FoxSelectContext) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            RETURN IsSelectFieldNullable(nameExpression, selectCtx)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN TRUE
        ELSEIF expression IS SqlSubqueryExpressionContext VAR membershipNullableExpression .AND. membershipNullableExpression:IsIn()
            // IN can be unknown when the candidate or a subquery result is NULL.
            RETURN TRUE
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF IsSelectProjectionNullable(inListExpression:ValueExpression, selectCtx)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF IsSelectProjectionNullable(item, selectCtx)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type != XTokenType.COUNT .AND. ;
                   aggregateExpression:FunctionToken:Type != XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSelectProjectionNullable(parenExpression:Expr, selectCtx)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN IsSelectProjectionNullable(prefixExpression:Expr, selectCtx)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN IsSelectProjectionNullable(binaryExpression:Left, selectCtx) .OR. ;
                   IsSelectProjectionNullable(binaryExpression:Right, selectCtx)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL
                RETURN FALSE
            ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
                FOREACH VAR argument IN functionCall:Exprs
                    IF IsSelectProjectionNullable(argument, selectCtx)
                        RETURN TRUE
                    ENDIF
                NEXT
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF IsSelectProjectionNullable(child, selectCtx)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            RETURN literalExpression:Token:Type == XTokenType.NULL
        ELSEIF expression IS SqlSimpleExpressionContext
            // Opaque macro expressions have no parser-level nullability model.
            RETURN TRUE
        ENDIF
        // Subquery predicates and expression forms without established NULL
        // rules retain conservative nullable metadata.
        RETURN TRUE

    PRIVATE STATIC METHOD IsSelectFieldNullable(expression AS SqlNameExpressionContext, ;
        selectCtx AS FoxSelectContext) AS LOGIC
        LOCAL sourceTable := expression:Table AS STRING
        IF !String.IsNullOrEmpty(sourceTable)
            IF !selectCtx:TableAliases:TryGetValue(sourceTable, OUT VAR resolvedTable)
                resolvedTable := sourceTable
            ENDIF
            IF Used(resolvedTable)
                VAR fieldPos := (resolvedTable)->FieldPos(expression:Name)
                IF fieldPos > 0
                    VAR sourceStruct := (resolvedTable)->DbStruct()
                    RETURN (((LONG)sourceStruct[fieldPos][6] & (LONG)DBFFieldFlags.Nullable) != 0)
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL foundField := FALSE AS LOGIC
        LOCAL nullable := TRUE AS LOGIC
        FOREACH VAR tableName IN selectCtx:TableList
            LOCAL currentTable := (STRING)tableName AS STRING
            IF Used(currentTable)
                VAR fieldPos := (currentTable)->FieldPos(expression:Name)
                IF fieldPos > 0
                    IF foundField
                        // Ambiguous names are rejected by normal resolution;
                        // stay conservative if metadata is requested first.
                        RETURN TRUE
                    ENDIF
                    VAR sourceStruct := (currentTable)->DbStruct()
                    nullable := ((LONG)sourceStruct[fieldPos][6] & (LONG)DBFFieldFlags.Nullable) != 0
                    foundField := TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN IIF(foundField, nullable, TRUE)

    PRIVATE STATIC METHOD InferScalarProjectionFieldDefinition(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, ;
        derivedTables := NULL AS Dictionary<STRING,FoxSelectContext>) AS ARRAY
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN scalarExpression:ResultFieldDefinition
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN InferScalarProjectionFieldDefinition(parenExpression:Expr, aliases, derivedTables)
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            LOCAL derivedQuery AS FoxSelectContext
            IF derivedTables != NULL .AND. !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               derivedTables:TryGetValue(nameExpression:Table, OUT derivedQuery)
                // During parent SELECT execution the materialized derived
                // source is open and carries the authoritative expanded schema.
                LOCAL derivedSource := nameExpression:Table AS STRING
                IF !aliases:TryGetValue(nameExpression:Table, OUT derivedSource)
                    derivedSource := nameExpression:Table
                ENDIF
                IF Used(derivedSource)
                    VAR derivedFieldPosition := (derivedSource)->FieldPos(nameExpression:Name)
                    IF derivedFieldPosition > 0
                        RETURN (derivedSource)->DbStruct()[derivedFieldPosition]
                    ENDIF
                ENDIF
                RETURN InferDerivedTableFieldDefinition(derivedQuery, nameExpression:Name)
            ENDIF
            LOCAL sourceTable := nameExpression:Table AS STRING
            IF String.IsNullOrEmpty(sourceTable)
                FOREACH VAR tableAlias IN aliases
                    VAR candidateTable := tableAlias:Value
                    VAR fieldPosition := (candidateTable)->FieldPos(nameExpression:Name)
                    IF fieldPosition > 0
                        sourceTable := candidateTable
                        EXIT
                    ENDIF
                NEXT
            ELSE
                aliases:TryGetValue(sourceTable, OUT sourceTable)
            ENDIF
            IF !String.IsNullOrEmpty(sourceTable) .AND. Used(sourceTable)
                VAR fieldPosition := (sourceTable)->FieldPos(nameExpression:Name)
                IF fieldPosition > 0
                    RETURN (sourceTable)->DbStruct()[fieldPosition]
                ENDIF
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            VAR token := literalExpression:Token
            SWITCH token:Type
            CASE XTokenType.NUMERIC_CONST
                VAR numberText := token:Text:Trim()
                VAR decimalPoint := numberText:IndexOf(".")
                LOCAL numericWidth := numberText:Length AS INT
                LOCAL numericDecimals := 0 AS INT
                IF decimalPoint >= 0
                    numericDecimals := numberText:Length - decimalPoint - 1
                    numericWidth--
                ENDIF
                RETURN {NULL, "N", Math.Max(1, numericWidth), numericDecimals, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.STRING_CONST
                VAR stringText := token:Text
                IF stringText:Length >= 2 .AND. ;
                   ((stringText:StartsWith("'") .AND. stringText:EndsWith("'")) .OR. ;
                    (stringText:StartsWith(Chr(34)) .AND. stringText:EndsWith(Chr(34))))
                    stringText := stringText:Substring(1, stringText:Length - 2)
                ENDIF
                stringText := stringText:Replace("''", "'"):Replace(Chr(34) + Chr(34), Chr(34))
                RETURN {NULL, "C", Math.Min(254, Math.Max(1, stringText:Length)), 0, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.TRUE_CONST
            CASE XTokenType.FALSE_CONST
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATE_CONST
                RETURN {NULL, "D", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATETIME_CONST
                RETURN {NULL, "T", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            OTHERWISE
                RETURN NULL
            END SWITCH
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            IF aggregateExpression:FunctionToken:Type == XTokenType.COUNT .OR. ;
               aggregateExpression:FunctionToken:Type == XTokenType.CNT
                RETURN {NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF aggregateExpression:FunctionToken:Type == XTokenType.MIN .OR. ;
                   aggregateExpression:FunctionToken:Type == XTokenType.MAX
                IF aggregateExpression:Argument IS SqlNameExpressionContext
                    RETURN InferScalarProjectionFieldDefinition(aggregateExpression:Argument, aliases, derivedTables)
                ENDIF
            ELSE
                RETURN {NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlInListExpressionContext .OR. ;
               (expression IS SqlSubqueryExpressionContext VAR membershipSchemaExpression .AND. ;
                (membershipSchemaExpression:IsIn() .OR. membershipSchemaExpression:IsQuantified()))
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF prefixExpression:Op:Type == XTokenType.NOT
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN InferScalarProjectionFieldDefinition(prefixExpression:Expr, aliases, derivedTables)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL .OR. ;
               functionCall:FunctionToken:Type == XTokenType.INLIST
                // ExecuteSelectCore refines the nullable flag using the same
                // function rules and the active source schemas.
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN InferArithmeticFieldDefinition(binaryExpression, aliases, derivedTables)
        ELSEIF expression IS SqlCompositeExpressionContext
            // Chained comparison syntax is retained as a composite node.
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD InferArithmeticFieldDefinition(expression AS SqlBinaryExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>) AS ARRAY
        VAR leftDefinition := InferScalarProjectionFieldDefinition(expression:Left, aliases, derivedTables)
        VAR rightDefinition := InferScalarProjectionFieldDefinition(expression:Right, aliases, derivedTables)
        IF leftDefinition == NULL .OR. rightDefinition == NULL
            RETURN NULL
        ENDIF
        VAR leftType := ((STRING)leftDefinition[2]):ToUpperInvariant():Substring(0, 1)
        VAR rightType := ((STRING)rightDefinition[2]):ToUpperInvariant():Substring(0, 1)
        LOCAL leftNumeric := IsNumericSqlFieldType(leftType) AS LOGIC
        LOCAL rightNumeric := IsNumericSqlFieldType(rightType) AS LOGIC
        IF leftNumeric .AND. rightNumeric
            LOCAL leftWidth := (INT)leftDefinition[3] AS INT
            LOCAL rightWidth := (INT)rightDefinition[3] AS INT
            LOCAL leftDecimals := (INT)leftDefinition[4] AS INT
            LOCAL rightDecimals := (INT)rightDefinition[4] AS INT
            IF leftType == "I"
                leftWidth := 11
            ENDIF
            IF rightType == "I"
                rightWidth := 11
            ENDIF
            LOCAL numericWidth := Math.Max(leftWidth, rightWidth) AS INT
            LOCAL numericDecimals := Math.Max(leftDecimals, rightDecimals) AS INT
            IF (leftType != "N" .AND. leftType != "I") .OR. ;
               (rightType != "N" .AND. rightType != "I")
                RETURN {NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            IF expression:Op:Type == XTokenType.PLUS .OR. expression:Op:Type == XTokenType.MINUS
                numericWidth++
            ENDIF
            numericWidth := Math.Min(20, Math.Max(numericDecimals + 1, numericWidth))
            RETURN {NULL, "N", numericWidth, numericDecimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        IF leftType == "C" .AND. rightType == "C" .AND. expression:Op:Type == XTokenType.PLUS
            VAR characterLength := (INT)leftDefinition[3] + (INT)rightDefinition[3]
            RETURN {NULL, "C", Math.Min(254, Math.Max(1, characterLength)), 0, NULL, ;
                (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD InferDerivedTableFieldDefinition(query AS FoxSelectContext, fieldName AS STRING) AS ARRAY
        IF query == NULL .OR. query:SelectList == NULL .OR. query:SelectList:Count == 0
            RETURN NULL
        ENDIF
        FOREACH VAR projection IN query:SelectList
            IF projection IS SqlWildcardExpressionContext
                // The actual derived cursor has the expanded schema. Without
                // that source context, a wildcard cannot be inferred here.
                RETURN NULL
            ENDIF
        NEXT
        LOCAL projectionAliases := List<STRING>{} AS List<STRING>
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            IF query:FieldSelectionList != NULL .AND. i < query:FieldSelectionList:Count .AND. ;
               !String.IsNullOrWhiteSpace(query:FieldSelectionList[i]:Alias)
                projectionAliases:Add(query:FieldSelectionList[i]:Alias)
            ELSE
                projectionAliases:Add(NULL)
            ENDIF
        NEXT
        VAR outputNames := ResolveSelectProjectionNames(query:SelectList, projectionAliases)
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            VAR outputName := outputNames[i]
            IF outputName:Equals(fieldName, StringComparison.OrdinalIgnoreCase)
                RETURN InferScalarProjectionFieldDefinition(query:SelectList[i], ;
                    query:TableAliases, query:DerivedTables)
            ENDIF
        NEXT
        RETURN NULL

    PRIVATE STATIC METHOD InferCorrelatedScalarResultFieldDefinition(query AS FoxSelectContext) AS ARRAY
        IF query:SelectList:Count != 1
            RETURN NULL
        ENDIF
        LOCAL previousArea := VoDbGetSelect() AS DWORD
        LOCAL openedTables := List<STRING>{} AS List<STRING>
        TRY
            IF !OpenScalarInferenceTables(query, openedTables)
                RETURN NULL
            ENDIF
            RETURN InferScalarProjectionFieldDefinition(query:SelectList[0], ;
                query:TableAliases, query:DerivedTables)
        FINALLY
            FOREACH VAR tableName IN openedTables
                IF Used(tableName)
                    (tableName)->DbCloseArea()
                ENDIF
            NEXT
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    PRIVATE STATIC METHOD OpenScalarInferenceTables(query AS FoxSelectContext, ;
        openedTables AS IList<STRING>) AS LOGIC
        IF query == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            LOCAL derivedQuery AS FoxSelectContext
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(tableName, OUT derivedQuery)
                IF !OpenScalarInferenceTables(derivedQuery, openedTables)
                    RETURN FALSE
                ENDIF
            ELSEIF !Used(tableName)
                IF !FoxEmbeddedSQL.OpenArea(tableName)
                    RETURN FALSE
                ENDIF
                openedTables:Add(tableName)
            ENDIF
        NEXT
        RETURN TRUE

END CLASS

END NAMESPACE
