//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlCorrelatedScalarMemo
    INTERNAL OuterValueCodeBlocks AS IList<CODEBLOCK>
    INTERNAL Values AS Dictionary<USUAL[],USUAL>
    PRIVATE _probeKey AS USUAL[]

    INTERNAL CONSTRUCTOR(outerValueCodeBlocks AS IList<CODEBLOCK>)
        SELF:OuterValueCodeBlocks := outerValueCodeBlocks
        SELF:Values := Dictionary<USUAL[],USUAL>{SqlEqualityKeyComparer{}}
        SELF:_probeKey := USUAL[]{outerValueCodeBlocks:Count}
        RETURN

    INTERNAL METHOD EvaluateProbeKey(hasNullKey OUT LOGIC) AS USUAL[]
        hasNullKey := FALSE
        FOR LOCAL keyIndex := 1 AS INT TO SELF:OuterValueCodeBlocks:Count
            VAR value := (USUAL)SELF:OuterValueCodeBlocks[keyIndex - 1]:Eval()
            SELF:_probeKey[keyIndex] := value
            IF value:IsNull
                hasNullKey := TRUE
                EXIT
            ENDIF
        NEXT
        RETURN SELF:_probeKey

    INTERNAL METHOD StoreValue(probeKey AS USUAL[], value AS USUAL) AS VOID
        VAR storedKey := USUAL[]{probeKey:Length}
        FOR LOCAL i := 1 AS INT TO probeKey:Length
            storedKey[i] := probeKey[i]
        NEXT
        SELF:Values[storedKey] := value
        RETURN
END CLASS

INTERNAL CLASS SqlCorrelatedInPlan
    PRIVATE _outerValueCodeBlock AS CODEBLOCK
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _innerValues AS Dictionary<USUAL[],HashSet<USUAL>>
    PRIVATE _probeOuterKey AS USUAL[]
    PRIVATE _isNegated AS LOGIC

    INTERNAL CONSTRUCTOR(outerValueCodeBlock AS CODEBLOCK, outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        innerValues AS Dictionary<USUAL[],HashSet<USUAL>>, isNegated AS LOGIC)
        SELF:_outerValueCodeBlock := outerValueCodeBlock
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_innerValues := innerValues
        SELF:_probeOuterKey := USUAL[]{outerKeyCodeBlocks:Count}
        SELF:_isNegated := isNegated
        RETURN

    INTERNAL METHOD Matches() AS LOGIC
        LOCAL outerValue := (USUAL)SELF:_outerValueCodeBlock:Eval() AS USUAL
        LOCAL found := FALSE AS LOGIC
        LOCAL hasNullKey := FALSE AS LOGIC
        FOR LOCAL keyIndex := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
            VAR keyValue := (USUAL)SELF:_outerKeyCodeBlocks[keyIndex - 1]:Eval()
            SELF:_probeOuterKey[keyIndex] := keyValue
            IF keyValue:IsNull
                hasNullKey := TRUE
                EXIT
            ENDIF
        NEXT
        IF !hasNullKey .AND. !outerValue:IsNull
            LOCAL innerSet AS HashSet<USUAL>
            IF SELF:_innerValues:TryGetValue(SELF:_probeOuterKey, OUT innerSet)
                found := innerSet:Contains(outerValue)
            ENDIF
        ENDIF
        // A NULL correlation component makes the correlated equality return no
        // rows. NOT IN therefore complements the empty result set as before.
        RETURN IIF(SELF:_isNegated, !found, found)
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD ResolveScalarKeyFieldType(tableName AS STRING, fieldName AS STRING, ;
        derivedTables AS Dictionary<STRING,FoxSelectContext>) AS STRING
        IF Used(tableName)
            RETURN HashJoinFieldType(tableName, fieldName)
        ENDIF
        LOCAL derivedQuery AS FoxSelectContext
        IF derivedTables != NULL .AND. derivedTables:TryGetValue(tableName, OUT derivedQuery)
            VAR derivedField := InferDerivedTableFieldDefinition(derivedQuery, fieldName)
            IF derivedField != NULL .AND. derivedField:Length >= 2 .AND. derivedField[2] != NULL
                LOCAL descriptor := ((STRING)derivedField[2]):ToUpperInvariant() AS STRING
                IF descriptor:Length >= 1
                    RETURN descriptor:Substring(0, 1)
                ENDIF
            ENDIF
        ENDIF
        RETURN NULL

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
           ContainsPotentiallyVolatileExpression(subquery:SelectList[0]) .OR. ;
           (residualWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(residualWhere, subquery:TableAliases) .OR. ;
             ContainsInSubqueryExpression(residualWhere) .OR. ;
             ContainsPotentiallyVolatileExpression(residualWhere)))
            RETURN NULL
        ENDIF
        LOCAL outerValueCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
        FOREACH VAR keyPair IN correlationKeys
            VAR outerField := keyPair:OuterField
            LOCAL resolvedOuterTable := ResolveSourceTable(outerField:Table, outerTableAliases) AS STRING
            LOCAL resolvedInnerTable := ResolveSourceTable(keyPair:InnerField:Table, subquery:TableAliases) AS STRING
            IF !Used(resolvedOuterTable)
                RETURN NULL
            ENDIF
            VAR outerFieldType := HashJoinFieldType(resolvedOuterTable, outerField:Name)
            VAR innerFieldType := ResolveScalarKeyFieldType(resolvedInnerTable, keyPair:InnerField:Name, subquery:DerivedTables)
            IF !IsSqlEqualityKeyFieldType(outerFieldType) .OR. !IsSqlEqualityKeyFieldType(innerFieldType)
                RETURN NULL
            ENDIF
            VAR outerValueCodeBlock := MCompile(outerField:ToResolvedString(outerTableAliases))
            IF outerValueCodeBlock == NULL
                RETURN NULL
            ENDIF
            outerValueCodeBlocks:Add(outerValueCodeBlock)
        NEXT
        RETURN SqlCorrelatedScalarMemo{outerValueCodeBlocks}

    PRIVATE STATIC METHOD HasPreparedSubqueryValues(inExpression AS SqlSubqueryExpressionContext, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF subqueryResults != NULL
            LOCAL result AS SqlSubqueryResult
            RETURN subqueryResults:TryGet(inExpression, OUT result) .AND. result:Values != NULL
        ENDIF
        RETURN inExpression:Values != NULL

    PRIVATE STATIC METHOD TryGetPreparedScalarValue(scalarExpression AS SqlSubqueryExpressionContext, ;
        subqueryResults AS SqlSubqueryResultStore, scalarValue OUT USUAL) AS LOGIC
        IF subqueryResults != NULL
            LOCAL result AS SqlSubqueryResult
            IF subqueryResults:TryGet(scalarExpression, OUT result)
                scalarValue := result:Value
                RETURN TRUE
            ENDIF
            scalarValue := NIL
            RETURN FALSE
        ENDIF
        scalarValue := scalarExpression:Value
        RETURN TRUE

    // Only a positive conjunct can safely discard rows before the full WHERE.
    PRIVATE STATIC METHOD FindMembershipCandidate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS SqlSubqueryExpressionContext
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN FindMembershipCandidate(paren:Expr, aliases, tableName, subqueryResults)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression .AND. ;
               logicExpression:Op:Type == XTokenType.AND
            VAR candidate := FindMembershipCandidate(logicExpression:Left, aliases, tableName, subqueryResults)
            IF candidate != NULL
                RETURN candidate
            ENDIF
            RETURN FindMembershipCandidate(logicExpression:Right, aliases, tableName, subqueryResults)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            IF !HasPreparedSubqueryValues(inExpression, subqueryResults) .OR. ;
               HasExternalSubqueryReference(inExpression:Subquery, aliases) .OR. ;
               !(inExpression:ValueExpression IS SqlNameExpressionContext VAR field) .OR. ;
               String.IsNullOrEmpty(field:Table)
                RETURN NULL
            ENDIF
            LOCAL resolved := ResolveSourceTable(field:Table, aliases) AS STRING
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
               (aggregate:FunctionToken:Type != XTokenType.COUNT .AND. ;
                aggregate:FunctionToken:Type != XTokenType.CNT)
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
            LOCAL innerKeyTable := ResolveSourceTable(keyPair:InnerField:Table, query:TableAliases) AS STRING
            LOCAL outerKeyTable := ResolveSourceTable(keyPair:OuterField:Table, outerAliases) AS STRING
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
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsQuantified()
                RETURN TRUE
            ELSEIF subqueryExpression:IsScalar()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerAliases) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerAliases, TRUE)
            ELSEIF subqueryExpression:IsExists()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerAliases) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerAliases, FALSE)
            ELSEIF subqueryExpression:IsIn()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerAliases)
            ENDIF
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasUnsafeCorrelatedCandidate(child, outerAliases) })
        RETURN found

    PRIVATE STATIC METHOD IsSafeMembershipOperand(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN !HasExternalSubqueryReference(scalarExpression:Subquery, outerAliases) .OR. ;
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
        outerAliases AS Dictionary<STRING,STRING>, subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            // Deferred correlated values have not been read yet. Eligibility
            // already restricts them to COUNT(*), which is numeric.
            LOCAL scalarValue AS USUAL
            IF !TryGetPreparedScalarValue(scalarExpression, subqueryResults, OUT scalarValue)
                RETURN TRUE
            ENDIF
            RETURN IsNil(scalarValue) .OR. scalarValue:IsNull .OR. scalarValue:IsNumeric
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
        outerAliases AS Dictionary<STRING,STRING>, hasScalar AS LOGIC, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN IsSafeMembershipRemainder(paren:Expr, outerAliases, hasScalar, subqueryResults)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            RETURN logicExpression:Op:Type == XTokenType.AND .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Left, outerAliases, hasScalar, subqueryResults) .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Right, outerAliases, hasScalar, subqueryResults)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            RETURN IsSafeMembershipOperand(comparison:Left, outerAliases) .AND. ;
                   IsSafeMembershipOperand(comparison:Right, outerAliases) .AND. ;
                   (!hasScalar .OR. (IsNumericMembershipOperand(comparison:Left, outerAliases, subqueryResults) .AND. ;
                                     IsNumericMembershipOperand(comparison:Right, outerAliases, subqueryResults)))
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            RETURN HasPreparedSubqueryValues(inExpression, subqueryResults) .AND. ;
                   !HasExternalSubqueryReference(inExpression:Subquery, outerAliases) .AND. ;
                   IsSafeMembershipOperand(inExpression:ValueExpression, outerAliases)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            RETURN !HasExternalSubqueryReference(existsExpression:Subquery, outerAliases) .OR. ;
                   IsSafeCorrelatedCandidate(existsExpression:Subquery, outerAliases, FALSE)
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD BuildMembershipCandidates(expression AS SqlSubqueryExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS List<LONG>
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL savedRecNo := (LONG)(tableName)->RecNo() AS LONG
        LOCAL wasBof := (tableName)->Bof() AS LOGIC
        LOCAL wasEof := (tableName)->Eof() AS LOGIC
        LOCAL candidates := NULL AS List<LONG>
        TRY
            VAR evaluationContext := SqlExpressionEvaluationContext{aliases, NULL, subqueryResults}
            VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, evaluationContext)
            VAR bitmap := RecordBitmap{}
            bitmap:Length := (LONG)(tableName)->RecCount()
            VAR visited := List<LONG>{}
            (tableName)->DbGoTop()
            DO WHILE !(tableName)->Eof()
                LOCAL recordNumber := (LONG)(tableName)->RecNo() AS LONG
                visited:Add(recordNumber)
                IF predicate:Evaluate() == SqlTriState.True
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
            areaScope:Restore()
        END TRY
        RETURN candidates

    // Candidate pruning must not skip or duplicate calls whose behavior may be
    // observable. Opaque macro expressions and function calls therefore keep
    // the full scan/recheck path, even when another conjunct is indexable.
    PRIVATE STATIC METHOD ContainsPotentiallyVolatileExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsPotentiallyVolatileOperation
    END METHOD

    PRIVATE STATIC METHOD TryCreateCorrelatedInPlan(inExpression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, outerTableName AS STRING) AS SqlCorrelatedInPlan
        VAR subquery := inExpression:Subquery
        IF !HasExternalSubqueryReference(subquery, outerTableAliases) .OR. ;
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

        LOCAL resolvedOuterTable := ResolveSourceTable(outerValue:Table, outerTableAliases) AS STRING
        IF !resolvedOuterTable:Equals(outerTableName, StringComparison.OrdinalIgnoreCase)
            RETURN NULL
        ENDIF
        LOCAL resolvedInnerTable := ResolveSourceTable(innerValue:Table, subquery:TableAliases) AS STRING
        IF !resolvedInnerTable:Equals((STRING)subquery:TableList[0], StringComparison.OrdinalIgnoreCase)
            RETURN NULL
        ENDIF

        IF !Used(resolvedOuterTable) .OR. !Used(resolvedInnerTable)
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
            LOCAL pairOuterTable := ResolveSourceTable(keyPair:OuterField:Table, outerTableAliases) AS STRING
            LOCAL pairInnerTable := ResolveSourceTable(keyPair:InnerField:Table, subquery:TableAliases) AS STRING
            IF !Used(pairOuterTable) .OR. !Used(pairInnerTable) .OR. ;
               !SqlEqualityKeyFieldsCompatible(pairOuterTable, keyPair:OuterField:Name, ;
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
             ContainsPotentiallyVolatileExpression(innerOnlyWhere) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN NULL
        ENDIF

        VAR outerValueCodeBlock := MCompile(outerValue:ToResolvedString(outerTableAliases))
        IF outerValueCodeBlock == NULL
            RETURN NULL
        ENDIF

        LOCAL innerAlias := SqlTemporaryNames.NewAlias("SQ") AS STRING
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
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR innerValues := Dictionary<USUAL[],HashSet<USUAL>>{SqlEqualityKeyComparer{}}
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
                    LOCAL innerValueSet AS HashSet<USUAL>
                    IF !innerValues:TryGetValue(innerKey, OUT innerValueSet)
                        innerValueSet := HashSet<USUAL>{SqlEqualityValueComparer.Instance}
                        innerValues[innerKey] := innerValueSet
                    ENDIF
                    innerValueSet:Add(value)
                ENDIF
                (innerAlias)->DbSkip(1)
            ENDDO
        FINALLY
            SqlTableFiles.CloseAndDeleteCursor(innerAlias)
            areaScope:Restore()
        END TRY
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedInPlans)
        RETURN SqlCorrelatedInPlan{outerValueCodeBlock, outerKeyCodeBlocks, innerValues, inExpression:IsNegated}

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualities(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, outerAliases AS IDictionary<STRING,STRING>, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren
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
            IF innerAliases:ContainsKey(leftField:Table) .AND. !innerAliases:ContainsKey(rightField:Table) .AND. ;
               outerAliases:ContainsKey(rightField:Table)
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField})
                RETURN NULL
            ELSEIF innerAliases:ContainsKey(rightField:Table) .AND. !innerAliases:ContainsKey(leftField:Table) .AND. ;
                   outerAliases:ContainsKey(leftField:Table)
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField})
                RETURN NULL
            ENDIF
        ENDIF
        RETURN expression

    PRIVATE STATIC METHOD ContainsInSubqueryExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsSubquery

END CLASS
END NAMESPACE
