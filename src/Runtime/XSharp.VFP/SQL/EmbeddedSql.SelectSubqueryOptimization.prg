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

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlCorrelatedKeyProbe
    PRIVATE _blocks AS IList<CODEBLOCK>
    PRIVATE _probeKey AS USUAL[]

    INTERNAL CONSTRUCTOR(blocks AS IList<CODEBLOCK>)
        SELF:_blocks := blocks
        SELF:_probeKey := USUAL[]{blocks:Count}
        RETURN

    INTERNAL METHOD EvaluateProbeKey(hasNullKey OUT LOGIC) AS USUAL[]
        hasNullKey := FALSE
        FOR LOCAL keyIndex := 1 AS INT TO SELF:_blocks:Count
            VAR value := (USUAL)SELF:_blocks[keyIndex - 1]:Eval()
            SELF:_probeKey[keyIndex] := value
            IF value:IsNull
                hasNullKey := TRUE
                EXIT
            ENDIF
        NEXT
        RETURN SELF:_probeKey

END CLASS

INTERNAL CLASS SqlCorrelatedScalarMemo
    INTERNAL Values AS Dictionary<USUAL[],USUAL>
    PRIVATE _probe AS SqlCorrelatedKeyProbe

    INTERNAL CONSTRUCTOR(outerValueCodeBlocks AS IList<CODEBLOCK>)
        SELF:Values := Dictionary<USUAL[],USUAL>{SqlEqualityKeyComparer{}}
        SELF:_probe := SqlCorrelatedKeyProbe{outerValueCodeBlocks}
        RETURN

    INTERNAL METHOD EvaluateProbeKey(hasNullKey OUT LOGIC) AS USUAL[]
        RETURN SELF:_probe:EvaluateProbeKey(OUT hasNullKey)

    INTERNAL METHOD StoreValue(probeKey AS USUAL[], value AS USUAL) AS VOID
        VAR storedKey := USUAL[]{probeKey:Length}
        FOR LOCAL i := 1 AS INT TO probeKey:Length
            storedKey[i] := probeKey[i]
        NEXT
        SELF:Values[storedKey] := value
        RETURN
END CLASS

INTERNAL INTERFACE ISqlCorrelatedWherePlan
    METHOD Matches() AS LOGIC
END INTERFACE

INTERNAL CLASS SqlCorrelatedInPlan IMPLEMENTS ISqlCorrelatedWherePlan
    PRIVATE _outerValueCodeBlock AS CODEBLOCK
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _innerValues AS Dictionary<USUAL[],HashSet<USUAL>>
    PRIVATE _isNegated AS LOGIC

    INTERNAL CONSTRUCTOR(outerValueCodeBlock AS CODEBLOCK, outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        innerValues AS Dictionary<USUAL[],HashSet<USUAL>>, isNegated AS LOGIC)
        SELF:_outerValueCodeBlock := outerValueCodeBlock
        SELF:_probe := SqlCorrelatedKeyProbe{outerKeyCodeBlocks}
        SELF:_innerValues := innerValues
        SELF:_isNegated := isNegated
        RETURN

    PUBLIC METHOD Matches() AS LOGIC
        LOCAL outerValue := (USUAL)SELF:_outerValueCodeBlock:Eval() AS USUAL
        LOCAL found := FALSE AS LOGIC
        VAR probeKey := SELF:_probe:EvaluateProbeKey(OUT VAR hasNullKey)
        IF !hasNullKey .AND. !outerValue:IsNull
            LOCAL innerSet AS HashSet<USUAL>
            IF SELF:_innerValues:TryGetValue(probeKey, OUT innerSet)
                found := innerSet:Contains(outerValue)
            ENDIF
        ENDIF
        // A NULL correlation component makes the correlated equality return no
        // rows. NOT IN therefore complements the empty result set as before.
        RETURN IIF(SELF:_isNegated, !found, found)
END CLASS

INTERNAL CLASS SqlCorrelatedExistsPlan IMPLEMENTS ISqlCorrelatedWherePlan
    PRIVATE _keys AS HashSet<USUAL[]>
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _negated AS LOGIC

    INTERNAL CONSTRUCTOR(keys AS HashSet<USUAL[]>, probe AS SqlCorrelatedKeyProbe, negated AS LOGIC)
        SELF:_keys := keys
        SELF:_probe := probe
        SELF:_negated := negated
        RETURN

    PUBLIC METHOD Matches() AS LOGIC
        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        VAR found := !hasNull .AND. SELF:_keys:Contains(key)
        RETURN found != SELF:_negated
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

    PRIVATE STATIC METHOD IsSimpleExistsQuery(query AS FoxSelectContext) AS LOGIC
        RETURN query:TableList:Count == 1 .AND. query:DerivedTables:Count == 0 .AND. ;
               query:Joins:Count == 0 .AND. query:GroupByItems:Count == 0 .AND. query:HavingClause == NULL .AND. ;
               query:OrderByClause:Count == 0 .AND. query:UnionBranches:Count == 0 .AND. !query:IsDistinct .AND. ;
               query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount) .AND. ;
               !query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery })

    PRIVATE STATIC METHOD ValidateExistsProjection(query AS FoxSelectContext) AS VOID
        VAR source := (STRING)query:TableList[0]
        FOREACH VAR item IN query:SelectList
            ValidateExistsProjectionExpression(item, query:TableAliases, source)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateExistsProjectionExpression(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, source AS STRING) AS VOID
        IF expression IS SqlNameExpressionContext VAR field .AND. !field:IsMemoryVariable(aliases)
            IF String.IsNullOrEmpty(field:Table)
                IF (source)->FieldPos(field:Name) == 0 .AND. !XSharp.MemVar.TryGet(field:Name, OUT VAR _)
                    THROW Error{"EXISTS projection column not found: " + field:Name}
                ENDIF
            ELSE
                VAR tableName := ResolveSourceTable(field:Table, aliases)
                IF !Used(tableName) .OR. (tableName)->FieldPos(field:Name) == 0
                    THROW Error{"EXISTS projection column not found: " + field:Name}
                ENDIF
            ENDIF
        ELSEIF expression IS SqlWildcardExpressionContext VAR wildcard .AND. ;
               !String.IsNullOrEmpty(wildcard:Table) .AND. !aliases:ContainsKey(wildcard:Table)
            THROW Error{"Invalid EXISTS projection alias: " + wildcard:Table}
        ENDIF
        expression:ForEachChild({ child => ValidateExistsProjectionExpression(child, aliases, source) })
        RETURN

    PRIVATE STATIC METHOD TryCreateCorrelatedWherePlan(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, outerTable AS STRING, allowNegatedIn AS LOGIC) AS ISqlCorrelatedWherePlan
        VAR root := UnwrapParens(expression)
        IF root IS SqlSubqueryExpressionContext VAR membership .AND. membership:IsIn() .AND. ;
           (allowNegatedIn .OR. !membership:IsNegated)
            RETURN TryCreateCorrelatedInPlan(membership, aliases, outerTable)
        ENDIF
        IF !RuntimeState.Optimize
            RETURN NULL
        ENDIF
        LOCAL negated := FALSE AS LOGIC
        IF root IS SqlPrefixExpressionContext VAR prefix .AND. ;
           (prefix:Op:Type == XTokenType.NOT .OR. prefix:Op:Type == XTokenType.EXCLAMATIONMARK)
            root := UnwrapParens(prefix:Expr)
            negated := TRUE
        ENDIF
        IF root IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            RETURN TryCreateCorrelatedExistsPlan(existsExpression:Subquery, aliases, outerTable, negated)
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD TryCreateCorrelatedExistsPlan(query AS FoxSelectContext, aliases AS Dictionary<STRING,STRING>, ;
        outerTable AS STRING, negated AS LOGIC) AS ISqlCorrelatedWherePlan
        IF !IsSimpleExistsQuery(query) .OR. !HasExternalSubqueryReference(query, aliases) .OR. ;
           HasUnsupportedSubqueryCorrelation(query, aliases)
            RETURN NULL
        ENDIF
        VAR innerTable := (STRING)query:TableList[0]
        IF !Used(innerTable) .OR. Select(innerTable) == Select(outerTable)
            RETURN NULL
        ENDIF
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR item IN query:SelectList
            CollectAggregates(item, aggregates)
        NEXT
        IF aggregates:Count > 0
            RETURN NULL
        ENDIF
        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        VAR remainder := ExtractCorrelatedKeyEqualities(query:WhereClause, query:TableAliases, aliases, keyPairs)
        IF keyPairs:Count == 0 .OR. HasExternalSubqueryDependency(remainder, query:TableAliases) .OR. ;
           ContainsPotentiallyVolatileExpression(remainder)
            RETURN NULL
        ENDIF

        VAR keyBlocks := BindCorrelatedKeyFields(keyPairs, query:TableAliases, aliases)
        IF keyBlocks == NULL
            RETURN NULL
        ENDIF
        ValidateExistsProjection(query)
        VAR resultAlias := SqlTemporaryNames.NewAlias("SQ")
        VAR keyQuery := CopySelectBranch(query, resultAlias)
        keyQuery:WhereClause := remainder
        keyQuery:SelectList := List<SqlExpressionContext>{keyPairs:Count}
        keyQuery:FieldSelectionList := NULL
        FOREACH VAR pair IN keyPairs
            keyQuery:SelectList:Add(pair:InnerField)
        NEXT
        VAR keys := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            ExecuteSelect(keyQuery)
            (resultAlias)->DbGoTop()
            DO WHILE !(resultAlias)->Eof()
                VAR key := USUAL[]{keyPairs:Count}
                LOCAL hasNull := FALSE AS LOGIC
                FOR LOCAL index := 1 AS INT TO keyPairs:Count
                    key[index] := (USUAL)(resultAlias)->FieldGet(index)
                    hasNull := hasNull .OR. key[index]:IsNull
                NEXT
                IF !hasNull
                    keys:Add(key)
                ENDIF
                (resultAlias)->DbSkip(1)
            ENDDO
        FINALLY
            SqlTableFiles.CloseAndDeleteCursor(resultAlias)
            areaScope:Restore()
        END TRY
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedExistsPlans)
        RETURN SqlCorrelatedExistsPlan{keys, SqlCorrelatedKeyProbe{keyBlocks}, negated}

    PRIVATE STATIC METHOD BindCorrelatedKeyFields(pairs AS IList<SqlEqualityKeyFieldPair>, ;
        innerAliases AS IDictionary<STRING,STRING>, outerAliases AS IDictionary<STRING,STRING>) AS List<CODEBLOCK>
        VAR blocks := List<CODEBLOCK>{pairs:Count}
        FOREACH VAR pair IN pairs
            VAR outerTable := ResolveSourceTable(pair:OuterField:Table, outerAliases)
            VAR innerTable := ResolveSourceTable(pair:InnerField:Table, innerAliases)
            IF !Used(outerTable) .OR. !Used(innerTable) .OR. ;
               !SqlEqualityKeyFieldsCompatible(outerTable, pair:OuterField:Name, innerTable, pair:InnerField:Name)
                RETURN NULL
            ENDIF
            VAR block := MCompile(pair:OuterField:ToResolvedString(outerAliases))
            IF block == NULL
                RETURN NULL
            ENDIF
            blocks:Add(block)
        NEXT
        RETURN blocks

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
        FOREACH VAR keyPair IN correlationKeys
            IF keyPair:OuterField:ToResolvedString(outerTableAliases):Equals( ;
               outerValue:ToResolvedString(outerTableAliases), StringComparison.OrdinalIgnoreCase) .AND. ;
               keyPair:InnerField:ToResolvedString(subquery:TableAliases):Equals( ;
               innerValue:ToResolvedString(subquery:TableAliases), StringComparison.OrdinalIgnoreCase)
                hasMembershipCorrelation := TRUE
                EXIT
            ENDIF
        NEXT
        IF correlationKeys:Count < 1 .OR. !hasMembershipCorrelation .OR. ;
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, subquery:TableAliases) .OR. ;
             ContainsPotentiallyVolatileExpression(innerOnlyWhere) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN NULL
        ENDIF

        VAR outerKeyCodeBlocks := BindCorrelatedKeyFields(correlationKeys, subquery:TableAliases, outerTableAliases)
        IF outerKeyCodeBlocks == NULL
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
