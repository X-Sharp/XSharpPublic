//
// Copyright (c) XSharp B.V. All Rights Reserved.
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

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlEqualityKeyFieldPair
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL InnerField AS SqlNameExpressionContext
    INTERNAL OuterTable AS STRING
    INTERNAL InnerTable AS STRING

    INTERNAL CONSTRUCTOR(outerField AS SqlNameExpressionContext, innerField AS SqlNameExpressionContext, ;
        outerTable := NULL AS STRING, innerTable := NULL AS STRING)
        SELF:OuterTable := outerTable
        SELF:InnerTable := innerTable
        SELF:OuterField := outerField
        SELF:InnerField := innerField
        RETURN

    INTERNAL PROPERTY Compatible AS LOGIC GET SqlKeySemantics.FieldsCompatible( ;
        SELF:OuterTable, SELF:OuterField:Name, SELF:InnerTable, SELF:InnerField:Name)
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD StableJoinKeySource(table AS STRING) AS LOGIC
        VAR rdd := SqlWorkarea.TryGetRdd(table)
        RETURN SqlSourceStability.HasStableFields(rdd) .AND. SqlSourceStability.IsStableFieldSource(rdd, FALSE)

    // Only the hash key may omit a comparison. The predicate still checks every candidate.
    PRIVATE STATIC METHOD PrepareHashJoinKeys(keys REF List<SqlEqualityKeyFieldPair>, requireComplete := FALSE AS LOGIC) AS LOGIC
        VAR original := keys
        FOR VAR i := keys:Count - 1 DOWNTO 0
            VAR pair := keys[i]
            IF pair:Compatible
                LOOP
            ENDIF
            IF requireComplete .OR. keys:Count == 1 .OR. !StableJoinKeySource(pair:OuterTable) .OR. !StableJoinKeySource(pair:InnerTable)
                RETURN FALSE
            ENDIF
            VAR left := SqlKeySemantics.FieldType(pair:OuterTable, pair:OuterField:Name)
            VAR right := SqlKeySemantics.FieldType(pair:InnerTable, pair:InnerField:Name)
            VAR textPair := left == right .AND. (left == "C" .OR. left == "V")
            IF !textPair .AND. !(SqlKeySemantics.IsNumeric(left) .AND. SqlKeySemantics.IsNumeric(right) .AND. !SqlKeySemantics.IsCurrencyFloatPair(left, right))
                RETURN FALSE
            ENDIF
            IF keys == original
                // The original list can still be needed for an index fallback.
                keys := List<SqlEqualityKeyFieldPair>{original}
            ENDIF
            keys:RemoveAt(i)
        NEXT
        RETURN keys:Count > 0

    // Match only the operands. Joins and correlated subqueries have different scope rules.
    INTERNAL STATIC METHOD TryGetEqualityFields(expression AS SqlExpressionContext, ;
        leftField OUT SqlNameExpressionContext, rightField OUT SqlNameExpressionContext, extended OUT LOGIC) AS LOGIC
        leftField := NULL
        rightField := NULL
        extended := FALSE
        IF expression IS SqlCompareExpressionContext VAR comparison .AND. ;
           (comparison:Op:Type == XTokenType.EQ .OR. comparison:Op:Type == XTokenType.EEQ)
            leftField := SqlExpressionContext.Unwrap(comparison:Left) ASTYPE SqlNameExpressionContext
            rightField := SqlExpressionContext.Unwrap(comparison:Right) ASTYPE SqlNameExpressionContext
            extended := comparison:Op:Type == XTokenType.EEQ .OR. comparison:Left != leftField .OR. comparison:Right != rightField
            RETURN leftField != NULL .AND. rightField != NULL
        ENDIF
        RETURN FALSE

    // Collect all usable keys even if a residual prevents first-match compaction.
    PRIVATE STATIC METHOD FindHashJoinKeys(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        leftTables AS IList<STRING>, rightTables AS IList<STRING>, keys AS IList<SqlEqualityKeyFieldPair>) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            VAR leftOnly := FindHashJoinKeys(logicExpr:Left, scope, leftTables, rightTables, keys)
            RETURN FindHashJoinKeys(logicExpr:Right, scope, leftTables, rightTables, keys) .AND. leftOnly
        ENDIF
        IF TryGetEqualityFields(expression, OUT VAR leftField, OUT VAR rightField, OUT VAR extended) .AND. ;
           scope:TryResolveField(leftField, OUT VAR leftTable, OUT VAR leftDepth, FALSE) .AND. leftDepth == 0 .AND. ;
           scope:TryResolveField(rightField, OUT VAR rightTable, OUT VAR rightDepth, FALSE) .AND. rightDepth == 0
            // Keep the original qualified path for drivers that can observe extra reads.
            IF (extended .OR. String.IsNullOrEmpty(leftField:Table) .OR. String.IsNullOrEmpty(rightField:Table)) .AND. ;
               (!StableJoinKeySource(leftTable) .OR. !StableJoinKeySource(rightTable))
                RETURN FALSE
            ENDIF
            IF SqlSourceBinding.ContainsName(leftTables, leftTable) .AND. SqlSourceBinding.ContainsName(rightTables, rightTable)
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField, leftTable, rightTable})
                RETURN TRUE
            ELSEIF SqlSourceBinding.ContainsName(rightTables, leftTable) .AND. SqlSourceBinding.ContainsName(leftTables, rightTable)
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField, rightTable, leftTable})
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD CollectJoinEquiKeys(input AS SqlJoinLookupInput, complete OUT LOGIC) AS List<SqlEqualityKeyFieldPair>
        VAR rawKeys := List<SqlEqualityKeyFieldPair>{}
        VAR inner := <STRING>{input:InnerTable}
        VAR scope := IIF(input:TableAliases IS SqlAliasScope VAR aliases, aliases, SqlAliasScope{input:TableAliases})
        complete := input:OnClause == NULL .OR. FindHashJoinKeys(input:OnClause, scope, input:OuterTables, inner, rawKeys)
        VAR onCount := rawKeys:Count
        IF input:WhereClause != NULL
            complete := FindHashJoinKeys(input:WhereClause, scope, input:OuterTables, inner, rawKeys) .AND. complete
        ENDIF
        IF rawKeys:Count < 2
            RETURN rawKeys
        ENDIF
        // Keep the existing index preference: ON before WHERE, then source order.
        VAR keys := List<SqlEqualityKeyFieldPair>{rawKeys:Count}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL start := 0 AS INT
        DO WHILE start < rawKeys:Count
            VAR limit := IIF(start < onCount, onCount, rawKeys:Count)
            FOREACH VAR table IN input:OuterTables
                FOR VAR i := start TO limit - 1
                    VAR pair := rawKeys[i]
                    IF String.Equals(table, pair:OuterTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                       seen:Add(table + "." + pair:OuterField:Name + "=" + pair:InnerField:Name)
                        keys:Add(pair)
                    ENDIF
                NEXT
            NEXT
            start := limit
        ENDDO
        RETURN keys

    // Bound both the number of seeks and the records visited before bitmap filtering.
    INTERNAL STATIC METHOD SparseJoinKeys(records AS LONG, keys AS INT) AS LOGIC
        RETURN records >= SqlBitmapAccess.MinCdxProbeRows .AND. keys <= Math.Min(64, records >> 5)

    PRIVATE STATIC METHOD CanProbeJoinKeys(rdd AS IRdd, records AS LONG, keys AS INT) AS LOGIC
        RETURN SparseJoinKeys(records, keys) .AND. SqlBitmapAccess.SupportsCdxProbes(rdd, records)

    PRIVATE STATIC METHOD TryFilterJoinKeys(scope AS SqlAliasScope, ;
        lookup AS ISqlKeySource, outerRdd AS IRdd, innerRdd AS IRdd, outerEst AS LONG, ;
        bitmap := NULL AS RecordBitmap, pair := NULL AS SqlEqualityKeyFieldPair) AS List<LONG>
        VAR reverse := pair != NULL
        pair ??= lookup:SingleKey
        IF pair == NULL .OR. !lookup:CanEnumerate .OR. !CanProbeJoinKeys(outerRdd, outerEst, lookup:KeyCount) .OR. ;
           DbTransactionManager.CurrentLevel > 0 .OR. ;
           !outerRdd:Exclusive .OR. !innerRdd:Exclusive .OR. ;
           !SqlWorkarea.IsWorkareaUnfilteredUnordered(outerRdd) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
            RETURN NULL
        ENDIF
        VAR field := SqlFieldBinding.EarlyExitField(pair:OuterField, scope, TRUE)
        IF !SqlKeySemantics.SupportsOrderedKey(field) .OR. field:FieldType != SqlFieldBinding.EarlyExitField(pair:InnerField, scope, TRUE)?:FieldType
            RETURN NULL
        ENDIF
        VAR order := SqlSelectIndexTerms.FindExactFieldOrder(outerRdd:Alias, field:Name, field)
        IF order == 0
            RETURN NULL
        ENDIF

        VAR records := outerRdd:RecCount
        VAR limit := Math.Min(4096, outerEst >> 3)
        IF reverse
            // A restricted source scan is cheaper than traversing a broad duplicate run.
            limit := Math.Min(limit, lookup:KeyCount * SqlJoinIndexProbe.DuplicateLimit)
        ENDIF
        VAR rows := List<LONG>{lookup:KeyCount}
        IF lookup:KeyCount > 0 .AND. (!SqlWorkarea.RunIndexProbe(outerRdd, ;
           { => SqlKeyProbe.Collect(lookup, outerRdd, field, order, limit, rows, ;
               REF SqlOptimizationDiagnostics.JoinKeyProbes) }, order) .OR. outerRdd:RecCount != records)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinKeyFallbacks)
            RETURN NULL
        ENDIF
        IF bitmap != NULL
            rows:RemoveAll({ recNo => bitmap:GetMatchState(recNo) != RecordBitmap.RecordMatchState.Match })
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinKeyFilters)
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.JoinKeyCandidates, rows:Count)
        RETURN rows
END CLASS

END NAMESPACE
