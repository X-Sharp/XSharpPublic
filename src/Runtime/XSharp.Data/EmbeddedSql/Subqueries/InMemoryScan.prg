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

INTERNAL STATIC CLASS SqlInMemoryScan
    INTERNAL STATIC METHOD Run(plan AS SqlInMemorySubqueryPlan, innerRdd AS IRdd, ;
        kind AS SqlInMemorySubqueryKind, result AS SqlSubqueryResult) AS LOGIC
        LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG

        LOCAL aggGroup := NULL AS SqlAggregateGroup
        IF kind == SqlInMemorySubqueryKind.Scalar .AND. plan:AggregationContext != NULL
            aggGroup := SqlAggregateGroup{USUAL[]{0}, plan:AggregationContext:Plan:Aggregates, ;
                plan:AggregationContext:Plan:CurrencyAggregates, 0}
        ENDIF

        LOCAL matches := 0 AS INT
        LOCAL scalarValue := SqlValue.NullValue AS USUAL
        LOCAL values := NULL AS SqlScalarRows
        LOCAL distinctValues := NULL AS SqlDistinctValues
        IF kind == SqlInMemorySubqueryKind.ValueList .OR. kind == SqlInMemorySubqueryKind.ScalarBranch
            values := SqlScalarRows{}
            IF plan:IsDistinct
                distinctValues := SqlDistinctValues{SqlEqualityValueComparer.Instance}
            ENDIF
        ENDIF

        USING VAR keys := distinctValues
        VAR direct := FALSE
        IF aggGroup != NULL
            VAR context := plan:AggregationContext
            VAR query := plan:GroupScope:SelectContext
            VAR aliases := plan:ProbeAliases
            IF aliases == NULL
                direct := SqlDirectAggregateReader.TryReadDirectAggregate(query, context, aggGroup)
            ELSE
                direct := SqlDirectAggregateReader.TryReadIndexMinMax(context, aggGroup, context:OrderedProbe, OUT VAR retryField)
                IF !direct
                    IF retryField != NULL
                        // A scalar retry reads the field in its own expression context.
                        context:Plan:AggregateEvaluators[1] := SqlExpressionPlan.ForField(innerRdd, (DWORD)retryField:Ordinal)
                        plan:ProbeAliases := NULL
                    ENDIF
                    VAR selection := SqlSelectBitmap.Prepare(query, query:WhereClause, aliases, plan:InnerTable, innerRdd, ;
                        plan:WherePlan, context:Direct, context:OrderedProbe)
                    IF selection:Kind == SqlSelectBitmapKind.DirectCount
                        context:DirectAccess := selection:Aggregate
                    ENDIF
                    plan:WherePlan := selection:Residual
                    plan:InnerBitmap := selection:Bitmap
                    IF selection:IsExact
                        context:DirectAccess:ExactBitmap := plan:InnerBitmap
                        direct := SqlDirectAggregateReader.TryReadDirectAggregate(query, context, aggGroup)
                    ENDIF
                ENDIF
            ENDIF
        ENDIF
        VAR bitmap := plan:InnerBitmap
        VAR firstMatch := IIF(bitmap != NULL, bitmap:NextMatch(1), 0)
        IF !direct .AND. recordCount > 0 .AND. (bitmap == NULL .OR. firstMatch > 0)
            LOCAL respectDeleted := SetDeleted() AS LOGIC
            LOCAL useDirectBitmap := bitmap != NULL .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd) AS LOGIC
            VAR predicate := plan:WherePlan

            VAR candidates := SqlCandidates.Probe(plan:Lookup)
            IF useDirectBitmap .OR. candidates != NULL
                VAR pos := 0
                VAR nextRec := IIF(candidates == NULL, firstMatch, IIF(candidates:Count > 0, candidates[0], 0))
                DO WHILE nextRec > 0
                    IF SqlWorkarea.PositionVisibleRecord(innerRdd, nextRec, respectDeleted) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        IF AccumulateInMemorySubqueryRow(plan, kind, aggGroup, REF matches, ;
                            REF scalarValue, values, distinctValues)
                            EXIT
                        ENDIF
                    ENDIF
                    IF candidates != NULL
                        pos++
                        nextRec := IIF(pos < candidates:Count, candidates[pos], 0)
                    ELSE
                        nextRec := bitmap:NextMatch(nextRec + 1)
                    ENDIF
                ENDDO
            ELSE
                SqlWorkarea.GoTopChecked(innerRdd)
                DO WHILE !innerRdd:EoF
                    LOCAL currentRec := (LONG)innerRdd:RecNo AS LONG
                    IF (bitmap == NULL .OR. bitmap:GetMatchState(currentRec) == RecordBitmap.RecordMatchState.Match) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        IF AccumulateInMemorySubqueryRow(plan, kind, aggGroup, REF matches, ;
                            REF scalarValue, values, distinctValues)
                            EXIT
                        ENDIF
                    ENDIF
                    SqlWorkarea.SkipChecked(innerRdd, 1)
                ENDDO
            ENDIF
        ENDIF

        SWITCH kind
        CASE SqlInMemorySubqueryKind.Exists
            result:HasRows := matches != 0
        CASE SqlInMemorySubqueryKind.Scalar
            IF plan:AggregationContext != NULL
                plan:GroupScope:CurrentGroup := aggGroup
                result:Value := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            ELSE
                // The ordinary cursor reports cardinality after all row expressions have run.
                IF matches > 1
                    THROW SqlErrors.MultipleScalarRows()
                ENDIF
                result:Value := scalarValue
            ENDIF
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := plan:Binding:Column
            ENDIF
        CASE SqlInMemorySubqueryKind.ValueList
        CASE SqlInMemorySubqueryKind.ScalarBranch
            result:MembershipType := plan:Binding:MembershipType
            result:Values := values
        END SWITCH
        SqlOptimizationDiagnostics.RecordSubquery(kind, FALSE)
        result:Execution:IsPrepared := TRUE
        RETURN TRUE

    PRIVATE STATIC METHOD AccumulateInMemorySubqueryRow(plan AS SqlInMemorySubqueryPlan, ;
        kind AS SqlInMemorySubqueryKind, aggGroup AS SqlAggregateGroup, matches REF INT, ;
        scalarValue REF USUAL, values AS SqlScalarRows, distinctValues AS SqlDistinctValues) AS LOGIC
        SWITCH kind
        CASE SqlInMemorySubqueryKind.Exists
            matches := 1
            RETURN plan:CanStopEarly
        CASE SqlInMemorySubqueryKind.Scalar
            IF aggGroup != NULL
                aggGroup:AddRow(plan:AggregationContext)
                RETURN FALSE
            ENDIF
            VAR val := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            IF matches == 0
                matches := 1
                scalarValue := val
            ELSEIF !plan:IsDistinct .OR. !SqlEqualityValueComparer.Instance:Equals(scalarValue, val)
                matches := 2
                RETURN plan:CanStopEarly
            ENDIF
            RETURN FALSE
        CASE SqlInMemorySubqueryKind.ValueList
        CASE SqlInMemorySubqueryKind.ScalarBranch
            VAR val := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            IF distinctValues == NULL .OR. distinctValues:Add(val)
                values:Add(val)
            ENDIF
            RETURN FALSE
        END SWITCH
        RETURN FALSE
END CLASS

END NAMESPACE
