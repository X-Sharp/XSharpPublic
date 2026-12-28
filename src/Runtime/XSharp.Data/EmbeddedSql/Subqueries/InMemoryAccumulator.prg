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

INTERNAL STRUCTURE SqlInMemoryAccumulator
    PRIVATE Kind AS SqlInMemorySubqueryKind
    PRIVATE Matches AS INT
    PRIVATE ScalarValue AS USUAL
    PRIVATE Values AS SqlScalarRows
    PRIVATE DistinctValues AS SqlDistinctValues
    INTERNAL AggGroup AS SqlAggregateGroup

    INTERNAL CONSTRUCTOR(plan AS SqlInMemorySubqueryPlan, mode AS SqlInMemorySubqueryKind)
        SELF:Kind := mode
        SELF:ScalarValue := SqlValue.NullValue
        IF SELF:Kind == SqlInMemorySubqueryKind.Scalar .AND. plan:AggregationContext != NULL
            SELF:AggGroup := SqlAggregateGroup{USUAL[]{0}, plan:AggregationContext:Plan:Aggregates, ;
                plan:AggregationContext:Plan:CurrencyAggregates, 0}
        ENDIF
        IF SELF:Kind == SqlInMemorySubqueryKind.ValueList .OR. SELF:Kind == SqlInMemorySubqueryKind.ScalarBranch
            SELF:Values := SqlScalarRows{}
            IF plan:IsDistinct
                SELF:DistinctValues := SqlDistinctValues{SqlEqualityValueComparer.Instance}
            ENDIF
        ENDIF

    INTERNAL METHOD Add(plan AS SqlInMemorySubqueryPlan) AS LOGIC
        SWITCH SELF:Kind
        CASE SqlInMemorySubqueryKind.Exists
            SELF:Matches := 1
            RETURN plan:CanStopEarly
        CASE SqlInMemorySubqueryKind.Scalar
            IF SELF:AggGroup != NULL
                SELF:AggGroup:AddRow(plan:AggregationContext)
                RETURN FALSE
            ENDIF
            VAR val := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            IF SELF:Matches == 0
                SELF:Matches := 1
                SELF:ScalarValue := val
            ELSEIF !plan:IsDistinct .OR. !SqlEqualityValueComparer.Instance:Equals(SELF:ScalarValue, val)
                SELF:Matches := 2
                RETURN plan:CanStopEarly
            ENDIF
            RETURN FALSE
        CASE SqlInMemorySubqueryKind.ValueList
        CASE SqlInMemorySubqueryKind.ScalarBranch
            VAR val := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            IF SELF:DistinctValues == NULL .OR. SELF:DistinctValues:Add(val)
                SELF:Values:Add(val)
            ENDIF
            RETURN FALSE
        END SWITCH
        RETURN FALSE

    INTERNAL METHOD Complete(plan AS SqlInMemorySubqueryPlan, result AS SqlSubqueryResult) AS VOID
        SWITCH SELF:Kind
        CASE SqlInMemorySubqueryKind.Exists
            result:CompleteExists(SELF:Matches != 0)
        CASE SqlInMemorySubqueryKind.Scalar
            IF plan:AggregationContext != NULL
                plan:GroupScope:CurrentGroup := SELF:AggGroup
                SELF:ScalarValue := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            ELSE
                // The ordinary cursor reports cardinality after all row expressions have run.
                IF SELF:Matches > 1
                    THROW SqlErrors.MultipleScalarRows()
                ENDIF
            ENDIF
            result:CompleteScalar(SELF:ScalarValue, result:ResultFieldDefinition ?? plan:Binding:Column)
        CASE SqlInMemorySubqueryKind.ValueList
        CASE SqlInMemorySubqueryKind.ScalarBranch
            result:MembershipType := plan:Binding:MembershipType
            result:TakeValues(REF SELF:Values)
        END SWITCH
        SqlOptimizationDiagnostics.RecordSubquery(SELF:Kind, FALSE)
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        SELF:DistinctValues?:Dispose()
        SELF:Values?:Dispose()
        RETURN
END STRUCTURE

END NAMESPACE
