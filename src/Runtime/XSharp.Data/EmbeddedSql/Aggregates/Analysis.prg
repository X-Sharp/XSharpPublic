//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlAggregateAnalysis
    INTERNAL STATIC METHOD CollectAggregates(expression AS SqlExpressionContext, ;
        aggregates AS List<SqlAggregateExpressionContext>, insideAggregate := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL childInsideAggregate := insideAggregate AS LOGIC
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            IF insideAggregate
                THROW Error{"Nested aggregate functions are not supported"}
            ENDIF
            IF !aggregates:Contains(aggregate)
                aggregates:Add(aggregate)
            ENDIF
            childInsideAggregate := TRUE
        ENDIF
        expression:ForEachChild({ child => CollectAggregates(child, aggregates, childInsideAggregate) })
        RETURN

    INTERNAL STATIC METHOD ResolveGroupItem(groupItem AS SqlExpressionContext, selectCtx AS FoxSelectContext) AS SqlExpressionContext
        IF SqlExpressionAnalysis.TryOrdinal(groupItem, OUT VAR ordinal)
            IF ordinal < 1 .OR. ordinal > selectCtx:SelectList:Count
                THROW SqlErrors.Create(SqlErrorCode.InvalidGroupByClause, "GROUP BY ordinal is outside the SELECT list")
            ENDIF
            RETURN selectCtx:SelectList[ordinal - 1]
        ENDIF
        IF SqlExpressionContext.Unwrap(groupItem) IS SqlNameExpressionContext VAR nameExpr .AND. ;
           SqlExpressionAnalysis.TrySelectAlias(nameExpr, selectCtx, OUT VAR aliasedExpr)
            RETURN aliasedExpr
        ENDIF
        RETURN groupItem

    // Keep the original argument for result names and metadata.
    INTERNAL STATIC METHOD IsLiteralCount(item AS SqlAggregateExpressionContext, sources := NULL AS IRdd[]) AS LOGIC
        IF item:IsDistinct .OR. !SqlAggregateState.IsCount(item:FunctionToken:Type) .OR. ;
           !SqlExpressionAnalysis.TryExtractIntLiteral(item:Argument, OUT VAR _) .OR. !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN FALSE
        ENDIF
        // Folding a literal can enable shared field reads or skip an entire scan.
        IF sources != NULL
            FOREACH VAR source IN sources
                IF !SqlSourceStability.HasStableFields(source)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD CollectSelectAggregates(selectCtx AS FoxSelectContext) AS List<SqlAggregateExpressionContext>
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR expression IN selectCtx:SelectList
            CollectAggregates(expression, aggregates)
        NEXT
        CollectAggregates(selectCtx:HavingClause, aggregates)
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT
        RETURN aggregates
END CLASS

END NAMESPACE
