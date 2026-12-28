//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Linq
USING System.Text
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlSchemaRules
    INTERNAL STATIC METHOD CompileCheckPredicate(expression AS SqlExpressionContext) AS Func<OBJECT>
        VAR rdd := RuntimeState.Workareas:CurrentWorkarea
        VAR aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        aliases:Add(rdd:Alias, rdd:Alias)
        VAR context := SqlExpressionEvaluationContext{aliases}
        context:CheckTarget := rdd
        context:UseSqlComparison := FALSE
        VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, context)
        RETURN { => CheckPredicateValue(predicate) }

    PRIVATE STATIC METHOD CheckPredicateValue(predicate AS SqlExpressionPlan) AS OBJECT
        VAR result := predicate:Value()
        IF result:IsNull
            RETURN DBNull.Value
        ENDIF
        RETURN (OBJECT)result

    INTERNAL STATIC METHOD CompileRuleValue(rdd AS IRdd, expression AS STRING) AS ICodeblock
        IF String.IsNullOrWhiteSpace(expression)
            RETURN NULL
        ENDIF
        VAR block := rdd:Compile(expression)
        IF block == NULL
            THROW Error{"Invalid DEFAULT or ERROR expression: " + expression}
        ENDIF
        RETURN block
    PRIVATE STATIC METHOD CheckRuleFields(expression AS SqlExpressionContext, rdd AS IRdd) AS VOID
        IF expression IS SqlNameExpressionContext VAR field .AND. String.IsNullOrEmpty(field:Table) .AND. ;
           rdd:FieldIndex(field:Name) == 0
            THROW Error{"Unknown CHECK field " + field:Name}
        ENDIF
        IF expression IS SqlSubqueryExpressionContext .OR. expression IS SqlAggregateExpressionContext
            THROW Error{"Invalid CHECK expression"}
        ENDIF
        expression:ForEachChild({ child => CheckRuleFields(child, rdd) })
        RETURN

    INTERNAL STATIC METHOD CompileDeclaredCheck(source AS STRING) AS Func<OBJECT>
        IF String.IsNullOrWhiteSpace(source)
            RETURN NULL
        ENDIF
        VAR expression := SQLParser.ParseStoredRule(source)
        IF expression == NULL
            THROW Error{"Invalid CHECK expression: " + source}
        ENDIF
        CheckRuleFields(expression, RuntimeState.Workareas:CurrentWorkarea)
        VAR predicate := CompileCheckPredicate(expression)
        SqlCommandPolicy.EnsureRuleEvaluatorRegistered(TRUE)
        RETURN predicate

    INTERNAL STATIC METHOD CompileCreateRules(rdd AS IRdd, table AS FoxCreateTableContext) AS VOID
        FOREACH VAR column IN table:Columns
            CompileRuleValue(rdd, column:DefaultValue)
            CompileRuleValue(rdd, column:RuleText)
            IF !String.IsNullOrEmpty(column:RuleExpression)
                CompileDeclaredCheck(column:RuleExpression)
            ENDIF
        NEXT
        IF table:RuleExpression != NULL
            CompileDeclaredCheck(table:RuleExpression:ToString())
            CompileRuleValue(rdd, table:RuleText)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
