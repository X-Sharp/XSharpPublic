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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // A materialized subquery must preserve the same expression value as a direct scan.
    PRIVATE STATIC METHOD SubqueryOutputField(expression AS SqlExpressionContext, column AS SqlFieldDefinition, ;
        kind := SqlInMemorySubqueryKind.Scalar AS SqlInMemorySubqueryKind) AS SqlFieldDefinition
        IF column == NULL
            RETURN NULL
        ENDIF
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF column:FieldType == DbFieldType.Character .AND. operand IS SqlFunctionCallExpressionContext VAR callExpr
            SWITCH callExpr:FunctionToken:Type
            CASE XTokenType.FN_ALLTRIM
            CASE XTokenType.FN_LTRIM
            CASE XTokenType.FN_RTRIM
            CASE XTokenType.FN_TRIM
                RETURN SqlFieldDefinition{column:Name, "V", column:Width, 0, column:Alias, (LONG)column:Flags}
            END SWITCH
        ENDIF
        // Membership compares the unrounded expression. A scalar result takes the declared scale.
        IF kind == SqlInMemorySubqueryKind.ValueList .AND. !(operand IS SqlAggregateExpressionContext) .AND. ;
           SqlSelectProjection.NumericConversion(operand, column) != NULL
            RETURN SqlFieldDefinition{column:Name, "B", 8, 0, column:Alias, (LONG)column:Flags}
        ENDIF
        RETURN column

    PRIVATE STATIC METHOD InferCorrelatedScalarResultFieldDefinition(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlFieldDefinition
        IF query:SelectList:Count != 1
            RETURN NULL
        ENDIF
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR openedTables := List<SqlOwnedCursor>{}
        LOCAL statementFailure := NULL AS Exception
        TRY
            IF !OpenScalarInferenceTables(query, openedTables)
                RETURN NULL
            ENDIF
            VAR branchScope := SqlAliasScope{query:TableAliases, outerScope?:AliasScope}
            VAR merged := InferScalarProjectionFieldDefinition(query:SelectList[0], ;
                branchScope, query:DerivedTables)
            IF merged == NULL .OR. query:UnionBranches == NULL .OR. query:UnionBranches:Count == 0
                RETURN SubqueryOutputField(query:SelectList[0], merged)
            ENDIF
            FOREACH VAR branch IN query:UnionBranches
                IF branch:SelectList:Count != 1 .OR. !OpenScalarInferenceTables(branch, openedTables)
                    RETURN NULL
                ENDIF
                VAR nextScope := SqlAliasScope{branch:TableAliases, outerScope?:AliasScope}
                VAR nextDef := InferScalarProjectionFieldDefinition(branch:SelectList[0], ;
                    nextScope, branch:DerivedTables)
                IF nextDef == NULL .OR. !TryWidenFieldDefinitions(merged, nextDef, OUT merged)
                    RETURN NULL
                ENDIF
            NEXT
            RETURN merged
        CATCH failure AS Exception
            statementFailure := failure
            THROW
        FINALLY
            TRY
                SqlTableFiles.CloseSources(openedTables, statementFailure)
            FINALLY
                areaScope:Restore()
            END TRY
        END TRY

    PRIVATE STATIC METHOD OpenScalarInferenceTables(query AS FoxSelectContext, ;
        openedTables AS IList<SqlOwnedCursor>) AS LOGIC
        IF query == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(tableName, OUT VAR derivedQuery)
                IF !OpenScalarInferenceTables(derivedQuery, openedTables)
                    RETURN FALSE
                ENDIF
            ELSEIF !SqlSelectSourceSet.TryAcquire(tableName, openedTables, "scalar inference", OUT VAR _)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE
END CLASS

END NAMESPACE
