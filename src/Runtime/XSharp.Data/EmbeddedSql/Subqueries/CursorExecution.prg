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

/// Owns the temporary cursor, temp files, and work-area changes for one subquery execution.
INTERNAL CLASS SqlSubqueryCursorExecution
    INTERNAL Query AS FoxSelectContext
    INTERNAL Result AS SqlSubqueryResult
    INTERNAL Kind AS SqlInMemorySubqueryKind
    INTERNAL RawValues AS SqlScalarRows
    INTERNAL Alias AS STRING
    PRIVATE _cursor AS SqlOwnedCursor
    PRIVATE _previousTarget AS STRING
    PRIVATE _areaScope AS SqlWorkAreaScope
    PRIVATE _outerScope AS SqlCorrelationScope

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, outerScope AS SqlCorrelationScope, correlated AS LOGIC)
        SELF:Query := query
        SELF:Alias := SqlTemporaryNames.NewAlias("SQ")
        SELF:_previousTarget := query:TargetCursor
        SELF:_areaScope := SqlWorkAreaScope.Capture()
        SELF:_outerScope := IIF(correlated, outerScope, NULL)
        query:TargetCursor := SELF:Alias
        RETURN

    INTERNAL METHOD Execute(output AS SqlSubqueryResult, kind AS SqlInMemorySubqueryKind) AS IRdd
        SELF:Result := output
        SELF:Kind := kind
        SqlEngine.ExecuteSelect(SELF:Query, SELF, SELF:_outerScope)
        IF output:Execution:IsPrepared
            RETURN NULL
        ENDIF
        VAR result := SqlWorkarea.TryGetRdd(SELF:Alias)
        IF result != NULL
            SELF:_cursor := SqlOwnedCursor{result}
        ENDIF
        RETURN result

    INTERNAL METHOD Complete() AS VOID
        SELF:Result:Execution:IsPrepared := TRUE
        SWITCH SELF:Kind
        CASE SqlInMemorySubqueryKind.Exists
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedExistsExecutions)
        CASE SqlInMemorySubqueryKind.Scalar
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedScalarExecutions)
        CASE SqlInMemorySubqueryKind.ValueList
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedValueListExecutions)
        END SWITCH
        RETURN

    INTERNAL METHOD Dispose(statementFailure AS Exception) AS VOID
        SELF:Query:TargetCursor := SELF:_previousTarget
        TRY
            SELF:_cursor:Close(statementFailure)
        FINALLY
            SELF:_areaScope:Restore()
        END TRY
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD ExecuteSubquery(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        outerScope AS SqlCorrelationScope, correlated AS LOGIC, result AS SqlSubqueryResult, ;
        memoKey := NULL AS USUAL[], shortKind := NULL AS STRING) AS VOID
        LOCAL execution := NULL AS SqlSubqueryCursorExecution
        LOCAL statementFailure := NULL AS Exception
        IF !TryExecuteSimpleSubqueryInMemory(query, kind, outerScope, correlated, result)
            execution := SqlSubqueryCursorExecution{query, outerScope, correlated}
        ENDIF
        TRY
            VAR cursor := execution?:Execute(result, kind)
            // Both the in-memory scan and a joined SELECT can prepare the result directly.
            IF !result:Execution:IsPrepared
                SWITCH kind
                CASE SqlInMemorySubqueryKind.Scalar
                    ReadScalarSubquery(cursor, result, execution:RawValues)
                    execution:RawValues?:Dispose()
                CASE SqlInMemorySubqueryKind.Exists
                    IF cursor == NULL
                        THROW Error{"EXISTS subquery did not produce a result cursor"}
                    ENDIF
                    SqlWorkarea.GoTopChecked(cursor)
                    result:HasRows := !cursor:EoF
                CASE SqlInMemorySubqueryKind.ValueList
                    IF execution:RawValues != NULL
                        result:Values := execution:RawValues
                    ELSE
                        ReadValueListSubquery(cursor, result, shortKind)
                    ENDIF
                END SWITCH
                result:Execution:IsPrepared := TRUE
            ENDIF
            IF memoKey != NULL
                result:Strategy:ScalarMemo:StoreValue(memoKey, result:Value)
            ENDIF
        CATCH failure AS Exception
            statementFailure := failure
            THROW
        FINALLY
            execution?:Dispose(statementFailure)
        END TRY
        RETURN

    PRIVATE STATIC METHOD ReadScalarSubquery(cursor AS IRdd, result AS SqlSubqueryResult, rawValues AS SqlScalarRows) AS VOID
        IF cursor == NULL .OR. cursor:FieldCount != 1
            THROW SqlErrors.SingleColumnRequired("Scalar")
        ENDIF
        SqlWorkarea.SelectAreaFast(cursor:Area)
        result:ResultFieldDefinition := SqlCursorSchema.ReadField(cursor, 1)
        SqlWorkarea.GoTopChecked(cursor)
        result:Value := NULL
        IF !cursor:EoF
            result:Value := IIF(rawValues != NULL, rawValues[0], SqlValue.FromField(cursor:GetValue(1)))
            SqlWorkarea.SkipChecked(cursor, 1)
            IF !cursor:EoF
                THROW SqlErrors.MultipleScalarRows()
            ENDIF
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ReadValueListSubquery(cursor AS IRdd, result AS SqlSubqueryResult, shortKind AS STRING) AS VOID
        IF cursor == NULL
            THROW Error{shortKind + " subquery did not produce a result cursor"}
        ENDIF
        IF cursor:FieldCount != 1
            THROW SqlErrors.SingleColumnRequired(shortKind)
        ENDIF
        VAR values := SqlScalarRows{}
        SqlWorkarea.GoTopChecked(cursor)
        DO WHILE !cursor:EoF
            values:Add(SqlValue.FromField(cursor:GetValue(1)))
            SqlWorkarea.SkipChecked(cursor, 1)
        ENDDO
        result:Values := values
        RETURN
END CLASS

END NAMESPACE
