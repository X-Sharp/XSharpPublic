//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.Internal

BEGIN NAMESPACE XSharp.Data.Sql

// Command callbacks may execute nested SQL on the same thread.
INTERNAL STRUCTURE SqlCommandPolicy IMPLEMENTS IDisposable
    [ThreadStatic];
    PRIVATE STATIC _common AS LOGIC
    [ThreadStatic];
    PRIVATE STATIC _stockLocks AS LOGIC
    PRIVATE _previous AS LOGIC
    PRIVATE _previousLocks AS LOGIC

    INTERNAL STATIC METHOD EnterCommon() AS SqlCommandPolicy
        RETURN Enter(TRUE, FALSE)

    INTERNAL STATIC METHOD EnterFoxDml(lockRow AS RuntimeState.AutoLockMethod, unlockRow AS RuntimeState.AutoLockMethod) AS SqlCommandPolicy
        RETURN Enter(_common, Object.Equals(RuntimeState.AutoLock, lockRow) .AND. Object.Equals(RuntimeState.AutoUnLock, unlockRow))

    PRIVATE STATIC METHOD Enter(common AS LOGIC, stockLocks AS LOGIC) AS SqlCommandPolicy
        VAR policy := SqlCommandPolicy{}
        policy:_previous := _common
        policy:_previousLocks := _stockLocks
        _common := common
        _stockLocks := stockLocks
        RETURN policy

    PUBLIC METHOD Dispose() AS VOID
        _common := SELF:_previous
        _stockLocks := SELF:_previousLocks
        RETURN

    INTERNAL STATIC PROPERTY RequiresOpenAliases AS LOGIC GET _common
    INTERNAL STATIC PROPERTY RequiresFreeTables AS LOGIC GET _common
    INTERNAL STATIC PROPERTY StockLocks AS LOGIC GET _stockLocks
    INTERNAL STATIC PROPERTY GuardWrites AS LOGIC GET _common
    INTERNAL STATIC PROPERTY ActiveDatabase AS DbcDatabase GET IIF(_common, NULL, DbcManager.ActiveDatabase)
    INTERNAL STATIC PROPERTY OutputDriver AS STRING GET IIF(_common, RuntimeState.DefaultRDD, SqlDatabaseAdapter.VfpDriver)
    INTERNAL STATIC PROPERTY ProtectDestination AS LOGIC GET _common .OR. SetSafety()

    INTERNAL STATIC METHOD EnsureRuleEvaluatorRegistered(declaringCheck := FALSE AS LOGIC) AS VOID
        IF (!_common .OR. declaringCheck) .AND. DbRuleEvaluation.CompilePredicate == NULL
            DbRuleEvaluation.CompilePredicate := SqlEngine.CompileCheckPredicate
        ENDIF
        RETURN
END STRUCTURE

END NAMESPACE
