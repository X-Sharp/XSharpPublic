//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Threading

BEGIN NAMESPACE XSharp.RDD

    /// <summary>Owns one level of a synchronous data session transaction. Disposal rolls back unfinished work.</summary>
    SEALED CLASS DbTransactionScope IMPLEMENTS IDisposable
        PRIVATE _session AS DbTransactionSession
        PRIVATE INITONLY _thread AS Thread
        PRIVATE INITONLY _level AS INT
        PRIVATE _parent AS DbTransactionScope

        INTERNAL CONSTRUCTOR(session AS DbTransactionSession, parent AS DbTransactionScope)
            SELF:_session := session
            SELF:_parent := parent
            SELF:_thread := Thread.CurrentThread
            SELF:_level := session:Level + 1

        /// <summary>The nesting level assigned at creation.</summary>
        PUBLIC PROPERTY Level AS INT GET SELF:_level

        /// <summary>Whether this scope still owns a transaction level.</summary>
        PUBLIC PROPERTY IsActive AS LOGIC GET SELF:_session != NULL

        INTERNAL METHOD Detach() AS DbTransactionScope
            VAR parent := SELF:_parent
            SELF:_parent := NULL
            SELF:_session := NULL
            RETURN parent

        INTERNAL METHOD CheckOwner() AS VOID
            IF SELF:_session == NULL
                THROW InvalidOperationException{"This transaction scope is no longer active."}
            ENDIF
            IF SELF:_thread != Thread.CurrentThread .OR. SELF:_session != DbTransactionManager.CurrentSession
                THROW InvalidOperationException{"Use the transaction scope on its original thread and data session."}
            ENDIF
            RETURN

        /// <summary>Merge this level into its parent, or publish the outer transaction.</summary>
        PUBLIC METHOD Commit() AS VOID
            SELF:CheckOwner()
            SELF:_session:CompleteScope(SELF, TRUE)
            RETURN

        /// <summary>Discard this level without affecting its parent.</summary>
        PUBLIC METHOD Rollback() AS VOID
            SELF:CheckOwner()
            SELF:_session:CompleteScope(SELF, FALSE)
            RETURN

        /// <summary>Roll back this level if it is still active.</summary>
        PUBLIC METHOD Dispose() AS VOID
            IF SELF:IsActive
                SELF:Rollback()
            ENDIF
            RETURN
    END CLASS

    PARTIAL CLASS DbTransactionSession
        PRIVATE _scope AS DbTransactionScope

        INTERNAL METHOD BeginScope() AS DbTransactionScope
            SELF:CheckLocalTransaction()
            SELF:_scope?:CheckOwner()
            VAR scope := DbTransactionScope{SELF, SELF:_scope}
            SELF:BeginTransactionCore()
            SELF:_scope := scope
            RETURN scope

        INTERNAL METHOD CompleteScope(scope AS DbTransactionScope, commit AS LOGIC) AS VOID
            IF SELF:_scope != scope .OR. scope:Level != SELF:_level
                THROW InvalidOperationException{"Complete nested transaction scopes in reverse order."}
            ENDIF
            IF commit
                SELF:EndTransactionCore()
            ELSE
                SELF:RollbackCore()
            ENDIF
            RETURN

        PRIVATE METHOD CheckManualTransaction() AS VOID
            SELF:CheckLocalTransaction()
            IF SELF:_scope != NULL
                THROW DbTransactionManager.CreateError(1593u, "A transaction scope owns this transaction level.")
            ENDIF
            RETURN

        PRIVATE METHOD ReleaseCompletedScopes() AS VOID
            // A failed merge may unwind several levels. Recovery must be explicit, even on Dispose.
            DO WHILE SELF:_scope != NULL .AND. (SELF:_scope:Level > SELF:_level .OR. SELF:RecoveryPending)
                SELF:_scope := SELF:_scope:Detach()
            ENDDO
            RETURN
    END CLASS

    STATIC PARTIAL CLASS DbTransactionManager
        /// <summary>Start a local transaction level in the current data session.</summary>
        PUBLIC STATIC METHOD BeginScope() AS DbTransactionScope
            RETURN GetOrCreateSession():BeginScope()

        /// <summary>Whether the current session needs commit resolution or rollback recovery.</summary>
        PUBLIC STATIC PROPERTY RecoveryPending AS LOGIC GET CurrentSession != NULL .AND. CurrentSession:RecoveryPending
    END CLASS

END NAMESPACE
