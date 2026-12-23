//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Threading
USING System.Transactions

BEGIN NAMESPACE XSharp.RDD

    STATIC PARTIAL CLASS DbTransactionManager
        /// <summary>Enlist the idle current data session in the active, local ReadCommitted transaction.</summary>
        PUBLIC STATIC METHOD EnlistTransaction(transaction AS Transaction) AS VOID
            IF transaction == NULL
                THROW ArgumentNullException{nameof(transaction)}
            ENDIF
            IF !transaction:Equals(Transaction.Current) .OR. transaction:TransactionInformation:Status != TransactionStatus.Active
                THROW InvalidOperationException{"Enlistment requires the active Transaction.Current."}
            ENDIF
            IF transaction:IsolationLevel != IsolationLevel.ReadCommitted
                THROW NotSupportedException{"DBFVFP transactions require IsolationLevel.ReadCommitted."}
            ENDIF
            IF transaction:TransactionInformation:DistributedIdentifier != Guid.Empty
                THROW NotSupportedException{"Distributed DBFVFP transactions are not supported."}
            ENDIF
            GetOrCreateSession():Enlist(transaction)
            RETURN

        /// <summary>Whether the current data session is controlled by System.Transactions.</summary>
        PUBLIC STATIC PROPERTY IsEnlisted AS LOGIC GET CurrentSession != NULL .AND. CurrentSession:IsEnlisted

        /// <summary>The last callback failure in this session. Cleared on the next enlistment.</summary>
        PUBLIC STATIC PROPERTY LastEnlistmentError AS Exception GET CurrentSession?:LastEnlistmentError
    END CLASS

    PARTIAL CLASS DbTransactionSession
        PRIVATE VOLATILE _enlistment AS DbTransactionEnlistment
        PRIVATE _abortedId AS STRING
        INTERNAL PROPERTY LastEnlistmentError AS Exception AUTO
        INTERNAL PROPERTY IsEnlisted AS LOGIC GET SELF:_enlistment != NULL

        INTERNAL METHOD Enlist(transaction AS Transaction) AS VOID
            VAR existing := SELF:_enlistment
            IF existing != NULL
                existing:CheckOwner(transaction)
                RETURN
            ENDIF
            SELF:CheckActive()
            IF SELF:_level != 0
                THROW InvalidOperationException{"Enlistment requires an idle transaction session."}
            ENDIF
            VAR binding := DbTransactionEnlistment{SELF, transaction}
            SELF:_enlistment := binding
            TRY
                binding:Register(transaction)
            CATCH
                SELF:_enlistment := NULL
                THROW
            END TRY
            RETURN

        INTERNAL METHOD InitializeEnlistment() AS VOID
            SELF:BeginTransactionCore()
            SELF:LastEnlistmentError := NULL
            SELF:_abortedId := NULL
            RETURN

        INTERNAL METHOD FinishEnlistment(commit AS LOGIC, id AS STRING) AS DbTransactionOutcome
            VAR previous := RuntimeState.SetDataSession(SELF:_owner)
            TRY
                IF commit
                    SELF:EndTransactionCore()
                ELSE
                    SELF:RollbackCore()
                ENDIF
            CATCH failure AS Exception
                // Publication can have succeeded even if a subsequent cleanup failed.
                SELF:LastEnlistmentError := failure
            FINALLY
                RuntimeState.SetDataSession(previous)
            END TRY
            VAR outcome := SELF:LastOutcome
            IF outcome != DbTransactionOutcome.Committed
                SELF:_abortedId := id
            ENDIF
            SELF:_enlistment := NULL
            RETURN outcome

        PRIVATE METHOD CheckAbortedTransaction() AS VOID
            // A timeout or incomplete child can leave an aborted ambient scope on the owner thread.
            // Suppression can temporarily hide that transaction. Retain its identity until re-enlistment.
            IF SELF:_abortedId != NULL
                VAR current := Transaction.Current
                IF current != NULL .AND. current:TransactionInformation:LocalIdentifier == SELF:_abortedId
                    THROW TransactionAbortedException{"The enlisted transaction has been aborted.", SELF:LastEnlistmentError}
                ENDIF
            ENDIF
            RETURN

        PRIVATE METHOD CheckLocalTransaction() AS VOID
            IF SELF:IsEnlisted
                THROW DbTransactionManager.CreateError(1593u, "System.Transactions controls this transaction.")
            ENDIF
            SELF:CheckAbortedTransaction()
            RETURN

        /// <summary>Protect a synchronous statement or RDD operation from concurrent transaction completion.</summary>
        [System.ComponentModel.EditorBrowsable(System.ComponentModel.EditorBrowsableState.Never)];
        PUBLIC METHOD BeginRddOperation() AS IDisposable
            VAR binding := SELF:_enlistment
            IF binding != NULL
                RETURN binding:Enter()
            ENDIF
            SELF:CheckAbortedTransaction()
            RETURN NULL
    END CLASS

    // A DBFVFP commit can still fail while writing records, indexes or the journal decision.
    // Keep the final vote until publication has finished. Never accept a two-phase prepare.
    INTERNAL SEALED CLASS DbTransactionEnlistment IMPLEMENTS IPromotableSinglePhaseNotification
        // Share one lease across synchronous nested operations without exposing the commit callbacks.
        PRIVATE SEALED CLASS Operation IMPLEMENTS IDisposable
            PRIVATE INITONLY _binding AS DbTransactionEnlistment

            INTERNAL CONSTRUCTOR(binding AS DbTransactionEnlistment)
                SELF:_binding := binding

            PUBLIC METHOD Dispose() AS VOID
                SELF:_binding:Leave()
                RETURN
        END CLASS

        PRIVATE INITONLY _operation AS Operation
        PRIVATE STATIC INITONLY PromoterId := Guid{"f8f21cfe-113d-43e6-bea9-e15f86049b68"} AS Guid
        PRIVATE INITONLY _session AS DbTransactionSession
        PRIVATE INITONLY _owner := Thread.CurrentThread AS Thread
        PRIVATE INITONLY _id AS STRING
        PRIVATE INITONLY _transaction AS Transaction
        PRIVATE _transition AS Thread
        PRIVATE _depth AS INT
        PRIVATE _ending AS LOGIC
        PRIVATE _pending AS SinglePhaseEnlistment

        INTERNAL CONSTRUCTOR(session AS DbTransactionSession, transaction AS Transaction)
            SELF:_session := session
            SELF:_operation := Operation{SELF}
            SELF:_id := transaction:TransactionInformation:LocalIdentifier
            SELF:_transaction := transaction:Clone()

        INTERNAL METHOD Register(transaction AS Transaction) AS VOID
            TRY
                IF !transaction:EnlistPromotableSinglePhase(SELF, PromoterId)
                    THROW NotSupportedException{"The transaction already has another single-phase resource."}
                ENDIF
            CATCH
                SELF:_transaction:Dispose()
                THROW
            END TRY
            RETURN

        PUBLIC METHOD Initialize() AS VOID
            SELF:_transition := Thread.CurrentThread
            TRY
                SELF:_session:InitializeEnlistment()
            FINALLY
                SELF:_transition := NULL
            END TRY
            RETURN

        PUBLIC METHOD Promote() AS BYTE[]
            THROW TransactionPromotionException{"DBFVFP cannot promote a local transaction."}

        INTERNAL METHOD CheckOwner(current AS Transaction) AS VOID
            IF SELF:_owner != Thread.CurrentThread .OR. SELF:_session != DbTransactionManager.CurrentSession .OR. ;
                    current == NULL .OR. !current:Equals(SELF:_transaction)
                THROW InvalidOperationException{"Use the enlisted data session on its original thread and in its original transaction."}
            ENDIF
            IF current:TransactionInformation:Status != TransactionStatus.Active
                THROW TransactionAbortedException{"The enlisted transaction is no longer active."}
            ENDIF
            RETURN

        INTERNAL METHOD Enter() AS IDisposable
            // Internal flush, rollback and refresh can re-enter the RDD after Transaction.Current changed.
            IF SELF:_transition == Thread.CurrentThread
                RETURN NULL
            ENDIF
            SELF:CheckOwner(Transaction.Current)
            BEGIN LOCK SELF
                IF SELF:_ending
                    THROW TransactionAbortedException{"The enlisted transaction is ending."}
                ENDIF
                SELF:_depth += 1
            END LOCK
            RETURN SELF:_operation

        PRIVATE METHOD Leave() AS VOID
            BEGIN LOCK SELF
                IF SELF:_depth == 0
                    RETURN
                ENDIF
                SELF:_depth -= 1
                IF SELF:_depth != 0 .OR. !SELF:_ending
                    RETURN
                ENDIF
            END LOCK
            SELF:Finish(FALSE, SELF:_pending)
            RETURN

        PUBLIC METHOD SinglePhaseCommit(notification AS SinglePhaseEnlistment) AS VOID
            SELF:Complete(TRUE, notification)
            RETURN

        PUBLIC METHOD Rollback(notification AS SinglePhaseEnlistment) AS VOID
            SELF:Complete(FALSE, notification)
            RETURN

        PRIVATE METHOD Complete(commit AS LOGIC, notification AS SinglePhaseEnlistment) AS VOID
            // Timeout callbacks can run on a timer thread. Never wait for application code
            // or tear down its workareas while a statement is holding publication leases.
            LOCAL busy AS LOGIC
            BEGIN LOCK SELF
                SELF:_ending := TRUE
                busy := SELF:_depth != 0
                IF busy .AND. !commit
                    SELF:_pending := notification
                    RETURN
                ENDIF
            END LOCK
            IF busy
                notification:Aborted(InvalidOperationException{"Cannot commit inside a database operation."})
                RETURN
            ENDIF
            SELF:Finish(commit, notification)
            RETURN

        PRIVATE METHOD Finish(commit AS LOGIC, notification AS SinglePhaseEnlistment) AS VOID
            SELF:_transition := Thread.CurrentThread
            VAR outcome := SELF:_session:FinishEnlistment(commit, SELF:_id)
            SELF:_transaction:Dispose()
            IF notification != NULL
                IF outcome == DbTransactionOutcome.Committed
                    notification:Committed()
                ELSEIF commit .AND. SELF:_session:DecisionPending
                    notification:InDoubt(SELF:_session:LastEnlistmentError)
                ELSE
                    notification:Aborted(SELF:_session:LastEnlistmentError)
                ENDIF
            ENDIF
            RETURN

        INTERNAL METHOD Abort() AS VOID
            SELF:_transaction:Rollback()
            RETURN
    END CLASS

END NAMESPACE
