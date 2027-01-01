// RddExtensions.prg
// Created by    : robert
// Creation Date : 1/30/2024 1:01:58 PM
// Created for   :
// WorkStation   : LEDA


USING System
USING System.Collections.Generic
USING System.Text

INTERNAL STATIC CLASS RddExtensions

    PRIVATE CONST LockViolation := 33 AS INT // ERROR_LOCK_VIOLATION

    STATIC METHOD IsMemoContention(ex AS Exception) AS LOGIC
        RETURN ex IS System.IO.IOException .AND. (ex:HResult & 0xFFFF) == LockViolation

    // Only a competing byte-range lock is retryable. SafeLock discards the exception.
    STATIC METHOD TryMemoLock(SELF stream AS XSharp.IO.DbStream, offset AS INT64, wait AS LOGIC, failure OUT Exception) AS LOGIC
        VAR file := stream:FileStream
        failure := NULL
        IF file == NULL
            RETURN FALSE
        ENDIF
        VAR tries := (INT)RuntimeState.LockTries
        REPEAT
            TRY
                file:Lock(offset, 1)
                RETURN TRUE
            CATCH ex AS System.IO.IOException WHEN IsMemoContention(ex)
                IF !wait
                    tries--
                    IF tries <= 0
                        failure := ex
                        RETURN FALSE
                    ENDIF
                ENDIF
            CATCH ex AS Exception
                failure := ex
                RETURN FALSE
            END TRY
            System.Threading.Thread.Sleep(1)
        UNTIL FALSE

    STATIC METHOD CheckedMemoAccess(SELF area AS XSharp.RDD.Workarea) AS LOGIC
        RETURN area IS XSharp.RDD.DBFVFP .OR. XSharp.RDD.DbStatementReads.RequiresReadErrors(RuntimeState.DataSession)

    STATIC METHOD SupportsAnsi(SELF dialect as XSharpDialect) AS LOGIC
        SWITCH dialect
        CASE XSharpDialect.VO
        CASE XSharpDialect.Vulcan
        CASE XSharpDialect.Core
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    STATIC METHOD _dbfError(self area as Workarea, ex AS Exception, iSubCode AS DWORD, iGenCode AS DWORD, lThrow := TRUE AS LOGIC) AS VOID
        area:_dbfError(ex, iSubCode, iGenCode, String.Empty, ex?:Message, XSharp.Severity.ES_ERROR, lThrow)

    STATIC METHOD _dbfError(self area as Workarea, iSubCode AS DWORD, iGenCode AS DWORD, lThrow := TRUE AS LOGIC) AS VOID
        area:_dbfError(NULL, iSubCode, iGenCode, String.Empty, String.Empty, XSharp.Severity.ES_ERROR, lThrow )

    STATIC METHOD _dbfError(self area as Workarea, ex AS Exception,iSubCode AS DWORD, iGenCode AS DWORD, iSeverity AS DWORD, lThrow := TRUE AS LOGIC) AS VOID
        area:_dbfError(ex, iSubCode, iGenCode, String.Empty, String.Empty, iSeverity, lThrow)

    STATIC METHOD _dbfError(self area as Workarea, iSubCode AS DWORD, iGenCode AS DWORD, iSeverity AS DWORD, lThrow := TRUE AS LOGIC) AS VOID
        area:_dbfError(NULL, iSubCode, iGenCode, String.Empty, String.Empty, iSeverity, lThrow)

    STATIC METHOD _dbfError(self area as Workarea, iSubCode AS DWORD, iGenCode AS DWORD, strFunction AS STRING, lThrow := TRUE AS LOGIC) AS VOID
        area:_dbfError(NULL, iSubCode, iGenCode, strFunction, String.Empty, XSharp.Severity.ES_ERROR, lThrow)

    STATIC METHOD _dbfError(self area as Workarea, ex AS Exception, iSubCode AS DWORD, iGenCode AS DWORD, strFunction AS STRING, lThrow := TRUE AS LOGIC) AS VOID
        area:_dbfError(ex, iSubCode, iGenCode, strFunction, String.Empty, XSharp.Severity.ES_ERROR, lThrow)

    STATIC METHOD _dbfError(self area as Workarea, iSubCode AS DWORD, iGenCode AS DWORD, strFunction AS STRING, strMessage AS STRING, lThrow := TRUE AS LOGIC) AS VOID
        area:_dbfError(NULL, iSubCode, iGenCode, strFunction,strMessage, XSharp.Severity.ES_ERROR, lThrow)

    STATIC METHOD _dbfError(self area as Workarea, ex AS Exception, iSubCode AS DWORD, iGenCode AS DWORD, strFunction AS STRING, strMessage AS STRING, iSeverity AS DWORD, lThrow := TRUE AS LOGIC) AS VOID
        LOCAL oError AS RddError
        //
        IF ex is RddError VAR oRddError
            oError := oRddError
        ELSE
            IF ex != NULL
                oError := RddError{ex,iGenCode, iSubCode}
            ELSE
                oError := RddError{iGenCode, iSubCode}
            ENDIF
            oError:CanDefault := TRUE
            oError:SubSystem := area:Driver
            oError:Severity := iSeverity
            oError:FuncSym  := IIF(strFunction == NULL, "", strFunction) // code in the SDK expects all string properties to be non-NULL
            oError:FileName := area:FileName
            IF String.IsNullOrEmpty(strMessage)  .AND. ex != NULL
                strMessage := ex:Message
            ENDIF
            IF String.IsNullOrEmpty(strMessage)
                IF oError:SubCode != 0
                    oError:Description := oError:GenCodeText + " (" + oError:SubCodeText+")"
                ELSE
                    oError:Description := oError:GenCodeText
                ENDIF
            ELSE
                oError:Description := strMessage
            ENDIF
        ENDIF
        RuntimeState.LastRddError := oError
        //
        IF lThrow
            THROW oError
        ENDIF
        RETURN


END CLASS
