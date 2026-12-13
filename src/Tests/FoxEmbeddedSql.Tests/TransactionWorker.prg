USING System
USING System.IO
USING XSharp.RDD
USING System.Diagnostics
USING System.Threading

BEGIN NAMESPACE FoxEmbeddedSql.Tests

    INTERNAL SEALED CLASS TransactionWorker IMPLEMENTS IDisposable
        PRIVATE INITONLY _process AS Process
        PRIVATE INITONLY _ready AS EventWaitHandle
        PRIVATE INITONLY _errors AS System.Threading.Tasks.Task<STRING>
        PRIVATE INITONLY _role AS STRING
        PRIVATE INITONLY _progress AS EventWaitHandle
        PRIVATE INITONLY _idle := Stopwatch.StartNew() AS Stopwatch

        INTERNAL CONSTRUCTOR(role AS STRING, signal AS STRING, localWorker := FALSE AS LOGIC)
            VAR peer := Environment.GetEnvironmentVariable("XSHARP_SQL_PEER")
            VAR crossRuntime := !localWorker .AND. !String.IsNullOrEmpty(peer)
            VAR modern := Environment.Version:Major == 8
            IF crossRuntime
                modern := !modern
            ENDIF
            VAR target := IIF(modern, "net8.0", "net47")
            SELF:_role := role + " (" + target + ")"
            VAR folder := IIF(crossRuntime, peer, AppDomain.CurrentDomain:BaseDirectory)
            VAR worker := Path.Combine(folder, "FoxEmbeddedSql.TransactionWorker" + IIF(modern, ".dll", ".exe"))
            IF !File.Exists(worker)
                THROW FileNotFoundException{"Missing " + target + " worker", worker}
            ENDIF
            VAR args := role + " " + Chr(34) + Environment.CurrentDirectory + Chr(34) + " " + signal
            IF modern
                args := Chr(34) + worker + Chr(34) + " " + args
            ENDIF
            VAR info := ProcessStartInfo{IIF(modern, "dotnet", worker), args}
            info:EnvironmentVariables["XSHARP_SQL_EXPECTED"] := target + "|" + TYPEOF(DbTransactionManager):Assembly:GetName():Version:ToString()
            info:UseShellExecute := FALSE
            info:CreateNoWindow := TRUE
            info:RedirectStandardError := TRUE
            IF role:StartsWith("mix-")
                SELF:_progress := EventWaitHandle{FALSE, EventResetMode.AutoReset, signal + role + "progress"}
            ENDIF
            SELF:_ready := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + role + "ready"}
            TRY
                SELF:_process := Process.Start(info)
            CATCH
                SELF:_progress?:Dispose()
                SELF:_ready:Dispose()
                THROW
            END TRY
            SELF:_errors := SELF:_process:StandardError:ReadToEndAsync()

        INTERNAL METHOD WaitReady() AS VOID
            VAR timer := Stopwatch.StartNew()
            DO WHILE !SELF:_ready:WaitOne(100)
                IF SELF:_process:HasExited
                    THROW Exception{SELF:_errors:Result}
                ENDIF
                IF timer:ElapsedMilliseconds > 20000
                    THROW TimeoutException{"Worker did not finish staging"}
                ENDIF
            ENDDO
            RETURN

        INTERNAL METHOD Running() AS LOGIC
            IF SELF:_process:HasExited
                IF SELF:_process:ExitCode != 0
                    THROW Exception{SELF:_role + " " + SELF:_errors:Result}
                ENDIF
                RETURN FALSE
            ENDIF
            IF SELF:_progress:WaitOne(0)
                SELF:_idle:Restart()
            ELSEIF SELF:_idle:ElapsedMilliseconds > 60000
                THROW TimeoutException{"No progress for " + SELF:_role}
            ENDIF
            RETURN TRUE

        INTERNAL METHOD Finish(timeout := 30000 AS INT) AS INT
            IF !SELF:_process:WaitForExit(timeout)
                THROW TimeoutException{"Worker did not exit " + SELF:_role}
            ENDIF
            IF SELF:_process:ExitCode != 0 .AND. SELF:_process:ExitCode != 73 .AND. SELF:_process:ExitCode != 2
                THROW Exception{SELF:_role + " " + SELF:_errors:Result}
            ENDIF
            RETURN SELF:_process:ExitCode

        PUBLIC METHOD Dispose() AS VOID
            IF !SELF:_process:HasExited
                SELF:_process:Kill()
                SELF:_process:WaitForExit(5000)
            ENDIF
            SELF:_process:Dispose()
            SELF:_progress?:Dispose()
            SELF:_ready:Dispose()
            RETURN
    END CLASS

END NAMESPACE
