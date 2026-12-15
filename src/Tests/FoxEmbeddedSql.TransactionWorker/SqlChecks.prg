USING System
USING System.Diagnostics
USING System.IO
USING System.Linq
USING XSharp.Parsers
USING XSharp.RDD

#include "FoxProSql.xh"

FUNCTION RunSqlChecks(role AS STRING, directoryName AS STRING) AS INT
    VAR extended := Environment.GetEnvironmentVariable("XSHARP_SQL_STRESS") == "1"
    ErrorBlock({|err| ThrowSqlWorkerError(err)})
    IF role == "sql-parser"
        ExerciseParser(IIF(extended, 10000, 250))
    ELSE
        ExerciseResources(directoryName, IIF(extended, 10000, 100))
    ENDIF
    RETURN 0

STATIC FUNCTION ThrowSqlWorkerError(err AS Error) AS USUAL
    THROW err

STATIC FUNCTION ExerciseParser(iterations AS INT) AS VOID
    VAR generator := Random{9271}
    VAR inputs := <STRING>{"SELECT id, qty FROM items WHERE qty IN (1,2) ORDER BY id", ;
        "UPDATE items SET qty=42 WHERE id=2", "DELETE FROM items WHERE NOT (id=1)", ;
        "CREATE TABLE items (id I, qty N(8,2))", "ALTER TABLE items ADD COLUMN note M"}
    VAR tokens := <STRING>{"(", ")", ",", "'", "/*", " AND ", " SELECT ", " + ", "[", " ORDER BY ", " NULL "}
    VAR errors := System.Collections.Generic.HashSet<STRING>{}
    FOR VAR n := 1 TO iterations
        VAR which := generator:Next(inputs:Length) + 1
        VAR input := inputs[which]
        VAR pos := generator:Next(input:Length)
        VAR mutated := input:Remove(pos, generator:Next(input:Length - pos + 1)):Insert(pos, tokens[generator:Next(tokens:Length) + 1])
        TRY
            VAR parser := SQLParser.FromCommand(mutated)
            SWITCH which
            CASE 1
                parser:ParseSelectStatement(OUT VAR _)
            CASE 2
                parser:ParseUpdateStatement(OUT VAR _)
            CASE 3
                parser:ParseDeleteStatement(OUT VAR _)
            CASE 4
                parser:ParseCreateTable(OUT VAR _)
            CASE 5
                parser:ParseAlterTable()
            END SWITCH
        CATCH failure AS ArgumentException WHEN failure:ParamName == "SQLParser"
            NOP
        CATCH AS Error
            NOP
        CATCH AS XSharp.MacroCompiler.CompilationError
            // Parenthesized table names compile a dynamic expression.
            NOP
        CATCH failure AS Exception
            VAR location := failure:StackTrace:Split((CHAR)10)[1]
            IF errors:Add(location)
                Console.Error.WriteLine(i"Mutation {n} of seed 9271: {mutated} {failure:Message} {location}")
            ENDIF
        END TRY
    NEXT
    IF errors:Count != 0
        THROW Exception{"Unexpected parser failures"}
    ENDIF
    FOREACH VAR expr IN <STRING>{String{c'(', 4000} + "1" + String{c')', 4000}, ;
        String.Concat(Enumerable.Repeat("NOT ", 4000)) + "id=1", ;
        String.Concat(Enumerable.Repeat("id=1 OR ", 4000)) + "id=2", ;
        String.Concat(Enumerable.Repeat("id IN (SELECT id FROM items WHERE ", 1000)) + "id=1" + String{c')', 1000}}
        TRY
            SQLParser.FromCommand("SELECT id FROM items WHERE " + expr):ParseSelectStatement(OUT VAR _)
            THROW Exception{"Expected excessive expression depth rejection"}
        CATCH AS ArgumentException
            NOP
        END TRY
    NEXT
    VAR wide := "SELECT id FROM items WHERE id IN (" + String.Join(",", Enumerable.Range(1, 2000)) + ")"
    IF !SQLParser.FromCommand(wide):ParseSelectStatement(OUT VAR _)
        THROW Exception{"Valid long IN list rejected"}
    ENDIF
    PRIVATE sqlLoop, sqlLarge
    sqlLoop := "&" + "sqlLoop"
    sqlLarge := String{c'x', 1048577}
    FOREACH VAR name IN <STRING>{"sqlLoop", "sqlLarge", "sqlUnknown"}
        TRY
            SQLParser.FromCommand("SELECT &" + name + " FROM items")
            THROW Exception{"Invalid SQL macro accepted " + name}
        CATCH AS Error
            NOP
        END TRY
    NEXT
    RETURN

STATIC FUNCTION ExerciseResources(directoryName AS STRING, iterations AS INT) AS VOID
    USING VAR currentProcess := Process.GetCurrentProcess()
    CREATE TABLE stressrows FREE (id I UNIQUE, note M)
    INSERT INTO stressrows VALUES (1, "original")
    DbCloseArea()
    VAR pathName := Path.Combine(directoryName, "stressrows.dbf")
    VAR fileCount := Directory.GetFiles(directoryName):Length
    VAR initialAreas := RuntimeState.DataSession:OpenAliases:Count
    LOCAL handles := 0 AS INT
    LOCAL managed := 0 AS INT64
    LOCAL privateBytes := 0 AS INT64
    LOCAL excessive := FALSE AS LOGIC
    FOR VAR n := -49 TO iterations
        IF !DbUseArea(TRUE, "DBFVFP", pathName, "stressrows", FALSE, FALSE)
            THROW Exception{"Exclusive reopen failed"}
        ENDIF
        VAR scenario := Math.Abs(n % 5)
        DO CASE
        CASE scenario == 0
            SELECT a.id FROM stressrows a JOIN stressrows b ON a.id=b.id INTO CURSOR measured
            DbCloseArea()
        CASE scenario == 1
            SELECT id FROM stressrows WHERE id IN (SELECT id FROM stressrows) INTO CURSOR measured
            DbCloseArea()
        CASE scenario == 2
            IF !MakeTransactable()
                THROW Exception{"Could not enlist stress table"}
            ENDIF
            BEGIN TRANSACTION
            UPDATE stressrows SET note="modified"
            DELETE FROM stressrows WHERE id=1
            ROLLBACK
        CASE scenario == 3
            TRY
                ALTER TABLE stressrows ADD COLUMN id I
                THROW Exception{"Duplicate column accepted"}
            CATCH AS Error
                NOP
            END TRY
        CASE scenario == 4
            TRY
                __SqlSelect("SELECT id FROM stressrows WHERE (id= INTO CURSOR measured")
                THROW Exception{"Malformed SELECT accepted"}
            CATCH AS Error
                NOP
            CATCH AS ArgumentException
                NOP
            END TRY
        ENDCASE
        DbSelectArea("stressrows")
        DbGoTo(1)
        IF Deleted() .OR. (STRING)FieldGet(2) != "original" .OR. TxnLevel() != 0
            THROW Exception{i"Unexpected data or transaction at cycle {n}"}
        ENDIF
        DbCloseArea()
        IF RuntimeState.DataSession:OpenAliases:Count != initialAreas .OR. Directory.GetFiles(directoryName):Length != fileCount
            THROW Exception{i"Leaked work area or file at cycle {n}"}
        ENDIF
        IF n >= 0 .AND. n % (iterations / 5) == 0
            GC.Collect()
            GC.WaitForPendingFinalizers()
            VAR live := GC.GetTotalMemory(TRUE)
            currentProcess:Refresh()
            IF n == 0
                managed := live
                handles := currentProcess:HandleCount
                privateBytes := currentProcess:PrivateMemorySize64
            ELSE
                VAR growth := live - managed > 16777216 .OR. currentProcess:PrivateMemorySize64 - privateBytes > 134217728 .OR. currentProcess:HandleCount - handles > 32
                IF growth .AND. excessive
                    THROW Exception{i"Persistent growth at {n}: managed {live-managed}, private {currentProcess:PrivateMemorySize64-privateBytes}, handles {currentProcess:HandleCount-handles}"}
                ENDIF
                excessive := growth
            ENDIF
        ENDIF
    NEXT
    FOREACH VAR ext IN <STRING>{".dbf", ".fpt", ".cdx"}
        File.Delete(Path.ChangeExtension(pathName, ext))
    NEXT
    RETURN
