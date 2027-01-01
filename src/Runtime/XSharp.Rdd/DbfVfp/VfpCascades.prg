//
// Copyright (c) B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD.Enums
USING XSharp.RDD.CDX
USING XSharp.RDD.Support
USING System.Collections.Generic
USING System.Linq

BEGIN NAMESPACE XSharp.RDD
PARTIAL CLASS DBFVFP
    PRIVATE _cascadeUpdate AS LOGIC
    PRIVATE _cascadeDelete AS LOGIC
    PRIVATE _cascade AS VfpCascade

    PRIVATE METHOD RunCascade(change AS Func<LOGIC>) AS LOGIC
        RETURN SELF:RunCascade(change, OUT NULL)

    PRIVATE METHOD RunCascade(change AS Func<LOGIC>, accepted OUT LOGIC) AS LOGIC
        accepted := FALSE
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        VAR session := RuntimeState.DataSession
        VAR previous := session:CurrentWorkareaNO
        VAR implicitTransaction := DbTransactionManager.CurrentLevel == 0
        LOCAL ending := FALSE AS LOGIC
        TRY
            USING VAR scope := VfpRiScope{}
            VAR cascade := VfpCascade{scope}
            IF implicitTransaction
                DbTransactionManager.BeginTransaction()
            ENDIF
            LOCAL staged := FALSE AS LOGIC
            TRY
                cascade:Enlist(SELF)
                IF !change() .OR. !SELF:GoCold() .OR. !cascade:Apply()
                    RETURN FALSE
                ENDIF
                staged := TRUE
            FINALLY
                TRY
                    accepted := staged .AND. !implicitTransaction
                    cascade:Finish(staged)
                FINALLY
                    IF implicitTransaction .AND. !staged
                        DbTransactionManager.Rollback()
                    ENDIF
                END TRY
            END TRY
            IF implicitTransaction
                ending := TRUE
                DbTransactionManager.EndTransaction()
            ENDIF
            accepted := TRUE
            RETURN TRUE
        CATCH ex AS Exception
            IF implicitTransaction .AND. DbTransactionManager.CurrentLevel > 0 .AND. !DbTransactionManager.DecisionPending
                DbTransactionManager.Rollback()
            ENDIF
            IF ending .AND. DbTransactionManager.LastOutcome == DbTransactionOutcome.Committed
                accepted := TRUE
                SELF:_bufferTransactionCleanup := DbTransactionManager.CleanupPending
            ENDIF
            SELF:_ReportVfpWriteError(ex, "DBFVFP.Cascade")
            RETURN FALSE
        FINALLY
            session:CurrentWorkareaNO := previous
        END TRY

    PRIVATE _cascadeEdits AS VfpEdits

    INTERNAL METHOD BeginCascade(cascade AS VfpCascade) AS VOID
        IF SELF:_cascade != NULL .OR. SELF:ReadOnly .OR. !SELF:GoCold() .OR. !SELF:IsParticipatingInTransaction
            THROW Error{"Cannot cascade to " + SELF:FullPath}
        ENDIF
        IF !SELF:GetActiveTxnTable(TRUE):BeginOperation()
            THROW Error{"Nested cascade on " + SELF:FullPath}
        ENDIF
        SELF:_cascade := cascade
        SELF:_cascadeEdits := SELF:_edits
        SELF:_edits := NULL
        SELF:_BufferValid := FALSE
        RETURN

    INTERNAL METHOD FinishCascade(accepted AS LOGIC, position AS DWORD) AS VOID
        SELF:_cascade := NULL
        SELF:_edits := SELF:_cascadeEdits
        SELF:_cascadeEdits := NULL
        SELF:_BufferValid := FALSE
        SELF:GetActiveTxnTable(TRUE):FinishOperation(accepted)
        IF accepted .AND. SELF:HasOtherAreas
            SELF:PublishRecordChange()
        ELSEIF !accepted
            SELF:_Hot := FALSE
            SELF:RefreshAfterTransactionChange()
        ENDIF
        IF SELF:RecNo != position .AND. !SUPER:GoTo(position)
            THROW Error{"Could not restore cascade position on " + SELF:FullPath}
        ENDIF
        RETURN

    INTERNAL METHOD CascadeRecord(record AS DWORD, check AS VfpRiCheck, additional AS List<VfpRiCheck>) AS LOGIC
        IF SELF:_cascadeEdits != NULL .AND. SELF:_cascadeEdits:Rows:ContainsKey(record)
            VAR error := Error{"Cascade conflicts with a pending edit in " + SELF:Alias}
            error:SubCode := 1585u
            THROW error
        ENDIF
        IF SELF:Shared .AND. !SELF:_fLocked .AND. !SELF:_Locks:Contains(record) .AND. !SELF:_HasRetainedRecordLock(record, TRUE)
            VAR info := DbLockInfo{}
            info:Method := DbLockInfo.LockMethod.Multiple
            info:RecId := record
            IF !SELF:Lock(REF info)
                THROW RddError{TimeoutException{"Cascade record is busy"}, Gencode.EG_LOCK_ERROR, Subcodes.ERDD_WRITE_LOCK}
            ENDIF
            SELF:GetActiveTxnTable(TRUE):AdoptRecordLock(SELF, record)
            SELF:ReleaseLocks(record)
        ENDIF
        IF !SELF:GoTo(record) .OR. !SELF:_readRecord() .OR. !SELF:_isValid .OR. SELF:_Deleted
            THROW Error{"Cascade target changed in " + SELF:FullPath}
        ENDIF
        SELF:VerifyCascadeKey(check, SELF:_RecordBuffer, check:Value)
        IF !check:Editing
            RETURN SELF:Delete() .AND. SELF:GoCold()
        ENDIF
        RETURN SELF:EditRecord({ =>
            SELF:AssignRiKey(SELF:RequireRiTag(check:TargetTag), check:Replacement)
            IF additional != NULL
                FOREACH VAR other IN additional
                    SELF:VerifyCascadeKey(other, SELF:_RecordBuffer, other:Value)
                    SELF:AssignRiKey(SELF:RequireRiTag(other:TargetTag), other:Replacement)
                NEXT
                FOREACH VAR other IN additional
                    SELF:VerifyCascadeKey(other, SELF:_ruleBuffer, other:Replacement)
                NEXT
            ENDIF
            SELF:VerifyCascadeKey(check, SELF:_ruleBuffer, check:Replacement)
        })

    PRIVATE METHOD VerifyCascadeKey(check AS VfpRiCheck, buffer AS BYTE[], expected AS OBJECT) AS VOID
        VAR tag := SELF:RequireRiTag(check:TargetTag)
        IF !SameRiValue(SELF:ReadRiValue(tag, buffer), expected)
            THROW Error{"Conflicting or lossy cascade key: " + tag:Expression}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD SameRiValue(left AS OBJECT, right AS OBJECT) AS LOGIC
        IF left IS STRING VAR first .AND. right IS STRING VAR second
            RETURN String.Equals(first:TrimEnd(c' '), second:TrimEnd(c' '), StringComparison.Ordinal)
        ENDIF
        RETURN Object.Equals(left, right)

    PRIVATE METHOD AssignRiKey(tag AS CdxTag, value AS OBJECT) AS VOID
        IF tag:RiField > 0
            IF !SELF:PutValue(tag:RiField, value)
                THROW Error{"Cannot assign cascade key " + tag:Expression}
            ENDIF
        ELSEIF value IS STRING VAR text
            SELF:AssignRiExpression(tag, text)
        ELSE
            THROW Error{"Unsupported cascade expression: " + tag:Expression}
        ENDIF
        RETURN
END CLASS

INTERNAL SEALED CLASS VfpCascadeRow
    INTERNAL INITONLY First AS VfpRiCheck
    INTERNAL Additional AS List<VfpRiCheck>

    INTERNAL CONSTRUCTOR(check AS VfpRiCheck)
        SELF:First := check

    INTERNAL METHOD Add(check AS VfpRiCheck) AS VOID
        IF SELF:Additional == NULL
            SELF:Additional := List<VfpRiCheck>{}
        ENDIF
        SELF:Additional:Add(check)
        RETURN
END CLASS

// Each write queues its own downstream transitions. No recursive table traversal.
INTERNAL SEALED CLASS VfpCascade
    PRIVATE INITONLY _scope AS VfpRiScope
    PRIVATE INITONLY _positions := Dictionary<DBFVFP, DWORD>{} AS Dictionary<DBFVFP, DWORD>
    PRIVATE INITONLY _pending := Queue<VfpRiCheck>{} AS Queue<VfpRiCheck>
    PRIVATE INITONLY _checks := Dictionary<DBFVFP, List<VfpRiCheck>>{} AS Dictionary<DBFVFP, List<VfpRiCheck>>
    PRIVATE INITONLY _visited := HashSet<ValueTuple<DBFVFP, DWORD, STRING>>{} AS HashSet<ValueTuple<DBFVFP, DWORD, STRING>>

    INTERNAL CONSTRUCTOR(scope AS VfpRiScope)
        SELF:_scope := scope

    INTERNAL METHOD Enlist(rdd AS DBFVFP) AS VOID
        IF !SELF:_positions:ContainsKey(rdd)
            rdd:BeginCascade(SELF)
            SELF:_positions:Add(rdd, rdd:RecNo)
            SELF:_scope:Bind(rdd)
            SELF:_checks:Add(rdd, List<VfpRiCheck>{})
        ENDIF
        RETURN

    INTERNAL METHOD Collect(rdd AS DBFVFP, before AS BYTE[], after AS BYTE[]) AS VOID
        VAR checks := SELF:_checks[rdd]
        VAR start := checks:Count
        rdd:CollectRiChecks(before, after, checks)
        FOR VAR index := start TO checks:Count - 1
            VAR check := checks[index]
            IF check:Cascade
                SELF:_pending:Enqueue(check)
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD Apply() AS LOGIC
        VAR matches := List<DWORD>{}
        // Collect a whole level before updating indexes. Multiple relationships
        // can target different fields on the same record under one table CHECK.
        VAR rows := Dictionary<ValueTuple<DBFVFP, DWORD>, VfpCascadeRow>{}
        DO WHILE SELF:_pending:Count > 0
            rows:Clear()
            VAR pending := SELF:_pending:Count
            FOR VAR index := 1 TO pending
                VAR check := SELF:_pending:Dequeue()
                VAR child := SELF:_scope:Resolve(check:Table, TRUE)
                IF !child:GoCold()
                    THROW Error{"Cannot flush cascade target " + child:FullPath}
                ENDIF
                matches:Clear()
                child:ProbeRiKey(check:TargetTag, check:FieldType, check:Value, FALSE, FALSE, matches)
                IF matches:Count == 0
                    LOOP
                ENDIF
                SELF:Enlist(child)
                FOREACH VAR record IN matches
                    VAR key := ValueTuple.Create(child, record)
                    IF !rows:TryGetValue(key, OUT VAR row)
                        row := VfpCascadeRow{check}
                        rows:Add(key, row)
                    ELSEIF check:Editing
                        IF row:First:TargetTag == check:TargetTag .AND. Object.Equals(row:First:Replacement, check:Replacement)
                            LOOP
                        ENDIF
                        row:Add(check)
                    ENDIF
                    IF check:Editing .AND. !SELF:_visited:Add(ValueTuple.Create(child, record, check:TargetTag))
                        THROW Error{"Conflicting cascade on " + check:TargetTag}
                    ENDIF
                NEXT
            NEXT
            FOREACH VAR entry IN rows
                IF !entry:Key:Item1:CascadeRecord(entry:Key:Item2, entry:Value:First, entry:Value:Additional)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDDO
        FOREACH VAR item IN SELF:_checks
            item:Key:ValidateRiChecks(item:Value, SELF:_scope, TRUE, FALSE)
        NEXT
        RETURN TRUE

    INTERNAL METHOD Finish(accepted AS LOGIC) AS VOID
        VAR cleanup := DbCleanup{}
        FOREACH VAR item IN SELF:_positions
            cleanup:Run({ => item:Key:FinishCascade(accepted, item:Value) })
        NEXT
        cleanup:Check()
        RETURN
END CLASS

PARTIAL CLASS DBFVFP
    PRIVATE _riMappings AS Dictionary<CdxTag, List<VfpRiComponent>>

    PRIVATE METHOD AssignRiExpression(tag AS CdxTag, value AS STRING) AS VOID
        IF SELF:_riMappings == NULL
            SELF:_riMappings := Dictionary<CdxTag, List<VfpRiComponent>>{}
        ENDIF
        IF !SELF:_riMappings:TryGetValue(tag, OUT VAR parts)
            parts := SELF:MapRiExpression(tag)
            SELF:_riMappings:Add(tag, parts)
        ENDIF
        VAR offset := 0
        VAR padded := value:PadRight(tag:RiWidth)
        FOREACH VAR part IN parts
            VAR slice := padded:Substring(offset, part:Width)
            LOCAL assigned := slice AS OBJECT
            IF part:Conversion != NULL
                assigned := part:Conversion:EvalBlock(slice)
            ENDIF
            IF !SELF:PutValue(part:Ordinal, assigned)
                THROW Error{"Cannot assign cascade component " + tag:Expression}
            ENDIF
            offset += part:Width
        NEXT
        RETURN

    // RI Builder splits a character parent key according to the child terms.
    // Accept only fixed-width terms with one unambiguous writable field.
    PRIVATE METHOD MapRiExpression(tag AS CdxTag) AS List<VfpRiComponent>
        VAR parts := List<VfpRiComponent>{}
        VAR width := 0
        FOREACH VAR term IN tag:Expression:Split(c'+')
            VAR match := VfpRiComponent.Pattern:Match(term:Trim():ToUpperInvariant())
            VAR ordinal := SELF:FieldIndex(match:Groups["field"]:Value)
            IF !match:Success .OR. ordinal <= 0 .OR. parts:Any({ item => item:Ordinal == ordinal })
                THROW Error{"Unsupported cascade expression: " + term}
            ENDIF
            VAR field := SELF:_GetColumn(ordinal)
            VAR functionName := match:Groups["fn"]:Value
            VAR conversion := ""
            DO CASE
            CASE field:FieldType == DbFieldType.Character .AND. (functionName == "" .OR. functionName == "UPPER" .OR. functionName == "LOWER")
                conversion := ""
            CASE functionName == "STR" .AND. (field:FieldType == DbFieldType.Number .OR. field:FieldType == DbFieldType.Integer .OR. ;
                    field:FieldType == DbFieldType.Double .OR. field:FieldType == DbFieldType.Currency)
                conversion := "VAL(x)"
            CASE functionName == "DTOS" .AND. field:FieldType == DbFieldType.Date
                conversion := "STOD(x)"
            CASE functionName == "DTOC" .AND. field:FieldType == DbFieldType.Date
                conversion := "CTOD(x)"
            CASE functionName == "TTOC" .AND. field:FieldType == DbFieldType.DateTime
                conversion := "CTOT(x)"
            OTHERWISE
                THROW Error{"Unsupported cascade component: " + term}
            ENDCASE
            VAR component := VfpRiComponent{}
            component:Ordinal := ordinal
            component:Width := ((STRING)SELF:EvalRuleExpression(term)):Length
            IF conversion:Length > 0
                component:Conversion := SELF:Compile("{|x| " + conversion + "}")
                IF component:Conversion == NULL
                    THROW Error{"Unsupported cascade conversion: " + term}
                ENDIF
            ENDIF
            width += component:Width
            parts:Add(component)
        NEXT
        IF width != tag:RiWidth
            THROW Error{"Variable width cascade key: " + tag:Expression}
        ENDIF
        RETURN parts
END CLASS

INTERNAL SEALED CLASS VfpRiComponent
    INTERNAL STATIC INITONLY Pattern := System.Text.RegularExpressions.Regex{;
        "^(?:(?<field>[A-Z_][A-Z_0-9]*)|(?<fn>[A-Z]+)\s*\(\s*(?<field>[A-Z_][A-Z_0-9]*)\s*(?:,\s*\d+\s*){0,2}\))$"} AS System.Text.RegularExpressions.Regex
    INTERNAL Ordinal AS INT
    INTERNAL Width AS INT
    INTERNAL Conversion AS ICodeblock
END CLASS

END NAMESPACE
